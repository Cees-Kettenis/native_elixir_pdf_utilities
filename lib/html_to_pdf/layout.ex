defmodule NativeElixirPdfUtilities.HtmlToPdf.Layout do
  alias NativeElixirPdfUtilities.HtmlToPdf.SemanticStructure
  alias NativeElixirPdfUtilities.HtmlToPdf.StyledText
  alias NativeElixirPdfUtilities.HtmlToPdf.UnicodeGrapheme
  alias NativeElixirPdfUtilities.Validators.NativeGlyphSourceValidator

  @moduledoc """
  Layout engine for the native HTML-to-PDF renderer.

  Lays out block text elements, inline text runs, box styling, lists, link
  annotation bounds, deterministic tables, a documented flexbox/grid subset,
  image boxes, embedded-font text metrics, and pagination metadata.

  Replaced inline images retain styled-node `display: :image` with
  `image_display: :inline` and become explicit `:inline_image` runs. Atomic
  measurements use `_inline_content_width`, `_inline_content_height`, and
  `_inline_baseline_depth` measured down from the border-box top. The bottom
  margin edge supplies an image's baseline. Painted boxes keep PDF bottom-left
  coordinates; optional `link_rect` is the clickable border box, independent of
  fitted image ink. Relative positioning and pagination move both rectangles.
  """

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.HtmlToPdf.MathLayout
  alias NativeElixirPdfUtilities.HtmlToPdf.LineClamp
  alias NativeElixirPdfUtilities.HtmlToPdf.ResourceContext
  alias NativeElixirPdfUtilities.HtmlToPdf.EmbeddedViewport
  alias NativeElixirPdfUtilities.HtmlToPdf.Font
  alias NativeElixirPdfUtilities.HtmlToPdf.SvgScene
  alias NativeElixirPdfUtilities.HtmlToPdf.PageGeometry
  alias NativeElixirPdfUtilities.HtmlToPdf.MarginGeometry
  alias NativeElixirPdfUtilities.HtmlToPdf.GridTracks
  alias NativeElixirPdfUtilities.HtmlToPdf.FloatLayout
  alias NativeElixirPdfUtilities.Validators.HtmlValidator
  alias NativeElixirPdfUtilities.Validators.EmbeddedViewportValidator
  alias NativeElixirPdfUtilities.Validators.HtmlTableValidator
  alias NativeElixirPdfUtilities.Validators.CssTransformValidator
  alias NativeElixirPdfUtilities.Validators.CssStackingValidator

  @css_pixel_points 0.75

  @type box :: map()
  @type layout_tree :: %{
          type: :layout,
          page_size: term(),
          margin: term(),
          margins: PageGeometry.margins(),
          boxes: [box()]
        }
  @type render_option :: NativeElixirPdfUtilities.HtmlToPdf.render_option()

  @doc """
  Converts a styled document tree into a layout tree.
  """
  @spec layout(term(), term()) ::
          {:ok, layout_tree()}
          | {:error, :invalid_layout | :invalid_margin | :invalid_page_size}
          | {:error,
             {:invalid_layout | :unsupported_html | :resource_limit_exceeded,
              NativeElixirPdfUtilities.Diagnostics.diagnostic()}}
  def layout(styled_tree, opts \\ []) do
    HtmlTableValidator.with_layout_context(:paginated, fn ->
      layout_document(styled_tree, opts, nil)
    end)
  end

  @doc "Resolves issued lazy image candidates and SVG viewports from the surviving final layout boxes."
  @spec resolve_images(layout_tree()) :: {:ok, layout_tree()} | {:error, {atom(), map()}}
  def resolve_images(layout) do
    with {:ok, boxes} <- resolve_image_boxes(layout.boxes), do: {:ok, %{layout | boxes: boxes}}
  end

  # Measurements can create discarded boxes. Traversing the final paint tree
  # prevents those preliminary widths from fetching unused responsive candidates.
  defp resolve_image_boxes(boxes) do
    Enum.reduce_while(boxes, {:ok, []}, fn box, {:ok, result} ->
      resolved =
        case box do
          %{role: :responsive_image, responsive_style: style} ->
            with {:ok, style} <-
                   NativeElixirPdfUtilities.HtmlToPdf.Style.resolve_image(style, box.width) do
              paint = fitted_image_boxes(style, box.x, box.y, box.width, box.height, style.image)

              metadata =
                Map.drop(box, [:type, :role, :responsive_style, :x, :y, :width, :height, :clip])

              paint =
                case :maps.get(:clip, box, nil) do
                  nil ->
                    paint

                  clip ->
                    NativeElixirPdfUtilities.HtmlToPdf.DrawingGeometry.clip_boxes(paint, clip)
                end

              resolve_image_boxes(Enum.map(paint, &Map.merge(&1, metadata)))
            end

          %{type: :image, image: %{svg_viewport: descriptor}} when is_map(descriptor) ->
            with {:ok, image} <-
                   NativeElixirPdfUtilities.HtmlToPdf.SvgRasterizer.resize_image(
                     box.image,
                     box.width,
                     box.height
                   ) do
              resolve_image_boxes([%{box | image: image}])
            end

          %{type: :image, _image_map_geometry: geometry} ->
            viewport = %{
              x: box.x + geometry.dx,
              y: box.y + geometry.dy,
              width: geometry.width,
              height: geometry.height
            }

            regions =
              NativeElixirPdfUtilities.HtmlToPdf.ImageMapGeometry.regions(
                geometry.model,
                viewport,
                box
              )

            metadata =
              Map.take(box, [
                :flow_id,
                :out_of_flow,
                :position_anchor,
                :break_inside,
                :line_id,
                :css_transform_scopes
              ])

            {:ok,
             [Map.delete(box, :_image_map_geometry) | Enum.map(regions, &Map.merge(&1, metadata))]}

          %{boxes: children} ->
            with {:ok, children} <- resolve_image_boxes(children),
                 do: {:ok, [%{box | boxes: children}]}

          _ ->
            {:ok, [box]}
        end

      case resolved do
        {:ok, paint} -> {:cont, {:ok, [paint | result]}}
        {:error, _} = error -> {:halt, error}
      end
    end)
    |> case do
      {:ok, parts} -> {:ok, parts |> Enum.reverse() |> List.flatten()}
      error -> error
    end
  end

  @doc "Lays out an existing styled surface at explicit nonnegative point dimensions, including a zero client area."
  @spec layout_viewport(term(), term(), term()) ::
          {:ok, layout_tree()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def layout_viewport(styled_tree, width, height) do
    result =
      HtmlValidator.with_render_budget(fn ->
        with {:ok, viewport} <- HtmlValidator.prepare_viewport_dimensions(width, height) do
          # Ordinary PDF pages require a positive printable area. The positive
          # page descriptor validates the same tree; execution uses the actual
          # viewport below, including zero. No caller option bypasses page policy.
          opts = [page_size: "#{max(width, 0.75)}pt #{max(height, 0.75)}pt", margin: 0]

          HtmlTableValidator.with_layout_context(:surface, fn ->
            layout_document(styled_tree, opts, viewport)
          end)
        end
      end)

    case result do
      {:ok, _layout} = success ->
        success

      {:error, {reason, diagnostic}} ->
        {:error,
         {reason,
          Diagnostics.with_context(diagnostic, operation: :layout_viewport, module: __MODULE__)}}

      {:error, reason} ->
        Diagnostics.error(:layout, reason, "viewport requires a valid styled document tree",
          operation: :layout_viewport,
          module: __MODULE__
        )
    end
  end

  defp layout_document(styled_tree, opts, viewport) do
    NativeElixirPdfUtilities.Validators.FontValidator.with_budget(fn ->
      NativeElixirPdfUtilities.HtmlToPdf.Visibility.with_layout(fn ->
        NativeElixirPdfUtilities.HtmlToPdf.StickyGeometry.with_layout(fn ->
          NativeElixirPdfUtilities.HtmlToPdf.RenderCache.with_stylesheets(fn ->
            NativeElixirPdfUtilities.HtmlToPdf.CssBackground.with_layout(
              fn -> do_layout_document(styled_tree, opts, viewport) end,
              viewport
            )
          end)
        end)
      end)
    end)
  end

  defp do_layout_document(styled_tree, opts, viewport) do
    HtmlValidator.with_render_budget(fn ->
      case HtmlValidator.prepare_layout_input(styled_tree, opts) do
        {:ok, %{page_size: page_size, margins: margins}} ->
          styled_tree =
            if viewport == nil, do: PageGeometry.prepare_spread(styled_tree), else: styled_tree

          NativeElixirPdfUtilities.Validators.HtmlFormValidator.with_layout_mode(
            Keyword.get(
              opts,
              :forms,
              NativeElixirPdfUtilities.Validators.HtmlFormValidator.layout_mode()
            ),
            fn ->
              page_size = if viewport == nil, do: page_size, else: viewport

              {layout_page_size, margins} =
                case viewport != nil or :maps.get(:_css_pixel_viewport, styled_tree, false) do
                  true ->
                    {page_width, page_height} = page_size

                    content_width =
                      Float.ceil((page_width - margins.left - margins.right) / 0.75) * 0.75

                    margins = PageGeometry.snap_css_pixel_margins(margins)

                    {{content_width + margins.left + margins.right, page_height}, margins}

                  false ->
                    {page_size, margins}
                end

              capacity =
                if viewport == nil,
                  do: elem(layout_page_size, 1) - margins.top - margins.bottom

              NativeElixirPdfUtilities.HtmlToPdf.Hyphenator.with_fragmentainer(capacity, fn ->
                canvas =
                  case HtmlValidator.layout_canvas(styled_tree) do
                    {:ok, canvas} -> canvas
                    error -> throw({:render_resource_limit, error})
                  end

                canvas_area = %{
                  x: margins.left,
                  y: margins.bottom,
                  width: elem(page_size, 0) - margins.left - margins.right,
                  height: elem(page_size, 1) - margins.top - margins.bottom
                }

                canvas_bounds =
                  if NativeElixirPdfUtilities.HtmlToPdf.CssBackground.layered?(canvas.style),
                    do: canvas_area,
                    else: %{x: 0, y: 0, width: elem(page_size, 0), height: elem(page_size, 1)}

                canvas_boxes =
                  background_box(
                    canvas.style,
                    canvas_bounds.x,
                    canvas_bounds.y,
                    canvas_bounds.width,
                    canvas_bounds.height
                  )

                canvas_boxes =
                  if canvas_boxes != [] and Enum.any?(Map.values(margins), &(&1 > 0)),
                    do:
                      NativeElixirPdfUtilities.HtmlToPdf.DrawingGeometry.clip_boxes(
                        canvas_boxes,
                        canvas_area
                      ),
                    else: canvas_boxes

                canvas_boxes = Enum.map(canvas_boxes, &Map.put(&1, :position_anchor, :canvas))

                available_width = elem(layout_page_size, 0) - margins.left - margins.right

                root_style =
                  case NativeElixirPdfUtilities.Validators.CssLengthValidator.resolve_edges(
                         :maps.get(:document_root_sizing, styled_tree, nil) || %{},
                         available_width
                       ) do
                    {:ok, style} -> style
                    error -> throw({:render_resource_limit, error})
                  end

                root_margin = Map.get(root_style, :margin, edges(0.0))
                root_padding = Map.get(root_style, :padding, edges(0.0))
                root_border = Map.get(root_style, :border_widths, edges(0.0))

                root_style =
                  resolve_fit_content_style(
                    %{
                      style:
                        Map.merge(:maps.get(:calculation_context, root_style, %{}), root_style),
                      children: styled_tree.children
                    },
                    available_width
                  ).style

                root_width =
                  resolved_content_size(
                    root_style,
                    :width,
                    available_width,
                    max(
                      available_width - root_margin.left - root_margin.right -
                        horizontal_box_size(root_style),
                      0.0
                    )
                  )

                root_box_width = root_width + horizontal_box_size(root_style)

                styled_tree =
                  case styled_tree do
                    %{_named_regions: true} ->
                      case prepare_regions(styled_tree) do
                        {:ok, tree} -> tree
                        error -> throw({:render_resource_limit, error})
                      end

                    _ ->
                      styled_tree
                  end

                styled_tree =
                  styled_tree
                  |> attach_positioned_descendants()
                  |> collapse_child_margins(
                    nil,
                    if(deferred_box_edges?(styled_tree), do: root_width)
                  )

                root_box_x =
                  margins.left + root_margin.left +
                    NativeElixirPdfUtilities.Validators.CssSizingValidator.auto_margin_offset(
                      root_style,
                      :width,
                      available_width - root_margin.left - root_margin.right - root_box_width,
                      :flow
                    )

                root_box_top = elem(page_size, 1) - margins.top - root_margin.top
                root_content_x = root_box_x + root_padding.left + root_border.left
                root_content_top = root_box_top - root_padding.top - root_border.top

                root_height =
                  definite_content_height(
                    root_style,
                    root_width,
                    elem(page_size, 1) - margins.top - margins.bottom
                  )

                if root_query = :maps.get(:document_root_query, styled_tree, nil) do
                  zoom = :maps.get(:document_zoom, styled_tree, 1.0)

                  height =
                    root_height ||
                      NativeElixirPdfUtilities.Validators.CssContainmentValidator.intrinsic(
                        root_query,
                        :height
                      ) || 0.0

                  NativeElixirPdfUtilities.HtmlToPdf.ContainerQuery.measure(
                    root_query,
                    root_width / zoom,
                    height / zoom
                  )
                end

                root_layout_margins = %{
                  margins
                  | left: root_content_x,
                    right: elem(layout_page_size, 0) - root_content_x - root_width,
                    top: elem(page_size, 1) - root_content_top
                }

                children =
                  Enum.map(styled_tree.children, fn node ->
                    node = %{node | style: with_containing_axes(node.style, root_style)}

                    case node do
                      %{tag: "body", style: style} ->
                        style =
                          if(canvas.body_background_propagated,
                            do:
                              style
                              |> Map.put(:background_color, nil)
                              |> Map.put(:background_image, nil)
                              |> Map.delete(:background_images),
                            else: style
                          )
                          |> Map.put(
                            :_root_body_fragmentation,
                            :maps.get(:namespace, node, :html) == :html
                          )

                        style =
                          if :maps.get(:document_root_sizing, styled_tree, nil) != nil,
                            do: Map.put(style, :_containing_height, root_height),
                            else: style

                        %{node | style: style}

                      _ ->
                        node
                    end
                  end)

                positioned_children = :maps.get(:positioned_children, styled_tree, [])

                layout_blocks =
                  case styled_tree do
                    %{_line_grid_enabled: true, publishing_base_style: grid_style} ->
                      NativeElixirPdfUtilities.HtmlToPdf.LineRhythm.with_grid(
                        grid_style,
                        root_content_top,
                        fn ->
                          layout_blocks(children, layout_page_size, root_layout_margins)
                        end
                      )

                    _ ->
                      layout_blocks(children, layout_page_size, root_layout_margins)
                  end

                with {:ok, boxes, flow_bottom} <- layout_blocks,
                     {:ok, boxes} <-
                       layout_positioned_children(
                         positioned_children,
                         boxes,
                         %{
                           direction: :maps.get(:direction, root_style, :ltr),
                           writing_mode: :maps.get(:writing_mode, root_style, :horizontal_tb),
                           x: margins.left,
                           top: elem(page_size, 1) - margins.top,
                           width: elem(layout_page_size, 0) - margins.left - margins.right,
                           height: elem(page_size, 1) - margins.top - margins.bottom
                         },
                         :root
                       ),
                     false <- Enum.any?(boxes, &(Map.get(&1, :type) == :layout_error)),
                     boxes = paint_inline_background_images(boxes),
                     {:ok, boxes} <-
                       NativeElixirPdfUtilities.Validators.MathPaintValidator.prepare_flow_boxes(
                         boxes,
                         elem(page_size, 0),
                         elem(page_size, 1)
                       ) do
                  root_paint_height =
                    resolved_content_size(
                      root_style,
                      :height,
                      elem(page_size, 1) - margins.top - margins.bottom,
                      max(root_content_top - flow_bottom, 0.0)
                    ) + vertical_box_size(root_style)

                  root_boxes =
                    background_box(
                      root_style,
                      root_box_x,
                      root_box_top - root_paint_height,
                      root_box_width,
                      root_paint_height
                    )

                  root_targets = :maps.get(:link_document_targets, styled_tree, [])

                  root_content_boxes =
                    Enum.map(root_boxes, &Map.put(&1, :_stacking_root_background, true)) ++
                      group_math_glyphs(boxes)

                  {page_width, page_height} = layout_page_size

                  link_metadata =
                    Map.take(styled_tree, [:link_scope, :link_expected_targets, :page_spread])

                  link_metadata =
                    case root_targets do
                      [] ->
                        link_metadata

                      targets ->
                        Map.put(
                          link_metadata,
                          :link_document_targets,
                          Enum.map(
                            targets,
                            &Map.merge(&1, %{x: root_box_x, y: root_box_top})
                          )
                        )
                    end

                  {:ok,
                   Map.merge(
                     %{
                       type: :layout,
                       page_size: page_size,
                       margin: PageGeometry.compact_margins(margins),
                       margins: margins,
                       boxes: canvas_boxes ++ root_content_boxes,
                       content_width: page_width - margins.left - margins.right,
                       content_height:
                         max(
                           page_height - margins.top - margins.bottom,
                           page_height - margins.top - flow_bottom
                         )
                     },
                     link_metadata
                   )}
                else
                  true -> {:error, :invalid_layout}
                  {:error, reason} -> {:error, reason}
                end
              end)
            end
          )

        {:error, reason} ->
          {:error, reason}
      end
    end)
  catch
    {:render_resource_limit, {:error, _} = error} -> error
  end

  # Inline slice backgrounds use a single continuous source strip, even when
  # wrapping or a block descendant separates the actual painted fragments.
  # Prepare the strip once and project only intersecting tiles into each piece.
  defp paint_inline_background_images(boxes) do
    if Enum.any?(boxes, &(Map.has_key?(&1, :inline_background_image) or Map.has_key?(&1, :boxes))) do
      paint =
        boxes
        |> Enum.filter(
          &match?(%{type: :rect, role: :inline_background, inline_background_image: _}, &1)
        )
        |> Enum.group_by(& &1.inline_background_image.id)
        |> Enum.reduce(%{}, fn {_id, fragments}, paint ->
          first = hd(fragments)
          style = first.inline_background_image.style
          width = Enum.reduce(fragments, 0.0, &(&1.width + &2))
          HtmlValidator.check_render_resource(:max_numeric_magnitude, width, :layout)
          border = Map.get(style, :border_widths, edges(0.0))

          source_rect = %{
            type: :rect,
            x: 0.0,
            y: 0.0,
            width: width,
            height: first.height,
            border_radius: Map.get(style, :border_radius, 0.0),
            border_widths: border
          }

          tiles =
            cond do
              NativeElixirPdfUtilities.HtmlToPdf.CssBackground.layered?(style) ->
                NativeElixirPdfUtilities.HtmlToPdf.CssBackground.images(
                  style,
                  0.0,
                  0.0,
                  width,
                  first.height
                )

              Map.get(style, :background_image) != nil ->
                background_image_boxes(
                  style,
                  style.background_image,
                  0.0,
                  0.0,
                  width,
                  first.height,
                  border
                )

              true ->
                []
            end

          tiles =
            if Map.get(style, :border_image_source) != nil,
              do:
                tiles ++
                  NativeElixirPdfUtilities.HtmlToPdf.CssBorderImage.boxes(style, source_rect),
              else: tiles

          # Adjacent runs form one painted inline fragment. Clipping every word
          # independently creates raster seams and restarts the source pattern.
          bands =
            Enum.reduce(fragments, [], fn fragment, bands ->
              case bands do
                [[previous | _] = band | rest] ->
                  if approximately_equal?(previous.x + previous.width, fragment.x) and
                       approximately_equal?(previous.y, fragment.y) and
                       approximately_equal?(previous.height, fragment.height),
                     do: [[fragment | band] | rest],
                     else: [[fragment] | bands]

                [] ->
                  [[fragment]]
              end
            end)
            |> Enum.reverse()
            |> Enum.map(&Enum.reverse/1)

          {paint, _offset} =
            Enum.reduce(bands, {paint, 0.0}, fn band, {paint, offset} ->
              first = hd(band)
              band_width = Enum.reduce(band, 0.0, &(&1.width + &2))
              bounds = %{x: first.x, y: first.y, width: band_width, height: first.height}

              metadata =
                Map.drop(first, [
                  :type,
                  :x,
                  :y,
                  :width,
                  :height,
                  :fill_color,
                  :stroke_color,
                  :stroke_width,
                  :border_radius,
                  :clip,
                  :inline_background_image
                ])

              fragment_border = %{
                border
                | left: if(offset == 0, do: border.left, else: 0.0),
                  right:
                    if(approximately_equal?(offset + band_width, width),
                      do: border.right,
                      else: 0.0
                    )
              }

              plain =
                style
                |> Map.put(:background_image, nil)
                |> Map.delete(:background_images)
                |> Map.drop([:box_shadow, :outline_style, :border_image_source])
                |> Map.put(:border_widths, fragment_border)

              fill =
                background_box(
                  Map.put(plain, :border_widths, edges(0.0)),
                  first.x,
                  first.y,
                  band_width,
                  first.height
                )

              borders =
                background_box(
                  plain
                  |> Map.put(:background_color, nil)
                  |> then(fn plain ->
                    if Map.get(style, :border_image_source) != nil,
                      do: Map.put(plain, :border_widths, edges(0.0)),
                      else: plain
                  end),
                  first.x,
                  first.y,
                  band_width,
                  first.height
                )

              images =
                tiles
                |> shift_layout_boxes(first.x - offset, first.y)
                |> Enum.filter(fn tile ->
                  tile.x < first.x + band_width and tile.x + tile.width > first.x and
                    tile.y < first.y + first.height and tile.y + tile.height > first.y
                end)
                |> NativeElixirPdfUtilities.HtmlToPdf.DrawingGeometry.clip_boxes(bounds)

              host =
                Map.merge(source_rect, %{
                  x: first.x,
                  y: first.y,
                  width: band_width,
                  border_widths: fragment_border
                })

              {:ok, radii} =
                NativeElixirPdfUtilities.Validators.CssBorderRadiusValidator.used_radii(
                  style,
                  width,
                  first.height
                )

              radii =
                radii ||
                  Map.new(
                    [:top_left, :top_right, :bottom_left, :bottom_right],
                    &{&1,
                     {min(host.border_radius, host.height / 2),
                      min(host.border_radius, host.height / 2)}}
                  )

              radii =
                Map.new(radii, fn {corner, pair} ->
                  cut? =
                    (offset > 0 and corner in [:top_left, :bottom_left]) or
                      (not approximately_equal?(offset + band_width, width) and
                         corner in [:top_right, :bottom_right])

                  {corner, if(cut?, do: {0.0, 0.0}, else: pair)}
                end)

              curved? = Enum.any?(radii, fn {_corner, {x, y}} -> x > 0 and y > 0 end)
              host = if curved?, do: Map.put(host, :border_radii, radii), else: host

              artwork =
                Enum.map(fill ++ images ++ borders, fn box ->
                  if box.type == :rect and curved?,
                    do: box |> Map.put(:border_radii, radii) |> Map.put(:border_radius, 0.0),
                    else: box
                end)

              artwork =
                if NativeElixirPdfUtilities.HtmlToPdf.CssBoxPaint.present?(style),
                  do: NativeElixirPdfUtilities.HtmlToPdf.CssBoxPaint.boxes(style, host, artwork),
                  else: artwork

              prepared = Enum.map(artwork, &Map.merge(&1, metadata))

              prepared =
                case :maps.get(:clip, first, nil) do
                  nil ->
                    prepared

                  clip ->
                    NativeElixirPdfUtilities.HtmlToPdf.DrawingGeometry.clip_boxes(prepared, clip)
                end

              HtmlValidator.reserve_render_resource(:max_entries, length(images), :layout)

              paint =
                Enum.reduce(band, paint, fn fragment, paint ->
                  Map.put(
                    paint,
                    fragment.inline_background_image.fragment,
                    if(fragment == first, do: prepared, else: [])
                  )
                end)

              {paint, offset + band_width}
            end)

          paint
        end)

      Enum.flat_map(boxes, fn box ->
        case box do
          %{type: :rect, role: :inline_background, inline_background_image: %{fragment: fragment}} ->
            Map.fetch!(paint, fragment)

          %{boxes: children} ->
            [%{box | boxes: paint_inline_background_images(children)}]

          _ ->
            [box]
        end
      end)
    else
      boxes
    end
  end

  defp group_math_glyphs(boxes) do
    {groups, _seen} =
      boxes
      |> Enum.chunk_by(&Map.get(&1, :_math_group))
      |> Enum.map_reduce(MapSet.new(), fn boxes, seen ->
        case hd(boxes) do
          %{_math_group: group} = first ->
            bounds = Enum.map(boxes, &PageGeometry.box_vertical_bounds/1)
            top = Enum.max(Enum.map(bounds, &elem(&1, 0)))
            bottom = Enum.min(Enum.map(bounds, &elem(&1, 1)))

            source = :maps.get(:_math_actual_source, first, nil)

            actual =
              if is_binary(source) do
                if MapSet.member?(seen, group), do: "", else: source
              else
                # Pure Math glyphs carry the complete token's logical source.
                # Native fragments always retain their original binary node
                # source, including through fallback and inline splitting.
                first._math_actual_text
              end

            seen = if is_binary(source), do: MapSet.put(seen, group), else: seen

            {[
               first
               |> Map.drop([
                 :text,
                 :font_face,
                 :glyph_ids,
                 :math_source_fragments,
                 :native_glyph_runs,
                 :displayed_unicode,
                 :css_source_positioned,
                 :_math_group,
                 :_math_actual_source,
                 :link_destination,
                 :link_url
               ])
               |> Map.update(:html_targets, [], fn targets ->
                 Enum.map(targets, &%{&1 | dy: &1.dy + first.y - bottom})
               end)
               |> Map.merge(%{
                 type: :glyph_group,
                 actual_text: actual,
                 y: bottom,
                 height: top - bottom,
                 boxes: Enum.map(boxes, &Map.delete(&1, :_math_group))
               })
             ], seen}

          _ ->
            {boxes, seen}
        end
      end)

    Enum.flat_map(groups, & &1)
  end

  @doc """
  Measures an already styled child in its existing issued document context.

  Returns intrinsic widths, layout/ink extents and ordered native paint boxes in
  points relative to the alphabetic baseline, positive y upwards. Forced breaks,
  links, images, decorations and form metadata retain their native representation.
  No parsing, font registration, resource-context creation, pagination or implicit
  viewport clipping occurs. Atomic elements retain their existing baseline rules.
  Prepared MathML retains its preferred widths independently of actual advance
  and paint geometry.
  Ordinary block boxes use their allocated containing width, while their
  preferred widths use the shared CSS intrinsic and min/max sizing rules with
  an indefinite percentage basis. Authored box sizing applies to both axes.
  `first_alphabetic_baseline` records the first content baseline relative to the
  atomic alphabetic baseline, for MathML Core block-box composition.
  `typographic_width` records the unpositioned final line endpoint: occupied
  predecessor fragments followed by the final fragment's actual advance.
  Relative offsets and transforms affect paint, independently of this extent.
  The optional `:formatting_context` is `:flow` by default. `:math`, `:flex`
  and `:grid` use CSS's block-container box for authored inline flow items;
  the source node and its computed display remain unchanged.
  """
  @spec measure_child(term(), term(), term()) ::
          {:ok, map()} | {:error, {atom(), NativeElixirPdfUtilities.Diagnostics.diagnostic()}}
  def measure_child(node, context, constraints \\ %{}) do
    LineClamp.suspend(fn -> do_measure_child(node, context, constraints) end)
  end

  defp do_measure_child(node, context, constraints) do
    try do
      HtmlTableValidator.with_layout_context(:surface, fn ->
        with {:ok, request} <- HtmlValidator.prepare_measured_child(node, context, constraints) do
          ResourceContext.with_document(context, fn ->
            Font.with_measurement_cache(fn ->
              node =
                case request.node do
                  %{type: :text, style: style} = text ->
                    %{
                      type: :element,
                      tag: "span",
                      style: Map.put(style, :display, :inline),
                      children: [text]
                    }

                  element ->
                    element
                end

              {children, positioned} =
                collect_positioned_children(
                  :maps.get(:children, node, []),
                  [],
                  :maps.get(:display, node.style, nil) in [
                    :flex,
                    :inline_flex,
                    :grid,
                    :inline_grid
                  ],
                  node.style
                )

              node =
                node
                |> Map.put(:children, children)
                |> maybe_attach_positioned_children(positioned)

              deferred =
                if positioned == [] or
                     CssStackingValidator.containing_block?(node.style, :absolute),
                   do: [],
                   else: positioned

              tree = %{type: :document, children: [node]}

              with {:ok, %{children: [node]}} <-
                     NativeElixirPdfUtilities.HtmlToPdf.FontFallback.resolve(
                       tree,
                       request.unsupported_glyphs
                     ) do
                with {:ok, measured} <- measure_prepared_child(%{request | node: node}),
                     do: {:ok, Map.put(measured, :positioned_nodes, deferred)}
              end
            end)
          end)
        end
      end)
    catch
      {:render_resource_limit, error} -> error
      {:font_resource_limit, error} -> error
    end
  end

  @doc "Paints canonically validated closed editor text using the ordinary inline line, glyph and clipping geometry."
  @spec paint_source_editor([map()], map(), map()) :: {:ok, map()} | {:error, {atom(), map()}}
  def paint_source_editor(nodes, style, editor) do
    with {:ok, editor} <-
           NativeElixirPdfUtilities.Validators.FormAppearanceValidator.prepare_paint(
             nodes,
             style,
             editor
           ),
         {:ok, runs} <- inline_runs(nodes, style),
         {boxes, _height} =
           inline_text_boxes(runs, style, editor.x, editor.top, editor.clip.width, %{}),
         boxes =
           Enum.filter(boxes, fn box ->
             {top, bottom} = PageGeometry.box_vertical_bounds(box)
             top > editor.clip.y and bottom < editor.clip.y + editor.clip.height
           end),
         boxes = Enum.map(boxes, &Map.put(&1, :clip, editor.clip)),
         frame = %{size: editor.size, boxes: boxes},
         frame =
           if(
             editor.origin.x == 0 and editor.origin.y == 0 and
               {editor.origin.width, editor.origin.height} == editor.size,
             do: frame,
             else: Map.put(frame, :paint_frame, editor.origin)
           ),
         {:ok, _} <-
           NativeElixirPdfUtilities.Validators.WriterValidator.prepare_appearances([frame], 1) do
      {:ok, frame}
    end
  end

  # The same inline run, intrinsic sizing, atomic baseline and paint helpers are
  # used by ordinary document flow. Only the final coordinate origin changes.
  defp measure_prepared_child(request) do
    node = request.node
    style = node.style

    ordinary_box? =
      request.used_display in [:block, :inline_block] and Map.has_key?(node, :children) and
        not Enum.any?(
          [
            :_math_box,
            :_ruby_box,
            :svg_scene,
            :svg_image,
            :image,
            :embedded_document,
            :form_kind
          ],
          &Map.has_key?(style, &1)
        ) and not :maps.get(:_fieldset, style, false)

    neutral_style =
      style
      |> Map.put(:display, :block)
      |> Map.put(:text_align, :left)
      |> Map.put(:_inline_available_height, request.available_height)

    node =
      if style.display == :image and :maps.get(:image_display, style, nil) == :block,
        do: %{node | style: Map.put(style, :image_display, :inline)},
        else: node

    node =
      if ordinary_box? and style.display == :block and request.available_width != nil do
        margin = Map.get(style, :margin, edges(0.0))

        available =
          max(
            request.available_width - horizontal_box_size(style) - margin.left - margin.right,
            0.0
          )

        content_width = resolved_content_size(style, :width, request.available_width, available)

        used_width =
          if :maps.get(:box_sizing, style, :content_box) == :border_box,
            do: content_width + horizontal_box_size(style),
            else: content_width

        %{node | style: Map.put(style, :width, used_width)}
      else
        node
      end

    node =
      if request.atomic do
        display =
          case request.used_display do
            :block -> :inline_block
            :flex -> :inline_flex
            :grid -> :inline_grid
            other -> other
          end

        %{node | style: Map.put(node.style, :display, display)}
      else
        node
      end

    with {:ok, runs} <- inline_runs([node], neutral_style) do
      maximum =
        runs
        |> inline_lines(nil, false)
        |> Enum.reject(&(&1 == []))
        |> Enum.map(&inline_line_width(&1, request.available_width))
        |> Enum.max(fn -> 0.0 end)

      minimum = inline_minimum_content_width(runs)

      # An atomic wrapper has one advance, but its ordinary children still have
      # independent preferred widths. Reuse the existing CSS intrinsic sizing
      # and box constraint rules with an indefinite percentage basis.
      {minimum, maximum} =
        if ordinary_box? do
          margin = Map.get(style, :margin, edges(0.0))
          edges_width = horizontal_box_size(style) + margin.left + margin.right
          minimum = intrinsic_content_width(node.children, style, :min)
          maximum = intrinsic_content_width(node.children, style, :max)

          {resolved_content_size(style, :width, nil, minimum) + edges_width,
           resolved_content_size(style, :width, nil, maximum) + edges_width}
        else
          {minimum, maximum}
        end

      width =
        if request.available_width == nil,
          do: maximum,
          else: min(maximum, request.available_width)

      # The measured MathML box keeps preferred operator widths independently
      # of its selected glyph advances. This adapter reports those intrinsic
      # widths without changing the atomic width, baseline or drawing items.
      {minimum, maximum} =
        case node.style do
          %{_math_box: measured} ->
            {minimum + measured.min_content_width - measured.width,
             maximum + measured.max_content_width - measured.width}

          _ ->
            {minimum, maximum}
        end

      {boxes, baseline, first_baseline, height, layout_width, typographic_width} =
        case runs do
          [%{type: type} = run] when type in [:inline_block, :inline_image] ->
            [[run]] = inline_lines([run], request.available_width)

            run =
              if :maps.get(:display, run.style, nil) in [:inline_flex, :inline_grid],
                do: measure_inline_block(run, request.available_width),
                else: run

            margin = Map.get(run.style, :margin, edges(0.0))
            baseline = run._inline_baseline_depth + margin.top

            height =
              run._inline_content_height + vertical_box_size(run.style) + margin.top +
                margin.bottom

            metadata = %{line_baseline_depth: baseline, line_box_height: height}

            first =
              baseline -
                (Map.get(run, :_inline_first_baseline_depth, run._inline_baseline_depth) +
                   margin.top)

            actual_width = inline_run_width(run, request.available_width)

            {inline_run_boxes(run, 0.0, baseline, 0.0, actual_width, metadata), baseline, first,
             height, actual_width, actual_width}

          _ ->
            lines =
              if runs == [],
                do: [],
                else: inline_lines(runs, if(request.available_width == nil, do: nil, else: width))

            baseline =
              case lines do
                [] -> 0.0
                _ -> inline_line_baseline_depth(List.first(lines), neutral_style)
              end

            {boxes, height} =
              inline_text_boxes(runs, neutral_style, 0.0, baseline, width, %{}, lines)

            actual_width =
              lines |> Enum.map(&inline_line_width(&1, width)) |> Enum.max(fn -> 0.0 end)

            typographic_width =
              lines
              |> Enum.map(fn line ->
                {predecessors, last} = Enum.split(line, -1)

                Enum.reduce(predecessors, 0.0, fn run, cursor ->
                  cursor + inline_fragment_advance(run, width)
                end) +
                  case last do
                    [run] -> inline_run_width(run, width)
                    [] -> 0.0
                  end
              end)
              |> Enum.max(fn -> 0.0 end)

            {boxes, baseline, 0.0, height, actual_width, typographic_width}
        end

      # Atomic children use the same source-relative positioning as line flow.
      boxes =
        boxes
        |> position_inline_contexts(layout_width)
        |> paint_inline_background_images()
        |> group_math_glyphs()

      with :ok <- HtmlValidator.validate_measured_child_paint(boxes, node),
           {:ok, bounds} <- measured_child_ink_bounds(boxes) do
        forced_breaks =
          runs
          |> Enum.with_index()
          |> Enum.flat_map(fn {run, index} ->
            if is_binary(:maps.get(:text, run, nil)) and String.contains?(run.text, "\n"),
              do: [%{kind: :forced_break, index: index}],
              else: []
          end)

        {:ok,
         %{
           width: layout_width,
           typographic_width: typographic_width,
           min_content_width: minimum,
           max_content_width: maximum,
           ascent: baseline,
           descent: height - baseline,
           alphabetic_baseline: 0.0,
           first_alphabetic_baseline: first_baseline,
           ink_ascent: Enum.max(Enum.map(bounds, &elem(&1, 0)), fn -> 0.0 end),
           ink_descent: Enum.max(Enum.map(bounds, &(-elem(&1, 1))), fn -> 0.0 end),
           boxes: boxes,
           forced_breaks: forced_breaks
         }}
      end
    else
      {:error, :invalid_layout} ->
        # Plain inline boxes containing block descendants use the ordinary
        # anonymous-flow splitter, inside a measurement-only atomic wrapper.
        wrapper_style =
          neutral_style
          |> Map.put(:display, :inline_block)
          |> Map.drop([:width, :height, :min_width, :max_width, :min_height, :max_height])

        wrapper = %{type: :element, tag: "span", style: wrapper_style, children: [node]}

        with {:ok, child} <-
               measure_prepared_child(%{
                 request
                 | node: wrapper,
                   atomic: true,
                   used_display: :inline_block
               }) do
          first = child.first_alphabetic_baseline

          {:ok,
           %{
             child
             | ascent: child.ascent - first,
               descent: child.descent + first,
               ink_ascent: child.ink_ascent - first,
               ink_descent: child.ink_descent + first,
               boxes: shift_layout_boxes(child.boxes, 0.0, -first),
               first_alphabetic_baseline: 0.0
           }}
        end
    end
  end

  # Font outlines provide text ink; ordinary page geometry deliberately uses
  # line boxes instead. Native groups keep their existing local transforms/clips.
  defp measured_child_ink_bounds(boxes) do
    with {:ok, rectangles} <-
           NativeElixirPdfUtilities.HtmlToPdf.DrawingGeometry.ink_rectangles(boxes),
         do: {:ok, Enum.map(rectangles, fn {_left, bottom, _right, top} -> {top, bottom} end)}
  end

  defp deferred_box_edges?(node) do
    match?(%{style: %{_calculated_edges: true}}, node) or
      Enum.any?(:maps.get(:children, node, []), &deferred_box_edges?/1)
  end

  defp collapse_child_margins(node, parent_display, available_width) do
    case node do
      %{children: children} ->
        style = :maps.get(:style, node, %{})

        style =
          if match?(%{_calculated_edges: true}, style) do
            case NativeElixirPdfUtilities.Validators.CssLengthValidator.resolve_edges(
                   style,
                   available_width
                 ) do
              {:ok, style} -> style
              error -> throw({:render_resource_limit, error})
            end
          else
            style
          end

        style =
          if available_width != nil and Map.has_key?(node, :style),
            do: resolve_fit_content_style(%{node | style: style}, available_width).style,
            else: style

        display = :maps.get(:display, style, nil)

        # Item, cell and atomic content widths can change after intrinsic measurement.
        # Retain their original children so percentages and margin collapse can be
        # recomputed together when that formatting owner allocates its content box.
        style =
          if available_width != nil and
               (parent_display in [:flex, :inline_flex, :grid, :inline_grid] or
                  display in [:table_cell, :inline_block, :inline_flex, :inline_grid]) and
               Enum.any?(children, &deferred_box_edges?/1),
             do: Map.put(style, :_percentage_edge_children, children),
             else: style

        width =
          if available_width != nil and Map.has_key?(node, :style),
            do:
              resolved_content_size(
                style,
                :width,
                available_width,
                max(
                  available_width - horizontal_box_size(style) -
                    Map.get(:maps.get(:margin, style, %{}), :left, 0) -
                    Map.get(:maps.get(:margin, style, %{}), :right, 0),
                  0
                )
              ),
            else: available_width

        node = %{node | children: Enum.map(children, &collapse_child_margins(&1, display, width))}
        node = if Map.has_key?(node, :style), do: %{node | style: style}, else: node

        case node do
          %{style: %{display: display} = style}
          when display in [:block, :list_item] ->
            padding = Map.get(style, :padding, edges(0.0))
            borders = Map.get(style, :border_widths, edges(0.0))

            independent? =
              :maps.get(:position, style, :static) in [:absolute, :fixed] or
                :maps.get(:_flow_root, style, false) or
                ((is_map_key(style, :contain) or is_map_key(style, :content_visibility)) and
                   NativeElixirPdfUtilities.Validators.CssContainmentValidator.independent?(style)) or
                parent_display in [:flex, :inline_flex, :grid, :inline_grid] or
                NativeElixirPdfUtilities.Validators.CssOverflowValidator.independent?(style) or
                :maps.get(:_fieldset, style, false) or Map.has_key?(style, :embedded_document) or
                Map.has_key?(style, :svg_scene) or Map.has_key?(style, :_math_box) or
                Map.has_key?(style, :_ruby_box) or :maps.get(:tag, node, nil) == "legend"

            if independent? do
              node
            else
              through? =
                :maps.get(:height, style, nil) in [nil, :auto, 0, 0.0] and
                  :maps.get(:aspect_ratio, style, nil) in [nil, :auto] and
                  :maps.get(:min_height, style, 0.0) in [nil, 0, 0.0] and
                  Enum.all?([:top, :bottom], fn edge ->
                    Map.fetch!(padding, edge) == 0 and Map.fetch!(borders, edge) == 0
                  end) and
                  Enum.all?(node.children, fn child ->
                    case child do
                      %{style: %{display: :none}} ->
                        true

                      %{style: %{position: position}} when position in [:absolute, :fixed] ->
                        true

                      %{style: %{_collapses_through: true}} ->
                        true

                      %{style: %{display: :inline}, children: children} ->
                        not elem(margin_edge_blocks(children, :top, []), 1)

                      %{type: :text, text: text, style: text_style} ->
                        not line_forming_text?(text, text_style)

                      _ ->
                        false
                    end
                  end)

              node =
                Enum.reduce([:top, :bottom], node, fn edge, node ->
                  height_allows? =
                    (edge == :top and
                       :maps.get(:break_before, style, :auto) not in [:page, :always]) or
                      (edge == :bottom and :maps.get(:height, style, nil) in [nil, :auto] and
                         :maps.get(:min_height, style, 0.0) in [nil, 0, 0.0])

                  if Map.fetch!(padding, edge) == 0 and Map.fetch!(borders, edge) == 0 and
                       height_allows? do
                    Enum.reduce(
                      elem(margin_edge_blocks(node.children, edge, []), 0),
                      node,
                      fn {child, path}, node ->
                        strut =
                          MarginGeometry.join(
                            MarginGeometry.edge(node.style, edge),
                            MarginGeometry.edge(child.style, edge)
                          )

                        {strut, child_style} =
                          if :maps.get(:_collapses_through, child.style, false) do
                            other = if edge == :top, do: :bottom, else: :top

                            {MarginGeometry.join(strut, MarginGeometry.edge(child.style, other)),
                             MarginGeometry.put_edge(child.style, other, 0.0)}
                          else
                            {strut, child.style}
                          end

                        child = %{child | style: MarginGeometry.put_edge(child_style, edge, 0.0)}

                        accesses =
                          Enum.flat_map(path, fn index ->
                            [Access.key(:children), Access.at(index)]
                          end)

                        node = put_in(node, accesses, child)
                        %{node | style: MarginGeometry.put_edge(node.style, edge, strut)}
                      end
                    )
                  else
                    node
                  end
                end)

              if through? do
                strut =
                  MarginGeometry.join(
                    MarginGeometry.edge(node.style, :top),
                    MarginGeometry.edge(node.style, :bottom)
                  )

                %{
                  node
                  | style:
                      node.style
                      |> MarginGeometry.put_edge(:top, strut)
                      |> MarginGeometry.put_edge(:bottom, 0.0)
                      |> Map.put(:_collapses_through, true)
                }
              else
                node
              end
            end

          _ ->
            node
        end

      _ ->
        node
    end
  end

  defp used_edge_children(children, style, width) do
    case Map.fetch(style, :_percentage_edge_children) do
      {:ok, originals} -> Enum.map(originals, &collapse_child_margins(&1, style.display, width))
      :error -> children
    end
  end

  defp margin_edge_blocks(children, edge, path) do
    indexed = Enum.with_index(children)
    candidates = if edge == :top, do: indexed, else: Enum.reverse(indexed)

    Enum.reduce_while(candidates, {[], false}, fn {child, index}, {blocks, _} ->
      child_path = path ++ [index]

      case child do
        %{type: :text, text: text, style: style} ->
          if line_forming_text?(text, style),
            do: {:halt, {blocks, true}},
            else: {:cont, {blocks, false}}

        %{style: %{display: :none}} ->
          {:cont, {blocks, false}}

        %{style: %{position: position}} when position in [:absolute, :fixed] ->
          {:cont, {blocks, false}}

        %{style: %{display: :inline} = style, children: nested} ->
          if :maps.get(:position, style, :static) == :static do
            {found, blocked?} = margin_edge_blocks(nested, edge, child_path)

            if blocked?,
              do: {:halt, {blocks ++ found, true}},
              else: {:cont, {blocks ++ found, false}}
          else
            {:halt, {blocks, true}}
          end

        %{style: %{display: display} = style}
        when display in [:block, :list_item, :list, :grid, :flex] ->
          blocks = blocks ++ [{child, child_path}]

          if :maps.get(:_collapses_through, style, false),
            do: {:cont, {blocks, false}},
            else: {:halt, {blocks, true}}

        _ ->
          {:halt, {blocks, true}}
      end
    end)
  end

  defp attach_positioned_descendants(%{type: :document, children: children} = document) do
    {children, positioned_children} = collect_positioned_children(children)

    document
    |> Map.put(:children, children)
    |> Map.put(:positioned_children, positioned_children)
  end

  @doc false
  @spec collect_positioned_children([map()]) :: {[map()], [map()]}
  def collect_positioned_children(children) do
    collect_positioned_children(children, [], false, %{})
  end

  defp collect_positioned_children(children, source_order, flex_grid_items?, parent_style) do
    case children do
      [] ->
        {[], []}

      [%{type: :text}] ->
        {children, []}

      _ ->
        children =
          children
          |> NativeElixirPdfUtilities.Validators.CssDisplayValidator.prepare_children(
            parent_style
          )
          |> HtmlTableValidator.prepare_anonymous_children(parent_style)

        {normal, positioned, _index} =
          Enum.reduce(children, {[], [], 0}, fn child, {normal, positioned, index} ->
            {normal, positioned} =
              case child do
                %{type: :element, style: %{display: :none}} ->
                  {[child | normal], positioned}

                %{type: :element, style: %{display: :soft_break}} ->
                  {[child | normal], positioned}

                %{type: :element, children: nested_children, style: style} = element ->
                  child_order = [index | source_order]

                  item_context? = flex_grid_items? and is_integer(:maps.get(:z_index, style, nil))

                  style = if item_context?, do: Map.put(style, :_stacking_item, true), else: style

                  {context?, absolute_containing?, fixed_containing?} =
                    CssStackingValidator.geometry(style)

                  positioned? = context? or absolute_containing?

                  style =
                    if positioned? or item_context?,
                      do:
                        Map.put(
                          style,
                          :_stacking_order,
                          :maps.get(:_stacking_order, style, nil) || Enum.reverse(child_order)
                        ),
                      else: style

                  style =
                    if is_map_key(style, :_anchor_tree_scope),
                      do: Map.put(style, :_anchor_source_order, Enum.reverse(child_order)),
                      else: style

                  element = %{element | style: style}

                  {nested_children, nested_positioned} =
                    collect_positioned_children(
                      nested_children,
                      child_order,
                      style.display in [:flex, :inline_flex, :grid, :inline_grid],
                      if(:maps.get(:tag, element, nil) == "ruby",
                        do: Map.put(style, :_display_role, :ruby),
                        else: style
                      )
                    )

                  if nested_positioned == [] and not absolute_containing? and not context? do
                    {[%{element | children: nested_children} | normal], positioned}
                  else
                    # Flex, grid and table children use their container's static position,
                    # rather than participating in an ordinary block or inline flow.
                    nested_children =
                      if style.display in [
                           :flex,
                           :inline_flex,
                           :grid,
                           :inline_grid,
                           :table,
                           :table_row,
                           :table_row_group,
                           :table_header_group,
                           :table_footer_group
                         ] do
                        Enum.reject(
                          nested_children,
                          &(Map.get(&1, :tag) == "::static-position-anchor")
                        )
                      else
                        nested_children
                      end

                    # A relative/absolute ancestor captures absolute descendants only.
                    # A transform establishes the fixed containing block as in CSS.
                    {fixed_children, nested_positioned} =
                      if not fixed_containing?,
                        do:
                          Enum.split_with(
                            nested_positioned,
                            &(Map.get(&1.style, :position) == :fixed)
                          ),
                        else: {[], nested_positioned}

                    # Static flex/grid items create paint contexts without becoming
                    # containing blocks. Hoisted descendants retain that ancestry.
                    fixed_children =
                      if context?,
                        do: inherit_stacking_context(fixed_children, style),
                        else: fixed_children

                    nested_positioned =
                      if context? and not absolute_containing?,
                        do: inherit_stacking_context(nested_positioned, style),
                        else: nested_positioned

                    inherited_positioned = Enum.reverse(fixed_children, positioned)

                    element =
                      element
                      |> Map.put(:children, nested_children)
                      |> maybe_attach_positioned_children(nested_positioned, absolute_containing?)

                    case :maps.get(:position, style, :static) do
                      position when position in [:absolute, :fixed] ->
                        offsets = Map.get(style, :offsets, edges(:auto))

                        needs_static_position =
                          (offsets.left == :auto and offsets.right == :auto) or
                            (offsets.top == :auto and offsets.bottom == :auto)

                        if position == :absolute and
                             (:maps.get(:_dialog, style, false) or needs_static_position) do
                          anchor = make_ref()

                          marker = %{
                            type: :element,
                            tag:
                              if(:maps.get(:_dialog, style, false),
                                do: "::dialog-anchor",
                                else: "::static-position-anchor"
                              ),
                            children: [],
                            style: %{
                              display:
                                if(:maps.get(:_dialog, style, false), do: :block, else: :inline),
                              _static_position_block: not inline_flow_child?(element),
                              _static_position_anchor: anchor
                            }
                          }

                          {[marker | normal],
                           Enum.reverse(fixed_children, [
                             Map.put(element, :_static_position_anchor, anchor) | positioned
                           ])}
                        else
                          {normal, Enum.reverse(fixed_children, [element | positioned])}
                        end

                      position when position in [:relative, :sticky] ->
                        {[element | normal], inherited_positioned}

                      _ ->
                        if absolute_containing?,
                          do: {[element | normal], inherited_positioned},
                          else:
                            {[element | normal],
                             Enum.reverse(nested_positioned, inherited_positioned)}
                    end
                  end

                child ->
                  {[child | normal], positioned}
              end

            {normal, positioned, index + 1}
          end)

        {Enum.reverse(normal), Enum.reverse(positioned)}
    end
  end

  defp inherit_stacking_context(elements, style) do
    entry =
      {style._stacking_order,
       NativeElixirPdfUtilities.Validators.CssStackingValidator.level(style)}

    Enum.map(elements, fn element ->
      contexts = :maps.get(:_stacking_contexts, element.style, [])
      contexts = if List.first(contexts) == entry, do: contexts, else: [entry | contexts]

      inherited =
        if NativeElixirPdfUtilities.Validators.CssCompositingValidator.group?(style) do
          scope = %{
            id: style._stacking_order,
            opacity: Map.get(style, :opacity, 1.0),
            mix_blend_mode: Map.get(style, :mix_blend_mode, :Normal)
          }

          [scope | Map.get(element.style, :_css_compositing_contexts, [])]
        else
          Map.get(element.style, :_css_compositing_contexts, [])
        end

      element_style = Map.put(element.style, :_stacking_contexts, contexts)

      element_style =
        if inherited == [],
          do: element_style,
          else: Map.put(element_style, :_css_compositing_contexts, inherited)

      %{element | style: element_style}
    end)
  end

  defp maybe_attach_positioned_children(element, positioned_children, containing? \\ nil) do
    containing? =
      if containing? == nil and positioned_children != [],
        do: CssStackingValidator.containing_block?(element.style, :absolute),
        else: containing?

    if containing?, do: Map.put(element, :positioned_children, positioned_children), else: element
  end

  @spec layout_blocks([term()], {number(), number()}, PageGeometry.margins()) ::
          {:ok, [box()], number()} | {:error, :invalid_layout}
  defp layout_blocks(children, page_size, margins) do
    NativeElixirPdfUtilities.HtmlToPdf.ColumnLayout.with_page(children, page_size, margins, fn ->
      FloatLayout.with_context(fn ->
        case layout_root_blocks(children, page_size, margins) do
          {:ok, boxes, next_y} -> {:ok, boxes, FloatLayout.bottom(next_y)}
          error -> error
        end
      end)
    end)
  end

  defp layout_root_blocks(children, page_size, margins) do
    NativeElixirPdfUtilities.HtmlToPdf.WritingModeLayout.with_viewport(page_size, fn ->
      {page_width, page_height} = page_size

      result =
        Enum.reduce_while(children, {:ok, [], page_height - margins.top, nil}, fn child,
                                                                                  {:ok, boxes, y,
                                                                                   exclusion} ->
          {child_style, y} =
            NativeElixirPdfUtilities.HtmlToPdf.InitialLetter.flow_context(
              child.style,
              exclusion,
              y
            )

          child = %{child | style: child_style}

          result =
            if Map.has_key?(child.style, :_frameset) and child.style.display != :none do
              height = page_height - margins.top - margins.bottom

              with {:ok, group} <-
                     NativeElixirPdfUtilities.HtmlToPdf.Frameset.layout(
                       child,
                       page_width - margins.left - margins.right,
                       height
                     ) do
                group =
                  group
                  |> Map.put(:x, margins.left)
                  |> Map.put(:y, y - height)
                  |> Map.put(:transform, {1, 0, 0, 1, margins.left, y - height})

                {:ok, [group], y - height}
              end
            else
              NativeElixirPdfUtilities.HtmlToPdf.ColumnLayout.with_prefix(
                boxes,
                fn ->
                  layout_block(child, margins.left, y, page_width - margins.left - margins.right)
                end,
                true
              )
            end

          case result do
            {:ok, block_boxes, next_y} ->
              exclusion =
                NativeElixirPdfUtilities.HtmlToPdf.InitialLetter.following_exclusion(
                  block_boxes,
                  next_y,
                  exclusion
                )

              {:cont, {:ok, Enum.reverse(block_boxes, boxes), next_y, exclusion}}

            {:error, reason} ->
              {:halt, {:error, reason}}
          end
        end)

      case result do
        {:ok, boxes, y, exclusion} ->
          {:ok, Enum.reverse(boxes), if(exclusion == nil, do: y, else: min(y, exclusion.bottom))}

        {:error, reason} ->
          {:error, reason}
      end
    end)
  end

  @spec layout_block(term(), number(), number(), number()) ::
          {:ok, [box()], number()} | {:error, :invalid_layout}
  defp layout_block(block, x, y, width) do
    render =
      case block.style do
        %{box_snap: policy}
        when policy in [:block_start, :block_end, :center, :baseline, :last_baseline] ->
          &place_snapped_block/4

        _ ->
          &place_block/4
      end

    FloatLayout.layout(block, x, y, width, render, fn node, available ->
      case node.style do
        %{display: :image} ->
          {width, _height} = image_content_size(node.style, available, nil)
          {width, width}

        _ ->
          {intrinsic_content_width(node.children, node.style, :min),
           intrinsic_content_width(node.children, node.style, :max)}
      end
    end)
  end

  defp place_snapped_block(block, x, y, width) do
    with {:ok, boxes, next_y} <- place_block(block, x, y, width) do
      shift =
        NativeElixirPdfUtilities.HtmlToPdf.LineRhythm.box_shift(
          block.style.box_snap,
          y,
          next_y,
          boxes
        )

      {:ok, shift_layout_boxes(boxes, 0.0, -shift), next_y - shift}
    end
  end

  defp place_block(block, x, y, width) do
    block = resolve_fit_content_style(block, width)

    case do_layout_block(block, x, y, width) do
      {:ok, boxes, next_y} ->
        style = block.style
        margin = Map.get(style, :margin, edges(0.0))

        boxes =
          if style.display == :none,
            do: boxes,
            else: attach_html_target(style, boxes, x + margin.left, y - margin.top)

        used_bounds =
          case :maps.get(:_measure_table_reference, style, nil) do
            reference when is_reference(reference) ->
              Enum.find_value(boxes, fn box ->
                if :maps.get(:table_measurement, box, nil) == reference do
                  {measured_width, measured_height} = box.table_measured_size

                  %{
                    x: box.x,
                    top: box.y + measured_height,
                    width: measured_width,
                    height: measured_height
                  }
                end
              end)

            _ ->
              nil
          end

        used_bounds =
          used_bounds || Enum.find_value(boxes, &Map.get(&1, :css_transform_border_box))

        case position_container_contents(block, boxes, next_y, x, y, width, used_bounds) do
          {:ok, positioned_boxes, next_y} ->
            positioned_boxes =
              case style do
                %{anchor_scope: _} ->
                  NativeElixirPdfUtilities.HtmlToPdf.AnchorLayout.mark_scope(
                    style,
                    positioned_boxes,
                    x,
                    y
                  )

                _ ->
                  positioned_boxes
              end

            with {:ok, positioned_boxes} <-
                   CssTransformValidator.attach_scope(style, positioned_boxes) do
              positioned_boxes =
                if :maps.get(:position, style, :static) == :sticky do
                  NativeElixirPdfUtilities.HtmlToPdf.StickyGeometry.attach(
                    positioned_boxes,
                    style,
                    used_bounds
                  )
                else
                  positioned_boxes
                end

              {:ok,
               NativeElixirPdfUtilities.HtmlToPdf.Stacking.attach(
                 attach_outline_anchor(block, positioned_boxes),
                 style
               ), next_y}
            end

          {:error, reason} ->
            {:error, reason}
        end

      {:error, reason} ->
        {:error, reason}
    end
  end

  # Offsets travel with the existing box through relative movement and pagination.
  # An empty element contributes a non-painting, zero-height flow marker.
  @doc false
  @spec attach_html_target(map(), [map()], number(), number()) :: [map()]
  def attach_html_target(style, boxes, x, top) do
    boxes =
      case style do
        %{margin_break: _} ->
          attach_fragment_edges(style, boxes)

        %{break_before: value} when value in [:avoid, :avoid_page, :avoid_column] ->
          attach_fragment_edges(style, boxes)

        %{break_after: value} when value in [:avoid, :avoid_page, :avoid_column] ->
          attach_fragment_edges(style, boxes)

        _ ->
          boxes
      end

    boxes =
      case :maps.get(:publishing_anchor, style, nil) do
        nil ->
          boxes

        id ->
          {breaks, content} = Enum.split_while(boxes, &(Map.get(&1, :type) == :page_break))

          content =
            if content == [],
              do: [
                %{
                  type: :flow_marker,
                  x: x,
                  y: top,
                  width: 0.0,
                  height: 0.0,
                  flow_id: {:publishing, id}
                }
              ],
              else: content

          [first | rest] = content
          breaks ++ [Map.update(first, :publishing_targets, [id], &[id | &1]) | rest]
      end

    case :maps.get(:html_target, style, nil) do
      nil ->
        boxes

      identity ->
        if Enum.any?(boxes, fn box ->
             Enum.any?(:maps.get(:html_targets, box, []), &(&1.identity == identity))
           end) do
          boxes
        else
          {breaks, content} = Enum.split_while(boxes, &(Map.get(&1, :type) == :page_break))

          content =
            case content do
              [] ->
                [
                  %{
                    type: HtmlValidator.reserve_layout_box(:flow_marker),
                    x: x,
                    y: top,
                    width: 0.0,
                    height: 0.0,
                    flow_id: {:html_target, identity}
                  }
                ]

              content ->
                content
            end

          [first | rest] = content
          target = %{identity: identity, dx: x - first.x, dy: top - first.y}
          breaks ++ [Map.update(first, :html_targets, [target], &[target | &1]) | rest]
        end
    end
  end

  defp attach_fragment_edges(style, boxes) do
    sources =
      boxes
      |> Enum.with_index()
      |> Enum.filter(fn {box, _} ->
        box.type in [:text, :image, :drawing_group, :glyph_group, :flow_marker] and
          not Map.get(box, :out_of_flow, false)
      end)

    case sources do
      [] ->
        boxes

      [{_, first} | _] ->
        {last, _} = List.last(sources)

        {_, after_index} =
          Enum.find(sources, fn {box, _} ->
            Map.get(box, :flow_id, box) == Map.get(last, :flow_id, last)
          end)

        boxes =
          Enum.reduce([{:break_before, first}, {:break_after, after_index}], boxes, fn {property,
                                                                                        index},
                                                                                       boxes ->
            value = Map.get(style, property, :auto)

            if value in [:avoid, :avoid_page, :avoid_column] do
              List.update_at(boxes, index, fn box ->
                if Map.get(box, property, :auto) in [
                     :page,
                     :column,
                     :left,
                     :right,
                     :recto,
                     :verso
                   ], do: box, else: Map.put(box, property, value)
              end)
            else
              boxes
            end
          end)

        case Map.get(style, :margin_break) do
          nil ->
            boxes

          policy ->
            List.update_at(
              boxes,
              first,
              &Map.put(
                &1,
                :css_margin_break,
                {policy, Map.get(Map.get(style, :margin, %{}), :top, 0.0)}
              )
            )
        end
    end
  end

  defp attach_outline_anchor(block, boxes) do
    heading =
      case block do
        %{outline_anchor: heading} -> heading
        block -> StyledText.heading_anchor(block)
      end

    case heading do
      nil ->
        boxes

      heading ->
        case Enum.split_while(boxes, &(Map.get(&1, :type) == :page_break)) do
          {_page_breaks, []} ->
            boxes

          {page_breaks, [first | rest]} ->
            page_breaks ++ [Map.put(first, :outline_anchor, heading) | rest]
        end
    end
  end

  defp prepare_layout_item(item, child) do
    item = Map.put(item, :positioned_children, :maps.get(:positioned_children, child, []))

    style = child.style

    orthogonal? =
      Map.has_key?(style, :_writing_orthogonal) or
        (Map.get(style, :writing_mode, :horizontal_tb) != :horizontal_tb and
           not Map.has_key?(style, :_writing_plane))

    item =
      if orthogonal? and not Map.has_key?(item, :image) do
        raw = Map.get(child, :_writing_source, child)

        original_style =
          NativeElixirPdfUtilities.Validators.CssFloatValidator.prepare_item(raw.style)

        raw = %{raw | style: Map.put(original_style, :margin, edges(0.0))}

        source =
          raw
          |> Map.put(:_writing_source, raw)
          |> Map.put(
            :style,
            raw.style
            |> Map.put(:_writing_orthogonal, true)
            |> Map.put(:_writing_parent, Map.get(style, :_writing_parent, :horizontal_tb))
          )

        available = Map.get(item, :intrinsic_width, Map.get(item, :main_box, 0.0))

        {:ok, boxes, bottom} =
          NativeElixirPdfUtilities.HtmlToPdf.ColumnLayout.without_page(fn ->
            FloatLayout.with_context(fn -> layout_block(source, 0.0, 0.0, available) end)
          end)
          |> layout_value()

        width = Enum.find_value(boxes, fn box -> get_in(box, [:writing_extent, :width]) end)
        height = -bottom

        prepared =
          item
          |> Map.put(:orthogonal_node, source)
          |> Map.put(:orthogonal_style, original_style)
          |> Map.put(:intrinsic_width, width)
          |> Map.put(:min_content_width, width)
          |> Map.put(:intrinsic_height, height)
          |> Map.put(:positioned_children, [])

        case Map.get(item, :main_axis) do
          nil ->
            prepared

          axis ->
            {main, cross} = if axis == :row, do: {width, height}, else: {height, width}
            property = if axis == :row, do: :width, else: :height

            main =
              if Map.get(style, :flex_basis, :auto) in [:auto, :content] and
                   Map.get(style, property) in [nil, :auto],
                 do: main,
                 else: item.main_box

            Map.merge(prepared, %{
              main_box: main,
              cross_box: cross,
              content_minimum: main - flex_main_box_size(style, axis),
              outer_main: main + flex_main_margin_size(item.margin, axis),
              outer_cross: cross + flex_cross_margin_size(item.margin, axis)
            })
        end
      else
        item
      end

    case StyledText.heading_anchor(child) do
      nil -> item
      heading -> Map.put(item, :outline_anchor, heading)
    end
  end

  defp do_layout_block(block, x, y, width) do
    case block do
      %{style: style}
      when is_map_key(style, :_writing_orthogonal) or
             (is_map_key(style, :writing_mode) and style.writing_mode != :horizontal_tb and
                not is_map_key(style, :_writing_plane)) ->
        NativeElixirPdfUtilities.HtmlToPdf.WritingModeLayout.layout(
          block,
          x,
          y,
          width,
          &do_layout_block/4,
          fn node, kind -> intrinsic_content_width(node.children, node.style, kind) end
        )

      %{type: :element, style: %{_static_position_anchor: anchor}} ->
        {:ok,
         [
           %{
             type: HtmlValidator.reserve_layout_box(:flow_marker),
             x: x,
             y: y,
             width: 0.0,
             height: 0.0,
             _static_position_anchor: anchor,
             out_of_flow: true
           }
         ], y}

      %{type: :element, style: %{display: :none}} ->
        {:ok, [], y}

      %{type: :element, tag: "ruby", style: %{display: display} = style}
      when display != :inline ->
        atom = %{block | style: Map.put(style, :display, :inline)}
        wrapper = %{block | tag: "div", style: Map.put(style, :display, :block), children: [atom]}
        do_layout_block(wrapper, x, y, width)

      %{type: :element, style: %{_fieldset: true}} ->
        layout_fieldset(block, x, y, width)

      %{type: :element, style: %{svg_scene: _scene} = style} ->
        margin = Map.get(style, :margin, edges(0.0))
        {content_width, content_height} = svg_content_size(style, width)
        box_height = content_height + vertical_box_size(style)
        box_top = y - margin.top
        box_x = x + margin.left
        boxes = svg_drawing_boxes(style, box_x, box_top, content_width, content_height)
        metadata = style |> break_metadata() |> Map.put(:flow_id, {:svg, box_x, box_top})
        boxes = Enum.map(boxes, &Map.merge(&1, metadata))

        marker =
          %{
            type: HtmlValidator.reserve_layout_box(:flow_marker),
            x: box_x,
            y: box_top - box_height,
            width: 0.0,
            height: box_height
          }
          |> Map.merge(metadata)

        boxes =
          mark_box_geometry(style, boxes ++ [marker], %{
            x: box_x,
            top: box_top,
            width: content_width + horizontal_box_size(style),
            height: box_height
          })

        {:ok, boxes, box_top - box_height - margin.bottom}

      %{type: :element, style: %{display: :list_item} = style} ->
        layout_list_item(block, :maps.get(:list_marker_type, style, :disc), 1, x, y, width)

      %{type: :element, style: %{display: :block} = style, children: children}
      when is_list(children) ->
        with line_height when is_number(line_height) <- :maps.get(:line_height, style, nil),
             font_size when is_number(font_size) <- :maps.get(:font_size, style, nil) do
          margin =
            Map.get(style, :margin, edges(0.0, 0.0, :maps.get(:margin_after, style, 0.0), 0.0))

          padding = Map.get(style, :padding, edges(0.0))
          border_widths = Map.get(style, :border_widths, edges(0.0))
          box_x = x + margin.left
          box_top = y - margin.top
          available_box_width = width - margin.left - margin.right

          content_width =
            resolved_content_size(
              style,
              :width,
              width,
              if(Map.has_key?(style, :embedded_document),
                do: elem(EmbeddedViewportValidator.intrinsic_size(), 0),
                else: available_box_width - horizontal_box_size(style)
              )
            )

          box_width =
            content_width + border_widths.left + padding.left + padding.right +
              border_widths.right

          content_width = editor_client_width(style, content_width)

          box_x =
            box_x +
              NativeElixirPdfUtilities.Validators.CssSizingValidator.auto_margin_offset(
                style,
                :width,
                available_box_width - box_width,
                :flow
              )

          content_x = box_x + border_widths.left + padding.left

          content_top = box_top - border_widths.top - padding.top

          flow_metadata =
            style
            |> break_metadata()
            |> Map.put(:fragment_lines, true)
            |> Map.put(:flow_id, {:block, box_x, box_top})
            |> Map.put(:orphans, :maps.get(:orphans, style, 2))
            |> Map.put(:widows, :maps.get(:widows, style, 2))

          content_metadata =
            flow_metadata
            |> Map.put(:break_before, :auto)
            |> Map.put(:break_after, :auto)

          result =
            case block do
              %{positioned_children: [_ | _] = positioned} ->
                NativeElixirPdfUtilities.HtmlToPdf.ExclusionLayout.with_scope(
                  positioned,
                  style,
                  content_x,
                  content_top,
                  content_width,
                  fn ->
                    layout_popover_contents(
                      children,
                      style,
                      content_x,
                      content_top,
                      content_width,
                      content_metadata
                    )
                  end
                )

              _ ->
                layout_popover_contents(
                  children,
                  style,
                  content_x,
                  content_top,
                  content_width,
                  content_metadata
                )
            end

          case result do
            {:ok, content_boxes, content_height, scrollport} ->
              preferred_height =
                case {:maps.get(:height, style, nil),
                      NativeElixirPdfUtilities.Validators.CssSizingValidator.preferred_ratio(
                        style
                      )} do
                  {height, ratio} when height in [nil, :auto] and is_number(ratio) ->
                    ratio_height = ratio_content_size(style, content_width, ratio, :height)

                    if :maps.get(:min_height, style, :auto) in [nil, :auto] and
                         not NativeElixirPdfUtilities.Validators.CssOverflowValidator.independent?(
                           style
                         ), do: max(content_height, ratio_height), else: ratio_height

                  _ ->
                    content_height
                end

              content_box_height =
                if is_number(:maps.get(:height, style, nil)) and
                     Enum.any?(children, fn child ->
                       Map.get(:maps.get(:style, child, %{}), :display) == :inline_block
                     end) do
                  rounded_content_size(
                    style,
                    :height,
                    :maps.get(:_containing_height, style, nil),
                    preferred_height
                  )
                else
                  resolved_content_size(
                    style,
                    :height,
                    :maps.get(:_containing_height, style, nil),
                    preferred_height
                  )
                end

              box_height =
                border_widths.top + padding.top + content_box_height + padding.bottom +
                  border_widths.bottom

              {box_height, content_box_height, content_boxes, step_margin} =
                case style do
                  %{block_step_size: step} when is_number(step) and step > 0 ->
                    {inside, lead, outside} =
                      NativeElixirPdfUtilities.HtmlToPdf.LineRhythm.block_step(
                        style,
                        box_height,
                        margin.top + margin.bottom
                      )

                    {box_height + inside, max(content_box_height + inside, 0.0),
                     shift_layout_boxes(content_boxes, 0.0, -lead), outside}

                  _ ->
                    {box_height, content_box_height, content_boxes, 0.0}
                end

              paint_height =
                case {:maps.get(:height, style, nil), :maps.get(:background_color, style, nil),
                      content_height > :maps.get(:line_height, style, 0) * 1.5} do
                  {height, color, true} when height in [nil, :auto] and not is_nil(color) ->
                    # Multiline backgrounds cover the final fractional CSS pixel;
                    # the flow height still follows the unsnapped content box.
                    Float.ceil(box_height / @css_pixel_points) * @css_pixel_points

                  _ ->
                    box_height
                end

              content_boxes =
                center_button_contents(content_boxes, style, content_box_height, content_height)

              content_boxes =
                clip_control_contents(content_boxes, style, %{
                  x: content_x,
                  y: content_top - content_box_height,
                  width: content_width,
                  height: content_box_height
                })

              content_boxes =
                clip_overflow_contents(
                  content_boxes,
                  style,
                  %{
                    x: content_x - padding.left,
                    y: content_top - content_box_height - padding.bottom,
                    width: content_width + padding.left + padding.right,
                    height: content_box_height + padding.top + padding.bottom
                  },
                  scrollport
                )

              # Root bodies also fragment in the PDF page surface. Preserve
              # their trailing padding with the last content fragment, as the
              # embedded viewport already preserves the complete block extent.
              content_boxes =
                if :maps.get(:tag, block, nil) == "body" and
                     :maps.get(:_root_body_fragmentation, style, false) and padding.bottom > 0 and
                     :maps.get(:height, style, nil) in [nil, :auto] and
                     Map.get(ResourceContext.current() || %{}, :depth, 0) == 0 do
                  case content_boxes
                       |> Enum.with_index()
                       |> Enum.reverse()
                       |> Enum.find(fn {box, _index} ->
                         box.type != :page_break and not :maps.get(:out_of_flow, box, false)
                       end) do
                    {%{flow_id: _} = last, index} ->
                      marker =
                        %{
                          type: HtmlValidator.reserve_layout_box(:flow_marker),
                          role: :block_end_padding,
                          x: box_x,
                          y: box_top - box_height,
                          width: 0.0,
                          height: padding.bottom
                        }
                        |> Map.merge(
                          Map.take(last, [:flow_id, :fragment_id, :break_inside, :break_after])
                        )

                      List.insert_at(content_boxes, index + 1, marker)

                    _ ->
                      content_boxes
                  end
                else
                  content_boxes
                end

              background_box =
                style
                |> background_box(box_x, box_top - box_height, box_width, paint_height)
                |> tag_boxes(content_metadata)

              background_box =
                case block do
                  %{tag: "hr"} -> Enum.map(background_box, &Map.put(&1, :role, :horizontal_rule))
                  _ -> background_box
                end

              flow_marker =
                case {background_box, padding.top} do
                  {[], top_inset} when top_inset > 0 ->
                    [
                      %{
                        type: HtmlValidator.reserve_layout_box(:rect),
                        x: box_x,
                        y: box_top - top_inset,
                        width: 0.001,
                        height: top_inset,
                        fill_color: {0.0, 0.0, 0.0, 0.0},
                        stroke_color: nil,
                        stroke_width: 0.0,
                        border_widths: edges(0.0),
                        border_colors: edges(nil),
                        border_styles: edges(:none),
                        border_radius: 0.0,
                        paint_layer: :flow_marker
                      }
                      |> Map.merge(content_metadata)
                    ]

                  _ ->
                    []
                end

              reserved_content_height =
                if Enum.any?(content_boxes, fn box ->
                     box.type != :page_break and not :maps.get(:out_of_flow, box, false) and
                       :maps.get(:role, box, nil) != :embedded_extent
                   end),
                   do: content_height,
                   else: 0.0

              trailing_space =
                if content_box_height > reserved_content_height and
                     :maps.get(:overflow, style, :visible) in [:visible, :hidden] and
                     not Map.has_key?(style, :form_kind) and
                     not Map.has_key?(style, :embedded_document) and
                     :maps.get(:position, style, :static) not in [:absolute, :fixed] and
                     Map.get(ResourceContext.current() || %{}, :depth, 0) == 0 do
                  [
                    %{
                      type: HtmlValidator.reserve_layout_box(:flow_marker),
                      role: :explicit_block_space,
                      clip: %{
                        x: box_x,
                        y: box_top - box_height,
                        width: box_width,
                        height: box_height
                      },
                      x: content_x,
                      y: box_top - box_height,
                      width: 0.0,
                      height:
                        content_box_height - reserved_content_height + padding.bottom +
                          border_widths.bottom,
                      flow_id: {:explicit_block_space, make_ref()}
                    }
                  ]
                else
                  []
                end

              next_y = box_top - box_height - margin.bottom - step_margin

              page_break_box = fn position ->
                value =
                  Map.fetch!(
                    flow_metadata,
                    if(position == :before, do: :break_before, else: :break_after)
                  )

                %{
                  type:
                    HtmlValidator.reserve_layout_box(
                      if(value in [:column, :region], do: :flow_marker, else: :page_break)
                    ),
                  x: box_x,
                  y: if(position == :before, do: box_top, else: next_y),
                  width: box_width,
                  height: 0.0
                }
                |> Map.merge(%{
                  break_before: if(position == :before, do: value, else: :auto),
                  break_after: if(position == :after, do: value, else: :auto),
                  break_inside: :auto,
                  flow_id: {:page_break, position, box_x, box_top}
                })
              end

              extents =
                cond do
                  children != [] or is_number(:maps.get(:width, style, nil)) or
                      is_number(:maps.get(:height, style, nil)) ->
                    embedded_extent_boxes(
                      box_x,
                      box_top,
                      box_width,
                      box_height,
                      margin,
                      content_metadata
                    )

                  :maps.get(:tag, block, nil) == "body" ->
                    # An empty body's leading margin still contributes to the
                    # document scrolling area; its trailing zero-area margins do not.
                    embedded_extent_boxes(
                      box_x,
                      box_top,
                      0.0,
                      0.0,
                      edges(0.0),
                      content_metadata
                    )

                  true ->
                    []
                end

              # Register the authored block extent before any descendant line
              # fragmentation. Its remaining empty space uses that same origin,
              # including when only the descendants are overflow-clipped.
              space_start =
                case {trailing_space, content_boxes} do
                  {[space], [_ | _]} ->
                    [
                      %{
                        type: HtmlValidator.reserve_layout_box(:flow_marker),
                        role: :explicit_block_start,
                        x: box_x,
                        y: box_top,
                        width: 0.0,
                        height: 0.0,
                        clip: space.clip,
                        flow_id: {:explicit_block_start, make_ref()}
                      }
                    ]

                  _ ->
                    []
                end

              boxes =
                fragment_block_paints(
                  background_box,
                  space_start ++ flow_marker ++ content_boxes ++ trailing_space ++ extents,
                  style,
                  box_x,
                  box_top,
                  box_height
                )
                |> then(&attach_html_target(style, &1, box_x, box_top))

              boxes =
                case :maps.get(:break_before, flow_metadata, nil) do
                  value when value in [:page, :column, :region, :left, :right, :recto, :verso] ->
                    [page_break_box.(:before) | boxes]

                  _ ->
                    boxes
                end

              boxes =
                case :maps.get(:break_after, flow_metadata, nil) do
                  value when value in [:page, :column, :region, :left, :right, :recto, :verso] ->
                    boxes ++ [page_break_box.(:after)]

                  _ ->
                    boxes
                end

              boxes =
                if trailing_space != [] and :maps.get(:break_inside, style, :auto) == :avoid do
                  {boxes, _} =
                    Enum.map_reduce(boxes, false, fn box, marked ->
                      if not marked and box.type != :page_break and
                           not :maps.get(:out_of_flow, box, false) do
                        {Map.put(box, :block_placement_height, box_height), true}
                      else
                        {box, marked}
                      end
                    end)

                  boxes
                else
                  boxes
                end

              boxes =
                mark_box_geometry(style, boxes, %{
                  x: box_x,
                  top: box_top,
                  width: box_width,
                  height: box_height
                })

              {:ok, boxes, next_y}

            {:error, reason} ->
              {:error, reason}
          end
        else
          _ -> {:error, :invalid_layout}
        end

      %{type: :element, style: %{display: :image} = style} ->
        layout_image(style, x, y, width)

      %{type: :element, style: %{display: :list} = style, children: children}
      when is_list(children) ->
        layout_list(style, children, x, y, width)

      %{type: :element, style: %{display: display} = style, children: children}
      when display in [:table, :inline_table] and is_list(children) ->
        layout_table(style, children, x, y, width)

      %{type: :element, style: %{display: display} = style, children: children}
      when display in [:flex, :inline_flex] and is_list(children) ->
        layout_flex(style, children, x, y, width)

      %{type: :element, style: %{display: display} = style, children: children}
      when display in [:grid, :inline_grid] and is_list(children) ->
        layout_grid(style, children, x, y, width)

      _ ->
        {:error, :invalid_layout}
    end
  end

  # Fieldsets and ordinary decorated blocks share the validated page-slice
  # transport. Paint never contributes the full unsplit container height to a
  # line group; its first and last content groups carry the actual edge insets.
  defp fragment_block_paints(paints, content, style, x, top, height) do
    members = Enum.reject(content, &(&1.type == :page_break or Map.get(&1, :out_of_flow, false)))

    fragment_count =
      members
      |> Enum.map(&Map.get(&1, :fragment_id, Map.get(&1, :flow_id)))
      |> Enum.uniq()
      |> length()

    reserved_space? = Enum.any?(members, &(Map.get(&1, :role) == :explicit_block_space))

    if paints != [] and (fragment_count > 1 or reserved_space?) and height > 0 and
         (:maps.get(:height, style, nil) in [nil, :auto] or reserved_space?) and
         not Map.has_key?(style, :form_kind) and not Map.has_key?(style, :embedded_document) and
         not Map.has_key?(style, :_gauge) and
         not Enum.any?(paints, &(&1.type == :layout_error)) do
      id = make_ref()
      first = hd(members)
      last = List.last(members)
      metadata = [:flow_id, :fragment_id, :break_inside, :orphans, :widows]

      paints =
        Enum.map(paints, fn paint ->
          paint
          |> Map.merge(Map.take(first, metadata))
          |> Map.put(:fieldset_paint_id, id)
          |> Map.put(:fieldset_bounds, %{top: top - paint.y, bottom: top - height - paint.y})
          |> Map.put(:role, :block_fragment_paint)
          |> Map.put(:box_decoration_break, Map.get(style, :box_decoration_break, "slice"))
          |> then(fn paint ->
            if :maps.get(:role, first, nil) == :explicit_block_space,
              do: Map.put(paint, :flow_id, {:block_fragment_start, id}),
              else: paint
          end)
        end)

      content =
        if :maps.get(:role, last, nil) == :explicit_block_space do
          # The divisible source reservation already reaches the actual bottom
          # border. A separate zero-height ending would duplicate its group.
          content
        else
          ending =
            %{
              type: HtmlValidator.reserve_layout_box(:flow_marker),
              role: :block_fragment_end,
              x: x,
              y: top - height,
              width: 0.0,
              height: 0.0
            }
            |> Map.merge(Map.take(last, metadata))

          {trailing_breaks, reversed} =
            content |> Enum.reverse() |> Enum.split_while(&(&1.type == :page_break))

          Enum.reverse(reversed) ++ [ending] ++ Enum.reverse(trailing_breaks)
        end

      Enum.map(paints ++ content, fn box ->
        Map.update(box, :fieldset_ancestors, [id], &[id | &1])
      end)
    else
      paints ++ content
    end
  end

  # The rendered legend occupies the top border allocation; the remaining
  # children use an anonymous content box. Geometry and painting stay separate
  # so a transparent legend cuts the border without erasing the background.
  defp layout_fieldset(block, x, y, available_width) do
    style = block.style
    margin = Map.get(style, :margin, edges(0.0))
    padding = Map.get(style, :padding, edges(0.0))
    border = Map.get(style, :border_widths, edges(0.0))

    minimum =
      if Map.has_key?(style, :min_width),
        do: 0.0,
        else: intrinsic_content_width(block.children, style, :min)

    content_width =
      max(
        minimum,
        resolved_content_size(
          style,
          :width,
          available_width,
          available_width - margin.left - margin.right - horizontal_box_size(style)
        )
      )

    box_width = content_width + horizontal_box_size(style)
    free_space = max(available_width - margin.left - margin.right - box_width, 0.0)

    box_x =
      x + margin.left +
        case :maps.get(:margin_inline_auto, style, nil) do
          %{left: true, right: true} -> free_space / 2
          %{left: true, right: false} -> free_space
          _ -> 0.0
        end

    box_top = y - margin.top
    content_x = box_x + border.left + padding.left

    {preceding, following} =
      Enum.split_while(block.children, fn child ->
        not (:maps.get(:tag, child, nil) == "legend" and
               Map.get(:maps.get(:style, child, %{}), :display) != :none and
               Map.get(:maps.get(:style, child, %{}), :position, :static) not in [
                 :absolute,
                 :fixed
               ])
      end)

    {legend, children} =
      case following do
        [legend | rest] -> {legend, preceding ++ rest}
        [] -> {nil, preceding}
      end

    with {:ok, legend_boxes, legend_height, legend_rect} <-
           layout_fieldset_legend(legend, content_x, box_top, content_width, border.top) do
      reserved = max(border.top, legend_height)
      spill = reserved - border.top

      proxy_style =
        style
        |> Map.delete(:_fieldset)
        |> Map.put(:display, :block)
        |> Map.put(:box_sizing, :content_box)
        |> Map.put(:width, content_width)
        |> Map.put(:margin, %{margin | left: box_x - x, right: 0.0})
        |> Map.delete(:margin_inline_auto)
        |> Map.put(:border_widths, %{border | top: reserved})
        |> Map.put(:border_styles, edges(:none))
        |> Map.put(:background_color, nil)
        |> Map.put(:background_image, nil)
        |> Map.delete(:background_images)

      proxy_style =
        Enum.reduce([:height, :min_height, :max_height], proxy_style, fn property, acc ->
          case resolved_content_size(style, property, nil, nil) do
            value when is_number(value) -> Map.put(acc, property, max(value - spill, 0.0))
            _ -> Map.delete(acc, property)
          end
        end)

      proxy = %{block | style: proxy_style, children: children}

      with {:ok, content_boxes, next_y} <- do_layout_block(proxy, x, y, available_width) do
        total_height = box_top - next_y - margin.bottom
        border_top = box_top - spill / 2
        paint_height = max(total_height - spill / 2, 0.0)

        background =
          background_box(style, box_x, border_top - paint_height, box_width, paint_height)

        background =
          Enum.map(background, fn box ->
            box = Map.put(box, :role, :fieldset)

            case {box.type, legend_rect} do
              {:rect, %{x: legend_x, width: legend_width}}
              when legend_width > 0 and border.top > 0 and box.stroke_width > 0 ->
                Map.put(box, :border_cutout, %{
                  x: legend_x - box_x,
                  y: -border.top,
                  width: legend_width,
                  height: border.top
                })

              _ ->
                box
            end
          end)

        paint_id = make_ref()

        background =
          Enum.map(background, fn box ->
            box
            |> Map.put(:fieldset_paint_id, paint_id)
            |> Map.put(:fieldset_bounds, %{
              top: border_top - box.y,
              bottom: border_top - paint_height - box.y
            })
          end)

        metadata = style |> break_metadata() |> Map.put(:flow_id, {:fieldset, box_x, box_top})
        boxes = tag_boxes(background ++ legend_boxes ++ content_boxes, metadata)

        boxes =
          if background == [],
            do: boxes,
            else:
              Enum.map(boxes, fn box ->
                Map.update(box, :fieldset_ancestors, [paint_id], &[paint_id | &1])
              end)

        boxes =
          Enum.map(boxes, &Map.delete(&1, :css_transform_border_box))
          |> then(
            &mark_box_geometry(style, &1, %{
              x: box_x,
              top: border_top,
              width: box_width,
              height: paint_height
            })
          )

        {:ok, boxes, next_y}
      end
    end
  end

  defp layout_fieldset_legend(legend, x, top, width, border_top) do
    case legend do
      nil ->
        {:ok, [], 0.0, nil}

      %{style: style} ->
        margin = Map.get(style, :margin, edges(0.0))
        intrinsic = intrinsic_content_width(legend.children, style, :max)
        minimum = intrinsic_content_width(legend.children, style, :min)

        content_width =
          max(
            if(:maps.get(:width, style, nil) in [nil, :auto], do: minimum, else: 0.0),
            resolved_content_size(
              style,
              :width,
              width,
              min(
                intrinsic,
                max(width - horizontal_box_size(style) - margin.left - margin.right, 0.0)
              )
            )
          )

        box_width = content_width + horizontal_box_size(style)
        free_space = max(width - box_width - margin.left - margin.right, 0.0)

        offset =
          case :maps.get(:margin_inline_auto, style, nil) do
            %{left: true, right: true} ->
              free_space / 2

            %{left: true, right: false} ->
              free_space

            _ ->
              case :maps.get(:justify_self, style, :flex_start) do
                :center -> free_space / 2
                :flex_end -> free_space
                _ -> 0.0
              end
          end

        display =
          case style.display do
            value when value in [:flex, :inline_flex] -> :flex
            value when value in [:grid, :inline_grid] -> :grid
            _ -> :block
          end

        used_style =
          style
          |> Map.put(:display, display)
          |> Map.put(:width, content_width)
          |> Map.put(:box_sizing, :content_box)
          |> Map.delete(:margin_inline_auto)

        legend = %{legend | style: used_style}

        with {:ok, boxes, next_y} <-
               layout_block(legend, x + offset, top, box_width + margin.left + margin.right) do
          height = top - next_y
          shift = -max(border_top - height, 0.0) / 2
          boxes = shift_layout_boxes(boxes, 0.0, shift)
          {:ok, boxes, height, %{x: x + offset + margin.left, width: box_width}}
        end
    end
  end

  @compile {:inline, mark_box_geometry: 3}
  defp mark_box_geometry(style, boxes, bounds) do
    if is_map_key(style, :_query_container) do
      zoom = Map.get(style, :_zoom_factor, 1.0)

      NativeElixirPdfUtilities.HtmlToPdf.ContainerQuery.measure(
        style,
        (bounds.width - horizontal_box_size(style)) / zoom,
        (bounds.height - vertical_box_size(style)) / zoom
      )
    end

    boxes =
      case style do
        %{anchor_name: [_ | _]} ->
          NativeElixirPdfUtilities.HtmlToPdf.AnchorLayout.mark(style, boxes, bounds)

        _ ->
          boxes
      end

    CssTransformValidator.mark_border_box(style, boxes, bounds)
  end

  defp intrinsic_content_width(children, style, kind) do
    placeholder =
      if is_map_key(style, :contain) or is_map_key(style, :container_type) or
           is_map_key(style, :_html_content_skipped) do
        NativeElixirPdfUtilities.Validators.CssContainmentValidator.intrinsic(style, :width)
      end

    placeholder || measure_intrinsic_content_width(children, style, kind)
  end

  defp measure_intrinsic_content_width(children, style, kind) do
    case inline_runs(children, style) do
      {:ok, runs} ->
        case kind do
          :min ->
            inline_minimum_content_width(runs)

          :max ->
            runs
            |> inline_lines(nil, false)
            |> Enum.map(&intrinsic_inline_line_width(&1, nil))
            |> Enum.max(fn -> 0.0 end)
        end

      {:error, _} ->
        Enum.reduce(children, 0.0, fn child, minimum ->
          value =
            case child do
              %{style: %{display: :none}} ->
                0.0

              %{style: %{display: :image}} ->
                flex_child_intrinsic_width(child)

              %{style: child_style, children: nested} ->
                intrinsic = intrinsic_content_width(nested, child_style, kind)

                margin = Map.get(child_style, :margin, edges(0.0))

                resolved_content_size(child_style, :width, nil, intrinsic) +
                  horizontal_box_size(child_style) + margin.left + margin.right

              _ ->
                flex_child_intrinsic_width(child)
            end

          max(minimum, value)
        end)
    end
  end

  defp position_container_contents(
         block,
         boxes,
         next_y,
         x,
         y,
         available_width,
         used_bounds
       ) do
    style = Map.fetch!(block, :style)
    positioned_children = :maps.get(:positioned_children, block, [])

    case positioned_children do
      [] ->
        {:ok, relatively_shifted_boxes(boxes, style, x, y, available_width, next_y), next_y}

      positioned_children ->
        with {:ok, containing_block} <-
               positioned_containing_block(
                 style,
                 used_bounds,
                 Enum.any?(
                   positioned_children,
                   &NativeElixirPdfUtilities.Validators.CssMotionValidator.active?(&1.style)
                 )
               ),
             {:ok, positioned_boxes} <-
               positioned_child_boxes(positioned_children, containing_block, boxes) do
          positioned_boxes =
            Enum.map(positioned_boxes, fn entry ->
              %{
                entry
                | boxes:
                    clip_overflow_contents(entry.boxes, style, %{
                      x: containing_block.x,
                      y: containing_block.top - containing_block.height,
                      width: containing_block.width,
                      height: containing_block.height
                    })
              }
            end)

          positioned_boxes =
            if :maps.get(:_root_body_fragmentation, style, false) and
                 Map.get(ResourceContext.current() || %{}, :depth, 0) == 0 do
              Enum.map(positioned_boxes, fn entry ->
                %{entry | boxes: Enum.map(entry.boxes, &Map.put(&1, :position_anchor, :root))}
              end)
            else
              positioned_boxes
            end

          {boxes, positioned_boxes, trailing_space} =
            if Enum.any?(boxes, &(Map.get(&1, :role) == :explicit_block_space)) and
                 not Enum.any?(boxes, fn box ->
                   not Map.has_key?(box, :fieldset_paint_id) and
                     :maps.get(:role, box, nil) not in [
                       :explicit_block_space,
                       :explicit_block_start
                     ] and
                     box.type != :page_break and not :maps.get(:out_of_flow, box, false)
                 end) do
              {trailing_space, source_boxes} =
                Enum.split_with(boxes, &(Map.get(&1, :role) == :explicit_block_space))

              owner = Enum.find(source_boxes, &Map.has_key?(&1, :fieldset_paint_id))

              positioned_boxes =
                if owner == nil do
                  positioned_boxes
                else
                  Enum.map(positioned_boxes, fn entry ->
                    metadata =
                      owner
                      |> Map.take([:flow_id, :fragment_id, :fieldset_ancestors])
                      |> Map.put(:positioned_fragment_owner, owner.fieldset_paint_id)

                    %{
                      entry
                      | boxes:
                          Enum.map(entry.boxes, fn box ->
                            # The positioned subtree has complete used paint
                            # geometry. Its enclosing fragment owns repetition;
                            # internal backgrounds must not fragment again.
                            box
                            |> Map.drop([:fieldset_paint_id, :fieldset_bounds])
                            |> Map.merge(metadata)
                          end)
                    }
                  end)
                end

              {source_boxes, positioned_boxes, trailing_space}
            else
              {boxes, positioned_boxes, []}
            end

          boxes =
            (boxes
             |> mark_container_background(style, x, y, available_width, next_y)
             |> stack_positioned_boxes(
               positioned_boxes,
               is_integer(:maps.get(:z_index, style, nil))
             )) ++
              trailing_space

          {:ok, relatively_shifted_boxes(boxes, style, x, y, available_width, next_y), next_y}
        end
    end
  end

  # Absolute offsets resolve against the used padding box, including tables
  # and list items. Box layout exports the border box before relative movement.
  defp positioned_containing_block(style, bounds, motion?) do
    border = Map.get(style, :border_widths, edges(0.0))

    {:ok,
     %{
       direction: :maps.get(:direction, style, :ltr),
       writing_mode: :maps.get(:writing_mode, style, :horizontal_tb),
       x: bounds.x + border.left,
       top: bounds.top - border.top,
       width: max(bounds.width - border.left - border.right, 0.0),
       height: max(bounds.height - border.top - border.bottom, 0.0)
     }
     |> then(fn box ->
       if motion?,
         do:
           Map.put(
             box,
             :offset_reference,
             Map.merge(bounds, %{
               offset_box_style:
                 Map.take(style, [:border_widths, :padding, :margin, :border_radius]),
               offset_position_box: :padding_box
             })
           ),
         else: box
     end)}
  end

  defp resolve_fit_content_style(block, available_width) do
    block = prepare_textarea_client(block, available_width)

    case block do
      %{style: style, children: children} ->
        if match?(%{width: {:css_intrinsic_size, _}}, style) or
             match?(%{min_width: {:css_intrinsic_size, _}}, style) or
             match?(%{max_width: {:css_intrinsic_size, _}}, style) do
          sizes = %{
            min_content:
              intrinsic_content_width(children, style, :min) +
                if(:maps.get(:box_sizing, style, nil) == :border_box,
                  do: horizontal_box_size(style),
                  else: 0.0
                ),
            max_content:
              intrinsic_content_width(children, style, :max) +
                if(:maps.get(:box_sizing, style, nil) == :border_box,
                  do: horizontal_box_size(style),
                  else: 0.0
                ),
            auto:
              max(
                available_width -
                  if(:maps.get(:box_sizing, style, nil) == :border_box,
                    do: 0.0,
                    else: horizontal_box_size(style)
                  ) -
                  Map.get(:maps.get(:margin, style, %{}), :left, 0) -
                  Map.get(:maps.get(:margin, style, %{}), :right, 0),
                0
              )
          }

          sizes = Map.put(sizes, :stretch, sizes.auto)
          %{block | style: Map.put(style, :_intrinsic_widths, sizes)}
        else
          resolve_ua_fit_content_style(block, available_width)
        end

      _ ->
        block
    end
  end

  defp resolve_ua_fit_content_style(block, available_width) do
    case block do
      %{style: %{width: :fit_content, display: display} = style, children: children}
      when display != :image ->
        available = max(available_width - horizontal_box_size(style), 0.0)
        minimum = intrinsic_content_width(children, style, :min)
        maximum = intrinsic_content_width(children, style, :max)

        minimum = editor_intrinsic_size(style, :width, minimum)
        maximum = editor_intrinsic_size(style, :width, maximum)

        style =
          style
          |> Map.put(:width, max(minimum, min(maximum, available)))
          |> Map.put(:box_sizing, :content_box)

        %{block | style: style}

      _ ->
        block
    end
  end

  defp positioned_element_border_width(style, available_width) do
    margin = Map.get(style, :margin, edges(0.0))
    available_box_width = available_width - margin.left - margin.right

    case :maps.get(:display, style, nil) do
      :image ->
        {content_width, _content_height} =
          image_content_size(
            style,
            available_width,
            :maps.get(:_containing_height, style, nil)
          )

        content_width + horizontal_box_size(style)

      _ ->
        content_width =
          resolved_content_size(
            style,
            :width,
            available_width,
            if(Map.has_key?(style, :embedded_document),
              do: elem(EmbeddedViewportValidator.intrinsic_size(), 0),
              else: available_box_width - horizontal_box_size(style)
            )
          )

        content_width + horizontal_box_size(style)
    end
  end

  defp layout_positioned_children(positioned_children, normal_boxes, containing_block, anchor) do
    case positioned_children do
      [] ->
        {:ok, normal_boxes}

      positioned_children ->
        with {:ok, positioned_boxes} <-
               positioned_child_boxes(positioned_children, containing_block, normal_boxes) do
          positioned_boxes =
            Enum.map(positioned_boxes, fn entry ->
              position_anchor = if entry.position == :fixed, do: :fixed, else: anchor

              %{
                entry
                | boxes: Enum.map(entry.boxes, &Map.put(&1, :position_anchor, position_anchor))
              }
            end)

          {:ok, stack_positioned_boxes(normal_boxes, positioned_boxes, true)}
        end
    end
  end

  defp positioned_child_boxes(positioned_children, containing_block, normal_boxes) do
    static_positions =
      Enum.reduce(normal_boxes, %{}, fn box, positions ->
        case :maps.get(:_static_position_anchor, box, nil) do
          nil ->
            positions

          anchor ->
            top = if box.type == :inline_positioning_marker, do: box.y + box.height, else: box.y
            {dx, dy} = Map.get(box, :_static_position_offset, {0.0, 0.0})
            Map.put(positions, anchor, {box.x + dx, top + dy})
        end
      end)

    containing_block = Map.put(containing_block, :static_positions, static_positions)

    anchors =
      if Enum.any?(positioned_children, &is_map_key(&1.style, :_anchor_source_order)),
        do: NativeElixirPdfUtilities.HtmlToPdf.AnchorLayout.collect(normal_boxes)

    positioned_children
    |> Enum.with_index()
    |> Enum.reduce_while({:ok, [], anchors}, fn {child, index}, {:ok, entries, anchors} ->
      result =
        if is_map_key(child.style, :_anchor_source_order) do
          NativeElixirPdfUtilities.HtmlToPdf.AnchorLayout.place(
            child,
            containing_block,
            anchors,
            &positioned_child_box(&1, &2, index)
          )
        else
          positioned_child_box(child, containing_block, index)
        end

      case result do
        {:ok, entry} ->
          anchors =
            case child.style do
              %{anchor_name: [_ | _]} ->
                {registered, scopes} = anchors

                {new, new_scopes} =
                  NativeElixirPdfUtilities.HtmlToPdf.AnchorLayout.collect(entry.boxes)

                {new ++ registered, new_scopes ++ scopes}

              _ ->
                anchors
            end

          {:cont, {:ok, [entry | entries], anchors}}

        {:error, reason} ->
          {:halt, {:error, reason}}
      end
    end)
    |> case do
      {:ok, entries, _anchors} -> {:ok, Enum.reverse(entries)}
      error -> error
    end
  end

  defp positioned_child_box(%{type: :element, style: style} = child, containing_block, index) do
    style =
      case NativeElixirPdfUtilities.Validators.CssLengthValidator.resolve_edges(
             style,
             containing_block.width
           ) do
        {:ok, style} -> style
        error -> throw({:render_resource_limit, error})
      end

    child =
      collapse_child_margins(
        %{child | style: style},
        nil,
        if(deferred_box_edges?(child), do: containing_block.width)
      )

    style = child.style

    {child, style} =
      case :maps.get(:_math_box, style, nil) do
        nil ->
          {child, style}

        measured ->
          atom_style =
            style
            |> NativeElixirPdfUtilities.Validators.MathLayoutValidator.anonymous_box_style()
            |> Map.put(:display, :inline_block)

          wrapper_style =
            atom_style
            |> Map.delete(:_math_box)
            |> Map.merge(Map.take(style, [:position, :offsets]))
            |> Map.merge(%{display: :block, width: measured.width, _math_flow: true})

          {%{child | style: wrapper_style, children: [%{child | style: atom_style}]},
           wrapper_style}
      end

    style =
      case :maps.get(:display, style, nil) do
        display when display in [:inline, :inline_block] -> Map.put(style, :display, :block)
        :inline_flex -> Map.put(style, :display, :flex)
        :inline_grid -> Map.put(style, :display, :grid)
        :inline_table -> Map.put(style, :display, :table)
        _ -> style
      end

    case :maps.get(:display, style, nil) in [:block, :image, :flex, :grid, :table, :list_item] do
      true ->
        offsets = Map.get(style, :offsets, edges(:auto))

        style = resolve_fit_content_style(%{child | style: style}, containing_block.width).style

        style =
          if NativeElixirPdfUtilities.Validators.CssMotionValidator.active?(style),
            do:
              style
              |> Map.put(
                :_offset_reference,
                Map.get(containing_block, :offset_reference, containing_block)
              )
              |> Map.put(:_offset_reference_pending, true),
            else: style

        style =
          style
          |> Map.put(:_containing_height, containing_block.height)
          |> Map.put(:_containing_direction, :maps.get(:direction, containing_block, :ltr))
          |> Map.put(
            :_containing_writing_mode,
            :maps.get(:writing_mode, containing_block, :horizontal_tb)
          )
          |> stretch_positioned_style(offsets, containing_block)

        style =
          if :maps.get(:width, style, nil) in [nil, :auto] and
               :maps.get(:display, style, nil) != :image and
               not Map.has_key?(style, :embedded_document) do
            left = resolved_offset(offsets.left, containing_block.width) || 0.0
            right = resolved_offset(offsets.right, containing_block.width) || 0.0

            available =
              max(
                containing_block.width - left - right - horizontal_margin_size(style) -
                  horizontal_box_size(style),
                0.0
              )

            minimum = intrinsic_content_width(child.children, style, :min)
            maximum = intrinsic_content_width(child.children, style, :max)
            width = min(max(minimum, available), maximum)

            Map.put(
              style,
              :width,
              declared_size_for_border_box(style, :width, width + horizontal_box_size(style))
            )
          else
            style
          end

        child = Map.put(child, :style, style)

        case layout_block(child, 0.0, 0.0, containing_block.width) do
          {:ok, boxes, next_y} ->
            margin = Map.get(style, :margin, edges(0.0))
            border_width = positioned_element_border_width(style, containing_block.width)
            border_height = max(0.0 - margin.top - next_y - margin.bottom, 0.0)
            left = resolved_offset(offsets.left, containing_block.width)
            right = resolved_offset(offsets.right, containing_block.width)
            top = resolved_offset(offsets.top, containing_block.height)
            bottom = resolved_offset(offsets.bottom, containing_block.height)

            {static_x, static_top} =
              Map.get(
                containing_block.static_positions,
                :maps.get(:_static_position_anchor, child, nil),
                {containing_block.x, containing_block.top}
              )

            {static_x, static_top} =
              if is_map_key(containing_block, :anchor_alignment) do
                NativeElixirPdfUtilities.HtmlToPdf.AnchorLayout.align(
                  containing_block,
                  style,
                  border_width,
                  border_height,
                  margin
                )
              else
                {static_x, static_top}
              end

            axes = NativeElixirPdfUtilities.Validators.CssLogicalValidator.axes(containing_block)

            horizontal_start =
              if axes.inline_size == :width, do: axes.inline_start, else: axes.block_start

            vertical_start =
              if axes.inline_size == :height, do: axes.inline_start, else: axes.block_start

            target_x =
              cond do
                is_number(right) and is_number(left) and
                  horizontal_start == :right and
                    NativeElixirPdfUtilities.Validators.CssSizingValidator.margin_flags(
                      style,
                      :width
                    ) == {false, false} ->
                  containing_block.x + containing_block.width - right - margin.right -
                    border_width

                is_number(left) ->
                  containing_block.x + left + margin.left

                is_number(right) ->
                  containing_block.x + containing_block.width - right - margin.right -
                    border_width

                true ->
                  static_x + margin.left
              end

            target_top =
              cond do
                is_number(top) and is_number(bottom) and vertical_start == :bottom and
                    NativeElixirPdfUtilities.Validators.CssSizingValidator.margin_flags(
                      style,
                      :height
                    ) == {false, false} ->
                  containing_block.top - containing_block.height + bottom + margin.bottom +
                    border_height

                is_number(top) ->
                  containing_block.top - top - margin.top

                is_number(bottom) ->
                  containing_block.top - containing_block.height + bottom + margin.bottom +
                    border_height

                true ->
                  static_top - margin.top
              end

            auto_margin_offset =
              if is_number(left) and is_number(right),
                do:
                  NativeElixirPdfUtilities.Validators.CssSizingValidator.auto_margin_offset(
                    Map.put(
                      style,
                      :direction,
                      if(horizontal_start == :right, do: :rtl, else: :ltr)
                    ),
                    :width,
                    containing_block.width - left - right - border_width - margin.left -
                      margin.right,
                    :positioned
                  ),
                else: 0.0

            block_margin_offset =
              if is_number(top) and is_number(bottom),
                do:
                  NativeElixirPdfUtilities.Validators.CssSizingValidator.auto_margin_offset(
                    style,
                    :height,
                    containing_block.height - top - bottom - border_height - margin.top -
                      margin.bottom,
                    :positioned
                  ),
                else: 0.0

            existing_margin_offset =
              NativeElixirPdfUtilities.Validators.CssSizingValidator.auto_margin_offset(
                style,
                :width,
                containing_block.width - border_width - margin.left - margin.right,
                :flow
              )

            delta_x = target_x + auto_margin_offset - margin.left - existing_margin_offset
            delta_y = target_top - block_margin_offset - -margin.top

            boxes =
              boxes
              |> shift_layout_boxes(delta_x, delta_y)
              |> Enum.map(&Map.put(&1, :out_of_flow, true))

            z_index = :maps.get(:z_index, style, :auto)

            {:ok,
             %{
               z_index: z_index,
               index: index,
               boxes: boxes,
               bounds: %{
                 x: target_x + auto_margin_offset - margin.left,
                 top: target_top - block_margin_offset + margin.top,
                 width: border_width + margin.left + margin.right,
                 height: border_height + margin.top + margin.bottom
               },
               dialog_anchor:
                 if(:maps.get(:_dialog, style, false),
                   do: :maps.get(:_static_position_anchor, child, nil)
                 ),
               position: :maps.get(:position, style, :static)
             }}

          {:error, reason} ->
            {:error, reason}
        end

      false ->
        {:error, :invalid_layout}
    end
  end

  defp stretch_positioned_style(style, offsets, containing_block) do
    if :maps.get(:display, style, nil) == :image or Map.has_key?(style, :embedded_document) do
      style
    else
      style =
        case {:maps.get(:width, style, nil),
              resolved_offset(offsets.left, containing_block.width),
              resolved_offset(offsets.right, containing_block.width)} do
          {auto, left, right}
          when auto in [nil, :auto] and is_number(left) and is_number(right) ->
            target =
              max(
                containing_block.width - left - right -
                  horizontal_margin_size(style),
                0.0
              )

            Map.put(style, :width, declared_size_for_border_box(style, :width, target))

          _ ->
            style
        end

      case {:maps.get(:height, style, nil), resolved_offset(offsets.top, containing_block.height),
            resolved_offset(offsets.bottom, containing_block.height)} do
        {auto, top, bottom} when auto in [nil, :auto] and is_number(top) and is_number(bottom) ->
          target =
            max(
              containing_block.height - top - bottom - vertical_margin_size(style),
              0.0
            )

          Map.put(style, :height, declared_size_for_border_box(style, :height, target))

        _ ->
          style
      end
    end
  end

  defp declared_size_for_border_box(style, property, size) do
    case {:maps.get(:box_sizing, style, :content_box), property} do
      {:border_box, _property} -> size
      {_box_sizing, :width} -> max(size - horizontal_box_size(style), 0.0)
      {_box_sizing, :height} -> max(size - vertical_box_size(style), 0.0)
    end
  end

  defp relatively_shifted_boxes(boxes, style, _x, _y, available_width, _next_y) do
    case :maps.get(:position, style, :static) do
      :relative ->
        {delta_x, delta_y} =
          relative_translation(style, available_width, :maps.get(:_containing_height, style, nil))

        shifted =
          boxes
          |> shift_layout_boxes(delta_x, delta_y)
          |> Enum.map(&Map.put(&1, :_positioned_flow, true))

        # This private marker records flow geometry before the table's own
        # relative paint movement. Ancestor translations still move it normally.
        case :maps.get(:_measure_table_reference, style, nil) do
          reference when is_reference(reference) ->
            Enum.zip_with(boxes, shifted, fn source, moved ->
              if :maps.get(:table_measurement, source, nil) == reference, do: source, else: moved
            end)

          _ ->
            shifted
        end

      _ ->
        boxes
    end
  end

  defp resolved_offset(offset, available) do
    case offset do
      :auto -> nil
      {:percent, ratio} when is_number(available) -> ratio * available
      offset when is_number(offset) -> offset
      _ -> nil
    end
  end

  defp horizontal_margin_size(style) do
    margin = Map.get(style, :margin, edges(0.0))
    margin.left + margin.right
  end

  defp vertical_margin_size(style) do
    margin = Map.get(style, :margin, edges(0.0))
    margin.top + margin.bottom
  end

  defp stack_positioned_boxes(normal_boxes, positioned_entries, stacking_context?) do
    {background_boxes, content_boxes} =
      Enum.split_while(normal_boxes, &(Map.get(&1, :stacking_background, false) == true))

    sorted =
      Enum.sort_by(positioned_entries, fn entry ->
        z_index = if(is_integer(entry.z_index), do: entry.z_index, else: 0)
        {z_index, entry.index}
      end)

    {negative, nonnegative} =
      Enum.split_with(sorted, &(is_integer(&1.z_index) and &1.z_index < 0))

    negative_boxes = Enum.flat_map(negative, & &1.boxes)

    {content_boxes, nonnegative_boxes} =
      Enum.reduce(nonnegative, {content_boxes, []}, fn entry, {content, positioned} ->
        if entry.z_index == :auto and entry.dialog_anchor != nil do
          {before_anchor, after_anchor} =
            Enum.split_while(
              content,
              &(Map.get(&1, :_static_position_anchor) != entry.dialog_anchor)
            )

          {before_positioned, later_positioned} =
            Enum.split_while(
              after_anchor,
              &(not Map.get(&1, :_positioned_flow, false))
            )

          {before_anchor ++ before_positioned ++ entry.boxes ++ later_positioned, positioned}
        else
          {content, positioned ++ entry.boxes}
        end
      end)

    case stacking_context? do
      true -> background_boxes ++ negative_boxes ++ content_boxes ++ nonnegative_boxes
      false -> negative_boxes ++ background_boxes ++ content_boxes ++ nonnegative_boxes
    end
    |> Enum.reject(&Map.has_key?(&1, :_static_position_anchor))
  end

  defp mark_container_background(boxes, style, x, y, available_width, next_y) do
    margin = Map.get(style, :margin, edges(0.0))
    box_x = x + margin.left
    box_top = y - margin.top
    box_width = positioned_element_border_width(style, available_width)
    box_height = max(box_top - next_y - margin.bottom, 0.0)
    box_y = box_top - box_height

    {background, remaining} =
      Enum.split_while(boxes, fn box ->
        background_paints_area?(box, box_x, box_y, box_width, box_height)
      end)

    Enum.map(background, &Map.put(&1, :stacking_background, true)) ++ remaining
  end

  defp background_paints_area?(box, x, y, width, height) do
    case box do
      %{type: :rect, paint_layer: :container_background} ->
        approximately_equal?(box.x, x) and approximately_equal?(box.y, y) and
          approximately_equal?(box.width, width) and approximately_equal?(box.height, height)

      %{type: :image, paint_layer: :container_background, clip: clip} ->
        approximately_equal?(clip.x, x) and approximately_equal?(clip.y, y) and
          approximately_equal?(clip.width, width) and approximately_equal?(clip.height, height)

      _ ->
        false
    end
  end

  defp approximately_equal?(left, right) do
    is_number(left) and is_number(right) and abs(left - right) <= 0.0001
  end

  defp shift_layout_boxes(boxes, delta_x, delta_y) do
    NativeElixirPdfUtilities.HtmlToPdf.DrawingGeometry.translate_boxes(boxes, delta_x, delta_y)
  end

  # Reuse block layout for the popover's client area. Gutters narrow its
  # content width, while the authored outer box keeps the same dimensions.
  defp layout_popover_contents(children, style, x, top, width, metadata, previous \\ nil) do
    scrolling? =
      :maps.get(:_popover, style, false) and :maps.get(:overflow, style, nil) == :auto and
        :maps.get(:form_kind, style, nil) not in [:text, :textarea, :select, :listbox]

    available_width =
      if previous != nil and previous.vertical,
        do: max(width - 11.25, 0.0),
        else: width

    with {:ok, boxes, content_height} <-
           layout_block_content(children, style, x, top, available_width, metadata) do
      if scrolling? do
        # An intrinsic block height includes an automatic horizontal gutter.
        preferred_height =
          content_height + if(previous != nil and previous.horizontal, do: 11.25, else: 0.0)

        height =
          resolved_content_size(
            style,
            :height,
            :maps.get(:_containing_height, style, nil),
            preferred_height
          )

        content = %{
          x: x,
          top: top,
          width: width,
          height: height,
          content_height: content_height
        }

        case NativeElixirPdfUtilities.Validators.ScrollbarValidator.popover_geometry(
               boxes,
               content,
               style.padding,
               previous
             ) do
          {:paint, geometry} ->
            {:ok, boxes, preferred_height, geometry}

          {:relayout, geometry} ->
            layout_popover_contents(children, style, x, top, width, metadata, geometry)
        end
      else
        {:ok, boxes, content_height, nil}
      end
    end
  end

  defp prepare_regions(tree) do
    NativeElixirPdfUtilities.HtmlToPdf.RegionLayout.prepare(tree, fn nodes, style, width ->
      {nodes, positioned} = collect_positioned_children(nodes)

      if positioned == [] do
        metadata = %{flow_id: {:region, make_ref()}, orphans: 2, widows: 2}

        style =
          style
          |> Map.drop([:flow_from, :height, :region_fragment, :box_sizing])
          |> Map.put(:_flow_root, true)

        layout_block_content(nodes, style, 0.0, 0.0, width, metadata)
      else
        Diagnostics.error(:layout, :not_implemented, "named flows require in-flow content",
          module: __MODULE__,
          source: "flow-into"
        )
      end
    end)
  end

  defp layout_block_content(children, style, x, y, width, metadata) do
    case style do
      %{_region_paint: paint} ->
        NativeElixirPdfUtilities.HtmlToPdf.RegionLayout.place(paint, x, y)

      %{line_grid: :create} ->
        NativeElixirPdfUtilities.HtmlToPdf.LineRhythm.with_grid(style, y, fn ->
          flow_block_content(children, style, x, y, width, metadata)
        end)

      _ ->
        flow_block_content(children, style, x, y, width, metadata)
    end
  end

  defp flow_block_content(children, style, x, y, width, metadata) do
    if NativeElixirPdfUtilities.Validators.CssDisplayValidator.independent?(style) do
      FloatLayout.with_context(fn ->
        layout_owned_block_content(children, style, x, y, width, metadata)
      end)
    else
      layout_owned_block_content(children, style, x, y, width, metadata)
    end
  end

  defp layout_owned_block_content(children, style, x, y, width, metadata) do
    result =
      LineClamp.layout(
        style,
        fn ->
          layout_scoped_block_content(children, style, x, y, width, metadata)
        end,
        discard_region(style, y)
      )

    case result do
      {:ok, boxes, height} -> {:ok, boxes, FloatLayout.content_height(style, y, height)}
      error -> error
    end
  end

  defp discard_region(style, top) do
    if :maps.get(:continue, style, nil) == :discard do
      basis = :maps.get(:_containing_height, style, nil)
      height = resolved_content_size(style, :height, basis, nil)

      height =
        if height == nil do
          maximum = resolved_constraint_size(style, :max_height, basis)

          if is_number(maximum),
            do:
              resolved_content_size(
                style,
                :height,
                basis,
                if(:maps.get(:box_sizing, style, nil) == :border_box,
                  do: max(maximum - vertical_box_size(style), 0.0),
                  else: maximum
                )
              )
        else
          height
        end

      if is_number(height), do: %{top: top, height: height}
    end
  end

  defp layout_scoped_block_content(children, style, x, y, width, metadata) do
    children = used_edge_children(children, style, width)

    children =
      if Enum.any?(
           children,
           &NativeElixirPdfUtilities.Validators.CssMotionValidator.active?(&1.style)
         ) do
        reference = %{
          x: x,
          top: y,
          width: width,
          height:
            resolved_content_size(
              style,
              :height,
              Map.get(style, :_containing_height),
              Map.get(style, :_containing_height, 0.0)
            ) || 0.0
        }

        border = Map.get(style, :border_widths, edges(0.0))
        padding = Map.get(style, :padding, edges(0.0))

        reference =
          %{
            reference
            | x: reference.x - border.left - padding.left,
              top: reference.top + border.top + padding.top,
              width: reference.width + border.left + border.right + padding.left + padding.right,
              height: reference.height + border.top + border.bottom + padding.top + padding.bottom
          }
          |> Map.put(
            :offset_box_style,
            Map.take(style, [:border_widths, :padding, :margin, :border_radius])
          )
          |> Map.put(:offset_position_box, :content_box)

        Enum.map(children, fn child ->
          if NativeElixirPdfUtilities.Validators.CssMotionValidator.active?(child.style),
            do: %{child | style: Map.put(child.style, :_offset_reference, reference)},
            else: child
        end)
      else
        children
      end

    key = {__MODULE__, :svg_containing_height}
    previous = Process.get(key)
    height = resolved_content_size(style, :height, previous, nil)
    Process.put(key, height)

    try do
      resolved =
        if :maps.get(:_math_flow_requires_inline_size, style, false),
          do: MathLayout.resolve_block_flow(children, width),
          else: {:ok, children}

      with {:ok, children} <- resolved do
        do_layout_block_content(children, style, x, y, width, metadata)
      end
    after
      if is_nil(previous), do: Process.delete(key), else: Process.put(key, previous)
    end
  end

  # Block, inline and flex hosts place the same validated child viewport in the
  # allocated content box; the child's clip and resource/link scope stay local.
  defp layout_embedded_document(surface, x, top, width, height, metadata, style) do
    with {:ok, group} <- EmbeddedViewport.layout(surface, width, height) do
      group =
        group
        |> Map.put(:viewport_paint_role, :maps.get(:role, group, nil))
        |> Map.put(:role, :embedded_viewport_host)
        |> Map.put(:x, x)
        |> Map.put(:y, top - height)
        |> Map.put(:transform, {1, 0, 0, 1, x, top - height})
        |> Map.merge(metadata)
        |> NativeElixirPdfUtilities.HtmlToPdf.Visibility.mark(style)

      {:ok, [group], height}
    end
  end

  defp do_layout_block_content(children, style, x, y, width, metadata) do
    style =
      Map.put(
        style,
        :_inline_available_height,
        definite_content_height(style, width, :maps.get(:_containing_height, style, nil))
      )

    cond do
      Map.has_key?(style, :_color_state) ->
        {:ok, [], max(10.5 - vertical_box_size(style), 0.0)}

      Map.has_key?(style, :embedded_document) ->
        surface = style.embedded_document

        height =
          resolved_content_size(
            style,
            :height,
            :maps.get(:_containing_height, style, nil),
            elem(EmbeddedViewportValidator.intrinsic_size(), 1)
          )

        layout_embedded_document(surface, x, y, width, height, metadata, style)

      NativeElixirPdfUtilities.HtmlToPdf.ColumnLayout.enabled?(style) ->
        NativeElixirPdfUtilities.HtmlToPdf.ColumnLayout.layout(
          children,
          style,
          x,
          y,
          width,
          fn children, style, x, y, width ->
            FloatLayout.with_context(fn ->
              if is_map_key(style, :line_grid) or is_map_key(style, :line_snap) do
                NativeElixirPdfUtilities.HtmlToPdf.LineRhythm.reset_origin(fn ->
                  do_layout_block_content(children, style, x, y, width, metadata)
                end)
              else
                do_layout_block_content(children, style, x, y, width, metadata)
              end
            end)
          end,
          &column_rule_boxes/4
        )

      :maps.get(:_fieldset, style, false) ->
        padding = Map.get(style, :padding, edges(0.0))
        border = Map.get(style, :border_widths, edges(0.0))
        used_style = style |> Map.put(:margin, edges(0.0)) |> Map.delete(:margin_inline_auto)

        with {:ok, boxes, next_y} <-
               layout_fieldset(
                 %{type: :element, style: used_style, children: children},
                 x - border.left - padding.left,
                 y + border.top + padding.top,
                 width + horizontal_box_size(style)
               ) do
          {:ok, boxes, y + border.top + padding.top - next_y - vertical_box_size(style)}
        end

      :maps.get(:_fieldset_content_display, style, nil) in [:flex, :grid] ->
        display = style._fieldset_content_display

        inner_style =
          style
          |> Map.drop([:width, :height, :min_height, :max_height, :min_width, :max_width])
          |> Map.put(:display, display)
          |> Map.put(:margin, edges(0.0))
          |> Map.put(:padding, edges(0.0))
          |> Map.put(:border_widths, edges(0.0))

        result =
          if display == :flex,
            do: layout_flex(inner_style, children, x, y, width),
            else: layout_grid(inner_style, children, x, y, width)

        case result do
          {:ok, boxes, next_y} -> {:ok, tag_boxes(boxes, metadata), y - next_y}
          error -> error
        end

      true ->
        case inline_runs(children, style) do
          {:ok, runs} ->
            {boxes, content_height} = inline_text_boxes(runs, style, x, y, width, metadata)
            {:ok, boxes, content_height}

          {:error, _reason} ->
            {normal, floats} = FloatLayout.extract_inline(children)

            case if(floats != [], do: inline_runs(normal, style), else: :block_flow) do
              {:ok, runs} ->
                layout_inline_floats(floats, runs, style, x, y, width, metadata)

              _ ->
                with {:ok, boxes, next_y} <- layout_block_flow(children, style, x, y, width) do
                  {:ok, boxes, y - next_y}
                end
            end
        end
    end
  end

  # A source float can begin on the current inline line. Its insertion prefix
  # uses the same fitter and metrics as the final paragraph, including exclusions
  # from earlier floats. Native source runs remain in their original order.
  defp layout_inline_floats(floats, runs, style, x, y, width, metadata) do
    float_boxes =
      Enum.flat_map(floats, fn entry ->
        prefix = inline_runs(entry.prefix, style) |> layout_value()

        prefix =
          FloatLayout.inherit_exclusions(prefix, style, x, y, width, fn line ->
            inline_line_height(line, style, width)
          end)

        lines = if prefix == [], do: [], else: inline_lines(prefix, width)
        last = List.last(lines) || []
        height = if lines == [], do: 0.0, else: inline_content_height(prefix, lines, style, width)
        line_height = if lines == [], do: 0.0, else: inline_line_height(last, style, width)

        clearances =
          Enum.reduce(lines, 0.0, fn line, total ->
            total +
              Enum.find_value(line, 0.0, fn run ->
                case Map.get(run, :_float_line) do
                  %{clearance: clearance} -> clearance
                  nil -> nil
                end
              end)
          end)

        top = y - height + line_height - clearances
        preceding = if last == [], do: 0.0, else: inline_line_width(last, width)

        float_style =
          entry.node.style
          |> Map.put(:_float_preceding_width, preceding)
          |> Map.put(:_float_line_height, max(line_height, style.line_height))

        {:ok, paint, _} =
          layout_block(%{entry.node | style: float_style}, x, top, width) |> layout_value()

        paint
      end)

    {text_boxes, height} = inline_text_boxes(runs, style, x, y, width, metadata)
    {:ok, float_boxes ++ text_boxes, height}
  end

  defp layout_block_flow(children, style, x, y, width) do
    result =
      children
      |> group_inline_flow_children(:maps.get(:_inline_available_height, style, nil))
      |> NativeElixirPdfUtilities.HtmlToPdf.InitialLetter.forward_pseudo(style)
      |> then(fn children ->
        if is_map_key(style, :_reading_scope) do
          Enum.with_index(children, fn child, index -> Map.put(child, :_reading_index, index) end)
        else
          children
        end
      end)
      |> Enum.reduce_while(
        {:ok, [], y, nil, 0.0, :maps.get(:_initial_exclusion_region, style, nil)},
        fn child,
           {:ok, boxes, current_y, previous_margin_bottom, previous_line_clearance, exclusion} ->
          if LineClamp.exhausted?() do
            LineClamp.discard(child)

            {:cont,
             {:ok, boxes, current_y, previous_margin_bottom, previous_line_clearance, exclusion}}
          else
            {margin_top, margin_bottom} = flow_child_vertical_margins(child, style)

            collapsed_margin =
              if not is_nil(get_in(child, [:style, :_static_position_anchor])) or
                   FloatLayout.floating?(Map.get(child, :style, %{})),
                 do: 0.0,
                 else:
                   collapsed_sibling_margin(
                     previous_margin_bottom,
                     MarginGeometry.edge(:maps.get(:style, child, %{}), :top)
                   )

            clearance =
              max(
                MarginGeometry.distance(
                  previous_margin_bottom || :maps.get(:_ruby_clearance, style, 0.0)
                ) + margin_top -
                  collapsed_margin + previous_line_clearance,
                0.0
              )

            child =
              case child do
                %{style: child_style} ->
                  %{child | style: Map.put(child_style, :_ruby_clearance, clearance)}

                child ->
                  child
              end

            flow_style = Map.put(style, :_ruby_clearance, clearance)
            child_style = Map.get(child, :style, flow_style)

            {child_style, flow_y} =
              NativeElixirPdfUtilities.HtmlToPdf.InitialLetter.flow_context(
                child_style,
                exclusion,
                current_y + collapsed_margin
              )

            child = if Map.has_key?(child, :style), do: %{child | style: child_style}, else: child

            flow_style =
              if Map.has_key?(child_style, :_initial_exclusion_region),
                do:
                  Map.put(
                    flow_style,
                    :_initial_exclusion_region,
                    child_style._initial_exclusion_region
                  ),
                else: Map.delete(flow_style, :_initial_exclusion_region)

            result =
              NativeElixirPdfUtilities.HtmlToPdf.ColumnLayout.with_prefix(
                boxes,
                fn ->
                  layout_flow_child(child, flow_style, x, flow_y, width)
                end,
                true
              )

            case result do
              {:ok, child_boxes, next_y} ->
                child_boxes =
                  case child do
                    %{_reading_index: index} ->
                      NativeElixirPdfUtilities.HtmlToPdf.ReadingFlow.attach(
                        child_boxes,
                        style,
                        %{style: child_style, index: index},
                        :block
                      )

                    _ ->
                      child_boxes
                  end

                {next_y, next_margin_bottom} =
                  cond do
                    child_boxes != [] and
                        Enum.all?(child_boxes, &Map.has_key?(&1, :_static_position_anchor)) ->
                      {next_y, previous_margin_bottom}

                    FloatLayout.floating?(child_style) ->
                      {current_y, previous_margin_bottom}

                    get_in(child, [:style, :_collapses_through]) == true ->
                      child_style = child.style

                      strut =
                        MarginGeometry.join(
                          previous_margin_bottom || 0.0,
                          MarginGeometry.join(
                            MarginGeometry.edge(child_style, :top),
                            MarginGeometry.edge(child_style, :bottom)
                          )
                        )

                      {current_y + MarginGeometry.distance(previous_margin_bottom || 0.0) -
                         MarginGeometry.distance(strut), strut}

                    true ->
                      {next_y,
                       following_sibling_margin(
                         child_boxes,
                         previous_margin_bottom,
                         MarginGeometry.edge(:maps.get(:style, child, %{}), :top),
                         MarginGeometry.edge(:maps.get(:style, child, %{}), :bottom)
                       )}
                  end

                boxes = keep_interrupted_inline_start(boxes, child_boxes, next_y)
                line_clearance = following_ruby_clearance(child_boxes, next_y + margin_bottom)

                exclusion =
                  NativeElixirPdfUtilities.HtmlToPdf.InitialLetter.following_exclusion(
                    child_boxes,
                    next_y,
                    exclusion
                  )

                {:cont,
                 {:ok, Enum.reverse(child_boxes, boxes), next_y, next_margin_bottom,
                  line_clearance, exclusion}}

              {:error, reason} ->
                {:halt, {:error, reason}}
            end
          end
        end
      )

    case result do
      {:ok, boxes, next_y, _margin_bottom, _line_clearance, exclusion} ->
        next_y =
          if exclusion != nil and
               (:maps.get(:_root_element, style, false) or
                  NativeElixirPdfUtilities.Validators.CssDisplayValidator.independent?(style)),
             do: min(next_y, exclusion.bottom),
             else: next_y

        {:ok, position_split_inline_contexts(Enum.reverse(boxes), width), next_y}

      {:error, reason} ->
        {:error, reason}
    end
  end

  # The source inline's leading fragment and the first block line share the
  # initial print reservation. A cut must not leave that initial fragment alone.
  # The accumulator is reversed, so only the last leading line is inspected.
  # Ruby can use the preceding flow's empty lower leading. Measure that
  # actual preceding paint, rather than subtracting leading from every ruby
  # line, including the first line of a document or a positioned ruby owner.
  defp following_ruby_clearance(boxes, flow_bottom) do
    bottom =
      Enum.reduce(boxes, nil, fn box, lowest ->
        if :maps.get(:out_of_flow, box, false) or box.type == :flow_marker do
          lowest
        else
          bottom =
            case box do
              %{
                type: :text,
                y: y,
                font_size: size,
                font_face: %{descent: descent, units_per_em: units}
              } ->
                y - round(-descent / units * size / @css_pixel_points) * @css_pixel_points

              _ ->
                elem(PageGeometry.box_vertical_bounds(box), 1)
            end

          if lowest == nil, do: bottom, else: min(lowest, bottom)
        end
      end)

    if bottom == nil, do: 0.0, else: max(bottom - flow_bottom, 0.0)
  end

  defp keep_interrupted_inline_start(previous, following, bottom) do
    case {previous, following} do
      {[%{interrupted_inline_start: true, fragment_id: id} | _], [_ | _]} ->
        {line, before} = Enum.split_while(previous, &(Map.get(&1, :fragment_id) == id))

        top =
          line
          |> Enum.map(&PageGeometry.box_vertical_bounds/1)
          |> Enum.map(&elem(&1, 0))
          |> Enum.max()

        first =
          Enum.find(
            following,
            &(Map.get(&1, :out_of_flow, false) != true and Map.has_key?(&1, :line_box_height))
          )

        first_bottom =
          if first == nil, do: bottom, else: elem(PageGeometry.box_vertical_bounds(first), 1)

        Enum.map(line, &Map.put(&1, :block_placement_height, max(top - first_bottom, 0.0))) ++
          before

      _ ->
        previous
    end
  end

  defp flow_child_vertical_margins(child, parent_style) do
    case {:maps.get(:display, parent_style, nil), child} do
      {parent_display, %{type: :element, style: %{display: display} = style}}
      when parent_display in [:block, :table_cell] and
             display not in [:none, :inline, :line_break, :soft_break] ->
        margin = Map.get(style, :margin, edges(0.0))
        {margin.top, margin.bottom}

      _ ->
        {0.0, 0.0}
    end
  end

  defp collapsed_sibling_margin(previous_margin_bottom, margin_top) do
    if previous_margin_bottom == nil do
      0.0
    else
      MarginGeometry.distance(previous_margin_bottom) + MarginGeometry.distance(margin_top) -
        MarginGeometry.distance(MarginGeometry.join(previous_margin_bottom, margin_top))
    end
  end

  defp following_sibling_margin(child_boxes, previous_margin_bottom, margin_top, margin_bottom) do
    case child_boxes do
      [] ->
        MarginGeometry.join(
          previous_margin_bottom || 0.0,
          MarginGeometry.join(margin_top, margin_bottom)
        )

      _ ->
        margin_bottom
    end
  end

  defp layout_flow_child(child, style, x, y, width) do
    result =
      case child do
        %{type: :inline_flow, children: children} ->
          layout_inline_flow(children, style, x, y, width)

        %{style: child_style} ->
          child = %{child | style: with_containing_axes(child_style, style)}

          child_style = child.style

          case :maps.get(:_inline_available_height, style, nil) do
            height when is_number(height) ->
              layout_block(
                %{child | style: Map.put(child_style, :_containing_height, height)},
                x,
                y,
                width
              )

            _ ->
              layout_block(child, x, y, width)
          end
      end

    case result do
      {:ok, boxes, next_y} ->
        atomic? =
          case child do
            %{style: %{display: :image}} ->
              true

            %{style: style} ->
              Map.has_key?(style, :svg_scene) or Map.has_key?(style, :embedded_document)

            _ ->
              false
          end

        if not atomic? or LineClamp.place_atomic(y, next_y) do
          boxes =
            inherit_split_inline_contexts(boxes, :maps.get(:split_inline_contexts, child, []))

          {:ok, boxes, next_y}
        else
          {:ok, [], y}
        end

      error ->
        error
    end
  end

  defp inherit_split_inline_contexts(boxes, contexts) do
    if contexts == [] do
      boxes
    else
      Enum.map(
        boxes,
        &Map.update(&1, :split_inline_contexts, contexts, fn current -> contexts ++ current end)
      )
    end
  end

  defp position_split_inline_contexts(boxes, width) do
    if Enum.any?(boxes, &Map.has_key?(&1, :split_inline_contexts)) do
      boxes
      |> Enum.map(fn box ->
        case Map.pop(box, :split_inline_contexts) do
          {nil, box} -> box
          {contexts, box} -> Map.put(box, :inline_positioning_contexts, contexts)
        end
      end)
      |> position_inline_contexts(width)
      |> Enum.map(fn box ->
        if :maps.get(:role, box, nil) == :inline_context_fragment,
          do: box |> Map.put(:width, 0.0) |> Map.drop([:link_url, :link_destination]),
          else: box
      end)
    else
      boxes
    end
  end

  defp group_inline_flow_children(children, containing_height) do
    {groups, pending} =
      Enum.reduce(children, {[], []}, fn child, acc ->
        case child do
          %{type: :element, style: %{display: :inline} = inline_style, children: nested} ->
            case group_inline_flow_children(nested, containing_height) do
              [] ->
                append_inline_flow_group(child, acc)

              [%{type: :inline_flow}] ->
                append_inline_flow_group(child, acc)

              nested_groups ->
                if inline_fragments_need_box?(inline_style) do
                  # Splitting creates both inline ends even when the source has
                  # no text there. Their authored edge padding/borders still paint.
                  nested_groups =
                    if hd(nested_groups).type == :inline_flow,
                      do: nested_groups,
                      else: [%{type: :inline_flow, children: []} | nested_groups]

                  nested_groups =
                    if List.last(nested_groups).type == :inline_flow,
                      do: nested_groups,
                      else: nested_groups ++ [%{type: :inline_flow, children: []}]

                  last = length(nested_groups) - 1

                  context = %{
                    id: make_ref(),
                    split_inline: true,
                    style: Map.put(inline_style, :_containing_height, containing_height),
                    positioned_children: :maps.get(:positioned_children, child, [])
                  }

                  nested_groups =
                    Enum.with_index(nested_groups, fn group, index ->
                      group =
                        case group do
                          %{type: :inline_flow, children: contents} ->
                            fragment_style =
                              Enum.reduce(
                                [:padding, :border_widths, :margin],
                                inline_style,
                                fn key, style ->
                                  value = Map.get(style, key, edges(0.0))

                                  Map.put(style, key, %{
                                    value
                                    | left: if(index == 0, do: value.left, else: 0.0),
                                      right: if(index == last, do: value.right, else: 0.0)
                                  })
                                end
                              )
                              |> Map.put(:position, :static)
                              |> Map.put(:_split_inline_fragment, true)

                            fragment_style =
                              if index == 0,
                                do: fragment_style,
                                else: Map.delete(fragment_style, :html_target)

                            fragment =
                              child
                              |> Map.put(:children, contents)
                              |> Map.put(:style, fragment_style)
                              |> Map.put(:split_inline_start, index == 0)
                              |> Map.delete(:positioned_children)

                            fragment =
                              if :maps.get(:background_image, inline_style, nil) == nil and
                                   not Map.has_key?(inline_style, :background_images),
                                 do: fragment,
                                 else:
                                   fragment
                                   |> Map.put(:split_inline_background_id, context.id)
                                   |> Map.put(:split_inline_source_style, inline_style)

                            fragment =
                              if :maps.get(:position, inline_style, :static) == :relative,
                                do:
                                  fragment
                                  |> Map.put(:split_inline_contexts, [context])
                                  |> Map.put(:split_inline_text, true),
                                else: fragment

                            %{group | children: [fragment]}

                          group ->
                            group
                        end

                      group =
                        if group.type != :inline_flow and
                             :maps.get(:position, inline_style, :static) == :relative do
                          Map.update(group, :split_inline_contexts, [context], &[context | &1])
                        else
                          group
                        end

                      group
                    end)

                  Enum.reduce(nested_groups, acc, &append_inline_flow_group/2)
                else
                  Enum.reduce(nested_groups, acc, &append_inline_flow_group/2)
                end
            end

          _ ->
            append_inline_flow_group(child, acc)
        end
      end)

    groups =
      case pending do
        [] -> groups
        pending -> [%{type: :inline_flow, children: Enum.reverse(pending)} | groups]
      end

    Enum.reverse(groups)
  end

  # Neutral ancestors already pass inherited text properties to their real
  # descendants. Only an observable owner needs distinct inline box fragments.
  defp inline_fragments_need_box?(style) do
    :maps.get(:background_color, style, nil) != nil or
      :maps.get(:background_image, style, nil) != nil or Map.has_key?(style, :background_images) or
      :maps.get(:position, style, :static) != :static or
      :maps.get(:vertical_align, style, :baseline) != :baseline or
      Enum.any?(
        [:link_url, :link_destination, :html_target, :publishing_anchor],
        &(Map.get(style, &1) != nil)
      ) or
      Enum.any?([:padding, :margin, :border_widths], fn key ->
        Enum.any?(Map.get(style, key, edges(0.0)), fn {_side, value} -> value != 0 end)
      end)
  end

  defp append_inline_flow_group(child, {groups, pending}) do
    case child do
      %{type: :inline_flow, children: nested} ->
        {groups, Enum.reverse(nested, pending)}

      _ ->
        case inline_flow_child?(child) do
          true ->
            {groups, [child | pending]}

          false ->
            groups =
              case pending do
                [] -> groups
                pending -> [%{type: :inline_flow, children: Enum.reverse(pending)} | groups]
              end

            {[child | groups], []}
        end
    end
  end

  defp inline_flow_child?(child) do
    case child do
      %{type: :text} ->
        true

      %{type: :element, style: %{display: :image, image_display: :inline}} ->
        true

      %{type: :element, style: %{display: display}} ->
        display in [
          :inline,
          :inline_block,
          :inline_flex,
          :inline_grid,
          :inline_table,
          :line_break,
          :soft_break,
          :none
        ]
    end
  end

  # CSS 2.1 §8.3.1. A preserved segment break creates a line box even
  # when there is no ink. Margin collapse and inline layout must agree.
  defp line_forming_text?(text, style) do
    text != "" and
      (HtmlValidator.trim_ascii_whitespace(text) != "" or
         case NativeElixirPdfUtilities.Validators.CssWhiteSpaceValidator.collapse_mode(style) do
           mode when mode in [:preserve, :preserve_spaces, :break_spaces] -> true
           :preserve_breaks -> String.contains?(text, ["\r", "\n"])
           _ -> false
         end)
  end

  defp layout_inline_flow(children, style, x, y, width, metadata \\ %{}) do
    with {:ok, runs} <- inline_runs(children, style) do
      case Enum.any?(runs, fn run ->
             :maps.get(:type, run, nil) in [
               :inline_block,
               :inline_image,
               :inline_positioning_marker,
               :soft_break
             ] or
               :maps.get(:hard_break, run, false) or
               line_forming_text?(run.text, run.style)
           end) do
        true ->
          metadata = Map.merge(%{flow_id: {:inline_flow, x, y}, fragment_lines: true}, metadata)

          metadata =
            if Enum.any?(children, &Map.get(&1.style, :_split_inline_fragment, false)),
              do: Map.put(metadata, :split_inline_fragment, true),
              else: metadata

          {boxes, content_height} = inline_text_boxes(runs, style, x, y, width, metadata)

          boxes =
            if Enum.any?(children, &Map.get(&1, :split_inline_start, false)),
              do: Enum.map(boxes, &Map.put(&1, :interrupted_inline_start, true)),
              else: boxes

          {:ok, boxes, y - content_height}

        false ->
          {:ok, [], y}
      end
    end
  end

  defp svg_content_size(style, available_width) do
    scene = style.svg_scene
    height = Process.get({__MODULE__, :svg_containing_height})

    case SvgScene.measure(scene, available_width || 0.0, height) do
      {:ok, viewport} ->
        apply_image_size_constraints(
          style,
          viewport.width,
          viewport.height,
          viewport.intrinsic_ratio || 1.0,
          available_width,
          height,
          is_nil(viewport.intrinsic_ratio) or
            (scene.style.svg_width != :auto and scene.style.svg_height != :auto)
        )

      {:error, _} = error ->
        throw({:render_resource_limit, error})
    end
  end

  defp svg_drawing_boxes(style, box_x, box_top, content_width, content_height) do
    padding = Map.get(style, :padding, edges(0.0))
    border = Map.get(style, :border_widths, edges(0.0))
    box_width = content_width + horizontal_box_size(style)
    box_height = content_height + vertical_box_size(style)

    scene = %{
      style.svg_scene
      | style:
          Map.merge(
            style.svg_scene.style,
            %{svg_width: {:points, content_width}, svg_height: {:points, content_height}}
          )
    }

    case SvgScene.paint(scene, content_width) do
      {:ok, measured} ->
        background = background_box(style, 0.0, 0.0, box_width, box_height)

        artwork =
          case measured.image do
            nil ->
              []

            image ->
              fitted_image_boxes(
                style,
                border.left + padding.left,
                border.bottom + padding.bottom,
                content_width,
                content_height,
                image
              )
              |> Enum.map(fn box ->
                if :maps.get(:link_url, style, nil) != nil or
                     :maps.get(:link_destination, style, nil) != nil do
                  box
                  |> Map.merge(Map.take(style, [:link_url, :link_destination]))
                  |> Map.put(
                    :link_rect,
                    %{x: 0.0, y: 0.0, width: box_width, height: box_height}
                  )
                else
                  box
                end
              end)
          end

        if box_width > 0 and box_height > 0 do
          shift_layout_boxes(background ++ artwork, box_x, box_top - box_height)
        else
          []
        end

      {:error, _} = error ->
        throw({:render_resource_limit, error})
    end
  end

  defp layout_image(style, x, y, width) do
    margin = Map.get(style, :margin, edges(0.0, 0.0, :maps.get(:margin_after, style, 0.0), 0.0))
    padding = Map.get(style, :padding, edges(0.0))
    border_widths = Map.get(style, :border_widths, edges(0.0))

    {content_width, content_height} =
      image_content_size(style, width, :maps.get(:_containing_height, style, nil))

    box_x = x + margin.left
    box_top = y - margin.top

    box_width =
      content_width + border_widths.left + padding.left + padding.right + border_widths.right

    box_height =
      border_widths.top + padding.top + content_height + padding.bottom + border_widths.bottom

    available_box_width = width - margin.left - margin.right

    box_x =
      case :maps.get(:margin_inline_auto, style, nil) do
        %{left: true, right: true} -> box_x + max(available_box_width - box_width, 0.0) / 2
        %{left: true, right: false} -> box_x + max(available_box_width - box_width, 0.0)
        _ -> box_x
      end

    flow_metadata =
      style
      |> break_metadata()
      |> Map.put(:flow_id, {:image, box_x, box_top})

    background_box =
      style
      |> background_box(box_x, box_top - box_height, box_width, box_height)
      |> tag_boxes(flow_metadata)

    image_boxes =
      fitted_image_boxes(
        style,
        box_x + border_widths.left + padding.left,
        box_top - border_widths.top - padding.top - content_height,
        content_width,
        content_height,
        :maps.get(:image, style, :deferred)
      )
      |> tag_boxes(flow_metadata)
      |> Enum.map(fn box ->
        if is_binary(:maps.get(:link_url, style, nil)) do
          box
          |> Map.put(:link_url, style.link_url)
          |> Map.put(:link_rect, %{
            x: box_x,
            y: box_top - box_height,
            width: box_width,
            height: box_height
          })
        else
          box
        end
      end)

    next_y = box_top - box_height - margin.bottom
    extents = embedded_extent_boxes(box_x, box_top, box_width, box_height, margin, flow_metadata)

    boxes =
      attach_html_target(style, background_box ++ image_boxes ++ extents, box_x, box_top)
      |> then(
        &mark_box_geometry(style, &1, %{
          x: box_x,
          top: box_top,
          width: box_width,
          height: box_height
        })
      )

    {:ok, boxes, next_y}
  end

  # Invisible border-box extents still determine an embedded document's scroll
  # area. Existing nonpainting markers retain that geometry without extra paint.
  defp embedded_extent_boxes(x, top, width, height, margin, metadata) do
    case ResourceContext.current() do
      %{depth: depth} when depth > 0 ->
        [
          %{
            type: HtmlValidator.reserve_layout_box(:flow_marker),
            x: x + width + max(margin.right, 0),
            y: top - height - max(margin.bottom, 0),
            width: 0.0,
            height: height + max(margin.bottom, 0),
            role: :embedded_extent
          }
          |> Map.merge(metadata)
        ]

      _ ->
        []
    end
  end

  # A definite inline size transfers through the preferred ratio before child
  # percentages resolve, even when the parent's authored height is automatic.
  defp definite_content_height(style, content_width, containing_height) do
    height = resolved_content_size(style, :height, containing_height, nil)

    if height == nil and :maps.get(:aspect_ratio, style, nil) not in [nil, :auto] do
      ratio = NativeElixirPdfUtilities.Validators.CssSizingValidator.preferred_ratio(style)
      fallback = ratio_content_size(style, content_width, ratio, :height)
      resolved_content_size(style, :height, containing_height, fallback)
    else
      height
    end
  end

  defp ratio_content_size(style, size, ratio, target_axis) do
    if NativeElixirPdfUtilities.Validators.CssSizingValidator.ratio_box(style) == :border_box do
      {source_decoration, target_decoration} =
        if target_axis == :height,
          do: {horizontal_box_size(style), vertical_box_size(style)},
          else: {vertical_box_size(style), horizontal_box_size(style)}

      max(
        HtmlValidator.aspect_ratio_dimension(
          size + source_decoration,
          ratio,
          target_axis,
          :layout
        ) - target_decoration,
        0.0
      )
    else
      HtmlValidator.aspect_ratio_dimension(size, ratio, target_axis, :layout)
    end
  end

  defp image_content_size(style) do
    image_content_size(style, nil, nil)
  end

  defp image_content_size(style, available_width, available_height) do
    {natural_width, natural_height, natural_ratio} =
      case :maps.get(:image, style, nil) do
        nil ->
          # HTML auto-sizes applies size containment: the UA intrinsic fallback
          # is 300 by 150 CSS pixels, without an intrinsic aspect ratio.
          {225.0, 112.5, nil}

        image ->
          dimensions = image_view_box(style, image)

          {natural_width, natural_height} =
            case dimensions do
              nil -> {image.width, image.height}
              {_left, _top, width, height} -> {width, height}
            end

          ratio =
            cond do
              Map.has_key?(image, :svg_document_image) and
                  (natural_width == 0 or natural_height == 0) ->
                nil

              natural_height == 0 and dimensions != nil ->
                nil

              natural_height == 0 ->
                image.width_px / image.height_px

              true ->
                natural_width / natural_height
            end

          {natural_width, natural_height, ratio}
      end

    ratio =
      NativeElixirPdfUtilities.Validators.CssSizingValidator.preferred_ratio(style, natural_ratio)

    style =
      if Enum.any?(
           [:width, :height, :min_width, :max_width, :min_height, :max_height],
           &match?({:css_intrinsic_size, _}, Map.get(style, &1))
         ) do
        definite_width = resolved_content_size(style, :width, available_width, nil)
        definite_height = resolved_content_size(style, :height, available_height, nil)

        intrinsic_width =
          if is_number(definite_height) and is_number(ratio),
            do: ratio_content_size(style, definite_height, ratio, :width),
            else: natural_width

        intrinsic_height =
          if is_number(definite_width) and is_number(ratio),
            do: ratio_content_size(style, definite_width, ratio, :height),
            else: natural_height

        border_box? = :maps.get(:box_sizing, style, nil) == :border_box
        width = intrinsic_width + if(border_box?, do: horizontal_box_size(style), else: 0.0)
        height = intrinsic_height + if(border_box?, do: vertical_box_size(style), else: 0.0)

        style
        |> Map.put(:_intrinsic_widths, %{min_content: width, max_content: width, auto: width})
        |> Map.put(:_intrinsic_heights, %{min_content: height, max_content: height, auto: height})
      else
        style
      end

    width = resolved_content_size(style, :width, available_width, nil)
    height = resolved_content_size(style, :height, available_height, nil)

    {content_width, content_height} =
      case {width, height} do
        {width, height} when is_number(width) and is_number(height) ->
          {width, height}

        {width, _height} when is_number(width) ->
          {width,
           if(is_nil(ratio),
             do: natural_height,
             else: ratio_content_size(style, width, ratio, :height)
           )}

        {_width, height} when is_number(height) ->
          {if(is_nil(ratio),
             do: natural_width,
             else: ratio_content_size(style, height, ratio, :width)
           ), height}

        _ ->
          {natural_width, natural_height}
      end

    apply_image_size_constraints(
      style,
      content_width,
      content_height,
      ratio,
      available_width,
      available_height,
      is_nil(ratio) or is_number(width) or is_number(height)
    )
  end

  defp layout_grid(style, children, x, y, width, previous \\ nil) do
    case style do
      %{_grid_lanes: true} -> layout_grid_lanes(style, children, x, y, width)
      _ -> layout_grid_tracks(style, children, x, y, width, previous)
    end
  end

  defp layout_grid_lanes(style, children, x, top, available) do
    margin = style.margin
    padding = style.padding
    border = style.border_widths
    box_x = x + margin.left
    box_top = top - margin.top
    x = box_x + padding.left + border.left
    y = box_top - padding.top - border.top
    available = available - margin.left - margin.right

    width =
      resolved_content_size(style, :width, available, available - horizontal_box_size(style))

    height = resolved_content_size(style, :height, Map.get(style, :_containing_height), nil)
    style = GridTracks.expand(style, width, height)

    axis =
      if Map.get(style, :grid_template_columns, []) == [] and
           Map.get(style, :grid_template_rows, []) != [],
         do: :row,
         else: :column

    with {:ok, items} <- grid_items(children) do
      items = Enum.map(items, &GridTracks.place_lines(&1, style))
      {items, style} = GridTracks.prepend_implicit(items, style)

      {starts, ends, track_gap, stack_gap, basis, measure} =
        case axis do
          :column ->
            {:column_start, :column_end, grid_column_gap(style), grid_row_gap(style), width,
             &place_column_lane_item/8}

          :row ->
            {:row_start, :row_end, grid_row_gap(style), grid_column_gap(style), height,
             &place_row_lane_item/8}
        end

      count =
        length(
          Map.get(
            style,
            if(axis == :column, do: :grid_template_columns, else: :grid_template_rows),
            []
          )
        )

      items =
        Enum.map(items, fn item ->
          start = Map.fetch!(item, starts)
          finish = Map.fetch!(item, ends)
          span = grid_axis_span(start, finish)
          start = grid_line_start(start, finish)
          Map.merge(item, %{lane_start: start, lane_span: span})
        end)
        |> Enum.sort_by(fn item -> {Map.get(item.style, :order, 0), item.index} end)

      count =
        Enum.reduce(items, max(count, 1), fn item, count ->
          start = if is_integer(item.lane_start), do: item.lane_start, else: 1
          max(count, start + item.lane_span - 1)
        end)

      HtmlValidator.reserve_render_resource(:max_entries, count, :layout)
      tracks = grid_tracks(style, axis, count)

      # An auto item contributes to every lane it could occupy, independently
      # of its eventual placement. Definite placements contribute only there.
      candidates =
        Enum.flat_map(items, fn item ->
          starts_at =
            if is_integer(item.lane_start),
              do: [item.lane_start],
              else: 1..(count - item.lane_span + 1)

          Enum.map(starts_at, fn first ->
            Map.merge(item, %{starts => first, ends => first + item.lane_span})
          end)
        end)

      HtmlValidator.reserve_render_resource(:max_work, length(candidates), :layout)
      intrinsics = grid_axis_intrinsics(candidates, tracks, track_gap, axis)
      sizes = resolve_grid_track_sizes(tracks, intrinsics, basis, track_gap, axis)
      grid_size = grid_tracks_size(sizes, track_gap)
      track_basis = basis || grid_size

      tolerance =
        case Map.get(style, :fit_tolerance) do
          nil ->
            style.font_size

          :infinite ->
            :infinite

          {:percent, ratio} ->
            ratio * track_basis

          length when is_number(length) ->
            length

          length ->
            layout_value(
              NativeElixirPdfUtilities.Validators.CssLengthValidator.resolve(
                length,
                track_basis,
                style
              )
            )
        end

      {items, stack_size} =
        NativeElixirPdfUtilities.HtmlToPdf.GridLanes.place(
          items,
          count,
          stack_gap,
          tolerance,
          fn item, line, offset ->
            measure.(item, line, offset, sizes, track_gap, style, x, y)
          end
        )

      content_height =
        height || if(axis == :column, do: stack_size, else: grid_size)

      box_height = content_height + vertical_box_size(style)
      box_width = width + horizontal_box_size(style)

      metadata = style |> break_metadata() |> Map.put(:flow_id, {:grid_lanes, box_x, box_top})

      background =
        tag_boxes(
          background_box(style, box_x, box_top - box_height, box_width, box_height),
          metadata
        )

      rtl? = :maps.get(:direction, style, :ltr) == :rtl

      rules =
        if is_map_key(style, :row_rule_style) or is_map_key(style, :column_rule_style) do
          area = %{x: x, top: y, width: width, height: content_height, rtl?: rtl?}

          NativeElixirPdfUtilities.HtmlToPdf.GridGapPaint.lanes(
            style,
            items,
            area,
            axis,
            sizes,
            track_gap,
            stack_gap
          )
          |> tag_boxes(metadata)
        else
          []
        end

      items =
        if rtl?,
          do: Enum.map(items, &%{&1 | x: x + width - (&1.x - x) - &1.box_width}),
          else: items

      parts =
        Enum.flat_map(items, fn item ->
          boxes = layout_value(flex_item_boxes(item, :row))

          item_metadata =
            Map.put(metadata, :parallel_item_bounds, {item.y, item.y - item.box_height})

          boxes = tag_atomic_boxes(boxes, item_metadata)
          attach_outline_anchor(item, attach_html_target(item.style, boxes, item.x, item.y))
        end)

      boxes = background ++ rules ++ parts

      boxes =
        mark_box_geometry(style, boxes, %{
          x: box_x,
          top: box_top,
          width: box_width,
          height: box_height
        })

      {:ok, boxes, box_top - box_height - margin.bottom}
    end
  end

  defp layout_grid_tracks(style, children, x, y, width, previous) do
    margin = Map.get(style, :margin, edges(0.0, 0.0, :maps.get(:margin_after, style, 0.0), 0.0))
    padding = Map.get(style, :padding, edges(0.0))
    border_widths = Map.get(style, :border_widths, edges(0.0))
    available_box_width = width - margin.left - margin.right

    content_width =
      resolved_content_size(
        style,
        :width,
        width,
        available_box_width - horizontal_box_size(style)
      )

    box_width =
      content_width + border_widths.left + padding.left + padding.right + border_widths.right

    content_width =
      if previous != nil and previous.vertical,
        do: max(content_width - 11.25, 0.0),
        else: content_width

    horizontal_gutter = if previous != nil and previous.horizontal, do: 11.25, else: 0.0

    box_x = x + margin.left
    box_top = y - margin.top
    content_x = box_x + border_widths.left + padding.left
    content_top = box_top - border_widths.top - padding.top

    source_style = style

    style =
      GridTracks.expand(
        style,
        content_width,
        resolved_content_size(style, :height, :maps.get(:_containing_height, style, nil), nil)
      )

    with {:ok, items} <- grid_items(children) do
      items = Enum.map(items, &GridTracks.place_lines(&1, style))
      {items, style} = GridTracks.prepend_implicit(items, style)
      placed_items = place_grid_items(items, style)
      {placed_items, style} = GridTracks.collapse_auto_fit(placed_items, style)
      column_count = grid_axis_count(placed_items, style, :column)
      row_count = grid_axis_count(placed_items, style, :row)
      HtmlValidator.reserve_render_resource(:max_entries, column_count + row_count, :layout)
      column_tracks = grid_tracks(style, :column, column_count)
      row_tracks = grid_tracks(style, :row, row_count)

      column_intrinsics =
        grid_axis_intrinsics(
          grid_subgrid_intrinsic_items(placed_items, style, :column),
          column_tracks,
          grid_column_gap(style),
          :column
        )

      column_sizes =
        resolve_grid_columns(
          column_tracks,
          column_intrinsics,
          content_width,
          grid_column_gap(style),
          :maps.get(:justify_content, style, :stretch)
        )

      placed_items =
        grid_items_with_resolved_heights(
          placed_items,
          style,
          column_sizes,
          grid_column_gap(style)
        )

      placed_items =
        grid_baseline_groups(placed_items, style, column_sizes, grid_column_gap(style))

      row_intrinsics =
        grid_axis_intrinsics(
          grid_subgrid_intrinsic_items(placed_items, style, :row),
          row_tracks,
          grid_row_gap(style),
          :row
        )

      available_height =
        resolved_content_size(style, :height, :maps.get(:_containing_height, style, nil), nil)

      available_height =
        if is_number(available_height),
          do: max(available_height - horizontal_gutter, 0.0),
          else: nil

      row_sizes =
        resolve_grid_rows(
          row_tracks,
          row_intrinsics,
          grid_row_gap(style),
          available_height,
          :maps.get(:align_content, style, :stretch)
        )

      content_height =
        available_height ||
          max(
            resolved_content_size(
              style,
              :height,
              :maps.get(:_containing_height, style, nil),
              grid_tracks_size(row_sizes, grid_row_gap(style)) + horizontal_gutter
            ) - horizontal_gutter,
            0.0
          )

      row_sizes =
        if is_nil(available_height),
          do:
            stretch_grid_tracks(
              row_sizes,
              row_tracks,
              grid_row_gap(style),
              content_height,
              :maps.get(:align_content, style, :stretch)
            ),
          else: row_sizes

      style =
        NativeElixirPdfUtilities.Validators.CssBoxAlignmentValidator.used_gaps(
          Map.put(style, :row_gap, Map.get(source_style, :row_gap, 0.0)),
          content_width,
          content_height
        )

      flow_metadata =
        style
        |> break_metadata()
        |> Map.put(:flow_id, {:grid, box_x, box_top})

      box_height =
        border_widths.top + padding.top + content_height + horizontal_gutter + padding.bottom +
          border_widths.bottom

      background_box =
        style
        |> background_box(box_x, box_top - box_height, box_width, box_height)
        |> tag_boxes(flow_metadata)

      with {:ok, item_boxes} <-
             grid_item_boxes(
               placed_items,
               style,
               content_x,
               content_top,
               content_width,
               content_height,
               column_sizes,
               row_sizes,
               flow_metadata
             ) do
        content = %{
          x: content_x,
          top: content_top,
          width: box_width - horizontal_box_size(style),
          height: content_height + horizontal_gutter,
          content_height: content_height
        }

        case settle_popover_items(style, item_boxes, content, previous) do
          {:paint, item_boxes} ->
            next_y = box_top - box_height - margin.bottom

            boxes =
              mark_box_geometry(style, background_box ++ item_boxes, %{
                x: box_x,
                top: box_top,
                width: box_width,
                height: box_height
              })

            {:ok, boxes, next_y}

          {:relayout, geometry} ->
            layout_grid(style, children, x, y, width, geometry)
        end
      end
    end
  end

  defp place_column_lane_item(item, line, offset, sizes, gap, style, x, y) do
    item = %{
      item
      | column_start: line,
        column_end: line + item.lane_span,
        row_start: 1,
        row_end: 2
    }

    item = grid_item_with_resolved_height(item, style, sizes, gap)
    height = item.intrinsic_height + item.margin.top + item.margin.bottom
    item = position_grid_item(item, style, x, y - offset, sizes, [height], gap, 0.0)
    {item, height}
  end

  defp place_row_lane_item(item, line, offset, sizes, gap, style, x, y) do
    item = %{
      item
      | row_start: line,
        row_end: line + item.lane_span,
        column_start: 1,
        column_end: 2
    }

    width = item.intrinsic_width + item.margin.left + item.margin.right
    item = position_grid_item(item, style, x + offset, y, [width], sizes, 0.0, gap)
    {item, width}
  end

  defp settle_popover_items(style, boxes, content, previous) do
    if :maps.get(:_popover, style, false) and :maps.get(:overflow, style, nil) == :auto do
      case NativeElixirPdfUtilities.Validators.ScrollbarValidator.popover_geometry(
             boxes,
             content,
             style.padding,
             previous
           ) do
        {:paint, geometry} ->
          padding = style.padding

          clip = %{
            x: content.x - padding.left,
            y: content.top - content.height - padding.bottom,
            width: geometry.viewport_width,
            height: geometry.viewport_height
          }

          {:paint, clip_overflow_contents(boxes, style, clip, geometry)}

        {:relayout, geometry} ->
          {:relayout, geometry}
      end
    else
      if (is_map_key(style, :contain) or is_map_key(style, :content_visibility)) and
           :paint in NativeElixirPdfUtilities.Validators.CssContainmentValidator.effects(style) do
        padding = style.padding

        clip = %{
          x: content.x - padding.left,
          y: content.top - content.height - padding.bottom,
          width: content.width + padding.left + padding.right,
          height: content.height + padding.top + padding.bottom
        }

        {:paint, clip_overflow_contents(boxes, style, clip)}
      else
        {:paint, boxes}
      end
    end
  end

  defp grid_items(children) do
    children
    |> anonymous_layout_children()
    |> Enum.with_index()
    |> Enum.reduce_while({:ok, []}, fn {child, index}, {:ok, acc} ->
      case grid_item(child, index) do
        {:ok, nil} -> {:cont, {:ok, acc}}
        {:ok, item} -> {:cont, {:ok, [prepare_layout_item(item, child) | acc]}}
        {:error, reason} -> {:halt, {:error, reason}}
      end
    end)
    |> case do
      {:ok, items} -> {:ok, Enum.reverse(items)}
      error -> error
    end
  end

  defp grid_item(child, index) do
    child = %{
      child
      | style: NativeElixirPdfUtilities.Validators.CssFloatValidator.prepare_item(child.style)
    }

    case child do
      %{type: :text, text: text} when is_binary(text) ->
        text = normalize_inline_whitespace(text, child.style)

        case HtmlValidator.trim_ascii_whitespace(text) do
          "" ->
            {:ok, nil}

          _ ->
            style = child.style |> text_style() |> Map.put(:display, :inline)
            {:ok, build_grid_item(style, [%{text: text, style: child.style}], index)}
        end

      %{type: :element, style: %{display: :none}} ->
        {:ok, nil}

      %{type: :element, style: %{display: :soft_break} = style} ->
        # Grid preserves an empty text item; the word break has no own CSS box.
        style = style |> text_style() |> Map.put(:display, :inline)
        {:ok, build_grid_item(style, [], index)}

      %{type: :element, tag: "ruby", style: style} = ruby ->
        with {:ok, runs} <- inline_runs([ruby], style),
             do: {:ok, build_grid_item(style, runs, index)}

      %{type: :element, style: %{display: :image} = style} ->
        {:ok, build_grid_image_item(style, index)}

      %{type: :element, style: %{display: :list_item} = style, children: children} ->
        build_grid_block_item(style, children, index)

      %{type: :element, style: %{_fieldset: true} = style, children: children} ->
        build_grid_block_item(style, children, index)

      %{type: :element, style: style, children: children} when is_list(children) ->
        case inline_runs(children, style) do
          {:ok, runs} -> {:ok, build_grid_item(style, runs, index)}
          {:error, _reason} -> build_grid_block_item(style, children, index)
        end
    end
  end

  defp build_grid_item(style, runs, index) do
    margin = Map.get(style, :margin, edges(0.0))
    text_width = intrinsic_inline_line_width(runs, nil)
    minimum_width = inline_minimum_content_width(runs)
    style = layout_intrinsic_style(style, minimum_width, text_width)
    content_width = resolved_content_size(style, :width, nil, text_width)

    content_height =
      resolved_content_size(
        style,
        :height,
        nil,
        if(Enum.any?(runs, &(Map.get(&1, :type) == :inline_image)),
          do: inline_content_height(runs, content_width, style),
          else: :maps.get(:line_height, style, 14.4)
        )
      )

    %{
      index: index,
      style: style,
      runs: runs,
      min_content_width:
        resolved_content_size(style, :width, nil, minimum_width) + horizontal_box_size(style),
      intrinsic_width: content_width + horizontal_box_size(style),
      intrinsic_height: content_height + vertical_box_size(style),
      margin: margin,
      row_start: :maps.get(:grid_row_start, style, :auto),
      row_end: :maps.get(:grid_row_end, style, :auto),
      column_start: :maps.get(:grid_column_start, style, :auto),
      column_end: :maps.get(:grid_column_end, style, :auto)
    }
  end

  defp build_grid_block_item(style, children, index) do
    margin = Map.get(style, :margin, edges(0.0))
    intrinsic_width = flex_block_intrinsic_width(children)
    minimum_width = intrinsic_content_width(children, style, :min)
    style = layout_intrinsic_style(style, minimum_width, intrinsic_width)
    content_width = resolved_content_size(style, :width, nil, intrinsic_width)

    case layout_container_content_height(style, children, max(content_width, 0.0)) do
      {:ok, content_height} ->
        content_height = resolved_content_size(style, :height, nil, content_height)

        {:ok,
         %{
           index: index,
           style: style,
           children: children,
           min_content_width:
             resolved_content_size(style, :width, nil, minimum_width) + horizontal_box_size(style),
           intrinsic_width: content_width + horizontal_box_size(style),
           intrinsic_height: content_height + vertical_box_size(style),
           margin: margin,
           row_start: :maps.get(:grid_row_start, style, :auto),
           row_end: :maps.get(:grid_row_end, style, :auto),
           column_start: :maps.get(:grid_column_start, style, :auto),
           column_end: :maps.get(:grid_column_end, style, :auto)
         }}

      {:error, reason} ->
        {:error, reason}
    end
  end

  defp build_grid_image_item(style, index) do
    margin = Map.get(style, :margin, edges(0.0))
    {content_width, content_height} = image_content_size(style)

    %{
      index: index,
      style: style,
      image: :maps.get(:image, style, :deferred),
      min_content_width: content_width + horizontal_box_size(style),
      intrinsic_width: content_width + horizontal_box_size(style),
      intrinsic_height: content_height + vertical_box_size(style),
      margin: margin,
      row_start: :maps.get(:grid_row_start, style, :auto),
      row_end: :maps.get(:grid_row_end, style, :auto),
      column_start: :maps.get(:grid_column_start, style, :auto),
      column_end: :maps.get(:grid_column_end, style, :auto)
    }
  end

  defp place_grid_items(items, style) do
    if :maps.get(:grid_auto_flow, style, :row) in [:column, :column_dense] do
      transposed =
        Enum.map(items, fn item ->
          %{
            item
            | row_start: item.column_start,
              row_end: item.column_end,
              column_start: item.row_start,
              column_end: item.row_end
          }
        end)

      transposed_style =
        style |> Map.put(:grid_template_columns, Map.get(style, :grid_template_rows, []))

      place_grid_rows(transposed, transposed_style)
      |> Enum.map(fn item ->
        %{
          item
          | row_start: item.column_start,
            row_end: item.column_end,
            column_start: item.row_start,
            column_end: item.row_end
        }
      end)
    else
      place_grid_rows(items, style)
    end
  end

  defp place_grid_rows(items, style) do
    explicit_count = style |> Map.get(:grid_template_columns, []) |> length() |> max(1)

    column_count =
      Enum.reduce(items, explicit_count, fn item, count ->
        span = grid_axis_span(item.column_start, item.column_end)
        start = grid_line_start(item.column_start, item.column_end)
        max(count, if(is_integer(start), do: start + span - 1, else: span))
      end)

    ordered_items =
      Enum.sort_by(items, fn item ->
        row = grid_line_start(item.row_start, item.row_end)
        column = grid_line_start(item.column_start, item.column_end)

        phase =
          cond do
            is_integer(row) and is_integer(column) -> 0
            is_integer(row) -> 1
            true -> 2
          end

        {phase, Map.get(item.style, :order, 0), item.index}
      end)

    {_occupied, _cursor, placed} =
      Enum.reduce(ordered_items, {MapSet.new(), {1, 1}, []}, fn item, {occupied, cursor, acc} ->
        cursor =
          if :maps.get(:grid_auto_flow, style, :row) in [:row_dense, :column_dense],
            do: {1, 1},
            else: cursor

        placement = grid_item_placement(item, column_count, occupied, cursor)

        HtmlValidator.reserve_render_resource(
          :max_work,
          (placement.row_end - placement.row_start) *
            (placement.column_end - placement.column_start),
          :layout
        )

        occupied =
          placement.row_start..(placement.row_end - 1)
          |> Enum.reduce(occupied, fn row, row_acc ->
            placement.column_start..(placement.column_end - 1)
            |> Enum.reduce(row_acc, &MapSet.put(&2, {row, &1}))
          end)

        cursor =
          if grid_line_start(item.row_start, item.row_end) == :auto,
            do: {placement.row_start, placement.column_start},
            else: cursor

        {occupied, cursor, [Map.merge(item, placement) | acc]}
      end)

    Enum.sort_by(placed, &{Map.get(&1.style, :order, 0), &1.index})
  end

  defp grid_item_placement(item, column_count, occupied, {cursor_row, cursor_column} = cursor) do
    column_start = grid_line_start(item.column_start, item.column_end)
    row_start = grid_line_start(item.row_start, item.row_end)
    column_span = grid_axis_span(item.column_start, item.column_end)
    row_span = grid_axis_span(item.row_start, item.row_end)

    case {row_start, column_start} do
      {row_start, column_start} when is_integer(row_start) and is_integer(column_start) ->
        grid_placement(row_start, column_start, row_span, column_span)

      {row_start, :auto} when is_integer(row_start) ->
        column_start =
          first_free_grid_column(occupied, row_start, column_count, row_span, column_span)

        grid_placement(row_start, column_start, row_span, column_span)

      {:auto, column_start} when is_integer(column_start) ->
        start_row = if column_start < cursor_column, do: cursor_row + 1, else: cursor_row
        row_start = first_free_grid_row(occupied, column_start, row_span, column_span, start_row)
        grid_placement(row_start, column_start, row_span, column_span)

      _ ->
        {row_start, column_start} =
          first_free_grid_cell(occupied, column_count, row_span, column_span, cursor)

        grid_placement(row_start, column_start, row_span, column_span)
    end
  end

  defp grid_placement(row_start, column_start, row_span, column_span) do
    %{
      row_start: row_start,
      row_end: row_start + row_span,
      column_start: column_start,
      column_end: column_start + column_span
    }
  end

  defp grid_line_start(start_line, end_line) do
    case {start_line, end_line} do
      {line, _end_line} when is_integer(line) ->
        line

      {_start_line, line} when is_integer(line) ->
        line - grid_axis_span(start_line, end_line)

      _ ->
        :auto
    end
  end

  defp grid_axis_span(start_line, end_line) do
    case {start_line, end_line} do
      {_start_line, {:span, span}} ->
        span

      {start_line, end_line} when is_integer(start_line) and is_integer(end_line) ->
        max(end_line - start_line, 1)

      {{:span, span}, _end_line} ->
        span

      _ ->
        1
    end
  end

  defp first_free_grid_column(occupied, row_start, column_count, row_span, column_span) do
    1..column_count
    |> Enum.find(&grid_cells_free?(occupied, row_start, &1, row_span, column_span))
    |> case do
      nil -> column_count + 1
      column -> column
    end
  end

  defp first_free_grid_row(occupied, column_start, row_span, column_span, start_row) do
    start_row
    |> Stream.iterate(&(&1 + 1))
    |> Enum.find(&grid_cells_free?(occupied, &1, column_start, row_span, column_span))
  end

  defp first_free_grid_cell(
         occupied,
         column_count,
         row_span,
         column_span,
         {cursor_row, cursor_column}
       ) do
    cursor_row
    |> Stream.iterate(&(&1 + 1))
    |> Enum.reduce_while(nil, fn row, _acc ->
      column =
        1..max(column_count - column_span + 1, 1)
        |> Enum.find(fn column ->
          HtmlValidator.reserve_render_resource(:max_work, 1, :layout)

          (row > cursor_row or column >= cursor_column) and
            grid_cells_free?(occupied, row, column, row_span, column_span)
        end)

      case column do
        nil -> {:cont, nil}
        column -> {:halt, {row, column}}
      end
    end)
  end

  defp grid_cells_free?(occupied, row_start, column_start, row_span, column_span) do
    HtmlValidator.reserve_render_resource(
      :max_work,
      row_span * column_span,
      :layout
    )

    row_start..(row_start + row_span - 1)
    |> Enum.all?(fn row ->
      column_start..(column_start + column_span - 1)
      |> Enum.all?(&(!MapSet.member?(occupied, {row, &1})))
    end)
  end

  defp grid_axis_count(items, style, axis) do
    explicit_count =
      case axis do
        :column -> style |> Map.get(:grid_template_columns, []) |> length()
        :row -> style |> Map.get(:grid_template_rows, []) |> length()
      end

    item_count =
      items
      |> Enum.map(fn item ->
        case axis do
          :column -> item.column_end - 1
          :row -> item.row_end - 1
        end
      end)
      |> Enum.max(fn -> 0 end)

    max(max(explicit_count, item_count), 1)
  end

  defp grid_tracks(style, axis, count) do
    {template, auto_track} =
      case axis do
        :column ->
          {:maps.get(:grid_template_columns, style, []),
           :maps.get(:grid_auto_columns, style, :auto)}

        :row ->
          {:maps.get(:grid_template_rows, style, []), :maps.get(:grid_auto_rows, style, :auto)}
      end

    missing = max(count - length(template), 0)

    case auto_track do
      {:track_cycle, tracks} ->
        template ++
          if missing > 0,
            do: Enum.map(0..(missing - 1), &Enum.at(tracks, rem(&1, length(tracks)))),
            else: []

      track ->
        template ++ List.duplicate(track, missing)
    end
  end

  defp grid_axis_intrinsics(items, tracks, gap, axis) do
    minimums = grid_axis_intrinsics(items, tracks, gap, axis, :min)
    maximums = grid_axis_intrinsics(items, tracks, gap, axis, :max)
    automatic = grid_axis_intrinsics(items, tracks, gap, axis, :auto)

    Enum.zip([minimums, maximums, automatic])
    |> Enum.map(fn {minimum, maximum, auto} ->
      %{min: minimum, max: max(maximum, minimum), auto: auto}
    end)
  end

  # Subgrid descendants contribute directly to the parent's shared tracks.
  # Keep the owning item's edges as a separate spanning contribution.
  defp grid_subgrid_intrinsic_items(items, style, axis) do
    Enum.flat_map(items, fn item ->
      subgrid? =
        Enum.any?(
          [:grid_template_columns, :grid_template_rows],
          &match?([{:subgrid, _}], Map.get(item.style, &1))
        )

      inherited = if subgrid?, do: GridTracks.inherit(item, style, nil, nil)

      mapping =
        if inherited, do: inherited.subgrid_axes[axis], else: %{axis: axis, reverse?: false}

      property = if mapping.axis == :column, do: :grid_template_columns, else: :grid_template_rows

      case {Map.get(item.style, property), Map.get(item, :children)} do
        {[{:subgrid, _}], children} when is_list(children) ->
          child_style = GridTracks.expand(inherited.style, 0.0, nil)
          nested = grid_items(children) |> layout_value()

          nested =
            nested
            |> Enum.map(&GridTracks.place_lines(&1, child_style))
            |> place_grid_items(child_style)

          nested = grid_subgrid_intrinsic_items(nested, child_style, mapping.axis)

          {leading, trailing} = Map.get(inherited.subgrid_insets, axis, {0.0, 0.0})

          {parent_first, parent_last} =
            if axis == :column,
              do: {item.column_start, item.column_end},
              else: {item.row_start, item.row_end}

          nested =
            Enum.map(nested, fn child ->
              {first, last} =
                if mapping.axis == :column,
                  do: {child.column_start, child.column_end},
                  else: {child.row_start, child.row_end}

              count = parent_last - parent_first

              {first, last} =
                if mapping.reverse?,
                  do: {count + 2 - last, count + 2 - first},
                  else: {first, last}

              first = min(parent_first + first - 1, parent_last - 1)
              last = min(parent_first + last - 1, parent_last)

              child =
                if Map.has_key?(item, :orthogonal_node) and
                     Map.get(style, :_writing_plane, :horizontal_tb) != :horizontal_tb do
                  prepared_style =
                    NativeElixirPdfUtilities.HtmlToPdf.WritingModeLayout.normalize_style(
                      child.style,
                      style._writing_plane
                    )

                  Map.merge(child, %{
                    style: prepared_style,
                    margin: prepared_style.margin,
                    intrinsic_width: child.intrinsic_height,
                    min_content_width: child.intrinsic_height,
                    intrinsic_height: child.intrinsic_width
                  })
                else
                  child
                end

              extra_before = if first == parent_first, do: leading, else: 0.0
              extra_after = if last == parent_last, do: trailing, else: 0.0

              {before_key, after_key} =
                if axis == :column, do: {:left, :right}, else: {:top, :bottom}

              margin =
                child.margin
                |> Map.update!(before_key, &(&1 + extra_before))
                |> Map.update!(after_key, &(&1 + extra_after))

              child = %{child | margin: margin}

              if axis == :column,
                do: %{child | column_start: first, column_end: last},
                else: %{child | row_start: first, row_end: last}
            end)

          item =
            if axis == :column do
              size =
                resolved_content_size(item.style, :width, nil, 0.0) +
                  horizontal_box_size(item.style)

              Map.merge(item, %{intrinsic_width: size, min_content_width: size})
            else
              size =
                resolved_content_size(item.style, :height, nil, 0.0) +
                  vertical_box_size(item.style)

              Map.put(item, :intrinsic_height, size)
            end

          edges =
            [{parent_first, leading}, {parent_last - 1, trailing}]
            |> Enum.flat_map(fn {line, size} ->
              if size > 0 do
                edge =
                  Map.merge(item, %{
                    style: %{min_width: size},
                    margin: edges(0.0),
                    intrinsic_width: size,
                    min_content_width: size,
                    intrinsic_height: size
                  })

                [
                  if(axis == :column,
                    do: %{edge | column_start: line, column_end: line + 1},
                    else: %{edge | row_start: line, row_end: line + 1}
                  )
                ]
              else
                []
              end
            end)

          [item | nested ++ edges]

        _ ->
          [item]
      end
    end)
  end

  defp grid_axis_intrinsics(items, tracks, gap, axis, kind) do
    count = length(tracks)

    HtmlValidator.reserve_render_resource(
      :max_work,
      count * length(items),
      :layout
    )

    contributions =
      Enum.map(items, fn item ->
        case axis do
          :column ->
            {item.column_start - 1, item.column_end - item.column_start,
             case kind do
               :min -> Map.get(item, :min_content_width, item.intrinsic_width)
               :max -> item.intrinsic_width
               :auto -> grid_automatic_minimum(item, tracks)
             end + item.margin.left + item.margin.right}

          :row ->
            {item.row_start - 1, item.row_end - item.row_start,
             item.intrinsic_height + item.margin.top + item.margin.bottom}
        end
      end)

    intrinsics =
      Enum.map(0..(count - 1), fn index ->
        contributions
        |> Enum.filter(fn {start, span, _size} -> start == index and span == 1 end)
        |> Enum.map(&elem(&1, 2))
        |> Enum.max(fn -> 0.0 end)
      end)

    track_definitions = List.to_tuple(tracks)

    # Plan equal-span contributions against the same sizes so source order
    # cannot change their distribution. Fixed tracks and gutters already occupy
    # part of the span; only intrinsically sized tracks receive its shortfall.
    contributions
    |> Enum.reject(fn {_start, span, _size} -> span == 1 end)
    |> Enum.group_by(fn {start, span, _size} ->
      crosses_flexible_track? =
        Enum.any?(start..(start + span - 1), fn index ->
          grid_track_fraction(elem(track_definitions, index)) != nil
        end)

      # All flexible-crossing spans share one planning round, regardless of
      # their lengths. Intrinsic-only spans are processed shortest first.
      if crosses_flexible_track?, do: {1, 0}, else: {0, span}
    end)
    |> Enum.sort_by(&elem(&1, 0))
    |> Enum.reduce(intrinsics, fn {_span, items}, intrinsics ->
      data =
        tracks
        |> Enum.zip(intrinsics)
        |> Enum.map(fn {track, intrinsic} ->
          size =
            case grid_track_fraction(track) do
              nil -> grid_fixed_track_size(track, intrinsic)
              _fraction -> intrinsic
            end

          {track, size}
        end)
        |> List.to_tuple()

      increases =
        Enum.reduce(items, %{}, fn {start, span, contribution}, increases ->
          HtmlValidator.reserve_render_resource(:max_work, span, :layout)
          spanned = Enum.map(start..(start + span - 1), &{&1, elem(data, &1)})

          occupied =
            Enum.reduce(spanned, gap * (span - 1), fn {_index, {_track, size}}, sum ->
              size + sum
            end)

          extra = max(contribution - occupied, 0.0)

          flexible =
            Enum.filter(spanned, fn {_index, {track, _size}} ->
              grid_track_fraction(track) != nil
            end)

          affected =
            case flexible do
              [] ->
                intrinsic_tracks =
                  Enum.filter(spanned, fn {_index, {track, _size}} ->
                    case track do
                      value when value in [:auto, :min_content, :max_content] ->
                        true

                      {:fit_content, _} ->
                        true

                      {:minmax, minimum, maximum} ->
                        minimum in [:auto, :min_content, :max_content] or
                          maximum in [:auto, :min_content, :max_content]

                      _ ->
                        false
                    end
                  end)

                growing_tracks =
                  Enum.filter(intrinsic_tracks, fn {_index, {track, _size}} ->
                    track in [:auto, :min_content, :max_content] or
                      match?({:fit_content, _}, track) or match?({:minmax, _, :auto}, track)
                  end)

                # A fixed maximum is already included in occupied space. Grow
                # past it only when no intrinsic maximum can absorb the deficit.
                if growing_tracks == [], do: intrinsic_tracks, else: growing_tracks

              _ ->
                flexible
            end

          case affected do
            [] ->
              increases

            _ ->
              factor_sum =
                Enum.reduce(affected, 0.0, fn {_index, {track, _size}}, sum ->
                  (grid_track_fraction(track) || 0.0) + sum
                end)

              count = length(affected)

              Enum.reduce(affected, increases, fn {index, {track, size}}, planned ->
                share =
                  case flexible do
                    [] ->
                      1.0 / count

                    _ ->
                      (grid_track_fraction(track) || 0.0) / max(factor_sum, 1.0) +
                        max(1.0 - factor_sum, 0.0) / count
                  end

                Map.update(planned, index, size + extra * share, &max(&1, size + extra * share))
              end)
          end
        end)

      Enum.with_index(intrinsics, fn intrinsic, index ->
        max(intrinsic, Map.get(increases, index, intrinsic))
      end)
    end)
  end

  defp resolve_grid_columns(tracks, column_intrinsics, available_size, gap, justify_content) do
    sizes = resolve_grid_track_sizes(tracks, column_intrinsics, available_size, gap, :column)
    stretch_grid_tracks(sizes, tracks, gap, available_size, justify_content)
  end

  defp grid_items_with_resolved_heights(items, container_style, column_sizes, column_gap) do
    Enum.map(
      items,
      &grid_item_with_resolved_height(&1, container_style, column_sizes, column_gap)
    )
  end

  defp grid_item_with_resolved_height(item, container_style, column_sizes, column_gap) do
    original = item
    item = GridTracks.inherit(item, container_style, column_sizes, nil)
    area_width = grid_track_span(column_sizes, column_gap, item.column_start, item.column_end)
    justify = grid_item_justify(item, container_style)
    box_width = grid_aligned_box_size(item, :width, justify, area_width)
    content_width = max(box_width - horizontal_box_size(item.style), 0.0)

    content_height = layout_item_content_height(item, content_width)
    # Keep subgrid syntax on the owner until the row tracks are also resolved.
    Map.put(original, :intrinsic_height, content_height + vertical_box_size(item.style))
  end

  defp layout_item_content_height(item, content_width) do
    cond do
      Map.has_key?(item, :orthogonal_node) ->
        resolved_content_size(
          item.style,
          :height,
          Map.get(item.style, :_containing_height),
          max(item.intrinsic_height - vertical_box_size(item.style), 0.0)
        )

      Map.has_key?(item, :runs) ->
        resolved_content_size(
          item.style,
          :height,
          :maps.get(:_containing_height, item.style, nil),
          inline_content_height(item.runs, content_width, item.style)
        )

      Map.has_key?(item, :children) ->
        {:ok, content_height} =
          layout_container_content_height(item.style, item.children, content_width)

        resolved_content_size(
          item.style,
          :height,
          :maps.get(:_containing_height, item.style, nil),
          content_height
        )

      Map.has_key?(item, :image) ->
        {_content_width, content_height} = image_content_size(item.style, content_width, nil)
        content_height
    end
  end

  defp grid_baseline_groups(items, style, column_sizes, column_gap) do
    {items, groups} =
      Enum.map_reduce(items, %{}, fn item, groups ->
        align = grid_item_align(item, style)

        auto? =
          NativeElixirPdfUtilities.Validators.CssSizingValidator.margin_flags(item.style, :height) !=
            {false, false}

        if not auto? and align in [:baseline, :first_baseline, :last_baseline] do
          area = grid_track_span(column_sizes, column_gap, item.column_start, item.column_end)
          width = grid_aligned_box_size(item, :width, grid_item_justify(item, style), area)
          {first, last} = layout_item_baselines(item, width)
          group = if align == :last_baseline, do: :last, else: :first
          line = if group == :last, do: item.row_end, else: item.row_start
          depth = item.margin.top + if(group == :last, do: last, else: first)
          descent = item.intrinsic_height + item.margin.top + item.margin.bottom - depth
          key = {group, line}
          {above, below} = Map.get(groups, key, {0.0, 0.0})

          {Map.put(item, :alignment_baseline, {key, depth}),
           Map.put(groups, key, {max(above, depth), max(below, descent)})}
        else
          {item, groups}
        end
      end)

    Enum.map(items, fn item ->
      case Map.get(item, :alignment_baseline) do
        {{group, _} = key, depth} ->
          {above, below} = Map.fetch!(groups, key)

          item
          |> Map.put(:alignment_baseline, {group, depth, above, below})
          |> Map.put(
            :intrinsic_height,
            max(
              item.intrinsic_height,
              above + below - item.margin.top - item.margin.bottom
            )
          )

        nil ->
          item
      end
    end)
  end

  defp resolve_grid_rows(tracks, row_intrinsics, gap, available_height, align_content) do
    row_sizes =
      resolve_grid_track_sizes(tracks, row_intrinsics, available_height, gap, :row)

    stretch_grid_tracks(row_sizes, tracks, gap, available_height, align_content)
  end

  defp resolve_grid_track_sizes(tracks, intrinsics, available_size, gap, axis) do
    track_data =
      tracks
      |> Enum.zip(intrinsics)
      |> Enum.with_index()
      |> Enum.map(fn {{track, intrinsic}, index} ->
        fraction = grid_track_fraction(track)

        %{
          fixed_size: grid_fixed_track_size(track, intrinsic),
          max_content: grid_intrinsic(intrinsic, :max),
          fraction: fraction,
          index: index,
          minimum:
            case fraction do
              nil -> grid_track_base_size(track, intrinsic)
              _fraction -> grid_flexible_track_minimum(track, intrinsic, axis)
            end
        }
      end)

    track_data = grow_intrinsic_grid_tracks(track_data, available_size, gap)

    fixed_total =
      Enum.reduce(track_data, 0.0, fn data, total ->
        case data.fraction do
          nil -> total + data.fixed_size
          _fraction -> total
        end
      end)

    flexible_tracks = Enum.reject(track_data, &is_nil(&1.fraction))
    minimum_total = Enum.reduce(flexible_tracks, 0.0, &(&1.minimum + &2))
    gap_total = gap * max(length(tracks) - 1, 0)

    track_space =
      case available_size do
        size when is_number(size) -> max(size - gap_total, 0.0)
        _ -> fixed_total + minimum_total
      end

    flexible_sizes =
      if is_number(available_size) do
        distribute_flexible_grid_tracks(flexible_tracks, max(track_space - fixed_total, 0.0))
      else
        # An indefinite axis has no finite pool to divide. Its shared fr size
        # must accommodate every flexible track's intrinsic minimum.
        fraction_unit =
          flexible_tracks
          |> Enum.map(&(max(&1.minimum, &1.max_content) / max(&1.fraction, 1.0)))
          |> Enum.max(fn -> 0.0 end)

        Map.new(flexible_tracks, fn track ->
          {track.index, max(track.minimum, fraction_unit * track.fraction)}
        end)
      end

    Enum.map(track_data, fn data ->
      case data.fraction do
        nil -> data.fixed_size
        _fraction -> Map.fetch!(flexible_sizes, data.index)
      end
    end)
  end

  defp grid_track_fraction(track) do
    case track do
      {:fr, fraction} -> fraction
      {:minmax, _minimum, {:fr, fraction}} -> fraction
      _ -> nil
    end
  end

  defp grid_track_base_size(track, intrinsic) do
    case track do
      {:length, value} -> value
      :max_content -> grid_intrinsic(intrinsic, :max)
      value when value in [:auto, :min_content] -> grid_intrinsic(intrinsic, :min)
      {:fit_content, _} -> grid_intrinsic(intrinsic, :min)
      {:minmax, minimum, _} -> grid_minimum_track_size(minimum, intrinsic)
    end
  end

  # Maximize intrinsic tracks only through the available free space and each
  # growth limit. Sorting by capacity implements equal shares with freezing
  # without repeatedly scanning tracks or depending on their source order.
  defp grow_intrinsic_grid_tracks(tracks, available, gap) do
    if is_number(available) do
      occupied = Enum.reduce(tracks, gap * max(length(tracks) - 1, 0), &(&1.minimum + &2))

      intrinsic =
        tracks
        |> Enum.filter(&is_nil(&1.fraction))
        |> Enum.sort_by(&max(&1.fixed_size - &1.minimum, 0.0))

      {sizes, _, _} =
        Enum.reduce(intrinsic, {%{}, max(available - occupied, 0.0), length(intrinsic)}, fn track,
                                                                                            {sizes,
                                                                                             remaining,
                                                                                             count} ->
          addition = min(max(track.fixed_size - track.minimum, 0.0), remaining / count)
          {Map.put(sizes, track.index, track.minimum + addition), remaining - addition, count - 1}
        end)

      Enum.map(tracks, fn track ->
        if is_nil(track.fraction),
          do: %{track | fixed_size: Map.fetch!(sizes, track.index)},
          else: track
      end)
    else
      tracks
    end
  end

  defp grid_fixed_track_size(track, intrinsic) do
    case track do
      {:length, length} ->
        length

      value when value in [:auto, :max_content] ->
        grid_intrinsic(intrinsic, :max)

      :min_content ->
        grid_intrinsic(intrinsic, :min)

      {:fit_content, limit} ->
        max(
          grid_intrinsic(intrinsic, :min),
          min(grid_intrinsic(intrinsic, :max), limit || grid_intrinsic(intrinsic, :max))
        )

      {:fr, _fraction} ->
        0.0

      {:minmax, minimum, maximum} ->
        minimum_size = grid_minimum_track_size(minimum, intrinsic)

        case maximum do
          {:length, length} ->
            max(minimum_size, length)

          :min_content ->
            max(minimum_size, grid_intrinsic(intrinsic, :min))

          maximum when maximum in [:auto, :max_content] ->
            max(minimum_size, grid_intrinsic(intrinsic, :max))

          {:fr, _fraction} ->
            minimum_size
        end
    end
  end

  defp grid_intrinsic(intrinsic, kind) do
    case intrinsic do
      %{min: minimum, max: maximum} -> if(kind == :min, do: minimum, else: maximum)
      value -> value
    end
  end

  defp grid_flexible_track_minimum(track, intrinsic, axis) do
    minimum =
      case track do
        {:fr, _fraction} -> grid_minimum_track_size(:auto, intrinsic)
        {:minmax, minimum, {:fr, _fraction}} -> grid_minimum_track_size(minimum, intrinsic)
      end

    case axis do
      :row -> max(minimum, grid_intrinsic(intrinsic, :min))
      :column -> minimum
    end
  end

  defp grid_minimum_track_size(minimum, intrinsic) do
    case minimum do
      {:length, length} -> length
      :auto -> if is_map(intrinsic), do: intrinsic.auto, else: intrinsic
      :min_content -> grid_intrinsic(intrinsic, :min)
      :max_content -> grid_intrinsic(intrinsic, :max)
    end
  end

  defp grid_automatic_minimum(item, tracks) do
    edges = horizontal_box_size(item.style)

    case resolved_constraint_size(item.style, :min_width, nil) do
      minimum when is_number(minimum) ->
        if :maps.get(:box_sizing, item.style, nil) == :border_box,
          do: max(minimum, edges),
          else: minimum + edges

      _ ->
        flexible_span? =
          item.column_end - item.column_start > 1 and
            tracks
            |> Enum.slice(item.column_start - 1, item.column_end - item.column_start)
            |> Enum.any?(&(grid_track_fraction(&1) != nil))

        if flexible_span? or
             :maps.get(:overflow_x, item.style, :visible) in [:auto, :scroll, :hidden],
           do: edges,
           else: Map.get(item, :min_content_width, item.intrinsic_width)
    end
  end

  defp distribute_flexible_grid_tracks(tracks, available_size) do
    HtmlValidator.reserve_render_resource(:max_work, length(tracks), :layout)

    {zero_fraction_tracks, flexible_tracks} =
      Enum.split_with(tracks, &(&1.fraction <= 0))

    resolved =
      Map.new(zero_fraction_tracks, fn track ->
        {track.index, track.minimum}
      end)

    remaining =
      max(
        available_size -
          Enum.reduce(zero_fraction_tracks, 0.0, &(&1.minimum + &2)),
        0.0
      )

    case flexible_tracks do
      [] ->
        resolved

      flexible_tracks ->
        fraction_total = Enum.reduce(flexible_tracks, 0.0, &(&1.fraction + &2))
        fraction_unit = remaining / max(fraction_total, 1.0)

        {constrained_tracks, unconstrained_tracks} =
          Enum.split_with(
            flexible_tracks,
            &(fraction_unit * &1.fraction < &1.minimum)
          )

        case constrained_tracks do
          [] ->
            Enum.reduce(unconstrained_tracks, resolved, fn track, sizes ->
              Map.put(sizes, track.index, fraction_unit * track.fraction)
            end)

          constrained_tracks ->
            constrained_size =
              Enum.reduce(constrained_tracks, 0.0, &(&1.minimum + &2))

            constrained_sizes =
              Enum.reduce(constrained_tracks, resolved, fn track, sizes ->
                Map.put(sizes, track.index, track.minimum)
              end)

            Map.merge(
              constrained_sizes,
              distribute_flexible_grid_tracks(
                unconstrained_tracks,
                max(remaining - constrained_size, 0.0)
              )
            )
        end
    end
  end

  defp stretch_grid_tracks(sizes, tracks, gap, available_size, alignment) do
    case {alignment, available_size} do
      {:stretch, available_size} when is_number(available_size) ->
        stretchable_indexes =
          tracks
          |> Enum.with_index()
          |> Enum.flat_map(fn
            {:auto, index} -> [index]
            {{:minmax, _minimum, :auto}, index} -> [index]
            {_track, _index} -> []
          end)

        free_space = max(available_size - grid_tracks_size(sizes, gap), 0.0)

        cond do
          stretchable_indexes == [] ->
            sizes

          free_space == 0.0 ->
            sizes

          true ->
            extra = free_space / length(stretchable_indexes)
            stretchable_indexes = MapSet.new(stretchable_indexes)

            Enum.with_index(sizes, fn size, index ->
              case MapSet.member?(stretchable_indexes, index) do
                true -> size + extra
                false -> size
              end
            end)
        end

      _ ->
        sizes
    end
  end

  defp grid_tracks_size(sizes, gap) do
    Enum.sum(sizes) + gap * max(length(sizes) - 1, 0)
  end

  defp grid_item_boxes(
         items,
         style,
         x,
         y,
         content_width,
         content_height,
         column_sizes,
         row_sizes,
         container_flow_metadata
       ) do
    column_gap = grid_column_gap(style)
    row_gap = grid_row_gap(style)
    grid_width = grid_tracks_size(column_sizes, column_gap)
    grid_height = grid_tracks_size(row_sizes, row_gap)
    rtl? = Map.get(style, :direction, :ltr) == :rtl

    alignment_style =
      if rtl? do
        case Map.get(style, :justify_content) do
          :left -> Map.put(style, :justify_content, :end)
          :right -> Map.put(style, :justify_content, :start)
          _ -> style
        end
      else
        style
      end

    {content_x, content_gap} =
      content_distribution(
        alignment_style,
        :justify_content,
        content_width - grid_width,
        column_gap,
        length(column_sizes)
      )

    {content_y, row_gap} =
      content_distribution(
        style,
        :align_content,
        content_height - grid_height,
        row_gap,
        length(row_sizes)
      )

    rules =
      case style do
        style when is_map_key(style, :row_rule_style) or is_map_key(style, :column_rule_style) ->
          NativeElixirPdfUtilities.HtmlToPdf.GridGapPaint.grid(
            style,
            items,
            %{x: x + content_x, top: y - content_y, width: content_width, rtl?: rtl?},
            {column_sizes, content_gap},
            {row_sizes, row_gap}
          )
          |> tag_boxes(container_flow_metadata)

        _ ->
          []
      end

    Enum.reduce_while(items, {:ok, rules}, fn item, {:ok, acc} ->
      item =
        position_grid_item(
          item,
          style,
          x + content_x,
          y - content_y,
          column_sizes,
          row_sizes,
          content_gap,
          row_gap
        )

      item = GridTracks.inherit(item, style, column_sizes, row_sizes)

      item =
        if rtl?, do: %{item | x: x + content_width - (item.x - x) - item.box_width}, else: item

      {:ok, boxes} = flex_item_boxes(item, :row)

      tagged_boxes =
        tag_atomic_boxes(
          boxes,
          Map.put(
            container_flow_metadata,
            :parallel_item_bounds,
            {item.y, item.y - item.box_height}
          )
        )

      anchored_boxes =
        attach_outline_anchor(item, attach_html_target(item.style, tagged_boxes, item.x, item.y))

      anchored_boxes =
        if is_map_key(style, :_reading_scope),
          do:
            NativeElixirPdfUtilities.HtmlToPdf.ReadingFlow.attach(
              anchored_boxes,
              style,
              item,
              :grid
            ),
          else: anchored_boxes

      {:cont, {:ok, acc ++ anchored_boxes}}
    end)
  end

  defp position_grid_item(
         item,
         container_style,
         x,
         y,
         column_sizes,
         row_sizes,
         column_gap,
         row_gap
       ) do
    area_x = x + grid_track_offset(column_sizes, column_gap, item.column_start)
    area_y = y - grid_track_offset(row_sizes, row_gap, item.row_start)
    area_width = grid_track_span(column_sizes, column_gap, item.column_start, item.column_end)
    area_height = grid_track_span(row_sizes, row_gap, item.row_start, item.row_end)
    justify = grid_item_justify(item, container_style)
    align = grid_item_align(item, container_style)

    width_auto =
      NativeElixirPdfUtilities.Validators.CssSizingValidator.margin_flags(item.style, :width) !=
        {false, false}

    height_auto =
      NativeElixirPdfUtilities.Validators.CssSizingValidator.margin_flags(item.style, :height) !=
        {false, false}

    {box_width, box_height} =
      if Map.has_key?(item, :image) do
        {width, height} = image_content_size(item.style, area_width, area_height)
        {width + horizontal_box_size(item.style), height + vertical_box_size(item.style)}
      else
        {grid_aligned_box_size(
           item,
           :width,
           if(width_auto, do: :flex_start, else: justify),
           area_width
         ),
         grid_aligned_box_size(
           item,
           :height,
           if(height_auto, do: :flex_start, else: align),
           area_height
         )}
      end

    x_offset =
      if width_auto,
        do:
          NativeElixirPdfUtilities.Validators.CssSizingValidator.auto_margin_offset(
            item.style,
            :width,
            area_width - box_width - item.margin.left - item.margin.right,
            :flow
          ),
        else: grid_axis_position(justify, box_width, area_width)

    y_offset =
      if height_auto,
        do:
          NativeElixirPdfUtilities.Validators.CssSizingValidator.auto_margin_offset(
            item.style,
            :height,
            area_height - box_height - item.margin.top - item.margin.bottom,
            :flow
          ),
        else:
          (case Map.get(item, :alignment_baseline) do
             {:first, depth, above, _} ->
               above - depth - item.margin.top

             {:last, depth, _, below} ->
               area_height - below - depth - item.margin.top

             nil ->
               grid_axis_position(
                 align,
                 box_height + item.margin.top + item.margin.bottom,
                 area_height
               )
           end)

    Map.merge(item, %{
      x: area_x + x_offset + item.margin.left,
      y: area_y - y_offset - item.margin.top,
      box_width: box_width,
      box_height: box_height
    })
  end

  defp content_distribution(style, property, free_space, gap, count) do
    case Map.get(style, property, :flex_start) do
      {safety, position} when safety in [:safe, :unsafe] ->
        {box_alignment_offset({safety, position}, free_space), gap}

      alignment when alignment in [:end, :flex_end] ->
        {free_space, gap}

      :center ->
        {free_space / 2, gap}

      :space_between when count > 1 and free_space > 0 ->
        {0.0, gap + free_space / (count - 1)}

      :space_around when count > 0 and free_space > 0 ->
        distributed_gap = gap + free_space / count
        {free_space / count / 2, distributed_gap}

      :space_evenly when count > 0 and free_space > 0 ->
        distributed_gap = gap + free_space / (count + 1)
        {free_space / (count + 1), distributed_gap}

      distribution when distribution in [:space_around, :space_evenly] and count > 0 ->
        {free_space / 2, gap}

      _ ->
        {0.0, gap}
    end
  end

  defp grid_track_offset(sizes, gap, start_line) do
    HtmlValidator.reserve_render_resource(:max_work, start_line - 1, :layout)

    sizes
    |> Enum.take(start_line - 1)
    |> Enum.sum()
    |> Kernel.+(gap * max(start_line - 1, 0))
  end

  defp grid_track_span(sizes, gap, start_line, end_line) do
    span_count = max(end_line - start_line, 1)

    HtmlValidator.reserve_render_resource(
      :max_work,
      start_line - 1 + span_count,
      :layout
    )

    sizes
    |> Enum.drop(start_line - 1)
    |> Enum.take(span_count)
    |> Enum.sum()
    |> Kernel.+(gap * max(span_count - 1, 0))
  end

  defp grid_aligned_box_size(item, axis, align, area_size) do
    margin =
      case axis do
        :width -> item.margin.left + item.margin.right
        :height -> item.margin.top + item.margin.bottom
      end

    intrinsic =
      case axis do
        :width -> item.intrinsic_width
        :height -> item.intrinsic_height
      end

    box_size =
      case {align, Map.get(item.style, axis), Map.has_key?(item, :image)} do
        {:stretch, auto, false} when auto in [nil, :auto] -> max(area_size - margin, 0.0)
        _ -> intrinsic
      end

    decoration =
      case axis do
        :width -> horizontal_box_size(item.style)
        :height -> vertical_box_size(item.style)
      end

    resolved_content_size(item.style, axis, area_size, max(box_size - decoration, 0.0)) +
      decoration
  end

  defp grid_axis_position(align, box_size, area_size) do
    box_alignment_offset(align, area_size - box_size)
  end

  # Flex and grid use the same overflow-position rule. Only flex-relative
  # start/end reverse with an axis; logical start/end keep the writing axis.
  defp box_alignment_offset(alignment, free, reverse \\ false) do
    case alignment do
      {:safe, _} when free < 0 ->
        0.0

      {safety, position} when safety in [:safe, :unsafe] ->
        box_alignment_offset(position, free, reverse)

      position when position in [:end, :self_end, :right, :last_baseline] ->
        free

      :flex_end ->
        if reverse, do: 0.0, else: free

      :flex_start ->
        if reverse, do: free, else: 0.0

      :center ->
        free / 2

      _ ->
        0.0
    end
  end

  defp grid_item_align(item, container_style) do
    case :maps.get(:align_self, item.style, :auto) do
      :auto -> :maps.get(:align_items, container_style, :stretch)
      align -> align
    end
  end

  defp grid_item_justify(item, container_style) do
    alignment =
      case :maps.get(:justify_self, item.style, :auto) do
        :auto -> :maps.get(:justify_items, container_style, :stretch)
        justify -> justify
      end

    position =
      case alignment do
        {_, position} -> position
        position -> position
      end

    opposite? =
      Map.get(item.style, :direction, :ltr) != Map.get(container_style, :direction, :ltr)

    position =
      case {position, opposite?, Map.get(container_style, :direction, :ltr)} do
        {:self_start, true, _} -> :end
        {:self_end, true, _} -> :start
        {:left, _, :rtl} -> :end
        {:right, _, :rtl} -> :start
        _ -> position
      end

    case alignment do
      {safety, _} -> {safety, position}
      _ -> position
    end
  end

  defp grid_column_gap(style) do
    :maps.get(:column_gap, style, 0.0)
  end

  defp grid_row_gap(style) do
    :maps.get(:row_gap, style, 0.0)
  end

  defp layout_flex(style, children, x, y, width, previous \\ nil) do
    margin = Map.get(style, :margin, edges(0.0, 0.0, :maps.get(:margin_after, style, 0.0), 0.0))

    rounded_rows? =
      flex_main_axis(style) == :row and :maps.get(:flex_wrap, style, :nowrap) != :nowrap and
        is_number(
          resolved_content_size(style, :height, :maps.get(:_containing_height, style, nil), nil)
        )

    padding = Map.get(style, :padding, edges(0.0))

    padding =
      if rounded_rows? do
        Map.new(padding, fn {side, value} ->
          {side, Float.floor(value / @css_pixel_points * 64) / 64 * @css_pixel_points}
        end)
      else
        padding
      end

    style = if rounded_rows?, do: Map.put(style, :padding, padding), else: style
    border_widths = Map.get(style, :border_widths, edges(0.0))
    available_box_width = width - margin.left - margin.right

    content_width =
      resolved_content_size(
        style,
        :width,
        width,
        available_box_width - horizontal_box_size(style)
      )

    box_width =
      content_width + border_widths.left + padding.left + padding.right + border_widths.right

    content_width =
      if previous != nil and previous.vertical,
        do: max(content_width - 11.25, 0.0),
        else: content_width

    horizontal_gutter = if previous != nil and previous.horizontal, do: 11.25, else: 0.0

    box_x = x + margin.left
    box_top = y - margin.top
    content_x = box_x + border_widths.left + padding.left
    content_top = box_top - border_widths.top - padding.top

    # Keep the row origin on the same subpixel grid as allocated row sizes.
    content_top =
      if rounded_rows?,
        do: Float.ceil(content_top / @css_pixel_points * 64) / 64 * @css_pixel_points,
        else: content_top

    main_axis = flex_main_axis(style)

    containing_height =
      if rounded_rows?,
        do: rounded_content_size(style, :height, :maps.get(:_containing_height, style, nil), nil),
        else:
          resolved_content_size(style, :height, :maps.get(:_containing_height, style, nil), nil)

    containing_height =
      if is_number(containing_height),
        do: max(containing_height - horizontal_gutter, 0.0),
        else: nil

    style =
      NativeElixirPdfUtilities.Validators.CssBoxAlignmentValidator.used_gaps(
        style,
        content_width,
        containing_height
      )

    {available_main, available_cross} =
      case main_axis do
        :row -> {content_width, containing_height}
        :column -> {containing_height, content_width}
      end

    with {:ok, items} <-
           flex_items(children, main_axis, available_main, available_cross) do
      case items do
        [] ->
          content_height =
            resolved_content_size(style, :height, :maps.get(:_containing_height, style, nil), 0.0)

          box_height = content_height + vertical_box_size(style)

          background_box =
            background_box(style, box_x, box_top - box_height, box_width, box_height)

          boxes =
            mark_box_geometry(
              style,
              tag_boxes(background_box, break_metadata(style)),
              %{x: box_x, top: box_top, width: box_width, height: box_height}
            )

          {:ok, boxes, box_top - box_height - margin.bottom}

        items ->
          lines = flex_lines(items, style, content_width)
          natural_height = flex_content_height(lines, style)

          outer_height =
            if horizontal_gutter > 0 do
              resolved_content_size(
                style,
                :height,
                :maps.get(:_containing_height, style, nil),
                natural_height + horizontal_gutter
              )
            else
              natural_height
            end

          content_height = max(outer_height - horizontal_gutter, 0.0)

          box_height =
            border_widths.top + padding.top + outer_height + padding.bottom +
              border_widths.bottom

          flow_metadata =
            style
            |> break_metadata()
            |> Map.put(:flow_id, {:flex, box_x, box_top})

          background_box =
            style
            |> background_box(box_x, box_top - box_height, box_width, box_height)
            |> tag_boxes(flow_metadata)

          with {:ok, item_boxes} <-
                 flex_line_boxes(
                   lines,
                   style,
                   content_x,
                   content_top,
                   content_width,
                   content_height,
                   flow_metadata
                 ) do
            content = %{
              x: content_x,
              top: content_top,
              width: box_width - horizontal_box_size(style),
              height: outer_height,
              content_height: content_height
            }

            case settle_popover_items(style, item_boxes, content, previous) do
              {:paint, item_boxes} ->
                next_y = box_top - box_height - margin.bottom

                boxes =
                  mark_box_geometry(style, background_box ++ item_boxes, %{
                    x: box_x,
                    top: box_top,
                    width: box_width,
                    height: box_height
                  })

                {:ok, boxes, next_y}

              {:relayout, geometry} ->
                layout_flex(style, children, x, y, width, geometry)
            end
          end
      end
    end
  end

  defp flex_items(children, main_axis, available_main, available_cross) do
    children
    |> anonymous_layout_children()
    |> Enum.with_index()
    |> Enum.reduce_while({:ok, []}, fn {child, index}, {:ok, acc} ->
      case flex_item(child, index, main_axis, available_main, available_cross) do
        {:ok, nil} ->
          {:cont, {:ok, acc}}

        {:ok, item} ->
          {:cont,
           {:ok,
            acc ++ [prepare_layout_item(Map.put(item, :cross_basis, available_cross), child)]}}

        {:error, reason} ->
          {:halt, {:error, reason}}
      end
    end)
    |> case do
      {:ok, items} -> {:ok, Enum.sort_by(items, &{&1.order, &1.index})}
      {:error, reason} -> {:error, reason}
    end
  end

  defp anonymous_layout_children(children) do
    children
    |> Enum.chunk_by(&(Map.get(&1, :type) == :text))
    |> Enum.flat_map(fn group ->
      first = hd(group)

      if first.type == :text and length(group) > 1 do
        if Enum.all?(group, &(HtmlValidator.trim_ascii_whitespace(&1.text) == "")) do
          []
        else
          [
            %{
              type: :element,
              tag: nil,
              children: group,
              style: first.style |> text_style() |> Map.put(:display, :block)
            }
          ]
        end
      else
        group
      end
    end)
  end

  defp flex_item(child, index, main_axis, available_main, available_cross) do
    height = if main_axis == :row, do: available_cross, else: available_main

    child = %{
      child
      | style:
          child.style
          |> NativeElixirPdfUtilities.Validators.CssFloatValidator.prepare_item()
          |> Map.put(:_containing_height, height)
    }

    case child do
      %{type: :text, text: text} when is_binary(text) ->
        case text
             |> normalize_inline_whitespace(child.style)
             |> HtmlValidator.trim_ascii_whitespace() do
          "" ->
            {:ok, nil}

          text ->
            style = child.style |> text_style() |> Map.put(:display, :inline)
            runs = [%{text: text, style: child.style}]
            {:ok, build_flex_item(style, runs, index, main_axis, available_main, available_cross)}
        end

      %{type: :element, style: %{display: :none}} ->
        {:ok, nil}

      %{type: :element, style: %{display: :line_break}} ->
        {:ok, nil}

      %{type: :element, style: %{display: :soft_break} = style} ->
        style = style |> text_style() |> Map.put(:display, :inline)
        {:ok, build_flex_item(style, [], index, main_axis, available_main, available_cross)}

      %{type: :element, tag: "ruby", style: style} = ruby ->
        with {:ok, runs} <- inline_runs([ruby], style),
             do:
               {:ok,
                build_flex_item(style, runs, index, main_axis, available_main, available_cross)}

      %{type: :element, style: %{display: :image} = style} ->
        {:ok, build_flex_image_item(style, index, main_axis, available_main, available_cross)}

      %{type: :element, style: %{embedded_document: _surface} = style, children: children} ->
        build_flex_block_item(style, children, index, main_axis, available_main, available_cross)

      %{type: :element, style: %{display: :list_item} = style, children: children} ->
        build_flex_block_item(style, children, index, main_axis, available_main, available_cross)

      %{type: :element, style: %{_fieldset: true} = style, children: children} ->
        build_flex_block_item(style, children, index, main_axis, available_main, available_cross)

      %{type: :element, style: style, children: children} when is_list(children) ->
        style =
          Map.put(
            style,
            :_inline_available_height,
            resolved_content_size(style, :height, :maps.get(:_containing_height, style, nil), nil)
          )

        case if(NativeElixirPdfUtilities.HtmlToPdf.ColumnLayout.enabled?(style),
               do: {:error, :column_context},
               else: inline_runs(children, style)
             ) do
          {:ok, runs} ->
            item = build_flex_item(style, runs, index, main_axis, available_main, available_cross)
            {:ok, Map.put(item, :inline_children, children)}

          {:error, _reason} ->
            build_flex_block_item(
              style,
              children,
              index,
              main_axis,
              available_main,
              available_cross
            )
        end
    end
  end

  defp build_flex_item(style, runs, index, main_axis, available_main, available_cross) do
    margin = Map.get(style, :margin, edges(0.0))

    text_width =
      runs
      |> inline_lines(nil, false)
      |> Enum.map(&intrinsic_inline_line_width(&1, available_main))
      |> Enum.max()

    minimum_width = inline_minimum_content_width(runs)
    style = layout_intrinsic_style(style, minimum_width, text_width)

    {content_main, content_cross, content_minimum} =
      case main_axis do
        :row ->
          content_main = flex_basis(style, :width, available_main, text_width)
          content_height = inline_content_height(runs, content_main, style)

          {content_main,
           resolved_content_size(
             style,
             :height,
             :maps.get(:_containing_height, style, nil),
             content_height
           ), minimum_width}

        :column ->
          content_width = resolved_content_size(style, :width, available_cross, text_width)

          content_height = inline_content_height(runs, content_width, style)

          {flex_basis(style, :height, available_main, content_height), content_width,
           content_height}
      end

    main_box = content_main + flex_main_box_size(style, main_axis)
    cross_box = content_cross + flex_cross_box_size(style, main_axis)

    %{
      index: index,
      style: style,
      runs: runs,
      order: :maps.get(:order, style, 0),
      flex_grow: :maps.get(:flex_grow, style, 0.0),
      flex_shrink: :maps.get(:flex_shrink, style, 1.0),
      main_axis: main_axis,
      main_box: main_box,
      cross_box: cross_box,
      content_minimum: content_minimum,
      outer_main: main_box + flex_main_margin_size(margin, main_axis),
      outer_cross: cross_box + flex_cross_margin_size(margin, main_axis),
      margin: margin
    }
  end

  defp build_flex_block_item(style, children, index, main_axis, available_main, available_cross) do
    margin = Map.get(style, :margin, edges(0.0))

    intrinsic_width =
      if Map.has_key?(style, :embedded_document),
        do: elem(EmbeddedViewportValidator.intrinsic_size(), 0),
        else: flex_block_intrinsic_width(children)

    minimum_width = intrinsic_content_width(children, style, :min)
    style = layout_intrinsic_style(style, minimum_width, intrinsic_width)

    content_width =
      case main_axis do
        :row ->
          default_width =
            if Map.has_key?(style, :embedded_document),
              do: intrinsic_width,
              else: intrinsic_width

          flex_basis(style, :width, available_main, default_width)

        :column ->
          default_width = max(available_cross - flex_cross_box_size(style, :column), 0.0)

          resolved_content_size(style, :width, available_cross, default_width)
      end

    case layout_container_content_height(style, children, max(content_width, 0.0)) do
      {:ok, content_height} ->
        {content_main, content_cross} =
          case main_axis do
            :row ->
              {content_width,
               resolved_content_size(
                 style,
                 :height,
                 :maps.get(:_containing_height, style, nil),
                 content_height
               )}

            :column ->
              {flex_basis(style, :height, available_main, content_height), content_width}
          end

        main_box = content_main + flex_main_box_size(style, main_axis)
        cross_box = content_cross + flex_cross_box_size(style, main_axis)

        {:ok,
         %{
           index: index,
           style: style,
           children: children,
           order: :maps.get(:order, style, 0),
           flex_grow: :maps.get(:flex_grow, style, 0.0),
           flex_shrink: :maps.get(:flex_shrink, style, 1.0),
           main_axis: main_axis,
           main_box: main_box,
           cross_box: cross_box,
           content_minimum: if(main_axis == :row, do: minimum_width, else: content_height),
           outer_main: main_box + flex_main_margin_size(margin, main_axis),
           outer_cross: cross_box + flex_cross_margin_size(margin, main_axis),
           margin: margin
         }}

      {:error, reason} ->
        {:error, reason}
    end
  end

  defp layout_container_content_height(style, children, content_width) do
    NativeElixirPdfUtilities.HtmlToPdf.ColumnLayout.without_page(fn ->
      FloatLayout.with_context(fn ->
        measure_container_content_height(style, children, content_width)
      end)
    end)
  end

  defp measure_container_content_height(style, children, content_width) do
    case style do
      %{embedded_document: _surface} ->
        {:ok,
         resolved_content_size(
           style,
           :height,
           :maps.get(:_containing_height, style, nil),
           elem(EmbeddedViewportValidator.intrinsic_size(), 1)
         )}

      %{display: :table} ->
        nested_style = Map.put(style, :margin, edges(0.0))
        available_width = content_width + horizontal_box_size(style)

        with {:ok, _boxes, next_y} <-
               layout_table(nested_style, children, 0.0, 0.0, available_width) do
          {:ok, max(0.0 - next_y - vertical_box_size(style), 0.0)}
        end

      %{display: display} when display in [:grid, :inline_grid] ->
        nested_style = Map.put(style, :margin, edges(0.0))
        available_width = content_width + horizontal_box_size(style)

        with {:ok, _boxes, next_y} <-
               layout_grid(nested_style, children, 0.0, 0.0, available_width) do
          {:ok, max(0.0 - next_y - vertical_box_size(style), 0.0)}
        end

      %{display: display} when display in [:flex, :inline_flex] ->
        nested_style = Map.put(style, :margin, edges(0.0))
        available_width = content_width + horizontal_box_size(style)

        with {:ok, _boxes, next_y} <-
               layout_flex(nested_style, children, 0.0, 0.0, available_width) do
          {:ok, max(0.0 - next_y - vertical_box_size(style), 0.0)}
        end

      _ ->
        with {:ok, _boxes, content_height} <-
               layout_block_content(children, style, 0.0, 0.0, content_width, %{}) do
          {:ok, content_height}
        end
    end
  end

  defp build_flex_image_item(style, index, main_axis, available_main, available_cross) do
    margin = Map.get(style, :margin, edges(0.0))

    {available_width, available_height} =
      case main_axis do
        :row -> {available_main, available_cross}
        :column -> {available_cross, available_main}
      end

    property = if main_axis == :row, do: :width, else: :height

    constraints =
      if main_axis == :row, do: [:min_width, :max_width], else: [:min_height, :max_height]

    intrinsic_style = Map.drop(style, [property | constraints])

    {content_width, content_height} =
      image_content_size(intrinsic_style, available_width, available_height)

    {content_main, _intrinsic_cross} =
      case main_axis do
        :row -> {content_width, content_height}
        :column -> {content_height, content_width}
      end

    content_minimum = content_main
    content_main = flex_basis(style, property, available_main, content_main)

    {preferred_width, preferred_height} =
      image_content_size(Map.drop(style, constraints), available_width, available_height)

    content_cross = if main_axis == :row, do: preferred_height, else: preferred_width

    main_box = content_main + flex_main_box_size(style, main_axis)
    cross_box = content_cross + flex_cross_box_size(style, main_axis)

    %{
      index: index,
      style: style,
      image: :maps.get(:image, style, :deferred),
      order: :maps.get(:order, style, 0),
      flex_grow: :maps.get(:flex_grow, style, 0.0),
      flex_shrink: :maps.get(:flex_shrink, style, 1.0),
      main_axis: main_axis,
      main_box: main_box,
      cross_box: cross_box,
      content_minimum: content_minimum,
      outer_main: main_box + flex_main_margin_size(margin, main_axis),
      outer_cross: cross_box + flex_cross_margin_size(margin, main_axis),
      margin: margin
    }
  end

  defp flex_basis(style, size_property, available_size, intrinsic_size) do
    constraints =
      if size_property == :width,
        do: [:min_width, :max_width],
        else: [:min_height, :max_height]

    # The flex base ignores main-axis min/max constraints. Those apply to the
    # hypothetical size and to each proposed size in the freezing algorithm.
    unconstrained = Map.drop(style, constraints)

    cross_property = if size_property == :width, do: :height, else: :width

    cross =
      resolved_content_size(
        unconstrained,
        cross_property,
        Map.get(style, :_containing_height),
        nil
      )

    ratio = NativeElixirPdfUtilities.Validators.CssSizingValidator.preferred_ratio(style)

    intrinsic_size =
      if is_number(cross) and is_number(ratio),
        do: ratio_content_size(unconstrained, cross, ratio, size_property),
        else: intrinsic_size

    case :maps.get(:flex_basis, style, :auto) do
      :auto ->
        resolved_content_size(unconstrained, size_property, available_size, intrinsic_size)

      :content ->
        intrinsic_size

      basis ->
        unconstrained
        |> Map.put(size_property, basis)
        |> resolved_content_size(size_property, available_size, intrinsic_size)
    end
  end

  # Both inline and block flex items use these measurements for intrinsic basis
  # keywords and explicit intrinsic min/max sizes, with the same box-sizing basis.
  defp layout_intrinsic_style(style, minimum, maximum) do
    edges =
      if :maps.get(:box_sizing, style, nil) == :border_box,
        do: horizontal_box_size(style),
        else: 0.0

    Map.put(style, :_intrinsic_widths, %{
      min_content: minimum + edges,
      max_content: maximum + edges,
      auto: maximum + edges
    })
  end

  defp flex_lines(items, style, content_width) do
    main_axis = flex_main_axis(style)
    gap = flex_main_gap(style)
    available_main = flex_available_main(style, main_axis, content_width, items, gap)

    constraint_available_main =
      case main_axis do
        :row ->
          available_main

        :column ->
          resolved_content_size(style, :height, :maps.get(:_containing_height, style, nil), nil)
      end

    wrap = :maps.get(:flex_wrap, style, :nowrap)

    lines =
      Enum.reduce(items, [], fn item, lines ->
        {minimum, maximum} = flex_main_constraints(item, constraint_available_main)
        hypothetical = constrain_flex_main(item.main_box, minimum, maximum)

        item =
          Map.put(
            item,
            :hypothetical_outer_main,
            hypothetical + flex_main_margin_size(item.margin, main_axis)
          )

        append_flex_item_to_lines(lines, item, wrap, available_main, gap)
      end)

    lines =
      Enum.map(
        lines,
        &resolve_flex_line(&1, available_main, constraint_available_main, gap, style)
      )

    if Enum.any?(items, &(Map.get(&1.style, :visibility) == :collapse)) do
      content_height = flex_content_height(lines, style)
      {distributed, _, _} = flex_cross_distribution(lines, style, content_width, content_height)

      struts =
        for line <- distributed,
            item <- line.items,
            :maps.get(:visibility, item.style, nil) == :collapse,
            into: %{},
            do:
              {item.index,
               if(wrap != :nowrap,
                 do: line.cross,
                 else: if(main_axis == :row, do: content_height, else: content_width)
               )}

      visible = Enum.reject(items, &Map.has_key?(struts, &1.index))
      available_main = flex_available_main(style, main_axis, content_width, visible, gap)

      restarted =
        Enum.reduce(items, [], fn item, lines ->
          collapsed? = Map.has_key?(struts, item.index)
          item = if collapsed?, do: %{item | outer_main: 0.0}, else: item

          line_gap =
            if collapsed? or lines == [] or
                 Enum.all?(List.last(lines).items, &Map.has_key?(struts, &1.index)),
               do: 0.0,
               else: gap

          append_flex_item_to_lines(lines, item, wrap, available_main, line_gap)
        end)

      Enum.map(restarted, fn line ->
        {collapsed, visible} = Enum.split_with(line.items, &Map.has_key?(struts, &1.index))

        resolved =
          resolve_flex_line(
            %{line | items: visible},
            available_main,
            constraint_available_main,
            gap,
            style
          )

        cross = Enum.reduce(collapsed, resolved.cross, &max(Map.fetch!(struts, &1.index), &2))
        %{resolved | cross: cross}
      end)
    else
      lines
    end
  end

  defp append_flex_item_to_lines(lines, item, wrap, available_main, gap) do
    outer_main = Map.get(item, :hypothetical_outer_main, item.outer_main)

    case lines do
      [] ->
        [%{items: [item], base_main: outer_main}]

      lines ->
        [line | previous] = Enum.reverse(lines)
        next_base = line.base_main + gap + outer_main

        case wrap != :nowrap and line.items != [] and next_base > available_main do
          true ->
            Enum.reverse(previous) ++ [line, %{items: [item], base_main: outer_main}]

          false ->
            Enum.reverse(previous) ++
              [%{line | items: line.items ++ [item], base_main: next_base}]
        end
    end
  end

  defp resolve_flex_line(line, available_main, constraint_available_main, gap, style) do
    item_gap_total = gap * max(length(line.items) - 1, 0)
    base_without_gap = Enum.reduce(line.items, 0.0, &(&1.outer_main + &2))

    free_space = available_main - base_without_gap - item_gap_total

    resolved = resolve_flex_item_sizes(line.items, free_space, constraint_available_main)

    items =
      Enum.zip_with(line.items, resolved, fn original, item ->
        case item.main_axis do
          :row when not is_map_key(item, :image) and item.main_box != original.main_box ->
            content_width = max(item.main_box - flex_main_box_size(item.style, :row), 0.0)

            cross_box =
              layout_item_content_height(item, content_width) + vertical_box_size(item.style)

            %{
              item
              | cross_box: cross_box,
                outer_cross: cross_box + flex_cross_margin_size(item.margin, :row)
            }

          _ ->
            resolve_flex_image_cross_size(item)
        end
      end)

    outer_main = Enum.reduce(items, 0.0, &(&1.outer_main + &2)) + item_gap_total
    {items, cross} = flex_baseline_groups(items, style)

    %{items: items, main: outer_main, cross: cross}
  end

  defp resolve_flex_image_cross_size(item) do
    property = if item.main_axis == :row, do: :height, else: :width

    if Map.has_key?(item, :image) and Map.get(item.style, property) in [nil, :auto] do
      main_property = if item.main_axis == :row, do: :width, else: :height

      constraints =
        if item.main_axis == :row, do: [:min_width, :max_width], else: [:min_height, :max_height]

      style =
        item.style
        |> Map.drop(constraints)
        |> Map.put(
          main_property,
          declared_size_for_border_box(item.style, main_property, item.main_box)
        )

      {width_basis, height_basis} =
        if item.main_axis == :row, do: {nil, item.cross_basis}, else: {item.cross_basis, nil}

      {width, height} = image_content_size(style, width_basis, height_basis)
      cross = if item.main_axis == :row, do: height, else: width
      cross_box = cross + flex_cross_box_size(item.style, item.main_axis)

      %{
        item
        | cross_box: cross_box,
          outer_cross: cross_box + flex_cross_margin_size(item.margin, item.main_axis)
      }
    else
      item
    end
  end

  defp resolve_flex_item_sizes(items, free_space, available_main) do
    {items, hypothetical_free_space} =
      Enum.map_reduce(items, free_space, fn item, remaining_space ->
        {minimum, maximum} = flex_main_constraints(item, available_main)
        hypothetical = constrain_flex_main(item.main_box, minimum, maximum)

        {Map.merge(item, %{
           flex_base_main: item.main_box,
           flex_minimum_main: minimum,
           flex_maximum_main: maximum,
           flex_hypothetical_main: hypothetical
         }), remaining_space - (hypothetical - item.main_box)}
      end)

    mode = if hypothetical_free_space > 0, do: :grow, else: :shrink

    {items, initial_free_space} =
      Enum.map_reduce(items, free_space, fn item, remaining_space ->
        factor = if mode == :grow, do: item.flex_grow, else: item.flex_shrink

        frozen =
          factor == 0 or
            (mode == :grow and item.flex_base_main > item.flex_hypothetical_main) or
            (mode == :shrink and item.flex_base_main < item.flex_hypothetical_main)

        target = if frozen, do: item.flex_hypothetical_main, else: item.flex_base_main
        item = item |> resize_flex_item(target) |> Map.put(:flex_frozen, frozen)
        {item, remaining_space - (target - item.flex_base_main)}
      end)

    items
    |> redistribute_flex_space(free_space, initial_free_space, mode)
    |> Enum.map(
      &Map.drop(&1, [
        :flex_base_main,
        :flex_minimum_main,
        :flex_maximum_main,
        :flex_hypothetical_main,
        :flex_frozen
      ])
    )
  end

  defp redistribute_flex_space(items, free_space, initial_free_space, mode) do
    {remaining_space, factor_sum, total_weight, unfrozen?} =
      Enum.reduce(items, {free_space, 0.0, 0.0, false}, fn item,
                                                           {remaining, factors, weight, unfrozen?} ->
        if item.flex_frozen do
          {remaining - (item.main_box - item.flex_base_main), factors, weight, unfrozen?}
        else
          factor = if mode == :grow, do: item.flex_grow, else: item.flex_shrink
          {remaining, factors + factor, weight + flex_distribution_weight(item, mode), true}
        end
      end)

    if unfrozen? do
      # Partial factors apply to the original free space even after another item
      # freezes. Shrink factors are unscaled for this cap, unlike their weights.
      partial_space = initial_free_space * factor_sum

      remaining_space =
        if factor_sum < 1 and abs(partial_space) < abs(remaining_space),
          do: partial_space,
          else: remaining_space

      {adjusted, total_violation} =
        Enum.map_reduce(items, 0.0, fn item, total ->
          if item.flex_frozen do
            {{item, 0.0}, total}
          else
            share =
              if total_weight > 0,
                do: remaining_space * flex_distribution_weight(item, mode) / total_weight,
                else: 0.0

            proposed = item.flex_base_main + share

            constrained =
              constrain_flex_main(proposed, item.flex_minimum_main, item.flex_maximum_main)

            violation = constrained - proposed
            {{resize_flex_item(item, constrained), violation}, total + violation}
          end
        end)

      items =
        Enum.map(adjusted, fn {item, violation} ->
          freeze =
            abs(total_violation) <= 1.0e-9 or
              (total_violation > 0 and violation > 0) or
              (total_violation < 0 and violation < 0)

          Map.put(item, :flex_frozen, item.flex_frozen or freeze)
        end)

      redistribute_flex_space(items, free_space, initial_free_space, mode)
    else
      items
    end
  end

  defp flex_distribution_weight(item, mode) do
    case mode do
      :grow ->
        item.flex_grow

      :shrink ->
        item.flex_shrink *
          max(item.flex_base_main - flex_main_box_size(item.style, item.main_axis), 0.0)
    end
  end

  defp flex_main_constraints(item, available_main) do
    {minimum_property, maximum_property} =
      case item.main_axis do
        :row -> {:min_width, :max_width}
        :column -> {:min_height, :max_height}
      end

    box_size = flex_main_box_size(item.style, item.main_axis)

    constraint_box_size = fn property, fallback ->
      case resolved_constraint_size(item.style, property, available_main) do
        constraint when is_number(constraint) ->
          case :maps.get(:box_sizing, item.style, :content_box) do
            :border_box -> max(constraint, box_size)
            :content_box -> constraint + box_size
          end

        _ ->
          fallback
      end
    end

    automatic_minimum =
      if Map.get(item.style, minimum_property, :auto) in [nil, :auto] and
           :maps.get(:overflow_x, item.style, :visible) not in [:auto, :scroll, :hidden] and
           :maps.get(:overflow_y, item.style, :visible) not in [:auto, :scroll, :hidden] do
        content = Map.get(item, :content_minimum, 0.0)
        property = if item.main_axis == :row, do: :width, else: :height

        specified =
          item.style
          |> Map.drop([minimum_property, maximum_property])
          |> resolved_content_size(property, available_main, nil)

        cross_property = if item.main_axis == :row, do: :height, else: :width

        cross =
          resolved_content_size(
            item.style,
            cross_property,
            Map.get(item.style, :_containing_height),
            nil
          )

        natural_ratio =
          case Map.get(item, :image) do
            %{width: width, height: height} when height > 0 -> width / height
            _ -> nil
          end

        ratio =
          NativeElixirPdfUtilities.Validators.CssSizingValidator.preferred_ratio(
            item.style,
            natural_ratio
          )

        content =
          if is_number(cross) and is_number(ratio) do
            transferred = ratio_content_size(item.style, cross, ratio, property)

            if Map.has_key?(item, :image),
              do: min(content, transferred),
              else: max(content, transferred)
          else
            content
          end

        content = if is_number(specified), do: min(content, specified), else: content
        maximum = constraint_box_size.(maximum_property, nil)
        if is_number(maximum), do: min(content + box_size, maximum), else: content + box_size
      else
        box_size
      end

    minimum = constraint_box_size.(minimum_property, automatic_minimum)
    maximum = constraint_box_size.(maximum_property, nil)

    case maximum do
      maximum when is_number(maximum) -> {minimum, max(maximum, minimum)}
      nil -> {minimum, nil}
    end
  end

  defp constrain_flex_main(size, minimum, maximum) do
    size = max(size, minimum)

    case maximum do
      maximum when is_number(maximum) -> min(size, maximum)
      nil -> size
    end
  end

  defp resize_flex_item(item, main_box) do
    outer_main = main_box + flex_main_margin_size(item.margin, item.main_axis)
    %{item | main_box: main_box, outer_main: outer_main}
  end

  defp flex_baseline_groups(items, style) do
    {items, groups} =
      Enum.map_reduce(items, %{}, fn item, groups ->
        align = flex_item_align(item, style)

        auto? =
          NativeElixirPdfUtilities.Validators.CssSizingValidator.margin_flags(item.style, :height) !=
            {false, false}

        if item.main_axis == :row and not auto? and
             align in [:baseline, :first_baseline, :last_baseline] do
          {first, last} = layout_item_baselines(item, item.main_box)
          group = if align == :last_baseline, do: :last, else: :first
          depth = item.margin.top + if(group == :last, do: last, else: first)
          descent = item.outer_cross - depth
          {above, below} = Map.get(groups, group, {0.0, 0.0})

          {Map.put(item, :alignment_baseline, {group, depth}),
           Map.put(groups, group, {max(above, depth), max(below, descent)})}
        else
          {item, groups}
        end
      end)

    cross = Enum.reduce(items, 0.0, &max(&1.outer_cross, &2))

    cross =
      Enum.reduce(groups, cross, fn {_, {above, below}}, size -> max(size, above + below) end)

    {Enum.map(items, fn item ->
       case Map.get(item, :alignment_baseline) do
         {group, depth} ->
           {above, below} = Map.fetch!(groups, group)
           Map.put(item, :alignment_baseline, {group, depth, above, below})

         nil ->
           item
       end
     end), cross}
  end

  # Reuse the inline atomic measurement owner for first/last flow baselines,
  # including nested block, flex, grid and table descendants. Empty/replaced
  # boxes synthesize their baseline at the appropriate border edge.
  defp layout_item_baselines(item, width) do
    if Map.has_key?(item, :image) or Map.has_key?(item, :orthogonal_node) do
      height = Map.get(item, :cross_box, Map.get(item, :intrinsic_height))
      {height, height}
    else
      display =
        case Map.get(item.style, :display) do
          display when display in [:flex, :inline_flex] -> :inline_flex
          display when display in [:grid, :inline_grid] -> :inline_grid
          display when display in [:table, :inline_table] -> :inline_table
          _ -> :inline_block
        end

      style =
        item.style
        |> Map.put(:display, display)
        |> Map.put(:width, declared_size_for_border_box(item.style, :width, width))

      run =
        item |> Map.take([:runs, :children]) |> Map.merge(%{type: :inline_block, style: style})

      measured = measure_inline_block(run, width)
      {measured._inline_first_baseline_depth, measured._inline_baseline_depth}
    end
  end

  defp flex_cross_distribution(lines, style, content_width, content_height) do
    main_axis = flex_main_axis(style)
    cross_gap = flex_cross_gap(style)
    line_count = length(lines)
    wrapped? = :maps.get(:flex_wrap, style, :nowrap) != :nowrap

    {lines, cross_start, cross_gap} =
      if wrapped? do
        available_cross = if main_axis == :row, do: content_height, else: content_width

        occupied_cross =
          Enum.reduce(lines, 0.0, &(&1.cross + &2)) + cross_gap * (line_count - 1)

        free_space = available_cross - occupied_cross

        {lines, free_space} =
          if :maps.get(:align_content, style, :stretch) == :stretch and free_space > 0 do
            {lines, _remaining} =
              Enum.map_reduce(Enum.with_index(lines), free_space, fn {line, index}, remaining ->
                extra =
                  if main_axis == :row do
                    Float.floor(remaining / (line_count - index) / @css_pixel_points * 64) / 64 *
                      @css_pixel_points
                  else
                    free_space / line_count
                  end

                {%{line | cross: line.cross + extra}, remaining - extra}
              end)

            {lines, 0.0}
          else
            {lines, free_space}
          end

        {offset, gap} =
          content_distribution(style, :align_content, free_space, cross_gap, line_count)

        alignment = Map.get(style, :align_content, :none)

        position =
          case alignment do
            {_, position} -> position
            position -> position
          end

        physical? =
          position in [:start, :end, :self_start, :self_end] or
            (match?({:safe, _}, alignment) and free_space < 0)

        offset =
          if Map.get(style, :flex_wrap) == :wrap_reverse and physical?,
            do: free_space - offset,
            else: offset

        {lines, offset, gap}
      else
        {lines, 0.0, cross_gap}
      end

    {lines, cross_start, cross_gap}
  end

  defp flex_line_boxes(lines, style, x, y, content_width, content_height, container_flow_metadata) do
    main_axis = flex_main_axis(style)
    wrapped? = :maps.get(:flex_wrap, style, :nowrap) != :nowrap

    {lines, cross_start, cross_gap} =
      flex_cross_distribution(lines, style, content_width, content_height)

    {lines, _cross_offset} =
      Enum.reduce(lines, {[], cross_start}, fn line, {acc, cross_offset} ->
        line_cross =
          cond do
            wrapped? -> line.cross
            main_axis == :row -> content_height
            true -> resolved_content_size(style, :width, nil, line.cross)
          end

        physical_cross_offset =
          if :maps.get(:flex_wrap, style, :nowrap) == :wrap_reverse do
            available_cross = if main_axis == :row, do: content_height, else: content_width
            available_cross - cross_offset - line_cross
          else
            cross_offset
          end

        positioned =
          flex_position_line(
            line,
            style,
            x,
            y,
            content_width,
            content_height,
            physical_cross_offset,
            line_cross
          )

        {acc ++ positioned, cross_offset + line_cross + cross_gap}
      end)

    Enum.reduce_while(lines, {:ok, []}, fn item, {:ok, acc} ->
      case flex_item_boxes(item, main_axis) do
        {:ok, boxes} ->
          tagged_boxes =
            tag_atomic_boxes(
              boxes,
              Map.put(
                container_flow_metadata,
                :parallel_item_bounds,
                {item.y, item.y - item.box_height}
              )
            )

          anchored_boxes =
            attach_outline_anchor(
              item,
              attach_html_target(item.style, tagged_boxes, item.x, item.y)
            )

          anchored_boxes =
            if is_map_key(style, :_reading_scope),
              do:
                NativeElixirPdfUtilities.HtmlToPdf.ReadingFlow.attach(
                  anchored_boxes,
                  style,
                  item,
                  :flex
                ),
              else: anchored_boxes

          {:cont, {:ok, acc ++ anchored_boxes}}

        {:error, _reason} = error ->
          {:halt, error}
      end
    end)
  end

  defp flex_position_line(
         line,
         style,
         x,
         y,
         content_width,
         content_height,
         cross_offset,
         line_cross
       ) do
    main_axis = flex_main_axis(style)
    available_main = flex_position_available_main(main_axis, content_width, content_height)
    gap = flex_main_gap(style)
    items = flex_direction_items(line.items, style)
    main_dimension = if main_axis == :row, do: :width, else: :height

    auto_count =
      Enum.reduce(items, 0, fn item, count ->
        {start, finish} =
          NativeElixirPdfUtilities.Validators.CssSizingValidator.margin_flags(
            item.style,
            main_dimension
          )

        count + if(start, do: 1, else: 0) + if(finish, do: 1, else: 0)
      end)

    free = max(available_main - line.main, 0.0)

    {items, main_offset, item_gap} =
      if auto_count > 0 and free > 0 do
        share = free / auto_count

        items =
          Enum.map(items, fn item ->
            {start, finish} =
              NativeElixirPdfUtilities.Validators.CssSizingValidator.margin_flags(
                item.style,
                main_dimension
              )

            {start_side, finish_side} =
              if main_axis == :row, do: {:left, :right}, else: {:top, :bottom}

            margin =
              item.margin
              |> Map.update!(start_side, &(&1 + if(start, do: share, else: 0.0)))
              |> Map.update!(finish_side, &(&1 + if(finish, do: share, else: 0.0)))

            %{
              item
              | margin: margin,
                outer_main: item.main_box + flex_main_margin_size(margin, main_axis)
            }
          end)

        {items, 0.0, gap}
      else
        {main_offset, item_gap} = flex_main_distribution(style, line, available_main, gap)
        {items, main_offset, item_gap}
      end

    items
    |> Enum.reduce({[], main_offset}, fn item, {acc, main_offset} ->
      item =
        position_flex_item(
          item,
          style,
          x,
          y,
          content_width,
          cross_offset,
          line_cross,
          main_offset
        )

      {acc ++ [item], main_offset + item.outer_main + item_gap}
    end)
    |> elem(0)
  end

  defp position_flex_item(item, style, x, y, content_width, cross_offset, line_cross, main_offset) do
    main_axis = flex_main_axis(style)
    align = flex_item_align(item, style)
    cross_dimension = if main_axis == :row, do: :height, else: :width

    cross_auto =
      NativeElixirPdfUtilities.Validators.CssSizingValidator.margin_flags(
        item.style,
        cross_dimension
      ) != {false, false}

    align = if cross_auto, do: :flex_start, else: align

    available_cross =
      if main_axis == :column and :maps.get(:flex_wrap, style, :nowrap) == :nowrap,
        do: content_width,
        else: line_cross

    cross_position =
      cond do
        cross_auto ->
          NativeElixirPdfUtilities.Validators.CssSizingValidator.auto_margin_offset(
            item.style,
            cross_dimension,
            available_cross - item.outer_cross,
            :flow
          )

        Map.has_key?(item, :alignment_baseline) ->
          case item.alignment_baseline do
            {:first, depth, above, _below} -> above - depth
            {:last, depth, _above, below} -> line_cross - below - depth
          end

        true ->
          box_alignment_offset(
            align,
            line_cross - item.outer_cross,
            :maps.get(:flex_wrap, style, :nowrap) == :wrap_reverse
          )
      end

    case main_axis do
      :row ->
        box_width = item.main_box
        box_height = flex_aligned_cross_box(item, align, line_cross, :row)

        Map.merge(item, %{
          x: x + main_offset + item.margin.left,
          y: y - cross_offset - cross_position - item.margin.top,
          box_width: box_width,
          box_height: box_height,
          alignment: align
        })

      :column ->
        box_width = flex_aligned_cross_box(item, align, available_cross, :column)
        box_height = item.main_box

        Map.merge(item, %{
          x: x + cross_offset + cross_position + item.margin.left,
          y: y - main_offset - item.margin.top,
          box_width: box_width,
          box_height: box_height,
          alignment: align
        })
    end
  end

  defp flex_item_boxes(item, main_axis) do
    FloatLayout.with_context(fn -> layout_flex_grid_item(item, main_axis) end)
  end

  defp layout_flex_grid_item(item, main_axis) do
    style = item.style
    padding = Map.get(style, :padding, edges(0.0))
    border_widths = Map.get(style, :border_widths, edges(0.0))

    result =
      case Map.get(item, :orthogonal_node) do
        nil ->
          case :maps.get(:image, item, nil) do
            nil ->
              case :maps.get(:children, item, nil) do
                nil -> flex_text_item_boxes(item, main_axis, style, padding, border_widths)
                children -> flex_block_item_boxes(item, style, padding, border_widths, children)
              end

            image ->
              flex_image_item_boxes(item, main_axis, style, padding, border_widths, image)
          end

        source ->
          inherited =
            Map.take(style, [:grid_template_columns, :grid_template_rows, :column_gap, :row_gap])

          raw = source._writing_source

          sized_item =
            if Map.get(source.style, :_writing_parent, :horizontal_tb) == :horizontal_tb,
              do: item,
              else: %{item | box_width: item.box_height, box_height: item.box_width}

          raw_style = Map.merge(raw.style, inherited) |> nested_flex_item_style(sized_item)
          raw = %{raw | style: raw_style}

          source = %{
            source
            | _writing_source: raw,
              style:
                raw_style
                |> Map.put(:_writing_orthogonal, true)
                |> Map.put(
                  :_writing_parent,
                  Map.get(source.style, :_writing_parent, :horizontal_tb)
                )
          }

          with {:ok, boxes, _} <- layout_block(source, item.x, item.y, item.box_width),
               do: {:ok, boxes}
      end

    bounds = %{x: item.x, top: item.y, width: item.box_width, height: item.box_height}
    positioned_style = style |> Map.put(:margin, edges(0.0))

    with {:ok, boxes} <- result,
         {:ok, boxes, _} <-
           position_container_contents(
             %{
               style: positioned_style,
               positioned_children: :maps.get(:positioned_children, item, [])
             },
             boxes,
             item.y - item.box_height,
             item.x,
             item.y,
             item.box_width,
             bounds
           ) do
      boxes =
        Enum.map(boxes, &Map.delete(&1, :css_transform_border_box))
        |> then(
          &mark_box_geometry(style, &1, %{
            x: item.x,
            top: item.y,
            width: item.box_width,
            height: item.box_height
          })
        )

      with {:ok, boxes} <- CssTransformValidator.attach_scope(style, boxes),
           do: {:ok, NativeElixirPdfUtilities.HtmlToPdf.Stacking.attach(boxes, style)}
    end
  end

  defp flex_text_item_boxes(item, main_axis, style, padding, border_widths) do
    content_x = item.x + border_widths.left + padding.left

    content_width =
      item.box_width - border_widths.left - padding.left - padding.right - border_widths.right

    content_top = item.y - border_widths.top - padding.top

    background_boxes =
      background_box(style, item.x, item.y - item.box_height, item.box_width, item.box_height)

    style =
      Map.put(
        style,
        :_inline_available_height,
        max(item.box_height - vertical_box_size(style), 0.0)
      )

    runs =
      case Map.fetch(item, :inline_children) do
        {:ok, children} ->
          children = used_edge_children(children, style, max(content_width, 0.0))
          {:ok, runs} = inline_runs(children, style)
          runs

        :error ->
          item.runs
      end

    {text_boxes, _content_height} =
      inline_text_boxes(
        runs,
        style,
        content_x,
        content_top,
        max(content_width, 0.0),
        layout_line_metadata(style, {:parallel_source, make_ref()})
      )

    {:ok,
     case main_axis do
       :row -> background_boxes ++ text_boxes
       :column -> background_boxes ++ text_boxes
     end}
  end

  defp flex_block_item_boxes(item, style, padding, border_widths, children) do
    children =
      used_edge_children(children, style, max(item.box_width - horizontal_box_size(style), 0.0))

    case :maps.get(:_fieldset, style, false) do
      true ->
        style = nested_flex_item_style(style, item)

        with {:ok, boxes, _} <-
               layout_fieldset(
                 %{type: :element, style: style, children: children},
                 item.x,
                 item.y,
                 item.box_width
               ),
             do: {:ok, boxes}

      false ->
        case :maps.get(:display, style, nil) do
          :list_item ->
            nested_style = nested_flex_item_style(style, item)
            node = %{type: :element, tag: "li", style: nested_style, children: children}

            with {:ok, boxes, _} <-
                   layout_block(node, item.x, item.y, item.box_width) do
              {:ok, boxes}
            end

          :table ->
            nested_style = nested_flex_item_style(style, item)

            with {:ok, boxes, _next_y} <-
                   layout_table(nested_style, children, item.x, item.y, item.box_width) do
              {:ok, boxes}
            end

          display when display in [:grid, :inline_grid] ->
            nested_style = nested_flex_item_style(style, item)

            with {:ok, boxes, _next_y} <-
                   layout_grid(nested_style, children, item.x, item.y, item.box_width) do
              {:ok, boxes}
            end

          display when display in [:flex, :inline_flex] ->
            nested_style = nested_flex_item_style(style, item)

            with {:ok, boxes, _next_y} <-
                   layout_flex(nested_style, children, item.x, item.y, item.box_width) do
              {:ok, boxes}
            end

          _ ->
            flex_plain_block_item_boxes(item, style, padding, border_widths, children)
        end
    end
  end

  defp nested_flex_item_style(style, item) do
    style
    |> Map.drop([:css_transform, :css_translate, :css_rotate, :css_scale])
    |> Map.put(:margin, edges(0.0))
    |> Map.put(:width, declared_size_for_border_box(style, :width, item.box_width))
    |> Map.put(:height, declared_size_for_border_box(style, :height, item.box_height))
    |> Map.drop([:min_width, :max_width, :min_height, :max_height])
  end

  defp flex_plain_block_item_boxes(item, style, padding, border_widths, children) do
    content_x = item.x + border_widths.left + padding.left

    content_width =
      item.box_width - border_widths.left - padding.left - padding.right - border_widths.right

    content_top = item.y - border_widths.top - padding.top

    background_boxes =
      background_box(style, item.x, item.y - item.box_height, item.box_width, item.box_height)

    content =
      case Map.fetch(style, :embedded_document) do
        {:ok, surface} ->
          content_height = max(item.box_height - vertical_box_size(style), 0.0)

          layout_embedded_document(
            surface,
            content_x,
            content_top,
            max(content_width, 0.0),
            content_height,
            %{},
            style
          )

        :error ->
          layout_block_content(
            children,
            nested_flex_item_style(style, item),
            content_x,
            content_top,
            max(content_width, 0.0),
            layout_line_metadata(style, {:parallel_source, make_ref()})
          )
      end

    with {:ok, content_boxes, _content_height} <- content,
         do: {:ok, background_boxes ++ content_boxes}
  end

  defp flex_image_item_boxes(item, main_axis, style, padding, border_widths, image) do
    content_x = item.x + border_widths.left + padding.left

    content_width =
      item.box_width - border_widths.left - padding.left - padding.right - border_widths.right

    content_height =
      item.box_height - border_widths.top - padding.top - padding.bottom - border_widths.bottom

    # Grid items share this painter but do not initialize a flex document canvas.
    layout_context =
      case item do
        %{alignment: alignment} ->
          %{
            main_axis: main_axis,
            alignment: alignment,
            containing_height: :maps.get(:_containing_height, style, nil),
            height:
              resolved_content_size(
                style,
                :height,
                :maps.get(:_containing_height, style, nil),
                nil
              )
          }

        _ ->
          nil
      end

    image_boxes =
      fitted_image_boxes(
        style,
        content_x,
        item.y - border_widths.top - padding.top - max(content_height, 0.0),
        max(content_width, 0.0),
        max(content_height, 0.0),
        image,
        layout_context
      )

    background_boxes =
      background_box(style, item.x, item.y - item.box_height, item.box_width, item.box_height)

    {:ok,
     case main_axis do
       :row -> background_boxes ++ image_boxes
       :column -> background_boxes ++ image_boxes
     end}
  end

  defp flex_content_height(lines, style) do
    intrinsic =
      case flex_main_axis(style) do
        :row ->
          Enum.reduce(lines, 0.0, &(&1.cross + &2)) +
            flex_cross_gap(style) * max(length(lines) - 1, 0)

        :column ->
          Enum.reduce(lines, 0.0, &max(&1.main, &2))
      end

    if flex_main_axis(style) == :row and :maps.get(:flex_wrap, style, :nowrap) != :nowrap,
      do:
        rounded_content_size(
          style,
          :height,
          :maps.get(:_containing_height, style, nil),
          intrinsic
        ),
      else:
        resolved_content_size(
          style,
          :height,
          :maps.get(:_containing_height, style, nil),
          intrinsic
        )
  end

  defp flex_position_available_main(main_axis, content_width, content_height) do
    case main_axis do
      :row -> content_width
      :column -> content_height
    end
  end

  defp flex_main_distribution(style, line, available_main, gap) do
    free_space = available_main - line.main
    count = length(line.items)
    reversed = :maps.get(:flex_direction, style, :row) in [:row_reverse, :column_reverse]
    start_offset = if reversed, do: free_space, else: 0.0

    case :maps.get(:justify_content, style, :flex_start) do
      {safety, position} when safety in [:safe, :unsafe] ->
        {box_alignment_offset({safety, position}, free_space, reversed), gap}

      :start ->
        {0.0, gap}

      :end ->
        {free_space, gap}

      :flex_end ->
        {if(reversed, do: 0.0, else: free_space), gap}

      :center ->
        {free_space / 2, gap}

      :space_between when count > 1 and free_space > 0 ->
        {0.0, gap + free_space / (count - 1)}

      :space_around when count > 0 and free_space > 0 ->
        item_gap = gap + free_space / count
        {free_space / count / 2, item_gap}

      :space_evenly when count > 0 and free_space > 0 ->
        item_gap = gap + free_space / (count + 1)
        {free_space / (count + 1), item_gap}

      distribution when distribution in [:space_around, :space_evenly] ->
        {free_space / 2, gap}

      _ ->
        {start_offset, gap}
    end
  end

  defp flex_aligned_cross_box(item, align, line_cross, main_axis) do
    cross_property =
      case main_axis do
        :row -> :height
        :column -> :width
      end

    # Flex stretch applies only when the computed cross size is auto.
    case {align, Map.get(item.style, cross_property)} do
      {:stretch, auto} when auto in [nil, :auto] ->
        edges = flex_cross_box_size(item.style, main_axis)

        resolved_content_size(
          item.style,
          cross_property,
          line_cross,
          max(line_cross - flex_cross_margin_size(item.margin, main_axis) - edges, 0.0)
        ) + edges

      _ ->
        item.cross_box
    end
  end

  defp flex_item_align(item, container_style) do
    case :maps.get(:align_self, item.style, :auto) do
      :auto -> :maps.get(:align_items, container_style, :stretch)
      align -> align
    end
  end

  defp flex_direction_items(items, style) do
    case :maps.get(:flex_direction, style, :row) do
      direction when direction in [:row_reverse, :column_reverse] -> Enum.reverse(items)
      _ -> items
    end
  end

  defp flex_available_main(style, main_axis, content_width, items, gap) do
    case main_axis do
      :row ->
        content_width

      :column ->
        case resolved_content_size(
               style,
               :height,
               :maps.get(:_containing_height, style, nil),
               nil
             ) do
          height when is_number(height) ->
            height

          _ ->
            Enum.reduce(items, 0.0, &(&1.outer_main + &2)) + gap * max(length(items) - 1, 0)
        end
    end
  end

  defp flex_main_axis(style) do
    case :maps.get(:flex_direction, style, :row) do
      direction when direction in [:column, :column_reverse] -> :column
      _ -> :row
    end
  end

  defp flex_main_gap(style) do
    case flex_main_axis(style) do
      :row -> :maps.get(:column_gap, style, 0.0)
      :column -> :maps.get(:row_gap, style, 0.0)
    end
  end

  defp flex_cross_gap(style) do
    case flex_main_axis(style) do
      :row -> :maps.get(:row_gap, style, 0.0)
      :column -> :maps.get(:column_gap, style, 0.0)
    end
  end

  defp flex_main_box_size(style, main_axis) do
    padding = Map.get(style, :padding, edges(0.0))
    border_widths = Map.get(style, :border_widths, edges(0.0))

    case main_axis do
      :row -> padding.left + padding.right + border_widths.left + border_widths.right
      :column -> padding.top + padding.bottom + border_widths.top + border_widths.bottom
    end
  end

  defp flex_cross_box_size(style, main_axis) do
    padding = Map.get(style, :padding, edges(0.0))
    border_widths = Map.get(style, :border_widths, edges(0.0))

    case main_axis do
      :row -> padding.top + padding.bottom + border_widths.top + border_widths.bottom
      :column -> padding.left + padding.right + border_widths.left + border_widths.right
    end
  end

  defp flex_main_margin_size(margin, main_axis) do
    case main_axis do
      :row -> margin.left + margin.right
      :column -> margin.top + margin.bottom
    end
  end

  defp flex_cross_margin_size(margin, main_axis) do
    case main_axis do
      :row -> margin.top + margin.bottom
      :column -> margin.left + margin.right
    end
  end

  defp flex_block_intrinsic_width(children) do
    Enum.reduce(children, 0.0, fn child, width ->
      max(width, flex_child_intrinsic_width(child))
    end)
  end

  defp flex_child_intrinsic_width(child) do
    case child do
      %{type: :text, text: text, style: style} when is_binary(text) ->
        text
        |> normalize_inline_whitespace(style)
        |> HtmlValidator.trim_ascii_whitespace()
        |> text_width(style)

      %{type: :element, style: %{display: :none}} ->
        0.0

      %{type: :element, style: %{display: :image} = style} ->
        {width, _height} = image_content_size(style)
        width + horizontal_box_size(style)

      %{type: :element, style: %{embedded_document: _surface} = style} ->
        resolved_content_size(
          style,
          :width,
          nil,
          elem(EmbeddedViewportValidator.intrinsic_size(), 0)
        ) +
          horizontal_box_size(style)

      %{type: :element, style: style, children: children} when is_list(children) ->
        case inline_runs(children, style) do
          {:ok, runs} ->
            runs
            |> then(&intrinsic_inline_line_width(&1, nil))
            |> Kernel.+(horizontal_box_size(style))

          {:error, _reason} ->
            flex_block_intrinsic_width(children) + horizontal_box_size(style)
        end
    end
  end

  defp resolved_size(style, property, available_size, default) do
    style =
      if property == :height and is_number(default) and
           (match?(%{height: {:css_intrinsic_size, _}}, style) or
              match?(%{min_height: {:css_intrinsic_size, _}}, style) or
              match?(%{max_height: {:css_intrinsic_size, _}}, style)),
         do:
           Map.put_new(style, :_intrinsic_heights, %{
             min_content: default,
             max_content: default,
             auto: default
           }),
         else: style

    value = Map.get(style, property)

    size =
      if match?({:css_intrinsic_size, _}, value),
        do: resolve_intrinsic_size(value, property, available_size, style, default),
        else: resolved_size_value(value, available_size, style)

    size = size || default

    apply_size_constraints(style, property, size, available_size)
  end

  @doc """
  Resolves a prepared CSS content dimension in points, applying min/max and box-sizing rules.

  Returns a number, `nil` for an unresolved dimension, or
  `{:error, {reason, diagnostic}}` when the calculation fails.
  """
  @spec resolve_content_size(map(), :width | :height, number() | nil, number() | nil) ::
          number() | nil | {:error, Diagnostics.detailed_error()}
  def resolve_content_size(style, property, available_size, default) do
    resolved_content_size(style, property, available_size, default)
  catch
    {:render_resource_limit, {:error, _} = error} -> error
  end

  defp editor_intrinsic_size(style, property, default) do
    # The editor has a one-pixel caret width. Empty values and final newlines
    # reserve one additional line without emitting any synthetic text.
    case {style, property, default} do
      {%{_textarea_caret_line: caret}, :height, n} when is_number(n) ->
        n + if(caret, do: style.line_height, else: 0.0) + style._textarea_horizontal_gutter

      {%{_textarea_gutter: gutter}, :width, n} when is_number(n) ->
        max(n, @css_pixel_points) + gutter

      _ ->
        default
    end
  end

  # Layout callers propagate sizing failures to the enclosing render operation
  # before using a measurement in arithmetic or applying a fallback.
  @doc false
  @spec resolved_content_size(
          map(),
          :width | :height | :min_height | :max_height,
          number() | nil,
          number() | nil
        ) ::
          number() | nil
  def resolved_content_size(style, property, available_size, default) do
    default = editor_intrinsic_size(style, property, default)

    default =
      if property == :height and is_number(default) and
           (is_map_key(style, :contain) or is_map_key(style, :container_type) or
              is_map_key(style, :_html_content_skipped)) do
        NativeElixirPdfUtilities.Validators.CssContainmentValidator.intrinsic(style, :height) ||
          default
      else
        default
      end

    case {:maps.get(:box_sizing, style, :content_box), property} do
      {:border_box, :width} ->
        box_size = horizontal_box_size(style)
        default = if is_number(default), do: default + box_size, else: default
        size = resolved_size(style, property, available_size, default)
        if is_number(size), do: max(size - box_size, 0.0), else: size

      {:border_box, :height} ->
        box_size = vertical_box_size(style)
        default = if is_number(default), do: default + box_size, else: default
        size = resolved_size(style, property, available_size, default)
        if is_number(size), do: max(size - box_size, 0.0), else: size

      _ ->
        resolved_size(style, property, available_size, default)
    end
  end

  @doc """
  Resolves a prepared paint or layout size against its containing axis in points.

  Returns a number, `nil` for an unresolved size, or
  `{:error, {reason, diagnostic}}` when the calculation fails.
  """
  @spec resolve_size_value(term(), number() | nil, map()) ::
          number() | nil | {:error, Diagnostics.detailed_error()}
  def resolve_size_value(value, available_size, style \\ %{}) do
    resolved_size_value(value, available_size, style)
  catch
    {:render_resource_limit, {:error, _} = error} -> error
  end

  @doc false
  @spec resolved_size_value(term(), number() | nil, map()) :: number() | nil
  def resolved_size_value(value, available_size, style \\ %{}) do
    case value do
      {:css_size_math, _} = calculation ->
        case NativeElixirPdfUtilities.Validators.CssSizingValidator.resolve_math(
               calculation,
               available_size,
               style
             ) do
          {:ok, size} -> size
          {:error, _} = error -> throw({:render_resource_limit, error})
        end

      {:min, sizes} when is_list(sizes) ->
        sizes
        |> Enum.map(&resolved_size_value(&1, available_size, style))
        |> then(fn sizes -> if Enum.any?(sizes, &is_nil/1), do: nil, else: Enum.min(sizes) end)

      {:percent, ratio} when is_number(available_size) ->
        max(available_size * ratio, 0.0)

      value when is_number(value) ->
        value

      _ ->
        nil
    end
  end

  defp apply_size_constraints(style, property, size, available_size) do
    case {property, size} do
      {:width, size} when is_number(size) ->
        size
        |> apply_max_size(style, :max_width, available_size)
        |> apply_min_size(style, :min_width, available_size)

      {:height, size} when is_number(size) ->
        size
        |> apply_max_size(style, :max_height, available_size)
        |> apply_min_size(style, :min_height, available_size)

      _ ->
        size
    end
  end

  defp apply_min_size(size, style, property, available_size) do
    case resolved_constraint_size(style, property, available_size) do
      constraint when is_number(constraint) -> max(size, constraint)
      _ -> size
    end
  end

  defp apply_max_size(size, style, property, available_size) do
    case resolved_constraint_size(style, property, available_size) do
      constraint when is_number(constraint) -> min(size, constraint)
      _ -> size
    end
  end

  defp resolved_constraint_size(style, property, available_size) do
    value = Map.get(style, property)

    if match?({:css_intrinsic_size, _}, value),
      do: resolve_intrinsic_size(value, property, available_size, style, nil),
      else: resolved_size_value(value, available_size, style)
  end

  defp resolve_intrinsic_size(value, property, available_size, style, default) do
    axis =
      if property in [:width, :min_width, :max_width],
        do: :_intrinsic_widths,
        else: :_intrinsic_heights

    sizes = Map.get(style, axis, %{min_content: default, max_content: default, auto: default})

    case NativeElixirPdfUtilities.Validators.CssIntrinsicSizingValidator.resolve(
           value,
           available_size,
           sizes,
           style
         ) do
      {:ok, size} -> size
      error -> throw({:render_resource_limit, error})
    end
  end

  defp apply_image_size_constraints(
         style,
         width,
         height,
         ratio,
         available_width,
         available_height,
         explicit_dimensions?
       ) do
    # Dimensions have already resolved. Removing their declarations lets the
    # common sizing owner constrain these used content sizes without applying
    # an authored border-box size a second time.
    constraints = Map.drop(style, [:width, :height])

    if explicit_dimensions? do
      {resolved_content_size(constraints, :width, available_width, width),
       resolved_content_size(constraints, :height, available_height, height)}
    else
      {width, height}
      |> scale_image_down_to_max(style, ratio, available_width, available_height)
      |> scale_image_up_to_min(style, ratio, available_width, available_height)
      |> then(fn {width, height} ->
        {resolved_content_size(constraints, :width, available_width, width),
         resolved_content_size(constraints, :height, available_height, height)}
      end)
    end
  end

  defp image_content_constraint(style, property, available_size) do
    value = resolved_constraint_size(style, property, available_size)

    if is_number(value) and :maps.get(:box_sizing, style, nil) == :border_box do
      edges =
        if property in [:min_width, :max_width],
          do: horizontal_box_size(style),
          else: vertical_box_size(style)

      max(value - edges, 0.0)
    else
      value
    end
  end

  defp scale_image_down_to_max({width, _height}, style, ratio, available_width, available_height) do
    max_width = image_content_constraint(style, :max_width, available_width)
    max_height = image_content_constraint(style, :max_height, available_height)

    transferred =
      if is_number(max_height), do: ratio_content_size(style, max_height, ratio, :width)

    scale =
      [max_image_scale(width, max_width), max_image_scale(width, transferred)]
      |> Enum.reject(&is_nil/1)
      |> Enum.min(fn -> 1.0 end)
      |> min(1.0)

    {width * scale, ratio_content_size(style, width * scale, ratio, :height)}
  end

  defp scale_image_up_to_min({width, _height}, style, ratio, available_width, available_height) do
    min_width = image_content_constraint(style, :min_width, available_width)
    min_height = image_content_constraint(style, :min_height, available_height)

    transferred =
      if is_number(min_height), do: ratio_content_size(style, min_height, ratio, :width)

    scale =
      [min_image_scale(width, min_width), min_image_scale(width, transferred)]
      |> Enum.reject(&is_nil/1)
      |> Enum.max(fn -> 1.0 end)
      |> max(1.0)

    {width * scale, ratio_content_size(style, width * scale, ratio, :height)}
  end

  defp max_image_scale(size, constraint) do
    case {size, constraint} do
      {size, constraint} when is_number(size) and size > 0 and is_number(constraint) ->
        constraint / size

      _ ->
        nil
    end
  end

  defp min_image_scale(size, constraint) do
    case {size, constraint} do
      {size, constraint} when is_number(size) and size > 0 and is_number(constraint) ->
        constraint / size

      _ ->
        nil
    end
  end

  defp horizontal_box_size(style) do
    padding = Map.get(style, :padding, edges(0.0))
    border_widths = Map.get(style, :border_widths, edges(0.0))
    padding.left + padding.right + border_widths.left + border_widths.right
  end

  defp vertical_box_size(style) do
    padding = Map.get(style, :padding, edges(0.0))
    border_widths = Map.get(style, :border_widths, edges(0.0))
    padding.top + padding.bottom + border_widths.top + border_widths.bottom
  end

  defp layout_table(style, children, x, y, width) do
    margin = Map.get(style, :margin, edges(0.0, 0.0, :maps.get(:margin_after, style, 0.0), 0.0))
    collapsed? = :maps.get(:border_collapse, style, :separate) == :collapse
    box_x = x + margin.left
    box_top = y - margin.top
    available_width = width - margin.left - margin.right

    box_width =
      case :maps.get(:width, style, nil) do
        declared when not is_nil(declared) ->
          declared_width = resolved_size(style, :width, width, available_width)

          if not collapsed? and :maps.get(:box_sizing, style, :content_box) == :content_box,
            do: declared_width + horizontal_box_size(style),
            else: declared_width

        _ ->
          available_width
      end

    with {:ok,
          %{
            rows: rows,
            columns: columns,
            collapsed_edges: shared_edges,
            has_spanning_cells: spanning_cells?
          }} <-
           NativeElixirPdfUtilities.Validators.HtmlTableValidator.form(children, style) do
      # With no columns there are no cell edges for collapsed table borders.
      # Visible rows still contribute their declared height, but neither table
      # padding nor collapsed borders contribute to this grid's geometry.
      style =
        if collapsed? and table_column_count(rows) == 0 and columns == [],
          do: style |> Map.put(:border_widths, edges(0.0)) |> Map.put(:padding, edges(0.0)),
          else: style

      borders = Map.get(style, :border_widths, edges(0.0))
      padding = Map.get(style, :padding, edges(0.0))

      {style, insets, shared_edges} =
        if collapsed?,
          do: collapsed_table_geometry(rows, columns, style, borders, shared_edges),
          else: {style, borders, shared_edges}

      content_x = box_x + insets.left + padding.left

      content_width =
        max(box_width - insets.left - insets.right - padding.left - padding.right, 0.0)

      table_metadata = break_metadata(style)

      declared_height =
        if collapsed?,
          do: resolved_size(style, :height, nil, nil),
          else: resolved_content_size(style, :height, nil, nil)

      available_height =
        if is_number(declared_height) and collapsed?,
          do: max(declared_height - insets.top - insets.bottom, 0.0),
          else: declared_height

      tracks =
        table_tracks(
          rows,
          columns,
          content_width,
          :maps.get(:border_collapse, style, :separate),
          Map.get(style, :border_spacing, {1.5, 1.5}),
          :maps.get(:table_layout, style, :auto),
          shared_edges
        )

      tracks = Map.put(tracks, :has_spanning_cells, spanning_cells?)

      tracks =
        Map.put(
          tracks,
          :baseline_policy,
          HtmlTableValidator.baseline_policy(:maps.get(:_table_atomic_context, style, false))
        )

      tracks =
        case :maps.get(:_measure_inline_baseline, style, nil) do
          reference when is_reference(reference) ->
            Map.put(tracks, :baseline_reference, reference)

          _ ->
            tracks
        end

      visibility = NativeElixirPdfUtilities.HtmlToPdf.TableVisibility.prepare(tracks, columns)

      box_width =
        max(box_width, tracks.width + insets.left + insets.right + padding.left + padding.right) -
          if(visibility, do: visibility.width, else: 0.0)

      tracks = if visibility, do: Map.put(tracks, :visibility_collapse, visibility), else: tracks

      offset =
        case :maps.get(:margin_inline_auto, style, nil) do
          %{left: true, right: true} -> max(available_width - box_width, 0.0) / 2
          %{left: true, right: false} -> max(available_width - box_width, 0.0)
          _ -> 0.0
        end

      box_x = box_x + offset
      content_x = content_x + offset
      table_id = {:table, box_x, box_top}

      with {:ok, caption_boxes, table_top} <-
             layout_table_caption(children, box_x, box_top, box_width, table_id, :top),
           rows_top = table_top - padding.top - insets.top,
           {:ok, row_boxes, content_bottom, row_fragments} <-
             layout_table_rows(
               tracks,
               content_x,
               rows_top,
               table_id,
               :maps.get(:border_collapse, style, :separate),
               available_height
             ) do
        bottom = content_bottom - padding.bottom - insets.bottom
        box_height = table_top - bottom

        table_boxes =
          table_background_boxes(
            style,
            box_x,
            bottom,
            box_width,
            box_height,
            :maps.get(:border_collapse, style, :separate),
            Map.merge(table_metadata, %{flow_id: table_id, table_id: table_id})
          )

        with {:ok, bottom_caption_boxes, next_y} <-
               layout_table_caption(children, box_x, bottom, box_width, table_id, :bottom) do
          result =
            case table_boxes.after do
              [] ->
                {:ok,
                 mark_table_flow_baselines(
                   table_boxes.before ++ caption_boxes ++ row_boxes ++ bottom_caption_boxes,
                   row_fragments,
                   style
                 ), next_y - margin.bottom}

              outer_border_boxes ->
                # Keep decorations in their row's flow group until pagination has
                # placed every row. Pagination joins the outline pieces per page.
                last_row = length(row_fragments) - 1

                fragments =
                  row_fragments
                  |> Enum.with_index()
                  |> Enum.flat_map(fn {row, index} ->
                    top = if index == 0, do: table_top, else: row.top
                    bottom = if index == last_row, do: bottom, else: row.bottom

                    outlines =
                      Enum.map(outer_border_boxes, fn outline ->
                        outline
                        |> Map.merge(row.metadata)
                        |> Map.put(:type, HtmlValidator.reserve_layout_box(:rect))
                        |> Map.put(:y, bottom)
                        |> Map.put(:height, top - bottom)
                      end)

                    {borders, content} =
                      Enum.split_with(row.boxes, fn box ->
                        :maps.get(:role, box, nil) == :table_border and
                          :maps.get(:table_id, box, nil) == table_id
                      end)

                    content ++ outlines ++ borders
                  end)

                fragments = if row_fragments == [], do: outer_border_boxes, else: fragments

                {:ok,
                 mark_table_flow_baselines(
                   table_boxes.before ++ caption_boxes ++ fragments ++ bottom_caption_boxes,
                   row_fragments,
                   style
                 ), next_y - margin.bottom}
            end

          with {:ok, boxes, final_y} <- result do
            boxes =
              case :maps.get(:_measure_table_reference, style, nil) do
                reference when is_reference(reference) ->
                  # The private extent marker is removed by the Math adapter.
                  # Keep semantic target carriers on the source owner's paint.
                  boxes = attach_html_target(style, boxes, box_x, box_top)
                  HtmlValidator.reserve_render_resource(:max_work, 1, :layout)

                  [
                    %{
                      type: :flow_marker,
                      role: :table_measurement,
                      table_measurement: reference,
                      x: box_x,
                      y: bottom,
                      width: 0.0,
                      height: 0.0,
                      table_measured_size: {box_width, box_height}
                    }
                    | boxes
                  ]

                _ ->
                  boxes
              end

            {:ok,
             mark_box_geometry(style, boxes, %{
               x: box_x,
               top: box_top,
               width: box_width,
               height: box_top - next_y
             }), final_y}
          end
        end
      end
    end
  end

  defp collapsed_table_geometry(rows, columns, style, borders, shared_edges) do
    count = max(table_column_count(rows), length(columns))
    row_count = length(rows)

    boundary = %{
      top: for(column <- 0..max(count - 1, 0), do: {:horizontal, 0, column}),
      bottom: for(column <- 0..max(count - 1, 0), do: {:horizontal, row_count, column}),
      left: for(row <- 0..max(row_count - 1, 0), do: {:vertical, row, 0}),
      right: for(row <- 0..max(row_count - 1, 0), do: {:vertical, row, count})
    }

    insets =
      Map.new(boundary, fn {side, keys} ->
        width =
          Enum.map(keys, &Map.get(shared_edges, &1, %{width: 0.0}).width)
          |> Enum.max()

        {side, width / 2}
      end)

    outline_sides =
      Map.new(boundary, fn {side, keys} ->
        candidates = Enum.map(keys, &Map.get(shared_edges, &1)) |> Enum.reject(&is_nil/1)

        {side,
         Map.get(borders, side, 0.0) > 0 and
           candidates != [] and Enum.all?(candidates, &(&1.style != :hidden))}
      end)

    shared_edges =
      Enum.reduce(boundary, shared_edges, fn {side, keys}, edges ->
        if Map.fetch!(outline_sides, side) do
          keys
          |> Enum.filter(&Map.has_key?(edges, &1))
          |> Enum.reduce(edges, fn key, acc ->
            Map.update!(acc, key, fn candidate ->
              if elem(candidate.rank, 3) == 0,
                do: Map.put(candidate, :outline, true),
                else: candidate
            end)
          end)
        else
          edges
        end
      end)

    outline_widths =
      Map.new(outline_sides, fn {side, paint?} ->
        {side, if(paint?, do: Map.fetch!(borders, side), else: 0.0)}
      end)

    outline_styles =
      Map.new(Map.get(style, :border_styles, edges(:none)), fn {side, border_style} ->
        paint_style =
          case border_style do
            :inset -> :ridge
            :outset -> :groove
            value -> value
          end

        {side, paint_style}
      end)

    style =
      style
      |> Map.put(:border_widths, outline_widths)
      |> Map.put(:border_styles, outline_styles)

    {style, insets, shared_edges}
  end

  # A table exports its row baselines, excluding caption and cell line markers.
  # The synthetic markers belong only to the current measurement identity.
  defp mark_table_flow_baselines(boxes, fragments, style) do
    case :maps.get(:_measure_inline_baseline, style, nil) do
      reference when is_reference(reference) ->
        if reference == Process.get({__MODULE__, :baseline_measurement}) and fragments != [] do
          HtmlValidator.reserve_render_resource(
            :max_work,
            3 * length(boxes) + 2 * length(fragments),
            :layout
          )

          boxes =
            boxes
            |> Enum.reject(&(Map.get(&1, :type) == :baseline_measurement))
            |> Enum.map(&Map.delete(&1, :_measured_baseline))

          marker = fn baseline ->
            %{
              type: :baseline_measurement,
              x: 0.0,
              y: baseline,
              width: 0.0,
              height: 0.0,
              _measured_baseline: baseline
            }
          end

          [marker.(hd(fragments).baseline) | boxes] ++ [marker.(List.last(fragments).baseline)]
        else
          boxes
        end

      _ ->
        boxes
    end
  end

  defp table_background_boxes(style, x, y, width, height, border_collapse, metadata) do
    case border_collapse do
      :collapse ->
        background =
          style
          |> Map.put(:border_widths, edges(0.0))
          |> background_box(x, y, width, height)
          |> tag_boxes(metadata)

        border =
          style
          |> Map.put(:background_color, nil)
          |> Map.put(:background_image, nil)
          |> Map.delete(:background_images)
          |> background_box(x, y, width, height)
          |> tag_boxes(metadata)
          |> Enum.map(
            &(&1
              |> Map.put(:role, :table_outline)
              |> Map.put(:table_paint_id, metadata.table_id))
          )

        %{before: background, after: border}

      _ ->
        boxes =
          style
          |> background_box(x, y, width, height)
          |> tag_boxes(metadata)
          |> Enum.map(&Map.put(&1, :role, :table_separate_background))

        %{before: boxes, after: []}
    end
  end

  defp layout_table_caption(children, x, y, width, table_id, side) do
    caption =
      Enum.find(children, fn child ->
        match?(%{style: %{display: :table_caption}}, child) and
          :maps.get(:caption_side, child.style, :top) == side
      end)

    case caption do
      nil ->
        {:ok, [], y}

      %{style: style} = caption ->
        flow_metadata =
          Map.merge(break_metadata(style), %{
            table_id: table_id,
            table_caption_side: side
          })

        # Caption contents establish block formatting. Reuse ordinary block box
        # sizing and flow instead of maintaining an inline-only caption path.
        caption = %{caption | style: Map.put(style, :display, :block)}

        with {:ok, boxes, next_y} <- layout_block(caption, x, y, width) do
          boxes =
            Enum.map(boxes, fn box ->
              box =
                case :maps.get(:flow_id, box, nil) do
                  {:block, ^x, ^y} -> Map.put(box, :flow_id, {:table_caption, table_id})
                  _ -> box
                end

              Map.merge(box, Map.drop(flow_metadata, [:break_before, :break_after]))
            end)

          {:ok, boxes, next_y}
        end
    end
  end

  defp table_tracks(
         rows,
         columns,
         width,
         border_collapse,
         border_spacing,
         table_layout,
         shared_edges
       ) do
    case rows == [] or (table_column_count(rows) == 0 and columns == []) do
      true ->
        # Empty visible rows keep their row sizing and flow metadata. A table
        # without columns has no inter-cell spacing or row background area.
        %{rows: rows, widths: [], spacing: {0.0, 0.0}, width: width}

      false ->
        grid_rows = rows
        column_count = max(table_column_count(grid_rows), length(columns))

        grid_rows =
          case border_collapse do
            :collapse when map_size(shared_edges) == 0 ->
              # The validator's empty edge result has no visible or hidden
              # candidates. Retain zero border geometry without paint metadata.
              HtmlValidator.reserve_render_resource(
                :max_work,
                length(grid_rows),
                :layout
              )

              Enum.map(grid_rows, fn row ->
                # Each cell issues a zero-edge map, style, cell and placement.
                HtmlValidator.reserve_render_resource(
                  :max_work,
                  4 * length(row.cells),
                  :layout
                )

                cells =
                  Enum.map(row.cells, fn placement ->
                    cell = placement.cell

                    %{
                      placement
                      | cell: %{
                          cell
                          | style: Map.put(cell.style, :_collapsed_borders, edges(0.0))
                        }
                    }
                  end)

                %{row | cells: cells}
              end)

            :collapse ->
              Enum.with_index(grid_rows, fn row, row_index ->
                cells =
                  Enum.map(row.cells, fn placement ->
                    cell = placement.cell

                    HtmlValidator.reserve_render_resource(
                      :max_work,
                      2 * (placement.colspan + placement.rowspan),
                      :layout
                    )

                    horizontal = placement.column..(placement.column + placement.colspan - 1)
                    vertical = row_index..(row_index + placement.rowspan - 1)

                    borders = %{
                      top:
                        Enum.map(
                          horizontal,
                          &Map.fetch!(shared_edges, {:horizontal, row_index, &1}).width
                        )
                        |> Enum.max(),
                      bottom:
                        Enum.map(
                          horizontal,
                          &Map.fetch!(
                            shared_edges,
                            {:horizontal, row_index + placement.rowspan, &1}
                          ).width
                        )
                        |> Enum.max(),
                      left:
                        Enum.map(
                          vertical,
                          &Map.fetch!(shared_edges, {:vertical, &1, placement.column}).width
                        )
                        |> Enum.max(),
                      right:
                        Enum.map(
                          vertical,
                          &Map.fetch!(
                            shared_edges,
                            {:vertical, &1, placement.column + placement.colspan}
                          ).width
                        )
                        |> Enum.max()
                    }

                    keys = %{
                      top: Enum.map(horizontal, &{:horizontal, row_index, &1}),
                      bottom:
                        Enum.map(horizontal, &{:horizontal, row_index + placement.rowspan, &1}),
                      left: Enum.map(vertical, &{:vertical, &1, placement.column}),
                      right:
                        Enum.map(vertical, &{:vertical, &1, placement.column + placement.colspan})
                    }

                    segments =
                      Map.new(keys, fn {side, entries} ->
                        {side,
                         Enum.map(entries, fn key ->
                           candidate = Map.fetch!(shared_edges, key)

                           Map.merge(candidate, %{
                             key: key,
                             paint:
                               candidate.owner == {row_index, placement.column, side} and
                                 not :maps.get(:outline, candidate, false)
                           })
                         end)}
                      end)

                    paint_borders =
                      Map.new(segments, fn {side, candidates} ->
                        {side, Enum.any?(candidates, & &1.paint)}
                      end)

                    %{
                      placement
                      | cell: %{
                          cell
                          | style:
                              cell.style
                              |> Map.put(:_collapsed_borders, borders)
                              |> Map.put(:_collapsed_border_winners, paint_borders)
                              |> Map.put(:_collapsed_border_segments, segments)
                        }
                    }
                  end)

                %{row | cells: cells}
              end)

            _ ->
              grid_rows
          end

        {horizontal_spacing, vertical_spacing} =
          case {border_collapse, border_spacing} do
            {:separate, {horizontal, vertical}}
            when is_number(horizontal) and is_number(vertical) ->
              {
                Float.floor(horizontal / @css_pixel_points) * @css_pixel_points,
                Float.floor(vertical / @css_pixel_points) * @css_pixel_points
              }

            _ ->
              {0.0, 0.0}
          end

        column_grid_width = max(width - horizontal_spacing * (column_count + 1), 0.0)

        column_widths =
          table_column_widths(
            grid_rows,
            columns,
            column_count,
            column_grid_width,
            table_layout,
            border_collapse,
            horizontal_spacing
          )

        %{
          rows: grid_rows,
          widths: column_widths,
          spacing: {horizontal_spacing, vertical_spacing},
          width: Enum.sum(column_widths) + horizontal_spacing * (column_count + 1)
        }
    end
  end

  defp layout_table_rows(tracks, x, y, table_id, border_collapse, available_height) do
    case tracks.rows do
      [] ->
        {:ok, [], y - (available_height || 0.0), []}

      grid_rows ->
        column_widths = tracks.widths
        {horizontal_spacing, vertical_spacing} = tracks.spacing

        with {:ok, %{heights: row_heights, offsets: baseline_offsets, baselines: row_baselines}} <-
               table_row_heights(
                 grid_rows,
                 column_widths,
                 horizontal_spacing,
                 vertical_spacing,
                 available_height,
                 border_collapse,
                 :maps.get(:baseline_reference, tracks, nil),
                 tracks.baseline_policy
               ) do
          HtmlValidator.reserve_render_resource(
            :max_work,
            3 * length(row_baselines),
            :layout
          )

          baseline_by_row =
            Map.new(Enum.with_index(row_baselines), fn {baseline, index} -> {index, baseline} end)

          {:ok, band_plans} =
            if tracks.baseline_policy == :fragmented_start and tracks.has_spanning_cells do
              HtmlTableValidator.prepare_row_band_geometry(
                grid_rows,
                row_heights,
                vertical_spacing
              )
            else
              {:ok, %{}}
            end

          {:ok, cell_backgrounds} =
            if tracks.has_spanning_cells do
              HtmlTableValidator.prepare_cell_background_geometry(
                grid_rows,
                row_heights,
                column_widths,
                tracks.spacing
              )
            else
              {:ok, nil}
            end

          row_width = Enum.sum(column_widths) + horizontal_spacing * (length(column_widths) + 1)

          {group_bounds, _} =
            grid_rows
            |> Enum.with_index()
            |> Enum.reduce({%{}, y - vertical_spacing}, fn {row, index}, {groups, top} ->
              bottom = top - Enum.at(row_heights, index)

              group =
                Map.get(groups, row.row_group, %{
                  x: x,
                  top: top,
                  width: row_width,
                  height: 0.0,
                  style: row.group_style || %{}
                })

              group = %{group | height: group.top - bottom}
              {Map.put(groups, row.row_group, group), bottom - vertical_spacing}
            end)

          group_scopes =
            Map.new(group_bounds, fn {id, bounds} ->
              {:ok, scope} =
                CssTransformValidator.prepare_scope(bounds.style, Map.delete(bounds, :style))

              {id, scope}
            end)

          {boxes, next_y, fragments, _pending} =
            grid_rows
            |> Enum.with_index()
            |> Enum.reduce({[], y - vertical_spacing, [], %{}}, fn {row, index},
                                                                   {boxes, current_y, fragments,
                                                                    pending} ->
              {:ok, row_boxes, next_y, metadata, continuations} =
                layout_table_row(
                  row,
                  table_id,
                  index,
                  x,
                  current_y,
                  column_widths,
                  row_heights,
                  border_collapse,
                  horizontal_spacing,
                  vertical_spacing,
                  baseline_offsets,
                  band_plans,
                  cell_backgrounds,
                  y - vertical_spacing,
                  :maps.get(:visibility_collapse, tracks, nil)
                )

              carried = Map.get(pending, index, []) |> tag_atomic_boxes(metadata)

              {carried_backgrounds, carried_content} =
                Enum.split_with(
                  carried,
                  &(Map.get(&1, :role) in [
                      :table_row_group_background,
                      :table_row_background,
                      :table_cell_background
                    ])
                )

              {row_backgrounds, row_content} =
                Enum.split_with(
                  row_boxes,
                  &(Map.get(&1, :role) in [
                      :table_row_group_background,
                      :table_row_background,
                      :table_cell_background
                    ])
                )

              row_boxes = carried_backgrounds ++ row_backgrounds ++ carried_content ++ row_content

              row_boxes =
                mark_box_geometry(row.row.style, row_boxes, %{
                  x: x,
                  top: current_y,
                  width: row_width,
                  height: current_y - next_y
                })

              {:ok, row_boxes} = CssTransformValidator.attach_scope(row.row.style, row_boxes)

              row_boxes =
                case Map.get(group_scopes, row.row_group) do
                  nil ->
                    row_boxes

                  scope ->
                    Enum.map(
                      row_boxes,
                      &Map.update(&1, :css_transform_scopes, [scope], fn scopes ->
                        [scope | scopes]
                      end)
                    )
                end

              pending =
                Enum.reduce(continuations, Map.delete(pending, index), fn {target, paint},
                                                                          pending ->
                  Map.update(pending, target, paint, &(&1 ++ paint))
                end)

              fragment = %{
                boxes: row_boxes,
                top: current_y,
                bottom: next_y,
                metadata: metadata,
                baseline:
                  case Map.get(baseline_by_row, index) do
                    nil -> nil
                    baseline -> current_y - baseline
                  end
              }

              {Enum.reverse(row_boxes, boxes), next_y - vertical_spacing, [fragment | fragments],
               pending}
            end)

          case :maps.get(:visibility_collapse, tracks, nil) do
            nil ->
              {:ok, Enum.reverse(boxes), next_y, Enum.reverse(fragments)}

            plan ->
              {boxes, next_y, fragments} =
                NativeElixirPdfUtilities.HtmlToPdf.TableVisibility.collapse(
                  Enum.reverse(fragments),
                  vertical_spacing,
                  plan,
                  x,
                  next_y
                )

              {:ok, boxes, next_y, fragments}
          end
        end
    end
  end

  defp layout_table_row(
         %{
           row: %{style: %{display: :table_row} = style} = row,
           section: section,
           group_style: group_style,
           row_group: row_group,
           cells: cells
         },
         table_id,
         index,
         x,
         y,
         column_widths,
         row_heights,
         border_collapse,
         horizontal_spacing,
         vertical_spacing,
         baseline_offsets,
         band_plans,
         cell_backgrounds,
         grid_top,
         visibility_plan
       ) do
    row_height = Enum.at(row_heights, index)

    row_metadata =
      table_id
      |> table_row_metadata(section, index)
      |> Map.merge(break_metadata(style))
      |> Map.put(:row_group, {table_id, row_group})
      |> Map.put(:row_group_avoid, Map.get(group_style || %{}, :break_inside) == :avoid)

    group_background_boxes =
      if cell_backgrounds == nil,
        do:
          table_part_background_boxes(
            group_style,
            cells,
            x,
            y,
            column_widths,
            row_height,
            horizontal_spacing,
            row_metadata,
            :table_row_group_background
          ),
        else: []

    row_background_boxes =
      if cell_backgrounds == nil,
        do:
          table_part_background_boxes(
            style,
            cells,
            x,
            y,
            column_widths,
            row_height,
            horizontal_spacing,
            row_metadata,
            :table_row_background
          ),
        else: []

    {boxes, continuations} =
      Enum.reduce(cells, {[], []}, fn
        %{cell: cell, column: column, colspan: colspan, rowspan: rowspan},
        {boxes, continuations} ->
          cell_x =
            x + horizontal_spacing * (column + 1) +
              (column_widths |> Enum.take(column) |> Enum.sum())

          cell_width =
            table_cell_width(
              column_widths,
              column,
              colspan,
              horizontal_spacing
            )

          cell_height =
            (row_heights |> Enum.slice(index, rowspan) |> Enum.sum()) +
              vertical_spacing * max(rowspan - 1, 0)

          cell =
            case Map.fetch(cell.style, :_collapsed_border_segments) do
              {:ok, segments} ->
                segments =
                  Map.new(segments, fn {side, candidates} ->
                    {side,
                     Enum.map(candidates, fn candidate ->
                       {offset, length} =
                         case candidate.key do
                           {:horizontal, _row, track} ->
                             {Enum.sum(Enum.slice(column_widths, column, track - column)),
                              Enum.at(column_widths, track)}

                           {:vertical, track, _column} ->
                             {Enum.sum(Enum.slice(row_heights, index, track - index)),
                              Enum.at(row_heights, track)}
                         end

                       Map.merge(candidate, %{offset: offset, length: length})
                     end)}
                  end)

                %{cell | style: Map.put(cell.style, :_collapsed_border_segments, segments)}

              :error ->
                cell
            end

          {:ok, cell_boxes} =
            layout_table_cell(
              cell,
              cell_x,
              y,
              cell_width,
              cell_height,
              row_metadata,
              border_collapse,
              Map.get(baseline_offsets, {index, column}, 0.0)
            )

          cell_boxes = SemanticStructure.placed_cell(cell_boxes, cell.style, rowspan)

          cell_boxes =
            if visibility_plan != nil and
                 Enum.all?(
                   column..(column + colspan - 1),
                   &MapSet.member?(visibility_plan.collapsed_columns, &1)
                 ) do
              Enum.map(
                cell_boxes,
                &NativeElixirPdfUtilities.HtmlToPdf.Visibility.mark(&1, %{_force_hidden: true})
              )
            else
              cell_boxes
            end

          parent_backgrounds =
            case if(Map.get(cell.style, :_empty_cell_hidden, false),
                   do: nil,
                   else: cell_backgrounds
                 ) do
              nil ->
                []

              geometry ->
                geometry
                |> Map.fetch!({index, column})
                |> Enum.flat_map(fn layer ->
                  case layer.style do
                    nil ->
                      []

                    layer_style ->
                      coverage = layer.coverage
                      position = layer.position
                      clip = %{coverage | x: x + coverage.x, y: grid_top + coverage.y}
                      layer_style = Map.put(layer_style, :border_widths, edges(0.0))

                      colors =
                        css_background_box(
                          Map.delete(
                            Map.put(layer_style, :background_image, nil),
                            :background_images
                          ),
                          clip.x,
                          clip.y,
                          clip.width,
                          clip.height
                        )

                      images =
                        css_background_box(
                          Map.put(layer_style, :background_color, nil),
                          x + position.x,
                          grid_top + position.y,
                          position.width,
                          position.height
                        )

                      (colors ++ images)
                      |> Enum.map(&Map.put(&1, :clip, clip))
                      |> tag_boxes(row_metadata)
                      |> Enum.map(&Map.put(&1, :role, layer.role))
                  end
                end)
            end

          cell_boxes = parent_backgrounds ++ cell_boxes

          case Map.get(band_plans, {index, column}) do
            nil ->
              {boxes ++ cell_boxes, continuations}

            bands ->
              cell_boxes =
                HtmlTableValidator.prepare_cell_fields(
                  cell_boxes,
                  %{x: cell_x, y: y - cell_height, width: cell_width, height: cell_height},
                  ResourceContext.current(),
                  NativeElixirPdfUtilities.Validators.HtmlFormValidator.layout_mode()
                )
                |> layout_value()

              clips =
                case HtmlTableValidator.prepare_cell_band_paint(cell_boxes, bands, y) do
                  {:ok, clips} -> clips
                  {:error, _} = failure -> throw({:render_resource_limit, failure})
                end

              fragments =
                Enum.map(clips, fn band ->
                  clip = band.clip

                  paint =
                    cell_boxes
                    |> Enum.reject(
                      &(Map.get(&1, :type) == :flow_marker and
                          Map.get(&1, :html_targets, []) == [])
                    )
                    |> Enum.chunk_by(&Map.get(&1, :role))
                    |> Enum.with_index()
                    |> Enum.map(fn {chunk, part} ->
                      Map.take(hd(chunk), [:role, :table_cell, :table_paint_id])
                      |> Map.merge(%{
                        type: :drawing_group,
                        x: clip.x,
                        y: clip.y,
                        width: clip.width,
                        height: clip.height,
                        baseline: 0.0,
                        transform: {1, 0, 0, 1, clip.x, clip.y},
                        clip: %{x: 0.0, y: 0.0, width: clip.width, height: clip.height},
                        boxes:
                          NativeElixirPdfUtilities.HtmlToPdf.DrawingGeometry.translate_boxes(
                            chunk,
                            -clip.x,
                            -clip.y
                          ),
                        table_span_fragment:
                          Map.merge(band.cell_geometry, %{
                            source: {table_id, index, column},
                            part: part
                          })
                      })
                      |> Map.merge(row_metadata)
                    end)

                  {band.row, paint}
                end)

              {current, later} = Enum.split_with(fragments, fn {row, _paint} -> row == index end)

              if clips == [],
                do: {boxes ++ cell_boxes, continuations},
                else: {boxes ++ Enum.flat_map(current, &elem(&1, 1)), later ++ continuations}
          end
      end)

    {background_boxes, content_boxes} =
      Enum.split_with(
        boxes,
        &(Map.get(&1, :role) in [
            :table_row_group_background,
            :table_row_background,
            :table_cell_background
          ] and
            Map.get(&1, :paint_ordered, false) == false)
      )

    {border_boxes, content_boxes} =
      Enum.split_with(
        content_boxes,
        &(Map.get(&1, :role) == :table_border and Map.get(&1, :paint_ordered, false) == false)
      )

    paint_boxes =
      Enum.map(background_boxes ++ border_boxes, &Map.put(&1, :paint_ordered, true))

    boxes =
      attach_html_target(
        style,
        group_background_boxes ++ row_background_boxes ++ paint_boxes ++ content_boxes,
        x,
        y
      )

    boxes = attach_html_target(group_style || %{}, boxes, x, y)

    if :maps.get(:position, style, :static) == :relative or
         :maps.get(:positioned_children, row, []) != [] do
      row_x = x + horizontal_spacing
      row_width = Enum.sum(column_widths) + horizontal_spacing * max(length(column_widths) - 1, 0)
      bounds = %{x: row_x, top: y, width: row_width, height: row_height}
      row = %{row | style: Map.put(style, :border_widths, edges(0.0))}

      with {:ok, boxes, _} <-
             position_container_contents(row, boxes, y - row_height, row_x, y, row_width, bounds) do
        {:ok, boxes, y - row_height, row_metadata, continuations}
      end
    else
      {:ok, boxes, y - row_height, row_metadata, continuations}
    end
  end

  # Row and group layers paint through transparent cells, leaving separated gaps
  # to the table layer. A spanning cell covers its internal column spacing.
  defp table_part_background_boxes(style, cells, x, y, widths, height, spacing, metadata, role) do
    if style == nil or
         (:maps.get(:background_color, style, nil) == nil and
            :maps.get(:background_image, style, nil) == nil and
            not Map.has_key?(style, :background_images)) do
      []
    else
      row_width = Enum.sum(widths) + spacing * (length(widths) + 1)

      regions =
        cond do
          widths == [] ->
            []

          spacing == 0 and
              not Enum.any?(cells, &Map.get(&1.cell.style, :_empty_cell_hidden, false)) ->
            [{0.0, row_width}]

          true ->
            covered =
              Enum.reduce(cells, MapSet.new(), fn cell, covered ->
                Enum.reduce(
                  cell.column..(cell.column + cell.colspan - 1),
                  covered,
                  &MapSet.put(&2, &1)
                )
              end)

            cells =
              cells
              |> Enum.reject(&Map.get(&1.cell.style, :_empty_cell_hidden, false))
              |> Enum.map(&{&1.column, &1.colspan})

            empty_tracks =
              for index <- 0..(length(widths) - 1),
                  not MapSet.member?(covered, index),
                  do: {index, 1}

            Enum.map(cells ++ empty_tracks, fn {column, span} ->
              left = Enum.sum(Enum.take(widths, column)) + spacing * (column + 1)
              width = Enum.sum(Enum.slice(widths, column, span)) + spacing * (span - 1)
              {left, width}
            end)
        end

      regions
      |> Enum.reject(fn {_left, width} -> width <= 0 end)
      |> Enum.flat_map(fn {left, width} ->
        style
        |> Map.put(:border_widths, edges(0.0))
        |> background_box(x, y - height, row_width, height)
        |> Enum.map(
          &Map.put(&1, :clip, %{x: x + left, y: y - height, width: width, height: height})
        )
        |> tag_boxes(metadata)
        |> Enum.map(&Map.put(&1, :role, role))
      end)
    end
  end

  defp layout_table_cell(
         %{style: %{display: :table_cell} = style, children: children} = cell,
         x,
         y,
         width,
         height,
         row_metadata,
         border_collapse,
         baseline_offset
       ) do
    padding = Map.get(style, :padding, edges(0.0))

    border_widths =
      case border_collapse do
        :collapse ->
          Map.get(style, :_collapsed_borders, Map.get(style, :border_widths, edges(0.0)))
          |> Map.new(fn {edge, value} -> {edge, value / 2} end)

        _ ->
          Map.get(style, :border_widths, edges(0.0))
      end

    content_x = x + border_widths.left + padding.left

    content_width =
      width - border_widths.left - padding.left - padding.right - border_widths.right

    content_top = y - border_widths.top - padding.top

    content_area_height =
      max(
        height - border_widths.top - padding.top - padding.bottom - border_widths.bottom,
        0.0
      )

    with {:ok, content_boxes, content_bottom} <-
           layout_table_cell_content(
             children,
             style,
             content_x,
             content_top,
             content_width,
             content_area_height
           ) do
      content_height = content_top - content_bottom

      vertical_offset =
        if :maps.get(:vertical_align, style, :middle) == :baseline,
          do: baseline_offset,
          else: table_cell_vertical_offset(style, content_area_height, content_height)

      content_boxes =
        Enum.map(content_boxes, fn box ->
          Map.update!(box, :y, &(&1 - vertical_offset))
        end)

      content_boxes =
        clip_overflow_contents(content_boxes, style, %{
          x: x + border_widths.left,
          y: y - height + border_widths.bottom,
          width: max(width - border_widths.left - border_widths.right, 0.0),
          height: max(height - border_widths.top - border_widths.bottom, 0.0)
        })

      surface_style =
        if Map.get(style, :_empty_cell_hidden, false),
          do:
            style
            |> Map.put(:background_color, nil)
            |> Map.put(:background_image, nil)
            |> Map.delete(:background_images)
            |> Map.put(:border_widths, edges(0.0)),
          else: style

      cell_box =
        table_cell_background_box(surface_style, x, y - height, width, height, border_collapse)
        |> tag_boxes(row_metadata)
        |> Enum.map(fn box ->
          box
          |> Map.put(:role, :table_cell_background)
        end)

      border_box =
        table_cell_border_box(
          style,
          x,
          y - height,
          width,
          height,
          border_collapse
        )
        |> tag_boxes(row_metadata)
        |> Enum.map(fn box ->
          box
          |> Map.put(:role, :table_border)
          |> Map.put(:table_paint_id, row_metadata.table_id)
        end)

      boxes = cell_box ++ border_box ++ tag_atomic_boxes(content_boxes, row_metadata)

      boxes =
        case Map.fetch(style, :_table_cell) do
          {:ok, semantics} -> Enum.map(boxes, &Map.put_new(&1, :table_cell, semantics))
          :error -> boxes
        end

      boxes = attach_html_target(style, boxes, x, y)

      positioned_style =
        style |> Map.put(:margin, edges(0.0)) |> Map.put(:border_widths, border_widths)

      with {:ok, boxes, _} <-
             position_container_contents(
               %{cell | style: positioned_style},
               boxes,
               y - height,
               x,
               y,
               width,
               %{x: x, top: y, width: width, height: height}
             ) do
        boxes =
          mark_box_geometry(style, boxes, %{
            x: x,
            top: y,
            width: width,
            height: height
          })

        CssTransformValidator.attach_scope(style, boxes)
      end
    end
  end

  defp table_cell_background_box(style, x, y, width, height, border_collapse) do
    case border_collapse do
      :collapse ->
        style
        |> Map.put(:border_widths, edges(0.0))
        |> background_box(x, y, width, height)
        |> Enum.map(fn box ->
          box
          |> Map.put(:stroke_width, 0.0)
          |> Map.put(:border_widths, edges(0.0))
        end)

      _ ->
        background_box(style, x, y, width, height)
    end
  end

  defp table_cell_border_box(
         style,
         x,
         y,
         width,
         height,
         border_collapse
       ) do
    case {border_collapse, :maps.get(:_collapsed_border_segments, style, nil)} do
      {:collapse, nil} ->
        []

      {:collapse, segments} ->
        uniform? =
          Enum.all?(segments, fn {_side, candidates} ->
            length(Enum.uniq(Enum.map(candidates, &{&1.width, &1.style, &1.color, &1.paint}))) ==
              1
          end)

        # A spanning side can have different winners on each underlying track.
        # Retain the ordinary rect for uniform sides; clip individual strokes
        # only when conflict resolution requires a partial side.
        entries =
          if uniform?,
            do: [%{side: nil, candidate: nil}],
            else:
              Enum.flat_map(segments, fn {side, candidates} ->
                for candidate <- candidates,
                    candidate.paint and candidate.width > 0,
                    do: %{side: side, candidate: candidate}
              end)

        Enum.flat_map(entries, fn entry ->
          widths =
            Map.new(segments, fn {side, candidates} ->
              candidate = if entry.side == nil, do: hd(candidates), else: entry.candidate

              {side,
               if((entry.side == nil or side == entry.side) and candidate.paint,
                 do: candidate.width,
                 else: 0.0
               )}
            end)

          styles =
            Map.new(segments, fn {side, candidates} ->
              candidate = if entry.side == nil, do: hd(candidates), else: entry.candidate
              # CSS2 maps these relief styles in the collapsed border model.
              paint_style =
                case candidate.style do
                  :inset -> :ridge
                  :outset -> :groove
                  value -> value
                end

              {side, paint_style}
            end)

          colors =
            Map.new(segments, fn {side, candidates} ->
              candidate = if entry.side == nil, do: hd(candidates), else: entry.candidate
              {side, candidate.color}
            end)

          if visible_border?(widths, styles, colors) do
            box = %{
              type: HtmlValidator.reserve_layout_box(:rect),
              x: x,
              y: y,
              width: width,
              height: height,
              fill_color: nil,
              stroke_color: colors.top,
              stroke_width: Enum.max(Map.values(widths)),
              border_widths: widths,
              border_colors: colors,
              border_styles: styles,
              fragment_bottom_border_width:
                if(
                  entry.side == nil and
                    Enum.all?(
                      segments.bottom,
                      &(not Map.get(&1, :outline, false) and &1.style != :hidden)
                    ),
                  do: Map.get(style, :border_widths, edges(0.0)).bottom,
                  else: 0.0
                ),
              border_radius: 0.0
            }

            clip =
              case entry.side do
                side when side in [:top, :bottom] ->
                  %{
                    x: x + entry.candidate.offset,
                    y: y - box.stroke_width,
                    width: entry.candidate.length,
                    height: height + 2 * box.stroke_width
                  }

                side when side in [:left, :right] ->
                  %{
                    x: x - box.stroke_width,
                    y: y + height - entry.candidate.offset - entry.candidate.length,
                    width: width + 2 * box.stroke_width,
                    height: entry.candidate.length
                  }

                nil ->
                  nil
              end

            [if(clip == nil, do: box, else: Map.put(box, :clip, clip))]
          else
            []
          end
        end)

      _ ->
        []
    end
  end

  defp table_cell_vertical_offset(style, content_area_height, content_height) do
    extra_space = max(content_area_height - content_height, 0.0)

    case :maps.get(:vertical_align, style, :middle) do
      :bottom -> extra_space
      :middle -> extra_space / 2
      _ -> 0.0
    end
  end

  defp table_column_count(rows) do
    rows
    |> Enum.flat_map(& &1.cells)
    |> Enum.map(&(&1.column + &1.colspan))
    |> Enum.max(fn -> 0 end)
  end

  defp table_column_widths(
         rows,
         columns,
         column_count,
         table_width,
         table_layout,
         border_collapse,
         horizontal_spacing,
         size_kind \\ :used
       ) do
    {rows, columns} =
      if size_kind == :used do
        {rows, columns}
      else
        {Enum.map(rows, fn row ->
           %{
             row
             | cells:
                 Enum.map(row.cells, fn placement ->
                   cell = placement.cell

                   style =
                     if match?({:percent, _}, :maps.get(:width, cell.style, nil)),
                       do: Map.delete(cell.style, :width),
                       else: cell.style

                   %{placement | cell: %{cell | style: style}}
                 end)
           }
         end),
         Enum.map(columns, fn column ->
           if match?({:percent, _}, column.width), do: %{column | width: nil}, else: column
         end)}
      end

    HtmlValidator.reserve_render_resource(:max_work, column_count, :layout)

    column_preferred =
      columns
      |> Enum.take(column_count)
      |> Enum.with_index()
      |> Map.new(fn {column, index} ->
        {index, table_column_preferred_width(:maps.get(:width, column, nil), table_width)}
      end)

    width_rows = if table_layout == :fixed, do: Enum.take(rows, 1), else: rows

    percentage_total =
      Enum.reduce(width_rows, 0.0, fn %{cells: cells}, total ->
        Enum.reduce(cells, total, fn
          %{cell: %{style: %{width: {:percent, ratio}}}}, acc ->
            acc + ratio

          _placement, acc ->
            acc
        end)
      end)

    percentage_widths_fill_table? = percentage_total >= 0.9999

    explicitly_sized_columns =
      columns
      |> Enum.with_index()
      |> Enum.reduce(MapSet.new(), fn
        {%{width: {:percent, ratio}}, index}, indexes when is_number(ratio) ->
          MapSet.put(indexes, index)

        {%{width: width}, index}, indexes when is_number(width) ->
          MapSet.put(indexes, index)

        {_column, _index}, indexes ->
          indexes
      end)
      |> then(fn indexes ->
        Enum.reduce(width_rows, indexes, fn %{cells: cells}, indexes ->
          Enum.reduce(cells, indexes, fn
            %{cell: %{style: %{width: {:percent, ratio}}}, column: index, colspan: 1}, acc
            when is_number(ratio) ->
              MapSet.put(acc, index)

            %{cell: %{style: %{width: width}}, column: index, colspan: 1}, acc
            when is_number(width) ->
              MapSet.put(acc, index)

            _placement, acc ->
              acc
          end)
        end)
      end)

    preferred =
      Enum.reduce(width_rows, column_preferred, fn %{cells: cells}, widths ->
        Enum.reduce(cells, widths, fn
          %{cell: cell, column: index, colspan: colspan}, acc ->
            preferred_width =
              case {table_layout, colspan, :maps.get(:width, cell.style, nil)} do
                {:auto, colspan, width} when colspan > 1 and width in [nil, :auto] ->
                  nil

                {:auto, 1, width} when width in [nil, :auto] ->
                  case MapSet.member?(explicitly_sized_columns, index) do
                    true ->
                      nil

                    false ->
                      table_cell_preferred_width(
                        cell,
                        table_width,
                        percentage_widths_fill_table?,
                        table_layout,
                        border_collapse
                      )
                  end

                _ ->
                  table_cell_preferred_width(
                    cell,
                    table_width,
                    percentage_widths_fill_table?,
                    table_layout,
                    border_collapse
                  )
              end

            case preferred_width do
              nil ->
                acc

              preferred_width ->
                share = preferred_width / colspan

                HtmlValidator.reserve_render_resource(:max_work, colspan, :layout)

                Enum.reduce(index..(index + colspan - 1), acc, fn column, column_acc ->
                  width =
                    case Map.get(column_acc, column) do
                      nil -> share
                      width when table_layout == :fixed -> width
                      width -> max(width, share)
                    end

                  Map.put(column_acc, column, width)
                end)
            end
        end)
      end)

    minimum =
      case table_layout do
        :fixed -> %{}
        _ -> table_minimum_column_widths(rows)
      end

    {minimum, preferred} =
      if table_layout == :auto do
        rows
        |> Enum.flat_map(& &1.cells)
        |> Enum.filter(&(&1.colspan > 1))
        |> Enum.sort_by(&{&1.colspan, &1.column})
        |> Enum.reduce({minimum, preferred}, fn %{cell: cell, column: index, colspan: span},
                                                {minimum, preferred} ->
          HtmlValidator.reserve_render_resource(:max_work, span, :layout)
          span_minimum = Enum.map(index..(index + span - 1), &Map.get(minimum, &1, 0.0))

          span_preferred =
            Enum.zip_with(index..(index + span - 1), span_minimum, fn column, minimum ->
              max(Map.get(preferred, column) || 0.0, minimum)
            end)

          inner_spacing = horizontal_spacing * (span - 1)
          cell_minimum = max(table_cell_minimum_width(cell) - inner_spacing, 0.0)

          cell_preferred =
            max(
              table_cell_preferred_width(
                cell,
                table_width,
                percentage_widths_fill_table?,
                table_layout,
                border_collapse
              ) - inner_spacing,
              cell_minimum
            )

          # A span that already fits must not rewrite percentage preferences
          # with min-content floors before the final table allocation.
          if cell_minimum > Enum.sum(span_minimum) or
               cell_preferred > Enum.sum(span_preferred) do
            distributed_minimum =
              table_span_column_widths(span_preferred, span_minimum, cell_minimum)

            distributed_preferred =
              span_preferred
              |> Enum.zip_with(distributed_minimum, &max/2)
              |> table_span_column_widths(distributed_minimum, cell_preferred)
              |> Enum.zip_with(span_preferred, &max/2)

            minimum =
              Enum.reduce(Enum.with_index(distributed_minimum, index), minimum, fn {width, column},
                                                                                   widths ->
                Map.put(widths, column, width)
              end)

            preferred =
              Enum.reduce(Enum.with_index(distributed_preferred, index), preferred, fn {width,
                                                                                        column},
                                                                                       widths ->
                Map.put(widths, column, width)
              end)

            {minimum, preferred}
          else
            {minimum, preferred}
          end
        end)
      else
        {minimum, preferred}
      end

    minimum = Enum.map(0..(column_count - 1), &Map.get(minimum, &1, 0.0))
    preferred = Enum.map(0..(column_count - 1), &Map.get(preferred, &1))

    # An automatic table cannot squeeze its columns below min-content.
    # CSS width is a lower bound when indivisible cell contents require more.
    table_width = max(table_width, Enum.sum(minimum))

    if size_kind != :used do
      if size_kind == :min_content,
        do: minimum,
        else:
          Enum.zip_with(preferred, minimum, fn value, minimum -> max(value || 0.0, minimum) end)
    else
      fixed_total = preferred |> Enum.reject(&is_nil/1) |> Enum.sum()
      flexible_count = Enum.count(preferred, &is_nil/1)

      widths =
        cond do
          table_layout == :fixed and fixed_total > table_width and fixed_total > 0 ->
            Enum.map(preferred, fn
              nil -> 0.0
              width -> width / fixed_total * table_width
            end)

          table_layout == :fixed and flexible_count > 0 ->
            flexible_width = max((table_width - fixed_total) / flexible_count, 0.0)
            Enum.map(preferred, fn width -> width || flexible_width end)

          table_layout == :fixed and column_count > 0 ->
            extra_width = max((table_width - fixed_total) / column_count, 0.0)
            Enum.map(preferred, &(&1 + extra_width))

          fixed_total > table_width and fixed_total > 0 and percentage_total <= 0 ->
            Enum.map(preferred, &(&1 || 0.0))

          fixed_total > table_width and fixed_total > 0 ->
            preferred
            |> Enum.map(&(&1 || 0.0))
            |> shrink_largest_columns(
              List.duplicate(0.0, column_count),
              fixed_total - table_width
            )

          flexible_count > 0 ->
            fixed_widths =
              preferred
              |> Enum.zip(minimum)
              |> Enum.map(fn
                {nil, _minimum} -> nil
                {width, minimum} -> max(width, minimum)
              end)

            fixed_total = fixed_widths |> Enum.reject(&is_nil/1) |> Enum.sum()
            flexible_width = max((table_width - fixed_total) / flexible_count, 0.0)

            fixed_widths
            |> Enum.zip(minimum)
            |> Enum.map(fn
              {nil, minimum} -> max(flexible_width, minimum)
              {width, _minimum} -> width
            end)

          fixed_total == 0 ->
            List.duplicate(table_width / column_count, column_count)

          true ->
            explicit_count = MapSet.size(explicitly_sized_columns)
            automatic_count = column_count - explicit_count

            if automatic_count > 0 and explicit_count > 0 do
              automatic_total =
                preferred
                |> Enum.with_index()
                |> Enum.reduce(0.0, fn {width, index}, total ->
                  if MapSet.member?(explicitly_sized_columns, index),
                    do: total,
                    else: total + (width || 0.0)
                end)

              extra = table_width - fixed_total

              Enum.with_index(preferred, fn width, index ->
                width = width || 0.0

                if MapSet.member?(explicitly_sized_columns, index) do
                  width
                else
                  share =
                    if automatic_total > 0, do: width / automatic_total, else: 1 / automatic_count

                  width + extra * share
                end
              end)
            else
              Enum.map(preferred, &((&1 || 0.0) / fixed_total * table_width))
            end
        end

      if table_layout == :fixed do
        widths
      else
        widths
        |> Enum.zip_with(minimum, &max/2)
        |> shrink_columns_to_width(minimum, table_width)
      end
    end
  end

  # Spanning cells constrain the same tracks as their nonspanning peers. Grow
  # beyond max-content proportionally; interpolate toward min-content otherwise.
  defp table_span_column_widths(preferred, minimum, target) do
    total = Enum.sum(preferred)
    target = max(target, Enum.sum(minimum))

    if target <= total do
      shrink_columns_to_width(preferred, minimum, target)
    else
      extra = target - total
      count = length(preferred)

      Enum.map(preferred, fn width ->
        width + extra * if(total > 0, do: width / total, else: 1 / count)
      end)
    end
  end

  defp table_column_preferred_width(width, table_width) do
    case width do
      {:percent, ratio} when is_number(ratio) -> table_width * ratio
      width when is_number(width) and width > 0 -> min(width, table_width)
      _ -> nil
    end
  end

  defp table_minimum_column_widths(rows) do
    Enum.reduce(rows, %{}, fn %{cells: cells}, widths ->
      Enum.reduce(cells, widths, fn
        %{cell: cell, column: index, colspan: colspan}, acc ->
          case {colspan, table_cell_minimum_width(cell)} do
            {1, min_width} when min_width > 0 ->
              Map.put(acc, index, max(Map.get(acc, index, 0.0), min_width))

            _ ->
              acc
          end
      end)
    end)
  end

  defp table_cell_minimum_width(%{style: style, children: children}) do
    padding = Map.get(style, :padding, edges(0.0))

    border_widths =
      case :maps.get(:_collapsed_borders, style, nil) do
        nil -> Map.get(style, :border_widths, edges(0.0))
        borders -> Map.new(borders, fn {edge, value} -> {edge, value / 2} end)
      end

    content_width = intrinsic_content_width(children, style, :min)

    content_width + padding.left + padding.right + border_widths.left +
      border_widths.right
  end

  # Min-content measures complete unbroken words, including styled fragments.
  defp inline_minimum_content_width(runs) do
    case runs do
      [%{text: text, style: style} = run] when not is_map_key(run, :type) ->
        # Forced source line breaks remain independent even when soft wrapping
        # is disabled. Their widths cannot be added into one unbroken word.
        text
        |> String.split("\n", trim: false)
        |> Enum.flat_map(fn line ->
          tokens = inline_wrap_tokens(line, style, true)
          last = length(tokens) - 1

          tokens
          |> Enum.with_index()
          |> Enum.map(fn {token, index} -> intrinsic_text_width(token, style, index < last) end)
        end)
        |> Enum.max(fn -> 0.0 end)

      _ ->
        tokens =
          Enum.flat_map(runs, fn run ->
            case run do
              %{type: :inline_positioning_marker} ->
                []

              %{type: :soft_break} ->
                [:break]

              %{type: type} when type in [:inline_block, :inline_image] ->
                [run]

              _ ->
                key = System.unique_integer([:positive])

                style =
                  case run.style do
                    %{overflow_wrap: :anywhere} -> Map.put(run.style, :line_break, :anywhere)
                    %{word_break: :break_word} -> Map.put(run.style, :line_break, :anywhere)
                    _ -> run.style
                  end

                run.text
                |> String.split("\n", trim: false)
                |> Enum.intersperse(:break)
                |> Enum.flat_map(fn
                  :break ->
                    [:break]

                  text ->
                    text
                    |> inline_wrap_tokens(style, true)
                    |> Enum.map(&%{text: &1, style: style, merge_key: key})
                end)
            end
          end)

        {maximum, width, _chunks, _previous} =
          Enum.reduce(tokens, {0.0, 0.0, [], nil}, fn
            :break, {maximum, width, _chunks, _previous} ->
              {max(maximum, width), 0.0, [], nil}

            %{type: type} = run, {maximum, width, chunks, _previous}
            when type in [:inline_block, :inline_image] ->
              atomic_width = inline_run_width(run, nil)

              if run.style.white_space in [:nowrap, :pre] do
                {maximum, width + atomic_width, [run | chunks], run}
              else
                {max(maximum, intrinsic_break_width(chunks)), atomic_width, [run], run}
              end

            run, {maximum, width, chunks, previous} ->
              line = Enum.reverse(chunks)

              token_width = intrinsic_text_width(run.text, run.style, false)

              if previous != nil and inline_break_boundary?(previous, run, line) do
                {max(maximum, intrinsic_break_width(chunks)), token_width, [run], run}
              else
                {maximum, width + token_width, [run | chunks], run}
              end
          end)

        max(maximum, width)
    end
  end

  # A min-content boundary includes the selected hyphen, while preserved source
  # spaces determine which opportunity is taken before their advances are trimmed.
  defp intrinsic_text_width(text, style, break_after?) do
    plan = inline_display_plan(text, style, break_after?)

    text =
      if :maps.get(:white_space, style, nil) in [:nowrap, :pre, :break_spaces],
        do: plan.text,
        else: HtmlValidator.trim_ascii_whitespace(plan.text)

    if String.contains?(text, "\t") do
      [line] = append_wrapped_inline_text([[]], %{text: text, style: style}, nil)
      inline_line_width(line, nil)
    else
      prepared_text_width(text, style)
    end
  end

  defp intrinsic_break_width(chunks) do
    last = length(chunks) - 1

    chunks
    |> Enum.reverse()
    |> Enum.with_index()
    |> Enum.reduce(0.0, fn {run, index}, width ->
      # Atomic boxes retain their actual outer advance at the following break;
      # their empty source text is not a substitute for their intrinsic size.
      advance =
        if :maps.get(:type, run, nil) in [:inline_block, :inline_image],
          do: inline_run_width(run, nil),
          else: intrinsic_text_width(run.text, run.style, index == last)

      width + advance
    end)
  end

  defp shrink_columns_to_width(widths, minimum, table_width) do
    total_width = Enum.sum(widths)

    case total_width > table_width and total_width > 0 do
      true ->
        shrinkable =
          widths
          |> Enum.zip(minimum)
          |> Enum.map(fn {width, min_width} -> max(width - min_width, 0.0) end)

        shrinkable_total = Enum.sum(shrinkable)
        overflow = total_width - table_width

        # The caller floors widths at minimum and reserves their sum, so
        # every overflowing column has enough capacity in this interpolation.
        ratio = min(overflow / shrinkable_total, 1.0)

        Enum.zip_with(widths, shrinkable, fn width, capacity ->
          width - ratio * capacity
        end)

      false ->
        widths
    end
  end

  defp shrink_largest_columns(widths, minimum, overflow) do
    shrink_order =
      widths
      |> Enum.zip(minimum)
      |> Enum.with_index()
      |> Enum.map(fn {{width, min_width}, index} ->
        {index, max(width - min_width, 0.0)}
      end)
      |> Enum.sort_by(fn {_index, shrinkable_width} -> shrinkable_width end, :desc)

    {reductions, _remaining_overflow} =
      Enum.reduce(shrink_order, {%{}, overflow}, fn {index, shrinkable_width},
                                                    {acc, remaining_overflow} ->
        reduction = min(shrinkable_width, remaining_overflow)
        {Map.put(acc, index, reduction), remaining_overflow - reduction}
      end)

    Enum.with_index(widths, fn width, index -> width - Map.fetch!(reductions, index) end)
  end

  defp table_cell_preferred_width(
         cell,
         table_width,
         percentage_widths_fill_table?,
         table_layout,
         border_collapse
       ) do
    case cell do
      %{style: %{width: {:percent, ratio}} = style} when is_number(ratio) ->
        table_width * ratio +
          if(table_layout == :auto or percentage_widths_fill_table?,
            do: 0.0,
            else: table_cell_horizontal_box_size(style, border_collapse)
          )

      %{style: %{width: width} = style} when is_number(width) and width > 0 ->
        width = width + horizontal_box_size(style)
        if table_layout == :fixed, do: min(width, table_width), else: width

      %{style: %{display: :table_cell} = style, children: children}
      when table_layout == :auto and is_list(children) ->
        case inline_runs(children, style) do
          {:ok, runs} ->
            runs
            |> Enum.reduce(0.0, fn run, width -> width + inline_run_width(run, nil) end)
            |> Kernel.+(table_cell_horizontal_box_size(style, border_collapse))

          {:error, _reason} ->
            visible_children =
              Enum.reject(children, fn
                %{type: :text, text: text} -> String.trim(text) == ""
                _ -> false
              end)

            case visible_children do
              [%{style: %{display: display} = flex_style, children: flex_children}]
              when display in [:flex, :inline_flex] and is_list(flex_children) ->
                child_widths =
                  Enum.map(flex_children, fn child ->
                    intrinsic_width = flex_child_intrinsic_width(child)
                    child_style = Map.fetch!(child, :style)
                    box_size = horizontal_box_size(child_style)

                    flex_basis(
                      child_style,
                      :width,
                      nil,
                      max(intrinsic_width - box_size, 0.0)
                    ) + box_size
                  end)

                flex_width =
                  case flex_main_axis(flex_style) do
                    :row ->
                      Enum.sum(child_widths) +
                        flex_main_gap(flex_style) * max(length(flex_children) - 1, 0)

                    :column ->
                      Enum.max(child_widths, fn -> 0.0 end)
                  end

                min(
                  resolved_content_size(flex_style, :width, nil, flex_width) +
                    horizontal_box_size(flex_style) +
                    table_cell_horizontal_box_size(style, border_collapse),
                  table_width
                )

              _ ->
                intrinsic_content_width(children, style, :max) +
                  table_cell_horizontal_box_size(style, border_collapse)
            end
        end

      _ ->
        nil
    end
  end

  defp table_cell_horizontal_box_size(style, border_collapse) do
    padding = Map.get(style, :padding, edges(0.0))
    border_widths = Map.get(style, :border_widths, edges(0.0))

    horizontal_border_size =
      case border_collapse do
        :collapse -> max(border_widths.left, border_widths.right)
        _ -> border_widths.left + border_widths.right
      end

    padding.left + padding.right + horizontal_border_size
  end

  defp table_cell_width(
         column_widths,
         index,
         colspan,
         horizontal_spacing
       ) do
    (column_widths |> Enum.slice(index, colspan) |> Enum.sum()) +
      horizontal_spacing * max(colspan - 1, 0)
  end

  defp table_row_heights(
         rows,
         column_widths,
         horizontal_spacing,
         vertical_spacing,
         available_height,
         border_collapse,
         baseline_reference,
         baseline_policy
       ) do
    baseline? =
      Enum.any?(rows, fn row ->
        Enum.any?(row.cells, &(Map.get(&1.cell.style, :vertical_align, :middle) == :baseline))
      end)

    measure_rows =
      is_reference(baseline_reference) and
        baseline_reference == Process.get({__MODULE__, :baseline_measurement})

    if baseline? or measure_rows do
      result =
        Enum.reduce_while(Enum.with_index(rows), {:ok, %{}}, fn {row, index}, {:ok, metrics} ->
          measured =
            Enum.reduce_while(row.cells, {:ok, metrics}, fn placement, {:ok, metrics} ->
              width =
                table_cell_width(
                  column_widths,
                  placement.column,
                  placement.colspan,
                  horizontal_spacing
                )

              case table_cell_height(placement.cell, width, border_collapse, true) do
                {:ok, metric} ->
                  {:cont, {:ok, Map.put(metrics, {index, placement.column}, metric)}}

                error ->
                  {:halt, error}
              end
            end)

          case measured do
            {:ok, metrics} -> {:cont, {:ok, metrics}}
            error -> {:halt, error}
          end
        end)

      with {:ok, metrics} <- result,
           {:ok, geometry} <-
             NativeElixirPdfUtilities.Validators.HtmlTableValidator.prepare_baseline_geometry(
               rows,
               metrics,
               vertical_spacing,
               baseline_policy
             ) do
        heights =
          stretch_table_row_group_heights(
            rows,
            geometry.heights,
            available_height,
            vertical_spacing
          )

        heights = stretch_table_row_heights(rows, heights, available_height, vertical_spacing)

        baselines =
          Enum.zip([
            geometry.baselines,
            geometry.heights,
            heights,
            geometry.baseline_tracks_height
          ])
          |> Enum.map(fn {baseline, before, after_height, tracks_height} ->
            if tracks_height, do: baseline + after_height - before, else: baseline
          end)

        # Percentage descendants resolve only after row/group/table height
        # allocation. Re-measure affected baselines without feeding percentage
        # heights back into the intrinsic sizing pass.
        allocated =
          Enum.reduce(Enum.with_index(rows), metrics, fn {row, index}, current ->
            Enum.reduce(row.cells, current, fn placement, current ->
              cell = placement.cell

              if :maps.get(:vertical_align, cell.style, :middle) == :baseline and
                   HtmlTableValidator.allocation_dependent_baseline?(cell) do
                width =
                  table_cell_width(
                    column_widths,
                    placement.column,
                    placement.colspan,
                    horizontal_spacing
                  )

                height =
                  Enum.sum(Enum.slice(heights, index, placement.rowspan)) +
                    vertical_spacing * (placement.rowspan - 1)

                metric =
                  table_cell_height(cell, width, border_collapse, true, height)
                  |> layout_value()

                key = {index, placement.column}

                updated =
                  Map.merge(Map.fetch!(current, key), Map.take(metric, [:baseline, :has_flow]))

                Map.put(current, key, updated)
              else
                current
              end
            end)
          end)

        if allocated == metrics do
          {:ok, %{geometry | heights: heights, baselines: baselines}}
        else
          with {:ok, updated} <-
                 HtmlTableValidator.prepare_baseline_geometry(
                   rows,
                   allocated,
                   vertical_spacing,
                   baseline_policy
                 ) do
            {:ok, %{updated | heights: heights}}
          end
        end
      end
    else
      with {:ok, heights} <-
             table_row_heights_without_baselines(
               rows,
               column_widths,
               horizontal_spacing,
               vertical_spacing,
               available_height,
               border_collapse
             ),
           do: {:ok, %{heights: heights, offsets: %{}, baselines: []}}
    end
  end

  defp table_row_heights_without_baselines(
         rows,
         column_widths,
         horizontal_spacing,
         vertical_spacing,
         available_height,
         border_collapse
       ) do
    initial_heights =
      Enum.reduce_while(rows, {:ok, []}, fn
        %{row: %{style: style}, cells: cells}, {:ok, row_heights} ->
          result =
            cells
            |> Enum.filter(&(&1.rowspan == 1))
            |> Enum.reduce_while({:ok, []}, fn placement, {:ok, cell_heights} ->
              width =
                table_cell_width(
                  column_widths,
                  placement.column,
                  placement.colspan,
                  horizontal_spacing
                )

              case table_cell_height(placement.cell, width, border_collapse) do
                {:ok, height} -> {:cont, {:ok, [height | cell_heights]}}
                {:error, reason} -> {:halt, {:error, reason}}
              end
            end)

          case result do
            {:ok, cell_heights} ->
              intrinsic_height = cell_heights |> Enum.reverse() |> Enum.max(fn -> 0.0 end)

              {:cont,
               {:ok, [max(intrinsic_height, table_row_declared_height(style)) | row_heights]}}

            {:error, reason} ->
              {:halt, {:error, reason}}
          end
      end)

    adjusted_heights =
      case initial_heights do
        {:ok, heights} ->
          heights = Enum.reverse(heights)

          rows
          |> Enum.with_index()
          |> Enum.reduce_while({:ok, heights}, fn {%{cells: cells}, row_index},
                                                  {:ok, row_heights} ->
            result =
              cells
              |> Enum.filter(&(&1.rowspan > 1))
              |> Enum.reduce_while({:ok, row_heights}, fn placement, {:ok, acc} ->
                width =
                  table_cell_width(
                    column_widths,
                    placement.column,
                    placement.colspan,
                    horizontal_spacing
                  )

                case table_cell_height(placement.cell, width, border_collapse) do
                  {:ok, required_height} ->
                    current_height =
                      acc
                      |> Enum.slice(row_index, placement.rowspan)
                      |> Enum.sum()

                    current_height =
                      current_height + vertical_spacing * max(placement.rowspan - 1, 0)

                    extra_height = max(required_height - current_height, 0.0)
                    share = extra_height / placement.rowspan

                    adjusted =
                      acc
                      |> Enum.with_index()
                      |> Enum.map(fn
                        {height, index}
                        when index >= row_index and index < row_index + placement.rowspan ->
                          height + share

                        {height, _index} ->
                          height
                      end)

                    {:cont, {:ok, adjusted}}

                  {:error, reason} ->
                    {:halt, {:error, reason}}
                end
              end)

            case result do
              {:ok, adjusted} -> {:cont, {:ok, adjusted}}
              {:error, reason} -> {:halt, {:error, reason}}
            end
          end)

        {:error, reason} ->
          {:error, reason}
      end

    case adjusted_heights do
      {:ok, heights} ->
        heights =
          stretch_table_row_group_heights(rows, heights, available_height, vertical_spacing)

        {:ok, stretch_table_row_heights(rows, heights, available_height, vertical_spacing)}

      {:error, reason} ->
        {:error, reason}
    end
  end

  defp stretch_table_row_group_heights(rows, heights, available_height, vertical_spacing) do
    HtmlValidator.reserve_render_resource(:max_work, length(rows), :layout)

    adjusted =
      Enum.zip(rows, heights)
      |> Enum.with_index()
      |> Enum.group_by(fn {{row, _height}, _index} -> row.row_group end)
      |> Enum.flat_map(fn {_group, entries} ->
        {{first, _height}, _index} = hd(entries)
        group_style = first.group_style || %{}
        minimum = resolved_size(group_style, :height, available_height, nil)
        group_rows = Enum.map(entries, fn {{row, _height}, _index} -> row end)
        group_heights = Enum.map(entries, fn {{_row, height}, _index} -> height end)

        # A group's height excludes spacing before its first and after its last row.
        minimum = if is_number(minimum), do: minimum + 2 * vertical_spacing, else: nil

        stretched =
          stretch_table_row_heights(group_rows, group_heights, minimum, vertical_spacing)

        Enum.zip(entries, stretched)
        |> Enum.map(fn {{{_row, _height}, index}, height} -> {index, height} end)
      end)
      |> Map.new()

    Enum.with_index(heights, fn _height, index -> Map.fetch!(adjusted, index) end)
  end

  defp stretch_table_row_heights(rows, heights, available_height, vertical_spacing) do
    case available_height do
      available_height when is_number(available_height) and heights != [] ->
        row_space =
          max(available_height - vertical_spacing * (length(heights) + 1), 0.0)

        extra_height = max(row_space - Enum.sum(heights), 0.0)

        percentage_rows =
          rows
          |> Enum.with_index()
          |> Enum.flat_map(fn
            {%{row: %{style: %{height: {:percent, ratio}}}}, index}
            when is_number(ratio) and ratio > 0 ->
              [{index, ratio}]

            {_row, _index} ->
              []
          end)

        case {extra_height, percentage_rows} do
          {extra_height, _percentage_rows} when extra_height <= 0 ->
            heights

          {extra_height, []} ->
            share = extra_height / length(heights)
            Enum.map(heights, &(&1 + share))

          {extra_height, percentage_rows} ->
            ratio_total =
              Enum.reduce(percentage_rows, 0.0, fn {_index, ratio}, acc -> acc + ratio end)

            Enum.with_index(heights, fn height, index ->
              case List.keyfind(percentage_rows, index, 0) do
                {_index, ratio} -> height + extra_height * ratio / ratio_total
                nil -> height
              end
            end)
        end

      _ ->
        heights
    end
  end

  defp table_row_declared_height(style) do
    resolved_content_size(style, :height, nil, nil) || 0.0
  end

  defp table_cell_height(
         %{style: style, children: children},
         width,
         border_collapse,
         measure_baseline \\ false,
         allocated_height \\ nil
       ) do
    padding = Map.get(style, :padding, edges(0.0))

    border_widths =
      case border_collapse do
        :collapse ->
          Map.get(style, :_collapsed_borders, Map.get(style, :border_widths, edges(0.0)))
          |> Map.new(fn {edge, value} -> {edge, value / 2} end)

        _ ->
          Map.get(style, :border_widths, edges(0.0))
      end

    content_width =
      width - border_widths.left - padding.left - padding.right - border_widths.right

    key = {__MODULE__, :baseline_measurement}
    previous = Process.get(key)
    reference = if measure_baseline, do: make_ref(), else: nil

    children = used_edge_children(children, style, content_width)
    style = Map.delete(style, :_percentage_edge_children)

    measured_children =
      if measure_baseline, do: inline_baseline_children(children, reference), else: children

    measured_style =
      if measure_baseline, do: Map.put(style, :_measure_inline_baseline, reference), else: style

    if measure_baseline, do: Process.put(key, reference)

    result =
      try do
        layout_table_cell_content(
          measured_children,
          measured_style,
          0.0,
          0.0,
          content_width,
          if(is_number(allocated_height),
            do:
              max(
                allocated_height - border_widths.top - padding.top - padding.bottom -
                  border_widths.bottom,
                0.0
              ),
            else: nil
          )
        )
      after
        if measure_baseline do
          if previous == nil, do: Process.delete(key), else: Process.put(key, previous)
        end
      end

    with {:ok, boxes, content_bottom} <- result do
      content_height = 0.0 - content_bottom

      border_height =
        case border_collapse do
          :collapse -> border_widths.top + border_widths.bottom
          _ -> border_widths.top + border_widths.bottom
        end

      content_box_height = padding.top + content_height + padding.bottom + border_height

      minimum_height = max(content_box_height, table_cell_declared_height(style, border_collapse))

      if measure_baseline do
        first = Enum.find(boxes, &Map.has_key?(&1, :_measured_baseline))

        has_flow =
          first != nil or
            Enum.any?(measured_children, fn child ->
              case child do
                %{style: %{display: :none}} -> false
                %{type: :text, text: text} -> String.trim(text) != ""
                _ -> true
              end
            end)

        {:ok,
         %{
           intrinsic_height: content_box_height,
           minimum_height: minimum_height,
           baseline:
             border_widths.top + padding.top +
               if(first, do: -first._measured_baseline, else: content_height),
           inset_bottom: border_widths.bottom + padding.bottom,
           has_flow: has_flow
         }}
      else
        {:ok, minimum_height}
      end
    end
  end

  defp table_cell_declared_height(style, border_collapse) do
    padding = Map.get(style, :padding, edges(0.0))
    border_widths = Map.get(style, :border_widths, edges(0.0))

    box_inset =
      case border_collapse do
        :collapse ->
          padding.top + padding.bottom +
            (Map.get(style, :_collapsed_borders, border_widths).top +
               Map.get(style, :_collapsed_borders, border_widths).bottom) / 2

        _ ->
          vertical_box_size(style)
      end

    [
      resolved_content_size(style, :height, nil, nil),
      resolved_content_size(style, :min_height, nil, nil)
    ]
    |> Enum.filter(&is_number/1)
    |> Enum.map(&(&1 + box_inset))
    |> Enum.max(fn -> 0.0 end)
  end

  # Parallel and table source lines retain their paragraph identity beneath owner paint.
  defp layout_line_metadata(style, identity) do
    %{
      flow_id: identity,
      fragment_lines: true,
      orphans: :maps.get(:orphans, style, 2),
      widows: :maps.get(:widows, style, 2),
      break_inside: :maps.get(:break_inside, style, :auto)
    }
  end

  defp layout_table_cell_content(children, style, x, y, width, available_height) do
    children = used_edge_children(children, style, width)

    case if(NativeElixirPdfUtilities.HtmlToPdf.ColumnLayout.enabled?(style),
           do: :columns,
           else: inline_runs(children, style)
         ) do
      :columns ->
        with {:ok, boxes, height} <-
               layout_block_content(
                 children,
                 style,
                 x,
                 y,
                 width,
                 layout_line_metadata(style, {:table_cell_source, x, y})
               ),
             do: {:ok, boxes, y - height}

      {:ok, runs} ->
        runs = Enum.map(runs, &Map.put(&1, :_table_text, true))

        {boxes, content_height} =
          inline_text_boxes(
            runs,
            style,
            x,
            y,
            width,
            layout_line_metadata(style, {:table_cell_source, x, y})
          )

        {:ok, boxes, y - content_height}

      {:error, _reason} ->
        layout_table_cell_blocks(children, style, x, y, width, available_height)
    end
  end

  defp layout_table_cell_blocks(children, style, x, y, width, available_height) do
    result =
      children
      |> group_inline_flow_children(available_height)
      |> Enum.reduce_while({:ok, [], y, nil}, fn child,
                                                 {:ok, boxes, current_y, previous_margin_bottom} ->
        {margin_top, margin_bottom} = flow_child_vertical_margins(child, style)
        collapsed_margin = collapsed_sibling_margin(previous_margin_bottom, margin_top)

        remaining_height =
          case available_height do
            available_height when is_number(available_height) ->
              max(available_height - (y - current_y), 0.0)

            _ ->
              nil
          end

        case layout_table_cell_block(
               child,
               style,
               x,
               current_y + collapsed_margin,
               width,
               remaining_height
             ) do
          {:ok, child_boxes, next_y} ->
            next_margin_bottom =
              following_sibling_margin(
                child_boxes,
                previous_margin_bottom,
                margin_top,
                margin_bottom
              )

            {:cont, {:ok, Enum.reverse(child_boxes, boxes), next_y, next_margin_bottom}}

          {:error, reason} ->
            {:halt, {:error, reason}}
        end
      end)

    case result do
      {:ok, boxes, next_y, _margin_bottom} ->
        {:ok, position_split_inline_contexts(Enum.reverse(boxes), width), next_y}

      {:error, reason} ->
        {:error, reason}
    end
  end

  defp layout_table_cell_block(child, style, x, y, width, available_height) do
    case child do
      %{type: :inline_flow, children: children} ->
        layout_inline_flow(
          children,
          style,
          x,
          y,
          width,
          layout_line_metadata(style, {:table_cell_source, x, y})
        )

      _ ->
        child_style = Map.fetch!(child, :style)

        child =
          case resolved_size(child_style, :height, available_height, nil) do
            height when is_number(height) ->
              Map.put(child, :style, Map.put(child_style, :height, height))

            _ ->
              child
          end

        layout_block(child, x, y, width)
    end
  end

  defp table_row_metadata(table_id, section, index) do
    metadata = %{
      flow_id: {:table_row, table_id, index},
      table_id: table_id,
      table_section: section
    }

    case section do
      :head -> Map.put(metadata, :repeat_table_header, true)
      _ -> metadata
    end
  end

  defp aligned_text_x(runs, style, x, width, last_line? \\ true) do
    {hang_start, hang_end} =
      NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.hanging_edges(
        runs,
        width,
        &inline_fragment_advance(&1, width)
      )

    left_hang = if :maps.get(:direction, style, :ltr) == :rtl, do: hang_end, else: hang_start
    x = x - left_hang

    alignment =
      NativeElixirPdfUtilities.Validators.CssTextSpacingValidator.alignment(
        style,
        last_line? or Enum.any?(runs, &Map.get(&1, :_forced_line_end, false))
      )

    alignment =
      case runs do
        [%{_line_alignment: alignment} | _] -> alignment
        _ -> alignment
      end

    case runs do
      [%{_overflow_line_offset: offset} | _] ->
        x + offset

      _ ->
        case alignment do
          alignment when alignment in [:center, :right] ->
            text_width =
              NativeElixirPdfUtilities.Validators.CssWhiteSpaceValidator.alignment_width(
                runs,
                width,
                last_line?,
                fn runs ->
                  Enum.reduce(runs, 0.0, fn run, total ->
                    total + inline_fragment_advance(run, width)
                  end)
                end
              ) - hang_start - hang_end

            if alignment == :center do
              offset = (width - text_width) / 2

              if :maps.get(:_math_element, style, nil) == {:mathml, "mtd"} and
                   :maps.get(:_text_align_initial, style, false),
                 do: x + max(offset, 0.0),
                 else: x + offset
            else
              x + width - text_width
            end

          _ ->
            x
        end
    end
  end

  defp layout_list(style, children, x, y, width) do
    margin = Map.get(style, :margin, edges(0.0, 0.0, :maps.get(:margin_after, style, 0.0), 0.0))
    padding = Map.get(style, :padding, edges(0.0))
    border_widths = Map.get(style, :border_widths, edges(0.0))
    box_x = x + margin.left
    box_top = y - margin.top
    available_box_width = width - margin.left - margin.right

    content_width =
      resolved_content_size(
        style,
        :width,
        width,
        available_box_width - horizontal_box_size(style)
      )

    box_width = content_width + horizontal_box_size(style)
    content_x = box_x + border_widths.left + padding.left
    content_top = box_top - border_widths.top - padding.top

    case layout_list_items(
           children,
           style,
           content_x,
           content_top,
           content_width
         ) do
      {:ok, item_boxes, content_bottom} ->
        content_height = content_top - content_bottom

        box_height =
          border_widths.top + padding.top + content_height + padding.bottom + border_widths.bottom

        background_box = background_box(style, box_x, box_top - box_height, box_width, box_height)
        next_y = box_top - box_height - margin.bottom

        boxes =
          fragment_block_paints(background_box, item_boxes, style, box_x, box_top, box_height)
          |> then(
            &mark_box_geometry(style, &1, %{
              x: box_x,
              top: box_top,
              width: box_width,
              height: box_height
            })
          )

        {:ok, boxes, next_y}

      {:error, reason} ->
        {:error, reason}
    end
  end

  defp layout_list_items(children, style, x, y, width) do
    marker_type = Map.fetch!(style, :list_marker_type)

    {children, _next} =
      Enum.map_reduce(children, 1, fn child, index ->
        case child do
          %{style: %{display: :list_item} = item_style} ->
            {markers, _gap} =
              NativeElixirPdfUtilities.HtmlToPdf.ListMarker.nodes(
                item_style,
                text_style(item_style),
                marker_type,
                index
              )

            {%{child | style: Map.put(item_style, :_list_marker, markers)}, index + 1}

          %{style: %{_list_marker: _}} ->
            {child, index + 1}

          _ ->
            {child, index}
        end
      end)

    result =
      children
      |> group_inline_flow_children(Map.get(style, :_inline_available_height))
      |> Enum.reduce_while({:ok, [], y}, fn child, {:ok, boxes, current_y} ->
        placement =
          case child do
            %{type: :inline_flow, children: inline} ->
              layout_inline_flow(inline, style, x, current_y, width)

            _ ->
              layout_block(child, x, current_y, width)
          end

        case placement do
          {:ok, item_boxes, next_y} -> {:cont, {:ok, Enum.reverse(item_boxes, boxes), next_y}}
          {:error, reason} -> {:halt, {:error, reason}}
        end
      end)

    case result do
      {:ok, boxes, next_y} -> {:ok, Enum.reverse(boxes), next_y}
      {:error, reason} -> {:error, reason}
    end
  end

  defp layout_list_item(item, marker_type, index, x, y, width) do
    %{style: style, children: children} = item
    content = children
    marker_style = text_style(style)

    {markers, gap} =
      NativeElixirPdfUtilities.HtmlToPdf.ListMarker.nodes(
        style,
        marker_style,
        marker_type,
        index
      )

    markers = SemanticStructure.marker_nodes(markers, style)
    inside? = :maps.get(:list_style_position, style, :outside) == :inside

    marker_advance =
      case {Map.get(style, :list_marker_type, marker_type), inside?} do
        {kind, true} when kind in [:disclosure_open, :disclosure_closed] ->
          # Chromium's symbolic disclosure marker occupies .66em followed
          # by a .4em inside margin, quantized in 1/64 CSS pixel units.
          marker_width = Float.floor(style.font_size / 0.75 * 0.66 * 64) / 64 * 0.75
          gap_width = Float.floor(style.font_size / 0.75 * 0.4 * 64) / 64 * 0.75
          marker_width + gap_width

        {kind, true} when kind in [:disc, :circle, :square] and item.tag == "summary" ->
          case text_font_face(style) do
            %{ascent: ascent, units_per_em: units} ->
              ascent_pixels = round(style.font_size / 0.75 * ascent / units)
              marker_pixels = div(div(ascent_pixels * 2, 3) + 1, 2) + 2

              marker_pixels * 0.75 - 0.75 +
                Float.floor(style.font_size / 0.75 * 64) / 64 * 0.75

            _ ->
              nil
          end

        _ ->
          nil
      end

    {markers, gap} =
      if is_number(marker_advance) and :maps.get(:list_style_image, style, nil) == nil and
           Enum.all?(markers, &(&1.type == :text)) do
        markers =
          Enum.map(markers, fn marker ->
            typography = Map.put(marker.style, :letter_spacing, 0.0)
            text = marker.text <> " "
            spacing = marker_advance - text_width(text, typography)
            %{marker | text: text, style: Map.put(typography, :letter_spacing, spacing)}
          end)

        {markers, []}
      else
        {markers, gap}
      end

    content = if inside?, do: markers ++ gap ++ content, else: content

    content =
      case {inside?, :maps.get(:list_style_image, style, nil)} do
        {false, %{height: height}} when height > 0 ->
          # An outside image marker participates in the first line's height
          # without consuming any of the list item's inline width.
          [
            %{
              type: :element,
              tag: "span",
              children: [],
              style:
                Map.merge(marker_style, %{display: :inline_block, width: 0.0, height: height})
            }
            | content
          ]

        _ ->
          content
      end

    block_style = Map.put(style, :display, :block)

    block_style =
      if :maps.get(:height, style, nil) in [nil, :auto] do
        Map.put(
          block_style,
          :min_height,
          max(:maps.get(:min_height, style, 0) || 0, style.line_height)
        )
      else
        block_style
      end

    with {:ok, boxes, next_y} <-
           do_layout_block(%{item | style: block_style, children: content}, x, y, width) do
      marker_boxes =
        if inside? or markers == [] do
          []
        else
          margin = Map.get(style, :margin, edges(0.0))
          padding = Map.get(style, :padding, edges(0.0))
          borders = Map.get(style, :border_widths, edges(0.0))
          content_top = y - margin.top - borders.top - padding.top

          first_text =
            Enum.find(boxes, &(&1.type == :text and not Map.get(&1, :out_of_flow, false)))

          baseline =
            if first_text, do: first_text.y, else: content_top - text_baseline_depth(style)

          metadata =
            if first_text,
              do:
                Map.take(first_text, [
                  :flow_id,
                  :fragment_id,
                  :fragment_lines,
                  :fieldset_ancestors,
                  :break_before,
                  :break_after,
                  :break_inside
                ]),
              else: Map.put(break_metadata(style), :flow_id, {:list_item, x, y, index})

          {:ok, marker_runs} = inline_runs(markers, marker_style)
          [line_runs] = inline_lines(marker_runs, nil)

          custom_marker =
            Map.get(style, :_marker_content, false) or
              is_binary(Map.get(style, :list_marker_type)) or
              is_tuple(Map.get(style, :list_marker_type))

          # The outside marker occupies the authored suffix even when a line trim omits its ink.
          measured_runs = if custom_marker, do: marker_runs, else: line_runs
          total_width = Enum.reduce(measured_runs, 0.0, &(&2 + inline_run_width(&1, nil)))

          gap_width =
            cond do
              custom_marker ->
                0.0

              :maps.get(:list_style_image, style, nil) != nil ->
                5.25

              true ->
                text_width(" ", marker_style)
            end

          marker_x = x + margin.left - total_width - gap_width

          {marker_boxes, _} =
            Enum.map_reduce(line_runs, marker_x, fn marker, current_x ->
              marker_width = inline_run_width(marker, nil)

              boxes =
                inline_run_boxes(
                  marker,
                  current_x,
                  content_top,
                  baseline,
                  marker_width,
                  metadata
                )

              {boxes, current_x + marker_width}
            end)

          List.flatten(marker_boxes)
        end

      {:ok, marker_boxes ++ boxes, next_y}
    end
  end

  # Truncation consumes the same selected-font runs, source scalars and shaped
  # boundaries as ordinary line layout. Markers have no link or DOM authority.
  defp overflow_marker_runs(marker, style) do
    if marker in [:clip, ""] do
      []
    else
      style =
        style
        |> Map.drop([:link_url, :link_destination, :_source_glyph_characters])
        |> Map.put(:_overflow_marker, true)

      node = %{type: :text, text: marker, style: style}

      nodes =
        if Font.supports_text?(style.font_face, marker) do
          [node]
        else
          tree =
            NativeElixirPdfUtilities.HtmlToPdf.FontFallback.resolve(%{
              type: :document,
              children: [node]
            })
            |> layout_value()

          tree.children
        end

      {:ok, runs} = inline_runs(nodes, style)
      runs
    end
  end

  # Overflow 4 (21 March 2023), section 4.2 inserts a block marker at
  # a soft wrap opportunity. Text-overflow instead elides complete clusters.
  defp block_ellipsis_line(runs, style, width, marker, edge) do
    marker_runs = overflow_marker_runs(marker, Map.put(style, :line_height, 0.0))
    marker_width = Enum.reduce(marker_runs, 0.0, &(&2 + inline_fragment_advance(&1, width)))

    {segments, total} =
      Enum.map_reduce(runs, 0, fn run, offset ->
        source =
          case :maps.get(:type, run, nil) do
            kind when kind in [:inline_block, :inline_image] -> "\uFFFC"
            :soft_break -> "\u200B"
            _ -> run.text
          end

        finish = offset + byte_size(source)
        {{run, source, offset, finish}, finish}
      end)

    source = Enum.map_join(segments, &elem(&1, 1))

    opportunities =
      NativeElixirPdfUtilities.Validators.HtmlLineBreakValidator.opportunities(source)
      |> layout_value()

    cuts = [0, total | Enum.map(opportunities, &elem(&1, 0))] |> Enum.uniq() |> Enum.sort()

    cuts =
      Enum.filter(cuts, fn cut ->
        Enum.all?(segments, fn {run, _, start, finish} ->
          if cut > start and cut < finish do
            :maps.get(:white_space, run.style, nil) not in [:pre, :nowrap] and
              (cut - start) in NativeGlyphSourceValidator.cluster_boundaries(run)
          else
            true
          end
        end)
      end)

    slice = fn cut ->
      selected =
        Enum.flat_map(segments, fn {run, _, start, finish} ->
          cond do
            edge == :right and finish <= cut ->
              [run]

            edge == :left and start >= cut ->
              [run]

            start < cut and finish > cut and :maps.get(:type, run, nil) in [nil, :text] ->
              {offset, bytes} =
                if edge == :right,
                  do: {0, cut - start},
                  else: {cut - start, byte_size(run.text) - cut + start}

              [
                NativeGlyphSourceValidator.slice_run(
                  run,
                  offset,
                  binary_part(run.text, offset, bytes)
                )
              ]

            true ->
              []
          end
        end)

      if edge == :right, do: trim_trailing_inline_whitespace(selected), else: selected
    end

    candidates = if(edge == :left, do: Enum.reverse(cuts), else: cuts) |> List.to_tuple()

    find = fn find, low, high ->
      if low >= high do
        low
      else
        middle = div(low + high + 1, 2)

        if inline_line_width(slice.(elem(candidates, middle)), width) + marker_width <= width,
          do: find.(find, middle, high),
          else: find.(find, low, middle - 1)
      end
    end

    selected = slice.(elem(candidates, find.(find, 0, tuple_size(candidates) - 1)))
    if edge == :right, do: selected ++ marker_runs, else: marker_runs ++ selected
  end

  defp ellipsize_line(runs, style, width, marker, edge, forced?) do
    if forced? do
      block_ellipsis_line(runs, style, width, marker, edge)
    else
      marker_runs = overflow_marker_runs(marker, style)
      marker_width = Enum.reduce(marker_runs, 0.0, &(&2 + inline_fragment_advance(&1, width)))
      available = max(width - marker_width, 0.0)
      ordered = if edge == :left, do: Enum.reverse(runs), else: runs

      {kept, _remaining} =
        Enum.reduce_while(ordered, {[], available}, fn run, {kept, remaining} ->
          advance = inline_fragment_advance(run, width)

          cond do
            advance <= remaining ->
              {:cont, {[run | kept], remaining - advance}}

            :maps.get(:type, run, nil) in [nil, :text] ->
              boundaries = NativeGlyphSourceValidator.cluster_boundaries(run) |> List.to_tuple()
              count = tuple_size(boundaries) - 1

              find = fn find, low, high ->
                if low >= high do
                  low
                else
                  middle = div(low + high + 1, 2)

                  {offset, bytes} =
                    if edge == :left,
                      do:
                        {elem(boundaries, count - middle),
                         byte_size(run.text) - elem(boundaries, count - middle)},
                      else: {0, elem(boundaries, middle)}

                  part =
                    NativeGlyphSourceValidator.slice_run(
                      run,
                      offset,
                      binary_part(run.text, offset, bytes)
                    )

                  if inline_fragment_advance(part, width) <= remaining,
                    do: find.(find, middle, high),
                    else: find.(find, low, middle - 1)
                end
              end

              keep = find.(find, 0, count)

              {offset, bytes} =
                if edge == :left,
                  do:
                    {elem(boundaries, count - keep),
                     byte_size(run.text) - elem(boundaries, count - keep)},
                  else: {0, elem(boundaries, keep)}

              part =
                NativeGlyphSourceValidator.slice_run(
                  run,
                  offset,
                  binary_part(run.text, offset, bytes)
                )

              {:halt, {if(bytes == 0, do: kept, else: [part | kept]), 0.0}}

            true ->
              {:halt, {kept, 0.0}}
          end
        end)

      kept = if edge == :left, do: kept, else: Enum.reverse(kept)

      kept =
        if kept == [] and ordered != [] do
          first = hd(ordered)

          if :maps.get(:type, first, nil) in [nil, :text] and first.text != "" do
            boundaries = NativeGlyphSourceValidator.cluster_boundaries(first)

            {offset, bytes} =
              if edge == :left,
                do: {Enum.at(boundaries, -2), byte_size(first.text) - Enum.at(boundaries, -2)},
                else: {0, Enum.at(boundaries, 1)}

            [
              NativeGlyphSourceValidator.slice_run(
                first,
                offset,
                binary_part(first.text, offset, bytes)
              )
            ]
          else
            [first]
          end
        else
          kept
        end

      if edge == :left, do: marker_runs ++ kept, else: kept ++ marker_runs
    end
  end

  defp overflow_lines(lines, style, width) do
    {overflow_x, _} = NativeElixirPdfUtilities.Validators.CssOverflowValidator.axes(style)
    marker = :maps.get(:text_overflow, style, :clip)
    edge = if :maps.get(:direction, style, :ltr) == :rtl, do: :left, else: :right

    markers =
      if is_tuple(marker),
        do: [right: elem(marker, 1), left: elem(marker, 0)],
        else: [{edge, marker}]

    Enum.map(lines, fn line ->
      start = aligned_text_x(line, style, 0.0, width)

      shifted? =
        Enum.any?(line, fn run ->
          :maps.get(:inline_positioning_contexts, run, []) != [] or
            :maps.get(:position, run.style, :static) == :relative or
            CssTransformValidator.transformed?(run.style)
        end)

      if overflow_x != :visible and shifted? do
        positioned_overflow_line(line, style, width, start, markers)
      else
        finish = start + inline_line_width(line, width)

        {kept, start, _, changed?} =
          Enum.reduce(markers, {line, start, finish, false}, fn {edge, selected},
                                                                {runs, start, finish, changed?} ->
            overflows? = if edge == :left, do: start < 0, else: finish > width

            if overflow_x != :visible and selected != :clip and overflows? do
              available = if edge == :left, do: finish, else: width - start
              kept = ellipsize_line(runs, style, available, selected, edge, false)
              advance = inline_line_width(kept, width)

              if edge == :left,
                do: {kept, finish - advance, finish, true},
                else: {kept, start, start + advance, true}
            else
              {runs, start, finish, changed?}
            end
          end)

        if changed? do
          List.update_at(kept, 0, &Map.put(&1, :_overflow_line_offset, start)) ++
            [line_metric_strut(line, style, width)]
        else
          line
        end
      end
    end)
  end

  defp positioned_overflow_line(line, style, width, start, markers) do
    {slots, _} =
      Enum.map_reduce(line, start, fn run, x ->
        advance = inline_fragment_advance(run, width)

        {dx, _} =
          Enum.reduce(:maps.get(:inline_positioning_contexts, run, []), {0.0, 0.0}, fn context,
                                                                                       {x, y} ->
            {dx, dy} =
              relative_translation(
                context.style,
                width,
                :maps.get(:_containing_height, context.style, nil)
              )

            {x + dx, y + dy}
          end)

        own =
          if :maps.get(:position, run.style, nil) == :relative,
            do:
              elem(
                relative_translation(
                  run.style,
                  width,
                  :maps.get(:_containing_height, run.style, nil)
                ),
                0
              ),
            else: 0.0

        dx =
          dx +
            if(:maps.get(:type, run, nil) in [:inline_block, :inline_image], do: own, else: 0.0)

        bounds = %{
          x: x + dx,
          y: 0.0,
          width: advance,
          height: inline_line_height([run], style, width)
        }

        bounds =
          if :maps.get(:type, run, nil) in [:inline_block, :inline_image] and
               CssTransformValidator.transformed?(run.style) do
            {:ok, scope} =
              CssTransformValidator.prepare_scope(run.style, %{
                x: x + dx,
                top: bounds.height,
                width: advance,
                height: bounds.height
              })

            {left, bottom, right, top} =
              NativeElixirPdfUtilities.HtmlToPdf.DrawingGeometry.transform_clip(
                bounds,
                scope.matrix
              )
              |> NativeElixirPdfUtilities.HtmlToPdf.DrawingGeometry.clip_bounds()

            %{x: left, y: bottom, width: right - left, height: top - bottom}
          else
            bounds
          end

        {{run, x, bounds}, x + advance}
      end)

    selected =
      Enum.filter(markers, fn {edge, marker} ->
        marker != :clip and
          Enum.any?(slots, fn {_, _, bounds} ->
            if edge == :left, do: bounds.x < 0, else: bounds.x + bounds.width > width
          end)
      end)

    if selected == [] do
      line
    else
      prepared =
        Enum.map(selected, fn {edge, marker} ->
          runs = overflow_marker_runs(marker, style)
          {edge, runs, inline_line_width(runs, width)}
        end)

      left = Enum.find_value(prepared, 0.0, fn {edge, _, w} -> if edge == :left, do: w end)

      right =
        width - Enum.find_value(prepared, 0.0, fn {edge, _, w} -> if edge == :right, do: w end)

      first =
        Enum.find_value(slots, fn {run, _, _} ->
          if :maps.get(:type, run, nil) != :inline_positioning_marker, do: run
        end)

      kept =
        Enum.flat_map(slots, fn {run, x, bounds} ->
          cond do
            (bounds.x >= left and bounds.x + bounds.width <= right) or
                (run == first and :maps.get(:type, run, nil) in [:inline_block, :inline_image]) ->
              [{run, x, bounds.x, bounds.x + bounds.width}]

            :maps.get(:type, run, nil) in [nil, :text] ->
              clusters =
                NativeGlyphSourceValidator.cluster_boundaries(run)
                |> Enum.chunk_every(2, 1, :discard)

              selected =
                Enum.flat_map(clusters, fn [a, b] ->
                  part =
                    NativeGlyphSourceValidator.slice_run(run, a, binary_part(run.text, a, b - a))

                  prefix =
                    NativeGlyphSourceValidator.slice_run(run, 0, binary_part(run.text, 0, b))

                  w = inline_fragment_advance(part, width)
                  advance = inline_fragment_advance(prefix, width) - w

                  first? =
                    run == first and
                      if(:maps.get(:direction, style, :ltr) == :rtl,
                        do: b == byte_size(run.text),
                        else: a == 0
                      )

                  if first? or (bounds.x + advance >= left and bounds.x + advance + w <= right),
                    do: [{a, b, advance, w}],
                    else: []
                end)

              case selected do
                [] ->
                  []

                [{a, _, advance, _} | _] ->
                  {_, b, last_advance, last_width} = List.last(selected)

                  part =
                    NativeGlyphSourceValidator.slice_run(run, a, binary_part(run.text, a, b - a))

                  [{part, x + advance, bounds.x + advance, bounds.x + last_advance + last_width}]
              end

            true ->
              []
          end
        end)

      painted =
        Enum.flat_map(prepared, fn {edge, runs, w} ->
          {placed, _} =
            Enum.map_reduce(
              runs,
              if(edge == :left,
                do: Enum.min(Enum.map(kept, &elem(&1, 2)), fn -> w end) - w,
                else: Enum.max(Enum.map(kept, &elem(&1, 3)), fn -> 0.0 end)
              ),
              fn run, x ->
                {{run, x}, x + inline_fragment_advance(run, width)}
              end
            )

          placed
        end)

      {runs, _} =
        Enum.map_reduce(
          Enum.map(kept, fn {run, x, _, _} -> {run, x} end) ++ painted,
          start,
          fn {run, x}, current ->
            {Map.put(run, :_overflow_paint_offset, x - current),
             current + inline_fragment_advance(run, width)}
          end
        )

      List.update_at(runs, 0, &Map.put(&1, :_overflow_line_offset, start)) ++
        [line_metric_strut(line, style, width)]
    end
  end

  defp line_metric_strut(line, style, width) do
    ascent = inline_line_baseline_depth(line, style)

    %{
      type: :inline_positioning_marker,
      text: "",
      style: text_style(style),
      _inline_padding_width: 0.0,
      inline_positioning_contexts: [],
      _inline_strut_ascent: ascent,
      _inline_strut_descent: inline_line_height(line, style, width) - ascent
    }
  end

  defp inline_text_boxes(runs, style, x, y, width, metadata, prepared_lines \\ nil) do
    runs =
      NativeElixirPdfUtilities.HtmlToPdf.InitialLetter.inherit_exclusion(runs, style, x, y, width)

    runs =
      FloatLayout.inherit_exclusions(runs, style, x, y, width, fn line ->
        inline_line_height(line, style, width)
      end)

    lines = prepared_lines || inline_lines(runs, width)
    lines = fit_hyphenation_fragmentainer(runs, lines, style, width)
    lines = fit_text_lines(lines, style, width)

    {lines, candidates} =
      if runs == [],
        do: {lines, []},
        else: LineClamp.take(lines, y, &inline_line_height(&1, style, width))

    lines =
      if :maps.get(:text_overflow, style, :clip) != :clip,
        do: overflow_lines(lines, style, width),
        else: lines

    {boxes, height} = do_inline_text_boxes(runs, style, x, y, width, metadata, lines)

    marker = :maps.get(:block_ellipsis, style, :clip)

    case {candidates, marker} do
      {[], _} ->
        {boxes, height}

      {_, marker} when marker in [:clip, ""] ->
        {boxes, height}

      {ids, marker} ->
        last = List.last(lines)
        strut = line_metric_strut(last, style, width)

        edge = if :maps.get(:direction, style, :ltr) == :rtl, do: :left, else: :right
        alternative = ellipsize_line(last, style, width, marker, edge, true) ++ [strut]
        lines = List.replace_at(lines, -1, alternative)
        {alternative_boxes, _} = do_inline_text_boxes(runs, style, x, y, width, metadata, lines)
        ordinary = Enum.map(boxes, &Map.put(&1, :_line_clamp_choice, {ids, false}))
        alternative = Enum.map(alternative_boxes, &Map.put(&1, :_line_clamp_choice, {ids, true}))
        {ordinary ++ alternative, height}
    end
  end

  defp fit_hyphenation_fragmentainer(runs, lines, style, width) do
    capacity = NativeElixirPdfUtilities.HtmlToPdf.Hyphenator.fragmentainer_height()

    if capacity != nil and
         Enum.any?(runs, &(Map.get(&1.style, :hyphenate_limit_last, :none) != :none)) do
      facts =
        Enum.map(lines, fn line ->
          %{
            break: hyphenation_line_facts(line, width),
            height: inline_line_height(line, style, width)
          }
        end)

      rejected =
        NativeElixirPdfUtilities.Validators.CssHyphenationValidator.rejected_fragmentainer_breaks(
          facts,
          capacity
        )

      if MapSet.size(rejected) == 0 do
        lines
      else
        runs = NativeElixirPdfUtilities.HtmlToPdf.Hyphenator.discard_breaks(runs, rejected)
        lines = inline_lines(runs, width)
        fit_hyphenation_fragmentainer(runs, lines, style, width)
      end
    else
      lines
    end
  end

  defp do_inline_text_boxes(runs, style, x, y, width, metadata, lines) do
    initial = Enum.find_value(runs, &Map.get(&1, :_initial_letter_box))
    initial_raise = if initial == nil, do: 0.0, else: initial.raise
    original_y = y
    y = y - initial_raise
    tab_paragraph? = Enum.any?(runs, &String.contains?(&1.text, "\t"))

    lines =
      lines
      |> Enum.with_index()
      |> Enum.map(fn {line_runs, index} ->
        clearance =
          if index == 0,
            do: :maps.get(:_ruby_clearance, style, 0.0),
            else: max(style.line_height - style.font_size, 0.0)

        line_runs =
          Enum.map(line_runs, fn run ->
            case run do
              %{style: %{_ruby_box: measured}} ->
                borrowed = min(measured.annotation_ascent - measured.base_ascent, clearance)

                run
                |> Map.update!(:_inline_baseline_depth, &(&1 - borrowed))
                |> Map.update!(:_inline_content_height, &(&1 - borrowed))

              run ->
                run
            end
          end)

        line_runs
      end)

    reading_lines =
      if is_map_key(style, :_reading_source),
        do: NativeElixirPdfUtilities.HtmlToPdf.ReadingFlow.line_boundaries(runs, lines),
        else: %{}

    metadata = Map.delete(metadata, :baseline_snap_depth)
    last_line_index = length(lines) - 1

    {boxes, consumed_height} =
      lines
      |> Enum.with_index()
      |> Enum.reduce({[], 0.0}, fn {line_runs, index}, {boxes, consumed_height} ->
        {line_runs, x, width, clearance} = FloatLayout.paint_line(line_runs, x, width)
        consumed_height = consumed_height + clearance

        leaders = Enum.count(line_runs, &match?(%{style: %{_publishing_leader: _}}, &1))

        line_runs =
          if leaders == 0 do
            line_runs
          else
            free = max(width - inline_line_width(line_runs, width), 0.0) / leaders

            Enum.map(line_runs, fn run ->
              case Map.get(run.style, :_publishing_leader) do
                nil ->
                  run

                pattern ->
                  unit = text_width(pattern, run.style)
                  count = if unit > 0, do: 1 + floor(free / unit), else: 1

                  HtmlValidator.reserve_render_resource(
                    :max_output_bytes,
                    count * byte_size(pattern),
                    :layout
                  )

                  run
                  |> Map.put(:text, String.duplicate(pattern, count))
                  |> Map.delete(:bidi_characters)
              end
            end)
          end

        line_runs =
          NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.justify(
            line_runs,
            style,
            width,
            index == last_line_index,
            &inline_fragment_advance(&1, width)
          )

        {current_line_height, measured_depth} = inline_line_extents(line_runs, style)
        baseline_depth = inline_line_baseline_depth(line_runs, style, measured_depth)

        {current_line_height, baseline_depth} =
          trim_text_line(style, current_line_height, baseline_depth, index, last_line_index)

        line_top = y - consumed_height

        shift =
          case style do
            %{line_snap: policy}
            when policy in [:baseline, :contain] and current_line_height > 0 ->
              NativeElixirPdfUtilities.HtmlToPdf.LineRhythm.line_shift(
                policy,
                line_top,
                current_line_height,
                baseline_depth
              )

            _ ->
              0.0
          end

        line_top = line_top - shift
        consumed_height = consumed_height + shift
        baseline_y = line_top - baseline_depth
        start_x = aligned_text_x(line_runs, style, x, width, index == last_line_index)

        metadata =
          if Enum.any?(line_runs, &match?(%{style: %{_atomic_table_flow: true}}, &1)) do
            metadata
            |> Map.put_new(:flow_id, {:inline_flow, x, y})
            |> Map.put_new(:fragment_lines, true)
          else
            metadata
          end

        line_metadata =
          case :maps.get(:fragment_lines, metadata, false) do
            true ->
              metadata
              |> Map.put(:fragment_id, {:line, Map.fetch!(metadata, :flow_id), index})
              |> Map.put(
                :break_before,
                if(index == 0, do: :maps.get(:break_before, metadata, :auto), else: :auto)
              )
              |> Map.put(
                :break_after,
                if(index == last_line_index,
                  do: :maps.get(:break_after, metadata, :auto),
                  else: :auto
                )
              )

            false ->
              metadata
          end

        line_metadata =
          if is_map_key(reading_lines, index),
            do: Map.put(line_metadata, :_reading_line, Map.fetch!(reading_lines, index)),
            else: line_metadata

        line_metadata =
          line_metadata
          |> Map.put(:line_baseline_depth, baseline_depth)
          |> Map.put(:line_box_height, current_line_height)

        line_metadata =
          case hyphenation_line_facts(line_runs, width) do
            %{style: %{hyphenate_limit_last: control}} when control != :none ->
              Map.put(line_metadata, :_hyphenation_fragment_end, control)

            _ ->
              line_metadata
          end

        line_metadata =
          if Enum.any?(line_runs, &Map.has_key?(&1.style, :_range_state)) do
            # An anonymous Range line has no enclosing block flow identity.
            # Keep its artwork and line marker together so the source line's
            # margin/strut bounds govern one pagination decision.
            Map.put_new(line_metadata, :flow_id, {:inline_line, x, line_top})
          else
            line_metadata
          end

        # Empty atomic boxes use the bottom margin edge; Math and temporal flex
        # editors can also expose a fractional baseline. Preserve the shared depth
        # after rasterizing the line's top edge.
        line_metadata =
          if baseline_depth / @css_pixel_points !=
               Float.floor(baseline_depth / @css_pixel_points) and
               Enum.any?(line_runs, fn run ->
                 :maps.get(:_inline_strut_ascent, run, nil) == baseline_depth or
                   case :maps.get(:_split_inline_alignment, run, nil) do
                     shift when is_number(shift) and shift != 0 ->
                       shifted_depth =
                         case run do
                           %{_inline_baseline_depth: depth} ->
                             depth + Map.get(run.style, :margin, edges(0.0)).top + shift

                           _ ->
                             text_baseline_depth(run.style) + shift
                         end

                       shifted_depth == baseline_depth

                     _ ->
                       (Map.has_key?(run.style, :_math_box) or
                          :maps.get(:_inline_bottom_baseline, run, false) or
                          Map.has_key?(run.style, :_temporal_display) or
                          Map.has_key?(run.style, :_file_display)) and
                         Map.fetch!(run, :_inline_baseline_depth) +
                           Map.get(run.style, :margin, edges(0.0)).top == baseline_depth
                   end
               end) do
            Map.put(line_metadata, :baseline_snap_depth, baseline_depth)
          else
            line_metadata
          end

        plain_source_line? =
          match?([_, _ | _], line_runs) and
            Enum.all?(
              line_runs,
              &(Map.get(&1, :type) in [nil, :text, :inline_positioning_marker])
            ) and
            (Enum.all?(line_runs, &(Map.get(&1.style, :_text_decorations, []) != [])) or
               Enum.all?(line_runs, &(Map.get(&1.style, :text_shadow, []) != [])) or
               Enum.all?(line_runs, &(Map.get(&1.style, :text_emphasis_style, :none) != :none)) or
               Enum.any?(line_runs, fn run ->
                 shift = :maps.get(:_split_inline_alignment, run, 0.0)
                 is_number(shift) and shift != 0
               end))

        line_metadata =
          if plain_source_line? or
               Enum.any?(line_runs, fn run ->
                 :maps.get(:_initial_letter_paragraph, run, false) or
                   Map.has_key?(run, :bidi_characters) or
                   (is_binary(:maps.get(:text, run, nil)) and
                      NativeElixirPdfUtilities.Validators.TextShapingValidator.required?(
                        :maps.get(:font_face, run.style, %{}),
                        run.text
                      ))
               end),
             do: Map.put(line_metadata, :_text_line, make_ref()),
             else: line_metadata

        line_runs =
          NativeElixirPdfUtilities.HtmlToPdf.InlineBidi.position(
            line_runs,
            start_x,
            &inline_fragment_advance(&1, width)
          )

        decoration_origins =
          NativeElixirPdfUtilities.HtmlToPdf.TextDecoration.origins(
            line_runs,
            start_x,
            &inline_fragment_advance(&1, width)
          )

        line_metadata =
          if decoration_origins == %{},
            do: line_metadata,
            else: Map.put(line_metadata, :_decoration_origins, decoration_origins)

        {line_boxes, _next_x} =
          Enum.reduce(line_runs, {[], start_x}, fn run, {acc, current_x} ->
            current_x = Map.get(run, :_bidi_x, current_x)

            run_metadata =
              if :maps.get(:_static_position_block, run, false) do
                Map.put(
                  line_metadata,
                  :_static_position_offset,
                  {x - current_x, if(current_x > start_x, do: -current_line_height, else: 0.0)}
                )
              else
                line_metadata
              end

            run_boxes =
              inline_run_boxes(
                run,
                current_x + :maps.get(:_overflow_paint_offset, run, 0.0),
                line_top,
                baseline_y,
                width,
                run_metadata
              )

            {Enum.reverse(run_boxes, acc), current_x + inline_fragment_advance(run, width)}
          end)

        line_boxes =
          if line_runs == [] and Enum.any?(runs, &String.contains?(&1.text, "\n")) do
            [
              %{
                type: HtmlValidator.reserve_layout_box(:flow_marker),
                x: start_x,
                y: line_top - current_line_height,
                width: 0.0,
                height: current_line_height,
                role: :empty_line
              }
              |> Map.merge(line_metadata)
            ]
          else
            line_boxes
          end

        line_boxes =
          if Enum.any?(
               line_runs,
               &(Map.get(&1, :type) == :inline_image or Map.has_key?(&1.style, :_ruby_box))
             ) do
            marker =
              %{
                type: HtmlValidator.reserve_layout_box(:flow_marker),
                x: start_x,
                y: line_top - current_line_height,
                width: 0.0,
                height: current_line_height,
                role:
                  if(Enum.any?(line_runs, &Map.has_key?(&1.style, :_ruby_box)),
                    do: :ruby_line,
                    else: :inline_image_line
                  )
              }
              |> Map.merge(line_metadata)

            [marker | line_boxes]
          else
            line_boxes
          end

        line_boxes =
          if tab_paragraph? do
            forced_end? = Enum.any?(line_runs, &Map.get(&1, :_forced_line_end, false))

            Enum.map_reduce(line_boxes, forced_end?, fn box, forced_end? ->
              if box.type == :text do
                actual = Map.get(box, :_css_actual_text, box.text)
                actual = if forced_end?, do: actual <> "\n", else: actual
                {Map.put(box, :_css_actual_text, actual), false}
              else
                {box, forced_end?}
              end
            end)
            |> elem(0)
          else
            line_boxes
          end

        line_boxes =
          if Enum.any?(line_boxes, &Map.has_key?(&1, :_css_actual_text)) do
            Enum.map(
              line_boxes,
              &Map.put(&1, :_css_text_line, {start_x, line_top, current_line_height})
            )
          else
            line_boxes
          end

        line_boxes =
          if :maps.get(:split_inline_fragment, line_metadata, false) do
            marker =
              %{
                type: HtmlValidator.reserve_layout_box(:flow_marker),
                role: :inline_fragment_line,
                x: start_x,
                y: line_top - current_line_height,
                width: 0.0,
                height: current_line_height
              }
              |> Map.merge(line_metadata)

            [marker | line_boxes]
          else
            line_boxes
          end

        line_boxes = mark_inline_flow_baseline(line_boxes, line_runs, style, baseline_y)

        {line_boxes ++ boxes, consumed_height + current_line_height}
      end)

    boxes = Enum.reverse(boxes) |> position_inline_contexts(width) |> group_discretionary_text()
    height = inline_content_height(runs, {:measured, consumed_height}, style) + initial_raise

    if initial == nil do
      {boxes, height}
    else
      height =
        if NativeElixirPdfUtilities.Validators.CssDisplayValidator.independent?(style),
          do: max(height, initial.height),
          else: height

      marker = %{
        type: HtmlValidator.reserve_layout_box(:flow_marker),
        role: :initial_letter,
        _initial_letter_lines: initial.lines,
        _initial_letter_height: initial.height,
        _initial_exclusion_width: initial.exclusion_width,
        out_of_flow: true,
        x: x,
        y: original_y - initial.height,
        width: 0.0,
        height: initial.height
      }

      marker = Map.merge(marker, metadata)

      marker =
        if Map.has_key?(metadata, :flow_id),
          do: Map.put(marker, :fragment_id, {:line, metadata.flow_id, 0}),
          else: marker

      {[marker | boxes], height}
    end
  end

  defp group_discretionary_text(boxes) do
    {boxes, _} =
      Enum.map_reduce(boxes, %{}, fn box, offsets ->
        case box do
          %{_hyphenation_source: source, _hyphenation_range: {first, last}} ->
            previous = Map.get(offsets, source.id)

            gap =
              if previous != nil and previous <= first,
                do: binary_part(source.text, previous, first - previous),
                else: ""

            # Layout may remove hidden text. Only omitted whitespace between
            # surviving source ranges belongs in the next logical replacement.
            gap = if Regex.match?(~r/\A[ \t\r\n\f]*\z/u, gap), do: gap, else: ""
            actual = gap <> binary_part(source.text, first, last - first)
            {Map.put(box, :_css_actual_text, actual), Map.put(offsets, source.id, last)}

          _ ->
            {box, offsets}
        end
      end)

    boxes
    |> Enum.chunk_by(fn box ->
      if :maps.get(:type, box, nil) == :text or :maps.get(:role, box, nil) == :discretionary_text,
        do: :maps.get(:_css_text_line, box, nil),
        else: :other
    end)
    |> Enum.flat_map(fn chunk ->
      if Enum.any?(chunk, &Map.has_key?(&1, :_css_actual_text)) do
        first = hd(chunk)
        {_origin_x, top, height} = Map.fetch!(first, :_css_text_line)
        children = Enum.filter(chunk, &(Map.get(&1, :type) == :text))
        x = Enum.min(Enum.map(chunk, & &1.x))

        right =
          Enum.max(Enum.map(children, &(&1.x + Map.get(&1, :annotation_width, 0.0))), fn -> x end)

        bottom = top - height
        actual = Enum.map_join(chunk, &Map.get(&1, :_css_actual_text, Map.get(&1, :text, "")))

        targets =
          Enum.flat_map(chunk, fn box ->
            Enum.map(:maps.get(:html_targets, box, []), fn target ->
              %{target | dx: target.dx + box.x - x, dy: target.dy + box.y - bottom}
            end)
          end)

        group =
          first
          |> Map.drop([
            :text,
            :font,
            :font_face,
            :font_size,
            :letter_spacing,
            :word_spacing,
            :color,
            :annotation_width,
            :_css_actual_text,
            :_css_text_line,
            :link_url,
            :link_destination,
            :role
          ])
          |> Map.merge(%{
            type: HtmlValidator.reserve_layout_box(:glyph_group),
            actual_text: actual,
            x: x,
            y: bottom,
            width: right - x,
            height: height,
            html_targets: targets,
            boxes: Enum.map(children, &Map.drop(&1, [:_css_actual_text, :_css_text_line]))
          })

        [group]
      else
        Enum.map(chunk, &Map.delete(&1, :_css_text_line))
      end
    end)
  end

  # Measurement identities mark flow geometry without capturing an extra flag
  # in the ordinary line-rendering closure. Paint-only movement is excluded.
  defp mark_inline_flow_baseline(boxes, runs, style, baseline_y) do
    case style do
      %{_measure_inline_baseline: reference} when is_reference(reference) ->
        if reference == Process.get({__MODULE__, :baseline_measurement}) and
             (runs != [] or boxes != []) do
          case boxes do
            [] ->
              [
                %{
                  type: :baseline_measurement,
                  x: 0.0,
                  y: baseline_y,
                  width: 0.0,
                  height: 0.0,
                  _measured_baseline: baseline_y
                }
              ]

            boxes ->
              Enum.map(boxes, &Map.put(&1, :_measured_baseline, baseline_y))
          end
        else
          boxes
        end

      _ ->
        boxes
    end
  end

  # Ordinary CSS overflow uses the allocated padding box; native controls keep
  # their separately validated client/scrollbar viewport.
  defp clip_overflow_contents(boxes, style, clip, scrollport \\ nil) do
    boxes = NativeElixirPdfUtilities.HtmlToPdf.StickyGeometry.content(boxes, style, clip)

    cond do
      scrollport != nil ->
        client_clip = %{
          clip
          | width: scrollport.client_width,
            height: scrollport.client_height,
            y: clip.y + scrollport.viewport_height - scrollport.client_height
        }

        parts =
          case NativeElixirPdfUtilities.Validators.ScrollbarValidator.prepare(scrollport) do
            {:ok, parts} -> parts
            {:error, _} = error -> throw({:render_resource_limit, error})
          end

        artwork =
          parts
          |> NativeElixirPdfUtilities.HtmlToPdf.ScrollbarPainter.paint()
          |> shift_layout_boxes(clip.x, clip.y)
          |> Enum.map(&Map.put(&1, :snap_to_css_pixel_grid, true))

        # Chromium repaints a scrolling element's background in its client
        # layer after the border, before the clipped scrolling contents.
        background =
          if scrollport.vertical or scrollport.horizontal do
            style
            |> Map.merge(%{border_widths: edges(0.0), border_radius: 0.0})
            |> background_box(
              clip.x - style.border_widths.left,
              clip.y - style.border_widths.bottom,
              clip.width + style.border_widths.left + style.border_widths.right,
              clip.height + style.border_widths.top + style.border_widths.bottom
            )
            |> Enum.map(&Map.delete(&1, :paint_layer))
          else
            []
          end

        # Keep the clip in an overflow group so the writer rounds its origin
        # after positioned layout has placed the box on the printed page.
        scrolling_contents = %{
          type: HtmlValidator.reserve_layout_box(:drawing_group),
          role: :overflow_clip,
          css_scrollport: true,
          x: client_clip.x,
          y: client_clip.y,
          width: client_clip.width,
          height: client_clip.height,
          transform: {1, 0, 0, 1, 0, 0},
          clip: client_clip,
          boxes: background ++ boxes
        }

        background =
          if background == [], do: [], else: [%{scrolling_contents | boxes: background}]

        background ++
          NativeElixirPdfUtilities.HtmlToPdf.DrawingGeometry.clip_boxes(boxes, client_clip) ++
          artwork

      :maps.get(:form_kind, style, nil) not in [:text, :textarea, :select, :listbox] ->
        case NativeElixirPdfUtilities.HtmlToPdf.OverflowGeometry.clip(boxes, style, clip) do
          nil -> boxes
          clip -> NativeElixirPdfUtilities.HtmlToPdf.DrawingGeometry.clip_boxes(boxes, clip)
        end

      true ->
        boxes
    end
  end

  # Buttons center the entire in-flow label in the available content box.
  # Overflow stays start-aligned so the first line remains visible.
  defp button_content_offset(style, height, intrinsic_height) do
    if :maps.get(:form_kind, style, nil) in [:button, :input_button],
      do: max(height - intrinsic_height, 0.0) / 2,
      else: 0.0
  end

  defp center_button_contents(boxes, style, height, intrinsic_height) do
    offset = button_content_offset(style, height, intrinsic_height)
    if offset > 0, do: shift_layout_boxes(boxes, 0.0, -offset), else: boxes
  end

  # Block and atomic inline controls share one viewport. Offscreen artwork
  # must not enlarge a control's page allocation, while fields keep their value.
  defp clip_control_contents(boxes, style, clip) do
    if :maps.get(:form_kind, style, nil) in [:text, :textarea, :select, :listbox] do
      offset =
        NativeElixirPdfUtilities.Validators.HtmlFormValidator.initial_control_content_offset(
          style,
          clip.height
        )

      boxes = shift_layout_boxes(boxes, 0.0, -offset)
      source_rows = boxes
      # A number's invisible initial spin button still occupies its fixed
      # native 15px width in the inner editor. Keep it outside the text clip.
      {boxes, clip} =
        if Map.has_key?(style, :_number_state) do
          {boxes, %{clip | width: max(clip.width - 11.25, 0.0)}}
        else
          {boxes, clip}
        end

      {boxes, scrollbar_boxes} =
        if :maps.get(:form_kind, style, nil) == :listbox do
          id = style._select_state.id

          selected =
            Enum.filter(boxes, &(Map.get(&1, :initial_option_id) == id and not is_nil(id)))

          selected_bottom =
            Enum.reduce(selected, clip.y + clip.height, fn box, acc ->
              {_top, bottom} = PageGeometry.box_vertical_bounds(box)
              min(acc, bottom)
            end)

          bottom =
            Enum.reduce(boxes, clip.y, fn box, acc ->
              {_top, bottom} = PageGeometry.box_vertical_bounds(box)
              min(acc, bottom)
            end)

          padding = style.padding
          viewport_height = clip.height + padding.top + padding.bottom

          scroll_height =
            max(viewport_height, clip.y + clip.height + padding.top - bottom + padding.bottom)

          offset =
            min(
              # ScrollIntoView compares the option border box to the padding
              # scrollport, then ToRoundedVector2d rounds the CSS-pixel offset.
              round(max(clip.y - padding.bottom - selected_bottom, 0.0) / @css_pixel_points) *
                @css_pixel_points,
              max(scroll_height - viewport_height, 0.0)
            )

          geometry = %{
            vertical: true,
            horizontal: false,
            viewport_width: clip.width + padding.left + padding.right + 11.25,
            viewport_height: viewport_height,
            client_width: clip.width + padding.left + padding.right,
            client_height: viewport_height,
            scroll_width: clip.width + padding.left + padding.right,
            scroll_height: scroll_height,
            scroll_offset: %{x: 0.0, y: offset}
          }

          parts =
            case NativeElixirPdfUtilities.Validators.ScrollbarValidator.prepare(geometry) do
              {:ok, parts} -> parts
              {:error, _} = error -> throw({:render_resource_limit, error})
            end

          artwork = NativeElixirPdfUtilities.HtmlToPdf.ScrollbarPainter.paint(parts)
          artwork = shift_layout_boxes(artwork, clip.x - padding.left, clip.y - padding.bottom)
          # Blink supplies pixel-snapped scrollbar frames to the native theme.
          # Snap only after ordinary placement supplies final page coordinates.
          artwork =
            Enum.map(artwork, fn box ->
              box
              |> Map.put(:form_owner, :maps.get(:_form_owner, style, nil))
              |> Map.put(:snap_to_css_pixel_grid, true)
            end)

          {shift_layout_boxes(boxes, 0.0, offset), artwork}
        else
          {boxes, []}
        end

      # Chromium's rounded inner-border clip is separate from the client
      # overflow clip. Overflow controls deliberately bypass this rounded clip.
      padding_clip =
        if :maps.get(:form_kind, style, nil) == :listbox do
          padding = style.padding

          %{
            x: clip.x - padding.left,
            y: clip.y - padding.bottom,
            width: clip.width + padding.left + padding.right + 11.25,
            height: clip.height + padding.top + padding.bottom,
            border_radius:
              max(style.border_radius - Enum.max(Map.values(style.border_widths)), 0.0)
          }
        else
          nil
        end

      # OverflowClipRect contracts border outsets, then excludes the scrollbar.
      # Authored padding remains inside the scrolling client viewport.
      clip =
        if padding_clip do
          %{padding_clip | width: padding_clip.width - 11.25}
          |> Map.delete(:border_radius)
        else
          clip
        end

      client_background =
        if :maps.get(:form_kind, style, nil) == :listbox and style.background_color != nil and
             :maps.get(:background_image, style, nil) == nil and clip.width > 0 and
             clip.height > 0 do
          # A scroll container paints its field background in the scrolling
          # contents layer, inside the client clip, after the native border.
          client = clip

          [
            %{
              type: HtmlValidator.reserve_layout_box(:rect),
              x: client.x - style.border_widths.left,
              y: client.y - style.border_widths.bottom,
              width: client.width + style.border_widths.left + style.border_widths.right,
              height: client.height + style.border_widths.top + style.border_widths.bottom,
              clip: Map.put(client, :inner_clip, padding_clip),
              snap_to_css_pixel_grid: true,
              fill_color: style.background_color,
              stroke_color: nil,
              stroke_width: 0.0,
              border_radius: 0.0,
              form_owner: :maps.get(:_form_owner, style, nil)
            }
          ]
        else
          []
        end

      result =
        if clip.width > 0 and clip.height > 0 do
          client_background ++
            Enum.flat_map(boxes, fn box ->
              {top, bottom} = PageGeometry.box_vertical_bounds(box)

              if top > clip.y and bottom < clip.y + clip.height do
                clip = if padding_clip, do: Map.put(clip, :inner_clip, padding_clip), else: clip
                [box |> Map.put(:clip, clip) |> Map.put(:out_of_flow, true)]
              else
                []
              end
            end) ++ scrollbar_boxes
        else
          []
        end

      if :maps.get(:form_kind, style, nil) == :listbox and result != [] do
        model =
          NativeElixirPdfUtilities.Validators.ListBoxAppearanceValidator.capture(
            source_rows,
            style,
            clip
          )

        [first | rest] = result
        [Map.put(first, :listbox_rows, model) | rest]
      else
        result
      end
    else
      boxes
    end
  end

  defp inline_run_boxes(run, x, line_top, baseline_y, width, metadata) do
    boxes =
      if :maps.get(:type, run, nil) == :inline_block do
        LineClamp.separate(fn ->
          {:ok, boxes, _} =
            LineClamp.layout(
              run.style,
              fn ->
                {:ok, do_inline_run_boxes(run, x, line_top, baseline_y, width, metadata), 0.0}
              end,
              discard_region(run.style, baseline_y + Map.fetch!(run, :_inline_baseline_depth))
            )

          boxes
        end)
      else
        do_inline_run_boxes(run, x, line_top, baseline_y, width, metadata)
      end

    case run do
      %{reading_path: path} ->
        Enum.map(boxes, &Map.update(&1, :reading_path, path, fn nested -> path ++ nested end))

      _ ->
        boxes
    end
  end

  defp do_inline_run_boxes(run, x, line_top, baseline_y, width, metadata) do
    shift =
      case :maps.get(:_split_inline_alignment, run, 0.0) do
        {:top, depth, _height} ->
          line_top - depth - baseline_y

        {:bottom, depth, height} ->
          line_top - metadata.line_box_height + height - depth - baseline_y

        {:center, depth, height} ->
          line_top - metadata.line_box_height / 2 + height / 2 - depth - baseline_y

        shift ->
          shift
      end

    baseline_y = baseline_y + shift

    metadata =
      if shift == 0,
        do: metadata,
        else: Map.update!(metadata, :line_baseline_depth, &(&1 - shift))

    metadata =
      if shift == 0 do
        metadata
      else
        # Preserve the line's fractional baseline before adding a nested shift.
        depth = :maps.get(:baseline_snap_depth, metadata, 0.0) - shift

        Map.put(
          metadata,
          :baseline_snap_depth,
          depth - Float.floor(depth / @css_pixel_points) * @css_pixel_points
        )
      end

    boxes =
      case run do
        %{type: :inline_block, _initial_letter_box: initial} ->
          shift = initial.baseline_shift
          initial_metadata = Map.update!(metadata, :line_baseline_depth, &(&1 - shift))

          text =
            initial.pieces
            |> Enum.flat_map_reduce(x + initial.inset, fn piece, cursor ->
              advance = inline_run_width(piece, width)

              pieces =
                inline_run_boxes(
                  Map.delete(piece, :_split_inline_alignment),
                  cursor,
                  line_top,
                  baseline_y + shift,
                  width,
                  initial_metadata
                )

              {pieces, cursor + advance}
            end)
            |> elem(0)

          border = initial.border_box

          background_box(
            initial.style,
            x + border.x,
            baseline_y + border.y,
            border.width,
            border.height
          )
          |> Enum.map(&Map.merge(&1, metadata))
          |> Kernel.++(text)

        %{type: :inline_block, style: %{_writing_box: measured} = style} ->
          baseline =
            case :maps.get(:vertical_align, style, :baseline) do
              :top ->
                line_top - measured.ascent

              :bottom ->
                line_top - metadata.line_box_height + measured.descent

              :center ->
                line_top - metadata.line_box_height / 2 +
                  (measured.descent - measured.ascent) / 2

              _ ->
                baseline_y
            end

          measured.boxes
          |> shift_layout_boxes(x, baseline)
          |> Enum.map(&Map.merge(&1, metadata))

        %{type: :inline_block, style: %{_ruby_box: measured}} ->
          shifted = shift_layout_boxes(measured.boxes, x, baseline_y)

          Enum.zip(measured.boxes, shifted)
          |> Enum.map(fn {local, box} ->
            metadata =
              if box.type == :text and Map.has_key?(metadata, :line_baseline_depth),
                do: Map.update!(metadata, :line_baseline_depth, &(&1 - local.y)),
                else: metadata

            Map.merge(box, metadata)
          end)
          |> inherit_inline_positioning_contexts(:maps.get(:inline_positioning_contexts, run, []))

        %{type: :inline_block, style: %{_math_box: measured} = style} ->
          group = make_ref()

          {background_items, glyph_items} =
            Enum.split_with(measured.drawing_items, &(&1.kind == :background))

          background =
            background_box(
              style,
              x,
              baseline_y - measured.descent,
              measured.width,
              measured.ascent + measured.descent
            )

          backgrounds =
            Enum.flat_map(background_items, fn item ->
              region = %{
                x: x + item.x,
                y: baseline_y + item.y,
                width: item.width,
                height: item.height
              }

              item.style
              |> background_box(region.x, region.y, region.width, region.height)
              |> attach_math_link(item.style, region)
            end)

          native? = Enum.any?(glyph_items, &(&1.kind == :native))
          logical_anchor? = native? or not Enum.any?(glyph_items, &(&1.kind == :glyph))

          glyphs =
            Enum.flat_map(glyph_items, fn glyph ->
              cond do
                glyph.kind == :native ->
                  shift_layout_boxes([glyph.box], x + glyph.x, baseline_y + glyph.y)
                  |> Enum.map(fn box ->
                    box =
                      if :maps.get(:_css_hidden_artwork, box, false),
                        do:
                          NativeElixirPdfUtilities.HtmlToPdf.Visibility.mark(box, %{
                            visibility: :hidden
                          }),
                        else: box

                    Map.put(box, :_math_native_paint, true)
                  end)

                glyph.kind == :logical ->
                  if logical_anchor? do
                    # A space supplies an extraction anchor without ink or flow width.
                    [
                      %{
                        type: HtmlValidator.reserve_layout_box(:glyph_group),
                        actual_text: glyph.actual_text,
                        x: x + glyph.x,
                        y: baseline_y + glyph.y,
                        width: 0.0,
                        height: 0.0,
                        boxes: [
                          %{
                            type: HtmlValidator.reserve_layout_box(:text),
                            text: " ",
                            font: Font.pdf_name(style.font_face),
                            font_face: style.font_face,
                            font_size: style.font_size,
                            color: style.color,
                            x: x + glyph.x,
                            y: baseline_y + glyph.y,
                            width: 0.0
                          }
                        ]
                      }
                    ]
                  else
                    []
                  end

                true ->
                  [
                    %{
                      type: HtmlValidator.reserve_layout_box(:text),
                      text: glyph.text,
                      math_source_fragments: :maps.get(:source_fragments, glyph, []),
                      displayed_unicode: :maps.get(:displayed_unicode, glyph, nil),
                      glyph_ids: [glyph.glyph_id],
                      x: x + glyph.x,
                      y: baseline_y + glyph.y,
                      width: glyph.width,
                      height: glyph.height,
                      font: Font.pdf_name(glyph.font_face),
                      font_face: glyph.font_face,
                      font_size: glyph.font_size,
                      color: glyph.color,
                      snap_to_css_pixel_grid: false,
                      css_source_positioned: true,
                      _math_group:
                        if(native?, do: Map.fetch!(glyph, :logical_group), else: group),
                      _math_actual_text:
                        if(native?,
                          do: Map.fetch!(glyph, :logical_text),
                          else: measured.actual_text
                        )
                    }
                  ]
              end
            end)

          decorations =
            NativeElixirPdfUtilities.HtmlToPdf.TextDecoration.boxes(
              %{
                x: x,
                y: baseline_y,
                font_size: style.font_size,
                annotation_width: measured.width
              },
              style,
              metadata
            )

          link_region = %{
            x: x,
            y: baseline_y - measured.descent,
            width: measured.width,
            height: measured.ascent + measured.descent
          }

          paint_marker =
            if Map.has_key?(metadata, :flow_id) do
              case NativeElixirPdfUtilities.Validators.MathPaintValidator.prepare_geometry(
                     measured
                   )
                   |> layout_value() do
                nil ->
                  []

                {left, bottom, right, top} ->
                  [
                    %{
                      type: HtmlValidator.reserve_layout_box(:flow_marker),
                      role: :math_paint,
                      x: x + left,
                      y: baseline_y + bottom,
                      width: 0.0,
                      height: top - bottom,
                      math_paint_width: right - left
                    }
                  ]
              end
            else
              []
            end

          boxes =
            attach_math_link(
              background ++ backgrounds ++ glyphs ++ decorations ++ paint_marker,
              style,
              link_region
            )

          Enum.map(boxes, fn box ->
            inherited =
              if :maps.get(:_math_native_paint, box, false),
                do:
                  Map.drop(metadata, [
                    :line_baseline_depth,
                    :line_box_height,
                    :baseline_snap_depth
                  ]),
                else: metadata

            inherited =
              if box.type == :text and not :maps.get(:_math_native_paint, box, false) and
                   Map.has_key?(inherited, :line_baseline_depth),
                 do: Map.update!(inherited, :line_baseline_depth, &(&1 - (box.y - baseline_y))),
                 else: inherited

            box |> Map.delete(:_math_native_paint) |> Map.merge(inherited)
          end)
          |> then(&attach_html_target(style, &1, x, baseline_y + measured.ascent))

        %{type: :inline_image, style: style} ->
          margin = Map.get(style, :margin, edges(0.0))
          padding = Map.get(style, :padding, edges(0.0))
          border = Map.get(style, :border_widths, edges(0.0))
          content_width = run._inline_content_width
          content_height = run._inline_content_height
          box_width = content_width + horizontal_box_size(style)
          box_height = content_height + vertical_box_size(style)
          box_x = x + margin.left

          box_top =
            case :maps.get(:vertical_align, style, :baseline) do
              :top ->
                line_top - margin.top

              :bottom ->
                line_top - metadata.line_box_height + box_height + margin.bottom

              :center ->
                line_top - metadata.line_box_height / 2 +
                  (box_height + margin.bottom - margin.top) / 2

              _ ->
                baseline_y + run._inline_baseline_depth
            end

          background = background_box(style, box_x, box_top - box_height, box_width, box_height)

          images =
            fitted_image_boxes(
              style,
              box_x + border.left + padding.left,
              box_top - border.top - padding.top - content_height,
              content_width,
              content_height,
              :maps.get(:image, style, :deferred)
            )

          (background ++ images)
          |> Enum.map(fn box ->
            box = Map.merge(box, metadata)

            box =
              if (box.type == :image or :maps.get(:role, box, nil) == :responsive_image) and
                   (:maps.get(:link_url, style, nil) != nil or
                      :maps.get(:link_destination, style, nil) != nil) do
                box
                |> Map.merge(Map.take(style, [:link_url, :link_destination]))
                |> Map.put(:link_rect, %{
                  x: box_x,
                  y: box_top - box_height,
                  width: box_width,
                  height: box_height
                })
              else
                box
              end

            case :maps.get(:inline_positioning_contexts, run, nil) do
              nil -> box
              contexts -> Map.put(box, :inline_positioning_contexts, contexts)
            end
          end)
          |> then(&attach_html_target(style, &1, box_x, box_top))
          |> then(
            &mark_box_geometry(style, &1, %{
              x: box_x,
              top: box_top,
              width: box_width,
              height: box_height
            })
          )
          |> relatively_shifted_boxes(style, x, box_top, width, box_top - box_height)

        %{type: :inline_block, style: %{svg_scene: _} = style} ->
          margin = Map.get(style, :margin, edges(0.0))
          content_width = Map.fetch!(run, :_inline_content_width)
          content_height = Map.fetch!(run, :_inline_content_height)
          box_top = baseline_y + Map.fetch!(run, :_inline_baseline_depth)

          svg_drawing_boxes(style, x + margin.left, box_top, content_width, content_height)
          |> Enum.map(&Map.merge(&1, metadata))
          |> then(&attach_html_target(style, &1, x + margin.left, box_top))

        %{type: :inline_block, style: %{display: display} = style, children: children}
        when display in [:inline_flex, :inline_grid, :inline_table] ->
          content_width = inline_block_content_width(run, width)

          style =
            Map.put(
              style,
              :width,
              declared_size_for_border_box(
                style,
                :width,
                content_width + horizontal_box_size(style)
              )
            )

          {:ok, boxes, _next_y} =
            layout_block(
              %{type: :element, style: style, children: children},
              x,
              baseline_y + Map.fetch!(run, :_inline_baseline_depth),
              inline_run_width(run, width)
            )
            |> layout_value()

          Enum.map(boxes, &Map.merge(&1, metadata))

        %{type: :inline_block, style: %{_fieldset: true} = style, children: children} ->
          top = baseline_y + Map.fetch!(run, :_inline_baseline_depth)
          style = Map.put(style, :width, inline_block_content_width(run, width))

          case layout_block(
                 %{type: :element, style: style, children: children},
                 x,
                 top,
                 inline_run_width(run, width)
               ) do
            {:ok, boxes, _} -> Enum.map(boxes, &Map.merge(&1, metadata))
            {:error, _} -> [%{type: :layout_error}]
          end

        %{type: :inline_block, style: style} ->
          margin = Map.get(style, :margin, edges(0.0))
          padding = Map.get(style, :padding, edges(0.0))
          border_widths = Map.get(style, :border_widths, edges(0.0))
          content_width = inline_block_content_width(run, width)
          content_height = run._inline_content_height
          box_width = content_width + horizontal_box_size(style)
          box_height = content_height + vertical_box_size(style)

          box_top =
            case :maps.get(:vertical_align, style, :baseline) do
              :top ->
                line_top - margin.top

              :bottom ->
                line_top - metadata.line_box_height + box_height + margin.bottom

              :center ->
                line_top - metadata.line_box_height / 2 +
                  (box_height + margin.bottom - margin.top) / 2

              _ ->
                baseline_y + Map.fetch!(run, :_inline_baseline_depth)
            end

          box_x = x + margin.left

          content_width = editor_client_width(style, content_width)

          content_x = box_x + border_widths.left + padding.left
          content_top = box_top - border_widths.top - padding.top

          background =
            style
            |> background_box(box_x, box_top - box_height, box_width, box_height)
            |> Enum.map(&Map.merge(&1, metadata))

          {content_boxes, intrinsic_height} =
            HtmlTableValidator.with_layout_context(:surface, fn ->
              case run do
                %{style: %{embedded_document: surface}} ->
                  case layout_embedded_document(
                         surface,
                         content_x,
                         content_top,
                         content_width,
                         content_height,
                         metadata,
                         style
                       ) do
                    {:ok, groups, height} ->
                      {groups, height}

                    {:error, {_reason, _diagnostic}} = error ->
                      throw({:render_resource_limit, error})
                  end

                %{runs: child_runs} ->
                  inline_text_boxes(
                    child_runs,
                    style,
                    content_x,
                    content_top,
                    content_width,
                    metadata,
                    Map.fetch!(run, :_inline_lines)
                  )

                %{children: children} ->
                  {:ok, boxes, height} =
                    layout_block_content(
                      children,
                      style,
                      content_x,
                      content_top,
                      content_width,
                      metadata
                    )
                    |> layout_value()

                  {boxes, height}
              end
            end)

          content_boxes =
            center_button_contents(content_boxes, style, content_height, intrinsic_height)

          content_boxes =
            clip_control_contents(content_boxes, style, %{
              x: content_x,
              y: content_top - content_height,
              width: content_width,
              height: content_height
            })

          content_boxes =
            clip_overflow_contents(content_boxes, style, %{
              x: content_x - padding.left,
              y: content_top - content_height - padding.bottom,
              width: content_width + padding.left + padding.right,
              height: content_height + padding.top + padding.bottom
            })

          boxes = background ++ content_boxes

          boxes =
            if Map.has_key?(style, :_range_state) do
              # Range has no inner text box. Retain its source line's margin and
              # strut bounds when Pagination moves the atomic line to a new page.
              marker =
                %{
                  type: HtmlValidator.reserve_layout_box(:flow_marker),
                  x: box_x,
                  y: line_top - metadata.line_box_height,
                  width: 0.0,
                  height: metadata.line_box_height
                }
                |> Map.merge(metadata)

              boxes ++ [marker]
            else
              boxes
            end

          boxes = attach_html_target(style, boxes, box_x, box_top)

          boxes =
            mark_box_geometry(style, boxes, %{
              x: box_x,
              top: box_top,
              width: box_width,
              height: box_height
            })

          boxes =
            if :maps.get(:_atomic_table_flow, style, false) do
              # Keep child line metrics and table identities, while the existing
              # outer line owns the atomic flow group and its full allocation.
              flow =
                Map.drop(metadata, [:line_box_height, :line_baseline_depth, :baseline_snap_depth])

              marker =
                %{
                  type: HtmlValidator.reserve_layout_box(:flow_marker),
                  x: x,
                  y: line_top - metadata.line_box_height,
                  width: 0.0,
                  height: metadata.line_box_height,
                  role: :atomic_table_line
                }
                |> Map.merge(metadata)

              [marker | tag_atomic_boxes(boxes, flow)]
            else
              boxes
            end

          case :maps.get(:inline_positioning_contexts, run, []) do
            [] ->
              boxes

            contexts ->
              marker = %{
                type: :inline_positioning_marker,
                x: box_x,
                y: box_top - box_height,
                width: box_width,
                height: box_height,
                inline_positioning_contexts: contexts
              }

              [marker | inherit_inline_positioning_contexts(boxes, contexts)]
          end

        %{type: :soft_break} ->
          box =
            %{
              type: HtmlValidator.reserve_layout_box(:flow_marker),
              x: x,
              y: line_top - metadata.line_box_height,
              width: 0.0,
              height: metadata.line_box_height,
              role: :soft_break
            }
            |> Map.merge(metadata)

          case :maps.get(:inline_positioning_contexts, run, nil) do
            nil -> [box]
            contexts -> [Map.put(box, :inline_positioning_contexts, contexts)]
          end

        %{type: :inline_positioning_marker, style: style} ->
          line_height = min(Map.fetch!(style, :line_height), metadata.line_box_height)

          [
            %{
              type: :inline_positioning_marker,
              x: x,
              y: line_top - line_height,
              width: :maps.get(:_inline_padding_width, run, 0.0),
              height: line_height,
              inline_positioning_contexts: Map.fetch!(run, :inline_positioning_contexts)
            }
            |> Map.merge(Map.take(run, [:_static_position_anchor]))
            |> Map.merge(metadata)
          ]

        _ ->
          box = run |> text_box(x, baseline_y, width) |> Map.merge(metadata)

          boxes =
            if box.text == "" and Map.has_key?(box, :_css_actual_text) do
              [
                box
                |> Map.drop([
                  :text,
                  :font,
                  :font_face,
                  :font_size,
                  :letter_spacing,
                  :word_spacing,
                  :color,
                  :annotation_width,
                  :link_url,
                  :link_destination
                ])
                |> Map.merge(%{
                  type: HtmlValidator.reserve_layout_box(:flow_marker),
                  role: :discretionary_text,
                  width: 0.0,
                  y: line_top - metadata.line_box_height,
                  height: metadata.line_box_height
                })
              ]
            else
              decorations =
                NativeElixirPdfUtilities.HtmlToPdf.TextDecoration.boxes(box, run.style, metadata)

              NativeElixirPdfUtilities.HtmlToPdf.TextShadow.boxes(
                box,
                run.style,
                decorations,
                metadata
              ) ++
                decorations ++
                NativeElixirPdfUtilities.HtmlToPdf.TextEmphasis.boxes(box, run.style, metadata) ++
                [box]
            end

          case :maps.get(:inline_positioning_contexts, run, []) do
            [] -> boxes
            contexts -> Enum.map(boxes, &Map.put(&1, :inline_positioning_contexts, contexts))
          end
      end

    boxes =
      case Map.get(run, :publishing_targets, []) do
        [] ->
          boxes

        ids ->
          Enum.map(boxes, &Map.update(&1, :publishing_targets, ids, fn old -> old ++ ids end))
      end

    boxes =
      case :maps.get(:html_target_ids, run, []) do
        [] ->
          boxes

        identities ->
          top = line_top

          Enum.map(boxes, fn box ->
            targets = Enum.map(identities, &%{identity: &1, dx: 0.0, dy: top - box.y})
            Map.update(box, :html_targets, targets, &(targets ++ &1))
          end)
      end

    boxes =
      case :maps.get(:inline_backgrounds, run, nil) do
        nil ->
          boxes

        backgrounds ->
          fragment_width = inline_fragment_advance(run, width)

          backgrounds =
            Enum.flat_map(backgrounds, fn background ->
              height = background.ascent + background.descent

              paint_width = fragment_width - background.margin_width

              paint_x =
                x + if(background.margin_side == :left, do: background.margin_width, else: 0.0)

              y = baseline_y - background.descent

              context_marker =
                case background.inline_context_id do
                  nil ->
                    []

                  id ->
                    [
                      %{
                        type: HtmlValidator.reserve_layout_box(:flow_marker),
                        role: :inline_context_fragment,
                        inline_context_id: id,
                        x: paint_x,
                        y: y,
                        width: max(paint_width, 0.0),
                        height: height,
                        out_of_flow: true
                      }
                      |> Map.merge(metadata)
                      |> Map.put(:out_of_flow, true)
                    ]
                end

              if paint_width > 0 and height > 0 do
                paint =
                  if :maps.get(:background_image, background.style, nil) == nil and
                       not Map.has_key?(background.style, :background_images) and
                       Map.get(background.style, :border_image_source) == nil and
                       not NativeElixirPdfUtilities.HtmlToPdf.CssBoxPaint.present?(
                         background.style
                       ) and
                       not (Map.get(background.style, :border_radius, 0.0) == 0 and
                              Map.has_key?(background.style, :border_radii)) do
                    background_box(background.style, paint_x, y, paint_width, height)
                  else
                    source = %{
                      id: background.id,
                      fragment: make_ref(),
                      style: background.source_style
                    }

                    [
                      %{
                        type: HtmlValidator.reserve_layout_box(:rect),
                        x: paint_x,
                        y: y,
                        width: paint_width,
                        height: height,
                        fill_color: {0, 0, 0},
                        stroke_color: nil,
                        stroke_width: 0.0,
                        border_radius: 0.0,
                        _stacking_background_order:
                          :maps.get(:_stacking_order, background.style, nil),
                        inline_background_image: source
                      }
                    ]
                  end

                context_marker ++
                  (paint
                   |> Enum.map(fn box ->
                     box
                     |> Map.put(:role, :inline_background)
                     |> Map.merge(metadata)
                     |> Map.put(:out_of_flow, true)
                   end))
              else
                context_marker
              end
            end)

          backgrounds =
            case :maps.get(:inline_positioning_contexts, run, nil) do
              nil ->
                backgrounds

              contexts ->
                Enum.map(backgrounds, &Map.put(&1, :inline_positioning_contexts, contexts))
            end

          backgrounds ++ boxes
      end

    boxes =
      case run do
        %{type: type, style: style} when type in [:inline_block, :inline_image] ->
          measured = :maps.get(:_math_box, style, nil) || :maps.get(:_ruby_box, style, nil)

          # Math and ruby use their prepared atomic geometry. Ordinary images
          # and inline blocks already mark their border box above; SVG owns
          # its source transform inside the converted image.
          boxes =
            if measured != nil and CssTransformValidator.transformed?(style) and
                 not Enum.any?(boxes, &(Map.get(&1, :css_transform_border_box) != nil)) do
              margin = Map.get(style, :margin, edges(0.0))

              mark_box_geometry(style, boxes, %{
                x: x + margin.left,
                top: baseline_y + measured.ascent,
                width: measured.width,
                height: measured.ascent + measured.descent
              })
            else
              boxes
            end

          boxes = CssTransformValidator.attach_scope(style, boxes) |> layout_value()
          boxes

        _ ->
          boxes
      end

    boxes = inherit_split_inline_contexts(boxes, :maps.get(:split_inline_contexts, run, []))

    boxes =
      if :maps.get(:split_inline_text, run, false),
        do: Enum.map(boxes, &Map.put(&1, :split_inline_text, true)),
        else: boxes

    case run do
      %{outline_anchor: anchor} -> attach_outline_anchor(%{outline_anchor: anchor}, boxes)
      _ -> boxes
    end
  end

  # An enclosing link uses the validated annotation surface of the actual
  # measured equation. Glyph/native paint and source identities stay intact.
  defp attach_math_link(boxes, style, region) do
    if (:maps.get(:link_url, style, nil) != nil or :maps.get(:link_destination, style, nil) != nil) and
         region.width > 0 and region.height > 0 do
      annotation =
        region
        |> Map.put(:type, HtmlValidator.reserve_layout_box(:link_region))
        |> Map.merge(Map.take(style, [:link_url, :link_destination]))
        |> NativeElixirPdfUtilities.HtmlToPdf.Visibility.mark(style)

      boxes ++ [annotation]
    else
      boxes
    end
  end

  defp position_inline_contexts(boxes, available_width) do
    contexts =
      boxes
      |> Enum.flat_map(fn box ->
        box
        |> Map.get(:inline_positioning_contexts, [])
        |> Enum.with_index()
      end)
      |> Enum.reduce(%{}, fn {context, depth}, acc ->
        Map.update(acc, context.id, {context, depth}, fn {existing, existing_depth} ->
          {existing, max(existing_depth, depth)}
        end)
      end)
      |> Map.values()
      |> Enum.sort_by(fn {_context, depth} -> -depth end)

    boxes =
      Enum.reduce(contexts, boxes, fn {context, _depth}, acc ->
        position_inline_context(acc, context, available_width)
      end)

    boxes
    |> Enum.flat_map(fn box ->
      case box do
        %{type: :inline_positioning_marker, _static_position_anchor: _anchor} ->
          {dx, dy} = Map.get(box, :_static_position_offset, {0.0, 0.0})

          [
            box
            |> Map.put(:type, HtmlValidator.reserve_layout_box(:flow_marker))
            |> Map.put(:x, box.x + dx)
            |> Map.put(:y, box.y + box.height + dy)
            |> Map.delete(:_static_position_offset)
            |> Map.put(:out_of_flow, true)
            |> Map.put(:height, 0.0)
            |> Map.put(:width, 0.0)
          ]

        %{type: :inline_positioning_marker, html_targets: _targets} ->
          [
            box
            |> Map.put(:type, HtmlValidator.reserve_layout_box(:flow_marker))
            |> Map.put(:width, 0.0)
          ]

        %{type: :inline_positioning_marker} ->
          []

        box ->
          [box]
      end
    end)
    |> Enum.map(&Map.delete(&1, :inline_positioning_contexts))
  end

  defp position_inline_context(boxes, context, available_width) do
    [_member | _members] =
      member_indexes =
      boxes
      |> Enum.with_index()
      |> Enum.filter(fn {box, _index} -> inline_positioning_member?(box, context.id) end)

    first_index = member_indexes |> List.first() |> elem(1)
    last_index = member_indexes |> List.last() |> elem(1)
    member_boxes = Enum.map(member_indexes, &elem(&1, 0))

    fragment_boxes =
      if :maps.get(:split_inline, context, false),
        do: Enum.filter(member_boxes, &(Map.get(&1, :inline_context_id) == context.id)),
        else: []

    containing_block =
      case fragment_boxes do
        [] ->
          inline_positioning_containing_block(member_boxes)

        [first | _] ->
          last = List.last(fragment_boxes)

          %{
            x: first.x,
            top: first.y + first.height,
            width: max(last.x + last.width - first.x, 0.0),
            height: max(first.y + first.height - last.y, 0.0)
          }
      end

    containing_block =
      if :maps.get(:split_inline, context, false) do
        border = Map.get(context.style, :border_widths, edges(0.0))

        %{
          containing_block
          | x: containing_block.x + border.left,
            top: containing_block.top - border.top,
            width: max(containing_block.width - border.left - border.right, 0.0),
            height: max(containing_block.height - border.top - border.bottom, 0.0)
        }
      else
        containing_block
      end

    containing_block =
      containing_block
      |> Map.put(:direction, :maps.get(:direction, context.style, :ltr))
      |> Map.put(:writing_mode, :maps.get(:writing_mode, context.style, :horizontal_tb))

    case positioned_child_boxes(context.positioned_children, containing_block, member_boxes) do
      {:ok, positioned_boxes} ->
        ancestors = inline_positioning_ancestors(member_boxes, context.id)

        {boxes, positioned_boxes} =
          if :maps.get(:split_inline, context, false) and positioned_boxes != [] do
            {anchor, index} =
              Enum.find(member_indexes, fn {box, _} ->
                :maps.get(:inline_context_id, box, nil) == context.id
              end) || hd(member_indexes)

            boxes =
              List.update_at(
                boxes,
                index,
                &Map.put(&1, :inline_fragment_anchors, [context.id])
              )

            positioned =
              Enum.map(positioned_boxes, fn entry ->
                %{
                  entry
                  | boxes:
                      Enum.map(
                        entry.boxes,
                        &Map.put(&1, :inline_positioned_anchor, %{
                          id: context.id,
                          source_y: anchor.y
                        })
                      )
                }
              end)

            {boxes, positioned}
          else
            {boxes, positioned_boxes}
          end

        positioned_boxes =
          Enum.map(positioned_boxes, fn entry ->
            %{entry | boxes: inherit_inline_positioning_contexts(entry.boxes, ancestors)}
          end)

        segment_length = last_index - first_index + 1

        positioned_segment =
          boxes
          |> Enum.slice(first_index, segment_length)
          |> stack_positioned_boxes(
            positioned_boxes,
            is_integer(:maps.get(:z_index, context.style, nil))
          )
          |> shift_positioned_inline(
            context.style,
            available_width,
            :maps.get(:_containing_height, context.style, nil)
          )
          |> NativeElixirPdfUtilities.HtmlToPdf.Stacking.attach(context.style)

        positioned_segment =
          if :maps.get(:position, context.style, nil) == :sticky,
            do:
              NativeElixirPdfUtilities.HtmlToPdf.StickyGeometry.attach(
                positioned_segment,
                context.style,
                inline_positioning_containing_block(member_boxes)
              ),
            else: positioned_segment

        Enum.take(boxes, first_index) ++
          positioned_segment ++ Enum.drop(boxes, last_index + 1)

      {:error, _reason} ->
        boxes ++ [%{type: :layout_error}]
    end
  end

  defp inline_positioning_member?(box, context_id) do
    box
    |> Map.get(:inline_positioning_contexts, [])
    |> Enum.any?(&(&1.id == context_id))
  end

  defp inline_positioning_containing_block(boxes) do
    {left, right, top, bottom} =
      Enum.reduce(boxes, {nil, nil, nil, nil}, fn box, {left, right, top, bottom} ->
        {box_left, box_right, box_top, box_bottom} = inline_positioning_bounds(box)

        {
          if(is_number(left), do: min(left, box_left), else: box_left),
          if(is_number(right), do: max(right, box_right), else: box_right),
          if(is_number(top), do: max(top, box_top), else: box_top),
          if(is_number(bottom), do: min(bottom, box_bottom), else: box_bottom)
        }
      end)

    %{x: left, top: top, width: max(right - left, 0.0), height: max(top - bottom, 0.0)}
  end

  defp inline_positioning_bounds(box) do
    right =
      case box do
        %{type: :text, annotation_width: width} -> box.x + width
        box -> box.x + Map.fetch!(box, :width)
      end

    {top, bottom} =
      case box do
        %{type: :inline_positioning_marker, y: y, height: height} -> {y + height, y}
        _ -> PageGeometry.box_vertical_bounds(box)
      end

    {box.x, right, top, bottom}
  end

  defp inline_positioning_ancestors([box | _boxes], context_id) do
    box
    |> Map.get(:inline_positioning_contexts, [])
    |> Enum.take_while(&(&1.id != context_id))
  end

  defp inherit_inline_positioning_contexts(boxes, contexts) do
    case contexts do
      [] ->
        boxes

      contexts ->
        Enum.map(boxes, fn box ->
          inherited = contexts ++ :maps.get(:inline_positioning_contexts, box, [])
          Map.put(box, :inline_positioning_contexts, inherited)
        end)
    end
  end

  defp with_containing_axes(style, parent) do
    case {style, parent} do
      {style, parent}
      when not is_map_key(style, :direction) and not is_map_key(style, :writing_mode) and
             not is_map_key(style, :_containing_direction) and
             not is_map_key(style, :_containing_writing_mode) and
             not is_map_key(parent, :direction) and not is_map_key(parent, :writing_mode) and
             not is_map_key(parent, :_containing_direction) ->
        style

      _ ->
        inline? = :maps.get(:display, parent, nil) == :inline

        direction =
          if inline?,
            do: Map.get(parent, :_containing_direction, :maps.get(:direction, parent, :ltr)),
            else: :maps.get(:direction, parent, :ltr)

        mode =
          if inline?,
            do:
              Map.get(
                parent,
                :_containing_writing_mode,
                :maps.get(:writing_mode, parent, :horizontal_tb)
              ),
            else: :maps.get(:writing_mode, parent, :horizontal_tb)

        style
        |> Map.put(:_containing_direction, direction)
        |> Map.put(:_containing_writing_mode, mode)
    end
  end

  defp relative_translation(style, available_width, containing_height) do
    offsets = Map.get(style, :offsets, edges(:auto))
    left = resolved_offset(offsets.left, available_width)
    right = resolved_offset(offsets.right, available_width)
    top = resolved_offset(offsets.top, containing_height)
    bottom = resolved_offset(offsets.bottom, containing_height)

    axes =
      NativeElixirPdfUtilities.Validators.CssLogicalValidator.axes(%{
        direction: Map.get(style, :_containing_direction, :maps.get(:direction, style, :ltr)),
        writing_mode:
          Map.get(
            style,
            :_containing_writing_mode,
            :maps.get(:writing_mode, style, :horizontal_tb)
          )
      })

    horizontal_start =
      if axes.inline_size == :width, do: axes.inline_start, else: axes.block_start

    vertical_start = if axes.inline_size == :height, do: axes.inline_start, else: axes.block_start

    dx =
      cond do
        is_number(left) and is_number(right) and horizontal_start == :right -> -right
        is_number(left) -> left
        is_number(right) -> -right
        true -> 0.0
      end

    dy =
      cond do
        is_number(top) and is_number(bottom) and vertical_start == :bottom -> bottom
        is_number(top) -> -top
        is_number(bottom) -> bottom
        true -> 0.0
      end

    {dx, dy}
  end

  defp shift_positioned_inline(boxes, style, available_width, containing_height) do
    if :maps.get(:position, style, :static) in [:static, :sticky] do
      boxes
    else
      {delta_x, delta_y} = relative_translation(style, available_width, containing_height)

      boxes =
        Enum.map(boxes, fn box ->
          if :maps.get(:split_inline_text, box, false) and box.type == :text do
            depth = :maps.get(:baseline_snap_depth, box, 0.0) - delta_y
            # Offset modulo one CSS pixel retains the pre-translation baseline
            # snapping while satisfying the writer's nonnegative depth contract.
            depth = depth - Float.floor(depth / @css_pixel_points) * @css_pixel_points
            box |> Map.put(:baseline_snap_depth, depth) |> Map.delete(:split_inline_text)
          else
            Map.delete(box, :split_inline_text)
          end
        end)

      shift_layout_boxes(boxes, delta_x, delta_y)
    end
  end

  defp inline_content_height(runs, measurement, style, available_width \\ nil) do
    case measurement do
      width when is_number(width) ->
        runs
        |> inline_lines(width)
        |> then(&inline_content_height(runs, &1, style, width))

      measurement ->
        height =
          case {runs, measurement} do
            {[], _} ->
              0.0

            {_, {:measured, height}} ->
              height

            {_, lines} ->
              lines =
                if available_width, do: fit_text_lines(lines, style, available_width), else: lines

              case style do
                %{text_box_trim: trim} when trim in [:start, :end, :both] ->
                  last = length(lines) - 1

                  lines
                  |> Enum.with_index()
                  |> Enum.reduce(0.0, fn {line, index}, total ->
                    {height, depth} = inline_line_extents(line, style)
                    {height, _depth} = trim_text_line(style, height, depth, index, last)
                    total + height
                  end)

                _ ->
                  Enum.reduce(lines, 0.0, &(&2 + inline_line_height(&1, style, nil)))
              end
          end

        if :maps.get(:form_kind, style, nil) in [:text, :input_button, :select],
          do: max(height, Map.fetch!(style, :line_height)),
          else: height
    end
  end

  defp trim_text_line(style, height, depth, index, last) do
    case style do
      %{text_box_trim: trim} when trim in [:start, :end, :both] and height > 0 ->
        trim_line_edges(style, trim, height, depth, index, last)

      _ ->
        {height, depth}
    end
  end

  defp trim_line_edges(style, trim, height, depth, index, last) do
    edge = :maps.get(:text_box_edge, style, :auto)
    edge = if edge == :auto, do: :maps.get(:line_fit_edge, style, :leading), else: edge

    {ascent, descent} =
      text_box_metrics(style, if(edge == :leading, do: {:text, :text}, else: edge))

    start = if index == 0 and trim in [:start, :both], do: max(0.0, depth - ascent), else: 0.0

    finish =
      if index == last and trim in [:end, :both],
        do: max(0.0, height - depth - descent),
        else: 0.0

    {height - start - finish, depth - start}
  end

  defp text_box_metrics(style, {above, below}) do
    font = style.font_face
    size = Font.line_size(font, style.font_size)

    {ascent, descent} =
      case Map.get(font, :layout_metrics, font) do
        %{ascent: ascent, descent: descent, units_per_em: units} ->
          {ascent / units * size, -descent / units * size}

        _ ->
          {size, 0.0}
      end

    ascent =
      case above do
        :text ->
          ascent

        metric ->
          {aspect, fallback} =
            if metric == :cap, do: {"cap-height", 0.7}, else: {"ex-height", 0.5}

          ratio =
            case font do
              %{type: :embedded} ->
                NativeElixirPdfUtilities.Validators.FontMetricValidator.aspect(font, aspect)
                |> layout_value()
                |> Kernel.||(fallback)

              _ ->
                fallback
            end

          ratio * size
      end

    {ascent, if(below == :alphabetic, do: 0.0, else: descent)}
  end

  defp fit_text_lines(lines, style, width) do
    case style do
      %{text_fit: {mode, method, cap}} when mode in [:grow, :shrink] and width > 0 ->
        apply_text_fit(lines, width, mode, method, cap)

      _ ->
        lines
    end
  end

  defp apply_text_fit(lines, width, mode, method, cap) do
    last = length(lines) - 1

    factors =
      lines
      |> Enum.with_index()
      |> Enum.map(fn {line, index} ->
        if (method == :per_line and
              (index == last or Enum.any?(line, &Map.get(&1, :_forced_line_end, false)))) or
             not Enum.all?(line, &plain_text_fit_run?/1) do
          1.0
        else
          measured = inline_line_width(line, width)
          if measured > 0, do: limit_text_fit(width / measured, mode, cap), else: 1.0
        end
      end)

    factors =
      if method == :consistent and factors != [] do
        factor =
          if Enum.all?(lines, &Enum.all?(&1, fn run -> plain_text_fit_run?(run) end)),
            do: Enum.min(factors),
            else: 1.0

        List.duplicate(factor, length(factors))
      else
        factors
      end

    Enum.zip_with(lines, factors, fn
      line, 1.0 ->
        line

      line, factor ->
        Enum.map(line, fn run ->
          style = run.style

          scaled =
            Enum.reduce(
              Map.take(style, [:font_size, :line_height, :letter_spacing, :word_spacing]),
              style,
              fn {property, value}, result -> Map.put(result, property, value * factor) end
            )

          HtmlValidator.check_render_resource(:max_numeric_magnitude, scaled.font_size, :layout)
          %{run | style: scaled}
        end)
        |> List.update_at(0, &Map.put(&1, :_text_fit_factor, factor))
    end)
  end

  defp plain_text_fit_run?(run) do
    Map.get(run, :type) in [nil, :text] and not Map.has_key?(run, :_tab_advance) and
      not Map.has_key?(run, :_split_inline_alignment) and
      not Map.has_key?(run.style, :_publishing_leader) and
      not Map.has_key?(run.style, :_ruby_box)
  end

  defp limit_text_fit(ratio, mode, cap) do
    case mode do
      :grow when is_number(cap) and cap >= 1 -> max(1.0, min(ratio, cap))
      :grow -> max(1.0, ratio)
      :shrink when is_number(cap) and cap >= 0 and cap <= 1 -> min(1.0, max(ratio, cap))
      :shrink -> min(1.0, ratio)
    end
  end

  defp inline_line_height(line_runs, parent_style, _available_width) do
    elem(inline_line_extents(line_runs, parent_style), 0)
  end

  # Line height and baseline share the same font, emphasis and atomic extents.
  defp inline_line_extents(line_runs, parent_style) do
    parent_style =
      case line_runs do
        [%{_text_fit_factor: factor} | _] ->
          %{
            parent_style
            | font_size: parent_style.font_size * factor,
              line_height: parent_style.line_height * factor
          }

        _ ->
          parent_style
      end

    marker_only? =
      line_runs != [] and
        Enum.all?(line_runs, fn run ->
          match?(%{type: :inline_positioning_marker, html_target_ids: _}, run) or
            :maps.get(:_empty_inline_strut, run, false) or
            Map.has_key?(run, :_static_position_anchor)
        end)

    parent_depth = text_baseline_depth(parent_style)

    parent_height =
      if :maps.get(:_math_flow, parent_style, false),
        do: 0.0,
        else: Map.fetch!(parent_style, :line_height)

    {ascent, descent} =
      Enum.reduce(line_runs, {parent_depth, parent_height - parent_depth}, fn run,
                                                                              {above, below} ->
        {above, below} =
          case run do
            %{type: type, style: %{vertical_align: align}}
            when align in [:top, :center, :bottom] and
                   type in [:inline_block, :inline_image] ->
              {above, below}

            %{type: type, _inline_baseline_depth: depth, style: style} = run
            when type in [:inline_block, :inline_image] ->
              margin = Map.get(style, :margin, edges(0.0))
              height = Map.fetch!(run, :_inline_content_height) + vertical_box_size(style)

              shift =
                case :maps.get(:_split_inline_alignment, run, 0.0) do
                  shift when is_number(shift) -> shift
                  _ -> 0.0
                end

              {max(above, margin.top + depth + shift),
               max(below, height + margin.bottom - depth - shift)}

            %{style: style} ->
              {depth, run_height} =
                case style do
                  %{line_fit_edge: {_, _} = edge} ->
                    {ascent, descent} = text_box_metrics(style, edge)
                    {ascent, ascent + descent}

                  _ ->
                    {text_baseline_depth(style), style.line_height}
                end

              emphasis = NativeElixirPdfUtilities.HtmlToPdf.TextEmphasis.metrics(style)
              run_ascent = if emphasis == nil, do: depth, else: max(depth, emphasis.ascent)

              run_descent =
                if emphasis == nil,
                  do: run_height - depth,
                  else: max(run_height - depth, emphasis.descent)

              case :maps.get(:_split_inline_alignment, run, 0.0) do
                {_side, _depth, _height} ->
                  {above, below}

                shift ->
                  {max(above, run_ascent + shift), max(below, run_descent - shift)}
              end
          end

        {max(above, Map.get(run, :_inline_strut_ascent, above)),
         max(below, Map.get(run, :_inline_strut_descent, below))}
      end)

    height =
      if marker_only?,
        do: 0.0,
        else:
          Enum.reduce(line_runs, ascent + descent, fn run, height ->
            case run do
              %{type: type, style: %{vertical_align: align} = style} = run
              when align in [:top, :center, :bottom] and
                     type in [:inline_block, :inline_image] ->
                margin = Map.get(style, :margin, edges(0.0))

                max(
                  height,
                  run._inline_content_height + vertical_box_size(style) + margin.top +
                    margin.bottom
                )

              %{type: type, _inline_baseline_depth: _depth}
              when type in [:inline_block, :inline_image] ->
                height

              %{style: %{line_fit_edge: {_, _}}} ->
                height

              %{style: style} ->
                max(height, Map.fetch!(style, :line_height))
            end
          end)

    case parent_style do
      %{line_height_step: step} when is_number(step) and step > 0 and height > 0 ->
        NativeElixirPdfUtilities.HtmlToPdf.LineRhythm.round_line(height, ascent, step)

      _ ->
        {height, ascent}
    end
  end

  defp inline_line_baseline_depth(line_runs, parent_style, measured_depth \\ nil) do
    depth =
      if measured_depth == nil,
        do: elem(inline_line_extents(line_runs, parent_style), 1),
        else: measured_depth

    bottom_runs =
      Enum.filter(line_runs, fn run ->
        match?({:bottom, _, _}, :maps.get(:_split_inline_alignment, run, nil)) or
          match?(
            %{type: type, style: %{vertical_align: :bottom}}
            when type in [:inline_block, :inline_image],
            run
          )
      end)

    case bottom_runs do
      [] ->
        depth

      _ ->
        baseline_runs =
          Enum.reject(line_runs, fn run ->
            match?(
              {side, _, _} when side in [:top, :bottom],
              :maps.get(:_split_inline_alignment, run, nil)
            ) or
              match?(
                %{type: type, style: %{vertical_align: align}}
                when align in [:top, :center, :bottom] and
                       type in [:inline_block, :inline_image],
                run
              )
          end)

        base_height = inline_line_height(baseline_runs, parent_style, nil)

        Enum.reduce(bottom_runs, depth, fn run, above ->
          margin = Map.get(run.style, :margin, edges(0.0))

          height =
            case :maps.get(:_split_inline_alignment, run, nil) do
              {:bottom, _depth, height} ->
                height

              _ ->
                run._inline_content_height + vertical_box_size(run.style) + margin.top +
                  margin.bottom
            end

          max(above, depth + max(height - base_height, 0.0))
        end)
    end
  end

  defp text_baseline_depth(style) do
    HtmlValidator.text_baseline_depth(style)
  end

  defp inline_lines(runs, width, measure_blocks? \\ true) do
    lines =
      NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.fit_lines(
        runs,
        width,
        &fit_inline_lines(&1, &2, measure_blocks?)
      )

    limited? =
      is_number(width) and
        Enum.any?(runs, fn run ->
          :maps.get(:hyphenate_limit_lines, run.style, :no_limit) != :no_limit or
            :maps.get(:hyphenate_limit_last, run.style, :none) == :always or
            :maps.get(:hyphenate_limit_zone, run.style, 0.0) != 0.0
        end)

    if limited? do
      facts = Enum.map(lines, &hyphenation_line_facts(&1, width))

      rejected =
        NativeElixirPdfUtilities.Validators.CssHyphenationValidator.rejected_breaks(facts, width)

      if MapSet.size(rejected) == 0 do
        lines
      else
        # Each pass removes at least one generated point. Text and line work are
        # charged to the same budget as fitting, including repeated measurements.
        runs = NativeElixirPdfUtilities.HtmlToPdf.Hyphenator.discard_breaks(runs, rejected)
        inline_lines(runs, width, measure_blocks?)
      end
    else
      lines
    end
  end

  defp hyphenation_line_facts(line, width) do
    last = Enum.find(Enum.reverse(line), &Map.get(&1, :_css_break_after, false))

    case last do
      %{_hyphenation_source: %{id: id}, hyphenation_characters: characters} ->
        case List.last(characters) do
          %{generated?: true, start: offset} ->
            text = Enum.map_join(line, & &1.text)
            HtmlValidator.reserve_render_resource(:max_work, byte_size(text), :layout)
            [{word_start, _}] = Regex.run(~r/[\p{L}\p{M}'’\x{AD}]+$/u, text, return: :index)
            prefix = binary_part(text, 0, word_start) |> String.trim_trailing()

            {prefix_runs, _} =
              Enum.map_reduce(line, byte_size(prefix), fn run, remaining ->
                count = min(remaining, byte_size(run.text))
                text = binary_part(run.text, 0, count)
                run = NativeGlyphSourceValidator.slice_run(run, 0, text)
                {Map.delete(run, :_css_break_after), remaining - count}
              end)

            %{
              point: {id, offset},
              style: last.style,
              natural_width: inline_line_width(prefix_runs, width)
            }

          _ ->
            nil
        end

      _ ->
        nil
    end
  end

  defp fit_inline_lines(runs, width, measure_blocks?) do
    runs
    |> Enum.reduce(
      {[], NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.start_line(runs, width)},
      fn run, {completed, current} ->
        lines = [current]

        {completed, lines} =
          case run do
            %{type: :inline_image, style: style} ->
              {content_width, content_height} =
                image_content_size(style, width, :maps.get(:_inline_available_height, run, nil))

              margin = Map.get(style, :margin, edges(0.0))

              depth =
                case :maps.get(:vertical_align, style, :baseline) do
                  :middle ->
                    (content_height + vertical_box_size(style) + margin.top + margin.bottom +
                       run._inline_parent_x_height) / 2 - margin.top

                  shift when is_number(shift) ->
                    content_height + vertical_box_size(style) + margin.bottom + shift

                  _ ->
                    content_height + vertical_box_size(style) + margin.bottom
                end

              run =
                run
                |> Map.put(:_inline_content_width, content_width)
                |> Map.put(:_inline_content_height, content_height)
                |> Map.put(:_inline_baseline_depth, depth)
                |> Map.put(
                  :_inline_bottom_baseline,
                  :maps.get(:vertical_align, style, :baseline) == :baseline or
                    is_number(:maps.get(:vertical_align, style, nil))
                )

              {completed, append_inline_atomic(lines, run, width)}

            %{type: :soft_break} ->
              {completed, List.update_at(lines, -1, &(&1 ++ [run]))}

            %{type: :inline_block, style: %{_ruby_box: _, white_space: mode}}
            when mode not in [:nowrap, :pre] and is_number(width) ->
              {completed, append_wrapped_ruby(lines, run, width)}

            %{type: :inline_block, style: %{display: display}}
            when display in [:inline_block, :inline_flex, :inline_grid, :inline_table] ->
              run = if measure_blocks?, do: measure_inline_block(run, width), else: run
              {completed, append_inline_atomic(lines, run, width)}

            %{type: :inline_positioning_marker} ->
              {completed, List.update_at(lines, -1, &(&1 ++ [run]))}

            %{type: type} when type in [:inline_block, :inline_image] ->
              {completed, append_inline_atomic(lines, run, width)}

            _ ->
              append_preserved_inline_text(run, false, width, completed, lines)
          end

        [current | completed] = Enum.reverse(lines, completed)
        {completed, current}
      end
    )
    |> then(fn {completed, current} -> Enum.reverse([current | completed]) end)
    |> maybe_drop_trailing_break_line(runs)
    |> Enum.map(&trim_trailing_inline_whitespace/1)
  end

  # Complete forced lines leave the mutable tail immediately, so later runs and
  # empty parts never traverse the already completed line list.
  defp append_preserved_inline_text(run, continued?, width, completed, lines) do
    boundary = :binary.match(run.text, "\n")

    if boundary != :nomatch or continued? do
      HtmlValidator.reserve_render_resource(:max_work, 1, :layout)
    end

    {part_run, rest} =
      case boundary do
        :nomatch -> {run, nil}
        {index, 1} -> NativeGlyphSourceValidator.split_line(run, index)
      end

    lines =
      case part_run.text do
        "" -> lines
        _ -> append_wrapped_inline_text(lines, part_run, width)
      end

    case rest do
      nil ->
        {completed, lines}

      rest ->
        lines =
          List.update_at(lines, -1, fn line ->
            List.update_at(line, -1, &Map.put(&1, :_forced_line_end, true))
          end)

        append_preserved_inline_text(
          rest,
          true,
          width,
          Enum.reverse(lines, completed),
          [List.last(NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.next_line(lines, true))]
        )
    end
  end

  defp maybe_drop_trailing_break_line(lines, runs) do
    last_meaningful_run =
      runs
      |> Enum.reverse()
      |> Enum.find(fn run ->
        :maps.get(:hard_break, run, false) or HtmlValidator.trim_ascii_whitespace(run.text) != ""
      end)

    # Fitting consumes normalized runs. Every remaining LF forced a line.
    terminal_newline? = String.ends_with?(List.last(runs, %{text: ""}).text, "\n")

    last = List.last(lines)
    last = if NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.empty_line?(last), do: [], else: last

    case {last_meaningful_run, last} do
      {%{hard_break: true}, []} when length(lines) > 1 -> Enum.drop(lines, -1)
      {_, []} when terminal_newline? and length(lines) > 1 -> Enum.drop(lines, -1)
      _ -> lines
    end
  end

  defp trim_trailing_inline_whitespace(line_runs) do
    last = List.last(line_runs)

    ordinary_tail? =
      case last do
        %{type: type} when type in [:inline_block, :inline_image, :inline_positioning_marker] ->
          true

        %{style: %{white_space: mode}} when mode in [:pre, :pre_wrap, :break_spaces] ->
          true

        %{_table_text: true, text: <<first, _rest::binary>>}
        when first not in [32, 9, 10, 12, 13] ->
          true

        %{text: text} ->
          HtmlValidator.trim_ascii_whitespace(text) != ""

        _ ->
          false
      end

    {trailing, remaining} =
      if ordinary_tail? do
        {[], line_runs}
      else
        {trailing, remaining} =
          line_runs
          |> Enum.reverse()
          |> Enum.split_while(fn run ->
            :maps.get(:type, run, nil) == :soft_break or
              (:maps.get(:type, run, nil) not in [
                 :inline_block,
                 :inline_image,
                 :inline_positioning_marker
               ] and
                 :maps.get(:white_space, run.style, nil) not in [:pre, :pre_wrap, :break_spaces] and
                 HtmlValidator.trim_ascii_whitespace(run.text) == "")
          end)

        {trailing, Enum.reverse(remaining)}
      end

    remaining =
      remaining
      |> List.update_at(-1, fn
        %{type: type} = run
        when type in [:inline_block, :inline_image, :inline_positioning_marker] ->
          run

        %{style: %{white_space: mode}} = run when mode in [:pre, :pre_wrap, :break_spaces] ->
          run

        run ->
          NativeGlyphSourceValidator.trim_run(run, trim_trailing_inline_text(run.text))
      end)

    if trailing == [] do
      remaining
    else
      remaining ++
        (trailing |> Enum.filter(&(Map.get(&1, :type) == :soft_break)) |> Enum.reverse())
    end
  end

  defp append_inline_atomic(lines, run, width) do
    current_line = List.last(lines) || []

    current_line =
      if NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.empty_line?(current_line) and
           Enum.any?(current_line, &Map.has_key?(&1, :_float_exclusion)) do
        FloatLayout.fit_line(
          current_line,
          inline_run_width(run, width),
          inline_line_height(current_line ++ [run], run.style, width)
        )
      else
        current_line
      end

    lines = List.replace_at(lines, -1, current_line)

    # The containing inline context decides placement breaks. An atomic
    # control's editor white-space applies only to its own contents.
    outer_white_space =
      Map.get(run, :_inline_outer_white_space, :maps.get(:white_space, run.style, nil))

    case is_number(width) and outer_white_space not in [:nowrap, :pre] and
           Enum.any?(current_line, &(Map.get(&1, :type) != :inline_positioning_marker)) and
           inline_line_width(current_line, width) + inline_run_width(run, width) >
             width do
      true ->
        lines
        |> List.update_at(-1, &select_discretionary_break/1)
        |> NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.next_line()
        |> List.update_at(-1, &(&1 ++ [run]))

      false ->
        List.update_at(lines, length(lines) - 1, &(&1 ++ [run]))
    end
  end

  defp append_wrapped_ruby(lines, run, width) do
    current = List.last(lines) || []
    available = width - inline_line_width(current, width)

    cond do
      NativeElixirPdfUtilities.Validators.HtmlLineBreakValidator.fits_width?(
        inline_run_width(run, width),
        available
      ) ->
        List.update_at(lines, -1, &(&1 ++ [run]))

      true ->
        case NativeElixirPdfUtilities.HtmlToPdf.RubyLayout.split(
               run.style._ruby_box,
               max(available, 0.0)
             )
             |> layout_value() do
          {prefix, suffix} ->
            fragments =
              Enum.map([prefix, suffix], fn measured ->
                run
                |> Map.put(:style, Map.put(run.style, :_ruby_box, measured))
                |> Map.put(:_inline_content_width, measured.width)
                |> Map.put(:_inline_content_height, measured.ascent + measured.descent)
                |> Map.put(:_inline_baseline_depth, measured.ascent)
                |> Map.put(:_ruby_overhang_before, 0.0)
                |> Map.put(:_ruby_overhang_after, 0.0)
              end)

            [prefix, suffix] = fragments
            lines = List.update_at(lines, -1, &(&1 ++ [prefix]))

            append_wrapped_ruby(
              NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.next_line(
                List.update_at(lines, -1, &select_discretionary_break/1)
              ),
              suffix,
              width
            )

          nil ->
            if Enum.any?(current, &(Map.get(&1, :type) != :inline_positioning_marker)) do
              append_wrapped_ruby(
                NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.next_line(
                  List.update_at(lines, -1, &select_discretionary_break/1)
                ),
                run,
                width
              )
            else
              List.update_at(lines, -1, &(&1 ++ [run]))
            end
        end
    end
  end

  defp append_wrapped_inline_text(lines, run, width) do
    cond do
      String.contains?(run.text, "\t") ->
        parts =
          NativeGlyphSourceValidator.partition_run(
            run,
            Regex.split(~r/(\t)/u, run.text, include_captures: true, trim: true)
          )

        Enum.reduce(parts, lines, fn part, lines ->
          if part.text == "\t" do
            position =
              Enum.reduce(List.last(lines) || [], 0.0, fn fragment, position ->
                position + inline_fragment_advance(fragment, width)
              end)

            space_width =
              Map.get_lazy(part, :_tab_space_width, fn ->
                text_width(" ", part.style) + :maps.get(:letter_spacing, part.style, 0.0)
              end)

            advance =
              NativeElixirPdfUtilities.Validators.CssWhiteSpaceValidator.tab_advance(
                part.style,
                position,
                space_width
              )

            part =
              part
              |> NativeGlyphSourceValidator.expand_tabs(" ", [1])
              |> Map.put(:_tab_advance, advance)
              |> Map.put(:_tab_space_width, space_width)
              |> Map.put(:_tab_actual_text, "\t")
              |> Map.put(:merge_key, System.unique_integer([:positive]))

            if is_number(width) and width > 0,
              do: append_inline_token(lines, part, width),
              else: List.update_at(lines, -1, &(&1 ++ [part]))
          else
            append_wrapped_inline_text(lines, part, width)
          end
        end)

      is_number(width) and width > 0 ->
        merge_key = System.unique_integer([:positive])

        tokens =
          inline_wrap_tokens(
            run.text,
            run.style,
            false,
            inline_context_text(List.last(lines) || [])
          )

        tokens = NativeGlyphSourceValidator.partition_run(run, tokens)

        tokens
        |> Enum.reduce(lines, fn token_run, acc ->
          append_inline_token(
            acc,
            Map.put(token_run, :merge_key, merge_key),
            width
          )
        end)

      true ->
        List.update_at(lines, length(lines) - 1, &(&1 ++ [run]))
    end
  end

  defp inline_wrap_tokens(text, style, intrinsic?, before \\ "") do
    case style do
      %{white_space: mode} when mode in [:nowrap, :pre] ->
        [text]

      %{line_break: :anywhere} ->
        UnicodeGrapheme.graphemes(text)

      %{overflow_wrap: :anywhere} when intrinsic? ->
        UnicodeGrapheme.graphemes(text)

      %{word_break: :break_word} when intrinsic? ->
        UnicodeGrapheme.graphemes(text)

      _ ->
        NativeElixirPdfUtilities.Validators.HtmlLineBreakValidator.segments(text, before, style)
        |> layout_value()
    end
  end

  defp append_inline_token(lines, run, width) do
    current_line = List.last(lines) || []
    empty? = NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.empty_line?(current_line)

    run =
      if Map.has_key?(run, :_tab_actual_text) do
        position = Enum.reduce(current_line, 0.0, &(&2 + inline_fragment_advance(&1, width)))

        advance =
          NativeElixirPdfUtilities.Validators.CssWhiteSpaceValidator.tab_advance(
            run.style,
            position,
            run._tab_space_width
          )

        Map.put(run, :_tab_advance, advance)
      else
        run
      end

    mode = :maps.get(:white_space, run.style, nil)
    preserve? = mode in [:pre, :pre_wrap, :break_spaces]
    nowrap? = mode in [:nowrap, :pre]

    emergency? =
      case run.style do
        %{overflow_wrap: overflow} when overflow in [:anywhere, :break_word] -> not nowrap?
        %{word_break: :break_word} -> not nowrap?
        %{line_break: :break_word} -> not nowrap?
        _ -> false
      end

    run =
      if nowrap? and not preserve? and
           empty?,
         do: NativeGlyphSourceValidator.trim_run(run, trim_leading_inline_whitespace(run.text)),
         else: run

    whitespace? = not preserve? and HtmlValidator.trim_ascii_whitespace(run.text) == ""

    current_line =
      if empty? and not whitespace? and
           Enum.any?(current_line, &Map.has_key?(&1, :_float_exclusion)) do
        text =
          if emergency?,
            do: List.first(UnicodeGrapheme.graphemes(run.text)) || "",
            else: trim_trailing_inline_text(run.text)

        FloatLayout.fit_line(
          current_line,
          text_width(text, run.style),
          inline_line_height(current_line ++ [run], run.style, width)
        )
      else
        current_line
      end

    lines = List.replace_at(lines, -1, current_line)

    cond do
      whitespace? and empty? ->
        lines

      whitespace? or (empty? and not emergency?) ->
        List.update_at(lines, length(lines) - 1, &append_inline_line_run(&1, run))

      true ->
        token_text =
          if mode in [:pre, :break_spaces],
            do: run.text,
            else: trim_trailing_inline_text(run.text)

        token_width = if emergency?, do: text_width(token_text, run.style)

        # Adjacent tokens in one run share one rounded fragment. Styled runs remain separate.
        candidate_width =
          current_line
          |> append_inline_line_run(%{run | text: token_text})
          |> NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.measured_width(width, fn fragment ->
            NativeElixirPdfUtilities.Validators.HtmlLineBreakValidator.snap_fragment_width(
              inline_run_width(fragment, width)
            )
          end)

        cond do
          # An indivisible grapheme must overflow; splitting it again cannot make progress.
          empty? and emergency? and
            token_width > width and
              length(UnicodeGrapheme.graphemes(run.text)) > 1 ->
            append_break_word_token(lines, run, width)

          not empty? and
              not NativeElixirPdfUtilities.Validators.HtmlLineBreakValidator.fits_width?(
                candidate_width,
                width
              ) ->
            break? =
              case List.last(current_line) do
                %{text: text, merge_key: key}
                when text != "" and key == run.merge_key and mode not in [:nowrap, :pre] ->
                  true

                _ ->
                  previous =
                    current_line
                    |> Enum.reverse()
                    |> inline_break_run()

                  inline_break_boundary?(previous, run, current_line)
              end

            if break? do
              lines = List.update_at(lines, -1, &select_discretionary_break/1)

              next_run =
                NativeGlyphSourceValidator.trim_run(
                  run,
                  if(preserve?, do: run.text, else: trim_leading_inline_whitespace(run.text))
                )

              if emergency? and token_width > width and
                   not :maps.get(:emergency_break, run, false) do
                append_break_word_token(
                  NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.next_line(lines),
                  next_run,
                  width
                )
              else
                # A preserved tab uses the new line's stop origin after moving.
                if Map.has_key?(next_run, :_tab_actual_text),
                  do:
                    append_inline_token(
                      NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.next_line(lines),
                      next_run,
                      width
                    ),
                  else:
                    NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.next_line(lines)
                    |> List.update_at(-1, &(&1 ++ [next_run]))
              end
            else
              {prefix, tail} = split_unbroken_inline_tail(current_line, run)

              word_width =
                if emergency?,
                  do:
                    inline_line_width(tail, width) - text_width(run.text, run.style) + token_width

              cond do
                emergency? and word_width > width and not :maps.get(:emergency_break, run, false) ->
                  lines =
                    if NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.empty_line?(prefix),
                      do: List.replace_at(lines, -1, prefix),
                      else:
                        NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.next_line(
                          List.replace_at(lines, -1, select_discretionary_break(prefix))
                        )

                  Enum.reduce(tail, lines, fn fragment, acc ->
                    cond do
                      :maps.get(:type, fragment, nil) in [
                        :inline_block,
                        :inline_image,
                        :inline_positioning_marker
                      ] ->
                        append_inline_atomic(acc, fragment, width)

                      :maps.get(:white_space, fragment.style, nil) in [:nowrap, :pre] ->
                        append_inline_token(acc, fragment, width)

                      true ->
                        append_break_word_token(acc, fragment, width)
                    end
                  end)

                NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.empty_line?(prefix) ->
                  List.update_at(lines, length(lines) - 1, &append_inline_line_run(&1, run))

                true ->
                  List.replace_at(lines, -1, select_discretionary_break(prefix))
                  |> NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.next_line()
                  |> List.update_at(-1, &(&1 ++ tail))
              end
            end

          true ->
            List.update_at(lines, length(lines) - 1, &append_inline_line_run(&1, run))
        end
    end
  end

  # Inline markup does not itself introduce a wrapping opportunity.
  defp inline_break_boundary?(previous, run, line) do
    case previous do
      %{type: :soft_break} ->
        true

      %{type: type} when type in [:inline_block, :inline_image] ->
        :maps.get(:white_space, run.style, nil) not in [:nowrap, :pre]

      %{text: previous_text, style: previous_style} ->
        mode = :maps.get(:white_space, run.style, nil)

        cond do
          mode == :pre ->
            false

          mode == :nowrap ->
            :maps.get(:white_space, previous_style, nil) not in [:nowrap, :pre] and
              (Regex.match?(~r/[ \t\f\r]$/u, previous_text) or
                 Regex.match?(~r/^[ \t\f\r]/u, run.text))

          :maps.get(:merge_key, previous, nil) == :maps.get(:merge_key, run, nil) ->
            true

          :maps.get(:emergency_break, run, false) or
            :maps.get(:line_break, run.style, nil) == :anywhere or
              :maps.get(:line_break, previous_style, nil) == :anywhere ->
            # A style boundary cannot split an extended grapheme cluster.
            last_cluster =
              line
              |> Enum.reverse()
              |> Enum.take_while(&(Map.get(&1, :type) not in [:inline_block, :inline_image]))
              |> Enum.reverse()
              |> Enum.map_join(& &1.text)
              |> UnicodeGrapheme.graphemes()
              |> List.last()

            List.first(UnicodeGrapheme.graphemes(last_cluster <> run.text)) == last_cluster

          true ->
            # UAX #14 context crosses inline markup. Atomic boxes are independent boundaries.
            before = inline_context_text(line)

            NativeElixirPdfUtilities.Validators.HtmlLineBreakValidator.boundary?(
              before,
              run.text,
              Map.put(
                run.style,
                :white_space,
                if(
                  mode == :break_spaces or
                    :maps.get(:white_space, previous_style, nil) == :break_spaces,
                  do: :break_spaces,
                  else: mode
                )
              )
            )
            |> layout_value()
        end
    end
  end

  # Empty positioning markers retain geometry but do not terminate text context.
  # The same subject selection applies to both sides of a styled boundary.
  defp inline_break_run(runs) do
    Enum.find(runs, fn run ->
      :maps.get(:type, run, nil) in [:inline_block, :inline_image, :soft_break] or
        (:maps.get(:type, run, nil) != :inline_positioning_marker and run.text != "")
    end)
  end

  # Both tokenization and styled-boundary breaking need the same uninterrupted text context.
  defp inline_context_text(line) do
    line
    |> Enum.reverse()
    |> Enum.take_while(&(Map.get(&1, :type) not in [:inline_block, :inline_image]))
    |> Enum.reverse()
    |> Enum.map_join(& &1.text)
  end

  # Move the whole trailing word when its next styled fragment overflows.
  defp split_unbroken_inline_tail(line, run) do
    line
    |> Enum.with_index()
    |> Enum.reverse()
    |> Enum.reduce_while({[], [run]}, fn {previous, index}, {[], tail} ->
      cond do
        :maps.get(:type, previous, nil) == :soft_break ->
          {:halt, {Enum.take(line, index + 1), tail}}

        Map.has_key?(previous, :_text_indent_policy) ->
          {:halt, {Enum.take(line, index + 1), tail}}

        :maps.get(:type, previous, nil) == :inline_positioning_marker or
            (previous.text == "" and
               :maps.get(:type, previous, nil) not in [:inline_block, :inline_image]) ->
          {:cont, {[], [previous | tail]}}

        inline_break_boundary?(previous, inline_break_run(tail), Enum.take(line, index + 1)) ->
          {:halt, {Enum.take(line, index + 1), tail}}

        :maps.get(:type, previous, nil) in [:inline_block, :inline_image] ->
          if :maps.get(:white_space, run.style, nil) in [:nowrap, :pre],
            do: {:cont, {[], [previous | tail]}},
            else: {:halt, {Enum.take(line, index + 1), tail}}

        true ->
          before = inline_context_text(Enum.take(line, index))

          last_token =
            inline_wrap_tokens(previous.text, previous.style, false, before) |> List.last()

          split = byte_size(previous.text) - byte_size(last_token)

          if split > 0 do
            prefix =
              NativeGlyphSourceValidator.slice_run(
                previous,
                0,
                binary_part(previous.text, 0, split)
              )

            suffix = NativeGlyphSourceValidator.slice_run(previous, split, last_token)
            {:halt, {Enum.take(line, index) ++ [prefix], [suffix | tail]}}
          else
            {:cont, {[], [previous | tail]}}
          end
      end
    end)
  end

  # Geometry selects the taken soft opportunity; the validator owns its glyph projection.
  defp select_discretionary_break(line) do
    # Wrapping callers require a text or atomic run before selecting a break;
    # positioning markers alone never consume a line.
    {run, index} =
      line
      |> Enum.with_index()
      |> Enum.reverse()
      |> Enum.find(fn {run, _} ->
        :maps.get(:type, run, nil) in [:inline_block, :inline_image, :soft_break] or
          (:maps.get(:type, run, nil) != :inline_positioning_marker and run.text != "")
      end)

    if :maps.get(:type, run, nil) in [:inline_block, :inline_image, :soft_break],
      do: line,
      else: List.update_at(line, index, &Map.put(&1, :_css_break_after, true))
  end

  defp append_break_word_token(lines, run, width) do
    fragments = NativeGlyphSourceValidator.partition_run(run, UnicodeGrapheme.graphemes(run.text))

    fragments
    |> Enum.reduce(lines, fn fragment, acc ->
      append_inline_token(
        acc,
        Map.put(fragment, :emergency_break, true),
        width
      )
    end)
  end

  defp append_inline_line_run(line, run) do
    case List.last(line) do
      %{merge_key: merge_key} = previous ->
        case merge_key == :maps.get(:merge_key, run, nil) and
               not Map.has_key?(previous, :_tab_advance) and
               not Map.has_key?(run, :_tab_advance) do
          true ->
            List.update_at(
              line,
              length(line) - 1,
              &NativeGlyphSourceValidator.merge_runs(&1, run)
            )

          false ->
            line ++ [run]
        end

      _ ->
        line ++ [run]
    end
  end

  defp inline_line_width(line_runs, available_width) do
    NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.measured_width(
      line_runs,
      available_width,
      &inline_run_width(&1, available_width)
    )
  end

  # Text fragments occupy fixed CSS layout units. Atomic runs already carry
  # their resolved border-box allocation, including genuine margins and padding.
  defp inline_fragment_advance(run, available_width) do
    width = inline_run_width(run, available_width)

    case :maps.get(:type, run, nil) do
      type when type in [nil, :text] ->
        NativeElixirPdfUtilities.Validators.HtmlLineBreakValidator.snap_fragment_width(width)

      _ ->
        width
    end
  end

  # Max-content allocation must use the same styled-fragment advance as wrapping.
  # Otherwise an exact-fit atomic box is allocated less than its own line needs.
  defp intrinsic_inline_line_width(runs, available_width) do
    Enum.reduce(runs, 0.0, fn run, total ->
      total +
        NativeElixirPdfUtilities.Validators.HtmlLineBreakValidator.snap_fragment_width(
          inline_run_width(run, available_width)
        )
    end)
  end

  @spec inline_runs([term()], map()) ::
          {:ok, [map()]} | {:error, :invalid_layout}
  @spec inline_runs([term()], map(), boolean()) ::
          {:ok, [map()]} | {:error, :invalid_layout}
  defp inline_runs(children, parent_style, prepare? \\ true) do
    result =
      case parent_style do
        %{reading_flow: :source_order, _reading_scope: _} ->
          ordered_inline_runs(children, parent_style)

        _ ->
          Enum.reduce_while(children, {:ok, []}, fn child, {:ok, runs} ->
            case append_inline_run(child, runs, parent_style) do
              {:ok, runs} -> {:cont, {:ok, runs}}
              {:error, reason} -> {:halt, {:error, reason}}
            end
          end)
      end

    case result do
      {:ok, runs} ->
        runs =
          NativeElixirPdfUtilities.Validators.CssWhiteSpaceValidator.trim_runs(runs, parent_style)

        adjusted =
          runs
          |> Enum.with_index()
          |> Enum.map(fn {run, index} ->
            case run do
              %{style: %{_ruby_box: measured} = style} ->
                previous = Enum.at(runs, index - 1)
                following = Enum.at(runs, index + 1)

                before =
                  if index > 0 and match?(%{text: text} when text != "", previous),
                    do: Map.get(measured, :overhang_before, measured.overhang),
                    else: 0.0

                after_width =
                  if match?(%{text: text} when text != "", following),
                    do: Map.get(measured, :overhang_after, measured.overhang),
                    else: 0.0

                before_delta = before - :maps.get(:_ruby_overhang_before, run, 0.0)
                after_delta = after_width - :maps.get(:_ruby_overhang_after, run, 0.0)

                measured = %{
                  measured
                  | boxes:
                      shift_layout_boxes(
                        measured.boxes,
                        -if(:maps.get(:direction, style, :ltr) == :rtl,
                          do: after_delta,
                          else: before_delta
                        ),
                        0.0
                      )
                }

                run
                |> Map.put(
                  :_inline_content_width,
                  run._inline_content_width - before_delta - after_delta
                )
                |> Map.put(:style, Map.put(style, :_ruby_box, measured))
                |> Map.put(:_ruby_overhang_before, before)
                |> Map.put(:_ruby_overhang_after, after_width)

              run ->
                run
            end
          end)

        if prepare? do
          with {:ok, adjusted} <-
                 NativeElixirPdfUtilities.HtmlToPdf.InitialLetter.prepare_runs(
                   adjusted,
                   parent_style,
                   &rounded_content_size/4
                 ),
               {:ok, adjusted} <-
                 NativeElixirPdfUtilities.HtmlToPdf.Hyphenator.prepare_runs(adjusted) do
            adjusted =
              NativeElixirPdfUtilities.HtmlToPdf.TextSpacing.prepare_runs(
                adjusted,
                parent_style,
                &text_style/1
              )

            with {:ok, runs} <-
                   NativeElixirPdfUtilities.HtmlToPdf.InlineBidi.prepare(adjusted, parent_style) do
              if is_map_key(parent_style, :_reading_source) do
                {runs, _} =
                  Enum.map_reduce(runs, 0, fn run, offset ->
                    {Map.put(run, :_reading_offset, offset), offset + byte_size(run.text)}
                  end)

                {:ok, runs}
              else
                {:ok, runs}
              end
            end
          end
        else
          {:ok, adjusted}
        end

      error ->
        error
    end
  end

  defp ordered_inline_runs(children, parent_style) do
    children
    |> Enum.with_index()
    |> Enum.reduce_while({:ok, []}, fn {child, index}, {:ok, runs} ->
      case append_inline_run(child, [], parent_style) do
        {:ok, fragments} ->
          item = %{index: index, style: child.style}

          fragments =
            NativeElixirPdfUtilities.HtmlToPdf.ReadingFlow.attach(
              fragments,
              parent_style,
              item,
              :block
            )

          {:cont, {:ok, runs ++ fragments}}

        {:error, _} = error ->
          {:halt, error}
      end
    end)
  end

  defp append_inline_run(child, runs, parent_style) do
    child =
      case child do
        %{type: :element, style: style} ->
          %{
            child
            | style:
                style
                |> with_containing_axes(parent_style)
                |> Map.put(
                  :_containing_height,
                  :maps.get(:_inline_available_height, parent_style, nil)
                )
          }

        child ->
          child
      end

    case child do
      %{type: :element, style: style}
      when style.display in [:inline, :inline_block, :inline_flex, :inline_grid, :inline_table] and
             (is_map_key(style, :_writing_orthogonal) or
                (is_map_key(style, :writing_mode) and style.writing_mode != :horizontal_tb and
                   not is_map_key(style, :_writing_plane))) ->
        available = :maps.get(:_inline_available_height, parent_style, nil) || 0.0

        with {:ok, boxes, bottom} <-
               NativeElixirPdfUtilities.HtmlToPdf.WritingModeLayout.layout(
                 child,
                 0.0,
                 0.0,
                 available,
                 &do_layout_block/4,
                 fn node, kind -> intrinsic_content_width(node.children, node.style, kind) end
               ) do
          [group] = boxes

          measured = %{
            width: group.writing_extent.width,
            ascent: -bottom,
            descent: 0.0,
            boxes: shift_layout_boxes(boxes, 0.0, -bottom)
          }

          run = %{
            type: :inline_block,
            text: "",
            style:
              style
              |> Map.put(:display, :inline)
              |> Map.put(:_writing_box, measured),
            children: [],
            _inline_content_width: measured.width,
            _inline_content_height: measured.ascent,
            _inline_baseline_depth: measured.ascent,
            _inline_outer_white_space: :maps.get(:white_space, parent_style, :normal)
          }

          {:ok, runs ++ [run]}
        end

      %{type: :element, style: %{display: :inline, _static_position_anchor: anchor} = style} ->
        {:ok,
         runs ++
           [
             %{
               type: :inline_positioning_marker,
               text: "",
               style: text_style(parent_style),
               _static_position_anchor: anchor,
               _static_position_block: :maps.get(:_static_position_block, style, false),
               inline_positioning_contexts: []
             }
           ]}

      %{type: :element, tag: "ruby", style: %{display: display} = style} = ruby
      when display != :none ->
        ruby = %{ruby | style: Map.delete(style, :_ruby_clearance)}

        case NativeElixirPdfUtilities.HtmlToPdf.RubyLayout.measure(
               ruby,
               ResourceContext.current()
             ) do
          {:ok, groups} ->
            contexts =
              if :maps.get(:position, style, :static) == :relative do
                [
                  %{
                    id: System.unique_integer([:positive]),
                    style: style,
                    positioned_children: :maps.get(:positioned_children, ruby, [])
                  }
                ]
              else
                []
              end

            ruby_runs =
              Enum.map(groups, fn measured ->
                %{
                  type: :inline_block,
                  text: "",
                  style: style |> Map.put(:display, :inline) |> Map.put(:_ruby_box, measured),
                  children: [],
                  _inline_content_width: measured.width,
                  _inline_content_height: measured.ascent + measured.descent,
                  _inline_baseline_depth: measured.ascent,
                  _inline_outer_white_space: :maps.get(:white_space, parent_style, :normal),
                  inline_positioning_contexts: contexts
                }
              end)

            {:ok, runs ++ ruby_runs}

          {:error, _} = error ->
            error
        end

      %{type: :element, style: %{_math_box: measured} = style} ->
        run = %{
          type: :inline_block,
          text: "",
          style: style,
          children: [],
          _inline_content_width: measured.width,
          _inline_content_height: measured.ascent + measured.descent,
          _inline_baseline_depth: measured.ascent,
          _inline_outer_white_space: :maps.get(:white_space, parent_style, :normal)
        }

        {:ok, runs ++ [run]}

      %{type: :text, text: text, style: style} when is_binary(text) and is_map(style) ->
        text = normalize_inline_whitespace(text, style)

        run = NativeGlyphSourceValidator.prepare_run(child, text)

        run =
          if String.contains?(text, "\t") do
            container = Map.get(parent_style, :_tab_container_style, parent_style)
            space_width = text_width(" ", container) + :maps.get(:letter_spacing, container, 0.0)
            Map.put(run, :_tab_space_width, space_width)
          else
            run
          end

        {:ok,
         append_whitespace_collapsed_run(
           runs,
           run
         )}

      %{type: :element, style: %{display: :inline} = style, children: children} = element
      when is_list(children) ->
        style = inline_script_alignment(style, parent_style, children)

        style =
          Map.put(
            style,
            :_tab_container_style,
            Map.get(parent_style, :_tab_container_style, parent_style)
          )

        style =
          Map.put(
            style,
            :_inline_available_height,
            :maps.get(:_inline_available_height, parent_style, nil)
          )

        case inline_runs(children, style, false) do
          {:ok, child_runs} ->
            split_context = List.first(:maps.get(:split_inline_contexts, element, []))

            child_runs =
              if child_runs == [] and
                   (split_context != nil or is_number(:maps.get(:vertical_align, style, nil))) do
                [
                  %{
                    type: :inline_positioning_marker,
                    text: "",
                    style: text_style(style),
                    _empty_inline_strut: split_context == nil,
                    inline_positioning_contexts: []
                  }
                ]
              else
                child_runs
              end

            padding = Map.get(style, :padding, edges(0.0))
            border = Map.get(style, :border_widths, edges(0.0))
            margin = Map.get(style, :margin, edges(0.0))

            child_runs =
              Enum.reduce([{:left, :start}, {:right, :end}], child_runs, fn {side, edge}, runs ->
                edge_width =
                  Map.fetch!(padding, side) + Map.fetch!(border, side) + Map.fetch!(margin, side)

                if edge_width != 0 do
                  run = %{
                    type: :inline_positioning_marker,
                    text: "",
                    style: text_style(style),
                    _inline_padding_width: edge_width,
                    _inline_margin_side: side,
                    _inline_margin_width: Map.fetch!(margin, side),
                    inline_positioning_contexts: []
                  }

                  if edge == :start, do: [run | runs], else: runs ++ [run]
                else
                  runs
                end
              end)

            child_runs =
              if split_context != nil or
                   :maps.get(:background_color, style, nil) not in [nil, :transparent] or
                   :maps.get(:background_image, style, nil) != nil or
                   Map.has_key?(style, :background_images) or
                   Map.get(style, :border_image_source) != nil or
                   NativeElixirPdfUtilities.HtmlToPdf.CssBoxPaint.present?(style) or
                   Enum.any?(border, fn {_side, width} -> width > 0 end) do
                font_size = Map.fetch!(style, :font_size)

                {ascent, descent} =
                  case text_font_face(style) do
                    %{ascent: ascent, descent: descent, units_per_em: units_per_em} ->
                      {round(font_size * ascent / units_per_em / 0.75) * 0.75,
                       round(-font_size * descent / units_per_em / 0.75) * 0.75}

                    _ ->
                      {font_size, 0.0}
                  end

                last = length(child_runs) - 1
                background_id = :maps.get(:split_inline_background_id, element, nil) || make_ref()
                source_style = Map.get(element, :split_inline_source_style, style)

                Enum.with_index(child_runs, fn run, index ->
                  fragment_border = %{
                    border
                    | left: if(index == 0, do: border.left, else: 0.0),
                      right: if(index == last, do: border.right, else: 0.0)
                  }

                  background = %{
                    id: background_id,
                    inline_context_id: if(split_context != nil, do: split_context.id),
                    source_style: source_style,
                    style: Map.put(style, :border_widths, fragment_border),
                    ascent: ascent + padding.top + border.top,
                    descent: descent + padding.bottom + border.bottom,
                    margin_side: :maps.get(:_inline_margin_side, run, nil),
                    margin_width: :maps.get(:_inline_margin_width, run, 0.0)
                  }

                  Map.update(run, :inline_backgrounds, [background], &[background | &1])
                end)
              else
                child_runs
              end

            child_runs =
              if :maps.get(:position, style, :static) in [:relative, :sticky] or
                   NativeElixirPdfUtilities.Validators.CssCompositingValidator.group?(style) do
                context = %{
                  id: System.unique_integer([:positive]),
                  style: style,
                  positioned_children: :maps.get(:positioned_children, element, [])
                }

                case child_runs do
                  [] ->
                    [
                      %{
                        type: :inline_positioning_marker,
                        text: "",
                        style: text_style(style),
                        inline_positioning_contexts: [context]
                      }
                    ]

                  child_runs ->
                    Enum.map(child_runs, fn run ->
                      contexts = [context | :maps.get(:inline_positioning_contexts, run, [])]
                      Map.put(run, :inline_positioning_contexts, contexts)
                    end)
                end
              else
                child_runs
              end

            child_runs =
              case element do
                %{tag: <<"h", level>>} when level in ?1..?6 ->
                  case StyledText.heading_anchor(element) do
                    nil ->
                      child_runs

                    heading ->
                      anchor = Map.put(heading, :id, make_ref())
                      Enum.map(child_runs, &Map.put(&1, :outline_anchor, anchor))
                  end

                _ ->
                  child_runs
              end

            child_runs =
              case {Map.get(style, :publishing_anchor), child_runs} do
                {nil, _} ->
                  child_runs

                {id, []} ->
                  [
                    %{
                      type: :inline_positioning_marker,
                      text: "",
                      style: text_style(style),
                      inline_positioning_contexts: [],
                      publishing_targets: [id]
                    }
                  ]

                {id, [first | rest]} ->
                  [Map.update(first, :publishing_targets, [id], &[id | &1]) | rest]
              end

            child_runs =
              case :maps.get(:html_target, style, nil) do
                nil ->
                  child_runs

                identity ->
                  child_runs =
                    if child_runs == [],
                      do: [
                        %{
                          type: :inline_positioning_marker,
                          text: "",
                          style: text_style(style),
                          inline_positioning_contexts: []
                        }
                      ],
                      else: child_runs

                  Enum.map(
                    child_runs,
                    &Map.update(&1, :html_target_ids, [identity], fn ids -> [identity | ids] end)
                  )
              end

            child_runs =
              if :maps.get(:vertical_align, style, :baseline) != :baseline do
                depth = text_baseline_depth(style)
                height = style.line_height

                alignment =
                  case :maps.get(:vertical_align, style, nil) do
                    side when side in [:top, :center, :bottom] ->
                      {side, depth, height}

                    :middle ->
                      height / 2 - depth +
                        (HtmlValidator.text_x_height(parent_style) |> layout_value()) / 2

                    shift when is_number(shift) ->
                      shift
                  end

                Enum.map(child_runs, fn run ->
                  # Retain the wrapper's font strut even when it has only atomic
                  # or further-shifted descendants. It occupies no horizontal space.
                  run =
                    if is_number(alignment) do
                      run
                      |> Map.put(
                        :_inline_strut_ascent,
                        max(
                          depth + alignment,
                          Map.get(run, :_inline_strut_ascent, depth) + alignment
                        )
                      )
                      |> Map.put(
                        :_inline_strut_descent,
                        max(
                          height - depth - alignment,
                          Map.get(run, :_inline_strut_descent, height - depth) - alignment
                        )
                      )
                    else
                      run
                    end

                  Map.update(run, :_split_inline_alignment, alignment, fn child_alignment ->
                    case {alignment, child_alignment} do
                      {{side, depth, height}, shift} when is_number(shift) ->
                        {side, depth - shift, height}

                      {shift, child_shift} when is_number(shift) and is_number(child_shift) ->
                        shift + child_shift

                      {_alignment, child_alignment} ->
                        child_alignment
                    end
                  end)
                end)
              else
                child_runs
              end

            child_runs =
              inherit_split_inline_contexts(
                child_runs,
                :maps.get(:split_inline_contexts, element, [])
              )

            child_runs =
              NativeElixirPdfUtilities.HtmlToPdf.InitialLetter.mark_runs(child_runs, style)

            child_runs =
              if :maps.get(:split_inline_text, element, false),
                do: Enum.map(child_runs, &Map.put(&1, :split_inline_text, true)),
                else: child_runs

            child_runs =
              case :maps.get(:white_space_trim, style, []) do
                [] ->
                  child_runs

                controls ->
                  before = %{
                    type: :inline_whitespace_boundary,
                    text: "",
                    edge: :before,
                    controls: controls,
                    style: text_style(style)
                  }

                  after_run = %{before | edge: :after}
                  [before | child_runs] ++ [after_run]
              end

            {:ok,
             Enum.reduce(child_runs, runs, fn run, acc ->
               case :maps.get(:type, run, nil) do
                 type
                 when type in [
                        :inline_image,
                        :inline_block,
                        :inline_positioning_marker,
                        :inline_whitespace_boundary,
                        :soft_break
                      ] ->
                   acc ++ [run]

                 _ ->
                   append_whitespace_collapsed_run(acc, run)
               end
             end)}

          {:error, reason} ->
            {:error, reason}
        end

      %{type: :element, style: %{display: display} = style, children: children} = element
      when display in [:inline_block, :inline_flex, :inline_grid, :inline_table] and
             is_list(children) ->
        style = inline_script_alignment(style, parent_style, children)

        style =
          if display == :inline_table,
            do: Map.put(style, :_table_atomic_context, true),
            else: style

        style =
          if :maps.get(:vertical_align, style, nil) == :text_bottom do
            font = text_font_face(parent_style)

            descent =
              round(
                -font.descent / font.units_per_em * parent_style.font_size / @css_pixel_points
              ) * @css_pixel_points

            Map.put(style, :vertical_align, -descent)
          else
            style
          end

        style =
          if ((Map.has_key?(style, :_color_state) and
                 not :maps.get(:_html_content_skipped, style, false)) or
                Map.has_key?(style, :_file_display)) and
               :maps.get(:vertical_align, style, :baseline) == :middle do
            case HtmlValidator.text_x_height(parent_style) do
              height when is_number(height) ->
                # Blink stores this platform font metric in whole CSS pixels.
                Map.put(
                  style,
                  if(Map.has_key?(style, :_file_display),
                    do: :_file_parent_x_height,
                    else: :_color_parent_x_height
                  ),
                  round(height / @css_pixel_points) * @css_pixel_points
                )

              {:error, _} = error ->
                throw({:render_resource_limit, error})
            end
          else
            style
          end

        inline_children =
          if display == :inline_block and not :maps.get(:_fieldset, style, false) do
            inline_runs(
              children,
              Map.put(
                style,
                :_inline_available_height,
                resolved_content_size(
                  style,
                  :height,
                  :maps.get(:_containing_height, style, nil),
                  nil
                )
              )
            )
          else
            :container
          end

        run =
          case inline_children do
            {:ok, child_runs} ->
              %{
                type: :inline_block,
                text: "",
                style: style,
                runs: child_runs,
                _inline_outer_white_space: :maps.get(:white_space, parent_style, :normal)
              }

            _ ->
              %{
                type: :inline_block,
                text: "",
                style: style,
                children: children,
                _inline_outer_white_space: :maps.get(:white_space, parent_style, :normal)
              }
          end

        run =
          case :maps.get(:position, style, :static) do
            position when position in [:relative, :sticky] ->
              context = %{
                id: System.unique_integer([:positive]),
                style: style,
                positioned_children: :maps.get(:positioned_children, element, [])
              }

              Map.put(run, :inline_positioning_contexts, [context])

            _ ->
              run
          end

        run =
          case element do
            %{tag: <<"h", level>>} when level in ?1..?6 ->
              case StyledText.heading_anchor(element) do
                nil -> run
                heading -> Map.put(run, :outline_anchor, Map.put(heading, :id, make_ref()))
              end

            _ ->
              run
          end

        {:ok, runs ++ [run]}

      %{type: :element, style: %{display: :image, image_display: :inline} = style} ->
        style = inline_script_alignment(style, parent_style)

        parent_x_height =
          if :maps.get(:vertical_align, style, :baseline) == :middle do
            HtmlValidator.text_x_height(parent_style) |> layout_value()
          else
            nil
          end

        {:ok,
         runs ++
           [
             %{
               type: :inline_image,
               text: "",
               _inline_parent_x_height: parent_x_height,
               _inline_outer_white_space: :maps.get(:white_space, parent_style, :normal),
               style: style,
               _inline_available_height: :maps.get(:_inline_available_height, parent_style, nil)
             }
           ]}

      %{type: :element, style: %{display: :none}} ->
        {:ok, runs}

      %{type: :element, style: %{display: :soft_break}, children: []} ->
        {:ok, runs ++ [%{type: :soft_break, text: "", style: text_style(parent_style)}]}

      %{type: :element, style: %{display: :line_break} = style, children: []} ->
        {:ok, runs ++ [%{text: "\n", style: text_style(style), hard_break: true}]}

      _ ->
        {:error, :invalid_layout}
    end
  end

  # Reuse the same parent-font baseline rule for ordinary text, atomic boxes and images.
  defp inline_script_alignment(style, parent_style, children \\ []) do
    case NativeElixirPdfUtilities.Validators.CssBaselineValidator.resolve(
           style,
           parent_style,
           fn -> StyledText.descendant_text(children, :baseline) end
         ) do
      {:ok, resolved} -> resolved
      error -> layout_value(error)
    end
  end

  defp inline_run_width(run, available_width) do
    case run do
      %{_tab_advance: advance, text: text} ->
        if text == "", do: 0.0, else: advance

      %{type: :inline_image, style: style} ->
        margin = Map.get(style, :margin, edges(0.0))

        {content_width, _height} =
          image_content_size(
            style,
            available_width,
            :maps.get(:_inline_available_height, run, nil)
          )

        Map.get(run, :_inline_content_width, content_width) + horizontal_box_size(style) +
          margin.left + margin.right

      %{type: :inline_block, style: style} ->
        margin = Map.get(style, :margin, edges(0.0))

        inline_block_content_width(run, available_width) + horizontal_box_size(style) +
          margin.left + margin.right

      %{type: type} when type in [:inline_positioning_marker, :soft_break] ->
        :maps.get(:_inline_padding_width, run, 0.0)

      _ ->
        inline_text_advance(
          run,
          text_width(run.text, run.style, :maps.get(:_css_break_after, run, false))
        )
    end
  end

  # Reuse the same justification advance for fitting and an already prepared
  # paint plan, without processing its discretionary characters a second time.
  defp inline_text_advance(run, natural) do
    spacing = :maps.get(:_justification_spacing, run.style, 0.0)

    cluster_spacing =
      if spacing == 0,
        do: 0.0,
        else: max(length(NativeGlyphSourceValidator.cluster_boundaries(run)) - 2, 0) * spacing

    natural + cluster_spacing + :maps.get(:_justification_after, run, 0.0)
  end

  # Fixed browser layout precision applies before explicit inline and flex sizes
  # determine alignment and paint. Intrinsic sizes retain their font measurements.
  defp rounded_content_size(style, property, available_size, default) do
    size = resolved_content_size(style, property, available_size, default)

    if is_number(Map.get(style, property)) and is_number(size) do
      # The authored numeric dimension names the border box in this mode.
      # Rounding the already reduced content would shrink an exact outer size.
      box_edges =
        if :maps.get(:box_sizing, style, nil) == :border_box,
          do:
            if(property == :width,
              do: horizontal_box_size(style),
              else: vertical_box_size(style)
            ),
          else: 0.0

      max(
        Float.floor((size + box_edges) / @css_pixel_points * 64) / 64 * @css_pixel_points -
          box_edges,
        0.0
      )
    else
      size
    end
  end

  # A definite or constrained editor height can add or remove the vertical
  # scrollbar. Measure first without it, before fitting text to the client.
  defp prepare_textarea_client(node, available_width) do
    case node do
      %{style: %{_textarea_scroll_extent: ink} = style} ->
        style = %{style | _textarea_gutter: 0.0}

        runs =
          case node do
            %{runs: runs} -> runs
            %{children: children} -> inline_runs(children, style) |> layout_value()
          end

        width = inline_block_content_width(%{style: style, runs: runs}, available_width)
        height = inline_content_height(runs, width, style)
        available_height = Map.get(style, :_containing_height)
        used = resolved_content_size(style, :height, available_height, height)
        scroll_height = editor_intrinsic_size(style, :height, height) + ink

        gutter =
          if scroll_height > used,
            do: NativeElixirPdfUtilities.Validators.ScrollbarValidator.thickness(style),
            else: 0.0

        %{node | style: %{style | _textarea_gutter: gutter}}

      _ ->
        node
    end
  end

  defp editor_client_width(style, width) do
    case style do
      %{_textarea_gutter: gutter} -> max(width - gutter, 0.0)
      %{form_kind: :listbox} -> max(width - 11.25, 0.0)
      _ -> width
    end
  end

  defp inline_block_content_width(run, available_width) do
    case run do
      %{_inline_content_width: width} ->
        width

      %{style: %{_color_state: _} = style} ->
        rounded_content_size(
          style,
          :width,
          available_width,
          max(37.5 - horizontal_box_size(style), 0.0)
        )

      %{style: %{svg_scene: _} = style} ->
        {width, _height} = svg_content_size(style, available_width)
        width

      %{style: %{embedded_document: _surface} = style} ->
        rounded_content_size(
          style,
          :width,
          available_width,
          elem(EmbeddedViewportValidator.intrinsic_size(), 0)
        )

      _ ->
        style = Map.fetch!(run, :style)

        default_width =
          case {NativeElixirPdfUtilities.Validators.CssContainmentValidator.intrinsic(
                  style,
                  :width
                ), run} do
            {width, _} when is_number(width) ->
              width

            {nil, %{runs: runs}} ->
              runs
              |> inline_lines(nil, false)
              |> Enum.map(&intrinsic_inline_line_width(&1, available_width))
              |> Enum.max(fn -> 0.0 end)

            {nil, %{children: children}} ->
              intrinsic_width =
                case :maps.get(:display, style, nil) do
                  :inline_table ->
                    formed = HtmlTableValidator.form(children, style) |> layout_value()
                    count = max(table_column_count(formed.rows), length(formed.columns))
                    collapse = :maps.get(:border_collapse, style, :separate)

                    spacing =
                      if collapse == :collapse,
                        do: 0.0,
                        else:
                          Float.floor(
                            elem(Map.get(style, :border_spacing, {1.5, 1.5}), 0) /
                              @css_pixel_points
                          ) * @css_pixel_points

                    widths = fn kind ->
                      table_column_widths(
                        formed.rows,
                        formed.columns,
                        count,
                        0.0,
                        :auto,
                        collapse,
                        spacing,
                        kind
                      )
                      |> Enum.sum()
                    end

                    if count == 0,
                      do: {0.0, 0.0},
                      else:
                        {widths.(:min_content) + spacing * (count + 1),
                         widths.(:max_content) + spacing * (count + 1)}

                  :inline_grid ->
                    style = GridTracks.expand(style, nil, nil)
                    {:ok, items} = grid_items(children)
                    items = Enum.map(items, &GridTracks.place_lines(&1, style))
                    {items, style} = GridTracks.prepend_implicit(items, style)
                    placed = place_grid_items(items, style)
                    count = grid_axis_count(placed, style, :column)
                    tracks = grid_tracks(style, :column, count)

                    intrinsics =
                      grid_axis_intrinsics(placed, tracks, grid_column_gap(style), :column)

                    sizes =
                      resolve_grid_columns(
                        tracks,
                        intrinsics,
                        nil,
                        grid_column_gap(style),
                        :flex_start
                      )

                    grid_tracks_size(sizes, grid_column_gap(style))

                  :inline_flex ->
                    axis = flex_main_axis(style)

                    intrinsic_children =
                      if axis == :column do
                        # Flex basis controls the vertical main axis in a
                        # column, so horizontal intrinsic sizing uses width.
                        Enum.map(children, fn child ->
                          %{child | style: Map.delete(child.style, :flex_basis)}
                        end)
                      else
                        children
                      end

                    {:ok, items} = flex_items(intrinsic_children, :row, nil, nil)

                    if axis == :row do
                      Enum.sum(Enum.map(items, & &1.outer_main)) +
                        flex_main_gap(style) * max(length(items) - 1, 0)
                    else
                      Enum.max(Enum.map(items, & &1.outer_main), fn -> 0.0 end)
                    end

                  _ ->
                    flex_block_intrinsic_width(children)
                end

              intrinsic_width
          end

        margin = Map.get(style, :margin, edges(0.0))

        {minimum, preferred} =
          case default_width do
            {minimum, maximum} -> {minimum, maximum}
            width -> {0.0, width}
          end

        default_width =
          case available_width do
            width when is_number(width) ->
              available_content_width =
                max(width - horizontal_box_size(style) - margin.left - margin.right, 0.0)

              max(minimum, min(preferred, available_content_width))

            _ ->
              preferred
          end

        rounded_content_size(style, :width, available_width, default_width)
    end
  end

  # Measurements are attached to the atomic run and reused by its line and paint.
  # A baseline follows normal flow, independent of the declared content height.
  defp measure_inline_block(run, available_width) do
    # Atomic inline layout has no page fragmentation, even when a valid
    # prepared descendant omitted inherited style transport fields.
    FloatLayout.with_context(fn ->
      HtmlTableValidator.with_layout_context(:surface, fn ->
        do_measure_inline_block(run, available_width)
      end)
    end)
  end

  defp do_measure_inline_block(run, available_width) do
    run = prepare_textarea_client(run, available_width)
    style = run.style
    content_width = inline_block_content_width(run, available_width)

    {intrinsic_height, first_baseline, baseline, lines} =
      case run do
        %{style: %{_color_state: _}} ->
          {max(10.5 - vertical_box_size(style), 0.0), nil, nil, nil}

        %{style: %{_file_display: display}} ->
          {display.intrinsic_height, display.baseline, display.baseline, nil}

        %{style: %{_temporal_display: display}} ->
          baseline =
            (display.intrinsic_height - display.editor_height) / 2 + 0.75 + display.baseline_depth

          {display.intrinsic_height, baseline, baseline, nil}

        %{style: %{_math_box: measured}} ->
          {measured.ascent + measured.descent, measured.ascent, measured.ascent, nil}

        %{style: %{embedded_document: _surface}} ->
          {elem(EmbeddedViewportValidator.intrinsic_size(), 1), nil, nil, nil}

        %{style: %{svg_scene: _} = style} ->
          {_width, height} = svg_content_size(style, available_width)
          {height, nil, nil, nil}

        %{runs: runs} ->
          client_width = max(content_width - Map.get(style, :_textarea_gutter, 0.0), 0.0)
          lines = inline_lines(runs, client_width)

          has_flow_line =
            :maps.get(:form_kind, style, nil) in [:text, :input_button, :select] or
              Enum.any?(lines, &(&1 != [])) or Enum.any?(runs, &String.contains?(&1.text, "\n"))

          height =
            if has_flow_line,
              do: inline_content_height(runs, lines, style, client_width),
              else: 0.0

          baseline =
            if not has_flow_line do
              nil
            else
              last = List.last(lines)

              height - inline_line_height(last, style, content_width) +
                inline_line_baseline_depth(last, style)
            end

          {height, if(has_flow_line, do: inline_line_baseline_depth(List.first(lines), style)),
           baseline, lines}

        %{children: children} ->
          key = {__MODULE__, :baseline_measurement}
          previous = Process.get(key)
          reference = make_ref()
          children = inline_baseline_children(children, reference)
          measured_style = Map.put(style, :_measure_inline_baseline, reference)
          Process.put(key, reference)

          try do
            result =
              if style.display in [:inline_flex, :inline_grid, :inline_table] do
                box_width = content_width + horizontal_box_size(style)

                measured_style =
                  measured_style
                  |> Map.put(:margin, edges(0.0))
                  |> Map.put(:width, declared_size_for_border_box(style, :width, box_width))

                with {:ok, boxes, next_y} <-
                       layout_block(
                         %{type: :element, style: measured_style, children: children},
                         0.0,
                         0.0,
                         box_width
                       ) do
                  offset =
                    Map.get(style, :padding, edges(0.0)).top +
                      Map.get(style, :border_widths, edges(0.0)).top

                  boxes =
                    Enum.map(boxes, fn box ->
                      if Map.has_key?(box, :_measured_baseline),
                        do: Map.update!(box, :_measured_baseline, &(&1 + offset)),
                        else: box
                    end)

                  {:ok, boxes, -next_y - vertical_box_size(style)}
                end
              else
                layout_block_content(children, measured_style, 0.0, 0.0, content_width, %{})
              end

            case result do
              {:ok, boxes, height} ->
                first = Enum.find(boxes, &Map.has_key?(&1, :_measured_baseline))
                last = Enum.find(Enum.reverse(boxes), &Map.has_key?(&1, :_measured_baseline))

                {height, if(first, do: -first._measured_baseline, else: nil),
                 if(last, do: -last._measured_baseline, else: nil), nil}

              {:error, _reason} ->
                {0.0, nil, nil, nil}
            end
          after
            if previous == nil, do: Process.delete(key), else: Process.put(key, previous)
          end
      end

    baseline =
      case :maps.get(:baseline_source, style, :auto) do
        :first -> first_baseline
        :last -> baseline
        :auto -> if style.display == :inline_table, do: first_baseline, else: baseline
      end

    content_height =
      rounded_content_size(
        style,
        :height,
        :maps.get(:_containing_height, style, nil),
        intrinsic_height
      )

    margin = Map.get(style, :margin, edges(0.0))
    padding = Map.get(style, :padding, edges(0.0))
    border = Map.get(style, :border_widths, edges(0.0))

    {first_baseline, baseline} =
      if baseline != nil and :maps.get(:form_kind, style, nil) in [:button, :input_button] do
        offset = button_content_offset(style, content_height, intrinsic_height)
        {first_baseline + offset, baseline + offset}
      else
        {first_baseline, baseline}
      end

    # TextField controls propagate their inner editor baseline. Their clipping
    # does not trigger ordinary inline-block bottom-edge synthesis.
    baseline =
      if :maps.get(:form_kind, style, nil) in [:text, :select] and baseline != nil,
        do:
          baseline +
            NativeElixirPdfUtilities.Validators.HtmlFormValidator.initial_control_content_offset(
              style,
              content_height
            ),
        else: baseline

    baseline =
      if Map.has_key?(style, :_temporal_display),
        do:
          (content_height - style._temporal_display.editor_height) / 2 + 0.75 +
            style._temporal_display.baseline_depth,
        else: baseline

    baseline =
      if Map.has_key?(style, :_file_display), do: style._file_display.baseline, else: baseline

    # The empty swatch contributes its margin-edge baseline. The fixed UA
    # wrapper's bottom padding remains below that baseline inside the host.
    baseline =
      if Map.has_key?(style, :_color_state) and
           not :maps.get(:_html_content_skipped, style, false),
         do:
           content_height -
             NativeElixirPdfUtilities.HtmlToPdf.ColorArtwork.wrapper_padding().vertical,
         else: baseline

    parent_x_height =
      Map.get(style, :_file_parent_x_height, :maps.get(:_color_parent_x_height, style, nil))

    baseline =
      if parent_x_height != nil,
        do:
          (content_height + vertical_box_size(style) + parent_x_height) / 2 -
            border.top - padding.top,
        else: baseline

    first_baseline =
      if Map.has_key?(style, :_color_state) and
           not :maps.get(:_html_content_skipped, style, false),
         do: baseline,
         else: first_baseline

    bottom_baseline =
      baseline == nil or
        (:maps.get(:overflow, style, :visible) != :visible and
           :maps.get(:form_kind, style, nil) not in [:text, :select] and
           not Map.has_key?(style, :_number_state) and
           not Map.has_key?(style, :_temporal_display) and
           (not Map.has_key?(style, :_color_state) or
              :maps.get(:_html_content_skipped, style, false)) and
           not Map.has_key?(style, :_file_display))

    first_baseline =
      if Map.has_key?(style, :_temporal_display) or Map.has_key?(style, :_file_display),
        do: baseline,
        else: first_baseline

    first_baseline =
      if baseline == nil,
        do: content_height + vertical_box_size(style) + margin.bottom,
        else: border.top + padding.top + first_baseline

    baseline =
      if bottom_baseline,
        do:
          content_height + vertical_box_size(style) +
            if(Map.has_key?(style, :_range_state), do: 0.0, else: margin.bottom),
        else: border.top + padding.top + baseline

    baseline =
      case :maps.get(:vertical_align, style, nil) do
        offset when is_number(offset) -> baseline + offset
        _ -> baseline
      end

    # Only fractional bottom-edge baselines need additional snapping metadata.
    # Ordinary content baselines and integral pixel depths retain their old shape.
    snap_bottom_baseline =
      if bottom_baseline do
        depth_pixels = (margin.top + baseline) / @css_pixel_points
        depth_pixels != Float.floor(depth_pixels)
      else
        false
      end

    run =
      if snap_bottom_baseline,
        do: Map.put(run, :_inline_bottom_baseline, true),
        else: Map.delete(run, :_inline_bottom_baseline)

    run
    |> Map.put(:_inline_content_width, content_width)
    |> Map.put(:_inline_content_height, content_height)
    |> Map.put(:_inline_baseline_depth, baseline)
    |> Map.put(:_inline_first_baseline_depth, first_baseline)
    |> Map.put(:_inline_lines, lines)
  end

  # Relative paint offsets and positioned descendants do not create flow lines.
  # The measurement copy carries this flag and never becomes rendered artwork.
  defp inline_baseline_children(children, reference) do
    Enum.map(children, fn child ->
      child = Map.delete(child, :positioned_children)

      style = Map.put(child.style, :_measure_inline_baseline, reference)

      style =
        if :maps.get(:position, style, nil) == :relative,
          do: Map.put(style, :position, :static),
          else: style

      child = Map.put(child, :style, style)

      case child do
        %{children: children} ->
          Map.put(child, :children, inline_baseline_children(children, reference))

        _ ->
          child
      end
    end)
  end

  defp normalize_inline_whitespace(text, style) do
    NativeGlyphSourceValidator.normalize_text(text, style)
  end

  defp append_whitespace_collapsed_run(runs, %{text: text} = run) do
    previous =
      runs
      |> Enum.reverse()
      |> Enum.find(fn previous ->
        :maps.get(:type, previous, nil) != :soft_break and
          not :maps.get(:_empty_inline_strut, previous, false)
      end)

    text =
      case previous do
        %{text: previous_text, style: previous_style}
        when run.style.white_space not in [:pre, :pre_wrap, :break_spaces] and
               previous_style.white_space not in [:pre, :pre_wrap, :break_spaces] ->
          case previous_text != "" and :binary.last(previous_text) in [32, 9, 10, 12, 13] do
            true -> String.replace(text, ~r/^[ \t\f]+/u, "")
            false -> text
          end

        _ ->
          text
      end

    run = NativeGlyphSourceValidator.trim_run(run, text)

    case List.last(runs) do
      %{text: previous_text} = previous ->
        same_format? =
          Map.drop(previous, [
            :text,
            :source_glyph_characters,
            :bidi_characters,
            :publishing_characters,
            :generated_characters
          ]) ==
            Map.drop(run, [
              :text,
              :source_glyph_characters,
              :bidi_characters,
              :publishing_characters,
              :generated_characters
            ])

        join? =
          if same_format? and not :maps.get(:_quote_shaping, run.style, false) do
            NativeElixirPdfUtilities.Validators.HtmlLineBreakValidator.transparent_format_boundary?(
              previous_text,
              text,
              run.style
            )
            |> layout_value()
          else
            false
          end

        if same_format? and (:maps.get(:_quote_shaping, run.style, false) or join?) do
          List.replace_at(runs, -1, NativeGlyphSourceValidator.merge_runs(previous, run))
        else
          runs ++ [run]
        end

      _ ->
        runs ++ [run]
    end
  end

  defp trim_leading_inline_whitespace(text) do
    case text do
      <<first, _rest::binary>> when first in [32, 9, 10, 12, 13] ->
        String.replace(text, ~r/^[ \t\n\f\r]+/u, "")

      _ ->
        text
    end
  end

  defp trim_trailing_inline_text(text) do
    # Callers discard empty and whitespace-only runs before trimming text.
    # A single trailing separator needs no regex. Longer runs retain the regex,
    # including its ability to match before a final LF without removing that LF.
    cond do
      :binary.last(text) in [32, 9, 12, 13] and
          (byte_size(text) == 1 or
             :binary.at(text, byte_size(text) - 2) not in [32, 9, 12, 13]) ->
        binary_part(text, 0, byte_size(text) - 1)

      :binary.last(text) in [32, 9, 10, 12, 13] ->
        String.replace(text, ~r/[ \t\f\r]+$/u, "")

      true ->
        text
    end
  end

  @spec text_box(%{text: String.t(), style: map()}, number(), number(), number()) :: box()
  defp text_box(run, x, y, width) do
    style = run.style
    font_face = text_font_face(style)
    plan = inline_display_plan(run.text, style, :maps.get(:_css_break_after, run, false))

    plan =
      if Map.has_key?(run, :_tab_actual_text),
        do: %{plan | actual_text: run._tab_actual_text},
        else: plan

    plan =
      case :maps.get(:hyphenation_characters, run, nil) do
        characters when is_list(characters) ->
          actual =
            characters |> Enum.reject(& &1.generated?) |> Enum.map_join(&<<&1.codepoint::utf8>>)

          %{plan | actual_text: actual}

        _ ->
          plan
      end

    plan =
      case run do
        %{generated_characters: characters} ->
          %{
            plan
            | actual_text:
                Enum.map_join(characters, fn char -> Enum.map_join(char.fragments, & &1.text) end)
          }

        _ ->
          plan
      end

    box = %{
      type: HtmlValidator.reserve_layout_box(:text),
      text: plan.text,
      x: x,
      y: y,
      snap_to_css_pixel_grid: true,
      width: width,
      annotation_width:
        Map.get_lazy(run, :_tab_advance, fn ->
          inline_text_advance(%{run | text: plan.text}, prepared_text_width(plan.text, style))
        end),
      font: Font.pdf_name(font_face),
      font_face: font_face,
      font_size: Map.fetch!(style, :font_size),
      letter_spacing: :maps.get(:letter_spacing, style, 0.0),
      line_height: Map.fetch!(style, :line_height),
      color: Map.fetch!(style, :color)
    }

    box =
      case style do
        %{_contents_heading: anchor} ->
          if String.trim(plan.text) == "", do: box, else: Map.put(box, :outline_anchor, anchor)

        _ ->
          box
      end

    box =
      case style do
        %{text_fill_color: :current_color} -> box
        %{text_fill_color: :transparent} -> %{box | color: {0.0, 0.0, 0.0, 0.0}}
        %{text_fill_color: color} -> %{box | color: color}
        _ -> box
      end

    box =
      case style do
        %{text_stroke_width: width} when width > 0 ->
          color =
            case Map.get(style, :text_stroke_color, :current_color) do
              :current_color -> style.color
              :transparent -> {0.0, 0.0, 0.0, 0.0}
              color -> color
            end

          box |> Map.put(:text_stroke_width, width) |> Map.put(:text_stroke_color, color)

        _ ->
          box
      end

    box =
      case :maps.get(:word_spacing, style, 0.0) do
        spacing when spacing == 0 -> box
        spacing -> Map.put(box, :word_spacing, spacing)
      end

    box =
      case :maps.get(:_justification_spacing, style, 0.0) do
        spacing when spacing == 0 -> box
        spacing -> Map.put(box, :_justification_spacing, spacing)
      end

    box =
      case :maps.get(:_justification_boundaries, run, []) do
        [] -> box
        boundaries -> Map.put(box, :_justification_boundaries, boundaries)
      end

    box =
      case :maps.get(:source_glyph_characters, run, nil) do
        characters when is_list(characters) ->
          if NativeElixirPdfUtilities.Validators.TextShapingValidator.required?(
               font_face,
               plan.text
             ) do
            Map.put(
              box,
              :_shaping_characters,
              NativeGlyphSourceValidator.display_characters(characters, plan)
            )
          else
            box
          end

        _ ->
          box
      end

    box =
      if :maps.get(:direction, style, :ltr) == :rtl,
        do: Map.put(box, :bidi_direction, :rtl),
        else: box

    box =
      case :maps.get(:bidi_characters, run, nil) do
        records when is_list(records) and records != [] ->
          characters = Enum.map(records, &%{displayed: <<&1.codepoint::utf8>>, fragments: [&1]})
          selected = NativeGlyphSourceValidator.display_characters(characters, plan)
          levels = Enum.map(selected, fn character -> hd(character.fragments).level end)
          Map.put(box, :bidi_levels, levels)

        _ ->
          box
      end

    box =
      case {:maps.get(:_hyphenation_source, run, nil),
            :maps.get(:hyphenation_characters, run, nil)} do
        {source, [_ | _] = characters} when is_map(source) ->
          Map.merge(box, %{
            _hyphenation_source: source,
            _hyphenation_range: {hd(characters).start, List.last(characters).end}
          })

        _ ->
          box
      end

    native_glyph_runs =
      NativeGlyphSourceValidator.paint_runs(
        run,
        font_face,
        :maps.get(:letter_spacing, style, 0.0),
        plan
      )

    box =
      case run do
        %{publishing_characters: characters} ->
          ranges =
            characters
            |> Enum.flat_map(& &1.fragments)
            |> Enum.reduce(%{}, fn fragment, acc ->
              Map.update(acc, fragment.id, fragment.offset + 1, &max(&1, fragment.offset + 1))
            end)

          Map.put(box, :publishing_text_ranges, ranges)

        _ ->
          box
      end

    box =
      if native_glyph_runs == [],
        do: box,
        else: Map.put(box, :native_glyph_runs, native_glyph_runs)

    box =
      if plan.text != plan.actual_text or Map.has_key?(run, :_hyphenation_source),
        do: Map.put(box, :_css_actual_text, plan.actual_text),
        else: box

    box =
      if :maps.get(:_overflow_marker, style, false),
        do: Map.put(box, :_overflow_marker, true),
        else: box

    box =
      case style do
        %{_math_native_group: group, _math_original_characters: characters} ->
          box
          |> Map.put(:_math_group, group)
          |> Map.put(:_math_actual_source, :maps.get(:_math_native_actual_source, style, nil))
          |> Map.put(
            :_math_actual_text,
            run.text |> String.codepoints() |> Enum.map_join(&Map.get(characters, &1, &1))
          )

        _ ->
          box
      end

    box =
      box
      |> Map.put(:form_owner, :maps.get(:_form_owner, style, nil))
      |> Map.merge(Map.take(style, [:link_destination]))
      |> Map.put(:initial_option_id, :maps.get(:_initial_option_id, style, nil))

    box =
      case :maps.get(:link_url, style, nil) do
        link_url when is_binary(link_url) -> Map.put(box, :link_url, link_url)
        _ -> box
      end

    box
    |> SemanticStructure.paint(style)
    |> NativeElixirPdfUtilities.HtmlToPdf.Visibility.mark(style)
  end

  @doc "Paints a validator-prepared CSS background in an already allocated content rectangle."
  @spec paint_background(map(), number(), number(), number(), number()) :: [map()]
  def paint_background(style, x, y, width, height) do
    background_box(style, x, y, width, height)
  end

  # Native gauge artwork shares the normal box path across inline, block, flex,
  # grid and positioned layout. The state is canonical validator output.
  defp column_rule_boxes(style, x, y, height) do
    width = Map.get(style, :column_rule_width, 2.25)
    rule_style = Map.get(style, :column_rule_style, :none)

    if width > 0 and rule_style not in [:none, :hidden] do
      rule =
        style
        |> Map.put(:background_color, nil)
        |> Map.put(:background_image, nil)
        |> Map.delete(:background_images)
        |> Map.put(:border_widths, %{top: 0.0, right: 0.0, bottom: 0.0, left: width})
        |> Map.put(:border_styles, %{top: :none, right: :none, bottom: :none, left: rule_style})
        |> Map.put(:border_colors, %{
          top: nil,
          right: nil,
          bottom: nil,
          left:
            case Map.get(style, :column_rule_color, :current_color) do
              :current_color -> style.color
              color -> color
            end
        })
        |> Map.put(:border_radius, 0.0)

      background_box(rule, x - width / 2, y - height, width, height)
    else
      []
    end
  end

  defp background_box(style, x, y, width, height) do
    background_style =
      if Map.has_key?(style, :_range_state) and style.appearance == :auto do
        style
        # Preserve the host rectangle after static embedded transport removes
        # form metadata. Its transparent fill carries geometry without ink.
        |> Map.put(:background_color, {0.0, 0.0, 0.0, 0.0})
        |> Map.put(:background_image, nil)
        |> Map.delete(:background_images)
        |> Map.put(:border_styles, edges(:none))
      else
        style
      end

    background = css_background_box(background_style, x, y, width, height)

    background =
      if Map.has_key?(style, :embedded_document) or
           match?(%{svg_document_image: _}, :maps.get(:image, style, nil)),
         do:
           Enum.map(background, fn box ->
             if :maps.get(:role, box, nil) == :iframe_border,
               do: box,
               else: Map.put(box, :role, :embedded_host_background)
           end),
         else: background

    background =
      if Map.has_key?(style, :_temporal_display),
        do:
          background ++
            NativeElixirPdfUtilities.HtmlToPdf.TemporalArtwork.boxes(style, x, y, width, height),
        else: background

    background =
      if Map.has_key?(style, :_file_display),
        do:
          (background ++
             NativeElixirPdfUtilities.HtmlToPdf.FileArtwork.boxes(style, x, y, width, height))
          |> NativeElixirPdfUtilities.HtmlToPdf.ControlArtwork.paint_parts(style),
        else: background

    background =
      if Map.has_key?(style, :_color_state) and
           not :maps.get(:_html_content_skipped, style, false),
         do:
           (background ++
              NativeElixirPdfUtilities.HtmlToPdf.ColorArtwork.boxes(style, x, y, width, height))
           |> NativeElixirPdfUtilities.HtmlToPdf.ControlArtwork.paint_parts(style),
         else: background

    background =
      if Map.has_key?(style, :_range_state) do
        (background ++
           NativeElixirPdfUtilities.HtmlToPdf.RangeArtwork.boxes(
             style,
             x,
             y,
             width,
             height
           ))
        |> NativeElixirPdfUtilities.HtmlToPdf.ControlArtwork.paint_parts(style)
      else
        background
      end

    background =
      if :maps.get(:form_kind, style, nil) == :select and
           :maps.get(:appearance, style, :auto) != :none and
           width > 0 and
           height > 0 do
        # NativeThemeBase::PaintMenuList and ThemePainterDefault::SetupMenuListArrow:
        # an open 8px by 4px chevron stroked at 2px in the fixed 16px arrow area.
        arrow = %{
          type: HtmlValidator.reserve_layout_box(:rect),
          x: x + width - style.border_widths.right - 9.0,
          y: y + height / 2 - 1.5,
          width: 6.0,
          height: 3.0,
          border_radius: 0.0,
          fill_color: nil,
          stroke_color:
            if(get_in(style, [:_form_control, :initial_state, :disabled]),
              do: {128 / 255, 128 / 255, 128 / 255},
              else: {0, 0, 0}
            ),
          stroke_width: 1.5,
          shape: {:chevron, :down},
          clip: %{x: x, y: y, width: width, height: height},
          form_owner: :maps.get(:_form_owner, style, nil),
          role: :select_arrow
        }

        background ++ [arrow]
      else
        background
      end

    background =
      background ++
        Enum.map(
          NativeElixirPdfUtilities.Validators.HtmlFormValidator.initial_resizer_strokes(
            style,
            width,
            height
          ),
          fn stroke ->
            size = stroke.size * @css_pixel_points

            %{
              type: HtmlValidator.reserve_layout_box(:rect),
              role: :textarea_resizer,
              x: x + width - style.border_widths.right - stroke.left * @css_pixel_points,
              y: y + style.border_widths.bottom + stroke.bottom * @css_pixel_points,
              width: size,
              height: size,
              fill_color: nil,
              stroke_color: stroke.color,
              stroke_width: @css_pixel_points,
              border_radius: 0.0,
              shape: {:diagonal, :up},
              clip: %{x: x, y: y, width: width, height: height},
              snap_to_css_pixel_grid: true,
              form_owner: :maps.get(:_form_owner, style, nil)
            }
          end
        )

    background =
      case :maps.get(:_gauge, style, nil) do
        nil ->
          background

        gauge ->
          padding = Map.get(style, :padding, edges(0.0))
          border = Map.get(style, :border_widths, edges(0.0))

          content_width =
            max(width - padding.left - padding.right - border.left - border.right, 0.0)

          content_height =
            max(height - padding.top - padding.bottom - border.top - border.bottom, 0.0)

          content_x = x + border.left + padding.left
          content_y = y + border.bottom + padding.bottom

          (background ++
             NativeElixirPdfUtilities.HtmlToPdf.GaugeArtwork.boxes(
               gauge,
               style,
               content_x,
               content_y,
               content_width,
               content_height
             ))
          |> NativeElixirPdfUtilities.HtmlToPdf.ControlArtwork.paint_parts(style)
      end

    background =
      case :maps.get(:_stacking_order, style, nil) do
        nil -> background
        order -> Enum.map(background, &Map.put(&1, :_stacking_background_order, order))
      end

    Enum.map(background, &NativeElixirPdfUtilities.HtmlToPdf.Visibility.mark(&1, style))
  end

  @spec background_box(map(), number(), number(), number(), number()) :: [box()]
  defp css_background_box(style, x, y, width, height) do
    border_widths = Map.get(style, :border_widths, edges(0.0))
    border_styles = Map.get(style, :border_styles, edges(:solid))

    border_colors =
      Map.get(style, :border_colors, edges(Map.get(style, :border_color, {0, 0, 0})))

    stroke_width = Enum.max(Map.values(border_widths))
    fill_color = :maps.get(:background_color, style, nil)

    border_visible? = visible_border?(border_widths, border_styles, border_colors)

    # Keep layout accounting even when no paint or form box is needed.
    type = HtmlValidator.reserve_layout_box(:rect)

    if width > 0 and height > 0 and
         (fill_color != nil or border_visible? or :maps.get(:background_image, style, nil) != nil or
            Map.get(style, :border_image_source) != nil or
            Map.has_key?(style, :background_images) or
            NativeElixirPdfUtilities.HtmlToPdf.CssBoxPaint.present?(style) or
            !!:maps.get(:_form_control, style, nil) or Map.has_key?(style, :_initial_option_id)) do
      rect = %{
        type: type,
        paint_layer: :container_background,
        snap_to_css_pixel_grid: true,
        x: x,
        y: y,
        width: width,
        height: height,
        fill_color: fill_color,
        stroke_color: Map.get(style, :border_color, {0, 0, 0}),
        stroke_width: stroke_width,
        border_widths: border_widths,
        border_colors: border_colors,
        border_styles: border_styles,
        border_radius: :maps.get(:border_radius, style, 0.0),
        form_control: :maps.get(:_form_control, style, nil),
        form_owner: :maps.get(:_form_owner, style, nil),
        initial_option_id: :maps.get(:_initial_option_id, style, nil)
      }

      rect = if rect.form_control, do: SemanticStructure.paint(rect, style), else: rect

      rect =
        case NativeElixirPdfUtilities.Validators.CssBorderRadiusValidator.used_radii(
               style,
               width,
               height
             ) do
          {:ok, nil} -> rect
          {:ok, radii} -> Map.put(rect, :border_radii, radii)
          error -> throw({:render_resource_limit, error})
        end

      rect =
        cond do
          :maps.get(:_iframe_border, style, false) ->
            Map.put(rect, :role, :iframe_border)

          :maps.get(:form_kind, style, nil) == :listbox ->
            Map.put(rect, :role, :native_listbox)

          Map.has_key?(style, :_color_state) and :maps.get(:_native_menu, style, false) and
              style.border_radius == 0 ->
            # Chromium NativeThemeBase::PaintButton uses an antialiased 1px
            # stroke around a half-border inset, unlike TextField's hairline.
            color =
              {118 / 255, 118 / 255, 118 / 255,
               if(:maps.get(:_color_disabled, style, false), do: 0.3, else: 1.0)}

            # NativeThemeBase::PaintButton paints only a solid fill below
            # its fixed 5 CSS-pixel minimum for rounded button decoration.
            if width < 3.75 or height < 3.75 do
              %{
                rect
                | border_radius: 0.0,
                  stroke_width: 0.0,
                  border_widths: edges(0.0),
                  border_styles: edges(:none),
                  stroke_color: nil,
                  border_colors: edges(nil)
              }
            else
              %{
                rect
                | border_radius: 1.875,
                  fill_color: {239 / 255, 239 / 255, 239 / 255},
                  stroke_width: if(border_visible?, do: @css_pixel_points, else: 0.0),
                  stroke_color: color,
                  border_colors: edges(color)
              }
            end
            |> Map.put(:role, :native_color_button)

          :maps.get(:_native_menu, style, false) and style.border_radius == 0 ->
            # NativeThemeBase paints a 2px radius on a half-border inset.
            # The native 1px non-AA stroke passes through ScopedRasterFlags
            # at the fixed 0.75 CSS-to-point scale: hairline, alpha *= 0.75.
            alpha =
              cond do
                :maps.get(:form_kind, style, nil) == :select and
                    get_in(style, [:_form_control, :initial_state, :disabled]) ->
                  77 / 255 * @css_pixel_points

                (Map.has_key?(style, :_number_state) and
                   get_in(style, [:_form_control, :initial_state, :disabled])) or
                  :maps.get(:_temporal_disabled, style, false) or
                    :maps.get(:_color_disabled, style, false) ->
                  0.3 * @css_pixel_points

                true ->
                  @css_pixel_points
              end

            color =
              if Map.get(style, :color_scheme) == :dark,
                do: {133 / 255, 133 / 255, 133 / 255, alpha},
                else: {118 / 255, 118 / 255, 118 / 255, alpha}

            %{
              rect
              | border_radius: 1.5 + @css_pixel_points / 2,
                fill_color:
                  if(
                    Map.get(style, :color_scheme) == :dark or
                      Map.has_key?(style, :_temporal_display) or
                      Map.has_key?(style, :_color_state),
                    do: fill_color,
                    else:
                      if(fill_color,
                        do:
                          if(
                            :maps.get(:form_kind, style, nil) == :select and
                              get_in(style, [:_form_control, :initial_state, :disabled]),
                            do: {1.0, 1.0, 1.0, 153 / 255},
                            else: {1.0, 1.0, 1.0}
                          ),
                        else: nil
                      )
                  ),
                stroke_width: if(border_visible?, do: @css_pixel_points, else: 0.0),
                stroke_color: color,
                border_colors: edges(color)
            }
            |> Map.put(:role, :native_menu)

          Map.has_key?(style, :_temporal_display) and style.border_radius > 0 ->
            Map.put(rect, :role, :temporal_host)

          (Map.has_key?(style, :_image_input_state) or Map.has_key?(style, :_color_state)) and
              style.border_radius > 0 ->
            Map.put(rect, :role, :css_control_host)

          :maps.get(:form_kind, style, nil) == :select ->
            Map.put(rect, :role, :css_menu)

          true ->
            rect
        end

      rect =
        if :maps.get(:form_kind, style, nil) == :select and
             :maps.get(:appearance, style, :auto) != :none and
             rect.border_radius > 0 and
             Enum.any?(Map.values(border_styles), &(&1 in [:dashed, :dotted])) do
          Map.put(rect, :native_menu_clip, %{
            x: x,
            y: y,
            width: width,
            height: height,
            border_radius: rect.border_radius
          })
        else
          rect
        end

      paint_style = style

      style =
        if Map.get(style, :border_image_source) != nil,
          do: Map.put(style, :border_widths, border_widths),
          else: style

      rect =
        if Map.get(style, :border_image_source) != nil,
          do: %{rect | stroke_color: nil, stroke_width: 0.0, border_colors: edges(nil)},
          else: rect

      artwork =
        if NativeElixirPdfUtilities.HtmlToPdf.CssBackground.layered?(style) do
          NativeElixirPdfUtilities.HtmlToPdf.CssBackground.boxes(style, rect)
        else
          case :maps.get(:background_image, style, nil) do
            nil ->
              case {fill_color, border_visible?} do
                {nil, false} ->
                  if :maps.get(:_form_control, style, nil),
                    do: [rect],
                    else: [%{rect | fill_color: {0.0, 0.0, 0.0, 0.0}}]

                _ ->
                  if :maps.get(:role, rect, nil) == :native_menu and
                       :maps.get(:form_kind, style, nil) == :select and
                       get_in(style, [:_form_control, :initial_state, :disabled]) do
                    # NativeThemeBase first paints its disabled lighten layer, then
                    # the translucent checkbox-background fill, within the same group.
                    lighten =
                      rect
                      |> Map.put(:type, HtmlValidator.reserve_layout_box(:rect))
                      |> Map.put(:fill_color, {169 / 255, 169 / 255, 169 / 255, 51 / 255})
                      |> Map.put(:stroke_color, nil)
                      |> Map.put(:border_colors, edges(nil))
                      |> Map.delete(:form_control)

                    [lighten, rect]
                  else
                    [rect]
                  end
              end

            image ->
              fill_boxes =
                case fill_color do
                  nil ->
                    []

                  _ ->
                    [
                      %{rect | stroke_color: nil, stroke_width: 0.0, border_widths: edges(0.0)}
                    ]
                end

              border_boxes =
                case border_visible? do
                  true -> [%{rect | fill_color: nil}]
                  false -> []
                end

              fill_boxes ++
                background_image_boxes(style, image, x, y, width, height, border_widths) ++
                border_boxes
          end
        end

      artwork =
        if Map.get(paint_style, :border_image_source) != nil,
          do:
            Enum.reject(artwork, fn box ->
              box.type == :rect and box.fill_color == nil and box.stroke_color == nil and
                Map.get(box, :form_control) == nil
            end) ++
              NativeElixirPdfUtilities.HtmlToPdf.CssBorderImage.boxes(paint_style, %{
                rect
                | border_widths: border_widths
              }),
          else: artwork

      artwork =
        if is_map_key(paint_style, :border_shape) or is_map_key(paint_style, :border_limit) or
             is_map_key(paint_style, :border_top_clip) or
             is_map_key(paint_style, :border_right_clip) or
             is_map_key(paint_style, :border_bottom_clip) or
             is_map_key(paint_style, :border_left_clip) or
             is_map_key(paint_style, :corner_top_left_shape) or
             is_map_key(paint_style, :corner_top_right_shape) or
             is_map_key(paint_style, :corner_bottom_right_shape) or
             is_map_key(paint_style, :corner_bottom_left_shape),
           do: NativeElixirPdfUtilities.HtmlToPdf.BorderShape.apply(paint_style, rect, artwork),
           else: artwork

      if NativeElixirPdfUtilities.HtmlToPdf.CssBoxPaint.present?(paint_style),
        do: NativeElixirPdfUtilities.HtmlToPdf.CssBoxPaint.boxes(paint_style, rect, artwork),
        else: artwork
    else
      []
    end
  end

  # A validated zero extent preserves layout space but has no image paint area.
  # Share this decision between normal and flex/grid image placement.
  defp fitted_image_boxes(style, x, y, width, height, image, layout_context \\ nil) do
    boxes = fitted_image_paints(style, x, y, width, height, image, layout_context)

    case Map.fetch(style, :_generated_alternative) do
      {:ok, text} when boxes != [] ->
        [
          %{
            type: HtmlValidator.reserve_layout_box(:drawing_group),
            transform: {1, 0, 0, 1, 0, 0},
            x: x,
            y: y,
            width: width,
            height: height,
            actual_text: text,
            boxes: boxes
          }
        ]

      _ ->
        boxes
    end
  end

  defp fitted_image_paints(style, x, y, width, height, image, layout_context) do
    if width > 0 and height > 0 do
      box =
        case {:maps.get(:_responsive_image, style, nil), image} do
          {request, _} when is_map(request) ->
            %{
              type: HtmlValidator.reserve_layout_box(:responsive_image),
              role: :responsive_image,
              responsive_style: style,
              x: x,
              y: y,
              width: width,
              height: height
            }

          {_, image} ->
            case :maps.get(:svg_document_image, image, nil) do
              identity when is_reference(identity) ->
                case NativeElixirPdfUtilities.HtmlToPdf.SvgDocumentImage.compose(
                       image,
                       width,
                       height,
                       layout_context
                     ) do
                  {:ok, :skipped} ->
                    nil

                  {:ok, raster} ->
                    fitted_image_box(
                      Map.put(style, :object_fit, :fill),
                      x,
                      y,
                      width,
                      height,
                      raster
                    )

                  {:error, _} = error ->
                    throw({:render_resource_limit, error})
                end

              _ ->
                case image_view_box(style, image) do
                  nil ->
                    fitted_image_box(style, x, y, width, height, image)

                  {left, top, view_width, view_height} when view_width > 0 and view_height > 0 ->
                    viewed =
                      fitted_image_box(style, x, y, width, height, %{
                        image
                        | width: view_width,
                          height: view_height
                      })

                    sx = viewed.width / view_width
                    sy = viewed.height / view_height

                    cropped = %{
                      viewed
                      | x: viewed.x - left * sx,
                        y: viewed.y + (top + view_height - image.height) * sy,
                        width: image.width * sx,
                        height: image.height * sy,
                        image: image,
                        snap_to_css_pixel_grid: false
                    }

                    view = Map.take(viewed, [:x, :y, :width, :height])

                    [box] =
                      NativeElixirPdfUtilities.HtmlToPdf.DrawingGeometry.clip_boxes(
                        [cropped],
                        view
                      )

                    box

                  _ ->
                    nil
                end
            end
        end

      if is_nil(box) do
        []
      else
        box =
          case {box.type, :maps.get(:_image_map, style, nil)} do
            {:image, model} when is_map(model) ->
              Map.put(box, :_image_map_geometry, %{
                model: model,
                dx: x - box.x,
                dy: y - box.y,
                width: width,
                height: height
              })

            _ ->
              box
          end

        # Inline SVG resolves inherited visibility per scene node, including
        # explicitly visible descendants. An external SVG image remains atomic.
        box =
          if Map.has_key?(style, :svg_scene) and not :maps.get(:_force_hidden, style, false) and
               :maps.get(:visibility, style, nil) != :force_hidden,
             do: box,
             else: NativeElixirPdfUtilities.HtmlToPdf.Visibility.mark(box, style)

        box = SemanticStructure.paint(box, style)

        # Replaced content follows the content-edge curve after subtracting
        # each actual border and padding edge from the host radius.
        if Map.get(style, :border_radius, 0.0) > 0 or Map.has_key?(style, :border_radii) do
          insets =
            Map.new(style.border_widths, fn {side, border} ->
              {side, border + Map.fetch!(style.padding, side)}
            end)

          host = %{
            x: x - insets.left,
            y: y - insets.bottom,
            width: width + insets.left + insets.right,
            height: height + insets.top + insets.bottom,
            border_radius: style.border_radius
          }

          host =
            case NativeElixirPdfUtilities.Validators.CssBorderRadiusValidator.used_radii(
                   style,
                   host.width,
                   host.height
                 ) do
              {:ok, nil} -> host
              {:ok, radii} -> Map.put(host, :border_radii, radii)
              error -> throw({:render_resource_limit, error})
            end

          # This content-edge curve is contained by the rectangular object-fit
          # viewport, so it replaces that clip without adding a second wrapper.
          clip = PageGeometry.inset_rounded_clip(host, insets)

          if :maps.get(:object_view_box, style, :none) != :none,
            do: NativeElixirPdfUtilities.HtmlToPdf.DrawingGeometry.clip_boxes([box], clip),
            else: [Map.put(box, :clip, clip)]
        else
          [box]
        end
      end
    else
      []
    end
  end

  defp image_view_box(style, image) do
    case :maps.get(:object_view_box, style, :none) do
      :none ->
        nil

      view ->
        case NativeElixirPdfUtilities.Validators.CssObjectViewBoxValidator.resolve(
               view,
               image.width,
               image.height,
               style
             ) do
          {:ok, bounds} -> bounds
          {:error, _} = error -> throw({:render_resource_limit, error})
        end
    end
  end

  defp fitted_image_box(style, viewport_x, viewport_y, viewport_width, viewport_height, image) do
    case :maps.get(:object_fit, style, :fill) do
      :fill ->
        %{
          type: HtmlValidator.reserve_layout_box(:image),
          snap_to_css_pixel_grid: true,
          x: viewport_x,
          y: viewport_y,
          width: viewport_width,
          height: viewport_height,
          image: image
        }

      fit when fit in [:contain, :cover, :none, :scale_down] ->
        {natural_width, natural_height} =
          if image.height == 0 do
            # Density correction can zero natural dimensions without removing
            # the oriented image's intrinsic aspect ratio.
            if Map.get(image, :image_orientation, 1) in 5..8,
              do: {image.height_px * 0.75, image.width_px * 0.75},
              else: {image.width_px * 0.75, image.height_px * 0.75}
          else
            {image.width, image.height}
          end

        scale =
          case fit do
            :contain ->
              min(viewport_width / natural_width, viewport_height / natural_height)

            :cover ->
              max(viewport_width / natural_width, viewport_height / natural_height)

            :none ->
              1.0

            :scale_down ->
              min(1.0, min(viewport_width / natural_width, viewport_height / natural_height))
          end

        rendered_width = natural_width * scale
        rendered_height = natural_height * scale

        {horizontal, vertical} =
          Map.get(style, :object_position, {{:percent, 0.5}, {:percent, 0.5}})

        %{
          type: HtmlValidator.reserve_layout_box(:image),
          snap_to_css_pixel_grid: true,
          x: viewport_x + paint_position(horizontal, viewport_width - rendered_width, style),
          y:
            viewport_y + viewport_height - rendered_height -
              paint_position(vertical, viewport_height - rendered_height, style),
          width: rendered_width,
          height: rendered_height,
          image: image,
          clip: %{x: viewport_x, y: viewport_y, width: viewport_width, height: viewport_height}
        }
    end
  end

  defp background_image_boxes(style, image, x, y, width, height, border_widths) do
    area_x = x + border_widths.left
    area_y = y + border_widths.bottom
    area_width = max(width - border_widths.left - border_widths.right, 0.0)
    area_height = max(height - border_widths.top - border_widths.bottom, 0.0)
    {tile_width, tile_height} = background_image_size(style, image, area_width, area_height)
    {horizontal, vertical} = :maps.get(:background_position, style, nil)
    initial_x = area_x + paint_position(horizontal, area_width - tile_width, style)

    initial_y =
      area_y + area_height - tile_height -
        paint_position(vertical, area_height - tile_height, style)

    repeat = :maps.get(:background_repeat, style, :repeat)

    with true <- tile_width > 0 and tile_height > 0,
         :ok <-
           HtmlValidator.validate_background_image_tile_dimensions(
             tile_width,
             tile_height,
             width,
             height,
             repeat
           ),
         x_plan =
           tile_plan(initial_x, tile_width, x, x + width, repeat in [:repeat, :repeat_x]),
         y_plan =
           tile_plan(initial_y, tile_height, y, y + height, repeat in [:repeat, :repeat_y]),
         :ok <-
           HtmlValidator.validate_background_image_tile_count(x_plan.count * y_plan.count) do
      x_positions = tile_positions(x_plan)
      y_positions = tile_positions(y_plan)

      for tile_x <- x_positions, tile_y <- y_positions do
        %{
          type: HtmlValidator.reserve_layout_box(:image),
          paint_layer: :container_background,
          snap_to_css_pixel_grid: true,
          x: tile_x,
          y: tile_y,
          width: tile_width,
          height: tile_height,
          image: image,
          clip: %{x: x, y: y, width: width, height: height}
        }
      end
    else
      false ->
        []

      {:error, {_reason, _diagnostic}} = error ->
        throw({:render_resource_limit, error})

      _error ->
        [%{type: :layout_error, reason: :background_image_tile_limit}]
    end
  end

  defp background_image_size(style, image, area_width, area_height) do
    natural_width = Map.fetch!(image, :width)
    natural_height = Map.fetch!(image, :height)

    case Map.get(style, :background_size, {:auto, :auto}) do
      :contain ->
        scale = min(area_width / natural_width, area_height / natural_height)
        {natural_width * scale, natural_height * scale}

      :cover ->
        scale = max(area_width / natural_width, area_height / natural_height)
        {natural_width * scale, natural_height * scale}

      {width, height} ->
        resolved_width = resolve_background_size(width, area_width)
        resolved_height = resolve_background_size(height, area_height)

        case {resolved_width, resolved_height} do
          {:auto, :auto} -> {natural_width, natural_height}
          {width, :auto} -> {width, width * natural_height / natural_width}
          {:auto, height} -> {height * natural_width / natural_height, height}
          {width, height} -> {width, height}
        end
    end
  end

  defp resolve_background_size(size, available) do
    case size do
      :auto -> :auto
      size -> resolved_size_value(size, available)
    end
  end

  defp paint_position(position, remaining, style) do
    case NativeElixirPdfUtilities.Validators.CssPositionValidator.resolve(
           position,
           remaining,
           style
         ) do
      {:ok, value} -> value
      {:error, _} = error -> throw({:render_resource_limit, error})
    end
  end

  defp tile_plan(initial, tile_size, minimum, maximum, repeat?) do
    case repeat? and tile_size > 0 do
      true ->
        first = initial - max(Float.ceil((initial - minimum) / tile_size), 0) * tile_size
        count = max(Float.ceil((maximum - first) / tile_size) |> trunc(), 1)
        %{first: first, step: tile_size, count: count}

      false ->
        %{first: initial, step: tile_size, count: 1}
    end
  end

  defp tile_positions(%{first: first, step: step, count: count}) do
    Enum.map(0..(count - 1), &(first + &1 * step))
  end

  defp visible_border?(border_widths, border_styles, border_colors) do
    Enum.any?([:top, :right, :bottom, :left], fn side ->
      Map.fetch!(border_widths, side) > 0 and
        Map.fetch!(border_styles, side) not in [:none, :hidden] and
        not is_nil(Map.fetch!(border_colors, side))
    end)
  end

  defp tag_boxes(boxes, metadata) do
    Enum.map(boxes, &Map.merge(&1, metadata))
  end

  defp tag_atomic_boxes(boxes, metadata) do
    Enum.map(boxes, fn box ->
      box =
        if Map.has_key?(metadata, :table_id) and Map.has_key?(box, :fragment_id),
          do:
            Map.put_new(
              box,
              :table_cell_flow,
              Map.take(box, [:flow_id, :fragment_id, :orphans, :widows, :break_inside])
            ),
          else: box

      box =
        if Map.has_key?(metadata, :parallel_item_bounds) and Map.has_key?(box, :fragment_id),
          do:
            Map.put_new(
              box,
              :parallel_source_flow,
              Map.take(box, [:flow_id, :fragment_id, :orphans, :widows, :break_inside])
            ),
          else: box

      box
      |> Map.drop([:fragment_id, :fragment_lines])
      |> Map.merge(metadata)
    end)
  end

  defp break_metadata(style) do
    %{
      break_before: :maps.get(:break_before, style, :auto),
      break_after: :maps.get(:break_after, style, :auto),
      break_inside: :maps.get(:break_inside, style, :auto)
    }
  end

  @compile {:inline, text_width: 3, prepared_text_width: 2, letter_spacing_width: 2}
  @spec text_width(String.t(), map()) :: number()
  defp text_width(text, style, break_after? \\ false) do
    # Width measurements need only visible glyph text, not a paint plan map.
    visible =
      if Map.has_key?(style, :_math_native_group) do
        HtmlValidator.reserve_render_resource(:max_work, byte_size(text), :layout)
        text
      else
        NativeElixirPdfUtilities.Validators.HtmlLineBreakValidator.display_text(
          text,
          text_font_face(style),
          break_after?,
          style
        )
        |> layout_value()
      end

    prepared_text_width(visible, style)
  end

  defp inline_display_plan(text, style, break_after?) do
    if Map.has_key?(style, :_math_native_group) do
      HtmlValidator.reserve_render_resource(:max_work, byte_size(text), :layout)
      %{text: text, actual_text: text, discretionary?: false}
    else
      NativeElixirPdfUtilities.Validators.HtmlLineBreakValidator.display_plan(
        text,
        text_font_face(style),
        break_after?,
        style
      )
      |> layout_value()
    end
  end

  # Both normal advances and intrinsic widths measure the same prepared glyph text.
  defp prepared_text_width(text, style) do
    text
    |> Font.css_text_width(
      text_font_face(style),
      Map.fetch!(style, :font_size),
      :maps.get(:letter_spacing, style, 0)
    )
    |> Kernel.+(letter_spacing_width(text, style))
    |> Kernel.+(
      if :maps.get(:word_spacing, style, 0.0) == 0,
        do: 0.0,
        else:
          NativeElixirPdfUtilities.Validators.CssTextSpacingValidator.word_count(text) *
            style.word_spacing
    )
  end

  defp letter_spacing_width(text, style) do
    letter_spacing = :maps.get(:letter_spacing, style, 0.0)

    case letter_spacing == 0.0 do
      true -> 0.0
      false -> max(String.length(text) - 1, 0) * letter_spacing
    end
  end

  # Keep each validator's diagnostic intact across layout consumers.
  defp layout_value(result) do
    case result do
      {:ok, value} -> value
      {:error, _} = error -> throw({:render_resource_limit, error})
      result -> result
    end
  end

  @compile {:inline, layout_value: 1, text_font_face: 1, edges: 1, edges: 4}
  defp text_font_face(style) do
    Map.fetch!(style, :font_face)
  end

  defp text_style(style) do
    Map.take(style, [
      :_pdf_semantic,
      :_reading_source,
      :_bidi_contexts,
      :_text_language,
      :_hyphenation_dictionaries,
      :hyphens,
      :hyphenate_character,
      :hyphenate_limit_chars,
      :hyphenate_limit_lines,
      :hyphenate_limit_last,
      :hyphenate_limit_zone,
      :_overflow_marker,
      :direction,
      :writing_mode,
      :_text_decorations,
      :_force_hidden,
      :visibility,
      :color,
      :font_face,
      :font_families,
      :font_family,
      :font_size,
      :font_style,
      :font_weight,
      :letter_spacing,
      :word_spacing,
      :line_break,
      :overflow_wrap,
      :word_break,
      :line_height,
      :line_fit_edge,
      :link_url,
      :link_destination,
      :text_align,
      :text_indent,
      :hanging_punctuation,
      :white_space,
      :white_space_collapse,
      :text_wrap_mode,
      :text_wrap_style,
      :tab_size
    ])
  end

  defp edges(value) do
    edges(value, value, value, value)
  end

  defp edges(top, right, bottom, left) do
    %{top: top, right: right, bottom: bottom, left: left}
  end
end
