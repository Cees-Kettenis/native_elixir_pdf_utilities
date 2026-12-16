defmodule NativeElixirPdfUtilities.Validators.WriterValidator do
  @moduledoc """
  Semantic validation and normalization for the low-level PDF writer.

  Successful preparation returns pages and normalized metadata that the byte
  writer can serialize without revalidating the page model.
  """

  alias NativeElixirPdfUtilities.Limits
  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.HtmlToPdf.DrawingGeometry
  alias NativeElixirPdfUtilities.HtmlToPdf.PageGeometry
  alias NativeElixirPdfUtilities.HtmlToPdf.Font
  alias NativeElixirPdfUtilities.Validators.FontValidator
  alias NativeElixirPdfUtilities.Validators.HtmlValidator
  alias NativeElixirPdfUtilities.Validators.InfoValidator
  alias NativeElixirPdfUtilities.Validators.OutlineValidator
  alias NativeElixirPdfUtilities.Validators.PdfFormValidator
  alias NativeElixirPdfUtilities.Validators.PdfColorValidator
  alias NativeElixirPdfUtilities.Validators.ResourceBudgetValidator
  alias NativeElixirPdfUtilities.Validators.PdfValidator
  alias NativeElixirPdfUtilities.Validators.PdfVersionValidator
  alias NativeElixirPdfUtilities.Validators.PdfImageValidator
  alias NativeElixirPdfUtilities.Validators.PdfAnnotationValidator

  @doc "Admits a generated PDF collection before allocating its entries."
  @spec reserve_container_entries(non_neg_integer()) :: :ok
  def reserve_container_entries(count) do
    case PdfValidator.validate_container_entries(count, operation: :render, module: __MODULE__) do
      :ok -> :ok
      {:error, _} = error -> throw({:render_resource_limit, error})
    end
  end

  @doc "Checks generated object containers before they enter the PDF output."
  @spec reserve_output_containers(iodata()) :: :ok
  def reserve_output_containers(body) do
    case PdfValidator.validate_output_containers(body, operation: :render, module: __MODULE__) do
      :ok -> :ok
      {:error, _} = error -> throw({:render_resource_limit, error})
    end
  end

  @doc "Admits contiguous generated objects, including the free object-zero entry."
  @spec reserve_object_capacity(pos_integer()) :: :ok
  def reserve_object_capacity(size) do
    case PdfValidator.validate_object_capacity(size, size) do
      :ok ->
        :ok

      {:error, {reason, diagnostic}} ->
        throw(
          {:render_resource_limit,
           Diagnostics.error(:writer, reason, diagnostic.message, module: __MODULE__)}
        )
    end
  end

  @doc "Reserves a link dictionary's encoded bytes before escaping and copying its URI."
  @spec reserve_annotation_bytes(iodata(), binary() | nil) :: :ok
  def reserve_annotation_bytes(parts, uri) do
    uri_bytes = if is_binary(uri), do: escaped_uri_bytes(uri, 0), else: 0
    bytes = IO.iodata_length(parts) + uri_bytes
    HtmlValidator.reserve_render_resource(:max_output_bytes, bytes, :writer)

    # Link dictionaries will be part of a readable PDF. Bound their combined
    # size before escaping the URI, independently of bytes read from the caller.
    case ResourceBudgetValidator.reserve_counter(
           :link_annotation_bytes,
           :max_input_bytes,
           bytes,
           :writer,
           module: __MODULE__
         ) do
      :ok -> :ok
      error -> throw({:render_resource_limit, error})
    end
  end

  defp escaped_uri_bytes(text, bytes) do
    case :binary.match(text, ["\\", "(", ")", "\r", "\n"]) do
      :nomatch ->
        bytes + byte_size(text)

      {offset, _} ->
        remaining = binary_part(text, offset, byte_size(text) - offset)

        rest =
          case remaining do
            <<"\r\n", rest::binary>> -> rest
            <<_escaped, rest::binary>> -> rest
          end

        escaped_uri_bytes(rest, bytes + offset + 2)
    end
  end

  @border_styles [
    :none,
    :hidden,
    :dotted,
    :dashed,
    :solid,
    :double,
    :groove,
    :ridge,
    :inset,
    :outset
  ]
  @built_in_fonts [
    "Courier",
    "Courier-Bold",
    "Courier-Oblique",
    "Courier-BoldOblique",
    "Helvetica",
    "Helvetica-Bold",
    "Helvetica-Oblique",
    "Helvetica-BoldOblique",
    "Times-Roman",
    "Times-Bold",
    "Times-Italic",
    "Times-BoldItalic"
  ]
  @writer_font_fields [
    :data,
    :pdf_name,
    :units_per_em,
    :widths,
    :bitmap_widths,
    :default_width,
    :cmap,
    :ascent,
    :descent,
    :bbox,
    :synthesis,
    :metric_scale,
    :layout_metrics,
    :glyph_scale,
    :baseline_shift
  ]

  @typedoc "Validated input consumed by the PDF byte writer."
  @type context :: %{
          required(:pages) => [map()],
          required(:pdf_forms) => %{binary() => map()},
          required(:metadata) => map(),
          required(:outlines) => [OutlineValidator.item()],
          required(:output_intents) => map(),
          required(:pdf_version) => PdfValidator.output_version(),
          required(:compress_streams) => boolean(),
          required(:subset_fonts) => boolean()
        }

  @doc false
  @spec use_compressed_stream?(non_neg_integer(), non_neg_integer(), non_neg_integer()) ::
          boolean()
  def use_compressed_stream?(source_bytes, compressed_bytes, minimum_size) do
    source_bytes >= minimum_size and
      (minimum_size == 0 or compressed_bytes + byte_size(" /Filter /FlateDecode") < source_bytes) and
      source_bytes <= compressed_bytes * Limits.get(:max_decompression_ratio)
  end

  @doc "Prepares the genuine top-down CSS print canvas and bounded curved stroke contours from validated writer geometry."
  @spec prepare_curved_border_paint(map(), number()) :: map()
  def prepare_curved_border_paint(box, page_height) do
    geometry = PageGeometry.curved_border_geometry(box, page_height)
    canvas = DrawingGeometry.css_print_canvas(page_height)

    Enum.each([geometry.outer, geometry.inner, geometry.center], fn contour ->
      values = Map.take(contour, [:x, :y, :width, :height, :radius]) |> Map.values()
      values = values ++ (contour.radii |> Map.values() |> Enum.flat_map(&Tuple.to_list/1))

      Enum.each(values, fn value ->
        HtmlValidator.check_render_resource(:max_numeric_magnitude, abs(value), :writer)
      end)
    end)

    Map.put(geometry, :canvas, canvas)
  end

  @doc "Prepares conservative resource bounds for validated source paint, preserving negative local artwork without changing the canvas or primitives."
  @spec prepare_paint_group_bounds(map(), [map()]) ::
          {:ok, tuple()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_paint_group_bounds(size, boxes) do
    bounds =
      Enum.reduce(boxes, {0.0, 0.0, size.width, size.height}, fn box,
                                                                 {left, bottom, right, top} =
                                                                   bounds ->
        case box do
          %{x: x, y: y, width: width} when is_number(x) and is_number(y) and is_number(width) ->
            height =
              Map.get(box, :height, Map.get(box, :line_height, Map.get(box, :font_size, 0) * 1.2))

            {min(left, x), min(bottom, y), max(right, x + width), max(top, y + height)}

          _ ->
            bounds
        end
      end)

    if Enum.all?(Tuple.to_list(bounds), &bounded_number?/1),
      do: {:ok, bounds},
      else: drawing_group_error("paint group bounds must remain within max_numeric_magnitude")
  end

  @doc "Prepares a bounded CSS print-canvas rectangle for an intermediate compositing surface."
  @spec prepare_compositing_fill(map(), number()) :: {map(), map()}
  def prepare_compositing_fill(box, page_height) do
    canvas = DrawingGeometry.css_print_canvas(page_height)
    scale = canvas.css_pixels_per_point

    paint = %{
      box
      | x: box.x * scale,
        y: (page_height - box.y - box.height) * scale,
        width: box.width * scale,
        height: box.height * scale
    }

    Enum.each([paint.x, paint.y, paint.width, paint.height], fn number ->
      HtmlValidator.check_render_resource(:max_numeric_magnitude, abs(number), :writer)
    end)

    {paint, canvas}
  end

  @doc "Checks whether bounded page artwork requires effect preparation."
  @spec effect_scene(term()) :: {:ok, boolean()} | {:error, {atom(), map()}}
  def effect_scene(pages) do
    with {:ok, indices} <- effect_page_indices(pages), do: {:ok, map_size(indices) > 0}
  end

  @doc false
  @spec effect_page_indices(term()) ::
          {:ok, %{optional(non_neg_integer()) => true}} | {:error, {atom(), map()}}
  def effect_page_indices(pages) do
    with_writer_preparation(fn ->
      if is_list(pages), do: scan_pages(pages, 0, 0, %{}), else: {:ok, %{}}
    end)
  end

  defp scan_pages(pages, index, count, indices) do
    case pages do
      [] ->
        {:ok, indices}

      [page | rest] ->
        HtmlValidator.check_render_resource(:max_pages, index + 1, :writer)

        boxes =
          case page do
            %{boxes: boxes} when is_list(boxes) -> boxes
            _ -> []
          end

        with {:ok, active, count} <- scan_boxes(boxes, 0, false, count) do
          indices = if active, do: Map.put(indices, index, true), else: indices
          scan_pages(rest, index + 1, count, indices)
        end

      _ ->
        scene_list_error(:pages)
    end
  end

  defp scan_boxes(boxes, depth, active, count) do
    case boxes do
      [] ->
        {:ok, active, count}

      [box | rest] ->
        HtmlValidator.check_render_resource(:max_entries, count + 1, :writer)

        active =
          active or
            (is_map(box) and (is_map_key(box, :css_effect) or is_map_key(box, :css_projection)))

        case box do
          %{boxes: children} when is_list(children) ->
            HtmlValidator.check_render_resource(:max_depth, depth + 1, :writer)

            with {:ok, active, count} <- scan_boxes(children, depth + 1, active, count + 1),
                 do: scan_boxes(rest, depth, active, count)

          _ ->
            scan_boxes(rest, depth, active, count + 1)
        end

      _ ->
        scene_list_error(:boxes)
    end
  end

  defp scene_list_error(kind) do
    Diagnostics.error(:pdf, :invalid_pdf_input, "PDF writer #{kind} must be a proper list",
      operation: :write_pdf,
      module: NativeElixirPdfUtilities.HtmlToPdf.PdfWriter
    )
  end

  @doc """
  Validates pages and writer options and normalizes document metadata.
  """
  @spec prepare(term(), term()) ::
          {:ok, context()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare(pages, opts) do
    with_writer_preparation(fn -> prepare(pages, opts, :pages) end)
  end

  @doc false
  @spec prepare_effect_source(term(), term()) :: {:ok, map()} | {:error, {atom(), map()}}
  def prepare_effect_source(pages, opts) do
    with_writer_preparation(fn -> prepare(pages, opts, :effect_pages) end)
  end

  @doc false
  @spec prepare_effect_output(map(), [:unchanged | [map()]]) ::
          {:ok, context()} | {:error, {atom(), map()}}
  def prepare_effect_output(source, changes) do
    with_writer_preparation(fn ->
      # Keep every target page's size for link validation. Only replacement
      # geometry needs normalization, font shaping and imported Form preparation.
      changed_pages =
        Enum.zip_with(source.pages, changes, fn page, change ->
          %{page | boxes: if(change == :unchanged, do: [], else: change)}
        end)

      {result, forms} =
        PdfFormValidator.with_prepared_sources(fn ->
          prepare_artwork(changed_pages, :effect_pages, source.pdf_version)
        end)

      with {:ok, changed} <- result do
        {pages, _entries} =
          Enum.zip([
            changes,
            source.pages,
            source.entry_counts,
            changed.pages,
            changed.entry_counts
          ])
          |> Enum.map_reduce(0, fn {change, original, before_count, replacement, after_count},
                                   total ->
            {page, count} =
              if change == :unchanged,
                do: {original, before_count},
                else: {replacement, after_count}

            HtmlValidator.check_render_resource(:max_entries, total + count, :writer)
            {page, total + count}
          end)

        {:ok,
         source
         |> Map.delete(:entry_counts)
         |> Map.merge(%{
           pages: pages,
           color_fonts?: source.color_fonts? or changed.color_fonts?,
           pdf_forms: Map.merge(source.pdf_forms, forms)
         })}
      end
    end)
  end

  @doc "Normalizes an already document-validated source paint plane without reinterpreting destination pages in its temporary one-page canvas."
  @spec prepare_paint_plane([map()], tuple()) :: {:ok, context()} | {:error, term()}
  def prepare_paint_plane(boxes, size) do
    destination_key = make_ref()
    boxes = plane_destinations(boxes, destination_key, :retain)

    with {:ok, context} <- prepare([%{size: size, boxes: boxes}], []) do
      {:ok,
       %{
         context
         | pages:
             Enum.map(context.pages, fn page ->
               %{page | boxes: plane_destinations(page.boxes, destination_key, :restore)}
             end)
       }}
    end
  end

  # A per-preparation opaque key carries source document facts through native
  # normalization. Callers cannot manufacture the key or change its payload.
  defp plane_destinations(boxes, key, direction) do
    Enum.map(boxes, fn box ->
      HtmlValidator.reserve_render_resource(:max_work, 1, :writer)

      box =
        case {direction, Map.fetch(box, :link_destination)} do
          {:retain, {:ok, destination}} when destination != nil ->
            box |> Map.put(key, destination) |> Map.put(:link_destination, {:xyz, 1, 0, 0})

          {:restore, _} ->
            case Map.pop(box, key) do
              {nil, box} -> box
              {destination, box} -> Map.put(box, :link_destination, destination)
            end

          _ ->
            box
        end

      case Map.fetch(box, :boxes) do
        {:ok, children} -> %{box | boxes: plane_destinations(children, key, direction)}
        :error -> box
      end
    end)
  end

  @doc "Validates ordinary PDF appearance placement and clipping before native Form composition."
  @spec prepare_appearance_projection(term(), term(), term(), term()) ::
          {:ok, map()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_appearance_projection(appearance, matrix, polygons, bounds) do
    HtmlValidator.with_render_budget(fn ->
      case {appearance, matrix, polygons, bounds} do
        {%{size: {width, height}, boxes: boxes}, {_a, _b, _c, _d, _e, _f}, polygons,
         {left, bottom, right, top}}
        when is_list(boxes) and is_list(polygons) and is_number(width) and width > 0 and
               is_number(height) and height > 0 and is_number(left) and is_number(bottom) and
               is_number(right) and is_number(top) and right > left and top > bottom ->
          with :ok <-
                 validate_pdf_geometry([
                   width,
                   height,
                   left,
                   bottom,
                   right,
                   top,
                   right - left,
                   top - bottom
                 ]),
               :ok <-
                 validate_drawing_group(%{
                   type: :drawing_group,
                   width: width,
                   height: height,
                   transform: matrix,
                   boxes: []
                 }),
               {:ok, polygons} <-
                 Enum.reduce_while(polygons, {:ok, []}, fn polygon, {:ok, result} ->
                   case NativeElixirPdfUtilities.Validators.ClipGeometryValidator.prepare_polygon(
                          polygon
                        ) do
                     {:ok, polygon} -> {:cont, {:ok, [polygon | result]}}
                     error -> {:halt, error}
                   end
                 end),
               :ok <-
                 validate_pdf_geometry([
                   elem(matrix, 4) - left,
                   elem(matrix, 5) - bottom,
                   0,
                   0,
                   0,
                   0,
                   0,
                   0
                 ]),
               :ok <-
                 Enum.reduce_while(polygons, :ok, fn polygon, :ok ->
                   case validate_pdf_geometry(
                          Enum.flat_map(polygon, fn {x, y} -> [x - left, y - bottom] end)
                        ) do
                     :ok -> {:cont, :ok}
                     error -> {:halt, error}
                   end
                 end) do
            {:ok,
             %{
               appearance: Map.take(appearance, [:size, :boxes, :paint_frame]),
               source_size: {width, height},
               matrix: matrix,
               polygons: Enum.reverse(polygons),
               bounds: bounds
             }}
          end

        _ ->
          drawing_group_error(
            "appearance projection requires an actual drawing frame, affine matrix, clip polygons and positive bounded output rectangle"
          )
      end
    end)
  end

  @doc false
  @spec prepare_image_paint(map(), number()) :: map() | nil
  def prepare_image_paint(box, page_height) do
    case {box, css_source_text?(box)} do
      {%{type: :image}, true} ->
        canvas = DrawingGeometry.css_print_canvas(page_height)
        pixels = canvas.css_pixels_per_point
        device = canvas.css_scale

        transform = [
          box.width * pixels * device,
          0,
          0,
          -box.height * pixels * device,
          box.x * pixels * device,
          (page_height - box.y) * pixels * device
        ]

        clip = %{
          x: box.x * pixels * device,
          y: (page_height - box.y - box.height) * pixels * device,
          width: box.width * pixels * device,
          height: box.height * pixels * device
        }

        # Rounded image content clips are painted in the printer's device
        # plane. Moving them through a point-space clip loses raster edge ties.
        source_clips =
          case Map.get(box, :clip) do
            nil -> []
            content -> [content, Map.get(content, :inner_clip)] |> Enum.reject(&is_nil/1)
          end

        content_clips =
          if Enum.any?(source_clips, &Map.has_key?(&1, :border_radii)) do
            scale = pixels * device

            swap = %{
              bottom_left: :top_left,
              bottom_right: :top_right,
              top_left: :bottom_left,
              top_right: :bottom_right
            }

            Enum.map(source_clips, fn content ->
              radii =
                Map.get_lazy(content, :border_radii, fn ->
                  radius = Map.get(content, :border_radius, 0)
                  Map.new(Map.keys(swap), &{&1, {radius, radius}})
                end)

              %{
                x: content.x * scale,
                y: (page_height - content.y - content.height) * scale,
                width: content.width * scale,
                height: content.height * scale,
                border_radii:
                  Map.new(swap, fn {corner, source} ->
                    {rx, ry} = radii[source]
                    {corner, {rx * scale, ry * scale}}
                  end)
              }
            end)
          end

        clip_values =
          Enum.flat_map(content_clips || [], fn content ->
            Map.values(Map.take(content, [:x, :y, :width, :height])) ++
              Enum.flat_map(Map.values(content.border_radii), &Tuple.to_list/1)
          end)

        try do
          Enum.each(transform ++ Map.values(clip) ++ clip_values ++ [page_height], fn value ->
            HtmlValidator.check_render_resource(:max_numeric_magnitude, abs(value), :writer)
          end)
        catch
          {:render_resource_limit, {:error, {reason, diagnostic}}} ->
            throw(
              {:render_resource_limit,
               {:error,
                {reason,
                 Diagnostics.with_context(diagnostic,
                   operation: :write_pdf,
                   module: __MODULE__,
                   source: "CSS image source print coordinates"
                 )}}}
            )
        end

        canvas
        |> Map.put(:transform, transform)
        |> Map.put(:clip, clip)
        |> Map.put(:content_clips, content_clips)

      _ ->
        nil
    end
  end

  @doc "Prepares the finite CSS pixel wave path of an admitted stroked rectangle."
  @spec prepare_wave(map(), number()) :: map()
  def prepare_wave(box, page_height) do
    geometry = NativeElixirPdfUtilities.HtmlToPdf.TextDecorationWave.geometry(box.stroke_width)
    width = box.width / 0.75
    period = 2 * geometry.step
    count = ceil(width / period) + 1
    HtmlValidator.reserve_render_resource(:max_entries, count + 2, :writer)
    HtmlValidator.reserve_render_resource(:max_work, count + 2, :writer)
    offset = Map.get(box, :wave_offset, 0.0) / 0.75
    phase = offset - floor(offset / period) * period

    paint =
      Map.merge(geometry, %{
        x: box.x / 0.75,
        y: (page_height - box.y - box.height) / 0.75,
        width: width,
        height: box.height / 0.75,
        phase: phase,
        count: count
      })

    Enum.each(
      [
        paint.x,
        paint.y,
        paint.width,
        paint.height,
        paint.control,
        paint.step,
        paint.x - 2 * paint.step,
        paint.x + paint.width + 4 * paint.step,
        paint.y - paint.control,
        paint.y + paint.height + paint.control
      ],
      &HtmlValidator.check_render_resource(:max_numeric_magnitude, abs(&1), :writer)
    )

    paint
  end

  @doc "Identifies validated CSS text paint whose coordinate snapping or source positioning was already resolved."
  @spec css_source_text?(map()) :: boolean()
  def css_source_text?(box) do
    Map.get(box, :snap_to_css_pixel_grid, false) == true or
      Map.get(box, :css_source_positioned, false) == true
  end

  @doc false
  @spec prepare_text_paint(map(), number()) :: map() | nil
  def prepare_text_paint(box, page_height) do
    case {box, css_source_text?(box)} do
      {%{type: :text, font_face: %{type: :embedded}}, true} ->
        canvas = DrawingGeometry.css_print_canvas(page_height)

        offset = Map.get(box, :text_baseline_offset, 0.0)

        baseline =
          if Map.get(box, :css_source_positioned, false) do
            box.y
          else
            DrawingGeometry.text_baseline(
              box.y - offset,
              page_height,
              Map.get(box, :baseline_snap_depth, 0)
            ) + offset
          end

        baseline = baseline + Font.baseline_offset(box.font_face, box.font_size)
        x = box.x / 0.75
        y = (page_height - baseline) / 0.75
        size = Float.floor(Font.used_size(box.font_face, box.font_size) / 0.75 * 100) / 100

        spacing = Map.get(box, :letter_spacing, 0.0) / 0.75

        try do
          Enum.each([x, y, size, spacing, page_height], fn value ->
            HtmlValidator.check_render_resource(:max_numeric_magnitude, abs(value), :writer)
          end)
        catch
          {:render_resource_limit, {:error, {reason, diagnostic}}} ->
            throw(
              {:render_resource_limit,
               {:error,
                {reason,
                 Diagnostics.with_context(diagnostic,
                   operation: :write_pdf,
                   module: __MODULE__,
                   source: "CSS source text print coordinates and spacing"
                 )}}}
            )
        end

        Map.merge(canvas, %{x: x, y: y, size: size})

      _ ->
        nil
    end
  end

  @doc "Projects fitted HTML editor text onto the print device while retaining PDF point metrics."
  @spec fitted_text_matrix(number(), number(), number()) :: {float(), [number()]} | nil
  def fitted_text_matrix(x, y, height) do
    # Invert the same eight-decimal device scale the writer emits. Scaling the
    # font or rounding the origin separately can push a full line past its inset.
    scale = Float.round(DrawingGeometry.css_print_canvas(height).point_scale, 8)
    limit = Limits.get(:max_numeric_magnitude) * scale

    if abs(x) <= limit and abs(y) <= limit and limit >= 1,
      do: {scale, [1 / scale, 0, 0, 1 / scale, x / scale, y / scale]}
  end

  @doc "Checks a widget rectangle and its clipped rectangle through the writer's existing numeric bounds before appearance allocation."
  @spec validate_pdf_geometry(term()) :: :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_pdf_geometry(values) do
    case values do
      [_, _, _, _, _, _, _, _] ->
        if Enum.all?(values, &bounded_number?/1),
          do: :ok,
          else:
            drawing_group_error(
              "composed widget geometry must remain within max_numeric_magnitude"
            )

      _ ->
        drawing_group_error("widget geometry requires two bounded PDF rectangles")
    end
  end

  @doc false
  @spec prepare_appearances(term(), term()) ::
          {:ok, context()} | {:error, {atom(), Diagnostics.diagnostic()}}
  @spec prepare_appearances(term(), term(), keyword()) ::
          {:ok, context()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_appearances(frames, first_object_id, opts \\ []) do
    with_writer_preparation(fn ->
      case first_object_id do
        id when is_integer(id) and id > 0 ->
          HtmlValidator.check_render_resource(:max_entries, id, :writer)

          prepare(frames, opts, :appearances)

        _ ->
          Diagnostics.error(
            :pdf,
            :invalid_pdf_input,
            "appearance object IDs must start at a positive integer",
            operation: :write_pdf,
            module: __MODULE__
          )
      end
    end)
  end

  @doc "Validates the objects an imported Form will copy into the selected output."
  @spec validate_retained_pdf_form!(map(), PdfValidator.output_version()) :: :ok
  def validate_retained_pdf_form!(form, target) do
    case PdfColorValidator.validate_import(form, target,
           operation: :write_pdf,
           module: NativeElixirPdfUtilities.HtmlToPdf.PdfWriter,
           source: "imported PDF Form XObject"
         ) do
      :ok -> :ok
      {:error, _} = error -> throw({:render_resource_limit, error})
    end
  end

  defp with_writer_preparation(fun) do
    result =
      try do
        HtmlValidator.with_render_budget(fun)
      catch
        {:render_resource_limit, error} -> error
      end

    writer_preparation_result(result)
  end

  # Reader and import diagnostics retain their actionable fields while the
  # writer owns the public drawing operation for both preparation entry points.
  defp writer_preparation_result(result) do
    case result do
      {:error, {reason, diagnostic}}
      when reason == :resource_limit_exceeded or :erlang.map_get(:stage, diagnostic) == :geometry ->
        diagnostic =
          diagnostic
          |> Map.drop([:operation, :module])
          |> Diagnostics.with_context(operation: :write_pdf, module: __MODULE__)

        {:error, {reason, diagnostic}}

      result ->
        result
    end
  end

  defp prepare(pages, opts, kind) do
    {result, sources} =
      PdfFormValidator.with_prepared_sources(fn -> prepare_pages(pages, opts, kind) end)

    case result do
      {:ok, context} -> {:ok, Map.put(context, :pdf_forms, sources)}
      error -> error
    end
  end

  @doc "Admits generated color-glyph artwork through the existing writer box rules before logical-text grouping."
  @spec prepare_color_boxes([map()], number()) :: {:ok, [map()]} | {:error, {atom(), map()}}
  def prepare_color_boxes(boxes, page_height) do
    if Enum.all?(boxes, &valid_box?/1) do
      {prepared, _} = normalize_boxes(boxes, 0, nil, page_height, page_height)
      {:ok, List.flatten(prepared)}
    else
      Diagnostics.error(
        :pdf,
        :invalid_pdf_input,
        "generated color glyph requires valid bounded writer artwork",
        module: __MODULE__,
        operation: :write_pdf,
        source: "color glyph"
      )
    end
  end

  defp prepare_pages(pages, opts, kind) do
    case {pages, opts} do
      {pages, opts} when is_list(pages) and is_list(opts) ->
        case Keyword.keyword?(opts) do
          true ->
            with :ok <- HtmlValidator.validate_pdf_output_options(opts),
                 {:ok, pdf_version} <- PdfVersionValidator.target(opts),
                 :ok <-
                   if(kind != :appearances,
                     do:
                       PdfValidator.validate_container(pages,
                         operation: :render,
                         module: __MODULE__
                       ),
                     else: :ok
                   ),
                 {:ok, metadata} <-
                   InfoValidator.normalize_new_metadata(Keyword.get(opts, :metadata, [])) do
              with {:ok, outlines} <-
                     OutlineValidator.normalize(
                       normalized_outline_input(Keyword.get(opts, :outlines)),
                       length(pages)
                     ),
                   {:ok, output_intents} <-
                     NativeElixirPdfUtilities.Validators.PdfColorValidator.prepare_authored_intents(
                       opts,
                       length(pages),
                       pdf_version
                     ),
                   {:ok, artwork} <- prepare_artwork(pages, kind, pdf_version) do
                {:ok,
                 Map.merge(artwork, %{
                   metadata: metadata,
                   outlines: outlines,
                   output_intents: output_intents,
                   pdf_version: pdf_version,
                   compress_streams: Keyword.get(opts, :compress_streams, true),
                   subset_fonts: Keyword.get(opts, :subset_fonts, true)
                 })}
              end
            else
              {:error, {:resource_limit_exceeded, _diagnostic}} = error ->
                error

              {:error, {:invalid_options, _diagnostic}} = error ->
                error

              {:error, _reason} ->
                Diagnostics.error(
                  :pdf,
                  :invalid_pdf_input,
                  "PDF metadata must use supported fields and value types",
                  operation: :write_pdf,
                  module: __MODULE__
                )
            end

          false ->
            Diagnostics.error(
              :pdf,
              :invalid_pdf_input,
              "PDF writer options must be a keyword list",
              operation: :write_pdf,
              module: __MODULE__
            )
        end

      _ ->
        Diagnostics.error(:pdf, :invalid_pdf_input, "PDF writer requires a list of pages",
          operation: :write_pdf,
          module: __MODULE__
        )
    end
  end

  defp prepare_artwork(pages, kind, pdf_version) do
    validity =
      Enum.reduce_while(pages, :ok, fn page, validity ->
        case valid_page?(page, kind) do
          {:error, _} = error -> {:halt, error}
          false -> {:halt, false}
          :box_normalization -> {:cont, :box_normalization}
          true -> {:cont, validity}
        end
      end)

    case {pages != [], validity} do
      {_, {:error, _} = error} ->
        error

      {true, validity} when validity in [true, :ok, :box_normalization] ->
        destination_pages = pages

        # Capture logical text before glyph groups become visual runs and
        # ActualText markers. Both paginated callers and full renders enter here.
        pages =
          if kind == :appearances,
            do: pages,
            else: NativeElixirPdfUtilities.HtmlToPdf.ReadingFlow.prepare_pages(pages)

        {pages, counts} =
          if validity == :box_normalization do
            normalize_layout_boxes(pages, kind == :effect_pages)
          else
            {pages, if(kind == :effect_pages, do: Enum.map(pages, &length(&1.boxes)), else: [])}
          end

        pages =
          Enum.map(pages, fn page ->
            %{
              page
              | boxes:
                  Enum.map(page.boxes, fn
                    %{type: :image, image: %{bits_per_component: depth} = image} = box ->
                      mask_depth = if is_binary(Map.get(image, :alpha_data)), do: depth

                      case PdfImageValidator.validate_version(depth, mask_depth, pdf_version) do
                        :ok -> box
                        {:error, _} = error -> throw({:render_resource_limit, error})
                      end

                    box ->
                      styles =
                        case Map.get(box, :border_styles) do
                          styles when is_map(styles) -> Map.values(styles)
                          _ -> []
                        end

                      if Map.get(box, :type) == :rect and
                           Map.get(box, :shape, :rectangle) == :rectangle and
                           Map.get(box, :snap_to_css_pixel_grid, false) and
                           Map.get(box, :border_radius, 0) > 0 and
                           (is_nil(Map.get(box, :form_owner)) or
                              Map.get(box, :role) in [
                                :temporal_host,
                                :css_control_host
                              ]) and
                           Enum.any?(styles, &(&1 in [:dotted, :dashed])) do
                        Map.put(box, :css_border_surface, %{
                          alpha: 1.0,
                          clip: Map.take(box, [:x, :y, :width, :height, :border_radius])
                        })
                      else
                        box
                      end
                  end)
            }
          end)

        case kind do
          pages_kind when pages_kind in [:pages, :effect_pages] ->
            HtmlValidator.check_render_resource(
              :max_pages,
              length(pages),
              :writer
            )

          :appearances ->
            HtmlValidator.check_render_resource(
              :max_entries,
              length(pages),
              :writer
            )
        end

        Enum.reduce(pages, 0, fn page, count ->
          count = count + length(page.boxes)
          HtmlValidator.check_render_resource(:max_entries, count, :writer)
          count
        end)

        with :ok <-
               Enum.reduce_while(pages, :ok, fn page, :ok ->
                 case NativeElixirPdfUtilities.Validators.CssCompositingValidator.validate_ancestry(
                        page.boxes
                      ) do
                   :ok -> {:cont, :ok}
                   error -> {:halt, error}
                 end
               end),
             :ok <-
               NativeElixirPdfUtilities.Validators.HtmlLinkValidator.validate_destinations(
                 destination_pages
               ) do
          case validate_embedded_fonts(pages) do
            {:ok, faces, glyph_faces} ->
              with {:ok, pages, shaped_faces} <-
                     NativeElixirPdfUtilities.HtmlToPdf.ShapedTextPaint.prepare(pages),
                   :ok <-
                     validate_glyph_faces(
                       pages,
                       Map.merge(glyph_faces, shaped_faces)
                     ) do
                artwork = %{
                  pages: pages,
                  color_fonts?:
                    Enum.any?(faces, fn {_id, font} -> Map.has_key?(font, :color_tables) end)
                }

                {:ok,
                 if(kind == :effect_pages,
                   do: Map.put(artwork, :entry_counts, counts),
                   else: artwork
                 )}
              else
                {:error, {_, _}} = error ->
                  error

                {:error, message} ->
                  Diagnostics.error(:pdf, :invalid_pdf_input, message,
                    operation: :write_pdf,
                    module: __MODULE__
                  )
              end

            {:error, {_reason, _diagnostic}} = error ->
              error

            {:error, message} ->
              Diagnostics.error(:pdf, :invalid_pdf_input, message,
                operation: :write_pdf,
                module: __MODULE__
              )
          end
        end

      _ ->
        Diagnostics.error(
          :pdf,
          :invalid_pdf_input,
          "PDF writer requires non-empty valid pages; link_region requires bounded convex counterclockwise QuadPoints and a positive annotation rectangle; rectangle shape must be :rectangle, :wave with a positive stroke and no fill/border styles, {:triangle, direction} with up/down/left/right direction, or {:chevron, :down}; select_arrow requires a chevron and clip rectangle; flow_marker requires zero width, non-negative height and no link/field; baseline_snap_depth must be non-negative numeric when supplied; text/rectangle/image text_baseline_offset must be bounded numeric when supplied; paint_frame requires a finite bounded rectangle supplying the original page paint origin and height; clip requires numeric finite bounded x/y and nonnegative width/height, optional nonnegative border_radius and at most one inner_clip rectangle when supplied; border_cutout requires numeric offsets and positive dimensions when supplied; glyph_group requires valid UTF-8 actual_text and text-only boxes; link_quad_points requires eight finite coordinates forming a nonzero convex quadrilateral within its link_region rectangle; explicit glyph_ids require an embedded font and one positive 16-bit glyph ID per Unicode scalar; glyph_advances require one bounded point advance per explicit glyph and zero advances at zero font size; word_spacing requires a bounded point length; justification spacing requires a bounded point length and strictly increasing UTF-8 offsets inside text",
          operation: :write_pdf,
          module: __MODULE__
        )
    end
  end

  @doc "Prepares final link annotations from the rendered page's link boxes."
  @spec prepare_link_annotations(map(), PdfValidator.version()) :: [map()]
  @spec prepare_link_annotations(map(), PdfValidator.version(), boolean()) :: [map()]
  def prepare_link_annotations(page, target, tagged? \\ false) do
    annotations = link_regions(page, target, tagged?)
    if tagged?, do: group_link_regions(annotations), else: annotations
  end

  defp link_regions(page, target, tagged?) do
    {page_width, page_height} = page.size

    page.boxes
    |> Enum.filter(fn box ->
      (is_map_key(box, :link_url) or is_map_key(box, :link_destination)) and
        box.type in [:text, :image, :link_region] and
        (is_binary(:maps.get(:link_url, box, nil)) or
           :maps.get(:link_destination, box, nil) != nil)
    end)
    |> Enum.flat_map(fn box ->
      {width, height} =
        case box.type do
          :text ->
            {Map.get(box, :annotation_width, Map.get(box, :width)),
             Map.get(box, :line_height, box.font_size * 1.2)}

          type when type in [:image, :link_region] ->
            {box.width, box.height}
        end

      {region, clip} =
        case Map.get(box, :link_rect) do
          nil ->
            {%{x: box.x, y: box.y, width: width, height: height}, Map.get(box, :clip)}

          region ->
            clip = Map.get(box, :clip)

            content_clip =
              if is_map(clip) and
                   (Map.has_key?(clip, :inner_clip) or
                      (Map.has_key?(clip, :border_radius) or Map.has_key?(clip, :border_radii))),
                 do: clip,
                 else: nil

            {region, content_clip}
        end

      {left, bottom, right, top} =
        case Map.fetch(box, :drawing_annotation_rect) do
          {:ok, prepared} ->
            prepared

          :error ->
            DrawingGeometry.intersect_clip(
              {region.x, region.y, region.x + region.width, region.y + region.height},
              DrawingGeometry.box_clip_bounds(clip)
            )
        end

      {left, bottom, right, top} =
        if Map.has_key?(box, :drawing_link_quad_points) do
          {left, bottom, right, top}
        else
          {max(0, left), max(0, bottom), min(page_width, right), min(page_height, top)}
        end

      geometry =
        {Map.get(box, :drawing_link_quad_points, Map.get(box, :link_quad_points)),
         Map.get(box, :link_quads)}

      # Synthetic quads use the four-decimal precision of the emitted Rect.
      # A hairline that vanishes at that precision has no active area.
      visible =
        if tagged? and geometry == {nil, nil} do
          link_coordinate(right) > link_coordinate(left) and
            link_coordinate(top) > link_coordinate(bottom)
        else
          right > left and top > bottom
        end

      if visible do
        rect = {left, bottom, right, top}

        polygons =
          case geometry do
            {points, _} when is_list(points) ->
              for [x1, y1, x2, y2, x3, y3, x4, y4] <- Enum.chunk_every(points, 8) do
                [{x1, y1}, {x2, y2}, {x4, y4}, {x3, y3}]
              end

            {nil, quads} when is_list(quads) ->
              NativeElixirPdfUtilities.HtmlToPdf.ImageMapGeometry.clip_quads(quads, rect)

            {nil, nil} ->
              nil
          end

        result =
          if polygons == nil,
            do: {:ok, nil},
            else: PdfAnnotationValidator.prepare_link_quads(polygons, rect, target)

        case result do
          {:ok, []} ->
            []

          {:ok, points} ->
            annotation = %{
              destination: Map.get(box, :link_destination) || {:uri, box.link_url},
              rect: rect,
              quad_points: points
            }

            [
              case box do
                %{pdf_link_semantic: owner} -> Map.put(annotation, :pdf_semantic, owner)
                _ -> Map.merge(annotation, Map.take(box, [:pdf_semantic]))
              end
            ]

          {:error, _} = error ->
            throw({:render_resource_limit, error})
        end
      else
        []
      end
    end)
  end

  defp link_coordinate(value), do: Float.round(value * 1.0, 4)

  # A link owner can have nonadjacent painted fragments. Preserve annotation
  # order by collecting each group's key at its first occurrence on this page.
  defp group_link_regions(annotations) do
    {order, groups} =
      Enum.reduce(annotations, {[], %{}}, fn annotation, {order, groups} ->
        owner =
          case annotation[:pdf_semantic] do
            {path, _} -> Enum.find(path, &(&1.role == "Link"))
            _ -> nil
          end

        key = if owner, do: {owner.id, annotation.destination}, else: make_ref()
        order = if Map.has_key?(groups, key), do: order, else: [key | order]
        {order, Map.put(groups, key, [annotation | Map.get(groups, key, [])])}
      end)

    Enum.map(Enum.reverse(order), fn key ->
      case groups[key] do
        [annotation] -> annotation
        reversed -> join_link_regions(Enum.reverse(reversed))
      end
    end)
  end

  defp join_link_regions([first | _] = regions) do
    count =
      Enum.reduce(regions, 0, fn region, total ->
        total + if(region.quad_points, do: length(region.quad_points), else: 8)
      end)

    reserve_container_entries(count)

    bounds =
      Enum.reduce(regions, first.rect, fn %{rect: {l, b, r, t}}, {left, bottom, right, top} ->
        {min(left, l), min(bottom, b), max(right, r), max(top, t)}
      end)

    points =
      Enum.flat_map(regions, fn %{rect: {l, b, r, t}, quad_points: points} ->
        points || Enum.map([l, b, r, b, r, t, l, t], &link_coordinate/1)
      end)

    %{first | rect: bounds, quad_points: points}
  end

  @doc "Prepares the selected version and file identifier for a new HTML PDF trailer."
  @spec prepare_trailer(PdfValidator.output_version()) :: %{version: String.t(), id: list() | nil}
  def prepare_trailer(version) do
    %{
      version: PdfVersionValidator.format(version),
      id: PdfValidator.fresh_file_identifier(version)
    }
  end

  defp normalized_outline_input(outlines) do
    case outlines do
      nil -> []
      false -> []
      outlines -> outlines
    end
  end

  @doc false
  @spec visible_border?(map()) :: boolean()
  def visible_border?(box) do
    border_widths =
      Map.get(box, :border_widths, %{
        top: box.stroke_width,
        right: box.stroke_width,
        bottom: box.stroke_width,
        left: box.stroke_width
      })

    Enum.any?([:top, :right, :bottom, :left], fn side ->
      border_style =
        case Map.get(box, :border_styles) do
          %{^side => style} -> style
          _ -> :solid
        end

      border_color =
        case Map.get(box, :border_colors) do
          %{^side => color} -> color
          _ -> box.stroke_color
        end

      Map.fetch!(border_widths, side) > 0 and border_style not in [:none, :hidden] and
        not is_nil(border_color)
    end)
  end

  defp valid_page?(page, kind) do
    case page do
      %{size: {width, height}, boxes: boxes}
      when is_number(width) and is_number(height) and width > 0 and height > 0 and is_list(boxes) ->
        frame_valid? =
          case Map.fetch(page, :paint_frame) do
            :error ->
              true

            {:ok, origin} ->
              kind == :appearances and is_map(origin) and map_size(origin) == 4 and
                valid_clip_rectangle?(origin)
          end

        if frame_valid? and bounded_number?(width) and bounded_number?(height) and
             NativeElixirPdfUtilities.Validators.CssPageValidator.valid_pdf_boxes?(page) do
          page_height = Map.get(page, :paint_frame, %{height: height}).height

          case validate_actual_text_spans(boxes) do
            :ok ->
              Enum.reduce_while(boxes, true, fn box, validity ->
                result =
                  is_map(box) and is_boolean(Map.get(box, :snap_to_css_pixel_grid, false)) and
                    valid_box?(box, page_height)

                case result do
                  {:error, _} = error ->
                    {:halt, error}

                  true ->
                    if valid_prepared_box_clips?(box, page_height) do
                      {:cont,
                       if(
                         box.type in [:drawing_group, :glyph_group, :flow_marker] or
                           is_map(Map.get(box, :clip)) or is_list(Map.get(box, :link_quad_points)) or
                           is_map(Map.get(box, :css_border_surface)) or
                           (box.type == :rect and Map.get(box, :border_widths) == nil and
                              (is_map(Map.get(box, :border_styles)) or
                                 is_map(Map.get(box, :border_colors)))),
                         do: :box_normalization,
                         else: validity
                       )}
                    else
                      {:halt, false}
                    end

                  false ->
                    {:halt, false}
                end
              end)

            error ->
              error
          end
        else
          false
        end

      _ ->
        false
    end
  end

  defp normalize_layout_boxes(pages, retain_counts?) do
    {pages, {_total, counts}} =
      Enum.map_reduce(pages, {0, []}, fn page, {previous, counts} ->
        page_height = Map.get(page, :paint_frame, %{height: elem(page.size, 1)}).height
        {boxes, count} = normalize_boxes(page.boxes, previous, nil, page_height, page_height)
        boxes = boxes |> List.flatten() |> Enum.map(&normalize_page_link_quad(&1, page.size))
        counts = if retain_counts?, do: [count - previous | counts], else: counts
        {%{page | boxes: boxes}, {count, counts}}
      end)

    {pages, Enum.reverse(counts)}
  end

  # Prepare final link hit geometry after all drawing transforms and clips,
  # with the real PDF page bounds. The byte writer consumes this projection.
  defp normalize_page_link_quad(box, {page_width, page_height}) do
    case Map.get(box, :drawing_affine_link_quads, Map.get(box, :link_quad_points)) do
      polygons when is_list(polygons) and is_tuple(hd(hd(polygons))) ->
        quads =
          Enum.flat_map(polygons, fn polygon ->
            case NativeElixirPdfUtilities.Validators.ClipGeometryValidator.project(
                   nil,
                   polygon,
                   {0, 0, page_width, page_height}
                 ) do
              {:ok, projected} -> projected
              {:error, _} = error -> throw({:render_resource_limit, error})
            end
          end)

        if quads == [] do
          Map.drop(box, [:link_url, :link_destination, :drawing_affine_link_quads])
        else
          polygons =
            Enum.map(quads, fn [x1, y1, x2, y2, x3, y3, x4, y4] ->
              [{x1, y1}, {x2, y2}, {x4, y4}, {x3, y3}]
            end)

          box
          |> Map.delete(:drawing_affine_link_quads)
          |> Map.put(
            :drawing_annotation_rect,
            NativeElixirPdfUtilities.HtmlToPdf.ImageMapGeometry.bounds(polygons)
          )
          |> Map.put(:drawing_link_quad_points, List.flatten(quads))
        end

      nil ->
        box

      [x1, y1, x2, y2, x3, y3, x4, y4] ->
        rect =
          case Map.fetch(box, :drawing_annotation_rect) do
            {:ok, prepared} ->
              prepared

            :error ->
              DrawingGeometry.intersect_clip(
                {box.x, box.y, box.x + box.width, box.y + box.height},
                DrawingGeometry.box_clip_bounds(Map.get(box, :clip))
              )
          end

        {left, bottom, right, top} =
          DrawingGeometry.intersect_clip(rect, {0, 0, page_width, page_height})

        case NativeElixirPdfUtilities.Validators.ClipGeometryValidator.project(
               nil,
               [{x1, y1}, {x2, y2}, {x4, y4}, {x3, y3}],
               {left, bottom, right, top}
             ) do
          {:ok, []} ->
            Map.drop(box, [:link_url, :link_destination])

          {:ok, quads} ->
            box
            |> Map.put(:drawing_annotation_rect, {left, bottom, right, top})
            |> Map.put(:drawing_link_quad_points, List.flatten(quads))

          {:error, _} = error ->
            throw({:render_resource_limit, error})
        end
    end
  end

  defp normalize_boxes(boxes, count, composition, parent_height, page_height) do
    Enum.map_reduce(boxes, count, fn box, count ->
      case box do
        %{type: :drawing_group} ->
          box =
            DrawingGeometry.rebase_writing_canvas(
              box,
              composition,
              page_height || parent_height || 0
            )

          count = count + 2
          HtmlValidator.check_render_resource(:max_entries, count, :writer)

          parent_height =
            if composition == nil,
              do: parent_height,
              else: elem(DrawingGeometry.composition_parts(composition), 2)

          box =
            case Map.get(box, :clip) do
              nil -> box
              clip -> Map.put(box, :clip, normalize_clip_rectangle(clip, parent_height, false))
            end

          transform = DrawingGeometry.local_group_transform(box, parent_height)

          composition =
            DrawingGeometry.compose_group(box, composition || {1, 1, 0, 0, nil, parent_height})

          local_clip = DrawingGeometry.local_clip(box, parent_height)

          local_clip =
            if is_map(local_clip) and Map.get(local_clip, :css_source_path, false),
              do: Map.put(local_clip, :css_print_height, page_height),
              else: local_clip

          {children, count} = normalize_boxes(box.boxes, count, composition, nil, page_height)
          children = List.flatten(children)

          scopes = Map.get(box, :css_compositing_scopes, [])

          children =
            if scopes == [],
              do: children,
              else:
                Enum.map(children, fn child ->
                  own = Map.get(child, :css_compositing_scopes, [])

                  combined =
                    if Enum.take(own, length(scopes)) == scopes, do: own, else: scopes ++ own

                  case NativeElixirPdfUtilities.Validators.CssCompositingValidator.validate_scopes(
                         combined
                       ) do
                    :ok -> Map.put(child, :css_compositing_scopes, combined)
                    error -> throw({:render_resource_limit, error})
                  end
                end)

          scopes =
            case children do
              [%{css_compositing_scopes: first} | _] ->
                Enum.reduce(children, first, fn child, prefix ->
                  HtmlValidator.reserve_render_resource(:max_work, length(prefix), :writer)
                  own = Map.get(child, :css_compositing_scopes, [])

                  prefix
                  |> Enum.zip(own)
                  |> Enum.take_while(fn {a, b} -> a == b end)
                  |> Enum.map(&elem(&1, 0))
                end)

              _ ->
                scopes
            end

          start = %{type: :drawing_group_start, transform: transform, clip: local_clip}

          start =
            if scopes == [], do: start, else: Map.put(start, :css_compositing_scopes, scopes)

          start =
            case Map.get(box, :embedded_widgets) do
              nil ->
                start

              descriptor ->
                fields =
                  case composition do
                    %{transform: matrix, clip: clip} ->
                      viewport =
                        DrawingGeometry.clip_bounds(clip) ||
                          DrawingGeometry.clip_bounds(
                            DrawingGeometry.transform_clip(
                              %{x: 0, y: 0, width: box.width, height: box.height},
                              matrix
                            )
                          )

                      case NativeElixirPdfUtilities.Validators.EmbeddedFormValidator.compose_affine(
                             descriptor,
                             matrix,
                             viewport,
                             DrawingGeometry.clip_expression(clip)
                           ) do
                        {:ok, fields} -> fields
                        {:error, _} = error -> throw({:render_resource_limit, error})
                      end

                    _ ->
                      {:ok, fields} =
                        NativeElixirPdfUtilities.Validators.EmbeddedFormValidator.compose(
                          descriptor,
                          composition
                        )

                      fields
                  end

                {:ok, source_token} =
                  NativeElixirPdfUtilities.Validators.EmbeddedFormValidator.source_identity(
                    descriptor
                  )

                Map.put(start, :embedded_widgets, %{
                  source_token: source_token,
                  document_id: descriptor.context.document_id,
                  context: descriptor.context,
                  token: descriptor.token,
                  fields: fields
                })
            end

          start =
            if(
              Map.get(box, :viewport_paint_role, Map.get(box, :role)) in [
                :frameset_viewport,
                :iframe_viewport,
                :page_writing_mode
              ],
              do: Map.put(start, :role, Map.get(box, :viewport_paint_role, Map.get(box, :role))),
              else: start
            )

          finish = %{type: :drawing_group_end}

          finish =
            if scopes == [], do: finish, else: Map.put(finish, :css_compositing_scopes, scopes)

          case Map.fetch(box, :actual_text) do
            :error ->
              {[start, children, finish], count}

            {:ok, text} ->
              HtmlValidator.reserve_render_resource(:max_output_bytes, byte_size(text), :writer)
              HtmlValidator.check_render_resource(:max_entries, count + 2, :writer)

              {[
                 %{type: :actual_text_start, text: text},
                 start,
                 children,
                 finish,
                 %{type: :actual_text_end}
               ], count + 2}
          end

        %{type: :flow_marker} ->
          count = count + 1
          HtmlValidator.check_render_resource(:max_entries, count, :writer)
          {[], count}

        %{type: :glyph_group, actual_text: text, boxes: children} ->
          count = count + 2
          HtmlValidator.check_render_resource(:max_entries, count, :writer)

          HtmlValidator.reserve_render_resource(
            :max_output_bytes,
            byte_size(text),
            :writer
          )

          {children, count} =
            normalize_boxes(children, count, composition, parent_height, page_height)

          {[%{type: :actual_text_start, text: text}] ++
             children ++ [%{type: :actual_text_end}], count}

        box ->
          count = count + 1
          HtmlValidator.check_render_resource(:max_entries, count, :writer)

          box =
            if Map.get(box, :type) == :rect and Map.get(box, :border_widths) == nil do
              Map.put(box, :border_widths, %{
                top: box.stroke_width,
                right: box.stroke_width,
                bottom: box.stroke_width,
                left: box.stroke_width
              })
            else
              box
            end

          box =
            if is_map(Map.get(box, :css_border_surface)),
              do:
                update_in(box, [:css_border_surface, :clip], &Map.put_new(&1, :border_radius, 0)),
              else: box

          box = normalize_group_annotation(box, composition, parent_height)
          {[clip_embedded_semantics(box, composition)], count}
      end
    end)
  end

  @doc "Validates the shared writer clip rectangle grammar, including rounded outer and inner rectangles."
  @spec validate_clip_rectangle(term()) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_clip_rectangle(clip) do
    if valid_clip_rectangle?(clip, true),
      do: :ok,
      else:
        drawing_group_error(
          "clip requires bounded rectangle geometry and an optional rounded inner rectangle"
        )
  end

  @doc "Validates native paint boxes using the same geometry and annotation rules as PDF writing."
  @spec validate_native_boxes(term()) :: :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_native_boxes(boxes) do
    HtmlValidator.with_render_budget(fn ->
      case boxes do
        boxes when is_list(boxes) ->
          HtmlValidator.check_render_resource(:max_entries, length(boxes), :writer)

          with :ok <- validate_actual_text_spans(boxes) do
            Enum.reduce_while(boxes, :ok, fn box, :ok ->
              case valid_box?(box) do
                true ->
                  {:cont, :ok}

                false ->
                  {:halt,
                   drawing_group_error("native paint requires valid existing writer boxes")}

                error ->
                  {:halt, error}
              end
            end)
          end
          |> case do
            :ok ->
              NativeElixirPdfUtilities.Validators.CssCompositingValidator.validate_ancestry(boxes)

            error ->
              error
          end

        _ ->
          drawing_group_error("native paint requires an ordered list of writer boxes")
      end
    end)
  end

  # Prepared pages contain these paired markers after glyph expansion. Admitting
  # them here keeps preparation reusable for native form and Math paint.
  defp validate_actual_text_spans(boxes) do
    result =
      Enum.reduce_while(boxes, 0, fn box, depth ->
        next =
          case box do
            %{type: :actual_text_start} -> depth + 1
            %{type: :actual_text_end} -> depth - 1
            _ -> depth
          end

        cond do
          next < 0 ->
            {:halt, :unbalanced}

          next > Limits.get(:max_depth) ->
            {:halt,
             Diagnostics.error(
               :writer,
               :resource_limit_exceeded,
               "ActualText nesting exceeds max_depth",
               module: __MODULE__,
               operation: :write_pdf
             )}

          true ->
            {:cont, next}
        end
      end)

    case result do
      0 -> :ok
      {:error, _} = error -> error
      _ -> drawing_group_error("ActualText markers must be balanced within each paint surface")
    end
  end

  defp valid_box?(box, parent_height \\ nil) do
    compositing =
      case box do
        box
        when not is_map_key(box, :css_compositing_paint) and
               not is_map_key(box, :css_inner_opacity_key) and
               not is_map_key(box, :css_compositing_scopes) ->
          :ok

        _ ->
          NativeElixirPdfUtilities.Validators.CssCompositingValidator.validate_box(box)
      end

    with :ok <- compositing do
      case box do
        %{type: :actual_text_start, text: text} ->
          is_binary(text) and String.valid?(text) and
            is_boolean(Map.get(box, :break_join?, false)) and
            Enum.all?(
              Map.keys(box),
              &(&1 in [:type, :text, :break_join?, :css_compositing_scopes])
            )

        %{type: :actual_text_end} ->
          map_size(Map.delete(box, :css_compositing_scopes)) == 1

        %{css_source_positioned: positioned} ->
          is_boolean(positioned) and
            (not positioned or
               ((Map.get(box, :type) == :image or
                   (Map.get(box, :type) == :text and
                      match?(%{type: :embedded}, Map.get(box, :font_face)))) and
                  Map.get(box, :snap_to_css_pixel_grid, false) == false)) and
            valid_box?(Map.delete(box, :css_source_positioned), parent_height)

        %{initial_select_opacity: opacity} ->
          case opacity do
            %{owner: owner, alpha: alpha} when is_reference(owner) ->
              alpha in [0.7, 1.0] and
                Enum.all?(Map.keys(opacity), &(&1 in [:owner, :alpha, :clip])) and
                (not Map.has_key?(opacity, :clip) or
                   (is_map(opacity.clip) and valid_clip_rectangle?(opacity.clip, true))) and
                Map.get(box, :form_owner, owner) == owner and
                valid_box?(Map.delete(box, :initial_select_opacity), parent_height)

            _ ->
              false
          end

        %{css_border_surface: surface} ->
          case surface do
            %{alpha: 1.0, clip: clip} ->
              map_size(surface) == 2 and is_map(clip) and valid_clip_rectangle?(clip, true) and
                valid_box?(Map.delete(box, :css_border_surface), parent_height)

            _ ->
              false
          end

        %{native_menu_clip: clip} ->
          is_map(clip) and valid_clip_rectangle?(clip, true) and
            valid_box?(Map.delete(box, :native_menu_clip), parent_height)

        %{type: type, link_quad_points: quad}
        when type not in [:text, :image, :link_region] and not is_nil(quad) ->
          false

        %{type: type, link_quads: _} when type != :link_region ->
          false

        %{drawing_annotation_rect: _} ->
          false

        %{drawing_page_height: _} ->
          false

        %{drawing_link_quad_points: _} ->
          false

        %{drawing_affine_link_quads: _} ->
          false

        %{type: :drawing_group} ->
          case valid_drawing_group(box, 1, {1, 1, 0, 0}, 0, parent_height) do
            {:ok, _count} -> true
            {:error, _} = error -> error
          end

        %{type: :glyph_group, actual_text: text, boxes: children}
        when is_binary(text) and is_list(children) ->
          valid_glyph_group?(text, children, 1)

        %{type: :flow_marker, x: x, y: y, width: width, height: height}
        when is_number(x) and is_number(y) and is_number(width) and width == 0 and
               is_number(height) and height >= 0 ->
          Enum.all?(
            [
              :text,
              :image,
              :fill_color,
              :stroke_color,
              :font_face,
              :glyph_ids,
              :link_url,
              :link_destination,
              :form_control
            ],
            &(Map.get(box, &1) == nil)
          )

        %{type: :link_region, x: x, y: y, width: width, height: height}
        when is_number(x) and is_number(y) and is_number(width) and is_number(height) and
               width > 0 and
               height > 0 ->
          Enum.all?([x, y, width, height, x + width, y + height], &bounded_number?/1) and
            Enum.all?(
              [:text, :image, :font_face, :glyph_ids, :form_control, :fill_color, :stroke_color],
              &(Map.get(box, &1) == nil)
            ) and
            (Map.get(box, :link_url) != nil or Map.get(box, :link_destination) != nil) and
            (not Map.has_key?(box, :link_quads) or
               NativeElixirPdfUtilities.Validators.ImageMapValidator.valid_link_region?(box)) and
            valid_clip_rectangle?(Map.get(box, :clip), true) and valid_link_box?(box)

        %{type: :text, text: text, x: x, y: y, font_size: font_size, font: font, color: color}
        when is_binary(text) and is_number(x) and is_number(y) and is_number(font_size) and
               font_size >= 0 and is_binary(font) ->
          valid_text_typography?(box) and valid_color?(color) and valid_font_box?(box) and
            valid_clip_rectangle?(Map.get(box, :clip), true) and valid_link_box?(box)

        %{
          type: :rect,
          x: x,
          y: y,
          width: width,
          height: height,
          fill_color: fill_color,
          stroke_color: stroke_color,
          stroke_width: stroke_width,
          border_radius: border_radius
        }
        when is_number(x) and is_number(y) and is_number(width) and is_number(height) and
               width > 0 and height > 0 and is_number(stroke_width) and stroke_width >= 0 and
               is_number(border_radius) and border_radius >= 0 ->
          Map.get(box, :shape, :rectangle) in [
            :rectangle,
            :wave,
            {:triangle, :up},
            {:triangle, :down},
            {:triangle, :left},
            {:triangle, :right},
            {:chevron, :down},
            {:diagonal, :up}
          ] and
            (Map.get(box, :shape) != :wave or
               (fill_color == nil and stroke_color != nil and stroke_width > 0 and
                  border_radius == 0 and
                  not Map.has_key?(box, :border_widths) and not Map.has_key?(box, :border_styles) and
                  is_number(Map.get(box, :wave_offset, 0.0)) and
                  abs(Map.get(box, :wave_offset, 0.0)) <= Limits.get(:max_numeric_magnitude))) and
            (Map.get(box, :role) != :select_arrow or
               (Map.get(box, :shape) == {:chevron, :down} and is_map(Map.get(box, :clip)))) and
            valid_optional_color?(fill_color) and valid_optional_color?(stroke_color) and
            (not is_map_key(box, :border_radii) or valid_corner_radii?(box.border_radii)) and
            valid_baseline_paint?(box) and
            valid_gauge_frame?(box) and
            valid_range_frame?(box) and
            is_boolean(Map.get(box, :gauge_quantize_value, false)) and
            is_boolean(Map.get(box, :gauge_clip_track, false)) and
            case Map.get(box, :gauge_fraction) do
              nil -> true
              fraction -> is_number(fraction) and fraction >= 0 and fraction <= 1
            end and
            case Map.get(box, :gauge_gradient) do
              nil ->
                true

              colors ->
                is_list(colors) and length(colors) == 4 and
                  Enum.all?(colors, fn color ->
                    is_tuple(color) and tuple_size(color) == 3 and valid_color?(color)
                  end)
            end and
            valid_clip_rectangle?(Map.get(box, :clip), true) and
            valid_clip_rectangle?(Map.get(box, :border_cutout)) and
            valid_border_widths?(Map.get(box, :border_widths)) and
            valid_border_colors?(Map.get(box, :border_colors)) and
            valid_border_styles?(Map.get(box, :border_styles)) and
            (not is_nil(fill_color) or visible_border?(box) or is_map(Map.get(box, :form_control)))

        %{type: :image, x: x, y: y, width: width, height: height, image: image}
        when is_number(x) and is_number(y) and is_number(width) and is_number(height) and
               width > 0 and height > 0 ->
          valid_image?(image) and valid_clip_rectangle?(Map.get(box, :clip), true) and
            valid_baseline_paint?(box) and valid_link_box?(box)

        _ ->
          false
      end
    end
  end

  # The frame is relative to each rectangle, so pagination can translate paint
  # without reparsing state or losing the native widget's final page-grid phase.
  @doc false
  @spec valid_range_frame?(map()) :: boolean()
  def valid_range_frame?(box) do
    tick_valid? =
      case {Map.get(box, :role), Map.get(box, :range_tick_frame)} do
        {:range_tick, {content_left, content_width, position}} ->
          Enum.all?(
            [content_left, content_width, position],
            &match?({:ok, _}, HtmlValidator.normalize_geometry_number(&1))
          ) and
            content_left >= 0 and content_width >= 0 and position >= 0 and position <= 1

        {role, nil} ->
          role != :range_tick

        _ ->
          false
      end

    tick_valid? and
      case Map.get(box, :range_frame) do
        nil ->
          Map.get(box, :role) not in [
            :range_track,
            :range_value,
            :range_border,
            :range_thumb,
            :range_tick
          ]

        {dx, dy, width, height, thumb_left, thumb_top} ->
          Map.get(box, :role) in [
            :range_track,
            :range_value,
            :range_border,
            :range_thumb,
            :range_tick
          ] and
            Enum.all?(
              [
                dx,
                dy,
                width,
                height,
                thumb_left,
                thumb_top,
                Map.get(box, :x),
                Map.get(box, :y)
              ],
              &match?({:ok, _}, HtmlValidator.normalize_geometry_number(&1))
            ) and
            Enum.all?(
              [box.x - dx, box.y - dy, box.x - dx + width, box.y - dy + height],
              &match?({:ok, _}, HtmlValidator.normalize_geometry_number(&1))
            ) and width > 0 and height > 0

        _ ->
          false
      end
  end

  defp valid_gauge_frame?(box) do
    case Map.get(box, :gauge_frame) do
      nil ->
        true

      {dx, dy, width, height} ->
        Enum.all?(
          [dx, dy, width, height],
          &match?({:ok, _}, HtmlValidator.normalize_geometry_number(&1))
        ) and width > 0 and height > 0 and
          dx >= 0 and dx <= width and dy >= 0 and dy <= height and
          Map.get(box, :role) in [
            :gauge_track,
            :gauge_value,
            :gauge_indeterminate,
            :gauge_outline
          ] and
          NativeElixirPdfUtilities.Validators.HtmlGaugeValidator.valid_prepared?(
            Map.get(box, :gauge_state)
          )

      _ ->
        false
    end
  end

  @doc false
  @spec validate_drawing_group(map()) :: :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_drawing_group(box) do
    case valid_drawing_group(box, 1, {1, 1, 0, 0}, 0) do
      {:ok, _count} -> :ok
      error -> error
    end
  end

  # Group dimensions are viewport metadata. Only the explicit clip restricts
  # nondegenerate viewports; a zero dimension prepares an empty visible region.
  defp valid_drawing_group(box, depth, parent_transform, count, parent_height \\ nil) do
    with :ok <-
           NativeElixirPdfUtilities.Validators.CssCompositingValidator.validate_box(box),
         :ok <-
           NativeElixirPdfUtilities.Validators.CssProjectionValidator.validate_descriptor(
             Map.get(box, :css_projection)
           ) do
      HtmlValidator.check_render_resource(:max_depth, depth, :writer)
      HtmlValidator.check_render_resource(:max_entries, count + 2, :writer)

      case box do
        %{width: width, height: height, transform: {a, b, c, d, e, f}, boxes: children}
        when is_number(width) and width >= 0 and is_number(height) and height >= 0 and
               is_list(children) ->
          baseline = Map.get(box, :baseline, 0)
          clip = Map.get(box, :clip)
          spans = validate_actual_text_spans(children)

          cond do
            Map.has_key?(box, :actual_text) and
                not (is_binary(box.actual_text) and String.valid?(box.actual_text)) ->
              drawing_group_error("drawing_group ActualText must be valid UTF-8")

            spans != :ok ->
              spans

            Map.has_key?(box, :drawing_annotation_rect) or Map.has_key?(box, :drawing_page_height) ->
              drawing_group_error(
                "drawing_group cannot contain caller-supplied private prepared fields"
              )

            not is_boolean(Map.get(box, :snap_to_css_pixel_grid, false)) ->
              drawing_group_error("drawing_group snap_to_css_pixel_grid must be boolean")

            Map.get(box, :role) == :overflow_clip and
                (box.transform != {1, 0, 0, 1, 0, 0} or not is_map(clip)) ->
              drawing_group_error(
                "overflow clipping must preserve the containing coordinate plane"
              )

            Map.get(box, :viewport_paint_role) not in [
              nil,
              :iframe_viewport,
              :frameset_viewport,
              :page_writing_mode
            ] ->
              drawing_group_error(
                "drawing_group viewport paint role must identify an iframe, frameset or document writing viewport"
              )

            not Enum.all?([width, height, a, b, c, d, e, f, baseline], &bounded_number?/1) ->
              drawing_group_error(
                "drawing_group dimensions, baseline and affine values must be numeric and within max_numeric_magnitude"
              )

            baseline < 0 or baseline > height ->
              drawing_group_error("drawing_group baseline must lie within its local height")

            a * d - b * c == 0 ->
              drawing_group_error("drawing_group affine matrix must remain nondegenerate")

            not valid_clip_rectangle?(clip, true) ->
              drawing_group_error(
                "drawing_group clip requires bounded numeric x/y, non-negative width/height and valid rounded corners"
              )

            not is_nil(Map.get(box, :form_control)) ->
              drawing_group_error(
                "drawing_group form controls require transformed widget support",
                :unsupported_form
              )

            not is_nil(Map.get(box, :link_destination)) ->
              drawing_group_error(
                "drawing_group destinations require scoped root placement and final composition geometry",
                :unsupported_html
              )

            not is_nil(Map.get(box, :link_url)) ->
              drawing_group_error("drawing_group links belong on child text boxes")

            true ->
              box =
                if is_map(clip),
                  do: Map.put(box, :clip, normalize_clip_rectangle(clip, parent_height, false)),
                  else: box

              parent =
                case parent_transform do
                  {sx, sy, tx, ty} -> {sx, sy, tx, ty, nil, parent_height}
                  matrix -> %{transform: matrix, clip: nil, height: parent_height}
                end

              composition = DrawingGeometry.compose_group(box, parent)
              {transform, _clip, paint_height} = DrawingGeometry.composition_parts(composition)

              widget_validation =
                case Map.get(box, :embedded_widgets) do
                  nil ->
                    :ok

                  descriptor ->
                    case composition do
                      %{} ->
                        case NativeElixirPdfUtilities.Validators.EmbeddedFormValidator.resolve(
                               descriptor
                             ) do
                          {:ok, _fields} -> :ok
                          error -> error
                        end

                      _ ->
                        NativeElixirPdfUtilities.Validators.EmbeddedFormValidator.validate_composition(
                          descriptor,
                          composition
                        )
                    end
                end

              clip_bounds =
                case DrawingGeometry.transform_clip(
                       DrawingGeometry.local_clip(box, parent_height),
                       transform
                     ) do
                  nil -> []
                  bounds -> Tuple.to_list(DrawingGeometry.clip_bounds(bounds))
                end

              viewport_bounds =
                DrawingGeometry.transform_clip(
                  %{x: 0, y: 0, width: width, height: height},
                  transform
                )
                |> DrawingGeometry.clip_bounds()

              matrix_values = DrawingGeometry.affine_matrix(transform) |> Tuple.to_list()

              if widget_validation != :ok do
                widget_validation
              else
                if Enum.all?(
                     matrix_values ++ Tuple.to_list(viewport_bounds) ++ clip_bounds,
                     &bounded_number?/1
                   ) do
                  Enum.reduce_while(children, {:ok, count + 2}, fn child, {:ok, count} ->
                    result =
                      case child do
                        %{type: :drawing_group} ->
                          valid_drawing_group(child, depth + 1, transform, count, paint_height)

                        %{type: type} = marker
                        when type in [:actual_text_start, :actual_text_end] ->
                          HtmlValidator.check_render_resource(:max_entries, count + 1, :writer)

                          if valid_box?(marker),
                            do: {:ok, count + 1},
                            else:
                              drawing_group_error(
                                "drawing_group ActualText markers require valid source text and balanced spans"
                              )

                        child when is_map(child) ->
                          HtmlValidator.check_render_resource(:max_entries, count + 1, :writer)

                          pieces =
                            if child[:type] == :glyph_group,
                              do: Map.get(child, :boxes),
                              else: [child]

                          if is_list(pieces) and child[:type] == :glyph_group do
                            HtmlValidator.check_render_resource(
                              :max_entries,
                              count + length(pieces) + 2,
                              :writer
                            )
                          end

                          cond do
                            not is_list(pieces) ->
                              drawing_group_error(
                                "drawing_group children must contain valid existing writer boxes"
                              )

                            not is_nil(Map.get(child, :form_control)) or
                                Enum.any?(
                                  pieces,
                                  &(is_map(&1) and not is_nil(Map.get(&1, :form_control)))
                                ) ->
                              drawing_group_error(
                                "drawing_group form controls require transformed widget support",
                                :unsupported_form
                              )

                            child[:type] not in [
                              :text,
                              :rect,
                              :image,
                              :link_region,
                              :glyph_group,
                              :flow_marker
                            ] or
                              not is_boolean(Map.get(child, :snap_to_css_pixel_grid, false)) or
                                not valid_box?(child) ->
                              drawing_group_error(
                                "drawing_group children must contain valid text, rectangle, image, link_region, glyph_group or drawing_group boxes"
                              )

                            not Enum.all?(
                              pieces,
                              &valid_group_geometry?(&1, transform, paint_height)
                            ) ->
                              drawing_group_error(
                                "drawing_group child geometry and transformed bounds must be within max_numeric_magnitude"
                              )

                            true ->
                              count =
                                count +
                                  if child[:type] == :glyph_group, do: length(pieces) + 2, else: 1

                              HtmlValidator.check_render_resource(:max_entries, count, :writer)
                              {:ok, count}
                          end

                        _ ->
                          drawing_group_error("drawing_group children must be writer box maps")
                      end

                    case result do
                      {:ok, _count} -> {:cont, result}
                      {:error, _} -> {:halt, result}
                    end
                  end)
                else
                  drawing_group_error(
                    "drawing_group cumulative transform and viewport bounds exceed max_numeric_magnitude"
                  )
                end
              end
          end

        _ ->
          drawing_group_error(
            "drawing_group requires non-negative width/height, a six-value transform and a list of boxes"
          )
      end
    end
  end

  defp bounded_number?(value) do
    is_number(value) and abs(value) <= Limits.get(:max_numeric_magnitude)
  end

  defp valid_group_geometry?(box, transform, page_height) do
    width = Map.get(box, :annotation_width, Map.get(box, :width, 0))

    height =
      if box.type == :text, do: Map.get(box, :line_height, box.font_size * 1.2), else: box.height

    dimensions =
      [box.x, box.y, width, height] ++
        Enum.map(
          [
            :font_size,
            :baseline_snap_depth,
            :text_baseline_offset,
            :stroke_width,
            :border_radius,
            :letter_spacing,
            :word_spacing,
            :_justification_spacing
          ],
          &Map.get(box, &1, 0)
        ) ++
        if(box.type == :rect, do: Map.values(Map.get(box, :border_widths) || %{}), else: [])

    {x, y} =
      if box.type == :text,
        do: DrawingGeometry.text_position(box, page_height),
        else: {box.x, box.y}

    corners =
      Enum.map([{x, y}, {x + width, y}, {x + width, y + height}, {x, y + height}], fn
        {x, y} -> DrawingGeometry.transform_point(x, y, transform)
      end)

    Enum.all?(dimensions, &bounded_number?/1) and width >= 0 and height >= 0 and
      Enum.all?(corners, fn {x, y} -> bounded_number?(x) and bounded_number?(y) end) and
      valid_prepared_box_clips?(box, page_height) and
      Enum.all?(
        [Map.get(box, :link_rect)] ++
          case Map.get(box, :clip) do
            nil ->
              []

            clip ->
              prepared =
                normalize_clip_rectangle(
                  clip,
                  page_height,
                  Map.get(box, :snap_to_css_pixel_grid, false) and
                    (Map.has_key?(clip, :inner_clip) or Map.has_key?(clip, :border_radii))
                )

              [prepared, Map.get(prepared, :inner_clip)]
          end,
        fn clip ->
          case DrawingGeometry.transform_clip(clip, transform) do
            nil ->
              true

            bounds ->
              Enum.all?(Tuple.to_list(DrawingGeometry.clip_bounds(bounds)), &bounded_number?/1)
          end
        end
      )
  end

  defp drawing_group_error(message, reason \\ :invalid_pdf_input) do
    Diagnostics.error(:pdf, reason, message, operation: :write_pdf, module: __MODULE__)
  end

  defp normalize_group_annotation(box, composition, parent_height) do
    page_height =
      if composition == nil,
        do: parent_height,
        else: elem(DrawingGeometry.composition_parts(composition), 2)

    box =
      case Map.get(box, :clip) do
        nil ->
          box

        clip ->
          Map.put(
            box,
            :clip,
            normalize_clip_rectangle(
              clip,
              page_height,
              Map.get(box, :snap_to_css_pixel_grid, false) and
                (Map.has_key?(clip, :inner_clip) or Map.has_key?(clip, :border_radii))
            )
          )
      end

    composition =
      case composition do
        {sx, sy, tx, ty, clip, height} ->
          content_clip = Map.get(box, :clip)

          if match?({:polygon, _}, clip) or
               (is_map(content_clip) and
                  (Map.has_key?(content_clip, :border_radii) or
                     Map.get(content_clip, :border_radius, 0) > 0 or
                     Map.has_key?(content_clip, :inner_clip))) do
            %{transform: {sx, 0, 0, sy, tx, ty}, clip: clip, height: height}
          else
            composition
          end

        _ ->
          composition
      end

    box =
      case composition do
        nil ->
          box

        composition ->
          Map.put(
            box,
            :drawing_page_height,
            elem(DrawingGeometry.composition_parts(composition), 2)
          )
      end

    box =
      case {Map.get(box, :type), composition} do
        {:link_region, {sx, sy, tx, ty, clip, _height}} when is_map_key(box, :link_quads) ->
          quads =
            Enum.map(box.link_quads, fn quad ->
              Enum.map(quad, fn {x, y} ->
                DrawingGeometry.transform_point(x, y, {sx, sy, tx, ty})
              end)
            end)

          clip =
            DrawingGeometry.intersect_clip(
              clip,
              DrawingGeometry.transform_box_clip(Map.get(box, :clip), {sx, sy, tx, ty})
            )

          quads =
            if clip == nil,
              do: quads,
              else: NativeElixirPdfUtilities.HtmlToPdf.ImageMapGeometry.clip_quads(quads, clip)

          if quads == [] do
            Map.drop(box, [:link_url, :link_destination])
          else
            box
            |> Map.put(:link_quads, quads)
            |> Map.put(
              :drawing_annotation_rect,
              NativeElixirPdfUtilities.HtmlToPdf.ImageMapGeometry.bounds(quads)
            )
          end

        _ ->
          box
      end

    box =
      case {composition, Map.get(box, :link_quad_points)} do
        {{sx, sy, tx, ty, _clip, _height}, points} when is_list(points) ->
          points =
            points
            |> Enum.chunk_every(2)
            |> Enum.flat_map(fn [x, y] -> [sx * x + tx, sy * y + ty] end)

          Map.put(box, :link_quad_points, points)

        _ ->
          box
      end

    case {composition, box} do
      {%{transform: _, clip: _} = affine, linked}
      when is_map_key(linked, :link_url) or is_map_key(linked, :link_destination) ->
        normalize_affine_annotation(linked, affine)

      {{sx, sy, tx, ty, clip, page_height}, %{type: :text} = linked}
      when is_map_key(linked, :link_url) or is_map_key(linked, :link_destination) ->
        width = Map.get(box, :annotation_width, Map.get(box, :width))
        height = Map.get(box, :line_height, box.font_size * 1.2)

        {x, y} = DrawingGeometry.text_position(box, page_height)
        [x, y] = Enum.map([x, y], &Float.round(&1 * 1.0, 4))
        rect = {sx * x + tx, sy * y + ty, sx * (x + width) + tx, sy * (y + height) + ty}

        rect =
          DrawingGeometry.intersect_clip(
            rect,
            DrawingGeometry.transform_box_clip(Map.get(box, :clip), {sx, sy, tx, ty})
          )

        {left, bottom, right, top} = DrawingGeometry.intersect_clip(rect, clip)

        if right > left and top > bottom,
          do: Map.put(box, :drawing_annotation_rect, {left, bottom, right, top}),
          else: Map.drop(box, [:link_url, :link_destination])

      {{_sx, _sy, _tx, _ty, clip, _height}, %{type: type} = linked}
      when type in [:image, :link_region] and not is_map_key(linked, :link_quads) and
             (is_map_key(linked, :link_url) or is_map_key(linked, :link_destination)) ->
        {sx, sy, tx, ty, _clip, _height} = composition
        region = Map.get(box, :link_rect, Map.take(box, [:x, :y, :width, :height]))
        rect = DrawingGeometry.transform_clip(region, {sx, sy, tx, ty})
        # Explicit link_rect is the border box, including contain letterboxing.
        # An image's fit clip restricts ink, not that authored clickable box.
        rect =
          if Map.has_key?(box, :link_rect),
            do: rect,
            else:
              DrawingGeometry.intersect_clip(
                rect,
                DrawingGeometry.transform_box_clip(Map.get(box, :clip), {sx, sy, tx, ty})
              )

        {left, bottom, right, top} = DrawingGeometry.intersect_clip(rect, clip)

        if right > left and top > bottom do
          box = Map.put(box, :drawing_annotation_rect, {left, bottom, right, top})

          box
        else
          Map.drop(box, [:link_url, :link_destination])
        end

      _ ->
        box
    end
  end

  # The reading order follows the laid-out text and artwork inside the child
  # viewport. An annotation can retain a visible hit area beyond its paint.
  defp clip_embedded_semantics(box, composition) do
    case box do
      %{pdf_semantic: {_, [_ordinal, _host | _]}, type: type}
      when not is_nil(composition) and not is_map_key(box, :drawing_annotation_rect) and
             type in [:text, :image, :rect] ->
        {matrix, clip, height} = DrawingGeometry.composition_parts(composition)
        {left, bottom, right, top} = semantic_paint_bounds(box, height)

        visible =
          case {matrix, clip, Map.get(box, :clip)} do
            {{sx, sy, tx, ty}, {_, _, _, _}, nil} ->
              bounds = {sx * left + tx, sy * bottom + ty, sx * right + tx, sy * top + ty}
              {x1, y1, x2, y2} = DrawingGeometry.intersect_clip(bounds, clip)
              x2 > x1 and y2 > y1

            {matrix, clip, content_clip} ->
              polygon = [{left, bottom}, {right, bottom}, {right, top}, {left, top}]
              project_polygons([polygon], matrix, clip, content_clip) != []
          end

        if visible, do: box, else: Map.delete(box, :pdf_semantic)

      _ ->
        box
    end
  end

  defp semantic_paint_bounds(box, height) do
    {top, bottom} = PageGeometry.box_vertical_bounds(box)
    bounds = {box.x, bottom, box.x + Map.get(box, :width, 0), top}

    case box do
      %{type: :text, font_face: %{type: :embedded}} ->
        {x, y} = DrawingGeometry.text_position(box, height)

        case FontValidator.prepare_text_ink_rectangle(%{box | x: x, y: y}) do
          {:ok, ink} -> ink || bounds
          {:error, _} = error -> throw({:render_resource_limit, error})
        end

      _ ->
        bounds
    end
  end

  # Affine hit geometry follows each actual transformed corner and containing
  # clip polygon. The rectangle is only the PDF annotation's required bounds.
  defp normalize_affine_annotation(box, %{transform: matrix, clip: clip, height: height}) do
    polygons =
      case box do
        %{link_quads: quads} ->
          quads

        %{link_quad_points: [x1, y1, x2, y2, x3, y3, x4, y4]} ->
          [[{x1, y1}, {x2, y2}, {x4, y4}, {x3, y3}]]

        %{type: :text} ->
          {x, y} = DrawingGeometry.text_position(box, height)
          width = Map.get(box, :annotation_width, box.width)
          line = Map.get(box, :line_height, box.font_size * 1.2)
          [[{x, y}, {x + width, y}, {x + width, y + line}, {x, y + line}]]

        _ ->
          region = Map.get(box, :link_rect, Map.take(box, [:x, :y, :width, :height]))
          x = region.x
          y = region.y
          width = region.width
          height = region.height
          [[{x, y}, {x + width, y}, {x + width, y + height}, {x, y + height}]]
      end

    content_clip = Map.get(box, :clip)

    use_content_clip =
      not Map.has_key?(box, :link_rect) or
        (is_map(content_clip) and
           (Map.has_key?(content_clip, :inner_clip) or
              (Map.has_key?(content_clip, :border_radius) or
                 Map.has_key?(content_clip, :border_radii))))

    projected = project_polygons(polygons, matrix, clip, if(use_content_clip, do: content_clip))

    if projected == [] do
      Map.drop(box, [:link_url, :link_destination, :link_quad_points, :link_quads])
    else
      polygons =
        Enum.map(projected, fn [x1, y1, x2, y2, x3, y3, x4, y4] ->
          [{x1, y1}, {x2, y2}, {x4, y4}, {x3, y3}]
        end)

      box
      |> Map.drop([:link_quad_points, :link_quads])
      |> Map.put(:drawing_affine_link_quads, polygons)
      |> Map.put(
        :drawing_annotation_rect,
        NativeElixirPdfUtilities.HtmlToPdf.ImageMapGeometry.bounds(polygons)
      )
    end
  end

  defp project_polygons(polygons, matrix, clip, content_clip) do
    clip =
      DrawingGeometry.intersect_clip(
        clip,
        DrawingGeometry.transform_box_clip(content_clip, matrix)
      )

    expression = DrawingGeometry.clip_expression(clip)

    expression =
      if content_clip != nil,
        do:
          {:intersection,
           [
             expression || {:intersection, []},
             DrawingGeometry.box_clip_expression(content_clip, matrix)
           ]},
        else: expression

    Enum.flat_map(polygons, fn polygon ->
      polygon =
        Enum.map(polygon, fn {x, y} -> DrawingGeometry.transform_point(x, y, matrix) end)

      bounds = DrawingGeometry.clip_bounds({:polygon, polygon})
      viewport = DrawingGeometry.clip_bounds(clip) || bounds

      if NativeElixirPdfUtilities.HtmlToPdf.ClipGeometry.convex?(polygon) do
        case NativeElixirPdfUtilities.Validators.ClipGeometryValidator.project(
               expression,
               polygon,
               viewport
             ) do
          {:ok, quads} -> quads
          {:error, _} = error -> throw({:render_resource_limit, error})
        end
      else
        []
      end
    end)
  end

  @compile {:inline, valid_baseline_paint?: 1}
  defp valid_baseline_paint?(box) do
    case Map.fetch(box, :text_baseline_offset) do
      :error -> true
      {:ok, offset} -> bounded_number?(offset)
    end and
      case Map.fetch(box, :baseline_snap_depth) do
        {:ok, depth} -> is_number(depth) and depth >= 0
        :error -> true
      end
  end

  # Absent optional controls have admitted identity/zero initial values. Avoid
  # running four property validators for plain low-level PDF text boxes.
  @compile {:inline, valid_text_typography?: 1}
  defp valid_text_typography?(box) do
    case box do
      box
      when not is_map_key(box, :glyph_basis) and
             not is_map_key(box, :bidi_direction) and not is_map_key(box, :bidi_levels) and
             not is_map_key(box, :word_spacing) and not is_map_key(box, :_justification_spacing) and
             not is_map_key(box, :_justification_boundaries) and
             not is_map_key(box, :text_baseline_offset) and
             not is_map_key(box, :baseline_snap_depth) and
             not is_map_key(box, :text_stroke_color) and not is_map_key(box, :text_stroke_width) ->
        true

      _ ->
        case box do
          box
          when not is_map_key(box, :text_stroke_width) and not is_map_key(box, :text_stroke_color) ->
            true

          _ ->
            NativeElixirPdfUtilities.Validators.CssBoxPaintValidator.valid_text_box?(box)
        end and
          NativeElixirPdfUtilities.Validators.CssWritingModeValidator.valid_paint?(box) and
          NativeElixirPdfUtilities.Validators.TextBidiValidator.valid_paint?(box) and
          NativeElixirPdfUtilities.Validators.CssTextSpacingValidator.valid_paint?(box) and
          valid_baseline_paint?(box)
    end
  end

  @doc "Checks an already decoded image using the same byte, pixel and alpha contract as PDF painting."
  @spec valid_image?(term()) :: boolean()
  def valid_image?(image) do
    case image do
      # The eight TIFF orientation codes are a fixed image-format vocabulary.
      %{image_orientation: orientation} when orientation not in 1..8 ->
        false

      %{logical_text: text} ->
        if is_binary(text),
          do:
            HtmlValidator.check_render_resource(
              :max_output_bytes,
              byte_size(text),
              :writer
            )

        is_binary(text) and String.valid?(text, :fast_ascii) and
          valid_image?(Map.delete(image, :logical_text))

      %{format: :pdf_form, data: source, width_px: width_px, height_px: height_px}
      when is_binary(source) and is_integer(width_px) and width_px > 0 and
             is_integer(height_px) and height_px > 0 ->
        case PdfFormValidator.prepare_source(source) do
          {:ok, _form} ->
            true

          {:error, {:resource_limit_exceeded, _diagnostic}} = error ->
            throw({:render_resource_limit, error})

          {:error, {_reason, %{stage: stage}}} = error
          when stage in [:geometry, :optional_content, :version] ->
            throw({:render_resource_limit, error})

          {:error, _diagnostic} ->
            false
        end

      %{
        format: format,
        data: data,
        width_px: width_px,
        height_px: height_px,
        color_space: color_space,
        bits_per_component: depth
      }
      when format in [:png, :jpeg] and is_binary(data) and is_integer(width_px) and
             is_integer(height_px) and width_px > 0 and height_px > 0 and
             color_space in [:device_gray, :device_rgb, :device_cmyk] and depth in [8, 16] ->
        inverted = Map.get(image, :inverted_cmyk, false)

        convention = Map.get(image, :color_transform)

        valid_convention =
          case {format, color_space, convention, inverted} do
            {_, _, nil, _} -> true
            {:jpeg, :device_gray, :gray, false} -> true
            {:jpeg, :device_rgb, value, false} when value in [:rgb, :ycbcr] -> true
            {:jpeg, :device_cmyk, :cmyk, false} -> true
            {:jpeg, :device_cmyk, value, true} when value in [:adobe_cmyk, :ycck] -> true
            _ -> false
          end

        valid_depth = format == :png or depth == 8

        valid_samples =
          format == :jpeg or
            (color_space in [:device_gray, :device_rgb] and
               byte_size(data) ==
                 width_px * height_px * div(depth, 8) *
                   if(color_space == :device_gray, do: 1, else: 3))

        valid_depth and valid_samples and valid_convention and is_boolean(inverted) and
          is_boolean(Map.get(image, :interpolate, false)) and
          (not inverted or (format == :jpeg and color_space == :device_cmyk)) and
          case Map.get(image, :alpha_data) do
            nil ->
              true

            alpha when is_binary(alpha) ->
              image.format == :png and
                byte_size(alpha) == image.width_px * image.height_px * div(depth, 8)

            _ ->
              false
          end

      _ ->
        false
    end
  end

  defp valid_corner_radii?(radii) do
    case radii do
      nil ->
        true

      radii when is_map(radii) ->
        Enum.sort(Map.keys(radii)) == [:bottom_left, :bottom_right, :top_left, :top_right] and
          Enum.all?(radii, fn {_corner, pair} ->
            case pair do
              {rx, ry} ->
                Enum.all?([rx, ry], fn value ->
                  is_number(value) and value >= 0 and
                    match?({:ok, _}, HtmlValidator.normalize_geometry_number(value))
                end)

              _ ->
                false
            end
          end)

      _ ->
        false
    end
  end

  defp valid_clip_rectangle?(clip, rounded? \\ false) do
    case clip do
      nil ->
        true

      %{x: x, y: y, width: width, height: height} ->
        allowed =
          if rounded?,
            do: [
              :x,
              :y,
              :width,
              :height,
              :border_radius,
              :border_radii,
              :inner_clip,
              :path_commands,
              :css_source_path,
              :fill_rule
            ],
            else: [:x, :y, :width, :height]

        radius = Map.get(clip, :border_radius, 0.0)

        radii_valid? =
          valid_corner_radii?(Map.get(clip, :border_radii))

        NativeElixirPdfUtilities.Validators.CssClipValidator.validate_clip(clip) == :ok and
          radii_valid? and Enum.all?(Map.keys(clip), &(&1 in allowed)) and
          Enum.all?(
            [x, y, width, height, radius],
            &match?({:ok, _}, HtmlValidator.normalize_geometry_number(&1))
          ) and
          width >= 0 and height >= 0 and radius >= 0 and
          (rounded? or (width > 0 and height > 0)) and
          Enum.all?(
            [x + width, y + height],
            &match?({:ok, _}, HtmlValidator.normalize_geometry_number(&1))
          ) and
          case Map.fetch(clip, :inner_clip) do
            :error ->
              true

            {:ok, inner} ->
              is_map(inner) and not Map.has_key?(inner, :inner_clip) and
                valid_clip_rectangle?(inner, true)
          end

      _ ->
        false
    end
  end

  defp valid_prepared_box_clips?(box, page_height) do
    case box do
      %{type: :glyph_group, boxes: children} ->
        Enum.all?(children, &valid_prepared_box_clips?(&1, page_height))

      %{type: :drawing_group} ->
        true

      _ ->
        case Map.get(box, :clip) do
          nil ->
            true

          clip ->
            valid_clip_rectangle?(
              normalize_clip_rectangle(
                clip,
                page_height,
                Map.get(box, :snap_to_css_pixel_grid, false) and
                  (Map.has_key?(clip, :inner_clip) or Map.has_key?(clip, :border_radii))
              ),
              true
            )
        end
    end
  end

  # Validation above bounds the single optional inner clip. Normalize radii
  # centrally so every byte-writer path consumes the same prepared geometry.
  defp normalize_clip_rectangle(clip, page_height, snap?) do
    clip =
      if snap? do
        snapped =
          PageGeometry.snap_box_to_css_pixel_grid(
            Map.put(
              %{clip | y: page_height - clip.y - clip.height},
              :snap_to_css_pixel_grid,
              true
            )
          )

        %{
          clip
          | x: snapped.x,
            y: page_height - snapped.y - snapped.height,
            width: snapped.width,
            height: snapped.height
        }
      else
        clip
      end

    clip =
      if Map.has_key?(clip, :border_radius),
        do: Map.update!(clip, :border_radius, &min(&1, min(clip.width, clip.height) / 2)),
        else: clip

    clip =
      case Map.get(clip, :border_radii) do
        nil ->
          clip

        radii ->
          {blx, bly} = radii.bottom_left
          {brx, bry} = radii.bottom_right
          {tlx, tly} = radii.top_left
          {trx, try_} = radii.top_right

          factor =
            [
              {clip.width, blx + brx},
              {clip.width, tlx + trx},
              {clip.height, bly + tly},
              {clip.height, bry + try_}
            ]
            |> Enum.reduce(1.0, fn {extent, sum}, factor ->
              if sum > 0, do: min(factor, extent / sum), else: factor
            end)

          Map.put(
            clip,
            :border_radii,
            Map.new(radii, fn {corner, {rx, ry}} ->
              {corner, {rx * factor, ry * factor}}
            end)
          )
      end

    case Map.fetch(clip, :inner_clip) do
      {:ok, inner} ->
        Map.put(clip, :inner_clip, normalize_clip_rectangle(inner, page_height, snap?))

      :error ->
        clip
    end
  end

  @doc "Validates an optional canonical color shared by computed styles and PDF paint."
  @spec valid_optional_color?(term()) :: boolean()
  def valid_optional_color?(color) do
    case color do
      nil -> true
      color -> valid_color?(color)
    end
  end

  @doc false
  @spec valid_color?(term()) :: boolean()
  def valid_color?(color) do
    case color do
      {red, green, blue} ->
        valid_color_channel?(red) and valid_color_channel?(green) and valid_color_channel?(blue)

      {red, green, blue, alpha} ->
        valid_color_channel?(red) and valid_color_channel?(green) and valid_color_channel?(blue) and
          valid_color_channel?(alpha)

      _ ->
        false
    end
  end

  @compile {:inline, valid_color_channel?: 1}
  defp valid_color_channel?(channel) do
    is_number(channel) and channel >= 0 and channel <= 1
  end

  defp valid_border_widths?(border_widths) do
    case border_widths do
      nil ->
        true

      %{top: top, right: right, bottom: bottom, left: left} ->
        Enum.all?([top, right, bottom, left], &(is_number(&1) and &1 >= 0))

      _ ->
        false
    end
  end

  @doc "Validates canonical per-edge colors shared by computed root geometry and PDF paint."
  @spec valid_border_colors?(term()) :: boolean()
  def valid_border_colors?(border_colors) do
    case border_colors do
      nil ->
        true

      %{top: top, right: right, bottom: bottom, left: left} ->
        Enum.all?([top, right, bottom, left], &valid_optional_color?/1)

      _ ->
        false
    end
  end

  @doc "Validates canonical border styles shared by computed root geometry and PDF paint."
  @spec valid_border_styles?(term()) :: boolean()
  def valid_border_styles?(border_styles) do
    case border_styles do
      nil ->
        true

      %{top: top, right: right, bottom: bottom, left: left} ->
        Enum.all?([top, right, bottom, left], &(&1 in @border_styles))

      _ ->
        false
    end
  end

  defp valid_link_box?(box) do
    url = Map.get(box, :link_url)
    destination = Map.get(box, :link_destination)

    NativeElixirPdfUtilities.Validators.ClipGeometryValidator.valid_quad?(
      Map.get(box, :link_quad_points),
      box
    ) and
      valid_clip_rectangle?(Map.get(box, :link_rect)) and
      case {url, destination} do
        {nil, nil} ->
          true

        _ ->
          width = Map.get(box, :annotation_width, Map.get(box, :width))

          height =
            case box.type do
              :text -> Map.get(box, :line_height, box.font_size * 1.2)
              type when type in [:image, :link_region] -> box.height
            end

          is_number(width) and width > 0 and is_number(height) and height > 0 and
            (url == nil or (is_binary(url) and HtmlValidator.valid_link_url?(url)))
      end
  end

  defp valid_glyph_group?(text, children, depth) do
    HtmlValidator.check_render_resource(:max_depth, depth, :writer)
    HtmlValidator.check_render_resource(:max_entries, length(children), :writer)

    String.valid?(text, :fast_ascii) and
      Enum.all?(children, fn child ->
        case child do
          %{type: :glyph_group, actual_text: actual, boxes: nested}
          when is_binary(actual) and is_list(nested) ->
            valid_glyph_group?(actual, nested, depth + 1)

          %{type: :text} ->
            is_boolean(Map.get(child, :snap_to_css_pixel_grid, false)) and valid_box?(child)

          _ ->
            false
        end
      end)
  end

  defp valid_font_box?(box) do
    case Map.get(box, :font_face) do
      %{type: :embedded, id: id, cmap: cmap} when is_binary(id) and is_map(cmap) ->
        box.font == Font.pdf_name(box.font_face) and String.valid?(box.text, :fast_ascii) and
          case Map.fetch(box, :glyph_ids) do
            {:ok, glyphs} when is_list(glyphs) ->
              length(glyphs) == length(String.to_charlist(box.text)) and
                Enum.all?(glyphs, &(is_integer(&1) and &1 in 1..65_535)) and
                case Map.fetch(box, :glyph_advances) do
                  :error ->
                    true

                  {:ok, advances} when is_list(advances) ->
                    length(advances) == length(glyphs) and Enum.all?(advances, &bounded_number?/1) and
                      (box.font_size > 0 or Enum.all?(advances, &(&1 == 0)))

                  _ ->
                    false
                end

            :error ->
              not Map.has_key?(box, :glyph_advances) and
                Enum.all?(String.to_charlist(box.text), fn codepoint ->
                  glyph = Map.get(cmap, codepoint, 0)
                  # PDF CIDToGIDMap entries are fixed unsigned 16-bit glyph indexes.
                  ((is_integer(glyph) and glyph in 1..65_535) or
                     NativeElixirPdfUtilities.Validators.TextShapingValidator.ignorable?(
                       codepoint
                     )) and
                    codepoint <= 0x10FFFF and codepoint not in 0xD800..0xDFFF
                end)

            _ ->
              false
          end

      %{type: :built_in, pdf_name: pdf_name} when is_binary(pdf_name) ->
        not Map.has_key?(box, :glyph_ids) and not Map.has_key?(box, :glyph_advances) and
          box.font == pdf_name and pdf_name in @built_in_fonts and
          Font.covers_shaping_input?(box.font_face, box.text)

      nil ->
        not Map.has_key?(box, :glyph_ids) and not Map.has_key?(box, :glyph_advances) and
          box.font in @built_in_fonts and
          Font.covers_shaping_input?(
            %{type: :built_in, family: box.font, pdf_name: box.font},
            box.text
          )

      _ ->
        false
    end
  end

  defp validate_embedded_fonts(pages) do
    pages
    |> Enum.flat_map(& &1.boxes)
    |> Enum.reduce_while({:ok, %{}, %{}}, fn box, {:ok, faces, glyph_faces} ->
      case Map.get(box, :font_face) do
        %{type: :embedded, id: id} = face ->
          glyph_faces =
            if Map.has_key?(box, :glyph_ids),
              do: Map.put(glyph_faces, id, face),
              else: glyph_faces

          case Map.fetch(faces, id) do
            {:ok, ^face} ->
              {:cont, {:ok, faces, glyph_faces}}

            {:ok, previous} ->
              # Compare only serialized font facts when callers supply another
              # face map. Reused immutable faces avoid rebuilding this projection
              # for every glyph box, including list-box row appearances.
              if Map.take(previous, @writer_font_fields) == Map.take(face, @writer_font_fields) and
                   Map.get(previous, :kerning, %{}) == Map.get(face, :kerning, %{}) do
                {:cont, {:ok, Map.put(faces, id, face), glyph_faces}}
              else
                {:halt, {:error, "PDF writer font ID #{inspect(id)} has conflicting face data"}}
              end

            :error ->
              case FontValidator.validate_embedded_face(face) do
                :ok ->
                  case NativeElixirPdfUtilities.Validators.FontRenderingValidator.validate_paint(
                         face
                       ) do
                    :ok -> {:cont, {:ok, Map.put(faces, id, face), glyph_faces}}
                    error -> {:halt, error}
                  end

                :error ->
                  {:halt, {:error, "PDF writer requires valid embedded font data"}}

                {:error, {_reason, _diagnostic}} = error ->
                  {:halt, error}
              end
          end

        _ ->
          {:cont, {:ok, faces, glyph_faces}}
      end
    end)
    |> case do
      {:ok, faces, glyph_faces} ->
        {:ok, faces, glyph_faces}

      {:error, _message} = error ->
        error
    end
  end

  defp validate_glyph_faces(pages, faces) do
    if map_size(faces) == 0 do
      :ok
    else
      result =
        FontValidator.with_budget(fn ->
          Enum.reduce_while(faces, :ok, fn {id, face}, :ok ->
            boxes =
              for page <- pages,
                  box <- page.boxes,
                  box.type == :text,
                  Map.get(box, :font_face, %{})[:id] == id,
                  do: box

            glyph_count =
              Enum.reduce(boxes, 0, fn box, total ->
                total + length(Map.get(box, :glyph_ids, []))
              end)

            FontValidator.reserve(:max_work, glyph_count)

            case FontValidator.prepare_glyph_bounds(face) do
              {:ok, bounds} ->
                maximum_glyph = min(tuple_size(bounds), length(face.widths))

                valid =
                  Enum.all?(boxes, fn box ->
                    Enum.all?(Map.get(box, :glyph_ids, []), &(&1 < maximum_glyph))
                  end)

                if valid do
                  keys =
                    Enum.reduce(boxes, MapSet.new(), fn box, keys ->
                      {unicode, glyphs, literal?} =
                        case Map.fetch(box, :glyph_ids) do
                          {:ok, glyphs} ->
                            {String.to_charlist(box.text), glyphs, true}

                          :error ->
                            unicode =
                              box.text
                              |> Font.shape_ligatures(face, Map.get(box, :letter_spacing, 0))
                              |> String.to_charlist()

                            {unicode, Enum.map(unicode, &Map.fetch!(face.cmap, &1)), false}
                        end

                      Enum.reduce(Enum.zip(unicode, glyphs), keys, fn {unicode, glyph}, keys ->
                        key =
                          if unicode in 0xFB00..0xFB04,
                            do: {unicode, glyph, literal?},
                            else: {unicode, glyph}

                        MapSet.put(keys, key)
                      end)
                    end)

                  # PDF CIDs are fixed 16-bit format values, not a tunable resource limit.
                  if MapSet.size(keys) <= 65_535,
                    do: {:cont, :ok},
                    else:
                      {:halt, {:error, "PDF font glyph runs exceed the 65,535 CID format bound"}}
                else
                  {:halt,
                   {:error,
                    "PDF glyph IDs must exist in the selected font's outlines and width metrics"}}
                end

              {:error, {_reason, diagnostic}} ->
                {:halt, {:error, diagnostic.message}}
            end
          end)
        end)

      case result do
        {:error, {reason, diagnostic}} ->
          Diagnostics.error(diagnostic.stage, reason, diagnostic.message,
            operation: :write_pdf,
            module: __MODULE__,
            source: Map.get(diagnostic, :source)
          )

        result ->
          result
      end
    end
  end
end
