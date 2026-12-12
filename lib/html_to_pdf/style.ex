defmodule NativeElixirPdfUtilities.HtmlToPdf.Style do
  @moduledoc """
  Style computation for the native HTML-to-PDF renderer.

  This module applies defaults, inheritance, font resolution, and the CSS
  cascade for the supported text, generated-content, named-counter, selector,
  box, list, link, table, page-break, flexbox, grid, image, static form-control,
  and embedded-font styling subset. Syntax recovery can discard malformed
  declarations or selector rules. Supported declarations that reach value
  validation can still return a diagnostic.
  """

  alias NativeElixirPdfUtilities.HtmlToPdf.StyledText
  alias NativeElixirPdfUtilities.HtmlToPdf.TextTransform
  alias NativeElixirPdfUtilities.HtmlToPdf.CounterState
  alias NativeElixirPdfUtilities.HtmlToPdf.CssParser
  alias NativeElixirPdfUtilities.HtmlToPdf.AssetLoader
  alias NativeElixirPdfUtilities.HtmlToPdf.Font
  alias NativeElixirPdfUtilities.HtmlToPdf.PngDecoder
  alias NativeElixirPdfUtilities.HtmlToPdf.SvgRasterizer
  alias NativeElixirPdfUtilities.HtmlToPdf.ResourceContext
  alias NativeElixirPdfUtilities.Validators.EmbeddedViewportValidator
  alias NativeElixirPdfUtilities.HtmlToPdf.EmbeddedViewport
  alias NativeElixirPdfUtilities.Validators.ObjectValidator
  alias NativeElixirPdfUtilities.Validators.ResourceValidator
  alias NativeElixirPdfUtilities.HtmlToPdf.RenderCache
  alias NativeElixirPdfUtilities.Limits
  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.HtmlToPdf.CssColor
  alias NativeElixirPdfUtilities.Validators.CssColorProfileValidator
  alias NativeElixirPdfUtilities.Validators.CssLinkParameterValidator
  alias NativeElixirPdfUtilities.Validators.CssCascadeValidator
  alias NativeElixirPdfUtilities.Validators.CssSourceContextValidator
  alias NativeElixirPdfUtilities.Validators.CssValueValidator
  alias NativeElixirPdfUtilities.Validators.FormValidator
  alias NativeElixirPdfUtilities.Validators.FontValidator
  alias NativeElixirPdfUtilities.Validators.HtmlLinkValidator
  alias NativeElixirPdfUtilities.Validators.HtmlLineBreakValidator
  alias NativeElixirPdfUtilities.Validators.HtmlUrlValidator
  alias NativeElixirPdfUtilities.Validators.HtmlMetadataValidator
  alias NativeElixirPdfUtilities.Validators.HtmlTableValidator
  alias NativeElixirPdfUtilities.Validators.PrintMediaValidator
  alias NativeElixirPdfUtilities.Validators.HtmlCssSourceValidator
  alias NativeElixirPdfUtilities.Validators.HtmlValidator
  alias NativeElixirPdfUtilities.Validators.LanguageValidator
  alias NativeElixirPdfUtilities.Validators.SvgValidator
  alias NativeElixirPdfUtilities.Validators.SvgStyleValidator
  alias NativeElixirPdfUtilities.Validators.MathLayoutValidator
  alias NativeElixirPdfUtilities.Validators.MathTableValidator
  alias NativeElixirPdfUtilities.HtmlToPdf.MathLayout

  # Fixed print-theme compatibility entries, not configurable resource limits.
  @native_width_fallback_families [
    "American Typewriter",
    "Arial Hebrew",
    "Chalkboard",
    "Cochin",
    "Corsiva Hebrew",
    "Courier",
    "Euphemia UCAS",
    "Geneva",
    "Gill Sans",
    "Hei",
    "Helvetica",
    "Hoefler Text",
    "InaiMathi",
    "Kai",
    "Lucida Grande",
    "Marker Felt",
    "Monaco",
    "Mshtakan",
    "New Peninim MT",
    "Osaka",
    "Raanana",
    "STHeiti",
    "Symbol",
    "Times",
    "Apple Braille",
    "Apple LiGothic",
    "Apple LiSung",
    "Apple Symbols",
    "AppleGothic",
    "AppleMyungjo",
    "#GungSeo",
    "#HeadLineA",
    "#PCMyungjo",
    "#PilGi"
  ]

  @inherited_css_fields NativeElixirPdfUtilities.Validators.CssCascadeValidator.inherited_fields()
  @paint_inherited_fields Enum.filter(
                            @inherited_css_fields,
                            &(&1 in ~w(text_fill_color text_stroke_width text_stroke_color image_orientation image_resolution image_rendering color_scheme print_color_adjust forced_color_adjust)a)
                          )
  @inherited_css_fields @inherited_css_fields -- @paint_inherited_fields
  @medium_border_width 2.25
  # Fixed style values share literal edge maps across the styled document.
  @zero_edges CssValueValidator.edges(0.0)
  @none_edges CssValueValidator.edges(:none)
  @current_color_edges CssValueValidator.edges(:current_color)
  @black_edges CssValueValidator.edges({0, 0, 0})
  @medium_border_edges CssValueValidator.edges(@medium_border_width)
  @cell_padding_edges CssValueValidator.edges(0.75)
  @control_padding_edges CssValueValidator.edges(1.5)
  @rem_opaque_style_keys [
    :_css_attributes,
    :_font_registry,
    :_hyphenation_dictionaries,
    :font_face,
    :_root_font_face,
    :_inherited_font,
    :_position_viewport,
    :_property_registrations,
    :_font_definitions,
    :image,
    :svg_image,
    :_text_decorations,
    :embedded_document,
    :_frameset,
    :_frameset_parent,
    :_table_model,
    :_table_cell
  ]

  @type text_node :: %{type: :text, text: String.t(), style: map()}
  @type styled_element :: %{
          type: :element,
          tag: String.t(),
          style: map(),
          children: [text_node() | styled_element()]
        }
  # Styled surfaces retain source/link/canvas metadata and may have direct text
  # children, as in the validated source editor. Required rendering fields stay typed.
  @type styled_tree :: %{
          required(:type) => :document,
          required(:children) => [text_node() | styled_element()],
          optional(atom()) => term()
        }
  @type render_option :: NativeElixirPdfUtilities.HtmlToPdf.render_option()
  @type publishing_resource ::
          {ResourceContext.t(), String.t() | {:document_url, String.t() | nil} | nil}
  @type stylesheet_entry :: %{
          css: String.t(),
          source_kind: :configured | :embedded,
          base_url: String.t() | nil,
          trusted_local_resources: boolean()
        }

  @doc """
  Computes styles for a parsed HTML document tree.
  """
  @spec compute(term(), [render_option()]) :: {:ok, styled_tree()} | {:error, :invalid_document}
  def compute(dom, opts \\ []) do
    case compute_detailed(dom, opts) do
      {:ok, styled_tree} -> {:ok, styled_tree}
      {:error, {_reason, _detail}} -> {:error, :invalid_document}
    end
  end

  @doc """
  Computes styles and returns detailed CSS/document diagnostics when validation fails.

  Treat calculated lengths in the styled tree as opaque. They can carry the
  declaring element's font metrics until layout resolves a percentage against
  the containing block. To measure a prepared width, pass the element's style
  and the containing width in points to
  `NativeElixirPdfUtilities.HtmlToPdf.Layout.resolve_content_size/4`.

  Table styles preserve `:_table_model`, and cell styles preserve `:_table_cell`.
  Recoverable HTML table model errors remain in `:_table_model.errors`; success
  means renderable input, not that the source table has no conformance errors.
  Logical spans and associations are independent of visible CSS grid geometry.
  """
  @spec compute_detailed(term(), [render_option()]) ::
          {:ok, styled_tree()}
          | {:error, NativeElixirPdfUtilities.HtmlToPdf.detailed_error_reason()}
  def compute_detailed(dom, opts \\ []) do
    budget =
      case ResourceContext.current() do
        nil -> HtmlValidator.new_image_budget()
        context -> context.image_budget
      end

    compute_detailed(dom, opts, budget)
  end

  @doc false
  @spec compute_detailed(term(), [render_option()], HtmlValidator.image_budget()) ::
          {:ok, styled_tree()}
          | {:error, NativeElixirPdfUtilities.HtmlToPdf.detailed_error_reason()}
  def compute_detailed(dom, opts, image_budget) do
    compute_styles(dom, opts, image_budget, :caller)
  end

  @doc false
  @spec compute_child_detailed(
          term(),
          [render_option()],
          HtmlValidator.image_budget(),
          String.t() | nil
        ) ::
          {:ok, styled_tree()} | {:error, {atom(), map()}}
  def compute_child_detailed(dom, opts, image_budget, document_url) do
    with :ok <- ResourceValidator.validate_context(ResourceContext.current()) do
      compute_styles(dom, opts, image_budget, {:document_url, document_url})
    end
  end

  @doc false
  @spec compute_child_detailed(
          term(),
          [render_option()],
          HtmlValidator.image_budget(),
          String.t() | nil,
          {number(), number()}
        ) ::
          {:ok, styled_tree()} | {:error, {atom(), map()}}
  def compute_child_detailed(dom, opts, image_budget, document_url, viewport) do
    compute_child_detailed(dom, opts, image_budget, document_url, viewport, viewport)
  end

  @doc "Styles a child using separate client layout and media viewport dimensions in points."
  @spec compute_child_detailed(
          term(),
          [render_option()],
          HtmlValidator.image_budget(),
          String.t() | nil,
          term(),
          term(),
          term()
        ) :: {:ok, styled_tree()} | {:error, {atom(), map()}}
  @spec compute_child_detailed(
          term(),
          [render_option()],
          HtmlValidator.image_budget(),
          String.t() | nil,
          term(),
          term()
        ) ::
          {:ok, styled_tree()} | {:error, {atom(), map()}}
  def compute_child_detailed(
        dom,
        opts,
        image_budget,
        document_url,
        client,
        media,
        frame_margins \\ nil
      ) do
    with :ok <- ResourceValidator.validate_context(ResourceContext.current()),
         {:ok, client, media} <- EmbeddedViewportValidator.prepare_media_viewport(client, media),
         {:ok, frame_margins} <-
           EmbeddedViewportValidator.prepare_body_margins(frame_margins) do
      compute_styles(
        dom,
        opts,
        image_budget,
        {:document_viewport, document_url, client, media},
        :render,
        frame_margins
      )
    end
  end

  @doc false
  @spec prepare_svg_detailed(term(), [render_option()]) ::
          {:ok, map()} | {:error, {atom(), map()}}
  def prepare_svg_detailed(dom, opts \\ []) do
    budget =
      case ResourceContext.current() do
        nil -> HtmlValidator.new_image_budget()
        context -> context.image_budget
      end

    compute_styles(dom, opts, budget, :caller, :prepare_svg)
  end

  defp compute_styles(
         dom,
         opts,
         image_budget,
         document_url,
         mode \\ :render,
         frame_margins \\ nil
       ) do
    NativeElixirPdfUtilities.Validators.HtmlRecoveryValidator.with_render_options(opts, fn ->
      RenderCache.with_stylesheets(fn ->
        HtmlValidator.with_render_budget(fn ->
          FontValidator.with_budget(fn ->
            font_options = Font.normalize_options(opts)

            case HtmlValidator.prepare_style_input(dom, opts, font_options, mode) do
              {:ok, initial_controls?} ->
                {:ok, opts} = font_options

                opts =
                  if is_nil(frame_margins),
                    do: opts,
                    else: Keyword.put(opts, :__frame_body_margins__, frame_margins)

                %{type: :document} = dom

                url_context =
                  case document_url do
                    {:document_viewport, url, _viewport, _media} ->
                      HtmlUrlValidator.document_context_from_url(dom, url)

                    {:document_url, url} ->
                      HtmlUrlValidator.document_context_from_url(dom, url)

                    :caller ->
                      HtmlUrlValidator.document_context(dom, opts)
                  end

                with {:ok, url_context} <- url_context,
                     opts <- Keyword.put(opts, :__document_url_context__, url_context),
                     opts <-
                       (case document_url do
                          {:document_viewport, _url, {width, height}, _media} ->
                            Keyword.put(opts, :__client_css_viewport__, %{
                              width: width / 0.75,
                              height: height / 0.75
                            })

                          _ ->
                            opts
                        end),
                     {:ok, composition, children} <-
                       NativeElixirPdfUtilities.Validators.TemplateRendererContextValidator.prepare_composition(
                         dom,
                         initial_controls?
                       ),
                     {:ok, link_context} <-
                       HtmlLinkValidator.prepare_composition(
                         children,
                         url_context,
                         composition,
                         ResourceContext.current()
                       ),
                     {:ok, image_maps} <-
                       NativeElixirPdfUtilities.Validators.ImageMapValidator.prepare(
                         children,
                         link_context
                       ),
                     {:ok, media_context} <-
                       (case document_url do
                          {:document_viewport, _url, _viewport, media} ->
                            PrintMediaValidator.client_context(opts, media)

                          {:document_url, _url} ->
                            {:ok, :unpositioned}

                          :caller ->
                            PrintMediaValidator.renderer_context(opts)
                        end),
                     {:ok, entries} <-
                       stylesheet_entries(dom.children, opts, media_context, :prepare),
                     shadow_entries <-
                       composition.roots
                       |> Enum.sort_by(fn {_scope, root} -> root.order end)
                       |> Enum.flat_map(fn {scope, root} ->
                         root.children
                         |> HtmlMetadataValidator.selected_shadow_style_nodes(media_context)
                         |> Enum.map(fn style ->
                           %{
                             css: Enum.map_join(style.children, "", & &1.text),
                             css_origin: stylesheet_origin(style),
                             base_url: Keyword.get(opts, :base_url),
                             trusted_local_resources: false,
                             shadow_scope_id: scope,
                             shadow_parent_scope_id: root.host_tree_scope_id,
                             shadow_host_id: root.host_id,
                             shadow_depth: root.depth,
                             scope_owner_id: :maps.get(:parent_id, style, nil)
                           }
                         end)
                       end),
                     entries <- entries ++ shadow_entries,
                     {:ok, stylesheet_entries} <-
                       prepare_stylesheet_entries(entries, media_context),
                     {:ok, profiles} <- stylesheet_color_profiles(stylesheet_entries, opts),
                     {:ok, css_fonts} <- stylesheet_fonts(stylesheet_entries, opts),
                     {:ok, font_registry} <-
                       font_registry(
                         opts,
                         css_fonts,
                         Map.new(composition.roots, fn {scope, root} ->
                           {scope, root.host_tree_scope_id}
                         end)
                       ),
                     {:ok, font_families, font_face} <-
                       resolve_font(
                         Keyword.get(opts, :default_font, "DejaVu Sans"),
                         400,
                         :normal,
                         font_registry
                       ),
                     {:ok, rules} <- stylesheet_rules(stylesheet_entries),
                     {:ok, children} <-
                       NativeElixirPdfUtilities.Validators.HtmlTableValidator.prepare_document(
                         children
                       ) do
                  link_metadata =
                    if Enum.any?(link_context.links, fn {_href, destination} ->
                         match?({:target, _}, destination) or match?({:top, _}, destination)
                       end),
                       do: %{link_scope: {link_context.document_id, link_context.tree_scope_id}},
                       else: %{}

                  link_metadata =
                    if link_context.document_targets == [],
                      do: link_metadata,
                      else:
                        Map.put(
                          link_metadata,
                          :link_document_targets,
                          link_context.document_targets
                        )

                  style_opts =
                    opts
                    |> Keyword.put(:__image_budget__, image_budget)
                    |> Keyword.put(:__link_context__, link_context)

                  base_style = base_style(font_registry, font_families, font_face)

                  counter_styles =
                    Enum.reduce(stylesheet_entries, %{}, fn entry, acc ->
                      Map.merge(acc, Map.get(entry.prepared, :counter_styles, %{}))
                    end)

                  base_style =
                    if counter_styles == %{},
                      do: base_style,
                      else: Map.put(base_style, :_counter_styles, counter_styles)

                  {:ok, dictionaries} =
                    NativeElixirPdfUtilities.Validators.HyphenationValidator.prepare_dictionaries(
                      Keyword.get(opts, :hyphenation_dictionaries, %{})
                    )

                  base_style =
                    if dictionaries == %{},
                      do: base_style,
                      else: Map.put(base_style, :_hyphenation_dictionaries, dictionaries)

                  base_style =
                    if mode == :prepare_svg or svg_nodes?(children),
                      do:
                        Map.merge(
                          base_style,
                          SvgStyleValidator.defaults(%{})
                          |> Map.put(:_svg_prepare, true)
                          |> Map.put(:_svg_measurement_only, mode == :prepare_svg)
                        ),
                      else: base_style

                  compiled_rules =
                    compile_selector_rules(rules)
                    |> Map.put(
                      :font_definitions,
                      NativeElixirPdfUtilities.Validators.CssFontRuleValidator.combine(
                        stylesheet_entries
                      )
                    )
                    |> Map.put(
                      :registrations,
                      NativeElixirPdfUtilities.Validators.CssCascadeValidator.registrations(
                        stylesheet_entries
                      )
                    )

                  functions = CssCascadeValidator.function_definitions(stylesheet_entries)

                  compiled_rules =
                    if functions == %{},
                      do: compiled_rules,
                      else: Map.put(compiled_rules, :functions, functions)

                  position_tries =
                    Enum.reduce(stylesheet_entries, %{}, fn entry, acc ->
                      Map.merge(acc, get_in(entry.prepared, [:cascade, :position_tries]) || %{})
                    end)

                  compiled_rules =
                    if position_tries == %{},
                      do: compiled_rules,
                      else: Map.put(compiled_rules, :position_tries, position_tries)

                  declarative_document = make_ref()

                  css_scope_parents =
                    Map.new(composition.roots, fn {scope, root} ->
                      parent = root.host_tree_scope_id
                      {scope, if(is_map_key(composition.roots, parent), do: parent)}
                    end)

                  compute_styles = fn cache, query_scope, query_sizes ->
                    root_id =
                      case ResourceContext.current() do
                        nil -> cache
                        document -> document.tree_scope_id
                      end

                    RenderCache.fetch(cache, {:css_element_image_nodes, root_id}, fn ->
                      if map_size(composition.roots) == 0, do: children, else: []
                    end)

                    context = %{
                      rules: compiled_rules,
                      options: style_opts,
                      cache: cache,
                      root_selector_id: root_id,
                      root_children: children,
                      declarative_document: declarative_document,
                      css_scope_parents: css_scope_parents,
                      root_canvas_key: make_ref(),
                      image_maps: image_maps,
                      url_context: url_context,
                      initial_target: link_context.initial_target,
                      position_viewport: media_context
                    }

                    context =
                      if query_scope == nil,
                        do: context,
                        else:
                          Map.merge(context, %{query_scope: query_scope, query_sizes: query_sizes})

                    context =
                      if :maps.get(:positional_dependent, compiled_rules.selectors, false) or
                           map_size(composition.roots) > 0,
                         do:
                           NativeElixirPdfUtilities.HtmlToPdf.CssSelector.prepare_context(
                             context,
                             dom,
                             children,
                             composition
                           ),
                         else: context

                    style_opts = Keyword.put(style_opts, :__render_cache__, cache)

                    case fragment_root_style(children, base_style, context, style_opts) do
                      {:ok, root_style} ->
                        children = if root_style == nil, do: [], else: children
                        root_style = root_style || base_style

                        with {:ok, styled_children, _counters} <-
                               style_children(
                                 children,
                                 root_style,
                                 context,
                                 [],
                                 style_opts,
                                 CounterState.new(),
                                 CounterState.new()
                               ) do
                          root_canvas_style =
                            RenderCache.fetch(
                              cache,
                              {:root_canvas, context.root_canvas_key},
                              fn ->
                                nil
                              end
                            )

                          body_style =
                            Enum.find_value(styled_children, fn node ->
                              case node do
                                %{tag: "body", style: style} -> style
                                _ -> nil
                              end
                            end)

                          canvas =
                            HtmlValidator.prepare_document_canvas(root_canvas_style, body_style)

                          {:ok,
                           %{
                             type: :document,
                             children: styled_children,
                             _named_regions:
                               RenderCache.fetch(
                                 cache,
                                 {:named_regions, context.root_canvas_key},
                                 fn -> false end
                               ),
                             _line_grid_enabled:
                               RenderCache.fetch(
                                 cache,
                                 {:line_grid, context.root_canvas_key},
                                 fn -> false end
                               ),
                             publishing_base_style: root_style,
                             document_recto:
                               NativeElixirPdfUtilities.HtmlToPdf.PageGeometry.recto(
                                 body_style || root_canvas_style || root_style
                               ),
                             document_break_before:
                               Map.get(root_canvas_style || %{}, :break_before, :auto),
                             css_page_rules:
                               Enum.flat_map(stylesheet_entries, fn entry ->
                                 if Map.get(entry, :shadow_scope_id) != nil do
                                   []
                                 else
                                   rules = Map.get(entry.prepared, :page_rules, [])

                                   if rules == [] do
                                     []
                                   else
                                     base =
                                       cond do
                                         entry.trusted_local_resources ->
                                           entry.base_url

                                         url_context.authored_base? ->
                                           {:document_url, url_context.resolution_base}

                                         entry.base_url == nil or
                                             URI.parse(entry.base_url).scheme == nil ->
                                           entry.base_url

                                         true ->
                                           {:document_url, entry.base_url}
                                       end

                                     source = {ResourceContext.current(), base}
                                     Enum.map(rules, &Map.put(&1, :resource_context, source))
                                   end
                                 end
                               end),
                             document_canvas: canvas,
                             document_zoom: :maps.get(:zoom, root_canvas_style || %{}, 1.0),
                             document_root_query:
                               case root_canvas_style do
                                 %{_query_container: _} ->
                                   Map.take(root_canvas_style, [
                                     :_query_container,
                                     :contain,
                                     :contain_intrinsic_height,
                                     :container_type,
                                     :writing_mode
                                   ])

                                 _ ->
                                   nil
                               end,
                             document_root_sizing:
                               NativeElixirPdfUtilities.Validators.CssSizingValidator.prepare_root(
                                 root_canvas_style
                               )
                           }
                           |> then(fn styled ->
                             if profiles == %{},
                               do: styled,
                               else: Map.put(styled, :css_color_profiles, profiles)
                           end)
                           |> Map.merge(link_metadata)
                           |> Map.merge(
                             if MapSet.size(link_context.selected) == 0,
                               do: %{},
                               else: %{
                                 link_expected_targets:
                                   HtmlLinkValidator.required_targets(styled_children)
                               }
                           )}
                        end

                      {:error, reason} ->
                        {:error, reason}
                    end
                  end

                  scoped_compute = fn cache, query_scope, query_sizes ->
                    # Native temporal formats also depend on inherited language,
                    # even when the author stylesheet has no :lang selector.
                    LanguageValidator.with_composed_document(
                      dom,
                      composition.roots,
                      :maps.get(:clone_logical_nodes, composition, %{}),
                      cache,
                      fn ->
                        TextTransform.with_document(fn ->
                          CssColor.with_profiles(profiles, fn ->
                            compute_styles.(cache, query_scope, query_sizes)
                          end)
                        end)
                      end
                    )
                  end

                  result =
                    case {mode, document_url} do
                      {:render, url} when url == :caller or elem(url, 0) == :document_viewport ->
                        NativeElixirPdfUtilities.HtmlToPdf.ContainerQuery.settle(
                          fn scope, sizes ->
                            if map_size(sizes) == 0 and ResourceContext.current() != nil,
                              do: scoped_compute.(ResourceContext.current().scope, scope, sizes),
                              else: RenderCache.run(&scoped_compute.(&1, scope, sizes))
                          end,
                          fn tree -> measure_query_boxes(tree, opts, url) end
                        )

                      _ ->
                        case ResourceContext.current() do
                          nil -> RenderCache.run(&scoped_compute.(&1, nil, %{}))
                          context -> scoped_compute.(context.scope, nil, %{})
                        end
                    end

                  case result do
                    {:ok, styled_tree} ->
                      if mode == :prepare_svg,
                        do: {:ok, Map.put(styled_tree, :type, :svg_prepared_document)},
                        else:
                          NativeElixirPdfUtilities.Validators.CssEffectsValidator.resolve_references(
                            styled_tree
                          )

                    {:error, :invalid_document} ->
                      {:error, style_error_detail(dom, opts)}

                    {:error, {_reason, _diagnostic}} = error ->
                      error
                  end
                else
                  {:error, {:font_load_failed, sources}} ->
                    {:error, font_load_error(sources)}

                  {:error, {_reason, _diagnostic}} = error ->
                    error

                  {:error, :invalid_document} ->
                    {:error, style_error_detail(dom, opts)}
                end

              {:error, {_reason, _diagnostic}} = error ->
                error
            end
          end)
        end)
      end)
    end)
  end

  @doc """
  Visits original HTML declaration contexts without reading fonts, files or assets.

  This internal execution path shares normal DOM validation, defaults, inheritance,
  selectors and cascade ordering. The three-argument consumer receives the original
  node with added render metadata, a pseudo-element or nil, and a limited context.
  `:resolved` means declaration/context policy only, never a render-ready style.
  Detached template contents retain their unresolved authored scope. MathML
  contexts need selected MATH metrics and remain unresolved without font reads.

  `source_obligations.declaration_contexts` records each exact authored inline or
  rule declaration and the original node/pseudo contexts where its shared value
  validation completed. Declarations without such a context retain an explicit
  unresolved reason, including detached template and inactive stylesheet sources.
  Element-independent literal checks carry `:checked_without_element_context`
  with empty contexts and retain their authored source ownership.
  Unapplied stylesheet values carry `:checked_symbolically` with their exact
  source grammar and dependency types, empty element contexts and the actual
  original selection basis. They grant no measured geometry, selected font or
  resource permission. A matching rule awaiting real Math metrics stays pending.
  Checked contexts do not certify any future insertion.

  The result preserves source obligations for unmatched rules, inactive media,
  references and detached insertion contexts. Font selection, metrics, decorations
  and resource authorization/contents remain unchecked runtime obligations.
  Canonical inline and embedded CSS records bind verified original HTML tokens,
  including newline preprocessing and attribute references. Metadata-free trees
  retain local records with `provenance: :unbound`. Record owners carry unchanged
  logical identities, never resource permissions.

  CSS sources are strings, never filenames to load. No certificate, receipt,
  permission or parser mutation is produced. Keep the enclosing render budget and
  the same CSS budget across the original invocation.
  """
  @spec with_source_style_contexts(term(), term(), term(), term()) ::
          {:ok, map()} | {:error, {atom(), Diagnostics.diagnostic()}}
  @spec with_source_style_contexts(term(), term(), term(), term(), keyword()) ::
          {:ok, map()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def with_source_style_contexts(dom, sources, budget, consumer, opts \\ []) do
    NativeElixirPdfUtilities.Validators.HtmlRecoveryValidator.with_render_options(opts, fn ->
      HtmlValidator.with_render_budget(fn ->
        with {:ok, controls?} <-
               HtmlValidator.validate_source_style_input(dom, sources, budget, consumer, opts),
             children =
               if(controls?,
                 do:
                   NativeElixirPdfUtilities.Validators.HtmlFormValidator.prepare_initial_nodes(
                     dom.children
                   ),
                 else: HtmlValidator.assign_render_metadata(dom.children)
               ),
             {:ok, provenance} <- HtmlCssSourceValidator.prepare(%{dom | children: children}),
             entries = Enum.map(sources, &%{css: &1}),
             {:ok, media_context} <- PrintMediaValidator.renderer_context(opts),
             selected =
               children
               |> HtmlMetadataValidator.selected_document_style_nodes(media_context)
               |> MapSet.new(& &1._selector_id),
             embedded =
               Enum.map(provenance.embedded, fn entry ->
                 Map.put(
                   entry,
                   :applicable,
                   MapSet.member?(selected, :maps.get(:_selector_id, entry.node, nil))
                 )
               end),
             {:ok, prepared} <-
               prepare_stylesheet_entries(entries ++ embedded, media_context, true) do
          with {:ok, result, obligations} <-
                 CssSourceContextValidator.with_context_obligations(
                   prepared,
                   provenance,
                   fn context_entries, inline, observe, select ->
                     {:ok, rules} = stylesheet_rules(context_entries)

                     compiled =
                       compile_selector_rules(rules)
                       |> Map.put(
                         :font_definitions,
                         NativeElixirPdfUtilities.Validators.CssFontRuleValidator.combine(
                           context_entries
                         )
                       )
                       |> Map.put(
                         :registrations,
                         NativeElixirPdfUtilities.Validators.CssCascadeValidator.registrations(
                           context_entries
                         )
                       )

                     functions = CssCascadeValidator.function_definitions(context_entries)

                     compiled =
                       if functions == %{},
                         do: compiled,
                         else: Map.put(compiled, :functions, functions)

                     RenderCache.run(fn cache ->
                       context = %{
                         rules: compiled,
                         cache: cache,
                         root_selector_id: cache,
                         root_children: children,
                         position_viewport: media_context,
                         source_budget: budget,
                         source_selectors:
                           for(
                             {pseudo, index} <- compiled.selectors,
                             is_map(index) and map_size(index) > 0,
                             do: pseudo
                           ),
                         source_pseudos:
                           Enum.filter(
                             [
                               :before,
                               :after,
                               :first_letter,
                               :marker,
                               :footnote_call,
                               :footnote_marker
                             ],
                             &(map_size(Map.fetch!(compiled.selectors, &1)) > 0)
                           ),
                         inline_records: inline,
                         source_context_observer: observe,
                         source_selection_observer: select
                       }

                       traverse = fn ->
                         source_selection_children(children, context, [])

                         with {:ok, inherited} <-
                                fragment_root_style(
                                  children,
                                  source_base_style(children),
                                  context,
                                  opts
                                ),
                              :ok <-
                                source_context_children(
                                  children,
                                  inherited,
                                  context,
                                  [],
                                  consumer
                                ) do
                           {:ok,
                            %{
                              source_provenance: provenance,
                              font_source_entries: context_entries,
                              source_obligations: %{
                                stylesheets: Enum.map(entries ++ embedded, & &1.css),
                                inline: provenance.records,
                                unmatched_rules: :unresolved,
                                inactive_media: :unresolved,
                                resource_references: :unresolved,
                                template_insertion_contexts: :unresolved,
                                math_font_contexts: :unresolved,
                                authored:
                                  Enum.map(
                                    prepared,
                                    &Map.take(
                                      &1.prepared,
                                      [
                                        :authored_rules,
                                        :authored_fonts,
                                        :authored_pages,
                                        :authored_media,
                                        :media_provider,
                                        :media_policy,
                                        :stylesheet_applicable
                                      ]
                                    )
                                  )
                              },
                              runtime_obligations: [
                                :font_selection,
                                :font_metrics,
                                :text_decorations,
                                :resources
                              ]
                            }}
                         end
                       end

                       LanguageValidator.with_document(children, cache, traverse)
                     end)
                   end,
                   budget
                 ) do
            {:ok, put_in(result.source_obligations[:declaration_contexts], obligations)}
          end
        end
      end)
    end)
  end

  defp base_style(registry, families, face) do
    %{
      _custom_properties: %{},
      _font_registry: registry,
      _root_font_size: 12.0,
      _root_font_face: face,
      _root_line_height: 14.4,
      color: {0, 0, 0},
      font_face: face,
      font_families: families,
      font_family: if(is_nil(face), do: nil, else: face.family),
      font_size: 12.0,
      font_style: :normal,
      font_weight: 400,
      font_width: 100,
      font_oblique: nil,
      letter_spacing: 0.0,
      line_height: 14.4,
      line_height_normal: true,
      text_align: :left,
      _text_align_initial: true,
      caption_side: :top,
      text_transform: :none,
      quotes: :auto,
      white_space: :normal
    }
    |> Map.merge(NativeElixirPdfUtilities.Validators.CssWhiteSpaceValidator.defaults())
    |> Map.merge(NativeElixirPdfUtilities.Validators.CssTextSpacingValidator.defaults())
    |> Map.merge(NativeElixirPdfUtilities.Validators.CssWritingModeValidator.defaults())
    |> Map.merge(NativeElixirPdfUtilities.Validators.CssInitialLetterValidator.defaults())
    |> Map.put(:dominant_baseline, :auto)
    |> Map.merge(NativeElixirPdfUtilities.Validators.CssTextDecorationValidator.defaults())
    |> Map.merge(NativeElixirPdfUtilities.Validators.CssTextShadowValidator.defaults())
    |> Map.merge(NativeElixirPdfUtilities.Validators.CssTextEmphasisValidator.defaults())
    |> Map.merge(NativeElixirPdfUtilities.Validators.RubyValidator.defaults())
  end

  defp source_base_style(children) do
    style = base_style(nil, [], nil)

    if svg_nodes?(children),
      do: Map.merge(style, SvgStyleValidator.defaults(%{}) |> Map.put(:_svg_prepare, true)),
      else: style
  end

  # Record actual selector applicability before declaration execution. In
  # particular, a matching Math rule is still applied even while its selected
  # metrics are pending. Detached fragment contents use their own later scope.
  defp source_selection_children(children, context, ancestors) do
    Enum.each(children, fn node ->
      if node.type == :element do
        Enum.each(context.source_selectors, fn pseudo ->
          Enum.each(matching_declarations(context, node, ancestors, pseudo), fn matched ->
            record = Map.get(matched, :source_record, matched)
            :ok = context.source_selection_observer.(record, node, pseudo)
          end)
        end)

        source_selection_children(source_children(node), context, [node | ancestors])
      end
    end)
  end

  # Source policy walks authored children even when painting selects a subset.
  # Detached template contents have no final insertion context to execute here.
  defp source_context_children(children, inherited, rules, ancestors, consumer) do
    # Detached template source enters this phase after the ordinary document
    # table preparation. Reuse canonical span/model preparation for that source.
    with {:ok, children} <- HtmlTableValidator.prepare_document(children) do
      Enum.reduce_while(children, :ok, fn node, :ok ->
        HtmlValidator.reserve_render_resource(:max_work, 1, :html)

        result =
          case node do
            %{type: :element, namespace: :mathml} ->
              unresolved_source_context(node, consumer, :math_font_context)

            %{type: :element} ->
              with {:ok, style} <- element_style(node, inherited, rules, ancestors, []),
                   style <-
                     NativeElixirPdfUtilities.Validators.HtmlFormValidator.prepare_initial_control_box(
                       node,
                       style
                     ),
                   :ok <-
                     HtmlValidator.consume_source_style_context(consumer, node, nil, %{
                       status: :resolved,
                       style: style
                     }),
                   :ok <- source_pseudo_contexts(node, style, rules, ancestors, consumer),
                   :ok <-
                     source_context_children(
                       source_children(node),
                       style,
                       rules,
                       [node | ancestors],
                       consumer
                     ) do
                case :maps.get(:content, node, nil) do
                  %{type: :document_fragment} = fragment ->
                    unresolved_source_context(fragment, consumer, :template_insertion_context)

                  _ ->
                    :ok
                end
              end

            _ ->
              :ok
          end

        case result do
          :ok -> {:cont, :ok}
          error -> {:halt, error}
        end
      end)
    end
  end

  defp source_children(node) do
    if node.tag == "details" and :maps.get(:namespace, node, :html) == :html do
      HtmlValidator.source_disclosure_children(node)
    else
      node.children
    end
  end

  defp source_pseudo_contexts(node, style, rules, ancestors, consumer) do
    Enum.reduce_while(
      rules.source_pseudos,
      :ok,
      fn pseudo, :ok ->
        declarations = matching_declarations(rules, node, ancestors, pseudo)

        result =
          case declarations do
            [] ->
              :ok

            _ ->
              with {:ok, context} <-
                     apply_author_styles(
                       text_style(style) |> Map.put(:display, :inline),
                       node,
                       ancestors,
                       rules,
                       pseudo,
                       declarations
                     ),
                   do:
                     HtmlValidator.consume_source_style_context(consumer, node, pseudo, %{
                       status: :resolved,
                       style: context
                     })
          end

        case result do
          :ok -> {:cont, :ok}
          error -> {:halt, error}
        end
      end
    )
  end

  defp unresolved_source_context(node, consumer, reason) do
    HtmlValidator.reserve_render_resource(:max_work, 1, :html)

    with :ok <-
           HtmlValidator.consume_source_style_context(consumer, node, nil, %{
             status: :unresolved,
             reason: reason
           }),
         :ok <-
           Enum.reduce_while(:maps.get(:children, node, []), :ok, fn child, :ok ->
             case unresolved_source_context(child, consumer, reason) do
               :ok -> {:cont, :ok}
               error -> {:halt, error}
             end
           end) do
      case :maps.get(:content, node, nil) do
        %{type: :document_fragment} = fragment ->
          unresolved_source_context(fragment, consumer, :template_insertion_context)

        _ ->
          :ok
      end
    end
  end

  @doc false
  @spec load_stylesheets(term(), [render_option()]) ::
          {:ok, [stylesheet_entry()]}
          | {:error, :invalid_document | :invalid_stylesheet_options | {atom(), map()}}
  def load_stylesheets(dom, opts) do
    HtmlValidator.with_render_budget(fn -> document_stylesheets(dom, opts, :load) end)
  end

  defp document_stylesheets(dom, opts, mode) do
    NativeElixirPdfUtilities.Validators.HtmlRecoveryValidator.with_render_options(opts, fn ->
      font_options = Font.normalize_options(opts)

      case HtmlValidator.validate_style_input(dom, opts, font_options) do
        :ok ->
          {:ok, opts} = font_options
          children = dom.children

          with {:ok, media_context} <-
                 PrintMediaValidator.renderer_context(opts),
               do: stylesheet_entries(children, opts, media_context, mode)

        {:error, {:invalid_options, _diagnostic}} ->
          {:error, :invalid_stylesheet_options}

        {:error, {_reason, _diagnostic}} = error ->
          error
      end
    end)
  end

  @doc false
  @spec prepare_stylesheets(term(), [render_option()]) ::
          {:ok, [map()]} | {:error, atom() | {atom(), map()}}
  def prepare_stylesheets(dom, opts) do
    HtmlValidator.with_render_budget(fn ->
      with {:ok, entries} <- document_stylesheets(dom, opts, :prepare),
           {:ok, media_context} <- PrintMediaValidator.renderer_context(opts),
           do: prepare_stylesheet_entries(entries, media_context)
    end)
  end

  defp prepare_stylesheet_entries(entries, media_context, source? \\ false) do
    document_id =
      case ResourceContext.current() do
        nil -> nil
        context -> context.document_id
      end

    RenderCache.fetch_stylesheet(
      {:entries, source?, document_id, entries, media_context, Limits.effective()},
      fn ->
        Enum.reduce_while(entries, {:ok, []}, fn entry, {:ok, prepared_entries} ->
          prepared =
            case entry do
              %{prepared: parsed} ->
                {:ok, parsed}

              _ when source? ->
                CssParser.prepare_source_stylesheet(
                  entry.css,
                  :maps.get(:descriptor, entry, nil),
                  media_context
                )

              _ ->
                CssParser.prepare_stylesheet(entry.css, media_context)
            end

          with {:ok, prepared} <- prepared,
               prepared =
                 if(source?,
                   do:
                     if(:maps.get(:applicable, entry, true),
                       do: Map.put(prepared, :stylesheet_applicable, true),
                       else:
                         Map.merge(prepared, %{
                           stylesheet_applicable: false,
                           rules: [],
                           font_faces: [],
                           page_options: []
                         })
                     ),
                   else: prepared
                 ),
               {:ok, prepared} <-
                 if(source?,
                   do: {:ok, prepared},
                   else:
                     NativeElixirPdfUtilities.Validators.TemplateRendererContextValidator.bind_stylesheet(
                       entry,
                       prepared,
                       media_context
                     )
                 ) do
            {:cont, {:ok, [Map.put(entry, :prepared, prepared) | prepared_entries]}}
          else
            {:error, _} = error -> {:halt, error}
          end
        end)
        |> case do
          {:ok, entries} -> {:ok, Enum.reverse(entries)}
          {:error, _} = error -> error
        end
      end
    )
  end

  defp measure_query_boxes(tree, opts, document_url) do
    with {:ok, tree} <-
           NativeElixirPdfUtilities.HtmlToPdf.FontFallback.resolve(
             tree,
             Keyword.get(opts, :unsupported_glyphs, :replace)
           ) do
      case document_url do
        {:document_viewport, _url, {width, height}, _media} ->
          NativeElixirPdfUtilities.HtmlToPdf.Layout.layout_viewport(tree, width, height)

        :caller ->
          NativeElixirPdfUtilities.HtmlToPdf.Layout.layout(
            Map.put(tree, :_css_pixel_viewport, true),
            opts
          )
      end
    end
  end

  defp style_children(
         children,
         inherited_style,
         rules,
         ancestors,
         opts,
         parent_counters,
         latest_counters
       ) do
    result =
      Enum.reduce_while(
        children,
        {:ok, [], nil, latest_counters},
        fn child, {:ok, acc, previous_sibling_counters, latest_counters} ->
          counters =
            CounterState.inherit(parent_counters, previous_sibling_counters, latest_counters)

          case style_node(
                 child,
                 inherited_style,
                 rules,
                 ancestors,
                 opts,
                 counters,
                 parent_counters
               ) do
            {:ok, styled_children, nil, latest_counters} ->
              {:cont,
               {:ok, Enum.reverse(styled_children, acc), previous_sibling_counters,
                latest_counters}}

            {:ok, styled_children, element_counters, latest_counters} ->
              {:cont,
               {:ok, Enum.reverse(styled_children, acc), element_counters, latest_counters}}

            {:error, reason} ->
              {:halt, {:error, reason}}
          end
        end
      )

    case result do
      {:ok, styled_children, _previous_sibling_counters, latest_counters} ->
        {:ok, Enum.reverse(styled_children), latest_counters}

      {:error, reason} ->
        {:error, reason}
    end
  end

  defp svg_nodes?(nodes) do
    Enum.any?(nodes, fn node ->
      case node do
        %{type: :element, namespace: :svg} -> true
        %{type: :element, children: children} -> svg_nodes?(children)
        _ -> false
      end
    end)
  end

  # Keep the authored or cloned identity on the box-owning styled node. Pseudo
  # nodes remain generated nodes and never impersonate an authored element.
  defp style_node(node, inherited_style, rules, ancestors, opts, counters_before, parent_counters) do
    case style_prepared_node(
           node,
           inherited_style,
           rules,
           ancestors,
           opts,
           counters_before,
           parent_counters
         ) do
      {:ok, rendered, sibling_counters, counters} ->
        rendered =
          NativeElixirPdfUtilities.Validators.TemplateRendererContextValidator.prepare_source_completion_paint(
            node,
            rendered
          )

        rendered =
          Enum.map(rendered, fn styled ->
            styled = Map.update!(styled, :style, &HtmlValidator.list_paint_style/1)

            styled =
              case styled.style do
                %{display: :list_item} = style when not is_map_key(style, :_list_marker) ->
                  %{
                    styled
                    | style:
                        generated_marker_style(node, style, rules, ancestors, counters_before)
                  }

                _ ->
                  styled
              end

            styled =
              if Map.get(styled.style, :publishing_float) == :footnote do
                Enum.reduce([:footnote_call, :footnote_marker], styled, fn pseudo, styled ->
                  pseudo_style =
                    generated_value(
                      generated_content_style(node, pseudo, styled.style, rules, ancestors)
                    )

                  if pseudo_style == nil,
                    do: styled,
                    else: Map.update!(styled, :style, &Map.put(&1, pseudo, pseudo_style))
                end)
              else
                styled
              end

            styled =
              if is_list(Map.get(styled.style, :content)) and
                   not String.starts_with?(styled.tag, "::") do
                # Reuse the same content owner for replacement and pseudo content.
                replacements =
                  generated_value(
                    generated_content_node(
                      node,
                      :replacement,
                      styled.style,
                      Map.put(rules, :replacement_style, styled.style),
                      ancestors,
                      sibling_counters || CounterState.new()
                    )
                  )

                %{styled | children: Enum.flat_map(replacements, & &1.children)}
              else
                styled
              end

            styled =
              case styled do
                %{style: %{display: :list_item, _display_outer: outer} = style}
                when outer in [:inline, :run_in] ->
                  if Map.get(style, :_flow_root, false) and
                       Map.get(style, :list_style_position, :outside) == :outside do
                    # An atomic inline list item's outside marker hangs beyond its
                    # own principal box and does not increase the inline advance.
                    item_style =
                      anonymous_box_style(style, :list_item)
                      |> Map.merge(
                        Map.take(style, [
                          :_list_marker,
                          :_marker_content,
                          :list_marker_type,
                          :list_style_image
                        ])
                      )

                    body = %{
                      type: :element,
                      tag: "span",
                      style: item_style,
                      children: styled.children
                    }

                    %{styled | style: Map.put(style, :display, :inline_block), children: [body]}
                  else
                    {markers, gap} =
                      NativeElixirPdfUtilities.HtmlToPdf.ListMarker.nodes(
                        style,
                        text_style(style),
                        :disc,
                        1
                      )

                    display =
                      if Map.get(style, :_flow_root, false), do: :inline_block, else: :inline

                    %{
                      styled
                      | style: Map.put(style, :display, display),
                        children: markers ++ gap ++ styled.children
                    }
                  end

                _ ->
                  styled
              end

            if :maps.get(:type, node, nil) == :element and
                 :maps.get(:tag, styled, nil) == :maps.get(:tag, node, nil),
               do:
                 Map.merge(
                   :maps.with(
                     [
                       :attributes,
                       :namespace,
                       :attribute_namespaces,
                       :attribute_order,
                       :node_id,
                       :_selector_id,
                       :document_id,
                       :tree_scope_id,
                       :parent_id,
                       :composed_parent_id,
                       :source,
                       :list_whitespace_before,
                       :cloned_from_node_id,
                       :_html_translate,
                       :_html_inert,
                       :_html_editable
                     ],
                     node
                   ),
                   styled
                 ),
               else: styled
          end)

        rendered =
          case node do
            %{_initial_label_control: target} when is_reference(target) ->
              if Keyword.get(opts, :tagged, false) do
                NativeElixirPdfUtilities.HtmlToPdf.SemanticStructure.bind_label(
                  rendered,
                  target,
                  Map.get(node, :_logical_label_order, node._document_order)
                )
              else
                rendered
              end

            _ ->
              rendered
          end

        # A display:contents element and the html root can disappear from the
        # styled tree. Keep accessibility exclusion on their rendered children.
        rendered =
          case node do
            %{attributes: %{"aria-hidden" => hidden}} when is_binary(hidden) ->
              if String.downcase(hidden, :ascii) == "true",
                do: Enum.map(rendered, &Map.put(&1, :_pdf_aria_hidden, true)),
                else: rendered

            _ ->
              rendered
          end

        rendered =
          if sibling_counters != nil and sibling_counters.values != %{} and
               (Map.has_key?(:maps.get(:attributes, node, %{}), "id") or
                  Enum.any?(
                    rendered,
                    &(Map.has_key?(&1.style, :string_set) or Map.has_key?(&1.style, :running_name) or
                        Map.get(&1.style, :publishing_float) == :footnote)
                  )),
             do: Enum.map(rendered, &Map.put(&1, :publishing_counters, sibling_counters)),
             else: rendered

        {:ok, rendered, sibling_counters, counters}

      error ->
        error
    end
  end

  defp style_prepared_node(
         node,
         inherited_style,
         rules,
         ancestors,
         opts,
         counters,
         parent_counters
       ) do
    case node do
      %{type: :processing_instruction} ->
        {:ok, [], nil, counters}

      %{type: :element, namespace: :svg} ->
        svg_ancestors =
          for ancestor <- ancestors,
              :maps.get(:namespace, ancestor, nil) == :svg,
              do: ancestor.tag

        applicable? =
          NativeElixirPdfUtilities.Validators.SvgForeignObjectValidator.layout_applicable?(
            node,
            svg_ancestors
          )

        with {:ok, style} <- element_style(node, inherited_style, rules, ancestors, opts),
             {:ok, children, counters} <-
               style_children(
                 if(applicable?, do: node.children, else: []),
                 text_style(style),
                 rules,
                 [node | ancestors],
                 opts,
                 counters,
                 parent_counters
               ) do
          prepared =
            Map.merge(node, %{
              style: style,
              children: if(applicable?, do: children, else: node.children)
            })

          outer? = not Enum.any?(ancestors, &(Map.get(&1, :namespace) == :svg))

          if outer? and not :maps.get(:_svg_measurement_only, style, false) do
            with {:ok, scene} <-
                   NativeElixirPdfUtilities.HtmlToPdf.SvgScene.prepare(
                     prepared,
                     Keyword.fetch!(opts, :__image_budget__),
                     opts
                   ) do
              style =
                style |> CssValueValidator.ensure_box_style() |> resolve_current_color_values()

              style =
                Map.put(
                  style,
                  :display,
                  if(style.display == :inline, do: :inline_block, else: style.display)
                )

              style = Map.put(style, :svg_scene, scene)
              {:ok, [Map.merge(prepared, %{style: style, children: []})], nil, counters}
            end
          else
            {:ok, [prepared], nil, counters}
          end
        end

      %{type: :text, text: text} when is_binary(text) ->
        owner = List.first(ancestors)
        style = reuse_inherited_text_style(inherited_style, rules)
        {:ok, [transform_text_node(node, text, style, owner, ancestors)], nil, counters}

      %{type: :element, tag: tag, attributes: attributes, children: children}
      when is_binary(tag) and is_map(attributes) and is_list(children) ->
        case tag do
          tag when tag in ["base", "style", "meta"] ->
            {:ok, [], counters, counters}

          "noframes" ->
            with {:ok, style} <- element_style(node, inherited_style, rules, ancestors, opts),
                 :ok <-
                   NativeElixirPdfUtilities.Validators.FramesetValidator.validate_fallback_style(
                     style
                   ),
                 do: {:ok, [], counters, counters}

          "frameset" ->
            with {:ok, style} <- element_style(node, inherited_style, rules, ancestors, opts),
                 {:ok, style} <-
                   NativeElixirPdfUtilities.Validators.FramesetValidator.prepare_initial_style(
                     style
                   ) do
              with :ok <-
                     NativeElixirPdfUtilities.Validators.FramesetValidator.validate_style(style),
                   {:ok, plan} <-
                     NativeElixirPdfUtilities.Validators.FramesetValidator.prepare(
                       attributes,
                       :maps.get(:_frameset_parent, inherited_style, nil),
                       style
                     ),
                   style <- Map.put(style, :_frameset, plan),
                   {:ok, children, sibling_counters} <-
                     style_children(
                       children,
                       text_style(style),
                       rules,
                       [node | ancestors],
                       opts,
                       counters,
                       counters
                     ),
                   {:ok, plan} <-
                     NativeElixirPdfUtilities.Validators.FramesetValidator.prepare_children(
                       plan,
                       children
                     ) do
                {:ok,
                 [
                   %{
                     type: :element,
                     tag: tag,
                     style: Map.put(style, :_frameset, plan),
                     children: children
                   }
                 ], sibling_counters, sibling_counters}
              end
            end

          tag when tag in ["html", "body"] ->
            with {:ok, element_style} <-
                   element_style(node, inherited_style, rules, ancestors, opts) do
              children =
                if :maps.get(:_html_content_skipped, element_style, false), do: [], else: children

              case :maps.get(:display, element_style, nil) do
                :none ->
                  {:ok, [], counters, counters}

                _ ->
                  if tag == "html" and ancestors == [] do
                    RenderCache.fetch(rules.cache, {:root_canvas, rules.root_canvas_key}, fn ->
                      element_style
                    end)
                  end

                  element_counters =
                    CounterState.apply(
                      element_style,
                      counters,
                      parent_counters,
                      node._selector_id
                    )

                  element_style =
                    prepare_element_marker(
                      node,
                      element_style,
                      rules,
                      ancestors,
                      element_counters
                    )

                  with {:ok, before, before_counters} <-
                         generated_content_node(
                           node,
                           :before,
                           element_style,
                           rules,
                           ancestors,
                           element_counters
                         ),
                       {:ok, styled_children, counters} <-
                         style_children(
                           children,
                           text_style(element_style),
                           rules,
                           [node | ancestors],
                           opts,
                           before_counters,
                           before_counters
                         ),
                       {:ok, after_content, counters} <-
                         generated_content_node(
                           node,
                           :after,
                           element_style,
                           rules,
                           ancestors,
                           counters
                         ) do
                    sibling_counters =
                      CounterState.include_created(
                        before_counters,
                        counters,
                        {node._selector_id, :after}
                      )

                    rendered_children = before ++ styled_children ++ after_content

                    rendered =
                      case tag do
                        "body" ->
                          [
                            Map.merge(
                              if(:maps.get(:_svg_prepare, element_style, false),
                                do: node,
                                else: %{}
                              ),
                              %{
                                type: :element,
                                tag: tag,
                                style: element_style,
                                children: rendered_children
                              }
                            )
                          ]

                        _ ->
                          Enum.map(rendered_children, fn child ->
                            case child do
                              %{tag: "body", style: style} ->
                                %{
                                  child
                                  | style:
                                      style
                                      |> Map.put(
                                        :document_overflow,
                                        :maps.get(:overflow, element_style, :visible)
                                      )
                                      |> then(fn style ->
                                        case Map.take(element_style, [
                                               :scrollbar_width,
                                               :scrollbar_color,
                                               :scrollbar_gutter
                                             ]) do
                                          settings when map_size(settings) == 0 ->
                                            style

                                          settings ->
                                            Map.put(style, :document_scrollbar, settings)
                                        end
                                      end)
                                }

                              _ ->
                                child
                            end
                          end)
                      end

                    {:ok, rendered, sibling_counters, counters}
                  end
              end
            end

          tag when tag in ["iframe", "frame"] ->
            with {:ok, style} <- element_style(node, inherited_style, rules, ancestors, opts),
                 {:ok, style} <-
                   if(tag == "frame",
                     do:
                       NativeElixirPdfUtilities.Validators.FramesetValidator.prepare_initial_style(
                         style
                       ),
                     else: {:ok, style}
                   ) do
              if style.display == :none do
                {:ok, [%{type: :element, tag: tag, style: style, children: []}], counters,
                 counters}
              else
                with :ok <-
                       if(tag == "frame",
                         do:
                           NativeElixirPdfUtilities.Validators.FramesetValidator.validate_style(
                             style
                           ),
                         else: :ok
                       ),
                     {:ok, frame_request} <-
                       if(tag == "frame",
                         do:
                           NativeElixirPdfUtilities.Validators.FramesetValidator.prepare_frame(
                             attributes,
                             :maps.get(:_frameset_parent, inherited_style, nil)
                           ),
                         else:
                           with {:ok, initial} <-
                                  EmbeddedViewportValidator.prepare_initialization(
                                    attributes,
                                    :iframe
                                  ) do
                             {:ok,
                              Map.put(
                                initial,
                                :source,
                                ResourceValidator.iframe_source(attributes)
                              )}
                           end
                       ),
                     {:ok, child_parent} <-
                       ResourceContext.rebase(
                         ResourceContext.current(),
                         {:document_url,
                          Keyword.fetch!(opts, :__document_url_context__).resolution_base}
                       ),
                     source <- frame_request.source,
                     child_opts <-
                       Keyword.drop(opts, [
                         :__image_budget__,
                         :__template_source_owner__,
                         :__link_context__,
                         :__render_cache__,
                         :__document_url_context__,
                         :__client_css_viewport__,
                         :__frame_body_margins__
                       ]),
                     {:ok, viewport} <-
                       RenderCache.fetch(
                         child_parent.scope,
                         {:iframe_document, tag, child_parent.document_id,
                          child_parent.tree_scope_id, node._document_order, source,
                          frame_request.margins, child_opts},
                         fn ->
                           EmbeddedViewport.prepare_iframe_document(
                             source,
                             child_parent,
                             child_opts
                           )
                         end
                       ),
                     :ok <-
                       if(tag == "frame",
                         do:
                           NativeElixirPdfUtilities.Validators.FramesetValidator.validate_document_navigation(
                             viewport.prepared_dom
                           ),
                         else: :ok
                       ) do
                  style =
                    if tag == "frame" do
                      Map.put(
                        style,
                        :embedded_document,
                        Map.merge(viewport, %{
                          host: :frame,
                          frame_border: frame_request.border_enabled,
                          frame_scrollbars: frame_request.scrollbars,
                          frame_margins: frame_request.margins,
                          frame_name: frame_request.name
                        })
                      )
                    else
                      style
                      |> EmbeddedViewportValidator.prepare_iframe_style()
                      |> Map.put(
                        :embedded_document,
                        Map.merge(viewport, %{
                          frame_scrollbars: frame_request.scrollbars,
                          frame_margins: frame_request.margins
                        })
                      )
                    end

                  {:ok,
                   [
                     %{
                       type: :element,
                       tag: tag,
                       attributes: attributes,
                       style: style,
                       children: []
                     }
                   ], counters, counters}
                end
              end
            end

          _ ->
            with {:ok, element_style} <-
                   element_style(node, inherited_style, rules, ancestors, opts),
                 {:ok, element_style} <-
                   prepare_control_parts(node, element_style, rules, ancestors),
                 element_style <-
                   NativeElixirPdfUtilities.Validators.HtmlFormValidator.prepare_initial_control_box(
                     node,
                     element_style
                   ),
                 {:ok, element_style} <-
                   NativeElixirPdfUtilities.Validators.HtmlFormValidator.prepare_initial_auxiliary_style(
                     node,
                     element_style
                   ),
                 {:ok, element_style} <-
                   NativeElixirPdfUtilities.Validators.HtmlFormValidator.prepare_special_input_style(
                     node,
                     element_style,
                     opts
                   ),
                 {:ok, element_style} <-
                   NativeElixirPdfUtilities.Validators.HtmlFormValidator.prepare_initial_toggle_style(
                     node,
                     element_style
                   ),
                 {:ok, element_style} <-
                   NativeElixirPdfUtilities.Validators.HtmlFileValidator.prepare_render_style(
                     node,
                     element_style,
                     ancestors,
                     opts
                   ),
                 {:ok, element_style} <-
                   NativeElixirPdfUtilities.Validators.HtmlTemporalValidator.prepare_render_style(
                     node,
                     element_style,
                     ancestors,
                     opts
                   ),
                 {:ok, element_style} <-
                   if(get_in(element_style, [:_temporal_display, :picker_visible]),
                     do:
                       with {:ok, image} <-
                              rasterize_svg_image(
                                NativeElixirPdfUtilities.HtmlToPdf.TemporalArtwork.picker_source(
                                  element_style._temporal_display.kind
                                ),
                                [
                                  width:
                                    ceil(
                                      element_style._temporal_display.indicator_content_size /
                                        0.75 *
                                        NativeElixirPdfUtilities.Limits.get(:svg_raster_scale)
                                    )
                                ],
                                Keyword.fetch!(opts, :__image_budget__),
                                opts
                              ) do
                         {:ok, Map.put(element_style, :_temporal_picker_image, image)}
                       end,
                     else: {:ok, element_style}
                   ),
                 {:ok, selected_style, selected_children} <-
                   prepare_embedded_element(node, element_style, children, opts),
                 {element_style, children} <-
                   if(
                     NativeElixirPdfUtilities.Validators.TemplateRendererContextValidator.source_completion?(
                       node
                     ) and tag in ~w(object embed),
                     do: {element_style, children},
                     else: {selected_style, selected_children}
                   ),
                 {:ok, element_style} <-
                   prepare_list_counter_scope(
                     element_style,
                     children,
                     rules,
                     [node | ancestors],
                     opts
                   ) do
              case :maps.get(:display, element_style, nil) do
                _ when is_map_key(element_style, :_html_content_skipped) ->
                  skipped =
                    Map.merge(
                      Map.take(node, [:_initial_form_state, :_initial_gauge_state]),
                      %{type: :element, tag: tag, style: element_style, children: []}
                    )

                  {:ok, [skipped], counters, counters}

                :none when tag in ["head", "title"] ->
                  {:ok, [], counters, counters}

                :none ->
                  {:ok, [%{type: :element, tag: tag, style: element_style, children: []}],
                   counters, counters}

                :soft_break ->
                  {:ok, [%{type: :element, tag: tag, style: element_style, children: []}],
                   counters, counters}

                _ ->
                  element_counters =
                    CounterState.apply(
                      element_style,
                      counters,
                      parent_counters,
                      node._selector_id
                    )

                  element_style =
                    prepare_element_marker(
                      node,
                      element_style,
                      rules,
                      ancestors,
                      element_counters
                    )

                  element_style =
                    if tag in ["input", "select", "textarea"] and
                         (not Map.has_key?(node, :_html_inert) or
                            Map.has_key?(element_style, :_range_state) or
                            Map.has_key?(element_style, :_color_state) or
                            Map.has_key?(element_style, :_temporal_display)) and
                         :maps.get(:form_kind, element_style, nil) != :input_button and
                         not Map.has_key?(element_style, :_image_input_state) and
                         not Map.has_key?(element_style, :_file_display) do
                      control = %{
                        tag: tag,
                        attributes:
                          NativeElixirPdfUtilities.Validators.HtmlFormValidator.initial_control_attributes(
                            node
                          ),
                        children: Map.get(node, :_initial_form_children, children),
                        id: node._selector_id,
                        order: node._document_order,
                        initial_state: Map.fetch!(node, :_initial_form_state),
                        editor_style:
                          Map.take(element_style, [
                            :font_face,
                            :font_size,
                            :font_weight,
                            :font_style,
                            :font_families,
                            :color,
                            :letter_spacing,
                            :line_height,
                            :text_align,
                            :white_space,
                            :word_break,
                            :overflow_wrap,
                            :line_break,
                            :padding,
                            :border_widths,
                            :form_kind,
                            :_number_state,
                            :_select_state
                          ])
                      }

                      control =
                        if Map.has_key?(element_style, :_temporal_display),
                          do:
                            Map.put(
                              control,
                              :temporal_display_mode,
                              element_style._temporal_display.forms_mode
                            ),
                          else: control

                      if Map.has_key?(node, :_html_inert) do
                        Map.put(
                          element_style,
                          if(Map.has_key?(element_style, :_temporal_display),
                            do: :_temporal_control,
                            else:
                              if(Map.has_key?(element_style, :_color_state),
                                do: :_color_control,
                                else: :_range_control
                              )
                          ),
                          control
                        )
                      else
                        element_style
                        |> Map.put(:_form_control, control)
                        |> Map.put(:_form_owner, node._selector_id)
                      end
                    else
                      element_style
                    end

                  element_style =
                    Map.merge(element_style, Map.take(node, [:_table_model, :_table_cell]))

                  preserve_list_space? =
                    tag in ~w(ul ol menu dir) and
                      NativeElixirPdfUtilities.Validators.CssWhiteSpaceValidator.collapse_mode(
                        element_style
                      ) not in [:collapse, :discard]

                  with rendered_children when is_list(rendered_children) <-
                         if(
                           NativeElixirPdfUtilities.Validators.TemplateRendererContextValidator.source_completion?(
                             node
                           ) and tag in ~w(details select option optgroup textarea),
                           do: children,
                           else:
                             if(tag == "details",
                               do: HtmlValidator.disclosure_children(node),
                               else:
                                 if(
                                   tag == "select" and
                                     :maps.get(:form_kind, element_style, nil) == :base_select,
                                   do:
                                     case Enum.find(children, &(Map.get(&1, :tag) == "button")) do
                                       nil -> node._initial_form_state.selection.children
                                       button -> [button]
                                     end,
                                   else:
                                     if(
                                       tag == "option" and
                                         :maps.get(:_base_select, element_style, false),
                                       do: children,
                                       else: static_form_children(node, children)
                                     )
                                 )
                             )
                         ),
                       {:ok, before, before_counters} <-
                         generated_content_node(
                           node,
                           :before,
                           element_style,
                           rules,
                           ancestors,
                           element_counters
                         ),
                       {:ok, styled_children, counters} <-
                         style_children(
                           if(preserve_list_space?,
                             do: list_source_children(rendered_children, node),
                             else: rendered_children
                           ),
                           control_text_style(node, element_style),
                           rules,
                           [node | ancestors],
                           opts,
                           before_counters,
                           before_counters
                         ),
                       {:ok, after_content, counters} <-
                         generated_content_node(
                           node,
                           :after,
                           element_style,
                           rules,
                           ancestors,
                           counters
                         ),
                       sibling_counters =
                         CounterState.include_created(
                           before_counters,
                           counters,
                           {node._selector_id, :after}
                         ),
                       {:ok, picker, counters} <-
                         if(
                           tag == "select" and
                             :maps.get(:form_kind, element_style, nil) == :base_select,
                           do:
                             generated_content_node(
                               node,
                               :picker_icon,
                               element_style,
                               rules,
                               ancestors,
                               counters
                             ),
                           else: {:ok, [], counters}
                         ) do
                    styled_children =
                      case get_in(element_style, [:_control_parts, :placeholder]) do
                        %{display: :none} -> []
                        _ -> styled_children
                      end

                    styled_children =
                      if tag in ~w(ul ol menu dir) and not preserve_list_space?,
                        do: inline_list_spacing(styled_children, element_style),
                        else: styled_children

                    rendered_children = before ++ styled_children ++ picker ++ after_content

                    rendered_children =
                      if tag == "optgroup" do
                        label_style =
                          block_defaults(element_style.font_size, element_style.font_weight, 0.0)
                          |> Map.merge(text_style(element_style))
                          |> Map.put(:padding, CssValueValidator.edges(0.0, 1.5, 0.75, 1.5))
                          |> Map.put(:border_widths, @zero_edges)
                          |> Map.put(:min_height, element_style.font_size * 1.2)
                          |> Map.put(:line_height, normal_line_height(element_style))

                        [
                          %{
                            type: :element,
                            tag: "optgroup-label",
                            style: label_style,
                            children: [
                              %{
                                type: :text,
                                text: attributes["label"],
                                style: text_style(label_style)
                              }
                            ]
                          }
                          | rendered_children
                        ]
                      else
                        rendered_children
                      end

                    rendered_children =
                      if tag == "select" and
                           :maps.get(:appearance, element_style, nil) != :base_select,
                         do: TextTransform.resolve_children(rendered_children),
                         else: rendered_children

                    element_style =
                      if tag == "select" and
                           :maps.get(:appearance, element_style, nil) != :base_select do
                        state = element_style._select_state

                        rows =
                          Enum.flat_map(rendered_children, fn row ->
                            cond do
                              get_in(row, [:style, :display]) == :none -> []
                              :maps.get(:tag, row, nil) == "optgroup" -> row.children
                              true -> [row]
                            end
                          end)
                          |> Enum.filter(
                            &(Map.get(&1, :type) == :element and
                                get_in(&1, [:style, :display]) != :none)
                          )

                        intrinsic_width =
                          if state.listbox do
                            Enum.reduce(rows, 0.0, fn row, width ->
                              text =
                                Enum.map_join(
                                  :maps.get(:children, row, []),
                                  &Map.get(&1, :text, "")
                                )

                              row_style = row.style

                              max(
                                width,
                                Font.text_width(text, row_style.font_face, row_style.font_size) +
                                  row_style.padding.left + row_style.padding.right
                              )
                            end) + 11.25
                          else
                            Enum.reduce(state.choices, 0.0, fn choice, width ->
                              max(
                                width,
                                Font.text_width(
                                  choice.label,
                                  element_style.font_face,
                                  element_style.font_size
                                )
                              )
                            end)
                            |> max(
                              Font.text_width(
                                hd(state.children).text,
                                element_style.font_face,
                                element_style.font_size
                              )
                            )
                          end

                        # Menus ceil text to CSS pixels; listboxes retain ordinary
                        # Blink LayoutUnit precision (fixed 1/64 CSS pixel) until paint.
                        intrinsic_width =
                          if(state.listbox,
                            do: Float.ceil(intrinsic_width / (0.75 / 64)) * (0.75 / 64),
                            else: Float.ceil(intrinsic_width / 0.75) * 0.75
                          ) + element_style.padding.left + element_style.padding.right +
                            element_style.border_widths.left + element_style.border_widths.right

                        row_height =
                          Enum.reduce(rows, normal_line_height(element_style) + 0.75, fn row,
                                                                                         height ->
                            row_style = row.style

                            max(
                              height,
                              max(
                                case :maps.get(:height, row_style, nil) do
                                  height when is_number(height) -> height
                                  _ -> 0.0
                                end,
                                max(
                                  row_style.line_height,
                                  case :maps.get(:min_height, row_style, nil) do
                                    height when is_number(height) -> height
                                    _ -> 0.0
                                  end
                                )
                              ) +
                                row_style.padding.top + row_style.padding.bottom
                            )
                          end)

                        intrinsic_height =
                          if(state.listbox,
                            do: row_height * state.rows,
                            else: element_style.line_height
                          ) +
                            element_style.padding.top + element_style.padding.bottom +
                            element_style.border_widths.top + element_style.border_widths.bottom

                        dimensions = %{width: intrinsic_width, height: intrinsic_height}

                        Enum.reduce(dimensions, element_style, fn {property, extent}, style ->
                          if Map.get(style, property) in [nil, :auto] do
                            case NativeElixirPdfUtilities.Validators.HtmlFormValidator.validate_initial_control_dimension(
                                   extent,
                                   property
                                 ) do
                              {:ok, extent} ->
                                extent =
                                  if style.box_sizing == :content_box,
                                    do:
                                      extent -
                                        if(property == :width,
                                          do:
                                            style.padding.left + style.padding.right +
                                              style.border_widths.left + style.border_widths.right,
                                          else:
                                            style.padding.top + style.padding.bottom +
                                              style.border_widths.top + style.border_widths.bottom
                                        ),
                                    else: extent

                                Map.put(style, property, extent)

                              {:error, _} = error ->
                                throw({:render_resource_limit, error})
                            end
                          else
                            style
                          end
                        end)
                      else
                        element_style
                      end

                    element_style =
                      if tag in ~w(progress meter),
                        do: Map.put(element_style, :_gauge_fallback, children),
                        else: element_style

                    element_style =
                      HtmlTableValidator.prepare_atomic_flow_style(
                        element_style,
                        rendered_children
                      )

                    element =
                      Map.merge(
                        if(
                          :maps.get(:_svg_prepare, element_style, false) or
                            :maps.get(:namespace, node, nil) == :mathml,
                          do: node,
                          else: %{}
                        ),
                        %{
                          type: :element,
                          tag:
                            case :maps.get(:_display_role, element_style, nil) do
                              :ruby -> "ruby"
                              :ruby_base -> "rb"
                              :ruby_text -> "rt"
                              :ruby_base_container -> "rbc"
                              :ruby_text_container -> "rtc"
                              _ -> tag
                            end,
                          style: element_style,
                          children: rendered_children
                        }
                      )

                    result =
                      if element_style.display == :contents do
                        {:ok, StyledText.contents_children(element, if(opts[:tagged], do: node))}
                      else
                        if :maps.get(:namespace, node, nil) == :mathml and
                             MathLayoutValidator.independent_math_context?(ancestors) do
                          with {:ok, length_context} <-
                                 MathLayoutValidator.prepare_css_context(opts),
                               math_context =
                                 Map.merge(length_context, %{
                                   resource_context: ResourceContext.current(),
                                   unsupported_glyphs:
                                     Keyword.get(opts, :unsupported_glyphs, :replace)
                                 }),
                               {:ok, measured} <- MathLayout.measure(element, math_context) do
                            owner_style = MathLayoutValidator.owner_atom_style(element)

                            atom_style =
                              owner_style
                              |> Map.put(:display, :inline_block)
                              |> Map.put(:_math_box, measured)

                            atom = %{
                              element
                              | style: atom_style,
                                children: :maps.get(:positioned_nodes, measured, [])
                            }

                            if :maps.get(:_math_display, element_style, nil) == :block do
                              block_style =
                                if tag == "math", do: element_style, else: owner_style

                              with {:ok, dependent} <-
                                     MathTableValidator.prepare_block_flow_dependency(element) do
                                atom =
                                  if dependent do
                                    atom
                                    |> Map.put(:_math_layout_source, element)
                                    |> Map.put(:_math_layout_context, math_context)
                                  else
                                    atom
                                  end

                                {:ok,
                                 [
                                   %{
                                     element
                                     | children: [atom],
                                       style:
                                         block_style
                                         |> Map.put(:display, :block)
                                         |> Map.put(:_math_flow, true)
                                         |> Map.put(:_math_flow_requires_inline_size, dependent)
                                         |> Map.put(:text_align, :center)
                                   }
                                 ]}
                              end
                            else
                              {:ok, [atom]}
                            end
                          end
                        else
                          {:ok, [element]}
                        end
                      end

                    with {:ok, rendered} <- result do
                      {:ok, rendered, sibling_counters, counters}
                    end
                  end
              end
            end
        end
    end
  end

  defp prepare_embedded_element(node, style, children, opts) do
    if node.tag in ["object", "embed"] and style.display != :none do
      RenderCache.fetch_partition(
        Keyword.fetch!(opts, :__render_cache__),
        :list_preparation,
        {:list_embedded, node._selector_id},
        fn ->
          host = if node.tag == "embed", do: :embed, else: :object

          with {:ok, parent} <-
                 ResourceContext.rebase(
                   ResourceContext.current(),
                   {:document_url,
                    Keyword.fetch!(opts, :__document_url_context__).resolution_base}
                 ),
               {:ok, selected} <- ObjectValidator.select(node.attributes, parent, host) do
            case selected do
              :fallback ->
                {:ok, style, children}

              :empty ->
                {:ok, Map.put(style, :display, :none), []}

              selected ->
                child_opts =
                  Keyword.drop(opts, [
                    :__image_budget__,
                    :__link_context__,
                    :__render_cache__,
                    :__document_url_context__,
                    :__client_css_viewport__,
                    :__frame_body_margins__
                  ])

                with {:ok, prepared} <-
                       RenderCache.fetch(
                         parent.scope,
                         {:embedded_source, host, parent.document_id, parent.tree_scope_id,
                          node._document_order, selected, child_opts},
                         fn ->
                           EmbeddedViewport.prepare_selected(selected, parent, child_opts, host)
                         end
                       ) do
                  case prepared do
                    {:viewport, viewport} ->
                      {:ok,
                       style
                       |> EmbeddedViewportValidator.prepare_iframe_style()
                       |> Map.put(:embedded_document, viewport), []}

                    {:image, image_style} ->
                      {:ok,
                       style
                       |> Map.put(
                         :image_display,
                         if(style.display in [:inline, :inline_block], do: :inline, else: :block)
                       )
                       |> Map.put(:display, :image)
                       |> Map.put(:image, Map.fetch!(image_style, :image))
                       |> Map.merge(:maps.get(:svg_document_fitting, image_style, %{})), []}
                  end
                end
            end
          end
        end
      )
    else
      {:ok, style, children}
    end
  end

  defp generated_content_node(node, pseudo_element, inherited_style, rules, ancestors, counters) do
    if :maps.get(:_html_content_skipped, inherited_style, false) do
      {:ok, [], counters}
    else
      case generated_content_style(node, pseudo_element, inherited_style, rules, ancestors) do
        {:ok, nil} ->
          {:ok, [], counters}

        {:ok, style} ->
          style =
            Map.update(style, :counter_reset, [], fn resets ->
              Enum.map(resets, fn
                {name, {:reversed, :auto}} ->
                  increments =
                    style
                    |> Map.get(:counter_increment, [])
                    |> Enum.with_index()
                    |> Enum.filter(fn {{counter, _}, _} -> counter == name end)

                  increment =
                    case increments do
                      [] ->
                        if name == "list-item" and style.display == :list_item, do: -1, else: 0

                      increments ->
                        implicit = Map.get(style, :counter_increment_implicit, MapSet.new())

                        Enum.sum_by(increments, fn {{_, n}, index} ->
                          if MapSet.member?(implicit, index), do: -1, else: n
                        end)
                    end

                  {name, {:reversed, -2 * increment}}

                reset ->
                  reset
              end)
            end)

          counters =
            if pseudo_element == :replacement,
              do: counters,
              else:
                CounterState.apply(
                  style,
                  counters,
                  counters,
                  NativeElixirPdfUtilities.HtmlToPdf.CssSelector.owner_identity(
                    node,
                    pseudo_element
                  ),
                  :pseudo
                )

          case {style.display, Map.get(style, :content, :none)} do
            {:none, _} ->
              {:ok, [], counters}

            {_, :none} ->
              {:ok, [], counters}

            {_, content} ->
              style =
                style
                |> HtmlValidator.prepare_list_marker(CounterState.value(counters, "list-item"))
                |> HtmlValidator.list_paint_style()

              with {:ok, children, counters} <-
                     generated_sequence(
                       content,
                       node,
                       style,
                       rules,
                       ancestors,
                       counters
                     ) do
                {:ok,
                 [
                   %{type: :element, tag: "::#{pseudo_element}", style: style, children: children}
                 ], counters}
              end
          end

        {:error, reason} ->
          {:error, reason}
      end
    end
  end

  # The marker is the first generated child. It sees the owner's counter
  # operations and the preceding siblings, before ::before or any descendants.
  defp prepare_element_marker(node, style, rules, ancestors, counters) do
    if style.display == :list_item do
      style = HtmlValidator.prepare_list_marker(style, CounterState.value(counters, "list-item"))
      generated_marker_style(node, style, rules, ancestors, counters)
    else
      style
    end
  end

  defp generated_marker_style(node, style, rules, ancestors, counters) do
    paint_style = HtmlValidator.list_paint_style(style)

    case generated_value(
           generated_content_node(node, :marker, paint_style, rules, ancestors, counters)
         ) do
      [] ->
        case generated_content_style(node, :marker, paint_style, rules, ancestors) do
          {:ok, %{content: :none, _marker_content: true}} ->
            Map.merge(style, %{_list_marker: [], _marker_content: true})

          _ ->
            style
        end

      [marker | _] = markers ->
        style
        |> Map.merge(Map.take(marker.style, [:_marker_content]))
        |> Map.put(:_list_marker, Enum.flat_map(markers, & &1.children))
    end
  end

  defp generated_value(result) do
    case result do
      {:ok, value, _counters} -> value
      {:ok, value} -> value
      error -> throw({:render_resource_limit, error})
    end
  end

  @doc "Prepares page and margin backgrounds without changing their source permissions."
  @spec prepare_publishing_paint(map(), keyword(), publishing_resource() | nil) ::
          {:ok, map()} | {:error, term()}
  def prepare_publishing_paint(style, opts, resource) do
    context = ResourceContext.current()

    loader = fn source, opts, kind, budget ->
      with_publishing_asset(resource, opts, fn opts ->
        load_paint_image(source, opts, kind, budget)
      end)
    end

    opts =
      opts
      |> Keyword.put(:__render_cache__, context.scope)
      |> Keyword.put(:__image_budget__, context.image_budget)

    finalize_background_image_style(style, opts, context.image_budget, loader)
  end

  @doc "Loads page-generated image artwork within its stylesheet's issued resource context."
  @spec prepare_generated_image(String.t(), map(), keyword(), publishing_resource() | nil) ::
          {:ok, map()} | {:error, term()}
  def prepare_generated_image(source, style, opts, resource) do
    with_publishing_asset(resource, opts, fn opts ->
      budget = Keyword.fetch!(opts, :__image_budget__)

      with {:ok, loaded} <- load_image_style(source, opts, :image),
           {:ok, image_style} <-
             finalize_image_style(
               Map.merge(image_box_style(style.font_size), loaded)
               |> Map.merge(%{display: :image, image_display: :inline}),
               budget,
               opts
             ) do
        {:ok,
         %{
           type: :element,
           tag: "img",
           children: [],
           style: Map.merge(text_style(style), image_style)
         }}
      end
    end)
  end

  defp with_publishing_asset(resource, opts, load) do
    {context, base} = resource || {ResourceContext.current(), nil}

    with {:ok, context} <-
           if(base == nil, do: {:ok, context}, else: ResourceContext.rebase(context, base)),
         {:ok, urls} <-
           (case base do
              {:document_url, url} ->
                HtmlUrlValidator.document_context_from_url(%{children: []}, url)

              _ ->
                HtmlUrlValidator.document_context(%{children: []},
                  base_url: context.resolution_base
                )
            end) do
      opts =
        opts
        |> Keyword.put(:__render_cache__, context.scope)
        |> Keyword.put(:__image_budget__, context.image_budget)
        |> Keyword.put(:__document_url_context__, %{urls | authored_base?: base != nil})

      ResourceContext.with_document(context, fn -> load.(opts) end)
    end
  end

  defp generated_sequence(parts, node, style, rules, ancestors, counters) do
    quotes = NativeElixirPdfUtilities.Validators.HtmlQuoteValidator.pairs(style, node, ancestors)
    definitions = Map.get(style, :_counter_styles, %{})

    alternative =
      Enum.find_value(parts, fn
        {:alternative, parts} -> parts
        _ -> nil
      end)

    parts = Enum.reject(parts, &match?({:alternative, _}, &1))
    chunks = Enum.chunk_by(parts, &match?({:image, _}, &1))

    result =
      Enum.reduce_while(chunks, {:ok, [], counters}, fn chunk, {:ok, children, counters} ->
        if match?([{:image, _} | _], chunk) do
          images =
            Enum.reduce_while(chunk, {:ok, []}, fn {:image, source}, {:ok, images} ->
              opts = Keyword.put(rules.options, :__render_cache__, rules.cache)

              with {:ok, loaded} <- load_image_style(source, opts, :image),
                   {:ok, image_style} <-
                     finalize_image_style(
                       Map.merge(image_box_style(style.font_size), loaded)
                       |> Map.merge(%{display: :image, image_display: :inline}),
                       Keyword.fetch!(opts, :__image_budget__),
                       opts
                     ) do
                image = %{
                  type: :element,
                  tag: "img",
                  attributes: %{"alt" => ""},
                  style: Map.merge(text_style(style), image_style),
                  children: []
                }

                {:cont, {:ok, images ++ [image]}}
              else
                error -> {:halt, error}
              end
            end)

          case images do
            {:ok, images} -> {:cont, {:ok, children ++ images, counters}}
            error -> {:halt, error}
          end
        else
          {text, next} =
            generated_content_text(chunk, counters, quotes, definitions)

          child = transform_text_node(%{type: :text}, text, text_style(style), node, ancestors)

          late =
            Enum.any?(chunk, fn part ->
              match?({:string, _, _}, part) or
                elem(part, 0) in [:target_counter, :target_text, :leader] or
                (elem(part, 0) == :counter and elem(part, 1) in ["page", "pages"])
            end)

          child =
            if late,
              do:
                Map.put(child, :publishing_content, %{
                  parts: chunk,
                  attributes: node.attributes,
                  counters: counters,
                  quote_pairs: quotes,
                  language: LanguageValidator.resolved_language(node, ancestors)
                }),
              else: child

          {:cont, {:ok, children ++ [child], next}}
        end
      end)

    with {:ok, children, counters} <- result do
      children =
        if alternative == nil,
          do: children,
          else:
            (
              {text, _} =
                generated_content_text(
                  alternative,
                  counters,
                  quotes,
                  definitions
                )

              mark_generated_alternative(children, text)
            )

      {:ok, children, counters}
    end
  end

  @doc false
  @spec mark_generated_alternative([map()], String.t()) :: [map()]
  def mark_generated_alternative(children, text) do
    children
    |> Enum.with_index()
    |> Enum.map(fn {child, i} ->
      Map.update!(
        child,
        :style,
        &Map.put(&1, :_generated_alternative, if(i == 0, do: text, else: ""))
      )
    end)
  end

  @compile {:inline, prepare_control_parts: 4}
  defp prepare_control_parts(node, style, rules, ancestors) do
    case rules.rules do
      %{control_parts: [_ | _] = parts} ->
        Enum.reduce_while(parts, {:ok, style}, fn pseudo, {:ok, style} ->
          if NativeElixirPdfUtilities.Validators.CssPseudoValidator.owner?(pseudo, node, style) do
            case generated_content_style(node, pseudo, style, rules, ancestors) do
              {:ok, nil} ->
                {:cont, {:ok, style}}

              {:ok, part} ->
                {:cont,
                 {:ok,
                  Map.update(
                    style,
                    :_control_parts,
                    %{pseudo => part},
                    &Map.put(&1, pseudo, part)
                  )}}

              {:error, _} = error ->
                {:halt, error}
            end
          else
            {:cont, {:ok, style}}
          end
        end)

      _ ->
        {:ok, style}
    end
  end

  defp control_text_style(node, style) do
    if get_in(node, [:_initial_form_state, :placeholder_shown]) do
      case get_in(style, [:_control_parts, :placeholder]) do
        nil -> Map.put(text_style(style), :color, {117 / 255, 117 / 255, 117 / 255})
        placeholder -> text_style(placeholder)
      end
    else
      case get_in(style, [:_control_parts, :checkmark]) do
        nil -> text_style(style)
        checkmark -> text_style(checkmark)
      end
    end
  end

  defp generated_content_style(node, pseudo_element, inherited_style, rules, ancestors) do
    if pseudo_element == :replacement do
      {:ok, rules.replacement_style}
    else
      declarations =
        if :maps.get(:_default_disclosure_summary, node, false),
          do: [],
          else: matching_declarations(rules, node, ancestors, pseudo_element)

      case {declarations, node.tag} do
        {[], tag} when tag != "q" and pseudo_element != :picker_icon ->
          {:ok, nil}

        {matched_declarations, _tag} ->
          RenderCache.fetch_partition(
            rules.cache,
            :list_preparation,
            {:list_pseudo_style, node._selector_id, pseudo_element},
            fn ->
              generated_style =
                inherited_style
                |> text_style()
                |> Map.put(
                  :display,
                  if(pseudo_element == :picker_icon, do: :block, else: :inline)
                )
                |> then(fn style ->
                  if pseudo_element == :placeholder,
                    do: Map.put(style, :color, {117 / 255, 117 / 255, 117 / 255}),
                    else: style
                end)
                |> Map.put(:_inherited_quotes, :maps.get(:quotes, inherited_style, :auto))
                |> Map.put(
                  :content,
                  if(node.tag == "q",
                    do: [
                      {:quote, if(pseudo_element == :before, do: :open_quote, else: :close_quote)}
                    ],
                    else:
                      if(pseudo_element == :marker,
                        do: [
                          {:string,
                           Enum.map_join(Map.get(inherited_style, :_list_marker, []), & &1.text)}
                        ],
                        else: :none
                      )
                  )
                )
                |> then(fn style ->
                  if pseudo_element == :picker_icon,
                    do:
                      style
                      |> Map.put(:content, [
                        {:string,
                         NativeElixirPdfUtilities.HtmlToPdf.CounterStyle.marker(
                           :disclosure_open,
                           0
                         )}
                      ])
                      |> Map.put(:margin, CssValueValidator.edges(0.0, 0.0, 0.0, :auto)),
                    else: style
                end)

              with {:ok, style} <-
                     apply_author_styles(
                       generated_style,
                       node,
                       ancestors,
                       rules,
                       pseudo_element,
                       matched_declarations
                     ) do
                style =
                  if pseudo_element == :marker and
                       Enum.any?(matched_declarations, fn d ->
                         elem(CssValueValidator.declaration_pair(d.declaration), 0) == "content"
                       end), do: Map.put(style, :_marker_content, true), else: style

                {:ok,
                 HtmlValidator.prepare_list_owner(
                   %{
                     tag: "::#{pseudo_element}",
                     _selector_id:
                       NativeElixirPdfUtilities.HtmlToPdf.CssSelector.owner_identity(
                         node,
                         pseudo_element
                       )
                   },
                   style,
                   inherited_style
                 )}
              end
            end
          )
      end
    end
  end

  defp generated_content_text(content, counters, quote_pairs, definitions) do
    {parts, counters} =
      Enum.reduce(content, {[], counters}, fn part, {parts, counters} ->
        {text, counters} =
          case part do
            {:string, text} ->
              {text, counters}

            {:counter, name} ->
              text = counters |> CounterState.value(name) |> Integer.to_string()

              {text, counters}

            {:counter, name, counter_style} ->
              {NativeElixirPdfUtilities.HtmlToPdf.CounterStyle.format(
                 counter_style,
                 CounterState.value(counters, name),
                 definitions
               ), counters}

            {:counters, name, separator, counter_style} ->
              {Enum.map_join(
                 CounterState.values(counters, name),
                 separator,
                 &NativeElixirPdfUtilities.HtmlToPdf.CounterStyle.format(
                   counter_style,
                   &1,
                   definitions
                 )
               ), counters}

            {:leader, pattern} ->
              {pattern, counters}

            part when elem(part, 0) in [:target_counter, :target_text, :string] ->
              {"", counters}

            {:quote, kind} ->
              depth = CounterState.value(counters, :_quote_depth)

              {text, depth} =
                NativeElixirPdfUtilities.Validators.HtmlQuoteValidator.token(
                  kind,
                  quote_pairs,
                  depth
                )

              counters = CounterState.quote_depth(counters, depth)

              {text, counters}
          end

        HtmlValidator.reserve_render_resource(:max_output_bytes, byte_size(text), :style)
        {[text | parts], counters}
      end)

    {parts |> Enum.reverse() |> IO.iodata_to_binary(), counters}
  end

  defp fragment_root_style(children, base_style, rules, opts) do
    case Enum.any?(children, &document_container?/1) do
      true ->
        {:ok, base_style}

      false ->
        body_node = %{
          type: :element,
          tag: "body",
          attributes: %{},
          children: [],
          _selector_classes: MapSet.new(),
          _selector_id: make_ref()
        }

        with {:ok, body_style} <- element_style(body_node, base_style, rules, [], opts) do
          case :maps.get(:display, body_style, nil) do
            :none ->
              if Map.has_key?(rules, :source_budget),
                do: {:ok, text_style(body_style)},
                else: {:ok, nil}

            _ ->
              {:ok, text_style(body_style)}
          end
        end
    end
  end

  defp document_container?(node) do
    case node do
      %{type: :element, tag: tag} when tag in ["html", "body"] -> true
      _ -> false
    end
  end

  defp element_style(node, inherited_style, rules, ancestors, opts) do
    result =
      case RenderCache.lookup(
             rules.cache,
             :list_preparation,
             {:list_prepared_style, node._selector_id}
           ) do
        {:ok, prepared} -> prepared
        :error -> compute_element_style(node, inherited_style, rules, ancestors, opts)
      end

    with {:ok, style} <- result do
      style = Map.drop(style, [:_cascade_ua, :_cascade_inherited])

      style =
        NativeElixirPdfUtilities.Validators.TextBidiValidator.prepare_context(
          style,
          inherited_style,
          node,
          ancestors
        )

      style =
        case style do
          %{container_type: type} when type in [:size, :inline_size] ->
            NativeElixirPdfUtilities.HtmlToPdf.ContainerQuery.register(
              style,
              rules,
              node._selector_id
            )

          _ ->
            style
        end

      if is_map_key(style, :zoom) and style.zoom != 1 and is_map_key(rules, :query_scope) do
        Process.put({rules.query_scope, :zoom}, true)
      end

      style =
        case style do
          %{reading_flow: flow} when flow != :normal ->
            Map.merge(style, %{_reading_scope: node._selector_id, _reading_source: true})

          _ ->
            style
        end

      style =
        if NativeElixirPdfUtilities.HtmlToPdf.AnchorLayout.track?(style) do
          Map.put(style, :_anchor_tree_scope, :maps.get(:tree_scope_id, node, nil))
        else
          style
        end

      RenderCache.fetch_partition(rules.cache, :cascade_styles, node._selector_id, fn ->
        {:ok, style}
      end)

      paint_validation =
        case rules.rules do
          %{gated_selectors: []} ->
            :ok

          %{gated_selectors: selectors} ->
            selectors
            |> NativeElixirPdfUtilities.HtmlToPdf.CssSelector.pseudo_owners(
              node,
              ancestors,
              rules,
              style
            )
            |> NativeElixirPdfUtilities.Validators.CssPseudoValidator.validate_paint()
        end

      with :ok <- paint_validation,
           {:ok, first_letter} <-
             generated_content_style(node, :first_letter, style, rules, ancestors) do
        {:ok,
         if(first_letter == nil,
           do: style,
           else: Map.put(style, :_first_letter_style, first_letter)
         )}
      end
    end
  end

  # An automatic reversed start depends on counter operations in the rendered
  # scope, including pseudo-elements. Probe the shared counter state without
  # painting, then reuse prepared styles and resources during normal traversal.
  defp prepare_list_counter_scope(style, children, rules, ancestors, opts) do
    case style do
      %{counter_reset: [_ | _] = resets} ->
        Enum.reduce_while(resets, {:ok, style}, fn
          {name, {:reversed, :auto}}, {:ok, style} ->
            case prepare_reversed_counter_scope(style, children, rules, ancestors, opts, name) do
              {:ok, style} -> {:cont, {:ok, style}}
              error -> {:halt, error}
            end

          _, result ->
            {:cont, result}
        end)

      _ ->
        {:ok, style}
    end
  end

  defp prepare_reversed_counter_scope(style, children, rules, ancestors, opts, name) do
    if HtmlValidator.counter_box?(style, :element) and
         not Map.has_key?(style, :_html_content_skipped) and
         List.keyfind(:maps.get(:counter_reset, style, []), name, 0) ==
           {name, {:reversed, :auto}} do
      [node | parents] = ancestors
      probe_style = Map.put(style, :counter_reset, [{name, {:reversed, 0}}])
      empty = CounterState.new()
      counters = CounterState.apply(probe_style, empty, empty, node._selector_id)

      calculation = %{
        name: name,
        owner: {:reversed, node._selector_id},
        num: 0,
        last: 0,
        done: false
      }

      calculation = CounterState.reversed_initial_value(style, counters, calculation, :element)

      with {:ok, counters, calculation} <-
             prepare_list_counter_pseudo(
               node,
               :before,
               style,
               rules,
               parents,
               counters,
               calculation
             ),
           {:ok, counters, calculation} <-
             prepare_list_counter_items(
               children,
               text_style(style),
               rules,
               ancestors,
               opts,
               counters,
               counters,
               calculation
             ),
           {:ok, _counters, calculation} <-
             prepare_list_counter_pseudo(
               node,
               :after,
               style,
               rules,
               parents,
               counters,
               calculation
             ) do
        resets =
          List.keyreplace(
            style.counter_reset,
            name,
            0,
            {name, {:reversed, calculation.num + calculation.last}}
          )

        {:ok, Map.put(style, :counter_reset, resets)}
      end
    else
      {:ok, style}
    end
  end

  defp prepare_list_counter_items(
         children,
         inherited,
         rules,
         ancestors,
         opts,
         parent_counters,
         latest,
         calculation
       ) do
    Enum.reduce_while(children, {:ok, nil, latest, calculation}, fn node,
                                                                    {:ok, previous, latest,
                                                                     calculation} ->
      HtmlValidator.reserve_render_resource(:max_work, 1, :style)

      cond do
        calculation.done ->
          {:halt, {:ok, previous, latest, calculation}}

        node.type != :element ->
          {:cont, {:ok, previous, latest, calculation}}

        true ->
          counters = CounterState.inherit(parent_counters, previous, latest)

          case prepare_list_counter_item(
                 node,
                 inherited,
                 rules,
                 ancestors,
                 opts,
                 counters,
                 parent_counters,
                 calculation
               ) do
            {:ok, sibling, latest, calculation} ->
              {:cont, {:ok, sibling, latest, calculation}}

            error ->
              {:halt, error}
          end
      end
    end)
    |> case do
      {:ok, _previous, latest, calculation} -> {:ok, latest, calculation}
      error -> error
    end
  end

  defp prepare_list_counter_item(
         node,
         inherited,
         rules,
         ancestors,
         opts,
         counters,
         parent_counters,
         calculation
       ) do
    with {:ok, style} <-
           RenderCache.fetch_partition(
             rules.cache,
             :list_preparation,
             {:list_prepared_style, node._selector_id},
             fn ->
               compute_element_style(node, inherited, rules, ancestors, opts)
             end
           ),
         {:ok, style, children} <- prepare_embedded_element(node, style, node.children, opts) do
      if style.display in [:none, :soft_break] or
           :maps.get(:_html_content_skipped, style, false) or
           node.tag in ~w(base head style meta title noframes iframe frame frameset) or
           :maps.get(:namespace, node, nil) == :svg do
        {:ok, counters, counters, calculation}
      else
        # A nested automatic reset has its own calculation during normal
        # traversal. Its initial value is immaterial to the enclosing scope.
        probe_style =
          Map.update(style, :counter_reset, [], fn resets ->
            Enum.map(resets, fn
              {name, {:reversed, :auto}} -> {name, {:reversed, 0}}
              reset -> reset
            end)
          end)

        element_counters =
          CounterState.apply(probe_style, counters, parent_counters, node._selector_id)

        calculation =
          CounterState.reversed_initial_value(style, element_counters, calculation, :element)

        if Map.get(element_counters.scope, calculation.name) != calculation.owner do
          {:ok, element_counters, element_counters, calculation}
        else
          children =
            cond do
              node.tag in ~w(img input select textarea math) -> []
              node.tag == "details" -> HtmlValidator.disclosure_children(node)
              true -> children
            end

          with {:ok, before_counters, calculation} <-
                 prepare_list_counter_pseudo(
                   node,
                   :before,
                   style,
                   rules,
                   ancestors,
                   element_counters,
                   calculation
                 ),
               {:ok, latest, calculation} <-
                 prepare_list_counter_items(
                   children,
                   text_style(style),
                   rules,
                   [node | ancestors],
                   opts,
                   before_counters,
                   before_counters,
                   calculation
                 ),
               {:ok, latest, calculation} <-
                 prepare_list_counter_pseudo(
                   node,
                   :after,
                   style,
                   rules,
                   ancestors,
                   latest,
                   calculation
                 ) do
            sibling =
              CounterState.include_created(before_counters, latest, {node._selector_id, :after})

            {:ok, sibling, latest, calculation}
          end
        end
      end
    end
  end

  defp prepare_list_counter_pseudo(node, pseudo, style, rules, ancestors, counters, calculation) do
    HtmlValidator.reserve_render_resource(:max_work, 1, :style)

    if calculation.done do
      {:ok, counters, calculation}
    else
      case generated_content_style(node, pseudo, style, rules, ancestors) do
        {:ok, nil} ->
          {:ok, counters, calculation}

        {:ok, pseudo_style} ->
          counters =
            CounterState.apply(
              pseudo_style,
              counters,
              counters,
              NativeElixirPdfUtilities.HtmlToPdf.CssSelector.owner_identity(node, pseudo),
              :pseudo
            )

          {:ok, counters,
           CounterState.reversed_initial_value(pseudo_style, counters, calculation, :pseudo)}

        error ->
          error
      end
    end
  end

  defp compute_element_style(
         %{tag: tag, attributes: attributes} = node,
         inherited_style,
         rules,
         ancestors,
         opts
       ) do
    opts =
      if Map.has_key?(rules, :source_budget),
        do: opts,
        else:
          NativeElixirPdfUtilities.Validators.TemplateRendererContextValidator.source_owner(
            node,
            opts
          )

    attributes =
      if :maps.get(:namespace, node, :html) == :html,
        do: HtmlMetadataValidator.unqualified_attributes(node),
        else: attributes

    inherited_font_size = Map.fetch!(inherited_style, :font_size)

    popover_state =
      if :maps.get(:namespace, node, :html) == :html,
        do: HtmlValidator.html_popover_state(attributes),
        else: :none

    defaults =
      case if(:maps.get(:namespace, node, nil) == :svg, do: nil, else: tag) do
        "slot" ->
          %{display: :contents}

        "selectedcontent" ->
          %{display: :inline}

        "html" ->
          %{display: :block}

        tag
        when tag in [
               "head",
               "title",
               "script",
               "template",
               "noembed",
               "noframes",
               "datalist",
               "basefont",
               "bgsound"
             ] ->
          %{display: :none}

        "body" ->
          defaults = block_defaults(inherited_font_size, 400, 0.0)

          case ResourceContext.current() do
            %{depth: depth} when depth > 0 ->
              Map.put(
                defaults,
                :margin,
                Keyword.get(opts, :__frame_body_margins__, CssValueValidator.edges(6.0))
              )

            _ ->
              defaults
          end

        "frameset" ->
          with {:ok, hints} <-
                 NativeElixirPdfUtilities.Validators.FramesetValidator.prepare_color_hints(
                   attributes,
                   :maps.get(:_frameset_parent, inherited_style, nil)
                 ) do
            block_defaults(inherited_font_size, 400, 0.0) |> Map.merge(hints)
          end

        tag
        when tag in ~w(form article aside div footer header main nav section figcaption hgroup search dt details frame) ->
          block_defaults(inherited_font_size, 400, 0.0)

        "dialog" ->
          block_defaults(inherited_font_size, 400, 0.0)
          |> Map.merge(
            NativeElixirPdfUtilities.Validators.HtmlDialogValidator.defaults(
              attributes,
              inherited_font_size
            )
          )

        "fieldset" ->
          block_defaults(inherited_font_size, 400, 0.0)
          |> Map.merge(%{
            margin: CssValueValidator.edges(0.0, 1.5, 0.0, 1.5),
            border_widths: @control_padding_edges,
            border_styles: CssValueValidator.edges(:groove),
            # ThreeDFace in the pinned Chromium print theme is rgb(239,239,239).
            border_colors: CssValueValidator.edges({239 / 255, 239 / 255, 239 / 255}),
            _fieldset_default_padding: true,
            _fieldset: true
          })

        "legend" ->
          alignment =
            case String.downcase(Map.get(attributes, "align", ""), :ascii) do
              "center" -> :center
              "right" -> :flex_end
              _ -> :flex_start
            end

          block_defaults(inherited_font_size, 400, 0.0)
          |> Map.merge(%{
            padding: CssValueValidator.edges(0.0, 1.5, 0.0, 1.5),
            justify_self: alignment
          })

        "summary" ->
          case Map.fetch(node, :_disclosure_open) do
            {:ok, open?} ->
              list_item_defaults(inherited_font_size)
              |> Map.put(:list_style_position, :inside)
              |> Map.put(
                :list_marker_type,
                if(open?, do: :disclosure_open, else: :disclosure_closed)
              )

            :error ->
              block_defaults(inherited_font_size, 400, 0.0)
          end

        "address" ->
          Map.put(block_defaults(inherited_font_size, 400, 0.0), :font_style, :italic)

        "center" ->
          Map.put(block_defaults(inherited_font_size, 400, 0.0), :text_align, :center)

        tag when tag in ~w(blockquote figure) ->
          block_defaults(inherited_font_size, 400, inherited_font_size)
          |> Map.put(
            :margin,
            CssValueValidator.edges(inherited_font_size, 30.0, inherited_font_size, 30.0)
          )
          |> Map.put(:_margin_before_em, 1.0)
          |> Map.put(:_margin_after_em, 1.0)

        "dl" ->
          defaults = block_defaults(inherited_font_size, 400, inherited_font_size)

          if Enum.any?(ancestors, &(&1.tag == "dl")) do
            defaults
            |> Map.put(:margin, @zero_edges)
            |> Map.put(:margin_after, 0.0)
          else
            defaults |> Map.put(:_margin_before_em, 1.0) |> Map.put(:_margin_after_em, 1.0)
          end

        "rp" ->
          %{display: :none}

        "rt" ->
          if match?([%{tag: "ruby"} | _], ancestors) do
            %{
              display: :inline,
              font_size: inherited_font_size * 0.5,
              line_height_normal: true,
              _ruby_annotation: true
            }
          else
            %{display: :inline}
          end

        "ruby" ->
          %{display: :inline, _ruby_container: true}

        "rb" ->
          if match?([%{tag: "ruby"} | _], ancestors),
            do: %{display: :inline, _ruby_base: true},
            else: %{display: :inline}

        "rtc" ->
          %{display: :inline}

        "dd" ->
          Map.put(
            block_defaults(inherited_font_size, 400, 0.0),
            :margin,
            CssValueValidator.edges(0.0, 0.0, 0.0, 30.0)
          )

        tag when tag in ~w(pre listing xmp plaintext) ->
          block_defaults(inherited_font_size, 400, inherited_font_size)
          |> Map.put(:white_space, :pre)
          |> Map.put(:font_families, ["DejaVu Sans Mono"])
          |> Map.put(:_margin_before_em, 1.0)
          |> Map.put(:_margin_after_em, 1.0)

        "p" ->
          inherited_font_size
          |> block_defaults(400, inherited_font_size)
          |> Map.put(:_margin_before_em, 1.0)
          |> Map.put(:_margin_after_em, 1.0)

        "h1" ->
          block_defaults(inherited_font_size * 2, 700, 0.0)
          |> Map.put(:_margin_before_em, 0.67)
          |> Map.put(:_margin_after_em, 0.67)

        "h2" ->
          block_defaults(inherited_font_size * 1.5, 700, 0.0)
          |> Map.put(:_margin_before_em, 0.83)
          |> Map.put(:_margin_after_em, 0.83)

        "h3" ->
          block_defaults(inherited_font_size * 1.17, 700, 0.0)
          |> Map.put(:_margin_before_em, 1)
          |> Map.put(:_margin_after_em, 1)

        "h4" ->
          block_defaults(inherited_font_size * 1, 700, 0.0)
          |> Map.put(:_margin_before_em, 1.33)
          |> Map.put(:_margin_after_em, 1.33)

        "h5" ->
          block_defaults(inherited_font_size * 0.83, 700, 0.0)
          |> Map.put(:_margin_before_em, 1.67)
          |> Map.put(:_margin_after_em, 1.67)

        "h6" ->
          block_defaults(inherited_font_size * 0.67, 700, 0.0)
          |> Map.put(:_margin_before_em, 2.33)
          |> Map.put(:_margin_after_em, 2.33)

        tag when tag in ~w(ul ol menu dir) ->
          depth = Enum.count(ancestors, &(&1.tag in ~w(ul ol menu dir)))

          marker =
            HtmlValidator.html_list_marker_type(tag, attributes) ||
              if(tag == "ol",
                do: :decimal,
                else: Enum.at([:disc, :circle, :square], min(depth, 2))
              )

          defaults = list_defaults(marker, inherited_font_size)

          if depth == 0 do
            defaults
          else
            defaults
            |> Map.put(:margin, @zero_edges)
            |> Map.put(:margin_after, 0.0)
            |> Map.delete(:_margin_before_em)
            |> Map.delete(:_margin_after_em)
          end

        "li" ->
          defaults = list_item_defaults(inherited_font_size)

          case HtmlValidator.html_list_marker_type(tag, attributes) do
            nil -> defaults
            marker -> Map.put(defaults, :list_marker_type, marker)
          end

        "table" ->
          table_defaults(inherited_font_size)

        "caption" ->
          table_caption_defaults(inherited_font_size)

        "colgroup" ->
          table_column_defaults(:group, node._table_spans.span)

        "col" ->
          table_column_defaults(:column, node._table_spans.span)

        "thead" ->
          table_row_group_defaults(:head)

        "tbody" ->
          table_row_group_defaults(:body)

        "tfoot" ->
          table_row_group_defaults(:foot)

        "tr" ->
          table_row_defaults()

        "th" ->
          table_cell_defaults(:header, node._table_spans, inherited_font_size)

        "td" ->
          table_cell_defaults(:data, node._table_spans, inherited_font_size)

        tag when tag in ["strong", "b"] ->
          %{
            display: :inline,
            font_weight: CssValueValidator.bolder_weight(inherited_style.font_weight)
          }

        "em" ->
          %{display: :inline, font_style: :italic}

        "i" ->
          %{display: :inline, font_style: :italic}

        tag when tag in ["u", "ins"] ->
          %{display: :inline, text_decoration_line: [:underline]}

        tag when tag in ["s", "del", "strike"] ->
          %{display: :inline, text_decoration_line: [:line_through]}

        "mark" ->
          %{display: :inline, background_color: {1, 1, 0}, color: {0, 0, 0}}

        tag when tag in ~w(cite dfn var) ->
          %{display: :inline, font_style: :italic}

        tag when tag in ~w(code samp kbd tt) ->
          %{display: :inline, font_families: ["DejaVu Sans Mono"]}

        "big" ->
          %{display: :inline, font_size: inherited_font_size * 1.2}

        "small" ->
          %{display: :inline, font_size: inherited_font_size / 1.2}

        tag when tag in ["sub", "sup"] ->
          %{
            display: :inline,
            font_size: inherited_font_size / 1.2,
            vertical_align: if(tag == "sub", do: :sub, else: :super)
          }

        "q" ->
          %{display: :inline, _quote_shaping: true}

        tag when tag in ~w(abbr acronym) ->
          if Map.has_key?(attributes, "title"),
            do: %{
              display: :inline,
              text_decoration_line: [:underline],
              text_decoration_style: :dotted
            },
            else: %{display: :inline}

        tag when tag in ~w(span font blink keygen data time noscript label) ->
          %{display: :inline}

        "a" ->
          link_defaults(
            attributes,
            opts,
            Map.has_key?(rules, :source_budget),
            :maps.get(:_body_link_color, inherited_style, nil)
          )

        "nobr" ->
          %{display: :inline, white_space: :nowrap}

        "wbr" ->
          if Enum.any?(ancestors, &(&1.tag == "nobr")),
            do: %{display: :soft_break, white_space: :normal},
            else: %{display: :soft_break}

        "br" ->
          %{display: :line_break}

        "hr" ->
          with {:ok, hints} <- HtmlValidator.horizontal_rule_hints(attributes),
               {:ok, gray} <- HtmlValidator.parse_css_color("gray", nil) do
            block_defaults(inherited_font_size, 400, 0.0)
            |> Map.merge(%{
              color: gray,
              border_styles: CssValueValidator.edges(:inset),
              border_widths: @cell_padding_edges,
              margin: %{top: 0.0, right: :auto, bottom: 0.0, left: :auto},
              _margin_before_em: {:css_layout_em, 0.5},
              _margin_after_em: {:css_layout_em, 0.5},
              overflow: :hidden
            })
            |> Map.merge(hints)
          end

        "picture" ->
          %{display: :inline}

        tag when tag in ["source", "area"] ->
          %{display: :none}

        tag when tag in ["object", "embed"] ->
          with {:ok, hints} <-
                 HtmlValidator.html_dimension_hints(
                   attributes,
                   [{"width", :width}, {"height", :height}],
                   tag
                 ) do
            block_defaults(inherited_font_size, 400, 0.0)
            |> Map.put(:display, :inline)
            |> Map.merge(hints)
          end

        "iframe" ->
          with {:ok, hints} <- HtmlValidator.iframe_hints(attributes) do
            block_defaults(inherited_font_size, 400, 0.0)
            |> Map.merge(%{
              display: :inline_block,
              width: 225.0,
              height: 112.5,
              overflow: :hidden,
              margin: @zero_edges,
              padding: @zero_edges,
              border_widths: @control_padding_edges,
              border_styles: CssValueValidator.edges(:inset)
            })
            |> Map.merge(hints)
          end

        "img" ->
          if Map.has_key?(rules, :source_budget) or popover_state != :none do
            image_box_defaults(attributes, inherited_font_size)
          else
            image_defaults(node, ancestors, opts, inherited_font_size)
          end

        "input" ->
          input_attributes =
            NativeElixirPdfUtilities.Validators.HtmlFormValidator.initial_control_attributes(node)

          if HtmlValidator.input_type(Map.get(input_attributes, "type", "text")) == "image" do
            with {:ok, defaults} <-
                   if(Map.has_key?(rules, :source_budget) or popover_state != :none,
                     do: image_box_defaults(input_attributes, inherited_font_size),
                     else:
                       image_defaults(
                         %{node | attributes: input_attributes},
                         ancestors,
                         opts,
                         inherited_font_size
                       )
                   ) do
              {:ok, Map.put(defaults, :_image_input_state, node._initial_form_state)}
            end
          else
            form_control_defaults(
              HtmlValidator.input_type(Map.get(input_attributes, "type", "text")),
              inherited_font_size
            )
            |> then(fn defaults ->
              defaults =
                if Map.has_key?(node._initial_form_state, :temporal),
                  do:
                    defaults
                    |> Map.put(:_temporal_state, node._initial_form_state.temporal)
                    |> Map.put(:_temporal_disabled, node._initial_form_state.disabled)
                    |> Map.put(
                      :background_color,
                      if(node._initial_form_state.disabled,
                        do: {239 / 255, 239 / 255, 239 / 255, 0.3},
                        else: {1.0, 1.0, 1.0}
                      )
                    )
                    |> Map.put(
                      :color,
                      if(node._initial_form_state.disabled,
                        do: {84 / 255, 84 / 255, 84 / 255},
                        else: {0.0, 0.0, 0.0}
                      )
                    ),
                  else: defaults

              defaults =
                if Map.has_key?(node._initial_form_state, :files) and
                     node._initial_form_state.disabled,
                   do: Map.put(defaults, :color, {84 / 255, 84 / 255, 84 / 255}),
                   else: defaults

              defaults =
                if Map.has_key?(node._initial_form_state, :color_input) do
                  Map.merge(defaults, %{
                    _color_state: node._initial_form_state.color_input,
                    _color_disabled: node._initial_form_state.disabled,
                    background_color:
                      if(node._initial_form_state.disabled,
                        do: {239 / 255, 239 / 255, 239 / 255, 0.3},
                        else: {239 / 255, 239 / 255, 239 / 255}
                      )
                  })
                else
                  defaults
                end

              defaults =
                if Map.has_key?(node._initial_form_state, :range),
                  do:
                    defaults
                    |> Map.put(:_range_state, node._initial_form_state.range)
                    |> Map.put(:_range_disabled, node._initial_form_state.disabled)
                    |> Map.put(
                      :height,
                      if(:maps.get(:datalist, node._initial_form_state, nil),
                        do: 16.5,
                        else: 12.0
                      )
                    )
                    |> Map.put(
                      :color,
                      if(node._initial_form_state.disabled,
                        do: {197 / 255, 197 / 255, 197 / 255},
                        else: {16 / 255, 16 / 255, 16 / 255}
                      )
                    ),
                  else: defaults

              case :maps.get(:number, node._initial_form_state, nil) do
                nil ->
                  defaults

                number ->
                  Map.merge(defaults, %{
                    width: {:control_columns, number.columns},
                    _control_column_count: number.columns,
                    _number_state: number,
                    white_space: :pre,
                    overflow: :hidden
                  })
              end
              |> then(fn defaults ->
                defaults =
                  if Map.has_key?(node._initial_form_state, :number) and
                       node._initial_form_state.disabled do
                    color = {118 / 255, 118 / 255, 118 / 255, 0.3}

                    defaults
                    |> Map.put(:border_color, color)
                    |> Map.put(:border_colors, CssValueValidator.edges(color))
                  else
                    defaults
                  end

                case :maps.get(:size, node._initial_form_state, nil) do
                  nil ->
                    defaults

                  size ->
                    Map.merge(defaults, %{
                      width: {:control_columns, size},
                      _control_column_count: size,
                      white_space: :pre,
                      overflow: :hidden
                    })
                end
              end)
            end)
          end

        "select" ->
          selection = node._initial_form_state.selection

          form_control_defaults("select", inherited_font_size)
          |> Map.merge(%{
            width: :auto,
            height: :auto,
            box_sizing: :border_box,
            border_radius: if(selection.listbox, do: 1.5, else: 0.0),
            border_color: {118 / 255, 118 / 255, 118 / 255},
            border_colors: CssValueValidator.edges({118 / 255, 118 / 255, 118 / 255}),
            white_space: :pre,
            padding: @zero_edges,
            # Chromium's pinned Linux sheet gives popup selects ButtonFace.
            # The native unstyled theme supplies its own field background.
            background_color:
              if(selection.listbox,
                do: {1.0, 1.0, 1.0},
                else: {239 / 255, 239 / 255, 239 / 255}
              ),
            overflow: :hidden,
            color:
              if(node._initial_form_state.disabled,
                do: {128 / 255, 128 / 255, 128 / 255},
                else: {0, 0, 0}
              ),
            _select_state: selection,
            form_kind: if(selection.listbox, do: :listbox, else: :select),
            vertical_align: if(selection.listbox, do: :text_bottom, else: :baseline)
          })

        "option" ->
          block_defaults(inherited_font_size, 400, 0.0)
          |> Map.merge(%{
            _initial_option_id: node._selector_id,
            _native_select_option:
              NativeElixirPdfUtilities.Validators.HtmlFormValidator.native_select_option?(
                ancestors
              ),
            white_space: :pre,
            padding:
              CssValueValidator.edges(
                0.0,
                1.5,
                0.75,
                if(List.first(ancestors).tag == "optgroup", do: 15.0, else: 1.5)
              ),
            min_height: {:css_layout_em, 1.2},
            background_color:
              if(node._initial_selected, do: {206 / 255, 206 / 255, 206 / 255}, else: nil)
          })
          |> then(fn style ->
            if node._initial_option_disabled or
                 Enum.any?(ancestors, &(get_in(&1, [:_initial_form_state, :disabled]) == true)),
               do: Map.put(style, :color, {128 / 255, 128 / 255, 128 / 255}),
               else:
                 if(node._initial_selected,
                   do: Map.put(style, :color, {16 / 255, 16 / 255, 16 / 255}),
                   else: style
                 )
          end)

        "optgroup" ->
          block_defaults(inherited_font_size, 700, 0.0)

        "textarea" ->
          form_control_defaults("textarea", inherited_font_size)
          |> Map.merge(%{
            width: {:control_columns, node._initial_form_state.cols},
            height: {:control_rows, node._initial_form_state.rows},
            _control_column_count: node._initial_form_state.cols,
            _control_row_count: node._initial_form_state.rows,
            white_space: if(node._initial_form_state.wrap == :off, do: :pre, else: :pre_wrap),
            overflow_wrap:
              if(node._initial_form_state.wrap == :off, do: :normal, else: :break_word),
            overflow: :auto
          })

        "button" ->
          if :maps.get(:_base_select, inherited_style, false),
            do: %{display: :contents},
            else: form_control_defaults(:button, inherited_font_size)

        tag when tag in ~w(progress meter) ->
          %{
            display: :inline_block,
            width: {:gauge_em, if(tag == "progress", do: 10, else: 5)},
            height: {:gauge_em, 1},
            vertical_align: {:gauge_em, -0.2},
            appearance: :auto,
            _gauge: Map.fetch!(node, :_initial_gauge_state)
          }

        _ ->
          %{display: :inline}
      end

    defaults =
      cond do
        :maps.get(:namespace, node, nil) == :mathml ->
          block_defaults(inherited_font_size, 400, 0.0)
          |> Map.merge(MathLayoutValidator.defaults(node, inherited_style))
          |> Map.merge(
            MathLayoutValidator.schema_child_defaults(node, inherited_style, ancestors)
          )

        :maps.get(:namespace, node, nil) == :svg ->
          Map.merge(SvgStyleValidator.defaults(inherited_style), %{
            display: :inline,
            overflow: if(tag in ~w(svg symbol marker), do: :hidden, else: :visible)
          })

        true ->
          defaults
      end

    defaults =
      case defaults do
        {:ok, defaults} -> defaults
        defaults -> defaults
      end

    defaults =
      if popover_state == :none or not is_map(defaults) do
        defaults
      else
        defaults
        |> Map.drop([:_margin_before_em, :_margin_after_em, :_dialog_default_padding])
        |> NativeElixirPdfUtilities.Validators.HtmlFormValidator.prepare_popover_defaults(
          HtmlValidator.html_popover_defaults(attributes, tag, inherited_font_size)
        )
        |> Map.put(:_popover_state, popover_state)
      end

    defaults =
      if is_map(defaults) and tag in ~w(input textarea select button) do
        Map.update!(defaults, :display, fn display ->
          NativeElixirPdfUtilities.Validators.HtmlFormValidator.initial_control_display(
            node,
            display,
            ancestors
          )
        end)
      else
        defaults
      end

    defaults =
      with defaults when is_map(defaults) <- defaults,
           {:ok, hints} <- HtmlTableValidator.presentation_hints(node, ancestors, inherited_style) do
        defaults
        |> Map.merge(hints)
        |> Map.merge(
          NativeElixirPdfUtilities.Validators.HtmlLegacyMarkupValidator.presentation_hints(
            node,
            case ResourceContext.current() do
              %{depth: depth} when depth > 0 ->
                Map.get(defaults, :margin, CssValueValidator.edges(6.0))

              _ ->
                CssValueValidator.edges(6.0)
            end
          )
        )
        |> Map.merge(NativeElixirPdfUtilities.Validators.HtmlVisibilityValidator.defaults(node))
        |> Map.merge(
          NativeElixirPdfUtilities.Validators.HtmlSelectorStateValidator.direction_defaults(
            node,
            ancestors
          )
        )
      end

    case defaults do
      defaults when is_map(defaults) ->
        defaults =
          defaults
          |> Map.merge(MathLayoutValidator.child_selection_defaults(node, ancestors))
          |> Map.merge(
            NativeElixirPdfUtilities.Validators.CssInitialLetterValidator.language_defaults(node)
          )
          |> NativeElixirPdfUtilities.Validators.CssWhiteSpaceValidator.expand_legacy()

        defaults =
          if :maps.get(:font_weight, defaults, nil) == 400 and
               tag not in ["input", "select", "textarea", "button", "option", "b", "strong"] do
            Map.delete(defaults, :font_weight)
          else
            defaults
          end

        style =
          inherited_style
          |> reuse_inherited_text_style(rules)
          |> Map.merge(defaults)
          |> Map.merge(%{
            _cascade_inherited: inherited_style,
            _inherited_font:
              Map.take(inherited_style, [
                :font_families,
                :font_size,
                :font_style,
                :font_weight,
                :font_face,
                :line_height,
                :_font_family_scope
              ]),
            orphans: :maps.get(:orphans, inherited_style, 2),
            widows: :maps.get(:widows, inherited_style, 2),
            _inherited_orphans: :maps.get(:orphans, inherited_style, 2),
            _inherited_widows: :maps.get(:widows, inherited_style, 2),
            _inherited_quotes: :maps.get(:quotes, inherited_style, :auto),
            _inherited_color: Map.fetch!(inherited_style, :color),
            _inherited_caption_side: :maps.get(:caption_side, inherited_style, :top),
            _inherited_css_transform: :maps.get(:css_transform, inherited_style, :none),
            _inherited_css_transform_metrics:
              NativeElixirPdfUtilities.Validators.CssTransformValidator.inherited_metric_style(
                inherited_style,
                "transform"
              ),
            _inherited_transform_origin_metrics:
              NativeElixirPdfUtilities.Validators.CssTransformValidator.inherited_metric_style(
                inherited_style,
                "transform-origin"
              ),
            _inherited_transform_origin:
              Map.get(inherited_style, :transform_origin, {{:percent, 0.5}, {:percent, 0.5}}),
            _root_element: tag in ["html", "body"] and ancestors == []
          })

        style =
          Map.put(
            style,
            :_ua_font,
            Map.take(style, [
              :font_families,
              :font_size,
              :font_style,
              :font_weight,
              :_font_family_scope
            ])
          )

        style =
          if :maps.get(:_svg_prepare, style, false),
            do: Map.put(style, :_svg_element, :maps.get(:namespace, node, nil) == :svg),
            else: style

        style =
          if Map.has_key?(node, :_html_inert),
            do: Map.drop(style, [:link_url, :link_destination]),
            else: style

        style =
          case Map.fetch(node, :_heading_level) do
            {:ok, level} -> Map.put(style, :heading_level, level)
            :error -> style
          end

        target =
          if Map.has_key?(rules, :source_budget),
            do: nil,
            else: HtmlLinkValidator.target(node, Keyword.fetch!(opts, :__link_context__))

        style =
          if target == nil,
            do: style,
            else:
              Map.merge(style, %{
                html_target: target,
                html_target_source:
                  Map.get(
                    node.attributes,
                    "id",
                    Map.get(node.attributes, "name", "HTML fragment target")
                  )
              })

        style =
          if tag == "select",
            do: Map.put(style, :_select_inherited_style, inherited_style),
            else: style

        style =
          case node do
            %{_initial_form_state: %{disabled: true}} -> Map.put(style, :_control_disabled, true)
            _ -> style
          end

        style = HtmlValidator.prepare_html_list_counter(tag, attributes, style)

        authored =
          if(:maps.get(:_default_disclosure_summary, node, false),
            do: apply_author_styles(style, node, ancestors, rules, nil, []),
            else: apply_author_styles(style, node, ancestors, rules)
          )

        authored =
          with {:ok, style} <- authored,
               style =
                 NativeElixirPdfUtilities.Validators.CssDisplayValidator.element_display(
                   style,
                   node,
                   ancestors
                 ),
               {:ok, style} <- HtmlTableValidator.prepare_presentation_style(node, style),
               do:
                 {:ok,
                  NativeElixirPdfUtilities.Validators.HtmlVisibilityValidator.prepare_style(style)}

        authored =
          with {:ok, style} <- authored do
            {:ok,
             if(Map.has_key?(rules, :source_budget),
               do: style,
               else:
                 NativeElixirPdfUtilities.Validators.TemplateRendererContextValidator.prepare_source_completion_style(
                   node,
                   style
                 )
             )}
          end

        authored =
          case authored do
            {:ok, %{_popover_state: _, display: display} = style}
            when display != :none and tag in ["img", "input"] and
                   not is_map_key(rules, :source_budget) ->
              if tag == "img" or Map.has_key?(style, :_image_input_state) do
                with {:ok, image_defaults} <-
                       image_defaults(node, ancestors, opts, inherited_font_size) do
                  style = Map.merge(image_defaults, style)

                  {:ok, style}
                end
              else
                authored
              end

            _ ->
              authored
          end

        authored =
          case authored do
            {:ok, %{display: display} = style}
            when tag == "img" and display != :none and not is_map_key(rules, :source_budget) ->
              model =
                NativeElixirPdfUtilities.Validators.ImageMapValidator.associate(
                  node,
                  Map.fetch!(rules, :image_maps)
                )

              {:ok, if(model == nil, do: style, else: Map.put(style, :_image_map, model))}

            _ ->
              authored
          end

        result =
          if Map.has_key?(rules, :source_budget),
            do: authored,
            else:
              finalize_element_style(tag, authored, Keyword.fetch!(opts, :__image_budget__), opts)

        result =
          with {:ok, style} <- result do
            style =
              if tag == "noembed" and not Map.has_key?(rules, :source_budget),
                do:
                  NativeElixirPdfUtilities.Validators.TemplateRendererContextValidator.prepare_source_completion_style(
                    node,
                    style
                  ),
                else: style

            {:ok,
             NativeElixirPdfUtilities.Validators.HtmlVisibilityValidator.prepare_style(style)}
          end

        result =
          case result do
            {:ok, style} ->
              if not Map.has_key?(rules, :source_budget) and
                   (tag == "fieldset" or :maps.get(:_fieldset_precision, style, false)) do
                # LayoutNG's used line heights retain fixed 1/64 CSS-pixel precision.
                height = Float.floor(style.line_height / 0.75 * 64) / 64 * 0.75

                {:ok,
                 style |> Map.put(:line_height, height) |> Map.put(:_fieldset_precision, true)}
              else
                result
              end

            _ ->
              result
          end

        result =
          case {tag, ancestors, result} do
            {tag, [], {:ok, style}} when tag in ["html", "body"] ->
              {:ok,
               style
               |> Map.put(:_root_font_size, Map.fetch!(style, :font_size))
               |> Map.put(:_root_font_face, :maps.get(:font_face, style, nil))
               |> Map.put(:_root_line_height, Map.fetch!(style, :line_height))}

            _ ->
              result
          end

        result =
          with {:ok, style} <- result,
               do: {:ok, HtmlValidator.prepare_list_owner(node, style, inherited_style)}

        case result do
          {:ok, style} ->
            with :ok <-
                   if(Map.has_key?(rules, :source_budget),
                     do: :ok,
                     else:
                       NativeElixirPdfUtilities.Validators.TemplateRendererContextValidator.observe(
                         node,
                         style
                       )
                   ),
                 do: result

          _ ->
            result
        end

      {:error, {_reason, _diagnostic}} = error ->
        error
    end
  end

  defp finalize_element_style(tag, result, image_budget, opts) do
    result =
      case result do
        {:ok, style} ->
          {:ok,
           style
           |> Map.delete(:_popover_state)
           |> NativeElixirPdfUtilities.Validators.HtmlFormValidator.resolve_popover_dimensions()}

        error ->
          error
      end

    paint_tag =
      case result do
        {:ok, style} -> if(Map.has_key?(style, :_image_input_state), do: "img", else: tag)
        _ -> tag
      end

    case {paint_tag, result} do
      {tag, {:ok, style}} when tag in ~w(progress meter) ->
        style =
          Enum.reduce([:width, :height, :vertical_align], style, fn property, style ->
            case Map.get(style, property) do
              {:gauge_em, factor} -> Map.put(style, property, factor * style.font_size)
              _ -> style
            end
          end)

        style =
          if style.display == :inline, do: Map.put(style, :display, :inline_block), else: style

        finalize_background_image_style(
          NativeElixirPdfUtilities.Validators.HtmlGaugeValidator.prepare_style(style),
          opts,
          image_budget
        )

      {tag, {:ok, style}}
      when tag in ~w(input textarea) and style.form_kind != :hidden ->
        dimensions =
          Enum.reduce_while([:width, :height], {:ok, style}, fn property, {:ok, style} ->
            dimension =
              case {Map.get(style, property), property} do
                {:auto, :width} when is_map_key(style, :_control_column_count) ->
                  {:control_columns, style._control_column_count}

                {:auto, :height} when is_map_key(style, :_control_row_count) ->
                  {:control_rows, style._control_row_count}

                {value, _} ->
                  value
              end

            extent =
              case dimension do
                {:control_columns, count} ->
                  initial_control_width(style, count)

                {:control_rows, count} ->
                  Float.floor(style.line_height / 0.75 * 64) / 64 * 0.75 * count

                _ ->
                  nil
              end

            if is_nil(extent) do
              {:cont, {:ok, style}}
            else
              extent =
                if :maps.get(:box_sizing, style, :content_box) == :border_box,
                  do:
                    extent +
                      if(property == :width,
                        do:
                          style.padding.left + style.padding.right + style.border_widths.left +
                            style.border_widths.right,
                        else:
                          style.padding.top + style.padding.bottom + style.border_widths.top +
                            style.border_widths.bottom
                      ),
                  else: extent

              case NativeElixirPdfUtilities.Validators.HtmlFormValidator.validate_initial_control_dimension(
                     extent,
                     property
                   ) do
                {:ok, extent} -> {:cont, {:ok, Map.put(style, property, extent)}}
                error -> {:halt, error}
              end
            end
          end)

        with {:ok, dimensions} <- dimensions,
             do:
               finalize_background_image_style(
                 Map.drop(dimensions, [:_control_column_count, :_control_row_count]),
                 opts,
                 image_budget
               )

      {"input", {:ok, %{form_kind: :hidden} = style}} ->
        # HTML's UA !important rule wins over author display declarations.
        {:ok, style |> Map.put(:display, :none) |> Map.delete(:_popover_state)}

      {"source", {:ok, style}} ->
        {:ok, style |> Map.put(:display, :none) |> Map.delete(:background_image_source)}

      {"fieldset", {:ok, style}} ->
        # HTML gives the fieldset an outer formatting context, and routes the
        # computed flex/grid display to its anonymous content box.
        display = style.display

        used_display =
          case display do
            :none ->
              :none

            value when value in [:inline, :inline_block, :inline_flex, :inline_grid] ->
              :inline_block

            _ ->
              :block
          end

        content_display =
          case display do
            value when value in [:flex, :inline_flex] -> :flex
            value when value in [:grid, :inline_grid] -> :grid
            _ -> :block
          end

        style =
          style
          |> Map.put(:display, used_display)
          |> Map.put(:_fieldset_content_display, content_display)

        finalize_background_image_style(style, opts, image_budget)

      {tag, {:ok, style}} when tag in ["br", "wbr"] ->
        {:ok, HtmlLineBreakValidator.element_style(tag, style)}

      {"noembed", {:ok, style}} ->
        {:ok, HtmlValidator.noembed_render_style(style)}

      {"img", {:ok, %{display: :none} = style}} ->
        {:ok, style}

      {"img", {:ok, style}} ->
        with {:ok, style} <-
               finalize_image_style(
                 style
                 |> Map.put(
                   :image_display,
                   if(style.display in [:inline, :inline_block], do: :inline, else: :block)
                 )
                 |> Map.put(:display, :image),
                 image_budget,
                 opts
               ) do
          finalize_background_image_style(style, opts, image_budget)
        end

      {"select", {:ok, style}} ->
        # Native menu lists reserve internal inline space in addition to CSS padding.
        # Chromium's default theme uses 4px at the start and 16px for the arrow.
        padding = style.padding

        style =
          if style.form_kind == :select and :maps.get(:appearance, style, :auto) != :none,
            do: %{
              style
              | padding: %{padding | left: padding.left + 3.0, right: padding.right + 12.0}
            },
            else: style

        finalize_background_image_style(style, opts, image_budget)

      {_tag, {:ok, style}} ->
        finalize_background_image_style(style, opts, image_budget)

      {_tag, result} ->
        result
    end
  end

  defp finalize_image_style(style, image_budget, opts) do
    result =
      case {:maps.get(:display, style, nil), :maps.get(:image, style, nil),
            :maps.get(:svg_image, style, nil)} do
        {:image, nil, svg} when is_binary(svg) ->
          with {:ok, image} <-
                 rasterize_svg_image(
                   svg,
                   svg_raster_options(style),
                   image_budget,
                   Keyword.put(
                     opts,
                     :__image_parameters__,
                     Map.merge(
                       Map.get(style, :link_parameters, %{}),
                       Map.get(style, :_svg_link_parameters, %{})
                     )
                   ),
                   Limits.get(:svg_raster_scale)
                 ),
               {:ok, image} <-
                 NativeElixirPdfUtilities.Validators.ResponsiveImageValidator.correct_natural_dimensions(
                   image,
                   Map.fetch!(style, :_image_selection)
                 ) do
            {:ok, style |> Map.put(:image, image) |> Map.delete(:svg_image)}
          else
            {:error, {reason, diagnostic}} ->
              {:error,
               {reason, Diagnostics.with_context(diagnostic, source: style._image_selection.url)}}
          end

        _ ->
          {:ok, Map.delete(style, :svg_image)}
      end

    with {:ok, style} <- result,
         do: NativeElixirPdfUtilities.Validators.CssImageValueValidator.apply_style(style, opts)
  end

  defp finalize_background_image_style(style, opts, image_budget, loader \\ &load_paint_image/4) do
    opts =
      if is_map_key(style, :link_parameters),
        do: Keyword.put(opts, :__image_parameters__, style.link_parameters),
        else: opts

    style =
      style
      |> Map.put_new(:background_position, {{:percent, 0.0}, {:percent, 0.0}})
      |> Map.put_new(:background_repeat, :repeat)
      |> Map.put_new(:background_size, {:auto, :auto})

    style =
      if :maps.get(:display, style, nil) == :none,
        do:
          Map.drop(style, [
            :background_image_source,
            :list_style_image_source,
            :shape_image_source
          ]),
        else: style

    case style do
      style
      when not is_map_key(style, :background_image_source) and
             not is_map_key(style, :list_style_image_source) and
             not is_map_key(style, :shape_image_source) and
             not is_map_key(style, :background_images) and
             not is_map_key(style, :border_image_source) and
             not is_map_key(style, :image_orientation) and
             not is_map_key(style, :image_resolution) and
             not is_map_key(style, :image_rendering) ->
        {:ok, style}

      _ ->
        result =
          case style do
            style
            when (not is_map_key(style, :background_image_source) or
                    :erlang.map_get(:background_image_source, style) == nil) and
                   (not is_map_key(style, :list_style_image_source) or
                      :erlang.map_get(:list_style_image_source, style) == nil) and
                   (not is_map_key(style, :shape_image_source) or
                      :erlang.map_get(:shape_image_source, style) == nil) ->
              {:ok, style}

            _ ->
              Enum.reduce_while(
                [
                  {:background_image, :background_image_source},
                  {:list_style_image, :list_style_image_source},
                  {:shape_image, :shape_image_source}
                ],
                {:ok, style},
                fn {property, source_property}, {:ok, style} ->
                  case Map.get(style, source_property) do
                    nil ->
                      {:cont, {:ok, style}}

                    source ->
                      kind =
                        if property in [:list_style_image, :shape_image],
                          do: :image,
                          else: property

                      result = loader.(source, opts, kind, image_budget)

                      case result do
                        {:ok, image} ->
                          {:cont,
                           {:ok, style |> Map.put(property, image) |> Map.delete(source_property)}}

                        {:error, _} = error ->
                          {:halt, error}
                      end
                  end
                end
              )
          end

        result =
          with {:ok, style} <- result do
            case style do
              %{background_images: images} ->
                if Map.get(style, :display) == :none do
                  {:ok, Map.put(style, :background_images, List.duplicate(nil, length(images)))}
                else
                  Enum.reduce_while(images, {:ok, []}, fn value, {:ok, loaded} ->
                    case NativeElixirPdfUtilities.HtmlToPdf.CssImageValue.load(
                           value,
                           opts,
                           fn source ->
                             loader.(source, opts, :background_image, image_budget)
                           end
                         ) do
                      {:ok, value} -> {:cont, {:ok, [value | loaded]}}
                      error -> {:halt, error}
                    end
                  end)
                  |> case do
                    {:ok, images} ->
                      {:ok, Map.put(style, :background_images, Enum.reverse(images))}

                    error ->
                      error
                  end
                end

              _ ->
                {:ok, style}
            end
          end

        result =
          with {:ok, style} <- result do
            case Map.get(style, :border_image_source) do
              nil ->
                {:ok, style}

              source ->
                with {:ok, image} <-
                       if(Map.get(style, :display) == :none,
                         do: {:ok, nil},
                         else:
                           NativeElixirPdfUtilities.HtmlToPdf.CssImageValue.load(
                             source,
                             opts,
                             fn reference ->
                               loader.(reference, opts, :background_image, image_budget)
                             end
                           )
                       ),
                     do: {:ok, Map.put(style, :border_image_source, image)}
            end
          end

        with {:ok, style} <- result,
             do:
               NativeElixirPdfUtilities.Validators.CssImageValueValidator.apply_style(style, opts)
    end
    |> case do
      {:ok, style} ->
        NativeElixirPdfUtilities.Validators.CssMaskValidator.load(style, opts, fn source ->
          load_paint_image(source, opts, :background_image, image_budget)
        end)

      error ->
        error
    end
  end

  defp load_paint_image(source, opts, kind, image_budget) do
    case source do
      {:element, id} -> load_element_image(id, opts, kind, image_budget)
      _ -> load_paint_image_source(source, opts, kind, image_budget)
    end
  end

  defp load_element_image(id, opts, kind, image_budget) do
    cache = Keyword.fetch!(opts, :__render_cache__)
    context = ResourceContext.current()
    owner = if context == nil, do: cache, else: context.tree_scope_id

    sources =
      RenderCache.fetch(cache, {:css_element_image_sources, owner}, fn ->
        nodes = RenderCache.fetch(cache, {:css_element_image_nodes, owner}, fn -> [] end)
        css_element_sources(nodes, %{})
      end)

    case Map.get(sources, id) do
      source when is_binary(source) ->
        load_paint_image(source, opts, kind, image_budget)

      _ ->
        Diagnostics.error(
          :style,
          :invalid_document,
          "CSS element() requires a same-document img with a static src",
          source: "#" <> id
        )
    end
  end

  defp load_paint_image_source(source, opts, kind, image_budget) do
    case load_image_style(source, opts, kind) do
      {:ok, %{image: image}} ->
        {:ok, image}

      {:ok, %{svg_image: svg} = selected} ->
        parameters =
          Map.merge(
            Keyword.get(opts, :__image_parameters__, %{}),
            Map.get(selected, :_svg_link_parameters, %{})
          )

        rasterize_svg_image(
          svg,
          [],
          image_budget,
          Keyword.put(opts, :__image_parameters__, parameters),
          Limits.get(:svg_raster_scale)
        )

      :error ->
        Diagnostics.error(
          :style,
          :invalid_document,
          "CSS paint image could not be decoded; supply a supported PNG, JPEG or static SVG",
          module: __MODULE__,
          operation: :load_paint_image,
          source: source
        )

      error ->
        error
    end
  end

  defp css_element_sources(nodes, result) do
    Enum.reduce(nodes, result, fn
      %{type: :element, tag: tag, attributes: attrs, children: children}, result ->
        result =
          case attrs do
            %{"id" => id} ->
              source =
                if tag == "img" and not Map.has_key?(attrs, "srcset"), do: Map.get(attrs, "src")

              Map.put_new(result, id, source)

            _ ->
              result
          end

        if tag in ~w(template picture), do: result, else: css_element_sources(children, result)

      _, result ->
        result
    end)
  end

  defp put_line_height(style) do
    case :maps.get(:line_height_multiplier, style, nil) do
      multiplier when is_number(multiplier) ->
        style
        |> Map.put(:line_height, Map.fetch!(style, :font_size) * multiplier)
        |> Map.delete(:line_height_explicit)

      _ ->
        case :maps.get(:line_height_normal, style, false) do
          true ->
            style
            |> Map.put(:line_height, normal_line_height(style))
            |> Map.delete(:line_height_explicit)

          false ->
            Map.delete(style, :line_height_explicit)
        end
    end
  end

  @doc "Returns the normal line height of an already validated embedded-font style in points."
  @spec normal_line_height(map()) :: number()
  def normal_line_height(style), do: HtmlValidator.normal_line_height(style)

  @doc "Builds an anonymous formatting box with inherited text and initial box properties."
  @spec anonymous_box_style(map(), atom()) :: map()
  def anonymous_box_style(parent, display) do
    block_defaults(:maps.get(:font_size, parent, 12.0), 400, 0.0)
    |> Map.merge(text_style(parent))
    |> Map.merge(%{
      display: display,
      border_widths: @zero_edges,
      border_color: Map.get(parent, :color, {0, 0, 0}),
      border_colors: CssValueValidator.edges(Map.get(parent, :color, {0, 0, 0})),
      vertical_align: :baseline
    })
  end

  # Ordinary child traversal already projects its parent's inheritable text
  # properties. Remove only the table context carried alongside that projection.
  # Source inspection passes full parent styles, and SVG adds its own state, so
  # those paths still need the complete projection.
  defp reuse_inherited_text_style(style, rules) do
    if Map.has_key?(rules, :source_budget) or :maps.get(:_svg_prepare, style, false),
      do: text_style(style),
      else: Map.drop(style, [:_table_vertical_align, :_table_border_colors])
  end

  defp text_style(style) do
    inherited =
      :maps.with(
        [
          :_math_text,
          :_body_link_color,
          :_quote_shaping,
          :_reading_source,
          :_bidi_contexts,
          :_text_language,
          :_hyphenation_dictionaries,
          :_fieldset_precision,
          :_table_atomic_context,
          :_form_owner,
          :_initial_option_id,
          :_text_decorations,
          :_custom_properties,
          :_font_registry,
          :_font_definitions,
          :_counter_styles,
          :_base_select,
          :_root_font_size,
          :_root_font_face,
          :_root_line_height,
          :_position_viewport,
          :_frameset_parent,
          :_html_list_owner,
          :_list_box_owner,
          :link_url,
          :link_destination
        ] ++ @inherited_css_fields,
        style
      )

    # Avoid scanning absent optional paint fields for each ordinary text node.
    # The cascade registry still supplies the inherited field policy above.
    inherited =
      case style do
        style
        when not is_map_key(style, :text_fill_color) and
               not is_map_key(style, :text_stroke_width) and
               not is_map_key(style, :text_stroke_color) and
               not is_map_key(style, :image_orientation) and
               not is_map_key(style, :image_resolution) and
               not is_map_key(style, :image_rendering) and
               not is_map_key(style, :color_scheme) and
               not is_map_key(style, :print_color_adjust) and
               not is_map_key(style, :forced_color_adjust) ->
          inherited

        _ ->
          Map.merge(inherited, Map.take(style, @paint_inherited_fields))
      end

    inherited =
      if :maps.get(:display, style, nil) in [:table_row_group, :table_row],
        do:
          Map.put(inherited, :_table_vertical_align, :maps.get(:vertical_align, style, :middle)),
        else: inherited

    inherited =
      if :maps.get(:display, style, nil) in [:table, :table_row_group, :table_row],
        do:
          Map.put(
            inherited,
            :_table_border_colors,
            Map.get(
              style,
              :border_colors,
              CssValueValidator.edges(Map.get(style, :color, {0, 0, 0}))
            )
          ),
        else: inherited

    inherited =
      if Map.has_key?(style, :_frameset),
        do: Map.put(inherited, :_frameset_parent, style._frameset),
        else: inherited

    inherited =
      if NativeElixirPdfUtilities.Validators.CssProjectionValidator.needs_group?(style),
        do: Map.put(inherited, :_css_3d_context, true),
        else: inherited

    if :maps.get(:_svg_prepare, style, false) do
      inherited
      |> Map.merge(SvgStyleValidator.inherit(style))
      |> Map.put(:_svg_inherited, SvgStyleValidator.parent_properties(style))
      |> Map.put(:_svg_prepare, true)
      |> Map.put(:_svg_measurement_only, :maps.get(:_svg_measurement_only, style, false))
      |> Map.put(:_svg_element, :maps.get(:_svg_element, style, false))
    else
      inherited
    end
  end

  defp block_defaults(font_size, font_weight, margin_bottom) do
    %{
      background_color: nil,
      background_image: nil,
      background_position: {{:percent, 0.0}, {:percent, 0.0}},
      background_repeat: :repeat,
      background_size: {:auto, :auto},
      break_inside: :auto,
      # CSS fragmentation's fixed initial values, inherited by block content.
      orphans: 2,
      widows: 2,
      border_color: :current_color,
      border_colors: @current_color_edges,
      border_radius: 0.0,
      border_styles: @none_edges,
      border_widths: @medium_border_edges,
      box_sizing: :content_box,
      display: :block,
      font_size: font_size,
      font_weight: font_weight,
      margin: CssValueValidator.edges(0.0, 0.0, margin_bottom, 0.0),
      margin_after: margin_bottom,
      padding: @zero_edges,
      position: :static,
      offsets: CssValueValidator.edges(:auto),
      z_index: :auto
    }
  end

  defp list_defaults(marker_type, font_size) do
    block_defaults(font_size, 400, font_size)
    |> Map.merge(%{
      _margin_before_em: 1.0,
      _margin_after_em: 1.0,
      display: :list,
      list_marker_type: marker_type,
      list_style_position: :outside,
      margin: CssValueValidator.edges(font_size, 0.0, font_size, 0.0),
      padding: CssValueValidator.edges(0.0, 0.0, 0.0, 30.0)
    })
  end

  defp list_source_children(children, node) do
    tail = for space <- List.wrap(node[:list_whitespace_end]), do: %{type: :text, text: space}

    Enum.flat_map(children, fn child ->
      case child[:list_whitespace_before] do
        nil -> [child]
        space -> [%{type: :text, text: space}, child]
      end
    end) ++ tail
  end

  defp inline_list_spacing(children, style) do
    if Enum.any?(children, fn child ->
         get_in(child, [:style, :display]) in [
           :inline,
           :inline_block,
           :inline_grid,
           :inline_flex,
           :inline_table,
           :contents
         ]
       end) do
      inherited = text_style(style)

      Enum.flat_map(children, fn child ->
        case Map.get(child, :list_whitespace_before) do
          nil -> [child]
          space -> [%{type: :text, text: space, style: inherited}, child]
        end
      end)
    else
      children
    end
  end

  defp list_item_defaults(font_size) do
    Map.put(block_defaults(font_size, 400, 0.0), :display, :list_item)
  end

  defp table_defaults(font_size) do
    block_defaults(font_size, 400, 0.0)
    |> Map.merge(%{
      display: :table,
      box_sizing: :border_box,
      border_collapse: :separate,
      border_spacing: {1.5, 1.5},
      margin: @zero_edges,
      padding: @zero_edges,
      table_layout: :auto
    })
  end

  defp table_caption_defaults(font_size) do
    block_defaults(font_size, 400, 0.0)
    |> Map.merge(%{
      display: :table_caption,
      text_align: :center
    })
  end

  defp table_row_group_defaults(section) do
    %{
      background_color: nil,
      border_color: :current_color,
      border_colors: @current_color_edges,
      border_radius: 0.0,
      border_styles: @none_edges,
      border_widths: @medium_border_edges,
      box_sizing: :content_box,
      display: :table_row_group,
      padding: @zero_edges,
      table_section: section,
      vertical_align: :middle
    }
  end

  defp table_row_defaults do
    %{
      background_color: nil,
      border_color: :current_color,
      border_colors: @current_color_edges,
      border_radius: 0.0,
      border_styles: @none_edges,
      border_widths: @medium_border_edges,
      box_sizing: :content_box,
      display: :table_row,
      padding: @zero_edges
    }
  end

  defp table_column_defaults(kind, span) do
    table_row_defaults()
    |> Map.take([
      :background_color,
      :border_color,
      :border_colors,
      :border_radius,
      :border_styles,
      :border_widths,
      :box_sizing
    ])
    |> Map.merge(%{
      display: if(kind == :group, do: :table_column_group, else: :table_column),
      span: span
    })
  end

  defp table_cell_defaults(kind, spans, font_size) do
    base = %{
      background_color: nil,
      border_color: :current_color,
      border_colors: @current_color_edges,
      border_radius: 0.0,
      border_styles: @none_edges,
      border_widths: @zero_edges,
      box_sizing: :content_box,
      colspan: 1,
      display: :table_cell,
      font_size: font_size,
      font_weight: 400,
      margin: @zero_edges,
      padding: @cell_padding_edges,
      rowspan: 1,
      vertical_align: :middle
    }

    cell = Map.merge(base, spans)

    case kind do
      :header -> Map.merge(cell, %{font_weight: 700, text_align: :center})
      :data -> cell
    end
  end

  defp link_defaults(attributes, opts, source?, body_link_color) do
    case Map.get(attributes, "href") do
      nil ->
        {:ok, %{display: :inline}}

      href ->
        defaults = %{
          display: :inline,
          color: body_link_color || {0, 0, 238 / 255},
          text_decoration_line: [:underline]
        }

        if source? do
          {:ok, defaults}
        else
          case Map.fetch!(Keyword.fetch!(opts, :__link_context__).links, href) do
            {:uri, url} -> {:ok, Map.put(defaults, :link_url, url)}
            destination -> {:ok, Map.put(defaults, :link_destination, destination)}
          end
        end
    end
  end

  defp image_defaults(node, ancestors, opts, font_size) do
    validator = NativeElixirPdfUtilities.Validators.ResponsiveImageValidator

    case validator.prepare_deferred(node, ancestors, opts) do
      {:ok, request, dimensions} ->
        {:ok,
         image_box_style(font_size)
         |> Map.merge(dimensions)
         |> Map.put(:_responsive_image, request)}

      :eager ->
        with {:ok, selected} <- validator.select(node, ancestors, opts),
             {:ok, image_style} <- selected_image_style(selected, opts) do
          {:ok,
           image_box_style(font_size) |> Map.merge(image_style) |> Map.merge(selected.dimensions)}
        end

      {:error, _} = error ->
        error
    end
  end

  @doc false
  @spec resolve_image(map(), number()) :: {:ok, map()} | {:error, {atom(), map()}}
  def resolve_image(style, width) do
    NativeElixirPdfUtilities.Validators.ResponsiveImageValidator.resolve_request(
      style._responsive_image,
      width / 0.75,
      fn selected, opts ->
        with {:ok, resource} <- selected_image_style(selected, opts) do
          style = style |> Map.delete(:_responsive_image) |> Map.merge(resource)
          finalize_image_style(style, Keyword.fetch!(opts, :__image_budget__), opts)
        end
      end
    )
  end

  defp selected_image_style(selected, opts) do
    with {:ok, image_style} <-
           (case load_image_style(selected.url, opts, :image) do
              :error ->
                Diagnostics.error(
                  :style,
                  :invalid_document,
                  "selected image could not be decoded; supply a supported PNG, JPEG or static SVG",
                  source: selected.url
                )

              {:error, {reason, diagnostic}} ->
                {:error, {reason, Diagnostics.with_context(diagnostic, source: selected.url)}}

              result ->
                result
            end) do
      image_style = Map.put(image_style, :_image_selection, selected)

      corrected =
        case Map.fetch(image_style, :image) do
          {:ok, image} ->
            with {:ok, image} <-
                   NativeElixirPdfUtilities.Validators.ResponsiveImageValidator.correct_natural_dimensions(
                     image,
                     selected
                   ),
                 do: {:ok, Map.put(image_style, :image, image)}

          :error ->
            {:ok, image_style}
        end

      with {:ok, image_style} <- corrected do
        {:ok, image_style}
      end
    else
      {:error, {_reason, _diagnostic}} = error -> error
    end
  end

  defp image_box_defaults(attributes, font_size) do
    with {:ok, hints} <- HtmlValidator.image_dimension_hints(attributes),
         do: {:ok, Map.merge(image_box_style(font_size), hints)}
  end

  defp image_box_style(font_size) do
    block_defaults(font_size, 400, 0.0)
    |> Map.merge(%{
      display: :inline,
      margin: @zero_edges,
      object_fit: :fill,
      object_position: {{:percent, 0.5}, {:percent, 0.5}},
      padding: @zero_edges
    })
  end

  defp content_sized_textarea(style, state) do
    text = if state.placeholder_shown, do: state.placeholder, else: state.value
    caret_line = text == "" or String.ends_with?(text, "\n")

    # When font ink extends below the final line, Chromium reserves
    # the classic vertical scrollbar in the editor's client width.
    overflow = Map.get(style, :overflow_y, style.overflow)

    ink_overflow =
      if caret_line,
        do: 0.0,
        else:
          max(
            Float.floor((normal_line_height(style) - style.line_height) / 1.5) * 0.75,
            0.0
          )

    thickness = NativeElixirPdfUtilities.Validators.ScrollbarValidator.thickness(style)

    gutter =
      if overflow == :scroll or (overflow == :auto and ink_overflow > 0),
        do: thickness,
        else: 0.0

    horizontal =
      if Map.get(style, :overflow_x, style.overflow) == :scroll,
        do: thickness,
        else: 0.0

    # Only fixed field sizing uses the HTML row count as its preferred height.
    style
    |> Map.delete(:_control_row_count)
    |> Map.merge(%{
      _textarea_caret_line: caret_line,
      _textarea_gutter: gutter,
      _textarea_horizontal_gutter: horizontal
    })
    |> then(fn style ->
      if overflow == :auto and
           (style.height != :auto or Map.get(style, :min_height, :auto) != :auto or
              Map.get(style, :max_height, :none) != :none),
         do: Map.put(style, :_textarea_scroll_extent, ink_overflow),
         else: style
    end)
  end

  # Fixed native appearance sizing combines font metrics with HTML character
  # counts. This calculation is shared by text inputs and textarea columns.
  defp initial_control_width(style, count) do
    zero_width = Font.text_width("0", style.font_face, style.font_size)

    {average, maximum} =
      case FontValidator.prepare_text_metrics(style.font_face) do
        {:ok, %{average_width: average, units_per_em: units}}
        when is_number(average) ->
          average = average / units * style.font_size
          # Blink's fixed native-width heuristics retain legacy font
          # compatibility and round averages up at a half CSS pixel.
          if style.font_family in @native_width_fallback_families or
               average > zero_width * 1.7 do
            {zero_width, zero_width}
          else
            # Linux SimpleFontData::PlatformInit uses the rounded selected
            # typeface ink span for every native input's maximum character
            # width, independently of its control type.
            {left, _bottom, right, _top} = style.font_face.bbox
            maximum = round((right - left) / units * style.font_size / 0.75) * 0.75

            {max(average, round(average / 0.75) * 0.75), maximum}
          end

        _ ->
          {zero_width, zero_width}
      end

    extent =
      if style.form_kind == :textarea,
        do: average * count,
        else: average * count + max(maximum - average, 0.0)

    extent = Float.ceil(extent / 0.75) * 0.75
    # Pinned Linux print theme reserves a 15px gutter for textarea
    # overflow:auto. Scrollbar widgets are absent from print artwork.
    cond do
      style.form_kind == :textarea and :maps.get(:overflow, style, nil) == :auto -> extent + 11.25
      get_in(style, [:_number_state, :decoration]) -> extent + 11.25
      true -> extent
    end
  end

  defp form_control_defaults(kind, font_size) do
    button_input? = is_binary(kind) and HtmlValidator.button_input_type?(kind)
    kind = if button_input? or kind == :button, do: "button", else: kind

    base =
      block_defaults(font_size, 400, 0.0)
      |> Map.merge(%{
        background_color: {1.0, 1.0, 1.0},
        display: :inline_block,
        font_families: ["Arial", "sans-serif"],
        font_size: 10.0,
        font_style: :normal,
        font_weight: 400,
        line_height_multiplier: nil,
        line_height_normal: true,
        border_color: {0.47, 0.47, 0.47},
        border_colors: CssValueValidator.edges({0.47, 0.47, 0.47}),
        border_styles: CssValueValidator.edges(:solid),
        border_widths: @cell_padding_edges,
        form_kind:
          if(HtmlValidator.readonly_input_type?(kind), do: :text, else: String.to_atom(kind)),
        margin: @zero_edges,
        padding: CssValueValidator.edges(1.5, 2.25, 1.5, 2.25)
      })

    case kind do
      "hidden" ->
        Map.put(base, :display, :none)

      kind when kind in ~w(date month week time datetime-local) ->
        Map.merge(base, %{
          display: :inline_block,
          appearance: :auto,
          font_families: ["monospace"],
          font_size: 10.0,
          font_style: :normal,
          font_weight: 400,
          line_height_multiplier: nil,
          line_height_normal: true,
          width: :auto,
          height: :auto,
          overflow: :hidden,
          padding: CssValueValidator.edges(0.0, 0.0, 0.0, 0.75),
          border_widths: @control_padding_edges,
          border_styles: CssValueValidator.edges(:inset),
          border_color: {118 / 255, 118 / 255, 118 / 255},
          border_colors: CssValueValidator.edges({118 / 255, 118 / 255, 118 / 255})
        })

      "file" ->
        Map.merge(base, %{
          display: :inline_block,
          appearance: :none,
          font_families: ["Arial", "sans-serif"],
          font_size: 10.0,
          font_style: :normal,
          font_weight: 400,
          line_height_multiplier: nil,
          line_height_normal: true,
          width: :auto,
          height: :auto,
          overflow: :hidden,
          white_space: :pre,
          background_color: nil,
          padding: @zero_edges,
          border_widths: @zero_edges,
          border_styles: @none_edges
        })

      "color" ->
        Map.merge(base, %{
          display: :inline_block,
          form_kind: :color,
          appearance: :auto,
          width: 37.5,
          height: 20.25,
          box_sizing: :border_box,
          border_widths: @cell_padding_edges,
          border_styles: CssValueValidator.edges(:solid),
          border_color: {0, 0, 0},
          border_colors: CssValueValidator.edges({0, 0, 0}),
          padding: CssValueValidator.edges(0.75, 1.5, 0.75, 1.5)
        })

      "range" ->
        Map.merge(base, %{
          display: :inline_block,
          appearance: :auto,
          width: 96.75,
          height: 12.0,
          background_color: {1.0, 1.0, 1.0},
          border_widths: @zero_edges,
          border_styles: @none_edges,
          padding: @zero_edges,
          margin: @control_padding_edges,
          color: {16 / 255, 16 / 255, 16 / 255}
        })

      kind when kind in ["checkbox", "radio"] ->
        base
        |> Map.merge(%{
          background_color: nil,
          border_colors: CssValueValidator.edges(nil),
          border_styles: @none_edges,
          border_widths: @zero_edges,
          padding: @zero_edges,
          width: 9.75,
          height: 9.75
        })

      "number" ->
        base
        |> Map.merge(%{
          display: :inline_block,
          appearance: :auto,
          font_families: ["Arial", "sans-serif"],
          font_size: 10.0,
          font_style: :normal,
          font_weight: 400,
          line_height_multiplier: nil,
          line_height_normal: true,
          padding: CssValueValidator.edges(0.75, 1.5, 0.75, 1.5),
          border_widths: @control_padding_edges,
          border_styles: CssValueValidator.edges(:inset),
          border_color: {118 / 255, 118 / 255, 118 / 255},
          border_colors: CssValueValidator.edges({118 / 255, 118 / 255, 118 / 255})
        })

      "textarea" ->
        base
        |> Map.put(:font_families, ["monospace"])
        |> Map.put(:height, font_size * 3.6)
        |> Map.put(:white_space, :pre_line)
        |> Map.put(:width, font_size * 15.0)

      "button" ->
        base = if button_input?, do: Map.put(base, :white_space, :pre), else: base

        base
        |> Map.put(:form_kind, if(button_input?, do: :input_button, else: :button))
        |> Map.put(:background_color, {0.94, 0.94, 0.94})
        |> Map.put(:box_sizing, :border_box)
        |> Map.put(:font_families, ["Arial", "sans-serif"])
        |> Map.put(:font_size, 10.0)
        |> Map.put(:font_style, :normal)
        |> Map.put(:line_height_multiplier, nil)
        |> Map.put(:line_height_normal, true)
        |> Map.put(:text_align, :center)
        |> Map.put(:width, 105.0)

      _ ->
        base =
          if HtmlValidator.text_input_type?(kind) do
            Map.merge(base, %{
              display: :inline_block,
              appearance: :auto,
              padding: CssValueValidator.edges(0.75, 1.5, 0.75, 1.5),
              border_widths: @control_padding_edges,
              border_styles: CssValueValidator.edges(:inset),
              border_color: {118 / 255, 118 / 255, 118 / 255},
              border_colors: CssValueValidator.edges({118 / 255, 118 / 255, 118 / 255})
            })
          else
            base
          end

        Map.put(base, :width, font_size * 10.5)
    end
  end

  defp static_form_children(node, children) do
    case node.tag do
      "input" ->
        kind =
          HtmlValidator.input_type(
            Map.get(
              NativeElixirPdfUtilities.Validators.HtmlFormValidator.initial_control_attributes(
                node
              ),
              "type",
              "text"
            )
          )

        text =
          cond do
            kind in ["range", "color", "image", "file"] or
                Map.has_key?(node._initial_form_state, :temporal) ->
              {:ok, ""}

            kind == "checkbox" ->
              {:ok, if(node._initial_form_state.checked, do: "☒", else: "☐")}

            kind == "radio" ->
              {:ok, if(node._initial_form_state.checked, do: "●", else: "○")}

            :maps.get(:placeholder_shown, node._initial_form_state, false) ->
              {:ok, node._initial_form_state.placeholder}

            kind == "password" ->
              FormValidator.password_display_text(node._initial_form_state.value, :style)

            kind == "number" ->
              {:ok, node._initial_form_state.display}

            HtmlValidator.text_input_type?(kind) ->
              {:ok, node._initial_form_state.value}

            HtmlValidator.button_input_type?(kind) ->
              {:ok, node._initial_form_state.value}
          end

        with {:ok, text} <- text do
          if kind in ["range", "color", "image", "file"] or
               Map.has_key?(node._initial_form_state, :temporal),
             do: [],
             else: [%{type: :text, text: text}]
        end

      tag when tag in ~w(progress meter) ->
        []

      "select" ->
        if node._initial_form_state.selection.listbox,
          do: children,
          else: node._initial_form_state.selection.children

      "option" ->
        [%{type: :text, text: node._initial_option_label}]

      "textarea" ->
        state = node._initial_form_state

        [
          %{
            type: :text,
            text: if(state.placeholder_shown, do: state.placeholder, else: state.value)
          }
        ]

      "button" ->
        children

      _ ->
        children
    end
  end

  defp stylesheet_rules(entries) do
    {:ok, NativeElixirPdfUtilities.Validators.CssCascadeValidator.layer_rules(entries)}
  end

  defp read_stylesheet(path, opts \\ []) do
    case ResourceContext.current() do
      %{depth: depth} = context when depth > 0 ->
        AssetLoader.resolve_local(path, :stylesheet, context, opts)

      _ ->
        RenderCache.fetch_stylesheet({:file, path}, fn ->
          NativeElixirPdfUtilities.FileReader.read(path, :remaining_input)
        end)
    end
  end

  defp stylesheet_source(stylesheet) do
    case stylesheet do
      {:css, css} when is_binary(css) ->
        {:ok, css}

      {:file, path} when is_binary(path) ->
        case read_stylesheet(path) do
          {:error, reason} when is_atom(reason) ->
            Diagnostics.error(
              :style,
              :invalid_document,
              "configured stylesheet file could not be read"
            )

          result ->
            with {:ok, css} <- result, do: admit_stylesheet_bytes(css)
        end
    end
  end

  defp admit_stylesheet_bytes(css) do
    HtmlValidator.reserve_render_resource(:max_input_bytes, byte_size(css), :css)
    {:ok, css}
  end

  defp stylesheet_entries(children, opts, media_context, mode) do
    stylesheets = Keyword.get(opts, :stylesheets, [])
    base_url = Keyword.get(opts, :base_url)

    with {:ok, configured_entries} <-
           configured_stylesheet_entries(stylesheets, base_url, opts, media_context, mode) do
      embedded_entries =
        children
        |> HtmlMetadataValidator.selected_document_style_nodes(media_context)
        |> Enum.map(fn node ->
          NativeElixirPdfUtilities.Validators.TemplateRendererContextValidator.stylesheet_owner(
            node,
            %{
              css: Enum.map_join(node.children, "", & &1.text),
              css_origin: stylesheet_origin(node),
              source_kind: :embedded,
              scope_owner_id: :maps.get(:parent_id, node, nil),
              base_url: base_url,
              trusted_local_resources: false
            }
          )
        end)

      {:ok, configured_entries ++ embedded_entries}
    end
  end

  defp stylesheet_origin(node) do
    case node do
      %{namespace: :svg, children: children} -> {:svg_text, children}
      %{children: [%{source: %{line: line, column: column}} | _]} -> {line, column}
      _ -> nil
    end
  end

  defp configured_stylesheet_entries(stylesheets, base_url, opts, media_context, mode) do
    Enum.reduce_while(stylesheets, {:ok, []}, fn stylesheet, {:ok, acc} ->
      case stylesheet do
        {:css, css} when is_binary(css) ->
          entry = %{
            css: css,
            source_kind: :configured,
            base_url: base_url,
            trusted_local_resources: false
          }

          {:cont, {:ok, acc ++ [entry]}}

        {:file, path} when is_binary(path) ->
          case read_stylesheet(path, opts) do
            {:ok, css} ->
              entry = %{
                css: css,
                source_kind: :configured,
                base_url:
                  case ResourceContext.current() do
                    %{depth: depth} = context when depth > 0 ->
                      {:ok, authorized} = ResourceValidator.authorize_reference(path, context)
                      Path.dirname(authorized)

                    _ ->
                      path |> Path.expand() |> Path.dirname()
                  end,
                trusted_local_resources: true
              }

              # Admit each bounded file snapshot before reading the next one.
              # A prepared entry carries its parse result through cascade binding.
              result =
                case mode do
                  :prepare ->
                    with {:ok, parsed} <- CssParser.prepare_stylesheet(css, media_context),
                         do: {:ok, Map.put(entry, :prepared, parsed)}

                  :load ->
                    {:ok, _css} = admit_stylesheet_bytes(css)
                    {:ok, entry}
                end

              case result do
                {:ok, entry} -> {:cont, {:ok, acc ++ [entry]}}
                error -> {:halt, error}
              end

            {:error, {_reason, _diagnostic}} = error ->
              {:halt, error}

            {:error, _reason} ->
              {:halt, {:error, :invalid_document}}
          end
      end
    end)
  end

  @doc false
  @spec prepare_font_resources([map()], keyword()) ::
          {:ok, Font.registry()} | {:error, atom() | {atom(), map()}}
  def prepare_font_resources(entries, opts) do
    # Entries and options are already validator-owned. This is ordinary loading,
    # separate from the source-only cascade and from the active style registry.
    with {:ok, css_fonts} <- stylesheet_fonts(entries, opts),
         do: font_registry(opts, css_fonts)
  end

  defp stylesheet_color_profiles(entries, opts) do
    declared =
      Enum.reduce(entries, %{}, fn entry, definitions ->
        if is_nil(Map.get(entry, :shadow_scope_id)) do
          Enum.reduce(Map.get(entry.prepared, :color_profiles, %{}), definitions, fn {name,
                                                                                      source},
                                                                                     acc ->
            Map.put(acc, name, {source, entry})
          end)
        else
          definitions
        end
      end)

    Enum.reduce_while(declared, {:ok, %{}}, fn {name, {source, entry}}, {:ok, prepared} ->
      bytes =
        case ResourceContext.current() do
          %{depth: depth} = context when depth > 0 ->
            base =
              if entry.trusted_local_resources,
                do: entry.base_url,
                else: {:document_url, entry.base_url}

            with {:ok, context} <- ResourceContext.rebase(context, base),
                 do: AssetLoader.resolve_local(source, :color_profile, context, opts)

          _ ->
            opts =
              if entry.trusted_local_resources,
                do:
                  opts
                  |> Keyword.delete(:__document_url_context__)
                  |> Keyword.put(:base_url, entry.base_url),
                else: opts

            AssetLoader.resolve(source, :color_profile, opts)
        end

      case bytes do
        {:ok, bytes} ->
          case CssColorProfileValidator.prepare(bytes) do
            {:ok, profile} -> {:cont, {:ok, Map.put(prepared, name, profile)}}
            :error -> {:cont, {:ok, prepared}}
          end

        {:error, {reason, _}} = error
        when reason in [:resource_denied, :resource_limit_exceeded] ->
          {:halt, error}

        {:error, _} ->
          {:cont, {:ok, prepared}}
      end
    end)
  end

  defp stylesheet_fonts(entries, opts) do
    Enum.reduce_while(entries, {:ok, []}, fn entry, {:ok, acc} ->
      font_faces = entry.prepared.font_faces

      resolved =
        font_faces
        |> Enum.with_index()
        |> Enum.reduce_while({:ok, []}, fn {font_face, face_index}, {:ok, fonts} ->
          provider = Enum.at(:maps.get(:font_source_tickets, entry.prepared, []), face_index)

          {sources, source_error} =
            Enum.reduce_while(
              Enum.with_index(font_face.sources),
              {[], {:error, {:font_load_failed, font_face.sources}}},
              fn {source, ordinal}, {sources, source_error} ->
                case NativeElixirPdfUtilities.Validators.TemplateRendererContextValidator.with_font_candidate(
                       provider,
                       ordinal,
                       fn -> font_asset_source(source, entry, opts) end
                     ) do
                  {:ok, {config, ticket}} ->
                    {:cont, {sources ++ [%{config: config, ticket: ticket}], source_error}}

                  {:error, {reason, _diagnostic}} = error
                  when reason in [:resource_denied, :resource_limit_exceeded] ->
                    {:halt, {[], error}}

                  {:error, _} = error ->
                    {:cont, {sources, error}}
                end
              end
            )

          case sources do
            [%{config: %{path: _path}} | _remaining] ->
              paths = Enum.map(sources, &Map.fetch!(&1.config, :path))

              font =
                font_face
                |> Map.delete(:sources)
                |> Map.put(:path, paths)
                |> Map.put(:css_face, true)
                |> Map.merge(Map.take(entry, [:shadow_scope_id, :shadow_parent_scope_id]))

              NativeElixirPdfUtilities.Validators.TemplateRendererContextValidator.record_font_recipe(
                provider,
                Enum.map(sources, & &1.ticket),
                font
              )

              {:cont, {:ok, fonts ++ [font]}}

            [%{config: %{data: _data}} | _remaining] ->
              candidates = Enum.map(sources, &Map.fetch!(&1.config, :data))

              font =
                font_face
                |> Map.delete(:sources)
                |> Map.put(:data, candidates)
                |> Map.put(:css_face, true)
                |> Map.merge(Map.take(entry, [:shadow_scope_id, :shadow_parent_scope_id]))

              NativeElixirPdfUtilities.Validators.TemplateRendererContextValidator.record_font_recipe(
                provider,
                Enum.map(sources, & &1.ticket),
                font
              )

              {:cont, {:ok, fonts ++ [font]}}

            [] ->
              {:halt, source_error}
          end
        end)

      case resolved do
        {:ok, fonts} -> {:cont, {:ok, acc ++ fonts}}
        {:error, reason} -> {:halt, {:error, reason}}
      end
    end)
  end

  defp font_asset_source(source, entry, opts) do
    case {ResourceContext.current(), entry} do
      {%{depth: depth} = context, entry} when depth > 0 ->
        base =
          if entry.trusted_local_resources,
            do: entry.base_url,
            else: {:document_url, entry.base_url}

        with {:ok, context} <- ResourceContext.rebase(context, base),
             {:ok, data} <- AssetLoader.resolve_local(source, :font, context, opts),
             do: {:ok, %{data: data}}

      {_, %{trusted_local_resources: true, base_url: stylesheet_base_url}} ->
        path =
          case Path.type(source) do
            :absolute -> source
            _ -> Path.expand(source, stylesheet_base_url)
          end

        {:ok, %{path: path}}

      _ ->
        with {:ok, data} <- AssetLoader.resolve(source, :font, opts), do: {:ok, %{data: data}}
    end
  end

  defp style_sources(children, media_context) do
    children
    |> HtmlMetadataValidator.selected_document_style_nodes(media_context)
    |> Enum.map(fn node -> Enum.map_join(node.children, "", & &1.text) end)
  end

  defp font_registry(opts, css_fonts, scope_parents \\ %{}) do
    fonts = Keyword.get(opts, :fonts, [])

    result =
      NativeElixirPdfUtilities.Validators.TemplateRendererContextValidator.with_font_registry(
        opts,
        css_fonts,
        fn -> Font.load_registry(Keyword.put(opts, :fonts, fonts ++ css_fonts)) end
      )

    case result do
      {:ok, registry} when map_size(scope_parents) == 0 ->
        {:ok, registry}

      {:ok, registry} ->
        # Loading and source charges happen once per declaration. Lookup keeps
        # each declaration scope separate even when decoded bytes are shared.
        {configured, rest} = Enum.split(registry.fallback, length(fonts))
        {loaded_css, bundled} = Enum.split(rest, length(css_fonts))
        declarations = Enum.zip(css_fonts, loaded_css)
        scoped = Enum.group_by(declarations, fn {config, _face} -> config[:shadow_scope_id] end)
        parents = scope_parents
        global = configured ++ Enum.map(Map.get(scoped, nil, []), &elem(&1, 1)) ++ bundled

        scopes =
          Map.new(parents, fn {scope, _parent} ->
            chain =
              Stream.unfold(scope, fn
                nil ->
                  nil

                current ->
                  HtmlValidator.reserve_render_resource(:max_work, 1, :font)
                  {current, Map.get(parents, current)}
              end)
              |> Enum.map(fn current ->
                Enum.map(Map.get(scoped, current, []), &elem(&1, 1))
              end)

            {faces, _families} =
              Enum.reduce(chain ++ [global], {[], MapSet.new()}, fn layer, {faces, seen} ->
                selected = Enum.reject(layer, &MapSet.member?(seen, String.downcase(&1.family)))
                families = MapSet.new(layer, &String.downcase(&1.family))
                {faces ++ selected, MapSet.union(seen, families)}
              end)

            {scope,
             %{
               embedded: Font.distinct_faces(faces),
               fallback: faces
             }}
          end)

        {:ok,
         %{
           registry
           | embedded: Font.distinct_faces(global),
             fallback: global
         }
         |> Map.put(:scoped, scopes)}

      :error when css_fonts != [] ->
        sources = Enum.flat_map(css_fonts, &Map.get(&1, :path, []))
        {:error, {:font_load_failed, sources}}

      :error ->
        {:error, :invalid_document}

      {:error, {_reason, _diagnostic}} = error ->
        error
    end
  end

  defp font_load_error(sources) do
    source = Enum.join(sources, ", ")

    {:invalid_document,
     Diagnostics.diagnostic(
       :style,
       :invalid_document,
       "CSS font sources could not be resolved or loaded: #{source}",
       source: source
     )}
  end

  defp style_error_detail(dom, opts) do
    case first_author_css_error(dom, opts) do
      nil ->
        {:invalid_document,
         Diagnostics.diagnostic(
           :style,
           :invalid_document,
           "document style validation failed; check fonts, images, attributes, and supported CSS values"
         )}

      css_error ->
        css_error
    end
  end

  defp first_author_css_error(dom, opts) do
    stylesheet_diagnostic_error(dom, opts) || inline_style_diagnostic_error(dom, opts)
  end

  defp stylesheet_diagnostic_error(dom, opts) do
    with {:ok, sources} <- stylesheet_diagnostic_sources(dom, opts),
         {:ok, media_context} <- PrintMediaValidator.renderer_context(opts) do
      Enum.find_value(sources, fn {_label, source} ->
        CssValueValidator.declaration_error(
          source,
          CssValueValidator.stylesheet_declaration_sources(source, media_context)
        )
      end)
    else
      {:error, error} -> error
    end
  end

  defp stylesheet_diagnostic_sources(dom, opts) do
    HtmlValidator.with_render_budget(fn ->
      with {:ok, configured} <- configured_stylesheet_sources(Keyword.get(opts, :stylesheets, [])),
           {:ok, embedded} <- embedded_stylesheet_sources(dom, opts) do
        {:ok, configured ++ embedded}
      end
    end)
  end

  defp configured_stylesheet_sources(stylesheets) do
    case stylesheets do
      stylesheets when is_list(stylesheets) ->
        Enum.reduce_while(stylesheets, {:ok, []}, fn stylesheet, {:ok, acc} ->
          case stylesheet_source(stylesheet) do
            {:ok, source} ->
              {:cont, {:ok, acc ++ [{:configured, source}]}}

            {:error, _} = error ->
              {:halt, error}
          end
        end)
    end
  end

  defp embedded_stylesheet_sources(dom, opts) do
    %{type: :document, children: children} = dom

    with {:ok, media_context} <- PrintMediaValidator.renderer_context(opts),
         do: {:ok, Enum.map(style_sources(children, media_context), &{:embedded, &1})}
  end

  defp inline_style_diagnostic_error(dom, opts) do
    Enum.find_value(inline_style_sources(dom), &inline_style_error(&1, opts))
  end

  defp inline_style_error(style_source, _opts) do
    # HtmlCssSourceValidator admitted these sources before style execution.
    case CssParser.parse_declarations_detailed(style_source) do
      {:ok, _declarations} ->
        CssValueValidator.declaration_error(
          style_source,
          CssParser.declaration_sources(style_source)
        )

      {:error, detail} ->
        detail
    end
  end

  defp inline_style_sources(node) do
    case node do
      %{type: :document, children: children} ->
        Enum.flat_map(children, &inline_style_sources/1)

      %{type: :element, attributes: attributes, children: children} ->
        own =
          case Map.get(attributes, "style") do
            style when is_binary(style) -> [style]
            _ -> []
          end

        own ++ Enum.flat_map(children, &inline_style_sources/1)

      _ ->
        []
    end
  end

  defp resolve_font(family_value, weight, style, registry, cache \\ nil) do
    result =
      case cache do
        nil ->
          Font.resolve(family_value, weight, style, registry)

        cache ->
          RenderCache.fetch_partition(
            cache,
            :fonts,
            {registry, family_value, weight, style},
            fn ->
              Font.resolve(family_value, weight, style, registry)
            end
          )
      end

    {:ok, _families, _font_face} = result
    result
  end

  defp compile_selector_rules(rules) do
    Enum.reduce(
      rules,
      %{
        selectors: %{
          nil => %{},
          :before => %{},
          :after => %{},
          :picker_icon => %{},
          :first_letter => %{},
          :marker => %{},
          :footnote_call => %{},
          :footnote_marker => %{}
        },
        declarations: %{}
      },
      fn rule, compiled ->
        declarations =
          rule.declarations
          |> Enum.with_index()
          |> Enum.map(fn {declaration, declaration_index} ->
            %{
              declaration: declaration,
              important: CssValueValidator.important_declaration?(declaration),
              inline: false,
              order: rule.order,
              declaration_index: declaration_index,
              definition_scope: :maps.get(:shadow_scope_id, rule, nil),
              encapsulation: -:maps.get(:shadow_depth, rule, 0),
              layer: :maps.get(:layer, rule, []),
              layer_order: :maps.get(:layer_order, rule, [])
            }
            |> then(fn matched ->
              if is_map_key(rule, :css_locals) or is_map_key(rule, :css_media_aliases),
                do:
                  Map.merge(
                    matched,
                    Map.take(rule, [:css_locals, :css_media_aliases, :css_namespaces])
                  ),
                else: matched
            end)
            |> then(fn matched ->
              case :maps.get(:source_declarations, rule, nil) do
                nil ->
                  matched

                records ->
                  record = Enum.at(records, declaration_index)

                  matched
                  |> Map.put(:source_record, record)
                  |> Map.put(:source, record.source)
                  |> Map.merge(Map.take(record, [:context_id]))
              end
            end)
          end)

        selectors =
          Enum.reduce(rule.selectors, compiled.selectors, fn selector, indexes ->
            indexes =
              case selector do
                %{language_dependent: true} -> Map.put(indexes, :language_dependent, true)
                _ -> indexes
              end

            indexes =
              if :maps.get(:tree_dependent, selector, false) or :maps.get(:scopes, rule, []) != [],
                do: Map.put(indexes, :positional_dependent, true),
                else: indexes

            [rightmost | _] = parts = Enum.reverse(selector.parts)

            # Index only a positive requirement of the rightmost compound selector.
            # Attribute-only and negation-only selectors must remain general candidates.
            key =
              cond do
                match?({:slotted, _}, :maps.get(:shadow_selector, rightmost, nil)) or
                    match?({:part, _}, :maps.get(:shadow_selector, rightmost, nil)) ->
                  :universal

                rightmost.id != nil ->
                  {:id, rightmost.id}

                rightmost.classes != [] ->
                  {:class, hd(rightmost.classes)}

                rightmost.tag != nil ->
                  {:tag, rightmost.tag}

                true ->
                  :universal
              end

            selector = %{selector | parts: parts}

            selector =
              Map.merge(
                selector,
                Map.take(rule, [
                  :shadow_scope_id,
                  :shadow_host_id,
                  :shadow_depth,
                  :scopes,
                  :container_queries,
                  :implicit_scope_root_id,
                  :css_origin
                ])
              )

            entry = {rule.order, selector}

            Map.update(indexes, rightmost.pseudo_element, %{key => [entry]}, fn index ->
              Map.update(index, key, [entry], &[entry | &1])
            end)
          end)

        %{
          selectors: selectors,
          declarations: Map.put(compiled.declarations, rule.order, declarations)
        }
      end
    )
    |> then(fn compiled ->
      gated =
        for {pseudo, index} <- compiled.selectors,
            is_map(index),
            not NativeElixirPdfUtilities.Validators.CssPseudoValidator.paint_ready?(pseudo),
            pseudo != nil,
            {_key, entries} <- index,
            {_order, selector} <- entries,
            do: %{selector | parts: Enum.reverse(selector.parts)}

      parts =
        NativeElixirPdfUtilities.Validators.CssPseudoValidator.control_parts()
        |> Enum.filter(&Map.has_key?(compiled.selectors, &1))

      compiled
      |> Map.put(:gated_selectors, gated)
      |> Map.put(:control_parts, parts)
    end)
  end

  defp apply_author_styles(
         style,
         node,
         ancestors,
         rules,
         pseudo_element \\ nil,
         matched_declarations \\ nil
       ) do
    inherited =
      case ancestors do
        [parent | _] ->
          case RenderCache.lookup(rules.cache, :cascade_styles, parent._selector_id) do
            {:ok, {:ok, parent_style}} -> parent_style
            :error -> Map.get(style, :_cascade_inherited, style)
          end

        [] ->
          Map.get(style, :_cascade_inherited, style)
      end

    style =
      style
      |> Map.put(:_cascade_ua, style)
      |> Map.put(:_cascade_inherited, inherited)
      |> Map.put(:_property_registrations, :maps.get(:registrations, rules.rules, %{}))
      |> then(fn style ->
        case :maps.get(:font_definitions, rules.rules, %{}) do
          definitions when map_size(definitions) == 0 -> style
          definitions -> Map.put(style, :_font_definitions, definitions)
        end
      end)
      |> Map.put(:_position_viewport, :maps.get(:position_viewport, rules, nil))

    style =
      case rules do
        %{query_sizes: sizes} when map_size(sizes) > 0 ->
          query_ancestors = if pseudo_element == nil, do: ancestors, else: [node | ancestors]

          NativeElixirPdfUtilities.HtmlToPdf.ContainerQuery.unit_context(
            style,
            rules,
            query_ancestors
          )

        _ ->
          style
      end

    inline_style =
      case pseudo_element do
        nil -> Map.get(node.attributes, "style", "")
        _pseudo_element -> ""
      end

    parsed =
      if Map.has_key?(rules, :source_budget) do
        if pseudo_element == nil,
          do:
            {:ok,
             Map.get(
               rules.inline_records,
               Map.get(node, :node_id, Map.get(node, :_selector_id, node)),
               []
             )},
          else: {:ok, []}
      else
        RenderCache.fetch(rules.cache, {:inline, inline_style}, fn ->
          CssParser.parse_declarations(inline_style)
        end)
      end

    # Inline sources are admitted before this consumer runs; observed sources
    # already carry declarations, and legacy parsing only recovers their syntax.
    {:ok, inline_declarations} = parsed

    presentation =
      if :maps.get(:namespace, node, nil) == :svg and is_nil(pseudo_element),
        do: SvgStyleValidator.presentation_declarations(node),
        else: {:ok, []}

    with {:ok, presentation} <- presentation do
      matched =
        (matched_declarations || matching_declarations(rules, node, ancestors, pseudo_element))
        |> Kernel.++(
          inline_declarations
          |> Enum.with_index()
          |> Enum.map(fn {declaration, declaration_index} ->
            matched = %{
              declaration:
                case declaration do
                  %{declaration: normalized} -> normalized
                  normalized -> normalized
                end,
              important: CssValueValidator.important_declaration?(declaration),
              inline: true,
              specificity: {0, 0, 0},
              order: 0,
              declaration_index: declaration_index,
              definition_scope: :maps.get(:shadow_scope_id, node, nil),
              encapsulation: 0
            }

            case declaration do
              %{source: source} ->
                matched
                |> Map.put(:source, source)
                |> Map.merge(Map.take(declaration, [:context_id]))

              _ ->
                matched
            end
          end)
        )
        |> NativeElixirPdfUtilities.Validators.CssCascadeValidator.order()

      style =
        Enum.reduce(matched, style, fn matched, style ->
          case matched.declaration do
            {"font-family", _value} ->
              Map.put(style, :_font_family_scope, matched.definition_scope)

            {"font-family", _value, :important} ->
              Map.put(style, :_font_family_scope, matched.definition_scope)

            _ ->
              style
          end
        end)

      declarations =
        matched
        |> Enum.map(fn matched ->
          Map.take(matched, [
            :declaration,
            :source,
            :context_id,
            :important,
            :inline,
            :layer,
            :layer_order,
            :definition_scope,
            :css_locals,
            :css_media_aliases,
            :css_namespaces,
            :encapsulation
          ])
        end)
        |> then(&(presentation ++ &1))

      style =
        if pseudo_element == nil,
          do:
            NativeElixirPdfUtilities.Validators.HtmlSelectedContentValidator.prepare_select_defaults(
              style,
              declarations
            ),
          else: style

      hints = if pseudo_element == nil, do: MathLayoutValidator.style_hints(node), else: []

      style =
        if Enum.any?(declarations, fn declaration ->
             {_property, value} = CssValueValidator.declaration_pair(declaration)
             NativeElixirPdfUtilities.Validators.CssSubstitutionValidator.contains?(value)
           end),
           do:
             style
             |> Map.put(:_css_attributes, node.attributes)
             |> Map.put(:_css_functions, :maps.get(:functions, rules.rules, %{}))
             |> Map.put(:_css_element, node._selector_id)
             |> Map.put(:_css_node_scope, :maps.get(:shadow_scope_id, node, nil))
             |> Map.put(:_css_scope_parents, :maps.get(:css_scope_parents, rules, %{}))
             |> Map.put(
               :_css_random_document,
               :maps.get(:declarative_document, rules, rules.cache)
             )
             |> Map.put(
               :_css_siblings,
               NativeElixirPdfUtilities.HtmlToPdf.CssSelector.sibling_index_count(
                 node,
                 ancestors,
                 rules
               )
             )
             |> Map.put(
               :_css_control_value,
               NativeElixirPdfUtilities.Validators.HtmlFormValidator.css_control_value(node)
             )
             |> Map.put(
               :_css_attribute_case,
               if(:maps.get(:namespace, node, :html) == :html, do: :html, else: :xml)
             ),
           else: style

      if Map.has_key?(rules, :source_budget) do
        with {:ok, validated} <-
               CssValueValidator.validate_source_cascade(
                 style,
                 hints ++ declarations,
                 rules.source_budget,
                 node
               ) do
          Enum.each(hints ++ declarations, fn declaration ->
            :ok = rules.source_context_observer.(declaration, node, pseudo_element)
          end)

          {:ok,
           validated
           |> NativeElixirPdfUtilities.Validators.CssDisplayValidator.compute_style()
           |> Map.drop([
             :_cascade_ua,
             :_cascade_inherited,
             :_css_functions,
             :_css_element,
             :_css_node_scope,
             :_css_scope_parents,
             :_css_random_document,
             :_css_siblings
           ])
           |> resolve_rem_values()
           |> resolve_font_relative_defaults()
           |> Map.delete(:_inherited_color)
           |> Map.delete(:_inherited_caption_side)
           |> Map.delete(:_inherited_orphans)
           |> Map.delete(:_inherited_widows)
           |> Map.delete(:_root_element)
           |> resolve_current_color_values()}
        end
      else
        with {:ok, style} <- apply_declarations(style, hints ++ declarations, rules.cache),
             style =
               style
               |> NativeElixirPdfUtilities.Validators.CssDisplayValidator.compute_style()
               |> Map.drop([:_cascade_ua, :_cascade_inherited]),
             # Defaults contain no rem values; inherited lengths are already resolved.
             style =
               if(
                 (declarations != [] or hints != []) and
                   NativeElixirPdfUtilities.Validators.CssLengthValidator.requires_root_units?(
                     hints ++ declarations
                   ),
                 do: resolve_rem_values(style),
                 else: style
               ),
             style =
               style
               |> resolve_font_relative_defaults()
               # Cascade inputs are no longer needed once declarations resolve.
               # Keep the computed properties and captured transform metrics.
               |> Map.drop([
                 :_inherited_color,
                 :_inherited_caption_side,
                 :_inherited_orphans,
                 :_inherited_widows,
                 :_inherited_font,
                 :_inherited_quotes,
                 :_inherited_css_transform,
                 :_inherited_css_transform_metrics,
                 :_inherited_transform_origin_metrics,
                 :_inherited_transform_origin,
                 :_ua_font
               ])
               |> resolve_current_color_values(),
             {:ok, style} <- put_font_face(style, rules.cache),
             {:ok, style} <-
               NativeElixirPdfUtilities.Validators.CssTransformValidator.compute_style(style),
             {:ok, style} <- MathLayoutValidator.compute_style(style),
             {:ok, style} <-
               if(declarations != [] or hints != [],
                 do: CssValueValidator.compute_units(style),
                 else: {:ok, style}
               ),
             style = style |> apply_border_styles() |> resolve_auto_margin_values() do
          if is_map_key(style, :flow_into) or is_map_key(style, :flow_from) do
            RenderCache.fetch(rules.cache, {:named_regions, rules.root_canvas_key}, fn -> true end)
          end

          if is_map_key(style, :line_snap) or is_map_key(style, :box_snap) do
            RenderCache.fetch(rules.cache, {:line_grid, rules.root_canvas_key}, fn -> true end)
          end

          style =
            case style do
              %{position_try_fallbacks: [_ | _]} ->
                Map.put(style, :_position_tries, Map.get(rules.rules, :position_tries, %{}))

              _ ->
                style
            end

          # Native dropdown appearance uses the font's normal line height.
          # HTML's select rendering rules reset authored line-height here.
          # Native dropdown text includes one CSS pixel of internal leading
          # above and below the font line, independent of authored padding.
          style =
            if node.tag == "select" and :maps.get(:appearance, style, nil) == :base_select and
                 not style._select_state.listbox,
               do:
                 style
                 |> Map.put(:form_kind, :base_select)
                 |> then(fn style ->
                   if node._initial_form_state.disabled and
                        not Enum.any?(declarations, fn declaration ->
                          {property, _} = CssValueValidator.declaration_pair(declaration)
                          property == "color"
                        end), do: Map.put(style, :color, {0, 0, 0}), else: style
                 end),
               else: style

          style =
            case style do
              %{form_kind: :listbox} ->
                style
                |> Map.put(:line_height_normal, true)
                |> Map.delete(:line_height_multiplier)
                |> put_line_height()

              %{_initial_option_id: _, _native_select_option: true} ->
                style =
                  if style.min_height == {:css_layout_em, 1.2},
                    do:
                      Map.put(
                        style,
                        :min_height,
                        Float.floor(style.font_size * 1.2 / 0.75 * 64) / 64 * 0.75
                      ),
                    else: style

                style
                |> Map.put(:line_height_normal, true)
                |> Map.delete(:line_height_multiplier)
                |> put_line_height()

              %{_number_state: _} ->
                style =
                  style
                  |> put_line_height()
                  |> NativeElixirPdfUtilities.Validators.HtmlFormValidator.prepare_initial_number_style(
                    declarations
                  )

                if NativeElixirPdfUtilities.Validators.HtmlFormValidator.number_uses_normal_line_height?(
                     style
                   ) do
                  style
                  |> Map.put(:line_height_normal, true)
                  |> Map.delete(:line_height_multiplier)
                  |> put_line_height()
                else
                  style
                end

              %{_color_state: _} ->
                style
                |> NativeElixirPdfUtilities.Validators.HtmlFormValidator.prepare_initial_textfield_style(
                  declarations
                )
                |> put_line_height()

              %{_temporal_state: _} ->
                style
                |> NativeElixirPdfUtilities.Validators.HtmlFormValidator.prepare_initial_temporal_style(
                  declarations
                )
                |> put_line_height()

              %{form_kind: :text} ->
                style
                |> NativeElixirPdfUtilities.Validators.HtmlFormValidator.prepare_initial_textfield_style(
                  declarations
                )
                |> put_line_height()

              %{form_kind: :select} ->
                style
                |> Map.put(
                  :_native_menu,
                  :maps.get(:appearance, style, :auto) != :none and
                    not Enum.any?(declarations, fn declaration ->
                      {property, _value} = CssValueValidator.declaration_pair(declaration)

                      property in ["background", "background-color", "background-image"] or
                        (String.starts_with?(property, "border") and
                           property != "border-radius")
                    end)
                )
                |> Map.put(:line_height_normal, false)
                |> Map.delete(:line_height_multiplier)
                |> Map.delete(:line_height_explicit)
                |> Map.put(
                  :line_height,
                  normal_line_height(style) +
                    if(:maps.get(:appearance, style, :auto) == :none, do: 0.0, else: 1.5)
                )

              _ ->
                put_line_height(style)
            end

          style =
            if node.tag == "textarea" and Map.get(style, :field_sizing) == :content,
              do: content_sized_textarea(style, node._initial_form_state),
              else: style

          with {:ok, style} <-
                 (case style do
                    %{text_decoration_line: [_ | _]} ->
                      HtmlValidator.resolve_text_decorations(style)

                    %{_text_decorations: _} ->
                      HtmlValidator.resolve_text_decorations(style)

                    _ ->
                      {:ok, style}
                  end),
               :ok <-
                 NativeElixirPdfUtilities.Validators.TemplateRendererContextValidator.observe_cascade(
                   node,
                   pseudo_element,
                   matched
                 ),
               do:
                 {:ok,
                  style
                  |> then(fn style ->
                    if is_map_key(style, :_css_attributes),
                      do:
                        Map.drop(style, [
                          :_css_attributes,
                          :_css_control_value,
                          :_css_attribute_case,
                          :_css_functions,
                          :_css_element,
                          :_css_node_scope,
                          :_css_scope_parents,
                          :_css_random_document,
                          :_css_siblings,
                          :_root_element
                        ]),
                      else: Map.delete(style, :_root_element)
                  end)
                  |> Map.put(:_position_viewport, :maps.get(:position_viewport, rules, nil))
                  |> then(
                    &NativeElixirPdfUtilities.Validators.HtmlFormValidator.prepare_skipped_input_style(
                      node,
                      &1,
                      declarations
                    )
                  )}
        end
      end
    end
  end

  defp matching_declarations(context, node, ancestors, pseudo_element) do
    index = Map.fetch!(context.rules.selectors, pseudo_element)

    case map_size(index) do
      0 ->
        []

      _ ->
        attributes = node.attributes
        classes = node._selector_classes

        keys = [
          :universal,
          {:id, Map.get(attributes, "id")},
          {:tag, String.downcase(node.tag, :ascii)} | Enum.map(classes, &{:class, &1})
        ]

        keys
        |> Enum.flat_map(&Map.get(index, &1, []))
        |> Enum.reduce(%{}, fn {order, selector}, matched ->
          case NativeElixirPdfUtilities.HtmlToPdf.CssSelector.match_rule(
                 selector,
                 node,
                 ancestors,
                 context
               ) do
            {:ok, proximity} ->
              key =
                {selector.specificity, if(is_nil(proximity), do: {0, 0}, else: {1, -proximity})}

              applies? =
                case selector do
                  %{container_queries: conditions} when conditions != [] ->
                    query_ancestors =
                      if pseudo_element == nil, do: ancestors, else: [node | ancestors]

                    NativeElixirPdfUtilities.HtmlToPdf.ContainerQuery.matches?(
                      conditions,
                      context,
                      query_ancestors
                    )

                  _ ->
                    true
                end

              if applies? do
                Map.update(matched, order, {key, proximity}, fn {previous, previous_proximity} ->
                  if key > previous, do: {key, proximity}, else: {previous, previous_proximity}
                end)
              else
                matched
              end

            false ->
              matched
          end
        end)
        |> Enum.flat_map(fn {order, {{specificity, _}, proximity}} ->
          context.rules.declarations
          |> Map.fetch!(order)
          |> Enum.map(
            &(&1
              |> Map.put(:specificity, specificity)
              |> Map.put(:scope_proximity, proximity))
          )
        end)
    end
  end

  defp apply_declarations(style, declarations, cache) do
    CssValueValidator.validate_cascade(
      style,
      declarations,
      css_budget(cache),
      fn declaration, validated ->
        property = elem(CssValueValidator.declaration_pair(declaration), 0)

        if property in ["font-family", "font"] or
             (property in ["all", "font-weight", "font-style", "font-width", "font-stretch"] and
                :maps.get(:_property_registrations, validated, %{}) != %{}),
           do: put_font_face(validated, cache),
           else: {:ok, validated}
      end
    )
  end

  defp apply_border_styles(style) do
    border_styles = Map.get(style, :border_styles, @none_edges)

    border_widths =
      if border_styles == @none_edges do
        @zero_edges
      else
        :maps.map(
          fn side, width ->
            if Map.fetch!(border_styles, side) in [:none, :hidden],
              do: 0.0,
              else: if(width > 0, do: max(0.75, Float.floor(width / 0.75) * 0.75), else: 0.0)
          end,
          Map.get(style, :border_widths, @medium_border_edges)
        )
      end

    style
    |> Map.put(:border_styles, border_styles)
    |> Map.put(:border_widths, border_widths)
  end

  defp resolve_current_color_values(style) do
    color = Map.fetch!(style, :color)

    style =
      case :maps.get(:border_color, style, nil) do
        :current_color -> Map.put(style, :border_color, color)
        _ -> style
      end

    case :maps.get(:border_colors, style, nil) do
      border_colors when is_map(border_colors) ->
        resolved =
          case {border_colors, color} do
            {@current_color_edges, {0, 0, 0}} ->
              @black_edges

            _ ->
              :maps.fold(
                fn side, value, resolved ->
                  if value == :current_color, do: Map.put(resolved, side, color), else: resolved
                end,
                border_colors,
                border_colors
              )
          end

        Map.put(style, :border_colors, resolved)

      _ ->
        style
    end
  end

  defp resolve_rem_values(style) do
    root_font_size = Map.fetch!(style, :_root_font_size)

    :maps.fold(
      fn key, value, resolved ->
        replacement =
          if key in @rem_opaque_style_keys,
            do: value,
            else: resolve_rem_term(value, root_font_size)

        if replacement === value, do: resolved, else: Map.put(resolved, key, replacement)
      end,
      style,
      style
    )
  end

  defp resolve_rem_term(term, root_font_size) do
    case term do
      {:rem, multiplier} when is_number(multiplier) ->
        multiplier * root_font_size

      {red, green, blue} when is_number(red) and is_number(green) and is_number(blue) ->
        term

      {red, green, blue, alpha}
      when is_number(red) and is_number(green) and is_number(blue) and is_number(alpha) ->
        term

      term when is_map(term) ->
        :maps.fold(
          fn key, value, resolved ->
            replacement = resolve_rem_term(value, root_font_size)
            if replacement === value, do: resolved, else: Map.put(resolved, key, replacement)
          end,
          term,
          term
        )

      term when is_list(term) ->
        Enum.map(term, &resolve_rem_term(&1, root_font_size))

      term when is_tuple(term) ->
        term
        |> Tuple.to_list()
        |> Enum.map(&resolve_rem_term(&1, root_font_size))
        |> List.to_tuple()

      _ ->
        term
    end
  end

  defp resolve_font_relative_defaults(style) do
    style =
      case Map.pop(style, :_margin_before_em) do
        {multiplier, style}
        when is_number(multiplier) or multiplier == {:css_layout_em, 0.5} ->
          Map.update!(
            style,
            :margin,
            &Map.put(&1, :top, font_relative_margin(Map.fetch!(style, :font_size), multiplier))
          )

        {_value, style} ->
          style
      end

    case Map.pop(style, :_margin_after_em) do
      {multiplier, style}
      when is_number(multiplier) or multiplier == {:css_layout_em, 0.5} ->
        margin_after = font_relative_margin(Map.fetch!(style, :font_size), multiplier)

        style
        |> Map.update!(:margin, &Map.put(&1, :bottom, margin_after))
        |> Map.put(:margin_after, margin_after)

      {_value, style} ->
        style
    end
  end

  # HR's fractional default em margins use fixed browser layout precision.
  # Existing defaults retain their original multiplication until their own audit.
  defp font_relative_margin(font_size, multiplier) do
    case multiplier do
      {:css_layout_em, em} -> Float.floor(font_size * em / 0.75 * 64) / 64 * 0.75
      em -> font_size * em
    end
  end

  defp transform_text_node(node, text, style, owner, ancestors) do
    HtmlValidator.reserve_render_resource(:max_output_bytes, byte_size(text), :style)

    # HTML source newlines have already become LF. A CR retained in character
    # data (for example &#13;) renders as a space under CSS Text.
    text = String.replace(text, "\r", " ")

    transform = :maps.get(:text_transform, style, :none)
    math_text = :maps.get(:_math_text, style, false)
    svg_text = :maps.get(:_svg_element, style, false)

    language =
      if transform in [:uppercase, :lowercase, :capitalize] and not svg_text,
        do: LanguageValidator.resolved_language(owner, ancestors),
        else: []

    if (transform in [:lowercase, :capitalize] or
          (transform == :uppercase and List.first(language) == "lt")) and
         not Map.has_key?(style, :math_style) and
         not svg_text do
      node
      |> Map.merge(%{text: text, style: style})
      |> TextTransform.defer(language)
    else
      transformed =
        cond do
          svg_text or transform == :none or (math_text and transform == :math_auto) -> text
          transform == :math_auto -> MathLayoutValidator.math_auto_text(text)
          true -> TextTransform.convert(text, transform, language)
        end

      HtmlValidator.reserve_render_resource(
        :max_output_bytes,
        max(byte_size(transformed) - byte_size(text), 0),
        :style
      )

      Map.merge(node, %{text: transformed, style: style})
    end
  end

  defp css_budget(cache) do
    NativeElixirPdfUtilities.Validators.TemplateRendererContextValidator.original_css_budget() ||
      RenderCache.fetch(cache, :css_variable_budget, &HtmlValidator.new_css_budget/0)
  end

  defp put_font_face(style, cache) do
    registry = Map.fetch!(style, :_font_registry)

    registry =
      case {:maps.get(:font_width, style, 100), :maps.get(:font_oblique, style, nil)} do
        {100, nil} -> Map.delete(registry, :selection)
        {width, oblique} -> Map.put(registry, :selection, %{width: width, oblique: oblique})
      end

    registry =
      if Map.has_key?(registry, :scoped),
        do: Map.put(registry, :active_scope, :maps.get(:_font_family_scope, style, nil)),
        else: registry

    with {:ok, families, font_face} <-
           resolve_font(
             Map.fetch!(style, :font_families),
             Map.fetch!(style, :font_weight),
             Map.fetch!(style, :font_style),
             registry,
             cache
           ),
         {:ok, style} <-
           (case :maps.get(:font_controls, style, nil) do
              %{:"size-adjust" => {_, :from_font}} ->
                NativeElixirPdfUtilities.Validators.FontMetricValidator.prepare_reference(
                  font_face,
                  style
                )

              _ ->
                {:ok, style}
            end),
         {:ok, font_face} <-
           NativeElixirPdfUtilities.Validators.FontRenderingValidator.prepare(font_face, style) do
      {:ok,
       style
       |> Map.put(:_font_registry, registry)
       |> Map.put(:font_families, families)
       |> Map.put(:font_family, font_face.family)
       |> Map.put(:font_face, font_face)}
    end
  end

  defp resolve_auto_margin_values(style) do
    NativeElixirPdfUtilities.Validators.CssSizingValidator.prepare_auto_margins(style)
  end

  defp load_image_style(src, opts, kind) do
    image_budget = Keyword.fetch!(opts, :__image_budget__)

    {src, parameters} =
      if :binary.match(src, "param(") == :nomatch and :binary.match(src, "#%") == :nomatch,
        do: {src, %{}},
        else: CssLinkParameterValidator.reference(src)

    case image_source(src, opts, image_budget, kind) do
      {:ok, svg, :svg} ->
        {:ok, %{svg_image: svg, _svg_link_parameters: parameters}}

      {:ok, data, expected_format} ->
        decoded =
          RenderCache.fetch(
            Keyword.fetch!(opts, :__render_cache__),
            {:decoded_image, data},
            fn -> decode_image(data, image_budget) end,
            fn
              {:ok, %{format: :png} = image} ->
                HtmlValidator.reserve_decoded_image(
                  image_budget,
                  image.width_px,
                  image.height_px,
                  image.decoded_stride
                )

              _ ->
                :ok
            end
          )

        with {:ok, image} <- decoded do
          case is_nil(expected_format) or image.format == expected_format do
            true -> {:ok, %{image: image}}
            false -> :error
          end
        end

      {:error, {_reason, _diagnostic}} = error ->
        error

      _ ->
        :error
    end
  end

  defp rasterize_svg_image(svg, raster_options, image_budget, opts, scale \\ 1) do
    raster_options = Keyword.put(raster_options, :scale, {:up_to, scale})
    fonts = Keyword.get(opts, :fonts, [])
    font_options = Keyword.take(opts, [:system_font_discovery])

    parameters = Keyword.get(opts, :__image_parameters__, %{})

    loader = fn ->
      with {:ok, svg} <- CssLinkParameterValidator.svg(svg, parameters),
           {:ok, png, viewport, actual_scale} <-
             SvgRasterizer.rasterize_image_with_scale(
               svg,
               raster_options,
               image_budget,
               fonts,
               font_options
             ),
           {:ok, image} <- PngDecoder.decode(png, image_budget, false) do
        # Raster density changes pixel storage, not the replaced image's
        # natural CSS dimensions or the background tile's physical size.
        {:ok,
         image
         |> Map.merge(%{width: image.width / actual_scale, height: image.height / actual_scale})
         |> Map.put(:svg_viewport, viewport)}
      end
    end

    owner =
      case ResourceContext.current() do
        nil -> nil
        context -> {context.document_id, context.tree_scope_id}
      end

    RenderCache.fetch(
      Keyword.fetch!(opts, :__render_cache__),
      {:rasterized_svg, owner, svg, raster_options, fonts, font_options, parameters},
      loader,
      fn _image ->
        case SvgValidator.validate(svg, raster_options, image_budget) do
          {:ok, _dimensions} -> :ok
          {:error, _reason} = error -> error
        end
      end
    )
  end

  defp data_uri_image_source(src, image_budget) do
    NativeElixirPdfUtilities.Validators.SvgImageValidator.data_uri(src, image_budget)
  end

  defp svg_raster_options(style) do
    case {:maps.get(:object_fit, style, :fill), :maps.get(:object_view_box, style, :none)} do
      {fit, view} when fit in [:contain, :cover] or view != :none ->
        []

      _ ->
        [
          width: style |> target_image_width() |> points_to_pixels(),
          height: style |> target_image_height() |> points_to_pixels()
        ]
        |> Enum.reject(fn {_key, value} -> is_nil(value) end)
    end
  end

  defp target_image_width(style) do
    case {:maps.get(:width, style, nil), :maps.get(:height, style, nil),
          :maps.get(:aspect_ratio, style, nil)} do
      {width, _height, _ratio} when is_number(width) ->
        width

      {_width, height, ratio} when is_number(height) and is_number(ratio) ->
        HtmlValidator.aspect_ratio_dimension(height, ratio, :width, :css)

      _ ->
        nil
    end
  end

  defp target_image_height(style) do
    case {:maps.get(:height, style, nil), :maps.get(:width, style, nil),
          :maps.get(:aspect_ratio, style, nil)} do
      {height, _width, _ratio} when is_number(height) ->
        height

      {_height, width, ratio} when is_number(width) and is_number(ratio) ->
        HtmlValidator.aspect_ratio_dimension(width, ratio, :height, :css)

      _ ->
        nil
    end
  end

  defp points_to_pixels(points) do
    case points do
      points when is_number(points) -> max(round(points / 0.75), 1)
      _ -> nil
    end
  end

  defp image_source(src, opts, image_budget, kind) do
    case String.starts_with?(src, "data:") do
      true ->
        data_uri_image_source(src, image_budget)

      false ->
        result =
          case ResourceContext.current() do
            %{depth: depth} = context when depth > 0 ->
              AssetLoader.resolve_local(src, kind, context, opts)

            _ ->
              AssetLoader.resolve(src, kind, opts, image_budget)
          end

        with {:ok, data} <- result,
             {:ok, mime} <-
               NativeElixirPdfUtilities.Validators.MimeValidator.prepare(data, src, nil) do
          {:ok, data, if(mime == "image/svg+xml", do: :svg, else: nil)}
        end
    end
  end

  defp decode_image(data, image_budget) do
    cond do
      String.starts_with?(data, <<137, 80, 78, 71, 13, 10, 26, 10>>) ->
        PngDecoder.decode(data, image_budget, true)

      String.starts_with?(data, <<255, 216>>) ->
        decode_jpeg(data)

      true ->
        :error
    end
  end

  defp decode_jpeg(data) do
    with {:ok, metadata} <- HtmlValidator.jpeg_metadata(data) do
      {:ok,
       Map.merge(metadata, %{
         format: :jpeg,
         data: data,
         width: metadata.width_px * 0.75,
         height: metadata.height_px * 0.75,
         bits_per_component: 8
       })}
    end
  end
end
