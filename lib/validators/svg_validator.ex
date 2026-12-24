defmodule NativeElixirPdfUtilities.Validators.SvgValidator do
  @moduledoc false
  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Limits
  alias NativeElixirPdfUtilities.HtmlToPdf.HtmlTree

  alias NativeElixirPdfUtilities.Validators.{
    HtmlValidator,
    ForeignContentValidator
  }

  # ElixirResvg caps each output axis independently of the configured image budget.
  @max_svg_axis 32_768

  @typedoc "Internal bounded XML summary issued by validate_processing/2, including original document geometry metadata."
  @type document_summary :: %{
          required(:document) => NativeElixirPdfUtilities.HtmlToPdf.HtmlParser.dom_tree(),
          required(:source_root) => %{String.t() => String.t()},
          required(:source_nodes) => [
            %{
              attributes: %{String.t() => String.t()},
              tag: String.t(),
              namespace: :svg | :html,
              index: pos_integer(),
              parent: non_neg_integer() | nil,
              children: []
            }
          ],
          required(:expanded_work) => non_neg_integer(),
          optional(atom()) => term()
        }

  @doc false
  @spec validate(term(), term(), HtmlValidator.image_budget() | nil) ::
          {:ok, keyword()} | {:error, {atom(), map()}}
  def validate(svg, raster_options, image_budget) do
    with {:ok, summary} <- validate_processing(svg, %{mode: :image}) do
      validate_dimensions(summary.root, raster_options, image_budget)
    end
  end

  @doc false
  @spec validate_dimensions(map(), term(), HtmlValidator.image_budget() | nil) ::
          {:ok, keyword()} | {:error, {atom(), map()}}
  def validate_dimensions(attributes, options, budget) do
    with {:ok, dimensions, _scale} <- prepare_dimensions(attributes, options, budget),
         do: {:ok, dimensions}
  end

  @doc "Prepares a bounded SVG raster and returns its actual integer sampling scale."
  @spec prepare_dimensions(map(), term(), HtmlValidator.image_budget() | nil) ::
          {:ok, keyword(), pos_integer()} | {:error, {atom(), map()}}
  def prepare_dimensions(attributes, options, budget) do
    scale_option =
      if is_list(options) and Keyword.keyword?(options), do: Keyword.get(options, :scale, 1)

    scale =
      case scale_option do
        {:up_to, maximum} -> maximum
        value -> value
      end

    if is_list(options) and Keyword.keyword?(options) and
         Enum.all?(Keyword.keys(options), &(&1 in [:width, :height, :scale])) and
         is_integer(scale) and scale > 0 do
      with {:ok, {intrinsic_width, intrinsic_height}} <- svg_intrinsic_dimensions(attributes),
           {:ok, {width, height}} <-
             svg_raster_dimensions(options, intrinsic_width, intrinsic_height) do
        # Optional extra density must not exclude a canvas admitted at scale one.
        # Do not adapt explicit scales or relax any raster or aggregate budget.
        scale =
          if match?({:up_to, _}, scale_option) do
            bounded_sampling_scale(width, height, scale)
          else
            scale
          end

        with :ok <- validate_raster_dimensions(width * scale, height * scale, budget),
             do: {:ok, [width: width * scale, height: height * scale], scale}
      end
    else
      Diagnostics.error(
        :style,
        :invalid_document,
        "SVG options accept only width, height and a positive integer scale or {:up_to, scale}",
        source: "SVG"
      )
    end
  rescue
    ArithmeticError ->
      Diagnostics.error(
        :style,
        :invalid_document,
        "SVG dimensions exceed the supported numeric range; reduce dimensions or aspect ratio",
        source: "SVG"
      )
  end

  @doc "Chooses default SVG viewport sampling without charging its later raster allocation."
  @spec default_viewport_dimensions(number(), number()) :: keyword()
  def default_viewport_dimensions(width, height) do
    requested = Limits.get(:svg_raster_scale)
    requested_width = max(ceil(width * requested), 1)
    requested_height = max(ceil(height * requested), 1)

    if max(requested_width, requested_height) <=
         min(Limits.get(:max_raster_dimension), @max_svg_axis) and
         requested_width * requested_height <= Limits.get(:max_raster_pixels) and
         requested_width * requested_height * 4 <= Limits.get(:max_decoded_bytes) and
         png_raster_budget(requested_width, requested_height) == :ok do
      [width: requested_width, height: requested_height]
    else
      scale = bounded_sampling_scale(max(ceil(width), 1), max(ceil(height), 1), requested)
      [width: max(ceil(width * scale), 1), height: max(ceil(height * scale), 1)]
    end
  end

  defp bounded_sampling_scale(width, height, scale) do
    maximum_axis_scale =
      div(min(Limits.get(:max_raster_dimension), @max_svg_axis), max(width, height))

    maximum_pixels =
      min(Limits.get(:max_raster_pixels), div(Limits.get(:max_decoded_bytes), 4))

    maximum_pixel_scale = trunc(:math.sqrt(div(maximum_pixels, width * height)))
    scale = max(1, min(scale, min(maximum_axis_scale, maximum_pixel_scale)))

    if png_raster_budget(width * scale, height * scale) == :ok, do: scale, else: 1
  end

  # Resvg emits a noninterlaced, eight-bit RGBA canvas. Share PNG's work formula
  # so optional extra density cannot make an otherwise bounded decode fail.
  defp png_raster_budget(width, height) do
    row_bytes = width * 4

    NativeElixirPdfUtilities.Validators.PngValidator.validate_working_buffers(
      (row_bytes + 1) * height,
      row_bytes * height,
      row_bytes,
      height
    )
  end

  @doc "Validates and charges the actual SVG raster canvas before native allocation."
  @spec validate_raster_dimensions(term(), term(), HtmlValidator.image_budget() | nil) ::
          :ok | {:error, {atom(), map()}}
  def validate_raster_dimensions(width, height, budget) do
    if is_integer(width) and width > 0 and is_integer(height) and height > 0 do
      with :ok <- if(is_nil(budget), do: :ok, else: HtmlValidator.validate_image_budget(budget)),
           :ok <- validate_svg_raster_budget(width, height),
           :ok <-
             HtmlValidator.reserve_render_resource(
               :max_raster_pixels,
               width * height,
               :style
             ) do
        if budget == nil,
          do: :ok,
          else: HtmlValidator.reserve_decoded_image(budget, width, height, 4)
      end
    else
      Diagnostics.error(
        :style,
        :invalid_document,
        "SVG raster dimensions must be positive integers",
        source: "SVG"
      )
    end
  catch
    {:render_resource_limit, {:error, {reason, diagnostic}}} ->
      {:error,
       {reason,
        Diagnostics.with_context(diagnostic,
          source: "SVG",
          module: __MODULE__,
          operation: :rasterize
        )}}
  end

  @doc "Uses PNG compatibility rendering when the raw planes could exceed conversion limits."
  @spec direct_rgb?(pos_integer(), pos_integer()) :: boolean()
  def direct_rgb?(width, height) do
    width * height * 4 <= Limits.get(:max_output_bytes) and
      png_raster_budget(width, height) == :ok
  end

  @doc "Checks the native color and optional alpha planes against the admitted canvas."
  @spec rgb_result(term(), pos_integer(), pos_integer()) ::
          {:ok, binary(), binary() | nil} | {:error, {atom(), map()}}
  def rgb_result(result, width, height) do
    pixels = width * height

    case result do
      {:ok, %{width: ^width, height: ^height, rgb: rgb, alpha: alpha}}
      when is_binary(rgb) and byte_size(rgb) == pixels * 3 and
             (is_nil(alpha) or (is_binary(alpha) and byte_size(alpha) == pixels)) ->
        {:ok, rgb, alpha}

      {:error, _} ->
        conversion_result(result)

      _ ->
        Diagnostics.error(:style, :invalid_document, "SVG converter returned invalid RGB planes",
          source: "SVG"
        )
    end
  end

  @doc false
  @spec conversion_result(term()) :: {:ok, binary()} | {:error, {atom(), map()}}
  def conversion_result(result) do
    case result do
      {:ok, png} when is_binary(png) ->
        if byte_size(png) <= Limits.get(:max_output_bytes) do
          {:ok, png}
        else
          Diagnostics.error(
            :limits,
            :resource_limit_exceeded,
            "SVG conversion output exceeds max_output_bytes",
            source: "SVG"
          )
        end

      {:error, reason} when is_atom(reason) or is_binary(reason) ->
        message = reason |> to_string() |> String.replace("_", " ")

        Diagnostics.error(:style, :invalid_document, "SVG conversion failed: #{message}",
          source: "SVG"
        )

      _ ->
        Diagnostics.error(
          :style,
          :invalid_document,
          "SVG converter returned an unexpected result",
          source: "SVG"
        )
    end
  end

  @doc false
  @spec validate_processing(term(), term()) ::
          {:ok, document_summary()} | {:error, {atom(), map()}}
  def validate_processing(svg, context) do
    with {:ok, context} <- validate_context(context),
         :ok <- validate_source(svg),
         :ok <- NativeElixirPdfUtilities.Validators.SvgParserWorkValidator.validate(svg) do
      validate_structure(svg, context)
    end
  catch
    {:render_resource_limit, {:error, {reason, diagnostic}}} ->
      {:error,
       {reason,
        Diagnostics.with_context(diagnostic,
          source: "SVG",
          module: __MODULE__,
          operation: :prepare
        )}}
  end

  @doc "Admits original XML before resolving its pending image resources."
  @spec validate_extraction(term()) :: {:ok, document_summary()} | {:error, {atom(), map()}}
  def validate_extraction(svg) do
    with {:ok, context} <- validate_context(%{mode: :inline}),
         :ok <- validate_source(svg),
         :ok <- NativeElixirPdfUtilities.Validators.SvgParserWorkValidator.validate(svg) do
      validate_structure(svg, Map.put(context, :pending_resources?, true))
    end
  catch
    {:render_resource_limit, {:error, {reason, diagnostic}}} ->
      {:error,
       {reason,
        Diagnostics.with_context(diagnostic,
          source: "SVG",
          module: __MODULE__,
          operation: :prepare
        )}}
  end

  @doc false
  @spec validate_context(term()) :: {:ok, map()} | {:error, {atom(), map()}}
  def validate_context(context) do
    case context do
      %{mode: mode} when mode in [:inline, :image, :reference] ->
        parent = Map.get(context, :parent_mode, :inline)
        resources = Map.get(context, :resources, %{})
        fonts = Map.get(context, :fonts, [])

        if parent in [:inline, :image, :reference] and is_map(resources) and is_list(fonts) and
             Enum.all?(
               Map.keys(context),
               &(&1 in [:mode, :parent_mode, :resources, :fonts])
             ) do
          {:ok,
           %{
             mode: mode,
             parent_mode: parent,
             resources: resources,
             fonts: fonts,
             external_resources?: mode != :image and parent != :image
           }}
        else
          Diagnostics.error(
            :options,
            :invalid_options,
            "SVG context accepts processing modes and byte-backed resources/fonts only",
            source: "SVG",
            module: __MODULE__,
            operation: :prepare
          )
        end

      _ ->
        Diagnostics.error(
          :options,
          :invalid_options,
          "SVG processing mode must be :inline, :image or :reference",
          source: "SVG",
          module: __MODULE__,
          operation: :prepare
        )
    end
  end

  defp validate_source(svg) do
    max_input_bytes = Limits.get(:max_input_bytes)

    cond do
      not is_binary(svg) ->
        Diagnostics.error(:style, :invalid_document, "SVG source must be a UTF-8 binary",
          source: "SVG"
        )

      byte_size(svg) > max_input_bytes ->
        Diagnostics.error(
          :limits,
          :resource_limit_exceeded,
          "SVG source exceeds max_input_bytes (#{max_input_bytes}-byte limit)",
          source: "SVG"
        )

      true ->
        HtmlValidator.reserve_render_resource(:max_input_bytes, byte_size(svg), :style)

        if String.valid?(svg) do
          :ok
        else
          Diagnostics.error(:style, :invalid_document, "SVG source must be valid UTF-8",
            source: "SVG"
          )
        end
    end
  end

  defp validate_structure(svg, context) do
    # Reject both DTD events because a bare DOCTYPE emits only endDTD in xmerl.
    state = %{
      depth: 0,
      nodes: 0,
      paths: 0,
      filters: 0,
      references: 0,
      root: nil,
      source_root: nil,
      styles: [],
      stylesheet_layers: false,
      converter_features: MapSet.new(),
      stack: [],
      context: context,
      elements: MapSet.new(),
      images: 0,
      ids: %{},
      graph: %{},
      path_costs: %{},
      text_costs: %{},
      position_costs: %{},
      text_by_node: %{},
      hrefs: [],
      text: [],
      geometry: [],
      source_nodes: [],
      xml_tree: HtmlTree.new(%{text: svg, line: 1, column: 1}),
      namespace_declarations: %{},
      opacity_layers: 0,
      nested_viewports: 0,
      clip_references: 0,
      surface_costs: %{}
    }

    # DTD events are rejected before declarations can introduce entities;
    # external DTD loading is also disabled. Keep strict undeclared-entity
    # handling, since entity-disabling options preserve invalid references.
    result =
      :xmerl_sax_parser.stream(svg, [
        # DTD callbacks reject declarations before use; retain external entity
        # denial without skip_external_dtd's permissive undeclared references.
        :disallow_entities,
        {:external_entities, :none},
        {:event_fun, &validate_event/3},
        {:event_state, state}
      ])

    case result do
      {:ok, %{root: attributes} = summary, rest} when is_map(attributes) ->
        if Regex.match?(~r/\A(?:[ \t\r\n]|<!--(?:[^-]|-(?!-))*-->)*\z/u, rest) do
          validate_expansion(
            summary
            |> Map.put(:document, HtmlTree.fetch(summary.xml_tree, summary.xml_tree.root))
            |> Map.drop([:xml_tree, :namespace_declarations])
          )
        else
          Diagnostics.error(
            :style,
            :invalid_document,
            "SVG has trailing content after its root",
            source: "SVG"
          )
        end

      {:svg_validation, _location, error, _tags, _state} ->
        error

      {:render_resource_limit, _location, {:error, {reason, diagnostic}}, _tags, _state} ->
        {:error,
         {reason,
          Diagnostics.with_context(diagnostic,
            source: "SVG",
            module: __MODULE__,
            operation: :prepare
          )}}

      {:fatal_error, {_file, _entity, line}, message, _tags, _state} ->
        Diagnostics.error(
          :style,
          :invalid_document,
          "SVG XML is malformed: #{to_string(message)}",
          source: "SVG",
          line: line
        )
    end
  end

  # The converter ignores this authored SVG property, including stylesheet
  # declarations. Record it during source admission so invisible content and
  # independent image documents receive the same explicit limitation.
  defp non_scaling_stroke_css?(css) do
    css = NativeElixirPdfUtilities.HtmlToPdf.CssParser.strip_comments(css)

    Regex.match?(
      ~r/(?:\A|[;{])\s*vector-effect\s*:\s*non-scaling-stroke\s*(?:!\s*important\s*)?(?=[;}]|\z)/i,
      css
    )
  end

  defp validate_event(event, {_file, _entity, line}, state) do
    case event do
      {:startDTD, _name, _public, _system} ->
        reject("SVG resource references are not authorized; remove DTD/entity declarations", line)

      :endDTD ->
        reject("SVG resource references are not authorized; remove DTD/entity declarations", line)

      {:startPrefixMapping, prefix, uri} ->
        key = if prefix == [], do: "xmlns", else: "xmlns:" <> to_string(prefix)

        %{
          state
          | namespace_declarations: Map.put(state.namespace_declarations, key, to_string(uri))
        }

      {:startElement, uri, local, {prefix, _local}, attributes} ->
        name = to_string(local)
        attribute_names = Enum.map(attributes, fn {uri, _prefix, key, _value} -> {uri, key} end)

        if length(Enum.uniq(attribute_names)) != length(attribute_names),
          do: reject("SVG attributes must have unique expanded namespace/name pairs", line)

        attrs =
          attributes
          |> Enum.filter(fn {uri, _prefix, _key, _value} -> uri == [] end)
          |> Map.new(fn {_uri, _prefix, key, value} ->
            {to_string(key), to_string(value)}
          end)

        attrs =
          Enum.reduce(attributes, attrs, fn {attribute_uri, _prefix, key, value}, attrs ->
            if to_string(attribute_uri) == "http://www.w3.org/XML/1998/namespace" and
                 to_string(key) == "space",
               do: Map.put(attrs, "xml:space", to_string(value)),
               else: attrs
          end)

        namespace =
          case to_string(uri) do
            "http://www.w3.org/1999/xhtml" -> :html
            value when value in ["", "http://www.w3.org/2000/svg"] -> :svg
            _ -> reject("SVG elements must use the SVG or XHTML namespace", line)
          end

        parent = List.first(state.stack)

        if namespace == :html do
          case parent do
            %{namespace: :svg, name: integration}
            when integration in ["foreignObject", "desc", "title"] ->
              html_context = if integration == "foreignObject", do: "div", else: "span"

              if not HtmlValidator.valid_html_child?(html_context, name),
                do:
                  reject(
                    "SVG #{integration} requires #{if html_context == "div", do: "flow", else: "phrasing"} HTML content",
                    line
                  )

            %{namespace: :html, name: html_parent} ->
              if not HtmlValidator.valid_html_child?(html_parent, name),
                do: reject("invalid HTML child #{name} in SVG #{html_parent}", line)

            _ ->
              reject("XHTML content requires an SVG integration point", line)
          end
        else
          if match?(%{namespace: :html}, parent) and name != "svg",
            do: reject("HTML content may re-enter SVG only through an svg element", line)
        end

        policy_result =
          with :ok <- ForeignContentValidator.validate_static_input(namespace, name, attributes) do
            if namespace == :html,
              do: HtmlValidator.validate_html_element_attributes(name, attrs),
              else: :ok
          end

        case policy_result do
          :ok ->
            :ok

          {:error, {reason, diagnostic}} ->
            throw(
              {:svg_validation,
               Diagnostics.error(:style, reason, diagnostic.message,
                 source: "SVG",
                 line: line,
                 module: __MODULE__,
                 operation: :rasterize
               )}
            )
        end

        if namespace == :svg do
          case NativeElixirPdfUtilities.Validators.SvgFilterValidator.validate_source_attributes(
                 name,
                 attrs
               ) do
            :ok ->
              :ok

            {:error, {reason, diagnostic}} ->
              throw(
                {:svg_validation,
                 Diagnostics.error(diagnostic.stage, reason, diagnostic.message,
                   module: Map.get(diagnostic, :module),
                   operation: Map.get(diagnostic, :operation),
                   source: Map.get(diagnostic, :source),
                   line: line
                 )}
              )
          end
        end

        if state.root == nil and
             (name != "svg" or to_string(uri) not in ["", "http://www.w3.org/2000/svg"]) do
          reject("SVG document must have an svg root", line)
        end

        hrefs =
          for {uri, _prefix, key, value} <- attributes,
              to_string(uri) in ["", "http://www.w3.org/1999/xlink"],
              to_string(key) == "href",
              do: String.trim(to_string(value))

        # Navigation is inert in converter image artwork. Validate its source
        # URL through the shared policy without treating it as an image fetch.
        if name == "a" do
          Enum.each(hrefs, fn href ->
            case HtmlValidator.validate_static_url_attributes(%{"href" => href}) do
              :ok ->
                :ok

              {:error, {reason, diagnostic}} ->
                throw(
                  {:svg_validation,
                   Diagnostics.error(diagnostic.stage, reason, diagnostic.message,
                     module: Map.get(diagnostic, :module),
                     operation: Map.get(diagnostic, :operation),
                     source: Map.get(diagnostic, :source),
                     line: line
                   )}
                )
            end
          end)
        end

        resource_hrefs =
          if name == "a",
            do: [],
            else: hrefs

        if (name in ["image", "feImage"] and not state.context.external_resources?) or
             Enum.any?(resource_hrefs, fn value ->
               not String.starts_with?(value, "#") and
                 (name not in ["image", "feImage"] or
                    not state.context.external_resources? or
                    (not Map.get(state.context, :pending_resources?, false) and
                       not Map.has_key?(state.context.resources, value)))
             end) do
          reject(
            "SVG resource references are not authorized; use self-contained shapes and internal #id references",
            line
          )
        end

        Enum.each(attributes, fn {uri, _prefix, key, value} ->
          if uri == [] and
               to_string(key) in [
                 "style",
                 "fill",
                 "stroke",
                 "filter",
                 "clip-path",
                 "mask",
                 "marker",
                 "marker-start",
                 "marker-mid",
                 "marker-end",
                 "marker-segment",
                 "marker-pattern",
                 "cursor"
               ] do
            validate_css_references(to_string(value), line)
          end
        end)

        if Enum.any?(
             Enum.reject(
               resource_hrefs,
               &((Map.get(state.context, :pending_resources?, false) or
                    Map.get(state.context.resources, &1) == :pending) and
                   not Regex.match?(~r/^(?:javascript|vbscript):/i, &1))
             ),
             &Regex.match?(~r/^(?:javascript|vbscript|data|file|https?):|^\/\//i, &1)
           ),
           do:
             reject(
               "SVG active URLs and backend file/network references are not authorized",
               line
             )

        # Marker subtrees are genuine reused geometry in every rendering mode.
        # Their local references use the existing graph, depth and work policy,
        # so recursive artwork cannot be silently dropped by the native parser.
        paint_properties =
          ~w(marker marker-start marker-mid marker-end mask filter) ++
            if(state.context.mode == :inline, do: ~w(clip-path fill stroke), else: [])

        paint_hrefs =
          Enum.flat_map(paint_properties, fn property ->
            case NativeElixirPdfUtilities.Validators.SvgStyleValidator.parse(
                   property,
                   Map.get(attrs, property, "none")
                 ) do
              {:ok, {kind, id}} when kind in [:fragment, :paint_server] ->
                [{"#" <> id, property}]

              _ ->
                []
            end
          end)

        position_work = 0

        paths =
          byte_size(Map.get(attrs, "d", "")) + byte_size(Map.get(attrs, "points", "")) +
            if(name == "textPath", do: byte_size(Map.get(attrs, "path", "")), else: 0)

        index = state.nodes + 1

        xml_attributes =
          Map.new(attributes, fn {_uri, prefix, key, value} ->
            name =
              if prefix == [],
                do: to_string(key),
                else: to_string(prefix) <> ":" <> to_string(key)

            {name, to_string(value)}
          end)
          |> Map.merge(state.namespace_declarations)

        attribute_namespaces =
          Map.new(
            for {uri, prefix, key, _value} <- attributes, uri != [] do
              name = to_string(prefix) <> ":" <> to_string(key)

              {name,
               %{prefix: to_string(prefix), local_name: to_string(key), namespace: to_string(uri)}}
            end
          )

        {xml_tree, xml_id} =
          HtmlTree.insert(
            state.xml_tree,
            if(parent, do: parent.xml_id, else: state.xml_tree.root),
            %{
              type: :element,
              namespace: namespace,
              tag: name,
              xml_name: if(prefix == [], do: name, else: to_string(prefix) <> ":" <> name),
              attributes: xml_attributes,
              attribute_namespaces: attribute_namespaces,
              attribute_order: Map.keys(xml_attributes),
              source: %{text: "", line: line, column: 1},
              children: []
            }
          )

        id = Map.get(attrs, "id")
        if id != nil and Map.has_key?(state.ids, id), do: reject("SVG IDs must be unique", line)
        graph = Map.put(state.graph, index, [])
        graph = if parent == nil, do: graph, else: Map.update!(graph, parent.index, &[index | &1])
        HtmlValidator.reserve_render_resource(:max_entries, 1, :style)
        HtmlValidator.reserve_render_resource(:max_input_bytes, paths, :style)

        HtmlValidator.reserve_render_resource(
          :max_entries,
          if(String.starts_with?(name, "fe"), do: 1, else: 0),
          :style
        )

        HtmlValidator.reserve_render_resource(
          :max_entries,
          length(hrefs) + length(paint_hrefs),
          :style
        )

        opacity_layer =
          if namespace == :svg and Map.get(attrs, "clip-path", "none") == "none" and
               Map.has_key?(attrs, "opacity") and
               NativeElixirPdfUtilities.Validators.SvgStyleValidator.parse(
                 "opacity",
                 attrs["opacity"]
               ) != {:ok, 1.0},
             do: 1,
             else: 0

        state = %{
          state
          | stack: [
              %{namespace: namespace, name: name, index: index, xml_id: xml_id} | state.stack
            ],
            xml_tree: xml_tree,
            namespace_declarations: %{},
            converter_features:
              if(
                namespace == :svg and
                  (String.trim(Map.get(attrs, "vector-effect", "")) == "non-scaling-stroke" or
                     non_scaling_stroke_css?(Map.get(attrs, "style", ""))),
                do: MapSet.put(state.converter_features, :non_scaling_stroke),
                else: state.converter_features
              ),
            source_root:
              if(state.root == nil,
                do:
                  Map.new(
                    for {uri, _prefix, key, value} <- attributes,
                        to_string(uri) == "",
                        do: {to_string(key), to_string(value)}
                  ),
                else: state.source_root
              ),
            source_nodes: [
              %{
                tag: name,
                namespace: namespace,
                attributes: attrs,
                children: [],
                index: index,
                parent: if(parent, do: parent.index, else: nil)
              }
              | state.source_nodes
            ],
            elements: MapSet.put(state.elements, {namespace, name}),
            geometry:
              if(state.context.mode == :inline and namespace == :svg,
                do: [
                  %{
                    type: :element,
                    namespace: :svg,
                    tag: name,
                    attributes:
                      if(
                        name in ~w(use image feImage textPath a) and
                          not Map.has_key?(attrs, "href") and
                          hrefs != [],
                        do: Map.put(attrs, "href", hd(hrefs)),
                        else: attrs
                      ),
                    children: [],
                    svg_index: index
                  }
                  | state.geometry
                ],
                else: state.geometry
              ),
            surface_costs:
              Map.put(state.surface_costs, index, %{
                opacity: opacity_layer,
                clip:
                  if(namespace == :svg and Map.get(attrs, "clip-path", "none") != "none",
                    do: 1,
                    else: 0
                  ),
                viewport:
                  if(
                    namespace == :svg and
                      (name == "symbol" or (name == "svg" and state.root != nil)),
                    do: 1,
                    else: 0
                  )
              }),
            opacity_layers: state.opacity_layers + opacity_layer,
            clip_references:
              state.clip_references +
                if(namespace == :svg and Map.get(attrs, "clip-path", "none") != "none",
                  do: 1,
                  else: 0
                ),
            nested_viewports:
              state.nested_viewports +
                if(namespace == :svg and name == "svg" and state.root != nil, do: 1, else: 0),
            images: state.images + if(name in ~w(image feImage), do: 1, else: 0),
            ids: if(id == nil, do: state.ids, else: Map.put(state.ids, id, index)),
            graph: graph,
            path_costs: Map.put(state.path_costs, index, paths),
            text_costs: Map.put(state.text_costs, index, 0),
            position_costs: Map.put(state.position_costs, index, position_work),
            hrefs:
              Enum.map(hrefs, &{index, &1, line, name}) ++
                Enum.map(paint_hrefs, fn {href, property} -> {index, href, line, property} end) ++
                state.hrefs,
            depth: state.depth + 1,
            nodes: state.nodes + 1,
            styles: if(name == "style", do: [[] | state.styles], else: state.styles),
            paths: state.paths + paths,
            filters: state.filters + if(String.starts_with?(name, "fe"), do: 1, else: 0),
            references: state.references + length(hrefs) + length(paint_hrefs),
            root:
              state.root ||
                Map.put(Map.delete(attrs, "viewbox"), "viewbox", Map.get(attrs, "viewBox"))
        }

        for {key, count} <- [
              {:max_entries, state.nodes},
              {:max_depth, state.depth},
              {:max_input_bytes, state.paths},
              {:max_entries, state.filters},
              {:max_entries, state.references}
            ] do
          if count > Limits.get(key) do
            throw(
              {:svg_validation,
               Diagnostics.error(:limits, :resource_limit_exceeded, "SVG exceeds #{key}",
                 source: "SVG",
                 line: line
               )}
            )
          end
        end

        state

      {:endElement, _uri, local, _name} ->
        state =
          if to_string(local) == "style" and
               non_scaling_stroke_css?(
                 state.styles
                 |> hd()
                 |> Enum.reverse()
                 |> IO.iodata_to_binary()
               ),
             do: %{
               state
               | converter_features: MapSet.put(state.converter_features, :non_scaling_stroke)
             },
             else: state

        {styles, stylesheet_layers} =
          if to_string(local) == "style" do
            [chunks | rest] = state.styles
            css = chunks |> Enum.reverse() |> IO.iodata_to_binary()
            validate_css_references(css, line)
            {rest, state.stylesheet_layers or css_layer?(css)}
          else
            {state.styles, state.stylesheet_layers}
          end

        {xml_tree, _node} = HtmlTree.close(state.xml_tree, hd(state.stack).xml_id)

        %{
          state
          | depth: state.depth - 1,
            styles: styles,
            stylesheet_layers: stylesheet_layers,
            stack: tl(state.stack),
            xml_tree: xml_tree
        }

      {:processingInstruction, target, _data} ->
        reject("SVG processing instructions are not supported: #{to_string(target)}", line)

      {:characters, characters} ->
        {xml_tree, _id} =
          HtmlTree.insert(
            state.xml_tree,
            hd(state.stack).xml_id,
            %{
              type: :text,
              text: to_string(characters),
              source: %{text: "", line: line, column: 1}
            }
          )

        state = %{state | xml_tree: xml_tree}

        state =
          if Enum.any?(state.stack, &(&1.namespace == :svg and &1.name == "text")) do
            [%{index: index} | _] = state.stack
            text = to_string(characters)

            %{
              state
              | text: [text | state.text],
                text_by_node: Map.update(state.text_by_node, index, text, &(&1 <> text)),
                text_costs:
                  Map.update!(state.text_costs, index, &(&1 + length(String.to_charlist(text))))
            }
          else
            state
          end

        case state.styles do
          [] -> state
          [chunks | rest] -> %{state | styles: [[to_string(characters) | chunks] | rest]}
        end

      _ ->
        state
    end
  end

  defp validate_expansion(summary) do
    graph =
      Enum.reduce(summary.hrefs, summary.graph, fn {index, href, line, name}, graph ->
        case href do
          "#" <> id when name != "a" ->
            case Map.fetch(summary.ids, id) do
              {:ok, target} ->
                Map.update!(graph, index, &[target | &1])

              :error ->
                if name in ~w(mask filter) do
                  node = Enum.find(summary.source_nodes, &(&1.index == index))

                  throw(
                    {:svg_validation,
                     Diagnostics.error(
                       :layout,
                       :invalid_document,
                       "SVG #{node.tag} #{name} reference ##{id} has no target",
                       source: node.tag <> " " <> name,
                       line: line,
                       module: __MODULE__,
                       operation: :prepare
                     )}
                  )
                else
                  reject("SVG reference ##{id} has no target", line)
                end
            end

          _ ->
            graph
        end
      end)

    layer_nodes =
      if summary.images > 0 do
        for node <- summary.source_nodes,
            node.namespace == :svg and
              (node.tag in ~w(marker mask filter feImage symbol) or
                 (node.tag == "svg" and node.parent != nil) or
                 Map.fetch!(summary.surface_costs, node.index).opacity > 0 or
                 Enum.any?(
                   ~w(clip-path mask filter),
                   &(Map.get(node.attributes, &1, "none") != "none")
                 ) or
                 Map.get(node.attributes, "mix-blend-mode", "normal") != "normal" or
                 Map.get(node.attributes, "isolation") == "isolate" or
                 String.contains?(Map.get(node.attributes, "preserveAspectRatio", ""), "slice") or
                 css_layer?(Map.get(node.attributes, "style", ""))),
            into: MapSet.new(),
            do: node.index
      else
        MapSet.new()
      end

    # Every authored node and every reused subtree charges the same outer scope.
    work =
      visit_expansion(
        [
          {1, MapSet.new(), 1,
           if(summary.images > 0 and summary.stylesheet_layers, do: :layer, else: :canvas)}
        ],
        graph,
        summary.path_costs,
        summary.text_costs,
        summary.position_costs,
        %{
          nodes: 0,
          positions: 0,
          paths: 0,
          counts: %{},
          layer_nodes: layer_nodes,
          pattern_nodes:
            MapSet.new(for n <- summary.source_nodes, n.tag == "pattern", do: n.index),
          image_nodes:
            MapSet.new(for n <- summary.source_nodes, n.tag in ~w(image feImage), do: n.index),
          isolated_images: %{},
          patterned_images: %{}
        }
      )

    costs =
      Enum.reduce(work.counts, %{opacity: 0, clip: 0, viewport: 0}, fn {index, count}, total ->
        cost = Map.fetch!(summary.surface_costs, index)
        Map.new(total, fn {key, amount} -> {key, amount + Map.fetch!(cost, key) * count} end)
      end)

    {:ok,
     Map.merge(summary, %{
       expanded_work: work.nodes,
       expanded_position_work: work.positions,
       expanded_path_bytes: work.paths,
       expansion_counts: work.counts,
       isolated_images: work.isolated_images,
       patterned_images: work.patterned_images,
       opacity_layers: costs.opacity,
       clip_references: costs.clip,
       nested_viewports: costs.viewport
     })}
  catch
    {:svg_validation, error} -> error
  end

  # Escapes and comments can obscure CSS property names. Keep uncertain
  # declarations within the native isolated-layer bound.
  defp css_layer?(css) do
    css != "" and
      Regex.match?(
        ~r/(?:^|[;{\s])(?:opacity|clip-path|mask|filter|mix-blend-mode|isolation|overflow|all)\s*:|\\|\/\*/iu,
        css
      )
  end

  defp visit_expansion(pending, graph, path_costs, text_costs, position_costs, work) do
    case pending do
      [] ->
        work

      [{index, ancestors, depth, target} | rest] ->
        paths = Map.fetch!(path_costs, index)
        node_work = 1 + Map.fetch!(text_costs, index)
        positions = Map.fetch!(position_costs, index)

        cond do
          MapSet.member?(ancestors, index) ->
            reject("SVG reference cycle is not supported", 1)

          depth > Limits.get(:max_depth) ->
            reject("SVG reference expansion exceeds max_depth", 1)

          work.nodes + node_work + work.positions + positions >
              Limits.get(:max_work) ->
            throw(
              {:svg_validation,
               Diagnostics.error(
                 :limits,
                 :resource_limit_exceeded,
                 "SVG exceeds max_work",
                 source: "SVG"
               )}
            )

          work.paths + paths > Limits.get(:max_decoded_bytes) ->
            throw(
              {:svg_validation,
               Diagnostics.error(
                 :limits,
                 :resource_limit_exceeded,
                 "SVG exceeds max_decoded_bytes",
                 source: "SVG"
               )}
            )

          true ->
            HtmlValidator.reserve_render_resource(
              :max_work,
              node_work + if(Map.has_key?(work.counts, index), do: positions, else: 0),
              :style
            )

            HtmlValidator.reserve_render_resource(:max_decoded_bytes, paths, :style)
            ancestors = MapSet.put(ancestors, index)

            target =
              cond do
                target == :pattern or MapSet.member?(work.pattern_nodes, index) -> :pattern
                target == :layer or MapSet.member?(work.layer_nodes, index) -> :layer
                true -> :canvas
              end

            image? = MapSet.member?(work.image_nodes, index)
            children = Enum.map(Map.fetch!(graph, index), &{&1, ancestors, depth + 1, target})

            visit_expansion(children ++ rest, graph, path_costs, text_costs, position_costs, %{
              work
              | nodes: work.nodes + node_work,
                positions: work.positions + positions,
                paths: work.paths + paths,
                counts: Map.update(work.counts, index, 1, &(&1 + 1)),
                isolated_images:
                  if(image? and target != :canvas,
                    do: Map.update(work.isolated_images, index, 1, &(&1 + 1)),
                    else: work.isolated_images
                  ),
                patterned_images:
                  if(image? and target == :pattern,
                    do: Map.update(work.patterned_images, index, 1, &(&1 + 1)),
                    else: work.patterned_images
                  )
            })
        end
    end
  end

  defp validate_css_references(value, line) do
    if String.contains?(value, "\\") or
         Regex.match?(~r/@import\b|url\(\s*["']?(?!\s*["']?#)[^)]/iu, value) do
      reject(
        "SVG external CSS resources and escaped resource references are not authorized",
        line
      )
    end
  end

  defp reject(message, line) do
    throw(
      {:svg_validation,
       Diagnostics.error(:style, :invalid_document, message, source: "SVG", line: line)}
    )
  end

  defp svg_intrinsic_dimensions(values) do
    with {:ok, view_box} <- svg_view_box(Map.get(values, "viewbox")),
         {:ok, width} <- svg_intrinsic_length(Map.get(values, "width"), view_box, 0),
         {:ok, height} <- svg_intrinsic_length(Map.get(values, "height"), view_box, 1) do
      # A positive BEAM float can round to zero in the native renderer's f32 geometry.
      if <<min(width, height)::float-32>> == <<0::32>> do
        Diagnostics.error(
          :style,
          :invalid_document,
          "SVG conversion failed: invalid size below the renderer's numeric range",
          source: "SVG"
        )
      else
        {:ok, {width, height}}
      end
    else
      _ ->
        Diagnostics.error(
          :style,
          :invalid_document,
          "SVG source must contain valid intrinsic dimensions or a viewBox within the supported numeric range",
          source: "SVG"
        )
    end
  end

  defp svg_view_box(value) do
    case NativeElixirPdfUtilities.Validators.SvgViewportValidator.view_box(value) do
      {:ok, nil} -> {:ok, nil}
      {:ok, {_x, _y, width, height}} when width > 0 and height > 0 -> {:ok, {width, height}}
      _ -> :error
    end
  end

  defp svg_intrinsic_length(value, view_box, index) do
    case value do
      nil ->
        svg_view_box_length(view_box, index)

      value when is_binary(value) ->
        normalized = String.trim(value)

        case Regex.run(
               ~r/^([+]?(?:\d+(?:\.\d*)?|\.\d+)(?:e[+-]?\d+)?)(px|pt|pc|mm|cm|in|q)?$/iu,
               normalized
             ) do
          [_, number] ->
            case parse_svg_number(number) do
              {:ok, number} when number > 0 -> {:ok, number}
              _ -> :error
            end

          [_, number, unit] ->
            case parse_svg_number(number) do
              {:ok, number} when number > 0 ->
                {:ok, number * svg_pixels_per_unit(String.downcase(unit))}

              _ ->
                :error
            end

          _ ->
            case Regex.run(~r/^([+]?(?:\d+(?:\.\d*)?|\.\d+))%$/u, normalized) do
              [_, percentage] ->
                with {:ok, percentage} when percentage > 0 <- parse_svg_number(percentage),
                     {:ok, base} <- svg_view_box_length(view_box, index) do
                  {:ok, base * percentage / 100.0}
                else
                  _ -> :error
                end

              _ ->
                :error
            end
        end
    end
  end

  defp parse_svg_number(value) do
    case HtmlValidator.parse_number(value) do
      {number, ""} -> {:ok, number}
      _ -> :error
    end
  end

  defp svg_view_box_length(view_box, index) do
    case {view_box, index} do
      {{width, _height}, 0} -> {:ok, width}
      {{_width, height}, 1} -> {:ok, height}
      {nil, _index} -> :error
    end
  end

  defp svg_pixels_per_unit(unit) do
    case unit do
      "px" -> 1.0
      "pt" -> 96.0 / 72.0
      "pc" -> 16.0
      "mm" -> 96.0 / 25.4
      "cm" -> 96.0 / 2.54
      "in" -> 96.0
      "q" -> 96.0 / 101.6
    end
  end

  @doc """
  Returns root attribute overrides for an explicit two-dimensional image
  viewport. Authored viewBox and preserveAspectRatio retain SVG fitting rules;
  an image without a viewBox stretches its intrinsic canvas under object-fit fill.

  Returns `:ok` with `nil` overrides when the target aspect already matches the
  intrinsic canvas within device-pixel rounding, so unchanged sources keep
  their exact authored transport.
  """
  @spec stretch_viewport_attributes(map(), term(), term()) ::
          {:ok, map() | nil} | {:error, {atom(), map()}}
  def stretch_viewport_attributes(attributes, width, height) do
    case {width, height} do
      {width, height}
      when is_integer(width) and width > 0 and is_integer(height) and height > 0 ->
        with {:ok, {intrinsic_width, intrinsic_height}} <-
               svg_intrinsic_dimensions(attributes) do
          cond do
            abs(width * intrinsic_height - height * intrinsic_width) <= max(width, height) ->
              {:ok, nil}

            Map.has_key?(attributes, "viewBox") ->
              {:ok, %{"width" => Integer.to_string(width), "height" => Integer.to_string(height)}}

            true ->
              {:ok,
               %{
                 "width" => Integer.to_string(width),
                 "height" => Integer.to_string(height),
                 "viewBox" => "0 0 #{intrinsic_width} #{intrinsic_height}",
                 "preserveAspectRatio" => "none"
               }}
          end
        end

      _ ->
        {:ok, nil}
    end
  end

  defp svg_raster_dimensions(raster_options, intrinsic_width, intrinsic_height) do
    width = Keyword.get(raster_options, :width)
    height = Keyword.get(raster_options, :height)

    case {width, height} do
      {width, height}
      when is_integer(width) and width > 0 and is_integer(height) and height > 0 ->
        {:ok, {width, height}}

      {width, nil} when is_integer(width) and width > 0 ->
        {:ok, {width, max(round(width * intrinsic_height / intrinsic_width), 1)}}

      {nil, height} when is_integer(height) and height > 0 ->
        {:ok, {max(round(height * intrinsic_width / intrinsic_height), 1), height}}

      {nil, nil} ->
        {:ok, {max(round(intrinsic_width), 1), max(round(intrinsic_height), 1)}}

      _ ->
        Diagnostics.error(
          :style,
          :invalid_document,
          "SVG raster dimensions must be positive integers"
        )
    end
  end

  defp validate_svg_raster_budget(width, height) do
    max_dimension = Limits.get(:max_raster_dimension)
    max_pixels = Limits.get(:max_raster_pixels)

    cond do
      width > max_dimension or height > max_dimension ->
        Diagnostics.error(
          :limits,
          :resource_limit_exceeded,
          "SVG raster dimensions #{width}x#{height} exceed max_raster_dimension (#{max_dimension}-pixel per-axis limit)",
          source: "SVG",
          module: __MODULE__,
          operation: :rasterize
        )

      width * height > max_pixels ->
        Diagnostics.error(
          :limits,
          :resource_limit_exceeded,
          "SVG raster dimensions #{width}x#{height} exceed max_raster_pixels (#{max_pixels}-pixel limit)",
          source: "SVG",
          module: __MODULE__,
          operation: :rasterize
        )

      width > 0x7FFFFFFF or height > 0x7FFFFFFF ->
        # PNG dimensions and the renderer's signed geometry are fixed format bounds.
        Diagnostics.error(
          :style,
          :invalid_document,
          "SVG raster dimensions exceed the PNG signed 31-bit dimension range",
          source: "SVG"
        )

      width > @max_svg_axis or height > @max_svg_axis ->
        Diagnostics.error(
          :limits,
          :resource_limit_exceeded,
          "SVG raster dimensions #{width}x#{height} exceed the renderer's #{@max_svg_axis}-pixel per-axis limit",
          source: "SVG",
          module: __MODULE__,
          operation: :rasterize
        )

      true ->
        :ok
    end
  end
end
