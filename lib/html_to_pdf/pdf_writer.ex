defmodule NativeElixirPdfUtilities.HtmlToPdf.PdfWriter do
  @moduledoc """
  PDF writer stage for the native HTML-to-PDF renderer.

  This module is the low-level PDF byte writer used by the HTML renderer. It
  supports one or more pages containing built-in or embedded-font text boxes,
  simple rectangle fills, borders, URI and same-document link annotations, and PNG/JPEG image
  XObjects.
  """

  alias NativeElixirPdfUtilities.HtmlToPdf.TaggedPdfWriter
  alias NativeElixirPdfUtilities.HtmlToPdf.DrawingGeometry
  alias NativeElixirPdfUtilities.HtmlToPdf.PageGeometry
  alias NativeElixirPdfUtilities.HtmlToPdf.Font
  alias NativeElixirPdfUtilities.HtmlToPdf.FontCache
  alias NativeElixirPdfUtilities.HtmlToPdf.TrueTypeSubset
  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.InfoCodec
  alias NativeElixirPdfUtilities.Pdf.OutlineBuilder
  alias NativeElixirPdfUtilities.Limits
  alias NativeElixirPdfUtilities.Validators.HtmlValidator
  alias NativeElixirPdfUtilities.Validators.WriterValidator

  # CSS defines one pixel as 1/96 inch, which is a fixed 0.75 PDF points.
  @css_pixel_points 0.75
  # One unit of the writer's four-decimal output precision resolves raster ties.
  @raster_boundary_bias 0.0001
  # The Adobe CMap format fixes character-mapping sections at no more than 100 entries.
  @cmap_section_size 100

  @type page :: NativeElixirPdfUtilities.HtmlToPdf.Pagination.page()
  @type render_option :: NativeElixirPdfUtilities.HtmlToPdf.render_option()
  @type error_reason ::
          :invalid_document
          | :invalid_form
          | :invalid_options
          | :invalid_outlines
          | :invalid_pdf_input
          | :resource_limit_exceeded
          | :unsupported_form
          | :unsupported_html
          | :unsupported_pdf_feature

  @doc """
  Renders paginated drawing instructions to a PDF binary.

  Omit `pdf_version:` or pass integer `1` to write PDF 1.7.
  Pass integer `2` to write PDF 2.0.

  Embedded-font text boxes may supply `:glyph_ids`, one positive glyph ID for
  each Unicode scalar in `:text`. These explicit runs paint selected glyphs
  without Latin ligature shaping or automatic kerning, and retain their original
  Unicode in ToUnicode mappings. The selected outlines and widths, cumulative
  font work, and fixed PDF CID bound are validated before writing.
  Explicit runs may also supply `:glyph_advances`, one bounded advance in PDF
  points per glyph, for previously shaped text. These advances replace the
  font's nominal widths; zero-size text requires zero advances.
  Text may supply `:glyph_basis` as `{a, b, c, d}` to orient its glyph outlines
  using a bounded, nondegenerate linear transform around each text baseline.
  Linear coefficients retain their precision, including small compression factors.
  A stroked rectangle may use `shape: :wave` with no fill or corner radius.
  Its cubic stroke is clipped to the rectangle; `:wave_offset` shifts its phase
  by a bounded point length. Its stroke width controls the wave proportions.
  `:word_spacing` adds a bounded point length at word separators. Explicit
  zero-size glyph runs require zero word spacing as well.

  Text and image paint can carry `:text_baseline_offset` in points. CSS paint
  snaps the original baseline before adding this offset, keeping fractional
  shadow and emphasis placement independent of the page's pixel-grid phase.

  A `:glyph_group` box contains `:actual_text` and a list of text `:boxes`.
  Its painted pieces share one PDF replacement string, so an assembled symbol
  can be extracted once. Nested groups must also contain only text pieces.

  Text and image links may supply `:link_destination` as
  `{:xyz, page_number, x, y}` using one-based pages and PDF bottom-left points.
  The validator checks the referenced page and its bounds. The writer emits an
  explicit PDF destination using the actual page object reference. Prepared HTML
  target identities must first pass through pagination; they are not writer inputs.

  A `:link_region` has positive point dimensions and a URI or explicit destination.
  It creates an annotation over real content already painted by a Form and emits no drawing instructions.
  Its optional `:link_quad_points` contains eight local coordinates in PDF viewer
  order, top-left, top-right, bottom-left, bottom-right. The convex region must
  fit its rectangle. Group transforms and clips preserve the actual hit region.

  A `:drawing_group` contains non-negative local `:width` and `:height`, a
  six-value `:transform` tuple, optional `:baseline` within its height, optional
  rectangular `:clip`, and child `:boxes`. Coordinates are PDF points measured
  from the local bottom-left. Nondegenerate affine matrices support translation,
  scaling, rotation, skew and reflection. It composes text,
  rectangles, images, glyph groups and nested drawing groups. Clips use local
  coordinates and intersect ancestor clips; linked text receives the same
  transform and visible intersection. A zero dimension prepares an empty clip.
  Dimensions alone do not clip nondegenerate groups. Rotation, skew and
  reflection retain actual transformed clips and link quadrilaterals. Raw
  grouped form controls return explicit diagnostics. Prepared child
  viewports carry validator-issued fields separately, preserving their document
  names, owners, actual clipped widgets and genuine appearance paint.
  Group depth and all nested drawing instructions use shared resource limits.
  A group whose CSS filter references a missing same-document definition returns
  `:unsupported_html`. The diagnostic's `:source` identifies the filter reference.

  Text and image links may supply `:link_destination` as
  `{:xyz, page_number, x, y}` using one-based pages and PDF bottom-left points.
  The validator checks the referenced page and its bounds. The writer emits an
  explicit PDF destination using the actual page object reference. Prepared HTML
  target identities must first pass through pagination; they are not writer inputs.

  A zero-width `:flow_marker` retains non-negative vertical geometry for layout
  and pagination. It cannot carry text, painting, links or form controls. The
  validator counts it toward layout limits and removes it before serialization.

  Rectangles may supply `:shape` as `:rectangle` or `{:triangle, direction}`, with
  `direction` one of `:up`, `:down`, `:left` or `:right`. `{:chevron, :down}`
  supplies an open down chevron for native menu strokes. `{:diagonal, :up}`
  supplies an open rising stroke for native textarea resize artwork.

  Embedded CSS source text whose baseline is already resolved may set
  `:css_source_positioned` to true with `:snap_to_css_pixel_grid` false. The
  writer preserves supplied point coordinates while retaining the CSS print
  canvas, selected font and CSS glyph advance plan. This paint flag does not
  confer source ownership.

  Text, rectangle and image boxes may carry an absolute `:clip` rectangle with
  finite bounded `x`/`y` and positive `width`/`height`. It may supply a
  nonnegative `border_radius` and one `inner_clip` rectangle with the same numeric
  fields and optional radius. Radii are normalized to half the smaller dimension;
  only rounded or nested clips may have zero area, which paints nothing.
  Each intersected clip is scoped to its box.

  Validator-prepared disabled native select paint carries its actual owner and
  fixed UA opacity. The writer composites its complete artwork in an isolated
  transparency Form, shared by page paint and original-page widget appearances.
  Child paint retains its native alpha; opacity is applied once to the group.

  Gauge rectangles can carry a validator-checked `:gauge_fraction`, boolean
  `:gauge_quantize_value` and `:gauge_clip_track` paint flags, and a
  `:gauge_gradient` of four RGB stops. The fixed stops describe platform artwork,
  not a configurable complexity limit. Gradients use scoped PDF shading resources
  in pages and appearance Forms; they create no image or interactive field.
  Native rectangles retain a relative `:gauge_frame` tuple of left/bottom offsets
  and outer width/height. This frame survives pagination and supplies final-page
  pixel alignment after its state and dimensions pass writer validation.

  Native Range rectangles carry a validator-checked `:range_frame` tuple of
  relative left/bottom offsets, host width/height and thumb left/top offsets.
  Fixed source artwork snaps against the original page once and survives the
  existing original-page appearance translation. Tick rectangles also carry a
  validated `:range_tick_frame` tuple of content left/width and suggested-value
  fraction for Chromium's integer track placement. Overflowing disabled artwork
  requires static rendering because PDF widget BBoxes clip its appearance.
  """
  @spec render([page()], [render_option()]) ::
          {:ok, binary()} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def render(pages, opts \\ []) do
    Font.with_measurement_cache(fn ->
      HtmlValidator.with_render_budget(fn ->
        with {:ok, context} <-
               NativeElixirPdfUtilities.HtmlToPdf.CssEffectScene.prepare_writer(pages, opts),
             {:ok, context} <-
               NativeElixirPdfUtilities.Validators.ColorFontValidator.prepare(context, opts),
             {:ok, pages, controls} <-
               NativeElixirPdfUtilities.Validators.HtmlFormValidator.prepare(
                 context.pages,
                 Keyword.put(opts, :__retain_html_identity__, true)
               ),
             {:ok, controls} <-
               NativeElixirPdfUtilities.Validators.HtmlFormValidator.merge_composition(
                 pages,
                 controls,
                 opts
               ),
             pages = TaggedPdfWriter.prepare_pages(pages, opts),
             {font_resources, next_object_id} <- font_resources(pages, 3),
             {:ok, font_resources} <-
               subset_font_resources(font_resources, context.subset_fonts) do
          tagged? = Keyword.get(opts, :tagged) == true
          pdf = pages_to_pdf(pages, context, font_resources, next_object_id, tagged?)

          with {:ok, pdf} <- write_controls(pdf, controls) do
            TaggedPdfWriter.finish(pdf, pages, controls, opts)
          end
        end
      end)
    end)
  end

  defp write_controls(pdf, controls) do
    case controls do
      [] ->
        {:ok, pdf}

      _ ->
        NativeElixirPdfUtilities.Operation.run_with_shared_budget(__MODULE__, :write_pdf, fn ->
          with {:ok, document} <- NativeElixirPdfUtilities.Pdf.Reader.read_admitted(pdf) do
            NativeElixirPdfUtilities.Pdf.FormWriter.create(document, controls)
          end
        end)
    end
  end

  @doc """
  Builds appearance Form objects from validated drawing frames.

  A frame normally paints in local coordinates. Its optional `:paint_frame`
  must have exactly finite bounded `:x`, `:y`, `:width` and `:height`, with
  positive dimensions. The origin is the widget's absolute page paint origin;
  width and height retain the original page dimensions. Boxes and clips then
  stay absolute, snap using that page height and translate into the Form once.
  Ordinary page rendering does not accept this appearance-only transport.
  """
  @spec appearance_objects(term(), term()) ::
          {:ok, [NativeElixirPdfUtilities.Pdf.IncrementalWriter.object_entry()],
           [NativeElixirPdfUtilities.Pdf.Reader.value()], pos_integer()}
          | {:error, {atom(), Diagnostics.diagnostic()}}
  @spec appearance_objects(term(), term(), keyword()) ::
          {:ok, [NativeElixirPdfUtilities.Pdf.IncrementalWriter.object_entry()],
           [NativeElixirPdfUtilities.Pdf.Reader.value()], pos_integer()}
          | {:error, {atom(), Diagnostics.diagnostic()}}
  def appearance_objects(frames, first_object_id, opts \\ []) do
    Font.with_measurement_cache(fn ->
      HtmlValidator.with_render_budget(fn ->
        with {:ok, context} <- WriterValidator.prepare_appearances(frames, first_object_id, opts),
             {:ok, context} <-
               NativeElixirPdfUtilities.Validators.ColorFontValidator.prepare(context, []),
             {fonts, next} <- font_resources(context.pages, first_object_id),
             {:ok, fonts} <- subset_font_resources(fonts, context.subset_fonts) do
          frames = prepare_images(context.pages)
          images = image_resources(frames, next, context)
          states_start = next + image_object_count(images)
          states = graphics_state_resources(frames, states_start)
          first_form_id = states_start + map_size(states)

          {forms, next} =
            Enum.map_reduce(frames, first_form_id, fn frame, id ->
              {fonts, images, states} = page_resources(frame, fonts, images, states)
              {width, height} = frame.size

              content =
                case Map.get(frame, :paint_frame) do
                  nil ->
                    content_stream(frame.boxes, height, fonts, images, states)

                  origin ->
                    "q 1 0 0 1 #{format_number(-origin.x)} #{format_number(-origin.y)} cm\n" <>
                      content_stream(
                        frame.boxes,
                        origin.height,
                        fonts,
                        images,
                        states
                      ) <> "\nQ"
                end

              dictionary =
                "<< /Type /XObject /Subtype /Form /BBox [0 0 #{format_number(width)} #{format_number(height)}] /Resources << /Font << #{font_resource_dictionary(fonts)} >>#{xobject_resource_dictionary(images)}#{graphics_state_resource_dictionary(states)}#{gauge_gradient_dictionary(frame.boxes)} >> /Length #{byte_size(content)} >>"

              {{id, dictionary <> "\nstream\n" <> content <> "\nendstream"}, id + 1}
            end)

          HtmlValidator.check_render_resource(:max_entries, next, :writer)

          serialized =
            font_objects(fonts, context.compress_streams) ++
              image_objects(images) ++
              select_opacity_objects(images, fonts, states) ++
              graphics_state_objects(states) ++ forms

          Enum.reduce(serialized, 0, fn {_id, body}, bytes ->
            bytes = bytes + byte_size(body)
            HtmlValidator.check_render_resource(:max_output_bytes, bytes, :writer)
            bytes
          end)

          with {:ok, objects} <-
                 NativeElixirPdfUtilities.Pdf.Reader.parse_object_bodies(serialized) do
            {:ok, objects, Enum.map(forms, fn {id, _body} -> {:ref, {id, 0}} end), next}
          end
        end
      end)
    end)
  end

  defp pages_to_pdf(pages, context, font_resources, next_object_id, tagged?) do
    %{metadata: metadata, outlines: outlines, compress_streams: compress_streams?} = context
    trailer = WriterValidator.prepare_trailer(context.pdf_version)
    pages = prepare_images(pages)

    image_resources = image_resources(pages, next_object_id, context)
    graphics_state_object_id = next_object_id + image_object_count(image_resources)
    graphics_state_resources = graphics_state_resources(pages, graphics_state_object_id)
    first_profile_id = graphics_state_object_id + map_size(graphics_state_resources)

    {intent_entries, profile_objects, first_page_object_id} =
      output_intent_objects(context.output_intents, first_profile_id, compress_streams?)

    pages_object_id = 2

    {page_entries, next_object_id} =
      page_entries(
        pages,
        pages_object_id,
        font_resources,
        image_resources,
        graphics_state_resources,
        first_page_object_id,
        context.pdf_version,
        tagged?
      )

    page_object_ids = Enum.map(page_entries, & &1.page_object_id)
    page_refs = List.to_tuple(page_object_ids)

    outline_count =
      if outlines == [],
        do: 0,
        else: NativeElixirPdfUtilities.Validators.OutlineValidator.count_items(outlines) + 1

    info_count = if map_size(metadata) == 0, do: 0, else: 1
    WriterValidator.reserve_object_capacity(next_object_id + outline_count + info_count)

    outline_objects =
      OutlineBuilder.build(
        outlines,
        fn page -> {elem(page_refs, page - 1), 0} end,
        next_object_id
      )

    next_object_id = outline_objects.next_id

    page_objects =
      page_entries
      |> Enum.with_index(1)
      |> Enum.flat_map(fn {entry, number} ->
        [
          {entry.page_object_id,
           page_object(
             entry.page,
             pages_object_id,
             entry.font_resources,
             entry.image_resources,
             entry.graphics_state_resources,
             entry.content_object_id,
             Enum.map(entry.annotation_objects, fn {object_id, _annotation} -> object_id end),
             intent_entries[number]
           )},
          {entry.content_object_id,
           content_object(
             entry.page,
             entry.font_resources,
             entry.image_resources,
             entry.graphics_state_resources,
             compress_streams?,
             tagged?
           )}
        ] ++ annotation_objects(entry.annotation_objects, page_refs)
      end)

    objects =
      [
        {1, catalog_object(pages_object_id, outline_objects.root_ref, intent_entries[:catalog])},
        {pages_object_id, pages_object(page_object_ids)}
      ] ++
        font_objects(font_resources, compress_streams?) ++
        image_objects(image_resources) ++
        select_opacity_objects(image_resources, font_resources, graphics_state_resources) ++
        graphics_state_objects(graphics_state_resources) ++
        profile_objects ++
        page_objects ++ serialized_outline_objects(outline_objects.objects)

    case map_size(metadata) do
      0 ->
        objects_to_pdf(objects, nil, trailer)

      _ ->
        objects_to_pdf(
          objects ++ [{next_object_id, metadata_object(metadata)}],
          next_object_id,
          trailer
        )
    end
  end

  defp catalog_object(pages_object_id, outline_root_ref, output_intent) do
    outline_entry =
      case outline_root_ref do
        nil -> ""
        {object, generation} -> " /Outlines #{object} #{generation} R"
      end

    "<< /Type /Catalog /Pages #{pages_object_id} 0 R#{outline_entry}#{output_intent_entry(output_intent)} >>"
  end

  defp output_intent_objects(intents, first, compress?) do
    entries =
      if intents.catalog,
        do: Map.put(intents.pages, :catalog, intents.catalog),
        else: intents.pages

    {entries, {_profiles, objects, next}} =
      Enum.map_reduce(Enum.sort(entries), {%{}, [], first}, fn {key, intent},
                                                               {profiles, objects, next} ->
        {id, state} =
          case Map.fetch(profiles, intent.profile) do
            {:ok, id} ->
              {id, {profiles, objects, next}}

            :error ->
              body = stream_object(intent.profile, compress?, " /N #{intent.components}", 1024)

              {next,
               {Map.put(profiles, intent.profile, next), [{next, body} | objects], next + 1}}
          end

        {{key, Map.put(intent.dictionary, "DestOutputProfile", {:ref, {id, 0}})}, state}
      end)

    {Map.new(entries), Enum.reverse(objects), next}
  end

  defp output_intent_entry(intent) do
    if intent, do: " /OutputIntents " <> IO.iodata_to_binary(serialized_value([intent])), else: ""
  end

  defp serialized_outline_objects(objects) do
    Enum.map(objects, fn {id, 0, value} ->
      serialized = serialized_value(value)
      {id, serialized}
    end)
  end

  defp metadata_object(metadata) do
    entries =
      [
        title: :Title,
        author: :Author,
        subject: :Subject,
        keywords: :Keywords,
        producer: :Producer,
        creation_date: :CreationDate,
        modification_date: :ModDate
      ]
      |> Enum.flat_map(fn {field, pdf_key} ->
        case Map.fetch(metadata, field) do
          {:ok, value} ->
            {:ok, encoded} = value |> InfoCodec.encode_text() |> InfoCodec.serialize_value()
            [["/", Atom.to_string(pdf_key), " ", encoded]]

          :error ->
            []
        end
      end)
      |> Enum.intersperse(" ")
      |> IO.iodata_to_binary()

    "<< #{entries} >>"
  end

  defp pages_object(page_object_ids) do
    kids = Enum.map_join(page_object_ids, " ", &"#{&1} 0 R")

    "<< /Type /Pages /Kids [#{kids}] /Count #{length(page_object_ids)} >>"
  end

  defp prepare_images(pages) do
    pages
    |> Enum.with_index()
    |> Enum.map(fn {page, page_index} ->
      boxes =
        page.boxes
        |> Enum.with_index()
        |> Enum.map(fn {box, box_index} ->
          case box do
            %{type: type}
            when type != :image and not is_map_key(box, :css_border_surface) and
                   not is_map_key(box, :initial_select_opacity) and
                   not is_map_key(box, :css_compositing_scopes) ->
              box

            _ ->
              box =
                if Map.has_key?(box, :css_border_surface),
                  do:
                    Map.put(
                      box,
                      :select_opacity_resource_key,
                      {:css_border_surface, page_index, box_index}
                    ),
                  else: box

              box =
                case Map.get(box, :initial_select_opacity) do
                  nil ->
                    box

                  %{owner: owner} ->
                    Map.put(
                      box,
                      :select_opacity_resource_key,
                      {:select_opacity, page_index, owner}
                    )
                end

              box =
                case Map.get(box, :css_compositing_scopes, []) do
                  [] ->
                    box

                  [scope | _] ->
                    box
                    |> Map.put(:css_inner_opacity_key, Map.get(box, :select_opacity_resource_key))
                    |> Map.put(
                      :select_opacity_resource_key,
                      {:css_compositing, page_index, scope.id}
                    )
                end

              case box.type do
                :image -> Map.put(box, :image_resource_key, image_key(box.image))
                _ -> box
              end
          end
        end)

      %{page | boxes: boxes}
    end)
  end

  defp page_resources(page, font_resources, image_resources, graphics_state_resources) do
    {font_keys, image_keys, state_keys} =
      Enum.reduce(page.boxes, {[], [], []}, fn box, {fonts, images, states} ->
        {fonts, images} =
          case box.type do
            :text ->
              {[font_key(box) | fonts], images}

            :image ->
              {fonts, [box.image_resource_key | images]}

            type
            when type in [
                   :rect,
                   :link_region,
                   :actual_text_start,
                   :actual_text_end,
                   :drawing_group_start,
                   :drawing_group_end
                 ] ->
              {fonts, images}
          end

        images =
          case Map.get(box, :select_opacity_resource_key) do
            nil -> images
            key -> [key | images]
          end

        {fonts, images, box_graphics_state_keys(box) ++ states}
      end)

    {Map.take(font_resources, font_keys), Map.take(image_resources, image_keys),
     Map.take(graphics_state_resources, state_keys)}
  end

  defp page_entries(
         pages,
         pages_object_id,
         font_resources,
         image_resources,
         graphics_state_resources,
         first_page_object_id,
         pdf_version,
         tagged?
       ) do
    multiple_pages? = length(pages) > 1

    {entries, next_object_id} =
      Enum.reduce(pages, {[], first_page_object_id}, fn page, {entries, next_object_id} ->
        annotations = WriterValidator.prepare_link_annotations(page, pdf_version, tagged?)
        WriterValidator.reserve_container_entries(length(annotations))

        annotation_objects =
          annotations
          |> Enum.with_index(next_object_id + 2)
          |> Enum.map(fn {annotation, object_id} -> {object_id, annotation} end)

        {page_fonts, page_images, page_states} =
          if multiple_pages? do
            page_resources(page, font_resources, image_resources, graphics_state_resources)
          else
            {font_resources, image_resources, graphics_state_resources}
          end

        entry = %{
          page: page,
          page_object_id: next_object_id,
          content_object_id: next_object_id + 1,
          pages_object_id: pages_object_id,
          font_resources: page_fonts,
          image_resources: page_images,
          graphics_state_resources: page_states,
          annotation_objects: annotation_objects
        }

        {[entry | entries], next_object_id + 2 + length(annotation_objects)}
      end)

    {Enum.reverse(entries), next_object_id}
  end

  defp page_object(
         page,
         pages_object_id,
         font_resources,
         image_resources,
         graphics_state_resources,
         content_object_id,
         annotation_object_ids,
         output_intent
       ) do
    {width, height} = page.size
    fonts = font_resource_dictionary(font_resources)
    xobjects = xobject_resource_dictionary(image_resources)
    graphics_states = graphics_state_resource_dictionary(graphics_state_resources)
    annotations = annotation_dictionary(annotation_object_ids)
    gradients = gauge_gradient_dictionary(page.boxes)

    page_boxes =
      Enum.map_join([{:trim_box, "TrimBox"}, {:bleed_box, "BleedBox"}], fn {key, name} ->
        case Map.fetch(page, key) do
          :error ->
            ""

          {:ok, rectangle} ->
            " /#{name} [" <>
              (rectangle |> Tuple.to_list() |> Enum.map_join(" ", &format_number/1)) <> "]"
        end
      end)

    """
    << /Type /Page /Parent #{pages_object_id} 0 R /MediaBox [0 0 #{format_number(width)} #{format_number(height)}]#{page_boxes} /Resources << /Font << #{fonts} >>#{xobjects}#{graphics_states}#{gradients} >> /Contents #{content_object_id} 0 R#{annotations}#{output_intent_entry(output_intent)} >>
    """
    |> String.trim()
  end

  # Four stops define the fixed platform artwork; this is not a resource ceiling.
  # Shadings are page/Form resources, shared by identical gauge color ramps.
  defp gauge_gradient_dictionary(boxes) do
    gradients =
      boxes
      |> Enum.flat_map(fn box ->
        case Map.get(box, :gauge_gradient) do
          nil -> []
          colors -> [colors]
        end
      end)
      |> Enum.uniq()

    case gradients do
      [] ->
        ""

      gradients ->
        WriterValidator.reserve_container_entries(length(gradients))

        entries =
          Enum.map_join(gradients, " ", fn colors ->
            functions =
              colors
              |> Enum.chunk_every(2, 1, :discard)
              |> Enum.map_join(" ", fn [first, last] ->
                start = first |> Tuple.to_list() |> Enum.map_join(" ", &format_number/1)
                finish = last |> Tuple.to_list() |> Enum.map_join(" ", &format_number/1)
                "<< /FunctionType 2 /Domain [0 1] /C0 [#{start}] /C1 [#{finish}] /N 1 >>"
              end)

            "/#{gauge_gradient_name(colors)} << /ShadingType 2 /ColorSpace /DeviceRGB /Coords [0 1 0 0] /Function << /FunctionType 3 /Domain [0 1] /Functions [#{functions}] /Bounds [0.2 0.5] /Encode [0 1 0 1 0 1] >> /Extend [true true] >>"
          end)

        " /Shading << #{entries} >>"
    end
  end

  defp gauge_gradient_name(colors) do
    "Gauge" <> Base.encode16(:crypto.hash(:sha256, :erlang.term_to_binary(colors)), case: :lower)
  end

  defp annotation_dictionary(annotation_object_ids) do
    case annotation_object_ids do
      [] ->
        ""

      annotation_object_ids ->
        annotations = Enum.map_join(annotation_object_ids, " ", &"#{&1} 0 R")
        " /Annots [#{annotations}]"
    end
  end

  defp content_object(
         page,
         font_resources,
         image_resources,
         graphics_state_resources,
         compress?,
         tagged?
       ) do
    content =
      content_stream(
        page.boxes,
        elem(page.size, 1),
        font_resources,
        image_resources,
        graphics_state_resources,
        tagged?
      )

    case compress? do
      true ->
        stream_object(content, true)

      false ->
        length = byte_size(content)

        """
        << /Length #{length} >>
        stream
        #{content}
        endstream
        """
        |> String.trim()
    end
  end

  defp content_stream(
         boxes,
         page_height,
         font_resources,
         image_resources,
         graphics_state_resources,
         tagged? \\ false
       ) do
    {pieces, _state} =
      Enum.map_reduce(boxes, {MapSet.new(), nil}, fn box, {groups, last_text} ->
        {piece, groups} =
          case box do
            %{type: :actual_text_end} ->
              {actual_text_end_stream(last_text, page_height, font_resources), groups}

            %{select_opacity_resource_key: key} when key != nil ->
              if MapSet.member?(groups, key) do
                {"", groups}
              else
                resource = Map.fetch!(image_resources, key)

                state =
                  Map.fetch!(
                    graphics_state_resources,
                    Map.get(resource, :state_key, {:group, resource.alpha})
                  )

                clip =
                  case resource.clip do
                    nil ->
                      ""

                    clip ->
                      clip =
                        clip
                        |> Map.put(:snap_to_css_pixel_grid, true)
                        |> Map.put(:y, resource.page_height - clip.y - clip.height)
                        |> PageGeometry.snap_box_to_css_pixel_grid()

                      clip = %{clip | y: resource.page_height - clip.y - clip.height}
                      rect_path(clip) <> " W n "
                  end

                {"q /#{state.name} gs #{clip}/#{resource.name} Do Q", MapSet.put(groups, key)}
              end

            _ ->
              {box_content_stream(
                 box,
                 page_height,
                 font_resources,
                 image_resources,
                 graphics_state_resources
               ), groups}
          end

        last_text =
          if box.type == :text and box.text != "" and box.font_size > 0,
            do: box,
            else: last_text

        piece =
          if tagged? and is_map_key(box, :pdf_marked),
            do: TaggedPdfWriter.marked(box.pdf_marked, piece),
            else: piece

        {IO.iodata_to_binary(piece), {groups, last_text}}
      end)

    Enum.join(pieces, "\n")
  end

  # ActualText consumers measure replacement text with the text state active at
  # EMC. Each glyph's q/Q restores its canvas and font, so reinstate the final
  # glyph's admitted state without painting before closing the marked content.
  defp actual_text_end_stream(box, page_height, font_resources) do
    if box == nil do
      "EMC"
    else
      page_height = Map.get(box, :drawing_page_height, page_height)
      resource = Map.fetch!(font_resources, font_key(box))
      paint = WriterValidator.prepare_text_paint(box, page_height)
      {a, b, c, d} = DrawingGeometry.glyph_basis(box)

      {canvas, size, matrix} =
        case paint do
          nil ->
            {x, y} = DrawingGeometry.text_position(box, page_height)
            y = y + Font.baseline_offset(Map.get(box, :font_face, %{}), box.font_size)
            {[], painted_font_size(box), [a, b, c, d, x, y]}

          paint ->
            scale = :erlang.float_to_binary(paint.point_scale, decimals: 8)

            canvas = [
              scale,
              " 0 0 -",
              scale,
              " 0 ",
              format_number(page_height),
              " cm ",
              format_number(paint.css_scale),
              " 0 0 ",
              format_number(paint.css_scale),
              " 0 0 cm "
            ]

            {canvas, paint.size, [a, -b, c, -d, paint.x, paint.y]}
        end

      [
        "q ",
        canvas,
        "BT /",
        resource.name,
        " ",
        format_number(size),
        " Tf ",
        matrix
        |> Enum.with_index()
        |> Enum.map_join(" ", fn {value, index} ->
          if index < 4, do: serialized_value(value), else: format_number(value)
        end),
        " Tm <> Tj ET EMC Q"
      ]
    end
  end

  defp box_content_stream(
         box,
         page_height,
         font_resources,
         image_resources,
         graphics_state_resources
       ) do
    case box.type do
      :text when is_map_key(box, :fitted_editor) and box.fitted_editor == true ->
        case WriterValidator.fitted_text_matrix(box.x, box.y, page_height) do
          {scale, matrix} ->
            scale = serialized_value(scale)
            origin = Enum.map_join(matrix, " ", &serialized_value/1)

            [
              "q #{scale} 0 0 #{scale} 0 0 cm #{origin} cm ",
              text_stream(
                %{box | x: 0, y: 0},
                page_height,
                font_resources,
                graphics_state_resources
              ),
              " Q"
            ]

          nil ->
            text_stream(box, page_height, font_resources, graphics_state_resources)
        end

      :text ->
        text_stream(
          box,
          :maps.get(:drawing_page_height, box, page_height),
          font_resources,
          graphics_state_resources
        )

      :rect ->
        rect_stream(
          box,
          Map.get(box, :drawing_page_height, page_height),
          graphics_state_resources
        )

      :image ->
        paint =
          image_stream(box, Map.get(box, :drawing_page_height, page_height), image_resources)

        case Map.get(box.image, :logical_text) do
          nil ->
            paint

          text ->
            {:ok, encoded} = text |> InfoCodec.encode_text() |> InfoCodec.serialize_value()
            ["/Span << /ActualText ", encoded, " >> BDC\n", paint, "\nEMC"]
        end

      :link_region ->
        ""

      :actual_text_start ->
        {:ok, encoded} = box.text |> InfoCodec.encode_text() |> InfoCodec.serialize_value()
        # A position outside marked content ends the preceding logical line.
        # Each painted child supplies its own text matrix afterward.
        boundary = if Map.get(box, :break_join?, false), do: "BT 1 0 0 1 0 0 Tm ET\n", else: ""
        IO.iodata_to_binary([boundary, "/Span << /ActualText ", encoded, " >> BDC"])

      :drawing_group_start ->
        transform =
          if Map.get(box, :role) in [:frameset_viewport, :iframe_viewport, :page_writing_mode] do
            {a, b, c, d, x, y} = box.transform
            # Original Chromium clips use .23999999 * 3.125 rather than an
            # exact .75 scale. Keep only paint below those half-pixel ties.
            # Iframe clips and page writing canvases also use the vertical adjustment.
            # Layout and transported annotation geometry retain their real bounds.
            {a, b, c, d, x - @raster_boundary_bias,
             if(Map.get(box, :role) == :frameset_viewport, do: y, else: y + @raster_boundary_bias)}
          else
            box.transform
          end

        matrix =
          transform
          |> Tuple.to_list()
          |> Enum.map_join(" ", fn number ->
            if number == trunc(number),
              do: Integer.to_string(trunc(number)),
              else: serialized_value(number)
          end)

        clip =
          case box.clip do
            nil ->
              ""

            clip ->
              clip_rectangle_stream(clip) |> IO.iodata_to_binary()
          end

        "q " <> matrix <> " cm " <> clip

      :drawing_group_end ->
        "Q"
    end
  end

  defp annotation_objects(annotation_objects, page_refs) do
    Enum.map(annotation_objects, fn {object_id, annotation} ->
      {object_id, annotation_object(annotation, page_refs)}
    end)
  end

  defp annotation_object(annotation, page_refs) do
    {left, bottom, right, top} = annotation.rect

    dictionary = [
      "<< /Type /Annot /Subtype /Link /Rect [",
      format_number(left),
      " ",
      format_number(bottom),
      " ",
      format_number(right),
      " ",
      format_number(top),
      "]",
      quad_points(annotation),
      " /Border [0 0 0] "
    ]

    {prefix, suffix, uri} =
      case annotation.destination do
        {:uri, url} ->
          {[dictionary, "/A << /S /URI /URI ("], ") >> >>", url}

        {:xyz, page, x, y} ->
          {[
             dictionary,
             "/Dest [",
             Integer.to_string(elem(page_refs, page - 1)),
             " 0 R /XYZ ",
             format_number(x),
             " ",
             format_number(y),
             " null]"
           ], " >>", nil}
      end

    WriterValidator.reserve_annotation_bytes([prefix, suffix], uri)
    escaped = if uri == nil, do: "", else: escape_text(uri)
    IO.iodata_to_binary([prefix, escaped, suffix])
  end

  defp quad_points(annotation) do
    case annotation.quad_points do
      nil -> ""
      points -> " /QuadPoints [#{Enum.map_join(points, " ", &format_number(&1, 7))}]"
    end
  end

  defp text_stream(box, page_height, font_resources, graphics_state_resources) do
    case {box.text, painted_font_size(box)} do
      {"", _font_size} ->
        []

      {_text, font_size} when font_size == 0 ->
        []

      {_text, font_size} ->
        {red, green, blue} = color_channels(box.color)
        font_resource = Map.fetch!(font_resources, font_key(box))
        paint = WriterValidator.prepare_text_paint(box, page_height)
        coordinate_scale = if paint == nil, do: 1.0, else: paint.css_pixels_per_point
        text_operator = text_operator(box, font_resource, coordinate_scale)

        synthesis =
          case Map.get(box, :font_face) do
            %{type: :embedded, synthesis: synthesis} -> synthesis
            _ -> %{weight: false, shear: 0}
          end

        {stroke_width, stroke_color, stroked?, {stroke_red, stroke_green, stroke_blue}} =
          case box do
            %{text_stroke_width: width, text_stroke_color: color} when width > 0 ->
              {width, color, true, color_channels(color)}

            _ ->
              {0.0, box.color, synthesis.weight, {red, green, blue}}
          end

        text =
          case paint do
            nil ->
              {text_x, text_y} = DrawingGeometry.text_position(box, page_height)
              text_y = text_y + Font.baseline_offset(Map.get(box, :font_face, %{}), box.font_size)

              [
                "BT",
                if(stroked?,
                  do: [
                    " 2 Tr ",
                    format_number(if(stroke_width > 0, do: stroke_width, else: font_size / 32)),
                    if(stroke_width > 0, do: " w 1 j", else: " w")
                  ],
                  else: []
                ),
                " /",
                font_resource.name,
                " ",
                format_number(font_size),
                " Tf",
                " ",
                format_number(red),
                " ",
                format_number(green),
                " ",
                format_number(blue),
                " rg",
                if(synthesis.shear == 0 and not Map.has_key?(box, :glyph_basis),
                  do: [" ", format_number(text_x), " ", format_number(text_y), " Td"],
                  else: [
                    " ",
                    Enum.map_join(
                      Tuple.to_list(DrawingGeometry.glyph_basis(box)),
                      " ",
                      &serialized_value/1
                    ),
                    " ",
                    format_number(text_x),
                    " ",
                    format_number(text_y),
                    " Tm"
                  ]
                ),
                text_operator,
                " ET"
              ]

            paint ->
              scale = :erlang.float_to_binary(paint.point_scale, decimals: 8)
              {basis_a, basis_b, basis_c, basis_d} = DrawingGeometry.glyph_basis(box)

              [
                "q ",
                scale,
                " 0 0 -",
                scale,
                " 0 ",
                format_number(page_height),
                " cm ",
                format_number(paint.css_scale),
                " 0 0 ",
                format_number(paint.css_scale),
                " 0 0 cm BT ",
                if(stroked?,
                  do: [
                    "2 Tr ",
                    format_number(
                      if(stroke_width > 0,
                        do: stroke_width * coordinate_scale,
                        else: paint.size / 32
                      )
                    ),
                    if(stroke_width > 0, do: " w 1 j ", else: " w ")
                  ],
                  else: []
                ),
                "/",
                font_resource.name,
                " ",
                format_number(paint.size),
                " Tf ",
                format_number(red),
                " ",
                format_number(green),
                " ",
                format_number(blue),
                " rg ",
                Enum.map_join([basis_a, -basis_b, basis_c, -basis_d], " ", &serialized_value/1),
                " ",
                format_number(paint.x),
                " ",
                format_number(paint.y),
                " Tm",
                text_operator,
                " ET Q"
              ]
          end

        text =
          if stroked? or synthesis.shear != 0 do
            stroke =
              if stroked? do
                parts = [
                  format_number(stroke_red),
                  " ",
                  format_number(stroke_green),
                  " ",
                  format_number(stroke_blue),
                  " RG "
                ]

                case opacity_resource(stroke_color, :stroke, graphics_state_resources) do
                  nil -> parts
                  resource -> [parts, "/", resource.name, " gs "]
                end
              else
                []
              end

            ["q ", stroke, text, " Q"]
          else
            text
          end

        text =
          case opacity_resource(box.color, :fill, graphics_state_resources) do
            nil -> text
            resource -> ["q /", resource.name, " gs "] ++ text ++ [" Q"]
          end

        case Map.get(box, :clip) do
          nil ->
            text

          clip ->
            [
              "q ",
              clip_rectangle_stream(clip),
              text,
              " Q"
            ]
        end
    end
  end

  defp painted_font_size(box) do
    used_size = Font.used_size(Map.get(box, :font_face, %{}), box.font_size)

    case WriterValidator.css_source_text?(box) do
      true ->
        Float.floor(used_size / @css_pixel_points * 100) / 100 * @css_pixel_points

      false ->
        used_size
    end
  end

  defp text_operator(box, font_resource, coordinate_scale) do
    operator =
      case {Map.get(font_resource, :font_face), Map.fetch(box, :glyph_ids)} do
        {%{type: :embedded}, {:ok, glyph_ids}} ->
          glyph_text_operator(box, glyph_ids, font_resource)

        {%{type: :embedded} = font, :error} ->
          # The PDF resource is shared by physical face. Run controls and
          # writing orientation belong to the selected box, not its first use.
          font = Map.get(box, :font_face, font)
          size = box.font_size
          css_advances? = WriterValidator.css_source_text?(box)

          shaped_text =
            if css_advances?,
              do: box.text,
              else: Font.shape_ligatures(box.text, font, Map.get(box, :letter_spacing, 0))

          used_size = Font.used_size(font, size)

          shaped_size =
            if css_advances?,
              do: Float.floor(used_size / 0.75 * 64) / 64 * 0.75,
              else: used_size

          painted_size = painted_font_size(box)

          case painted_size > 0 and
                 (css_advances? or shaped_size != painted_size or
                    map_size(Map.get(font, :kerning, %{})) > 0) do
            true ->
              advances =
                if css_advances? do
                  Font.css_glyph_advances(
                    box.text,
                    font,
                    size,
                    Map.get(box, :letter_spacing, 0)
                  )
                else
                  shaped_text
                  |> String.to_charlist()
                  |> Enum.chunk_every(2, 1, [nil])
                  |> Enum.map(fn [codepoint, next] ->
                    glyph = Map.get(font.cmap, codepoint, 0)
                    next_glyph = Map.get(font.cmap, next, 0)
                    kerning = Map.get(Map.get(font, :kerning, %{}), {glyph, next_glyph}, 0)
                    {codepoint, glyph, {:design, kerning}}
                  end)
                end

              glyphs =
                Enum.map(advances, fn {codepoint, glyph_id, advance} ->
                  width =
                    if glyph_id < tuple_size(font_resource.widths),
                      do: elem(font_resource.widths, glyph_id),
                      else: font.default_width

                  adjustment =
                    case advance do
                      {:design, kerning} ->
                        (width * (1 - shaped_size / painted_size) -
                           kerning * shaped_size / painted_size) * 1000 / font.units_per_em

                      advance ->
                        # PDF CID widths retain design units. TJ supplies the
                        # genuine selected-font CSS pen advance at this size.
                        width * 1000 / font.units_per_em - advance * 1000 / painted_size
                    end

                  {Font.encode_embedded_text(<<codepoint::utf8>>, font_resource.encoding),
                   format_number(adjustment)}
                end)

              {segments, pending} =
                Enum.reduce(glyphs, {[], []}, fn {encoded, adjustment}, {segments, pending} ->
                  pending = [encoded | pending]

                  case adjustment do
                    "0" ->
                      {segments, pending}

                    _ ->
                      text = pending |> Enum.reverse() |> IO.iodata_to_binary()
                      {["<" <> text <> "> " <> adjustment | segments], []}
                  end
                end)

              trailing = pending |> Enum.reverse() |> IO.iodata_to_binary()

              case segments do
                [] ->
                  " <" <> trailing <> "> Tj"

                _ ->
                  WriterValidator.reserve_container_entries(
                    2 * length(segments) + if(trailing == "", do: 0, else: 1)
                  )

                  " [" <>
                    Enum.join(Enum.reverse(segments), " ") <>
                    if(trailing == "", do: "", else: " <" <> trailing <> ">") <> "] TJ"
              end

            false ->
              " <" <>
                Font.encode_embedded_text(
                  shaped_text,
                  font_resource.encoding,
                  Map.get(box, :letter_spacing, 0)
                ) <> "> Tj"
          end

        _ ->
          operator = " (" <> escape_text(box.text) <> ") Tj"

          case box do
            %{word_spacing: spacing} when spacing != 0 ->
              " " <> format_number(spacing * coordinate_scale) <> " Tw" <> operator <> " 0 Tw"

            _ ->
              operator
          end
      end

    case Map.get(box, :letter_spacing, 0.0) do
      letter_spacing when is_number(letter_spacing) and letter_spacing != 0.0 ->
        " " <> format_number(letter_spacing * coordinate_scale) <> " Tc" <> operator <> " 0 Tc"

      _ ->
        operator
    end
  end

  defp glyph_text_operator(box, glyph_ids, resource) do
    font = resource.font_face

    used_size = Font.used_size(font, box.font_size)

    shaped_size =
      if Map.get(box, :snap_to_css_pixel_grid, false),
        do: Float.floor(used_size / 0.75 * 64) / 64 * 0.75,
        else: used_size

    painted_size = painted_font_size(box)

    advances =
      case Map.fetch(box, :glyph_advances) do
        {:ok, advances} -> advances
        :error -> List.duplicate(nil, length(glyph_ids))
      end

    segments =
      box.text
      |> String.to_charlist()
      |> Enum.zip(glyph_ids)
      |> Enum.zip(advances)
      |> Enum.map(fn {{unicode, glyph}, advance} ->
        cid = Map.fetch!(resource.encoding.codepoint_to_cid, {unicode, glyph})
        encoded = Base.encode16(<<cid::16>>, case: :upper)
        width = elem(resource.widths, glyph)

        word_spacing =
          if NativeElixirPdfUtilities.Validators.CssTextSpacingValidator.word_separator?(unicode),
            do: Map.get(box, :word_spacing, 0.0),
            else: 0.0

        # text_stream excludes zero painted sizes before serializing glyph operators.
        adjustment =
          if advance == nil do
            width * (1 - shaped_size / painted_size) * 1000 / font.units_per_em -
              word_spacing * 1000 / painted_size
          else
            width * 1000 / font.units_per_em - (advance + word_spacing) * 1000 / painted_size
          end

        {encoded, format_number(adjustment)}
      end)

    if Enum.all?(segments, fn {_, adjustment} -> adjustment == "0" end) do
      " <" <> Enum.map_join(segments, fn {encoded, _} -> encoded end) <> "> Tj"
    else
      WriterValidator.reserve_container_entries(2 * length(segments))

      " [" <>
        Enum.map_join(segments, " ", fn {encoded, adjustment} ->
          "<" <> encoded <> "> " <> adjustment
        end) <> "] TJ"
    end
  end

  # Relative gauge frames survive page translations. Snap the platform artwork
  # against the final page grid, rather than against pre-pagination coordinates.
  defp snap_gauge_box(box, page_height) do
    case Map.get(box, :gauge_frame) do
      nil ->
        box

      {dx, dy, frame_width, frame_height} ->
        frame_x = box.x - dx
        frame_y = box.y - dy
        left = PageGeometry.snap_css_pixel(frame_x)
        right = PageGeometry.snap_css_pixel(frame_x + frame_width)

        {bottom, top} =
          if box.gauge_state.kind == :progress do
            bottom = page_height - PageGeometry.snap_css_pixel(page_height - frame_y)
            top = page_height - PageGeometry.snap_css_pixel(page_height - frame_y - frame_height)
            track_height = (top - bottom) / 2
            track_y = bottom + track_height / 2
            {track_y, track_y + track_height}
          else
            bottom =
              page_height - PageGeometry.snap_css_pixel(page_height - frame_y - frame_height / 4)

            top =
              page_height -
                PageGeometry.snap_css_pixel(page_height - frame_y - frame_height * 3 / 4)

            {bottom, top}
          end

        width = max(right - left, 0.0)
        height = max(top - bottom, 0.0)

        case box.role do
          :gauge_value ->
            inset = if box.gauge_state.kind == :meter, do: min(0.75, height / 2), else: 0.0

            %{
              box
              | x: left + inset,
                y: bottom + inset,
                width: max(width - 2 * inset, 0.0),
                height: max(height - 2 * inset, 0.0),
                border_radius: max(height / 2 - inset, 0.0)
            }

          :gauge_indeterminate ->
            extent = min(width, height)

            %{
              box
              | x: left + (width - extent) / 2,
                y: bottom,
                width: extent,
                height: height,
                border_radius: height / 2
            }

          _ ->
            %{box | x: left, y: bottom, width: width, height: height, border_radius: height / 2}
        end
    end
  end

  defp rect_stream(box, page_height, graphics_state_resources) do
    box = snap_gauge_box(box, page_height)

    box =
      if Map.has_key?(box, :range_frame),
        do: NativeElixirPdfUtilities.HtmlToPdf.RangeArtwork.snap_box(box, page_height),
        else: box

    if box.width <= 0 or box.height <= 0 do
      ""
    else
      stream =
        case Map.get(box, :clip) do
          nil ->
            rect_paint_stream(box, page_height, graphics_state_resources)

          clip ->
            # The rectangular clip must break raster ties on the same side
            # as its fill, including on intermediate background surfaces.
            clip =
              if (Map.get(box, :role) == :scrollbar or
                    (Map.get(box, :css_compositing_paint, false) and
                       Map.get(box, :role) == :block_fragment_paint and
                       Map.get(clip, :border_radius, 0) == 0 and
                       not Map.has_key?(clip, :border_radii) and
                       not Map.has_key?(clip, :path_commands))) and
                   Map.get(box, :snap_to_css_pixel_grid, false),
                 do: %{
                   clip
                   | x: clip.x - @raster_boundary_bias,
                     y: clip.y + @raster_boundary_bias
                 },
                 else: clip

            [
              "q ",
              clip_rectangle_stream(clip),
              rect_paint_stream(box, page_height, graphics_state_resources),
              " Q"
            ]
        end

      if Map.get(box, :role) == :range_value,
        do: ["q ", clip_rectangle_stream(box.range_fill_clip), stream, " Q"],
        else: stream
    end
  end

  defp rect_paint_stream(box, page_height, graphics_state_resources) do
    box =
      case box do
        %{snap_to_css_pixel_grid: true, text_baseline_offset: offset} ->
          baseline =
            case box do
              %{baseline_snap_depth: depth} ->
                DrawingGeometry.text_baseline(box.y - offset, page_height, depth)

              _ ->
                page_height - PageGeometry.snap_css_pixel(page_height - box.y + offset)
            end

          %{box | y: baseline + offset}

        _ ->
          box
      end

    box =
      case Map.get(box, :snap_to_css_pixel_grid, false) and Map.get(box, :shape) != :wave do
        true ->
          snapped =
            PageGeometry.snap_box_to_css_pixel_grid(%{box | y: page_height - box.y - box.height})

          %{snapped | y: page_height - snapped.y - snapped.height}

        false ->
          box
      end

    box =
      case Map.get(box, :role) do
        :math_bar ->
          # MathMLPainter centers its already pixel-snapped bar using integer
          # CSS-pixel division. Preserve that print contract after placement.
          %{box | y: box.y + Float.floor(box.height / @css_pixel_points / 2) * @css_pixel_points}

        :fieldset ->
          %{box | x: box.x - @raster_boundary_bias}

        :frameset_canvas ->
          %{box | y: box.y + @raster_boundary_bias}

        role
        when role in [
               :inline_background,
               :frameset_border,
               :scrollbar,
               :text_decoration,
               :embedded_host_background
             ] ->
          # Match Chromium's print-matrix ties at the left and top raster edges.
          %{box | x: box.x - @raster_boundary_bias, y: box.y + @raster_boundary_bias}

        role
        when role in [
               :range_track,
               :range_value,
               :range_border,
               :range_thumb,
               :native_color_button,
               :native_file_button
             ] ->
          # NativeTheme uses the same Chromium print-matrix raster edge rule.
          %{box | x: box.x - @raster_boundary_bias, y: box.y + @raster_boundary_bias}

        :table_border ->
          borders =
            Map.get(box, :border_widths, %{
              top: box.stroke_width,
              right: box.stroke_width,
              bottom: box.stroke_width,
              left: box.stroke_width
            })

          # Collapsed table borders straddle grid edges. Expand only the paint
          # rectangle so pagination retains the original cell bounds.
          left = box.x - borders.left / 2
          right = box.x + box.width + borders.right / 2

          {left, right} =
            if Map.get(box, :snap_to_css_pixel_grid, false),
              do: {PageGeometry.snap_css_pixel(left), PageGeometry.snap_css_pixel(right)},
              else: {left, right}

          %{
            box
            | x: left,
              y: box.y - borders.bottom / 2,
              width: right - left,
              height: box.height + (borders.top + borders.bottom) / 2
          }

        _ ->
          box
      end

    box =
      if Map.get(box, :role) == :select_arrow do
        # SetupMenuListArrow receives a rounded integer-CSS-pixel paint rect
        # and computes its vertical center with integer division.
        parent =
          box.clip
          |> Map.put(:snap_to_css_pixel_grid, true)
          |> Map.update!(:y, &(page_height - &1 - box.clip.height))
          |> PageGeometry.snap_box_to_css_pixel_grid()

        %{
          box
          | x: PageGeometry.snap_css_pixel(box.x),
            y:
              page_height - parent.y -
                Float.floor(parent.height / @css_pixel_points / 2) * @css_pixel_points -
                box.height / 2
        }
      else
        box
      end

    border_style = uniform_border_style(box)

    case Map.has_key?(box, :border_radii) or side_specific_border?(box) or
           (border_style in [:dotted, :dashed] and box.border_radius == 0) or
           (Map.get(box, :role) in [:table_border, :table_outline] and
              Map.has_key?(box, :border_widths) and box.border_radius == 0) do
      true ->
        box =
          if Map.get(box, :role) == :table_outline,
            do: Map.put(box, :role, :table_border),
            else: box

        box = Map.put(box, :raster_page_height, page_height)
        side_specific_rect_stream(box, graphics_state_resources)

      false ->
        fill_stream =
          case box.fill_color do
            nil ->
              []

            _color ->
              ["q"]
              |> put_opacity(box.fill_color, :fill, graphics_state_resources)
              |> put_fill_color(box.fill_color)
              |> Kernel.++(
                case Map.get(box, :gauge_fraction) do
                  nil ->
                    []

                  fraction ->
                    extent = box.width * fraction

                    extent =
                      if Map.get(box, :gauge_quantize_value, false),
                        do: PageGeometry.snap_css_pixel(extent),
                        else: extent

                    [
                      "#{format_number(box.x)} #{format_number(box.y)} #{format_number(extent)} #{format_number(box.height)} re W n"
                    ]
                end
              )
              |> Kernel.++(
                case Map.get(box, :gauge_gradient) do
                  nil ->
                    if Map.has_key?(box, :gauge_fraction) or
                         Map.get(box, :gauge_clip_track, false) do
                      [
                        rect_path(box),
                        "W n",
                        "#{format_number(box.x)} #{format_number(box.y)} #{format_number(box.width)} #{format_number(box.height)} re f",
                        "Q"
                      ]
                    else
                      fill_box =
                        if Map.get(box, :role) in [:native_color_button, :native_file_button] or
                             (Map.get(box, :role) == :native_menu and
                                Map.has_key?(box, :initial_select_opacity)),
                           do: inset_stroke_box(box),
                           else: box

                      fill_box =
                        if (Map.get(box, :role) == :css_menu and
                              is_map(get_in(box, [:initial_select_opacity, :clip]))) or
                             Map.has_key?(box, :css_border_surface),
                           do: Map.delete(%{fill_box | border_radius: 0.0}, :border_radii),
                           else: fill_box

                      fill_box =
                        case fill_box do
                          %{role: :block_fragment_paint, snap_to_css_pixel_grid: true}
                          when not is_map_key(fill_box, :css_compositing_paint) ->
                            # Block fills share Chromium's print-matrix edge ties
                            # with inline fills; layout bounds stay unchanged.
                            %{
                              fill_box
                              | x: fill_box.x - @raster_boundary_bias,
                                y: fill_box.y + @raster_boundary_bias
                            }

                          _ ->
                            fill_box
                        end

                      if Map.get(fill_box, :css_compositing_paint, false) and
                           fill_box.border_radius == 0 and
                           not Map.has_key?(fill_box, :border_radii) and
                           Map.get(fill_box, :snap_to_css_pixel_grid, false) do
                        # Intermediate CSS surfaces keep the original print canvas.
                        # A physical-point rectangle loses its edge phase under
                        # alpha/blending even when its nominal bounds are equal.
                        {paint, canvas} =
                          WriterValidator.prepare_compositing_fill(fill_box, page_height)

                        css_canvas_operators(canvas) ++ [rect_path(paint), "f", "Q"]
                      else
                        [background_fill_path(fill_box), "f", "Q"]
                      end
                    end

                  colors ->
                    [
                      rect_path(box),
                      "W n",
                      "#{format_number(box.width)} 0 0 #{format_number(box.height)} #{format_number(box.x)} #{format_number(box.y)} cm /#{gauge_gradient_name(colors)} sh",
                      "Q"
                    ]
                end
              )
          end

        stroke_stream =
          case WriterValidator.visible_border?(box) and border_style not in [:none, :hidden] do
            true ->
              if Map.get(box, :shape) == :wave do
                wavy_rect_stream(box, page_height, graphics_state_resources)
              else
                if box.border_radius > 0 and border_style in [:dashed, :dotted] and
                     Map.get(box, :shape, :rectangle) == :rectangle do
                  curved_border_stream(box, page_height, border_style, graphics_state_resources)
                else
                  stroke_box =
                    if Map.get(box, :shape) in [{:chevron, :down}, {:diagonal, :up}],
                      do: box,
                      else: inset_stroke_box(box)

                  stroke_box =
                    if Map.get(box, :snap_to_css_pixel_grid, false) and border_style == :solid and
                         (box.border_radius == 0 or
                            Map.get(box, :role) in [:native_listbox, :native_menu, :css_menu]) and
                         color_alpha(box.stroke_color) == 1.0 and
                         (is_nil(Map.get(box, :form_control)) or
                            not is_nil(Map.get(box, :form_owner))) do
                      # Chromium's 0.23999999 print matrix places edge ties just
                      # below exact CSS-pixel coordinates, as for inline backgrounds.
                      # Control appearances use their own local coordinate system.
                      %{
                        stroke_box
                        | x: stroke_box.x - @raster_boundary_bias,
                          y: stroke_box.y + @raster_boundary_bias
                      }
                    else
                      stroke_box
                    end

                  scale = @css_pixel_points

                  canvas =
                    if Map.get(box, :role) == :fieldset,
                      do: DrawingGeometry.css_print_canvas(page_height)

                  stroke_box = %{
                    stroke_box
                    | x: stroke_box.x / scale,
                      y: stroke_box.y / scale,
                      width: stroke_box.width / scale,
                      height: stroke_box.height / scale,
                      border_radius: stroke_box.border_radius / scale
                  }

                  stroke_box =
                    if canvas,
                      do: %{
                        stroke_box
                        | y: page_height / scale - stroke_box.y - stroke_box.height
                      },
                      else: stroke_box

                  stroke_canvas =
                    if canvas,
                      do: [
                        "#{:erlang.float_to_binary(canvas.point_scale, decimals: 8)} 0 0 -#{:erlang.float_to_binary(canvas.point_scale, decimals: 8)} 0 #{format_number(canvas.height)} cm",
                        "#{format_number(canvas.css_scale)} 0 0 #{format_number(canvas.css_scale)} 0 0 cm"
                      ],
                      else: ["#{format_number(scale)} 0 0 #{format_number(scale)} 0 0 cm"]

                  contours = PageGeometry.rounded_border_contours(box, page_height)

                  if contours do
                    # CSS BoxBorderPainter's rounded solid fast path fills the
                    # independently snapped outer and inner contours (drawDRRect).
                    paths =
                      Enum.map(contours, fn contour ->
                        contour
                        |> Map.update!(:x, &(&1 / scale))
                        |> Map.update!(:y, &(&1 / scale))
                        |> Map.update!(:width, &(&1 / scale))
                        |> Map.update!(:height, &(&1 / scale))
                        |> Map.update!(:border_radius, &(&1 / scale))
                        |> rect_path()
                      end)

                    ["q", "#{format_number(scale)} 0 0 #{format_number(scale)} 0 0 cm"]
                    |> put_opacity(box.stroke_color, :fill, graphics_state_resources)
                    |> put_fill_color(box.stroke_color)
                    |> Kernel.++(paths ++ ["f*", "Q"])
                  else
                    (["q"] ++
                       if(Map.get(box, :gauge_clip_track, false),
                         do: [rect_path(box), "W n"],
                         else: []
                       ) ++
                       stroke_canvas)
                    |> put_opacity(box.stroke_color, :stroke, graphics_state_resources)
                    |> put_stroke_color(
                      box.stroke_color,
                      if(Map.get(box, :role) in [:native_menu, :textarea_resizer],
                        do: 0.0,
                        else: box.stroke_width / scale
                      )
                    )
                    |> put_stroke_pattern(border_style, box.stroke_width / scale, nil)
                    |> Kernel.++(
                      if(
                        Map.get(box, :role) in [
                          :native_color_button,
                          :native_file_button,
                          :fieldset
                        ],
                        do: [
                          "/#{Map.fetch!(graphics_state_resources, {:stroke_adjust, 1.0}).name} gs"
                        ],
                        else: []
                      )
                    )
                    |> Kernel.++([rect_path(stroke_box), "S", "Q"])
                  end
                end
              end

            false ->
              []
          end

        Enum.join(fill_stream ++ border_cutout_stream(stroke_stream, box), " ")
    end
  end

  defp css_canvas_operators(canvas) do
    [
      "#{:erlang.float_to_binary(canvas.point_scale, decimals: 8)} 0 0 -#{:erlang.float_to_binary(canvas.point_scale, decimals: 8)} 0 #{format_number(canvas.height)} cm",
      "#{format_number(canvas.css_scale)} 0 0 #{format_number(canvas.css_scale)} 0 0 cm"
    ]
  end

  defp wavy_rect_stream(box, page_height, states) do
    paint = WriterValidator.prepare_wave(box, page_height)
    canvas = DrawingGeometry.css_print_canvas(page_height)
    commands = NativeElixirPdfUtilities.HtmlToPdf.TextDecorationWave.commands(paint)

    path =
      Enum.map_join(commands, " ", fn {kind, coordinates} ->
        Enum.map_join(coordinates, " ", &format_number/1) <>
          if(kind == :move, do: " m", else: " c")
      end)

    (["q"] ++
       css_canvas_operators(canvas) ++
       [
         "#{format_number(paint.x)} #{format_number(paint.y)} #{format_number(paint.width)} #{format_number(paint.height)} re W n"
       ])
    |> put_opacity(box.stroke_color, :stroke, states)
    |> put_stroke_color(box.stroke_color, paint.thickness)
    |> Kernel.++([path, "S Q"])
  end

  # Rounded dashes are drawn around the snapped center contour, with a wide
  # stroke clipped between the true outer/inner curves. This is the same fixed
  # BoxBorderPainter/StyledStrokeData geometry used by the browser source.
  defp curved_border_stream(box, page_height, _border_style, states) do
    geometry = WriterValidator.prepare_curved_border_paint(box, page_height)

    path = fn contour, subdivisions ->
      DrawingGeometry.elliptical_rect_commands(
        contour.x,
        contour.y,
        contour.width,
        contour.height,
        contour.radii,
        subdivisions
      )
      |> Enum.map_join(" ", fn {operation, coordinates} ->
        case operation do
          4 ->
            "h"

          _ ->
            Enum.map_join(coordinates, " ", &format_number(&1, 8)) <>
              " " <> Enum.at(["m", "l", "", "c"], operation)
        end
      end)
    end

    center = geometry.center
    measure = NativeElixirPdfUtilities.HtmlToPdf.CssBorderArtwork.measure(center)
    length = trunc(measure.length)
    uniform_width? = length(Enum.uniq(Map.values(geometry.widths))) == 1

    inner =
      if geometry.inner.width > 0 and geometry.inner.height > 0,
        do: [path.(geometry.inner, 4)],
        else: []

    outer =
      if is_map(get_in(box, [:initial_select_opacity, :clip])) or
           Map.has_key?(box, :css_border_surface),
         do:
           "#{format_number(geometry.outer.x)} #{format_number(geometry.outer.y)} #{format_number(geometry.outer.width)} #{format_number(geometry.outer.height)} re",
         else: path.(geometry.outer, 4)

    common =
      [
        "q",
        "#{:erlang.float_to_binary(geometry.canvas.point_scale, decimals: 8)} 0 0 -#{:erlang.float_to_binary(geometry.canvas.point_scale, decimals: 8)} 0 #{format_number(geometry.canvas.height)} cm",
        "#{format_number(geometry.canvas.css_scale)} 0 0 #{format_number(geometry.canvas.css_scale)} 0 0 cm"
      ]

    uniform? =
      (uniform_width? or uniform_border_style(box) == :solid) and
        not side_specific_border_colors?(Map.get(box, :border_colors), box.stroke_color) and
        length(Enum.uniq(Enum.map([:top, :right, :bottom, :left], &border_side_style(box, &1)))) ==
          1

    uniform? = uniform? and uniform_border_style(box) not in [:inset, :outset, :groove, :ridge]

    sides =
      if uniform?,
        do: List.wrap(Enum.find([:top, :right, :bottom, :left], &(geometry.widths[&1] > 0))),
        else: [:top, :right, :bottom, :left]

    strokes =
      Enum.flat_map(sides, fn side ->
        width = geometry.widths[side]
        style = border_side_style(box, side)
        # CSS border paint uses solid edges when there is no room for the
        # requested stripe detail. These are fixed paint rules, not limits.
        style =
          if (style == :double and width < 3) or
               (style in [:groove, :ridge] and width <= 1),
             do: :solid,
             else: style

        color = border_side_color(box, side)

        if width > 0 and style not in [:none, :hidden] and color != nil do
          clip =
            if uniform?,
              do: [],
              else: [
                geometry.sides[side]
                |> Enum.with_index()
                |> Enum.map_join(" ", fn {{x, y}, index} ->
                  "#{format_number(x)} #{format_number(y)} " <> if(index == 0, do: "m", else: "l")
                end),
                "h W n"
              ]

          parts = ["q"] ++ clip

          if style in [:dashed, :dotted] do
            parts = parts ++ [outer] ++ inner ++ ["W* n"]

            adjacent =
              case side do
                side when side in [:top, :bottom] -> [:left, :right]
                _ -> [:top, :bottom]
              end

            stroke_width = max(width, Enum.max(Enum.map(adjacent, &geometry.widths[&1])))
            dashed? = style == :dashed or width <= 3

            pattern =
              NativeElixirPdfUtilities.HtmlToPdf.CssBorderArtwork.pattern(style, width, length)

            paint_width = if(dashed?, do: stroke_width * 2.2, else: width)
            paths = NativeElixirPdfUtilities.HtmlToPdf.CssBorderArtwork.paths(measure, pattern)

            if pattern.cap == :round do
              parts
              |> put_opacity(color, :fill, states)
              |> put_fill_color(color)
              |> Kernel.++(
                Enum.flat_map(paths, fn {:dot, {x, y}} ->
                  radius = width / 2

                  [
                    path.(
                      %{
                        x: x - radius,
                        y: y - radius,
                        width: width,
                        height: width,
                        radii:
                          Map.new(
                            [:bottom_left, :bottom_right, :top_left, :top_right],
                            &{&1, {radius, radius}}
                          )
                      },
                      4
                    )
                  ]
                end) ++ ["f", "Q"]
              )
            else
              parts
              |> put_opacity(color, :stroke, states)
              |> put_stroke_color(color, paint_width)
              |> Kernel.++(
                ["0 J"] ++
                  Enum.flat_map(paths, fn {:stroke, commands} ->
                    [
                      Enum.map_join(commands, " ", fn {operation, coords} ->
                        Enum.map_join(coords, " ", &format_number(&1, 8)) <>
                          " " <> Enum.at(["m", "l", "", "c"], operation)
                      end),
                      "S"
                    ]
                  end) ++ ["Q"]
              )
            end
          else
            if style in [:double, :groove, :ridge, :inset, :outset] do
              parts = parts ++ [outer] ++ inner ++ ["W* n"]

              bands =
                case style do
                  :double ->
                    [{0.0, 1 / 3, color}, {2 / 3, 1.0, color}]

                  relief when relief in [:groove, :ridge] ->
                    {outer, inner} = relief_pair(color, side, relief, Map.get(box, :role))
                    [{0.0, 1.0, outer}, {0.5, 1.0, inner}]

                  relief when relief in [:inset, :outset] ->
                    [{0.0, 1.0, relief_color(color, side, relief, Map.get(box, :role))}]
                end

              parts ++
                Enum.flat_map(bands, fn {start, finish, color} ->
                  contours =
                    Enum.map([start, finish], fn fraction ->
                      case fraction do
                        +0.0 ->
                          geometry.outer

                        1.0 ->
                          geometry.inner

                        0.5 ->
                          geometry.center

                        _ ->
                          widths =
                            Map.new(box.border_widths, fn {edge, extent} ->
                              {edge,
                               Float.floor(extent / @css_pixel_points * fraction + 0.5) *
                                 @css_pixel_points}
                            end)

                          WriterValidator.prepare_curved_border_paint(
                            %{
                              box
                              | border_widths: widths,
                                stroke_width: box.stroke_width * fraction
                            },
                            page_height
                          ).inner
                      end
                    end)

                  # The annulus already clips the true outer and inner edges.
                  # Stripe boundaries add one clip, then paint a rectangle, as
                  # Blink does. Filling the same curved edge again compounds AA.
                  band_clip =
                    case {start, finish} do
                      {+0.0, 1.0} ->
                        []

                      {+0.0, _} ->
                        [
                          "#{format_number(geometry.outer.x)} #{format_number(geometry.outer.y)} #{format_number(geometry.outer.width)} #{format_number(geometry.outer.height)} re",
                          path.(List.last(contours), 4),
                          "W* n"
                        ]

                      {_, 1.0} ->
                        [path.(hd(contours), 4), "W n"]
                    end

                  (["q"] ++ band_clip)
                  |> put_opacity(color, :fill, states)
                  |> put_fill_color(color)
                  |> Kernel.++([
                    "#{format_number(geometry.outer.x)} #{format_number(geometry.outer.y)} #{format_number(geometry.outer.width)} #{format_number(geometry.outer.height)} re f",
                    "Q"
                  ])
                end) ++ ["Q"]
            else
              solid_paint =
                if uniform? do
                  [path.(geometry.outer, 8)] ++
                    if(geometry.inner.width > 0 and geometry.inner.height > 0,
                      do: [path.(geometry.inner, 8)],
                      else: []
                    ) ++ ["f*"]
                else
                  [outer] ++
                    inner ++
                    [
                      "W* n",
                      "#{format_number(geometry.outer.x)} #{format_number(geometry.outer.y)} #{format_number(geometry.outer.width)} #{format_number(geometry.outer.height)} re f"
                    ]
                end

              parts
              |> put_opacity(color, :fill, states)
              |> put_fill_color(color)
              |> Kernel.++(solid_paint ++ ["Q"])
            end
          end
        else
          []
        end
      end)

    common ++ strokes ++ ["Q"]
  end

  defp inset_stroke_box(box) do
    inset = box.stroke_width / 2

    %{
      box
      | x: box.x + inset,
        y: box.y + inset,
        width: max(box.width - box.stroke_width, 0.0),
        height: max(box.height - box.stroke_width, 0.0),
        border_radius: max(box.border_radius - inset, 0.0)
    }
  end

  defp clip_rectangle_stream(clip) do
    path =
      if Map.has_key?(clip, :path_commands) do
        if Map.has_key?(clip, :css_print_height) do
          height = clip.css_print_height
          canvas = DrawingGeometry.css_print_canvas(height)
          scale = canvas.point_scale * canvas.css_scale

          commands =
            Enum.map(clip.path_commands, fn {operation, coordinates} ->
              {operation,
               coordinates
               |> Enum.chunk_every(2)
               |> Enum.flat_map(fn [x, y] -> [x / 0.75, (height - y) / 0.75] end)}
            end)

          [
            "#{:erlang.float_to_binary(canvas.point_scale, decimals: 8)} 0 0 -#{:erlang.float_to_binary(canvas.point_scale, decimals: 8)} 0 #{format_number(height)} cm ",
            "#{format_number(canvas.css_scale)} 0 0 #{format_number(canvas.css_scale)} 0 0 cm ",
            path_commands(commands),
            if(clip.fill_rule == :evenodd, do: " W* n ", else: " W n "),
            "#{serialized_value(1 / scale)} 0 0 #{serialized_value(-1 / scale)} 0 #{serialized_value(height / scale)} cm "
          ]
        else
          [
            path_commands(clip.path_commands),
            if(clip.fill_rule == :evenodd, do: " W* n ", else: " W n ")
          ]
        end
      else
        if Map.has_key?(clip, :border_radii) do
          commands =
            DrawingGeometry.elliptical_rect_commands(
              clip.x,
              clip.y,
              clip.width,
              clip.height,
              clip.border_radii,
              4
            )

          [
            Enum.map_join(commands, " ", fn {operation, coordinates} ->
              case operation do
                4 ->
                  "h"

                _ ->
                  Enum.map_join(coordinates, " ", &format_number(&1, 8)) <>
                    " " <> Enum.at(["m", "l", "", "c"], operation)
              end
            end),
            " W n "
          ]
        else
          if Map.get(clip, :border_radius, 0.0) > 0 do
            [
              rounded_rect_path(
                clip.x,
                clip.y,
                clip.width,
                clip.height,
                clip.border_radius
              ),
              " W n "
            ]
          else
            [
              format_number(clip.x),
              " ",
              format_number(clip.y),
              " ",
              format_number(clip.width),
              " ",
              format_number(clip.height),
              " re W n "
            ]
          end
        end
      end

    case Map.get(clip, :inner_clip) do
      nil -> path
      inner -> [path, clip_rectangle_stream(inner)]
    end
  end

  defp image_stream(box, page_height, image_resources) do
    image_cell_stream(box, page_height, image_resources)
  end

  defp image_cell_stream(box, page_height, image_resources) do
    box =
      case Map.fetch(box, :text_baseline_offset) do
        {:ok, offset} ->
          baseline =
            DrawingGeometry.text_baseline(
              box.y - offset,
              page_height,
              Map.get(box, :baseline_snap_depth, 0)
            )

          %{box | y: baseline + offset}

        :error ->
          box
      end

    # CSS image edges are snapped in the source's top-down canvas, including
    # pages whose height is a fractional CSS pixel.
    box =
      if Map.get(box, :snap_to_css_pixel_grid, false) do
        box
        |> Map.put(:y, page_height - box.y - box.height)
        |> PageGeometry.snap_box_to_css_pixel_grid()
        |> then(&Map.put(&1, :y, page_height - &1.y - &1.height))
      else
        box
      end

    image_resource = Map.fetch!(image_resources, box.image_resource_key)

    paint = WriterValidator.prepare_image_paint(box, page_height)

    clip =
      case Map.get(box, :clip) do
        nil ->
          []

        clip ->
          if paint && paint.content_clips, do: [], else: clip_rectangle_stream(clip)
      end

    matrix =
      case paint do
        nil ->
          Enum.map_join([box.width, 0, 0, box.height, box.x, box.y], " ", &format_number/1)

        canvas ->
          scale = :erlang.float_to_binary(canvas.point_scale, decimals: 8)

          [
            scale,
            " 0 0 -",
            scale,
            " 0 ",
            format_number(canvas.height),
            " cm ",
            clip_rectangle_stream(canvas.clip),
            Enum.map(canvas.content_clips || [], &clip_rectangle_stream/1),
            Enum.map_join(canvas.transform, " ", &format_number/1)
          ]
      end

    orientation = Map.get(box.image, :image_orientation, 1)

    orientation =
      if orientation == 1,
        do: [],
        else: [
          NativeElixirPdfUtilities.HtmlToPdf.CssImageValue.orientation_matrix(orientation)
          |> Enum.map_join(" ", &format_number/1),
          " cm "
        ]

    [
      "q ",
      clip,
      matrix,
      " cm ",
      orientation,
      "/",
      image_resource.name,
      " Do Q"
    ]
  end

  defp put_fill_color(parts, color) do
    case color do
      {r, g, b} ->
        parts ++ [format_number(r), format_number(g), format_number(b), "rg"]

      {r, g, b, _alpha} ->
        parts ++ [format_number(r), format_number(g), format_number(b), "rg"]
    end
  end

  defp put_stroke_color(parts, color, stroke_width) do
    case color do
      {r, g, b} ->
        parts ++
          [
            format_number(r),
            format_number(g),
            format_number(b),
            "RG",
            format_number(stroke_width),
            "w"
          ]

      {r, g, b, _alpha} ->
        parts ++
          [
            format_number(r),
            format_number(g),
            format_number(b),
            "RG",
            format_number(stroke_width),
            "w"
          ]
    end
  end

  defp put_stroke_pattern(parts, border_style, stroke_width, side_length) do
    case NativeElixirPdfUtilities.HtmlToPdf.CssBorderArtwork.open_pattern(
           border_style,
           stroke_width,
           side_length
         ) do
      nil ->
        parts

      %{dash: dash, gap: gap, cap: cap} ->
        parts ++
          [
            "[#{format_number(dash)} #{format_number(gap)}] 0 d",
            if(cap == :round, do: "1 J", else: "0 J")
          ]
    end
  end

  defp background_fill_path(box) do
    case box do
      %{compositing_backdrop: true, snap_to_css_pixel_grid: true, border_radius: radius}
      when radius == 0 and not is_map_key(box, :border_radii) and not is_map_key(box, :shape) ->
        # Explicit edges keep the backdrop antialiased like the blended layer.
        # A PDF rectangle can take a pixel-aligned fast path on the page.
        %{x: x, y: y, width: w, height: h} = box

        path_commands([
          {0, [x, y]},
          {1, [x + w, y]},
          {1, [x + w, y + h]},
          {1, [x, y + h]},
          {1, [x, y]}
        ])

      _ ->
        rect_path(box)
    end
  end

  defp rect_path(box) do
    case Map.get(box, :shape, :rectangle) do
      shape when shape not in [:rectangle, :wave] ->
        DrawingGeometry.marker_commands(box) |> path_commands()

      shape when shape in [:rectangle, :wave] ->
        case Map.get(box, :border_radii) do
          nil ->
            radius = min(box.border_radius, min(box.width, box.height) / 2)

            if radius > 0,
              do: rounded_rect_path(box.x, box.y, box.width, box.height, radius),
              else:
                "#{format_number(box.x)} #{format_number(box.y)} #{format_number(box.width)} #{format_number(box.height)} re"

          radii ->
            DrawingGeometry.elliptical_rect_commands(
              box.x,
              box.y,
              box.width,
              box.height,
              radii,
              4
            )
            |> path_commands()
        end
    end
  end

  defp rounded_rect_path(x, y, width, height, radius) do
    DrawingGeometry.rounded_rect_commands(x, y, width, height, radius)
    |> path_commands()
  end

  defp path_commands(commands) do
    Enum.map_join(commands, " ", fn {operation, coordinates} ->
      case operation do
        4 ->
          "h"

        _ ->
          Enum.map_join(coordinates, " ", &format_number/1) <>
            " " <>
            Enum.at(["m", "l", "", "c"], operation)
      end
    end)
  end

  defp side_specific_border?(box) do
    case {Map.get(box, :border_widths), Map.get(box, :border_colors),
          Map.get(box, :border_styles)} do
      {%{top: top, right: right, bottom: bottom, left: left}, border_colors, border_styles}
      when box.stroke_width > 0 ->
        Enum.uniq([top, right, bottom, left]) |> length() > 1 or
          side_specific_border_colors?(border_colors, box.stroke_color) or
          side_specific_border_styles?(border_styles)

      _ ->
        false
    end
  end

  defp side_specific_border_styles?(border_styles) do
    case border_styles do
      %{top: top, right: right, bottom: bottom, left: left} ->
        Enum.uniq([top, right, bottom, left]) |> length() > 1 or
          Enum.any?(
            [top, right, bottom, left],
            &(&1 in [:double, :groove, :ridge, :inset, :outset])
          )

      _ ->
        false
    end
  end

  defp side_specific_border_colors?(border_colors, fallback_color) do
    case border_colors do
      %{top: top, right: right, bottom: bottom, left: left} ->
        Enum.uniq([top, right, bottom, left, fallback_color]) |> length() > 1

      _ ->
        false
    end
  end

  defp side_specific_rect_stream(box, graphics_state_resources) do
    fill_parts =
      case box.fill_color do
        nil ->
          []

        _ ->
          ["q"]
          |> put_opacity(box.fill_color, :fill, graphics_state_resources)
          |> put_fill_color(box.fill_color)
          |> Kernel.++([
            rect_path(
              if Map.has_key?(box, :css_border_surface),
                do: Map.delete(%{box | border_radius: 0}, :border_radii),
                else: box
            ),
            "f",
            "Q"
          ])
      end

    stroke_parts =
      if Map.has_key?(box, :border_radii) or
           (Map.get(box, :role) in [:temporal_host, :css_control_host] and box.border_radius > 0 and
              (length(Enum.uniq(Map.values(box.border_widths))) > 1 or
                 Enum.any?(
                   Map.values(box.border_styles),
                   &(&1 not in [:solid, :inset, :outset, :none, :hidden])
                 ))) or
           (box.border_radius > 0 and
              Enum.all?(
                Enum.map([:top, :right, :bottom, :left], &border_side_style(box, &1)),
                &(&1 in [:none, :hidden, :solid, :dotted, :dashed])
              ) and
              Enum.any?(
                Enum.map([:top, :right, :bottom, :left], &border_side_style(box, &1)),
                &(&1 in [:dotted, :dashed])
              )) do
        curved_border_stream(box, box.raster_page_height, :dashed, graphics_state_resources)
      else
        box.border_widths
        |> Enum.flat_map(fn {side, stroke_width} ->
          border_side_stream(box, side, stroke_width, graphics_state_resources)
        end)
      end

    contours =
      if Map.get(box, :role) == :temporal_host,
        do: PageGeometry.rounded_border_contours(box, box.raster_page_height)

    stroke_parts =
      if contours,
        do: ["q"] ++ Enum.map(contours, &rect_path/1) ++ ["W* n"] ++ stroke_parts ++ ["Q"],
        else: stroke_parts

    Enum.join(fill_parts ++ border_cutout_stream(stroke_parts, box), " ")
  end

  # Cut only border paint. The legend remains transparent to the fieldset's
  # background, and box-relative offsets survive pagination and inline placement.
  defp border_cutout_stream(parts, box) do
    case Map.get(box, :border_cutout) do
      nil ->
        parts

      %{x: x, y: y, width: width, height: height} ->
        cutout = %{
          x: box.x + x,
          y: box.y + box.height + y,
          width: width,
          height: height,
          border_radius: 0
        }

        ["q", rect_path(box), rect_path(cutout), "W* n"] ++ parts ++ ["Q"]
    end
  end

  defp border_side_color(box, side) do
    case Map.get(box, :border_colors) do
      %{^side => color} -> color
      _ -> box.stroke_color
    end
  end

  defp border_side_style(box, side) do
    case Map.get(box, :border_styles) do
      %{^side => border_style} -> border_style
      _ -> :solid
    end
  end

  defp uniform_border_style(box) do
    border_side_style(box, :top)
  end

  defp border_side_stream(box, side, stroke_width, graphics_state_resources) do
    border_style = border_side_style(box, side)
    color = border_side_color(box, side)

    case {stroke_width > 0, border_style, color} do
      {false, _, _} ->
        []

      {_, border_style, _} when border_style in [:none, :hidden] ->
        []

      {_, _, nil} ->
        []

      {true, :double, color} ->
        line_width = stroke_width / 3

        border_stroke(box, side, line_width, color, :solid, 0.0, graphics_state_resources) ++
          border_stroke(
            box,
            side,
            line_width,
            color,
            :solid,
            stroke_width * 2 / 3,
            graphics_state_resources
          )

      {true, border_style, color} when border_style in [:groove, :ridge] ->
        line_width = stroke_width / 2
        {outer_color, inner_color} = relief_pair(color, side, border_style, Map.get(box, :role))

        strips = [{outer_color, 0.0}, {inner_color, line_width}]
        # Blink paints relief halves from top to bottom and left to right.
        # The fill order matters where two subpixel strips share a raster pixel.
        strips =
          if Map.get(box, :role) == :fieldset and side in [:bottom, :right],
            do: Enum.reverse(strips),
            else: strips

        Enum.flat_map(strips, fn {strip_color, inset} ->
          border_stroke(
            box,
            side,
            line_width,
            strip_color,
            :solid,
            inset,
            graphics_state_resources
          )
        end)

      {true, border_style, color} when border_style in [:inset, :outset] ->
        border_stroke(
          box,
          side,
          stroke_width,
          relief_color(color, side, border_style, Map.get(box, :role)),
          :solid,
          0.0,
          graphics_state_resources
        )

      {true, border_style, color} ->
        border_stroke(
          box,
          side,
          stroke_width,
          color,
          border_style,
          0.0,
          graphics_state_resources
        )
    end
  end

  defp border_stroke(
         box,
         side,
         stroke_width,
         color,
         border_style,
         inset,
         graphics_state_resources
       ) do
    scale = @css_pixel_points
    source_edges = %{top: box.y + box.height - inset, bottom: box.y + inset + stroke_width}

    box = %{
      box
      | x: box.x / scale,
        y: box.y / scale,
        width: box.width / scale,
        height: box.height / scale
    }

    stroke_width = stroke_width / scale
    inset = inset / scale
    side_length = if side in [:top, :bottom], do: box.width, else: box.height

    painted_inset =
      case {Map.get(box, :role), border_style, side, Map.get(box, :raster_page_height)} do
        {:table_border, :solid, side, page_height}
        when side in [:top, :bottom] and is_number(page_height) ->
          # Subtract in the original point space before converting to CSS
          # pixels, retaining exact half-pixel source edges across conversion.
          top_down = (page_height - Map.fetch!(source_edges, side)) / scale
          fractional_pixel = top_down - Float.floor(top_down)
          # Chromium snaps solid table edges on the CSS pixel grid. Bottom
          # edges occupy the preceding pixel except at an exact half pixel.
          grid_edge =
            if side == :bottom and stroke_width <= 1.0 and
                 abs(fractional_pixel - 0.5) > 0.0001,
               do: Float.floor(top_down),
               else: Float.floor(top_down + 0.5)

          adjustment = top_down - grid_edge
          inset + stroke_width / 2 + if(side == :top, do: -adjustment, else: adjustment)

        _ ->
          inset + stroke_width / 2
      end

    if Map.get(box, :role) in [
         :fieldset,
         :block_fragment_paint,
         :iframe_border,
         :table_border,
         :table_cell_background,
         :table_separate_background
       ] and border_style == :solid do
      inset =
        if Map.get(box, :role) == :table_border, do: painted_inset - stroke_width / 2, else: inset

      strip =
        case side do
          :top ->
            %{
              x: box.x,
              y: box.y + box.height - inset - stroke_width,
              width: box.width,
              height: stroke_width
            }

          :bottom ->
            %{x: box.x, y: box.y + inset, width: box.width, height: stroke_width}

          :left ->
            %{x: box.x + inset, y: box.y, width: stroke_width, height: box.height}

          :right ->
            %{
              x: box.x + box.width - inset - stroke_width,
              y: box.y,
              width: stroke_width,
              height: box.height
            }
        end

      strip =
        if Map.get(box, :role) == :fieldset,
          do: strip,
          else: %{
            strip
            | x: strip.x - @raster_boundary_bias / scale,
              y: strip.y + @raster_boundary_bias / scale
          }

      ["q", "#{format_number(scale)} 0 0 #{format_number(scale)} 0 0 cm"]
      |> put_opacity(color, :fill, graphics_state_resources)
      |> put_fill_color(color)
      |> Kernel.++([rect_path(Map.put(strip, :border_radius, 0.0)), "f", "Q"])
    else
      ["q", "#{format_number(scale)} 0 0 #{format_number(scale)} 0 0 cm"]
      |> put_opacity(color, :stroke, graphics_state_resources)
      |> put_stroke_color(color, stroke_width)
      |> put_stroke_pattern(border_style, stroke_width, side_length)
      |> Kernel.++([
        border_side_path(box, side, painted_inset, border_style),
        "S",
        "Q"
      ])
    end
  end

  defp relief_pair(color, side, border_style, role) do
    outer_style =
      case border_style do
        :groove -> :inset
        :ridge -> :outset
      end

    inner_style =
      case border_style do
        :groove -> :outset
        :ridge -> :inset
      end

    {relief_color(color, side, outer_style, role), relief_color(color, side, inner_style, role)}
  end

  defp relief_color(color, side, border_style, role) do
    dark_side? = side in [:top, :left]

    dark? =
      case border_style do
        :inset -> dark_side?
        :outset -> not dark_side?
      end

    channels = color |> Tuple.to_list() |> Enum.take(3)
    value = Enum.max(channels)

    adjusted =
      case {dark?, value} do
        {false, value} when value == 0 ->
          List.duplicate(84 / 255, 3)

        {dark?, value} ->
          target = if dark?, do: max(0.0, value - 0.33), else: min(1.0, value + 0.33)
          multiplier = if value == 0.0, do: 0.0, else: target / value
          Enum.map(channels, &(round(&1 * multiplier * 255) / 255))
      end

    luminance = fn rgb ->
      rgb
      |> Tuple.to_list()
      |> Enum.take(3)
      |> Enum.zip([0.2126, 0.7152, 0.0722])
      |> Enum.reduce(0.0, fn {channel, weight}, sum ->
        linear =
          if channel <= 0.04045,
            do: channel / 12.92,
            else: :math.pow((channel + 0.055) / 1.055, 2.4)

        sum + linear * weight
      end)
    end

    # Chromium's current table relief rule gives very dark borders contrast
    # by lightening once for the shadow and twice for the lighter edge.
    adjusted =
      if role in [
           :temporal_host,
           :iframe_border,
           :table_cell_background,
           :table_separate_background,
           :table_border
         ] do
        relative_luminance = luminance.(color)

        cond do
          relative_luminance <= 0.014443844 ->
            light =
              if value == 0,
                do: List.duplicate(84 / 255, 3),
                else:
                  Enum.map(channels, &(round(&1 * min(1.0, value + 0.33) / value * 255) / 255))

            light_value = Enum.max(light)

            if dark?,
              do: light,
              else:
                Enum.map(
                  light,
                  &(round(&1 * min(1.0, light_value + 0.33) / light_value * 255) / 255)
                )

          not dark? and relative_luminance > 0.83077 ->
            channels

          true ->
            adjusted
        end
      else
        adjusted
      end

    adjusted =
      if role == :fieldset and not dark? do
        # Chromium 152's CalculateInsetOutsetColor keeps the original lighter
        # edge unless its contrast against Color::Dark is below 1.75.
        dark =
          relief_color(color, side, if(side in [:top, :left], do: :inset, else: :outset), nil)

        if (luminance.(color) + 0.05) / (luminance.(dark) + 0.05) >= 1.75,
          do: channels,
          else: adjusted
      else
        adjusted
      end

    case tuple_size(color) do
      3 -> List.to_tuple(adjusted)
      4 -> List.to_tuple(adjusted ++ [elem(color, 3)])
    end
  end

  defp border_side_path(box, side, inset, border_style) do
    left = box.x
    right = box.x + box.width
    bottom = box.y
    top = box.y + box.height

    {start_inset, end_inset} =
      case border_style do
        :dotted -> {inset, inset}
        _ -> {0.0, 0.0}
      end

    case side do
      :top ->
        y = top - inset

        "#{format_number(left + start_inset)} #{format_number(y)} m #{format_number(right - end_inset)} #{format_number(y)} l"

      :right ->
        x = right - inset

        "#{format_number(x)} #{format_number(bottom + start_inset)} m #{format_number(x)} #{format_number(top - end_inset)} l"

      :bottom ->
        pixel_alignment =
          case Map.get(box, :role) do
            role when role in [:table_border, :horizontal_rule, :fieldset] -> 0.0
            _ -> @css_pixel_points / 2
          end

        y = bottom + inset + pixel_alignment

        "#{format_number(left + start_inset)} #{format_number(y)} m #{format_number(right - end_inset)} #{format_number(y)} l"

      :left ->
        pixel_alignment =
          case Map.get(box, :role) do
            :table_border -> @css_pixel_points / 6
            _ -> 0.0
          end

        x = left + inset - pixel_alignment

        "#{format_number(x)} #{format_number(bottom + start_inset)} m #{format_number(x)} #{format_number(top - end_inset)} l"
    end
  end

  defp graphics_state_resources(pages, first_object_id) do
    pages
    |> Enum.flat_map(& &1.boxes)
    |> Enum.flat_map(&box_graphics_state_keys/1)
    |> Enum.uniq()
    |> Enum.sort()
    |> Enum.with_index()
    |> Map.new(fn {{kind, alpha} = key, index} ->
      {key,
       %{
         name: "GS#{index + 1}",
         object_id: first_object_id + index,
         kind: kind,
         alpha: alpha
       }}
    end)
  end

  defp box_graphics_state_keys(box) do
    group_keys =
      case Map.get(box, :initial_select_opacity, Map.get(box, :css_border_surface)) do
        nil -> []
        %{alpha: alpha} -> [{:group, alpha}]
      end

    group_keys =
      case box do
        %{css_compositing_scopes: [_ | _] = scopes} ->
          Enum.map(scopes, &{:compositing, {&1.opacity, &1.mix_blend_mode}}) ++ group_keys

        _ ->
          group_keys
      end

    group_keys ++
      case box.type do
        :text ->
          opacity_resource_keys(box.color, :fill) ++
            case box do
              %{text_stroke_color: color} -> opacity_resource_keys(color, :stroke)
              _ -> []
            end ++
            case Map.get(box, :font_face) do
              %{type: :embedded, synthesis: %{weight: true}} ->
                opacity_resource_keys(box.color, :stroke)

              _ ->
                []
            end

        :rect ->
          border_colors =
            case Map.get(box, :border_colors) do
              colors when is_map(colors) -> Map.values(colors)
              _ -> []
            end

          if(Map.get(box, :role) in [:native_color_button, :native_file_button, :fieldset],
            do: [{:stroke_adjust, 1.0}],
            else: []
          ) ++
            opacity_resource_keys(box.fill_color, :fill) ++
            Enum.flat_map([box.stroke_color | border_colors], fn color ->
              opacity_resource_keys(color, :stroke) ++
                if(Map.get(box, :role) == :fieldset,
                  do: opacity_resource_keys(color, :fill),
                  else: []
                )
            end)

        type
        when type in [
               :image,
               :link_region,
               :actual_text_start,
               :actual_text_end,
               :drawing_group_start,
               :drawing_group_end
             ] ->
          []
      end
  end

  defp opacity_resource_keys(color, kind) do
    case color_alpha(color) do
      alpha when is_number(alpha) and alpha < 1.0 -> [{kind, alpha * 1.0}]
      _ -> []
    end
  end

  defp graphics_state_objects(graphics_state_resources) do
    graphics_state_resources
    |> Map.values()
    |> Enum.sort_by(& &1.object_id)
    |> Enum.map(fn resource ->
      body =
        if resource.kind == :compositing do
          {alpha, mode} = resource.alpha

          "<< /Type /ExtGState /ca #{format_number(alpha)} /CA #{format_number(alpha)} /BM /#{mode} >>"
        else
          if resource.kind == :stroke_adjust do
            # Chromium's AA native button stroke serializes Skia stroke
            # adjustment. Keep this graphics state local to the button paint.
            "<< /Type /ExtGState /SA true >>"
          else
            if resource.kind == :group do
              "<< /Type /ExtGState /ca #{format_number(resource.alpha)} /CA #{format_number(resource.alpha)} >>"
            else
              alpha_key = if resource.kind == :fill, do: "/ca", else: "/CA"
              "<< /Type /ExtGState #{alpha_key} #{format_number(resource.alpha)} >>"
            end
          end
        end

      {resource.object_id, body}
    end)
  end

  defp put_opacity(parts, color, kind, graphics_state_resources) do
    case opacity_resource(color, kind, graphics_state_resources) do
      nil -> parts
      resource -> parts ++ ["/#{resource.name}", "gs"]
    end
  end

  defp opacity_resource(color, kind, graphics_state_resources) do
    case color_alpha(color) do
      alpha when is_number(alpha) and alpha < 1.0 ->
        Map.fetch!(graphics_state_resources, {kind, alpha * 1.0})

      _ ->
        nil
    end
  end

  defp color_alpha(color) do
    case color do
      {_red, _green, _blue, alpha} -> alpha
      _ -> 1.0
    end
  end

  defp color_channels(color) do
    case color do
      {red, green, blue} -> {red, green, blue}
      {red, green, blue, _alpha} -> {red, green, blue}
    end
  end

  defp font_resources(pages, first_object_id) do
    entries =
      for page <- pages, %{type: :text} = box <- page.boxes, reduce: %{} do
        acc ->
          key = font_key(box)

          case {key, Map.fetch(acc, key)} do
            {{:built_in, _name}, {:ok, _entry}} ->
              acc

            {_key, {:ok, entry}} ->
              entry = %{entry | texts: [font_text_entry(box) | entry.texts]}

              entry =
                if Map.has_key?(box, :glyph_ids),
                  do: Map.put(entry, :glyph_text?, true),
                  else: entry

              Map.put(acc, key, entry)

            {_key, :error} ->
              Map.put(acc, key, font_entry(key, box))
          end
      end

    entries
    |> Map.values()
    |> Enum.reduce({%{}, first_object_id, 1}, fn entry, {resources, object_id, index} ->
      resource = font_resource(entry, object_id, index)
      {Map.put(resources, entry.key, resource), object_id + resource.object_count, index + 1}
    end)
    |> case do
      {resources, next_object_id, _index} -> {resources, next_object_id}
    end
  end

  defp subset_font_resources(resources, subset?) do
    NativeElixirPdfUtilities.Validators.FontValidator.with_budget(fn ->
      Enum.reduce_while(resources, {:ok, %{}}, fn {key, resource}, {:ok, prepared} ->
        case Map.get(resource, :font_face) do
          %{type: :embedded} = font ->
            glyph_ids = resource.encoding.cid_to_gid |> Map.values() |> Enum.uniq() |> Enum.sort()

            {result, resource} =
              case font.data do
                <<"OTTO", _::binary>> ->
                  {NativeElixirPdfUtilities.HtmlToPdf.Font.Cff.subset(font, glyph_ids, subset?),
                   Map.put(resource, :outline_format, :cff)}

                _ ->
                  result =
                    if subset?, do: TrueTypeSubset.subset(font, glyph_ids), else: {:ok, font.data}

                  result =
                    case result do
                      {:ok, data} -> {:ok, data, data != font.data}
                      error -> error
                    end

                  {result, resource}
              end

            case result do
              {:ok, data, _subsetted?} when data == font.data ->
                {:cont, {:ok, Map.put(prepared, key, resource)}}

              {:ok, data, subsetted?} ->
                digest = :crypto.hash(:sha256, :erlang.term_to_binary({font.id, glyph_ids}))

                prefix =
                  for <<byte <- binary_part(digest, 0, 6)>>, into: "", do: <<?A + rem(byte, 26)>>

                resource =
                  if subsetted?,
                    do: %{resource | pdf_name: prefix <> "+" <> resource.pdf_name},
                    else: resource

                {:cont, {:ok, Map.put(prepared, key, Map.put(resource, :font_file_data, data))}}

              {:error, _reason} = error ->
                {:halt, error}
            end

          _ ->
            {:cont, {:ok, Map.put(prepared, key, resource)}}
        end
      end)
    end)
  end

  defp font_objects(font_resources, compress?) do
    font_resources
    |> Enum.sort_by(fn {_font, resource} -> resource.object_id end)
    |> Enum.flat_map(fn {_font, resource} ->
      case Map.get(resource, :font_face) do
        %{type: :embedded} = font ->
          embedded_font_objects(resource, font, compress?)

        _ ->
          [
            {resource.object_id,
             "<< /Type /Font /Subtype /Type1 /BaseFont /#{resource.pdf_name} >>"}
          ]
      end
    end)
  end

  defp font_entry(key, box) do
    font_face =
      case Map.get(box, :font_face) do
        nil -> %{type: :built_in, family: box.font, pdf_name: box.font}
        font_face -> font_face
      end

    entry = %{key: key, font_face: font_face, texts: [font_text_entry(box)]}
    if Map.has_key?(box, :glyph_ids), do: Map.put(entry, :glyph_text?, true), else: entry
  end

  defp font_text_entry(box) do
    spacing = Map.get(box, :letter_spacing, 0)

    case Map.fetch(box, :glyph_ids) do
      {:ok, glyph_ids} -> {box.text, spacing, glyph_ids}
      :error -> {box.text, spacing}
    end
  end

  defp glyph_encoding(entries, encoding) do
    Enum.reduce(entries, encoding, fn entry, encoding ->
      case entry do
        {text, _spacing, glyph_ids} ->
          text
          |> String.to_charlist()
          |> Enum.zip(glyph_ids)
          |> Enum.reduce(encoding, fn {unicode, glyph} = key, encoding ->
            case Map.fetch(encoding.codepoint_to_cid, key) do
              {:ok, _cid} ->
                encoding

              :error ->
                normal_cid = Map.get(encoding.codepoint_to_cid, unicode)
                normal_glyph = Map.get(encoding.cid_to_gid, normal_cid)
                # Explicit glyphs preserve literal Unicode, including presentation ligatures.
                if normal_glyph == glyph and unicode not in 0xFB00..0xFB04 do
                  %{
                    encoding
                    | codepoint_to_cid: Map.put(encoding.codepoint_to_cid, key, normal_cid)
                  }
                else
                  cid = map_size(encoding.cid_to_gid) + 1

                  %{
                    encoding
                    | codepoint_to_cid: Map.put(encoding.codepoint_to_cid, key, cid),
                      cid_to_gid: Map.put(encoding.cid_to_gid, cid, glyph),
                      cid_to_unicode: Map.put(encoding.cid_to_unicode, cid, <<unicode::utf8>>)
                  }
                end
            end
          end)

        _ ->
          encoding
      end
    end)
  end

  defp font_resource(entry, object_id, index) do
    case entry.font_face do
      %{type: :embedded} = font ->
        encoding =
          if Map.get(entry, :glyph_text?, false) do
            texts = Enum.reverse(entry.texts)
            normal_texts = Enum.filter(texts, &(tuple_size(&1) == 2))
            glyph_encoding(texts, Font.pdf_encoding(normal_texts, font))
          else
            Font.pdf_encoding(Enum.reverse(entry.texts), font)
          end

        %{
          name: "F#{index}",
          object_id: object_id,
          descendant_object_id: object_id + 1,
          descriptor_object_id: object_id + 2,
          font_file_object_id: object_id + 3,
          cid_to_gid_object_id: object_id + 4,
          to_unicode_object_id: object_id + 5,
          object_count: 6,
          font_face: font,
          widths: List.to_tuple(font.widths),
          encoding: encoding,
          pdf_name: font.pdf_name
        }

      %{type: :built_in, pdf_name: pdf_name} ->
        %{
          name: "F#{index}",
          object_id: object_id,
          object_count: 1,
          font_face: entry.font_face,
          pdf_name: pdf_name
        }
    end
  end

  defp embedded_font_objects(resource, font, compress?) do
    cff? = Map.get(resource, :outline_format) == :cff
    file_data = Map.get(resource, :font_file_data, font.data)

    [
      {resource.object_id, embedded_type0_font_object(resource)},
      {resource.descendant_object_id, embedded_cid_font_object(resource, font)},
      {resource.descriptor_object_id, embedded_descriptor_object(resource, font)},
      {resource.font_file_object_id,
       if(cff?,
         do:
           stream_object(
             file_data,
             compress?,
             " /Subtype /CIDFontType0C",
             1_024,
             &FontCache.compressed/1
           ),
         else: stream_object(file_data, compress?, &FontCache.compressed/1)
       )},
      {resource.cid_to_gid_object_id,
       if(cff?,
         do: cff_encoding_object(resource, compress?),
         else: cid_to_gid_object(resource, compress?)
       )},
      {resource.to_unicode_object_id, to_unicode_object(resource, compress?)}
    ]
  end

  defp embedded_type0_font_object(resource) do
    encoding =
      if Map.get(resource, :outline_format) == :cff,
        do: "#{resource.cid_to_gid_object_id} 0 R",
        else: "/Identity-H"

    "<< /Type /Font /Subtype /Type0 /BaseFont /#{resource.pdf_name} /Encoding #{encoding} /DescendantFonts [#{resource.descendant_object_id} 0 R] /ToUnicode #{resource.to_unicode_object_id} 0 R >>"
  end

  defp embedded_cid_font_object(resource, font) do
    {subtype, mapping} =
      if Map.get(resource, :outline_format) == :cff,
        do: {"CIDFontType0", ""},
        else: {"CIDFontType2", " /CIDToGIDMap #{resource.cid_to_gid_object_id} 0 R"}

    "<< /Type /Font /Subtype /#{subtype} /BaseFont /#{resource.pdf_name} /CIDSystemInfo << /Registry (Adobe) /Ordering (Identity) /Supplement 0 >> /FontDescriptor #{resource.descriptor_object_id} 0 R /W #{cid_widths(resource, font)}#{mapping} >>"
  end

  defp embedded_descriptor_object(resource, font) do
    {x_min, y_min, x_max, y_max} = scale_bbox(font.bbox, font.units_per_em)
    ascent = scale_metric(font.ascent, font.units_per_em)
    descent = scale_metric(font.descent, font.units_per_em)

    file_key = if Map.get(resource, :outline_format) == :cff, do: "FontFile3", else: "FontFile2"

    "<< /Type /FontDescriptor /FontName /#{resource.pdf_name} /Flags 4 /FontBBox [#{x_min} #{y_min} #{x_max} #{y_max}] /ItalicAngle 0 /Ascent #{ascent} /Descent #{descent} /CapHeight #{ascent} /StemV 80 /#{file_key} #{resource.font_file_object_id} 0 R >>"
  end

  defp to_unicode_object(resource, compress?) do
    mappings =
      resource.encoding.cid_to_unicode
      |> Enum.sort_by(fn {cid, _unicode} -> cid end)

    mapping_sections =
      mappings
      |> Enum.chunk_every(@cmap_section_size)
      |> Enum.map_join("\n", fn section ->
        [
          "#{length(section)} beginbfchar",
          Enum.map_join(section, "\n", fn {cid, unicode} ->
            extracted =
              case unicode do
                0xFB00 -> ~c"ff"
                0xFB01 -> ~c"fi"
                0xFB02 -> ~c"fl"
                0xFB03 -> ~c"ffi"
                0xFB04 -> ~c"ffl"
                value when is_binary(value) -> value
                _ -> [unicode]
              end

            encoded = :unicode.characters_to_binary(extracted, :unicode, {:utf16, :big})
            "<#{hex16(cid)}> <#{Base.encode16(encoded)}>"
          end),
          "endbfchar"
        ]
        |> Enum.join("\n")
      end)

    stream =
      [
        "/CIDInit /ProcSet findresource begin",
        "12 dict begin",
        "begincmap",
        "/CIDSystemInfo << /Registry (Adobe) /Ordering (UCS) /Supplement 0 >> def",
        "/CMapName /Adobe-Identity-UCS def",
        "/CMapType 2 def",
        "1 begincodespacerange",
        "<0000> <FFFF>",
        "endcodespacerange",
        mapping_sections,
        "endcmap",
        "CMapName currentdict /CMap defineresource pop",
        "end",
        "end"
      ]
      |> Enum.join("\n")

    stream_object(stream, compress?)
  end

  defp stream_object(data, compress?, compressor \\ &:zlib.compress/1),
    do: stream_object(data, compress?, "", 1_024, compressor)

  defp stream_object(data, compress?, entries, minimum_size, compressor \\ &:zlib.compress/1) do
    compressed =
      if compress? and byte_size(data) >= minimum_size, do: compressor.(data), else: <<>>

    ratio = Limits.get(:max_decompression_ratio)

    compressed =
      if minimum_size == 0 and compress? and ratio > 0 and
           byte_size(data) > byte_size(compressed) * ratio,
         do: bounded_image_compression(data, ratio),
         else: compressed

    if compress? and
         WriterValidator.use_compressed_stream?(
           byte_size(data),
           byte_size(compressed),
           minimum_size
         ) do
      "<<#{entries} /Length #{byte_size(compressed)} /Filter /FlateDecode >>\nstream\n" <>
        compressed <> "\nendstream"
    else
      "<<#{entries} /Length #{byte_size(data)} >>\nstream\n" <> data <> "\nendstream"
    end
  end

  # Sync flushes emit real DEFLATE blocks. Periodic flushes bound the reader's
  # expansion ratio without storing uniform image planes uncompressed.
  defp bounded_image_compression(data, ratio) do
    zlib = :zlib.open()

    try do
      :ok = :zlib.deflateInit(zlib)
      # A sync flush ends with at least four bytes. Two input bytes per allowed
      # expansion unit leave room for block alignment and the final checksum.
      chunk_size = max(ratio * 2, 1)

      blocks =
        for offset <- 0..div(byte_size(data) - 1, chunk_size) do
          offset = offset * chunk_size
          chunk = binary_part(data, offset, min(chunk_size, byte_size(data) - offset))
          :zlib.deflate(zlib, chunk, :sync)
        end

      final = :zlib.deflate(zlib, <<>>, :finish)
      :ok = :zlib.deflateEnd(zlib)
      IO.iodata_to_binary([blocks, final])
    after
      :zlib.close(zlib)
    end
  end

  defp cid_to_gid_object(resource, compress?) do
    max_cid = Enum.reduce(Map.keys(resource.encoding.cid_to_gid), 0, &max/2)

    data =
      for cid <- 0..max_cid, into: <<>> do
        <<Map.get(resource.encoding.cid_to_gid, cid, 0)::16>>
      end

    stream_object(data, compress?)
  end

  defp cff_encoding_object(resource, compress?) do
    sections =
      resource.encoding.cid_to_gid
      |> Enum.sort()
      |> Enum.chunk_every(@cmap_section_size)
      |> Enum.map_join("\n", fn mappings ->
        "#{length(mappings)} begincidchar\n" <>
          Enum.map_join(mappings, "\n", fn {code, glyph} -> "<#{hex16(code)}> #{glyph}" end) <>
          "\nendcidchar"
      end)

    stream =
      "/CIDInit /ProcSet findresource begin\n12 dict begin\nbegincmap\n/CIDSystemInfo << /Registry (Adobe) /Ordering (Identity) /Supplement 0 >> def\n/CMapName /Native-CFF-Encoding def\n/CMapType 1 def\n/WMode 0 def\n1 begincodespacerange\n<0000> <FFFF>\nendcodespacerange\n" <>
        sections <> "\nendcmap\nCMapName currentdict /CMap defineresource pop\nend\nend"

    stream_object(stream, compress?)
  end

  defp cid_widths(resource, font) do
    WriterValidator.reserve_container_entries(2 * map_size(resource.encoding.cid_to_gid))

    widths =
      resource.encoding.cid_to_gid
      |> then(fn mappings ->
        if Map.get(resource, :outline_format) == :cff,
          do: mappings |> Map.values() |> Enum.uniq() |> Map.new(&{&1, &1}),
          else: mappings
      end)
      |> Enum.sort_by(fn {cid, _glyph_id} -> cid end)
      |> Enum.map(fn {cid, glyph_id} ->
        width =
          if glyph_id < tuple_size(resource.widths),
            do: elem(resource.widths, glyph_id),
            else: font.default_width

        "#{cid} [#{format_number(width * 1000 / font.units_per_em)}]"
      end)
      |> Enum.join(" ")

    "[" <> widths <> "]"
  end

  defp font_key(box) do
    case Map.get(box, :font_face) do
      %{type: :embedded, id: id} -> {:embedded, id}
      %{type: :built_in, pdf_name: pdf_name} -> {:built_in, pdf_name}
      nil -> {:built_in, box.font}
    end
  end

  defp image_resources(pages, first_object_id, context) do
    # Image and transparency resources share these candidates. Plain text boxes
    # do not need three separate resource collection passes.
    pages =
      Enum.map(pages, fn page ->
        %{
          page
          | boxes:
              Enum.filter(page.boxes, fn box ->
                box.type == :image or Map.has_key?(box, :select_opacity_resource_key) or
                  Map.has_key?(box, :css_compositing_scopes)
              end)
        }
      end)

    pages
    |> Enum.flat_map(& &1.boxes)
    |> Enum.filter(&(&1.type == :image))
    |> Enum.uniq_by(& &1.image_resource_key)
    |> Enum.reduce({%{}, first_object_id, 1}, fn %{image: image, image_resource_key: key},
                                                 {resources, object_id, index} ->
      resource =
        case image.format do
          :pdf_form ->
            form = Map.fetch!(context.pdf_forms, image.data)
            WriterValidator.validate_retained_pdf_form!(form, context.pdf_version)

            %{
              name: "Im#{index}",
              object_id: object_id,
              object_count: 1 + map_size(form.objects),
              image: image,
              form: form
            }

          _ ->
            mask_object_id = if Map.get(image, :alpha_data), do: object_id + 1
            base_object_count = if is_nil(mask_object_id), do: 1, else: 2

            tint_object_id =
              if image.color_space == :device_cmyk, do: object_id + base_object_count

            object_count = base_object_count + if(is_nil(tint_object_id), do: 0, else: 1)

            %{
              name: "Im#{index}",
              object_id: object_id,
              object_count: object_count,
              mask_object_id: mask_object_id,
              tint_object_id: tint_object_id,
              image: image
            }
        end

      {Map.put(resources, key, resource), object_id + resource.object_count, index + 1}
    end)
    |> then(fn {resources, next_id, index} ->
      pages
      |> Enum.flat_map(fn page ->
        page.boxes
        |> Enum.with_index()
        |> Enum.flat_map(fn {box, index} ->
          case Map.get(box, :css_inner_opacity_key, Map.get(box, :select_opacity_resource_key)) do
            nil -> []
            key -> [{Map.put(box, :select_opacity_resource_key, key), index}]
          end
        end)
        |> Enum.group_by(fn {box, _index} -> box.select_opacity_resource_key end)
        |> Enum.sort_by(fn {_key, boxes} -> elem(hd(boxes), 1) end)
        |> Enum.map(fn {key, boxes} -> {key, Enum.map(boxes, &elem(&1, 0)), page} end)
      end)
      |> Enum.reduce({resources, next_id, index}, fn {key, boxes, page}, {resources, id, index} ->
        resource = %{
          name: "Select#{index}",
          object_id: id,
          object_count: 1,
          image: %{format: :select_opacity},
          boxes:
            Enum.map(
              boxes,
              &Map.drop(&1, [
                :select_opacity_resource_key,
                :css_compositing_scopes,
                :css_inner_opacity_key
              ])
            ),
          page_height: Map.get(page, :paint_frame, %{height: elem(page.size, 1)}).height,
          size:
            Map.get(page, :paint_frame, %{width: elem(page.size, 0), height: elem(page.size, 1)}),
          clip:
            Map.get(
              Map.get(
                hd(boxes),
                :initial_select_opacity,
                Map.get(hd(boxes), :css_border_surface)
              ),
              :clip
            ),
          alpha:
            Map.get(hd(boxes), :initial_select_opacity, Map.get(hd(boxes), :css_border_surface)).alpha
        }

        {Map.put(resources, key, resource), id + 1, index + 1}
      end)
      |> then(fn {resources, id, index} ->
        pages
        |> Enum.with_index()
        |> Enum.flat_map(fn {page, page_index} ->
          page.boxes
          |> Enum.flat_map(fn box ->
            case box do
              %{css_compositing_scopes: scopes} when scopes != [] ->
                for scope <- scopes,
                    do:
                      (
                        NativeElixirPdfUtilities.Validators.HtmlValidator.reserve_render_resource(
                          :max_work,
                          1,
                          :writer
                        )

                        {{:css_compositing, page_index, scope.id}, scope, box, page}
                      )

              _ ->
                []
            end
          end)
        end)
        |> Enum.group_by(&elem(&1, 0))
        |> Enum.sort_by(&elem(&1, 0))
        |> Enum.reduce({resources, id, index}, fn {key, entries}, {resources, id, index} ->
          {_, scope, _, page} = hd(entries)

          boxes =
            Enum.map(entries, fn {_, _, box, _} ->
              scopes = box.css_compositing_scopes |> Enum.drop_while(&(&1.id != scope.id)) |> tl()
              inner = Map.get(box, :css_inner_opacity_key)

              box =
                box
                |> Map.put(:css_compositing_scopes, scopes)
                |> Map.put(:css_compositing_paint, true)

              case scopes do
                [] ->
                  if inner == nil,
                    do: Map.delete(box, :select_opacity_resource_key),
                    else: Map.put(box, :select_opacity_resource_key, inner)

                [next | _] ->
                  Map.put(
                    box,
                    :select_opacity_resource_key,
                    {:css_compositing, elem(key, 1), next.id}
                  )
              end
            end)

          resource = %{
            name: "Composite#{index}",
            object_id: id,
            object_count: 1,
            image: %{format: :select_opacity},
            boxes: boxes,
            page_height: elem(page.size, 1),
            size: %{width: elem(page.size, 0), height: elem(page.size, 1)},
            clip: nil,
            alpha: scope.opacity,
            state_key: {:compositing, {scope.opacity, scope.mix_blend_mode}}
          }

          {Map.put(resources, key, resource), id + 1, index + 1}
        end)
        |> elem(0)
      end)
    end)
  end

  defp image_object_count(image_resources) do
    image_resources
    |> Map.values()
    |> Enum.reduce(0, fn resource, count -> count + resource.object_count end)
  end

  defp image_objects(image_resources) do
    image_resources
    |> Enum.sort_by(fn {_key, resource} -> resource.object_id end)
    |> Enum.flat_map(fn {_key, resource} ->
      if resource.image.format == :select_opacity,
        do: [],
        else: image_objects_for_resource(resource)
    end)
  end

  defp select_opacity_objects(images, fonts, states) do
    images
    |> Enum.filter(fn {_key, resource} -> resource.image.format == :select_opacity end)
    |> Enum.sort_by(fn {_key, resource} -> resource.object_id end)
    |> Enum.map(fn {_key, resource} ->
      resources =
        Map.reject(images, fn {_key, entry} -> entry.image.format == :select_opacity end)

      {group_fonts, resources, group_states} =
        if Map.has_key?(resource, :state_key),
          do: page_resources(%{boxes: resource.boxes}, fonts, images, states),
          else: {fonts, resources, states}

      content =
        content_stream(
          resource.boxes,
          resource.page_height,
          group_fonts,
          resources,
          group_states
        )

      bounds =
        case WriterValidator.prepare_paint_group_bounds(resource.size, resource.boxes) do
          {:ok, bounds} -> bounds
          {:error, _} = failure -> throw({:render_resource_limit, failure})
        end

      bbox = bounds |> Tuple.to_list() |> Enum.map_join(" ", &format_number/1)

      dictionary =
        "<< /Type /XObject /Subtype /Form /BBox [#{bbox}] /Group << /S /Transparency /I true /CS /DeviceRGB >> /Resources << /Font << #{font_resource_dictionary(group_fonts)} >>#{xobject_resource_dictionary(resources)}#{graphics_state_resource_dictionary(group_states)} >> /Length #{byte_size(content)} >>"

      {resource.object_id, dictionary <> "\nstream\n" <> content <> "\nendstream"}
    end)
  end

  defp image_objects_for_resource(resource) do
    if resource.image.format == :pdf_form do
      form = resource.form

      source_objects =
        Enum.sort_by(form.objects, fn {{id, generation}, _object} -> {id, generation} end)

      mapping =
        source_objects
        |> Enum.with_index(resource.object_id + 1)
        |> Map.new(fn {{ref, _object}, id} -> {ref, id} end)

      form_dictionary =
        form.content_dictionary
        |> Map.delete("Length")
        |> Map.merge(%{
          "Type" => {:name, "XObject"},
          "Subtype" => {:name, "Form"},
          "BBox" => [0, 0, form.width, form.height],
          "Matrix" => form.normalization,
          "Resources" => form.resources
        })
        |> then(fn dictionary ->
          if is_nil(form.group), do: dictionary, else: Map.put(dictionary, "Group", form.group)
        end)

      objects =
        Enum.map(source_objects, fn {ref, object} ->
          {Map.fetch!(mapping, ref), pdf_form_object(object.value, object.stream, mapping)}
        end)

      [{resource.object_id, pdf_form_object(form_dictionary, form.stream, mapping)} | objects]
    else
      image_object = {resource.object_id, image_object(resource)}

      objects =
        case resource.mask_object_id do
          nil -> [image_object]
          mask_object_id -> [image_object, {mask_object_id, image_mask_object(resource.image)}]
        end

      objects =
        case resource.tint_object_id do
          nil ->
            objects

          object_id ->
            # Multilinear interpolation reproduces the unprofiled JPEG conversion
            # R=(1-C)*(1-K), G=(1-M)*(1-K), B=(1-Y)*(1-K).
            samples =
              for black <- 0..1, yellow <- 0..1, magenta <- 0..1, cyan <- 0..1, into: <<>> do
                <<255 * (1 - cyan) * (1 - black), 255 * (1 - magenta) * (1 - black),
                  255 * (1 - yellow) * (1 - black)>>
              end

            tint =
              "<< /FunctionType 0 /Domain [0 1 0 1 0 1 0 1] /Range [0 1 0 1 0 1] /Size [2 2 2 2] /BitsPerSample 8 /Length 48 >>\nstream\n" <>
                samples <> "\nendstream"

            objects ++ [{object_id, tint}]
        end

      objects
    end
  end

  defp pdf_form_object(value, stream, mapping) do
    value = remap_pdf_form_refs(value, mapping)

    if is_binary(stream) do
      value = Map.put(value, "Length", byte_size(stream))
      serialized = serialized_value(value)
      IO.iodata_to_binary([serialized, "\nstream\n", stream, "\nendstream"])
    else
      serialized = serialized_value(value)
      IO.iodata_to_binary(serialized)
    end
  end

  defp remap_pdf_form_refs(value, mapping) do
    case value do
      {:ref, ref} ->
        {:ref, {Map.fetch!(mapping, ref), 0}}

      values when is_list(values) ->
        Enum.map(values, &remap_pdf_form_refs(&1, mapping))

      values when is_map(values) ->
        Map.new(values, fn {key, entry} -> {key, remap_pdf_form_refs(entry, mapping)} end)

      value ->
        value
    end
  end

  defp image_object(resource) do
    image = resource.image

    filter =
      case image.format do
        :png -> ""
        :jpeg -> " /Filter /DCTDecode"
      end

    smask =
      case resource.mask_object_id do
        nil -> ""
        mask_object_id -> " /SMask #{mask_object_id} 0 R"
      end

    color_transform =
      case Map.get(image, :color_transform) do
        value when value in [:rgb, :cmyk, :adobe_cmyk] -> " /DecodeParms << /ColorTransform 0 >>"
        value when value in [:ycbcr, :ycck] -> " /DecodeParms << /ColorTransform 1 >>"
        _ -> ""
      end

    color_space =
      case resource.tint_object_id do
        nil -> pdf_color_space(image.color_space)
        id -> "[/DeviceN [/JpegC /JpegM /JpegY /JpegK] /DeviceRGB #{id} 0 R]"
      end

    decode = if Map.get(image, :inverted_cmyk, false), do: " /Decode [1 0 1 0 1 0 1 0]", else: ""
    interpolation = if Map.get(image, :interpolate, false), do: " /Interpolate true", else: ""

    entries =
      " /Type /XObject /Subtype /Image /Width #{image.width_px} /Height #{image.height_px} /ColorSpace #{color_space} /BitsPerComponent #{image.bits_per_component}#{filter}#{smask}#{decode}#{color_transform}#{interpolation}"

    stream_object(image_color_data(image), image.format == :png, entries, 0)
  end

  # PDF readers resample the color image separately from its soft mask. Extend
  # visible colors by one pixel into transparent pixels so interpolation cannot
  # mix an unrelated hidden color into the visible edge. Alpha is unchanged.
  defp image_color_data(image) do
    case image do
      %{format: :png, alpha_data: alpha} when is_binary(alpha) ->
        width = image.width_px
        height = image.height_px
        sample_bytes = div(image.bits_per_component, 8)
        pixel_bytes = sample_bytes * if(image.color_space == :device_rgb, do: 3, else: 1)

        mask =
          if sample_bytes == 1 do
            alpha
          else
            for <<sample::16 <- alpha>>, into: <<>>, do: <<if(sample == 0, do: 0, else: 255)>>
          end

        for y <- 0..(height - 1), into: [] do
          row = binary_part(image.data, y * width * pixel_bytes, width * pixel_bytes)
          zeros = Regex.scan(~r/\x00+/, binary_part(mask, y * width, width), return: :index)

          {parts, offset} =
            Enum.reduce(zeros, {[], 0}, fn [{start, length}], {parts, offset} ->
              left = max(start - 1, 0)
              right = min(start + length, width - 1)

              neighbors =
                for ny <- max(y - 1, 0)..min(y + 1, height - 1),
                    [{x, count}] <-
                      Regex.scan(
                        ~r/[^\x00]+/,
                        binary_part(mask, ny * width + left, right - left + 1),
                        return: :index
                      ),
                    do: {max(start, left + x - 1), min(start + length - 1, left + x + count)}

              case neighbors do
                [] ->
                  {parts, offset}

                _ ->
                  first = neighbors |> Enum.map(&elem(&1, 0)) |> Enum.min()
                  last = neighbors |> Enum.map(&elem(&1, 1)) |> Enum.max()

                  colors =
                    for x <- first..last do
                      transparent_edge_color(
                        image.data,
                        alpha,
                        x,
                        y,
                        width,
                        height,
                        sample_bytes,
                        pixel_bytes
                      )
                    end

                  {[parts, binary_part(row, offset, first * pixel_bytes - offset), colors],
                   (last + 1) * pixel_bytes}
              end
            end)

          [parts, binary_part(row, offset, byte_size(row) - offset)]
        end
        |> IO.iodata_to_binary()

      _ ->
        image.data
    end
  end

  defp transparent_edge_color(data, alpha, x, y, width, height, sample_bytes, pixel_bytes) do
    {_alpha, index} =
      for ny <- max(y - 1, 0)..min(y + 1, height - 1),
          nx <- max(x - 1, 0)..min(x + 1, width - 1),
          reduce: {0, y * width + x} do
        {best, index} ->
          candidate = ny * width + nx

          value =
            :binary.decode_unsigned(binary_part(alpha, candidate * sample_bytes, sample_bytes))

          if value > best, do: {value, candidate}, else: {best, index}
      end

    binary_part(data, index * pixel_bytes, pixel_bytes)
  end

  defp image_mask_object(image) do
    interpolation = if Map.get(image, :interpolate, false), do: " /Interpolate true", else: ""

    entries =
      " /Type /XObject /Subtype /Image /Width #{image.width_px} /Height #{image.height_px} /ColorSpace /DeviceGray /BitsPerComponent #{image.bits_per_component}#{interpolation}"

    stream_object(Map.fetch!(image, :alpha_data), true, entries, 0)
  end

  defp font_resource_dictionary(font_resources) do
    WriterValidator.reserve_container_entries(map_size(font_resources))

    font_resources
    |> Enum.sort_by(fn {_font, resource} -> resource.object_id end)
    |> Enum.map_join(" ", fn {_font, resource} ->
      "/#{resource.name} #{resource.object_id} 0 R"
    end)
  end

  defp xobject_resource_dictionary(image_resources) do
    WriterValidator.reserve_container_entries(map_size(image_resources))

    case map_size(image_resources) do
      0 ->
        ""

      _ ->
        resources =
          image_resources
          |> Enum.sort_by(fn {_key, resource} -> resource.object_id end)
          |> Enum.map_join(" ", fn {_key, resource} ->
            "/#{resource.name} #{resource.object_id} 0 R"
          end)

        " /XObject << #{resources} >>"
    end
  end

  defp graphics_state_resource_dictionary(graphics_state_resources) do
    WriterValidator.reserve_container_entries(map_size(graphics_state_resources))

    case map_size(graphics_state_resources) do
      0 ->
        ""

      _ ->
        resources =
          graphics_state_resources
          |> Map.values()
          |> Enum.sort_by(& &1.object_id)
          |> Enum.map_join(" ", fn resource ->
            "/#{resource.name} #{resource.object_id} 0 R"
          end)

        " /ExtGState << #{resources} >>"
    end
  end

  defp image_key(image) do
    if image.format == :pdf_form do
      :crypto.hash(:sha256, image.data) |> Base.encode16(case: :lower)
    else
      :crypto.hash(:sha256, [
        if(Map.get(image, :interpolate, false), do: "interpolate", else: []),
        :erlang.term_to_binary(
          {image.format, image.width_px, image.height_px, image.color_space,
           image.bits_per_component, Map.get(image, :color_transform),
           Map.get(image, :inverted_cmyk, false), Map.get(image, :layer)}
        ),
        image.data,
        Map.get(image, :alpha_data) || ""
      ])
      |> Base.encode16(case: :lower)
    end
  end

  defp pdf_color_space(color_space) do
    case color_space do
      :device_gray -> "/DeviceGray"
      :device_rgb -> "/DeviceRGB"
    end
  end

  defp scale_bbox({x_min, y_min, x_max, y_max}, units_per_em) do
    {
      scale_metric(x_min, units_per_em),
      scale_metric(y_min, units_per_em),
      scale_metric(x_max, units_per_em),
      scale_metric(y_max, units_per_em)
    }
  end

  defp scale_metric(value, units_per_em) do
    value
    |> Kernel.*(1000)
    |> Kernel./(units_per_em)
    |> Float.round()
    |> trunc()
  end

  defp hex16(value) do
    value
    |> Integer.to_string(16)
    |> String.pad_leading(4, "0")
    |> String.upcase()
  end

  defp objects_to_pdf(objects, info_object_id, trailer) do
    header = "%PDF-#{trailer.version}\n%\xFF\xFF\xFF\xFF\n"

    {body, offsets, position} =
      Enum.reduce(objects, {[], [], byte_size(header)}, fn {id, content},
                                                           {pieces, offsets, position} ->
        HtmlValidator.check_render_resource(
          :max_output_bytes,
          position + IO.iodata_length(content),
          :writer
        )

        WriterValidator.reserve_output_containers(content)

        object = "#{id} 0 obj\n#{content}\nendobj\n"

        {[object | pieces], [position | offsets], position + byte_size(object)}
      end)

    body = Enum.reverse(body)
    offsets = Enum.reverse(offsets)
    xref_position = position
    size = length(objects) + 1

    xref_entries =
      offsets
      |> Enum.map(&"#{pad_offset(&1)} 00000 n \n")
      |> Enum.join()

    info_reference = if is_integer(info_object_id), do: " /Info #{info_object_id} 0 R", else: ""

    id_entry = if trailer.id == nil, do: [], else: [" /ID ", serialized_value(trailer.id)]

    output = [
      header,
      body,
      "xref\n0 #{size}\n0000000000 65535 f \n",
      xref_entries,
      "trailer\n<< /Size #{size} /Root 1 0 R#{info_reference}",
      id_entry,
      " >>\nstartxref\n#{xref_position}\n%%EOF\n"
    ]

    bytes = IO.iodata_length(output)
    HtmlValidator.check_render_resource(:max_output_bytes, bytes, :writer)
    HtmlValidator.check_render_resource(:max_input_bytes, bytes, :writer)
    IO.iodata_to_binary(output)
  end

  defp serialized_value(value) do
    case InfoCodec.serialize_value(value) do
      {:ok, encoded} -> encoded
      {:error, _} = error -> throw({:render_resource_limit, error})
    end
  end

  defp escape_text(text) do
    case :binary.match(text, ["\\", "(", ")", "\r", "\n"]) do
      :nomatch ->
        text

      _ ->
        text
        |> String.replace("\\", "\\\\")
        |> String.replace("(", "\\(")
        |> String.replace(")", "\\)")
        |> String.replace("\r\n", "\\n")
        |> String.replace("\n", "\\n")
        |> String.replace("\r", "\\n")
    end
  end

  defp pad_offset(offset) do
    offset
    |> Integer.to_string()
    |> String.pad_leading(10, "0")
  end

  defp format_number(number, decimals \\ 4) do
    case number do
      integer when is_integer(integer) ->
        Integer.to_string(integer)

      number when number == trunc(number) ->
        Integer.to_string(trunc(number))

      number ->
        rounded = Float.round(number, decimals)

        case rounded == trunc(rounded) do
          true ->
            Integer.to_string(trunc(rounded))

          false ->
            :erlang.float_to_binary(rounded, [:compact, decimals: decimals])
        end
    end
  end
end
