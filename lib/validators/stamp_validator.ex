defmodule NativeElixirPdfUtilities.Validators.StampValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.HtmlToPdf.Font
  alias NativeElixirPdfUtilities.Limits
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.Pdf.ObjectMapping
  alias NativeElixirPdfUtilities.Validators.OptionalContentValidator
  alias NativeElixirPdfUtilities.Validators.PdfColorValidator
  alias NativeElixirPdfUtilities.Validators.PdfValidator
  alias NativeElixirPdfUtilities.Validators.TransformValidator
  alias NativeElixirPdfUtilities.Validators.IncrementalValidator

  @positions [
    :top_left,
    :top_center,
    :top_right,
    :center_left,
    :center,
    :center_right,
    :bottom_left,
    :bottom_center,
    :bottom_right
  ]
  @text_option_keys [
    :pages,
    :position,
    :margin,
    :font,
    :fonts,
    :font_weight,
    :font_style,
    :size,
    :color,
    :opacity,
    :rotation,
    :system_font_discovery,
    :pdf_version
  ]
  @page_number_option_keys @text_option_keys ++ [:format, :numbering]
  @overlay_option_keys [:pages, :overlay_pages, :fit, :opacity, :pdf_version]

  @doc "Admits both source binaries against the same input allowance before either PDF is parsed."
  @spec admit_overlay_inputs(term(), term()) :: :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def admit_overlay_inputs(target, overlay) do
    if is_binary(target) and is_binary(overlay) do
      NativeElixirPdfUtilities.Validators.ResourceBudgetValidator.reserve(
        :max_input_bytes,
        byte_size(target) + byte_size(overlay),
        :limits,
        module: __MODULE__,
        operation: :overlay_pdf
      )
    else
      error(:input, :invalid_pdf_input, "PDF input must be a binary")
    end
  end

  @doc false
  @spec admit_text_inputs(term(), term()) :: :ok | {:error, {atom(), map()}}
  def admit_text_inputs(pdf, text) do
    with :ok <- PdfValidator.validate_input(pdf),
         :ok <- validate_text_size(text) do
      NativeElixirPdfUtilities.Validators.ResourceBudgetValidator.reserve(
        :max_input_bytes,
        byte_size(pdf) + byte_size(text),
        :limits,
        module: __MODULE__,
        operation: :stamp
      )
    end
  end

  @doc false
  @spec prepare_text(PdfValidator.context(), term(), term(), :text | :watermark) ::
          {:ok, map()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_text(context, text, options, kind) do
    defaults =
      case kind do
        :text ->
          %{position: :center, margin: 24.0, size: 12.0, opacity: 1.0, rotation: 0.0}

        :watermark ->
          %{position: :center, margin: 24.0, size: :auto, opacity: 0.15, rotation: 45.0}
      end

    with {:ok, text} <- validate_text(text),
         {:ok, options} <- normalize_options(options, @text_option_keys),
         {:ok, target} <- stamp_target(context, options),
         {:ok, settings} <- text_settings(options, defaults),
         {:ok, target_pages} <- selected_target_pages(context, Map.get(options, :pages, :all)),
         :ok <-
           validate_appearance_expansion(
             length(target_pages),
             byte_size(text) * length(target_pages)
           ),
         {:ok, font_face} <- selected_font(options, [text]),
         {:ok, appearances} <-
           text_appearances(
             target_pages,
             List.duplicate(text, length(target_pages)),
             font_face,
             settings
           ) do
      {:ok,
       %{
         target_pages: target_pages,
         appearances: appearances,
         target_version: target,
         tag_edit: :text
       }}
    end
  end

  @doc false
  @spec prepare_page_numbers(PdfValidator.context(), term()) ::
          {:ok, map()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_page_numbers(context, options) do
    defaults = %{position: :bottom_center, margin: 24.0, size: 9.0, opacity: 1.0, rotation: 0.0}

    with {:ok, options} <- normalize_options(options, @page_number_option_keys),
         {:ok, target} <- stamp_target(context, options),
         {:ok, format} <-
           page_number_format(Map.get(options, :format, "Page {{page}} of {{pages}}")),
         {:ok, numbering} <- numbering_mode(Map.get(options, :numbering, :document)),
         {:ok, settings} <- text_settings(options, defaults),
         {:ok, target_pages} <- selected_target_pages(context, Map.get(options, :pages, :all)),
         {:ok, texts} <- page_number_texts(target_pages, length(context.pages), format, numbering),
         {:ok, font_face} <- selected_font(options, texts),
         {:ok, appearances} <- text_appearances(target_pages, texts, font_face, settings) do
      {:ok,
       %{
         target_pages: target_pages,
         appearances: appearances,
         target_version: target,
         tag_edit: :pagination
       }}
    end
  end

  @doc false
  @spec prepare_overlay(PdfValidator.context(), PdfValidator.context(), term()) ::
          {:ok, map()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_overlay(target_context, overlay_context, options) do
    with {:ok, options} <- normalize_options(options, @overlay_option_keys),
         {:ok, target} <- stamp_target(target_context, options),
         {:ok, fit} <- fit_mode(Map.get(options, :fit, :exact)),
         {:ok, opacity} <- opacity(Map.get(options, :opacity, 1.0)),
         {:ok, target_pages} <-
           selected_target_pages(target_context, Map.get(options, :pages, :all)),
         {:ok, overlay_page_numbers} <-
           overlay_page_numbers(
             Map.get(options, :overlay_pages, {:repeat, 1}),
             length(overlay_context.pages),
             length(target_pages)
           ),
         :ok <-
           PdfValidator.validate_artwork_import(
             overlay_context,
             overlay_page_numbers,
             :overlay,
             :preserve
           ) do
      prepare_overlay_pages(
        target_context,
        target_pages,
        overlay_context,
        overlay_page_numbers,
        fit,
        opacity,
        List.duplicate(nil, length(target_pages)),
        target
      )
    end
  end

  @doc false
  @spec prepare_review(PdfValidator.context(), PdfValidator.context(), [map()]) ::
          {:ok, map()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_review(target, source, frames) do
    numbers = Enum.map(frames, & &1.source)

    with {:ok, pages} <- selected_target_pages(target, Enum.map(frames, & &1.target)),
         :ok <- PdfValidator.validate_artwork_import(source, numbers, :overlay, :preserve) do
      prepare_overlay_pages(
        target,
        pages,
        source,
        numbers,
        :contain,
        1.0,
        Enum.map(frames, &{:background, &1.matrix}),
        target.declaration.version
      )
    end
  end

  @doc false
  @spec prepare_generated_overlay(PdfValidator.context(), PdfValidator.context(), map()) ::
          {:ok, map()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_generated_overlay(target_context, overlay_context, text_plan) do
    case text_plan do
      %{target_pages: target_pages, appearances: appearances, target_version: target}
      when is_list(target_pages) and is_list(appearances) and
             length(target_pages) == length(appearances) ->
        transforms =
          Enum.map(appearances, fn appearance ->
            %{rotation: appearance.rotation, pivot: appearance.pivot}
          end)

        with {:ok, plan} <-
               prepare_overlay_pages(
                 target_context,
                 target_pages,
                 overlay_context,
                 page_numbers(length(appearances)),
                 :exact,
                 1.0,
                 transforms,
                 target
               ) do
          {:ok, Map.put(plan, :tag_edit, Map.get(text_plan, :tag_edit, :overlay))}
        end

      _ ->
        error(:validation, :invalid_pdf_input, "prepared text stamp is malformed")
    end
  end

  defp validate_text(text) do
    with :ok <- validate_text_size(text) do
      if String.valid?(text) and String.trim(text) != "",
        do: {:ok, text},
        else: error(:stamp, :invalid_stamp, "stamp text must be a non-empty UTF-8 string")
    end
  end

  defp validate_text_size(text) do
    cond do
      not is_binary(text) ->
        error(:stamp, :invalid_stamp, "stamp text must be a non-empty UTF-8 string")

      byte_size(text) > Limits.get(:max_input_bytes) ->
        error(:limits, :resource_limit_exceeded, "stamp text exceeds the byte limit")

      true ->
        :ok
    end
  end

  defp validate_appearance_expansion(count, bytes) do
    if count <= Limits.get(:max_entries) and
         bytes <= Limits.get(:max_output_bytes),
       do: :ok,
       else:
         error(
           :limits,
           :resource_limit_exceeded,
           "stamp appearances exceed the aggregate text or appearance count limit"
         )
  end

  defp normalize_options(options, allowed_keys) do
    case options do
      options when is_list(options) ->
        case Keyword.keyword?(options) do
          true ->
            keys = Keyword.keys(options)

            cond do
              length(keys) != length(Enum.uniq(keys)) ->
                error(:options, :invalid_options, "stamp options must not repeat keys")

              Enum.any?(keys, &(&1 not in allowed_keys)) ->
                error(:options, :invalid_options, "stamp options contain an unsupported key")

              true ->
                {:ok, Map.new(options)}
            end

          false ->
            error(:options, :invalid_options, "stamp options must be a keyword list")
        end

      _ ->
        error(:options, :invalid_options, "stamp options must be a keyword list")
    end
  end

  defp text_settings(options, defaults) do
    with {:ok, position} <- position(Map.get(options, :position, defaults.position)),
         {:ok, margin} <- nonnegative_number(Map.get(options, :margin, defaults.margin), "margin"),
         {:ok, size} <- font_size(Map.get(options, :size, defaults.size)),
         {:ok, color} <- color(Map.get(options, :color, {0.25, 0.25, 0.25})),
         {:ok, opacity} <- opacity(Map.get(options, :opacity, defaults.opacity)),
         {:ok, rotation} <- number(Map.get(options, :rotation, defaults.rotation), "rotation") do
      {:ok,
       %{
         position: position,
         margin: margin,
         size: size,
         color: color,
         opacity: opacity,
         rotation: rotation
       }}
    end
  end

  defp position(value) do
    case value do
      value when value in @positions ->
        {:ok, value}

      {x, y} ->
        with {:ok, x} <- number(x, "position x"),
             {:ok, y} <- number(y, "position y"),
             do: {:ok, {x, y}}

      _ ->
        error(:options, :invalid_options, "position must be a supported anchor or {x, y}")
    end
  end

  defp font_size(value) do
    case value do
      :auto ->
        {:ok, :auto}

      value ->
        with {:ok, size} <- number(value, "font size"),
             true <- size > 0 do
          {:ok, size}
        else
          false ->
            error(:options, :invalid_options, "font size must be :auto or a positive number")

          error ->
            error
        end
    end
  end

  defp color(value) do
    case value do
      {red, green, blue} ->
        case Enum.all?([red, green, blue], &(is_number(&1) and &1 >= 0 and &1 <= 1)) do
          true -> {:ok, {red * 1.0, green * 1.0, blue * 1.0}}
          false -> invalid_color()
        end

      _ ->
        invalid_color()
    end
  end

  defp invalid_color do
    error(:options, :invalid_options, "color must be an RGB tuple with channels from 0 to 1")
  end

  defp opacity(value) do
    case is_number(value) and value >= 0 and value <= 1 do
      true -> {:ok, value * 1.0}
      false -> error(:options, :invalid_options, "opacity must be a number from 0 to 1")
    end
  end

  defp number(value, label) do
    case PdfValidator.float_number(value) do
      {:ok, value} ->
        {:ok, value}

      :error ->
        error(
          :options,
          :invalid_options,
          "#{label} must be a representable number within max_numeric_magnitude"
        )
    end
  end

  defp nonnegative_number(value, label) do
    with {:ok, value} <- number(value, label), true <- value >= 0 do
      {:ok, value}
    else
      false -> error(:options, :invalid_options, "#{label} must be a non-negative number")
      error -> error
    end
  end

  defp selected_font(options, texts) do
    family = Map.get(options, :font, "DejaVu Sans")
    fonts = Map.get(options, :fonts, [])
    weight = Map.get(options, :font_weight, 400)
    style = Map.get(options, :font_style, :normal)
    discovery = Map.get(options, :system_font_discovery, false)

    case is_binary(family) and String.trim(family) != "" and is_boolean(discovery) and
           is_number(weight) and weight >= 100 and weight <= 900 and
           style in [:normal, :italic] do
      false ->
        error(:font, :invalid_options, "stamp font configuration is invalid")

      true ->
        with {:ok, registry} <-
               Font.load_registry(fonts: fonts, system_font_discovery: discovery),
             [font_face | _rest] <- Font.requested_faces(family, weight, style, registry),
             true <- Enum.all?(texts, &Font.covers_shaping_input?(font_face, &1)) do
          {:ok, font_face}
        else
          false ->
            error(
              :font,
              :unsupported_glyph,
              "selected stamp font cannot encode the requested text"
            )

          _ ->
            error(:font, :invalid_options, "selected stamp font is unavailable or invalid")
        end
    end
  end

  defp selected_target_pages(context, selection) do
    case context do
      %{document: document, pages: pages} when is_map(document) and is_list(pages) ->
        with {:ok, page_numbers} <- selected_page_numbers(selection, length(pages)) do
          indexed =
            pages |> Enum.with_index(1) |> Map.new(fn {page, number} -> {number, page} end)

          page_numbers
          |> Enum.reduce_while({:ok, []}, fn page_number, {:ok, prepared} ->
            page = Map.fetch!(indexed, page_number)

            case prepare_page(document, page, page_number) do
              {:ok, page} -> {:cont, {:ok, [page | prepared]}}
              {:error, _error} = page_error -> {:halt, page_error}
            end
          end)
          |> case do
            {:ok, prepared} -> {:ok, Enum.reverse(prepared)}
            {:error, _error} = page_error -> page_error
          end
        end

      _ ->
        error(:validation, :invalid_pdf_input, "shared PDF validation context is malformed")
    end
  end

  defp selected_page_numbers(selection, page_count) do
    case selection do
      :all ->
        case page_count do
          0 ->
            error(:page_selection, :invalid_page_selection, "stamping requires at least one page")

          page_count ->
            {:ok, page_numbers(page_count)}
        end

      selection ->
        TransformValidator.expand_page_selection(selection, page_count, false)
    end
  end

  @doc false
  @spec prepare_page(map(), map(), pos_integer()) ::
          {:ok, map()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_page(document, page, page_number) do
    crop_value = page.crop_box || page.media_box

    with {:ok, [media_left, media_bottom, media_right, media_top]} <-
           PdfValidator.number_array(document, page.media_box, 4),
         true <- media_right > media_left and media_top > media_bottom,
         {:ok, [crop_left, crop_bottom, crop_right, crop_top]} <-
           PdfValidator.number_array(document, crop_value, 4),
         true <- crop_right > crop_left and crop_top > crop_bottom,
         [left, bottom, right, top] = crop_box <-
           [
             max(media_left, crop_left),
             max(media_bottom, crop_bottom),
             min(media_right, crop_right),
             min(media_top, crop_top)
           ],
         true <- right > left and top > bottom,
         {:ok, rotation} <- resolved_rotation(document, page.rotate),
         {:ok, user_unit} <- resolved_user_unit(document, page.dictionary),
         {:ok, resources} <- resolved_resources(document, page.resources),
         {:ok, contents} <- PdfValidator.content_references(document, page.dictionary) do
      {width, height} =
        case rotation in [90, 270] do
          true -> {(top - bottom) * user_unit, (right - left) * user_unit}
          false -> {(right - left) * user_unit, (top - bottom) * user_unit}
        end

      normalization = normalization_matrix(crop_box, rotation, user_unit)

      inverse = inverse_normalization_matrix(crop_box, rotation, user_unit)

      with true <- width > 0 and height > 0,
           :ok <-
             PdfValidator.validate_geometry_numbers([width, height] ++ normalization ++ inverse) do
        {:ok,
         %{
           page_number: page_number,
           ref: page.ref,
           dictionary: page.dictionary,
           resources: resources,
           contents: contents,
           media_box: [media_left, media_bottom, media_right, media_top],
           crop_box: crop_box,
           rotation: rotation,
           user_unit: user_unit,
           width: width * 1.0,
           height: height * 1.0,
           normalization: normalization,
           inverse_normalization: inverse
         }}
      else
        false ->
          page_error(page_number, "has unrepresentable stamping geometry")

        {:error, {reason, diagnostic}} ->
          page_error(page_number, "has invalid stamping geometry: #{diagnostic.message}", reason)
      end
    else
      false ->
        page_error(page_number, "has an invalid effective page box")

      {:error, {:resource_limit_exceeded, diagnostic}} ->
        {:error,
         {:resource_limit_exceeded,
          Diagnostics.with_context(diagnostic, source: "page #{page_number}")}}

      _error ->
        page_error(page_number, "has malformed stamping geometry or resources")
    end
  rescue
    ArithmeticError -> page_error(page_number, "has unrepresentable stamping geometry")
  end

  defp resolved_rotation(document, value) do
    with {:ok, rotation} <- PdfValidator.resolve(document, value || 0) do
      if is_integer(rotation) and rem(rotation, 90) == 0 do
        {:ok, Integer.mod(rotation, 360)}
      else
        :error
      end
    end
  end

  defp resolved_user_unit(document, dictionary) do
    with {:ok, raw_unit} <- PdfValidator.optional_entry(document, dictionary, "UserUnit", 1),
         {:ok, unit} <- PdfValidator.float_number(raw_unit) do
      if unit > 0, do: {:ok, unit}, else: :error
    end
  end

  defp resolved_resources(document, value) do
    with {:ok, resolved} <- PdfValidator.resolve(document, value) do
      case resolved do
        nil ->
          {:ok, %{}}

        resources when is_map(resources) ->
          with {:ok, resources} <- materialize_resource_category(document, resources, "XObject") do
            materialize_resource_category(document, resources, "ExtGState")
          end

        _ ->
          :error
      end
    end
  end

  defp materialize_resource_category(document, resources, category) do
    case Map.get(resources, category) do
      nil ->
        {:ok, resources}

      value ->
        with {:ok, dictionary} <- PdfValidator.dictionary(document, value) do
          {:ok, Map.put(resources, category, dictionary)}
        end
    end
  end

  defp text_appearances(target_pages, texts, font_face, settings) do
    appearances =
      Enum.zip(target_pages, texts)
      |> Enum.map(fn {page, text} -> text_appearance(page, text, font_face, settings) end)

    {:ok, appearances}
  end

  defp text_appearance(page, text, font_face, settings) do
    size = resolved_stamp_size(settings.size, page, text, font_face)
    width = Font.text_width(text, font_face, size)
    {x, y, pivot} = text_position(settings.position, settings.margin, page, width, size)
    {red, green, blue} = settings.color

    box = %{
      type: :text,
      text: text,
      x: x,
      y: y,
      font_size: size,
      font: Font.pdf_name(font_face),
      font_face: font_face,
      color: {red, green, blue, settings.opacity}
    }

    %{
      page: %{size: {page.width, page.height}, boxes: [box]},
      rotation: settings.rotation,
      pivot: pivot
    }
  end

  defp resolved_stamp_size(size, page, text, font_face) do
    case size do
      :auto ->
        width_at_one = max(Font.text_width(text, font_face, 1.0), 0.001)
        min(min(page.width, page.height) * 0.15, page.width * 0.8 / width_at_one)

      size ->
        size
    end
  end

  defp text_position(position, margin, page, text_width, size) do
    {horizontal, vertical, anchor_x, anchor_y} =
      case position do
        :top_left -> {:left, :top, margin, margin}
        :top_center -> {:center, :top, page.width / 2, margin}
        :top_right -> {:right, :top, page.width - margin, margin}
        :center_left -> {:left, :center, margin, page.height / 2}
        :center -> {:center, :center, page.width / 2, page.height / 2}
        :center_right -> {:right, :center, page.width - margin, page.height / 2}
        :bottom_left -> {:left, :bottom, margin, page.height - margin}
        :bottom_center -> {:center, :bottom, page.width / 2, page.height - margin}
        :bottom_right -> {:right, :bottom, page.width - margin, page.height - margin}
        {x, y} -> {:left, :top, x, y}
      end

    x =
      case horizontal do
        :left -> anchor_x
        :center -> anchor_x - text_width / 2
        :right -> anchor_x - text_width
      end

    y =
      case vertical do
        :top -> page.height - anchor_y - size
        :center -> page.height - anchor_y - size / 2
        :bottom -> page.height - anchor_y
      end

    {x, y, {x + text_width / 2, y + size / 2}}
  end

  defp page_number_format(format) do
    case is_binary(format) and String.valid?(format) and format != "" and
           Regex.match?(~r/{{(?:page|pages)}}/, format) do
      true ->
        validate_text(format)

      false ->
        error(:options, :invalid_options, "page-number format must contain {{page}} or {{pages}}")
    end
  end

  defp numbering_mode(mode) do
    case mode in [:document, :selection] do
      true -> {:ok, mode}
      false -> error(:options, :invalid_options, "numbering must be :document or :selection")
    end
  end

  defp page_number_texts(target_pages, document_count, format, numbering) do
    count = length(target_pages)
    pages = if numbering == :document, do: document_count, else: count
    page_tokens = length(:binary.matches(format, "{{page}}"))
    pages_tokens = length(:binary.matches(format, "{{pages}}"))
    literal_bytes = byte_size(format) - page_tokens * 8 - pages_tokens * 9

    page_digits =
      target_pages
      |> Enum.with_index(1)
      |> Enum.reduce(0, fn {target, selection_number}, total ->
        page = if numbering == :document, do: target.page_number, else: selection_number
        total + byte_size(Integer.to_string(page))
      end)

    total_bytes =
      literal_bytes * count + page_tokens * page_digits +
        pages_tokens * byte_size(Integer.to_string(pages)) * count

    with :ok <- validate_appearance_expansion(count, total_bytes) do
      if total_bytes > Limits.get(:max_input_bytes) do
        error(:limits, :resource_limit_exceeded, "stamp text exceeds the byte limit")
      else
        texts =
          target_pages
          |> Enum.with_index(1)
          |> Enum.map(fn {target, selection_number} ->
            page = if numbering == :document, do: target.page_number, else: selection_number

            format
            |> String.replace("{{page}}", Integer.to_string(page))
            |> String.replace("{{pages}}", Integer.to_string(pages))
          end)

        {:ok, texts}
      end
    end
  end

  defp fit_mode(mode) do
    case mode in [:exact, :contain, :cover, :stretch] do
      true ->
        {:ok, mode}

      false ->
        error(:options, :invalid_options, "fit must be :exact, :contain, :cover, or :stretch")
    end
  end

  defp overlay_page_numbers(mapping, overlay_count, target_count) do
    case mapping do
      :match when overlay_count == target_count and target_count > 0 ->
        {:ok, page_numbers(target_count)}

      :match ->
        error(:overlay, :invalid_stamp, "matched overlay and target page counts must be equal")

      {:repeat, page} when is_integer(page) and page > 0 and page <= overlay_count ->
        {:ok, List.duplicate(page, target_count)}

      {:repeat, _page} ->
        error(:overlay, :page_out_of_bounds, "repeated overlay page is outside the overlay PDF")

      _ ->
        error(:options, :invalid_options, "overlay_pages must be :match or {:repeat, page}")
    end
  end

  defp prepare_overlay_pages(
         target_context,
         target_pages,
         overlay_context,
         overlay_page_numbers,
         fit,
         opacity,
         transforms,
         target
       ) do
    with {:ok, source_pages} <- source_pages(overlay_context, overlay_page_numbers),
         :ok <- validate_fit(target_pages, source_pages, overlay_page_numbers, fit),
         {:ok, layers} <- OptionalContentValidator.prepare(overlay_context),
         {:ok, target_layers} <-
           if(layers, do: OptionalContentValidator.prepare(target_context), else: {:ok, nil}),
         {:ok, copied_objects} <- copied_resource_objects(overlay_context, source_pages, layers),
         page_pairs =
           Enum.zip_with(overlay_page_numbers, target_pages, &{Map.fetch!(source_pages, &1), &2}),
         :ok <-
           validate_overlay_colour(
             target_context,
             overlay_context,
             page_pairs,
             source_pages,
             copied_objects,
             target
           ),
         :ok <-
           validate_object_capacity(
             target_context,
             copied_objects,
             Map.values(source_pages),
             target_pages,
             opacity
           ) do
      Enum.zip(page_pairs, transforms)
      |> Enum.reduce_while({:ok, []}, fn {{source, target}, transform}, {:ok, placements} ->
        case prepare_placement_matrix(source, target, fit, transform) do
          {:ok, matrix} ->
            placement = %{
              target: target,
              source: source,
              transform: transform,
              fit: fit,
              matrix: matrix
            }

            {:cont, {:ok, [placement | placements]}}

          error ->
            {:halt, error}
        end
      end)
      |> case do
        {:ok, placements} ->
          {:ok,
           %{
             target_context: target_context,
             overlay_context: overlay_context,
             source_layers: layers,
             target_layers: target_layers,
             placements: Enum.reverse(placements),
             copied_objects: copied_objects,
             target_version: target,
             opacity: opacity
           }}

        error ->
          error
      end
    end
  end

  defp validate_overlay_colour(
         destination,
         source,
         page_pairs,
         source_pages,
         objects,
         target
       ) do
    page_values =
      Stream.map(source_pages, fn {_, page} ->
        %{"Resources" => page.resources, "Group" => page.group}
      end)

    values = Stream.concat(page_values, Stream.map(objects, fn {_, object} -> object.value end))

    with :ok <- PdfColorValidator.validate_values_for_target(source.document, values, target, []),
         do: PdfColorValidator.validate_overlay_intents(source, destination, page_pairs, target)
  end

  defp stamp_target(context, options) do
    with {:ok, request} <-
           IncrementalValidator.target(Map.to_list(Map.take(options, [:pdf_version]))) do
      {:ok, IncrementalValidator.effective_target(context, request)}
    end
  end

  defp source_pages(context, requested_numbers) do
    indexed =
      context.pages |> Enum.with_index(1) |> Map.new(fn {page, number} -> {number, page} end)

    requested_numbers
    |> Enum.uniq()
    |> Enum.reduce_while({:ok, %{}, 0}, fn page_number, {:ok, pages, decoded_bytes} ->
      page = Map.fetch!(indexed, page_number)

      with {:ok, prepared} <- prepare_page(context.document, page, page_number),
           {:ok, content, decoded_bytes} <-
             decode_page_contents(context.document, prepared.contents, decoded_bytes),
           {:ok, group} <- resolved_group(context.document, page.dictionary) do
        prepared = Map.merge(prepared, %{content: content, group: group})

        prepared =
          case get_in(context, [:widget_artwork, page_number]) do
            nil ->
              prepared

            {resources, paint} ->
              resources = Map.merge(resources, Map.take(prepared.resources, ["ExtGState"]))

              %{
                prepared
                | resources: resources,
                  content: IO.iodata_to_binary(["q\n", content, "\nQ\n", paint])
              }
          end

        {:cont, {:ok, Map.put(pages, page_number, prepared), decoded_bytes}}
      else
        {:error, _error} = page_error ->
          {:halt, page_error}
      end
    end)
    |> case do
      {:ok, pages, _decoded_bytes} -> {:ok, pages}
      {:error, _error} = page_error -> page_error
    end
  end

  defp decode_page_contents(document, references, decoded_bytes) do
    limit = Limits.get(:max_decoded_bytes)

    references
    |> Enum.reduce_while({:ok, [], decoded_bytes}, fn reference, {:ok, parts, decoded_bytes} ->
      case Reader.decoded_stream(document, reference) do
        {:ok, content} ->
          decoded_bytes = decoded_bytes + byte_size(content) + if(parts == [], do: 0, else: 1)

          case decoded_bytes <= limit do
            true ->
              {:cont, {:ok, [content | parts], decoded_bytes}}

            false ->
              {:halt,
               error(
                 :limits,
                 :resource_limit_exceeded,
                 "decoded overlay content exceeds the limit"
               )}
          end

        {:error, _error} = stream_error ->
          {:halt, stream_error}
      end
    end)
    |> case do
      {:ok, parts, decoded_bytes} ->
        {:ok, parts |> Enum.reverse() |> Enum.intersperse("\n") |> IO.iodata_to_binary(),
         decoded_bytes}

      {:error, _error} = stream_error ->
        stream_error
    end
  end

  defp resolved_group(document, dictionary) do
    case Map.get(dictionary, "Group") do
      nil ->
        {:ok, nil}

      group ->
        case PdfValidator.dictionary(document, group) do
          {:ok, group} ->
            {:ok, group}

          {:error, _error} ->
            error(:overlay, :invalid_pdf_input, "overlay page Group is malformed")
        end
    end
  end

  defp copied_resource_objects(context, source_pages, layers) do
    PdfValidator.with_reader_budget(fn ->
      page_refs = Map.new(context.pages, &{&1.ref, true})

      result =
        Enum.reduce_while(source_pages, {:ok, %{}}, fn {_number, page}, {:ok, seen} ->
          case collect_references(
                 [page.resources, page.group],
                 context.document.objects,
                 page_refs,
                 seen
               ) do
            {:ok, seen} -> {:cont, {:ok, seen}}
            error -> {:halt, error}
          end
        end)

      with {:ok, seen} <- result,
           {:ok, references} <-
             if(layers,
               do: collect_references(layers, context.document.objects, page_refs, seen),
               else: {:ok, seen}
             ) do
        objects =
          references
          |> Map.keys()
          |> Enum.map(fn reference ->
            {reference, Map.fetch!(context.document.objects, reference)}
          end)
          |> Enum.sort_by(fn {{object, generation}, _value} -> {object, generation} end)

        {:ok, objects}
      end
    end)
  end

  defp collect_references(values, objects, page_refs, seen) do
    ObjectMapping.reduce_references_while(values, {:ok, seen}, fn reference, {:ok, seen} ->
      cond do
        Map.has_key?(seen, reference) ->
          {:cont, {:ok, seen}}

        Map.has_key?(page_refs, reference) ->
          {:halt,
           error(:overlay, :unsupported_pdf_feature, "overlay resources refer back to a PDF page")}

        true ->
          PdfValidator.charge_reader_budget(:max_work, 1)

          case Map.fetch(objects, reference) do
            {:ok, object} ->
              value =
                case object do
                  %{stream: stream, value: value} when is_binary(stream) and is_map(value) ->
                    Map.delete(value, "Length")

                  %{value: value} ->
                    value
                end

              case collect_references([value], objects, page_refs, Map.put(seen, reference, true)) do
                {:ok, seen} -> {:cont, {:ok, seen}}
                {:error, _error} = reference_error -> {:halt, reference_error}
              end

            :error ->
              {:halt,
               error(:overlay, :invalid_pdf_input, "overlay resource refers to a missing object")}
          end
      end
    end)
    |> elem(1)
  end

  defp validate_fit(target_pages, source_pages, source_numbers, fit) do
    case fit do
      :exact ->
        case Enum.zip(target_pages, source_numbers)
             |> Enum.all?(fn {target, source_number} ->
               source = Map.fetch!(source_pages, source_number)

               abs(target.width - source.width) < 0.01 and
                 abs(target.height - source.height) < 0.01
             end) do
          true ->
            :ok

          false ->
            error(
              :geometry,
              :invalid_stamp,
              "exact overlay pages must match target page dimensions"
            )
        end

      _ ->
        :ok
    end
  end

  defp prepare_placement_matrix(source, target, mode, transform) do
    transformed =
      case transform do
        %{rotation: rotation, pivot: pivot} ->
          PdfValidator.multiply_matrices(
            rotation_matrix(rotation, pivot),
            fit_matrix(source, target, mode)
          )

        nil ->
          fit_matrix(source, target, mode)

        {:background, matrix} ->
          matrix
      end

    matrix = PdfValidator.multiply_matrices(target.inverse_normalization, transformed)
    [a, b, c, d, _, _] = matrix

    if (a != 0 or b != 0) and (c != 0 or d != 0) do
      case PdfValidator.validate_geometry_numbers(matrix) do
        :ok -> {:ok, matrix}
        failure -> placement_geometry_error(source, target, mode, failure)
      end
    else
      placement_geometry_error(source, target, mode)
    end
  rescue
    ArithmeticError -> placement_geometry_error(source, target, mode)
  end

  defp placement_geometry_error(source, target, mode, failure \\ nil) do
    {reason, detail} =
      case failure do
        {:error, {reason, diagnostic}} ->
          {reason, diagnostic.message}

        nil ->
          {:invalid_pdf_input, "values must remain representable within max_numeric_magnitude"}
      end

    context = "source page #{source.page_number} to target page #{target.page_number}"

    Diagnostics.error(:geometry, reason, "#{mode} placement geometry for #{context}: #{detail}",
      source: context,
      operation: :stamp,
      module: __MODULE__
    )
  end

  defp fit_matrix(source, target, mode) do
    case mode do
      :exact ->
        [1.0, 0.0, 0.0, 1.0, 0.0, 0.0]

      :stretch ->
        [target.width / source.width, 0.0, 0.0, target.height / source.height, 0.0, 0.0]

      mode when mode in [:contain, :cover] ->
        scale =
          case mode do
            :contain -> min(target.width / source.width, target.height / source.height)
            :cover -> max(target.width / source.width, target.height / source.height)
          end

        width = source.width * scale
        height = source.height * scale
        [scale, 0.0, 0.0, scale, (target.width - width) / 2, (target.height - height) / 2]
    end
  end

  defp rotation_matrix(rotation, {pivot_x, pivot_y}) do
    radians = -rotation * :math.pi() / 180
    cosine = :math.cos(radians)
    sine = :math.sin(radians)

    [
      cosine,
      sine,
      -sine,
      cosine,
      pivot_x - cosine * pivot_x + sine * pivot_y,
      pivot_y - sine * pivot_x - cosine * pivot_y
    ]
  end

  defp validate_object_capacity(context, copied_objects, source_pages, target_pages, opacity) do
    unique_source_pages = Enum.uniq_by(source_pages, & &1.page_number)
    generated = length(copied_objects) + length(unique_source_pages) + length(target_pages) + 1
    generated = if opacity < 1.0, do: generated + 1, else: generated

    IncrementalValidator.validate_object_capacity(context, generated)
  end

  defp normalization_matrix([left, bottom, right, top], rotation, user_unit) do
    case rotation do
      0 -> [user_unit, 0.0, 0.0, user_unit, -left * user_unit, -bottom * user_unit]
      90 -> [0.0, -user_unit, user_unit, 0.0, -bottom * user_unit, right * user_unit]
      180 -> [-user_unit, 0.0, 0.0, -user_unit, right * user_unit, top * user_unit]
      270 -> [0.0, user_unit, -user_unit, 0.0, top * user_unit, -left * user_unit]
    end
  end

  # Invert this scaled right-angle transform directly. Squaring UserUnit in a
  # determinant can overflow or underflow while its reciprocal is representable.
  defp inverse_normalization_matrix([left, bottom, right, top], rotation, user_unit) do
    inverse = 1 / user_unit

    case rotation do
      0 -> [inverse, 0.0, 0.0, inverse, left, bottom]
      90 -> [0.0, inverse, -inverse, 0.0, right, bottom]
      180 -> [-inverse, 0.0, 0.0, -inverse, right, top]
      270 -> [0.0, -inverse, inverse, 0.0, left, top]
    end
  end

  defp page_numbers(count) do
    case count do
      0 -> []
      count -> Enum.to_list(1..count)
    end
  end

  defp page_error(page_number, message, reason \\ :invalid_pdf_input) do
    Diagnostics.error(:geometry, reason, "page #{page_number} #{message}",
      source: "page #{page_number}",
      operation: :stamp,
      module: __MODULE__
    )
  end

  defp error(stage, reason, message) do
    Diagnostics.error(stage, reason, message, operation: :stamp, module: __MODULE__)
  end
end
