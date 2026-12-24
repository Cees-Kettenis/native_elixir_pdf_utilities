defmodule ManualWeb.Validator do
  @moduledoc """
  Validates browser form input before the manual application calls the library.
  """

  alias NativeElixirPdfUtilities.Diagnostics

  @page_sizes %{
    "a5" => :a5,
    "a4" => :a4,
    "a3" => :a3,
    "b5" => :b5,
    "b4" => :b4,
    "jis_b5" => :jis_b5,
    "jis_b4" => :jis_b4,
    "letter" => :letter,
    "legal" => :legal,
    "ledger" => :ledger
  }
  @info_fields %{
    "title" => :title,
    "author" => :author,
    "subject" => :subject,
    "keywords" => :keywords,
    "producer" => :producer,
    "creation_date" => :creation_date,
    "modification_date" => :modification_date
  }
  @stamp_positions %{
    "top_left" => :top_left,
    "top_center" => :top_center,
    "top_right" => :top_right,
    "center_left" => :center_left,
    "center" => :center,
    "center_right" => :center_right,
    "bottom_left" => :bottom_left,
    "bottom_center" => :bottom_center,
    "bottom_right" => :bottom_right
  }

  @type detailed_error :: {atom(), Diagnostics.diagnostic()}

  @doc "Parses form values or a field selection from JSON. Empty selection means all fields."
  @spec form_json(term(), :values | :fields) :: {:ok, term()} | {:error, detailed_error()}
  def form_json(value, kind) do
    case {kind, value} do
      {:fields, value} when value in [nil, ""] ->
        {:ok, :all}

      {_, value} when is_binary(value) ->
        case Jason.decode(value) do
          {:ok, decoded} -> {:ok, decoded}
          _ -> error(:forms, "enter valid JSON for #{kind}")
        end

      _ ->
        error(:forms, "enter JSON for #{kind}")
    end
  end

  @doc "Validates the form flatten checkbox."
  @spec form_flatten(term()) :: {:ok, boolean()} | {:error, detailed_error()}
  def form_flatten(value) do
    case value do
      value when value in [nil, "false"] -> {:ok, false}
      "true" -> {:ok, true}
      _ -> error(:forms, "flatten must be true or false")
    end
  end

  @doc "Reads an explicitly uploaded attachment; MIME detection belongs to the library validator."
  @spec attachment(map()) :: {:ok, map()} | {:error, detailed_error()}
  def attachment(params) do
    case params["attachment"] do
      %Plug.Upload{filename: filename} = upload ->
        with {:ok, bytes} <- read_upload(upload, "attachment", :embed) do
          {:ok,
           %{filename: filename, bytes: bytes, description: Map.get(params, "description", "")}}
        end

      _ ->
        error(:embed, "select a file to attach")
    end
  end

  @doc "Reads one uploaded PDF into memory."
  @spec read_pdf(term(), atom()) :: {:ok, binary()} | {:error, detailed_error()}
  def read_pdf(upload, operation) do
    read_upload(upload, "PDF", operation)
  end

  @doc "Reads at least `minimum` uploaded PDFs into memory in browser order."
  @spec read_pdfs(term(), pos_integer(), atom()) ::
          {:ok, [binary()]} | {:error, detailed_error()}
  def read_pdfs(value, minimum, operation) do
    uploads =
      case value do
        uploads when is_list(uploads) -> uploads
        nil -> []
        upload -> [upload]
      end

    case is_integer(minimum) and minimum > 0 and length(uploads) >= minimum do
      true ->
        uploads
        |> Enum.reduce_while({:ok, []}, fn upload, {:ok, pdfs} ->
          case read_pdf(upload, operation) do
            {:ok, pdf} -> {:cont, {:ok, [pdf | pdfs]}}
            {:error, _} = upload_error -> {:halt, upload_error}
          end
        end)
        |> case do
          {:ok, pdfs} -> {:ok, Enum.reverse(pdfs)}
          {:error, _} = upload_error -> upload_error
        end

      false ->
        error(operation, "select at least #{minimum} PDF files")
    end
  end

  @doc "Selects uploaded HTML when present, otherwise validates pasted HTML."
  @spec read_html(term(), term()) :: {:ok, binary()} | {:error, detailed_error()}
  def read_html(upload, pasted_html) do
    case upload do
      %Plug.Upload{} -> read_upload(upload, "HTML", :html_to_pdf)
      _ -> required_text(pasted_html, "upload an HTML file or paste HTML", :html_to_pdf)
    end
  end

  @doc "Reads an SVG upload within the library source limit, or selects pasted SVG."
  @spec read_svg(term(), term()) :: {:ok, binary()} | {:error, detailed_error()}
  def read_svg(upload, pasted_svg) do
    case upload do
      %Plug.Upload{} ->
        read_upload(
          upload,
          "SVG",
          :svg_to_png,
          NativeElixirPdfUtilities.Limits.get(:max_input_bytes)
        )

      _ ->
        required_text(pasted_svg, "upload an SVG file or paste SVG", :svg_to_png)
    end
  end

  @doc "Parses the settings for the selected PDF preview."
  @spec render_options(map()) ::
          {:ok, :page | :pages | :region | :thumbnail | :contact_sheet, integer() | nil,
           keyword()}
          | {:error, detailed_error()}
  def render_options(params) do
    annotations = Map.get(params, "annotations", "true")
    password = Map.get(params, "password", "")
    options = [annotations: annotations == "true"]
    options = if password == "", do: options, else: [password: password] ++ options

    cond do
      annotations not in ["true", "false"] or not is_binary(password) ->
        error(:pdf_to_png, "check the annotations setting and password")

      params["output"] == "pages" ->
        with {:ok, dpi} <- render_integer(params, "dpi", "144") do
          {:ok, :pages, nil, [dpi: dpi] ++ options}
        end

      params["output"] == "contact_sheet" ->
        with {:ok, pages} <- optional_page_selection(params["pages"], :pdf_to_png),
             {:ok, columns} <- render_integer(params, "columns", "4"),
             {:ok, width} <- render_integer(params, "width", "1200") do
          {:ok, :contact_sheet, nil, [pages: pages, columns: columns, width: width] ++ options}
        end

      params["output"] == "thumbnail" ->
        with {:ok, page} <- render_integer(params, "page", "1"),
             {:ok, width} <- render_integer(params, "width", "200") do
          {:ok, :thumbnail, page, [width: width] ++ options}
        end

      params["output"] in [nil, "page", "region"] ->
        with {:ok, page} <- render_integer(params, "page", "1"),
             {:ok, dpi} <- render_integer(params, "dpi", "144") do
          if params["output"] == "region" do
            with {:ok, left} <- float(params["left"], :pdf_to_png, "left edge"),
                 {:ok, top} <- float(params["top"], :pdf_to_png, "top edge"),
                 {:ok, right} <- float(params["right"], :pdf_to_png, "right edge"),
                 {:ok, bottom} <- float(params["bottom"], :pdf_to_png, "bottom edge") do
              {:ok, :region, page, [dpi: dpi, region: [left, top, right, bottom]] ++ options}
            end
          else
            {:ok, :page, page, [dpi: dpi] ++ options}
          end
        end

      true ->
        error(:pdf_to_png, "select a PDF preview type")
    end
  end

  defp render_integer(params, key, default) do
    value = if params[key] in [nil, ""], do: default, else: params[key]
    integer(value, :pdf_to_png, "enter an integer for #{key}")
  end

  @doc "Parses optional raster dimensions; SVG dimension rules belong to the library validator."
  @spec svg_options(map()) :: {:ok, keyword()} | {:error, detailed_error()}
  def svg_options(params) do
    Enum.reduce_while([:width, :height], {:ok, []}, fn key, {:ok, options} ->
      case params[Atom.to_string(key)] do
        value when value in [nil, ""] ->
          {:cont, {:ok, options}}

        value ->
          case integer(value, :svg_to_png, "enter an integer pixel #{key} or leave it blank") do
            {:ok, dimension} -> {:cont, {:ok, Keyword.put(options, key, dimension)}}
            {:error, _} = failure -> {:halt, failure}
          end
      end
    end)
  end

  @doc "Selects an uploaded tokenizer source when present, otherwise validates pasted bytes."
  @spec read_token_source(term(), term()) :: {:ok, binary()} | {:error, detailed_error()}
  def read_token_source(upload, pasted_source) do
    case upload do
      %Plug.Upload{} -> read_upload(upload, "tokenizer source", :tokenize, :remaining_input)
      _ -> required_text(pasted_source, "upload a PDF or paste PDF syntax", :tokenize)
    end
  end

  @doc "Validates page geometry and glyph options from the HTML form."
  @spec html_options(map()) :: {:ok, keyword()} | {:error, detailed_error()}
  def html_options(params) do
    page_size = Map.get(@page_sizes, Map.get(params, "page_size"))

    orientation =
      case Map.get(params, "orientation") do
        "portrait" -> :portrait
        "landscape" -> :landscape
        _ -> nil
      end

    unsupported_glyphs =
      case Map.get(params, "unsupported_glyphs", "replace") do
        "replace" -> :replace
        "error" -> :error
        _ -> nil
      end

    with {:ok, outlines} <- html_outlines(params) do
      cond do
        Map.get(params, "forms", "interactive") not in ["interactive", "static"] ->
          error(:html_to_pdf, "select interactive or static forms")

        Map.get(params, "pdf_version", "1") not in ["1", "2"] ->
          error(:html_to_pdf, "select PDF 1.7 or PDF 2.0")

        is_nil(page_size) ->
          error(:html_to_pdf, "select a supported page size")

        is_nil(orientation) ->
          error(:html_to_pdf, "select portrait or landscape orientation")

        is_nil(unsupported_glyphs) ->
          error(:html_to_pdf, "select a supported missing-glyph policy")

        true ->
          options = [
            page_size: {page_size, orientation},
            unsupported_glyphs: unsupported_glyphs,
            outlines: outlines
          ]

          options =
            if Map.get(params, "forms") == "static",
              do: Keyword.put(options, :forms, :static),
              else: options

          options =
            if params["pdf_version"] == "2",
              do: Keyword.put(options, :pdf_version, 2),
              else: options

          case optional_text(Map.get(params, "margin")) do
            nil -> {:ok, options}
            margin -> {:ok, Keyword.put(options, :margin, margin)}
          end
      end
    end
  end

  @doc "Parses comma-separated page numbers and inclusive ranges such as 1,3-5."
  @spec page_selection(term(), boolean(), atom()) ::
          {:ok, [integer() | Range.t()]} | {:error, detailed_error()}
  def page_selection(value, allow_empty, operation) do
    case {optional_text(value), allow_empty} do
      {nil, true} ->
        {:ok, []}

      {nil, false} ->
        error(operation, "enter at least one page number or range")

      {selection, _allow_empty} ->
        selection
        |> String.split(",", trim: true)
        |> Enum.map(&String.trim/1)
        |> parse_page_selectors(operation)
    end
  end

  @doc "Parses comma-separated inclusive page ranges such as 1-3,8-10."
  @spec page_ranges(term(), atom()) :: {:ok, [Range.t()]} | {:error, detailed_error()}
  def page_ranges(value, operation) do
    with {:ok, selectors} <- page_selection(value, false, operation),
         true <- Enum.all?(selectors, &match?(%Range{}, &1)) do
      {:ok, selectors}
    else
      false -> error(operation, "enter ranges in start-end form")
      {:error, _error} = selection_error -> selection_error
    end
  end

  @doc "Builds text, watermark, or page-number options from a manual form."
  @spec stamp_text_options(map(), atom()) :: {:ok, keyword()} | {:error, detailed_error()}
  def stamp_text_options(params, operation) do
    position =
      case params do
        params when is_map(params) ->
          Map.get(@stamp_positions, Map.get(params, "position", "center"))

        _ ->
          nil
      end

    with true <- is_map(params),
         true <- not is_nil(position),
         {:ok, pages} <- optional_page_selection(Map.get(params, "pages"), operation),
         {:ok, size} <- positive_float(Map.get(params, "size", "12"), operation, "font size"),
         {:ok, margin} <- nonnegative_float(Map.get(params, "margin", "24"), operation, "margin"),
         {:ok, opacity} <- unit_float(Map.get(params, "opacity", "1"), operation, "opacity"),
         {:ok, rotation} <- float(Map.get(params, "rotation", "0"), operation, "rotation"),
         {:ok, color} <- rgb_color(Map.get(params, "color", "#404040"), operation) do
      options = [
        pages: pages,
        position: position,
        size: size,
        margin: margin,
        opacity: opacity,
        rotation: rotation,
        color: color
      ]

      options =
        case optional_text(Map.get(params, "format")) do
          nil -> options
          format -> Keyword.put(options, :format, format)
        end

      options =
        case Map.get(params, "numbering") do
          "document" -> Keyword.put(options, :numbering, :document)
          "selection" -> Keyword.put(options, :numbering, :selection)
          nil -> options
          _ -> :invalid
        end

      case options do
        :invalid -> error(operation, "select a supported numbering mode")
        options -> {:ok, options}
      end
    else
      false -> error(operation, "stamp form input is malformed")
      {:error, _error} = stamp_error -> stamp_error
    end
  end

  @doc "Builds PDF-overlay options from a manual form."
  @spec stamp_overlay_options(map()) :: {:ok, keyword()} | {:error, detailed_error()}
  def stamp_overlay_options(params) do
    operation = :overlay_pdf

    with true <- is_map(params),
         {:ok, pages} <- optional_page_selection(Map.get(params, "pages"), operation),
         {:ok, opacity} <- unit_float(Map.get(params, "opacity", "1"), operation, "opacity"),
         {:ok, fit} <- overlay_fit(Map.get(params, "fit", "exact")),
         {:ok, overlay_pages} <- overlay_pages(params) do
      {:ok, [pages: pages, opacity: opacity, fit: fit, overlay_pages: overlay_pages]}
    else
      false -> error(operation, "overlay form input is malformed")
      {:error, _error} = overlay_error -> overlay_error
    end
  end

  @doc "Parses a required integer used by page and rotation operations."
  @spec integer(term(), atom(), String.t()) :: {:ok, integer()} | {:error, detailed_error()}
  def integer(value, operation, message) do
    case optional_text(value) do
      nil ->
        error(operation, message)

      value ->
        case Integer.parse(value) do
          {integer, ""} -> {:ok, integer}
          _ -> error(operation, message)
        end
    end
  end

  @doc "Parses exact outline items from the manual form's JSON representation."
  @spec outline_items(term(), atom()) :: {:ok, list()} | {:error, detailed_error()}
  def outline_items(value, operation) do
    case optional_text(value) do
      nil ->
        error(operation, "enter an outline JSON array")

      value ->
        case Jason.decode(value) do
          {:ok, items} when is_list(items) -> {:ok, normalize_outline_json(items)}
          _ -> error(operation, "outline data must be a valid JSON array")
        end
    end
  end

  @doc "Converts comparison form fields to report or review PDF options."
  @spec comparison_options(map()) :: {:ok, :report | :pdf, keyword()} | {:error, detailed_error()}
  def comparison_options(params) do
    modes = %{"strict" => :strict, "content" => :content, "visual" => :visual}

    outputs = %{
      "report" => :report,
      "side_by_side" => :side_by_side,
      "tracked_changes" => :tracked_changes,
      "overlay" => :overlay
    }

    mode = modes[Map.get(params, "mode", "strict")]
    output = outputs[Map.get(params, "output", "report")]
    pages = Map.get(params, "pages", "all")
    summary = Map.get(params, "summary", "true")

    options = [
      mode: mode,
      original_password: params["original_password"],
      revised_password: params["revised_password"]
    ]

    cond do
      is_nil(mode) ->
        error(:compare, "select a comparison mode")

      is_nil(output) ->
        error(:compare, "select a comparison output")

      pages not in ["all", "changed"] ->
        error(:compare, "select all pages or changed pages")

      summary not in ["true", "false"] ->
        error(:compare, "summary must be true or false")

      output == :report ->
        {:ok, :report, options}

      true ->
        selection = if pages == "changed", do: :changed, else: :all

        {:ok, :pdf,
         options ++ [presentation: output, pages: selection, summary: summary == "true"]}
    end
  end

  @doc "Validates the requested text extraction mode."
  @spec text_mode(term()) ::
          {:ok, {:text, keyword()} | {:spans, keyword()}} | {:error, detailed_error()}
  def text_mode(mode) do
    case mode do
      "text_layout" -> {:ok, {:text, [layout: true]}}
      "text_source" -> {:ok, {:text, [layout: false]}}
      "spans_source" -> {:ok, {:spans, [order: :source]}}
      "spans_visual" -> {:ok, {:spans, [order: :visual]}}
      _ -> error(:extract_text, "select a supported extraction mode")
    end
  end

  @doc "Builds an Info.put/2 patch from field values and removal checkboxes."
  @spec info_patch(map()) :: {:ok, map()} | {:error, detailed_error()}
  def info_patch(params) do
    case is_map(params) do
      true ->
        patch =
          Enum.reduce(@info_fields, %{}, fn {form_field, info_field}, patch ->
            case Map.get(params, "remove_#{form_field}") do
              "on" -> Map.put(patch, info_field, nil)
              _ -> maybe_put_text(patch, info_field, Map.get(params, form_field))
            end
          end)

        {:ok, patch}

      false ->
        error(:put_info, "metadata form input is malformed")
    end
  end

  @doc "Validates whether a generated PDF should open inline or download."
  @spec disposition(term()) :: {:ok, :inline | :attachment} | {:error, detailed_error()}
  def disposition(value) do
    case value do
      "attachment" -> {:ok, :attachment}
      "inline" -> {:ok, :inline}
      nil -> {:ok, :inline}
      _ -> error(:response, "output disposition must be inline or attachment")
    end
  end

  defp read_upload(upload, label, operation, maximum_bytes \\ nil) do
    case upload do
      %Plug.Upload{path: path} when is_binary(path) ->
        result =
          if maximum_bytes,
            do: NativeElixirPdfUtilities.FileReader.read(path, maximum_bytes),
            else: File.read(path)

        case result do
          {:ok, bytes} -> {:ok, bytes}
          {:error, {_reason, _diagnostic}} = failure -> failure
          {:error, reason} -> error(operation, "could not read #{label} upload: #{reason}")
        end

      _ ->
        error(operation, "select a #{label} file")
    end
  end

  @doc "Validates a required manual-form text value."
  @spec required_text(term(), String.t(), atom()) ::
          {:ok, String.t()} | {:error, detailed_error()}
  def required_text(value, message, operation) do
    case optional_text(value) do
      nil -> error(operation, message)
      text -> {:ok, text}
    end
  end

  defp html_outlines(params) do
    case Map.get(params, "outlines_mode", "none") do
      "none" -> {:ok, false}
      "headings" -> {:ok, :headings}
      "exact" -> outline_items(Map.get(params, "outlines"), :html_to_pdf)
      _ -> error(:html_to_pdf, "select a supported outline mode")
    end
  end

  defp parse_page_selectors(parts, operation) do
    case parts do
      [] ->
        error(operation, "enter at least one page number or range")

      parts ->
        parts
        |> Enum.reduce_while({:ok, []}, fn part, {:ok, selectors} ->
          selector =
            case Regex.run(~r/\A([0-9]+)\s*-\s*([0-9]+)\z/, part) do
              [_, first, last] ->
                with {first, ""} <- Integer.parse(first),
                     {last, ""} <- Integer.parse(last) do
                  {:ok, first..last//1}
                else
                  _ -> :error
                end

              nil ->
                case Integer.parse(part) do
                  {page, ""} -> {:ok, page}
                  _ -> :error
                end
            end

          case selector do
            {:ok, selector} -> {:cont, {:ok, [selector | selectors]}}
            :error -> {:halt, error(operation, "page selections must use 1,3-5 syntax")}
          end
        end)
        |> case do
          {:ok, selectors} -> {:ok, Enum.reverse(selectors)}
          {:error, _error} = selection_error -> selection_error
        end
    end
  end

  defp optional_page_selection(value, operation) do
    case page_selection(value, true, operation) do
      {:ok, []} -> {:ok, :all}
      {:ok, pages} -> {:ok, pages}
      {:error, _error} = selection_error -> selection_error
    end
  end

  defp positive_float(value, operation, label) do
    with {:ok, number} <- float(value, operation, label),
         true <- number > 0 do
      {:ok, number}
    else
      false -> error(operation, "#{label} must be positive")
      {:error, _error} = number_error -> number_error
    end
  end

  defp nonnegative_float(value, operation, label) do
    with {:ok, number} <- float(value, operation, label),
         true <- number >= 0 do
      {:ok, number}
    else
      false -> error(operation, "#{label} must not be negative")
      {:error, _error} = number_error -> number_error
    end
  end

  defp unit_float(value, operation, label) do
    with {:ok, number} <- float(value, operation, label),
         true <- number >= 0 and number <= 1 do
      {:ok, number}
    else
      false -> error(operation, "#{label} must be between 0 and 1")
      {:error, _error} = number_error -> number_error
    end
  end

  defp float(value, operation, label) do
    case optional_text(value) do
      nil ->
        error(operation, "enter a #{label}")

      value ->
        case Float.parse(value) do
          {number, ""} -> {:ok, number}
          _ -> error(operation, "#{label} must be a number")
        end
    end
  end

  defp rgb_color(value, operation) do
    case optional_text(value) do
      "#" <> hex when byte_size(hex) == 6 ->
        case Base.decode16(hex, case: :mixed) do
          {:ok, <<red, green, blue>>} -> {:ok, {red / 255, green / 255, blue / 255}}
          :error -> error(operation, "color must use #RRGGBB syntax")
        end

      _ ->
        error(operation, "color must use #RRGGBB syntax")
    end
  end

  defp overlay_fit(value) do
    case value do
      "exact" -> {:ok, :exact}
      "contain" -> {:ok, :contain}
      "cover" -> {:ok, :cover}
      "stretch" -> {:ok, :stretch}
      _ -> error(:overlay_pdf, "select a supported overlay fit")
    end
  end

  defp overlay_pages(params) do
    case Map.get(params, "overlay_mode", "repeat") do
      "match" ->
        {:ok, :match}

      "repeat" ->
        case integer(Map.get(params, "overlay_page", "1"), :overlay_pdf, "enter an overlay page") do
          {:ok, page} when page > 0 -> {:ok, {:repeat, page}}
          {:ok, _page} -> error(:overlay_pdf, "overlay page must be positive")
          {:error, _error} = page_error -> page_error
        end

      _ ->
        error(:overlay_pdf, "select repeat or matched overlay pages")
    end
  end

  defp normalize_outline_json(value) do
    case value do
      items when is_list(items) ->
        Enum.map(items, &normalize_outline_json/1)

      item when is_map(item) ->
        Map.new(item, fn {key, value} ->
          case key do
            "title" -> {:title, value}
            "page" -> {:page, value}
            "open" -> {:open, value}
            "children" -> {:children, normalize_outline_json(value)}
            "view" -> {:view, normalize_outline_view(value)}
            key -> {key, value}
          end
        end)

      value ->
        value
    end
  end

  defp normalize_outline_view(value) do
    case value do
      "fit" -> :fit
      "fit_b" -> :fit_b
      ["fit_h", top] -> {:fit_h, top}
      ["fit_v", left] -> {:fit_v, left}
      ["fit_bh", top] -> {:fit_bh, top}
      ["fit_bv", left] -> {:fit_bv, left}
      ["fit_r", left, bottom, right, top] -> {:fit_r, left, bottom, right, top}
      ["xyz", left, top, zoom] -> {:xyz, left, top, zoom}
      value -> value
    end
  end

  defp optional_text(value) do
    case value do
      value when is_binary(value) ->
        case String.trim(value) do
          "" -> nil
          _ -> value
        end

      _ ->
        nil
    end
  end

  defp maybe_put_text(map, key, value) do
    case optional_text(value) do
      nil -> map
      text -> Map.put(map, key, text)
    end
  end

  defp error(operation, message) do
    Diagnostics.error(:manual_web, :invalid_input, message,
      operation: operation,
      module: __MODULE__
    )
  end
end
