defmodule ManualWeb.Router do
  @moduledoc """
  Local HTTP endpoints for manually exercising every public utility workflow.
  """

  use Plug.Router

  alias ManualWeb.OpenApi
  alias ManualWeb.Page
  alias ManualWeb.Validator
  alias NativeElixirPdfUtilities.Compare
  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.HtmlToPdf
  alias NativeElixirPdfUtilities.Info
  alias NativeElixirPdfUtilities.Limits
  alias NativeElixirPdfUtilities.Merge
  alias NativeElixirPdfUtilities.Operation
  alias NativeElixirPdfUtilities.Validators.{PdfValidator, ResourceBudgetValidator}
  alias NativeElixirPdfUtilities.Outlines
  alias NativeElixirPdfUtilities.Render
  alias NativeElixirPdfUtilities.Split
  alias NativeElixirPdfUtilities.Stamp
  alias NativeElixirPdfUtilities.Text
  alias NativeElixirPdfUtilities.Tokenizer
  alias NativeElixirPdfUtilities.Transform

  @brand_banner_path Path.expand("../../../../assets/readme-banner.svg", __DIR__)
  @external_resource @brand_banner_path
  @brand_banner File.read!(@brand_banner_path)
  @favicon_path Path.expand("../../priv/static/favicon.ico", __DIR__)
  @external_resource @favicon_path
  @favicon File.read!(@favicon_path)
  @request_length Limits.defaults().max_input_bytes

  plug(Plug.Logger)

  plug(Plug.Static,
    at: "/assets",
    from: :manual_web,
    only: ~w(app.css build),
    content_types: %{"pdf.worker.mjs" => "text/javascript"}
  )

  plug(:match)
  plug(:check_request_length)

  plug(Plug.Parsers,
    parsers: [:urlencoded, {:multipart, file_length: @request_length}],
    pass: ["*/*"],
    length: @request_length
  )

  plug(:dispatch)

  get "/" do
    send_html(conn, 200, Page.index())
  end

  get "/openapi.json" do
    body = OpenApi.document() |> Jason.encode_to_iodata!(pretty: true) |> IO.iodata_to_binary()

    conn
    |> security_headers()
    |> put_resp_content_type("application/json")
    |> send_resp(200, body)
  end

  get "/brand-banner.svg" do
    send_asset(conn, @brand_banner, "image/svg+xml")
  end

  get "/favicon.ico" do
    send_asset(conn, @favicon, "image/x-icon")
  end

  post "/forms" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :fields),
         {:ok, fields} <- NativeElixirPdfUtilities.Forms.fields(pdf) do
      send_html(conn, 200, Page.term_result("PDF form fields", fields))
    else
      {:error, _} = failure -> send_error(conn, failure)
    end
  end

  post "/forms/fill" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :fill),
         {:ok, values} <- Validator.form_json(conn.params["values"], :values),
         {:ok, flatten} <- Validator.form_flatten(conn.params["flatten"]),
         {:ok, disposition} <- Validator.disposition(conn.params["disposition"]),
         {:ok, updated} <- NativeElixirPdfUtilities.Forms.fill(pdf, values, flatten: flatten) do
      send_pdf(conn, updated, "filled.pdf", disposition)
    else
      {:error, _} = failure -> send_error(conn, failure)
    end
  end

  post "/forms/flatten" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :flatten),
         {:ok, fields} <- Validator.form_json(conn.params["fields"], :fields),
         {:ok, disposition} <- Validator.disposition(conn.params["disposition"]),
         {:ok, updated} <- NativeElixirPdfUtilities.Forms.flatten(pdf, fields: fields) do
      send_pdf(conn, updated, "flattened.pdf", disposition)
    else
      {:error, _} = failure -> send_error(conn, failure)
    end
  end

  post "/attachments" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :list_attachments),
         {:ok, files} <- NativeElixirPdfUtilities.Attachments.list(pdf) do
      send_html(conn, 200, Page.term_result("PDF attachments", files))
    else
      {:error, _} = failure -> send_error(conn, failure)
    end
  end

  post "/attachments/embed" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :embed),
         {:ok, attachment} <- Validator.attachment(conn.params),
         {:ok, disposition} <- Validator.disposition(conn.params["disposition"]),
         {:ok, updated} <- NativeElixirPdfUtilities.Attachments.embed(pdf, [attachment]) do
      send_pdf(conn, updated, "with-attachment.pdf", disposition)
    else
      {:error, _} = failure -> send_error(conn, failure)
    end
  end

  post "/merge" do
    with {:ok, pdfs} <- Validator.read_pdfs(conn.params["pdfs"], 2, :merge),
         {:ok, disposition} <- Validator.disposition(conn.params["disposition"]),
         {:ok, merged} <- Merge.merge(pdfs) do
      send_pdf(conn, merged, "merged.pdf", disposition)
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  post "/stamp/text" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :stamp_text),
         {:ok, text} <-
           Validator.required_text(conn.params["text"], "enter stamp text", :stamp_text),
         {:ok, options} <- Validator.stamp_text_options(conn.params, :stamp_text),
         {:ok, disposition} <- Validator.disposition(conn.params["disposition"]),
         {:ok, stamped} <- Stamp.text(pdf, text, options) do
      send_pdf(conn, stamped, "text-stamped.pdf", disposition)
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  post "/stamp/watermark" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :watermark),
         {:ok, text} <-
           Validator.required_text(conn.params["text"], "enter watermark text", :watermark),
         {:ok, options} <- Validator.stamp_text_options(conn.params, :watermark),
         {:ok, disposition} <- Validator.disposition(conn.params["disposition"]),
         {:ok, stamped} <- Stamp.watermark(pdf, text, options) do
      send_pdf(conn, stamped, "watermarked.pdf", disposition)
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  post "/stamp/page-numbers" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :page_numbers),
         {:ok, options} <- Validator.stamp_text_options(conn.params, :page_numbers),
         {:ok, disposition} <- Validator.disposition(conn.params["disposition"]),
         {:ok, stamped} <- Stamp.page_numbers(pdf, options) do
      send_pdf(conn, stamped, "page-numbered.pdf", disposition)
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  post "/stamp/overlay" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :overlay_pdf),
         {:ok, overlay} <- Validator.read_pdf(conn.params["overlay_pdf"], :overlay_pdf),
         {:ok, options} <- Validator.stamp_overlay_options(conn.params),
         {:ok, disposition} <- Validator.disposition(conn.params["disposition"]),
         {:ok, stamped} <- Stamp.overlay(pdf, overlay, options) do
      send_pdf(conn, stamped, "overlay-stamped.pdf", disposition)
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  post "/transform/pick" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :pick_pages),
         {:ok, pages} <- Validator.page_selection(conn.params["pages"], false, :pick_pages),
         {:ok, disposition} <- Validator.disposition(conn.params["disposition"]),
         {:ok, transformed} <- Transform.pick_pages(pdf, pages) do
      send_pdf(conn, transformed, "picked-pages.pdf", disposition)
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  post "/transform/delete" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :delete_pages),
         {:ok, pages} <- Validator.page_selection(conn.params["pages"], true, :delete_pages),
         {:ok, disposition} <- Validator.disposition(conn.params["disposition"]),
         {:ok, transformed} <- Transform.delete_pages(pdf, pages) do
      send_pdf(conn, transformed, "deleted-pages.pdf", disposition)
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  post "/transform/rotate" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :rotate_pages),
         {:ok, degrees} <-
           Validator.integer(conn.params["degrees"], :rotate_pages, "enter an integer rotation"),
         {:ok, pages} <- Validator.page_selection(conn.params["pages"], true, :rotate_pages),
         {:ok, disposition} <- Validator.disposition(conn.params["disposition"]),
         options = if(pages == [], do: [], else: [pages: pages]),
         {:ok, transformed} <- Transform.rotate_pages(pdf, degrees, options) do
      send_pdf(conn, transformed, "rotated-pages.pdf", disposition)
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  post "/split/by-page" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :split_by_page),
         {:ok, outputs} <- Split.by_page(pdf),
         {:ok, archive} <- zip_outputs(outputs, "page") do
      send_archive(conn, archive, "split-by-page.zip")
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  post "/split/by-ranges" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :split_by_ranges),
         {:ok, ranges} <- Validator.page_ranges(conn.params["ranges"], :split_by_ranges),
         {:ok, outputs} <- Split.by_ranges(pdf, ranges),
         {:ok, archive} <- zip_outputs(outputs, "range") do
      send_archive(conn, archive, "split-by-ranges.zip")
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  post "/split/after-page" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :split_after_page),
         {:ok, page} <-
           Validator.integer(conn.params["page"], :split_after_page, "enter a split page"),
         {:ok, {before_pdf, after_pdf}} <- Split.after_page(pdf, page),
         {:ok, archive} <- zip_outputs([before_pdf, after_pdf], "part") do
      send_archive(conn, archive, "split-after-page.zip")
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  post "/html-to-pdf" do
    with {:ok, html} <- Validator.read_html(conn.params["html_file"], conn.params["html"]),
         {:ok, options} <- Validator.html_options(conn.params),
         {:ok, disposition} <- Validator.disposition(conn.params["disposition"]),
         {:ok, pdf} <- HtmlToPdf.render(html, options) do
      send_pdf(conn, pdf, "rendered.pdf", disposition)
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  post "/pdf-to-png" do
    with {:ok, output, page, options} <- Validator.render_options(conn.params),
         {:ok, disposition} <- Validator.disposition(conn.params["disposition"]),
         {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :pdf_to_png),
         {:ok, result} <- render_png(pdf, output, page, options) do
      case output do
        :pages -> send_archive(conn, result, "pages.zip")
        _ -> send_png(conn, result, "#{output}.png", disposition)
      end
    else
      {:error, _} = failure -> send_error(conn, failure)
    end
  end

  post "/svg-to-png" do
    with {:ok, png, disposition} <-
           Operation.run(__MODULE__, :svg_to_png, fn -> convert_svg(conn.params) end) do
      send_png(conn, png, "converted.png", disposition)
    else
      {:error, {reason, diagnostic}} ->
        diagnostic =
          diagnostic
          |> Map.put(:operation, :svg_to_png)
          |> Diagnostics.with_context(module: __MODULE__)

        send_error(conn, {:error, {reason, diagnostic}})
    end
  end

  post "/outlines" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :get_outlines),
         {:ok, outlines} <- Outlines.get(pdf) do
      send_html(conn, 200, Page.outline_result("PDF outlines", outlines))
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  post "/outlines/detect" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :detect_outlines),
         {:ok, outlines} <- Outlines.detect(pdf) do
      send_html(conn, 200, Page.outline_result("Detected PDF outlines", outlines))
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  post "/outlines/automatic" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :automatic_outlines),
         {:ok, disposition} <- Validator.disposition(conn.params["disposition"]),
         {:ok, updated} <- Outlines.automatic(pdf) do
      send_pdf(conn, updated, "automatic-outlines.pdf", disposition)
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  post "/outlines/update" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :put_outlines),
         {:ok, outlines} <- Validator.outline_items(conn.params["outlines"], :put_outlines),
         {:ok, disposition} <- Validator.disposition(conn.params["disposition"]),
         {:ok, updated} <- Outlines.put(pdf, outlines) do
      send_pdf(conn, updated, "updated-outlines.pdf", disposition)
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  post "/compare" do
    with {:ok, output, options} <- Validator.comparison_options(conn.params),
         {:ok, disposition} <- Validator.disposition(conn.params["disposition"]),
         {:ok, original} <- Validator.read_pdf(conn.params["original"], :compare),
         {:ok, revised} <- Validator.read_pdf(conn.params["revised"], :compare),
         compare = if(output == :report, do: &Compare.compare/3, else: &Compare.visual/3),
         {:ok, result} <- compare.(original, revised, options) do
      case output do
        :report -> send_html(conn, 200, Page.comparison_result(result))
        :pdf -> send_pdf(conn, result, "comparison.pdf", disposition)
      end
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  post "/text" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :extract_text),
         {:ok, mode} <- Validator.text_mode(conn.params["mode"]) do
      extract_text_response(conn, pdf, mode)
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  post "/info" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :get_info),
         json? = get_req_header(conn, "accept") == ["application/json"],
         {:ok, result} <- if(json?, do: Info.get(pdf), else: inspect_pdf(pdf)) do
      if json? do
        conn
        |> security_headers()
        |> put_resp_content_type("application/json")
        |> send_resp(200, Jason.encode_to_iodata!(result))
      else
        send_html(conn, 200, Page.term_result("PDF information", result))
      end
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  post "/info/update" do
    with {:ok, pdf} <- Validator.read_pdf(conn.params["pdf"], :put_info),
         {:ok, patch} <- Validator.info_patch(conn.params),
         {:ok, disposition} <- Validator.disposition(conn.params["disposition"]),
         {:ok, updated} <- Info.put(pdf, patch) do
      send_pdf(conn, updated, "updated-info.pdf", disposition)
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  post "/tokenize" do
    with {:ok, html} <-
           Operation.run(__MODULE__, :tokenize, fn ->
             PdfValidator.with_reader_budget(fn ->
               with {:ok, source} <-
                      Validator.read_token_source(conn.params["pdf"], conn.params["source"]),
                    :ok <-
                      ResourceBudgetValidator.reserve(
                        :max_input_bytes,
                        byte_size(source),
                        :limits,
                        operation: :tokenize
                      ),
                    tokens when is_list(tokens) <-
                      source |> Tokenizer.new() |> Tokenizer.tokenize_all_with_spans() do
                 {:ok, Page.term_result("Tokenizer output", tokens)}
               end
             end)
           end) do
      send_html(conn, 200, html)
    else
      {:error, _} = operation_error -> send_error(conn, operation_error)
    end
  end

  match _ do
    send_html(conn, 404, Page.text_result("Not found", "No manual check exists at this path."))
  end

  # Plug counts files and form fields separately. Check the whole browser upload first.
  defp check_request_length(conn, _opts) do
    with [length] <- get_req_header(conn, "content-length"),
         {bytes, ""} when bytes > @request_length <- Integer.parse(length) do
      raise Plug.Parsers.RequestTooLargeError
    else
      _ -> conn
    end
  end

  defp render_png(pdf, :pages, nil, options) do
    with {:ok, images} <- Render.pages(pdf, options) do
      zip_outputs(images, "page", "png")
    end
  end

  defp render_png(pdf, output, page, options) do
    case output do
      :contact_sheet -> Render.contact_sheet(pdf, options)
      :thumbnail -> Render.thumbnail(pdf, page, options)
      _ -> Render.page(pdf, page, options)
    end
  end

  defp convert_svg(params) do
    budget = NativeElixirPdfUtilities.Validators.HtmlValidator.new_image_budget()

    with {:ok, svg} <- Validator.read_svg(params["svg_file"], params["svg"]),
         {:ok, options} <- Validator.svg_options(params),
         {:ok, disposition} <- Validator.disposition(params["disposition"]),
         :ok <-
           NativeElixirPdfUtilities.Validators.HtmlValidator.reserve_image_source(
             budget,
             byte_size(svg)
           ),
         {:ok, png} <-
           NativeElixirPdfUtilities.HtmlToPdf.SvgRasterizer.rasterize(svg, options, budget),
         {:ok, _image} <-
           NativeElixirPdfUtilities.HtmlToPdf.PngDecoder.decode(png, budget, false) do
      {:ok, png, disposition}
    end
  end

  defp extract_text_response(conn, pdf, mode) do
    result =
      case mode do
        {:text, options} -> Text.extract(pdf, options)
        {:spans, options} -> Text.extract_spans(pdf, options)
      end

    case {mode, result} do
      {{:text, _options}, {:ok, text}} ->
        send_html(conn, 200, Page.text_result("Extracted text", text))

      {{:spans, _options}, {:ok, spans}} ->
        send_html(conn, 200, Page.json_result("Positioned text spans", spans))

      {_mode, {:error, _} = operation_error} ->
        send_error(conn, operation_error)
    end
  end

  defp inspect_pdf(pdf) do
    case Info.encrypted?(pdf) do
      {:ok, true} ->
        {:ok,
         %{
           encrypted?: true,
           metadata: :unavailable_without_decryption,
           page_count: :unavailable_without_decryption,
           page_sizes: :unavailable_without_decryption
         }}

      {:ok, false} ->
        with {:ok, metadata} <- Info.get(pdf),
             {:ok, page_count} <- Info.page_count(pdf),
             {:ok, page_sizes} <- Info.page_sizes(pdf) do
          {:ok,
           %{
             encrypted?: false,
             metadata: metadata,
             page_count: page_count,
             page_sizes: page_sizes
           }}
        end

      {:error, _} = operation_error ->
        operation_error
    end
  end

  defp send_png(conn, png, filename, disposition) do
    conn
    |> security_headers()
    |> put_resp_header("content-type", "image/png")
    |> put_resp_header("content-disposition", "#{disposition}; filename=\"#{filename}\"")
    |> send_resp(200, png)
  end

  defp send_pdf(conn, pdf, filename, disposition) do
    conn
    |> security_headers()
    |> put_resp_header("content-type", "application/pdf")
    |> put_resp_header("content-disposition", "#{disposition}; filename=\"#{filename}\"")
    |> send_resp(200, pdf)
  end

  defp zip_outputs(outputs, prefix, extension \\ "pdf") do
    files =
      outputs
      |> Enum.with_index(1)
      |> Enum.map(fn {data, index} ->
        {String.to_charlist("#{prefix}-#{index}.#{extension}"), data}
      end)

    # Store PNGs as-is so the playground can preview them directly from the ZIP.
    options = if extension == "png", do: [:memory, {:compress, []}], else: [:memory]

    case :zip.create(~c"outputs.zip", files, options) do
      {:ok, {_filename, archive}} ->
        {:ok, archive}

      {:error, reason} ->
        Diagnostics.error(
          :manual_web,
          :archive_error,
          "could not create archive: #{inspect(reason)}",
          operation: if(extension == "png", do: :pdf_to_png, else: :split)
        )
    end
  end

  defp send_archive(conn, archive, filename) do
    conn
    |> security_headers()
    |> put_resp_header("content-type", "application/zip")
    |> put_resp_header("content-disposition", "attachment; filename=\"#{filename}\"")
    |> send_resp(200, archive)
  end

  defp send_error(conn, operation_error) do
    send_html(conn, 422, Page.error_result(operation_error))
  end

  defp send_html(conn, status, body) do
    conn
    |> security_headers()
    |> put_resp_content_type("text/html")
    |> send_resp(status, body)
  end

  defp send_asset(conn, asset, content_type) do
    conn
    |> security_headers()
    |> put_resp_header("cache-control", "public, max-age=3600")
    |> put_resp_header("content-type", content_type)
    |> send_resp(200, asset)
  end

  defp security_headers(conn) do
    conn
    |> put_resp_header(
      "content-security-policy",
      "default-src 'none'; img-src 'self' blob: data:; style-src 'self' 'unsafe-inline'; font-src 'self' blob: data:; script-src 'self' 'wasm-unsafe-eval'; connect-src 'self'; worker-src 'self'; form-action 'self'; base-uri 'none'; frame-ancestors 'none'"
    )
    |> put_resp_header("referrer-policy", "no-referrer")
    |> put_resp_header("x-content-type-options", "nosniff")
  end
end
