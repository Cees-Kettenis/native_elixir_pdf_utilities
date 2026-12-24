defmodule ManualWeb.RouterTest do
  use ExUnit.Case, async: true

  import Plug.Conn
  import Plug.Test

  alias ManualWeb.Router
  alias NativeElixirPdfUtilities.HtmlToPdf
  alias NativeElixirPdfUtilities.Info
  alias NativeElixirPdfUtilities.Outlines
  alias NativeElixirPdfUtilities.Render
  alias NativeElixirPdfUtilities.Text

  @router_options Router.init([])

  test "fills and flattens forms and embeds approved attachments" do
    {:ok, pdf} = HtmlToPdf.render("<div><input name=\"full_name\"></div>")
    form = upload(pdf, "form.pdf")
    assert post("/forms", %{"pdf" => form}).status == 200
    filled = post("/forms/fill", %{"pdf" => form, "values" => ~s({"full_name":"Cees"})})
    assert filled.status == 200
    assert {:ok, [%{value: "Cees"}]} = NativeElixirPdfUtilities.Forms.fields(filled.resp_body)

    flattened =
      post("/forms/flatten", %{"pdf" => upload(filled.resp_body, "filled.pdf")})

    assert flattened.status == 200
    assert {:ok, []} = NativeElixirPdfUtilities.Forms.fields(flattened.resp_body)

    embedded =
      post("/attachments/embed", %{
        "pdf" => form,
        "attachment" => upload("a,b", "data.csv")
      })

    assert embedded.status == 200

    assert {:ok, [%{filename: "data.csv"}]} =
             NativeElixirPdfUtilities.Attachments.list(embedded.resp_body)

    assert post("/attachments", %{"pdf" => upload(embedded.resp_body, "attached.pdf")}).status ==
             200

    assert post("/forms/fill", %{"pdf" => form, "values" => "invalid"}).status == 422
    assert post("/attachments/embed", %{"pdf" => form}).status == 422
  end

  test "the playground, version badge and OpenAPI document match the library release" do
    version = Application.spec(:native_elixir_pdf_utilities, :vsn)
    assert Application.spec(:manual_web, :vsn) == version
    assert request(:get, "/").resp_body =~ ~s(<span class="version">v#{version}</span>)
    document = request(:get, "/openapi.json").resp_body |> Jason.decode!()
    assert document["info"]["version"] == to_string(version)
  end

  test "serves the interface on the root route" do
    response = request(:get, "/")

    assert response.status == 200
    assert response.resp_body =~ ~s(src="/assets/build/app.js")
    assert response.resp_body =~ ~s(href="/assets/app.css")
    assert response.resp_body =~ ~s(name="pdf_version")
    assert request(:get, "/assets/app.css").status == 200
    assert request(:get, "/assets/favicon.ico").status == 404
    assert response.resp_body =~ "href=\"/favicon.ico\""
    refute response.resp_body =~ "Manual PDF checks"
    assert response.resp_body =~ "Merge PDFs"
    assert response.resp_body =~ "Stamp and watermark PDFs"
    assert response.resp_body =~ "Transform pages"
    assert response.resp_body =~ "Split PDFs"
    assert response.resp_body =~ "HTML to PDF"
    assert response.resp_body =~ ~s(href="#pdf-to-png")
    assert response.resp_body =~ ~s(action="/pdf-to-png")
    assert response.resp_body =~ ~s(<option value="pages">All pages</option>)
    assert response.resp_body =~ "SVG to PNG"
    assert response.resp_body =~ "action=\"/svg-to-png\""
    assert response.resp_body =~ "PDF outlines and bookmarks"
    assert response.resp_body =~ ~s(action="/compare")
    assert response.resp_body =~ "Extract text"
    assert response.resp_body =~ "Inspect PDF information"
    assert get_resp_header(response, "content-security-policy") != []
  end

  test "the playground offers both PDF targets and rejects invalid choices" do
    params = %{"page_size" => "a4", "orientation" => "portrait", "html" => "<p>Welcome</p>"}

    for {target, header} <- [{"1", "%PDF-1.7"}, {"2", "%PDF-2.0"}] do
      response = post("/html-to-pdf", Map.put(params, "pdf_version", target))
      assert response.status == 200
      assert String.starts_with?(response.resp_body, header)
    end

    assert post("/html-to-pdf", Map.put(params, "pdf_version", "3")).status == 422
  end

  test "playground examples render with their expected pages and editable fields" do
    for {name, pages} <- [{"orbit", 1}, {"quote", 1}, {"schedule", 4}, {"brief", 1}] do
      html = File.read!(Path.expand("../assets/examples/#{name}.html", __DIR__))

      result =
        post("/html-to-pdf", %{
          "page_size" => "a4",
          "orientation" => "portrait",
          "margin" => "0",
          "html" => html
        })

      assert result.status == 200
      assert pdf_page_count(result.resp_body) == pages

      if name == "brief" do
        assert {:ok, fields} = NativeElixirPdfUtilities.Forms.fields(result.resp_body)
        assert Enum.map(fields, & &1.name) == ["full_name", "project", "notes"]
      end
    end
  end

  test "serves an OpenAPI description for every operation" do
    response = request(:get, "/openapi.json")
    document = Jason.decode!(response.resp_body)

    assert response.status == 200

    assert Map.keys(document["paths"]) |> Enum.sort() ==
             Enum.sort([
               "/",
               "/assets/{path}",
               "/brand-banner.svg",
               "/favicon.ico",
               "/html-to-pdf",
               "/pdf-to-png",
               "/svg-to-png",
               "/info",
               "/info/update",
               "/merge",
               "/forms",
               "/forms/fill",
               "/forms/flatten",
               "/attachments",
               "/attachments/embed",
               "/compare",
               "/openapi.json",
               "/stamp/overlay",
               "/stamp/page-numbers",
               "/stamp/text",
               "/stamp/watermark",
               "/outlines",
               "/outlines/automatic",
               "/outlines/detect",
               "/outlines/update",
               "/split/after-page",
               "/split/by-page",
               "/split/by-ranges",
               "/text",
               "/tokenize",
               "/transform/delete",
               "/transform/pick",
               "/transform/rotate"
             ])

    compare = document["paths"]["/compare"]["post"]
    assert compare["responses"]["200"]["content"]["application/pdf"]
    assert compare["responses"]["200"]["content"]["text/html"]
    assert compare["responses"]["422"]["content"]["text/html"]
    schema = compare["requestBody"]["content"]["multipart/form-data"]["schema"]
    assert schema["required"] == ["original", "revised"]

    assert schema["properties"]["output"]["enum"] ==
             ~w(report side_by_side tracked_changes overlay)

    render = document["paths"]["/pdf-to-png"]["post"]
    assert render["responses"]["200"]["content"]["image/png"]["schema"]["format"] == "binary"

    assert render["responses"]["200"]["content"]["application/zip"]["schema"]["format"] ==
             "binary"

    assert render["responses"]["422"]["content"]["text/html"]
    schema = render["requestBody"]["content"]["multipart/form-data"]["schema"]
    assert schema["required"] == ["pdf"]
    assert schema["properties"]["output"]["enum"] == ~w(page pages region thumbnail contact_sheet)
    assert schema["then"]["required"] == ~w(left top right bottom)

    svg = document["paths"]["/svg-to-png"]["post"]
    assert svg["responses"]["200"]["content"]["image/png"]
    assert svg["responses"]["422"]["content"]["text/html"]
    schema = svg["requestBody"]["content"]["multipart/form-data"]["schema"]
    assert schema["anyOf"] == [%{"required" => ["svg_file"]}, %{"required" => ["svg"]}]

    html = document["paths"]["/html-to-pdf"]["post"]
    assert html["responses"]["200"]["content"]["application/pdf"]
    assert html["responses"]["422"]["content"]["text/html"]
    assert html["summary"] =~ "uploaded file takes precedence"
    schema = html["requestBody"]["content"]["multipart/form-data"]["schema"]
    assert schema["required"] == ["page_size", "orientation"]

    assert schema["anyOf"] == [
             %{"required" => ["html_file"]},
             %{"required" => ["html"], "properties" => %{"html" => %{"pattern" => "\\S"}}}
           ]
  end

  test "renders the sample schedule as a page, region, thumbnail or contact sheet" do
    schedule = File.read!(Path.expand("../assets/examples/schedule.html", __DIR__))

    sample =
      post("/html-to-pdf", %{
        "html" => schedule,
        "page_size" => "a4",
        "orientation" => "portrait",
        "margin" => "0",
        "outlines_mode" => "headings"
      })

    assert sample.status == 200
    file = upload(sample.resp_body, "schedule.pdf")

    for {params, filename, width} <- [
          {%{"page" => "2", "dpi" => "72"}, "page", 596},
          {%{
             "output" => "region",
             "left" => "0.5",
             "top" => "0",
             "right" => "300.5",
             "bottom" => "200"
           }, "region", 600},
          {%{"output" => "thumbnail", "width" => "180"}, "thumbnail", 180},
          {%{"output" => "contact_sheet", "pages" => "4,1-3", "columns" => "2", "width" => "500"},
           "contact_sheet", 500}
        ] do
      response =
        post("/pdf-to-png", Map.merge(params, %{"pdf" => file, "disposition" => "attachment"}))

      assert response.status == 200, response.resp_body
      assert get_resp_header(response, "content-type") == ["image/png"]

      assert get_resp_header(response, "content-disposition") == [
               ~s(attachment; filename="#{filename}.png")
             ]

      assert <<137, "PNG\r\n", 26, 10, 13::32, "IHDR", ^width::32, _::binary>> =
               response.resp_body
    end
  end

  test "all pages returns a ZIP of the individual PNGs in page order" do
    pdf = multi_page_pdf()

    response =
      post("/pdf-to-png", %{
        "pdf" => upload(pdf, "report.pdf"),
        "output" => "pages",
        "dpi" => "72"
      })

    assert response.status == 200
    assert get_resp_header(response, "content-type") == ["application/zip"]

    assert get_resp_header(response, "content-disposition") == [
             ~s(attachment; filename="pages.zip")
           ]

    assert {:ok, files} = :zip.extract(response.resp_body, [:memory])
    assert length(files) == 3

    for {{name, png}, page} <- Enum.with_index(files, 1) do
      assert name == ~c"page-#{page}.png"
      assert {:ok, ^png} = Render.page(pdf, page, dpi: 72)
    end
  end

  test "PDF preview rejects missing uploads, bad settings and out-of-range pages" do
    file = upload(rendered_pdf("One"), "one.pdf")

    for params <- [
          %{},
          %{"pdf" => file, "output" => "unknown"},
          %{"pdf" => file, "output" => "pages", "dpi" => "0"},
          %{"pdf" => file, "output" => "region", "left" => "0"},
          %{"pdf" => file, "output" => "contact_sheet", "pages" => "3-A"},
          %{"pdf" => file, "output" => "thumbnail", "width" => "-1"},
          %{"pdf" => file, "page" => "2"},
          %{"pdf" => file, "disposition" => "invalid"},
          %{"pdf" => upload("broken", "bad.pdf")}
        ] do
      response = post("/pdf-to-png", params)
      assert response.status == 422
      assert response.resp_body =~ "Operation failed"
      assert response.resp_body =~ "stage: :"
    end
  end

  test "converts SVG uploads and text using explicit canvas dimensions or a single proportional axis" do
    svg =
      ~s(<svg xmlns="http://www.w3.org/2000/svg" width="20" height="10"><rect width="20" height="10" fill="red"/></svg>)

    maximum = NativeElixirPdfUtilities.Limits.get(:max_raster_dimension)

    for {params, width, height, disposition} <- [
          {%{"svg" => svg}, 20, 10, "inline"},
          {%{"svg" => svg, "width" => to_string(maximum), "height" => "1"}, maximum, 1, "inline"},
          {%{"svg" => svg, "width" => "40", "height" => ""}, 40, 20, "inline"},
          {%{"svg" => svg, "height" => "30"}, 60, 30, "inline"},
          {%{
             "svg_file" => upload(svg, "sample.svg"),
             "svg" => "ignored because upload takes precedence",
             "width" => "12",
             "height" => "8",
             "disposition" => "attachment"
           }, 12, 8, "attachment"}
        ] do
      response = post("/svg-to-png", params)
      assert response.status == 200
      assert get_resp_header(response, "content-type") == ["image/png"]

      assert get_resp_header(response, "content-disposition") == [
               "#{disposition}; filename=\"converted.png\""
             ]

      assert <<137, "PNG\r\n", 26, 10, 13::32, "IHDR", ^width::32, ^height::32, _::binary>> =
               response.resp_body
    end
  end

  test "SVG conversion exposes form and library validation failures" do
    valid = ~s(<svg xmlns="http://www.w3.org/2000/svg" width="20" height="10"/>)

    for {params, reason, message} <- [
          {%{}, ":invalid_input", "upload an SVG file or paste SVG"},
          {%{"svg" => valid, "width" => "oops"}, ":invalid_input", "integer pixel width"},
          {%{"svg" => valid, "height" => "0"}, ":invalid_document", "positive integers"},
          {%{"svg" => valid, "disposition" => "bad"}, ":invalid_input", "disposition"},
          {%{"svg" => "<svg>"}, ":invalid_document", "malformed"},
          {%{"svg" => "<!DOCTYPE svg>" <> valid}, ":invalid_document", "DTD/entity"},
          {%{
             "svg" =>
               ~s(<svg xmlns="http://www.w3.org/2000/svg" width="20" height="10"><image href="https://example.com/image.png"/></svg>)
           }, ":invalid_document", "not authorized"},
          {%{"svg_file" => upload(<<255>>, "invalid.svg")}, ":invalid_document", "UTF-8"},
          {%{
             "svg" => valid,
             "width" => to_string(NativeElixirPdfUtilities.Limits.get(:max_raster_dimension) + 1)
           }, ":resource_limit_exceeded", "limit"}
        ] do
      response = post("/svg-to-png", params)
      assert response.status == 422
      assert response.resp_body =~ "Operation failed"
      assert response.resp_body =~ reason
      assert response.resp_body =~ message

      assert response.resp_body =~ "operation: :svg_to_png"
      assert response.resp_body =~ "stage: :"

      if reason == ":resource_limit_exceeded" do
        assert response.resp_body =~ "stage: :limits"
        assert response.resp_body =~ "NativeElixirPdfUtilities.Validators.SvgValidator"
        assert response.resp_body =~ "max_raster_dimension"
      end
    end
  end

  test "serves the README banner and generated favicon" do
    banner = request(:get, "/brand-banner.svg")
    favicon = request(:get, "/favicon.ico")

    assert banner.status == 200
    assert get_resp_header(banner, "content-type") == ["image/svg+xml"]
    assert banner.resp_body =~ "Native Elixir PDF Utilities"

    assert favicon.status == 200
    assert get_resp_header(favicon, "content-type") == ["image/x-icon"]
    assert <<0, 0, 1, 0, 6, 0, _rest::binary>> = favicon.resp_body
  end

  test "renders uploaded or pasted HTML to an inline PDF" do
    response =
      post("/html-to-pdf", %{
        "html" =>
          "<html><head><title>Manual</title></head><body><h1>Manual</h1><p>Rendered</p></body></html>",
        "page_size" => "a4",
        "orientation" => "portrait",
        "margin" => "20mm",
        "unsupported_glyphs" => "replace",
        "outlines_mode" => "headings",
        "disposition" => "inline"
      })

    assert response.status == 200
    assert response.resp_body =~ "%PDF-"
    assert get_resp_header(response, "content-type") == ["application/pdf"]

    assert get_resp_header(response, "content-disposition") == [
             "inline; filename=\"rendered.pdf\""
           ]

    assert {:ok, [%{title: "Manual"}]} = Outlines.get(response.resp_body)
  end

  test "HTML source selection requires uploaded or pasted content and prefers the upload" do
    options = %{"page_size" => "a4", "orientation" => "portrait"}
    file = upload("<p>Uploaded</p>", "input.html")

    for {source, expected} <- [
          {%{"html_file" => file}, "Uploaded"},
          {%{"html" => "<p>Pasted</p>"}, "Pasted"},
          {%{"html_file" => file, "html" => "<p>Pasted</p>"}, "Uploaded"}
        ] do
      response = post("/html-to-pdf", Map.merge(options, source))
      assert response.status == 200
      assert {:ok, text} = Text.extract(response.resp_body)
      assert String.trim(text) == expected
    end

    for source <- [%{}, %{"html" => "  "}] do
      response = post("/html-to-pdf", Map.merge(options, source))
      assert response.status == 422
      assert response.resp_body =~ "upload an HTML file or paste HTML"
    end
  end

  test "HTML outline selection overrides CSS bookmarks in the returned PDF" do
    html = "<style>p{bookmark-level:1}</style><h1>Heading</h1><p>CSS bookmark</p>"
    params = %{"html" => html, "page_size" => "a4", "orientation" => "portrait"}
    assert {:ok, library_default} = HtmlToPdf.render(html)
    assert {:ok, [%{title: "CSS bookmark"}]} = Outlines.get(library_default)

    for {selection, titles} <- [
          {%{}, []},
          {%{"outlines_mode" => "none"}, []},
          {%{"outlines_mode" => "headings"}, ["Heading"]},
          {%{"outlines_mode" => "exact", "outlines" => ~s([{"title":"Chosen","page":1}])},
           ["Chosen"]}
        ] do
      response = post("/html-to-pdf", Map.merge(params, selection))
      assert response.status == 200
      assert {:ok, items} = Outlines.get(response.resp_body)
      assert Enum.map(items, &{&1.title, &1.page}) == Enum.map(titles, &{&1, 1})
    end

    invalid = post("/html-to-pdf", Map.put(params, "outlines_mode", "unknown"))
    assert invalid.status == 422
    assert invalid.resp_body =~ "select a supported outline mode"
  end

  test "merges uploaded PDFs and returns an attachment when requested" do
    first = outlined_page_pdf("First PDF")
    second = outlined_page_pdf("Second PDF")

    response =
      post("/merge", %{
        "pdfs" => [upload(first, "first.pdf"), upload(second, "second.pdf")],
        "disposition" => "attachment"
      })

    assert response.status == 200
    assert response.resp_body =~ "%PDF-"

    assert get_resp_header(response, "content-disposition") == [
             "attachment; filename=\"merged.pdf\""
           ]

    assert Info.page_count(response.resp_body) == {:ok, 2}

    assert {:ok, outlines} = Outlines.get(response.resp_body)
    assert Enum.map(outlines, &{&1.title, &1.page}) == [{"First PDF", 1}, {"Second PDF", 2}]
  end

  test "picks, deletes, and rotates pages" do
    pdf = multi_page_pdf()

    picked =
      post("/transform/pick", %{
        "pdf" => upload(pdf, "pick.pdf"),
        "pages" => "3,1",
        "disposition" => "inline"
      })

    assert picked.status == 200
    assert Info.page_count(picked.resp_body) == {:ok, 2}

    assert {:ok, picked_outlines} = Outlines.get(picked.resp_body)
    assert Enum.map(picked_outlines, &{&1.title, &1.page}) == [{"First", 2}, {"Third", 1}]

    deleted =
      post("/transform/delete", %{
        "pdf" => upload(pdf, "delete.pdf"),
        "pages" => "2",
        "disposition" => "inline"
      })

    assert deleted.status == 200
    assert Info.page_count(deleted.resp_body) == {:ok, 2}
    assert {:ok, deleted_outlines} = Outlines.get(deleted.resp_body)
    assert Enum.map(deleted_outlines, & &1.title) == ["First", "Third"]

    rotated =
      post("/transform/rotate", %{
        "pdf" => upload(pdf, "rotate.pdf"),
        "degrees" => "90",
        "pages" => "2",
        "disposition" => "inline"
      })

    assert rotated.status == 200
    assert {:ok, sizes} = Info.page_sizes(rotated.resp_body)
    assert Enum.map(sizes, & &1.rotation) == [0, 90, 0]
  end

  test "adds text, watermarks, page numbers, and PDF overlays" do
    pdf = multi_page_pdf()

    text =
      post("/stamp/text", %{
        "pdf" => upload(pdf, "text-stamp.pdf"),
        "text" => "APPROVED",
        "pages" => "2",
        "position" => "top_right",
        "size" => "14",
        "margin" => "12",
        "color" => "#008844",
        "opacity" => "1",
        "rotation" => "0",
        "disposition" => "inline"
      })

    assert text.status == 200
    assert {:ok, extracted} = Text.extract(text.resp_body, layout: false)
    assert extracted =~ "Second page body text. APPROVED"

    watermark =
      post("/stamp/watermark", %{
        "pdf" => upload(pdf, "watermark.pdf"),
        "text" => "DRAFT",
        "position" => "center",
        "size" => "72",
        "margin" => "24",
        "color" => "#5f6b7a",
        "opacity" => "0.15",
        "rotation" => "45",
        "disposition" => "inline"
      })

    assert watermark.status == 200
    assert {:ok, watermark_text} = Text.extract(watermark.resp_body, layout: false)
    assert watermark_text =~ "DRAFT"

    numbered =
      post("/stamp/page-numbers", %{
        "pdf" => upload(pdf, "page-numbers.pdf"),
        "format" => "{{page}}/{{pages}}",
        "numbering" => "selection",
        "pages" => "2-3",
        "position" => "bottom_center",
        "size" => "9",
        "margin" => "24",
        "color" => "#404040",
        "opacity" => "1",
        "rotation" => "0",
        "disposition" => "attachment"
      })

    assert numbered.status == 200
    assert {:ok, numbered_text} = Text.extract(numbered.resp_body, layout: false)
    assert numbered_text =~ "Second page body text. 1/2"

    overlay_pdf = rendered_pdf("OVERLAY")

    overlaid =
      post("/stamp/overlay", %{
        "pdf" => upload(pdf, "overlay-target.pdf"),
        "overlay_pdf" => upload(overlay_pdf, "overlay-source.pdf"),
        "pages" => "1",
        "overlay_mode" => "repeat",
        "overlay_page" => "1",
        "fit" => "contain",
        "opacity" => "0.5",
        "disposition" => "inline"
      })

    assert overlaid.status == 200
    assert {:ok, overlay_text} = Text.extract(overlaid.resp_body, layout: false)
    assert overlay_text =~ "First First page body text. OVERLAY"
  end

  test "downloads every split mode as a ZIP of valid PDFs" do
    pdf = multi_page_pdf()

    by_page = post("/split/by-page", %{"pdf" => upload(pdf, "by-page.pdf")})
    assert by_page.status == 200
    assert get_resp_header(by_page, "content-type") == ["application/zip"]
    assert by_page.resp_body |> unzip_pdfs() |> Enum.map(&pdf_page_count/1) == [1, 1, 1]

    by_ranges =
      post("/split/by-ranges", %{
        "pdf" => upload(pdf, "by-ranges.pdf"),
        "ranges" => "1-2,2-3"
      })

    assert by_ranges.status == 200
    assert by_ranges.resp_body |> unzip_pdfs() |> Enum.map(&pdf_page_count/1) == [2, 2]

    after_page =
      post("/split/after-page", %{
        "pdf" => upload(pdf, "after-page.pdf"),
        "page" => "1"
      })

    assert after_page.status == 200
    assert after_page.resp_body |> unzip_pdfs() |> Enum.map(&pdf_page_count/1) == [1, 2]
  end

  test "inspects, detects, automatically writes, and replaces outlines" do
    {:ok, pdf} =
      HtmlToPdf.render("""
      <h1>Detected report</h1>
      <p>A sufficiently long ordinary paragraph establishes the body text size.</p>
      <h2>Detected section</h2>
      <p>Another ordinary paragraph makes visual heading detection predictable.</p>
      """)

    inspection = post("/outlines", %{"pdf" => upload(pdf, "inspect-outlines.pdf")})
    assert inspection.status == 200
    assert inspection.resp_body =~ "PDF outlines"
    assert inspection.resp_body =~ "[]"

    detection = post("/outlines/detect", %{"pdf" => upload(pdf, "detect-outlines.pdf")})
    assert detection.status == 200
    assert detection.resp_body =~ "Detected report"
    assert detection.resp_body =~ "Detected section"

    automatic =
      post("/outlines/automatic", %{
        "pdf" => upload(pdf, "automatic-outlines.pdf"),
        "disposition" => "inline"
      })

    assert automatic.status == 200
    assert {:ok, [%{title: "Detected report"}]} = Outlines.get(automatic.resp_body)

    exact =
      post("/outlines/update", %{
        "pdf" => upload(multi_page_pdf(), "exact-outlines.pdf"),
        "outlines" =>
          ~s([{"title":"Overview","page":1,"view":["fit_h",90],"children":[{"title":"Details","page":2,"view":"fit_b"}]}]),
        "disposition" => "attachment"
      })

    assert exact.status == 200

    assert get_resp_header(exact, "content-disposition") == [
             "attachment; filename=\"updated-outlines.pdf\""
           ]

    assert {:ok, [%{title: "Overview", view: {:fit_h, 90}, children: [details]}]} =
             Outlines.get(exact.resp_body)

    assert details.title == "Details"
    assert details.view == :fit_b
  end

  test "compares independently protected documents and escapes the JSON report" do
    params =
      for {side, text} <- [{"original", "First"}, {"revised", "&lt;Second&gt;"}], into: %{} do
        {:ok, pdf} =
          HtmlToPdf.render(text, encryption: [owner_password: "secret-#{side}", permissions: []])

        {side, upload(pdf, "#{side}.pdf")}
      end

    assert %{status: 422} = post("/compare", params)
    options = %{"original_password" => "secret-original", "revised_password" => "secret-revised"}
    response = post("/compare", Map.merge(params, options))
    assert response.status == 200
    assert response.resp_body =~ "PDF comparison"
    assert response.resp_body =~ "&quot;changed?&quot;: true"
    assert response.resp_body =~ "&quot;mode&quot;: &quot;strict&quot;"
    assert response.resp_body =~ "First"
    assert response.resp_body =~ "&lt;Second&gt;"
    refute response.resp_body =~ "secret-"
  end

  test "keeps report details readable when PDF names contain non-UTF-8 bytes" do
    body = ManualWeb.Page.comparison_result(%{font: <<255>>, text: "<script>sample</script>"})
    assert body =~ "JSON unavailable"
    assert body =~ "&lt;&lt;255&gt;&gt;"
    assert body =~ "&lt;script&gt;sample&lt;/script&gt;"
    refute body =~ "<script>"
  end

  test "renders the requested comparison presentation and validates inputs" do
    params = %{
      "original" => upload(rendered_pdf("First"), "before.pdf"),
      "revised" => upload(rendered_pdf("Second"), "after.pdf"),
      "pages" => "changed",
      "summary" => "false",
      "disposition" => "attachment"
    }

    for {mode, output, title} <- [
          {"strict", "side_by_side", "Side by side"},
          {"content", "tracked_changes", "Tracked changes"},
          {"visual", "overlay", "Overlay"}
        ] do
      response = post("/compare", Map.merge(params, %{"mode" => mode, "output" => output}))
      assert response.status == 200

      assert get_resp_header(response, "content-disposition") == [
               ~s(attachment; filename="comparison.pdf")
             ]

      assert pdf_page_count(response.resp_body) == 1
      assert {:ok, text} = Text.extract(response.resp_body)
      assert text =~ title
    end

    for key <- ~w(original revised mode output pages summary disposition) do
      assert %{status: 422, resp_body: body} = post("/compare", Map.put(params, key, "unknown"))
      assert body =~ ":invalid_input"
    end
  end

  test "extracts plain text and positioned spans" do
    pdf = rendered_pdf("Manual extraction")

    text_response =
      post("/text", %{
        "pdf" => upload(pdf, "text.pdf"),
        "mode" => "text_layout"
      })

    assert text_response.status == 200
    assert text_response.resp_body =~ "Manual extraction"

    spans_response =
      post("/text", %{
        "pdf" => upload(pdf, "spans.pdf"),
        "mode" => "spans_visual"
      })

    assert spans_response.status == 200
    assert spans_response.resp_body =~ "Positioned text spans"
    assert spans_response.resp_body =~ "&quot;page_count&quot;"

    texts =
      Regex.scan(~r/&quot;text&quot;:\s*&quot;([^&]*)&quot;/, spans_response.resp_body,
        capture: :all_but_first
      )

    assert texts |> List.flatten() |> Enum.join() == "Manual extraction"
  end

  test "inspects and updates PDF information" do
    pdf = rendered_pdf("Info text", title: "Original title", author: "Original author")

    inspection = post("/info", %{"pdf" => upload(pdf, "inspect.pdf")})

    assert inspection.status == 200
    assert inspection.resp_body =~ "Original title"
    assert inspection.resp_body =~ "page_count: 1"
    assert inspection.resp_body =~ "encrypted?: false"

    update =
      post("/info/update", %{
        "pdf" => upload(pdf, "update.pdf"),
        "title" => "Updated title",
        "remove_author" => "on",
        "modification_date" => "2026-08-25T14:30:00",
        "disposition" => "inline"
      })

    assert update.status == 200

    assert {:ok,
            %{
              title: "Updated title",
              author: nil,
              modification_date: ~N[2026-08-25 14:30:00]
            }} = Info.get(update.resp_body)
  end

  test "the metadata editor reads back saved values on both PDF versions" do
    for version <- [1, 2] do
      {:ok, original} = HtmlToPdf.render("<p>Minutes</p>", pdf_version: version)

      update =
        post("/info/update", %{
          "pdf" => upload(original, "original.pdf"),
          "title" => "Meeting Minutes",
          "author" => "Cees",
          "creation_date" => "2024-12-24T11:50:34"
        })

      assert update.status == 200
      response = read_metadata(update.resp_body)
      assert response.status == 200
      assert ["application/json" <> _] = get_resp_header(response, "content-type")

      assert %{
               "title" => "Meeting Minutes",
               "author" => "Cees",
               "subject" => nil,
               "creation_date" => "2024-12-24T11:50:34"
             } = Jason.decode!(response.resp_body)
    end

    assert read_metadata("invalid").status == 422
  end

  defp read_metadata(pdf) do
    conn(:post, "/info", %{"pdf" => upload(pdf, "updated-info.pdf")})
    |> put_req_header("accept", "application/json")
    |> Router.call(@router_options)
  end

  test "rejects oversized browser uploads before parsing multipart data" do
    limit = NativeElixirPdfUtilities.Limits.defaults().max_input_bytes

    assert_raise Plug.Parsers.RequestTooLargeError, fn ->
      conn(:post, "/merge", "")
      |> put_req_header("content-type", "multipart/form-data; boundary=test")
      |> put_req_header("content-length", Integer.to_string(limit + 1))
      |> Router.call(@router_options)
    end
  end

  test "multipart merge uses the published field name and preserves upload order" do
    operation = ManualWeb.OpenApi.document()["paths"]["/merge"]["post"]
    schema = operation["requestBody"]["content"]["multipart/form-data"]["schema"]
    [field] = schema["required"]
    assert schema["properties"][field]["minItems"] == 2
    boundary = "manual-pdf-form"

    submit = fn labels ->
      parts =
        Enum.map(labels, fn label ->
          [
            "--",
            boundary,
            "\r\nContent-Disposition: form-data; name=\"",
            field,
            "\"; filename=\"",
            label,
            ".pdf\"\r\nContent-Type: application/pdf\r\n\r\n",
            rendered_pdf(label),
            "\r\n"
          ]
        end)

      :post
      |> conn("/merge", IO.iodata_to_binary([parts, "--", boundary, "--\r\n"]))
      |> put_req_header("content-type", "multipart/form-data; boundary=" <> boundary)
      |> Router.call(@router_options)
    end

    assert %{status: 200, resp_body: bytes} = submit.(["Alpha", "Beta"])
    assert {:ok, text} = Text.extract(bytes)
    assert text =~ ~r/Alpha.*Beta/s
    assert %{status: 422} = submit.(["Alpha"])
    assert %{status: 422} = post("/tokenize", %{})
  end

  test "shows tokenizer diagnostics as operation errors" do
    response = post("/tokenize", %{"source" => "(unfinished"})

    assert response.status == 422
    assert response.resp_body =~ ":unterminated_literal_string"
    assert response.resp_body =~ "closing )"
    assert response.resp_body =~ "line: 1"
    assert response.resp_body =~ "column: 1"
    refute response.resp_body =~ "Tokenizer output"
  end

  test "shows tokenizer tokens with byte spans" do
    response = post("/tokenize", %{"source" => "<< /Type /Example /Count 2 >>"})

    assert response.status == 200
    assert response.resp_body =~ "Tokenizer output"
    assert response.resp_body =~ ":dict_start"
    assert response.resp_body =~ "{:name, &quot;Type&quot;}"
    assert response.resp_body =~ "from: 0"
  end

  test "renders structured input errors and a not-found page" do
    invalid = post("/merge", %{"pdfs" => []})
    missing = request(:get, "/missing")

    assert invalid.status == 422
    assert invalid.resp_body =~ ":invalid_input"
    assert invalid.resp_body =~ "select at least 2 PDF files"
    assert missing.status == 404
  end

  defp request(method, path) do
    method
    |> conn(path)
    |> Router.call(@router_options)
  end

  defp post(path, params) do
    :post
    |> conn(path)
    |> Map.put(:params, params)
    |> Map.put(:body_params, params)
    |> Router.call(@router_options)
  end

  defp rendered_pdf(text, metadata \\ []) do
    {:ok, pdf} = HtmlToPdf.render("<p>#{text}</p>", metadata: metadata)
    pdf
  end

  defp multi_page_pdf do
    {:ok, pdf} =
      HtmlToPdf.render(
        """
        <h1>First</h1><p>First page body text.</p>
        <div style="break-before: page"><h1>Second</h1><p>Second page body text.</p></div>
        <div style="break-before: page"><h1>Third</h1><p>Third page body text.</p></div>
        """,
        outlines: :headings
      )

    pdf
  end

  defp outlined_page_pdf(title) do
    {:ok, pdf} =
      HtmlToPdf.render("<h1>#{title}</h1><p>Body text for the generated page.</p>",
        outlines: :headings
      )

    pdf
  end

  defp unzip_pdfs(archive) do
    {:ok, files} = :zip.extract(archive, [:memory])
    Enum.map(files, fn {_filename, pdf} -> pdf end)
  end

  defp pdf_page_count(pdf) do
    {:ok, count} = Info.page_count(pdf)
    count
  end

  defp upload(bytes, filename) do
    path =
      Path.join(
        System.tmp_dir!(),
        "manual-web-#{System.unique_integer([:positive, :monotonic])}-#{filename}"
      )

    File.write!(path, bytes)
    on_exit(fn -> File.rm(path) end)

    %Plug.Upload{path: path, filename: filename, content_type: "application/pdf"}
  end
end

defmodule ManualWeb.RouterBudgetTest do
  use ExUnit.Case, async: false
  alias NativeElixirPdfUtilities.Limits

  test "manual conversion and tokenization enforce the request allowance and recover" do
    original = Limits.effective()
    on_exit(fn -> Limits.install(original) end)

    svg =
      "<svg xmlns='http://www.w3.org/2000/svg' width='2' height='2'><rect width='2' height='2'/></svg>"

    post = fn path, params ->
      Plug.Test.conn(:post, path, params) |> ManualWeb.Router.call(ManualWeb.Router.init([]))
    end

    for {path, params} <- [
          {"/svg-to-png", %{"svg" => svg}},
          {"/tokenize", %{"source" => "/A /B"}}
        ] do
      Limits.install(%{original | max_operation_memory_bytes: 1})
      assert %{status: 422, resp_body: error} = post.(path, params)
      assert error =~ "max_operation_memory_bytes"
      Limits.install(original)
      assert %{status: 200} = post.(path, params)
    end

    Limits.install(%{original | max_entries: 1})
    assert %{status: 422, resp_body: error} = post.("/tokenize", %{"source" => "/A /B"})
    assert error =~ "max_entries"
  end
end
