defmodule ManualWeb.ValidatorTest do
  use ExUnit.Case, async: true

  alias ManualWeb.Validator

  test "reads ordered PDF uploads and enforces the minimum count" do
    first = upload("first", "first.pdf", "application/pdf")
    second = upload("second", "second.pdf", "application/pdf")

    assert Validator.read_pdfs([first, second], 2, :merge) == {:ok, ["first", "second"]}

    assert {:error,
            {:invalid_input, %{stage: :manual_web, reason: :invalid_input, operation: :merge}}} =
             Validator.read_pdfs([first], 2, :merge)
  end

  test "prefers uploaded source files over pasted input" do
    html = upload("<h1>Uploaded</h1>", "document.html", "text/html")
    source = upload("/Uploaded 1", "source.pdf", "application/pdf")

    assert Validator.read_html(html, "<h1>Pasted</h1>") == {:ok, "<h1>Uploaded</h1>"}
    assert Validator.read_token_source(source, "/Pasted 2") == {:ok, "/Uploaded 1"}
    assert Validator.read_html(nil, "<h1>Pasted</h1>") == {:ok, "<h1>Pasted</h1>"}
    assert Validator.read_token_source(nil, "/Pasted 2") == {:ok, "/Pasted 2"}
  end

  test "reads bounded SVG uploads and preserves pasted input" do
    svg = "  <svg/>\n"
    file = upload(svg, "sample.svg", "image/svg+xml")
    assert Validator.read_svg(file, "ignored") == {:ok, svg}
    assert Validator.read_svg(nil, svg) == {:ok, svg}
    assert {:error, {:invalid_input, %{operation: :svg_to_png}}} = Validator.read_svg(nil, " ")

    File.rm!(file.path)
    assert {:error, {:invalid_input, %{operation: :svg_to_png}}} = Validator.read_svg(file, svg)

    oversized =
      upload(
        :binary.copy("x", NativeElixirPdfUtilities.Limits.get(:max_input_bytes) + 1),
        "large.svg",
        "image/svg+xml"
      )

    assert {:error, {:resource_limit_exceeded, %{stage: :file}}} =
             Validator.read_svg(oversized, svg)
  end

  test "parses optional SVG dimensions without duplicating library bounds" do
    assert Validator.svg_options(%{}) == {:ok, []}
    assert Validator.svg_options(%{"width" => "", "height" => ""}) == {:ok, []}
    assert Validator.svg_options(%{"width" => "42"}) == {:ok, [width: 42]}
    assert Validator.svg_options(%{"height" => "0"}) == {:ok, [height: 0]}

    for value <- ["no", "1.5", %{"bad" => "value"}] do
      assert {:error, {:invalid_input, %{operation: :svg_to_png}}} =
               Validator.svg_options(%{"height" => value})
    end
  end

  test "selects only the active PDF preview fields and keeps password whitespace" do
    assert Validator.render_options(%{}) == {:ok, :page, 1, [dpi: 144, annotations: true]}

    assert Validator.render_options(%{
             "output" => "pages",
             "page" => "ignored",
             "pages" => "3",
             "password" => " sample ",
             "annotations" => "false"
           }) == {:ok, :pages, nil, [dpi: 144, password: " sample ", annotations: false]}

    assert Validator.render_options(%{
             "output" => "thumbnail",
             "page" => "2",
             "dpi" => "144",
             "width" => "",
             "password" => " sample ",
             "annotations" => "false"
           }) == {:ok, :thumbnail, 2, [width: 200, password: " sample ", annotations: false]}

    assert Validator.render_options(%{"output" => "contact_sheet", "pages" => "4,1-3"}) ==
             {:ok, :contact_sheet, nil,
              [pages: [4, 1..3], columns: 4, width: 1200, annotations: true]}

    for params <- [%{"dpi" => "none"}, %{"annotations" => "off"}, %{"password" => []}] do
      assert {:error, {:invalid_input, %{operation: :pdf_to_png}}} =
               Validator.render_options(params)
    end
  end

  test "normalizes HTML options and rejects unsupported choices" do
    assert {:ok,
            [
              margin: "20mm",
              page_size: {:letter, :landscape},
              unsupported_glyphs: :error,
              outlines: false
            ]} =
             Validator.html_options(%{
               "page_size" => "letter",
               "orientation" => "landscape",
               "margin" => "20mm",
               "unsupported_glyphs" => "error"
             })

    assert {:ok, options} =
             Validator.html_options(%{
               "page_size" => "a4",
               "orientation" => "portrait",
               "unsupported_glyphs" => "replace",
               "outlines_mode" => "headings"
             })

    assert options[:outlines] == :headings

    assert {:ok, exact_options} =
             Validator.html_options(%{
               "page_size" => "a4",
               "orientation" => "portrait",
               "unsupported_glyphs" => "replace",
               "outlines_mode" => "exact",
               "outlines" => ~s([{"title":"Start","page":1,"view":"fit"}])
             })

    assert exact_options[:outlines] == [%{title: "Start", page: 1, view: :fit}]

    assert {:error, {:invalid_input, %{operation: :html_to_pdf}}} =
             Validator.html_options(%{"page_size" => "unknown"})

    assert {:error, {:invalid_input, %{operation: :html_to_pdf}}} =
             Validator.html_options(%{
               "page_size" => "a4",
               "orientation" => "portrait",
               "outlines_mode" => "unsupported"
             })
  end

  test "parses page selections, ranges, integers, and outline JSON" do
    assert Validator.page_selection("3, 1-2", false, :pick_pages) == {:ok, [3, 1..2//1]}
    assert Validator.page_selection("", true, :delete_pages) == {:ok, []}

    assert {:error, {:invalid_input, %{operation: :pick_pages}}} =
             Validator.page_selection("", false, :pick_pages)

    assert {:error, {:invalid_input, %{operation: :pick_pages}}} =
             Validator.page_selection("one", false, :pick_pages)

    assert Validator.page_ranges("1-2, 4-5", :split_by_ranges) ==
             {:ok, [1..2//1, 4..5//1]}

    assert {:error, {:invalid_input, %{operation: :split_by_ranges}}} =
             Validator.page_ranges("1,2-3", :split_by_ranges)

    assert Validator.integer("-90", :rotate_pages, "enter rotation") == {:ok, -90}

    assert {:error, {:invalid_input, %{operation: :rotate_pages}}} =
             Validator.integer("90deg", :rotate_pages, "enter rotation")

    json =
      ~s([{"title":"Report","page":1,"view":["xyz",null,90,null],"open":false,"children":[{"title":"Child","page":2,"view":"fit_b"}]}])

    assert {:ok, [item]} = Validator.outline_items(json, :put_outlines)
    assert item.view == {:xyz, nil, 90, nil}
    assert item.open == false
    assert hd(item.children).view == :fit_b

    assert {:error, {:invalid_input, %{operation: :put_outlines}}} =
             Validator.outline_items("{}", :put_outlines)
  end

  test "normalizes stamping form options" do
    params = %{
      "pages" => "2-3",
      "position" => "bottom_right",
      "size" => "9",
      "margin" => "12",
      "opacity" => "0.5",
      "rotation" => "15",
      "color" => "#336699",
      "format" => "{{page}}/{{pages}}",
      "numbering" => "selection"
    }

    assert {:ok, options} = Validator.stamp_text_options(params, :page_numbers)
    assert options[:pages] == [2..3//1]
    assert options[:position] == :bottom_right
    assert options[:size] == 9.0
    assert options[:color] == {0.2, 0.4, 0.6}
    assert options[:numbering] == :selection

    assert {:ok, overlay} =
             Validator.stamp_overlay_options(%{
               "pages" => "",
               "opacity" => "1",
               "fit" => "contain",
               "overlay_mode" => "match"
             })

    assert overlay == [pages: :all, opacity: 1.0, fit: :contain, overlay_pages: :match]

    for result <- [
          Validator.stamp_text_options(:bad, :stamp_text),
          Validator.stamp_text_options(%{"position" => "bad"}, :stamp_text),
          Validator.stamp_text_options(%{"size" => "0"}, :stamp_text),
          Validator.stamp_text_options(%{"margin" => "-1"}, :stamp_text),
          Validator.stamp_text_options(%{"opacity" => "2"}, :stamp_text),
          Validator.stamp_text_options(%{"rotation" => "bad"}, :stamp_text),
          Validator.stamp_text_options(%{"color" => "red"}, :stamp_text),
          Validator.stamp_text_options(%{"numbering" => "bad"}, :stamp_text),
          Validator.stamp_overlay_options(%{"fit" => "bad"}),
          Validator.stamp_overlay_options(%{"overlay_mode" => "bad"}),
          Validator.stamp_overlay_options(%{"overlay_mode" => "repeat", "overlay_page" => "0"})
        ] do
      assert {:error, {:invalid_input, %{stage: :manual_web}}} = result
    end
  end

  test "builds metadata patches with remove taking precedence" do
    assert Validator.info_patch(%{"Title" => "ignored"}) == {:ok, %{}}

    assert {:ok, %{title: nil, author: "Ada", modification_date: "D:202608"}} =
             Validator.info_patch(%{
               "title" => "Ignored",
               "remove_title" => "on",
               "author" => "Ada",
               "subject" => " ",
               "modification_date" => "D:202608"
             })
  end

  test "validates extraction modes and PDF response disposition" do
    assert Validator.text_mode("text_layout") == {:ok, {:text, [layout: true]}}
    assert Validator.text_mode("spans_visual") == {:ok, {:spans, [order: :visual]}}
    assert Validator.disposition(nil) == {:ok, :inline}
    assert Validator.disposition("attachment") == {:ok, :attachment}
    assert {:error, {:invalid_input, %{operation: :response}}} = Validator.disposition("other")
  end

  defp upload(bytes, filename, content_type) do
    path =
      Path.join(
        System.tmp_dir!(),
        "manual-web-#{System.unique_integer([:positive, :monotonic])}-#{filename}"
      )

    File.write!(path, bytes)
    on_exit(fn -> File.rm(path) end)

    %Plug.Upload{path: path, filename: filename, content_type: content_type}
  end
end
