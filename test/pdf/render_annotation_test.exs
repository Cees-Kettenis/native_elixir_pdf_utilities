defmodule NativeElixirPdfUtilities.RenderAnnotationTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{Forms, HtmlToPdf, Render}
  alias NativeElixirPdfUtilities.Pdf.{IncrementalWriter, Reader}
  alias NativeElixirPdfUtilities.TestSupport.Paths
  alias NativeElixirPdfUtilities.Validators.{RenderAnnotationValidator, StampValidator}

  @stamp %{
    "Subtype" => {:name, "Stamp"},
    "Rect" => [30, 30, 10, 10],
    "AP" => %{"N" => {:ref, {4, 0}}}
  }
  @widget %{
    "Subtype" => {:name, "Widget"},
    "Rect" => [20, 10, 40, 30],
    "AS" => {:name, "Yes"},
    "AP" => %{"N" => %{"Yes" => {:ref, {5, 0}}, "Off" => {:ref, {4, 0}}}}
  }

  test "normal appearances fit transformed bounds, select /AS and paint in array order" do
    pdf = document([@stamp, @widget])

    assert {:ok, [{{:ref, {4, 0}}, first}, {{:ref, {5, 0}}, second}]} = placements(pdf)
    assert first == [4, 0, 0, 2, -2, 10]
    assert second == [4, 0, 0, 4, 20, 10]

    assert {:ok, %{width: 50, height: 50, data: pixels}} =
             Render.page(pdf, 1, dpi: 72, format: :rgba)

    assert binary_part(pixels, (35 * 50 + 15) * 4, 4) == <<255, 0, 0, 255>>
    assert binary_part(pixels, (35 * 50 + 25) * 4, 4) == <<0, 0, 255, 255>>
    assert binary_part(pixels, (25 * 50 + 15) * 4, 4) == <<255, 255, 255, 255>>

    assert {:ok, %{data: blank}} = Render.page(pdf, 1, dpi: 72, format: :rgba, annotations: false)
    assert blank == :binary.copy(<<255>>, 50 * 50 * 4)
  end

  test "NoRotate keeps the upper left corner fixed and Print alone does not hide a widget" do
    assert {:ok, [{_, matrix}]} = placements(document([Map.put(@widget, "F", 16 + 4)], 90))
    assert matrix == [0, 4, -4, 0, 40, 30]
  end

  test "hidden artwork, empty rectangles, popups and borderless links do not paint" do
    link = %{"Subtype" => {:name, "Link"}, "Rect" => [0, 0, 1, 1]}

    annotations = [
      Map.put(@stamp, "F", 1),
      Map.put(@stamp, "F", 2),
      Map.put(@widget, "F", 32),
      Map.put(@widget, "Rect", [0, 0, 0, 0]),
      @widget |> Map.delete("AP") |> Map.put("Rect", [0, 0, 0, 0]),
      %{"Subtype" => {:name, "Popup"}},
      Map.put(link, "Border", [0, 0, 0]),
      Map.put(link, "BS", %{"W" => 0})
    ]

    assert {:ok, []} = placements(document(annotations))
    assert {:ok, []} = placements(document(nil))
  end

  test "a radio button can omit its Off appearance" do
    radio =
      @widget
      |> Map.merge(%{"FT" => {:name, "Btn"}, "Ff" => 32_768, "AS" => {:name, "Off"}})
      |> update_in(["AP", "N"], &Map.delete(&1, "Off"))

    assert {:ok, []} = placements(document([radio]))

    assert {:error, {:unsupported_pdf_feature, %{message: message}}} =
             placements(document([Map.put(radio, "Ff", 0)]))

    assert message =~ "/AS"
  end

  test "annotation errors identify invalid input and unsupported visible content" do
    for {annotations, reason, detail} <- [
          {42, :invalid_pdf_input, "/Annots"},
          {[Map.put(@stamp, "F", -1)], :invalid_pdf_input, "/F"},
          {[Map.delete(@widget, "AS")], :unsupported_pdf_feature, "/AS"},
          {[Map.delete(@stamp, "AP")], :unsupported_pdf_feature, "/AP"},
          {[Map.put(@widget, "AP", %{})], :unsupported_pdf_feature, "/AP"},
          {[Map.put(@stamp, "OC", %{"Type" => {:name, "OCMD"}})], :unsupported_pdf_feature,
           "optional content"},
          {[Map.put(@stamp, "AP", %{"N" => 42})], :invalid_pdf_input, "dictionary"},
          {[put_in(@widget, ["AP", "N", "Yes"], 42)], :invalid_pdf_input, "stream"}
        ] do
      assert {:error, {^reason, diagnostic}} = placements(document(annotations))
      assert diagnostic.source == "page 1"
      assert diagnostic.reason == reason
      assert diagnostic.message =~ detail
    end
  end

  test "visible appearance streams must be ordinary Form XObjects with valid drawing instructions" do
    for {dictionary, content, reason, detail} <- [
          {%{"Subtype" => {:name, "Image"}}, "", :invalid_pdf_input, "/Form"},
          {%{"OC" => %{"Type" => {:name, "OCMD"}}}, "", :unsupported_pdf_feature,
           "optional content"},
          {%{}, "Q", :invalid_pdf_input, "Q has no matching q"}
        ] do
      pdf = document([@widget], 0, dictionary, content)
      assert {:error, {^reason, diagnostic}} = Render.page(pdf, 1)
      assert diagnostic.source == "page 1"
      assert diagnostic.message =~ detail
      assert {:ok, _} = Render.page(pdf, 1, annotations: false)
    end
  end

  test "filling an HTML form updates its preview and flattening keeps the same artwork" do
    html = ~s(<input name="reference" value="A"><input type="checkbox" name="approved">)
    assert {:ok, pdf} = HtmlToPdf.render(html, system_font_discovery: false)
    assert {:ok, filled} = Forms.fill(pdf, %{"reference" => "Paid", "approved" => true})
    assert {:ok, flattened} = Forms.flatten(filled)
    assert {:ok, before} = Render.page(pdf, 1, dpi: 72)
    assert {:ok, after_fill} = Render.page(filled, 1, dpi: 72)
    refute before == after_fill
    assert {:ok, ^after_fill} = Render.page(flattened, 1, dpi: 72)
  end

  test "missing widget streams draw centered comb cells and the rotated choice label" do
    pdf = File.read!(Paths.fixture("pdf_page_content/rotated-form-fields.pdf"))
    assert {:ok, [first, second]} = Render.pages(pdf, dpi: 144, format: :rgba)

    # Poppler bounds at 144 dpi. The bundled Helvetica substitute has a slightly
    # wider advance, most visible at the far end of the upside-down Alpha label.
    assert_bounds(first, 100..159, {105, 122, 214, 139}, 1)
    assert_bounds(first, 220..279, {294, 235, 355, 257}, 4)
    assert_bounds(second, 0..479, {326, 258, 343, 360}, 1)

    assert {:ok, %{data: blank}} = Render.page(pdf, 1, format: :rgba, annotations: false)
    assert blank == :binary.copy(<<255>>, 480 * 480 * 4)
  end

  test "unsupported widgets without normal appearances retain page diagnostics" do
    pdf = File.read!(Paths.fixture("pdf_page_content/rotated-form-fields.pdf"))

    for {before, after_edit} <- [
          {"16777216", "8192    "},
          {"12 Tf", " 0 Tf"},
          {"0 g)", "q  )"},
          {"(OLD)", <<"(AB", 233, ")">>},
          {"/R 0", "/R 1"}
        ] do
      assert byte_size(before) == byte_size(after_edit)
      edited = :binary.replace(pdf, before, after_edit)
      assert {:error, {:unsupported_pdf_feature, diagnostic}} = Render.pages(edited)
      assert diagnostic.message =~ "/AP /N"
      assert diagnostic.operation == :pages
      assert diagnostic.source == "page 1"
    end

    assert {:error, {:invalid_form_value, diagnostic}} =
             Render.pages(:binary.replace(pdf, "/MaxLen 6", "/MaxLen 1"))

    assert diagnostic.message =~ "MaxLen"

    assert {:error, {:invalid_pdf_input, %{source: "page 1"}}} =
             Render.pages(:binary.replace(pdf, "0 g)", "  g)"))

    assert {:error, {:unsupported_pdf_feature, %{message: message}}} =
             Render.page(document([Map.delete(@widget, "AP")]), 1)

    assert message =~ "/AP /N"
  end

  test "independent rotated fields match flattened pages after filling" do
    pdf = File.read!(Paths.fixture("pdf_page_content/rotated-form-fields.pdf"))
    values = %{"code" => "AB3", "selection" => "Typed choice", "plain" => "Rotated"}
    assert {:ok, filled} = Forms.fill(pdf, values)
    assert {:ok, flattened} = Forms.flatten(filled)
    assert {:ok, [first, second] = pages} = Render.pages(filled, dpi: 72)
    refute first == second
    assert {:ok, ^pages} = Render.pages(flattened, dpi: 72)
  end

  defp assert_bounds(%{width: width, data: data}, rows, expected, tolerance) do
    pixels =
      for y <- rows, x <- 0..(width - 1), :binary.at(data, (y * width + x) * 4) < 255, do: {x, y}

    {xs, ys} = Enum.unzip(pixels)
    bounds = [Enum.min(xs), Enum.min(ys), Enum.max(xs), Enum.max(ys)]

    for {actual, reference} <- Enum.zip(bounds, Tuple.to_list(expected)) do
      assert_in_delta actual, reference, tolerance
    end
  end

  defp placements(pdf) do
    assert {:ok, %{document: document, pages: [page]} = source} = Reader.read_validated(pdf)
    assert {:ok, prepared} = StampValidator.prepare_page(document, page, 1)
    RenderAnnotationValidator.appearances(source, prepared)
  end

  defp document(annotations, rotation \\ 0, overrides \\ %{}, content \\ "0 0 1 rg 0 0 5 5 re f") do
    catalog = %{"Type" => {:name, "Catalog"}, "Pages" => {:ref, {2, 0}}}
    pages = %{"Type" => {:name, "Pages"}, "Kids" => [{:ref, {3, 0}}], "Count" => 1}

    page = %{
      "Type" => {:name, "Page"},
      "Parent" => {:ref, {2, 0}},
      "MediaBox" => [0, 0, 50, 50],
      "Rotate" => rotation,
      "Annots" => annotations
    }

    form = %{"Subtype" => {:name, "Form"}, "BBox" => [0, 0, 5, 5], "Resources" => %{}}
    rotated = Map.merge(form, %{"BBox" => [1, 2, 11, 7], "Matrix" => [0, 1, -1, 0, 10, -1]})

    assert {:ok, pdf} =
             IncrementalWriter.write_document("%PDF-1.7\n", %{"Root" => {:ref, {1, 0}}}, [
               {1, 0, {:value, catalog}},
               {2, 0, {:value, pages}},
               {3, 0, {:value, page}},
               {4, 0, {:stream, rotated, "1 0 0 rg 1 2 5 5 re f"}},
               {5, 0, {:stream, Map.merge(form, overrides), content}}
             ])

    pdf
  end
end
