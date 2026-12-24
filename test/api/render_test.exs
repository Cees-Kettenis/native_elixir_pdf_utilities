defmodule NativeElixirPdfUtilities.RenderTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{HtmlToPdf, Render}
  alias NativeElixirPdfUtilities.Pdf.IncrementalWriter

  @red <<255, 0, 0, 255>>
  @blue <<0, 0, 255, 255>>
  @white <<255, 255, 255, 255>>

  @tag :tmp_dir
  test "page, thumbnail and bounded file reads use the same page geometry", %{tmp_dir: dir} do
    pdf = document()
    path = Path.join(dir, "input.pdf")

    assert {:error, {:enoent, %{stage: :file, source: ^path, operation: :page_file}}} =
             Render.page_file(path, 1)

    File.write!(path, pdf)

    assert {:ok, <<137, "PNG", _::binary-size(12), 8::32, 4::32, _::binary>> = png} =
             Render.page(pdf, 1)

    assert {:ok, ^png} = Render.page_file(path, 1)
    assert {:ok, ^png} = Render.thumbnail(pdf, 1, width: 8)
    assert {:ok, <<_::binary-size(16), 200::32, 100::32, _::binary>>} = Render.thumbnail(pdf, 1)

    assert {:error, {:invalid_options, %{operation: :page}}} =
             Render.page(pdf, 1, dpi: 1, height: 2)

    assert {:error, {:page_out_of_bounds, %{operation: :thumbnail}}} = Render.thumbnail(pdf, 3)
  end

  test "pages returns one PNG binary per page in document order by default" do
    pdf = document()

    assert {:ok, [<<137, "PNG", _::binary>> = first, <<137, "PNG", _::binary>> = second]} =
             Render.pages(pdf)

    assert {:ok, ^first} = Render.page(pdf, 1)
    assert {:ok, ^second} = Render.page(pdf, 2)
  end

  test "ordered selections share a document, and a sheet leaves a transparent gutter" do
    pdf = document()
    assert {:ok, [blue, red]} = Render.pages(pdf, pages: [2, 1], dpi: 72, format: :rgba)
    assert red == %{width: 4, height: 2, data: :binary.copy(@red, 8)}
    assert blue == %{width: 4, height: 2, data: :binary.copy(@blue, 8)}

    assert {:ok, %{width: 16, height: 2, data: pixels}} =
             Render.contact_sheet(pdf,
               columns: 2,
               width: 16,
               background: :transparent,
               format: :rgba
             )

    row = :binary.copy(@red, 4) <> :binary.copy(<<0>>, 32) <> :binary.copy(@blue, 4)
    assert pixels == row <> row

    assert {:ok, %{width: 2, height: 1, data: <<10, 11, 12, 255, 255, 0, 0, 255>>}} =
             Render.page(document("1 0 0 rg 1 1 1 1 re f"), 1,
               dpi: 72,
               region: [0, 0, 2, 1],
               background: "#0a0b0c",
               format: :rgba
             )
  end

  test "region coordinates follow rotation, crop offset and UserUnit" do
    opts = %{"Rotate" => 90, "CropBox" => [1, 0, 4, 2], "UserUnit" => 2}
    pdf = document("1 0 0 rg 1 0 1 1 re f", opts)
    assert {:ok, %{width: 4, height: 6, data: data}} = Render.page(pdf, 1, dpi: 72, format: :rgba)
    assert data == :binary.copy(@red <> @red <> @white <> @white, 2) <> :binary.copy(@white, 16)

    assert {:ok, %{data: @red}} =
             Render.page(pdf, 1, region: [0, 0, 2, 2], height: 1, format: :rgba)
  end

  test "thin table rules remain visible and fractional clips include the edge pixels" do
    body = "1 0 0 rg 0.75 0 0.5 2 re f 2.75 0 0.5 2 re W n 0 0 1 rg 0 0 4 2 re f"
    assert {:ok, %{data: pixels}} = Render.page(document(body), 1, dpi: 72, format: :rgba)
    assert pixels == :binary.copy(@white <> @red <> @blue <> @blue, 2)
  end

  test "thin solid strokes snap to one device pixel in each orientation" do
    pdf = document("0.5 w 1 0 0 RG 0 1.25 m 4 1.25 l S 0 0 1 RG 2 2 m 2 0 l S")
    assert {:ok, %{data: pixels}} = Render.page(pdf, 1, dpi: 72, format: :rgba)
    assert pixels == @white <> @white <> @blue <> @white <> @red <> @red <> @blue <> @red
  end

  test "a transformed clip ends at Q and a transformed Form clips to its own box" do
    body = "q 1 0 0 1 1 0 cm 0 0 1 2 re W n 1 0 0 rg -1 0 4 2 re f Q /X Do"

    stream =
      {%{"Subtype" => {:name, "Form"}, "BBox" => [0, 0, 1, 2], "Matrix" => [1, 0, 0, 1, 2, 0]},
       "0 0 1 rg -2 0 6 2 re f"}

    assert {:ok, %{data: pixels}} =
             Render.page(document(body, %{}, stream), 1, dpi: 72, format: :rgba)

    assert pixels == :binary.copy(@white <> @red <> @blue <> @white, 2)
  end

  test "an isolated transparency group composites overlapping marks before applying opacity" do
    form = %{
      "Subtype" => {:name, "Form"},
      "BBox" => [0, 0, 4, 2],
      "Group" => %{"S" => {:name, "Transparency"}, "I" => true}
    }

    resources = %{"XObject" => %{"X" => ref(7)}, "ExtGState" => %{"Half" => %{"ca" => 0.5}}}
    stream = {form, "1 0 0 rg 0 0 3 2 re f 1 0 3 2 re f"}
    pdf = document("/Half gs /X Do", %{"Resources" => resources}, stream)

    assert {:ok, %{data: pixels}} =
             Render.page(pdf, 1, dpi: 72, format: :rgba, background: :transparent)

    assert pixels == :binary.copy(<<255, 0, 0, 128>>, 8)
  end

  test "only selected streams are painted and malformed or unsupported content fails explicitly" do
    for {body, stream, reason} <- [
          {"Q", nil, :invalid_pdf_input},
          {"/X Do", {%{"Subtype" => {:name, "PS"}}, ""}, :unsupported_pdf_feature},
          {"/X Do", {%{"Subtype" => {:name, "Form"}, "OC" => %{}}, ""}, :unsupported_pdf_feature},
          {"/OC /Draft BDC EMC", nil, :unsupported_pdf_feature},
          {"/X Do", {%{"Subtype" => {:name, "Form"}, "BBox" => [0, 0, 1, 1]}, "/X Do"},
           :invalid_pdf_input},
          {"/X Do", {%{"Subtype" => {:name, "Form"}}, ""}, :invalid_pdf_input},
          {"/X Do",
           {%{
              "Subtype" => {:name, "Form"},
              "Group" => %{"S" => {:name, "Transparency"}, "K" => true}
            }, ""}, :unsupported_pdf_feature},
          {"/X Do", {%{"Subtype" => {:name, "Form"}, "Group" => 42}, ""}, :invalid_pdf_input},
          {"unknown", nil, :unsupported_pdf_feature}
        ] do
      pdf = document(body, %{}, stream)
      assert {:ok, [_]} = Render.pages(pdf, pages: [2])

      assert {:error, {^reason, %{source: source, message: message, operation: :pages}}} =
               Render.pages(pdf)

      assert source =~ "1"
      assert message != ""
    end
  end

  test "a password authenticates the input and exporting pixels requires extraction permission" do
    assert {:ok, protected} =
             HtmlToPdf.render("Private",
               encryption: [user_password: "read", owner_password: "owner", permissions: [:print]]
             )

    assert {:error, {_, %{stage: :encryption}}} = Render.page(protected, 1)

    assert {:error, {:unsupported_pdf_feature, %{stage: :permissions}}} =
             Render.thumbnail(protected, 1, password: "read")

    assert {:ok, <<137, "PNG", _::binary>>} = Render.thumbnail(protected, 1, password: "owner")
  end

  defp document(body \\ "1 0 0 rg -4 -4 12 12 re f", opts \\ %{}, extra \\ nil) do
    page = %{"Type" => {:name, "Page"}, "Parent" => ref(2), "MediaBox" => [0, 0, 4, 2]}
    resources = if extra, do: %{"XObject" => %{"X" => ref(7)}}, else: %{}
    first = Map.merge(page, %{"Contents" => ref(5), "Resources" => resources}) |> Map.merge(opts)

    objects = [
      {1, 0, {:value, %{"Type" => {:name, "Catalog"}, "Pages" => ref(2)}}},
      {2, 0, {:value, %{"Type" => {:name, "Pages"}, "Kids" => [ref(3), ref(4)], "Count" => 2}}},
      {3, 0, {:value, first}},
      {4, 0, {:value, Map.put(page, "Contents", ref(6))}},
      {5, 0, {:stream, %{}, body}},
      {6, 0, {:stream, %{}, "0 0 1 rg -4 -4 12 12 re f"}}
    ]

    objects =
      case extra do
        nil -> objects
        {dict, data} -> objects ++ [{7, 0, {:stream, dict, data}}]
      end

    {:ok, pdf} = IncrementalWriter.write_document("%PDF-1.7\n", %{"Root" => ref(1)}, objects)
    pdf
  end

  defp ref(n), do: {:ref, {n, 0}}
end

defmodule NativeElixirPdfUtilities.RenderLimitsTest do
  use ExUnit.Case, async: false

  alias NativeElixirPdfUtilities.{Limits, Render}
  alias NativeElixirPdfUtilities.HtmlToPdf.PdfWriter

  test "preview work is admitted before rasterization" do
    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)
    {:ok, pdf} = PdfWriter.render([%{size: {20, 20}, boxes: []}])
    Limits.install(%{limits | max_raster_work: 1599})
    assert {:error, {:resource_limit_exceeded, %{message: message}}} = Render.page(pdf, 1)
    assert message =~ "max_raster_work"
  end

  test "output bytes accrue across all pages for both encodings" do
    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)
    page = %{size: {20, 20}, boxes: []}
    {:ok, pdf} = PdfWriter.render([page, page])

    for {format, bytes} <- [png: nil, rgba: 40 * 40 * 4] do
      Limits.install(limits)
      {:ok, output} = Render.page(pdf, 1, format: format)
      Limits.install(%{limits | max_output_bytes: 2 * (bytes || byte_size(output)) - 1})
      assert {:ok, ^output} = Render.page(pdf, 1, format: format)

      assert {:error, {:resource_limit_exceeded, %{message: message}}} =
               Render.pages(pdf, format: format)

      assert message =~ "max_output_bytes"
    end
  end
end
