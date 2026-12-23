defmodule NativeElixirPdfUtilities.ComparisonTokensTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.Compare.{Geometry, Tokens}
  alias NativeElixirPdfUtilities.Pdf.{IncrementalWriter, Reader}
  alias NativeElixirPdfUtilities.TestSupport.{Paths, ResourceBudget}
  alias NativeElixirPdfUtilities.Validators.{PdfValidator, TextValidator}

  @opts %{mode: :strict, ignore_case: false, ignore_whitespace: false}

  test "rotated crop coordinates and user units agree for page art and words" do
    for {rotation, width, height, expected} <- [
          {0, 320, 480, [20, 64, 40, 84]},
          {90, 480, 320, [396, 20, 416, 40]},
          {180, 320, 480, [280, 396, 300, 416]},
          {270, 480, 320, [64, 280, 84, 300]}
        ] do
      context = document("BT /F 10 Tf 30 230 Td (AA) Tj ET", %{"Rotate" => rotation})
      assert {:ok, [page]} = Geometry.pages(context)
      assert page.width == width
      assert page.height == height
      assert Geometry.rect(page, [30, 228, 40, 238]) == expected
      assert [word] = tokens(context)
      assert word.rect == expected
      assert word.style.size == 20
    end
  end

  test "invalid crop geometry returns the source page" do
    context = document("", %{"CropBox" => [0, 0, 0, 0]})
    assert {:error, {:invalid_pdf_input, diagnostic}} = Geometry.pages(context)
    assert diagnostic.message =~ "page 1"
  end

  test "splitting an operand into separate drawing commands keeps word widths and spacing" do
    single = document("BT /F 10 Tf 30 230 Td (AB B) Tj ET")
    split = document("BT /F 10 Tf 30 230 Td [(A) (B ) (B)] TJ ET")
    assert [first, space, last] = words = tokens(single)
    assert words == tokens(split)
    assert first.text == "AB"
    assert first.rect == [20, 64, 46, 84]
    assert space.text == " "
    assert space.rect == [46, 64, 51, 84]
    assert last.rect == [51, 64, 67, 84]
    assert Map.has_key?(first.style, :paint)
  end

  test "case and whitespace options retain original spelling and canonicalize Unicode" do
    opts = %{@opts | ignore_whitespace: true, ignore_case: true}
    context = document("BT /F 10 Tf 30 230 Td (AB  b) Tj ET")
    assert [%{key: "ab", text: "AB"}, %{key: "b", text: "b"}] = tokens(context, opts)
    assert Tokens.key(" A\u030A   B\n", opts) == "å b"
  end

  test "the text scan charges bytes, words, and both painted and inferred spaces" do
    context = document("BT /F 10 Tf 30 230 Td (AB  B) Tj 50 0 Td (A) Tj ET")
    assert {:ok, prepared} = TextValidator.prepare(context)
    assert {:ok, [page]} = Geometry.pages(context)

    extract = fn ->
      PdfValidator.with_reader_budget(fn ->
        Tokens.extract(prepared, [Map.put(page, :text_styles, %{})], @opts)
      end)
    end

    assert {{:ok, [_]}, 5} = ResourceBudget.measure(:max_entries, extract)
    assert {{:ok, [_]}, 6} = ResourceBudget.measure(:max_work, extract)
  end

  test "visual mode checks both the fill and stroke opacity before hiding text" do
    context = document("BT /F 10 Tf 30 230 Td (A) Tj 1 Tr (B) Tj 2 Tr (AB) Tj ET")
    assert {:ok, prepared} = TextValidator.prepare(context)
    assert {:ok, [page]} = Geometry.pages(context)

    styles = %{
      0 => %{fill_opacity: 0.0},
      1 => %{stroke_opacity: 0.0},
      2 => %{fill_opacity: 0.0, stroke_opacity: 0.5}
    }

    assert {:ok, [[%{text: "AB"}]]} =
             Tokens.extract(prepared, [Map.put(page, :text_styles, styles)], %{
               @opts
               | mode: :visual
             })
  end

  test "a single glyph mapping to two characters keeps its whole word" do
    context = document("BT /F 10 Tf 30 230 Td (CA B) Tj ET")
    assert [%{text: "fiA"}, %{text: " "}, %{text: "B"}] = tokens(context)
  end

  test "content mode reads semantic replacements while layout follows the physical ink" do
    context =
      document("BT /F 10 Tf 30 230 Td /Span << /ActualText (Alpha beta) >> BDC (AB) Tj EMC ET")

    assert [%{text: "AB"}] = tokens(context)
    options = Map.merge(@opts, %{mode: :content, compare_layout: false})
    assert Enum.map(tokens(context, options), & &1.text) == ["Alpha", " ", "beta"]
    assert [%{text: "AB"}] = tokens(context, %{options | compare_layout: true})
  end

  test "only words painted on the page carry their position in the drawing order" do
    context = document("BT /F 10 Tf 30 230 Td (AB B) Tj 50 0 Td 3 Tr (A) Tj ET")
    assert {:ok, prepared} = TextValidator.prepare(context)
    assert {:ok, [page]} = Geometry.pages(context)
    page = Map.merge(page, %{text_styles: %{}, text_paint_indices: %{0 => 4, 1 => 7}})
    assert {:ok, [tokens]} = Tokens.extract(prepared, [page], @opts)
    assert Enum.map(tokens, & &1.paint_index) == [4, nil, 4, nil, nil]
  end

  test "a new line or a large positioning gap separates words and visual mode skips hidden text" do
    context = document("BT /F 10 Tf 30 230 Td (A) Tj 20 0 Td (B) Tj -20 -12 Td 3 Tr (AB) Tj ET")
    assert Enum.map(tokens(context), & &1.text) == ["A", " ", "B", " ", "AB"]
    assert Enum.map(tokens(context, %{@opts | mode: :visual}), & &1.text) == ["A", " ", "B"]
  end

  test "words can combine multiple styles while keeping changes detectable" do
    context = document("BT /F 10 Tf 30 230 Td (A) Tj /F 12 Tf (B) Tj ET")
    assert [%{text: "AB", style: %{runs: [%{size: 20.0}, %{size: 24.0}]}}] = tokens(context)
  end

  test "zero-sized text and vertical CJK words retain their decoded text" do
    assert [%{text: "A"}, %{text: " "}, %{text: "B"}] =
             tokens(document("BT /F 0 Tf 30 230 Td (A B) Tj ET"))

    pdf = File.read!(Paths.fixture("pdf_page_content/cjk-japan1.pdf"))
    assert {:ok, context} = Reader.read_validated(pdf)
    assert {:ok, prepared} = TextValidator.prepare(context)
    assert {:ok, pages} = Geometry.pages(context)

    assert {:ok, [horizontal, vertical]} =
             Tokens.extract(prepared, Enum.map(pages, &Map.put(&1, :text_styles, %{})), @opts)

    assert Enum.map_join(horizontal, & &1.text) == "日本"
    assert Enum.map_join(vertical, & &1.text) == "日本"
    assert hd(vertical).rect == [82, 70, 102, 110]
  end

  test "out-of-range composed font size returns a geometry diagnostic" do
    scale = String.duplicate("1 0 0 1000000000 0 0 cm ", 18)
    context = document(scale <> "BT /F 10 Tf (A) Tj ET")
    assert {:ok, prepared} = TextValidator.prepare(context)
    assert {:ok, [page]} = Geometry.pages(context)

    assert {:error, {:invalid_pdf_input, %{stage: :geometry}}} =
             Tokens.extract(prepared, [Map.put(page, :text_styles, %{})], @opts)
  end

  defp tokens(context, opts \\ @opts) do
    assert {:ok, prepared} = TextValidator.prepare(context)
    assert {:ok, [page]} = Geometry.pages(context)
    assert {:ok, [tokens]} = Tokens.extract(prepared, [Map.put(page, :text_styles, %{})], opts)
    tokens
  end

  defp document(content, options \\ %{}) do
    font = %{
      "Type" => {:name, "Font"},
      "Subtype" => {:name, "TrueType"},
      "Encoding" => %{
        "BaseEncoding" => {:name, "WinAnsiEncoding"},
        "Differences" => [67, {:name, "uni00660069"}]
      },
      "FirstChar" => 32,
      "LastChar" => 67,
      "Widths" => [250 | List.duplicate(500, 33)] ++ [800, 600]
    }

    page = %{
      "Type" => {:name, "Page"},
      "Parent" => {:ref, {2, 0}},
      "MediaBox" => [10, 20, 200, 300],
      "CropBox" => [20, 30, 180, 270],
      "UserUnit" => 2,
      "Resources" => %{"Font" => %{"F" => font}},
      "Contents" => {:ref, {4, 0}}
    }

    objects = [
      {1, 0, {:value, %{"Type" => {:name, "Catalog"}, "Pages" => {:ref, {2, 0}}}}},
      {2, 0, {:value, %{"Type" => {:name, "Pages"}, "Kids" => [{:ref, {3, 0}}], "Count" => 1}}},
      {3, 0, {:value, Map.merge(page, options)}},
      {4, 0, {:stream, %{}, content}}
    ]

    assert {:ok, pdf} =
             IncrementalWriter.write_document("%PDF-1.7\n", %{"Root" => {:ref, {1, 0}}}, objects)

    assert {:ok, context} = Reader.read_validated(pdf)
    context
  end
end
