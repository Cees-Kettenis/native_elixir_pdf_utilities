defmodule NativeElixirPdfUtilities.CompareTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{
    Annotations,
    Compare,
    Forms,
    HtmlToPdf,
    Info,
    Merge,
    Text,
    Transform
  }

  alias NativeElixirPdfUtilities.Pdf.{IncrementalWriter, Reader}
  alias NativeElixirPdfUtilities.TestSupport.Paths

  test "a revised purchase order identifies the changed amount and an inserted page" do
    html = File.read!(Paths.fixture("html_to_pdf/documents/purchase_order.html"))
    original = render(html)
    amended = render(String.replace(html, "USD 114.12", "USD 119.12"))
    assert {:ok, revised} = Merge.merge([render("Terms"), amended])

    assert {:ok, report} = Compare.compare(original, revised)
    assert report.changed?
    assert report.complete?
    assert report.summary.pages_added == 1
    assert report.summary.pages_moved == 0
    assert report.summary.text_changes == 1
    assert report.summary.image_changes == 0
    assert report.summary.layout_changes == 0
    assert [_, %{original: 1, revised: 2, action: :matched}] = report.pages

    assert [%{type: :page, action: :added}, %{type: :text, action: :modified} = price] =
             report.changes

    assert %{page: 1, text: "114.12", rect: [left, top, right, bottom]} = price.original
    assert %{page: 2, text: "119.12"} = price.revised
    assert left < right and top < bottom
    refute Map.has_key?(report, :pdf)
    assert {:ok, ^report} = Compare.compare(original, revised)
  end

  test "reports equivalence across object renumbering and incremental metadata edits" do
    original = render("Purchase order")
    assert {:ok, copy} = Merge.merge([original], pdf_version: 2)
    assert {:ok, updated} = Info.put(copy, %{title: "Revised"})
    assert original != updated

    for revised <- [original, copy, updated] do
      assert {:ok, %{changed?: false, complete?: true, warnings: [], changes: []}} =
               Compare.compare(original, revised)
    end

    assert {:ok, %{changes: [%{field: "title", revised: %{value: "Revised"}}]}} =
             Compare.compare(copy, updated, ignore_metadata: false)
  end

  test "distinguishes page moves from page insertion and removal" do
    assert {:ok, original} = Merge.merge(Enum.map(["One", "Two", "Three"], &render/1))
    assert {:ok, shuffled} = Transform.pick_pages(original, [3, 1, 2])
    assert {:ok, report} = Compare.compare(original, shuffled)

    assert [%{type: :page, action: :moved, original: %{page: 3}, revised: %{page: 1}}] =
             report.changes

    assert {:ok, fewer} = Transform.pick_pages(original, [1, 3])

    assert {:ok, %{changes: [%{action: :removed, original: %{page: 2}}]}} =
             Compare.compare(original, fewer)
  end

  test "modes and overrides distinguish case, text, style and placement" do
    original = render("<p>Sample</p>")
    moved = render("<p style='margin-left: 12pt'>Sample</p>")

    assert {:ok, %{changes: [%{type: :layout, action: :moved}]}} =
             Compare.compare(original, moved)

    assert {:ok, %{changed?: false}} = Compare.compare(original, moved, mode: :content)
    assert {:ok, %{changed?: false}} = Compare.compare(original, moved, position_tolerance: 15)

    assert {:ok, %{changed?: true}} =
             Compare.compare(original, moved, mode: :content, compare_layout: true)

    assert {:ok, %{changed?: true}} = Compare.compare(original, moved, mode: :visual)

    recased = render("<p>SAMPLE</p>")
    assert {:ok, %{changed?: true}} = Compare.compare(original, recased, mode: :content)

    assert {:ok, %{changed?: false}} =
             Compare.compare(original, recased, mode: :content, ignore_case: true)
  end

  test "compares reflowed content across page breaks" do
    assert {:ok, original} = Merge.merge([render("Alpha beta"), render("gamma delta")])
    assert {:ok, revised} = Merge.merge([render("Alpha"), render("beta gamma delta")])
    assert {:ok, %{changes: []}} = Compare.compare(original, revised, mode: :content)
    assert {:ok, report} = Compare.compare(original, revised)
    assert report.summary.text_changes == 0
    assert report.summary.layout_changes > 0
  end

  test "the report and its review copy share one set of form changes" do
    original = render(~s(<input name="reference" value="ABC">))
    assert {:ok, revised} = Forms.fill(original, %{"reference" => "DEF"})
    assert {:ok, report} = Compare.compare(original, revised)

    assert [
             %{
               type: :form,
               field: "reference",
               original: %{value: "ABC"},
               revised: %{value: "DEF"}
             }
           ] =
             report.changes

    assert {:ok, %{pdf: pdf} = combined} =
             Compare.compare(original, revised, include_pdf: true, pages: :changed)

    assert Map.delete(combined, :pdf) == report
    assert {:ok, count} = Info.page_count(pdf)
    assert count >= 2
    assert {:ok, %{changes: []}} = Compare.compare(original, revised, compare_forms: false)
  end

  test "empty page selections keep a status page in standalone and embedded reviews" do
    original = render("First")
    assert {:ok, metadata} = Info.put(original, title: "Revision")
    opts = [pages: :changed, summary: false, ignore_metadata: false]

    for {revised, title, count} <- [
          {original, "Document comparison", "0 changes"},
          {metadata, "Document comparison", "1 change"},
          {render("Second"), "Side by side", "1 change"}
        ] do
      assert {:ok, standalone} = Compare.visual(original, revised, opts)

      assert {:ok, %{pdf: embedded}} =
               Compare.compare(original, revised, [include_pdf: true] ++ opts)

      for pdf <- [standalone, embedded] do
        assert {:ok, 1} = Info.page_count(pdf)
        assert {:ok, text} = Text.extract(pdf)
        assert text =~ title
        assert text =~ count
      end
    end
  end

  test "visual presentations retain selectable source text" do
    original = render("Original text")
    revised = render("Updated text")

    for format <- [:side_by_side, :tracked_changes, :overlay] do
      assert {:ok, pdf} = Compare.visual(original, revised, presentation: format, summary: false)
      assert {:ok, text} = Text.extract(pdf)
      assert text =~ "Updated"
    end
  end

  @tag :tmp_dir
  test "file comparisons use the binary contract and identify the failing path", %{tmp_dir: dir} do
    old = Path.join(dir, "original.pdf")
    new = Path.join(dir, "revised.pdf")
    original = render("Old")
    revised = render("New")
    File.write!(old, original)

    assert {:error, {:enoent, %{module: Compare, operation: :compare_files, source: ^new}}} =
             Compare.compare_files(old, new)

    File.write!(new, revised)
    assert {:ok, result} = Compare.compare(original, revised)
    assert {:ok, ^result} = Compare.compare_files(old, new)
    assert {:error, {:invalid_options, %{source: "original"}}} = Compare.compare_files(nil, new)
  end

  test "both inputs require authentication and extraction permission even for equal bytes" do
    assert {:ok, protected} =
             HtmlToPdf.render("Private",
               encryption: [owner_password: "owner", user_password: "reader", permissions: []]
             )

    assert {:error, {:encrypted_pdf, %{source: "revised"}}} =
             Compare.compare(protected, protected, original_password: "owner")

    assert {:error, {:unsupported_pdf_feature, %{source: "original", stage: :permissions}}} =
             Compare.compare(protected, protected, original_password: "reader")

    assert {:ok, %{changes: []}} =
             Compare.compare(protected, protected,
               original_password: "owner",
               revised_password: "owner"
             )
  end

  test "unsupported annotation artwork identifies the affected page and input" do
    original = render("Sign here")
    note = %{type: :highlight, rect: [33, 733, 133, 800], contents: "Check"}
    assert {:ok, revised} = Annotations.add(original, 1, note)
    assert {:ok, report} = Compare.compare(original, revised)
    refute report.complete?
    assert [%{reason: :unsupported_annotations, source: :revised, page: 1}] = report.warnings

    assert {:ok, context} = Reader.read_validated(original)
    page = hd(context.pages)
    {id, gen} = page.ref
    invalid = Map.put(page.dictionary, "Annots", [123])
    assert {:ok, malformed} = IncrementalWriter.write(context, [{id, gen, {:value, invalid}}])
    assert {:ok, %{complete?: false}} = Compare.compare(malformed, original, compare_forms: false)
  end

  test "image comparisons include nested artwork and can be disabled" do
    [blue, red] =
      for color <- ["blue", "red"] do
        svg =
          ~s(<svg xmlns="http://www.w3.org/2000/svg" width="8" height="8"><rect width="8" height="8" fill="#{color}"/></svg>)

        render(~s(<img src="data:image/svg+xml;base64,#{Base.encode64(svg)}">))
      end

    assert {:ok, %{changes: [%{type: :image, action: :modified} = change]}} =
             Compare.compare(blue, red)

    assert change.original.rect == change.revised.rect
    assert change.original.fingerprint != change.revised.fingerprint
    assert {:ok, %{changes: []}} = Compare.compare(blue, red, compare_images: false)
  end

  test "reports malformed PDF input and failed content extraction with source details" do
    assert {:error, {:invalid_pdf_input, %{operation: :compare, source: "original"}}} =
             Compare.compare(nil, nil)

    pdf = render("Test")
    assert {:ok, context} = Reader.read_validated(pdf)
    page = hd(context.pages)
    {id, gen} = page.ref
    stream = context.document.trailer["Size"]
    invalid = Map.put(page.dictionary, "Contents", {:ref, {stream, 0}})

    assert {:ok, bad} =
             IncrementalWriter.write(context, [
               {id, gen, {:value, invalid}},
               {stream, 0, {:stream, %{}, "Q"}}
             ])

    assert {:error, {:invalid_pdf_input, %{operation: :compare, source: source}}} =
             Compare.compare(pdf, bad)

    assert is_binary(source)
  end

  test "invalid options fail before parsing and never include passwords" do
    for opts <- [
          :invalid,
          [mode: :unknown],
          [mode: :strict, mode: :content],
          [ignore_case: 1],
          [compare_text: 1],
          [position_tolerance: -1],
          [original_password: {:authenticated, %{}}],
          [revised_password: :invalid],
          [presentation: :unknown],
          [pages: :unknown],
          [summary: false]
        ] do
      assert {:error,
              {:invalid_options, %{operation: :compare, module: Compare, stage: :options}}} =
               Compare.compare("", "", opts)
    end

    assert {:error, {:invalid_options, %{operation: :visual}}} =
             Compare.visual("", "", include_pdf: true)
  end

  defp render(html) do
    assert {:ok, pdf} = HtmlToPdf.render(html, page_size: :a4)
    pdf
  end
end
