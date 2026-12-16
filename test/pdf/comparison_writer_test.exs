defmodule NativeElixirPdfUtilities.Pdf.ComparisonWriterTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{Compare, Forms, HtmlToPdf, Info, Text}
  alias NativeElixirPdfUtilities.Compare.Geometry
  alias NativeElixirPdfUtilities.HtmlToPdf.PdfWriter
  alias NativeElixirPdfUtilities.Pdf.{ComparisonWriter, Reader}
  alias NativeElixirPdfUtilities.TestSupport.PdfVisualCompare

  @options %{presentation: :side_by_side, pages: :all, summary: true, compare_forms: true}
  @pair %{action: :matched, original: 1, revised: 1}
  @change %{
    type: :text,
    action: :modified,
    original: %{text: "Old", page: 1, rect: [10, 10, 40, 30]},
    revised: %{text: "New", page: 1, rect: [10, 10, 40, 30]}
  }

  test "side by side aligns and annotates the requested pages, including one-sided changes" do
    original = source(["Old", "Second", "Third"])
    revised = source(["Second", "New", "Fourth"], 2)

    pairs = [
      %{original: 2, revised: 1, action: :matched},
      %{original: 1, revised: 2, action: :moved},
      %{original: 3, revised: nil, action: :removed},
      %{original: nil, revised: 3, action: :added}
    ]

    changes = [
      put_in(@change.revised.page, 2),
      %{
        type: :layout,
        action: :moved,
        original: %{page: 1, rect: [0, 0, 4, 4]},
        revised: %{page: 2, rect: [8, 7, 10, 9]}
      },
      %{
        type: :layout,
        action: :resized,
        original: %{page: 1, rect: [0, 0, 4, 4]},
        revised: %{page: 2, rect: [0, 0, 10, 9]}
      },
      %{type: :image, action: :added, original: nil, revised: %{page: 2, width: 12, height: 18}},
      %{
        type: :page,
        action: :resized,
        original: %{page: 1, width: 180, height: 90, rotation: 0},
        revised: %{page: 2, width: 180, height: 110, rotation: 0}
      },
      %{type: :page, action: :moved, original: %{page: 1}, revised: %{page: 2}},
      %{type: :page, action: :added, original: nil, revised: %{page: 3}},
      %{type: :page, action: :removed, original: %{page: 3}, revised: nil}
    ]

    report = %{pages: pairs, changes: changes, complete?: false, warnings: [:partial]}

    assert {:ok, result} =
             ComparisonWriter.write(original, revised, report, %{@options | pages: :changed})

    assert {:ok, %{page_count: 4, pages: [summary, first, second, third]}} =
             Text.extract_spans(result)

    assert words(summary) =~ "Partial comparison"
    assert words(summary) =~ "Left 8 pt, top 7 pt"
    assert words(summary) =~ "10 × 9 pt"
    assert words(summary) =~ "12 × 18 px"
    assert words(summary) =~ "180 × 110 pt"
    assert words(first) =~ "Old"
    assert words(first) =~ "New"
    assert words(second) =~ "Third"
    assert words(third) =~ "Fourth"
    refute words(first) =~ "Second"
    assert words(second) =~ "No matching page"
  end

  @tag :tmp_dir
  test "overlay separates removed and inserted black ink while retaining matching ink", %{
    tmp_dir: tmp
  } do
    original = paint(10)
    revised = paint(60)
    report = %{pages: [@pair], changes: [@change], complete?: true}

    assert {:ok, result} =
             ComparisonWriter.write(original, revised, report, %{
               @options
               | presentation: :overlay,
                 summary: false
             })

    [page] = PdfVisualCompare.rasterize_pdf!(result, artifact_dir: Path.join(tmp, "overlay"))
    assert pixel(page, 20, 75) == <<255, 0, 0>>
    assert pixel(page, 70, 75) == <<0, 255, 255>>
    assert pixel(page, 45, 75) == <<0, 0, 0>>
  end

  test "tracked changes show removed text in the margin and paginate long summaries" do
    original = source(["Old"])
    revised = source(["New"])

    edits = [
      %{@change | action: :removed, revised: nil},
      %{@change | action: :added, original: nil},
      %{
        type: :form,
        field: "choice",
        action: :modified,
        original: %{value: ["A", "B"]},
        revised: %{value: "東"}
      },
      %{
        type: :form,
        field: "secret",
        action: :modified,
        original: %{flags: 8192, value: "secretvalue"},
        revised: %{value: nil}
      },
      %{
        type: :text,
        action: :modified,
        original: %{text: String.duplicate("W", 60)},
        revised: %{text: "end"}
      }
      | List.duplicate(@change, 15)
    ]

    report = %{pages: [@pair], changes: edits, complete?: true}

    assert {:ok, result} =
             ComparisonWriter.write(original, revised, report, %{
               @options
               | presentation: :tracked_changes
             })

    assert {:ok, %{pages: [summary, continuation, tracked]}} = Text.extract_spans(result)
    assert words(summary) =~ "A, B"
    assert words(summary) =~ "********"
    refute words(summary) =~ "secretvalue"
    assert words(continuation) =~ "Changes continued"
    assert words(tracked) =~ "Tracked changes"
    assert words(tracked) =~ "more changes"
    assert words(tracked) =~ "Old"
    assert words(tracked) =~ "New"
  end

  test "an empty changed-page selection returns a readable single page" do
    doc = source(["Unchanged"])
    report = %{pages: [@pair], changes: [], complete?: true}

    assert {:ok, result} =
             ComparisonWriter.write(doc, doc, report, %{
               @options
               | summary: false,
                 pages: :changed
             })

    assert {:ok, 1} = Info.page_count(result)
    assert {:ok, text} = Text.extract(result)
    assert text =~ "0 changes"
  end

  test "review sheets import artwork under extraction-only permission" do
    protected = fn text, password ->
      {:ok, pdf} =
        HtmlToPdf.render(text,
          encryption: [owner_password: "owner", user_password: password, permissions: [:extract]]
        )

      pdf
    end

    assert {:ok, review} =
             Compare.visual(protected.("Budget", "first"), protected.("Estimate", "second"),
               original_password: "first",
               revised_password: "second",
               summary: false
             )

    assert {:ok, text} = Text.extract(review)
    assert text =~ "Budget"
    assert text =~ "Estimate"
  end

  test "review sheets paint static field appearances" do
    {:ok, original} = HtmlToPdf.render(~s(<input name="ship" value="Spain">))
    {:ok, revised} = Forms.fill(original, %{"ship" => "France"})
    report = %{pages: [@pair], changes: [], complete?: true}

    assert {:ok, result} =
             ComparisonWriter.write(context(original), context(revised), report, %{
               @options
               | summary: false
             })

    assert {:ok, text} = Text.extract(result)
    assert text =~ "Spain"
    assert text =~ "France"
    assert {:ok, []} = Forms.fields(result)
  end

  defp source(labels, version \\ 1) do
    pages =
      for text <- labels do
        box = %{
          type: :text,
          x: 10,
          y: 75,
          text: text,
          font: "Helvetica",
          font_size: 12,
          color: {0, 0, 0}
        }

        %{size: {100, 100}, boxes: [box]}
      end

    {:ok, pdf} = PdfWriter.render(pages, pdf_version: version)
    context(pdf)
  end

  defp paint(x) do
    boxes =
      for offset <- [x, 40] do
        %{
          type: :rect,
          x: offset,
          y: 20,
          width: 15,
          height: 10,
          fill_color: {0, 0, 0},
          stroke_color: nil,
          stroke_width: 0,
          border_radius: 0
        }
      end

    {:ok, pdf} = PdfWriter.render([%{size: {100, 100}, boxes: boxes}])
    context(pdf)
  end

  defp pixel(page, x, y) do
    index = round(64 + y * 5.39) * page.width + round(28 + x * 5.39)
    binary_part(page.pixels, index * 3, 3)
  end

  defp context(pdf) do
    {:ok, context} = Reader.read_validated(pdf)
    {:ok, pages} = Geometry.pages(context)
    Map.put(context, :comparison_sizes, Map.new(pages, &{&1.number, &1}))
  end

  defp words(page), do: Enum.map_join(page.spans, & &1.text)
end
