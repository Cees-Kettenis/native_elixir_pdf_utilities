defmodule NativeElixirPdfUtilities.Compare.GraphicsTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.Compare
  alias NativeElixirPdfUtilities.Compare.Graphics
  alias NativeElixirPdfUtilities.Pdf.IncrementalWriter

  @opts %{position_tolerance: 0.5, compare_images: true, compare_layout: true}
  @pair %{original: 1, revised: 2, action: :moved}
  @logo %{
    key: <<255>>,
    rect: [10, 20, 40, 45],
    width: 60,
    height: 50,
    encoded?: false,
    paint_index: 0
  }
  @line %{key: <<7>>, rect: [15, 0, 15, 20], paint: "S", paint_index: 1}

  test "replacements retain the artwork's location, properties and printable fingerprints" do
    replacement = %{@logo | key: <<11>>, rect: [10.5, 20, 40.5, 45], encoded?: true}

    assert [
             %{
               type: :image,
               action: :modified,
               original: %{page: 1, rect: [10, 20, 40, 45], fingerprint: "ff", encoded?: false},
               revised: %{page: 2, width: 60, height: 50, fingerprint: "0b", encoded?: true}
             }
           ] = changes([@logo], [replacement])
  end

  test "an unchanged duplicate is reserved before matching moved or resized copies" do
    fixed = %{@logo | rect: [45, 20, 75, 45]}
    moved = %{@logo | rect: [100, 20, 130, 45]}
    resized = %{@logo | rect: [10, 20, 41, 45]}

    assert [
             %{
               type: :layout,
               subject: :image,
               action: :moved,
               original: %{rect: [10, 20, 40, 45]},
               revised: %{rect: [100, 20, 130, 45]}
             }
           ] = changes([fixed, @logo, fixed], [moved, fixed, fixed])

    assert [%{action: :resized}] = changes([fixed, moved, @logo], [fixed, resized, moved])
    assert changes([fixed, @logo], [@logo, fixed]) == []
    assert changes([fixed, @logo], [fixed, @logo]) == []
    assert [%{action: :removed, revised: nil}] = changes([fixed, fixed], [fixed])
    assert [%{action: :added, original: nil}] = changes([fixed], [fixed, fixed])
  end

  test "tolerance compares position and size in points and accepts changes at the boundary" do
    adjusted = %{@logo | rect: [10, 19.5, 40, 45]}
    assert [] = changes([@logo], [adjusted])

    assert [%{action: :resized}] =
             changes([@logo], [adjusted], %{@opts | position_tolerance: 0.49})

    assert [%{action: :moved}] = changes([@logo], [%{@logo | rect: [10, 19, 40, 44]}])
  end

  test "reports distinct additions and removals when both content and location differ" do
    other = %{@logo | key: <<42>>, rect: [100, 120, 240, 210]}

    assert [
             %{type: :image, action: :removed, original: %{page: 1}, revised: nil},
             %{type: :image, action: :added, original: nil, revised: %{page: 2}}
           ] = changes([@logo], [other])
  end

  test "vector paint and geometry are layout changes, independent of image comparison" do
    revised_line = %{@line | key: <<22>>, paint: "f"}
    before = [%{number: 1, images: [@logo], vectors: [@line]}]
    revised = [%{number: 2, images: [], vectors: [revised_line]}]

    assert [
             %{
               type: :layout,
               subject: :vector,
               action: :modified,
               original: %{paint: "S"},
               revised: %{paint: "f"}
             }
           ] = Graphics.changes(before, revised, [@pair], %{@opts | compare_images: false})

    assert [%{type: :image, action: :removed}] =
             Graphics.changes(before, revised, [@pair], %{@opts | compare_layout: false})

    assert [] =
             changes([@logo], [%{@logo | rect: [0, 0, 50, 50]}], %{@opts | compare_layout: false})
  end

  test "page changes already cover all artwork on inserted and deleted pages" do
    pairs = [
      %{original: nil, revised: 2, action: :added},
      %{original: 1, revised: nil, action: :removed}
    ]

    assert [] =
             Graphics.changes(
               [%{number: 1, images: [@logo], vectors: []}],
               [%{number: 2, images: [], vectors: [@line]}],
               pairs,
               @opts
             )
  end

  test "reversing the order of overlapping artwork flags only the affected region" do
    fill = %{@line | rect: [30, 0, 60, 50], paint: "f"}
    original = %{number: 1, images: [@logo], vectors: [fill]}

    revised = %{
      number: 2,
      images: [%{@logo | paint_index: 1}],
      vectors: [%{fill | paint_index: 0}]
    }

    assert [
             %{
               subject: :paint_order,
               type: :layout,
               action: :modified,
               original: %{page: 1, rect: [30, 20, 40, 45]},
               revised: %{page: 2, rect: [30, 20, 40, 45]}
             }
           ] = Graphics.changes([original], [revised], [@pair], @opts)

    assert [] = Graphics.changes([original], [revised], [@pair], %{@opts | compare_images: false})
    assert [] = Graphics.changes([original], [revised], [@pair], %{@opts | compare_layout: false})
  end

  test "moving a disjoint or touching image behind another does not affect the page" do
    for left <- [40, 50] do
      other = %{@logo | key: <<61>>, rect: [left, 20, 80, 45], paint_index: 1}
      assert [] = changes([@logo, other], [%{other | paint_index: 0}, %{@logo | paint_index: 1}])
    end
  end

  test "repainting a white rectangle over previously visible text changes the layout" do
    text = "BT /F 12 Tf 10 40 Td (Total due) Tj ET\n"
    cover = "q 1 g 0 30 95 30 re f Q\n"
    visible = document(cover <> text)
    hidden = document(text <> cover)

    for {original, revised} <- [{visible, hidden}, {hidden, visible}] do
      assert {:ok, %{changes: [%{type: :layout, subject: :paint_order}]}} =
               Compare.compare(original, revised)

      assert {:ok, %{changes: []}} = Compare.compare(original, revised, mode: :content)
    end

    split = document("BT /F 12 Tf 10 40 Td [(Total ) (due)] TJ ET\n" <> cover)
    assert {:ok, %{changes: []}} = Compare.compare(hidden, split)

    extra = document("BT /F 12 Tf 10 80 Td (Bill) Tj ET\n" <> text <> cover)
    assert {:ok, %{summary: %{layout_changes: 0}}} = Compare.compare(hidden, extra)
  end

  defp document(content) do
    font = %{"Subtype" => {:name, "Type1"}, "BaseFont" => {:name, "Helvetica"}}

    page = %{
      "Type" => {:name, "Page"},
      "Parent" => {:ref, {2, 0}},
      "MediaBox" => [0, 0, 100, 100],
      "Resources" => %{"Font" => %{"F" => font}},
      "Contents" => {:ref, {4, 0}}
    }

    catalog = %{"Type" => {:name, "Catalog"}, "Pages" => {:ref, {2, 0}}}
    pages = %{"Type" => {:name, "Pages"}, "Kids" => [{:ref, {3, 0}}], "Count" => 1}

    assert {:ok, pdf} =
             IncrementalWriter.write_document("%PDF-1.7\n", %{"Root" => {:ref, {1, 0}}}, [
               {1, 0, {:value, catalog}},
               {2, 0, {:value, pages}},
               {3, 0, {:value, page}},
               {4, 0, {:stream, %{}, content}}
             ])

    pdf
  end

  defp changes(original, revised, options \\ @opts) do
    Graphics.changes(
      [%{number: 1, images: original, vectors: []}],
      [%{number: 2, images: revised, vectors: []}],
      [@pair],
      options
    )
  end
end
