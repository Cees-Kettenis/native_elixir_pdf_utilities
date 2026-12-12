defmodule NativeElixirPdfUtilities.ComparisonPagesTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.Compare.Pages

  @options %{compare_layout: true, compare_images: true, position_tolerance: 0.5}

  test "a single insertion shifts the remaining pages without moving them" do
    original = for n <- 1..100, do: "Page #{n}"
    revised = List.insert_at(original, 1, "Appendix")

    {pairs, changes} = compare(original, revised)
    assert length(pairs) == 101
    assert List.last(pairs) == %{original: 100, revised: 101, action: :matched}
    assert [%{type: :page, action: :added, original: nil, revised: %{page: 2}}] = changes
  end

  test "matches blank and repeated pages relative to surrounding anchors" do
    original = ["A", "", "B", "", "C", "B"]
    revised = ["", "A", "", "B", "", "C", "B", "B"]

    {pairs, changes} = compare(original, revised)
    assert Enum.map(pairs, & &1.original) == [nil, 1, 2, 3, 4, 5, 6, nil]
    assert Enum.map(changes, & &1.action) == [:added, :added]

    {pairs, changes} = compare(revised, original)
    assert Enum.map(pairs, & &1.revised) == [nil, 1, 2, 3, 4, 5, 6, nil]
    assert Enum.map(changes, & &1.action) == [:removed, :removed]
  end

  test "distinguishes actual moves from pages shifted by the move" do
    {pairs, changes} = compare(~w(A B C D), ~w(B C A D))
    assert Enum.map(pairs, & &1.original) == [2, 3, 1, 4]
    assert [%{action: :moved, original: %{page: 1}, revised: %{page: 3}}] = changes

    {pairs, _} = compare(~w(A B C), ~w(C B A))
    assert Enum.map(pairs, & &1.action) == [:moved, :matched, :moved]
  end

  test "uses distinctive words for edited pages, with a deterministic one-to-one assignment" do
    original = ["Order apple apple pear", "Order car bus"]
    revised = ["Order summary", "Order car pear bus 10", "Order apple 15"]
    {pairs, _} = compare(original, revised)
    assert Enum.map(pairs, & &1.original) == [nil, 2, 1]
    assert Enum.map(pairs, & &1.action) == [:added, :matched, :moved]
  end

  test "repeated headers do not link unrelated removals and additions across a stable page" do
    original = ["Report aged", "Report current"]
    revised = ["Report current", "Report forecasts"]
    {pairs, _} = compare(original, revised)
    assert Enum.map(pairs, & &1.action) == [:removed, :matched, :added]
  end

  test "fully rewritten pages stay paired between stable neighbours" do
    {pairs, changes} = compare(~w(A B C), ~w(A X C))
    assert Enum.map(pairs, & &1.original) == [1, 2, 3]
    assert changes == []
  end

  test "reflow across most of a page preserves page order" do
    {pairs, changes} = compare(["A", "B C D"], ["A B C", "D"])
    assert Enum.map(pairs, & &1.original) == [1, 2]
    assert changes == []
  end

  test "image and drawing identities distinguish pages with the same text" do
    [one, two, three] = pages(["", "", ""])
    scan = %{one | images: [%{key: :receipt}]}
    drawing = %{two | vectors: [%{key: :drawing}]}
    revised = [%{drawing | number: 1}, %{three | number: 2}, %{scan | number: 3}]
    original = [scan, drawing, three]

    pairs = Pages.match(original, revised, @options)
    assert Enum.map(pairs, & &1.original) == [2, 3, 1]

    opts = %{@options | compare_images: false, compare_layout: false}
    assert Enum.map(Pages.match(original, revised, opts), & &1.original) == [1, 2, 3]
  end

  test "a quarter turn only changes rotation, while a CropBox edit changes displayed size" do
    [first, second] = original = pages(["contract", "appendix"])

    revised = [
      %{first | rotation: 90, width: first.height, height: first.width},
      %{second | crop_box: [0, 0, 100, 195], height: 195}
    ]

    pairs = Pages.match(original, revised, @options)

    assert [
             %{action: :rotated, original: %{rotation: 0}, revised: %{rotation: 90}},
             %{action: :resized, original: %{height: 200}, revised: %{height: 195}}
           ] = Pages.changes(original, revised, pairs, @options)

    opts = %{@options | compare_layout: false}
    assert Pages.changes(original, revised, pairs, opts) == []
  end

  test "measures geometry tolerance in physical points" do
    [first, second] = pages(["first", "second"])
    original = [first, %{second | user_unit: 2, width: 200, height: 400}]
    revised = Enum.map(original, &%{&1 | media_box: [0, 0, 100, 200.5]})
    pairs = Pages.match(original, revised, @options)

    assert [%{action: :resized, original: %{page: 2}}] =
             Pages.changes(original, revised, pairs, @options)
  end

  defp compare(before, after_text) do
    left = pages(before)
    right = pages(after_text)
    pairs = Pages.match(left, right, @options)
    {pairs, Pages.changes(left, right, pairs, @options)}
  end

  defp pages(labels) do
    Enum.with_index(labels, fn label, index ->
      %{
        number: index + 1,
        tokens: label |> String.split() |> Enum.intersperse(" ") |> Enum.map(&%{key: &1}),
        images: [],
        vectors: [],
        rotation: 0,
        width: 100,
        height: 200,
        user_unit: 1,
        crop_box: [0, 0, 100, 200],
        media_box: [0, 0, 100, 200]
      }
    end)
  end
end
