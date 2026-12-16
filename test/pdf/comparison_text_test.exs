defmodule NativeElixirPdfUtilities.ComparisonTextTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.Compare.Text

  @options %{compare_layout: true, ignore_whitespace: false, position_tolerance: 0.5}
  @content %{@options | compare_layout: false, ignore_whitespace: true}
  @one [%{original: 1, revised: 1}]

  test "locates a price replacement independently of adjacent text and whitespace" do
    old = page(1, ["Price", " ", "RM", " ", "1,250.00", " ", "each"])
    new = page(1, ["Price", " ", "RM", " ", "1,750.00", " ", "each"])

    assert [
             %{
               type: :text,
               action: :modified,
               original: %{page: 1, text: "1,250.00", rect: [40, 0, 50, 10]},
               revised: %{page: 1, text: "1,750.00", rect: [40, 0, 50, 10]}
             }
           ] = Text.changes([old], [new], @one, @options)
  end

  test "uses normalized keys while retaining original spellings and exact bounds" do
    old = page(1, ["Price", "RM", "100"])
    new = page(1, ["PRICE"])

    assert [%{action: :removed, original: %{text: "RM 100", rect: [10, 0, 30, 10]}, revised: nil}] =
             Text.changes([old], [new], @one, @content)

    assert [%{action: :added, original: nil, revised: %{text: "RM 100"}}] =
             Text.changes([new], [old], @one, @content)
  end

  test "follows text across a page break and onto an extra page" do
    old = [page(1, ["A", " ", "B", " ", "C", " ", "D"]), page(2, ["E", " ", "F"])]
    new = [page(1, ["A", " ", "B"]), page(2, ["C", " ", "X"]), page(3, ["E", " ", "F"])]
    pairs = @one ++ [%{original: 2, revised: 2}, %{original: nil, revised: 3}]

    assert [%{action: :modified, original: %{text: "D", page: 1}, revised: %{text: "X", page: 2}}] =
             Text.changes(old, new, pairs, %{@options | compare_layout: false})

    assert Enum.any?(Text.changes(old, new, pairs, @options), fn change ->
             match?(%{type: :layout, action: :moved, revised: %{page: 3}}, change)
           end)
  end

  test "skips whole-page additions, removals and moves while preserving edits on paired pages" do
    old = [page(1, ["a"]), page(2, ["b"]), page(3, ["obsolete"])]
    new = [page(1, ["b"]), page(2, ["a"]), page(3, ["extra"])]

    pairs = [
      %{original: 2, revised: 1},
      %{original: 1, revised: 2},
      %{original: 3, revised: nil},
      %{original: nil, revised: 3}
    ]

    assert Text.changes(old, new, pairs, @options) == []

    assert [%{action: :modified, original: %{text: "a"}, revised: %{text: "c"}}] =
             Text.changes(
               [hd(old)],
               [page(1, ["c"]), page(2, ["extra"])],
               @one ++ [%{original: nil, revised: 2}],
               @content
             )

    assert [%{action: :modified, original: %{text: "c"}, revised: %{text: "a"}}] =
             Text.changes(
               [page(1, ["c"]), page(2, ["extra"])],
               [hd(old)],
               @one ++ [%{original: 2, revised: nil}],
               @content
             )

    assert [%{action: :modified, original: %{text: "a"}, revised: %{text: "c"}}] =
             Text.changes(
               [hd(old)],
               [page(1, ["extra"]), page(2, ["c"])],
               [%{original: nil, revised: 1}, %{original: 1, revised: 2}],
               @content
             )
  end

  test "reports a paragraph shift once and honours coordinate tolerance" do
    old = page(1, ["a", " ", "paragraph"])
    shifted = page(1, ["a", " ", "paragraph"], 10)
    close = page(1, ["a", " ", "paragraph"], 0.5)

    assert [
             %{
               type: :layout,
               action: :moved,
               original: %{text: "a paragraph"},
               revised: %{rect: [0, 10, 30, 20]}
             }
           ] =
             Text.changes([old], [shifted], @one, @options)

    assert [] == Text.changes([old], [close], @one, @options)
    assert [] == Text.changes([old], [shifted], @one, @content)
    assert [] == Text.changes([page(1, [])], [page(1, [])], @one, @options)

    [first, space, last] = old.tokens
    inferred = %{old | tokens: [first, %{space | rect: last.rect}, last]}
    assert [] == Text.changes([old], [inferred], @one, @options)
  end

  test "an inserted page before repeated content does not shift the edit alignment" do
    words = List.duplicate("item", 300)
    old = [page(1, words)]
    new = [page(1, List.duplicate("other", 80)), page(2, List.replace_at(words, -1, "price"))]
    pairs = [%{original: nil, revised: 1}, %{original: 1, revised: 2}]

    assert [%{action: :modified, original: %{text: "item"}, revised: %{text: "price"}}] =
             Text.changes(old, new, pairs, @options)
  end

  test "accounts for reflowed words without duplicating new text on an extra page" do
    old = [page(1, ["original", "words"])]
    new = [page(1, ["original"]), page(2, ["words", "added"])]
    extra = @one ++ [%{original: nil, revised: 2}]
    fewer = @one ++ [%{original: 2, revised: nil}]

    assert [] == Text.changes(old, new, extra, @content)
    assert [] == Text.changes(new, old, fewer, @content)
  end

  test "distinguishes font size, painting and position changes" do
    old = page(1, ["large", "red", "wide"])
    [size, colour, width] = old.tokens

    new = %{
      old
      | tokens: [
          put_in(size.style.size, 16),
          put_in(colour.style.paint, :red),
          %{width | rect: [20, 0, 35, 10]}
        ]
    }

    assert [%{action: :resized}, %{action: :restyled}, %{action: :resized}] =
             Text.changes([old], [new], @one, @options)
  end

  test "aligns a long block with insertions between far-apart edits in both directions" do
    words = Enum.map(1..500, &Integer.to_string/1)
    old = page(1, words)
    new = page(1, ["start" | words] ++ ["end"])

    assert [
             %{action: :added, revised: %{text: "start"}},
             %{action: :added, revised: %{text: "end"}}
           ] =
             Text.changes([old], [new], @one, @content)

    assert [
             %{action: :removed, original: %{text: "start"}},
             %{action: :removed, original: %{text: "end"}}
           ] =
             Text.changes([new], [old], @one, @content)

    unrelated = page(1, List.duplicate("another", 300))
    assert [%{action: :modified}] = Text.changes([unrelated], [new], @one, @content)
  end

  defp page(number, words, y \\ 0) do
    tokens =
      Enum.with_index(words, fn text, index ->
        x = index * 10

        %{
          text: text,
          key: String.downcase(text),
          rect: [x, y, x + 10, y + 10],
          style: %{size: 10, paint: :black}
        }
      end)

    %{number: number, tokens: tokens}
  end
end
