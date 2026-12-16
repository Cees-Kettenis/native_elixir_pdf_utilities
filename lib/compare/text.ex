defmodule NativeElixirPdfUtilities.Compare.Text do
  @moduledoc false

  # Keep the quadratic edit search local even when both documents are unrelated.
  @edit_window 128

  @doc false
  @spec changes([map()], [map()], [map()], map()) :: [map()]
  def changes(original, revised, pairs, opts) do
    left = Map.new(original, &{&1.number, &1.tokens})
    right = Map.new(revised, &{&1.number, &1.tokens})

    # An unchanged page anchors the alignment. Between anchors, text can flow
    # over any number of page boundaries, including newly inserted pages.
    pairs
    |> Enum.chunk_by(fn pair ->
      if pair.original && pair.revised &&
           Enum.map(left[pair.original], & &1.key) == Enum.map(right[pair.revised], & &1.key),
         do: pair.original
    end)
    |> Enum.flat_map(fn group ->
      {paired, unpaired} = Enum.split_with(group, &(&1.original && &1.revised))

      if paired != [] do
        group = if unpaired == [], do: group, else: reflow(group, paired, left, right)
        before = stream(group, left, :original, :revised, opts)
        revised = stream(group, right, :revised, :original, opts)
        compare(before, revised, opts)
      else
        []
      end
    end)
  end

  # Whole added or deleted pages already have a page change. Include them in
  # alignment only if they can account for words missing from the paired pages.
  defp reflow(group, paired, left, right) do
    balance =
      for pair <- paired,
          {tokens, weight} <- [{left[pair.original], 1}, {right[pair.revised], -1}],
          token <- tokens,
          String.trim(token.key) != "",
          reduce: %{} do
        counts -> Map.update(counts, token.key, weight, &(&1 + weight))
      end

    Enum.filter(group, fn pair ->
      cond do
        is_nil(pair.original) ->
          Enum.any?(right[pair.revised], &(Map.get(balance, &1.key, 0) > 0))

        is_nil(pair.revised) ->
          Enum.any?(left[pair.original], &(Map.get(balance, &1.key, 0) < 0))

        true ->
          true
      end
    end)
  end

  defp stream(group, pages, side, other, opts) do
    separator = if opts.ignore_whitespace, do: [], else: [%{key: " ", page: nil}]

    group
    |> Enum.flat_map(fn pair ->
      case Map.get(pages, pair[side], []) do
        [] -> []
        tokens -> [Enum.map(tokens, &Map.merge(&1, %{page: pair[side], partner: pair[other]}))]
      end
    end)
    |> Enum.intersperse(separator)
    |> Enum.concat()
  end

  defp compare(before, revised, opts) do
    script = edits(Enum.map(before, & &1.key), Enum.map(revised, & &1.key))

    {changes, _} =
      script
      |> Enum.chunk_by(fn {operation, _} -> operation == :eq end)
      |> Enum.flat_map_reduce({before, revised}, fn group, {left, right} ->
        removed = for {op, count} <- group, op != :ins, do: count
        added = for {op, count} <- group, op != :del, do: count
        {old, left} = Enum.split(left, Enum.sum(removed))
        {new, right} = Enum.split(right, Enum.sum(added))

        changes =
          case hd(group) do
            {:eq, _} -> layout(old, new, opts)
            _ -> text_edits(old, new, opts)
          end

        {changes, {left, right}}
      end)

    changes
  end

  defp edits(left, right) do
    prefix = common_length(left, right, 0)
    a = left |> Enum.drop(prefix) |> Enum.reverse()
    b = right |> Enum.drop(prefix) |> Enum.reverse()
    suffix = common_length(a, b, 0)
    a = a |> Enum.drop(suffix) |> Enum.reverse()
    b = b |> Enum.drop(suffix) |> Enum.reverse()

    middle =
      cond do
        a == [] ->
          [ins: length(b)]

        b == [] ->
          [del: length(a)]

        length(a) + length(b) <= @edit_window ->
          Enum.map(List.myers_difference(a, b), fn {op, keys} -> {op, length(keys)} end)

        true ->
          {i, j} = split_point(a, b)
          {a1, a2} = Enum.split(a, i)
          {b1, b2} = Enum.split(b, j)
          edits(a1, b1) ++ edits(a2, b2)
      end

    Enum.reject([{:eq, prefix} | middle] ++ [eq: suffix], fn {_, length} -> length == 0 end)
  end

  defp common_length(left, right, n) do
    case {left, right} do
      {[key | a], [key | b]} -> common_length(a, b, n + 1)
      _ -> n
    end
  end

  # Split the longer stream in half and look for the same phrase in the other
  # stream. Choosing the nearest occurrence keeps repeated headings in order.
  defp split_point(a, b) do
    if length(a) < length(b) do
      {j, i} = split_point(b, a)
      {i, j}
    else
      i = div(length(a), 2)
      j = div(length(b), 2)
      phrase = Enum.slice(a, i, 3)

      match =
        b
        |> Enum.chunk_every(3, 1, :discard)
        |> Enum.with_index()
        |> Enum.filter(fn {keys, _} -> keys == phrase end)
        |> Enum.min_by(fn {_, index} -> abs(index - j) end, fn -> {nil, j} end)

      {i, elem(match, 1)}
    end
  end

  defp text_edits(old, new, opts) do
    separator = if opts.ignore_whitespace, do: " ", else: ""
    before = locations(old, separator)
    revised = locations(new, separator)
    count = max(length(before), length(revised))

    Enum.zip(
      before ++ List.duplicate(nil, count - length(before)),
      revised ++ List.duplicate(nil, count - length(revised))
    )
    |> Enum.flat_map(fn {a, b} ->
      cond do
        is_nil(a && a.partner) and is_nil(b && b.partner) -> []
        is_nil(a) -> [change(:text, :added, nil, b)]
        is_nil(b) -> [change(:text, :removed, a, nil)]
        true -> [change(:text, :modified, a, b)]
      end
    end)
  end

  defp locations(tokens, separator) do
    pages =
      tokens
      |> Enum.reject(&is_nil(&1.page))
      |> Enum.chunk_by(& &1.page)
      |> Enum.map(&location(&1, separator))

    # Prefer the actual counterpart if a page insertion borders a replacement.
    # Keep an unpaired destination when an edit flowed onto a new page.
    case Enum.reject(pages, &is_nil(&1.partner)) do
      [] -> pages
      paired -> paired
    end
  end

  defp location([first | _] = tokens, separator) do
    rect =
      Enum.reduce(tokens, first.rect, fn %{rect: [l, t, r, b]}, [x0, y0, x1, y1] ->
        [min(x0, l), min(y0, t), max(x1, r), max(y1, b)]
      end)

    %{
      page: first.page,
      partner: first.partner,
      rect: rect,
      style: first.style,
      text: Enum.map_join(tokens, separator, & &1.text)
    }
  end

  defp layout(old, new, opts) do
    if opts.compare_layout do
      Enum.zip(old, new)
      |> Enum.reject(fn {a, b} ->
        is_nil(a.page) or is_nil(b.page) or String.trim(a.key) == ""
      end)
      |> Enum.chunk_by(fn {a, b} ->
        {a.page, b.page, layout_action(a, b, opts.position_tolerance)}
      end)
      |> Enum.flat_map(fn [{a, b} | _] = group ->
        case layout_action(a, b, opts.position_tolerance) do
          nil ->
            []

          action ->
            {left, right} = Enum.unzip(group)
            [change(:layout, action, location(left, " "), location(right, " "))]
        end
      end)
    else
      []
    end
  end

  defp layout_action(a, b, tolerance) do
    [x, y, right, bottom] = a.rect
    [u, v, other_right, other_bottom] = b.rect

    cond do
      a.style.size != b.style.size -> :resized
      a.style != b.style -> :restyled
      a.partner != b.page or abs(x - u) > tolerance or abs(y - v) > tolerance -> :moved
      abs(right - other_right) > tolerance or abs(bottom - other_bottom) > tolerance -> :resized
      true -> nil
    end
  end

  defp change(type, action, before, revised) do
    %{
      type: type,
      action: action,
      original: before && Map.delete(before, :partner),
      revised: revised && Map.delete(revised, :partner)
    }
  end
end
