defmodule NativeElixirPdfUtilities.Compare.Pages do
  @moduledoc false

  @doc false
  @spec match([map()], [map()], map()) :: [map()]
  def match(original, revised, options) do
    left = Enum.map(original, &profile(&1, options))
    right = Enum.map(revised, &profile(&1, options))
    exact = pair_by(left, right, & &1.signature, true)

    cond do
      length(exact) == min(length(left), length(right)) ->
        align(left, right, exact)

      length(left) == length(right) and reflow?(left, right) ->
        Enum.zip_with(left, right, fn old, new ->
          %{original: old.number, revised: new.number, action: :matched}
        end)

      true ->
        align_edits(left, right, exact)
    end
  end

  # A page may share more words with its new neighbour than its partner.
  # If only the breaks in a continuous text stream changed, keep page order.
  defp reflow?(left, right) do
    old = Enum.map(left, &elem(&1.content, 0))
    new = Enum.map(right, &elem(&1.content, 0))
    old != new and [] not in old and [] not in new and Enum.concat(old) == Enum.concat(new)
  end

  defp align_edits(left, right, exact) do
    # When an extra copy of a repeated page appears, match occurrences
    # between surrounding anchors first. Otherwise the first duplicate can
    # steal a later page's match and turn an insertion into a move.
    {old, new} = gaps(left, right, exact)
    copies = pair_by(old, new, &{&1.anchor, &1.signature}, false)
    pairs = exact ++ copies
    {old, new} = unmatched(old, new, copies)
    moved = pair_by(old, new, & &1.content, false)
    {old, new} = unmatched(old, new, moved)
    matches = pairs ++ moved ++ similar(left, right, old, new)

    # Within each gap, align fully rewritten pages in order. Remaining
    # pages on either side are additions or removals.
    {old, new} = gaps(left, right, matches)
    replacements = pair_by(old, new, & &1.anchor, false)
    align(left, right, matches ++ replacements)
  end

  defp profile(page, options) do
    text = for token <- page.tokens, String.trim(token.key) != "", do: token.key
    images = if options.compare_images, do: Enum.map(page.images, & &1.key), else: []
    vectors = if options.compare_layout, do: Enum.map(page.vectors, & &1.key), else: []

    geometry =
      if options.compare_layout,
        do: {page.width, page.height, page.rotation, page.crop_box, page.media_box}

    content = {text, images, vectors}
    %{number: page.number, signature: {content, geometry}, content: content}
  end

  defp pair_by(left, right, key, equal_counts?) do
    candidates = Enum.group_by(right, key, & &1.number)

    left
    |> Enum.group_by(key, & &1.number)
    |> Enum.flat_map(fn {id, old} ->
      new = Map.get(candidates, id, [])
      if equal_counts? and length(old) != length(new), do: [], else: Enum.zip(old, new)
    end)
  end

  defp unmatched(left, right, matches) do
    old = MapSet.new(matches, &elem(&1, 0))
    new = MapSet.new(matches, &elem(&1, 1))

    {Enum.reject(left, &MapSet.member?(old, &1.number)),
     Enum.reject(right, &MapSet.member?(new, &1.number))}
  end

  # Vote only with features identifying one page on each side. Shared
  # headers and templates otherwise produce quadratic numbers of candidates.
  defp similar(left, right, old_pages, new_pages) do
    old = distinctive_features(left, old_pages)
    new = distinctive_features(right, new_pages)

    votes =
      for {feature, original} <- old,
          original,
          revised = new[feature],
          do: {original, revised}

    votes
    |> Enum.frequencies()
    |> Enum.sort_by(fn {{first, second}, count} ->
      {-count, abs(first - second), first, second}
    end)
    |> Enum.reduce({[], MapSet.new(), MapSet.new()}, fn
      {{first, second} = pair, _count}, {pairs, used_left, used_right} = acc ->
        if MapSet.member?(used_left, first) or MapSet.member?(used_right, second) do
          acc
        else
          {[pair | pairs], MapSet.put(used_left, first), MapSet.put(used_right, second)}
        end
    end)
    |> elem(0)
  end

  defp distinctive_features(pages, candidates) do
    available = Map.new(candidates, &{&1.number, &1.number})

    Enum.reduce(pages, %{}, fn page, index ->
      {text, images, vectors} = page.content
      owner = available[page.number]

      for {kind, keys} <- [text: text, image: images, vector: vectors],
          key <- keys,
          reduce: index do
        index ->
          Map.update(index, {kind, key}, owner, fn number ->
            if number == owner, do: number
          end)
      end
    end)
  end

  defp gaps(left, right, matches) do
    stable = stable_pages(matches)
    old = Map.new(matches, fn {original, _revised} -> {original, original} end)
    new = Map.new(matches, fn {original, revised} -> {revised, original} end)
    {in_gaps(left, old, stable), in_gaps(right, new, stable)}
  end

  defp in_gaps(pages, matches, stable) do
    pages
    |> Enum.flat_map_reduce(0, fn page, anchor ->
      case matches[page.number] do
        nil -> {[Map.put(page, :anchor, anchor)], anchor}
        number -> {[], if(MapSet.member?(stable, number), do: number, else: anchor)}
      end
    end)
    |> elem(0)
  end

  # A longest increasing subsequence keeps as many pages in relative order
  # as possible. Each pile holds a chain ending at the lowest original page
  # for its length. An insertion can shift all page numbers without a move.
  defp stable_pages(matches) do
    {chains, size, _fixed} =
      matches
      |> Enum.sort_by(&elem(&1, 1))
      |> Enum.reduce({%{}, 0, 0}, fn {original, revised}, {chains, size, fixed} = state ->
        if original < fixed do
          state
        else
          slot = lower_bound(chains, original, 0, size)
          chains = Map.put(chains, slot, [original | Map.get(chains, slot - 1, [])])

          # Pin stationary pages, even when a reversed run admits several
          # equally long chains. A page cannot move to its own number.
          if original == revised,
            do: {chains, slot + 1, original},
            else: {chains, max(size, slot + 1), fixed}
        end
      end)

    MapSet.new(Map.get(chains, size - 1, []))
  end

  defp lower_bound(chains, number, low, high) do
    if low == high do
      low
    else
      middle = div(low + high, 2)

      if hd(chains[middle]) < number,
        do: lower_bound(chains, number, middle + 1, high),
        else: lower_bound(chains, number, low, middle)
    end
  end

  defp align(left, right, matches) do
    stable = stable_pages(matches)
    by_revised = Map.new(matches, fn {original, revised} -> {revised, original} end)
    numbers = MapSet.new(matches, &elem(&1, 0))
    removed = Enum.reject(left, &MapSet.member?(numbers, &1.number))

    {pairs, rest} =
      Enum.flat_map_reduce(right, removed, fn page, pending ->
        original = by_revised[page.number]

        cond do
          is_nil(original) ->
            {[%{action: :added, original: nil, revised: page.number}], pending}

          MapSet.member?(stable, original) ->
            {before, rest} = Enum.split_while(pending, &(&1.number < original))
            pair = %{action: :matched, original: original, revised: page.number}
            {Enum.map(before, &removal/1) ++ [pair], rest}

          true ->
            {[%{action: :moved, original: original, revised: page.number}], pending}
        end
      end)

    pairs ++ Enum.map(rest, &removal/1)
  end

  defp removal(page), do: %{action: :removed, original: page.number, revised: nil}

  @doc false
  @spec changes([map()], [map()], [map()], map()) :: [map()]
  def changes(original, revised, pairs, options) do
    left = Map.new(original, &{&1.number, geometry(&1)})
    right = Map.new(revised, &{&1.number, geometry(&1)})

    Enum.flat_map(pairs, fn pair ->
      old = left[pair.original]
      new = right[pair.revised]
      structural = if pair.action == :matched, do: [], else: [pair.action]

      geometry =
        if options.compare_layout && old && new,
          do: geometry_changes(old, new, options.position_tolerance),
          else: []

      for action <- structural ++ geometry,
          do: %{type: :page, action: action, original: old, revised: new}
    end)
  end

  defp geometry(page) do
    page
    |> Map.take([:width, :height, :rotation, :crop_box, :media_box, :user_unit])
    |> Map.put(:page, page.number)
  end

  defp geometry_changes(old, new, tolerance) do
    rotation = if old.rotation != new.rotation, do: [:rotated], else: []

    resized? =
      Enum.zip_reduce(dimensions(old), dimensions(new), false, fn a, b, changed ->
        changed or abs(a - b) > tolerance
      end)

    if resized?, do: rotation ++ [:resized], else: rotation
  end

  defp dimensions(page) do
    size =
      if page.rotation in [90, 270],
        do: [page.height, page.width],
        else: [page.width, page.height]

    size ++ Enum.map(page.crop_box ++ page.media_box, &(&1 * page.user_unit))
  end
end
