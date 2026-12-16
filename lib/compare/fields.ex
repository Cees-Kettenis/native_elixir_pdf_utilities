defmodule NativeElixirPdfUtilities.Compare.Fields do
  @moduledoc false

  alias NativeElixirPdfUtilities.Compare.{Artwork, Geometry, Graphics, Tokens}
  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Validators.{CompareFieldValidator, FormValidator, InfoValidator}

  @doc false
  @spec changes(map(), map(), [map()], map()) ::
          {:ok, [map()], [map()]} | {:error, Diagnostics.detailed_error()}
  def changes(original, revised, pairs, opts) do
    with {:ok, forms, warnings} <- form_changes(original, revised, pairs, opts),
         {:ok, metadata} <- metadata_changes(original, revised, opts) do
      {:ok, forms ++ metadata, warnings}
    end
  end

  defp form_changes(original, revised, pairs, opts) do
    if opts.compare_forms do
      with {:ok, original_fields} <- CompareFieldValidator.fields(original, opts.compare_layout),
           {:ok, revised_fields} <- CompareFieldValidator.fields(revised, opts.compare_layout) do
        pages = Map.new(pairs, &{&1.original, &1.revised})
        before = Map.new(original_fields, &{&1.name, field_data(&1, original, opts)})
        current = Map.new(revised_fields, &{&1.name, field_data(&1, revised, opts)})
        names = Enum.sort(Enum.uniq(Map.keys(before) ++ Map.keys(current)))

        changes =
          Enum.flat_map(names, fn name ->
            left = before[name]
            right = current[name]

            cond do
              is_nil(left) or is_nil(right) or field_key(left, opts) != field_key(right, opts) ->
                [change(:form, name, left, right)]

              opts.compare_layout ->
                widget_changes(left, right, pages, name, opts.position_tolerance)

              true ->
                []
            end
          end)

        warnings =
          for {side, fields} <- [original: before, revised: current],
              {_, field} <- fields,
              widget <- field.widgets,
              widget[:appearance] == :unresolved,
              uniq: true,
              do: %{source: side, page: widget.page, reason: :widget_appearance}

        order =
          if opts.compare_layout do
            revised = widget_index(current, before, & &1)

            widget_index(before, current, &pages[&1])
            |> Enum.flat_map(fn {id, w} ->
              Enum.zip(w, Map.get(revised, id, []))
            end)
            |> Enum.group_by(fn {a, b} -> {a.page, b.page} end)
            |> Enum.sort()
            |> Enum.flat_map(fn {{a, b}, matches} ->
              Graphics.paint_order(matches, %{original: a, revised: b})
            end)
          else
            []
          end

        {:ok, changes ++ order, warnings}
      end
    else
      {:ok, [], []}
    end
  end

  defp widget_index(fields, other, mapped) do
    for {name, field} <- fields,
        w <- field.widgets,
        not w.hidden,
        reduce: %{} do
      groups ->
        # Match the appearance comparison even when a value edit was normalized away.
        appearance = appearance_key(w.appearance, field.value != get_in(other, [name, :value]))
        key = {name, mapped.(w.page), w.rect, w.export_values, appearance}
        Map.update(groups, key, [w], &[w | &1])
    end
  end

  defp field_data(field, context, opts) do
    widgets =
      Enum.map(field.widgets, fn widget ->
        page = Map.fetch!(context.comparison_sizes, widget.page)
        rotation = if Bitwise.band(widget.flags, 16) != 0, do: page.rotation, else: 0
        {:ok, _, rect} = FormValidator.rotated_frame(rotation, widget.rect)

        %{
          page: widget.page,
          rect: Geometry.rect(page, rect),
          frame_rotation: rotation,
          paint_index: widget.paint_index,
          rotation: widget.rotation,
          hidden: widget.hidden,
          appearance: appearance(widget[:appearance], opts),
          export_values: Enum.sort(List.delete(widget.states, "Off"))
        }
      end)

    location =
      case Enum.find(widgets, List.first(widgets), &(field.value in &1.export_values)) do
        nil -> %{}
        widget -> Map.take(widget, [:page, :rect])
      end

    field
    |> Map.take([:type, :value, :flags, :read_only, :choices])
    |> Map.put(:widgets, widgets)
    |> Map.merge(location)
  end

  defp appearance(prepared, opts) do
    case prepared do
      {%{pages: [source]} = context, attributes} ->
        page = Map.merge(source, %{crop_box: source.media_box, user_unit: 1})
        options = Map.merge(opts, %{mode: :visual, compare_images: true})

        with {:ok, [art]} <- Artwork.extract(context, [page], options),
             {:ok, [words]} <- Tokens.extract(context, [Map.merge(page, art)], options) do
          words = Enum.map(words, &Map.drop(&1, [:text]))
          # Include raw operators for clips and effects the page comparator cannot model.
          extra =
            if art.warnings -- [:clipped_text, :form_clip] != [] do
              for op <- List.flatten(source.contents), do: {op.operator, op.operands}
            end

          paint =
            words
            |> Enum.map(
              &Map.take(&1.style.paint, [:fill, :stroke, :fill_opacity, :stroke_opacity])
            )
            |> Enum.dedup()

          %{
            key: digest({attributes, art.images, art.vectors, words, extra}),
            paint: digest({paint, art.vectors, art.images, Enum.map(words, & &1.key)})
          }
        else
          error -> CompareFieldValidator.unavailable(error)
        end

      status ->
        status
    end
  end

  defp digest(term) do
    :crypto.hash(:sha256, :erlang.term_to_binary(term, [:deterministic]))
    |> Base.encode16(case: :lower)
  end

  defp field_key(field, opts) do
    value = if field.type == :text, do: text_key(field.value, opts), else: field.value
    exports = field.widgets |> Enum.flat_map(& &1.export_values) |> Enum.uniq() |> Enum.sort()
    {field.type, value, field.flags, field.choices, exports}
  end

  defp widget_changes(left, right, pages, name, tolerance) do
    # Match by mapped placement independently of Kids order or appearance.
    placement = &Map.drop(&1, [:appearance, :paint_index])
    before = Enum.sort_by(left.widgets, fn w -> placement.(%{w | page: pages[w.page]}) end)
    current = Enum.sort_by(right.widgets, placement)

    if length(before) != length(current) do
      [change(:layout, name, left, right)]
    else
      edits =
        Enum.zip(before, current)
        |> Enum.flat_map(fn {a, b} ->
          moved =
            Map.delete(placement.(%{a | page: pages[a.page]}), :rect) !=
              Map.delete(placement.(b), :rect) or
              Enum.any?(Enum.zip(a.rect, b.rect), fn {x, y} -> abs(x - y) > tolerance end)

          if moved or appearance_changed?(a.appearance, b.appearance, left.value != right.value),
            do: [{a, b, moved}],
            else: []
        end)

      if edits == [] do
        []
      else
        original = affected(left, Enum.map(edits, &elem(&1, 0)))
        revised = affected(right, Enum.map(edits, &elem(&1, 1)))

        if Enum.any?(edits, &elem(&1, 2)) do
          [change(:layout, name, original, revised)]
        else
          [change(:form, name, original, revised) |> Map.put(:subject, :appearance)]
        end
      end
    end
  end

  defp appearance_changed?(a, b, normalized?) do
    :unresolved not in [a, b] and appearance_key(a, normalized?) != appearance_key(b, normalized?)
  end

  defp appearance_key(appearance, normalized?) do
    if normalized? and is_map(appearance), do: appearance.paint, else: appearance
  end

  defp affected(field, [first | _] = widgets) do
    %{field | page: first.page, rect: first.rect, widgets: widgets}
  end

  defp metadata_changes(original, revised, opts) do
    if opts.ignore_metadata do
      {:ok, []}
    else
      with {:ok, left} <- InfoValidator.prepare_info(original),
           {:ok, right} <- InfoValidator.prepare_info(revised) do
        changes =
          for key <- Enum.sort(Map.keys(left)),
              text_key(left[key], opts) != text_key(right[key], opts) do
            change(:metadata, Atom.to_string(key), metadata(left[key]), metadata(right[key]))
          end

        {:ok, changes}
      end
    end
  end

  defp metadata(value), do: if(is_nil(value), do: nil, else: %{value: value})

  defp text_key(value, opts) do
    if is_binary(value), do: Tokens.key(value, opts), else: value
  end

  defp change(type, name, original, revised) do
    action =
      cond do
        is_nil(original) -> :added
        is_nil(revised) -> :removed
        type == :layout -> :moved
        true -> :modified
      end

    %{type: type, field: name, action: action, original: original, revised: revised}
  end
end
