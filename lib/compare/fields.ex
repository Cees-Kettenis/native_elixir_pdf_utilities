defmodule NativeElixirPdfUtilities.Compare.Fields do
  @moduledoc false

  alias NativeElixirPdfUtilities.Compare.{Geometry, Tokens}
  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Validators.{CompareFieldValidator, InfoValidator}

  @doc false
  @spec changes(map(), map(), [map()], map()) ::
          {:ok, [map()]} | {:error, Diagnostics.detailed_error()}
  def changes(original, revised, pairs, opts) do
    with {:ok, forms} <- form_changes(original, revised, pairs, opts),
         {:ok, metadata} <- metadata_changes(original, revised, opts) do
      {:ok, forms ++ metadata}
    end
  end

  defp form_changes(original, revised, pairs, opts) do
    if opts.compare_forms do
      with {:ok, original_fields} <- CompareFieldValidator.fields(original),
           {:ok, revised_fields} <- CompareFieldValidator.fields(revised) do
        pages = Map.new(pairs, &{&1.original, &1.revised})
        before = Map.new(original_fields, &{&1.name, field_data(&1, original.comparison_sizes)})
        current = Map.new(revised_fields, &{&1.name, field_data(&1, revised.comparison_sizes)})
        names = Enum.sort(Enum.uniq(Map.keys(before) ++ Map.keys(current)))

        changes =
          Enum.flat_map(names, fn name ->
            left = before[name]
            right = current[name]

            cond do
              is_nil(left) or is_nil(right) or field_key(left, opts) != field_key(right, opts) ->
                [change(:form, name, left, right)]

              opts.compare_layout and
                  moved?(left.widgets, right.widgets, pages, opts.position_tolerance) ->
                [change(:layout, name, left, right)]

              true ->
                []
            end
          end)

        {:ok, changes}
      end
    else
      {:ok, []}
    end
  end

  defp field_data(field, sizes) do
    widgets =
      Enum.map(field.widgets, fn widget ->
        %{
          page: widget.page,
          rect: Geometry.rect(Map.fetch!(sizes, widget.page), widget.rect),
          rotation: widget.rotation,
          hidden: widget.hidden,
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

  defp field_key(field, opts) do
    value = if field.type == :text, do: text_key(field.value, opts), else: field.value
    exports = field.widgets |> Enum.flat_map(& &1.export_values) |> Enum.uniq() |> Enum.sort()
    {field.type, value, field.flags, field.choices, exports}
  end

  defp moved?(original, revised, pages, tolerance) do
    # Match widgets on mapped pages, regardless of the field's Kids order.
    mapped = Enum.map(original, &%{&1 | page: pages[&1.page]})

    length(original) != length(revised) or
      Enum.zip(Enum.sort(mapped), Enum.sort(revised))
      |> Enum.any?(fn {left, right} ->
        Map.delete(left, :rect) != Map.delete(right, :rect) or
          Enum.any?(Enum.zip(left.rect, right.rect), fn {x, y} -> abs(x - y) > tolerance end)
      end)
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
