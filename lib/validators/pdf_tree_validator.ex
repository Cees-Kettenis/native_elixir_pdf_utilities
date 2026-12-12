defmodule NativeElixirPdfUtilities.Validators.PdfTreeValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.{Diagnostics, Limits}
  alias NativeElixirPdfUtilities.Validators.{PdfValidator, ResourceBudgetValidator}

  @doc false
  @spec entries(PdfValidator.document(), PdfValidator.value(), binary()) ::
          {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def entries(document, root, key) do
    if is_nil(root) do
      {:ok, %{}}
    else
      with {:ok, {entries, _seen}} <- walk(document, [root], key, 0, {%{}, %{}}),
           do: {:ok, entries}
    end
  end

  defp walk(document, nodes, key, depth, state) do
    Enum.reduce_while(nodes, {:ok, state}, fn node, {:ok, {entries, seen}} ->
      with :ok <- ResourceBudgetValidator.reserve(:max_work, 1, :tree),
           :ok <- check_node(node, seen, depth, key),
           {:ok, dictionary} <- PdfValidator.dictionary(document, node),
           {:ok, pairs} <- PdfValidator.optional_entry(document, dictionary, key, []),
           {:ok, kids} <- PdfValidator.optional_entry(document, dictionary, "Kids", []),
           true <- is_list(kids) and (kids == [] or pairs == []),
           {:ok, entries} <- pairs(pairs, key, entries),
           seen = remember(node, seen),
           {:ok, state} <- walk(document, kids, key, depth + 1, {entries, seen}) do
        {:cont, {:ok, state}}
      else
        false -> {:halt, invalid(key)}
        error -> {:halt, error}
      end
    end)
  end

  defp check_node(node, seen, depth, key) do
    cond do
      depth > Limits.get(:max_depth) or map_size(seen) >= Limits.get(:max_entries) ->
        limit(key)

      Map.has_key?(seen, node) ->
        invalid(key)

      true ->
        :ok
    end
  end

  defp remember(node, seen) do
    if match?({:ref, _}, node), do: Map.put(seen, node, true), else: seen
  end

  defp pairs(values, key, entries) do
    case values do
      [] ->
        {:ok, entries}

      [raw, value | rest] ->
        with :ok <- ResourceBudgetValidator.reserve(:max_work, 1, :tree),
             {:ok, index} <- index(raw, key),
             false <- Map.has_key?(entries, index),
             true <- map_size(entries) < Limits.get(:max_entries) do
          pairs(rest, key, Map.put(entries, index, value))
        else
          true -> invalid(key)
          false -> limit(key)
          error -> error
        end

      _ ->
        invalid(key)
    end
  end

  defp index(value, key) do
    case {value, key} do
      {number, "Nums"} when is_integer(number) and number >= 0 -> {:ok, number}
      {{kind, bytes}, "Names"} when kind in [:string, :hex] -> {:ok, bytes}
      _ -> invalid(key)
    end
  end

  defp invalid(key) do
    Diagnostics.error(
      :document_structure,
      :invalid_pdf_input,
      "invalid or repeated /#{key} tree entry"
    )
  end

  defp limit(key) do
    Diagnostics.error(
      :document_structure,
      :resource_limit_exceeded,
      "/#{key} tree exceeds traversal limits"
    )
  end
end
