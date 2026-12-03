defmodule NativeElixirPdfUtilities.Validators.EmbeddedTargetValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.Validators.PdfValidator

  @doc "Finds source name-tree keys required by unchanged embedded PDFs during a merge."
  @spec required_keys(map()) :: {:ok, MapSet.t()} | {:error, Diagnostics.detailed_error()}
  def required_keys(input) do
    entries = get_in(input, [:catalog_features, :attachments]) || []
    names = for entry <- entries, entry.source_key, into: MapSet.new(), do: entry.source_key

    if MapSet.size(names) == 0 do
      {:ok, names}
    else
      # Direct Filespecs in the name tree have no object of their own.
      values =
        Stream.concat(
          Stream.map(entries, & &1.value),
          Stream.map(input.objects, &Map.get(&1, :value_override, &1.value))
        )

      try do
        {:ok,
         scan_document(input.attachment_document, values, 0, MapSet.new())
         |> MapSet.intersection(names)}
      catch
        :opaque_attachment -> {:ok, names}
        {:attachment_limit, error} -> error
      end
    end
  end

  defp scan_document(document, values, level, keys) do
    checked!(PdfValidator.validate_value_depth(level))

    {keys, streams} =
      Enum.reduce(values, {keys, MapSet.new()}, &scan_value(document, &1, level, &2))

    Enum.reduce(streams, keys, fn ref, keys ->
      bytes = checked!(Reader.decoded_stream(document, ref))
      # Accept arbitrary attachment types, including PDFs without a .pdf name.
      # A nonstandard PDF header is also a reason to keep original bindings.
      prefix = binary_part(bytes, 0, min(1024, byte_size(bytes)))

      if :binary.match(prefix, "%PDF-") == :nomatch do
        keys
      else
        context = checked!(Reader.read_validated(bytes))
        values = Stream.map(context.document.objects, fn {_id, object} -> object.value end)
        scan_document(context.document, values, level + 1, keys)
      end
    end)
  end

  # Indirect objects are enumerated once per document. Only inline containers
  # recurse here; only file specifications trigger stream decoding.
  defp scan_value(document, value, level, {keys, streams} = state) do
    PdfValidator.charge_reader_budget(:max_work, 1)

    case value do
      dict when is_map(dict) ->
        keys =
          if level > 0 and is_map_key(dict, "S") do
            case resolve!(document, dict["S"]) do
              {:name, "GoToE"} ->
                if is_nil(resolve!(document, dict["F"])),
                  do: path_keys(document, dict["T"], level, 0, keys),
                  else: keys

              {:name, "JavaScript"} ->
                throw(:opaque_attachment)

              _ ->
                keys
            end
          else
            keys
          end

        streams =
          if is_map_key(dict, "EF") do
            case resolve!(document, dict["EF"]) do
              files when is_map(files) ->
                Enum.reduce(files, streams, fn {_, ref}, acc ->
                  if is_nil(resolve!(document, ref)), do: acc, else: MapSet.put(acc, ref)
                end)

              _ ->
                streams
            end
          else
            streams
          end

        Enum.reduce(dict, {keys, streams}, fn {_, v}, acc ->
          scan_value(document, v, level, acc)
        end)

      list when is_list(list) ->
        Enum.reduce(list, state, &scan_value(document, &1, level, &2))

      _ ->
        state
    end
  end

  defp path_keys(document, entry, level, depth, keys) do
    checked!(PdfValidator.validate_value_depth(depth))

    case resolve!(document, entry) do
      target when is_map(target) ->
        case resolve!(document, target["R"]) do
          {:name, "P"} when level > 0 ->
            path_keys(document, target["T"], level - 1, depth + 1, keys)

          {:name, "C"} ->
            keys =
              case {level, resolve!(document, target["N"])} do
                {0, {kind, name}} when kind in [:string, :hex] -> MapSet.put(keys, name)
                _ -> keys
              end

            path_keys(document, target["T"], level + 1, depth + 1, keys)

          _ ->
            keys
        end

      _ ->
        keys
    end
  end

  defp resolve!(document, entry), do: checked!(PdfValidator.resolve(document, entry))

  defp checked!(result) do
    case result do
      :ok -> :ok
      {:ok, value} -> value
      {:error, {:resource_limit_exceeded, _}} = error -> throw({:attachment_limit, error})
      {:error, _} -> throw(:opaque_attachment)
    end
  end
end
