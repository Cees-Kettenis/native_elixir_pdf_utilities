defmodule NativeElixirPdfUtilities.Validators.AssemblyAttachmentValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.InfoCodec
  alias NativeElixirPdfUtilities.Validators.PdfValidator

  @doc "Reserves authored attachment names and disambiguates independent inputs before remapping their objects."
  @spec prepare([map()]) :: {:ok, [map()]} | {:error, Diagnostics.detailed_error()}
  def prepare(inputs) do
    PdfValidator.with_reader_budget(fn ->
      indexed = Enum.with_index(inputs, 1)

      with {:ok, counts} <- count_names(indexed) do
        if Enum.any?(counts, fn {_, count} -> count > 1 end) do
          used = MapSet.new(Map.keys(counts), &elem(&1, 1))

          {inputs, _} =
            Enum.map_reduce(indexed, used, fn {input, index}, used ->
              rename_input(input, index, counts, used)
            end)

          {:ok, inputs}
        else
          {:ok, inputs}
        end
      end
    end)
  end

  defp count_names(indexed) do
    Enum.reduce_while(indexed, {:ok, %{}}, fn {input, index}, {:ok, counts} ->
      names =
        for entry <- get_in(input, [:catalog_features, :attachments]) || [],
            key <- [:name, :filename],
            name = entry[key],
            do: {key, name}

      local = Enum.frequencies(names)

      case Enum.find(local, fn {_, count} -> count > 1 end) do
        {{_, name}, _} ->
          {:halt,
           Diagnostics.error(
             :document_structure,
             :unsupported_pdf_feature,
             "ambiguous embedded file #{inspect(name)} within merge input #{index}",
             source: "merge input #{index}"
           )}

        nil ->
          {:cont, {:ok, Enum.reduce(names, counts, &Map.update(&2, &1, 1, fn n -> n + 1 end))}}
      end
    end)
  end

  defp rename_input(input, index, counts, used) do
    entries = get_in(input, [:catalog_features, :attachments]) || []

    collisions =
      for entry <- entries,
          key <- [:name, :filename],
          name = entry[key],
          counts[{key, name}] > 1,
          do: name

    {changes, used} =
      collisions
      |> Enum.uniq()
      |> Enum.sort()
      |> Enum.reduce({%{}, used}, fn name, {changes, used} ->
        extension = Path.extname(name)
        stem = binary_part(name, 0, byte_size(name) - byte_size(extension))
        chosen = available_name("#{stem}_#{index}", extension, used, 1)
        {Map.put(changes, name, chosen), MapSet.put(used, chosen)}
      end)

    if map_size(changes) == 0 do
      {input, used}
    else
      {entries, {specs, keys}} =
        Enum.map_reduce(entries, {%{}, %{}}, fn entry, {specs, keys} ->
          {entry, keys} =
            if entry.key && counts[{:name, entry.name}] > 1 do
              name = Map.fetch!(changes, entry.name)
              bytes = renamed_key(entry.key, entry.name, name)
              {%{entry | name: name, key: bytes}, Map.put(keys, entry.key, bytes)}
            else
              {entry, keys}
            end

          if counts[{:filename, entry.filename}] > 1 do
            name = Map.fetch!(changes, entry.filename)
            entry = %{entry | filename: name}

            case entry.value do
              {:ref, id} -> {entry, {Map.put(specs, id, name), keys}}
              spec -> {%{entry | value: rename_spec(spec, name)}, {specs, keys}}
            end
          else
            {entry, {specs, keys}}
          end
        end)

      objects =
        Enum.map(input.objects, fn object ->
          case Map.fetch(specs, {object.obj, object.gen}) do
            {:ok, name} ->
              spec = Map.get(object, :value_override, object.value)
              Map.put(object, :value_override, rename_spec(spec, name))

            :error ->
              object
          end
        end)

      input = put_in(input.catalog_features.attachments, entries)
      {Map.merge(input, %{objects: objects, attachment_keys: keys}), used}
    end
  end

  defp available_name(base, extension, used, attempt) do
    PdfValidator.charge_reader_budget(:max_work, byte_size(base) + byte_size(extension) + 1)
    name = if attempt == 1, do: base <> extension, else: "#{base}_#{attempt}#{extension}"

    if MapSet.member?(used, name),
      do: available_name(base, extension, used, attempt + 1),
      else: name
  end

  # Name-tree keys are byte strings. Keep the author's encoding even when the
  # new name would also be representable in ASCII; readers use these keys to
  # sort the tree and to locate embedded go-to targets.
  defp renamed_key(bytes, name, replacement) do
    case bytes do
      <<0xEF, 0xBB, 0xBF, _::binary>> ->
        <<0xEF, 0xBB, 0xBF, replacement::binary>>

      <<0xFE, 0xFF, _::binary>> ->
        <<0xFE, 0xFF>> <> :unicode.characters_to_binary(replacement, :utf8, {:utf16, :big})

      _ ->
        # Each PDFDocEncoding character occupies one byte. Splice the ASCII
        # suffix into the existing key, preserving every other original byte.
        extension = Path.extname(name)

        suffix =
          binary_part(
            replacement,
            byte_size(name) - byte_size(extension),
            byte_size(replacement) - byte_size(name)
          )

        prefix_size = byte_size(bytes) - length(String.to_charlist(extension))
        <<prefix::binary-size(^prefix_size), tail::binary>> = bytes
        prefix <> suffix <> tail
    end
  end

  defp rename_spec(spec, name) do
    Map.merge(spec, %{"F" => {:hex, name}, "UF" => InfoCodec.encode_text(name)})
  end
end
