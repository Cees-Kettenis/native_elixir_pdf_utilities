defmodule NativeElixirPdfUtilities.Validators.AssemblyAttachmentValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.InfoCodec

  alias NativeElixirPdfUtilities.Validators.{
    EmbeddedTargetValidator,
    PdfValidator,
    PdfVersionValidator
  }

  @doc "Reserves authored attachment names and disambiguates independent inputs before remapping their objects."
  @spec prepare([map()], PdfVersionValidator.target()) ::
          {:ok, [map()]} | {:error, Diagnostics.detailed_error()}
  def prepare(inputs, target) do
    PdfValidator.with_reader_budget(fn ->
      indexed = Enum.with_index(inputs, 1)

      with {:ok, counts} <- count_names(indexed) do
        inputs =
          if Enum.any?(counts, fn {_, count} -> count > 1 end) do
            used = MapSet.new(Map.keys(counts), &elem(&1, 1))

            {inputs, _} =
              Enum.map_reduce(indexed, used, fn {input, index}, used ->
                rename_input(input, index, counts, used)
              end)

            inputs
          else
            inputs
          end

        plan_keys(inputs, target)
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
      {entries, specs} =
        Enum.map_reduce(entries, %{}, fn entry, specs ->
          entry =
            if entry.key && counts[{:name, entry.name}] > 1 do
              name = Map.fetch!(changes, entry.name)
              bytes = renamed_key(entry.key, entry.name, name)
              %{entry | name: name, key: bytes}
            else
              entry
            end

          if counts[{:filename, entry.filename}] > 1 do
            name = Map.fetch!(changes, entry.filename)
            entry = %{entry | filename: name}

            case entry.value do
              {:ref, id} -> {entry, Map.put(specs, id, name)}
              spec -> {%{entry | value: rename_spec(spec, name)}, specs}
            end
          else
            {entry, specs}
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
      {%{input | objects: objects}, used}
    end
  end

  # Name-tree keys are independent of file-specification filenames. A child
  # PDF can refer to an exact key in its parent even though its bytes are opaque
  # to the writer. Preserve those bindings before choosing an interoperable order.
  defp plan_keys(inputs, target) do
    entries =
      for {input, index} <- Enum.with_index(inputs),
          entry <- get_in(input, [:catalog_features, :attachments]) || [],
          entry.key,
          do: {index, entry}

    names = Enum.map(entries, fn {_, entry} -> {entry.name, entry.key} end)

    if length(inputs) == 1 or
         (Enum.all?(entries, fn {_, e} -> e.key == e.source_key end) and ordered?(names)) do
      {:ok, inputs}
    else
      with {:ok, fixed} <- fixed_keys(inputs),
           {:ok, planned} <- compatible_keys(entries, fixed, target) do
        {:ok,
         Enum.with_index(inputs)
         |> Enum.map(fn {input, index} ->
           case get_in(input, [:catalog_features, :attachments]) do
             entries when is_list(entries) ->
               {entries, changes} =
                 Enum.map_reduce(entries, %{}, fn entry, changes ->
                   case Map.fetch(planned, {index, entry.source_key}) do
                     {:ok, {name, key}} ->
                       changes =
                         if key == entry.source_key,
                           do: changes,
                           else: Map.put(changes, entry.source_key, key)

                       {%{entry | name: name, key: key}, changes}

                     :error ->
                       {entry, changes}
                   end
                 end)

               input
               |> put_in([:catalog_features, :attachments], entries)
               |> Map.put(:attachment_keys, changes)

             nil ->
               input
           end
         end)}
      end
    end
  end

  defp fixed_keys(inputs) do
    inputs
    |> Enum.with_index()
    |> Enum.reduce_while({:ok, MapSet.new()}, fn {input, index}, {:ok, fixed} ->
      case EmbeddedTargetValidator.required_keys(input) do
        {:ok, keys} -> {:cont, {:ok, Enum.reduce(keys, fixed, &MapSet.put(&2, {index, &1}))}}
        error -> {:halt, error}
      end
    end)
  end

  defp compatible_keys(entries, fixed, target) do
    rows =
      Enum.map(entries, fn {index, entry} ->
        id = {index, entry.source_key}

        if MapSet.member?(fixed, id) do
          {:ok, name} = InfoCodec.decode_text(entry.source_key)
          {id, name, entry.source_key}
        else
          {id, entry.name, entry.key}
        end
      end)

    names = Enum.map(rows, fn {_id, name, key} -> {name, key} end)

    cond do
      length(Enum.uniq_by(names, &elem(&1, 0))) != length(names) ->
        unsupported(
          "embedded PDFs require the same original attachment lookup key from different merge inputs"
        )

      ordered?(names) ->
        {:ok, Map.new(rows, fn {id, name, key} -> {id, {name, key}} end)}

      true ->
        # In decoded-name order, choose the smallest available byte string
        # above the previous key. This leaves every feasible choice open for
        # later entries, including exact keys needed by embedded PDFs.
        rows
        |> Enum.sort_by(&elem(&1, 1))
        |> Enum.reduce_while({:ok, %{}, nil}, fn {id, name, key}, {:ok, planned, previous} ->
          choices =
            if MapSet.member?(fixed, id) do
              [key]
            else
              utf16 = <<0xFE, 0xFF>> <> :unicode.characters_to_binary(name, :utf8, {:utf16, :big})

              [
                key,
                elem(InfoCodec.encode_text(name, target), 1),
                elem(InfoCodec.encode_text(name), 1),
                utf16
              ]
            end

          case choices |> Enum.sort() |> Enum.find(&(previous == nil or &1 > previous)) do
            nil ->
              {:halt,
               unsupported(
                 "cannot order attachment lookup keys compatibly while preserving embedded PDF links"
               )}

            next ->
              {:cont, {:ok, Map.put(planned, id, {name, next}), next}}
          end
        end)
        |> case do
          {:ok, planned, _last} -> {:ok, planned}
          error -> error
        end
    end
  end

  defp ordered?(names) do
    keys = names |> Enum.sort() |> Enum.map(&elem(&1, 1))
    keys == Enum.sort(keys)
  end

  defp unsupported(message),
    do: Diagnostics.error(:document_structure, :unsupported_pdf_feature, message)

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
