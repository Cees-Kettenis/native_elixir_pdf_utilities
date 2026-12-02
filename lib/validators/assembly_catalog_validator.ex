defmodule NativeElixirPdfUtilities.Validators.AssemblyCatalogValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.{InfoCodec, ObjectMapping}

  alias NativeElixirPdfUtilities.Validators.{
    AssemblyFormValidator,
    AssociatedFileValidator,
    InfoValidator,
    OutlineValidator,
    PdfTreeValidator,
    PdfValidator,
    PdfVersionValidator,
    TaggedStructureValidator
  }

  @keys ~w(AF PageLabels Dests Names Metadata ViewerPreferences Lang AcroForm StructTreeRoot MarkInfo OpenAction)

  @doc false
  @spec relevant?(PdfValidator.context()) :: boolean()
  def relevant?(context) do
    Enum.any?(@keys, &Map.has_key?(context.catalog, &1)) or
      Map.has_key?(context.document.trailer, "Info") or
      Enum.any?(context.pages, &is_map_key(&1.dictionary, "AF"))
  end

  @doc false
  @spec prepare(map(), list(), PdfVersionValidator.target(), keyword()) ::
          {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def prepare(source, pages, target, opts) do
    document = source.document
    catalog = source.catalog

    with {:ok, {info, metadata, preferences}} <- document_metadata(source, pages, target, opts),
         {:ok, labels} <- labels(document, catalog["PageLabels"], pages),
         {:ok, destinations} <- destinations(document, catalog, pages),
         {:ok, associated_files} <-
           AssociatedFileValidator.retained(document, catalog, target, "document", opts),
         {:ok, page_files} <- page_associations(document, pages, target, opts),
         {:ok, attachments} <-
           attachments(
             document,
             catalog,
             (associated_files || []) ++ page_files,
             source.declaration.version,
             target,
             opts
           ) do
      {:ok,
       %{
         info: info,
         metadata: metadata,
         preferences: preferences,
         labels: labels,
         destinations: destinations,
         attachments: attachments,
         associated_files: associated_files,
         language: catalog["Lang"]
       }}
    end
  end

  defp page_associations(document, pages, target, opts) do
    with {:ok, groups} <-
           reduce_pairs(pages, [], fn
             {_, number, %{"AF" => _} = page}, groups ->
               with {:ok, refs} <-
                      AssociatedFileValidator.retained(
                        document,
                        page,
                        target,
                        "page #{number}",
                        opts
                      ),
                    do: {:ok, [refs || [] | groups]}

             _, groups ->
               {:ok, groups}
           end),
         do: {:ok, List.flatten(groups)}
  end

  defp document_metadata(source, pages, target, opts) do
    if Keyword.get(opts, :earlier_metadata, false) do
      {:ok, {nil, nil, nil}}
    else
      document = source.document
      catalog = source.catalog

      with {:ok, info} <- dictionary(document, document.trailer["Info"]),
           {:ok, metadata} <- metadata(document, catalog["Metadata"]),
           {:ok, preferences} <- viewer_preferences(document, catalog["ViewerPreferences"]),
           {:ok, preferences} <- print_range(document, preferences, pages),
           {:ok, info} <- checked_info(document, info, source.declaration.version, target, opts) do
        {:ok, {info, metadata, preferences}}
      end
    end
  end

  defp viewer_preferences(document, entry) do
    with {:ok, preferences} <- dictionary(document, entry) do
      if is_nil(preferences) do
        {:ok, nil}
      else
        reduce_pairs(~w(Enforce NonFullScreenPageMode), preferences, fn key, acc ->
          with {:ok, value} <- PdfValidator.resolve(document, acc[key], missing_reference: :null) do
            {:ok, put(Map.delete(acc, key), key, value)}
          end
        end)
      end
    end
  end

  @doc false
  @spec references(map()) :: [PdfValidator.ref()]
  def references(features) do
    # Map keys identify navigation and attachment names. Values carry references.
    ObjectMapping.references(features)
  end

  @doc false
  @spec has_info?([map()]) :: boolean()
  def has_info?(inputs) do
    case Enum.find(Enum.with_index(inputs, 1), &metadata_owner?/1) do
      {input, _index} -> feature(input, :info) != nil
      nil -> false
    end
  end

  @doc false
  @spec combine([map()], PdfVersionValidator.target(), keyword()) ::
          {:ok, {map(), map() | nil}} | {:error, Diagnostics.detailed_error()}
  def combine(inputs, target, opts) do
    indexed = Enum.with_index(inputs, 1)
    owner = Enum.find(indexed, &metadata_owner?/1)

    preferences =
      owner || Enum.find(indexed, fn {input, _} -> feature(input, :preferences) != nil end)

    {info, metadata} = owner_metadata(owner)

    preferences = output_preferences(preferences, inputs)

    with :ok <- validate_preferences(preferences, target, opts),
         {:ok, tagging} <- TaggedStructureValidator.combine(indexed, owner, target, opts),
         {:ok, attachments} <- combine_attachments(indexed),
         {:ok, form} <- AssemblyFormValidator.combine(indexed) do
      destinations = combine_destinations(indexed)

      {legacy, modern} =
        Enum.split_with(destinations, fn {{kind, _name}, _value} -> kind == :name end)

      legacy = Map.new(legacy, fn {{:name, name}, value} -> {name, value} end)
      modern = Map.new(modern, fn {{:text, name}, value} -> {name, value} end)

      names =
        %{}
        |> put("Dests", name_tree(modern))
        |> put("EmbeddedFiles", name_tree(attachments))

      language =
        Enum.find_value(indexed, fn {input, _} ->
          ObjectMapping.remap(feature(input, :language), input.map)
        end)

      catalog =
        tagging
        |> put("Lang", Map.get(tagging, "Lang", language))
        |> put("Dests", omit_empty(legacy))
        |> put("Names", omit_empty(names))
        |> put("PageLabels", combined_labels(inputs))
        |> put("Metadata", metadata)
        |> put("ViewerPreferences", preferences)
        |> put("AF", associated_files(inputs))
        |> put("OpenAction", Enum.find_value(inputs, &remapped(&1, :open_action)))
        |> put("AcroForm", form)

      {:ok, {catalog, info}}
    end
  end

  defp associated_files(inputs) do
    case Enum.flat_map(inputs, &(remapped(&1, :associated_files) || [])) do
      [] -> nil
      refs -> refs
    end
  end

  defp validate_preferences(preferences, target, opts) do
    case preferences do
      %{"Enforce" => _} ->
        PdfVersionValidator.require_version(target, {2, 0}, "/ViewerPreferences /Enforce", opts)

      %{"NonFullScreenPageMode" => {:name, "UseAttachments"}} ->
        PdfVersionValidator.require_version(
          target,
          {2, 0},
          "/ViewerPreferences /NonFullScreenPageMode /UseAttachments",
          opts
        )

      _ ->
        :ok
    end
  end

  defp metadata_owner?({input, _index}) do
    feature(input, :info) != nil or feature(input, :metadata) != nil
  end

  defp owner_metadata(owner) do
    case owner do
      {input, _index} -> {remapped(input, :info), remapped(input, :metadata)}
      nil -> {nil, nil}
    end
  end

  defp feature(input, key), do: get_in(input, [:catalog_features, key])
  defp remapped(input, key), do: ObjectMapping.remap(feature(input, key), input.map)

  defp output_preferences(owner, inputs) do
    case owner do
      nil ->
        nil

      {input, index} ->
        case remapped(input, :preferences) do
          %{"PrintPageRange" => ranges} = preferences ->
            offset = inputs |> Enum.take(index - 1) |> Enum.sum_by(&length(&1.pages))
            Map.put(preferences, "PrintPageRange", Enum.map(ranges, &(&1 + offset)))

          preferences ->
            preferences
        end
    end
  end

  defp dictionary(document, value) do
    with {:ok, value} <- PdfValidator.resolve(document, value, missing_reference: :null) do
      case value do
        nil -> {:ok, nil}
        value when is_map(value) -> {:ok, value}
        _ -> invalid("expected a dictionary in the catalog or trailer")
      end
    end
  end

  defp metadata(document, value) do
    with {:ok, resolved} <- PdfValidator.resolve(document, value, missing_reference: :null) do
      if is_nil(resolved) do
        {:ok, nil}
      else
        with {:ok, stream} <- PdfValidator.validate_stream(document, value, source: "/Metadata"),
             do: {:ok, {:ref, stream.ref}}
      end
    end
  end

  defp checked_info(document, info, version, target, opts) do
    reduce_pairs(info || %{}, %{}, fn {key, value}, acc ->
      case PdfValidator.resolve(document, value, missing_reference: :null) do
        {:ok, {kind, <<0xEF, 0xBB, 0xBF, _::binary>> = bytes}}
        when kind in [:hex, :string] and version >= {2, 0} and target < {2, 0} ->
          case InfoValidator.decode_metadata_text(bytes) do
            {:ok, text} -> {:ok, Map.put(acc, key, InfoCodec.encode_text(text))}
            :error -> invalid("/Info /#{key} has invalid UTF-8")
            error -> error
          end

        {:ok, nil} ->
          {:ok, acc}

        {:ok, _} ->
          with :ok <- check_text(document, value, "/Info /#{key}", version, target, opts),
               do: {:ok, Map.put(acc, key, value)}

        error ->
          error
      end
    end)
    |> case do
      {:ok, info} -> {:ok, omit_empty(info)}
      error -> error
    end
  end

  defp print_range(document, preferences, pages) do
    if is_map(preferences) and Map.has_key?(preferences, "PrintPageRange") do
      with {:ok, ranges} <-
             PdfValidator.resolve(document, preferences["PrintPageRange"],
               missing_reference: :null
             ),
           {:ok, intervals} <- intervals(ranges || [], []) do
        {numbers, _intervals} =
          pages
          |> Enum.with_index(1)
          |> Enum.sort_by(fn {{_, source, _}, _} -> source end)
          |> Enum.reduce({[], Enum.sort(intervals)}, fn {{_, source, _}, result},
                                                        {numbers, intervals} ->
            intervals = Enum.drop_while(intervals, fn {_first, last} -> last < source end)

            case intervals do
              [{first, _last} | _] when first <= source -> {[result | numbers], intervals}
              _ -> {numbers, intervals}
            end
          end)

        ranges = collapse(Enum.sort(numbers))
        {:ok, put(Map.delete(preferences, "PrintPageRange"), "PrintPageRange", ranges)}
      end
    else
      {:ok, preferences}
    end
  end

  defp intervals(ranges, intervals) do
    case ranges do
      [] ->
        {:ok, intervals}

      [first, last | rest]
      when is_integer(first) and is_integer(last) and first > 0 and last >= first ->
        intervals(rest, [{first, last} | intervals])

      _ ->
        invalid("/ViewerPreferences /PrintPageRange requires positive page pairs")
    end
  end

  defp collapse(numbers) do
    numbers
    |> Enum.reduce([], fn
      n, [{first, last} | rest] when n == last + 1 -> [{first, n} | rest]
      n, ranges -> [{n, n} | ranges]
    end)
    |> Enum.reverse()
    |> Enum.flat_map(fn {first, last} -> [first, last] end)
    |> case do
      [] -> nil
      ranges -> ranges
    end
  end

  defp labels(document, tree, pages) do
    if is_nil(tree) do
      {:ok, nil}
    else
      project_labels(document, tree, pages)
    end
  end

  defp project_labels(document, tree, pages) do
    with {:ok, entries} <- PdfTreeValidator.entries(document, tree, "Nums"),
         {:ok, ranges} <- label_ranges(document, Enum.sort(entries)) do
      # Walk in source order, then restore the requested output order.
      ordered = Enum.sort_by(pages, &elem(&1, 1))

      {labels, _range} =
        Enum.map_reduce(ordered, {{0, %{"S" => {:name, "D"}}, 1}, ranges}, fn {_, page, _},
                                                                              state ->
          {{start, style, first}, _rest} = state = label_at(state, page - 1)

          sequence =
            if style["S"], do: Map.put(style, "St", first + page - 1 - start), else: style

          {{page, sequence}, state}
        end)

      labels = Map.new(labels)
      {:ok, Enum.map(pages, &Map.fetch!(labels, elem(&1, 1)))}
    end
  end

  defp label_ranges(document, ranges) do
    reduce_pairs(ranges, [], fn {index, raw}, acc ->
      with {:ok, label} <- PdfValidator.dictionary(document, raw),
           {:ok, first} <- PdfValidator.optional_entry(document, label, "St", 1),
           true <- is_integer(first) and first > 0 do
        {:ok, [{index, Map.delete(label, "St"), first} | acc]}
      else
        false -> invalid("/PageLabels /St must be a positive integer")
        error -> error
      end
    end)
    |> case do
      {:ok, reversed} -> {:ok, Enum.reverse(reversed)}
      error -> error
    end
  end

  defp label_at(range, index) do
    case range do
      {_previous, [{start, _, _} = next | rest]} when start <= index ->
        label_at({next, rest}, index)

      _ ->
        range
    end
  end

  defp combined_labels(inputs) do
    if Enum.any?(inputs, &feature(&1, :labels)) do
      {labels, _count} =
        Enum.map_reduce(inputs, 0, fn input, offset ->
          count = length(input.pages)

          values =
            remapped(input, :labels) ||
              Enum.map(1..count//1, &%{"S" => {:name, "D"}, "St" => offset + &1})

          {values, offset + count}
        end)

      {nums, _previous} =
        labels
        |> List.flatten()
        |> Enum.with_index()
        |> Enum.reduce({[], nil}, fn {label, page}, {entries, previous} ->
          if successive_label?(previous, label) do
            {entries, label}
          else
            {[label, page | entries], label}
          end
        end)

      %{"Nums" => Enum.reverse(nums)}
    end
  end

  defp successive_label?(previous, current) do
    case {Map.pop(previous || %{}, "St"), Map.pop(current, "St")} do
      {{nil, style}, {nil, style}} -> previous != nil
      {{a, style}, {b, style}} when is_integer(a) and b == a + 1 -> true
      _ -> false
    end
  end

  defp destinations(document, catalog, pages) do
    selected = Map.new(pages, fn {ref, _, _} -> {ref, true} end)

    with {:ok, destinations} <- OutlineValidator.named_destinations(document, catalog) do
      reduce_pairs(destinations, %{}, fn {{kind, name} = key, _value}, acc ->
        kind = if kind == :text, do: :string, else: kind

        case OutlineValidator.resolve_named_destination(document, {kind, name}, destinations) do
          {:ok, [{:ref, ref} | _] = value} ->
            {:ok, if(Map.has_key?(selected, ref), do: Map.put(acc, key, value), else: acc)}

          {:error, {:invalid_pdf_input, _}} ->
            # A broken, unused destination does not preclude retaining the other names.
            {:ok, acc}
        end
      end)
    end
  end

  defp attachments(document, catalog, associated, version, target, opts) do
    with {:ok, names} <-
           PdfValidator.optional_entry(document, catalog, "Names", %{}, missing_reference: :null),
         {:ok, names} <- PdfValidator.dictionary(document, names),
         {:ok, entries} <- PdfTreeValidator.entries(document, names["EmbeddedFiles"], "Names"),
         {:ok, named} <-
           reduce_pairs(entries, [], fn {key, value}, acc ->
             with {:ok, spec} <- PdfValidator.dictionary(document, value),
                  {:ok, tree_name} <- attachment_name({:hex, key}),
                  {:ok, entry} <-
                    attachment_entry(document, spec, value, key, tree_name, version, target, opts) do
               {:ok, [entry | acc]}
             end
           end),
         named_refs = MapSet.new(named, & &1.value),
         other_refs = associated |> Enum.uniq() |> Enum.reject(&MapSet.member?(named_refs, &1)),
         {:ok, embedded} <- AssociatedFileValidator.embedded_specs(document, other_refs) do
      reduce_pairs(embedded, Enum.reverse(named), fn {value, spec}, acc ->
        with {:ok, entry} <-
               attachment_entry(document, spec, value, nil, nil, version, target, opts),
             do: {:ok, [entry | acc]}
      end)
    end
  end

  defp attachment_entry(document, spec, value, key, name, version, target, opts) do
    with {:ok, filename} <- PdfValidator.optional_entry(document, spec, "UF", spec["F"]),
         {:ok, filename} <- PdfValidator.resolve(document, filename),
         {:ok, filename} <- attachment_name(filename),
         :ok <-
           validate_texts(
             document,
             [
               {"EmbeddedFiles key", if(key, do: {:string, key})},
               {"file specification /UF", spec["UF"]},
               {"file specification /Desc", spec["Desc"]}
             ],
             version,
             target,
             opts
           ) do
      {:ok, %{key: key, name: name, filename: filename, value: value}}
    end
  end

  defp attachment_name(value) do
    case value do
      {kind, bytes} when kind in [:hex, :string] ->
        case InfoValidator.decode_metadata_text(bytes) do
          {:ok, name} -> {:ok, name}
          :error -> invalid("embedded file has an invalid filename")
          error -> error
        end

      _ ->
        invalid("embedded file requires a filename")
    end
  end

  @doc false
  @spec validate_texts(
          PdfValidator.document(),
          list(),
          PdfVersionValidator.version(),
          PdfVersionValidator.target(),
          keyword()
        ) ::
          :ok | {:error, Diagnostics.detailed_error()}
  def validate_texts(document, entries, version, target, opts) do
    Enum.reduce_while(entries, :ok, fn {name, value}, :ok ->
      case check_text(document, value, name, version, target, opts) do
        :ok -> {:cont, :ok}
        error -> {:halt, error}
      end
    end)
  end

  defp check_text(document, value, name, version, target, opts) do
    case {version, target} do
      {{1, _}, {2, _}} ->
        PdfVersionValidator.validate_legacy_text(document, value, name, opts)

      {{2, _}, {1, _}} ->
        case PdfValidator.resolve(document, value, opts) do
          {:ok, {kind, <<0xEF, 0xBB, 0xBF, _::binary>>}} when kind in [:hex, :string] ->
            PdfVersionValidator.require_version(
              target,
              {2, 0},
              "retained #{name} UTF-8 text",
              opts
            )

          {:ok, _} ->
            :ok

          error ->
            error
        end

      _ ->
        :ok
    end
  end

  defp combine_destinations(indexed) do
    reserved =
      Map.new(
        for {input, _} <- indexed,
            {key, _} <- feature(input, :destinations) || %{},
            do: {key, true}
      )

    Enum.reduce(indexed, %{}, fn {input, index}, combined ->
      Enum.reduce(Enum.sort(feature(input, :destinations) || %{}), combined, fn
        {{kind, name} = key, value}, acc ->
          value = ObjectMapping.remap(value, input.map)

          key =
            if Map.has_key?(acc, key),
              do: unique_destination(kind, name, index, acc, reserved),
              else: key

          Map.put(acc, key, value)
      end)
    end)
  end

  defp unique_destination(kind, name, suffix, combined, reserved) do
    key = {kind, name <> "~" <> Integer.to_string(suffix)}

    if Map.has_key?(combined, key) or Map.has_key?(reserved, key),
      do: unique_destination(kind, name, suffix + 1, combined, reserved),
      else: key
  end

  defp combine_attachments(indexed) do
    reduce_pairs(indexed, {%{}, %{}}, fn {input, index}, state ->
      entries = feature(input, :attachments) || []

      reduce_pairs(entries, state, fn entry, {combined, identities} ->
        keys = [{:filename, entry.filename} | Enum.map(List.wrap(entry.name), &{:name, &1})]

        case Enum.find_value(keys, &Map.get(identities, &1)) do
          nil ->
            combined =
              if entry.key,
                do: Map.put(combined, entry.key, ObjectMapping.remap(entry.value, input.map)),
                else: combined

            {:ok, {combined, Enum.reduce(keys, identities, &Map.put(&2, &1, index))}}

          first ->
            collision(entry.key || entry.filename, first, index)
        end
      end)
    end)
    |> case do
      {:ok, {combined, _identities}} -> {:ok, combined}
      error -> error
    end
  end

  defp collision(name, first, second) do
    Diagnostics.error(
      :document_structure,
      :unsupported_pdf_feature,
      "ambiguous embedded file #{inspect(name)} in merge input #{first} and merge input #{second}"
    )
  end

  defp name_tree(entries) do
    if map_size(entries) > 0 do
      %{
        "Names" =>
          entries |> Enum.sort() |> Enum.flat_map(fn {key, value} -> [{:hex, key}, value] end)
      }
    end
  end

  defp omit_empty(map), do: if(map_size(map) == 0, do: nil, else: map)
  defp put(map, key, value), do: if(is_nil(value), do: map, else: Map.put(map, key, value))

  defp reduce_pairs(enum, initial, fun) do
    Enum.reduce_while(enum, {:ok, initial}, fn item, {:ok, acc} ->
      case fun.(item, acc) do
        {:ok, acc} -> {:cont, {:ok, acc}}
        error -> {:halt, error}
      end
    end)
  end

  defp invalid(message), do: Diagnostics.error(:document_structure, :invalid_pdf_input, message)
end
