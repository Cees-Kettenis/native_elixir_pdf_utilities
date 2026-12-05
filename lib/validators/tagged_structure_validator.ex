defmodule NativeElixirPdfUtilities.Validators.TaggedStructureValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.{Diagnostics, Limits, Tokenizer}
  alias NativeElixirPdfUtilities.Pdf.{ObjectMapping, Reader}

  alias NativeElixirPdfUtilities.Validators.{
    PdfTreeValidator,
    PdfValidator,
    PdfVersionValidator,
    ResourceBudgetValidator,
    XmpValidator
  }

  @state_operands %{
    "cm" => 6,
    "g" => 1,
    "G" => 1,
    "rg" => 3,
    "RG" => 3,
    "k" => 4,
    "K" => 4,
    "w" => 1,
    "M" => 1,
    "i" => 1,
    "J" => 1,
    "j" => 1
  }

  @pdfua_namespace ~c"http://www.aiim.org/pdfua/ns/id/"
  @pdfa_namespace ~c"http://www.aiim.org/pdfa/ns/id/"
  @pdfua_part {@pdfua_namespace, ~c"part"}
  @pdfa_part {@pdfa_namespace, ~c"part"}
  @pdfa_conformance {@pdfa_namespace, ~c"conformance"}
  @identification_properties [@pdfua_part, @pdfa_part, @pdfa_conformance]

  @doc false
  @spec prepare(map(), list(), map() | nil, map(), PdfVersionValidator.target(), keyword()) ::
          {:ok, {map(), map()}} | {:error, Diagnostics.detailed_error()}
  def prepare(source, pages, form, overrides, target, opts) do
    opts = Keyword.put(opts, :structure_source_version, source.declaration.version)

    with {:ok, root} <-
           PdfValidator.resolve(source.document, source.catalog["StructTreeRoot"],
             missing_reference: :null
           ),
         {:ok, mark} <-
           PdfValidator.optional_entry(source.document, source.catalog, "MarkInfo", %{}),
         {:ok, mark} <- PdfValidator.dictionary(source.document, mark),
         {:ok, {catalog, covered, overrides}} <-
           structure(source, root, pages, form, overrides, target, opts) do
      catalog = optional(catalog, "MarkInfo", clean_mark(mark, catalog, false))
      uncovered = Enum.reject(pages, fn {ref, _, _} -> Map.has_key?(covered, ref) end)

      {:ok,
       {%{
          catalog: catalog,
          uncovered_pages: {source.document, uncovered},
          had_structure: root != nil
        }, overrides}}
    end
  end

  defp structure(source, root, pages, form, overrides, target, opts) do
    case {source.catalog["StructTreeRoot"], root} do
      {_, nil} ->
        {:ok, {%{}, %{}, overrides}}

      {{:ref, ref} = root_ref, root} when is_map(root) ->
        project_structure(source, root, root_ref, ref, pages, form, overrides, target, opts)

      _ ->
        invalid("/StructTreeRoot must be an indirect dictionary")
    end
  end

  defp project_structure(source, root, root_ref, ref, pages, form, overrides, target, opts) do
    document = source.document
    selected = pages |> Enum.with_index() |> Map.new(fn {{ref, _, _}, index} -> {ref, index} end)
    annotation_pages = annotation_pages(pages)
    fields = if form, do: form.retained, else: %{}

    state = %{
      document: document,
      selected: selected,
      annotation_pages: annotation_pages,
      fields: fields,
      overrides: overrides,
      nodes: %{},
      visited: %{root_ref => true},
      reorder: pages != Enum.sort_by(pages, &elem(&1, 1))
    }

    with {:ok, kids} <- children(document, root["K"]),
         {:ok, {kids, covered, state}} <- keep_children(kids, nil, root_ref, 0, state) do
      if kids == [] do
        {:ok, {%{}, %{}, overrides}}
      else
        with :ok <- validate_version(document, root, state, target, opts),
             {:ok, parent_tree} <- parent_tree(root, pages, state),
             {:ok, ids} <- id_tree(root, state) do
          root =
            root
            |> Map.put("K", kids)
            |> optional("ParentTree", parent_tree)
            |> optional("IDTree", ids)

          catalog = %{"StructTreeRoot" => root_ref}
          catalog = optional(catalog, "Lang", source.catalog["Lang"])
          {:ok, {catalog, covered, Map.put(state.overrides, ref, root)}}
        end
      end
    end
  end

  defp children(document, entry) do
    with {:ok, value} <- PdfValidator.resolve(document, entry, missing_reference: :null) do
      case value do
        nil -> {:ok, []}
        values when is_list(values) -> {:ok, values}
        _ -> {:ok, [entry]}
      end
    end
  end

  defp keep_children(kids, page, parent, depth, state) do
    kids
    |> Enum.reduce_while({:ok, {[], %{}, state}}, fn child, {:ok, {kept, covered, state}} ->
      case keep_child(child, page, parent, depth, state) do
        {:ok, {nil, _, state}} ->
          {:cont, {:ok, {kept, covered, state}}}

        {:ok, {child, pages, state}} ->
          rank = Enum.min_by(Map.keys(pages), &Map.fetch!(state.selected, &1), fn -> nil end)
          position = Map.get(state.selected, rank, map_size(state.selected))
          {:cont, {:ok, {[{position, child} | kept], Map.merge(covered, pages), state}}}

        error ->
          {:halt, error}
      end
    end)
    |> case do
      {:ok, {kids, covered, state}} ->
        kids = Enum.reverse(kids)
        kids = if state.reorder, do: Enum.sort_by(kids, &elem(&1, 0)), else: kids
        {:ok, {Enum.map(kids, &elem(&1, 1)), covered, state}}

      error ->
        error
    end
  end

  defp keep_child(entry, page, parent, depth, state) do
    with :ok <- ResourceBudgetValidator.reserve(:max_work, 1, :structure),
         :ok <- check_child(entry, depth, state),
         {:ok, value} <- PdfValidator.resolve(state.document, entry, missing_reference: :null) do
      case value do
        nil ->
          {:ok, {nil, %{}, state}}

        id when is_integer(id) and id >= 0 ->
          keep_item(id, page, state)

        %{"S" => _} ->
          keep_element(entry, value, page, parent, depth, state)

        %{"Type" => type} ->
          with {:ok, type} <- PdfValidator.resolve(state.document, type) do
            keep_content(type, value, page, state)
          end

        _ ->
          invalid("unsupported /K entry in the structure tree")
      end
    end
  end

  defp check_child(entry, depth, state) do
    cond do
      depth > Limits.get(:max_depth) or map_size(state.visited) >= Limits.get(:max_entries) ->
        Diagnostics.error(
          :structure,
          :resource_limit_exceeded,
          "structure tree exceeds traversal limits"
        )

      Map.has_key?(state.visited, entry) ->
        invalid("structure tree contains a cycle or a repeated structure element")

      true ->
        :ok
    end
  end

  defp keep_element(entry, value, inherited_page, parent, depth, state) do
    case entry do
      {:ref, ref} ->
        page = page_ref(value["Pg"]) || inherited_page
        state = %{state | visited: Map.put(state.visited, entry, true)}

        with {:ok, kids} <- children(state.document, value["K"]),
             {:ok, {kids, covered, state}} <- keep_children(kids, page, entry, depth + 1, state) do
          if kids == [] and not Map.has_key?(state.selected, page) do
            {:ok, {nil, %{}, state}}
          else
            kept_page = if Map.has_key?(state.selected, page), do: {:ref, page}

            value =
              value
              |> Map.put("P", parent)
              |> optional("K", nonempty(kids))
              |> optional("Pg", kept_page)

            state = %{
              state
              | overrides: Map.put(state.overrides, ref, value),
                nodes: Map.put(state.nodes, entry, true)
            }

            {:ok, {entry, covered, state}}
          end
        end

      _ ->
        invalid("a structure element must be an indirect dictionary")
    end
  end

  defp keep_content(type, value, inherited_page, state) do
    case type do
      {:name, "MCR"} ->
        keep_item(value, page_ref(value["Pg"]) || inherited_page, state)

      {:name, "OBJR"} ->
        object = value["Obj"]
        page = Map.get(state.annotation_pages, object) || page_ref(value["Pg"]) || inherited_page

        cond do
          Map.has_key?(state.annotation_pages, object) or Map.has_key?(state.fields, object) ->
            value = optional(value, "Pg", if(page, do: {:ref, page}))
            if page, do: keep_item(value, page, state), else: {:ok, {value, %{}, state}}

          match?(
            %{stream: stream} when is_binary(stream),
            state.document.objects[page_ref(object)]
          ) ->
            keep_item(value, page, state)

          true ->
            # An annotation on a removed page must not become reachable through the tree.
            {:ok, {nil, %{}, state}}
        end

      _ ->
        invalid("unsupported structure content reference")
    end
  end

  defp keep_item(value, page, state) do
    cond do
      is_nil(page) -> invalid("retained structure content has no page reference")
      Map.has_key?(state.selected, page) -> {:ok, {value, %{page => true}, state}}
      true -> {:ok, {nil, %{}, state}}
    end
  end

  defp validate_version(document, root, state, target, opts) do
    namespace_fields = ["Namespaces", "PronunciationLexicon", "AF"]

    upgraded =
      Enum.any?(namespace_fields, &Map.has_key?(root, &1)) or
        Enum.any?(state.nodes, fn {{:ref, ref}, _} ->
          node = Map.fetch!(state.overrides, ref)
          Enum.any?(~w(NS AF Ref Phoneme PhoneticAlphabet), &Map.has_key?(node, &1))
        end)

    with :ok <-
           if(upgraded,
             do:
               PdfVersionValidator.require_version(
                 target,
                 {2, 0},
                 "retained structure namespaces or other PDF 2.0 tag properties",
                 opts
               ),
             else: :ok
           ) do
      check_text(document, state, target, opts)
    end
  end

  defp check_text(document, state, target, opts) do
    opts = [missing_reference: :null] ++ opts
    source = Keyword.fetch!(opts, :structure_source_version)

    Enum.reduce_while(state.nodes, :ok, fn {{:ref, ref}, _}, :ok ->
      node = Map.fetch!(state.overrides, ref)

      entries = for name <- ~w(T Alt E ActualText Lang), do: {"structure /#{name}", node[name]}

      case NativeElixirPdfUtilities.Validators.AssemblyCatalogValidator.validate_texts(
             document,
             entries,
             source,
             target,
             opts
           ) do
        :ok -> {:cont, :ok}
        error -> {:halt, error}
      end
    end)
  end

  defp parent_tree(root, pages, state) do
    with {:ok, entries} <- PdfTreeValidator.entries(state.document, root["ParentTree"], "Nums"),
         {:ok, keys} <- parent_keys(pages, state) do
      entries
      |> Map.take(Map.keys(keys))
      |> Enum.sort()
      |> Enum.reduce_while({:ok, []}, fn {key, value}, {:ok, pairs} ->
        case parent_value(value, state) do
          {:ok, nil} -> {:cont, {:ok, pairs}}
          {:ok, value} -> {:cont, {:ok, [value, key | pairs]}}
          error -> {:halt, error}
        end
      end)
      |> case do
        {:ok, []} -> {:ok, nil}
        {:ok, pairs} -> {:ok, %{"Nums" => Enum.reverse(pairs)}}
        error -> error
      end
    end
  end

  defp parent_keys(pages, state) do
    roots =
      Enum.map(pages, fn {_, _, dictionary} -> dictionary end) ++
        for {{:ref, ref}, _} <- state.nodes, do: Map.fetch!(state.overrides, ref)

    collect_parent_keys(roots, state, %{}, %{})
  end

  defp collect_parent_keys(values, state, seen, keys) do
    case values do
      [] -> {:ok, keys}
      [value | rest] -> collect_parent_key(value, rest, state, seen, keys)
    end
  end

  defp collect_parent_key(value, rest, state, seen, keys) do
    with :ok <- ResourceBudgetValidator.reserve(:max_work, 1, :structure) do
      case value do
        {:ref, ref} ->
          if Map.has_key?(seen, ref) do
            collect_parent_keys(rest, state, seen, keys)
          else
            value = Map.get(state.overrides, ref, get_in(state.document, [:objects, ref, :value]))
            collect_parent_keys([value | rest], state, Map.put(seen, ref, true), keys)
          end

        dictionary when is_map(dictionary) ->
          with {:ok, keys} <- record_keys(dictionary, state.document, keys) do
            # Page resources reach tagged form streams. Keep tag nodes and their
            # page backlinks out of this crawl except for projected content items.
            children = Map.take(dictionary, ~w(Resources Annots AP K Stm Obj Contents))

            with {:ok, xobjects} <-
                   PdfValidator.optional_entry(state.document, dictionary, "XObject", %{}),
                 {:ok, appearances} <- appearance_objects(state.document, dictionary) do
              collect_parent_keys(
                Map.values(children) ++ Map.values(xobjects) ++ appearances ++ rest,
                state,
                seen,
                keys
              )
            end
          end

        children when is_list(children) ->
          collect_parent_keys(children ++ rest, state, seen, keys)

        _ ->
          collect_parent_keys(rest, state, seen, keys)
      end
    end
  end

  defp appearance_objects(document, dictionary) do
    Enum.reduce_while(~w(N R D), {:ok, []}, fn key, {:ok, acc} ->
      value = dictionary[key]

      case PdfValidator.resolve(document, value, missing_reference: :null) do
        {:ok, %{"Subtype" => {:name, "Form"}}} -> {:cont, {:ok, [value | acc]}}
        {:ok, value} when is_map(value) -> {:cont, {:ok, Map.values(value) ++ acc}}
        {:ok, _} -> {:cont, {:ok, acc}}
        error -> {:halt, error}
      end
    end)
  end

  defp record_keys(dictionary, document, keys) do
    with {:ok, page_key} <-
           PdfValidator.resolve(document, dictionary["StructParents"], missing_reference: :null),
         {:ok, annotation_key} <-
           PdfValidator.resolve(document, dictionary["StructParent"], missing_reference: :null) do
      keys =
        Enum.reduce([page_key, annotation_key], keys, fn
          key, acc when is_integer(key) and key >= 0 -> Map.put(acc, key, true)
          _key, acc -> acc
        end)

      {:ok, keys}
    end
  end

  defp parent_value(value, state) do
    with {:ok, resolved} <- PdfValidator.resolve(state.document, value, missing_reference: :null) do
      case resolved do
        entries when is_list(entries) ->
          {:ok, Enum.map(entries, &kept_reference(&1, state.nodes))}

        _ ->
          {:ok, kept_reference(value, state.nodes)}
      end
    end
  end

  defp id_tree(root, state) do
    with {:ok, entries} <- PdfTreeValidator.entries(state.document, root["IDTree"], "Names") do
      names =
        entries
        |> Enum.sort()
        |> Enum.flat_map(fn {name, value} ->
          if Map.has_key?(state.nodes, value), do: [{:hex, name}, value], else: []
        end)

      {:ok, if(names != [], do: %{"Names" => names})}
    end
  end

  defp kept_reference(value, nodes) do
    if Map.has_key?(nodes, value), do: value
  end

  defp annotation_pages(pages) do
    for {ref, _, dictionary} <- pages,
        annotation <- dictionary["Annots"] || [],
        match?({:ref, _}, annotation),
        into: %{},
        do: {annotation, ref}
  end

  # Inspect content only when it can change the resulting tag declaration.
  # A wholly untagged rebuild can still copy opaque content without decoding it.
  defp untagged_content?(indexed) do
    ResourceBudgetValidator.with_subtotal(:tag_inspection, fn ->
      Enum.any?(indexed, fn {input, _} ->
        {document, pages} = input.tags.uncovered_pages
        Enum.any?(pages, fn {_, _, dictionary} -> not blank_page?(document, dictionary) end)
      end)
    end)
  end

  defp blank_page?(document, dictionary) do
    # Only a completed proof can preserve Marked. Unknown operators, unreadable
    # streams and exhausted inspection budgets leave the content unclassified.
    result =
      PdfValidator.with_reader_budget(fn ->
        with {:ok, annotations} when annotations in [nil, []] <-
               PdfValidator.resolve(document, dictionary["Annots"]),
             {:ok, refs} <- PdfValidator.content_references(document, dictionary) do
          Enum.reduce_while(refs, {0, 0}, fn ref, {depth, operands} ->
            with {:ok, bytes} <- Reader.decoded_stream(document, ref),
                 {:ok, state} <- scan_state(Tokenizer.new(bytes), depth, operands) do
              {:cont, state}
            else
              _ -> {:halt, :unknown}
            end
          end)
        end
      end)

    result == {0, 0}
  end

  # Carry graphics depth and pending operands across successive content streams.
  # A single non-state operator is enough to stop inspecting the entire page.
  defp scan_state(tokens, depth, operands) do
    case Tokenizer.next(tokens) do
      {{:eof, nil}, _} ->
        {:ok, {depth, operands}}

      {{number, _}, rest}
      when number in [:int, :real] and is_integer(operands) and operands < 6 ->
        scan_state(rest, depth, operands + 1)

      {{:op, "q"}, rest} when operands == 0 ->
        scan_state(rest, depth + 1, 0)

      {{:op, "Q"}, rest} when operands == 0 and depth > 0 ->
        scan_state(rest, depth - 1, 0)

      {{:op, op}, rest} when :erlang.map_get(op, @state_operands) == operands ->
        scan_state(rest, depth, 0)

      {{:name, _}, rest} when operands == 0 ->
        scan_state(rest, depth, :name)

      {{:op, op}, rest} when operands == :name and op in ["gs", "ri", "cs", "CS"] ->
        scan_state(rest, depth, 0)

      _ ->
        :unknown
    end
  end

  defp clean_mark(mark, catalog, untagged) do
    mark =
      if untagged or not Map.has_key?(catalog, "StructTreeRoot"),
        do: Map.delete(mark, "Marked"),
        else: mark

    if map_size(mark) != 0, do: mark
  end

  @doc false
  @spec combine(
          [{map(), pos_integer()}],
          {map(), pos_integer()} | nil,
          PdfVersionValidator.target(),
          keyword()
        ) ::
          {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def combine(indexed, metadata_owner, target, opts) do
    tagged =
      Enum.filter(indexed, fn {input, _index} ->
        not is_nil(get_in(input, [:tags, :catalog, "StructTreeRoot"]))
      end)

    case tagged do
      [] ->
        projected =
          Enum.filter(indexed, fn {input, _} -> get_in(input, [:tags, :had_structure]) end)

        with :ok <- check_conformance(untagged_content?(projected), metadata_owner, target, opts) do
          catalog =
            case indexed do
              [{input, _}] ->
                ObjectMapping.remap(get_in(input, [:tags, :catalog]) || %{}, input.map)

              _ ->
                %{}
            end

          {:ok, catalog}
        end

      [{input, _index}] ->
        catalog = ObjectMapping.remap(input.tags.catalog, input.map)

        mixed = untagged_content?(indexed)

        with :ok <- check_conformance(mixed, metadata_owner, target, opts),
             do:
               {:ok,
                optional(
                  catalog,
                  "MarkInfo",
                  clean_mark(catalog["MarkInfo"] || %{}, catalog, mixed)
                )}

      [{_, first}, {_, second} | _] ->
        unsupported(
          "merge input #{first} and merge input #{second} each contribute an independent structure tree"
        )
    end
  end

  defp check_conformance(mixed, owner, target, opts) do
    case owner do
      {%{catalog_features: %{metadata: {:ref, _} = reference}} = input, _} ->
        check_metadata_claims(
          input.metadata_document,
          reference,
          input.source_version,
          target,
          mixed,
          opts
        )

      _ ->
        :ok
    end
  end

  @doc false
  @spec check_metadata_claims(
          map(),
          PdfValidator.value(),
          PdfValidator.version(),
          PdfVersionValidator.target(),
          boolean(),
          keyword()
        ) :: :ok | {:error, Diagnostics.detailed_error()}
  def check_metadata_claims(document, metadata, source, target, mixed, opts) do
    version_change = elem(source, 0) != elem(target, 0)

    with true <- mixed or version_change or target < {2, 0},
         {:ok, xml} <- Reader.decoded_stream(document, metadata),
         {:ok, claims} <- xmp_claims(xml) do
      cond do
        mixed and
            Enum.any?(
              [:pdfua1, :pdfua2, :pdfua_other, :pdfa_level_a],
              &MapSet.member?(claims, &1)
            ) ->
          unsupported(
            "adding untagged content would invalidate the selected XMP conformance claim"
          )

        target < {2, 0} and MapSet.member?(claims, :pdfa4) ->
          PdfVersionValidator.require_version(
            target,
            {2, 0},
            "the retained XMP PDF/A-4 claim",
            opts
          )

        target < {2, 0} and MapSet.member?(claims, :pdfua2) ->
          PdfVersionValidator.require_version(
            target,
            {2, 0},
            "the retained XMP PDF/UA-2 claim",
            opts
          )

        version_change and target >= {2, 0} and MapSet.member?(claims, :pdfua1) ->
          Diagnostics.error(
            :version,
            :unsupported_pdf_feature,
            "the retained XMP PDF/UA-1 claim requires PDF 1.7",
            opts
          )

        true ->
          :ok
      end
    else
      {:error, _} = error -> error
      _ -> :ok
    end
  end

  @doc false
  @spec check_revision_claims(
          map(),
          map(),
          PdfValidator.version(),
          PdfVersionValidator.target(),
          boolean()
        ) ::
          :ok | {:error, Diagnostics.detailed_error()}
  def check_revision_claims(doc, catalog, source, target, mixed) do
    ref = catalog["Metadata"]

    with {:ok, value} <- PdfValidator.resolve(doc, ref, missing_reference: :null) do
      if is_nil(value), do: :ok, else: check_metadata_claims(doc, ref, source, target, mixed, [])
    end
  end

  @doc "Checks a new annotation appearance that uses an unembedded standard font."
  @spec allow_standard_annotation_font(map()) :: :ok | {:error, Diagnostics.detailed_error()}
  def allow_standard_annotation_font(context) do
    with {:ok, claims} <- annotation_claims(context) do
      if MapSet.size(claims) > 0,
        do:
          unsupported(
            "the rubber-stamp appearance uses an unembedded font; use Stamp.text for this claimed document"
          ),
        else: :ok
    end
  end

  @doc "Checks whether keeping the tab order of existing annotations preserves the claimed PDF/UA profile."
  @spec allow_annotation_tabs(map(), PdfValidator.value()) ::
          :ok | {:error, Diagnostics.detailed_error()}
  def allow_annotation_tabs(context, tabs) do
    with false <- tabs == {:name, "S"},
         {:ok, claims} <- annotation_claims(context) do
      if MapSet.member?(claims, :pdfua1) or MapSet.member?(claims, :pdfua_other) or
           (MapSet.member?(claims, :pdfua2) and tabs not in [{:name, "A"}, {:name, "W"}]),
         do:
           unsupported(
             "keeping the existing annotation tab order would invalidate the PDF/UA claim"
           ),
         else: :ok
    else
      true -> :ok
      error -> error
    end
  end

  defp annotation_claims(context) do
    doc = context.document
    ref = context.catalog["Metadata"]

    with {:ok, value} <- PdfValidator.resolve(doc, ref, missing_reference: :null),
         false <- is_nil(value),
         {:ok, xml} <- Reader.decoded_stream(doc, ref) do
      xmp_claims(xml)
    else
      true -> {:ok, MapSet.new()}
      error -> error
    end
  end

  defp xmp_claims(xml) do
    case XmpValidator.scan(xml, {MapSet.new(), nil}, &identification_event/2) do
      {:ok, {claims, _}, _rest} ->
        {:ok, claims}

      {:error, _} = error ->
        error

      :invalid_xml ->
        # Keep opaque metadata unless the packet refers to a schema we need to check.
        schema =
          Enum.find_value([{@pdfua_namespace, "PDF/UA"}, {@pdfa_namespace, "PDF/A"}], fn
            {uri, name} -> if :binary.match(xml, List.to_string(uri)) != :nomatch, do: name
          end)

        if schema,
          do:
            unsupported(
              "cannot verify the #{schema} identification in the selected XMP conformance metadata"
            ),
          else: {:ok, MapSet.new()}
    end
  end

  # Match expanded XML names so both default and prefixed namespaces work.
  defp identification_event(event, {claims, pending} = state) do
    case {event, pending} do
      {{:startElement, uri, name, _, attributes}, _} ->
        claims =
          Enum.reduce(attributes, claims, fn {uri, _prefix, name, value}, claims ->
            record_claim(claims, {uri, name}, value)
          end)

        property = {uri, name}
        {claims, if(property in @identification_properties, do: {property, []}, else: pending)}

      {{:characters, characters}, {property, chunks}} ->
        {claims, {property, [to_string(characters) | chunks]}}

      {{:endElement, uri, name, _}, {{uri, name} = property, chunks}} ->
        value = chunks |> Enum.reverse() |> IO.iodata_to_binary()
        {record_claim(claims, property, value), nil}

      _ ->
        state
    end
  end

  defp record_claim(claims, property, raw_value) do
    if property in @identification_properties do
      value = raw_value |> to_string() |> String.trim()

      claim =
        case property do
          @pdfua_part ->
            case Integer.parse(value) do
              {1, ""} -> :pdfua1
              {2, ""} -> :pdfua2
              _ -> :pdfua_other
            end

          @pdfa_part ->
            case Integer.parse(value) do
              {4, ""} -> :pdfa4
              {part, ""} when part in 1..3 -> :pdfa
              _ -> nil
            end

          @pdfa_conformance ->
            if value in ["A", "a"], do: :pdfa_level_a
        end

      if claim, do: MapSet.put(claims, claim), else: claims
    else
      claims
    end
  end

  defp page_ref(value) do
    case value do
      {:ref, ref} -> ref
      _ -> nil
    end
  end

  defp nonempty(list), do: if(list == [], do: nil, else: list)

  defp optional(map, key, value) do
    if is_nil(value), do: Map.delete(map, key), else: Map.put(map, key, value)
  end

  defp invalid(message), do: Diagnostics.error(:structure, :invalid_pdf_input, message)
  defp unsupported(message), do: Diagnostics.error(:structure, :unsupported_pdf_feature, message)
end
