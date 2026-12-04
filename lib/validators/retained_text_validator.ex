defmodule NativeElixirPdfUtilities.Validators.RetainedTextValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.{InfoCodec, ObjectMapping, Reader}
  alias NativeElixirPdfUtilities.Tokenizer

  alias NativeElixirPdfUtilities.Validators.{
    InlineImageValidator,
    InfoValidator,
    PdfTreeValidator,
    PdfValidator,
    PdfVersionValidator
  }

  @doc "Prepares retained content before assembly derives inherited resources and remapping tokens."
  @spec for_rebuild(map(), :all | Enumerable.t(), PdfVersionValidator.target()) ::
          PdfVersionValidator.result(map())
  def for_rebuild(context, selection, target) do
    with {:ok, changes} <- content_changes(context, selection, target) do
      if map_size(changes) == 0 do
        {:ok, context}
      else
        document = context.document

        objects =
          Enum.reduce(changes, document.objects, fn {ref, {dict, stream}}, objects ->
            Map.update!(objects, ref, &ObjectMapping.replace_body(&1, dict, stream))
          end)

        with {:ok, refreshed} <- PdfValidator.validate(%{document | objects: objects}),
             do: {:ok, Map.merge(context, refreshed)}
      end
    end
  end

  @doc "Adds source-text repairs to a pending catalog upgrade, preserving unrelated edits in the same revision."
  @spec upgrade(map(), list()) :: PdfVersionValidator.result(list())
  def upgrade(context, objects) do
    with {:ok, _seen} <-
           check_structure(context.document, context.catalog["StructTreeRoot"], MapSet.new(), 0),
         {:ok, changes} <- content_changes(context, :all, {2, 0}),
         {:ok, changes} <- upgrade_labels(context, changes) do
      pending = Map.new(objects, fn {id, gen, body} -> {{id, gen}, body} end)

      with {:ok, combined} <-
             reduce(changes, pending, fn {ref, {dictionary, stream}}, acc ->
               original = context.document.objects[ref]

               case Map.fetch(pending, ref) do
                 :error ->
                   body =
                     if is_binary(stream),
                       do: {:stream, dictionary, stream},
                       else: {:value, dictionary}

                   {:ok, Map.put(acc, ref, body)}

                 {:ok, {:value, edited}} when is_map(edited) ->
                   keys =
                     Enum.filter(Map.keys(dictionary), &(dictionary[&1] != original.value[&1]))

                   if Enum.all?(keys, &(edited[&1] == original.value[&1])) do
                     {:ok,
                      Map.put(acc, ref, {:value, Map.merge(edited, Map.take(dictionary, keys))})}
                   else
                     unsupported("concurrent revision of retained text in object #{inspect(ref)}")
                   end

                 _ ->
                   unsupported("concurrent revision of retained text stream #{inspect(ref)}")
               end
             end) do
        {:ok, Enum.map(combined, fn {{id, gen}, body} -> {id, gen, body} end)}
      end
    end
  end

  @doc "Preserves a retained page label's text prefix when crossing the UTF-8 version boundary."
  @spec label(map(), map(), PdfVersionValidator.version() | nil, PdfVersionValidator.target()) ::
          PdfVersionValidator.result(map())
  def label(document, dictionary, source, target) do
    if source != target and {2, 0} in [source, target],
      do: convert_entry(document, dictionary, "P", source),
      else: {:ok, dictionary}
  end

  # Assembly already checks the /ActualText of projected structure elements.
  # An incremental upgrade retains the whole active /K tree, including elements
  # whose marked content has no replacement string of its own.
  defp check_structure(document, entry, seen, depth) do
    if MapSet.member?(seen, entry) do
      {:ok, seen}
    else
      with :ok <- PdfValidator.validate_value_depth(depth),
           {:ok, value} <- PdfValidator.resolve(document, entry) do
        seen = if match?({:ref, _}, entry), do: MapSet.put(seen, entry), else: seen

        case value do
          kids when is_list(kids) ->
            reduce(kids, seen, &check_structure(document, &1, &2, depth + 1))

          node when is_map(node) ->
            with :ok <-
                   PdfVersionValidator.validate_legacy_text(
                     document,
                     node["ActualText"],
                     "structure /ActualText",
                     []
                   ),
                 do: check_structure(document, node["K"], seen, depth + 1)

          _ ->
            {:ok, seen}
        end
      end
    end
  end

  defp upgrade_labels(context, changes) do
    document = context.document
    root = context.catalog["PageLabels"]

    with {:ok, entries} <- PdfTreeValidator.entries(document, root, "Nums"),
         {:ok, updates} <-
           reduce(entries, %{}, fn {index, value}, updates ->
             with {:ok, old} <- PdfValidator.dictionary(document, value),
                  {:ok, new} <- label(document, old, context.declaration.version, {2, 0}) do
               {:ok, if(old == new, do: updates, else: Map.put(updates, index, new))}
             end
           end) do
      if map_size(updates) == 0 do
        {:ok, changes}
      else
        with {:ok, {new, changes}} <- update_label_node(document, root, updates, changes) do
          if new == root,
            do: {:ok, changes},
            else:
              {:ok,
               Map.put(
                 changes,
                 context.catalog_ref,
                 {Map.put(context.catalog, "PageLabels", new), nil}
               )}
        end
      end
    end
  end

  # The number tree has passed PdfTreeValidator's cycle, depth and pair checks.
  # Preserve its Limits, Kids and private keys; only substitute the label at its
  # owning leaf, since the original indirect string may also serve as byte data.
  defp update_label_node(document, entry, updates, changes) do
    with {:ok, node} <- PdfValidator.dictionary(document, entry),
         {:ok, kids} <- PdfValidator.optional_entry(document, node, "Kids", []),
         {:ok, nums} <- PdfValidator.optional_entry(document, node, "Nums", []),
         {:ok, {children, changes}} <-
           reduce(kids, {[], changes}, fn child, {acc, changes} ->
             with {:ok, {child, changes}} <- update_label_node(document, child, updates, changes),
                  do: {:ok, {[child | acc], changes}}
           end) do
      children = Enum.reverse(children)

      pairs =
        for [index, label] <- Enum.chunk_every(nums, 2),
            item <- [index, Map.get(updates, index, label)],
            do: item

      new = if pairs == nums, do: node, else: Map.put(node, "Nums", pairs)
      new = if children == kids, do: new, else: Map.put(new, "Kids", children)

      case entry do
        {:ref, ref} when node != new -> {:ok, {entry, Map.put(changes, ref, {new, nil})}}
        _ -> {:ok, {if(node == new, do: entry, else: new), changes}}
      end
    end
  end

  defp content_changes(context, selection, target) do
    source = context.declaration.version

    if source != target and {2, 0} in [source, target] do
      PdfValidator.with_reader_budget(fn ->
        selected = if selection == :all, do: :all, else: MapSet.new(selection)
        env = {context.document, source}

        with {:ok, {changes, _seen}} <-
               reduce(Enum.with_index(context.pages, 1), {%{}, MapSet.new()}, fn {page, index},
                                                                                 state ->
                 if selected == :all or MapSet.member?(selected, index) do
                   with {:ok, refs} <-
                          PdfValidator.content_references(context.document, page.dictionary),
                        {:ok, state} <- reduce(refs, state, &content(env, &1, &2)),
                        {:ok, state} <- appearances(env, page.dictionary, state),
                        {:ok, {resources, state}} <- resources(env, page.resources, state, 0) do
                     if resources == page.resources do
                       {:ok, state}
                     else
                       {changes, seen} = state

                       {:ok,
                        {Map.put(
                           changes,
                           page.ref,
                           {Map.put(page.dictionary, "Resources", resources), nil}
                         ), seen}}
                     end
                   end
                 else
                   {:ok, state}
                 end
               end),
             do: {:ok, changes}
      end)
    else
      {:ok, %{}}
    end
  end

  defp appearances({document, _} = env, page, state) do
    with {:ok, annotations} <- PdfValidator.optional_entry(document, page, "Annots", []) do
      reduce(List.wrap(annotations), state, fn annotation, state ->
        with {:ok, annotation} <- optional_dictionary(document, annotation),
             {:ok, ap} <- optional_dictionary(document, annotation["AP"]) do
          reduce(Map.take(ap, ~w(N R D)), state, fn {_, entry}, state ->
            with {:ok, value} <- optional_dictionary(document, entry) do
              if Map.has_key?(value, "Subtype") do
                appearance_form(env, entry, state)
              else
                reduce(value, state, fn {_, appearance}, state ->
                  appearance_form(env, appearance, state)
                end)
              end
            end
          end)
        end
      end)
    end
  end

  defp appearance_form(env, entry, state) do
    with {:ok, {_, state}} <- resource(env, "XObject", entry, state, 0), do: {:ok, state}
  end

  defp resources({document, _source} = env, raw, state, depth) do
    with :ok <- PdfValidator.validate_value_depth(depth),
         {:ok, dict} <- optional_dictionary(document, raw),
         {:ok, {updated, state}} <-
           reduce(Map.take(dict, ~w(Properties XObject Pattern Font ExtGState)), {dict, state}, fn
             {kind, group}, {dict, state} ->
               with {:ok, entries} <- optional_dictionary(document, group),
                    {:ok, {updated, state}} <-
                      reduce(entries, {entries, state}, fn {name, entry}, {acc, state} ->
                        with {:ok, {value, state}} <- resource(env, kind, entry, state, depth),
                             do: {:ok, {Map.put(acc, name, value), state}}
                      end) do
                 {:ok, {replace_entry(dict, kind, entries, updated), state}}
               end
           end) do
      {:ok, {if(updated == dict, do: raw, else: updated), state}}
    end
  end

  # Keep the original representation, including indirect containers, on a no-op.
  defp replace_entry(dict, key, original, updated) do
    if updated == original, do: dict, else: Map.put(dict, key, updated)
  end

  defp optional_dictionary(document, value) do
    with {:ok, resolved} <- PdfValidator.resolve(document, value, missing_reference: :null),
         do: PdfValidator.dictionary(document, if(is_nil(resolved), do: %{}, else: resolved))
  end

  # Only follow resource edges that lead to painting programs. In particular,
  # image samples and font programs stay opaque even when they resemble PDF syntax.
  defp resource({document, _} = env, kind, raw, {changes, seen} = state, depth) do
    with :ok <- PdfValidator.validate_value_depth(depth),
         {:ok, dictionary} <- optional_dictionary(document, raw) do
      key = {kind, raw}
      indirect = match?({:ref, _}, raw)

      if dictionary == %{} or (indirect and MapSet.member?(seen, key)) do
        {:ok, {raw, state}}
      else
        state = if indirect, do: {changes, MapSet.put(seen, key)}, else: state

        with {:ok, {updated, state}} <- resource_body(env, kind, raw, dictionary, state, depth) do
          cond do
            updated == dictionary ->
              {:ok, {raw, state}}

            not indirect ->
              {:ok, {updated, state}}

            true ->
              with {:ok, {:ref, id}, _} <- PdfValidator.dictionary_with_ref(document, raw) do
                {changes, seen} = state
                {current, bytes} = Map.get(changes, id, {dictionary, document.objects[id].stream})
                edited = Map.reject(updated, fn {key, value} -> dictionary[key] == value end)
                {:ok, {raw, {Map.put(changes, id, {Map.merge(current, edited), bytes}), seen}}}
              end
          end
        end
      end
    end
  end

  defp resource_body({document, source} = env, kind, raw, dict, state, depth) do
    case kind do
      "Properties" ->
        with {:ok, updated} <- convert_entry(document, dict, "ActualText", source),
             do: {:ok, {updated, state}}

      "ExtGState" ->
        with {:ok, mask} <-
               PdfValidator.resolve(document, dict["SMask"], missing_reference: :null),
             {:ok, {_, state}} <-
               resource(env, "XObject", if(is_map(mask), do: mask["G"]), state, depth + 1),
             {:ok, font} <- PdfValidator.resolve(document, dict["Font"], missing_reference: :null) do
          case font do
            [entry, size] ->
              with {:ok, {updated, state}} <- resource(env, "Font", entry, state, depth + 1) do
                {:ok, {replace_entry(dict, "Font", [entry, size], [updated, size]), state}}
              end

            _ ->
              {:ok, {dict, state}}
          end
        end

      _ ->
        key = if kind == "Pattern", do: "PatternType", else: "Subtype"

        with {:ok, type} <- PdfValidator.resolve(document, dict[key]) do
          case {kind, type} do
            {"Pattern", 2} ->
              original = dict["ExtGState"]

              with {:ok, {updated, state}} <-
                     resource(env, "ExtGState", original, state, depth + 1),
                   do: {:ok, {replace_entry(dict, "ExtGState", original, updated), state}}

            program
            when program in [
                   {"Pattern", 1},
                   {"Font", {:name, "Type3"}},
                   {"XObject", {:name, "Form"}}
                 ] ->
              with {:ok, {updated, state}} <- resources(env, dict["Resources"], state, depth + 1),
                   {:ok, state} <- program_streams(env, kind, raw, dict, state) do
                {:ok, {replace_entry(dict, "Resources", dict["Resources"], updated), state}}
              end

            _ ->
              {:ok, {dict, state}}
          end
        end
    end
  end

  defp program_streams({document, _} = env, kind, raw, dict, state) do
    if kind == "Font" do
      with {:ok, glyphs} <- optional_dictionary(document, dict["CharProcs"]) do
        reduce(glyphs, state, fn {_, ref}, state ->
          with {:ok, value} <- PdfValidator.resolve(document, ref, missing_reference: :null) do
            if is_nil(value), do: {:ok, state}, else: content(env, ref, state)
          end
        end)
      end
    else
      content(env, raw, state)
    end
  end

  defp convert_entry(document, dictionary, key, source) do
    with {:ok, resolved} <-
           PdfValidator.resolve(document, dictionary[key], missing_reference: :null) do
      case resolved do
        {kind, <<0xEF, 0xBB, 0xBF, _::binary>> = bytes} when kind in [:string, :hex] ->
          PdfValidator.charge_reader_budget(:max_work, byte_size(bytes))

          case InfoValidator.decode_metadata_text(bytes, source) do
            {:ok, text} ->
              {:ok, Map.put(dictionary, key, InfoCodec.encode_text(text))}

            :error ->
              unsupported("invalid source text encoding in /#{key}")

            error ->
              error
          end

        _ ->
          {:ok, dictionary}
      end
    end
  end

  defp content({document, _} = env, ref, {changes, seen} = state) do
    if MapSet.member?(seen, ref) do
      {:ok, state}
    else
      with {:ok, stream} <- PdfValidator.prepare_decoded_stream(document, ref),
           {:ok, bytes} <- Reader.decode_prepared_stream(stream),
           {:ok, replacements} <- replacements(bytes, env) do
        id = stream.ref

        changes =
          if replacements == [] do
            changes
          else
            {parts, start} =
              Enum.reduce(Enum.reverse(replacements), {[], 0}, fn {first, last, value},
                                                                  {parts, start} ->
                {[parts, binary_part(bytes, start, first - start), value], last}
              end)

            updated =
              IO.iodata_to_binary([parts, binary_part(bytes, start, byte_size(bytes) - start)])

            dict =
              document.objects[id].value
              |> Map.drop(~w(Filter DecodeParms DL))
              |> Map.put("Length", byte_size(updated))

            Map.put(changes, id, {dict, updated})
          end

        {:ok, {changes, MapSet.put(seen, ref)}}
      else
        {:error, {:resource_limit_exceeded, _}} = error ->
          error

        {:error, {_, diagnostic}} ->
          unsupported(
            "cannot preserve /ActualText in content #{inspect(ref)}: #{diagnostic.message}"
          )
      end
    end
  end

  defp replacements(bytes, env) do
    # A PDF name can spell any byte with #xx. Only parse candidate streams.
    if :binary.match(bytes, ["ActualText", "#"]) == :nomatch do
      {:ok, []}
    else
      scan(Tokenizer.new(bytes), env, [])
    end
  end

  defp scan(tokenizer, env, changes) do
    case Tokenizer.next_with_span(tokenizer) do
      {{{:eof, nil}, _}, _} ->
        {:ok, changes}

      {{{:op, "BI"}, _}, next} ->
        with {:ok, next, _image, _count} <- InlineImageValidator.skip(next, 0, 1),
             do: scan(next, env, changes)

      {{:dict_start, %{from: first}}, next} ->
        with {:ok, dict, next} <- inline_dictionary(next, [:dict_start]),
             {:ok, changes} <- inline_replacement(dict, env, next, first, changes),
             do: scan(next, env, changes)

      {{:dict_end, _}, _} ->
        unsupported("property dictionary crosses content stream boundaries")

      {:error, _} = error ->
        error

      {_, next} ->
        scan(next, env, changes)
    end
  end

  defp inline_dictionary(tokenizer, tokens) do
    case Tokenizer.next(tokenizer) do
      {:dict_end, %{dict_depth: 0} = next} ->
        case Reader.parse_value_tokens(Enum.reverse([:dict_end | tokens])) do
          {:ok, dict, []} -> {:ok, dict, next}
          _ -> unsupported("malformed inline property dictionary")
        end

      {{:eof, nil}, _} ->
        unsupported("incomplete inline property dictionary")

      {:error, _} = error ->
        error

      {token, next} ->
        inline_dictionary(next, [token | tokens])
    end
  end

  defp inline_replacement(dict, {document, source}, next, first, changes) do
    case Tokenizer.next(next) do
      {{:op, op}, _} when op in ["BDC", "DP"] ->
        with {:ok, converted} <- convert_entry(document, dict, "ActualText", source) do
          if converted == dict do
            {:ok, changes}
          else
            with {:ok, encoded} <- InfoCodec.serialize_value(converted),
                 do: {:ok, [{first, next.pos, encoded} | changes]}
          end
        end

      {{:eof, nil}, _} ->
        with {:ok, ^dict} <- convert_entry(document, dict, "ActualText", source) do
          {:ok, changes}
        else
          {:ok, _} ->
            unsupported("property dictionary and operator cross content stream boundaries")

          error ->
            error
        end

      _ ->
        {:ok, changes}
    end
  end

  defp reduce(enum, initial, fun) do
    Enum.reduce_while(enum, {:ok, initial}, fn item, {:ok, state} ->
      PdfValidator.charge_reader_budget(:max_work, 1)

      case fun.(item, state) do
        {:ok, next} -> {:cont, {:ok, next}}
        error -> {:halt, error}
      end
    end)
  end

  defp unsupported(message), do: Diagnostics.error(:version, :unsupported_pdf_feature, message)
end
