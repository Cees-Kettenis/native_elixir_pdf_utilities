defmodule NativeElixirPdfUtilities.Validators.FormFlattenStructureValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.{Diagnostics, Limits}
  alias NativeElixirPdfUtilities.Pdf.InfoCodec

  alias NativeElixirPdfUtilities.Validators.{
    PdfTreeValidator,
    PdfValidator,
    ResourceBudgetValidator
  }

  @doc "Binds flattened appearances to their original reading positions and prepares the affected structure dictionaries."
  @spec prepare(map(), [map()], [map()], {1, 7} | {2, 0}) ::
          {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def prepare(context, placements, fields, version) do
    empty = %{marks: %{}, pages: %{}, objects: []}

    case context.catalog["StructTreeRoot"] do
      nil ->
        {:ok, empty}

      {:ref, root_id} = root_ref ->
        doc = context.document
        selected = Map.new(placements, &{&1.widget.ref, &1})

        labels =
          for field <- fields, widget <- field.widgets, into: %{} do
            role =
              case field.type do
                :text ->
                  "tv"

                :checkbox ->
                  "cb"

                :radio ->
                  "rb"

                :choice ->
                  if version == {2, 0} and Bitwise.band(field.flags, 131_072) == 0,
                    do: "lb",
                    else: "tv"
              end

            {widget.ref, {role, field.dictionary["TU"], field.name}}
          end

        with {:ok, root} <- PdfValidator.dictionary(doc, root_ref),
             {:ok, entries} <- PdfTreeValidator.entries(doc, root["ParentTree"], "Nums"),
             {:ok, next_key} <- PdfValidator.optional_entry(doc, root, "ParentTreeNextKey", 0),
             true <- is_integer(next_key) and next_key >= 0 do
          state = %{
            document: doc,
            selected: selected,
            labels: labels,
            version: version,
            entries: entries,
            seen: MapSet.new(),
            pages: %{},
            marks: %{},
            patches: %{},
            next_key: max(next_key, Enum.max(Map.keys(entries), fn -> -1 end) + 1)
          }

          with {:ok, {root, state}} <- visit_element(root_ref, root, nil, 0, state),
               true <-
                 Enum.all?(state.selected, fn {_ref, p} ->
                   is_nil(p.widget.dictionary["StructParent"])
                 end) do
            if map_size(state.marks) == 0 do
              {:ok, empty}
            else
              finish(root_id, root, state)
            end
          else
            false -> unsupported("selected widget has /StructParent but no active /OBJR")
            error -> error
          end
        else
          false -> unsupported("invalid /ParentTreeNextKey")
          error -> error
        end

      _ ->
        unsupported("/StructTreeRoot must be indirect")
    end
  end

  defp finish(root_id, root, state) do
    {pages, entries} =
      Enum.reduce(state.pages, {%{}, state.entries}, fn {ref, {key, _, owners}},
                                                        {pages, entries} ->
        {Map.put(pages, ref, key), Map.put(entries, key, Enum.reverse(owners))}
      end)

    pairs = entries |> Enum.sort() |> Enum.flat_map(fn {key, value} -> [key, value] end)

    root =
      Map.merge(root, %{
        "ParentTree" => %{"Nums" => pairs},
        "ParentTreeNextKey" => state.next_key
      })

    objects =
      for {{id, gen}, value} <- Map.put(state.patches, root_id, root),
          do: {id, gen, {:value, value}}

    {:ok, %{pages: pages, marks: state.marks, objects: objects}}
  end

  # Walk the forward tree as well as the inverse parent tree. A missing reverse
  # key alone cannot establish that a widget is absent from reading order.
  defp visit_element(ref, node, page, depth, state) do
    cond do
      depth > Limits.get(:max_depth) ->
        Diagnostics.error(
          :structure,
          :resource_limit_exceeded,
          "form structure exceeds max_depth"
        )

      MapSet.member?(state.seen, ref) ->
        unsupported("repeated structure element")

      true ->
        state = %{state | seen: MapSet.put(state.seen, ref)}
        page = Map.get(node, "Pg", page)

        with {:ok, kids} <- PdfValidator.resolve(state.document, node["K"]) do
          kids = if is_list(kids), do: kids, else: List.wrap(node["K"])
          owner = {ref, node, match?([_], kids)}

          Enum.reduce_while(kids, {:ok, {[], state}}, fn kid, {:ok, {kept, state}} ->
            with :ok <- ResourceBudgetValidator.reserve(:max_work, 1, :structure),
                 {:ok, {keep, state}} <- visit_kid(kid, owner, page, depth, state) do
              {:cont, {:ok, {if(keep, do: [kid | kept], else: kept), state}}}
            else
              error -> {:halt, error}
            end
          end)
          |> case do
            {:ok, {kept, state}} ->
              node =
                if length(kept) == length(kids),
                  do: node,
                  else: Map.put(node, "K", Enum.reverse(kept))

              {:ok, {node, state}}

            error ->
              error
          end
        end
    end
  end

  defp visit_kid(kid, owner, page, depth, state) do
    with {:ok, value} <- PdfValidator.resolve(state.document, kid) do
      case value do
        %{"S" => _} ->
          with {:ref, id} <- kid,
               {:ok, {updated, state}} <- visit_element(kid, value, page, depth + 1, state) do
            case Map.fetch(state.patches, id) do
              {:ok, :removed} ->
                {:ok, {false, %{state | patches: Map.delete(state.patches, id)}}}

              _ ->
                patches =
                  if updated == value,
                    do: state.patches,
                    else: Map.put(state.patches, id, updated)

                {:ok, {true, %{state | patches: patches}}}
            end
          else
            {:error, _} = error -> error
            _ -> unsupported("direct structure element")
          end

        %{"Obj" => {:ref, _} = widget} ->
          cond do
            Map.has_key?(state.marks, widget) ->
              unsupported("widget occurs more than once in the structure tree")

            Map.has_key?(state.selected, widget) ->
              with {:ok, type} <- PdfValidator.resolve(state.document, value["Type"]),
                   true <- type == {:name, "OBJR"},
                   {:ok, state} <- bind_widget(owner, widget, Map.get(value, "Pg", page), state) do
                {:ok, {true, state}}
              else
                false -> unsupported("invalid widget /OBJR")
                error -> error
              end

            true ->
              {:ok, {true, state}}
          end

        _ ->
          {:ok, {true, state}}
      end
    end
  end

  defp bind_widget({ref, node, sole}, widget, page, state) do
    placement = Map.fetch!(state.selected, widget)

    with {:ok, key} <-
           PdfValidator.resolve(state.document, placement.widget.dictionary["StructParent"]) do
      cond do
        not sole or node["S"] != {:name, "Form"} or not match?({:ref, _}, ref) ->
          unsupported("widget requires a dedicated /Form structure element")

        not is_integer(key) or Map.get(state.entries, key) != ref ->
          unsupported("widget /StructParent does not match its /OBJR owner")

        page != nil and page != {:ref, placement.page.ref} ->
          unsupported("widget /OBJR refers to a different page")

        placement.stream == nil and Map.has_key?(node, "ID") ->
          unsupported("hidden widget's structure ID cannot be detached")

        true ->
          state = %{
            state
            | entries: Map.delete(state.entries, key),
              selected: Map.delete(state.selected, widget)
          }

          with {:ok, {mark, patch, state}} <- replacement(ref, node, placement, state) do
            {:ok,
             %{
               state
               | marks: Map.put(state.marks, widget, mark),
                 patches: Map.put(state.patches, elem(ref, 1), patch)
             }}
          end
      end
    end
  end

  defp replacement(ref, node, p, state) do
    if p.stream == nil do
      {:ok, {nil, :removed, state}}
    else
      with {:ok, {key, mcid, owners, next_key}} <- page_owners(p.page, state),
           {:ok, attrs} <- PdfValidator.resolve(state.document, node["A"]) do
        {role, tooltip, name} = Map.fetch!(state.labels, p.widget.ref)
        description = node["Alt"] || tooltip || InfoCodec.encode_text(name, state.version)
        print = %{"O" => {:name, "PrintField"}, "Role" => {:name, role}, "Desc" => description}

        print =
          if role in ["rb", "cb"],
            do:
              Map.put(
                print,
                if(state.version == {2, 0}, do: "Checked", else: "checked"),
                {:name, if(p.widget.appearance_state == "Off", do: "off", else: "on")}
              ),
            else: print

        attrs = if attrs == nil, do: print, else: List.wrap(attrs) ++ [print]
        mcr = %{"Type" => {:name, "MCR"}, "Pg" => {:ref, p.page.ref}, "MCID" => mcid}
        patch = node |> Map.delete("Alt") |> Map.put("K", [mcr]) |> Map.put("A", attrs)
        pages = Map.put(state.pages, p.page.ref, {key, mcid + 1, [ref | owners]})
        {:ok, {mcid, patch, %{state | pages: pages, next_key: next_key}}}
      end
    end
  end

  defp page_owners(page, state) do
    case Map.fetch(state.pages, page.ref) do
      {:ok, {key, count, owners}} ->
        {:ok, {key, count, owners, state.next_key}}

      :error ->
        with {:ok, key} <- PdfValidator.resolve(state.document, page.dictionary["StructParents"]) do
          if key == nil do
            {:ok, {state.next_key, 0, [], state.next_key + 1}}
          else
            with {:ok, owners} <- PdfValidator.resolve(state.document, state.entries[key]),
                 true <- is_integer(key) and key >= 0 and is_list(owners) do
              {:ok, {key, length(owners), Enum.reverse(owners), state.next_key}}
            else
              false -> unsupported("page /StructParents requires an MCID array")
              error -> error
            end
          end
        end
    end
  end

  defp unsupported(reason),
    do:
      Diagnostics.error(
        :structure,
        :unsupported_form,
        "cannot preserve tagged flattening: " <> reason
      )
end
