defmodule NativeElixirPdfUtilities.Validators.AssemblyFormValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.{InfoCodec, ObjectMapping}

  alias NativeElixirPdfUtilities.Validators.{
    FormActionValidator,
    FormTextValidator,
    FormValidator,
    PdfValidator,
    PdfVersionValidator
  }

  @doc false
  @spec prepare(map(), list(), map(), PdfVersionValidator.target()) ::
          {:ok, {map() | nil, map()}} | {:error, Diagnostics.detailed_error()}
  def prepare(source, pages, overrides, target) do
    with {:ok, value} <-
           PdfValidator.resolve(source.document, source.catalog["AcroForm"],
             missing_reference: :null
           ) do
      case value do
        nil -> {:ok, {nil, overrides}}
        _ -> prepare_form(source, pages, overrides, target)
      end
    end
  end

  defp prepare_form(source, pages, overrides, target) do
    with {:ok, form} <- FormValidator.inspect_document(source.context),
         {:ok, resources} <- resources(source.document, form.form["DR"]),
         {:ok, appearance} <- PdfValidator.optional_entry(source.document, form.form, "DA", nil),
         {:ok, order} <- PdfValidator.optional_entry(source.document, form.form, "CO", []),
         true <- is_list(order),
         {:ok, overrides} <- unsigned_widgets(source, form.fields, pages, overrides) do
      selected = Map.new(pages, fn {_, page, _} -> {page, true} end)

      fields =
        Map.new(form.fields, fn field ->
          retained =
            field.widgets |> Enum.filter(&Map.has_key?(selected, &1.page)) |> Enum.map(& &1.ref)

          alignment = if field.type in [:text, :choice], do: Map.get(field.effective, "Q", 0)

          if Map.has_key?(Map.get(source.context, :approval_fields, %{}), field.ref),
            do: {field.ref, {field.name, [], false, nil}},
            else: {field.ref, {field.name, retained, field.widgets == [], alignment}}
        end)

      {roots, {overrides, kept}} =
        retain(form.roots, form.nodes, fields, {overrides, %{}})

      if roots == [] do
        {:ok, {nil, overrides}}
      else
        form_value =
          form.form
          |> Map.put("Fields", roots)
          |> update_optional("DA", canonical_appearance(appearance))
          |> update_optional("DR", resources)
          |> update_optional("CO", Enum.filter(order, &Map.has_key?(kept, &1)))

        form_value =
          if Map.has_key?(source.context, :approval_fields) do
            if Enum.any?(form.fields, &(&1.type == :signature and Map.has_key?(kept, &1.ref))),
              do: Map.put(form_value, "SigFlags", 1),
              else: Map.delete(form_value, "SigFlags")
          else
            form_value
          end

        named_roots = Map.take(form.named_roots, Map.keys(kept))

        with {:ok, {form_value, overrides}} <-
               FormTextValidator.prepare(
                 source.document,
                 form_value,
                 overrides,
                 source.declaration.version,
                 target,
                 Enum.map(pages, fn {ref, _, _} -> {:page, ref} end)
               ) do
          {:ok,
           {%{
              dictionary: form_value,
              named_roots: named_roots,
              retained: Map.take(form.field_names, Map.keys(kept)),
              terminals:
                for(
                  field <- form.fields,
                  Map.has_key?(kept, field.ref),
                  into: %{},
                  do: {field.ref, {field.type, field.flags}}
                ),
              resource_document: if(resources, do: source.document)
            }, overrides}}
        end
      end
    else
      false -> invalid("AcroForm /CO must be an array")
      error -> error
    end
  end

  # Preserve the annotation position and appearance without retaining an
  # interactive signature widget or its signature dictionary.
  defp unsigned_widgets(source, fields, pages, overrides) do
    case Map.fetch(source.context, :approval_fields) do
      :error ->
        {:ok, overrides}

      {:ok, bindings} ->
        selected = MapSet.new(pages, &elem(&1, 1))

        widgets =
          for field <- fields,
              Map.has_key?(bindings, field.ref),
              widget <- field.widgets,
              MapSet.member?(selected, widget.page),
              do: widget

        with {:ok, overrides, removed} <-
               Enum.reduce_while(widgets, {:ok, overrides, MapSet.new()}, fn widget,
                                                                             {:ok, overrides,
                                                                              removed} ->
                 case signature_artwork(source.document, widget) do
                   {:ok, nil} ->
                     {:cont, {:ok, overrides, MapSet.put(removed, widget.ref)}}

                   {:ok, stamp} ->
                     {:cont, {:ok, Map.put(overrides, elem(widget.ref, 1), stamp), removed}}

                   failure ->
                     {:halt, failure}
                 end
               end) do
          overrides =
            Enum.reduce(pages, overrides, fn {page, _, dictionary}, overrides ->
              annots =
                Enum.reject(Map.get(dictionary, "Annots", []), &MapSet.member?(removed, &1))

              Map.put(overrides, page, update_optional(dictionary, "Annots", annots))
            end)

          {:ok, overrides}
        end
    end
  end

  defp signature_artwork(document, widget) do
    [left, bottom, right, top] = widget.rect

    cond do
      left == right or bottom == top or Bitwise.band(widget.flags, 2) != 0 ->
        {:ok, nil}

      widget.dictionary["StructParent"] != nil ->
        unsupported("cannot preserve a tagged signature widget as unsigned artwork")

      true ->
        normal =
          if widget.states == [], do: widget.ap["N"], else: widget.normal[widget.appearance_state]

        with true <- match?({:ref, _}, normal),
             {:ok, stream} <- PdfValidator.validate_stream(document, normal),
             true <- PdfValidator.named?(document, stream.dictionary["Subtype"], "Form") do
          stamp =
            widget.dictionary
            |> Map.take(~w(Rect P F OC NM M))
            |> Map.merge(%{
              "Type" => {:name, "Annot"},
              "Subtype" => {:name, "Stamp"},
              "AP" => %{"N" => {:ref, stream.ref}}
            })

          {:ok, stamp}
        else
          {:error, _} = failure ->
            failure

          false ->
            unsupported(
              "visible signature widget requires a normal Form appearance for an unsigned copy"
            )
        end
    end
  end

  # Default appearance strings contain PDF drawing operators. Compare their bytes.
  defp canonical_appearance(value) do
    case value do
      {:hex, bytes} -> {:string, bytes}
      other -> other
    end
  end

  defp retain(refs, nodes, fields, state) do
    {refs, state} =
      Enum.reduce(refs, {[], state}, fn ref, {refs, state} ->
        case retain_node(ref, nodes, fields, state) do
          {:keep, state} -> {[ref | refs], state}
          :drop -> {refs, state}
        end
      end)

    {Enum.reverse(refs), state}
  end

  defp retain_node({:ref, ref} = field, nodes, fields, {overrides, kept}) do
    node = Map.fetch!(nodes, field)

    {kids, {overrides, kept}, keep?, alignment} =
      case fields[field] do
        {_name, [], false, _alignment} ->
          {[], {overrides, kept}, false, nil}

        {_name, widgets, _unbound, alignment} ->
          kids = Enum.reject(widgets, &(&1 == field))
          kept = Enum.reduce(kids, kept, &Map.put(&2, &1, true))
          {kids, {overrides, kept}, true, alignment}

        nil ->
          {kids, state} = retain(node["Kids"], nodes, fields, {overrides, kept})
          {kids, state, kids != [], nil}
      end

    if keep? do
      dictionary = overrides |> Map.get(ref, node) |> update_optional("Kids", kids)
      # Each field must retain its alignment even when the output has other form defaults.
      dictionary =
        if alignment in [1, 2], do: Map.put(dictionary, "Q", alignment), else: dictionary

      {:keep, {Map.put(overrides, ref, dictionary), Map.put(kept, field, true)}}
    else
      :drop
    end
  end

  defp resources(document, resource) do
    with {:ok, dictionary} <- PdfValidator.resolve(document, resource, missing_reference: :null) do
      case dictionary do
        nil ->
          {:ok, nil}

        dictionary when is_map(dictionary) ->
          Enum.reduce_while(dictionary, {:ok, %{}}, fn {name, value}, {:ok, acc} ->
            case PdfValidator.resolve(document, value) do
              {:ok, resolved} -> {:cont, {:ok, Map.put(acc, name, resolved)}}
              error -> {:halt, error}
            end
          end)

        _ ->
          invalid("AcroForm /DR must be a dictionary")
      end
    end
  end

  @doc "Names independent field trees and confines reset and submit actions to their source form."
  @spec prepare_merge_fields([map()], PdfVersionValidator.target()) ::
          {:ok, [map()]} | {:error, Diagnostics.detailed_error()}
  def prepare_merge_fields(inputs, target) do
    if length(inputs) > 1 and Enum.any?(inputs, &(&1[:form] || &1.action_pages != [])) do
      PdfValidator.with_reader_budget(fn ->
        names =
          Enum.map(inputs, fn input ->
            if input[:form], do: Enum.uniq(Map.values(input.form.named_roots)), else: []
          end)

        counts = names |> List.flatten() |> Enum.frequencies()

        {renames, _} =
          names
          |> Enum.with_index(1)
          |> Enum.map_reduce(MapSet.new(Map.keys(counts)), fn {roots, index}, used ->
            Enum.reduce(Enum.sort(roots), {%{}, used}, fn name, {renames, used} ->
              if counts[name] > 1 do
                chosen = available_name("#{name}_#{index}", used, 1)
                {Map.put(renames, name, chosen), MapSet.put(used, chosen)}
              else
                {renames, used}
              end
            end)
          end)

        planned = Enum.zip(inputs, renames)

        all_fields =
          for {input, changes} <- planned,
              form = input[:form],
              {ref, _type_and_flags} <- form.terminals do
            name = form.retained[ref]
            PdfValidator.charge_reader_budget(:max_work, byte_size(name) + 1)
            InfoCodec.encode_text(renamed_name(name, changes))
          end

        Enum.reduce_while(planned, {:ok, []}, fn {input, changes}, {:ok, acc} ->
          case prepare_input_actions(input, changes, target, all_fields) do
            {:ok, input} -> {:cont, {:ok, [input | acc]}}
            failure -> {:halt, failure}
          end
        end)
        |> case do
          {:ok, reversed} -> {:ok, Enum.reverse(reversed)}
          failure -> failure
        end
      end)
    else
      {:ok, inputs}
    end
  end

  defp available_name(base, used, attempt) do
    PdfValidator.charge_reader_budget(:max_work, 1)
    candidate = if attempt == 1, do: base, else: "#{base}_#{attempt}"

    if MapSet.member?(used, candidate),
      do: available_name(base, used, attempt + 1),
      else: candidate
  end

  defp prepare_input_actions(input, renames, target, all_fields) do
    form =
      input[:form] ||
        %{
          dictionary: %{"Fields" => []},
          named_roots: %{},
          retained: %{},
          terminals: %{}
        }

    # Read the retained object values after version conversion and page selection.
    objects =
      Map.new(input.objects, fn object ->
        {{object.obj, object.gen}, %{value: Map.get(object, :value_override, object.value)}}
      end)

    document = %{objects: objects}

    overrides =
      for {{:ref, ref}, name} <- form.named_roots, renamed = renames[name], into: %{} do
        {ref, Map.put(objects[ref].value, "T", InfoCodec.encode_text(renamed))}
      end

    owners = for {{:ref, ref}, _} <- form.retained, into: %{}, do: {ref, true}

    convert =
      if map_size(renames) == 0,
        do: &{:ok, &1},
        else: &rename_target(document, &1, renames, target, true)

    with {:ok, overrides} <-
           FormActionValidator.prepare(
             document,
             input.action_pages,
             owners,
             overrides,
             convert,
             rename_fields: map_size(renames) > 0,
             attachment_keys: Map.get(input, :attachment_keys, %{}),
             field_scope: {form, target, all_fields}
           ) do
      objects =
        Enum.map(input.objects, fn object ->
          case Map.fetch(overrides, {object.obj, object.gen}) do
            {:ok, value} -> Map.put(object, :value_override, value)
            :error -> object
          end
        end)

      {:ok, %{input | objects: objects}}
    end
  end

  defp rename_target(document, entry, renames, target, allow_array) do
    PdfValidator.charge_reader_budget(:max_work, 1)

    with {:ok, value} <- PdfValidator.resolve(document, entry) do
      case value do
        {kind, bytes} when kind in [:string, :hex] ->
          PdfValidator.charge_reader_budget(:max_work, byte_size(bytes))

          with {:ok, name} <- InfoCodec.decode_text_for_version(bytes, target) do
            replacement = renamed_name(name, renames)
            {:ok, if(replacement == name, do: entry, else: InfoCodec.encode_text(replacement))}
          else
            :error -> invalid("invalid text encoding in named form action target")
          end

        entries when is_list(entries) and allow_array ->
          Enum.reduce_while(entries, {:ok, []}, fn child, {:ok, acc} ->
            case rename_target(document, child, renames, target, false) do
              {:ok, child} -> {:cont, {:ok, [child | acc]}}
              failure -> {:halt, failure}
            end
          end)
          |> case do
            {:ok, reversed} ->
              updated = Enum.reverse(reversed)
              {:ok, if(updated == entries, do: entry, else: updated)}

            failure ->
              failure
          end

        _ ->
          {:ok, entry}
      end
    end
  end

  defp renamed_name(name, renames) do
    [root | rest] = :binary.split(name, ".")

    cond do
      Map.has_key?(renames, name) -> renames[name]
      Map.has_key?(renames, root) -> Enum.join([renames[root] | rest], ".")
      true -> name
    end
  end

  @doc false
  @spec combine([{map(), pos_integer()}]) ::
          {:ok, map() | nil} | {:error, Diagnostics.detailed_error()}
  def combine(indexed) do
    forms = for {input, index} <- indexed, input[:form], do: {input, index}

    case forms do
      [] -> {:ok, nil}
      [{input, _}] -> {:ok, ObjectMapping.remap(input.form.dictionary, input.map)}
      _ -> PdfValidator.with_reader_budget(fn -> combine_forms(forms) end)
    end
  end

  defp combine_forms(forms) do
    resources =
      for {input, _index} <- forms,
          {_category, aliases} <- input.form.dictionary["DR"] || %{},
          is_map(aliases),
          {_name, value} <- aliases,
          into: %{},
          do: {ObjectMapping.remap(value, input.map), {input.form.resource_document, value}}

    Enum.reduce_while(forms, {:ok, %{"Fields" => []}}, fn {input, index}, {:ok, acc} ->
      form = ObjectMapping.remap(input.form.dictionary, input.map)

      case combine_dictionaries(acc, Map.delete(form, "Q"), resources) do
        {:ok, combined} ->
          {:cont, {:ok, combined}}

        {:conflict, key} ->
          {:halt, unsupported("merge input #{index} has incompatible AcroForm /#{key} settings")}
      end
    end)
  end

  defp combine_dictionaries(left, right, resources) do
    Enum.reduce_while(right, {:ok, left}, fn {key, value}, {:ok, acc} ->
      case Map.fetch(acc, key) do
        {:ok, previous} when key in ["Fields", "CO"] ->
          {:cont, {:ok, Map.put(acc, key, previous ++ value)}}

        {:ok, previous} when key == "SigFlags" and is_integer(previous) and is_integer(value) ->
          {:cont, {:ok, Map.put(acc, key, Bitwise.bor(previous, value))}}

        {:ok, ^value} ->
          {:cont, {:ok, acc}}

        {:ok, previous} when key == "DR" ->
          case merge_resources(previous, value, resources) do
            {:ok, resources} -> {:cont, {:ok, Map.put(acc, key, resources)}}
            :conflict -> {:halt, {:conflict, key}}
          end

        {:ok, _previous} ->
          {:halt, {:conflict, key}}

        :error ->
          {:cont, {:ok, Map.put(acc, key, value)}}
      end
    end)
  end

  defp merge_resources(previous, value, resources) do
    Enum.reduce_while(value, {:ok, previous}, fn {key, value}, {:ok, acc} ->
      case Map.fetch(acc, key) do
        {:ok, ^value} ->
          {:cont, {:ok, acc}}

        {:ok, existing} when is_map(existing) and is_map(value) ->
          if Enum.any?(value, fn {alias_name, resource} ->
               Map.has_key?(existing, alias_name) and
                 not same_resource?(existing[alias_name], resource, resources)
             end) do
            {:halt, :conflict}
          else
            {:cont, {:ok, Map.put(acc, key, Map.merge(existing, value))}}
          end

        {:ok, _existing} ->
          {:halt, :conflict}

        :error ->
          {:cont, {:ok, Map.put(acc, key, value)}}
      end
    end)
  end

  defp same_resource?(left, right, resources) do
    if left == right do
      true
    else
      {left_document, left_value} = Map.fetch!(resources, left)
      {right_document, right_value} = Map.fetch!(resources, right)

      case PdfValidator.value_signature(left_document, left_value) do
        {:ok, signature} ->
          PdfValidator.value_signature(right_document, right_value) == {:ok, signature}

        :unresolved ->
          false
      end
    end
  end

  defp update_optional(dictionary, key, value) do
    if value in [nil, []], do: Map.delete(dictionary, key), else: Map.put(dictionary, key, value)
  end

  defp invalid(message), do: Diagnostics.error(:form, :invalid_pdf_input, message)
  defp unsupported(message), do: Diagnostics.error(:form, :unsupported_pdf_feature, message)
end
