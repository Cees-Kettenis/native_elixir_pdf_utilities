defmodule NativeElixirPdfUtilities.Validators.AssemblyFormValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.ObjectMapping

  alias NativeElixirPdfUtilities.Validators.{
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
         {:ok, order} <- PdfValidator.optional_entry(source.document, form.form, "CO", []),
         true <- is_list(order) do
      selected = Map.new(pages, fn {_, page, _} -> {page, true} end)

      fields =
        Map.new(form.fields, fn field ->
          retained =
            field.widgets |> Enum.filter(&Map.has_key?(selected, &1.page)) |> Enum.map(& &1.ref)

          alignment = if field.type in [:text, :choice], do: Map.get(field.effective, "Q", 0)
          {field.ref, {field.name, retained, field.widgets == [], alignment}}
        end)

      {roots, {overrides, kept}} =
        retain(form.roots, form.nodes, fields, {overrides, %{}})

      if roots == [] do
        {:ok, {nil, overrides}}
      else
        form_value =
          form.form
          |> Map.put("Fields", roots)
          |> update_optional("DR", resources)
          |> update_optional("CO", Enum.filter(order, &Map.has_key?(kept, &1)))

        names = for {ref, {name, _, _, _}} <- fields, Map.has_key?(kept, ref), do: name

        with {:ok, {form_value, overrides}} <-
               FormTextValidator.prepare(
                 source.document,
                 form_value,
                 overrides,
                 source.declaration.version,
                 target,
                 Enum.map(pages, fn {ref, _, _} -> {:page, ref} end)
               ) do
          {:ok, {%{dictionary: form_value, names: names, retained: kept}, overrides}}
        end
      end
    else
      false -> invalid("AcroForm /CO must be an array")
      error -> error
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

  @doc false
  @spec combine([{map(), pos_integer()}]) ::
          {:ok, map() | nil} | {:error, Diagnostics.detailed_error()}
  def combine(indexed) do
    forms =
      for {input, index} <- indexed, form = Map.get(input, :form) do
        {ObjectMapping.remap(form.dictionary, input.map), form.names, index}
      end

    case forms do
      [] -> {:ok, nil}
      [{form, _, _}] -> {:ok, form}
      forms -> combine_forms(forms)
    end
  end

  defp combine_forms(forms) do
    Enum.reduce_while(forms, {:ok, {%{"Fields" => []}, %{}}}, fn {form, names, index},
                                                                 {:ok, {acc, seen}} ->
      case Enum.find(names, &Map.has_key?(seen, &1)) do
        nil ->
          case combine_dictionaries(acc, Map.delete(form, "Q")) do
            {:ok, acc} ->
              {:cont, {:ok, {acc, Enum.reduce(names, seen, &Map.put(&2, &1, index))}}}

            {:conflict, key} ->
              {:halt,
               unsupported("merge input #{index} has incompatible AcroForm /#{key} settings")}
          end

        name ->
          {:halt,
           unsupported(
             "field #{inspect(name)} occurs in merge input #{seen[name]} and merge input #{index}; rename one field before merging"
           )}
      end
    end)
    |> case do
      {:ok, {form, _seen}} -> {:ok, form}
      error -> error
    end
  end

  defp combine_dictionaries(left, right) do
    Enum.reduce_while(right, {:ok, left}, fn {key, value}, {:ok, acc} ->
      case Map.fetch(acc, key) do
        {:ok, previous} when key in ["Fields", "CO"] ->
          {:cont, {:ok, Map.put(acc, key, previous ++ value)}}

        {:ok, previous} when key == "SigFlags" and is_integer(previous) and is_integer(value) ->
          {:cont, {:ok, Map.put(acc, key, Bitwise.bor(previous, value))}}

        {:ok, ^value} ->
          {:cont, {:ok, acc}}

        {:ok, previous} when key == "DR" ->
          case merge_resources(previous, value) do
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

  defp merge_resources(previous, value) do
    Enum.reduce_while(value, {:ok, previous}, fn {key, value}, {:ok, acc} ->
      case Map.fetch(acc, key) do
        {:ok, ^value} ->
          {:cont, {:ok, acc}}

        {:ok, existing} when is_map(existing) and is_map(value) ->
          if Enum.any?(value, fn {alias_name, resource} ->
               Map.has_key?(existing, alias_name) and existing[alias_name] != resource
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

  defp update_optional(dictionary, key, value) do
    if value in [nil, []], do: Map.delete(dictionary, key), else: Map.put(dictionary, key, value)
  end

  defp invalid(message), do: Diagnostics.error(:form, :invalid_pdf_input, message)
  defp unsupported(message), do: Diagnostics.error(:form, :unsupported_pdf_feature, message)
end
