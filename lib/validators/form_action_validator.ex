defmodule NativeElixirPdfUtilities.Validators.FormActionValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Validators.PdfValidator

  # ResetForm and SubmitForm use the same /Fields array of fully qualified
  # names and indirect field references (ISO 32000-2, 12.7.6.2 and 12.7.6.3).
  @field_list_actions [{:name, "ResetForm"}, {:name, "SubmitForm"}]

  @edges %{
    catalog: [
      {"OpenAction", :action},
      {"AA", :additional},
      {"Outlines", :outline},
      {"Names", :names}
    ],
    names: [{"JavaScript", :name_tree}],
    name_tree: [{"Kids", :branches}, {"Names", :named_actions}],
    navigation: [{"NA", :action}, {"PA", :action}, {"Next", :navigation}, {"Prev", :navigation}],
    outline: [{"First", :outline}, {"Next", :outline}, {"A", :action}],
    page: [{"Annots", :annotations}, {"AA", :additional}, {"PresSteps", :navigation}],
    owner: [{"A", :action}, {"AA", :additional}],
    action: [{"Next", :next}]
  }

  @element_role %{
    annotations: :owner,
    next: :action,
    branches: :name_tree,
    named_actions: :action
  }

  @doc "Converts named reset and submit targets reached from retained pages, fields and catalog actions."
  @spec prepare(map(), [{atom(), PdfValidator.ref()}], map(), map(), (PdfValidator.value() ->
                                                                        {:ok,
                                                                         PdfValidator.value()}
                                                                        | {:error,
                                                                           Diagnostics.detailed_error()})) ::
          {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def prepare(document, roots, fields, overrides, convert) do
    pending = Enum.reduce(fields, roots, fn {ref, _}, acc -> [{:owner, ref} | acc] end)
    {:ok, visit_pending(document, pending, %{}, overrides, convert)}
  catch
    {:form_action_error, error} -> error
  end

  # Indirect edges are queued. Long sibling lists and shared or cyclic action
  # graphs do not recurse on the call stack or expand the output.
  defp visit_pending(document, pending, seen, overrides, convert) do
    case pending do
      [] ->
        overrides

      [{role, ref} = node | rest] ->
        PdfValidator.charge_reader_budget(:max_work, 1)

        if Map.has_key?(seen, node) do
          visit_pending(document, rest, seen, overrides, convert)
        else
          value =
            Map.get_lazy(overrides, ref, fn ->
              result!(PdfValidator.resolve(document, {:ref, ref}, missing_reference: :null))
            end)

          {updated, rest} = visit(document, value, role, rest, convert, 0)
          overrides = if updated == value, do: overrides, else: Map.put(overrides, ref, updated)
          visit_pending(document, rest, Map.put(seen, node, true), overrides, convert)
        end
    end
  end

  defp visit(document, value, role, pending, convert, depth) do
    PdfValidator.charge_reader_budget(:max_work, 1)

    case value do
      {:ref, ref} ->
        {value, [{role, ref} | pending]}

      list when is_list(list) and is_map_key(@element_role, role) ->
        # Name-tree keys are strings and therefore pass through unchanged.
        child = Map.fetch!(@element_role, role)
        Enum.map_reduce(list, pending, &visit(document, &1, child, &2, convert, depth + 1))

      dictionary when is_map(dictionary) ->
        result!(PdfValidator.validate_value_depth(depth))
        role = if role == :next, do: :action, else: role

        dictionary =
          if role == :action and Map.has_key?(dictionary, "Fields") and
               result!(PdfValidator.resolve(document, dictionary["S"])) in @field_list_actions do
            Map.update!(dictionary, "Fields", &result!(convert.(&1)))
          else
            dictionary
          end

        edges =
          if role == :additional,
            do: Enum.map(Map.keys(dictionary), &{&1, :action}),
            else: Map.get(@edges, role, [])

        Enum.reduce(edges, {dictionary, pending}, fn {key, child}, {acc, pending} ->
          case Map.fetch(acc, key) do
            {:ok, entry} ->
              {updated, pending} = visit(document, entry, child, pending, convert, depth + 1)
              {Map.put(acc, key, updated), pending}

            :error ->
              {acc, pending}
          end
        end)

      _ ->
        {value, pending}
    end
  end

  defp result!(result) do
    case result do
      {:ok, value} -> value
      :ok -> :ok
      {:error, _} = error -> throw({:form_action_error, error})
    end
  end
end
