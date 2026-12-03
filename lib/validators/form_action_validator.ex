defmodule NativeElixirPdfUtilities.Validators.FormActionValidator do
  @moduledoc false

  import Bitwise

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.InfoCodec
  alias NativeElixirPdfUtilities.Validators.PdfValidator

  # ResetForm and SubmitForm use the same /Fields array of fully qualified
  # names and indirect field references (ISO 32000-2, 12.7.6.2 and 12.7.6.3).
  @field_list_actions [{:name, "ResetForm"}, {:name, "SubmitForm"}]

  # ISO 32000-1, Table 237. IncludeAppendSaves, IncludeAnnotations and
  # EmbedForm can carry document data outside the selected fields in FDF.
  @fdf_document_flags 64 ||| 128 ||| 8192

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
    action: [{"Next", :action}]
  }

  @element_role %{
    annotations: :owner,
    action: :action,
    branches: :name_tree,
    named_actions: :action
  }

  @doc "Identifies pages with entries that can lead to form actions during assembly."
  @spec page_roots([map()]) :: [{:page, PdfValidator.ref()}]
  def page_roots(pages) do
    for page <- pages,
        Enum.any?(@edges.page, fn {key, _} -> Map.has_key?(page.dictionary, key) end),
        do: {:page, page.ref}
  end

  @doc "Updates named action targets reached from retained pages, fields and catalog actions."
  @spec prepare(
          map(),
          [{atom(), PdfValidator.ref()}],
          map(),
          map(),
          (PdfValidator.value() ->
             {:ok, PdfValidator.value()} | {:error, Diagnostics.detailed_error()}),
          keyword()
        ) :: {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def prepare(document, roots, fields, overrides, convert, opts \\ []) do
    pending = Enum.reduce(fields, roots, fn {ref, _}, acc -> [{:owner, ref} | acc] end)

    scope = opts[:field_scope]
    attachment_keys = Keyword.get(opts, :attachment_keys, %{})

    update_action = fn dictionary ->
      case result!(PdfValidator.resolve(document, dictionary["S"])) do
        action when action in @field_list_actions and not is_nil(scope) ->
          scope_fields(document, scope, action, dictionary)

        action when action in @field_list_actions and is_map_key(dictionary, "Fields") ->
          Map.update!(dictionary, "Fields", &result!(convert.(&1)))

        {:name, "Hide"} when is_map_key(dictionary, "T") ->
          Map.update!(dictionary, "T", &result!(convert.(&1)))

        {:name, "GoToE"} when map_size(attachment_keys) > 0 ->
          rename_embedded_target(document, dictionary, attachment_keys)

        {:name, "JavaScript"} when map_size(attachment_keys) > 0 ->
          fail_action!(
            :unsupported_pdf_feature,
            "cannot rename embedded file keys while retaining a JavaScript action"
          )

        {:name, name} when name in ["JavaScript", "ImportData"] ->
          if opts[:rename_fields] do
            fail_action!(
              :unsupported_pdf_feature,
              "cannot rename form fields while retaining the #{name} action"
            )
          else
            dictionary
          end

        _ ->
          dictionary
      end
    end

    {:ok, visit_pending(document, pending, %{}, overrides, update_action)}
  catch
    {:form_action_error, error} -> error
  end

  # A /GoToE target names a child in its parent's EmbeddedFiles tree. Only
  # rename a step taken from this PDF, including after returning from a child.
  defp rename_embedded_target(document, action, keys) do
    if is_nil(result!(PdfValidator.resolve(document, action["F"], missing_reference: :null))) and
         Map.has_key?(action, "T") do
      Map.update!(action, "T", &rename_target_path(document, &1, keys, 0, 0))
    else
      action
    end
  end

  defp rename_target_path(document, entry, keys, level, depth) do
    result!(PdfValidator.validate_value_depth(depth))
    PdfValidator.charge_reader_budget(:max_work, 1)

    with target when is_map(target) <- result!(PdfValidator.resolve(document, entry)),
         {:name, direction} when direction in ["C", "P"] <-
           result!(PdfValidator.resolve(document, target["R"])) do
      child = direction == "C"

      updated =
        with true <- child and level == 0,
             {kind, bytes} when kind in [:hex, :string] <-
               result!(PdfValidator.resolve(document, target["N"])),
             {:ok, replacement} <- Map.fetch(keys, bytes) do
          Map.put(target, "N", {:hex, replacement})
        else
          _ -> target
        end

      next_level = if child, do: level + 1, else: level - 1

      updated =
        if next_level >= 0 and Map.has_key?(updated, "T") do
          Map.update!(
            updated,
            "T",
            &rename_target_path(document, &1, keys, next_level, depth + 1)
          )
        else
          updated
        end

      if updated == target, do: entry, else: updated
    else
      _ -> entry
    end
  end

  defp scope_fields(document, scope, action, dictionary) do
    flags = result!(PdfValidator.optional_entry(document, dictionary, "Flags", 0))

    unless is_integer(flags) and flags >= 0 do
      fail_action!(:invalid_pdf_input, "form action requires a non-negative integer /Flags")
    end

    submit = action == {:name, "SubmitForm"}
    fdf = (flags &&& (4 ||| 32 ||| 256)) == 0

    if submit and ((flags &&& 256) != 0 or (fdf and (flags &&& @fdf_document_flags) != 0)) do
      fail_action!(
        :unsupported_pdf_feature,
        "document-wide SubmitForm data cannot be confined to its merge input"
      )
    end

    case scope do
      {_, _, []} -> dictionary
      _ -> select_fields(document, scope, dictionary, flags, submit, fdf)
    end
  end

  defp select_fields(document, {form, target, all_fields}, dictionary, flags, submit, fdf) do
    entries = result!(PdfValidator.optional_entry(document, dictionary, "Fields", nil))

    unless is_nil(entries) or is_list(entries) do
      fail_action!(:invalid_pdf_input, "form action requires an array /Fields")
    end

    selectors =
      MapSet.new(entries || [], fn entry ->
        PdfValidator.charge_reader_budget(:max_work, 1)

        case result!(PdfValidator.resolve(document, entry)) do
          {kind, bytes} when kind in [:string, :hex] ->
            PdfValidator.charge_reader_budget(:max_work, byte_size(bytes))

            case InfoCodec.decode_text_for_version(bytes, target) do
              {:ok, name} ->
                name

              :error ->
                fail_action!(
                  :invalid_pdf_input,
                  "invalid text encoding in named form action target"
                )
            end

          _ ->
            entry
        end
      end)

    exclude = entries != nil and (flags &&& 1) != 0

    select = fn matched, type, field_flags ->
      matched != exclude and
        (not submit or
           ((field_flags &&& 4) == 0 and (entries != nil or not fdf or type != :pushbutton)))
    end

    refs =
      collect_fields(
        form.dictionary["Fields"],
        form,
        document,
        selectors,
        is_nil(entries),
        select,
        []
      )

    # Some viewers treat an empty inclusion array as "all fields". Excluding
    # every output terminal also preserves an empty selection in those viewers.
    {fields, bits} =
      if refs == [] do
        Enum.each(all_fields, fn {_, bytes} ->
          PdfValidator.charge_reader_budget(:max_work, byte_size(bytes) + 1)
        end)

        {all_fields, flags ||| 1}
      else
        {Enum.reverse(refs), flags &&& bnot(1)}
      end

    updated = Map.put(dictionary, "Fields", fields)
    if bits == flags, do: updated, else: Map.put(updated, "Flags", bits)
  end

  defp collect_fields(refs, form, document, selectors, inherited, select, acc) do
    Enum.reduce(refs, acc, fn {:ref, ref} = field, acc ->
      PdfValidator.charge_reader_budget(:max_work, 1)

      matched =
        inherited or MapSet.member?(selectors, field) or
          MapSet.member?(selectors, form.retained[field])

      case form.terminals[field] do
        {type, flags} ->
          if select.(matched, type, flags), do: [field | acc], else: acc

        nil ->
          collect_fields(
            document.objects[ref].value["Kids"],
            form,
            document,
            selectors,
            matched,
            select,
            acc
          )
      end
    end)
  end

  # Indirect edges are queued. Long sibling lists and shared or cyclic action
  # graphs do not recurse on the call stack or expand the output.
  defp visit_pending(document, pending, seen, overrides, update_action) do
    case pending do
      [] ->
        overrides

      [{role, ref} = node | rest] ->
        PdfValidator.charge_reader_budget(:max_work, 1)

        if Map.has_key?(seen, node) do
          visit_pending(document, rest, seen, overrides, update_action)
        else
          value =
            Map.get_lazy(overrides, ref, fn ->
              result!(PdfValidator.resolve(document, {:ref, ref}, missing_reference: :null))
            end)

          {updated, rest} = visit(document, value, role, rest, update_action, 0)
          overrides = if updated == value, do: overrides, else: Map.put(overrides, ref, updated)
          visit_pending(document, rest, Map.put(seen, node, true), overrides, update_action)
        end
    end
  end

  defp visit(document, value, role, pending, update_action, depth) do
    PdfValidator.charge_reader_budget(:max_work, 1)

    case value do
      {:ref, ref} ->
        {value, [{role, ref} | pending]}

      list when is_list(list) and is_map_key(@element_role, role) ->
        # Name-tree keys are strings and therefore pass through unchanged.
        child = Map.fetch!(@element_role, role)
        Enum.map_reduce(list, pending, &visit(document, &1, child, &2, update_action, depth + 1))

      dictionary when is_map(dictionary) ->
        result!(PdfValidator.validate_value_depth(depth))

        dictionary = if role == :action, do: update_action.(dictionary), else: dictionary

        edges =
          if role == :additional,
            do: Enum.map(Map.keys(dictionary), &{&1, :action}),
            else: Map.get(@edges, role, [])

        Enum.reduce(edges, {dictionary, pending}, fn {key, child}, {acc, pending} ->
          case Map.fetch(acc, key) do
            {:ok, entry} ->
              {updated, pending} =
                visit(document, entry, child, pending, update_action, depth + 1)

              {Map.put(acc, key, updated), pending}

            :error ->
              {acc, pending}
          end
        end)

      _ ->
        {value, pending}
    end
  end

  defp fail_action!(reason, message) do
    throw({:form_action_error, Diagnostics.error(:form, reason, message)})
  end

  defp result!(result) do
    case result do
      {:ok, value} -> value
      :ok -> :ok
      {:error, _} = error -> throw({:form_action_error, error})
    end
  end
end
