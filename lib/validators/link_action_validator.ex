defmodule NativeElixirPdfUtilities.Validators.LinkActionValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.{Diagnostics, Limits}
  alias NativeElixirPdfUtilities.Validators.{MergeValidator, OutlineValidator, PdfValidator}

  @doc "Resolves local link names and relative URIs against the catalog of each merge input."
  @spec normalize(PdfValidator.document(), map(), [MergeValidator.object_context()]) ::
          {:ok, [MergeValidator.object_context()]} | {:error, {atom(), map()}}
  def normalize(document, catalog, objects) do
    with {:ok, objects, []} <- normalize(document, catalog, objects, []), do: {:ok, objects}
  end

  @doc false
  @spec normalize(PdfValidator.document(), map(), [MergeValidator.object_context()], [
          OutlineValidator.imported_item()
        ]) ::
          {:ok, [MergeValidator.object_context()], [OutlineValidator.imported_item()]}
          | {:error, {atom(), map()}}
  def normalize(document, catalog, objects, outlines) do
    with {:ok, base} <- catalog_uri_base(document, catalog) do
      state = %{catalog: catalog, names: nil, base: base, actions: %{}}

      {objects, state} =
        Enum.map_reduce(objects, state, fn object, state ->
          {value, state} = normalize_links(document, object.value, state)
          {override(object, value), state}
        end)

      {outlines, state} = normalize_bookmarks(document, outlines, state)

      {:ok,
       Enum.map(objects, fn object ->
         case Map.fetch(state.actions, {object.obj, object.gen}) do
           {:ok, value} -> override(object, value)
           :error -> object
         end
       end), outlines}
    end
  catch
    {:link_error, error} -> error
  end

  defp normalize_bookmarks(document, items, state) do
    Enum.map_reduce(items, state, fn item, state ->
      {children, state} = normalize_bookmarks(document, item.children, state)
      item = %{item | children: children}

      case item do
        %{layer_action: action} ->
          {action, state} = rewrite_action(document, action, state, 0)
          {%{item | layer_action: action}, state}

        _ ->
          {item, state}
      end
    end)
  end

  defp override(object, value) do
    if value == object.value, do: object, else: Map.put(object, :value_override, value)
  end

  defp normalize_links(document, value, state) do
    case value do
      dictionary when is_map(dictionary) ->
        if link?(document, dictionary) do
          rewrite_link(document, dictionary, state)
        else
          Enum.reduce(dictionary, {dictionary, state}, fn {key, original}, {result, state} ->
            {value, state} = normalize_links(document, original, state)
            {if(value === original, do: result, else: Map.put(result, key, value)), state}
          end)
        end

      values when is_list(values) ->
        Enum.map_reduce(values, state, &normalize_links(document, &1, &2))

      _ ->
        {value, state}
    end
  end

  @doc "Filters one page's annotations and shares rewritten indirect actions across the selection."
  @spec select(PdfValidator.document(), PdfValidator.value(), map()) ::
          {:ok, PdfValidator.value(), map()} | {:error, {atom(), map()}}
  def select(document, annotations, state) do
    case annotations do
      nil ->
        {:ok, nil, state}

      annotations when is_list(annotations) ->
        {kept, state} =
          Enum.reduce(annotations, {[], state}, fn annotation, {kept, state} ->
            case select_annotation(document, annotation, state) do
              {:omit, state} -> {kept, state}
              {annotation, state} -> {[annotation | kept], state}
            end
          end)

        {:ok, if(kept == [], do: nil, else: Enum.reverse(kept)), state}

      _ ->
        annotation_error("page Annots entry must resolve to an array")
    end
  catch
    {:link_error, error} -> error
  end

  @doc "Projects the catalog's local opening destination through the selected pages."
  @spec select_open_action(PdfValidator.document(), map(), map()) ::
          {:ok, PdfValidator.value(), map()} | {:error, Diagnostics.detailed_error()}
  def select_open_action(document, catalog, state) do
    with {:ok, opening} <-
           PdfValidator.resolve(document, catalog["OpenAction"], missing_reference: :null) do
      opening_state =
        Map.merge(state, %{catalog: catalog, names: nil, local_opening: true, actions: %{}})

      {value, opening_state} =
        case opening do
          nil ->
            {nil, opening_state}

          destination when is_list(destination) ->
            {result, state} =
              rewrite_target(document, %{"D" => destination}, "D", destination, opening_state)

            {if(result == :omit, do: :omit, else: result["D"]), state}

          action when is_map(action) ->
            case PdfValidator.resolved_name?(document, action["S"], "GoTo") do
              true -> rewrite_action(document, action, opening_state, 0)
              false -> {nil, opening_state}
              {:error, _} = error -> throw({:link_error, error})
            end

          _ ->
            annotation_error(
              "catalog /OpenAction must be a destination array or action dictionary"
            )
        end

      actions =
        if value == :omit,
          do: state.actions,
          else: Map.merge(state.actions, opening_state.actions)

      {:ok, if(value == :omit, do: nil, else: value), %{state | actions: actions}}
    end
  catch
    {:link_error, error} -> error
  end

  defp select_annotation(document, annotation, state) do
    case PdfValidator.resolve(document, annotation) do
      {:ok, dictionary} when is_map(dictionary) ->
        {updated, state} =
          case link_value!(PdfValidator.resolve(document, dictionary["Subtype"])) do
            {:name, "Link"} -> rewrite_link(document, dictionary, state)
            {:name, "Widget"} -> rewrite_widget(document, dictionary, state)
            _ -> {dictionary, state}
          end

        case {annotation, updated} do
          {_, :omit} ->
            {:omit, state}

          {{:ref, ref}, value} when value != dictionary ->
            {annotation, put_in(state.annotations[ref], value)}

          {{:ref, _}, _} ->
            {annotation, state}

          _ ->
            {updated, state}
        end

      {:error, {:resource_limit_exceeded, _}} = error ->
        throw({:link_error, error})

      _ ->
        annotation_error("page annotation must resolve to a dictionary")
    end
  end

  defp link?(document, dictionary) do
    case PdfValidator.resolved_name?(document, dictionary["Subtype"], "Link") do
      {:error, _} = error -> throw({:link_error, error})
      result -> result
    end
  end

  defp rewrite_link(document, link, state) do
    case PdfValidator.link_destination(document, link) do
      {:ok, {:destination, target}} ->
        rewrite_target(document, link, "Dest", target, state)

      {:error, _} = error ->
        throw({:link_error, error})

      _ ->
        case Map.fetch(link, "A") do
          {:ok, value} ->
            {action, state} = rewrite_action(document, value, state, 0)
            {if(action == :omit, do: :omit, else: Map.put(link, "A", action)), state}

          :error ->
            {link, state}
        end
    end
  end

  # A widget remains a live field when its navigation target is removed.
  defp rewrite_widget(document, widget, state) do
    {updated, state} = rewrite_trigger(document, widget, "A", state)
    removed_primary = Map.has_key?(widget, "A") and not Map.has_key?(updated, "A")

    case widget["AA"] do
      nil ->
        {updated, state}

      entry ->
        {events, state} = widget_events(document, entry, removed_primary, state)
        {Map.put(updated, "AA", events), state}
    end
  end

  defp widget_events(document, entry, removed_primary, state) do
    case entry do
      {:ref, ref} when is_map_key(state.annotations, ref) ->
        events = state.annotations[ref]

        {if(removed_primary and is_map_key(events, "U"),
           do: Map.delete(events, "U"),
           else: entry
         ), state}

      _ ->
        case link_value!(PdfValidator.resolve(document, entry, missing_reference: :null)) do
          nil ->
            {entry, state}

          events when is_map(events) ->
            # /A takes precedence over /AA/U. If /A is removed, suppress /U
            # on this widget only; another widget may rely on the same dictionary.
            local_copy = removed_primary and Map.has_key?(events, "U")
            events = if local_copy, do: Map.delete(events, "U"), else: events

            {events, state} =
              Enum.reduce(~w(E X D U Fo Bl PO PC PV PI K F V C), {events, state}, fn key,
                                                                                     {acc, state} ->
                rewrite_trigger(document, acc, key, state)
              end)

            case entry do
              {:ref, ref} when not local_copy -> {entry, put_in(state.annotations[ref], events)}
              _ -> {events, state}
            end

          _ ->
            annotation_error("widget /AA must resolve to an additional-actions dictionary")
        end
    end
  end

  defp rewrite_trigger(document, dictionary, key, state) do
    case Map.fetch(dictionary, key) do
      {:ok, entry} ->
        {action, state} = rewrite_action(document, entry, state, 0)

        {if(action == :omit,
           do: Map.delete(dictionary, key),
           else: Map.put(dictionary, key, action)
         ), state}

      :error ->
        {dictionary, state}
    end
  end

  # Record each indirect object before visiting its children so shared actions
  # and /Next cycles retain their identity.
  defp rewrite_action(document, value, state, depth) do
    if depth > Limits.get(:max_depth) do
      throw(
        {:link_error,
         Diagnostics.error(
           :limits,
           :resource_limit_exceeded,
           "link action chain exceeds max_depth",
           operation: :merge,
           module: __MODULE__
         )}
      )
    end

    case value do
      {:ref, ref} ->
        case Map.fetch(state.actions, ref) do
          {:ok, :omit} ->
            {:omit, state}

          {:ok, _} ->
            {value, state}

          :error ->
            original = link_value!(PdfValidator.resolve(document, value))
            state = put_in(state.actions[ref], original)
            {action, state} = rewrite_action(document, original, state, depth + 1)
            {if(action == :omit, do: :omit, else: value), put_in(state.actions[ref], action)}
        end

      actions when is_list(actions) ->
        {rewritten, state} =
          Enum.map_reduce(actions, state, &rewrite_action(document, &1, &2, depth + 1))

        kept = Enum.reject(rewritten, &(&1 == :omit))
        {if(kept == [] and actions != [], do: :omit, else: kept), state}

      action when is_map(action) ->
        local_opening = Map.get(state, :local_opening, false)

        {action, state} =
          case link_value!(PdfValidator.resolve(document, action["S"])) do
            {:name, "GoTo"} ->
              target = link_value!(PdfValidator.resolve(document, action["D"]))
              rewrite_target(document, action, "D", target, state)

            _ when local_opening ->
              throw(
                {:link_error,
                 Diagnostics.error(
                   :document_structure,
                   :unsupported_pdf_feature,
                   "catalog /OpenAction contains a non-local action in its /Next chain"
                 )}
              )

            {:name, "URI"} ->
              state =
                Map.put_new_lazy(state, :base, fn ->
                  link_value!(catalog_uri_base(document, state.catalog))
                end)

              {if(state.base, do: rebase_uri(document, state.base, action), else: action), state}

            _ ->
              {action, state}
          end

        case action do
          %{"Next" => next} ->
            {next, state} = rewrite_action(document, next, state, depth + 1)

            {if(next == :omit,
               do: Map.delete(action, "Next"),
               else: Map.put(action, "Next", next)
             ), state}

          _ ->
            {action, state}
        end

      _ ->
        {value, state}
    end
  end

  defp rewrite_target(document, dictionary, key, target, state) do
    {dictionary, target, state} =
      case {state, target} do
        {%{catalog: catalog, names: names}, {kind, _}} when kind in [:name, :string, :hex] ->
          names =
            names ||
              link_value!(
                named_destination_result(OutlineValidator.named_destinations(document, catalog))
              )

          resolved =
            link_value!(
              named_destination_result(
                OutlineValidator.resolve_named_destination(document, target, names)
              )
            )

          {if(resolved, do: Map.put(dictionary, key, resolved), else: dictionary),
           resolved || target, %{state | names: names}}

        _ ->
          {dictionary, target, state}
      end

    case state do
      %{selected: selected, pages: pages} ->
        case target do
          [{:ref, ref} | _] ->
            cond do
              Map.has_key?(selected, ref) -> {dictionary, state}
              Map.has_key?(pages, ref) -> {:omit, state}
              true -> annotation_error("link destination references an unknown page")
            end

          {kind, _} when kind in [:name, :string, :hex] ->
            {:omit, state}

          _ ->
            annotation_error("link destination is malformed")
        end

      _ ->
        {dictionary, state}
    end
  end

  defp annotation_error(message) do
    throw(
      {:link_error,
       Diagnostics.error(:annotations, :invalid_pdf_input, message,
         operation: :assemble,
         module: __MODULE__
       )}
    )
  end

  defp catalog_uri_base(document, catalog) do
    with {:ok, uri} <- PdfValidator.resolve(document, catalog["URI"]),
         true <- is_map(uri),
         {:ok, {kind, bytes}} when kind in [:string, :hex] <-
           PdfValidator.resolve(document, uri["Base"]),
         {:ok, %URI{scheme: scheme} = base} when is_binary(scheme) <- URI.new(bytes) do
      {:ok, base}
    else
      {:error, {_reason, _diagnostic}} = error -> error
      _ -> {:ok, nil}
    end
  end

  # Name-tree failures belong to annotation import. Preserve resolution errors
  # from the link dictionary itself, including cycles in explicit destinations.
  defp named_destination_result(result) do
    case result do
      {:error, {reason, diagnostic}} ->
        stage = if reason == :resource_limit_exceeded, do: :limits, else: :annotations

        {:error,
         {reason, Map.merge(diagnostic, %{stage: stage, operation: :merge, module: __MODULE__})}}

      success ->
        success
    end
  end

  defp rebase_uri(document, base, action) do
    with {:ok, {kind, bytes}} when kind in [:string, :hex] <-
           PdfValidator.resolve(document, action["URI"]),
         {:ok, %URI{scheme: nil} = relative} <- URI.new(bytes) do
      Map.put(action, "URI", {kind, base |> URI.merge(relative) |> URI.to_string()})
    else
      {:error, {_, _}} = error -> throw({:link_error, error})
      _ -> action
    end
  end

  defp link_value!(result) do
    case result do
      {:ok, value} -> value
      {:error, _} = error -> throw({:link_error, error})
    end
  end
end
