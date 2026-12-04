defmodule NativeElixirPdfUtilities.Validators.AssemblyValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Pdf.ObjectMapping
  alias NativeElixirPdfUtilities.Limits
  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Validators.AssemblyAttachmentValidator
  alias NativeElixirPdfUtilities.Validators.AssemblyCatalogValidator
  alias NativeElixirPdfUtilities.Validators.AssemblyFormValidator
  alias NativeElixirPdfUtilities.Validators.FormActionValidator
  alias NativeElixirPdfUtilities.Validators.LinkActionValidator
  alias NativeElixirPdfUtilities.Validators.MergeValidator
  alias NativeElixirPdfUtilities.Validators.OutlineValidator
  alias NativeElixirPdfUtilities.Validators.PdfAnnotationValidator
  alias NativeElixirPdfUtilities.Validators.PdfColorValidator
  alias NativeElixirPdfUtilities.Validators.PdfValidator
  alias NativeElixirPdfUtilities.Validators.PdfVersionValidator
  alias NativeElixirPdfUtilities.Validators.RetainedTextValidator
  alias NativeElixirPdfUtilities.Validators.TaggedStructureValidator

  alias NativeElixirPdfUtilities.Validators.AssociatedFileValidator

  @doc "Validates the retained options and resolves the requested assembly target."
  @spec target(term(), [atom()]) ::
          {:ok, PdfVersionValidator.target()} | {:error, Diagnostics.detailed_error()}
  def target(options, allowed \\ [:pdf_version]) do
    if Keyword.keyword?(options) and
         Enum.all?(Keyword.keys(options), &(&1 in allowed)) and
         length(options) == length(Enum.uniq_by(options, &elem(&1, 0))) do
      PdfVersionValidator.target(options)
    else
      Diagnostics.error(:options, :invalid_options, "expected unique options #{inspect(allowed)}")
    end
  end

  @doc "Validates and remaps a complete rebuild, then prepares its header and trailer."
  @spec prepare_output([MergeValidator.input_context()], PdfVersionValidator.target(), keyword()) ::
          {:ok, {[MergeValidator.assembly_input()], map()}}
          | {:error, Diagnostics.detailed_error()}
  def prepare_output(inputs, target, opts \\ []) do
    with {:ok, catalog, page_intents} <-
           PdfColorValidator.plan_output_intents(inputs, target, opts),
         inputs = Enum.zip_with(inputs, page_intents, &apply_page_intents/2),
         {:ok, inputs} <- AssemblyAttachmentValidator.prepare(inputs, target),
         {:ok, inputs} <- AssemblyFormValidator.prepare_merge_fields(inputs, target),
         {:ok, inputs} <-
           MergeValidator.prepare_assembly_remapping(
             inputs,
             if(AssemblyCatalogValidator.has_info?(inputs), do: 4, else: 3)
           ),
         {:ok, {catalog_entries, info}} <- AssemblyCatalogValidator.combine(inputs, target, opts) do
      output_intents =
        case catalog do
          nil ->
            nil

          {index, intents} ->
            input = Enum.at(inputs, index)
            ObjectMapping.remap(intents, input.map)
        end

      {:ok,
       {inputs,
        %{
          version: PdfVersionValidator.format(target),
          id: PdfValidator.fresh_file_identifier(target),
          output_intents: output_intents,
          catalog: catalog_entries,
          info: info
        }}}
    end
  end

  @doc "Prepares the pages, objects and colour context retained by merge."
  @spec prepare_merge(PdfValidator.context(), PdfVersionValidator.target(), keyword()) ::
          {:ok, MergeValidator.input_context()} | {:error, Diagnostics.detailed_error()}
  def prepare_merge(context, target, opts) do
    with {:ok, context} <- RetainedTextValidator.for_rebuild(context, :all, target),
         {:ok, input} <- MergeValidator.prepare(context) do
      input = Map.put(input, :action_pages, FormActionValidator.page_roots(context.pages))

      if AssemblyCatalogValidator.relevant?(context) do
        source = selection_source(context, input)
        prepare_selection(source, Enum.to_list(1..length(context.pages)//1), %{}, target, opts)
      else
        prepare_plain_merge(context, input, target, opts)
      end
    end
  end

  defp prepare_plain_merge(context, input, target, opts) do
    with pages = retained_pages(Enum.with_index(context.pages, 1), %{}),
         {:ok, intents} <- prepare_page_features(context, context.document, pages, target, opts) do
      resources = Map.new(context.pages, &{&1.ref, &1.resources})

      case validate_object_features(context.document, input.objects, resources, target, opts) do
        :ok ->
          {:ok,
           Map.merge(input, %{
             output_intents: intents,
             tags: %{uncovered_pages: {context.document, pages}}
           })}

        {:error, {:unsupported_pdf_feature, %{stage: :version}}} ->
          # Merge can copy unused objects. Omit them if their version would
          # otherwise block a rebuild whose page dependencies fit the target.
          source = selection_source(context, input)
          prepare_selection(source, Enum.map(pages, &elem(&1, 1)), %{}, target, opts)

        {:error, _} = error ->
          error
      end
    end
  end

  @doc false
  @spec validate_output_size(non_neg_integer()) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_output_size(bytes) do
    limit = min(Limits.get(:max_output_bytes), Limits.get(:max_input_bytes))

    if bytes <= limit do
      :ok
    else
      Diagnostics.error(
        :assembly_write,
        :resource_limit_exceeded,
        "assembled PDF output requires #{bytes} bytes, exceeding min(max_output_bytes, max_input_bytes) (#{limit})",
        operation: :assemble,
        module: __MODULE__
      )
    end
  end

  @doc false
  @spec prepare(
          PdfValidator.context(),
          [pos_integer()],
          %{optional(pos_integer()) => integer()},
          PdfVersionValidator.target()
        ) ::
          {:ok, MergeValidator.input_context()}
          | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare(context, page_numbers, rotations, target) do
    with {:ok, source} <- prepare_source(context, page_numbers, target) do
      prepare_selection(source, page_numbers, rotations, target)
    end
  end

  @doc false
  @spec prepare_source(PdfValidator.context()) ::
          {:ok, map()} | {:error, {atom(), Diagnostics.diagnostic()}}
  @spec prepare_source(PdfValidator.context(), :all | Enumerable.t()) ::
          {:ok, map()} | {:error, {atom(), Diagnostics.diagnostic()}}
  @spec prepare_source(
          PdfValidator.context(),
          :all | Enumerable.t(),
          PdfVersionValidator.target()
        ) ::
          {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def prepare_source(context, selection \\ :all, target \\ {1, 7}) do
    with {:ok, context} <- RetainedTextValidator.for_rebuild(context, selection, target),
         {:ok, input} <- MergeValidator.prepare(context, selection) do
      {:ok, selection_source(context, input)}
    end
  end

  defp selection_source(context, input) do
    object_values =
      Map.new(input.objects, fn object ->
        {{object.obj, object.gen}, Map.get(object, :value_override, object.value)}
      end)

    document = %{
      context.document
      | objects:
          Map.new(context.document.objects, fn {ref, object} ->
            {ref, %{object | value: Map.get(object_values, ref, object.value)}}
          end)
    }

    %{
      input: input,
      context: context,
      document: document,
      catalog: context.catalog,
      declaration: context.declaration,
      object_values: object_values,
      objects: Map.new(input.objects, &{{&1.obj, &1.gen}, &1}),
      object_order:
        input.objects
        |> Enum.with_index()
        |> Map.new(fn {object, index} -> {{object.obj, object.gen}, index} end),
      pages:
        context.pages |> Enum.with_index(1) |> Map.new(fn {page, number} -> {number, page} end),
      page_tree_refs: Map.new(document.pages, &{&1.ref, true}),
      all_page_refs:
        input.objects
        |> Enum.filter(&page_object?(document, &1))
        |> Map.new(&{{&1.obj, &1.gen}, true})
    }
  end

  @doc false
  @spec prepare_selection(map(), [pos_integer()], map(), PdfVersionValidator.target(), keyword()) ::
          {:ok, MergeValidator.input_context()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_selection(source, page_numbers, rotations \\ %{}, target \\ {1, 7}, opts \\ []) do
    selected_pages = Enum.map(page_numbers, &Map.fetch!(source.pages, &1))

    with {:ok, {overrides, open_action}} <-
           page_overrides(
             source.document,
             source.catalog,
             source.object_values,
             selected_pages,
             source.input.inherited,
             rotations,
             source.page_tree_refs
           ),
         pages = retained_pages(Enum.zip(selected_pages, page_numbers), overrides),
         {:ok, {form, overrides}} <-
           AssemblyFormValidator.prepare(source, pages, overrides, target),
         pages =
           if(Map.has_key?(source.context, :approval_fields),
             do: retained_pages(Enum.zip(selected_pages, page_numbers), overrides),
             else: pages
           ),
         annotation_document =
           if(
             Map.has_key?(source.context, :approval_fields) or
               (form != nil and source.declaration.version != target),
             do: PdfValidator.with_object_values(source.document, overrides),
             else: source.document
           ),
         {:ok, intents} <- prepare_page_features(source, annotation_document, pages, target, opts),
         {:ok, features} <- AssemblyCatalogValidator.prepare(source, pages, target, opts),
         features = Map.put(features, :open_action, open_action),
         {:ok, {tags, overrides}} <-
           TaggedStructureValidator.prepare(source, pages, form, overrides, target, opts),
         feature_values = [
           AssemblyCatalogValidator.references(features),
           ObjectMapping.references(form && form.dictionary),
           ObjectMapping.references(tags.catalog)
         ],
         {:ok, objects} <-
           reachable_objects(
             source,
             overrides,
             selected_pages,
             intents,
             List.flatten(feature_values)
           ),
         :ok <- validate_unsigned_copy(source.context, objects),
         :ok <- validate_object_features(source.document, objects, %{}, target, opts) do
      selected_refs = Enum.map(selected_pages, & &1.ref)

      {:ok,
       Map.merge(source.input, %{
         objects: objects,
         pages: selected_refs,
         inherited: Map.take(source.input.inherited, selected_refs),
         outlines: OutlineValidator.remap_for_selection(source.input.outlines, page_numbers),
         output_intents: intents,
         catalog_features: features,
         form: form,
         tags: tags,
         attachment_document: if(features.attachments != [], do: source.document),
         metadata_document: if(features.metadata, do: source.document),
         source_version: source.declaration.version
       })}
    end
  end

  defp validate_unsigned_copy(context, objects) do
    with {:ok, bindings} <- Map.fetch(context, :approval_fields) do
      signatures = MapSet.new(Map.values(bindings))

      if Enum.any?(objects, &MapSet.member?(signatures, {:ref, {&1.obj, &1.gen}})),
        do:
          Diagnostics.error(
            :assembly,
            :unsupported_form,
            "retained content refers to the original approval signature"
          ),
        else: :ok
    else
      :error -> :ok
    end
  end

  defp retained_pages(pages, overrides) do
    Enum.map(pages, fn {page, number} ->
      {page.ref, number, Map.get(overrides, page.ref, page.dictionary)}
    end)
  end

  defp prepare_page_features(source, document, pages, target, opts) do
    with :ok <-
           PdfAnnotationValidator.validate_for_target(
             document,
             pages,
             source.declaration.version,
             target,
             opts
           ) do
      PdfColorValidator.prepare_output_intents(source, pages, target, opts)
    end
  end

  defp validate_object_features(document, objects, resources, target, opts) do
    with :ok <- AssociatedFileValidator.validate_objects(document, objects, target, opts),
         do: validate_colour_settings(document, objects, resources, target, opts)
  end

  defp validate_colour_settings(document, objects, resources, target, opts) do
    values =
      Stream.map(objects, fn object ->
        value = Map.get(object, :value_override, object.value)

        case Map.fetch(resources, {object.obj, object.gen}) do
          {:ok, inherited} -> Map.put(value, "Resources", inherited)
          :error -> value
        end
      end)

    PdfColorValidator.validate_values_for_target(document, values, target, opts)
  end

  defp apply_page_intents(input, %{catalog: catalog, pages: pages}) do
    if map_size(pages) == 0 do
      input
    else
      objects =
        Enum.map(input.objects, fn object ->
          case Map.fetch(pages, {object.obj, object.gen}) do
            {:ok, intents} ->
              value =
                object
                |> Map.get(:value_override, object.value)
                |> put_or_delete("OutputIntents", intents)

              Map.put(object, :value_override, value)

            :error ->
              object
          end
        end)

      input
      |> Map.put(:objects, objects)
      |> Map.put(:catalog_intents, catalog)
    end
  end

  defp page_overrides(
         document,
         catalog,
         object_values,
         selected_pages,
         inheritances,
         rotations,
         all_page_refs
       ) do
    selected_refs = Map.new(selected_pages, &{&1.ref, true})

    links = %{
      selected: selected_refs,
      pages: all_page_refs,
      actions: %{},
      annotations: %{},
      catalog: catalog,
      names: nil
    }

    selected_pages
    |> Enum.with_index(1)
    |> Enum.reduce_while({:ok, %{}, links}, fn {page, output_number}, {:ok, overrides, links} ->
      inherited = Map.fetch!(inheritances, page.ref)
      dictionary = Map.fetch!(object_values, page.ref)

      with {:ok, annotations} <- PdfValidator.optional_entry(document, dictionary, "Annots", nil),
           {:ok, annotations, links} <- LinkActionValidator.select(document, annotations, links) do
        rotation =
          Integer.mod((inherited.rotate_value || 0) + Map.get(rotations, output_number, 0), 360)

        dictionary =
          dictionary
          |> Map.put("Type", {:name, "Page"})
          |> Map.put("Parent", :generated_parent)
          |> Map.put("MediaBox", inherited.mediabox_value)
          |> put_or_delete("CropBox", inherited.cropbox_value)
          |> put_or_delete("Resources", inherited.resources_value)
          |> put_or_delete(
            "Rotate",
            rotation_value(inherited.rotate_value, rotation, rotations, output_number)
          )
          |> put_or_delete("Annots", annotations)

        {:cont, {:ok, Map.put(overrides, page.ref, dictionary), links}}
      else
        {:error, _error} = page_error -> {:halt, page_error}
      end
    end)
    |> case do
      {:ok, overrides, links} ->
        with {:ok, open_action, links} <-
               LinkActionValidator.select_open_action(document, catalog, links) do
          actions = Map.reject(links.actions, fn {_ref, value} -> value == :omit end)
          overrides = overrides |> Map.merge(links.annotations) |> Map.merge(actions)
          {:ok, overrides} = retain_annotation_relationships(document, selected_pages, overrides)
          {:ok, {overrides, open_action}}
        end

      error ->
        error
    end
  end

  defp retain_annotation_relationships(document, pages, overrides) do
    entries = Enum.flat_map(pages, &(overrides[&1.ref]["Annots"] || []))

    annotations =
      Map.new(entries, fn entry ->
        dictionary =
          case entry do
            {:ref, ref} -> Map.get(overrides, ref, get_in(document, [:objects, ref, :value]))
            direct -> direct
          end

        {entry, dictionary}
      end)

    removed =
      Map.new(annotations, fn {entry, dictionary} ->
        orphan? =
          case dictionary do
            %{"Subtype" => type, "Parent" => {:ref, _} = parent} ->
              PdfValidator.named?(document, type, "Popup") and
                not Map.has_key?(annotations, parent)

            _ ->
              false
          end

        {entry, orphan?}
      end)

    overrides =
      Enum.reduce(pages, overrides, fn page, overrides ->
        dictionary = Map.fetch!(overrides, page.ref)

        {kept, overrides} =
          dictionary
          |> Map.get("Annots", [])
          |> Enum.reject(&Map.fetch!(removed, &1))
          |> Enum.map_reduce(overrides, fn entry, overrides ->
            case Map.fetch!(annotations, entry) do
              original when is_map(original) ->
                updated = prune_annotation_relationships(original, annotations, removed)

                case entry do
                  {:ref, ref} when original != updated ->
                    {entry, Map.put(overrides, ref, updated)}

                  {:ref, _ref} ->
                    {entry, overrides}

                  _ ->
                    {updated, overrides}
                end

              _ ->
                {entry, overrides}
            end
          end)

        dictionary = put_or_delete(dictionary, "Annots", if(kept != [], do: kept))
        Map.put(overrides, page.ref, dictionary)
      end)

    {:ok, overrides}
  end

  defp prune_annotation_relationships(dictionary, annotations, removed) do
    updated =
      dictionary
      |> keep_annotation_reference("IRT", annotations, removed)
      |> keep_annotation_reference("Popup", annotations, removed)

    if Map.has_key?(dictionary, "IRT") and not Map.has_key?(updated, "IRT"),
      do: Map.delete(updated, "RT"),
      else: updated
  end

  defp keep_annotation_reference(dictionary, key, annotations, removed) do
    case dictionary[key] do
      {:ref, _ref} = entry ->
        if Map.has_key?(annotations, entry) and not Map.fetch!(removed, entry),
          do: dictionary,
          else: Map.delete(dictionary, key)

      _ ->
        dictionary
    end
  end

  defp rotation_value(original, rotation, rotations, output_number) do
    case is_nil(original) and not Map.has_key?(rotations, output_number) and rotation == 0 do
      true -> nil
      false -> rotation
    end
  end

  defp reachable_objects(source, overrides, selected_pages, intents, feature_refs) do
    selected_refs = Map.new(selected_pages, &{&1.ref, true})
    intent_refs = PdfColorValidator.output_intent_references(intents)

    with {:ok, bookmark_refs} <- bookmark_dependencies(source, selected_refs),
         {:ok, reachable} <-
           walk_references(
             Enum.map(selected_pages, & &1.ref) ++
               ObjectMapping.references(source.input.layers) ++
               intent_refs ++ feature_refs,
             bookmark_refs,
             source.objects,
             overrides,
             selected_refs,
             source.all_page_refs
           ) do
      prepared =
        reachable
        |> Map.keys()
        |> Enum.sort_by(&Map.fetch!(source.object_order, &1))
        |> Enum.map(&Map.fetch!(source.objects, &1))
        |> Enum.map(fn object ->
          case Map.fetch(overrides, {object.obj, object.gen}) do
            {:ok, value} -> Map.put(object, :value_override, value)
            :error -> object
          end
        end)

      {:ok, prepared}
    end
  end

  # Check the original bookmark graph before applying filtered annotation actions:
  # they can share an indirect action whose next page has been removed.
  defp bookmark_dependencies(source, selected_refs) do
    case ObjectMapping.references(source.input.outlines) do
      [] ->
        {:ok, %{}}

      refs ->
        with {:ok, seen} <-
               walk_references(
                 refs,
                 selected_refs,
                 source.objects,
                 %{},
                 selected_refs,
                 source.all_page_refs
               ) do
          {:ok, Map.drop(seen, Map.keys(selected_refs))}
        end
    end
  end

  defp walk_references(references, seen, objects, overrides, selected, all_pages) do
    case references do
      [] ->
        {:ok, seen}

      [ref | rest] ->
        cond do
          Map.has_key?(seen, ref) ->
            walk_references(rest, seen, objects, overrides, selected, all_pages)

          Map.has_key?(all_pages, ref) and not Map.has_key?(selected, ref) ->
            error(
              :page_dependencies,
              :unsupported_pdf_feature,
              "a retained object references page #{elem(ref, 0)}, which is not selected"
            )

          true ->
            case Map.fetch(objects, ref) do
              {:ok, object} ->
                nested_references =
                  case Map.fetch(overrides, ref) do
                    {:ok, value} ->
                      NativeElixirPdfUtilities.Pdf.ObjectMapping.references(value)

                    :error ->
                      NativeElixirPdfUtilities.Pdf.ObjectMapping.references(
                        Map.get(object, :value_override, object.value)
                      )
                  end

                walk_references(
                  nested_references ++ rest,
                  Map.put(seen, ref, true),
                  objects,
                  overrides,
                  selected,
                  all_pages
                )

              :error ->
                error(
                  :page_dependencies,
                  :invalid_pdf_input,
                  "a retained object references missing indirect object #{elem(ref, 0)} #{elem(ref, 1)}"
                )
            end
        end
    end
  end

  defp page_object?(document, object) do
    case object do
      %{value: %{"Type" => type}} -> PdfValidator.named?(document, type, "Page")
      _ -> false
    end
  end

  defp put_or_delete(dictionary, key, value) do
    case value do
      nil -> Map.delete(dictionary, key)
      value -> Map.put(dictionary, key, value)
    end
  end

  defp error(stage, reason, message) do
    Diagnostics.error(stage, reason, message, operation: :assemble, module: __MODULE__)
  end
end
