defmodule NativeElixirPdfUtilities.Pdf.StampWriter do
  @moduledoc false

  alias NativeElixirPdfUtilities.Pdf.ObjectMapping
  alias NativeElixirPdfUtilities.Validators.{OptionalContentValidator, TaggedEditValidator}
  alias NativeElixirPdfUtilities.Pdf.InfoCodec
  alias NativeElixirPdfUtilities.Pdf.IncrementalWriter
  @doc false
  @spec write(map()) :: {:ok, binary()} | {:error, {atom(), map()}}
  def write(plan) do
    case plan do
      %{
        target_context: target_context,
        placements: placements,
        copied_objects: copied_objects,
        opacity: opacity,
        target_version: target_version
      }
      when is_list(placements) and is_list(copied_objects) and is_number(opacity) ->
        with {:ok, objects} <-
               build_objects(target_context, placements, copied_objects, opacity, plan) do
          IncrementalWriter.write(
            Map.put(target_context, :approval_edit, :stamp),
            objects,
            target_version
          )
        end

      _ ->
        NativeElixirPdfUtilities.Diagnostics.error(
          :incremental_write,
          :invalid_pdf_input,
          "prepared stamp write plan is malformed",
          module: __MODULE__
        )
    end
  end

  defp build_objects(target_context, placements, copied_objects, opacity, plan) do
    first_id = target_context.document.trailer["Size"]

    {reference_map, next_id} =
      Enum.reduce(copied_objects, {%{}, first_id}, fn {{object, generation}, _parsed},
                                                      {mapping, next_id} ->
        {Map.put(mapping, {object, generation}, next_id), next_id + 1}
      end)

    source_pages =
      placements
      |> Enum.map(& &1.source)
      |> Enum.uniq_by(& &1.page_number)

    {form_ids, next_id} =
      Enum.reduce(source_pages, {%{}, next_id}, fn page, {ids, next_id} ->
        {Map.put(ids, page.page_number, next_id), next_id + 1}
      end)

    {graphics_state_id, next_id} =
      case opacity < 1.0 do
        true -> {next_id, next_id + 1}
        false -> {nil, next_id}
      end

    # Save the initial page state before existing content changes its transform or clip.
    save_state_id = next_id

    {invocation_ids, next_id} =
      Enum.map_reduce(placements, next_id + 1, fn _placement, next_id ->
        {next_id, next_id + 1}
      end)

    copied = copied_object_entries(copied_objects, reference_map)
    forms = form_entries(source_pages, form_ids, reference_map, opacity)

    graphics_state =
      case graphics_state_id do
        nil ->
          []

        id ->
          [{id, 0, {:value, %{"Type" => {:name, "ExtGState"}, "ca" => opacity, "CA" => opacity}}}]
      end

    with {:ok, {tags, structure}} <-
           TaggedEditValidator.prepare(
             target_context,
             Enum.map(placements, & &1.target),
             Map.get(plan, :tag_edit, :overlay),
             next_id
           ) do
      page_entries =
        pages(placements, invocation_ids, form_ids, graphics_state_id, save_state_id, tags)

      objects =
        [{save_state_id, 0, {:stream, %{}, "q\n"}}] ++
          copied ++ forms ++ graphics_state ++ page_entries ++ structure

      case Map.get(plan, :source_layers) do
        nil ->
          {:ok, objects}

        layers ->
          source = ObjectMapping.remap(layers, reference_map)

          with {:ok, properties} <-
                 OptionalContentValidator.combine(List.wrap(plan.target_layers) ++ [source]) do
            {id, gen} = target_context.catalog_ref
            catalog = Map.put(target_context.catalog, "OCProperties", properties)
            {:ok, [{id, gen, {:value, catalog}} | objects]}
          end
      end
    end
  end

  defp pages(placements, invocation_ids, form_ids, graphics_state_id, save_state_id, tags) do
    placements
    |> Enum.zip(invocation_ids)
    |> Enum.flat_map(fn {placement, invocation_id} ->
      form_id = Map.fetch!(form_ids, placement.source.page_number)

      {resources, xobject_name, graphics_state_name} =
        stamped_resources(
          placement.target.resources,
          form_id,
          graphics_state_id
        )

      matrix = placement.matrix

      tag = Map.get(tags, placement.target.ref, %{})

      paint =
        invocation_stream(matrix, xobject_name, graphics_state_name || placement[:graphics_state])

      invocation =
        case tag[:opening] do
          nil -> "\nQ\n" <> paint
          opening -> "\nQ\n" <> opening <> "\n" <> paint <> "\nEMC"
        end

      save = {:ref, {save_state_id, 0}}
      invoke = {:ref, {invocation_id, 0}}

      contents =
        case placement[:transform] do
          {:background, _} -> [save, invoke | placement.target.contents]
          _ -> [save | placement.target.contents] ++ [invoke]
        end

      page_dictionary =
        placement.target.dictionary
        |> Map.merge(Map.get(tag, :page, %{}))
        |> Map.put("Resources", resources)
        |> Map.put("Contents", contents)

      {page_object, page_generation} = placement.target.ref

      [
        {invocation_id, 0, {:stream, %{}, invocation}},
        {page_object, page_generation, {:value, page_dictionary}}
      ]
    end)
  end

  defp copied_object_entries(copied_objects, reference_map) do
    Enum.map(copied_objects, fn {reference, parsed} ->
      id = Map.fetch!(reference_map, reference)
      {_object, generation} = reference

      body =
        case parsed.stream do
          stream when is_binary(stream) ->
            {:stream,
             ObjectMapping.remap(
               Map.delete(parsed.value, "Length"),
               reference_map
             ), stream}

          nil ->
            {:value, ObjectMapping.remap(parsed.value, reference_map)}
        end

      {id, generation, body}
    end)
  end

  defp form_entries(source_pages, form_ids, reference_map, opacity) do
    Enum.map(source_pages, fn source ->
      group =
        case {source.group, opacity < 1.0} do
          {nil, true} -> %{"S" => {:name, "Transparency"}, "I" => true, "K" => false}
          {group, _translucent?} -> group
        end

      dictionary =
        %{
          "Type" => {:name, "XObject"},
          "Subtype" => {:name, "Form"},
          "FormType" => 1,
          "BBox" => source.crop_box,
          "Matrix" => source.normalization,
          "Resources" => ObjectMapping.remap(source.resources, reference_map)
        }
        |> put_optional(
          "Group",
          ObjectMapping.remap(group, reference_map)
        )

      {Map.fetch!(form_ids, source.page_number), 0, {:stream, dictionary, source.content}}
    end)
  end

  defp stamped_resources(resources, form_id, graphics_state_id) do
    xobjects = Map.get(resources, "XObject", %{})
    xobject_name = available_name(xobjects, "NEPUStamp")

    resources =
      Map.put(resources, "XObject", Map.put(xobjects, xobject_name, {:ref, {form_id, 0}}))

    case graphics_state_id do
      nil ->
        {resources, xobject_name, nil}

      graphics_state_id ->
        states = Map.get(resources, "ExtGState", %{})
        state_name = available_name(states, "NEPUStampGS")
        states = Map.put(states, state_name, {:ref, {graphics_state_id, 0}})
        {Map.put(resources, "ExtGState", states), xobject_name, state_name}
    end
  end

  defp available_name(dictionary, base) do
    Stream.iterate(1, &(&1 + 1))
    |> Enum.find_value(fn index ->
      name = if index == 1, do: base, else: base <> Integer.to_string(index)
      if Map.has_key?(dictionary, name), do: nil, else: name
    end)
  end

  defp invocation_stream(matrix, xobject_name, graphics_state_name) do
    graphics_state =
      case graphics_state_name do
        nil -> []
        name -> ["/", name, " gs "]
      end

    [
      "q ",
      graphics_state,
      Enum.map_join(matrix, " ", fn value ->
        {:ok, encoded} = InfoCodec.serialize_value(value)
        IO.iodata_to_binary(encoded)
      end),
      " cm /",
      xobject_name,
      " Do Q"
    ]
    |> IO.iodata_to_binary()
  end

  defp put_optional(dictionary, key, value) do
    case value do
      nil -> dictionary
      value -> Map.put(dictionary, key, value)
    end
  end
end
