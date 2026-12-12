defmodule NativeElixirPdfUtilities.Pdf.AssemblyWriter do
  @moduledoc false

  alias NativeElixirPdfUtilities.Pdf.ObjectMapping
  alias NativeElixirPdfUtilities.Validators.OptionalContentValidator
  alias NativeElixirPdfUtilities.Pdf.InfoCodec
  alias NativeElixirPdfUtilities.Pdf.OutlineBuilder
  alias NativeElixirPdfUtilities.Validators.AssemblyValidator
  alias NativeElixirPdfUtilities.Validators.MergeValidator
  alias NativeElixirPdfUtilities.Validators.PdfValidator

  @doc false
  @spec write([map()], map()) :: {:ok, binary()} | {:error, {atom(), map()}}
  def write(inputs, output) do
    page_ids =
      Enum.flat_map(inputs, fn %{pages: pages, map: id_map} ->
        Enum.map(pages, &Map.fetch!(id_map, &1))
      end)

    pages_object_id = 1
    catalog_object_id = 2

    maximum_copied_id =
      inputs
      |> Enum.flat_map(fn input -> Enum.map(input.map, fn {_source, {id, _gen}} -> id end) end)
      |> Enum.max(fn -> catalog_object_id end)

    outlines = merged_outlines(inputs)
    page_refs = List.to_tuple(page_ids)

    outline_objects =
      OutlineBuilder.build(
        outlines,
        fn page -> elem(page_refs, page - 1) end,
        maximum_copied_id + 1
      )

    catalogs =
      for input <- inputs,
          layers = Map.get(input, :layers),
          do: ObjectMapping.remap(layers, input.map)

    layer_entry =
      with {:ok, properties} when is_map(properties) <- OptionalContentValidator.combine(catalogs),
           {:ok, encoded} <- InfoCodec.serialize_value(properties) do
        [" /OCProperties ", encoded]
      else
        {:ok, nil} -> []
        error -> throw({:assembly_output_limit, error})
      end

    header = ["%PDF-", output.version, "\n%\xE2\xE3\xCF\xD3\n"]
    {pieces, offsets, position} = add_piece([], header, %{}, 0)

    {pieces, offsets, position} =
      add_object(
        pieces,
        offsets,
        position,
        pages_object_id,
        0,
        render_pages_object(page_ids)
      )

    {pieces, offsets, position} =
      add_object(
        pieces,
        offsets,
        position,
        catalog_object_id,
        0,
        render_catalog_object(
          pages_object_id,
          outline_objects.root_ref,
          layer_entry,
          output
        )
      )

    {pieces, offsets, position} =
      case Map.get(output, :info) do
        nil ->
          {pieces, offsets, position}

        value ->
          case InfoCodec.serialize_value(value) do
            {:ok, body} -> add_object(pieces, offsets, position, 3, 0, body)
            {:error, _} = error -> throw({:assembly_output_limit, error})
          end
      end

    {pieces, offsets, position} =
      Enum.reduce(inputs, {pieces, offsets, position}, fn input, output ->
        Enum.reduce(input.objects, output, fn object, {pieces, offsets, position} ->
          {new_id, generation} = Map.fetch!(input.map, {object.obj, object.gen})
          page_context = page_context(object, input, pages_object_id)
          body = render_object_body(object, input.map, page_context)
          add_object(pieces, offsets, position, new_id, generation, body)
        end)
      end)

    {pieces, offsets, position} =
      Enum.reduce(outline_objects.objects, {pieces, offsets, position}, fn
        {id, generation, value}, {pieces, offsets, position} ->
          case InfoCodec.serialize_value(value) do
            {:ok, body} -> add_object(pieces, offsets, position, id, generation, body)
            {:error, _} = limit_error -> throw({:assembly_output_limit, limit_error})
          end
      end)

    maximum_object_id = Enum.max([catalog_object_id, pages_object_id | Map.keys(offsets)])

    xref =
      xref_and_trailer(offsets, position, maximum_object_id, catalog_object_id, output)

    {pieces, _offsets, _position} = add_piece(pieces, xref, offsets, position)
    {:ok, IO.iodata_to_binary(Enum.reverse(pieces))}
  catch
    {:assembly_output_limit, error} -> error
  end

  defp page_context(object, %{inherited: inheritances}, parent_id) do
    case Map.fetch(inheritances, {object.obj, object.gen}) do
      {:ok, inherited} -> Map.put(inherited, :parent_id, parent_id)
      :error -> nil
    end
  end

  defp add_piece(pieces, piece, offsets, position) do
    next_position = position + :erlang.iolist_size(piece)

    case AssemblyValidator.validate_output_size(next_position) do
      :ok -> {[piece | pieces], offsets, next_position}
      {:error, _} = error -> throw({:assembly_output_limit, error})
    end
  end

  defp add_object(pieces, offsets, position, id, generation, body) do
    case PdfValidator.validate_output_containers(body,
           operation: :merge,
           module: __MODULE__,
           source: "object #{id} #{generation}"
         ) do
      :ok -> :ok
      {:error, _} = error -> throw({:assembly_output_limit, error})
    end

    piece = [
      Integer.to_string(id),
      " ",
      Integer.to_string(generation),
      " obj\n",
      body,
      "\nendobj\n"
    ]

    add_piece(pieces, piece, Map.put(offsets, id, {position, generation}), position)
  end

  defp render_pages_object(page_ids) do
    kids =
      page_ids
      |> Enum.map(fn {id, generation} ->
        [Integer.to_string(id), " ", Integer.to_string(generation), " R"]
      end)
      |> Enum.intersperse(" ")

    ["<< /Type /Pages /Kids [ ", kids, " ] /Count ", Integer.to_string(length(page_ids)), " >>\n"]
  end

  defp render_catalog_object(pages_object_id, outline_root_ref, layer_entry, output) do
    outline_entry =
      case outline_root_ref do
        nil ->
          []

        {object, generation} ->
          [" /Outlines ", Integer.to_string(object), " ", Integer.to_string(generation), " R"]
      end

    [
      "<< /Type /Catalog /Pages ",
      Integer.to_string(pages_object_id),
      " 0 R",
      outline_entry,
      layer_entry,
      optional_entry("OutputIntents", output.output_intents),
      Enum.map(Enum.sort(Map.get(output, :catalog, %{})), fn {key, value} ->
        optional_entry(key, value)
      end),
      " >>\n"
    ]
  end

  defp merged_outlines(inputs) do
    {outlines, _page_offset} =
      Enum.reduce(inputs, {[], 0}, fn input, {outlines, page_offset} ->
        input_outlines = remap_outlines(Map.get(input, :outlines, []), page_offset, input.map)
        {outlines ++ input_outlines, page_offset + length(input.pages)}
      end)

    outlines
  end

  defp remap_outlines(items, page_offset, reference_map) do
    Enum.map(items, fn item ->
      page = if is_nil(item.page), do: nil, else: item.page + page_offset

      item = %{
        item
        | page: page,
          children: remap_outlines(item.children, page_offset, reference_map)
      }

      case item do
        %{layer_action: action} ->
          %{item | layer_action: ObjectMapping.remap(action, reference_map)}

        _ ->
          item
      end
    end)
  end

  defp render_object_body(object, id_map, page_context) do
    case Map.get(object, :value_override) do
      nil ->
        tokens =
          case page_context do
            nil -> object.tokens
            %{parent_id: _parent_id} -> rewrite_page_tokens(object.tokens, page_context)
          end

        render_tokens(tokens, id_map)

      value ->
        value =
          case page_context do
            nil ->
              value

            inherited ->
              Enum.reduce(
                [
                  {"MediaBox", inherited.mediabox_value},
                  {"Resources", inherited.resources_value},
                  {"CropBox", inherited.cropbox_value},
                  {"Rotate", Map.get(value, "Rotate") || inherited.rotate_value}
                ],
                Map.put(value, "Parent", :generated_parent),
                fn {key, inherited_value}, dictionary ->
                  case inherited_value do
                    nil -> Map.delete(dictionary, key)
                    inherited_value -> Map.put(dictionary, key, inherited_value)
                  end
                end
              )
          end

        parent_id =
          case page_context do
            %{parent_id: parent_id} -> parent_id
            nil -> nil
          end

        render_value(value, id_map, parent_id)
    end
  end

  defp rewrite_page_tokens(tokens, %{
         parent_id: parent_id,
         resources: resources,
         mediabox: media_box,
         cropbox: crop_box,
         rotate: rotate
       }) do
    [:dict_start | rest] = tokens
    {dictionary, remaining} = take_dictionary(rest, 1, [])

    dictionary =
      dictionary
      |> put_key("Parent", [{:generated_reference, parent_id}])
      |> put_key("Type", [{:name, "Page"}])
      |> put_optional_key("Resources", resources)
      |> put_key("MediaBox", media_box)
      |> put_optional_key("CropBox", crop_box)
      |> put_optional_key("Rotate", rotate)

    [:dict_start | dictionary] ++ [:dict_end | remaining]
  end

  defp take_dictionary(tokens, depth, collected) do
    case tokens do
      [:dict_start | rest] ->
        take_dictionary(rest, depth + 1, [:dict_start | collected])

      [:dict_end | rest] when depth == 1 ->
        {Enum.reverse(collected), rest}

      [:dict_end | rest] ->
        take_dictionary(rest, depth - 1, [:dict_end | collected])

      [token | rest] ->
        take_dictionary(rest, depth, [token | collected])
    end
  end

  defp put_key(tokens, name, value_tokens) do
    case MergeValidator.split_dictionary_value(tokens, name) do
      {:ok, left, _old, right} -> left ++ [{:name, name} | value_tokens] ++ right
      :error -> tokens ++ [{:name, name} | value_tokens]
    end
  end

  defp put_optional_key(tokens, name, value_tokens) do
    case value_tokens do
      nil -> tokens
      value_tokens -> put_key(tokens, name, value_tokens)
    end
  end

  defp render_tokens(tokens, id_map) do
    tokens
    |> do_render_tokens(id_map, [])
    |> Enum.reverse()
  end

  defp do_render_tokens(tokens, id_map, rendered) do
    case tokens do
      [] ->
        rendered

      [{:name, name} | rest] ->
        do_render_tokens(rest, id_map, [["/", InfoCodec.encode_name(name)] | separator(rendered)])

      [{:generated_reference, object} | rest] ->
        do_render_tokens(
          rest,
          id_map,
          [[Integer.to_string(object), " 0 R"] | separator(rendered)]
        )

      [{:int, object}, {:int, generation}, :R | rest] ->
        do_render_tokens(rest, id_map, [
          render_reference({object, generation}, id_map) | separator(rendered)
        ])

      [:dict_start | rest] ->
        do_render_tokens(rest, id_map, ["<<" | separator(rendered)])

      [:dict_end | rest] ->
        do_render_tokens(rest, id_map, [">>" | separator(rendered)])

      [:lbracket | rest] ->
        do_render_tokens(rest, id_map, ["[" | separator(rendered)])

      [:rbracket | rest] ->
        do_render_tokens(rest, id_map, ["]" | separator(rendered)])

      [:stream, {:stream_data, data}, :endstream | rest] ->
        do_render_tokens(rest, id_map, [["\nstream\n", data, "\nendstream"] | rendered])

      [{:string, string} | rest] ->
        do_render_tokens(
          rest,
          id_map,
          [["(", InfoCodec.escape_literal(string), ")"] | separator(rendered)]
        )

      [{:hex_string, string} | rest] ->
        do_render_tokens(rest, id_map, [["<", Base.encode16(string), ">"] | separator(rendered)])

      [{:int, integer} | rest] ->
        do_render_tokens(rest, id_map, [Integer.to_string(integer) | separator(rendered)])

      [{:real, real} | rest] ->
        {:ok, encoded} = InfoCodec.serialize_value(real)
        do_render_tokens(rest, id_map, [encoded | separator(rendered)])

      [true | rest] ->
        do_render_tokens(rest, id_map, ["true" | separator(rendered)])

      [false | rest] ->
        do_render_tokens(rest, id_map, ["false" | separator(rendered)])

      [:null | rest] ->
        do_render_tokens(rest, id_map, ["null" | separator(rendered)])
    end
  end

  defp render_value(value, id_map, parent_id) do
    case value do
      nil ->
        "null"

      true ->
        "true"

      false ->
        "false"

      value when is_integer(value) ->
        Integer.to_string(value)

      value when is_float(value) ->
        {:ok, encoded} = InfoCodec.serialize_value(value)
        encoded

      {:name, name} ->
        ["/", InfoCodec.encode_name(name)]

      {:string, bytes} ->
        ["(", InfoCodec.escape_literal(bytes), ")"]

      {:hex, bytes} ->
        ["<", Base.encode16(bytes), ">"]

      {:ref, ref} ->
        render_reference(ref, id_map)

      :generated_parent ->
        [Integer.to_string(parent_id), " 0 R"]

      values when is_list(values) ->
        [
          "[ ",
          values |> Enum.map(&render_value(&1, id_map, parent_id)) |> Enum.intersperse(" "),
          " ]"
        ]

      dictionary when is_map(dictionary) ->
        render_dictionary(dictionary, id_map, parent_id)
    end
  end

  defp render_reference(reference, id_map) do
    {object, generation} = Map.fetch!(id_map, reference)
    [Integer.to_string(object), " ", Integer.to_string(generation), " R"]
  end

  defp render_dictionary(dictionary, id_map, parent_id) do
    entries =
      dictionary
      |> Enum.sort_by(fn {key, _value} -> key end)
      |> Enum.map(fn {key, value} ->
        [["/", InfoCodec.encode_name(key)], " ", render_value(value, id_map, parent_id)]
      end)
      |> Enum.intersperse(" ")

    ["<< ", entries, " >>"]
  end

  defp separator(rendered) do
    case rendered do
      [] -> []
      _ -> [" " | rendered]
    end
  end

  defp optional_entry(key, value) do
    case value do
      nil ->
        []

      value ->
        case InfoCodec.serialize_value(value) do
          {:ok, encoded} -> [" /", key, " ", encoded]
          {:error, _} = error -> throw({:assembly_output_limit, error})
        end
    end
  end

  defp xref_and_trailer(offsets, position, maximum_id, root_id, output) do
    entries =
      [[pad(0, 10), " 65535 f \n"]] ++
        Enum.map(1..maximum_id, fn id ->
          {offset, generation} = Map.fetch!(offsets, id)
          [pad(offset, 10), " ", pad(generation, 5), " n \n"]
        end)

    [
      "xref\n0 ",
      Integer.to_string(maximum_id + 1),
      "\n",
      entries,
      "trailer\n<< /Size ",
      Integer.to_string(maximum_id + 1),
      " /Root ",
      Integer.to_string(root_id),
      " 0 R",
      optional_entry("ID", output.id),
      optional_entry("Info", if(Map.get(output, :info), do: {:ref, {3, 0}})),
      " >>\nstartxref\n",
      Integer.to_string(position),
      "\n%%EOF\n"
    ]
  end

  defp pad(integer, length) do
    integer |> Integer.to_string() |> String.pad_leading(length, "0")
  end
end
