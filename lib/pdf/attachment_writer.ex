defmodule NativeElixirPdfUtilities.Pdf.AttachmentWriter do
  @moduledoc false
  alias NativeElixirPdfUtilities.Pdf.{IncrementalWriter, InfoCodec}
  alias NativeElixirPdfUtilities.Validators.{AttachmentKeyValidator, PdfVersionValidator}

  @doc false
  @spec write(map(), map(), [map()], PdfVersionValidator.target()) ::
          {:ok, binary()} | {:error, {atom(), map()}}
  def write(context, existing, attachments, version) do
    {entries, keys, objects, associations, _next} =
      Enum.reduce(
        attachments,
        {existing.entries, existing.keys, [], %{}, context.document.trailer["Size"]},
        fn file, {entries, keys, objects, associations, id} ->
          stream = %{
            "Type" => {:name, "EmbeddedFile"},
            "Subtype" => {:name, file.mime_type},
            "Params" => %{"Size" => byte_size(file.bytes)}
          }

          spec = %{
            "Type" => {:name, "Filespec"},
            # ISO 32000, 7.11.2. /F stores platform filename bytes. /UF and
            # /Desc are text strings and use the selected PDF version's encoding.
            "F" => {:hex, file.filename},
            "UF" => InfoCodec.encode_text(file.filename, version),
            "Desc" => InfoCodec.encode_text(file.description, version),
            "EF" => %{"F" => {:ref, {id, 0}}, "UF" => {:ref, {id, 0}}}
          }

          ref = {:ref, {id + 1, 0}}

          {stream, spec, associations} =
            case file do
              %{association: location, relationship: relationship} ->
                {Map.delete(stream, "Params"),
                 Map.put(spec, "AFRelationship", {:name, relationship}),
                 Map.update(associations, location, [ref], &[ref | &1])}

              _ ->
                {stream, spec, associations}
            end

          keys = Map.put(keys, file.filename, elem(spec["UF"], 1))

          {[{file.filename, ref} | entries], keys,
           [{id, 0, {:stream, stream, file.bytes}}, {id + 1, 0, {:value, spec}} | objects],
           associations, id + 2}
        end
      )

    # An existing key may be the exact byte string in an unchanged GoToE target.
    keys = AttachmentKeyValidator.encodings(keys, existing.keys, version)

    pairs =
      entries
      |> Enum.map(fn {name, ref} ->
        bytes = Map.fetch!(keys, name)
        {{if(bytes == name, do: :string, else: :hex), bytes}, ref}
      end)
      |> Enum.sort_by(fn {{_, bytes}, _} -> bytes end)
      |> Enum.flat_map(fn {key, ref} -> [key, ref] end)

    names = Map.put(existing.names, "EmbeddedFiles", %{"Names" => pairs})
    catalog = Map.put(context.catalog, "Names", names)
    {id, generation} = context.catalog_ref

    {catalog, objects} =
      Enum.reduce(associations, {catalog, objects}, fn {location, new}, {catalog, objects} ->
        refs = Map.get(existing.associations, location, []) ++ Enum.reverse(new)

        case location do
          :document ->
            {Map.put(catalog, "AF", refs), objects}

          {:page, number} ->
            %{ref: {id, generation}, dictionary: dictionary} = Enum.at(context.pages, number - 1)
            {catalog, [{id, generation, {:value, Map.put(dictionary, "AF", refs)}} | objects]}
        end
      end)

    IncrementalWriter.write(context, [{id, generation, {:value, catalog}} | objects], version)
  end
end
