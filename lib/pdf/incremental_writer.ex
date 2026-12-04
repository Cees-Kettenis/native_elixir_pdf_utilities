defmodule NativeElixirPdfUtilities.Pdf.IncrementalWriter do
  @moduledoc """
  Shared PDF incremental-object representation.

  Reader and appearance APIs return these object entries for prepared PDF
  revisions. The internal writer consumes validated entries from its owning validators.
  """

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.{EncryptedObjects, InfoCodec}
  alias NativeElixirPdfUtilities.Validators.{IncrementalValidator, ModificationValidator}
  alias NativeElixirPdfUtilities.Validators.{PdfValidator, ProtectionValidator}

  @type object_body :: {:value, PdfValidator.value()} | {:stream, map(), binary()}
  @type object_entry :: {non_neg_integer(), non_neg_integer(), object_body()}

  @typedoc """
  An explicit output version, `nil` for an omitted version option, or
  `:preserve` to append a revision with the existing version declaration.
  """
  @type target :: PdfValidator.output_version() | nil | :preserve

  @doc false
  @spec write(PdfValidator.context(), [object_entry()], target()) ::
          {:ok, binary()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def write(context, objects, target \\ :preserve) do
    with {:ok, output} <- prepare(context, objects, target) do
      {:ok, IO.iodata_to_binary(output)}
    end
  end

  @doc false
  @spec write_document(binary(), map(), [object_entry()]) ::
          {:ok, binary()} | {:error, Diagnostics.detailed_error()}
  def write_document(header, trailer, objects) do
    with {:ok, output} <- write_increment(header, trailer, nil, objects, nil),
         do: {:ok, IO.iodata_to_binary(output)}
  end

  defp prepare(context, objects, target) do
    case context do
      %{
        document: %{
          binary: pdf,
          trailer: trailer,
          xref_offset: previous_xref_offset
        }
      }
      when is_binary(pdf) and is_map(trailer) and is_integer(previous_xref_offset) and
             is_list(objects) ->
        case prepare_revision(context, objects, target) do
          {:ok, :unchanged} ->
            {:ok, pdf}

          {:ok, {trailer, objects, version}} ->
            with :ok <- ModificationValidator.revision(context, objects, version),
                 :ok <- IncrementalValidator.validate_revision_capacity(context),
                 :ok <- IncrementalValidator.validate_root(trailer),
                 {protection, objects} = revision_protection(context, objects),
                 :ok <-
                   ProtectionValidator.preserve(
                     protection,
                     version,
                     Map.get(context, :declaration)
                   ),
                 {:ok, protection} <-
                   ProtectionValidator.prepare_stream_types(context.document, protection, objects) do
              write_increment(pdf, trailer, previous_xref_offset, objects, protection)
            end

          error ->
            error
        end

      _ ->
        error("prepared incremental write context is malformed")
    end
  end

  defp revision_protection(context, objects) do
    case Map.get(context, :protection) do
      %{metadata: false} = security ->
        {id, gen} = context.catalog_ref

        case List.keyfind(objects, id, 0) do
          {^id, ^gen, {:value, catalog}} ->
            updated = EncryptedObjects.with_metadata_ref(security, catalog["Metadata"])
            {updated, preserve_previous_metadata(context.document, security, updated, objects)}

          _ ->
            {security, objects}
        end

      security ->
        {security, objects}
    end
  end

  # Encrypt the previous clear stream if it is no longer the catalog metadata.
  # It may still be referenced by another object in the active document.
  defp preserve_previous_metadata(document, security, updated, objects) do
    case Map.get(security, :metadata_ref) do
      {id, gen} = previous ->
        if previous != Map.get(updated, :metadata_ref) and not List.keymember?(objects, id, 0) do
          %{value: dictionary, stream: bytes} = document.objects[previous]
          [{id, gen, {:stream, dictionary, bytes}} | objects]
        else
          objects
        end

      nil ->
        objects
    end
  end

  defp prepare_revision(context, objects, target) do
    case target do
      :preserve -> {:ok, {context.document.trailer, objects, :preserve}}
      target -> IncrementalValidator.prepare_revision(context, objects, target)
    end
  end

  defp write_increment(pdf, trailer, previous_xref_offset, objects, protection) do
    separator = trailing_separator(pdf)
    starting_position = byte_size(pdf) + byte_size(separator)

    result =
      Enum.reduce_while(objects, {:ok, [], [], starting_position}, fn
        {object, generation, body}, {:ok, pieces, entries, position}
        when is_integer(object) and object > 0 and is_integer(generation) and generation >= 0 ->
          case encode_entry({object, generation, body}, protection) do
            {:ok, serialized} ->
              piece = [
                Integer.to_string(object),
                " ",
                Integer.to_string(generation),
                " obj\n",
                serialized,
                "\nendobj\n"
              ]

              next_position = position + :erlang.iolist_size(piece)

              case IncrementalValidator.validate_output_size(next_position) do
                :ok ->
                  {:cont,
                   {:ok, [piece | pieces], [{object, generation, position} | entries],
                    next_position}}

                failure ->
                  {:halt, failure}
              end

            :error ->
              {:halt, error("incremental object cannot be serialized")}

            {:error, _} = limit_error ->
              {:halt, limit_error}
          end

        _entry, _output ->
          {:halt, error("prepared incremental objects are malformed")}
      end)

    case result do
      {:ok, pieces, entries, xref_offset} ->
        pieces = Enum.reverse(pieces)

        with :ok <- unique_entries(entries),
             {:ok, trailer_id} <- trailer_identifier(trailer, previous_xref_offset, [pdf, pieces]),
             {:ok, trailer_io} <-
               incremental_trailer(trailer, previous_xref_offset, entries, trailer_id) do
          xref_entries = xref_records(entries, previous_xref_offset)

          output = [
            pdf,
            separator,
            pieces,
            "xref\n",
            xref_entries,
            "trailer\n",
            trailer_io,
            "\nstartxref\n",
            Integer.to_string(xref_offset),
            "\n%%EOF\n"
          ]

          with :ok <- IncrementalValidator.validate_output_size(IO.iodata_length(output)) do
            {:ok, output}
          end
        else
          {:error, _error} = write_error -> write_error
        end

      {:error, _error} = write_error ->
        write_error
    end
  end

  defp trailer_identifier(trailer, previous, content) do
    identifier = Map.get(trailer, "ID")

    if is_nil(previous),
      do: {:ok, identifier},
      else: IncrementalValidator.prepare_identifier(identifier, content)
  end

  defp xref_records(entries, previous) do
    if is_nil(previous) do
      live =
        Map.new(entries, fn {object, generation, offset} -> {object, {offset, generation}} end)

      maximum = Enum.max(Map.keys(live), fn -> 0 end)
      gaps = Enum.reject(1..maximum//1, &Map.has_key?(live, &1))
      next_free = Map.new(Enum.zip([0 | gaps], gaps ++ [0]))

      [
        "0 ",
        Integer.to_string(maximum + 1),
        "\n"
        | Enum.map(0..maximum, fn id ->
            case Map.fetch(live, id) do
              {:ok, {offset, generation}} ->
                [padded(offset, 10), " ", padded(generation, 5), " n \n"]

              :error ->
                generation = if id == 0, do: "65535", else: "00000"
                [padded(Map.fetch!(next_free, id), 10), " ", generation, " f \n"]
            end
          end)
      ]
    else
      entries
      |> Enum.sort_by(fn {object, _generation, _offset} -> object end)
      |> Enum.map(fn {object, generation, offset} ->
        [
          Integer.to_string(object),
          " 1\n",
          padded(offset, 10),
          " ",
          padded(generation, 5),
          " n \n"
        ]
      end)
    end
  end

  defp encode_entry(entry, protection) do
    with {:ok, {_, _, body}} <- EncryptedObjects.encrypt_entry(entry, protection),
         do: serialize_body(body)
  end

  defp serialize_body(body) do
    case body do
      {:value, value} ->
        InfoCodec.serialize_value(value)

      {:stream, dictionary, data} when is_map(dictionary) and is_binary(data) ->
        dictionary = Map.put(dictionary, "Length", byte_size(data))

        with {:ok, serialized} <- InfoCodec.serialize_value(dictionary) do
          {:ok, [serialized, "\nstream\n", data, "\nendstream"]}
        end

      _ ->
        :error
    end
  end

  defp unique_entries(entries) do
    object_numbers = Enum.map(entries, fn {object, _generation, _offset} -> object end)

    case length(object_numbers) == length(Enum.uniq(object_numbers)) do
      true -> :ok
      false -> error("incremental object numbers must be unique")
    end
  end

  defp incremental_trailer(trailer, previous_xref_offset, entries, trailer_id) do
    maximum_object =
      entries
      |> Enum.map(fn {object, _generation, _offset} -> object end)
      |> Enum.max(fn -> 0 end)

    size = max(Map.get(trailer, "Size", 0), maximum_object + 1)

    updated =
      %{
        "Size" => size,
        "Root" => Map.get(trailer, "Root")
      }
      |> copy_trailer_entry(trailer, "Info")
      |> copy_trailer_entry(trailer, "Encrypt")
      |> then(fn updated ->
        if previous_xref_offset, do: Map.put(updated, "Prev", previous_xref_offset), else: updated
      end)
      |> maybe_put_identifier(trailer_id)

    case InfoCodec.serialize_value(updated) do
      {:ok, serialized} -> {:ok, serialized}
      :error -> error("incremental trailer cannot be serialized")
      {:error, _} = limit_error -> limit_error
    end
  end

  defp copy_trailer_entry(updated, source, key) do
    case Map.fetch(source, key) do
      {:ok, value} -> Map.put(updated, key, value)
      :error -> updated
    end
  end

  defp maybe_put_identifier(trailer, identifier) do
    case identifier do
      nil -> trailer
      identifier -> Map.put(trailer, "ID", identifier)
    end
  end

  defp trailing_separator(pdf) do
    case byte_size(pdf) > 0 and :binary.last(pdf) in [?\n, ?\r] do
      true -> ""
      false -> "\n"
    end
  end

  defp padded(integer, length) do
    integer |> Integer.to_string() |> String.pad_leading(length, "0")
  end

  defp error(message) do
    Diagnostics.error(:incremental_write, :invalid_pdf_input, message, module: __MODULE__)
  end
end
