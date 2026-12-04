defmodule NativeElixirPdfUtilities.Pdf.ProtectionWriter do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics

  alias NativeElixirPdfUtilities.Pdf.{
    EncryptedObjects,
    IncrementalWriter,
    Reader,
    StandardSecurity
  }

  alias NativeElixirPdfUtilities.Validators.{
    IncrementalValidator,
    PdfVersionValidator,
    ProtectionValidator
  }

  @doc false
  @spec write(binary(), nil | {:new, map()} | {:preserve, map()}) ::
          {:ok, binary()} | {:error, Diagnostics.detailed_error()}
  def write(pdf, request) do
    case request do
      nil ->
        {:ok, pdf}

      request ->
        with {:ok, context} <- Reader.read_admitted(pdf),
             :ok <- IncrementalValidator.validate_object_capacity(context, 1),
             {:ok, protection} <- file_security(request, context.declaration.version),
             protection =
               EncryptedObjects.with_metadata_ref(protection, context.catalog["Metadata"]),
             {:ok, protection} <-
               ProtectionValidator.prepare_stream_types(context.document, protection),
             {:ok, objects} <- encrypted_entries(context.document, protection) do
          encrypt_id = context.document.trailer["Size"]
          id = {:hex, protection.first_id}

          trailer = %{
            "Root" => context.document.trailer["Root"],
            "Info" => context.document.trailer["Info"],
            "Encrypt" => {:ref, {encrypt_id, 0}},
            "ID" => [id, id]
          }

          header =
            "%PDF-" <>
              PdfVersionValidator.format(context.declaration.version) <> "\n%\xE2\xE3\xCF\xD3\n"

          entries = [{encrypt_id, 0, {:value, protection.dictionary}} | objects]
          IncrementalWriter.write_document(header, trailer, entries)
        end
    end
  end

  defp file_security(request, target) do
    case request do
      {:new, options} ->
        StandardSecurity.create(options, target, :crypto.strong_rand_bytes(16))

      {:preserve, security} ->
        with :ok <- ProtectionValidator.preserve(security, target), do: {:ok, security}
    end
  end

  defp encrypted_entries(document, protection) do
    document.objects
    |> Enum.sort_by(&elem(&1, 0))
    |> Enum.reduce_while({:ok, []}, fn {{id, gen}, object}, {:ok, entries} ->
      case object.value do
        %{"Type" => {:name, kind}} when kind in ["XRef", "ObjStm"] ->
          {:cont, {:ok, entries}}

        value ->
          body =
            if is_binary(object.stream),
              do: {:stream, value, object.stream},
              else: {:value, value}

          case EncryptedObjects.encrypt_entry({id, gen, body}, protection) do
            {:ok, entry} -> {:cont, {:ok, [entry | entries]}}
            error -> {:halt, error}
          end
      end
    end)
    |> case do
      {:ok, entries} -> {:ok, Enum.reverse(entries)}
      error -> error
    end
  end
end
