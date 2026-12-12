defmodule NativeElixirPdfUtilities.Attachments do
  @moduledoc """
  Embeds, lists and retrieves caller-approved PDF attachments.

  Files are stored as supplied. MIME detection is descriptive, not malware
  scanning or content sanitization. Callers must approve attachment content.
  Retrieval returns bytes in memory.
  """
  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.{AttachmentWriter, IncrementalWriter, Reader}

  alias NativeElixirPdfUtilities.Validators.{
    AttachmentValidator,
    IncrementalValidator,
    ProtectionValidator
  }

  @doc "Lists embedded filenames, descriptions, MIME types and declared byte sizes without extracting files."
  @spec list(binary()) :: {:ok, [map()]} | {:error, {atom(), Diagnostics.diagnostic()}}
  @spec list(binary(), keyword()) :: {:ok, [map()]} | {:error, {atom(), Diagnostics.diagnostic()}}
  def list(pdf, opts \\ []) do
    NativeElixirPdfUtilities.Operation.run(__MODULE__, :list, fn ->
      result =
        with {:ok, opts} <- ProtectionValidator.input_options(opts),
             {:ok, context} <- Reader.read_context(pdf, opts[:password]),
             {:ok, existing} <- AttachmentValidator.inspect_document(context) do
          {:ok,
           Enum.map(
             existing.files,
             &Map.take(&1, [
               :filename,
               :description,
               :mime_type,
               :size,
               :relationship,
               :associations
             ])
           )}
        end

      own_error(result, :list)
    end)
  end

  @doc "Returns decoded embedded bytes for a unique filename listed by list/1."
  @spec extract(binary(), String.t(), keyword()) ::
          {:ok, binary()} | {:error, Diagnostics.detailed_error()}
  def extract(pdf, filename, opts \\ []) do
    NativeElixirPdfUtilities.Operation.run(__MODULE__, :extract, fn ->
      result =
        with {:ok, opts} <- ProtectionValidator.input_options(opts),
             {:ok, context} <- Reader.read_context(pdf, opts[:password]),
             :ok <- ProtectionValidator.require_permission(context, :extract),
             {:ok, existing} <- AttachmentValidator.inspect_document(context) do
          case existing.files
               |> Enum.filter(&(&1.filename == filename))
               |> Enum.uniq_by(& &1.stream) do
            [file] ->
              Reader.decoded_stream(context.document, file.stream)

            [] ->
              Diagnostics.error(
                :attachments,
                :invalid_attachment,
                "embedded filename was not found"
              )

            _ ->
              Diagnostics.error(
                :attachments,
                :invalid_attachment,
                "embedded filename is ambiguous"
              )
          end
        end

      own_error(result, :extract)
    end)
  end

  @doc """
  Embeds a list of maps containing `:filename` and binary `:bytes`.

  Optional `:description` and `:mime_type` describe the file. Recognized magic
  bytes take precedence over extension inference; clear conflicts return a
  diagnostic. Unknown types use `application/octet-stream`. Duplicate filenames
  are rejected. Revisions keep PDF 2.0 inputs at 2.0 and otherwise default to 1.7.
  For PDF 2.0 output, set `:association` to `:document` or
  `{:page, one_based_number}` and provide an explicit `:relationship`
  such as `:data` or `:supplement`.
  """
  @spec embed(binary(), [map()], keyword()) ::
          {:ok, binary()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def embed(pdf, attachments, opts \\ []) do
    NativeElixirPdfUtilities.Operation.run(__MODULE__, :embed, fn ->
      result =
        with {:ok, attachments, request} <- AttachmentValidator.prepare(attachments, opts, pdf),
             {:ok, context} <- Reader.read_admitted(pdf, opts[:password]),
             {:ok, existing} <- AttachmentValidator.inspect_document(context),
             target = IncrementalValidator.effective_target(context, request),
             :ok <- AttachmentValidator.prepare_write(context, existing, attachments, target) do
          case attachments do
            [] -> IncrementalWriter.write(context, [], request)
            _ -> AttachmentWriter.write(context, existing, attachments, target)
          end
        end

      own_error(result, :embed)
    end)
  end

  defp own_error(result, operation) do
    case result do
      {:error, {reason, diagnostic}} ->
        {:error, {reason, Map.merge(diagnostic, %{module: __MODULE__, operation: operation})}}

      success ->
        success
    end
  end
end
