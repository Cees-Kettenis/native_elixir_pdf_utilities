defmodule NativeElixirPdfUtilities.Pdf.InfoWriter do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.IncrementalWriter
  alias NativeElixirPdfUtilities.Validators.InfoValidator
  alias NativeElixirPdfUtilities.Validators.IncrementalValidator
  alias NativeElixirPdfUtilities.Validators.PdfValidator

  @doc false
  @spec write(PdfValidator.context(), map(), IncrementalWriter.target()) ::
          {:ok, binary()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def write(context, dictionary, target \\ :preserve) do
    case context do
      %{document: %{binary: pdf, trailer: trailer, xref: xref, xref_offset: previous}}
      when is_binary(pdf) and is_map(trailer) and is_map(xref) and is_integer(previous) and
             is_map(dictionary) ->
        with :ok <- InfoValidator.validate_incremental_object_capacity(trailer, xref) do
          object = Map.fetch!(trailer, "Size")
          context = put_in(context.document.trailer["Info"], {:ref, {object, 0}})
          IncrementalWriter.write(context, [{object, 0, {:value, dictionary}}], target)
        end

      _ ->
        Diagnostics.error(
          :incremental_write,
          :invalid_pdf_input,
          "prepared information write context is malformed"
        )
    end
  end

  @doc false
  @spec write_metadata(
          PdfValidator.context(),
          {map() | nil, tuple() | nil},
          IncrementalWriter.target()
        ) ::
          {:ok, binary()} | {:error, Diagnostics.detailed_error()}
  def write_metadata(context, {dictionary, stream}, target) do
    if is_nil(stream) do
      write(context, dictionary, target)
    else
      write_xmp(context, dictionary, stream, target)
    end
  end

  defp write_xmp(context, dictionary, stream, target) do
    with :ok <-
           IncrementalValidator.validate_object_capacity(context, if(dictionary, do: 2, else: 1)) do
      object = Map.fetch!(context.document.trailer, "Size")
      {catalog_id, generation} = context.catalog_ref
      catalog = Map.put(context.catalog, "Metadata", {:ref, {object, 0}})
      objects = [{object, 0, stream}, {catalog_id, generation, {:value, catalog}}]

      {context, objects} =
        if dictionary do
          info = object + 1
          context = put_in(context.document.trailer["Info"], {:ref, {info, 0}})
          {context, [{info, 0, {:value, dictionary}} | objects]}
        else
          {context, objects}
        end

      IncrementalWriter.write(context, objects, target)
    end
  end
end
