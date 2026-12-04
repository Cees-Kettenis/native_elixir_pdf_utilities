defmodule NativeElixirPdfUtilities.Split do
  @moduledoc """
  Rebuilds one PDF as multiple valid PDF documents.

  Set `:pdf_version` to `1` for PDF 1.7, the default, or `2` for PDF 2.0.
  Every result uses the selected version or the operation returns an error.
  Pass `password:` to open a protected source. A rebuild preserves protection
  when supported. Replacing protection via `encryption:` requires owner access.

  Page numbers are one-based and follow the source document's page-tree order.
  Ranges are inclusive, ascending, and must use a step of one. Every output
  receives a new catalog, page tree, cross-reference table, and trailer.
  """

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.AssemblyWriter
  alias NativeElixirPdfUtilities.Pdf.{ProtectionWriter, Reader}
  alias NativeElixirPdfUtilities.Validators.{ModificationValidator, ProtectionValidator}
  alias NativeElixirPdfUtilities.Validators.SplitValidator

  @type error_reason ::
          :operation_worker_failed
          | :encrypted_pdf
          | :invalid_options
          | :invalid_page_range
          | :invalid_page_selection
          | :invalid_pdf_input
          | :page_out_of_bounds
          | :resource_limit_exceeded
          | :unsupported_form
          | :unsupported_pdf_feature

  @doc """
  Rebuilds every source page as an individual PDF.

  A document with no pages returns an empty output list. The configured split
  output limit must allow one output per source page.
  """
  @spec by_page(binary()) ::
          {:ok, [binary()]} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  @spec by_page(binary(), keyword()) ::
          {:ok, [binary()]} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def by_page(pdf, options \\ []) do
    NativeElixirPdfUtilities.Operation.run(__MODULE__, :split_by_page, fn ->
      with {:ok, options, password, encryption} <- ProtectionValidator.rebuild_options(options),
           {:ok, context} <- Reader.read_for_import(pdf, :new, password),
           {:ok, context} <- ModificationValidator.prepare_copy(context),
           {:ok, protection} <- ProtectionValidator.rebuild_request(context, encryption),
           {:ok, inputs} <- SplitValidator.prepare_each_page(context, options),
           {:ok, outputs} <- write_outputs(inputs, protection) do
        {:ok, outputs}
      else
        {:error, error} -> owned_error(error, :split_by_page)
      end
    end)
  end

  @doc """
  Rebuilds each inclusive source-page range as a separate PDF.

  The range list must be non-empty. Every range must be ascending and use a
  step of one. Ranges may overlap because each range describes an independent
  output. The configured split output limit must allow one output per range.
  """
  @spec by_ranges(binary(), [Range.t()]) ::
          {:ok, [binary()]} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  @spec by_ranges(binary(), [Range.t()], keyword()) ::
          {:ok, [binary()]} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def by_ranges(pdf, ranges, options \\ []) do
    NativeElixirPdfUtilities.Operation.run(__MODULE__, :split_by_ranges, fn ->
      with {:ok, options, password, encryption} <- ProtectionValidator.rebuild_options(options),
           {:ok, context} <- Reader.read_for_import(pdf, :new, password),
           {:ok, context} <- ModificationValidator.prepare_copy(context),
           {:ok, protection} <- ProtectionValidator.rebuild_request(context, encryption),
           {:ok, inputs} <- SplitValidator.prepare_ranges(context, ranges, options),
           {:ok, outputs} <- write_outputs(inputs, protection) do
        {:ok, outputs}
      else
        {:error, error} -> owned_error(error, :split_by_ranges)
      end
    end)
  end

  @doc """
  Rebuilds a PDF as two non-empty PDFs split after `page_number`.

  The selected page is the final page in the first output. The split point must
  be between page one and the penultimate page. The configured split output
  limit must allow two outputs.
  """
  @spec after_page(binary(), pos_integer()) ::
          {:ok, {binary(), binary()}}
          | {:error, {error_reason(), Diagnostics.diagnostic()}}
  @spec after_page(binary(), pos_integer(), keyword()) ::
          {:ok, {binary(), binary()}} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def after_page(pdf, page_number, options \\ []) do
    NativeElixirPdfUtilities.Operation.run(__MODULE__, :split_after_page, fn ->
      with {:ok, options, password, encryption} <- ProtectionValidator.rebuild_options(options),
           {:ok, context} <- Reader.read_for_import(pdf, :new, password),
           {:ok, context} <- ModificationValidator.prepare_copy(context),
           {:ok, protection} <- ProtectionValidator.rebuild_request(context, encryption),
           {:ok, inputs} <- SplitValidator.prepare_after_page(context, page_number, options),
           {:ok, [before_pdf, after_pdf]} <- write_outputs(inputs, protection) do
        {:ok, {before_pdf, after_pdf}}
      else
        {:error, error} -> owned_error(error, :split_after_page)
      end
    end)
  end

  defp write_outputs(inputs, protection) do
    inputs
    |> Enum.reduce_while({:ok, [], 0}, fn {inputs, version}, {:ok, outputs, bytes} ->
      result =
        with {:ok, output} <- AssemblyWriter.write(inputs, version),
             do: ProtectionWriter.write(output, protection)

      case result do
        {:ok, output} ->
          case SplitValidator.validate_aggregate_output_bytes(bytes + byte_size(output)) do
            :ok -> {:cont, {:ok, [output | outputs], bytes + byte_size(output)}}
            {:error, _error} = limit_error -> {:halt, limit_error}
          end

        {:error, _} = error ->
          {:halt, error}
      end
    end)
    |> case do
      {:ok, outputs, _bytes} -> {:ok, Enum.reverse(outputs)}
      {:error, _error} = limit_error -> limit_error
    end
  end

  defp owned_error({reason, diagnostic}, operation) do
    {:error,
     {reason,
      diagnostic
      |> Map.put(:operation, operation)
      |> Map.put(:module, __MODULE__)}}
  end
end
