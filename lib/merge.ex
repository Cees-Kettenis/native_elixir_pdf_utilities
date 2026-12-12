defmodule NativeElixirPdfUtilities.Merge do
  @moduledoc """
  PDF utilities for merging documents through the shared native reader.

  The merger rebuilds its output with a new catalog, flat page tree,
  cross-reference table, and trailer. It resolves modern input structures,
  rewrites active indirect references, materializes inherited page values, and
  preserves stream bytes.
  """

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.AssemblyWriter
  alias NativeElixirPdfUtilities.Pdf.{ProtectionWriter, Reader}
  alias NativeElixirPdfUtilities.Validators.{ModificationValidator, ProtectionValidator}
  alias NativeElixirPdfUtilities.Validators.AssemblyValidator
  alias NativeElixirPdfUtilities.Validators.MergeValidator

  @type pdf_bin :: binary()
  @type input :: pdf_bin() | {pdf_bin(), [password: binary()]}
  @type error_reason ::
          :operation_worker_failed
          | :empty_pdf_list
          | :invalid_options
          | :unsupported_form
          | Reader.error_reason()

  @doc """
  Merges a non-empty list of PDF binaries into one rebuilt PDF.

  Pass `{pdf, password: owner_password}` for each protected input and specify
  `encryption:` for the merged output. Plain and protected inputs may be mixed.

  Input page order determines output page order. Existing outlines are appended
  in input order and their local destinations are remapped to output pages.
  The rebuild retains page labels, named destinations, annotations, AcroForms,
  embedded files, and one retained tag tree. Optional-content layers retain
  their visibility settings. The first input with document metadata supplies
  the output metadata and viewer preferences. When form field trees share a
  top-level name across inputs, their names gain an input-number suffix such
  as `customer_1` and `customer_2`.

  Set `:pdf_version` to `1` for PDF 1.7, the default, or `2` for PDF 2.0.
  Incompatible retained features return a version diagnostic.
  """
  @spec merge([input()]) ::
          {:ok, pdf_bin()} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  @spec merge([input()], keyword()) ::
          {:ok, pdf_bin()} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def merge(inputs, options \\ []) do
    NativeElixirPdfUtilities.Operation.run(__MODULE__, :merge, fn ->
      with {:ok, target} <- AssemblyValidator.target(options, [:pdf_version, :encryption]),
           {:ok, encryption} <- ProtectionValidator.output_options(options[:encryption]),
           {:ok, inputs} <- MergeValidator.validate_inputs(inputs),
           {:ok, prepared} <- prepare_inputs(inputs, target, encryption),
           {:ok, {remapped, metadata}} <- AssemblyValidator.prepare_output(prepared, target),
           {:ok, output} <- AssemblyWriter.write(remapped, metadata),
           {:ok, output} <- ProtectionWriter.write(output, if(encryption, do: {:new, encryption})) do
        {:ok, output}
      else
        {:error, {reason, diagnostic}} ->
          {:error,
           {reason,
            diagnostic
            |> Map.put(:operation, :merge)
            |> Map.put(:module, __MODULE__)}}
      end
    end)
  end

  defp prepare_inputs(inputs, target, encryption) do
    inputs
    |> Enum.with_index(1)
    |> Enum.reduce_while({:ok, [], false}, fn {input, index}, {:ok, prepared, has_metadata} ->
      source = "merge input #{index}"

      {pdf, password} =
        case input do
          {pdf, [password: password]} -> {pdf, password}
          pdf -> {pdf, nil}
        end

      with {:ok, context} <- Reader.read_for_import(pdf, :new, password),
           {:ok, context} <- ModificationValidator.prepare_copy(context),
           :ok <- ProtectionValidator.merge_input(context, encryption),
           {:ok, assembly_input} <-
             AssemblyValidator.prepare_merge(context, target,
               source: source,
               earlier_metadata: has_metadata
             ) do
        features = Map.get(assembly_input, :catalog_features, %{})
        has_metadata = has_metadata or features[:info] != nil or features[:metadata] != nil
        {:cont, {:ok, [assembly_input | prepared], has_metadata}}
      else
        {:error, {reason, diagnostic}} ->
          {:halt, {:error, {reason, Diagnostics.with_context(diagnostic, source: source)}}}
      end
    end)
    |> case do
      {:ok, prepared, _has_metadata} -> {:ok, Enum.reverse(prepared)}
      error -> error
    end
  end
end
