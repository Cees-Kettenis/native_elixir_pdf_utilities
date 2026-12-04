defmodule NativeElixirPdfUtilities.Outlines do
  @moduledoc """
  Reads, writes, and detects PDF document outlines.

  PDF viewers commonly call outline items bookmarks. Exact outline input uses
  one-based page numbers. Automatic detection reuses an existing outline when
  present and otherwise makes a best-effort guess from positioned text and
  relative font sizes.
  """

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.IncrementalWriter
  alias NativeElixirPdfUtilities.Pdf.OutlineDetector
  alias NativeElixirPdfUtilities.Pdf.OutlineWriter
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.Validators.OutlineValidator
  alias NativeElixirPdfUtilities.Validators.IncrementalValidator

  alias NativeElixirPdfUtilities.Validators.ProtectionValidator

  @typedoc "A supported PDF destination view."
  @type view :: OutlineValidator.view()
  @typedoc "A normalized outline item returned by this module."
  @type item :: OutlineValidator.item()
  @typedoc "A concise outline item accepted by `put/2`."
  @type item_input ::
          %{
            required(:title) => String.t(),
            optional(:page) => pos_integer() | nil,
            optional(:view) => view(),
            optional(:open) => boolean(),
            optional(:children) => [item_input()]
          }
          | {String.t(), pos_integer() | nil}
          | {String.t(), pos_integer() | nil, [item_input()]}

  @type error_reason ::
          :operation_worker_failed
          | :encrypted_pdf
          | :invalid_options
          | :unsupported_form
          | :invalid_outlines
          | :invalid_pdf_input
          | :no_outline_source
          | :resource_limit_exceeded
          | :unsupported_pdf_feature
          | :unsupported_text_encoding

  @doc """
  Returns the active PDF outline as a normalized nested list.

  A PDF without an outline returns `{:ok, []}`. Page numbers are one-based.
  Unsupported actions are returned as destinationless items rather than being
  executed or copied.
  """
  @spec get(binary()) ::
          {:ok, [item()]} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  @spec get(binary(), keyword()) ::
          {:ok, [item()]} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def get(pdf, opts \\ []) do
    NativeElixirPdfUtilities.Operation.run(__MODULE__, :get_outlines, fn ->
      with {:ok, opts} <- ProtectionValidator.input_options(opts),
           {:ok, context} <- Reader.read_context(pdf, opts[:password]),
           {:ok, items} <- OutlineValidator.extract(context) do
        {:ok, items}
      else
        {:error, error} -> owned_error(error, :get_outlines)
      end
    end)
  end

  @doc """
  Replaces the active PDF outline and returns an incrementally updated PDF.

  Items may use normalized maps, `{title, page}` tuples, or
  `{title, page, children}` tuples. Passing an empty list removes the active
  outline. A map may set `:view`, `:open`, and `:children`; `:page` may be nil
  for a destinationless grouping item. Leaf items normalize `:open` to `true`
  because they have no children to expand or collapse.

  Revisions keep PDF 2.0 inputs at 2.0 and otherwise default to 1.7.
  Pass `pdf_version: 2` to upgrade a 1.x document.
  """
  @spec put(binary(), [item_input()]) ::
          {:ok, binary()} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  @spec put(binary(), [item_input()], keyword()) ::
          {:ok, binary()} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def put(pdf, items, opts \\ []) do
    NativeElixirPdfUtilities.Operation.run(__MODULE__, :put_outlines, fn ->
      with {:ok, target} <- IncrementalValidator.target(opts),
           {:ok, context} <- Reader.read_context(pdf, opts[:password]),
           {:ok, updated} <- write_items(context, items, target) do
        {:ok, updated}
      else
        {:error, error} -> owned_error(error, :put_outlines)
      end
    end)
  end

  @doc """
  Returns a proposed outline for a PDF.

  Existing outlines are returned unchanged. Otherwise the detector uses
  painted, extractable text and relative font sizes to guess headings. This is
  deliberately best-effort and may require caller adjustment before `put/2`.
  """
  @spec detect(binary()) ::
          {:ok, [item()]} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  @spec detect(binary(), keyword()) ::
          {:ok, [item()]} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def detect(pdf, opts \\ []) do
    NativeElixirPdfUtilities.Operation.run(__MODULE__, :detect_outlines, fn ->
      with {:ok, opts} <- ProtectionValidator.input_options(opts),
           {:ok, context} <- Reader.read_context(pdf, opts[:password]),
           {:ok, items} <- detect_items(context) do
        {:ok, items}
      else
        {:error, error} -> owned_error(error, :detect_outlines)
      end
    end)
  end

  @doc """
  Detects an outline and writes it back to the PDF in one operation.

  On PDF 2.0 upgrades, existing titles are checked for text that the upgrade
  would reinterpret before they are decoded for writing.
  """
  @spec automatic(binary()) ::
          {:ok, binary()} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  @spec automatic(binary(), keyword()) ::
          {:ok, binary()} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def automatic(pdf, opts \\ []) do
    NativeElixirPdfUtilities.Operation.run(__MODULE__, :automatic_outlines, fn ->
      with {:ok, target} <- IncrementalValidator.target(opts),
           {:ok, context} <- Reader.read_context(pdf, opts[:password]),
           :ok <-
             if(target == {2, 0} and context.declaration.version < target,
               do: OutlineValidator.validate_pdf20_upgrade(context.document, context.catalog),
               else: :ok
             ),
           {:ok, items} <- detect_items(context),
           {:ok, updated} <- write_items(context, items, target) do
        {:ok, updated}
      else
        {:error, error} -> owned_error(error, :automatic_outlines)
      end
    end)
  end

  defp detect_items(context) do
    case OutlineValidator.extract(context) do
      {:ok, []} ->
        with :ok <- ProtectionValidator.require_permission(context, :extract),
             {:ok, document} <-
               NativeElixirPdfUtilities.Text.extract_context_spans(context, %{
                 order: :visual,
                 actual_text: false
               }),
             do: OutlineDetector.from_spans(document)

      result ->
        result
    end
  end

  defp write_items(context, items, target) do
    context = Map.put(context, :approval_edit, :outlines)

    with {:ok, items} <- OutlineValidator.normalize(items, length(context.pages)) do
      if items == [] and is_nil(context.catalog["Outlines"]) do
        IncrementalWriter.write(context, [], target)
      else
        with :ok <- OutlineValidator.validate_incremental_capacity(context, items),
             do: OutlineWriter.write(context, items, target)
      end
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
