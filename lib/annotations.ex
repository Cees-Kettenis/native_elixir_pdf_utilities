defmodule NativeElixirPdfUtilities.Annotations do
  @moduledoc """
  Lists and edits supported PDF comments, text markup and stamps.

  Page numbers start at one. Geometry uses default PDF page coordinates, with
  the origin and axes of the page before viewer rotation. Edits append a revision.
  """

  alias NativeElixirPdfUtilities.{Diagnostics, Operation}
  alias NativeElixirPdfUtilities.Pdf.{IncrementalWriter, Reader}

  alias NativeElixirPdfUtilities.Validators.{
    AnnotationEditValidator,
    IncrementalValidator,
    ModificationValidator
  }

  @type annotation_reference :: {:ref, {pos_integer(), non_neg_integer()}}
  @type result(value) :: {:ok, value} | {:error, {atom(), Diagnostics.diagnostic()}}

  @doc """
  Lists supported annotations in page order. Pass `page: number` to select one.

  Each result includes its page, subtype, text, rectangle and document-local
  reference. Direct annotations have a nil reference and cannot be selected for
  editing. Reply results include their parent's reference.
  """
  @spec list(binary(), keyword()) :: result([map()])
  def list(pdf, opts \\ []) do
    run(:list, fn ->
      with {:ok, context} <- Reader.read_validated(pdf),
           do: AnnotationEditValidator.list(context, opts)
    end)
  end

  @doc """
  Adds an annotation to a one-based page and returns the edited PDF.

  Supply a `:type` of `:text`, `:reply`, `:highlight`, `:underline`,
  `:strikeout` or `:stamp`, and a `:rect` list of four numbers
  `[left, bottom, right, top]`. Optional `:contents` and `:author` are UTF-8
  strings. Optional `:color` takes one Gray, three RGB or four CMYK components
  in the range 0 to 1. Use an empty list for a transparent color.
  Replies require a `:reply_to` reference on the same page. Stamps accept
  a standard `:name` such as `"Approved"` and default to `"Draft"`.
  For text markup, `:quad_points` is an optional flat list of four PDF coordinate
  pairs per quadrilateral, starting at bottom-left and continuing bottom-right,
  top-right, top-left. Without quads the rectangle supplies one quadrilateral.

  Edits default to PDF 1.7. Pass `pdf_version: 2` to write PDF 2.0.
  """
  @spec add(binary(), pos_integer(), map(), keyword()) :: result(binary())
  def add(pdf, page, annotation, opts \\ []) do
    edit(pdf, :add, opts, &AnnotationEditValidator.add(&1, page, annotation))
  end

  @doc """
  Updates a supported annotation using the reference returned by `list/2`.

  The patch accepts geometry, color, text and stamp-name fields from `add/4`.
  Set `:contents` or `:author` to nil to clear it. The type and reply parent
  are fixed. Edits that change the visible markup regenerate its appearance.
  """
  @spec update(binary(), annotation_reference(), map(), keyword()) :: result(binary())
  def update(pdf, reference, patch, opts \\ []) do
    edit(pdf, :update, opts, &AnnotationEditValidator.update(&1, reference, patch))
  end

  defp edit(pdf, operation, opts, prepare) do
    run(operation, fn ->
      with {:ok, target} <- IncrementalValidator.target(opts),
           {:ok, context} <- Reader.read_validated(pdf),
           :ok <- ModificationValidator.validate(context),
           {:ok, objects} <- prepare.(context) do
        IncrementalWriter.write(context, objects, target)
      end
    end)
  end

  defp run(operation, callback) do
    Operation.run(__MODULE__, operation, fn ->
      case callback.() do
        {:error, {reason, diagnostic}} ->
          {:error, {reason, Map.merge(diagnostic, %{module: __MODULE__, operation: operation})}}

        result ->
          result
      end
    end)
  end
end
