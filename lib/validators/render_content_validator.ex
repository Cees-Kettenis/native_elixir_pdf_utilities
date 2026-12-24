defmodule NativeElixirPdfUtilities.Validators.RenderContentValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.Validators.{PdfValidator, TextValidator}

  @doc false
  @spec xobject(map(), binary()) ::
          {:ok, :image | :form, tuple()} | {:error, Diagnostics.detailed_error()}
  def xobject(context, name) do
    document = context.document

    with {:ok, ref} <- Reader.fetch(document, context.resources["XObject"], name),
         {:ok, dictionary} <- Reader.dictionary(document, ref),
         {:ok, subtype} <- Reader.resolve(document, dictionary["Subtype"]) do
      cond do
        dictionary["OC"] != nil ->
          unsupported_layer()

        subtype == {:name, "Image"} ->
          {:ok, :image, ref}

        subtype == {:name, "Form"} ->
          {:ok, :form, ref}

        true ->
          Diagnostics.error(:content, :unsupported_pdf_feature, "cannot render XObject /#{name}")
      end
    end
  end

  @doc false
  @spec unsupported_layer() :: {:error, Diagnostics.detailed_error()}
  def unsupported_layer do
    Diagnostics.error(
      :content,
      :unsupported_pdf_feature,
      "preview depends on optional content visibility"
    )
  end

  # A clip or form can retain a full target layer until its children finish.
  # Count simultaneous pixmaps and the temporary clip mask before entering Rust.
  @doc false
  @spec layer(map(), non_neg_integer()) :: :ok | {:error, Diagnostics.detailed_error()}
  def layer(context, extra) do
    depth = context.layers + extra
    pixels = context.pixels

    with :ok <- PdfValidator.validate_value_depth(depth),
         :ok <- PdfValidator.validate_reader_size(pixels * (depth + 1), :max_raster_pixels),
         :ok <-
           PdfValidator.validate_reader_size(
             pixels * (12 + depth * 4),
             :max_operation_memory_bytes
           ) do
      PdfValidator.charge_reader_budget(:max_raster_work, pixels)
    end
  end

  @doc false
  @spec form(map(), tuple(), map()) ::
          {:ok, map(), [number()], [number()]} | {:error, Diagnostics.detailed_error()}
  def form(context, ref, graphics) do
    document = context.document

    with false <- MapSet.member?(context.forms, ref),
         :ok <- layer(context, 1),
         {:ok, form} <- Reader.dictionary(document, ref),
         {:ok, group} <- group(document, form["Group"]),
         {:ok, resources} <-
           Reader.dictionary(document, Map.get(form, "Resources", context.resources)),
         {:ok, [l, b, r, t]} <- PdfValidator.number_array(document, form["BBox"], 4),
         {:ok, matrix} <-
           PdfValidator.number_array(document, Map.get(form, "Matrix", [1, 0, 0, 1, 0, 0]), 6),
         {:ok, matrix} <-
           TextValidator.compose_matrix(matrix, graphics.matrix, context.page, "Do"),
         :ok <- PdfValidator.validate_geometry_numbers(matrix) do
      child = %{
        context
        | resources: resources,
          forms: MapSet.put(context.forms, ref),
          layers: context.layers + 1
      }

      child = Map.put(child, :group, group)
      {:ok, child, matrix, [min(l, r), min(b, t), abs(r - l), abs(t - b)]}
    else
      true -> Diagnostics.error(:content, :invalid_pdf_input, "recursive Form XObject")
      error -> error
    end
  end

  defp group(document, value) do
    if is_nil(value) do
      {:ok, false}
    else
      with {:ok, group} <- Reader.dictionary(document, value),
           {:ok, {:name, "Transparency"}} <- Reader.resolve(document, group["S"]),
           {:ok, false} <- PdfValidator.optional_entry(document, group, "K", false),
           {:ok, true} <- PdfValidator.optional_entry(document, group, "I", false) do
        {:ok, true}
      else
        {:error, _} = error ->
          error

        _ ->
          Diagnostics.error(
            :content,
            :unsupported_pdf_feature,
            "form groups require isolated transparency without knockout"
          )
      end
    end
  end
end
