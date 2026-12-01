defmodule NativeElixirPdfUtilities.Validators.PdfImageValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Validators.PdfVersionValidator

  @doc "Checks version requirements for the prepared image and its soft mask."
  @spec validate_version(pos_integer(), pos_integer() | nil, PdfVersionValidator.version()) ::
          :ok | {:error, Diagnostics.detailed_error()}
  def validate_version(image_depth, mask_depth, target) do
    # ISO 32000-1, 8.9.5, and ISO 32000-2, 8.9.5.1: 16-bit components were added in PDF 1.5.
    cond do
      image_depth == 16 ->
        PdfVersionValidator.require_version(target, {1, 5}, "16-bit image samples")

      mask_depth == 16 ->
        PdfVersionValidator.require_version(target, {1, 5}, "16-bit soft mask samples")

      mask_depth != nil ->
        PdfVersionValidator.require_version(target, {1, 4}, "soft mask")

      true ->
        :ok
    end
  end
end
