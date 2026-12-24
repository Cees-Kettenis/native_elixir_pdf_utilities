defmodule NativeElixirPdfUtilities.Validators.PdfImageValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.Validators.{PdfValidator, PdfVersionValidator}

  @inline_keys %{
    "W" => "Width",
    "H" => "Height",
    "CS" => "ColorSpace",
    "BPC" => "BitsPerComponent",
    "D" => "Decode",
    "DP" => "DecodeParms",
    "F" => "Filter",
    "IM" => "ImageMask",
    "I" => "Interpolate"
  }
  @spaces %{"G" => "DeviceGray", "RGB" => "DeviceRGB", "CMYK" => "DeviceCMYK"}

  @doc false
  @spec stream(map(), tuple(), map()) :: {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def stream(document, page_ref, image) do
    case image do
      %{source_ref: ref} ->
        PdfValidator.validate_stream(document, ref)

      %{dictionary: dictionary, stream: bytes} ->
        dictionary = Map.new(dictionary, fn {k, v} -> {Map.get(@inline_keys, k, k), v} end)
        {:ok, %{ref: page_ref, dictionary: dictionary, stream: bytes}}
    end
  end

  @doc false
  @spec color_space(map(), PdfValidator.value(), PdfValidator.value()) ::
          {:ok, PdfValidator.value()} | {:error, Diagnostics.detailed_error()}
  def color_space(document, resources, space) do
    case space do
      {:name, name} when name in ~w(G RGB CMYK DeviceGray DeviceRGB DeviceCMYK) ->
        {:ok, {:name, Map.get(@spaces, name, name)}}

      {:name, name} ->
        with {:ok, resources} <- Reader.dictionary(document, resources),
             {:ok, spaces} <- Reader.dictionary(document, resources["ColorSpace"]) do
          Reader.fetch(document, spaces, name)
        end

      _ ->
        {:ok, space}
    end
  end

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
