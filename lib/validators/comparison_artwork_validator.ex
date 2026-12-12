defmodule NativeElixirPdfUtilities.Validators.ComparisonArtworkValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.Validators.{PdfValidator, TextValidator}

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
  @image_fields ~w(Width Height ColorSpace BitsPerComponent Decode ImageMask Mask SMask
                   Interpolate Intent Matte SMaskInData)

  @doc false
  @spec numbers(map(), pos_integer(), pos_integer()) ::
          {:ok, [float()]} | {:error, Diagnostics.detailed_error()}
  def numbers(instruction, size, page) do
    case TextValidator.numbers(instruction.operands, size) do
      :error -> invalid(page, "#{instruction.operator} requires #{size} numeric operands")
      result -> result
    end
  end

  @doc false
  @spec line(map(), map()) :: {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def line(instruction, graphics) do
    case {instruction.operator, instruction.operands} do
      {"d", [{:array, lengths}, phase]} ->
        with {:ok, lengths} <- TextValidator.numbers(lengths, length(lengths)),
             {:ok, phase} <- TextValidator.number(phase) do
          {:ok, Map.put(graphics.line, "d", {lengths, phase * 1.0})}
        else
          :error -> invalid(graphics.page, "invalid dash pattern")
        end

      _ ->
        with {:ok, [value]} <- numbers(instruction, 1, graphics.page) do
          {:ok, Map.put(graphics.line, instruction.operator, value)}
        end
    end
  end

  @doc false
  @spec opacity(map(), map(), map()) :: {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def opacity(document, attributes, graphics) do
    attributes
    |> Map.take(["ca", "CA"])
    |> Enum.reduce_while({:ok, graphics.opacity}, fn {name, source}, {:ok, opacity} ->
      case Reader.resolve(document, source) do
        {:ok, alpha} when is_number(alpha) and alpha >= 0 and alpha <= 1 ->
          key = if name == "ca", do: :fill_opacity, else: :stroke_opacity

          updated =
            if alpha == 1, do: Map.delete(opacity, key), else: Map.put(opacity, key, alpha * 1.0)

          {:cont, {:ok, updated}}

        _ ->
          {:halt, invalid(graphics.page, "ExtGState opacity must be between zero and one")}
      end
    end)
  end

  @doc false
  @spec image(map(), map(), map()) :: {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def image(document, graphics, image) do
    with true <- is_integer(image.width) and image.width > 0,
         true <- is_integer(image.height) and image.height > 0,
         {:ok, source} <- stream(document, graphics.page_ref, image),
         {:ok, space} <-
           color_space(document, graphics.resources, source.dictionary["ColorSpace"]),
         {:ok, samples, encoded?} <- samples(document, source),
         attributes = source.dictionary |> Map.take(@image_fields) |> Map.put("ColorSpace", space),
         {:ok, signature} <- PdfValidator.value_signature(document, attributes) do
      {:ok,
       %{
         key: {samples, signature},
         width: image.width,
         height: image.height,
         stencil?: signature["ImageMask"] == true,
         encoded?: encoded?
       }}
    else
      false -> invalid(graphics.page, "image dimensions must be positive integers")
      :unresolved -> invalid(graphics.page, "image appearance contains an unresolved reference")
      error -> error
    end
  end

  defp stream(document, page_ref, image) do
    case image do
      %{source_ref: ref} ->
        PdfValidator.validate_stream(document, ref)

      %{dictionary: dictionary, stream: bytes} ->
        dictionary = Map.new(dictionary, fn {k, v} -> {Map.get(@inline_keys, k, k), v} end)
        {:ok, %{ref: page_ref, dictionary: dictionary, stream: bytes}}
    end
  end

  defp color_space(document, resources, space) do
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

  defp samples(document, source) do
    case PdfValidator.prepare_stream_filters(document, source, []) do
      {:ok, prepared} ->
        with {:ok, bytes} <- Reader.decode_prepared_stream(prepared) do
          {:ok, :crypto.hash(:sha256, bytes), false}
        end

      {:error, {:unsupported_pdf_feature, _}} ->
        # For JPEG, JPX, etc., equality of samples cannot be inferred from
        # different compressed streams. Keep that distinction in the report.
        PdfValidator.charge_reader_budget(:max_work, byte_size(source.stream))
        filters = Map.take(source.dictionary, ["Filter", "DecodeParms"])

        with {:ok, encoding} <- PdfValidator.value_signature(document, filters) do
          {:ok, {encoding, :crypto.hash(:sha256, source.stream)}, true}
        end

      error ->
        error
    end
  end

  defp invalid(page, message) do
    Diagnostics.error(:content, :invalid_pdf_input, message, source: "page #{page}")
  end
end
