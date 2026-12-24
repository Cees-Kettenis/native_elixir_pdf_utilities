defmodule NativeElixirPdfUtilities.Validators.RenderImageValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.{Diagnostics, Limits}
  alias NativeElixirPdfUtilities.Pdf.Reader

  alias NativeElixirPdfUtilities.Validators.{
    JpegValidator,
    PdfImageValidator,
    PdfValidator,
    PngValidator,
    RenderFaxValidator,
    ResourceBudgetValidator
  }

  @jpeg [{:name, "DCT"}, {:name, "DCTDecode"}]
  @fax [{:name, "CCF"}, {:name, "CCITTFaxDecode"}, {:name, "JBIG2Decode"}]

  @doc false
  @spec prepare(map(), map() | Reader.value()) ::
          {:ok, map(), map() | nil} | {:error, Diagnostics.detailed_error()}
  def prepare(context, input) do
    object =
      case input do
        %{operator: "BI", form: form} -> form
        ref -> %{source_ref: ref}
      end

    with {:ok, stream} <-
           PdfImageValidator.stream(context.document, context.page_ref, object),
         {:ok, image} <- prepare_image(context, stream),
         {:ok, mask} <- mask(context, stream.dictionary, image) do
      {:ok, image, mask}
    end
  end

  defp prepare_image(context, stream) do
    document = context.document
    dictionary = stream.dictionary

    with {:ok, width} <- Reader.resolve(document, dictionary["Width"]),
         {:ok, height} <- Reader.resolve(document, dictionary["Height"]),
         :ok <- admit(context, width, height),
         {:ok, stencil} <- PdfValidator.optional_entry(document, dictionary, "ImageMask", false),
         {:ok, interpolate} <-
           PdfValidator.optional_entry(document, dictionary, "Interpolate", false),
         {:ok, depth} <-
           PdfValidator.optional_entry(
             document,
             dictionary,
             "BitsPerComponent",
             if(stencil, do: 1)
           ),
         {:ok, stream, codec} <- unpack(context, stream),
         {:ok, bytes} <- samples(context, stream, codec, width, height, depth),
         {:ok, channels, palette} <- color(context, dictionary["ColorSpace"], stencil, depth),
         {:ok, decode} <- Reader.resolve(document, dictionary["Decode"]),
         {:ok, invert} <- decoding(context, decode, channels, palette, depth) do
      row_bytes = div(width * channels * depth + 7, 8)

      image = %{
        width: width,
        height: height,
        depth: depth,
        channels: channels,
        palette: palette,
        interpolate: interpolate,
        stencil: stencil,
        data: bytes,
        jpeg: codec in @jpeg,
        invert: invert != stencil,
        row_bytes: row_bytes
      }

      cond do
        not is_boolean(interpolate) ->
          invalid(context, "image Interpolate must be a boolean")

        dictionary["Matte"] != nil or dictionary["F"] != nil ->
          unsupported(context, "images with Matte or external file data are unsupported")

        image.jpeg and channels == 4 ->
          # The 0.51 renderer can interpret the K channel as alpha.
          unsupported(context, "cannot render four-channel JPEG images")

        image.jpeg ->
          jpeg_image(context, image, stream.dictionary)

        byte_size(bytes) != row_bytes * height ->
          invalid(context, "image sample length disagrees with dimensions and bit depth")

        true ->
          {:ok, image}
      end
    end
  end

  @doc false
  @spec admit_sampling(map(), non_neg_integer(), non_neg_integer(), map() | nil) ::
          :direct | :ok | {:error, Diagnostics.detailed_error()}
  def admit_sampling(context, width, height, mask) do
    # Fully clipped images need no intermediate raster.
    if width == 0 or height == 0 do
      :direct
    else
      with :ok <- admit(context, width, height) do
        if mask, do: admit(context, width, height), else: :ok
      end
    end
  end

  defp admit(context, width, height) do
    cond do
      not (is_integer(width) and width > 0 and is_integer(height) and height > 0) ->
        invalid(context, "image dimensions must be positive integers")

      max(width, height) > Limits.get(:max_raster_dimension) ->
        Diagnostics.error(:image, :resource_limit_exceeded, "image exceeds max_raster_dimension",
          source: "page #{context.page}"
        )

      true ->
        count = width * height
        opts = [source: "page #{context.page}"]

        with :ok <- ResourceBudgetValidator.reserve(:max_raster_pixels, count, :image, opts),
             :ok <- ResourceBudgetValidator.reserve(:max_decoded_bytes, 4 * count, :image, opts),
             :ok <- ResourceBudgetValidator.reserve(:max_work, count, :image, opts) do
          PngValidator.validate_working_buffers(count * 6 + height, count * 4, width * 6, height)
        end
    end
  end

  # Decode any outer transport filters before handing the final compressed
  # image to its codec, as in [/ASCII85Decode /DCTDecode].
  defp unpack(context, stream) do
    with {:ok, filters} <- Reader.resolve(context.document, stream.dictionary["Filter"]) do
      filters = List.wrap(filters)
      codec = List.last(filters)

      if length(filters) > 1 and (codec in @jpeg or codec in @fax) do
        with {:ok, parameters} <-
               Reader.resolve(context.document, stream.dictionary["DecodeParms"]),
             true <-
               is_nil(parameters) or
                 (is_list(parameters) and length(parameters) == length(filters)),
             prefix = %{
               "Filter" => Enum.drop(filters, -1),
               "DecodeParms" => parameters && Enum.drop(parameters, -1)
             },
             {:ok, bytes} <- decoded(context, %{stream | dictionary: prefix}) do
          dictionary =
            stream.dictionary
            |> Map.put("Filter", codec)
            |> Map.put("DecodeParms", parameters && List.last(parameters))

          {:ok, %{stream | dictionary: dictionary, stream: bytes}, codec}
        else
          false -> invalid(context, "image DecodeParms does not match its filters")
          error -> error
        end
      else
        {:ok, stream, codec}
      end
    end
  end

  defp samples(context, stream, codec, width, height, depth) do
    cond do
      codec in @jpeg ->
        # A JPEG is passed through to the rasterizer. Bound repeated references
        # before constructing their data URLs, including large metadata segments.
        size = byte_size(stream.stream)
        opts = [source: "page #{context.page}"]

        with :ok <- ResourceBudgetValidator.reserve(:max_work, size, :image, opts),
             :ok <-
               ResourceBudgetValidator.reserve_counter(
                 :jpeg_data_urls,
                 :max_decoded_bytes,
                 4 * div(size + 2, 3),
                 :image,
                 opts
               ),
             do: {:ok, stream.stream}

      codec in @fax ->
        if depth == 1,
          do: RenderFaxValidator.decode(context, stream, width, height),
          else: invalid(context, "fax images require one bit per component")

      true ->
        decoded(context, stream)
    end
  end

  defp decoded(context, stream) do
    with {:ok, prepared} <-
           PdfValidator.prepare_stream_filters(context.document, stream,
             source: "page #{context.page}"
           ),
         do: Reader.decode_prepared_stream(prepared)
  end

  defp jpeg_image(context, image, dictionary) do
    %{width: width, height: height, channels: channels} = image

    with {:ok, parameters} <- Reader.resolve(context.document, dictionary["DecodeParms"]),
         {:ok, %{width_px: ^width, height_px: ^height, components: components} = metadata}
         when length(components) == channels <- JpegValidator.metadata(image.data) do
      transform = if metadata.color_transform == :ycbcr, do: 1, else: 0

      if image.depth == 8 and image.palette == nil and not image.invert and
           List.wrap(parameters) in [[], [nil], [%{}], [%{"ColorTransform" => transform}]] do
        {:ok, image}
      else
        unsupported(context, "unsupported JPEG color transform or decode mapping")
      end
    else
      {:error, _} = error -> error
      _ -> invalid(context, "invalid JPEG data or mismatched image dimensions or channels")
    end
  end

  defp color(context, source, stencil, depth) do
    cond do
      not is_boolean(stencil) or depth not in [1, 2, 4, 8, 16] or
          (stencil and (depth != 1 or source != nil)) ->
        invalid(context, "invalid image mask or BitsPerComponent")

      stencil ->
        {:ok, 1, nil}

      true ->
        with {:ok, space} <- Reader.resolve(context.document, source),
             {:ok, space} <-
               PdfImageValidator.color_space(context.document, context.resources, space),
             {:ok, space} <- Reader.resolve(context.document, space) do
          case space do
            {:name, "DeviceGray"} ->
              {:ok, 1, nil}

            {:name, "DeviceRGB"} when depth >= 8 ->
              {:ok, 3, nil}

            {:name, "DeviceCMYK"} when depth == 8 ->
              {:ok, 4, nil}

            [{:name, "ICCBased"}, profile] when depth >= 8 ->
              with {:ok, profile} <- Reader.dictionary(context.document, profile),
                   {:ok, n} when n in [1, 3] <- Reader.resolve(context.document, profile["N"]) do
                {:ok, n, nil}
              else
                {:ok, _} -> unsupported(context, "unsupported ICC image channel count")
                error -> error
              end

            [{:name, family}, {:name, base}, high, lookup]
            when family in ["Indexed", "I"] and base in ["DeviceRGB", "RGB"] and depth <= 8 and
                   is_integer(high) and high in 0..255 ->
              with {:ok, {type, table}}
                   when type in [:string, :hex] and byte_size(table) >= 3 * (high + 1) <-
                     PdfValidator.resolve_text_or_stream(context.document, lookup) do
                # PDF clamps indices above hival. PNG needs a color for every index.
                count = Integer.pow(2, depth)
                used = min(count, high + 1)

                palette =
                  binary_part(table, 0, 3 * used) <>
                    :binary.copy(binary_part(table, 3 * (used - 1), 3), count - used)

                {:ok, 1, palette}
              else
                {:ok, _} -> invalid(context, "invalid Indexed image palette")
                error -> error
              end

            _ ->
              unsupported(context, "unsupported image color space or bit depth")
          end
        end
    end
  end

  defp decoding(context, decode, channels, palette, depth) do
    top = if palette, do: Integer.pow(2, depth) - 1, else: 1
    default = List.duplicate([0, top], channels) |> List.flatten()

    cond do
      is_nil(decode) or decode == default ->
        {:ok, false}

      decode == Enum.reverse(default) ->
        {:ok, true}

      true ->
        unsupported(context, "unsupported image Decode mapping")
    end
  end

  defp mask(context, dictionary, image) do
    with {:ok, mask} <- Reader.resolve(context.document, dictionary["Mask"]) do
      soft = dictionary["SMask"]

      cond do
        is_nil(mask) and soft in [nil, {:name, "None"}] ->
          {:ok, nil}

        image.stencil ->
          invalid(context, "an image stencil cannot have a mask")

        is_list(mask) and is_nil(soft) ->
          top = Integer.pow(2, image.depth) - 1
          ranges = if length(mask) == 2 * image.channels, do: Enum.chunk_every(mask, 2), else: []

          if not image.jpeg and length(ranges) == image.channels and
               Enum.all?(
                 ranges,
                 &match?(
                   [a, b] when is_integer(a) and is_integer(b) and 0 <= a and a <= b and b <= top,
                   &1
                 )
               ) do
            with :ok <- admit(context, image.width, image.height), do: {:ok, %{ranges: ranges}}
          else
            unsupported(context, "unsupported image color key mask")
          end

        true ->
          with {:ok, stream} <-
                 PdfValidator.validate_stream(context.document, soft || dictionary["Mask"]),
               true <- stream.dictionary["Mask"] == nil and stream.dictionary["SMask"] == nil,
               {:ok, mask} <- prepare_image(context, stream),
               true <- mask.stencil == is_nil(soft) and mask.channels == 1 and mask.palette == nil do
            {:ok, mask}
          else
            false -> invalid(context, "image mask must be a single grayscale or stencil image")
            error -> error
          end
      end
    end
  end

  defp invalid(context, message),
    do: Diagnostics.error(:image, :invalid_pdf_input, message, source: "page #{context.page}")

  defp unsupported(context, message),
    do:
      Diagnostics.error(:image, :unsupported_pdf_feature, message, source: "page #{context.page}")
end
