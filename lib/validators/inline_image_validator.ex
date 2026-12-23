defmodule NativeElixirPdfUtilities.Validators.InlineImageValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.{Diagnostics, Limits, Tokenizer}
  alias NativeElixirPdfUtilities.Pdf.Reader

  alias NativeElixirPdfUtilities.Validators.{
    FlateValidator,
    PdfValidator,
    ResourceBudgetValidator
  }

  @whitespace [0, 9, 10, 12, 13, 32]
  @ei ~r/[\x00\t\n\f\r ]EI(?=$|[\x00\t\n\f\r ()<>\[\]{}\/%])/

  @doc false
  @spec skip(
          Tokenizer.t(),
          non_neg_integer(),
          pos_integer(),
          {PdfValidator.document(), PdfValidator.value()} | nil
        ) ::
          {:ok, Tokenizer.t(), map(), non_neg_integer()} | {:error, Diagnostics.detailed_error()}
  def skip(tokenizer, count, page, resource_scope \\ nil) do
    with {:ok, dictionary, data_start, count} <- dictionary(tokenizer, [], count, page),
         {:ok, tail} <- image_data(data_start, dictionary, page),
         {:ok, length} <- image_length(tail.bin, dictionary, page, resource_scope),
         true <- length <= tail.size,
         {{:op, "EI"}, end_state} <- Tokenizer.next(%{tail | pos: length}) do
      width = Map.get(dictionary, "W", dictionary["Width"])
      height = Map.get(dictionary, "H", dictionary["Height"])

      image = %{
        image: "inline",
        width: width,
        height: height,
        dictionary: dictionary,
        stream: binary_part(tail.bin, 0, length)
      }

      {:ok, %{tokenizer | pos: data_start.size - tail.size + end_state.pos}, image, count + 2}
    else
      {:error, _} = error -> error
      _ -> invalid(page, "inline image requires an EI operator at the end of its data")
    end
  end

  defp dictionary(tokenizer, tokens, count, page) do
    if count + 2 > Limits.get(:max_entries) do
      Diagnostics.error(
        :content,
        :resource_limit_exceeded,
        "inline image dictionary exceeds max_entries",
        source: "page #{page}"
      )
    else
      case Tokenizer.next(tokenizer) do
        {{:op, "ID"}, data_start} ->
          case Reader.parse_value_tokens([:dict_start | Enum.reverse(tokens, [:dict_end])]) do
            {:ok, dictionary, []} -> {:ok, dictionary, data_start, count + 1}
            {:error, {:resource_limit_exceeded, _}} = error -> error
            _ -> invalid(page, "inline image dictionary is malformed")
          end

        {{:eof, nil}, _} ->
          invalid(page, "inline image dictionary has no ID operator")

        {:error, {reason, diagnostic}} ->
          if reason == :resource_limit_exceeded,
            do: {:error, {reason, diagnostic}},
            else: invalid(page, diagnostic.message)

        {token, next} ->
          dictionary(next, [token | tokens], count + 1, page)
      end
    end
  end

  defp image_data(tokenizer, dictionary, page) do
    remaining = binary_part(tokenizer.bin, tokenizer.pos, tokenizer.size - tokenizer.pos)

    case remaining do
      <<separator, bytes::binary>> when separator in @whitespace ->
        {:ok, Tokenizer.new(bytes)}

      _ ->
        if filter(dictionary) in ["ASCIIHexDecode", "AHx", "ASCII85Decode", "A85"],
          do: {:ok, Tokenizer.new(remaining)},
          else: invalid(page, "inline image ID requires a whitespace delimiter")
    end
  end

  defp image_length(bytes, dictionary, page, resource_scope) do
    case Map.get(dictionary, "L", dictionary["Length"]) do
      length when is_integer(length) and length > 0 ->
        {:ok, length}

      nil ->
        case filter(dictionary) do
          nil -> sample_length(dictionary, page, resource_scope)
          name when name in ["ASCIIHexDecode", "AHx"] -> marker_length(bytes, ">", page)
          name when name in ["ASCII85Decode", "A85"] -> marker_length(bytes, "~>", page)
          name when name in ["RunLengthDecode", "RL"] -> run_length(bytes, 0, page)
          name when name in ["FlateDecode", "Fl"] -> flate_length(bytes, 0, page)
          name when name in ["DCTDecode", "DCT"] -> jpeg_length(bytes, page)
          _ -> unsupported(page, "inline images with this filter require an explicit length")
        end

      _ ->
        invalid(page, "inline image length must be a positive integer")
    end
  end

  defp filter(dictionary) do
    case Map.get(dictionary, "F", dictionary["Filter"]) do
      [{:name, name} | _] -> name
      {:name, name} -> name
      nil -> nil
      _ -> :unknown
    end
  end

  defp sample_length(dictionary, page, resource_scope) do
    mask? = Map.get(dictionary, "IM", dictionary["ImageMask"]) == true
    width = Map.get(dictionary, "W", dictionary["Width"])
    height = Map.get(dictionary, "H", dictionary["Height"])
    depth = if mask?, do: 1, else: Map.get(dictionary, "BPC", dictionary["BitsPerComponent"])
    colorspace = Map.get(dictionary, "CS", dictionary["ColorSpace"])

    cond do
      not (is_integer(width) and width > 0 and is_integer(height) and height > 0) ->
        invalid(page, "inline image dimensions must be positive integers")

      depth not in [1, 2, 4, 8, 16] ->
        invalid(page, "inline image bits per component are invalid")

      true ->
        {document, resources} = resource_scope || {nil, nil}
        result = if mask?, do: {:ok, 1}, else: components(colorspace, document, resources)

        case result do
          {:ok, count} when is_integer(count) and count > 0 ->
            {:ok, div(width * count * depth + 7, 8) * height}

          {:ok, _} ->
            unsupported(page, "inline images with this colour space require an explicit length")

          {:error, _} = failure ->
            failure
        end
    end
  end

  defp components(space, document, resources) do
    case space do
      {:name, name} when name in ["G", "DeviceGray"] ->
        {:ok, 1}

      {:name, name} when name in ["RGB", "DeviceRGB"] ->
        {:ok, 3}

      {:name, name} when name in ["CMYK", "DeviceCMYK"] ->
        {:ok, 4}

      [{:name, name} | _] when name in ["I", "Indexed", "CalGray", "Separation"] ->
        {:ok, 1}

      [{:name, name} | _] when name in ["CalRGB", "Lab"] ->
        {:ok, 3}

      [{:name, "ICCBased"}, profile] when not is_nil(document) ->
        with {:ok, profile} <- Reader.dictionary(document, profile),
             {:ok, count} <- Reader.resolve(document, profile["N"]) do
          {:ok, if(count in [1, 3, 4], do: count)}
        end

      [{:name, "DeviceN"}, names | _] when not is_nil(document) ->
        with {:ok, names} <- Reader.resolve(document, names),
             do: {:ok, if(is_list(names), do: length(names))}

      {:name, name} when not is_nil(resources) ->
        with {:ok, resources} <- Reader.dictionary(document, resources),
             {:ok, spaces} <- Reader.dictionary(document, resources["ColorSpace"] || %{}),
             {:ok, resolved} <- Reader.resolve(document, spaces[name]) do
          # A resource value is the colour space itself, so resolve the family
          # without looking up resource aliases again.
          components(resolved, document, nil)
        end

      _ ->
        {:ok, nil}
    end
  end

  defp marker_length(bytes, marker, page) do
    case :binary.match(bytes, marker) do
      {offset, size} -> {:ok, offset + size}
      :nomatch -> invalid(page, "inline image is missing its filter end marker")
    end
  end

  defp run_length(bytes, count, page) do
    case bytes do
      <<128, _::binary>> ->
        {:ok, count + 1}

      <<code, rest::binary>> ->
        size = if code < 128, do: code + 1, else: 1

        case rest do
          <<_::binary-size(^size), tail::binary>> -> run_length(tail, count + size + 1, page)
          _ -> invalid(page, "inline RunLength image is truncated")
        end

      <<>> ->
        invalid(page, "inline RunLength image has no end marker")
    end
  end

  defp jpeg_length(bytes, page) do
    case bytes do
      <<255, 216, tail::binary>> -> jpeg_markers(tail, 2, page)
      _ -> invalid(page, "inline DCT image has no JPEG start marker")
    end
  end

  defp jpeg_markers(bytes, count, page) do
    case bytes do
      <<255, 217, _::binary>> ->
        {:ok, count + 2}

      <<255, 255, rest::binary>> ->
        jpeg_markers(<<255, rest::binary>>, count + 1, page)

      <<255, marker, length::16, rest::binary>> when marker not in [0, 216] and length >= 2 ->
        size = length - 2

        case rest do
          <<_segment::binary-size(^size), tail::binary>> ->
            if marker == 218,
              do: jpeg_scan(tail, count + length + 2, page),
              else: jpeg_markers(tail, count + length + 2, page)

          _ ->
            invalid(page, "inline DCT image has a truncated JPEG segment")
        end

      _ ->
        invalid(page, "inline DCT image has no JPEG end marker")
    end
  end

  defp jpeg_scan(bytes, count, page) do
    case :binary.match(bytes, <<255>>) do
      {offset, _} ->
        tail = binary_part(bytes, offset, byte_size(bytes) - offset)

        case tail do
          <<255, marker, rest::binary>> when marker == 0 or marker in 208..215 ->
            jpeg_scan(rest, count + offset + 2, page)

          _ ->
            jpeg_markers(tail, count + offset, page)
        end

      :nomatch ->
        invalid(page, "inline DCT image has no JPEG end marker")
    end
  end

  # An EI-like token can occur in binary data. Only a complete zlib stream ending
  # at the candidate delimiter establishes the boundary.
  defp flate_length(bytes, offset, page) do
    case Regex.run(@ei, bytes, offset: offset, return: :index) do
      [{position, size}] ->
        case flate_candidate(bytes, position, page) do
          :incomplete -> flate_length(bytes, position + size, page)
          result -> result
        end

      nil ->
        invalid(page, "inline Flate image has no complete stream followed by EI")
    end
  end

  defp flate_candidate(bytes, position, page) do
    with :ok <-
           ResourceBudgetValidator.reserve(:max_work, position, :content, source: "page #{page}") do
      case check_flate(binary_part(bytes, 0, position)) do
        :ok ->
          {:ok, position}

        :limit ->
          Diagnostics.error(
            :content,
            :resource_limit_exceeded,
            "inline Flate image exceeds max_decoded_bytes or max_decompression_ratio",
            source: "page #{page}"
          )

        :incomplete ->
          if position > 0 and :binary.at(bytes, position - 1) in @whitespace,
            do: flate_candidate(bytes, position - 1, page),
            else: :incomplete
      end
    end
  end

  defp check_flate(bytes) do
    z = :zlib.open()

    try do
      :ok = :zlib.inflateInit(z, 15, :error)

      with :ok <- inflate(z, bytes, PdfValidator.reader_decode_limit(byte_size(bytes))) do
        :zlib.inflateEnd(z)
      end
    catch
      :error, :data_error -> :incomplete
    after
      :zlib.close(z)
    end
  end

  defp inflate(z, data, remaining) do
    case FlateValidator.chunk(:zlib.safeInflate(z, data)) do
      {:ok, status, output} ->
        next = remaining - IO.iodata_length(output)

        cond do
          next < 0 -> :limit
          status == :finished -> :ok
          true -> inflate(z, <<>>, next)
        end

      :invalid_data ->
        :incomplete
    end
  end

  defp invalid(page, message) do
    Diagnostics.error(:content, :invalid_pdf_input, "#{message}; page #{page}",
      source: "page #{page}"
    )
  end

  defp unsupported(page, message) do
    Diagnostics.error(:content, :unsupported_pdf_feature, "#{message}; page #{page}",
      source: "page #{page}"
    )
  end
end
