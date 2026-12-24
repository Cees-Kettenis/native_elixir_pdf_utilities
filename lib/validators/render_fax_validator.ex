defmodule NativeElixirPdfUtilities.Validators.RenderFaxValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.Validators.{PdfValidator, ResourceBudgetValidator}

  # ITU-T T.6 (11/1988), tables 2 and 3. The first 64 codes terminate a
  # run. The rest add multiples of 64. Both colours share the final 13.
  @white ~w(
    00110101 000111 0111 1000 1011 1100 1110
    1111 10011 10100 00111 01000 001000 000011
    110100 110101 101010 101011 0100111 0001100 0001000
    0010111 0000011 0000100 0101000 0101011 0010011 0100100
    0011000 00000010 00000011 00011010 00011011 00010010 00010011
    00010100 00010101 00010110 00010111 00101000 00101001 00101010
    00101011 00101100 00101101 00000100 00000101 00001010 00001011
    01010010 01010011 01010100 01010101 00100100 00100101 01011000
    01011001 01011010 01011011 01001010 01001011 00110010 00110011
    00110100 11011 10010 010111 0110111 00110110 00110111
    01100100 01100101 01101000 01100111 011001100 011001101 011010010
    011010011 011010100 011010101 011010110 011010111 011011000 011011001
    011011010 011011011 010011000 010011001 010011010 011000 010011011
  )
  @black ~w(
    0000110111 010 11 10 011 0011 0010
    00011 000101 000100 0000100 0000101 0000111 00000100
    00000111 000011000 0000010111 0000011000 0000001000 00001100111 00001101000
    00001101100 00000110111 00000101000 00000010111 00000011000 000011001010 000011001011
    000011001100 000011001101 000001101000 000001101001 000001101010 000001101011 000011010010
    000011010011 000011010100 000011010101 000011010110 000011010111 000001101100 000001101101
    000011011010 000011011011 000001010100 000001010101 000001010110 000001010111 000001100100
    000001100101 000001010010 000001010011 000000100100 000000110111 000000111000 000000100111
    000000101000 000001011000 000001011001 000000101011 000000101100 000001011010 000001100110
    000001100111 0000001111 000011001000 000011001001 000001011011 000000110011 000000110100
    000000110101 0000001101100 0000001101101 0000001001010 0000001001011 0000001001100 0000001001101
    0000001110010 0000001110011 0000001110100 0000001110101 0000001110110 0000001110111 0000001010010
    0000001010011 0000001010100 0000001010101 0000001011010 0000001011011 0000001100100 0000001100101
  )
  @long ~w(
    00000001000 00000001100 00000001101 000000010010 000000010011 000000010100 000000010101
    000000010110 000000010111 000000011100 000000011101 000000011110 000000011111
  )
  @codes (for {colour, words} <- [{1, @white}, {0, @black}],
              {word, index} <- Enum.with_index(words ++ @long),
              into: %{} do
            # A leading 1 keeps the codeword length significant.
            {{colour, String.to_integer("1" <> word, 2)},
             if(index < 64, do: index, else: (index - 63) * 64)}
          end)

  @doc "Decodes the admitted one-bit image to byte-aligned rows, retaining PDF sample polarity."
  @spec decode(map(), map(), pos_integer(), pos_integer()) ::
          {:ok, binary()} | {:error, Diagnostics.detailed_error()}
  def decode(context, stream, width, height) do
    opts = [source: "page #{context.page}"]
    output = div(width + 7, 8) * height

    with {:ok, filter} <- Reader.resolve(context.document, stream.dictionary["Filter"]),
         {:ok, parms} <- Reader.resolve(context.document, stream.dictionary["DecodeParms"]),
         {:ok, data, settings} <- prepare(filter, parms, stream.stream, width, height, opts),
         :ok <- PdfValidator.validate_decoded_stream_size(byte_size(data), output),
         :ok <- ResourceBudgetValidator.reserve(:max_decoded_bytes, output, :image, opts),
         :ok <- ResourceBudgetValidator.reserve(:max_work, bit_size(data), :image, opts),
         :ok <- PdfValidator.validate_reader_size(width + 3, :max_entries) do
      {rows, rest} = rows(data, width, height, settings, [], [])
      # The end-of-facsimile-block marker is two twelve-bit EOL codes.
      padding =
        case rest do
          <<1::12, 1::12, tail::bitstring>> -> tail
          _ when settings.end_block -> throw(:invalid_fax)
          _ -> rest
        end

      if bit_size(padding) > 7 or padding != <<0::size(bit_size(padding))>>,
        do: throw(:invalid_fax)

      {:ok, IO.iodata_to_binary(Enum.reverse(rows))}
    end
  catch
    :invalid_fax ->
      Diagnostics.error(:image, :invalid_pdf_input, "invalid or truncated Group 4 image data",
        source: "page #{context.page}"
      )
  end

  defp prepare(filter, parameters, data, width, height, opts) do
    parms =
      case parameters do
        [value] -> value
        other -> other
      end

    if filter in [{:name, "JBIG2Decode"}, [{:name, "JBIG2Decode"}]] do
      # T.88 sections 6 and 7. One page information segment followed by
      # a single, full-page immediate generic region with MMR compression.
      case data do
        <<first::32, 48, 0, page, 19::32, ^width::32, ^height::32, _resolution::64, 0, 0::16,
          next::32, kind, 0, page, size::32, ^width::32, ^height::32, 0::64, 0, 1, fax::binary>>
        when page > 0 and next > first and kind in [38, 39] and size == byte_size(fax) + 18 and
               parms in [nil, %{}] ->
          {:ok, fax, %{invert: false, align: false, end_block: false}}

        _ ->
          Diagnostics.error(
            :image,
            :unsupported_pdf_feature,
            "JBIG2 requires a single full-page MMR generic region",
            opts
          )
      end
    else
      # ISO 32000-2, 7.4.6. Refuse unsupported coding options before
      # consuming a bit so a Group 3 stream cannot be mistaken for Group 4.
      if is_map(parms) and is_integer(parms["K"]) and parms["K"] < 0 and
           Map.get(parms, "Columns", 1728) == width and Map.get(parms, "Rows", 0) in [0, height] and
           Map.get(parms, "EndOfLine", false) == false and
           Map.get(parms, "DamagedRowsBeforeError", 0) == 0 and
           Enum.all?(
             ~w(BlackIs1 EncodedByteAlign EndOfBlock),
             &is_boolean(Map.get(parms, &1, false))
           ) do
        {:ok, data,
         %{
           invert: Map.get(parms, "BlackIs1", false),
           align: Map.get(parms, "EncodedByteAlign", false),
           end_block: Map.get(parms, "EndOfBlock", true)
         }}
      else
        Diagnostics.error(
          :image,
          :unsupported_pdf_feature,
          "CCITT requires Group 4 with matching Columns and Rows",
          opts
        )
      end
    end
  end

  # Each change marks the first pixel after the current run. The fictitious
  # first row is white. Sentinel changes provide b1/b2 at the right edge.
  defp rows(data, width, remaining, settings, previous, decoded) do
    if remaining == 0 do
      {decoded, data}
    else
      reference = Enum.reverse(previous, [{width, 1}, {width, 0}, {width, 1}])
      {rest, changes} = line(data, width, reference, -1, 1, [])

      bits =
        Enum.reduce(Enum.reverse(changes), <<>>, fn {x, colour}, acc ->
          run = x - bit_size(acc)
          value = if settings.invert, do: colour - 1, else: -colour
          <<acc::bitstring, value::size(run)>>
        end)

      row = <<bits::bitstring, 0::size(Integer.mod(-width, 8))>>
      skip = if settings.align, do: rem(bit_size(rest), 8), else: 0
      <<_::size(^skip), next::bitstring>> = rest
      rows(next, width, remaining - 1, settings, changes, [row | decoded])
    end
  end

  defp line(data, width, reference, position, colour, changes) do
    if position == width do
      {data, changes}
    else
      # Keep the first unconsumed reference change, even if b1 is the
      # following change. A left vertical offset may need this point again.
      remaining = Enum.drop_while(reference, fn {x, _} -> x <= position end)

      [{b1, _}, {b2, _} | _] =
        case remaining do
          [{_, ^colour} | _] -> remaining
          [_ | rest] -> rest
        end

      case data do
        <<1::4, rest::bitstring>> when b2 < width ->
          line(rest, width, remaining, b2, colour, changes)

        <<1::3, rest::bitstring>> ->
          {a1, rest} = run(rest, colour, max(position, 0), width, 1)
          {a2, rest} = run(rest, 1 - colour, a1, width, 1)
          if a1 <= position or (a2 == a1 and a1 != width), do: throw(:invalid_fax)
          line(rest, width, remaining, a2, colour, [{a2, 1 - colour}, {a1, colour} | changes])

        _ ->
          {delta, rest} =
            case data do
              <<1::1, rest::bitstring>> -> {0, rest}
              <<1::2, sign::1, rest::bitstring>> -> {2 * sign - 1, rest}
              <<1::5, sign::1, rest::bitstring>> -> {4 * sign - 2, rest}
              <<1::6, sign::1, rest::bitstring>> -> {6 * sign - 3, rest}
              _ -> throw(:invalid_fax)
            end

          a1 = b1 + delta
          if a1 <= position or a1 > width, do: throw(:invalid_fax)
          line(rest, width, remaining, a1, 1 - colour, [{a1, colour} | changes])
      end
    end
  end

  defp run(data, colour, x, width, prefix) do
    case data do
      <<bit::1, rest::bitstring>> when prefix < 8192 ->
        code = prefix * 2 + bit

        case @codes[{colour, code}] do
          nil -> run(rest, colour, x, width, code)
          n when x + n > width -> throw(:invalid_fax)
          n when n >= 64 -> run(rest, colour, x + n, width, 1)
          n -> {x + n, rest}
        end

      _ ->
        throw(:invalid_fax)
    end
  end
end
