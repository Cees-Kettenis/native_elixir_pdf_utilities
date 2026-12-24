defmodule NativeElixirPdfUtilities.Validators.RenderFontValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.HtmlToPdf.Font
  alias NativeElixirPdfUtilities.Pdf.{Reader, TextEncoding}

  alias NativeElixirPdfUtilities.Validators.{
    CffCharstringValidator,
    CffFontValidator,
    FontOutlineValidator,
    FontValidator,
    TextResourceValidator
  }

  @typep failure :: {:error, Diagnostics.detailed_error()}

  @doc false
  @spec prepare(map(), binary()) :: {:ok, map()} | failure()
  def prepare(context, name) do
    %{document: document, resources: resources, page: page} = context

    with {:ok, fonts} <- Reader.dictionary(document, resources["Font"]) do
      reference = fonts[name]

      FontValidator.memo({:drawing_font, reference}, fn ->
        with {:ok, dictionary} <- Reader.dictionary(document, reference),
             {:ok, font} <- TextResourceValidator.drawing_font(document, dictionary, name, page),
             {:ok, physical} <- physical_font(font),
             {:ok, descriptor} <- Reader.dictionary(document, physical["FontDescriptor"] || %{}),
             {:ok, face, mapping} <- face(document, physical, descriptor, page, font) do
          advances = if mapping == :unicode, do: List.to_tuple(face.widths)
          {:ok, Map.merge(font, %{face: face, mapping: mapping, advances: advances})}
        end
      end)
    end
  end

  defp physical_font(font) do
    if font.cid_encoding do
      with {:ok, [ref | _]} <- Reader.resolve(font.document, font.dictionary["DescendantFonts"]) do
        Reader.dictionary(font.document, ref)
      end
    else
      {:ok, font.dictionary}
    end
  end

  defp face(document, physical, descriptor, page, font) do
    composite? = font.cid_encoding != nil

    case {physical["Subtype"], descriptor} do
      {{:name, "CIDFontType0"}, %{"FontFile3" => stream}} when composite? ->
        with {:ok, data} <- Reader.decoded_stream(document, stream), do: cff_face(data, page)

      {{:name, type}, %{"FontFile2" => stream}}
      when (composite? and type == "CIDFontType2") or (not composite? and type == "TrueType") ->
        with {:ok, data} <- Reader.decoded_stream(document, stream) do
          # Symbolic byte maps and CIDToGIDMap select outlines without a Unicode cmap.
          result =
            cond do
              composite? ->
                with {:ok, mapping} <- glyph_map(document, physical["CIDToGIDMap"]),
                     {:ok, face, _tables} <- outline_face(data),
                     do: {:ok, face, mapping}

              font.simple_encoding == :built_in ->
                with {:ok, face, tables} <- outline_face(data),
                     {:ok, mapping} <- byte_map(data, tables, page),
                     do: {:ok, face, mapping}

              true ->
                with {:ok, face} <- FontValidator.prepare_ttf(data), do: {:ok, face, :unicode}
            end

          case result do
            {:ok, face, mapping} -> {:ok, Map.put(face, :data, data), mapping}
            :error -> error(page, :invalid_font, "malformed embedded TrueType font")
            failure -> failure
          end
        end

      {{:name, type}, _} when not composite? and type in ["Type1", "TrueType"] ->
        case physical["BaseFont"] do
          {:name, name}
          when not is_map_key(descriptor, "FontFile") and not is_map_key(descriptor, "FontFile3") ->
            substitute(name)

          _ ->
            error(page, :unsupported_pdf_feature, "unsupported PDF font program")
        end

      _ ->
        error(page, :unsupported_pdf_feature, "unsupported or missing PDF font program")
    end
  end

  defp outline_face(data) do
    with {:ok, _, tables} <- FontValidator.prepare_table_directory(data),
         {head, size} when size >= 44 <- tables["head"],
         {maxp, size} when size >= 6 <- tables["maxp"],
         <<units::16>> = binary_part(data, head + 18, 2),
         <<x0::signed-16, y0::signed-16, x1::signed-16, y1::signed-16>> =
           binary_part(data, head + 36, 8),
         <<count::16>> = binary_part(data, maxp + 4, 2),
         true <- units in 16..16_384 and count > 0 do
      {:ok, %{units_per_em: units, glyph_count: count, bbox: {x0, y0, x1, y1}}, tables}
    else
      _ -> :error
    end
  end

  # A symbolic subset can supply a single Macintosh (1, 0) format 0 cmap.
  # Each entry is a glyph index, even for bytes that normally denote controls.
  defp byte_map(data, tables, page) do
    with {offset, length} <- tables["cmap"],
         <<0::16, 1::16, 1::16, 0::16, start::32, _::binary>> = cmap when start >= 12 <-
           binary_part(data, offset, length),
         <<_::binary-size(^start), 0::16, 262::16, _language::16, glyphs::binary-size(256),
           _::binary>> <- cmap do
      {:ok, glyphs}
    else
      _ ->
        error(
          page,
          :unsupported_text_encoding,
          "missing or unsupported symbolic TrueType byte map"
        )
    end
  end

  # A standalone CIDFontType0C stream has no OpenType maxp table. Read its
  # CharStrings count, then validate and execute it with the existing CFF reader.
  defp cff_face(data, page) do
    with <<1, 0, header, _, _::binary>> <- data,
         {:ok, _, offset} <- CffFontValidator.prepare_index(data, header),
         {:ok, {dictionary}, _} <- CffFontValidator.prepare_index(data, offset),
         {:ok, %{17 => [start]}}
         when is_integer(start) and start >= 0 and start + 2 <= byte_size(data) <-
           CffFontValidator.prepare_dictionary(dictionary),
         <<count::16>> = binary_part(data, start, 2),
         {:ok, %{cid?: true} = cff} <- CffCharstringValidator.prepare_metrics(data, count, 1000) do
      mapping = Map.new(Enum.with_index([0 | cff.charset]))

      {:ok, %{outline_format: :cff, cff: cff, units_per_em: 1000, glyph_count: count}, mapping}
    else
      {:error, _} = failure -> failure
      _ -> error(page, :invalid_font, "expected a CID-keyed CFF font")
    end
  end

  defp glyph_map(document, value) do
    if value in [nil, {:name, "Identity"}],
      do: {:ok, :identity},
      else: Reader.decoded_stream(document, value)
  end

  defp substitute(name) do
    family = if String.contains?(name, "Courier"), do: "DejaVu Sans Mono", else: "DejaVu Sans"
    weight = if String.contains?(name, "Bold"), do: 700, else: 400
    style = if String.contains?(name, ["Italic", "Oblique"]), do: :italic, else: :normal

    with {:ok, registry} <-
           FontValidator.memo(:drawing_registry, fn ->
             Font.load_registry(system_font_discovery: false)
           end),
         {:ok, _, face} <- Font.resolve(family, weight, style, registry) do
      {:ok, face, :unicode}
    end
  end

  @doc false
  @spec glyph(map() | nil, binary(), pos_integer()) ::
          {:ok, non_neg_integer(), number(), number(), number(), binary(), binary()} | failure()
  def glyph(font, bytes, page) do
    FontValidator.reserve(:max_entries, 1)

    case font do
      nil ->
        error(page, :invalid_pdf_input, "text requires an active font")

      %{simple_encoding: :built_in} ->
        <<code, rest::binary>> = bytes
        gid = :binary.at(font.mapping, code)

        if gid > 0 and gid < font.face.glyph_count do
          width = Map.get(font.widths, code, font.default_width)
          {:ok, gid, width, 0, 0, <<code>>, rest}
        else
          error(page, :invalid_font, "symbolic character code #{code} has no valid glyph")
        end

      %{cid_encoding: nil, simple_encoding: {encoding, differences}} ->
        <<code, rest::binary>> = bytes

        with {:ok, <<unicode::utf8>>} <- TextEncoding.character(encoding, code, differences),
             gid when is_integer(gid) and gid > 0 <- font.face.cmap[unicode] do
          natural = elem(font.advances, gid) * 1000 / font.face.units_per_em
          width = Map.get(font.widths, code, natural)
          {:ok, gid, width, 0, 0, <<code>>, rest}
        else
          _ ->
            error(
              page,
              :unsupported_text_encoding,
              "no matching glyph for character code #{code}"
            )
        end

      %{cid_encoding: encoding} ->
        FontValidator.reserve(:max_work, Map.get(encoding, :lookup_work, 1))

        with {source, cid, rest} <- TextResourceValidator.drawing_cid(encoding, bytes),
             gid when is_integer(gid) and gid > 0 and gid < font.face.glyph_count <-
               glyph_id(font.mapping, cid) do
          width = Map.get(font.widths, cid, font.default_width)

          {advance, x, y} =
            if font.vertical do
              {advance, origin} = font.vertical.default
              Map.get(font.vertical.metrics, cid, {advance, width / 2, origin})
            else
              {width, 0, 0}
            end

          {:ok, gid, advance, x, y, source, rest}
        else
          _ -> error(page, :invalid_font, "character code has no valid CID or glyph mapping")
        end
    end
  end

  defp glyph_id(mapping, cid) do
    case mapping do
      :identity ->
        cid

      %{} ->
        mapping[cid]

      data when byte_size(data) >= 2 * (cid + 1) ->
        :binary.decode_unsigned(binary_part(data, cid * 2, 2))

      _ ->
        nil
    end
  end

  @doc false
  @spec outline(map(), non_neg_integer(), pos_integer()) ::
          {:ok, reference(), binary()} | :blank | failure()
  def outline(font, gid, page) do
    # Every sheet page has its own SVG definitions, shared by all its text runs.
    key = {:drawing_outline, page, font.encoding_key, gid}

    with {:ok, id, path} <-
           FontValidator.memo(key, fn ->
             with {:ok, path} <- FontOutlineValidator.prepare_path(font.face, gid) do
               id = make_ref()
               {:ok, id, path}
             end
           end) do
      # A use element is small, but the SVG renderer expands its full path.
      FontValidator.reserve(:max_work, byte_size(path))
      FontValidator.reserve(:max_decoded_bytes, byte_size(path))
      if path == "", do: :blank, else: {:ok, id, path}
    end
  end

  @doc false
  @spec mode(non_neg_integer(), pos_integer()) :: :ok | failure()
  def mode(value, page) do
    if value <= 3,
      do: :ok,
      else: error(page, :unsupported_pdf_feature, "text clipping modes are unsupported")
  end

  defp error(page, reason, message) do
    Diagnostics.error(:font, reason, message, source: "page #{page}")
  end
end
