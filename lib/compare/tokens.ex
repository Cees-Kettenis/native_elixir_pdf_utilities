defmodule NativeElixirPdfUtilities.Compare.Tokens do
  @moduledoc false

  alias NativeElixirPdfUtilities.{Diagnostics, Text}
  alias NativeElixirPdfUtilities.Compare.Geometry
  alias NativeElixirPdfUtilities.Validators.{PdfValidator, TextValidator}

  @doc false
  @spec extract(TextValidator.context(), [map()], map()) ::
          {:ok, [[map()]]} | {:error, {atom(), map()}}
  def extract(prepared, pages, opts) do
    replacements? = opts.mode == :content and not opts.compare_layout
    options = %{order: :visual, actual_text: replacements?, span_parts: &parts/2}

    with {:ok, text} <- Text.extract_prepared_spans(prepared, options) do
      {:ok, Enum.zip_with(text.pages, pages, &tokens(&1.spans, &2, opts))}
    end
  rescue
    ArithmeticError ->
      Diagnostics.error(
        :geometry,
        :invalid_pdf_input,
        "Text exceeds the comparison coordinate range",
        module: __MODULE__
      )
  end

  @doc false
  @spec key(String.t(), map()) :: String.t()
  def key(text, opts) do
    text = String.normalize(text, :nfc)
    text = if opts.ignore_case, do: String.downcase(text), else: text
    if opts.ignore_whitespace, do: text |> String.split() |> Enum.join(" "), else: text
  end

  # Measure words while the font and spacing from the text operation are still available.
  # A glyph may expand to several Unicode characters. Without one-to-one mapping,
  # approximate word boundaries by their share of the decoded text.
  defp parts(state, decoded) do
    PdfValidator.charge_reader_budget(:max_work, byte_size(decoded.text))

    case split_words(decoded.text, decoded.text, nil, 0, []) do
      [{word, _}] ->
        [{word, 1.0}]

      lengths ->
        if Enum.sum_by(lengths, &elem(&1, 1)) == length(Map.get(decoded, :codes, [])) do
          codes = Map.take(decoded, [:codes, :source_codes, :width_codes])

          {widths, _} =
            Enum.map_reduce(lengths, codes, fn {word, count}, remaining ->
              {part, rest} = split_codes(remaining, count)
              {{word, TextValidator.text_advance(state, part)}, rest}
            end)

          if Enum.sum_by(widths, &elem(&1, 1)) == 0, do: lengths, else: widths
        else
          lengths
        end
    end
  end

  # A single Tj can contain the entire document. Charge each run as we discover
  # it, before allocating a list of matches for the whole operand.
  defp split_words(start, remaining, whitespace?, count, words) do
    case remaining do
      "" ->
        Enum.reverse([{start, count} | words])

      <<code::utf8, tail::binary>> ->
        space? = code in 9..13 or code == 32 or (code > 127 and String.trim(<<code::utf8>>) == "")

        if space? == whitespace? do
          split_words(start, tail, space?, count + 1, words)
        else
          PdfValidator.charge_reader_budget(:max_entries, 1)

          words =
            if count == 0 do
              words
            else
              word = binary_part(start, 0, byte_size(start) - byte_size(remaining))
              [{word, count} | words]
            end

          split_words(remaining, tail, space?, 1, words)
        end
    end
  end

  defp split_codes(codes, count) do
    Enum.reduce(codes, {%{}, %{}}, fn {key, values}, {part, rest} ->
      {first, tail} = Enum.split(values, count)
      {Map.put(part, key, first), Map.put(rest, key, tail)}
    end)
  end

  defp tokens(spans, page, opts) do
    [origin_x, origin_y | _] = Geometry.rect(page, page.media_box)

    {pieces, _} =
      spans
      |> Enum.filter(fn span ->
        opts.mode != :visual or painted?(span, page) or
          (span.adds_to_clip_path? and MapSet.member?(page.applied_clip, span.source_index))
      end)
      |> Enum.flat_map_reduce(nil, fn span, previous ->
        pieces = positions(page, span, origin_x, origin_y)
        first = hd(pieces)
        next = %{x: span.end_x, y: span.end_y, space?: List.last(pieces).space?}

        # Infer a word boundary for text painted at separate positions. Never
        # expand the gap into a potentially unbounded number of spaces.
        if previous && !previous.space? && !first.space? &&
             max(abs(span.x - previous.x), abs(span.y - previous.y)) * page.user_unit >
               max(1.5, first.style.size * 0.15) do
          PdfValidator.charge_reader_budget(:max_entries, 1)
          {[%{first | text: " ", space?: true, paint_index: nil} | pieces], next}
        else
          {pieces, next}
        end
      end)

    pieces
    |> Enum.chunk_by(& &1.space?)
    |> Enum.reject(&(opts.ignore_whitespace and hd(&1).space?))
    |> Enum.map(fn [first | _] = group ->
      text = Enum.map_join(group, & &1.text)
      style = word_style(group, opts)

      rect =
        Enum.reduce(group, first.rect, fn %{rect: [l, t, r, b]}, [x0, y0, x1, y1] ->
          [min(x0, l), min(y0, t), max(x1, r), max(y1, b)]
        end)

      %{
        text: text,
        key: key(text, opts),
        style: style,
        rect: rect,
        paint_index: first.paint_index
      }
    end)
  end

  # Join equal adjacent operands before normalization. Run offsets count UTF-8
  # bytes in the normalized text so composed and decomposed words compare alike.
  defp word_style([first | rest] = group, opts) do
    if Enum.all?(rest, &(&1.style == first.style)) do
      first.style
    else
      {runs, _} =
        group
        |> Enum.chunk_by(& &1.style)
        |> Enum.map_reduce(0, fn [start | _] = run, offset ->
          normalized = run |> Enum.map_join(& &1.text) |> key(opts)
          {Map.put(start.style, :offset, offset), offset + byte_size(normalized)}
        end)

      Map.put(first.style, :runs, runs)
    end
  end

  defp painted?(span, page) do
    paint = Map.get(page.text_styles, span.source_index, %{})

    (span.render_mode in [0, 2, 4, 6] and Map.get(paint, :fill_opacity, 1) > 0) or
      (span.render_mode in [1, 2, 5, 6] and Map.get(paint, :stroke_opacity, 1) > 0)
  end

  # Keep both glyph axes. The bounds alone lose reflection and shear.
  # Factor out positive scale and translation so placement still uses the caller's tolerance.
  defp direction(x, y, scale) do
    length = max(abs(x), abs(y))

    if length == 0 or scale == 0 do
      [0, 0]
    else
      divisor = if scale < 0, do: -length, else: length
      [Float.round(x / divisor, 8), Float.round(y / divisor, 8)]
    end
  end

  defp positions(page, span, origin_x, origin_y) do
    unit = page.user_unit
    [a, b, c, d, e, f] = PdfValidator.multiply_matrices(span.ctm, span.text_matrix)

    # Vertical baselines include a per-glyph offset. Centre the word on the
    # writing axis through the text origin. Horizontal text uses an estimated
    # ascent and descent around the displayed baseline, including text rise.
    {start, perpendicular, descent} =
      if span[:writing_mode] == 1 do
        [left, top | _] = Geometry.rect(page, [e, f, e, f])
        {{left, top}, {a, -b}, 0.5}
      else
        {{span.x * unit + origin_x, span.y * unit + origin_y}, {c, -d}, 0.2}
      end

    {x, y} = perpendicular

    {x, y} =
      case page.rotation do
        0 -> {x, y}
        90 -> {-y, x}
        180 -> {-x, -y}
        270 -> {y, -x}
      end

    scale = span.font_size * unit
    size = :math.sqrt(x * x + y * y) * abs(scale)
    paint = Map.get(page.text_styles, span.source_index)
    horizontal = Map.get(span, :horizontal_scale, 100)
    orientation = [direction(a, b, scale * horizontal), direction(c, d, scale)]
    style = %{size: size, paint: paint, render_mode: span.render_mode, orientation: orientation}
    {left, right} = Enum.min_max([-descent * x * scale, (1 - descent) * x * scale])
    {top, bottom} = Enum.min_max([-descent * y * scale, (1 - descent) * y * scale])

    paint_index =
      if painted?(span, page), do: Map.get(page, :text_paint_indices, %{})[span.source_index]

    total = Enum.sum_by(span.parts, &elem(&1, 1))
    dx = (span.end_x - span.x) * unit / total
    dy = (span.end_y - span.y) * unit / total

    {pieces, _} =
      Enum.map_reduce(span.parts, start, fn {word, width}, {x, y} ->
        end_x = x + dx * width
        end_y = y + dy * width

        rect = [
          min(x, end_x) + left,
          min(y, end_y) + top,
          max(x, end_x) + right,
          max(y, end_y) + bottom
        ]

        space? = String.trim(word) == ""

        piece = %{
          text: word,
          rect: rect,
          style: style,
          space?: space?,
          paint_index: unless(space?, do: paint_index)
        }

        {piece, {end_x, end_y}}
      end)

    pieces
  end
end
