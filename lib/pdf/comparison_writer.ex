defmodule NativeElixirPdfUtilities.Pdf.ComparisonWriter do
  @moduledoc false

  alias NativeElixirPdfUtilities.HtmlToPdf.{Font, PdfWriter}
  alias NativeElixirPdfUtilities.Pdf.{FormWriter, InfoCodec, Reader, StampWriter}
  alias NativeElixirPdfUtilities.Validators.{FormValidator, StampValidator}

  @ink {0.09, 0.15, 0.23}
  @muted {0.31, 0.38, 0.47}
  @line {0.8, 0.84, 0.88}
  @added {0, 0.502, 0.333}
  @removed {0.769, 0.169, 0.212}
  @modified {0.8, 0.478, 0}
  @moved {0.15, 0.36, 0.77}
  @height 842
  @body_height 738
  @top 64

  @doc false
  @spec write(map(), map(), map(), map()) :: {:ok, binary()} | {:error, {atom(), map()}}
  def write(original, revised, report, options) do
    changes = Enum.with_index(report.changes, 1)
    by_page = change_index(changes)

    uncertain =
      for %{source: side, page: page} <- report[:warnings] || [],
          into: MapSet.new(),
          do: {side, page}

    sizes = %{original: original.comparison_sizes, revised: revised.comparison_sizes}

    version =
      if {2, 0} in [original.declaration.version, revised.declaration.version], do: 2, else: 1

    with {:ok, registry} <- Font.load_registry(system_font_discovery: false),
         {:ok, _, font} <- Font.resolve("DejaVu Sans", 400, :normal, registry) do
      reviews =
        for pair <- report.pages,
            edits = page_edits(pair, by_page),
            options.pages == :all or edits != [] or pair.action != :matched or
              MapSet.member?(uncertain, {:original, pair.original}) or
              MapSet.member?(uncertain, {:revised, pair.revised}) do
          sheet(pair, edits, sizes, options.presentation, report.complete?, font)
        end

      summaries =
        if options.summary or reviews == [] do
          summaries(changes, report, font)
        else
          []
        end

      sheets = Enum.with_index(reviews, length(summaries) + 1)
      pages = summaries ++ Enum.map(reviews, & &1.page)

      with {:ok, pdf} <- PdfWriter.render(pages, pdf_version: version),
           {:ok, pdf} <- import_pages(pdf, sheets, original, :original, options) do
        import_pages(pdf, sheets, revised, :revised, options)
      end
    end
  end

  defp change_index(changes) do
    for {change, id} <- changes,
        side <- [:original, :revised],
        item = change[side],
        location <- Map.get(item, :widgets, [item]),
        number = location[:page] do
      {{side, number}, {change, id, side, location}}
    end
    |> Enum.group_by(&elem(&1, 0), &elem(&1, 1))
  end

  defp page_edits(pair, index) do
    (Map.get(index, {:original, pair.original}, []) ++
       Map.get(index, {:revised, pair.revised}, []))
    |> Enum.group_by(&elem(&1, 1))
    |> Enum.sort()
    |> Enum.map(fn {id, [{change, _, _, _} | _] = entries} ->
      regions = Enum.map(entries, fn {_, _, side, item} -> {side, item} end)
      {Map.put(change, :regions, regions), id}
    end)
  end

  defp summaries(changes, report, font) do
    rows = if changes == [], do: [[]], else: Enum.chunk_every(changes, 16)

    for {group, index} <- Enum.with_index(rows, 1) do
      heading = if index == 1, do: "Document comparison", else: "Changes continued"

      status =
        if report.complete?,
          do: "Compared all supported content",
          else: "Partial comparison  /  #{length(report.warnings)} warnings"

      header = [
        label(font, heading, 32, 45, 22, @ink),
        label(font, "#{count_label(changes)}    /    #{status}", 32, 74, 11, @muted),
        label(font, "Original", 193, 115, 10, @muted),
        label(font, "Revised", 385, 115, 10, @muted),
        label(font, "Change", 32, 115, 10, @muted)
      ]

      details =
        group
        |> Enum.with_index()
        |> Enum.flat_map(fn {{change, id}, row} ->
          y = 145 + row * 42

          [
            rect(32, y - 20, 531, 0.6, @line),
            label(font, "#{id}  #{description(change)}", 32, y, 10, color(change.action), 150),
            label(font, location(change), 32, y + 14, 8, @muted, 150),
            label(font, excerpt(change, change.original), 193, y, 10, @ink, 178),
            label(font, excerpt(change, change.revised), 385, y, 10, @ink, 178)
          ]
        end)

      %{size: {595, @height}, boxes: header ++ details}
    end
  end

  defp sheet(pair, edits, sizes, presentation, complete?, font) do
    {width, panel} =
      case presentation do
        :side_by_side -> {1190, 558}
        :overlay -> {595, 539}
        :tracked_changes -> {842, 521}
      end

    sources =
      for side <- [:original, :revised], number = pair[side] do
        {side, sizes[side][number]}
      end

    scale =
      sources
      |> Enum.map(fn {_, size} -> min(panel / size.width, @body_height / size.height) end)
      |> Enum.min()

    frames =
      for {side, size} <- sources,
          presentation != :tracked_changes or side == :revised or is_nil(pair.revised),
          into: %{} do
        x = if presentation == :side_by_side and side == :revised, do: 604, else: 28
        y = @height - @top - size.height * scale
        {side, %{source: pair[side], matrix: [scale, 0, 0, scale, x, y]}}
      end

    title =
      case presentation do
        :side_by_side -> "Side by side"
        :overlay -> "Overlay"
        :tracked_changes -> "Tracked changes"
      end

    title = if complete?, do: title, else: title <> "  /  Partial comparison"

    header = [
      label(font, title, 28, 29, 15, @ink),
      label(font, count_label(edits), width - 125, 29, 10, @muted),
      rect(28, 38, width - 56, 0.6, @line)
    ]

    left = page_label("Original", pair.original)
    right = page_label("Revised", pair.revised)

    headings =
      case presentation do
        :side_by_side ->
          [label(font, left, 28, 54, 10, @muted), label(font, right, 604, 54, 10, @muted)]

        :overlay ->
          [
            label(font, left <> "  /  Red", 28, 54, 10, @removed),
            label(font, right <> "  /  Cyan", 208, 54, 10, {0, 0.43, 0.49})
          ]

        :tracked_changes ->
          [
            label(font, left <> "    /    " <> right, 28, 54, 10, @muted)
            | tracked_notes(edits, font)
          ]
      end

    marks = highlights(pair, edits, frames, panel, presentation, font)

    legend =
      for {{text, shade}, i} <-
            Enum.with_index([
              {"Added", @added},
              {"Removed", @removed},
              {"Modified", @modified},
              {"Moved", @moved}
            ]),
          box <- [
            rect(28 + 110 * i, 818, 8, 8, shade),
            label(font, text, 41 + 110 * i, 826, 9, @ink)
          ],
          do: box

    page = %{size: {width, @height}, boxes: header ++ headings ++ marks ++ legend}
    %{page: page, frames: frames}
  end

  defp highlights(pair, edits, frames, panel, presentation, font) do
    # A deletion has no revised region. On the tracked sheet mark its former
    # location, even though only the revised artwork is shown.
    for {change, id} <- edits,
        {side, item} <- change.regions,
        item[:page] == pair[side],
        [l, t, r, b] <- [item[:rect]],
        frame =
          frames[side] ||
            (presentation == :tracked_changes && is_nil(change.revised) && frames.revised),
        [scale, _, _, _, x, _] = frame.matrix,
        left = max(0, l * scale),
        top = max(0, t * scale),
        right = min(panel, r * scale),
        bottom = min(@body_height, b * scale),
        left <= right and top <= bottom do
      {id, change.action, x + left, @top + top, max(1, right - left), max(1, bottom - top)}
    end
    |> Enum.uniq()
    |> Enum.flat_map(fn {id, action, left, top, width, height} ->
      fill = color(action)

      [
        rect(left - 1, top - 1, width + 2, height + 2, Tuple.insert_at(fill, 3, 0.14), fill),
        label(font, "#{id}", max(2, left - 16), top + 6, 7, fill, 16)
      ]
    end)
  end

  defp tracked_notes(edits, font) do
    rows =
      edits
      |> Enum.take(13)
      |> Enum.with_index()
      |> Enum.flat_map(fn {{change, id}, i} ->
        y = @top + 13 + 54 * i
        before = label(font, excerpt(change, change.original), 580, y + 15, 9, @removed, 225)
        after_label = label(font, excerpt(change, change.revised), 580, y + 29, 9, @added, 225)

        strike =
          if change.original && change.type in [:text, :form],
            do: [
              rect(
                580,
                y + 12,
                Font.text_width(before.text, font, before.font_size),
                0.7,
                @removed
              )
            ],
            else: []

        [
          rect(568, y - 12, 1.5, 43, color(change.action)),
          label(font, "#{id}  #{description(change)}", 580, y, 10, @ink, 225),
          before,
          after_label | strike
        ]
      end)

    if length(edits) > 13,
      do: [label(font, "#{length(edits) - 13} more changes", 580, 796, 10, @muted) | rows],
      else: rows
  end

  defp page_label(name, number) do
    if number, do: "#{name}    /    Page #{number}", else: "#{name}    /    No matching page"
  end

  defp count_label(changes) do
    if length(changes) == 1, do: "1 change", else: "#{length(changes)} changes"
  end

  defp description(change) do
    subject = Map.get(change, :subject, change.type)
    String.capitalize(to_string(subject)) <> " " <> to_string(change.action)
  end

  defp location(change) do
    case change[:field] do
      nil ->
        for side <- [:original, :revised], page = get_in(change, [side, :page]) do
          "p. #{page}"
        end
        |> Enum.join("  /  ")

      field ->
        to_string(field)
    end
  end

  defp excerpt(change, item) do
    case item do
      nil ->
        "-"

      %{rect: [l, t, _, _]} when change.action == :moved ->
        "Left #{round(l)} pt, top #{round(t)} pt"

      %{rect: [l, t, r, b]} when change.action == :resized ->
        "#{round(r - l)} × #{round(b - t)} pt"

      %{width: w, height: h, rotation: angle} ->
        "#{round(w)} × #{round(h)} pt, #{angle}°"

      %{width: w, height: h} ->
        "#{w} × #{h} px"

      %{text: text} ->
        text

      %{flags: flags} when is_integer(flags) and Bitwise.band(flags, 8192) != 0 ->
        "********"

      %{value: value} when is_list(value) ->
        Enum.join(Enum.take(value, 8), ", ")

      %{value: value} ->
        to_string(value)

      %{page: page} ->
        "Page #{page}"
    end
  end

  defp color(action) do
    case action do
      :added -> @added
      :removed -> @removed
      :moved -> @moved
      _ -> @modified
    end
  end

  defp label(font, text, x, y, size, color, width \\ 600) do
    text =
      text
      |> String.slice(0, 72)
      |> String.replace(~r/\s+/u, " ")
      |> String.trim()

    text = if text == "", do: "(empty)", else: text

    text =
      for <<cp::utf8 <- text>>, into: "" do
        if Font.supports_text?(font, <<cp::utf8>>),
          do: <<cp::utf8>>,
          else: "U+" <> Integer.to_string(cp, 16)
      end

    text =
      if Font.text_width(text, font, size) > width do
        String.slice(text, 0, max(1, trunc(width / size) - 2)) <> "…"
      else
        text
      end

    %{
      type: :text,
      x: x,
      y: @height - y,
      text: text,
      font_size: size,
      color: color,
      font: Font.pdf_name(font),
      font_face: font
    }
  end

  defp rect(x, top, width, height, fill, stroke \\ nil) do
    %{
      type: :rect,
      x: x,
      y: @height - top - height,
      width: width,
      height: height,
      fill_color: fill,
      stroke_color: stroke,
      stroke_width: if(stroke, do: 1, else: 0),
      border_radius: 0
    }
  end

  defp import_pages(pdf, sheets, source, side, options) do
    frames =
      for {sheet, target} <- sheets,
          frame = sheet.frames[side],
          do: Map.put(frame, :target, target)

    if frames == [] do
      {:ok, pdf}
    else
      with {:ok, target} <- Reader.read_admitted(pdf),
           {:ok, source} <- widget_artwork(source, options.compare_forms),
           {:ok, plan} <- StampValidator.prepare_review(target, source, frames) do
        plan =
          if options.presentation == :overlay do
            %{plan | placements: Enum.map(plan.placements, &tint(&1, side))}
          else
            plan
          end

        StampWriter.write(plan)
      end
    end
  end

  defp widget_artwork(source, include?) do
    if include? and Map.has_key?(source.catalog, "AcroForm") do
      with {:ok, form} <- FormValidator.inspect_document(source),
           fields =
             Enum.map(form.fields, fn field ->
               widgets =
                 Enum.map(field.widgets, fn widget ->
                   %{
                     widget
                     | hidden: widget.hidden or is_nil(FormValidator.normal_appearance(widget))
                   }
                 end)

               %{field | widgets: widgets}
             end),
           {:ok, placements} <- FormValidator.prepare_flatten(source, fields) do
        artwork =
          placements
          |> Enum.group_by(& &1.widget.page)
          |> Map.new(fn {page, entries} -> {page, FormWriter.widget_artwork(entries, %{})} end)

        {:ok, Map.put(source, :widget_artwork, artwork)}
      end
    else
      {:ok, source}
    end
  end

  # Each isolated page becomes a colour separation. Multiplying the two leaves
  # matching black ink black and distinguishes removed red from added cyan ink.
  defp tint(placement, side) do
    source = placement.source
    [l, b, r, t] = source.crop_box
    {name, source_resources} = blend(source.resources, "Lighten")
    {multiply, target_resources} = blend(placement.target.resources, "Multiply")
    rgb = if side == :original, do: "1 0 0", else: "0 1 1"

    box =
      Enum.map_join([l, b, r - l, t - b], " ", fn n ->
        {:ok, value} = InfoCodec.serialize_value(n)
        IO.iodata_to_binary(value)
      end)

    content =
      "q 1 1 1 rg #{box} re f Q\nq\n#{source.content}\nQ\n/#{name} gs #{rgb} rg #{box} re f\n"

    group = %{"S" => {:name, "Transparency"}, "I" => true, "CS" => {:name, "DeviceRGB"}}

    placement
    |> Map.put(:source, %{source | content: content, group: group, resources: source_resources})
    |> put_in([:target, :resources], target_resources)
    |> Map.put(:graphics_state, multiply)
  end

  defp blend(resources, mode) do
    states = Map.get(resources, "ExtGState", %{})

    name =
      Stream.iterate(1, &(&1 + 1))
      |> Enum.find_value(fn i ->
        key = "Review#{mode}#{i}"
        unless Map.has_key?(states, key), do: key
      end)

    state = %{"BM" => {:name, mode}}
    {name, Map.put(resources, "ExtGState", Map.put(states, name, state))}
  end
end
