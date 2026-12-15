defmodule NativeElixirPdfUtilities.Compare.Artwork do
  @moduledoc false

  alias NativeElixirPdfUtilities.Compare.Geometry
  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.Reader

  alias NativeElixirPdfUtilities.Validators.{
    ComparisonArtworkValidator,
    PdfValidator,
    TextValidator
  }

  @identity [1.0, 0.0, 0.0, 1.0, 0.0, 0.0]
  @path_sizes %{"m" => 2, "l" => 2, "c" => 6, "v" => 4, "y" => 4, "re" => 4}
  @color_sizes %{"g" => 1, "G" => 1, "rg" => 3, "RG" => 3, "k" => 4, "K" => 4}
  @fill ~w(f F f* B B* b b*)
  @stroke ~w(S s B B* b b*)
  @non_paint ~w(BT ET Tf Tm Td TD T* TL Tc Tw Tz Ts Tj TJ ' " BMC BDC EMC MP DP BX EX)

  @doc false
  @spec extract(TextValidator.context(), [map()], map()) ::
          {:ok, [map()]} | {:error, Diagnostics.detailed_error()}
  def extract(prepared, pages, opts) do
    PdfValidator.with_reader_budget(fn ->
      Enum.zip(prepared.pages, pages)
      |> Enum.reduce_while({:ok, [], %{}}, fn {source, page}, {:ok, results, cache} ->
        graphics = %{
          ctm: @identity,
          fill: [0.0, 0.0, 0.0],
          stroke: [0.0, 0.0, 0.0],
          opacity: %{},
          clip: nil,
          form_clip: nil,
          text_clip: [],
          line: %{"w" => 1.0, "J" => 0.0, "j" => 0.0, "M" => 10.0, "d" => {[], 0.0}},
          font: nil,
          mode: 0,
          resources: source.resources,
          scope: source.ref,
          page_ref: source.ref,
          page: page.number
        }

        state = %{
          images: [],
          vectors: [],
          paint_index: 0,
          text_styles: %{},
          pending_clip: [],
          applied_clip: MapSet.new(),
          text_paint_indices: %{},
          warnings: [],
          cache: cache,
          graphics: graphics,
          stack: [],
          path: []
        }

        context = %{document: prepared.document, page: page, opts: opts}

        case walk(List.flatten(source.contents), state, context) do
          {:ok, output} ->
            result = %{
              images: Enum.reverse(output.images),
              vectors: Enum.reverse(output.vectors),
              text_styles: output.text_styles,
              applied_clip: output.applied_clip,
              text_paint_indices: output.text_paint_indices,
              warnings: Enum.uniq(output.warnings)
            }

            {:cont, {:ok, [result | results], output.cache}}

          error ->
            {:halt, error}
        end
      end)
      |> case do
        {:ok, results, _cache} -> {:ok, Enum.reverse(results)}
        error -> error
      end
    end)
  end

  defp walk(instructions, state, context) do
    Enum.reduce_while(instructions, {:ok, state}, fn instruction, {:ok, state} ->
      case execute(instruction, state, context) do
        {:ok, state} -> {:cont, {:ok, state}}
        error -> {:halt, error}
      end
    end)
  rescue
    ArithmeticError ->
      Diagnostics.error(:content, :invalid_pdf_input, "artwork geometry exceeds numeric range",
        source: "page #{context.page.number}"
      )
  end

  defp execute(instruction, state, context) do
    %{graphics: graphics} = state
    layout? = context.opts.compare_layout
    text? = layout? or context.opts[:mode] == :visual

    case instruction do
      %{operator: "q"} ->
        {:ok, %{state | stack: [graphics | state.stack]}}

      %{operator: "Q"} ->
        [saved | rest] = state.stack
        {:ok, %{state | graphics: saved, stack: rest}}

      %{operator: "cm", operands: matrix} ->
        transform(matrix, state, "cm")

      %{form: %{instructions: instructions} = form} ->
        with {:ok, transformed} <- transform(form.matrix, state, "Do"),
             {:ok, dictionary} <- Reader.dictionary(context.document, form.source_ref),
             {:ok, [x, y, u, v]} <-
               PdfValidator.number_array(context.document, dictionary["BBox"], 4) do
          resources = Map.get(dictionary, "Resources", graphics.resources)

          scope =
            if Map.has_key?(dictionary, "Resources"), do: form.source_ref, else: graphics.scope

          # A form clips in its own coordinates, even when it inherits resources.
          matrix = transformed.graphics.ctm
          box = points("re", [x, y, u - x, v - y], matrix)

          clip =
            case {matrix, graphics.form_clip} do
              {[a, b, c, d, _, _], parent}
              when parent != :oblique and ((a == 0 and d == 0) or (b == 0 and c == 0)) ->
                intersect(parent, bounds(box))

              _ ->
                :oblique
            end

          child = %{transformed.graphics | resources: resources, scope: scope, form_clip: clip}
          nested = %{state | graphics: child, stack: [], path: []}

          with {:ok, result} <- walk(instructions, nested, context) do
            {:ok, %{result | graphics: graphics, stack: state.stack, path: state.path}}
          end
        end

      %{form: %{image: _} = image} ->
        if context.opts.compare_images, do: draw_image(image, state, context), else: {:ok, state}

      %{operator: op} when is_map_key(@color_sizes, op) ->
        with {:ok, color} <-
               ComparisonArtworkValidator.numbers(instruction, @color_sizes[op], graphics.page) do
          property = if op in ~w(g rg k), do: :fill, else: :stroke

          color =
            case color do
              [gray] -> [gray, gray, gray]
              values -> values
            end

          {:ok, %{state | graphics: Map.put(graphics, property, color)}}
        end

      %{operator: op} when layout? and op in ~w(w J j M d) ->
        with {:ok, line} <- ComparisonArtworkValidator.line(instruction, graphics) do
          {:ok, %{state | graphics: %{graphics | line: line}}}
        end

      %{operator: op} when is_map_key(@path_sizes, op) ->
        with {:ok, args} <-
               ComparisonArtworkValidator.numbers(instruction, @path_sizes[op], graphics.page) do
          points = points(op, args, graphics.ctm)
          {:ok, %{state | path: [{op, points} | state.path]}}
        end

      %{operator: "h"} when layout? ->
        {:ok, %{state | path: [{"h", []} | state.path]}}

      %{operator: "n"} ->
        {:ok, %{state | path: []}}

      %{operator: op} when op in ["W", "W*"] ->
        case state.path do
          [{"re", [{x, y}, {u, y}, {u, v}, {x, v}] = points}] when graphics.clip == nil ->
            {:ok, %{state | graphics: %{graphics | clip: bounds(points)}}}

          _ ->
            {:ok, warn(state, :unsupported_graphics)}
        end

      %{operator: op} when op in @stroke or op in @fill ->
        op = if op == "F", do: "f", else: op
        if layout?, do: {:ok, paint(state, context.page, op)}, else: {:ok, %{state | path: []}}

      %{operator: "ET"} when state.pending_clip != [] ->
        clip = Enum.reverse(state.pending_clip, graphics.text_clip)
        {:ok, %{state | graphics: %{graphics | text_clip: clip}, pending_clip: []}}

      %{operator: "Tr", operands: [mode]} ->
        {:ok, %{state | graphics: %{graphics | mode: mode}}}

      %{operator: "gs", graphics_state: attributes} ->
        with {:ok, opacity} <-
               ComparisonArtworkValidator.opacity(context.document, attributes, graphics) do
          unsupported = Map.drop(attributes, ["Type", "Font", "ca", "CA"]) != %{}
          state = if unsupported, do: warn(state, :unsupported_graphics), else: state
          state = %{state | graphics: %{graphics | opacity: opacity}}

          case instruction do
            %{font: font} -> set_font(font, state, context.document)
            _ -> {:ok, state}
          end
        end

      %{font: font} when text? ->
        set_font(font, state, context.document)

      %{decoded: decoded} when text? ->
        {:ok, record_style(state, decoded)}

      %{prepared_values: values} when text? ->
        result =
          for {:text, decoded} <- values, reduce: state do
            state -> record_style(state, decoded)
          end

        {:ok, result}

      %{operator: op, operands: [{:name, "OC"} | _]} when op in ["BMC", "BDC"] ->
        {:ok, warn(state, :unsupported_graphics)}

      %{operator: "BDC", actual_text: text} when is_binary(text) ->
        if context.opts[:mode] == :strict or (context.opts[:mode] == :content and layout?),
          do: {:ok, warn(state, :actual_text)},
          else: {:ok, state}

      %{operator: op} when op in @non_paint or op in ~w(w J j M d h) ->
        {:ok, state}

      _ ->
        {:ok, warn(state, :unsupported_graphics)}
    end
  end

  defp set_font(font, state, document) do
    with {:ok, base} <- Reader.resolve(document, font.dictionary["BaseFont"]) do
      name =
        case base do
          {:name, name} -> Regex.replace(~r/^[A-Z]{6}\+/, name, "")
          _ -> nil
        end

      {:ok, %{state | graphics: %{state.graphics | font: name}}}
    end
  end

  defp transform(matrix, state, operator) do
    graphics = state.graphics

    with {:ok, ctm} <- TextValidator.compose_matrix(matrix, graphics.ctm, graphics.page, operator) do
      {:ok, %{state | graphics: %{graphics | ctm: ctm}}}
    end
  end

  defp record_style(state, decoded) do
    if decoded.text == "" do
      state
    else
      graphics = state.graphics

      style = %{
        font: graphics.font,
        fill: if(graphics.mode in [0, 2, 4, 6], do: graphics.fill),
        stroke: if(graphics.mode in [1, 2, 5, 6], do: graphics.stroke)
      }

      style =
        if style.stroke != nil and graphics.opacity[:stroke_opacity] != 0 do
          line = effective_line(graphics)

          Map.put(style, :line, %{
            line
            | "w" => Tuple.to_list(line["w"]),
              "d" => Tuple.to_list(line["d"])
          })
        else
          style
        end

      style = Map.merge(style, graphics.opacity)
      style = if graphics.clip, do: Map.put(style, :clip, graphics.clip), else: style
      state = if graphics.clip, do: warn(state, :clipped_text), else: state
      # Text extraction estimates advances, not the ink bounds of individual glyphs.
      state = if graphics.form_clip, do: warn(state, :form_clip), else: state
      index = map_size(state.text_styles)

      painted =
        (style.fill != nil and style[:fill_opacity] != 0) or
          (style.stroke != nil and style[:stroke_opacity] != 0)

      state = if painted, do: apply_text_clip(state), else: state

      pending =
        if graphics.mode in 4..7, do: [index | state.pending_clip], else: state.pending_clip

      %{
        state
        | text_styles: Map.put(state.text_styles, index, style),
          pending_clip: pending,
          text_paint_indices: Map.put(state.text_paint_indices, index, state.paint_index),
          paint_index: state.paint_index + 1
      }
    end
  end

  defp draw_image(image, state, context) do
    graphics = state.graphics
    ref = Map.get(image, :source_ref)
    key = {graphics.scope, ref}

    prepared =
      case Map.fetch(state.cache, key) do
        {:ok, item} -> {:ok, item}
        :error -> ComparisonArtworkValidator.image(context.document, graphics, image)
      end

    with {:ok, item} <- prepared do
      cache = if ref, do: Map.put(state.cache, key, item), else: state.cache
      points = points("re", [0, 0, 1, 1], graphics.ctm)
      box = bounds(points)
      tint = if item.stencil?, do: graphics.fill

      fingerprint =
        digest({item.key, tint, graphics.opacity[:fill_opacity], normalize(points, box)})

      image =
        item
        |> Map.drop([:stencil?])
        |> Map.merge(%{
          rect: Geometry.rect(context.page, box),
          key: fingerprint,
          paint_index: state.paint_index
        })

      state = if item.encoded?, do: warn(state, :encoded_image), else: state
      state = if graphics.opacity[:fill_opacity] == 0, do: state, else: check_clip(state, box)

      {:ok,
       %{state | cache: cache, images: [image | state.images], paint_index: state.paint_index + 1}}
    end
  end

  defp points(operator, values, [a, b, c, d, e, f]) do
    values =
      case {operator, values} do
        {"re", [x, y, w, h]} -> [x, y, x + w, y, x + w, y + h, x, y + h]
        _ -> values
      end

    Enum.map(Enum.chunk_every(values, 2), fn [x, y] -> {a * x + c * y + e, b * x + d * y + f} end)
  end

  defp paint(state, page, operator) do
    points = Enum.flat_map(state.path, &elem(&1, 1))

    if points == [] do
      %{state | path: []}
    else
      box = bounds(points)
      clip = state.graphics.form_clip

      case {state.path, operator, clip} do
        {[{"re", [{x, y}, {u, v}, {w, z}, _]}], op, [_ | _]}
        when op in @fill and op not in @stroke and ((x == u and v == z) or (y == v and u == w)) ->
          case intersect(clip, box) do
            [l, b, r, t] when l >= r or b >= t -> %{state | path: []}
            visible -> vector(state, page, operator, visible, box)
          end

        _ ->
          vector(state, page, operator, box, box)
      end
    end
  end

  defp vector(state, page, operator, box, path_box) do
    path = Enum.map(state.path, fn {op, points} -> {op, normalize(points, path_box)} end)

    fill =
      if operator in @fill, do: {state.graphics.fill, state.graphics.opacity[:fill_opacity]}

    stroke =
      if operator in @stroke do
        graphics = state.graphics
        {graphics.stroke, effective_line(graphics), graphics.opacity[:stroke_opacity]}
      end

    # s, b and b* close the last subpath before stroking, just like h.
    closed = operator in ~w(s b b*) or match?([{"h", _} | _], state.path)
    {ink, radius} = stroke_bounds(box, state.path, stroke, closed)
    visible = (fill != nil and elem(fill, 1) != 0) or (stroke != nil and elem(stroke, 2) != 0)
    state = if visible, do: check_clip(state, ink), else: state

    vector = %{
      key: digest({operator, path, fill, stroke}),
      rect: Geometry.rect(page, box),
      ink_rect: Geometry.rect(page, ink),
      cap_radius: radius * page.user_unit,
      paint_index: if(visible, do: state.paint_index),
      paint: operator
    }

    %{state | path: [], vectors: [vector | state.vectors], paint_index: state.paint_index + 1}
  end

  # Placement uses the path itself. Paint order and clipping use the area
  # swept out by the pen, including the end caps of open strokes.
  defp stroke_bounds(box, path, stroke, closed) do
    case stroke do
      {_, %{"w" => {width, height, cross}, "J" => cap, "j" => join, "M" => limit}, alpha}
      when alpha != 0 ->
        [left, bottom, right, top] = box
        straight = match?([{"l", _}, {"m", _}], path)

        {dx, dy} =
          cond do
            # A zero-width hairline still paints one device pixel.
            width == 0 and height == 0 ->
              {0.5, 0.5}

            straight and cross == 0 and cap == 0 and bottom == top ->
              {0, height / 2}

            straight and cross == 0 and cap == 0 and left == right ->
              {width / 2, 0}

            cap == 2 and (cross != 0 or (bottom != top and left != right)) ->
              {width / :math.sqrt(2), height / :math.sqrt(2)}

            true ->
              {width / 2, height / 2}
          end

        ink = [left - dx, bottom - dy, right + dx, top + dy]
        circular = width == height and cross == 0

        radius =
          if straight and cap == 1 and circular and (left == right or bottom == top),
            do: dx,
            else: 0

        ink =
          if join == 0 and not straight and length(path) > 1 and limit > 1 do
            miter_bounds(path, ink, dx, dy, circular, limit, closed)
          else
            ink
          end

        {ink, radius}

      _ ->
        {box, 0}
    end
  end

  # For circular pens, intersect the two offset lines at each corner.
  # Mixed curves and nonuniform pens use the miter limit as an outer bound.
  defp miter_bounds(path, [l, b, r, t] = box, dx, dy, circular, limit, closed) do
    path =
      case path do
        [{"h", _} | rest] -> rest
        _ -> path
      end

    if circular and match?({"m", _}, List.last(path)) and
         Enum.all?(Enum.drop(path, -1), &(elem(&1, 0) == "l")) do
      # Wrap around both end vertices so the closing segment contributes
      # its joins even when the author started at the sharpest corner.
      # Zero-length edges have no direction, including a repeated start point.
      points = path |> Enum.map(fn {_, [point]} -> point end) |> Enum.dedup()
      points = if closed, do: Enum.dedup(points ++ Enum.take(points, 2)), else: points

      points
      |> Enum.chunk_every(3, 1, :discard)
      |> Enum.reduce(box, fn [{a, b}, {x, y}, {c, d}], bounds ->
        u = x - a
        v = y - b
        w = c - x
        z = d - y
        first = :math.sqrt(u * u + v * v)
        second = :math.sqrt(w * w + z * z)
        denominator = first * second + u * w + v * z

        if denominator > 0 and 2 * first * second <= limit * limit * denominator do
          offset = dx / denominator
          x_tip = abs((v * second + z * first) * offset)
          y_tip = abs((u * second + w * first) * offset)
          [left, bottom, right, top] = bounds

          [
            min(left, x - x_tip),
            min(bottom, y - y_tip),
            max(right, x + x_tip),
            max(top, y + y_tip)
          ]
        else
          bounds
        end
      end)
    else
      [l - dx * (limit - 1), b - dy * (limit - 1), r + dx * (limit - 1), t + dy * (limit - 1)]
    end
  end

  defp effective_line(graphics) do
    [a, b, c, d, _, _] = graphics.ctm
    width = graphics.line["w"]
    # The transformed circular pen is an ellipse. Compare its effective
    # dimensions independently of rotations of the input coordinate system.
    pen =
      {width * :math.sqrt(a * a + c * c), width * :math.sqrt(b * b + d * d),
       width * width * (a * b + c * d)}

    line = Map.put(graphics.line, "w", pen)

    case line["d"] do
      {[], _phase} ->
        line

      {lengths, phase} ->
        PdfValidator.charge_reader_budget(:max_work, length(lengths))
        # Distances along a path scale with the CTM. Retain the relative axis
        # scales and shear too when there is no single uniform scale.
        x = a * a + c * c
        y = b * b + d * d
        cross = a * b + c * d
        scale = :math.sqrt(max(x, y))
        dash = {Enum.map(lengths, &(&1 * scale)), phase * scale}
        line = Map.put(line, "d", dash)

        if x == y and cross == 0 do
          line
        else
          Map.put(line, :dash_transform, [x / max(x, y), y / max(x, y), cross / max(x, y)])
        end
    end
  end

  defp intersect(parent, [l, b, r, t] = box) do
    case parent do
      nil -> box
      [x, y, u, v] -> [max(x, l), max(y, b), min(u, r), min(v, t)]
    end
  end

  # Text clipping takes effect at ET. Record the contributing glyphs only
  # when a later mark uses the clip, including across saved graphics states.
  defp apply_text_clip(state) do
    case state.graphics.text_clip do
      [] ->
        state

      indices ->
        applied =
          Enum.reduce_while(indices, state.applied_clip, fn index, used ->
            # The already visited tail is shared by all descendants of this clip.
            if MapSet.member?(used, index),
              do: {:halt, used},
              else: {:cont, MapSet.put(used, index)}
          end)

        warn(%{state | applied_clip: applied}, :text_clip)
    end
  end

  # A rectangular clip enclosing the whole painted object leaves its appearance intact.
  defp check_clip(state, [left, bottom, right, top]) do
    state = apply_text_clip(state)

    state =
      case state.graphics.form_clip do
        nil -> state
        [x0, y0, x1, y1] when left >= x0 and bottom >= y0 and right <= x1 and top <= y1 -> state
        _ -> warn(state, :form_clip)
      end

    case state.graphics.clip do
      [x0, y0, x1, y1] when left < x0 or bottom < y0 or right > x1 or top > y1 ->
        warn(state, :unsupported_graphics)

      _ ->
        state
    end
  end

  defp bounds([{x, y} | rest]) do
    Enum.reduce(rest, [x, y, x, y], fn {u, v}, [x0, y0, x1, y1] ->
      [min(x0, u), min(y0, v), max(x1, u), max(y1, v)]
    end)
  end

  # Compare the path shape independently of translation or a change in extent.
  defp normalize(points, [x0, y0, x1, y1]) do
    width = if x0 == x1, do: 1, else: x1 - x0
    height = if y0 == y1, do: 1, else: y1 - y0

    Enum.map(points, fn {x, y} ->
      {Float.round((x - x0) / width, 8), Float.round((y - y0) / height, 8)}
    end)
  end

  defp digest(term), do: :crypto.hash(:sha256, :erlang.term_to_binary(term, [:deterministic]))

  defp warn(state, warning) do
    %{state | warnings: [warning | state.warnings]}
  end
end
