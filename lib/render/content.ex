defmodule NativeElixirPdfUtilities.Render.Content do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Render.{Glyph, Graphics, Image, Shading, Text}

  alias NativeElixirPdfUtilities.Validators.{
    PdfValidator,
    RenderAnnotationValidator,
    RenderContentValidator,
    TextValidator
  }

  @text ~w(BT ET Tf Tm Td TD T* TL Tc Tw Tz Tr Ts Tj TJ ' ")

  @type direct :: {:canvas, [tuple()], (-> iodata())}

  @doc false
  @spec draw(map(), map(), boolean(), boolean()) ::
          {:ok, iodata() | direct()} | {:error, Diagnostics.detailed_error()}
  def draw(source, tile, annotations?, clip?) do
    page = tile.page

    context = %{
      document: source.document,
      resources: page.resources,
      page: page.page_number,
      page_ref: page.ref,
      scale: tile.scale * page.user_unit,
      crop_box: page.crop_box,
      device: tile.device,
      viewport: {tile.x, tile.y, tile.width, tile.height},
      pixels: source.pixels,
      layers: if(clip?, do: 1, else: 0),
      direct:
        source.direct and not clip? and
          (not annotations? or page.dictionary["Annots"] in [nil, []]),
      forms: MapSet.new()
    }

    preparation = TextValidator.new_preparation_context(source.declaration.version)
    graphics = Graphics.new()
    text = Text.new()

    with :ok <- RenderContentValidator.layer(context, 0),
         {:ok, body, preparation} <- stream(context, page.contents, graphics, text, preparation),
         {:ok, appearances} <-
           if(annotations?,
             do: RenderAnnotationValidator.appearances(source, page),
             else: {:ok, []}
           ) do
      Enum.reduce_while(appearances, {:ok, body, preparation}, fn {ref, matrix},
                                                                  {:ok, svg, prep} ->
        placed = %{graphics | matrix: matrix}

        result =
          case ref do
            {:ref, _} ->
              form(context, ref, placed, text, prep)

            {:widget, resources, {width, height}, instructions} ->
              child = %{context | resources: resources, layers: context.layers + 1, direct: false}

              with :ok <- RenderContentValidator.layer(context, 1),
                   {:ok, drawing, prep} <-
                     draw_instructions(child, instructions, placed, text, prep) do
                bounds = ~s(<rect width="#{width}" height="#{height}"/>)
                {:ok, [start_clip(bounds, matrix), drawing, "</g>"], prep}
              end
          end

        case result do
          {:ok, drawing, prep} -> {:cont, {:ok, [svg, drawing], prep}}
          error -> {:halt, error}
        end
      end)
      |> case do
        {:ok, svg, _} -> {:ok, svg}
        error -> error
      end
    end
  end

  defp stream(context, refs, graphics, text, preparation) do
    with {:ok, contents, preparation} <-
           TextValidator.prepare_contents(
             context.document,
             context.resources,
             refs,
             context.page,
             preparation
           ) do
      draw_instructions(context, List.flatten(contents), graphics, text, preparation)
    end
  end

  defp draw_instructions(context, instructions, graphics, text, preparation) do
    state = %{
      graphics: graphics,
      text: text,
      path: Graphics.path(),
      clips: 0,
      stack: [],
      depth: 0,
      drawings: [],
      preparation: preparation
    }

    Enum.reduce_while(instructions, {:ok, state}, fn instruction, {:ok, state} ->
      PdfValidator.charge_reader_budget(:max_work, 1)

      case execute(instruction, state, context) do
        {:ok, next} -> {:cont, {:ok, next}}
        error -> {:halt, error}
      end
    end)
    |> case do
      {:ok, result} ->
        items = Enum.reverse(result.drawings, List.duplicate("</g>", result.clips))
        {:ok, finish(items, context.direct), result.preparation}

      error ->
        error
    end
  end

  defp execute(%{operator: op, operands: args} = instruction, state, context) do
    graphics = state.graphics

    case op do
      "q" ->
        saved = {graphics, state.text, state.clips}

        with :ok <- PdfValidator.validate_value_depth(state.depth + 1) do
          {:ok, %{state | stack: [saved | state.stack], depth: state.depth + 1}}
        end

      "Q" ->
        [{graphics, text, clips} | stack] = state.stack
        # q/Q save text parameters, but the text and line matrices belong to BT/ET.
        text = %{text | text_matrix: state.text.text_matrix, line_matrix: state.text.line_matrix}
        ends = String.duplicate("</g>", state.clips - clips)

        {:ok,
         %{
           state
           | stack: stack,
             depth: state.depth - 1,
             graphics: graphics,
             text: text,
             clips: clips,
             drawings: if(ends == "", do: state.drawings, else: [ends | state.drawings])
         }}

      "BDC" when hd(args) == {:name, "OC"} ->
        RenderContentValidator.unsupported_layer()

      mark when mark in ~w(BMC BDC EMC MP DP BX EX) ->
        {:ok, state}

      "Do" ->
        [{:name, name}] = args

        with {:ok, kind, ref} <- RenderContentValidator.xobject(context, name) do
          case kind do
            :image ->
              image(context, ref, state)

            :form ->
              with {:ok, drawing, prep} <-
                     form(
                       %{context | layers: context.layers + state.clips},
                       ref,
                       graphics,
                       state.text,
                       state.preparation
                     ) do
                {:ok, %{state | drawings: [drawing | state.drawings], preparation: prep}}
              end
          end
        end

      "BI" ->
        image(context, instruction, state)

      "sh" ->
        with {:ok, drawing} <-
               Shading.paint(Map.put(context, :id, unique_id()), instruction, graphics) do
          {:ok, paint(state, drawing)}
        end

      text_op when text_op in @text ->
        direct = context.direct and graphics.blend == "normal" and graphics.fill_opacity == 1
        graphics = Map.merge(graphics, %{device: context.device, direct: direct})

        with {:ok, text, drawing} <- Text.execute(instruction, state.text, graphics, context) do
          state = %{state | text: text}

          if direct and drawing != [] do
            {:ok, %{state | drawings: [{:run, graphics, drawing} | state.drawings]}}
          else
            {:ok, paint(state, drawing)}
          end
        end

      _ ->
        with {:ok, graphics, path, drawing, clip} <-
               Graphics.execute(instruction, graphics, state.path, context) do
          result = paint(%{state | graphics: graphics, path: path}, drawing)

          if clip do
            with :ok <- RenderContentValidator.layer(context, result.clips + 1) do
              start = start_clip(clip, graphics.matrix)
              {:ok, %{result | clips: result.clips + 1, drawings: [start | result.drawings]}}
            end
          else
            {:ok, result}
          end
        end
    end
  end

  defp image(context, image, state) do
    context =
      Map.merge(context, %{
        fill: state.graphics.fill,
        matrix: state.graphics.matrix,
        id: unique_id()
      })

    with {:ok, drawing} <- Image.paint(context, image) do
      {:ok, paint(state, [~s(<g opacity="#{state.graphics.fill_opacity}">), drawing, "</g>"])}
    end
  end

  defp form(context, ref, graphics, text, prep) do
    with {:ok, child, matrix, [x, y, w, h]} <- RenderContentValidator.form(context, ref, graphics),
         inner =
           if(child.group,
             do: %{graphics | fill_opacity: 1, stroke_opacity: 1, blend: "normal"},
             else: graphics
           ),
         {:ok, body, prep} <-
           stream(%{child | direct: false}, [ref], %{inner | matrix: matrix}, text, prep) do
      bounds = ~s(<rect x="#{x}" y="#{y}" width="#{w}" height="#{h}"/>)
      # In an isolated group the invoking opacity applies once to the composite.
      body =
        if child.group do
          [
            ~s(<g opacity="#{graphics.fill_opacity}" style="isolation:isolate;mix-blend-mode:#{graphics.blend}">),
            body,
            "</g>"
          ]
        else
          body
        end

      {:ok, [start_clip(bounds, matrix), body, "</g>"], prep}
    end
  end

  defp unique_id, do: System.unique_integer([:positive])

  defp start_clip(path, matrix) do
    id = "clip#{unique_id()}"

    [
      ~s|<clipPath id="#{id}" transform="matrix(#{Enum.join(matrix, " ")})">|,
      path,
      ~s|</clipPath><g clip-path="url(##{id})">|
    ]
  end

  # Keep the original paint order. A single unsupported mark sends the entire
  # stream through SVG, including any masks prepared before that mark.
  defp finish(items, direct) do
    cond do
      not direct ->
        items

      items != [] and Enum.all?(items, &drawable?/1) ->
        {:canvas, Enum.flat_map(items, &commands/1), fn -> Enum.map(items, &svg/1) end}

      true ->
        Enum.map(items, &svg/1)
    end
  end

  defp drawable?(item) do
    case item do
      {:run, _, glyphs} -> Enum.all?(glyphs, &(&1 == [] or match?({:mask, _, _, _, _, _}, &1)))
      {:rectangle, _, _} -> true
      _ -> false
    end
  end

  defp commands(item) do
    case item do
      {:run, _, glyphs} ->
        for {:mask, image, x, y, _, _} <- glyphs do
          PdfValidator.charge_reader_budget(:max_work, byte_size(image.data))
          {:transform, {1, 0, 0, 1, x, y}, [{:image, image, :nearest}]}
        end

      {:rectangle, command, _} ->
        [command]
    end
  end

  defp svg(item) do
    case item do
      {:run, graphics, glyphs} ->
        device = PdfValidator.multiply_matrices(graphics.device, graphics.matrix)

        drawing =
          Enum.map(glyphs, fn
            {:mask, _, _, _, _, _} = mask -> Glyph.svg(mask, device, graphics.fill_opacity)
            other -> other
          end)

        group(graphics, drawing)

      {:rectangle, _, drawing} ->
        drawing

      other ->
        other
    end
  end

  defp paint(state, drawing) do
    case drawing do
      [] ->
        state

      {:rectangle, command, path} ->
        item = {:rectangle, command, group(state.graphics, path)}
        %{state | drawings: [item | state.drawings]}

      _ ->
        %{state | drawings: [group(state.graphics, drawing) | state.drawings]}
    end
  end

  defp group(graphics, drawing) do
    blend =
      if graphics.blend == "normal", do: "", else: ~s( style="mix-blend-mode:#{graphics.blend}")

    group = [
      ~s|<g transform="matrix(#{Enum.join(graphics.matrix, " ")})"#{blend}>|,
      drawing,
      "</g>"
    ]

    PdfValidator.charge_reader_budget(:max_work, IO.iodata_length(group))
    group
  end
end
