defmodule NativeElixirPdfUtilities.Render.Canvas do
  @moduledoc false

  alias NativeElixirPdfUtilities.{Diagnostics, Limits, Render}
  alias NativeElixirPdfUtilities.HtmlToPdf.PngDecoder
  alias NativeElixirPdfUtilities.Render.Content

  alias NativeElixirPdfUtilities.Validators.{
    HtmlValidator,
    PdfValidator,
    RenderValidator,
    ResourceBudgetValidator,
    SvgValidator
  }

  @doc false
  @spec render(map(), map(), map()) :: Render.result(Render.image())
  @spec render(map(), map(), map(), module()) :: Render.result(Render.image())
  def render(context, layout, options, engine \\ ElixirResvg.Canvas) do
    %{width: width, height: height} = layout
    direct = Code.ensure_loaded?(engine) and function_exported?(engine, :render, 4)
    source = Map.merge(context, %{pixels: width * height, direct: direct})

    with {:ok, tiles} <- draw_tiles(source, layout.tiles, options) do
      settings = [max_pixels: min(Limits.get(:max_raster_pixels), 1_073_741_824)]

      settings =
        if options.background, do: [{:background, options.background} | settings], else: settings

      draw = fn -> rasterize(tiles, width, height, options.format, settings, engine) end

      case options.format do
        :png ->
          with {:ok, png} <- draw.(),
               :ok <- ResourceBudgetValidator.reserve(:max_output_bytes, byte_size(png), :render),
               do: {:ok, png}

        :rgba ->
          with :ok <-
                 ResourceBudgetValidator.reserve(:max_output_bytes, width * height * 4, :render),
               :ok <-
                 ResourceBudgetValidator.reserve(:max_decoded_bytes, width * height * 4, :render) do
            draw.()
          end
      end
    end
  end

  defp rasterize(tiles, width, height, format, settings, engine) do
    case tiles do
      {:canvas, commands, fallback} ->
        case engine.render(width, height, commands, [{:format, format} | settings]) do
          {:error, :canvas_unavailable} ->
            svg(fallback.(), width, height, format, settings)

          result ->
            RenderValidator.canvas_result(result, format, width, height)
        end

      _ ->
        svg(tiles, width, height, format, settings)
    end
  end

  defp svg(tiles, width, height, format, settings) do
    svg = [
      ~s(<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" width="#{width}" height="#{height}">),
      tiles,
      "</svg>"
    ]

    with :ok <-
           ResourceBudgetValidator.reserve(:max_decoded_bytes, IO.iodata_length(svg), :render) do
      settings = [fonts: :none, max_depth: min(Limits.get(:max_depth), 1024)] ++ settings
      svg = IO.iodata_to_binary(svg)

      case format do
        :png -> SvgValidator.conversion_result(ElixirResvg.render(svg, settings))
        :rgba -> rgba(ElixirResvg, svg, settings)
      end
    end
  end

  # Older wrappers expose only PNG. A newer wrapper can also load a
  # precompiled 0.51.0 library that lacks the pixel entry point.
  @doc false
  @spec rgba(module(), binary(), keyword()) :: Render.result(Render.pixels())
  def rgba(engine, svg, settings) do
    native = Code.ensure_loaded?(engine) and function_exported?(engine, :render_rgba, 2)

    case native && engine.render_rgba(svg, settings) do
      {:ok, pixels} ->
        {:ok, pixels}

      unavailable when unavailable in [false, {:error, :rgba_unavailable}] ->
        with {:ok, png} <- engine.render(svg, settings),
             {:ok, header, pixels} <-
               PngDecoder.decode_pixels(png, HtmlValidator.new_image_budget(), false) do
          {:ok, %{width: header.width_px, height: header.height_px, data: pixels}}
        else
          {:error, reason} when is_atom(reason) ->
            SvgValidator.conversion_result({:error, reason})

          error ->
            error
        end

      {:error, reason} ->
        SvgValidator.conversion_result({:error, reason})
    end
  end

  defp draw_tiles(context, tiles, options) do
    Enum.reduce_while(tiles, {:ok, []}, fn tile, {:ok, drawings} ->
      page = tile.page

      [left, top, right, bottom] = tile.region
      width = (right - left) * tile.scale
      height = (bottom - top) * tile.scale
      clip? = options.columns != nil or width < tile.width or height < tile.height

      x = tile.x - left * tile.scale
      y = tile.y + (page.height - top) * tile.scale

      device =
        PdfValidator.multiply_matrices([tile.scale, 0, 0, -tile.scale, x, y], page.normalization)

      tile = Map.put(tile, :device, device)

      case Content.draw(context, tile, options.annotations, clip?) do
        {:ok, {:canvas, commands, fallback}} ->
          # A direct drawing is always a single unclipped tile in device pixels.
          {:halt, {:ok, {:canvas, commands, fn -> place(device, fallback.()) end}}}

        {:ok, drawing} ->
          body = place(device, drawing)

          # Fractional edges and sheet gutters lie inside the integer viewport.
          body =
            if clip? do
              id = "tile#{page.page_number}"

              [
                ~s|<clipPath id="#{id}"><rect x="#{tile.x}" y="#{tile.y}" width="#{width}" height="#{height}"/></clipPath><g clip-path="url(##{id})">|,
                body,
                "</g>"
              ]
            else
              body
            end

          {:cont, {:ok, [body | drawings]}}

        {:error, {reason, diagnostic}} ->
          {:halt,
           {:error,
            {reason, Diagnostics.with_context(diagnostic, source: "page #{page.page_number}")}}}
      end
    end)
  end

  defp place(device, drawing) do
    [~s|<g transform="matrix(#{Enum.join(device, " ")})">|, drawing, "</g>"]
  end
end
