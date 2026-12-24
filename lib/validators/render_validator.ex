defmodule NativeElixirPdfUtilities.Validators.RenderValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.{Diagnostics, Limits}

  alias NativeElixirPdfUtilities.Validators.{
    CollectionValidator,
    PdfValidator,
    ProtectionValidator,
    StampValidator,
    SvgValidator,
    TransformValidator
  }

  @common [:password, :format, :annotations, :background, :width]
  @gutter 8

  @doc false
  @spec options(atom(), term(), term()) :: {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def options(kind, page, opts) do
    allowed =
      case kind do
        :contact_sheet -> [:pages, :columns | @common]
        :pages -> [:pages, :dpi, :height, :region | @common]
        _ -> [:dpi, :height, :region | @common]
      end

    with {:ok, count} <- CollectionValidator.bounded_length(opts, length(allowed)),
         true <- Keyword.keyword?(opts),
         supplied = Map.new(opts),
         true <- map_size(supplied) == count,
         [] <- Map.keys(supplied) -- allowed do
      background = Map.get(supplied, :background, :white)
      annotations = Map.get(supplied, :annotations, true)
      format = Map.get(supplied, :format, :png)
      columns = Map.get(supplied, :columns, 4)
      single? = kind in [:page, :thumbnail]

      cond do
        single? and not (is_integer(page) and page > 0) ->
          Diagnostics.error(
            :page_selection,
            :invalid_page_selection,
            "expected a positive page number"
          )

        not (is_integer(columns) and columns > 0 and PdfValidator.valid_number?(columns)) ->
          invalid("columns must be a positive integer within the numeric limit")

        not is_boolean(annotations) ->
          invalid("annotations must be a boolean")

        format not in [:png, :rgba] ->
          invalid("format must be :png or :rgba")

        Map.has_key?(supplied, :region) and not valid_region?(supplied.region) ->
          invalid(
            "region must be [left, top, right, bottom] in nonnegative points with positive area"
          )

        true ->
          with :ok <- ProtectionValidator.validate_password(supplied[:password]),
               {:ok, color} <- background_color(background),
               {:ok, sizing} <- sizing(supplied, kind) do
            {:ok,
             %{
               pages: if(single?, do: [page], else: Map.get(supplied, :pages, :all)),
               password: supplied[:password],
               annotations: annotations,
               background: color,
               format: format,
               region: supplied[:region],
               columns: if(kind == :contact_sheet, do: columns),
               sizing: sizing
             }}
          end
      end
    else
      _ -> invalid("expected a keyword list of supported rendering options without duplicates")
    end
  end

  defp sizing(supplied, kind) do
    case Map.to_list(Map.take(supplied, [:dpi, :width, :height])) do
      [] when kind == :thumbnail ->
        {:ok, {:width, 200}}

      [] when kind == :contact_sheet ->
        {:ok, {:width, 1200}}

      [] ->
        {:ok, {:dpi, 144}}

      [{key, value}] ->
        if PdfValidator.valid_number?(value) and value > 0 and (key == :dpi or is_integer(value)) do
          {:ok, {key, value}}
        else
          invalid(
            "dpi must be positive and pixel dimensions must be positive integers within the numeric limit"
          )
        end

      _ ->
        invalid("choose only one of dpi, width or height")
    end
  end

  defp valid_region?(region) do
    case region do
      [l, t, r, b] ->
        Enum.all?(region, &PdfValidator.valid_number?/1) and l >= 0 and t >= 0 and r > l and b > t

      _ ->
        false
    end
  end

  defp background_color(background) do
    case background do
      :transparent ->
        {:ok, nil}

      :white ->
        {:ok, "#ffffff"}

      "#" <> <<rgb::binary-size(6)>> ->
        if Base.decode16(rgb, case: :mixed) != :error,
          do: {:ok, background},
          else: invalid("invalid hexadecimal background")

      _ ->
        invalid("background must be :white, :transparent or a #rrggbb color")
    end
  end

  @doc "Plans output canvases and page placements before allocating any raster buffers."
  @spec layout(PdfValidator.context(), map()) ::
          {:ok, [map()]} | {:error, Diagnostics.detailed_error()}
  def layout(context, options) do
    pages = List.to_tuple(context.pages)
    count = tuple_size(pages)
    requested = if options.pages == :all, do: Enum.to_list(1..count//1), else: options.pages

    with {:ok, selected} <- TransformValidator.expand_page_selection(requested, count, false),
         {:ok, sizing, columns} <- cell_size(options, length(selected)),
         {:ok, tiles} <- prepare_tiles(context.document, pages, selected, options.region, sizing) do
      outputs =
        if columns do
          {:width, width} = options.sizing
          [sheet(tiles, width, columns)]
        else
          Enum.map(tiles, &%{width: &1.width, height: &1.height, tiles: [&1]})
        end

      Enum.reduce_while(outputs, {:ok, outputs}, fn canvas, result ->
        with :ok <- SvgValidator.validate_raster_dimensions(canvas.width, canvas.height, nil),
             # Allow one RGBA canvas, an unpremultiplied copy and PNG output.
             true <- canvas.width * canvas.height * 12 <= Limits.get(:max_operation_memory_bytes) do
          {:cont, result}
        else
          false ->
            {:halt,
             Diagnostics.error(
               :limits,
               :resource_limit_exceeded,
               "preview buffers exceed max_operation_memory_bytes"
             )}

          error ->
            {:halt, error}
        end
      end)
    end
  end

  defp prepare_tiles(document, pages, selected, region, sizing) do
    selected
    |> Enum.reduce_while({:ok, []}, fn number, {:ok, tiles} ->
      with {:ok, page} <- StampValidator.prepare_page(document, elem(pages, number - 1), number),
           {:ok, tile} <- fit(page, region, sizing) do
        {:cont, {:ok, [tile | tiles]}}
      else
        error -> {:halt, error}
      end
    end)
    |> case do
      {:ok, tiles} -> {:ok, Enum.reverse(tiles)}
      error -> error
    end
  end

  defp cell_size(options, count) do
    if options.columns do
      columns = min(options.columns, count)
      {:width, width} = options.sizing
      cell = div(width - @gutter * (columns - 1), columns)

      if cell > 0,
        do: {:ok, {:width, cell}, columns},
        else: invalid("width is too small for the selected columns and gutters")
    else
      {:ok, options.sizing, nil}
    end
  end

  defp fit(page, region, sizing) do
    [l, t, r, b] = region = region || [0, 0, page.width, page.height]

    if r <= page.width and b <= page.height do
      w = r - l
      h = b - t

      {scale, width, height} =
        case sizing do
          {:width, px} -> {px / w, px, ceil(px * h / w)}
          {:height, px} -> {px / h, ceil(px * w / h), px}
          {:dpi, dpi} -> {dpi / 72, ceil(w * dpi / 72), ceil(h * dpi / 72)}
        end

      transform = [
        scale,
        scale * l,
        scale * (page.height - t) | Enum.map(page.normalization, &(&1 * scale))
      ]

      with :ok <- PdfValidator.validate_geometry_numbers(transform) do
        {:ok,
         %{page: page, region: region, scale: scale, x: 0, y: 0, width: width, height: height}}
      end
    else
      Diagnostics.error(:options, :invalid_options, "region exceeds the rotated crop box",
        source: "page #{page.page_number}"
      )
    end
  rescue
    ArithmeticError -> invalid("render scale exceeds the numeric range")
  end

  defp sheet(tiles, width, columns) do
    cell = hd(tiles).width
    margin = div(width - columns * cell - (columns - 1) * @gutter, 2)

    {rows, bottom} =
      tiles
      |> Enum.chunk_every(columns)
      |> Enum.map_reduce(0, fn row, y ->
        height = row |> Enum.map(& &1.height) |> Enum.max()

        placed =
          Enum.with_index(row, fn tile, index ->
            %{tile | x: margin + index * (cell + @gutter), y: y + div(height - tile.height, 2)}
          end)

        {placed, y + height + @gutter}
      end)

    %{width: width, height: bottom - @gutter, tiles: List.flatten(rows)}
  end

  @doc "Checks native output against the dimensions admitted for this page."
  @spec canvas_result(term(), :png | :rgba, pos_integer(), pos_integer()) ::
          {:ok, binary() | map()} | {:error, Diagnostics.detailed_error()}
  def canvas_result(result, format, width, height) do
    case result do
      {:ok, %{width: ^width, height: ^height, data: data}}
      when format == :rgba and is_binary(data) and byte_size(data) == width * height * 4 ->
        result

      {:ok, <<137, "PNG", 13, 10, 26, 10, 13::32, "IHDR", ^width::32, ^height::32, _::binary>>}
      when format == :png ->
        result

      {:error, reason} when is_atom(reason) ->
        message = reason |> to_string() |> String.replace("_", " ")
        Diagnostics.error(:render, :invalid_document, "Canvas rendering failed: #{message}")

      _ ->
        Diagnostics.error(
          :render,
          :invalid_document,
          "Canvas returned an invalid #{format} image"
        )
    end
  end

  defp invalid(message), do: Diagnostics.error(:options, :invalid_options, message)
end
