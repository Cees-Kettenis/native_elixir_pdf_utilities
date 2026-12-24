defmodule NativeElixirPdfUtilities.Render.Glyph do
  @moduledoc false

  alias NativeElixirPdfUtilities.Render.Png
  alias NativeElixirPdfUtilities.Validators.{FontOutlineValidator, FontValidator, PdfValidator}

  # Use coverage masks for ordinary upright TrueType text. Keep large,
  # transformed, CFF and stroked lettering as vector paths.
  @mask_em 64
  @mask_span 96

  @type mask :: {:mask, map(), integer(), integer(), binary(), boolean()}

  @doc false
  @spec draw(reference(), binary(), list(), map(), map(), number()) :: iodata() | mask()
  def draw(id, path, matrix, state, graphics, scale) do
    device = graphics[:device] && PdfValidator.multiply_matrices(graphics.device, graphics.matrix)
    units = state.font.face.units_per_em

    # Align the painted origin in the final viewport. Never round text advances.
    case {device, matrix} do
      {[sx, b, c, sy, tx, ty], [a, f, g, d, x, y]}
      when b == 0 and c == 0 and f == 0 and g == 0 and sx * a * units >= 1 and
             -sy * d * units >= 1 and
             sx * a * units <= @mask_em and -sy * d * units <= @mask_em and state.mode == 0 and
             not is_map_key(state.font.face, :cff) ->
        px = sx * x + tx
        py = sy * y + ty
        # Splash uses quarter-pixel horizontal positions for glyphs whose
        # scaled font box fits its 50-pixel cache cell including 3px padding.
        {_, bottom, _, top} = state.font.face.bbox
        height = trunc(-sy * d * top) - trunc(-sy * d * bottom)
        phase = if height + 3 <= 50, do: floor((px - floor(px)) * 4) / 4, else: 0
        profile = {sx * a, sy * d, phase, graphics.fill}

        case definition(id, path, profile) do
          {ref, first?, {image, left, top}} ->
            mask = {:mask, image, floor(px) + left, floor(py) + top, ref, first?}
            if graphics[:direct], do: mask, else: svg(mask, device, graphics.fill_opacity)

          {ref, first?, :path} ->
            vector(ref, first?, path, matrix, state, graphics, scale)
        end

      _ ->
        {ref, first?, :path} = definition(id, path, :path)
        vector(ref, first?, path, matrix, state, graphics, scale)
    end
  end

  defp definition(id, path, profile) do
    occurrence = make_ref()

    {ref, first, placement} =
      FontValidator.memo({:glyph, id, profile}, fn ->
        ref = "g#{System.unique_integer([:positive])}"
        {ref, occurrence, if(profile == :path, do: :path, else: bitmap(id, path, profile))}
      end)

    case placement do
      {image, _, _} -> FontValidator.reserve(:max_decoded_bytes, byte_size(image.data))
      :path -> :ok
    end

    {ref, first == occurrence, placement}
  end

  # Keep coverage in straight RGBA until the page's paint operations are known.
  # Only the SVG route needs a compressed, base64-encoded definition.
  @doc false
  @spec svg(mask(), list(), number()) :: iodata()
  def svg({:mask, image, px, py, ref, first?}, [sx, _, _, sy, tx, ty], opacity) do
    definition =
      if first? do
        %{width: width, height: height, data: data} = image
        stride = width * 4
        rows = for <<row::binary-size(^stride) <- data>>, do: [0, row]
        png = Png.encode(width, height, 8, 6, nil, rows)

        [
          ~s|<defs><image id="#{ref}" width="#{width}" height="#{height}" image-rendering="optimizeSpeed" href="data:image/png;base64,|,
          Base.encode64(png),
          ~s|"/></defs>|
        ]
      else
        []
      end

    [
      definition,
      ~s|<use xlink:href="##{ref}" transform="matrix(#{1 / sx} 0 0 #{1 / sy} #{(px - tx) / sx} #{(py - ty) / sy})" opacity="#{opacity}"/>|
    ]
  end

  defp vector(id, first?, path, matrix, state, graphics, scale) do
    definition = if first?, do: [~s(<defs><path id="#{id}" d="), path, ~s("/></defs>)], else: []

    fill = if state.mode == 1, do: "none", else: graphics.fill

    stroke =
      if state.mode in [1, 2] do
        ~s( stroke="#{graphics.stroke}" stroke-width="#{graphics.width / abs(scale)}" stroke-opacity="#{graphics.stroke_opacity}")
      else
        []
      end

    [
      definition,
      ~s|<use xlink:href="##{id}" transform="matrix(#{Enum.join(matrix, " ")})" fill="#{fill}" fill-opacity="#{graphics.fill_opacity}"|,
      stroke,
      "/>"
    ]
  end

  defp bitmap(id, path, {sx, sy, phase, "#" <> color}) do
    segments =
      FontValidator.memo({:segments, id}, fn -> FontOutlineValidator.path_segments(path) end)

    # Preserve fractional coverage on a 26.6 fixed-point grid.
    points =
      for {op, coords} <- segments do
        {op,
         for(
           [x, y] <- Enum.chunk_every(coords, 2),
           do: {round(x * sx * 64) / 64 + phase, round(y * sy * 64) / 64}
         )}
      end

    all = Enum.flat_map(points, &elem(&1, 1))
    {x0, x1} = Enum.min_max(Enum.map(all, &elem(&1, 0)))
    {y0, y1} = Enum.min_max(Enum.map(all, &elem(&1, 1)))
    left = floor(x0)
    top = floor(y0)
    width = ceil(x1) - left
    height = ceil(y1) - top

    if width in 1..@mask_span and height in 1..@mask_span do
      FontValidator.check(:max_raster_dimension, max(width, height))
      FontValidator.reserve(:max_raster_work, width * height)
      FontValidator.reserve(:max_raster_pixels, width * height)
      FontValidator.reserve(:max_work, length(points) * (width + height) + width * height)
      FontValidator.check(:max_decoded_bytes, width * height * 4)

      {_, cells} =
        Enum.reduce(points, {nil, %{}}, fn segment, {p, cells} ->
          case segment do
            {"M", [q]} -> {q, cells}
            {"L", [q]} -> {q, line(p, q, cells)}
            {"Q", [control, q]} -> {q, curve(p, control, q, cells)}
            {"Z", []} -> {p, cells}
          end
        end)

      rgb = Base.decode16!(color)

      rows =
        for y <- top..(top + height - 1) do
          {row, _} =
            Enum.map_reduce(left..(left + width - 1), 0, fn x, cover ->
              {dy, area} = Map.get(cells, {x, y}, {0, 0})
              alpha = min(trunc(abs(cover + area) * 256), 255)
              {<<rgb::binary, alpha>>, cover + dy}
            end)

          row
        end

      {%{width: width, height: height, data: IO.iodata_to_binary(rows)}, left, top}
    else
      :path
    end
  end

  # Subdivide until the midpoint deviates from the chord by at most 1/16 px.
  defp curve({x, y} = p, {a, b} = control, {u, v} = q, cells) do
    if max(abs(x - 2 * a + u), abs(y - 2 * b + v)) <= 0.25 do
      line(p, q, cells)
    else
      l = midpoint(p, control)
      r = midpoint(control, q)
      m = midpoint(l, r)
      curve(m, r, q, curve(p, l, m, cells))
    end
  end

  defp midpoint({x, y}, {u, v}), do: {(x + u) / 2, (y + v) / 2}

  # Integrate the signed area to the right of each edge. Split only at cell
  # boundaries so that the covered part of a pixel is always a trapezoid.
  defp line({x, y}, {u, v}, cells) do
    if y == v do
      cells
    else
      vertical = for i <- (floor(min(x, u)) + 1)..(ceil(max(x, u)) - 1)//1, do: (i - x) / (u - x)

      horizontal =
        for j <- (floor(min(y, v)) + 1)..(ceil(max(y, v)) - 1)//1, do: (j - y) / (v - y)

      {_, _, result} =
        Enum.reduce(Enum.sort([1 | vertical ++ horizontal]), {x, y, cells}, fn t, {a, b, acc} ->
          ex = x + (u - x) * t
          ey = y + (v - y) * t
          mid = (ex + a) / 2
          col = floor(mid)
          key = {col, floor((ey + b) / 2)}
          dy = ey - b
          area = dy * (col + 1 - mid)
          {d, s} = Map.get(acc, key, {0, 0})
          {ex, ey, Map.put(acc, key, {d + dy, s + area})}
        end)

      result
    end
  end
end
