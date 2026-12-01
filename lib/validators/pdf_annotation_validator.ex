defmodule NativeElixirPdfUtilities.Validators.PdfAnnotationValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Validators.PdfVersionValidator

  @type point :: {number(), number()}
  @point_scale 10_000
  @subdivision 8

  @doc "Prepares clipped link polygons in the PDF Link QuadPoints order."
  @spec prepare_link_quads([[point()]], tuple(), PdfVersionValidator.version()) ::
          {:ok, [number()]} | {:error, Diagnostics.detailed_error()}
  def prepare_link_quads(polygons, rect, target) do
    # ISO 32000-1 and -2, 12.5.6.5: CCW vertices with the bottom edge first.
    with :ok <- PdfVersionValidator.require_version(target, {1, 6}, "link /QuadPoints") do
      {left, bottom, right, top} = rect
      bounds = {grid(left), grid(bottom), grid(right), grid(top)}
      quads = Enum.flat_map(polygons, &prepare_polygon/1)

      if Enum.all?(quads, fn quad -> Enum.all?(quad, &inside?(&1, bounds)) end) do
        numbers =
          for quad <- quads,
              {x, y} <- bottom_edge_first(quad),
              n <- [x, y],
              do: n / (@point_scale * @subdivision)

        {:ok, numbers}
      else
        Diagnostics.error(:geometry, :invalid_pdf_input, "link /QuadPoints lie outside /Rect")
      end
    end
  end

  defp grid(value) do
    round(Float.round(value * 1.0, 4) * @point_scale) * @subdivision
  end

  defp inside?({x, y}, {left, bottom, right, top}) do
    left <= x and x <= right and bottom <= y and y <= top
  end

  defp prepare_polygon(polygon) do
    points = polygon |> Enum.map(fn {x, y} -> {grid(x), grid(y)} end) |> Enum.uniq()

    points =
      points
      |> Enum.zip(Enum.drop(points, 1) ++ Enum.take(points, 1))
      |> Enum.zip(Enum.drop(points, 2) ++ Enum.take(points, 2))
      |> Enum.flat_map(fn {{a, b}, c} -> if cross(a, b, c) == 0, do: [], else: [b] end)

    case points do
      [a, b, c] ->
        if cross(a, b, c) > 0, do: split_triangle(a, b, c), else: split_triangle(a, c, b)

      [a, b, c, d] ->
        if cross(a, b, c) > 0, do: [[a, b, c, d]], else: [[a, d, c, b]]

      _ ->
        []
    end
  end

  # A clipped tip can be triangular. Its edge midpoints and an interior point
  # partition the exact area into three quads with four distinct vertices each.
  # Dyadic barycentric weights below one half keep all three quads convex.
  defp split_triangle({ax, ay} = a, {bx, by} = b, {cx, cy} = c) do
    ab = {div(ax + bx, 2), div(ay + by, 2)}
    bc = {div(bx + cx, 2), div(by + cy, 2)}
    ca = {div(cx + ax, 2), div(cy + ay, 2)}
    center = {div(2 * ax + 3 * bx + 3 * cx, 8), div(2 * ay + 3 * by + 3 * cy, 8)}

    [[a, ab, center, ca], [b, bc, center, ab], [c, ca, center, bc]]
  end

  defp cross({x, y}, {a, b}, {c, d}), do: (a - x) * (d - y) - (b - y) * (c - x)

  defp bottom_edge_first(points) do
    {_edge, index} =
      points
      |> Enum.zip(tl(points) ++ [hd(points)])
      |> Enum.with_index()
      |> Enum.min_by(fn {{{x, y}, {a, b}}, _index} -> {y + b, x + a} end)

    {before, after_edge} = Enum.split(points, index)
    after_edge ++ before
  end
end
