defmodule NativeElixirPdfUtilities.Pdf.AnnotationAppearance do
  @moduledoc false

  @doc false
  @spec normal(:text | :reply | :stamp | :highlight | :underline | :strikeout, map()) ::
          {map(), binary()}
  def normal(type, %{rect: [left, bottom, right, top], color: color} = fields) do
    width = right - left
    height = top - bottom

    {resources, drawing} =
      case type do
        type when type in [:text, :reply] -> note(width, height, color != [])
        _ when color == [] -> {%{}, []}
        :stamp -> stamp(fields.name, width, height)
        _ -> markup(type, fields.quad_points, left, bottom)
      end

    dictionary = %{
      "Type" => {:name, "XObject"},
      "Subtype" => {:name, "Form"},
      "BBox" => [0, 0, width, height],
      "Resources" => resources
    }

    {dictionary, IO.iodata_to_binary(["q\n", paint(color), drawing, "Q\n"])}
  end

  defp paint(color) do
    case length(color) do
      0 -> []
      1 -> [numbers(color), " g ", numbers(color), " G\n"]
      3 -> [numbers(color), " rg ", numbers(color), " RG\n"]
      4 -> [numbers(color), " k ", numbers(color), " K\n"]
    end
  end

  defp note(width, height, fill?) do
    # A filled note with a dark outline and three strokes that scale with the icon.
    border = min(width, height) * 0.04
    margin = border / 2

    {%{},
     [
       "0.25 G ",
       numbers([border]),
       " w ",
       numbers([margin, margin, width - border, height - border]),
       if(fill?, do: " re B\n", else: " re S\n"),
       for fraction <- [0.35, 0.5, 0.65] do
         y = height * fraction
         [numbers([width * 0.2, y]), " m ", numbers([width * 0.8, y]), " l S\n"]
       end
     ]}
  end

  defp stamp(name, width, height) do
    title = name |> String.replace(~r/(?<=[a-z])(?=[A-Z])/, " ") |> String.upcase()
    size = min(height * 0.48, width * 0.82 / (0.7 * byte_size(title)))
    border = min(width, height) * 0.07
    margin = border / 2

    font = %{
      "Type" => {:name, "Font"},
      "Subtype" => {:name, "Type1"},
      "BaseFont" => {:name, "Helvetica-Bold"}
    }

    {%{"Font" => %{"F1" => font}},
     [
       numbers([border]),
       " w ",
       numbers([margin, margin, width - border, height - border]),
       " re S\nBT /F1 ",
       numbers([size]),
       " Tf ",
       numbers([width * 0.09, (height - size * 0.7) / 2]),
       " Td (",
       title,
       ") Tj ET\n"
     ]}
  end

  defp markup(type, quads, left, bottom) do
    drawing =
      for [ax, ay, bx, by, cx, cy, dx, dy] <- Enum.chunk_every(quads, 8) do
        a = {ax - left, ay - bottom}
        b = {bx - left, by - bottom}
        c = {cx - left, cy - bottom}
        d = {dx - left, dy - bottom}
        quad(type, a, b, c, d)
      end

    if type == :highlight do
      resources = %{
        "ExtGState" => %{
          "Highlight" => %{
            "Type" => {:name, "ExtGState"},
            "BM" => {:name, "Multiply"},
            "ca" => 0.55
          }
        }
      }

      {resources, ["/Highlight gs\n", drawing]}
    else
      {%{}, drawing}
    end
  end

  defp quad(type, a, b, c, d) do
    if type == :highlight do
      polygon([a, b, c, d])
    else
      {lower, upper} = if type == :underline, do: {0.05, 0.17}, else: {0.43, 0.55}

      polygon([
        between(a, d, lower),
        between(b, c, lower),
        between(b, c, upper),
        between(a, d, upper)
      ])
    end
  end

  defp polygon([{x, y} | rest]) do
    [
      numbers([x, y]),
      " m ",
      Enum.map(rest, fn {x, y} -> [numbers([x, y]), " l "] end),
      "h f\n"
    ]
  end

  defp between({x1, y1}, {x2, y2}, fraction),
    do: {x1 + (x2 - x1) * fraction, y1 + (y2 - y1) * fraction}

  defp numbers(values), do: Enum.map_join(values, " ", &number/1)

  defp number(value) do
    if is_integer(value),
      do: Integer.to_string(value),
      else: :erlang.float_to_binary(value, [:compact, decimals: 8])
  end
end
