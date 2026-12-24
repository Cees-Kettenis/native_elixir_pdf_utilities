defmodule NativeElixirPdfUtilities.Validators.RenderShadingValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.HtmlToPdf.{AffineGeometry, DrawingGeometry}
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.Validators.{PdfValidator, RenderGraphicsValidator}

  @doc false
  @spec prepare(map(), map(), [number()]) :: {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def prepare(context, instruction, matrix) do
    doc = context.document

    with [{:name, name}] <- instruction.operands,
         {:ok, ref} <- Reader.fetch(doc, context.resources["Shading"], name),
         {:ok, shading} <- Reader.dictionary(doc, ref),
         {:ok, type} when type in [2, 3] <- Reader.resolve(doc, shading["ShadingType"]),
         {:ok, coords} <- PdfValidator.number_array(doc, shading["Coords"], 2 * type),
         true <- supported_geometry?(coords),
         {:ok, {:name, space}} <- Reader.resolve(doc, shading["ColorSpace"]),
         {:ok, components} <- RenderGraphicsValidator.components(context, space),
         {:ok, domain} <- PdfValidator.number_array(doc, Map.get(shading, "Domain", [0, 1]), 2),
         true <- domain == [0, 1],
         {:ok, [first, last]} when is_boolean(first) and is_boolean(last) <-
           PdfValidator.optional_entry(doc, shading, "Extend", [false, false]),
         {:ok, bounds} <- bounds(shading["BBox"], context, matrix),
         {:ok, function} <- Reader.resolve(doc, shading["Function"]),
         {:ok, stops} <- stops(doc, function, components) do
      {:ok, %{coords: coords, bounds: bounds, stops: stops, extend: {first, last}}}
    else
      {:error, _} = error ->
        error

      args when is_list(args) ->
        Diagnostics.error(:content, :invalid_pdf_input, "sh requires a shading resource name")

      _ ->
        Diagnostics.error(
          :content,
          :unsupported_pdf_feature,
          "expected an axial or focal radial shading with linear or stitched functions on [0, 1]"
        )
    end
  end

  # A focal SVG gradient starts at a point inside its final circle.
  defp supported_geometry?(coords) do
    case coords do
      [x, y, u, v] ->
        x != u or y != v

      [x, y, r, u, v, radius] ->
        r == 0 and radius > 0 and (x - u) * (x - u) + (y - v) * (y - v) < radius * radius
    end
  end

  defp bounds(box, context, matrix) do
    if not is_nil(box) do
      with {:ok, [l, b, r, t]} <- PdfValidator.number_array(context.document, box, 4),
           true <- r > l and t > b do
        {:ok, {l, b, r, t}}
      end
    else
      [l, b, r, t] = context.crop_box

      with {:ok, inverse} <- AffineGeometry.inverse(List.to_tuple(matrix)) do
        bounds =
          %{x: l, y: b, width: r - l, height: t - b}
          |> DrawingGeometry.transform_clip(inverse)
          |> DrawingGeometry.clip_bounds()

        with :ok <- PdfValidator.validate_geometry_numbers(Tuple.to_list(bounds)),
             do: {:ok, bounds}
      end
    end
  end

  defp stops(doc, function, components) do
    with true <- is_map(function),
         {:ok, type} <- Reader.resolve(doc, function["FunctionType"]) do
      if type == 3 do
        with true <- unit_function?(doc, function, components),
             {:ok, functions} <- Reader.resolve(doc, function["Functions"]),
             true <- is_list(functions) and functions != [],
             count = length(functions),
             :ok <- PdfValidator.charge_reader_budget(:max_entries, count),
             {:ok, bounds} <- PdfValidator.number_array(doc, function["Bounds"], count - 1),
             {:ok, encode} <- PdfValidator.number_array(doc, function["Encode"], 2 * count) do
          # Each segment can reverse the direction of its color ramp.
          Enum.zip([functions, [0 | bounds], bounds ++ [1], Enum.chunk_every(encode, 2)])
          |> Enum.reduce_while({:ok, []}, fn {sub, left, right, pair}, {:ok, acc} ->
            with true <- left < right,
                 {:ok, colors} <- ramp(doc, sub, components, left, right, pair) do
              {:cont, {:ok, [colors | acc]}}
            else
              error -> {:halt, error}
            end
          end)
          |> case do
            {:ok, segments} -> {:ok, segments |> Enum.reverse() |> List.flatten()}
            error -> error
          end
        end
      else
        ramp(doc, function, components, 0, 1, [0, 1])
      end
    end
  end

  defp unit_function?(doc, function, components) do
    range = List.duplicate([0, 1], components) |> List.flatten()

    PdfValidator.number_array(doc, function["Domain"], 2) == {:ok, [0, 1]} and
      PdfValidator.number_array(doc, Map.get(function, "Range", range), 2 * components) ==
        {:ok, range}
  end

  defp ramp(doc, ref, components, left, right, pair) do
    with {:ok, function} <- Reader.dictionary(doc, ref),
         {:ok, type} <- Reader.resolve(doc, function["FunctionType"]),
         {:ok, exponent} <- Reader.resolve(doc, function["N"]),
         true <- type == 2 and exponent == 1,
         true <- unit_function?(doc, function, components),
         {:ok, start} <- PdfValidator.number_array(doc, Map.get(function, "C0", [0]), components),
         {:ok, finish} <- PdfValidator.number_array(doc, Map.get(function, "C1", [1]), components),
         true <- pair == [0, 1] or pair == [1, 0] do
      if pair == [0, 1],
        do: {:ok, [{left, start}, {right, finish}]},
        else: {:ok, [{left, finish}, {right, start}]}
    end
  end
end
