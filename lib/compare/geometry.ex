defmodule NativeElixirPdfUtilities.Compare.Geometry do
  @moduledoc false

  alias NativeElixirPdfUtilities.Validators.StampValidator

  @doc false
  @spec pages(map()) :: {:ok, [map()]} | {:error, {atom(), map()}}
  def pages(context) do
    context.pages
    |> Enum.with_index(1)
    |> Enum.reduce_while({:ok, []}, fn {page, number}, {:ok, pages} ->
      case StampValidator.prepare_page(context.document, page, number) do
        {:ok, prepared} ->
          geometry =
            Map.take(prepared, [:media_box, :crop_box, :rotation, :user_unit, :width, :height])

          {:cont, {:ok, [Map.put(geometry, :number, number) | pages]}}

        error ->
          {:halt, error}
      end
    end)
    |> case do
      {:ok, pages} -> {:ok, Enum.reverse(pages)}
      error -> error
    end
  end

  @doc false
  @spec rect(map(), [number()]) :: [float()]
  def rect(page, [left, bottom, right, top]) do
    [x0, y0, x1, y1] = page.crop_box

    case page.rotation do
      0 -> [left - x0, y1 - top, right - x0, y1 - bottom]
      90 -> [bottom - y0, left - x0, top - y0, right - x0]
      180 -> [x1 - right, bottom - y0, x1 - left, top - y0]
      270 -> [y1 - top, x1 - right, y1 - bottom, x1 - left]
    end
    |> Enum.map(&(&1 * page.user_unit))
  end
end
