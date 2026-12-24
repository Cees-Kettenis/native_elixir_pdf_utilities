defmodule NativeElixirPdfUtilities.RenderCanvasTest do
  use ExUnit.Case, async: true
  alias NativeElixirPdfUtilities.Render.Canvas

  # Simulate the same Elixir wrapper loading different native library versions.
  def render_rgba(_svg, options), do: options[:native]
  def render(_svg, options), do: options[:png]

  test "native pixels and the PNG compatibility path return the same straight alpha" do
    svg =
      ~s(<svg xmlns="http://www.w3.org/2000/svg" width="1" height="1"><rect width="1" height="1" fill="red" opacity=".5"/></svg>)

    png = ElixirResvg.render(svg, fonts: :none)
    expected = {:ok, %{width: 1, height: 1, data: <<255, 0, 0, 128>>}}
    assert Canvas.rgba(__MODULE__, svg, native: expected) == expected
    assert Canvas.rgba(__MODULE__, svg, native: {:error, :rgba_unavailable}, png: png) == expected
    assert Canvas.rgba(ElixirResvg, svg, fonts: :none) == expected
  end

  test "a raster failure is not retried as a different format" do
    for opts <- [
          [native: {:error, :invalid_svg}],
          [native: {:error, :rgba_unavailable}, png: {:error, :invalid_svg}],
          [native: {:error, :rgba_unavailable}, png: {:ok, "corrupt"}]
        ] do
      assert {:error, {_, %{message: message}}} = Canvas.rgba(__MODULE__, "", opts)
      assert message != ""
    end
  end
end
