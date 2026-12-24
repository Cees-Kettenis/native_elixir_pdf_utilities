defmodule NativeElixirPdfUtilities.HtmlToPdf.SvgRgbTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.HtmlToPdf.{PngDecoder, ResourceContext, SvgRasterizer}
  alias NativeElixirPdfUtilities.Validators.HtmlValidator

  @opaque_svg "<svg width='2' height='1'><rect width='2' height='1' fill='#2468ac'/></svg>"
  @transparent "<svg width='2' height='1'><rect width='1' height='1' fill='red' opacity='.5'/></svg>"

  # Simulate newer wrappers with and without an updated native library.
  def render_rgb(_source, settings), do: Keyword.fetch!(settings, :native)
  def render(_source, settings), do: Keyword.fetch!(settings, :png)

  test "native color and alpha planes have the same image contract as decoded PNGs" do
    for {svg, rgb, mask} <- [
          {@opaque_svg, :binary.copy(<<36, 104, 172>>, 2), nil},
          {@transparent, <<255, 0, 0, 0, 0, 0>>, <<128, 0>>}
        ] do
      native = {:ok, %{width: 2, height: 1, rgb: rgb, alpha: mask}}
      options = [width: 2, height: 1]
      {:ok, png} = SvgRasterizer.rasterize(svg, [], nil)
      {:ok, image} = PngDecoder.decode(png, nil, false)

      assert {:ok, ^image} = SvgRasterizer.rgb(__MODULE__, svg, [native: native] ++ options)

      assert {:ok, ^image} =
               SvgRasterizer.rgb(
                 __MODULE__,
                 svg,
                 [native: {:error, :rgb_unavailable}, png: {:ok, png}] ++ options
               )

      assert {:ok, ^image} = SvgRasterizer.decoded(svg, [], nil)
    end
  end

  test "malformed planes and native errors do not retry the PNG renderer" do
    valid = %{width: 2, height: 1, rgb: <<0::48>>, alpha: nil}

    for result <- [
          {:error, :invalid_svg},
          {:ok, %{valid | width: 1, height: 2}},
          {:ok, %{valid | rgb: <<0>>}},
          {:ok, %{valid | alpha: <<0>>}},
          {:ok, "unexpected"}
        ] do
      assert {:error, {:invalid_document, diagnostic}} =
               SvgRasterizer.rgb(__MODULE__, "", width: 2, height: 1, native: result)

      assert diagnostic.stage == :style
      assert diagnostic.source == "SVG"
      assert diagnostic.message =~ "SVG"
    end
  end

  test "encoded and decoded requests in the same document keep separate cache entries" do
    budget = HtmlValidator.new_image_budget()

    ResourceContext.run([], budget, fn _ ->
      assert {:ok, image} = SvgRasterizer.decoded(@transparent, [], budget)
      assert {:ok, png} = SvgRasterizer.rasterize(@transparent, [], budget)
      assert {:ok, ^image} = PngDecoder.decode(png, budget, false)
      assert {:ok, ^image} = SvgRasterizer.decoded(@transparent, [], budget)
      assert {:ok, ^png} = SvgRasterizer.rasterize(@transparent, [], budget)
    end)
  end
end

defmodule NativeElixirPdfUtilities.HtmlToPdf.SvgRgbLimitsTest do
  use ExUnit.Case, async: false

  alias NativeElixirPdfUtilities.Limits
  alias NativeElixirPdfUtilities.HtmlToPdf.SvgRasterizer
  alias NativeElixirPdfUtilities.Validators.HtmlValidator

  setup do
    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)
    %{limits: limits}
  end

  test "each decoded placement charges four channels exactly once", %{limits: limits} do
    svg = "<svg width='10' height='10'><rect width='10' height='10' fill='blue'/></svg>"
    Limits.install(%{limits | max_decoded_bytes: 400})
    budget = HtmlValidator.new_image_budget()

    HtmlValidator.with_render_budget(fn ->
      assert {:ok, %{decoded_stride: 4}} = SvgRasterizer.decoded(svg, [], budget)

      assert {:error, {:resource_limit_exceeded, diagnostic}} =
               SvgRasterizer.decoded(svg, [], budget)

      assert diagnostic.message =~ "max_decoded_bytes"
    end)
  end

  test "small output ceilings preserve compressed PNG admission", %{limits: limits} do
    svg = "<svg width='32' height='32'><rect width='32' height='32' fill='blue'/></svg>"
    assert {:ok, png} = SvgRasterizer.rasterize(svg, [], nil)
    Limits.install(%{limits | max_output_bytes: byte_size(png)})
    assert {:ok, %{width_px: 32}} = SvgRasterizer.decoded(svg, [], nil)
    Limits.install(%{limits | max_output_bytes: byte_size(png) - 1})

    assert {:error, {:resource_limit_exceeded, diagnostic}} =
             SvgRasterizer.decoded(svg, [], nil)

    assert diagnostic.message =~ "max_output_bytes"
  end
end
