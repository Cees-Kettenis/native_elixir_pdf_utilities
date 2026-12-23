defmodule NativeElixirPdfUtilities.HtmlToPdf.SvgFontBoundsTest do
  use ExUnit.Case, async: true
  alias NativeElixirPdfUtilities.HtmlToPdf.SvgRasterizer
  alias NativeElixirPdfUtilities.Validators.SvgConverterValidator

  test "selected bounds include ancestor transforms and stroke inside a nested group" do
    source = """
    <svg width="100" height="100">
      <g transform="translate(10 20)">
        <rect id="ink" x="2" y="3" width="10" height="5" stroke="red" stroke-width="2"/>
      </g>
    </svg>
    """

    assert {:ok, {11.0, 22.0, 23.0, 29.0}} == SvgRasterizer.measure_bounds(source, "ink")
  end

  test "glyph bounds use admitted SVG geometry and reject text, invalid IDs and renderer failures" do
    source =
      "<svg xmlns='http://www.w3.org/2000/svg' width='100' height='100'><rect id='ink' x='10' y='20' width='30' height='40'/></svg>"

    assert {:ok, %{id: "ink"}} = SvgConverterValidator.prepare_bounds(source, "ink")
    assert {:ok, {10.0, 20.0, 40.0, 60.0}} == SvgRasterizer.measure_bounds(source, "ink")
    assert {:ok, nil} = SvgRasterizer.measure_bounds(source, "missing")

    for result <- [:failed, {:ok, %{x: 0, y: 0, width: -1, height: 1}}] do
      assert {:error, {:invalid_document, %{message: message}}} =
               SvgConverterValidator.bounds_result(result, "ink")

      assert message =~ "bounds"
    end

    assert {:error, {:invalid_document, _}} = SvgConverterValidator.prepare_bounds(source, "")

    assert {:error, {:invalid_document, _}} =
             SvgConverterValidator.prepare_bounds(
               String.replace(source, "<rect", "<text>text</text><rect"),
               "ink"
             )
  end
end
