defmodule NativeElixirPdfUtilities.RenderShadingTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.HtmlToPdf.PdfWriter
  alias NativeElixirPdfUtilities.Pdf.IncrementalWriter
  alias NativeElixirPdfUtilities.Render

  @ramp %{"FunctionType" => 2, "Domain" => [0, 1], "N" => 1}
  @axial %{
    "ShadingType" => 2,
    "Coords" => [5, 0, 15, 0],
    "ColorSpace" => {:name, "DeviceGray"},
    "Function" => @ramp
  }

  test "the writer's stitched gauge is clipped and shaded from top to bottom" do
    rect = %{
      type: :rect,
      x: 2,
      y: 0,
      width: 16,
      height: 20,
      fill_color: {0, 1, 0},
      stroke_color: nil,
      stroke_width: 0,
      border_radius: 0,
      gauge_gradient: [{1, 0, 0}, {0, 1, 0}, {0, 0, 1}, {0, 0, 0}]
    }

    assert {:ok, pdf} = PdfWriter.render([%{size: {20, 20}, boxes: [rect]}])
    assert {:ok, image} = Render.page(pdf, 1, dpi: 72, format: :rgba)
    assert pixel(image, 1, 10) == {255, 255, 255, 255}
    assert {r, _, 0, 255} = pixel(image, 8, 0)
    assert r > 200
    assert {0, g, _, 255} = pixel(image, 8, 4)
    assert g > 215
    assert {0, 0, b, 255} = pixel(image, 8, 10)
    assert b > 225
    assert {0, 0, b, 255} = pixel(image, 8, 19)
    assert b < 20
  end

  test "non-extended axial and radial shadings stop at the declared boundaries" do
    assert {:ok, image} = render(@axial)
    assert {gray, gray, gray, 255} = pixel(image, 5, 0)
    assert gray in 10..16
    for x <- [1, 19], do: assert(elem(pixel(image, x, 0), 3) == 0)

    radial = %{@axial | "ShadingType" => 3, "Coords" => [10, 10, 0, 10, 10, 8]}
    assert {:ok, image} = render(radial)
    assert {gray, gray, gray, 255} = pixel(image, 10, 10)
    assert gray in 19..26
    assert elem(pixel(image, 0, 10), 3) == 0
  end

  test "reverse encoding, endpoint extension and local shading bounds are independent" do
    stitch = %{
      "FunctionType" => 3,
      "Domain" => [0, 1],
      "Functions" => [@ramp],
      "Bounds" => [],
      "Encode" => [1, 0]
    }

    assert {:ok, image} =
             render(
               Map.merge(@axial, %{
                 "Function" => stitch,
                 "BBox" => [2, 0, 18, 20],
                 "Extend" => [true, true]
               })
             )

    assert elem(pixel(image, 1, 0), 3) == 0
    assert pixel(image, 3, 0) == {255, 255, 255, 255}
    assert pixel(image, 16, 0) == {0, 0, 0, 255}
  end

  test "invalid operands and unsupported shadings return a page diagnostic" do
    bad = %{
      "FunctionType" => 3,
      "Domain" => [0, 1],
      "Functions" => [@ramp, @ramp],
      "Bounds" => [2],
      "Encode" => [0, 1, 0, 1]
    }

    for {shading, content, reason} <- [
          {@axial, "sh", :invalid_pdf_input},
          {@axial, "/Missing sh", :invalid_pdf_input},
          {%{@axial | "Function" => bad}, "/G sh", :unsupported_pdf_feature},
          {put_in(@axial, ["Function", "N"], 2), "/G sh", :unsupported_pdf_feature},
          {%{@axial | "ShadingType" => 4}, "/G sh", :unsupported_pdf_feature},
          {%{@axial | "Coords" => [0, 0, 0, 0]}, "/G sh", :unsupported_pdf_feature}
        ] do
      assert {:error, {^reason, %{source: "page 1", message: message, reason: ^reason}}} =
               render(shading, content)

      assert message != ""
    end
  end

  defp pixel(image, x, y) do
    <<r, g, b, a>> = binary_part(image.data, (y * image.width + x) * 4, 4)
    {r, g, b, a}
  end

  defp render(shading, content \\ "/G sh") do
    page = %{
      "Type" => {:name, "Page"},
      "Parent" => {:ref, {2, 0}},
      "MediaBox" => [0, 0, 20, 20],
      "Resources" => %{"Shading" => %{"G" => {:ref, {5, 0}}}},
      "Contents" => {:ref, {4, 0}}
    }

    assert {:ok, pdf} =
             IncrementalWriter.write_document("%PDF-1.7\n", %{"Root" => {:ref, {1, 0}}}, [
               {1, 0, {:value, %{"Type" => {:name, "Catalog"}, "Pages" => {:ref, {2, 0}}}}},
               {2, 0,
                {:value, %{"Type" => {:name, "Pages"}, "Kids" => [{:ref, {3, 0}}], "Count" => 1}}},
               {3, 0, {:value, page}},
               {4, 0, {:stream, %{}, content}},
               {5, 0, {:value, shading}}
             ])

    Render.page(pdf, 1, dpi: 72, format: :rgba, background: :transparent)
  end
end
