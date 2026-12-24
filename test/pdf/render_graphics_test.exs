defmodule NativeElixirPdfUtilities.RenderGraphicsTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.HtmlToPdf.PngDecoder
  alias NativeElixirPdfUtilities.Render.Graphics
  alias NativeElixirPdfUtilities.Validators.TextValidator

  test "painting and clipping the same path use independent winding rules" do
    assert {:ok, _, svg, clip} = draw("1 0 0 rg 0 0 6 6 re 2 2 2 2 re W* f")
    assert clip =~ ~s(clip-rule="evenodd")
    assert svg =~ ~s(fill-rule="nonzero")

    {:ok, _, cover, nil} = draw("0 0 1 rg 0 0 6 6 re f")

    drawing = [
      ~s(<svg xmlns="http://www.w3.org/2000/svg" width="6" height="6">),
      svg,
      ~s|<clipPath id="a">#{clip}</clipPath><g clip-path="url(#a)">#{cover}</g></svg>|
    ]

    assert {:ok, png} = ElixirResvg.render(IO.iodata_to_binary(drawing), fonts: :none)

    assert {:ok, %{data: pixels}} =
             PngDecoder.decode(png, nil, false)

    blue = <<0, 0, 255>>
    red = <<255, 0, 0>>

    expected =
      for y <- 0..5, x <- 0..5, into: <<>> do
        if x in 2..3 and y in 2..3, do: red, else: blue
      end

    assert pixels == expected

    assert {:ok, _, "", clip} = draw("2 1 -1 2 re W n")
    assert clip =~ ~s(clip-rule="nonzero")
    assert clip =~ "h-1.0v2.0h1.0Z"
    assert {:ok, _, "", nil} = draw("n")
  end

  test "closed curves retain the subpath origin and expand shorthand control points" do
    assert {:ok, _, svg, nil} =
             draw("0 0 m 1 1 l 2 2 3 3 4 4 c 5 5 6 6 v 7 7 8 8 y h 9 9 10 10 v b*")

    assert svg =~ "M0.0 0.0L1.0 1.0C2.0 2.0 3.0 3.0 4.0 4.0"
    assert svg =~ "C4.0 4.0 5.0 5.0 6.0 6.0C7.0 7.0 8.0 8.0 8.0 8.0ZC0.0 0.0 9.0 9.0 10.0 10.0Z"
    assert svg =~ ~s(fill-rule="evenodd")
    assert svg =~ ~s(stroke="#000000")
  end

  test "only rectangles aligned to the pixel axes get crisp edges" do
    assert {:ok, _, svg, nil} = draw("0 1 -1 0 0 0 cm 0.5 0 3 3 re f")
    assert svg =~ ~s(shape-rendering="crispEdges")
    assert {:ok, _, svg, nil} = draw("1 1 0 1 0 0 cm 0.5 0 3 3 re f")
    refute svg =~ "crispEdges"
    assert {:ok, _, svg, nil} = draw("0 0 2 2 re 1 3 m 2 2 l 5 4 l f")
    refute svg =~ "crispEdges"
  end

  test "line style, transform order and zero-width device hairlines" do
    assert {:ok, state, svg, nil} =
             draw("1 0 0 1 4 5 cm 2 0 0 2 0 0 cm 0 w 1 J 2 j 4 M [1 3] 2 d 0 0 m 1 1 l S")

    assert state.matrix == [2, 0, 0, 2, 4, 5]
    assert svg =~ ~s(fill="none")
    assert svg =~ ~s(stroke-width="0.25")
    assert svg =~ ~s(stroke-linecap="round" stroke-linejoin="bevel" stroke-miterlimit="4.0")
    assert svg =~ ~s(stroke-dasharray="1.0 3.0" stroke-dashoffset="2")
    assert {:ok, _, svg, nil} = draw("0 0 0 0 0 0 cm 0 w 1 2 3 4 re S")
    assert svg =~ ~s(stroke-width="0")
  end

  test "device colors select the component count for subsequent color operands" do
    spaces = %{"ColorSpace" => %{"Alias" => {:name, "DeviceCMYK"}}}

    assert {:ok, state, svg, nil} =
             draw("/Alias cs 0 1 1 0.5 scn /DeviceRGB CS -1 2 0 SC 0 0 2 2 re B", spaces)

    assert state.fill == "#800000"
    assert state.stroke == "#00FF00"
    assert svg =~ ~s(fill="#800000")
    assert svg =~ ~s(stroke="#00FF00")
    assert {:ok, state, _, _} = draw("0 g 0.5 sc 1 0 1 0 K 0 0 1 0 SCN")
    assert state.fill == "#808080"
    assert state.stroke == "#FFFF00"
  end

  test "extended graphics state resolves independently specified opacities and blend mode" do
    params = %{
      "Type" => {:name, "ExtGState"},
      "BM" => {:name, "HardLight"},
      "ca" => 0.1,
      "CA" => 0.6,
      "RI" => {:name, "Perceptual"},
      "SA" => true,
      "SMask" => {:name, "None"},
      "OP" => false,
      "OPM" => 0,
      "TK" => true,
      "D" => [[3, 3], 0]
    }

    assert {:ok, state, svg, nil} = draw("/Perceptual ri 2 i /G gs 0 0 2 2 re B", ext(params))
    assert state.blend == "hard-light"
    assert svg =~ ~s(fill-opacity="0.1")
    assert svg =~ ~s(stroke-opacity="0.6")
    assert svg =~ ~s(stroke-dasharray="3 3")
  end

  test "malformed drawing operands and unsupported effects return page diagnostics" do
    for content <- [
          "f 1 f",
          "1 W",
          "1 2 l",
          "0 0 m W W",
          "0 0 m 1 0 0 1 0 0 cm",
          "1 cs",
          "[0 0] 0 d",
          "[-1] 0 d",
          "[/Name] 1 d",
          "3 J",
          "-1 w",
          "1 0 rg",
          "1 2 re"
        ] do
      assert {:error, {:invalid_pdf_input, %{source: "page 2", message: message}}} = draw(content)
      assert message != ""
    end

    assert {:error, {:invalid_pdf_input, %{source: "page 2", message: message}}} =
             draw("/G gs", ext(%{"LW" => 1.0e100}))

    assert message =~ "max_numeric_magnitude"

    for {content, resources} <- [
          {"other", %{}},
          {"/Pattern cs", %{}},
          {"/Spot cs", %{"ColorSpace" => %{"Spot" => {:name, "Separation"}}}},
          {"/G gs", ext(%{"SMask" => %{}})}
        ] do
      assert {:error, {:unsupported_pdf_feature, %{source: "page 2", message: message}}} =
               draw(content, resources)

      assert message =~ "cannot render"
    end
  end

  defp ext(params), do: %{"ExtGState" => %{"G" => params}}

  defp draw(content, resources \\ %{}) do
    context = %{document: %{}, resources: resources, page: 2, scale: 2}
    assert {:ok, instructions} = TextValidator.instructions(content, context.page)
    initial = {:ok, Graphics.new(), Graphics.path(), [], nil}

    Enum.reduce_while(instructions, initial, fn instruction, {:ok, state, path, _, _} ->
      case Graphics.execute(instruction, state, path, context) do
        {:ok, _, _, _, _} = result -> {:cont, result}
        error -> {:halt, error}
      end
    end)
    |> case do
      {:ok, state, _, svg, clip} ->
        {:ok, state, IO.iodata_to_binary(svg), clip && IO.iodata_to_binary(clip)}

      error ->
        error
    end
  end
end
