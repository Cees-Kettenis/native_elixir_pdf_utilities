defmodule NativeElixirPdfUtilities.RenderImageTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.Render
  alias NativeElixirPdfUtilities.Pdf.{IncrementalWriter, Reader}
  alias NativeElixirPdfUtilities.TestSupport.{JpegFixture, Paths}
  alias NativeElixirPdfUtilities.Validators.{RenderImageValidator, ResourceBudgetValidator}

  @rgb %{
    "Subtype" => {:name, "Image"},
    "Width" => 2,
    "Height" => 1,
    "ColorSpace" => {:name, "DeviceRGB"},
    "BitsPerComponent" => 8
  }
  @gray %{@rgb | "ColorSpace" => {:name, "DeviceGray"}}
  @stencil %{"Subtype" => {:name, "Image"}, "Width" => 2, "Height" => 1, "ImageMask" => true}
  @red_blue <<255, 0, 0, 0, 0, 255>>

  test "Flate predictors preserve the top row, component order and inline image aliases" do
    samples = :zlib.compress(<<1, 255, 0, 0, 1, 0, 255, 2, 1, 255, 0, 255, 255, 0>>)

    inline =
      "BI /W 2 /H 2 /BPC 8 /CS /RGB /F /Fl /DP << /Predictor 15 /Columns 2 /Colors 3 >> ID " <>
        samples <> " EI"

    expected = <<255, 0, 0, 255, 0, 0, 255, 255, 0, 255, 0, 255, 255, 255, 255, 255>>
    assert pixels(document(inline, [], 2)) == expected
  end

  test "reducing a scan averages each source cell, including uneven edge cells" do
    assert pixels(image(%{@gray | "Width" => 3}, <<0, 100, 200>>)) ==
             <<0, 0, 0, 255, 150, 150, 150, 255>>

    samples = <<0, 100, 200, 20, 60, 80>>

    assert pixels(image(%{@gray | "Width" => 3, "Height" => 2}, samples)) ==
             <<10, 10, 10, 255, 110, 110, 110, 255>>
  end

  test "a modest enlargement interpolates samples and their soft mask on the same grid" do
    mask = %{@gray | "Height" => 2}
    solid = :binary.copy(<<255, 0, 0>>, 4)

    pdf =
      image(Map.put(%{@rgb | "Height" => 2}, "SMask", {:ref, {6, 0}}), solid, [
        {6, 0, {:stream, mask, <<0, 240, 160, 80>>}}
      ])

    assert {:ok, %{data: data}} =
             Render.page(pdf, 1, width: 4, format: :rgba, background: :transparent)

    assert for(<<_::24, alpha <- data>>, do: alpha) == [0, 120, 240, 240, 160, 120, 80, 80]
  end

  test "large zoom keeps sharp edges unless the image requests interpolation" do
    opts = [width: 10, format: :rgba]
    assert {:ok, %{data: data}} = Render.page(image(@rgb, @red_blue), 1, opts)
    assert binary_part(data, 16, 8) == <<255, 0, 0, 255, 0, 0, 255, 255>>

    smooth = image(Map.put(@rgb, "Interpolate", true), @red_blue)
    assert {:ok, %{data: data}} = Render.page(smooth, 1, opts)
    assert binary_part(data, 16, 8) == <<51, 0, 204, 255, 0, 0, 255, 255>>
  end

  test "an integer crop preserves the full image sampling grid at every zoom" do
    samples = for n <- 0..15, into: <<>>, do: <<n * 16>>
    dict = %{@gray | "Width" => 4, "Height" => 4}
    pdf = document("/Im Do", [{5, 0, {:stream, dict, samples}}], 2)

    for scale <- [1, 3, 9] do
      opts = [dpi: 72 * scale, format: :rgba]
      assert {:ok, %{data: full}} = Render.page(pdf, 1, opts)
      assert {:ok, %{data: crop}} = Render.page(pdf, 1, [region: [1, 1, 2, 2]] ++ opts)
      stride = scale * 4

      assert crop ==
               for(
                 y <- scale..(2 * scale - 1),
                 into: <<>>,
                 do: binary_part(full, (2 * y + 1) * stride, stride)
               )
    end
  end

  test "off-page enlargement retains clipping without an oversized intermediate raster" do
    pdf = document("100000 0 0 100000 0 0 cm /Im Do", [{5, 0, {:stream, @rgb, @red_blue}}])
    assert pixels(pdf) == :binary.copy(<<255, 0, 0, 255>>, 2)
    hidden = document("4 0 0 4 10 0 cm /Im Do", [{5, 0, {:stream, @rgb, @red_blue}}])
    assert pixels(hidden) == <<0::64>>
  end

  test "resampling charges the intermediate raster before allocating it" do
    context = %{
      document: %{objects: %{}},
      page: 1,
      page_ref: {1, 0},
      resources: %{},
      device: [1, 0, 0, -1, 0, 2],
      matrix: [4, 0, 0, 2, 0, 0],
      viewport: {0, 0, 4, 2},
      pixels: 8
    }

    inline = %{operator: "BI", form: %{dictionary: @rgb, stream: @red_blue}}

    ResourceBudgetValidator.with_budget(fn ->
      remaining = ResourceBudgetValidator.remaining(:max_raster_pixels)
      :ok = ResourceBudgetValidator.reserve(:max_raster_pixels, remaining - 2, :image)

      assert {:error, {:resource_limit_exceeded, %{message: message}}} =
               Render.Image.paint(context, inline)

      assert message =~ "max_raster_pixels"
    end)
  end

  test "stencils use current paint and invert the default Decode convention" do
    assert pixels(document("1 0 0 rg BI /W 2 /H 1 /IM true ID " <> <<64>> <> " EI")) ==
             <<255, 0, 0, 255, 0, 0, 0, 0>>

    assert pixels(document("0 0 1 rg BI /W 2 /H 1 /IM true /D [1 0] ID " <> <<64>> <> " EI")) ==
             <<0, 0, 0, 0, 0, 0, 255, 255>>
  end

  test "16-bit grayscale and eight-bit CMYK XObjects render at the requested size" do
    assert pixels(image(%{@gray | "BitsPerComponent" => 16}, <<65535::16, 0::16>>)) ==
             <<255, 255, 255, 255, 0, 0, 0, 255>>

    cmyk = %{@rgb | "ColorSpace" => {:name, "DeviceCMYK"}}

    assert pixels(image(cmyk, <<0, 255, 255, 0, 255, 255, 0, 0>>)) ==
             <<255, 0, 0, 255, 0, 0, 255, 255>>
  end

  test "JPEG data can use a filter array and explicit color transform" do
    dictionary =
      Map.merge(@rgb, %{
        "Filter" => [{:name, "DCTDecode"}],
        "DecodeParms" => [%{"ColorTransform" => 1}],
        "Interpolate" => true
      })

    assert pixels(image(dictionary, JpegFixture.baseline(2, 1))) ==
             :binary.copy(<<128, 128, 128, 255>>, 2)
  end

  test "transport filters decode before a final JPEG and check the parameter count" do
    filters = [{:name, "ASCIIHexDecode"}, {:name, "DCTDecode"}]
    hex = Base.encode16(JpegFixture.baseline(2, 1)) <> ">"
    dict = Map.put(@rgb, "Filter", filters)
    assert pixels(image(dict, hex)) == :binary.copy(<<128, 128, 128, 255>>, 2)

    assert pixels(image(Map.put(dict, "DecodeParms", [nil, %{"ColorTransform" => 1}]), hex)) ==
             pixels(image(dict, hex))

    assert {:error, {:invalid_pdf_input, %{message: message}}} =
             Render.page(image(Map.put(dict, "DecodeParms", [nil]), hex), 1)

    assert message =~ "DecodeParms"
    assert {:error, {:invalid_pdf_input, _}} = Render.page(image(dict, "xx>"), 1)
  end

  test "independent ICCBased JPEG, indexed color key and soft mask samples render through the reader" do
    path = Paths.fixture("pdf_page_content/encoded-scans-and-colour.pdf")
    assert {:ok, context} = path |> File.read!() |> Reader.read_validated()
    [page] = context.pages
    {:ref, {id, generation}} = page.dictionary["Contents"]

    for name <- ~w(DCT Indexed Soft) do
      assert {:ok, pdf} =
               IncrementalWriter.write(context, [
                 {id, generation, {:stream, %{}, "240 0 0 240 0 0 cm /#{name} Do"}}
               ])

      assert {:ok, %{data: data}} =
               Render.page(pdf, 1, width: 16, format: :rgba, background: :transparent)

      case name do
        "DCT" ->
          assert <<r, g, b, 255, _::binary>> = data
          assert_in_delta r, 186, 6
          assert_in_delta g, 222, 6
          assert_in_delta b, 230, 6

        "Indexed" ->
          assert <<0::64, 20, 100, 220, 255, _::binary>> = data

        "Soft" ->
          assert <<_::24, 120, _::24, 225, _::binary>> = data
      end
    end
  end

  test "explicit and range masks select the same source pixels" do
    explicit =
      image(Map.put(@rgb, "Mask", {:ref, {6, 0}}), @red_blue, [
        {6, 0, {:stream, @stencil, <<64>>}}
      ])

    range = image(Map.put(@rgb, "Mask", [0, 10, 0, 10, 200, 255]), @red_blue)
    assert pixels(explicit) == <<255, 0, 0, 255, 0, 0, 0, 0>>
    assert pixels(range) == pixels(explicit)
  end

  test "malformed or unsupported image streams report the page and cause" do
    for {dict, data, reason, detail} <- [
          {%{"Filter" => [{:name, "CCF"}]}, "", :invalid_pdf_input, "one bit"},
          {%{"ColorSpace" => {:name, "DeviceCMYK"}, "Filter" => {:name, "DCTDecode"}},
           JpegFixture.baseline(2, 1, 4), :unsupported_pdf_feature, "four-channel JPEG"},
          {%{"Width" => -2}, "", :invalid_pdf_input, "dimensions"},
          {%{"Width" => 50000}, "", :resource_limit_exceeded, "max_raster_dimension"},
          {%{"Interpolate" => 3}, "", :invalid_pdf_input, "Interpolate"},
          {%{"Matte" => [0]}, "", :unsupported_pdf_feature, "Matte"},
          {%{"Filter" => {:name, "JPXDecode"}}, "", :unsupported_pdf_feature, "JPXDecode"},
          {%{"Filter" => {:name, "DCTDecode"}}, JpegFixture.baseline(1, 1), :invalid_pdf_input,
           "JPEG"},
          {%{"Filter" => {:name, "DCTDecode"}, "DecodeParms" => %{"ColorTransform" => 0}},
           JpegFixture.baseline(2, 1), :unsupported_pdf_feature, "JPEG"},
          {%{}, <<1, 2, 3>>, :invalid_pdf_input, "sample length"},
          {%{"BitsPerComponent" => 3}, "", :invalid_pdf_input, "BitsPerComponent"},
          {%{"ColorSpace" => [{:name, "Lab"}]}, "", :unsupported_pdf_feature, "color space"},
          {%{"ColorSpace" => [{:name, "ICCBased"}, %{"N" => 5}]}, "", :unsupported_pdf_feature,
           "ICC"},
          {%{"ColorSpace" => [{:name, "Indexed"}, {:name, "DeviceRGB"}, 1, {:hex, <<0>>}]}, "",
           :invalid_pdf_input, "palette"},
          {%{"Decode" => [0, 0.2]}, "", :unsupported_pdf_feature, "Decode"},
          {%{"Mask" => [0]}, @red_blue, :unsupported_pdf_feature, "color key"}
        ] do
      pdf = image(Map.merge(@rgb, dict), data)
      assert {:error, {^reason, diagnostic}} = Render.page(pdf, 1)
      assert diagnostic.reason == reason
      assert diagnostic.source == "page 1"
      assert diagnostic.message =~ detail
    end
  end

  test "nested, missing or non-grayscale masks cannot be painted" do
    for pdf <- [
          image(Map.put(@stencil, "Mask", [0, 1]), <<0>>),
          image(Map.put(@rgb, "SMask", {:ref, {5, 0}}), @red_blue),
          image(Map.put(@rgb, "SMask", 1), @red_blue),
          image(Map.put(@rgb, "SMask", {:ref, {6, 0}}), @red_blue, [
            {6, 0, {:stream, @rgb, @red_blue}}
          ])
        ] do
      assert {:error, {:invalid_pdf_input, %{source: "page 1"}}} = Render.page(pdf, 1)
    end
  end

  test "invalid referenced image parameters preserve reader diagnostics" do
    context = %{document: %{objects: %{}}, page: 1, page_ref: {1, 0}, resources: %{}}
    missing = {:ref, {64, 0}}

    for additions <- [
          %{"DecodeParms" => missing, "Filter" => {:name, "DCTDecode"}},
          %{"ColorSpace" => [{:name, "ICCBased"}, missing]},
          %{"ColorSpace" => [{:name, "Indexed"}, {:name, "DeviceRGB"}, 1, missing]}
        ] do
      inline = %{
        operator: "BI",
        form: %{dictionary: Map.merge(@rgb, additions), stream: @red_blue}
      }

      assert {:error, {:invalid_pdf_input, %{stage: :resolution}}} =
               RenderImageValidator.prepare(context, inline)
    end
  end

  defp pixels(pdf) do
    assert {:ok, %{data: data}} =
             Render.page(pdf, 1, dpi: 72, format: :rgba, background: :transparent)

    data
  end

  defp image(dict, data, extra \\ []),
    do: document("/Im Do", [{5, 0, {:stream, dict, data}} | extra])

  defp document(content, images \\ [], height \\ 1) do
    catalog = %{"Type" => {:name, "Catalog"}, "Pages" => {:ref, {2, 0}}}
    pages = %{"Type" => {:name, "Pages"}, "Kids" => [{:ref, {3, 0}}], "Count" => 1}
    resources = if images == [], do: %{}, else: %{"XObject" => %{"Im" => {:ref, {5, 0}}}}

    page = %{
      "Type" => {:name, "Page"},
      "Parent" => {:ref, {2, 0}},
      "MediaBox" => [0, 0, 2, height],
      "Contents" => {:ref, {4, 0}},
      "Resources" => resources
    }

    assert {:ok, pdf} =
             IncrementalWriter.write_document("%PDF-1.7\n", %{"Root" => {:ref, {1, 0}}}, [
               {1, 0, {:value, catalog}},
               {2, 0, {:value, pages}},
               {3, 0, {:value, page}},
               {4, 0, {:stream, %{}, "2 0 0 #{height} 0 0 cm " <> content}}
               | images
             ])

    pdf
  end
end
