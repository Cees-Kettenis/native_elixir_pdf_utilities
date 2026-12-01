alias NativeElixirPdfUtilities.TestSupport.Paths

Code.require_file(Paths.support("png_fixture.ex"))

defmodule NativeElixirPdfUtilities.HtmlToPdf.PngDecoderTest do
  use ExUnit.Case, async: true
  alias NativeElixirPdfUtilities.HtmlToPdf
  alias NativeElixirPdfUtilities.TestSupport.PngFixture, as: PNG

  test "a dictionary request rejects the stream even if the decoder returned partial output" do
    alias NativeElixirPdfUtilities.Validators.FlateValidator

    assert FlateValidator.chunk({:need_dictionary, 1, []}) == :invalid_data
    assert FlateValidator.chunk({:need_dictionary, 1, ["partial"]}) == :invalid_data
  end

  test "preserves the exact 16-bit image and soft-mask samples in both write targets" do
    alias NativeElixirPdfUtilities.Info
    alias NativeElixirPdfUtilities.Pdf.Reader

    image = PNG.build(2, 1, 6, 16, 0, fn x, _ -> [0x1234 + x, 0x2345, 0x3456, 0x1234 + x] end)

    for {version, options} <- [{"1.7", []}, {"1.7", [pdf_version: 1]}, {"2.0", [pdf_version: 2]}] do
      assert {:ok, pdf} =
               HtmlToPdf.render(
                 ~s(<img src="rgba16">),
                 Keyword.put(options, :assets, %{"rgba16" => {:bytes, image}})
               )

      assert {:ok, ^version} = Info.version(pdf)
      assert {:ok, document} = Reader.read(pdf)

      [{ref, mask_ref}] =
        for {ref, %{value: %{"Subtype" => {:name, "Image"}, "SMask" => mask_ref}}} <-
              document.objects,
            do: {{:ref, ref}, mask_ref}

      assert {:ok, %{"BitsPerComponent" => 16}} = Reader.dictionary(document, ref)
      assert {:ok, %{"BitsPerComponent" => 16}} = Reader.dictionary(document, mask_ref)

      assert {:ok, <<0x1234::16, 0x2345::16, 0x3456::16, 0x1235::16, 0x2345::16, 0x3456::16>>} =
               Reader.decoded_stream(document, ref)

      assert {:ok, <<0x1234::16, 0x1235::16>>} = Reader.decoded_stream(document, mask_ref)
    end
  end

  test "images with identical samples but different geometry have distinct PDF resources" do
    a = PNG.build(2, 1, 0, 8, 0, fn _, _ -> [128] end)
    b = PNG.build(1, 2, 0, 8, 0, fn _, _ -> [128] end)
    c = PNG.build(1, 1, 0, 16, 0, fn _, _ -> [0x8080] end)

    assert {:ok, pdf} =
             HtmlToPdf.render("<img src=\"a\"><img src=\"b\"><img src=\"c\"><img src=\"a\">",
               assets: %{"a" => {:bytes, a}, "b" => {:bytes, b}, "c" => {:bytes, c}}
             )

    assert length(Regex.scan(~r/\/Subtype \/Image/, pdf)) == 3
  end
end

defmodule NativeElixirPdfUtilities.HtmlToPdf.PngDecoderGlobalStateTest do
  use ExUnit.Case, async: false
  alias NativeElixirPdfUtilities.HtmlToPdf.PngDecoder
  alias NativeElixirPdfUtilities.HtmlToPdf
  alias NativeElixirPdfUtilities.Limits
  alias NativeElixirPdfUtilities.Validators.HtmlValidator
  alias NativeElixirPdfUtilities.TestSupport.PngFixture, as: PNG

  test "all static color types and sample depths preserve samples with every filter and Adam7" do
    for {type, depths} <- [
          {0, [1, 2, 4, 8, 16]},
          {2, [8, 16]},
          {3, [1, 2, 4, 8]},
          {4, [8, 16]},
          {6, [8, 16]}
        ],
        depth <- depths,
        interlace <- [0, 1],
        {width, height} <- [{1, 1}, {1, 9}, {9, 1}, {9, 9}] do
      count = %{0 => 1, 2 => 3, 3 => 1, 4 => 2, 6 => 4}[type]
      max_sample = 2 ** depth - 1

      pixel = fn x, y ->
        for c <- 0..(count - 1), do: rem(x * 137 + y * 71 + c * 23, max_sample + 1)
      end

      palette = for i <- 0..min(max_sample, 255), into: <<>>, do: <<i, 255 - i, i>>
      chunks = if type == 3, do: PNG.chunk("PLTE", palette), else: ""
      png = PNG.build(width, height, type, depth, interlace, pixel, chunks: chunks, filters: true)
      assert {:ok, image} = decode(png)
      out = max(depth, 8)

      expected =
        for y <- 0..(height - 1), x <- 0..(width - 1), into: <<>> do
          samples = pixel.(x, y)

          case type do
            3 ->
              i = hd(samples)
              <<i, 255 - i, i>>

            _ ->
              colors = if type in [4, 6], do: Enum.drop(samples, -1), else: samples

              for value <- colors,
                  into: <<>>,
                  do: <<div(value * (2 ** out - 1), max_sample)::size(out)>>
          end
        end

      assert image.data == expected
      assert image.bits_per_component == out
      assert image.color_space == if(type in [0, 4], do: :device_gray, else: :device_rgb)

      if type in [4, 6] do
        expected_alpha =
          for y <- 0..(height - 1),
              x <- 0..(width - 1),
              into: <<>>,
              do: <<List.last(pixel.(x, y))::size(out)>>

        assert image.alpha_data == expected_alpha
      end
    end
  end

  test "palette transparency fills omitted entries with opaque alpha" do
    chunks =
      PNG.chunk("PLTE", <<255, 0, 0, 0, 255, 0, 0, 0, 255>>) <> PNG.chunk("tRNS", <<0, 128>>)

    png = PNG.build(3, 1, 3, 2, 1, fn x, _ -> [x] end, chunks: chunks)

    assert {:ok, %{data: <<255, 0, 0, 0, 255, 0, 0, 0, 255>>, alpha_data: <<0, 128, 255>>}} =
             decode(png)
  end

  test "transparent color comparisons retain low bits of 16-bit samples" do
    for type <- [0, 2], depth <- [8, 16] do
      values = if type == 0, do: [128], else: [128, 64, 32]
      transparent = for value <- values, into: <<>>, do: <<value::16>>

      png =
        PNG.build(2, 1, type, depth, 0, fn x, _ -> List.update_at(values, 0, &(&1 + x)) end,
          chunks: PNG.chunk("tRNS", transparent)
        )

      assert {:ok, image} = decode(png)
      assert image.alpha_data == <<0::size(depth), 2 ** depth - 1::size(depth)>>

      assert image.data ==
               for(
                 x <- 0..1,
                 value <- List.update_at(values, 0, &(&1 + x)),
                 into: <<>>,
                 do: <<value::size(depth)>>
               )

      assert {:ok, pdf} =
               HtmlToPdf.render("<img src=\"sample\">", assets: %{"sample" => {:bytes, png}})

      assert pdf =~ "/BitsPerComponent #{depth}"
      # The decoder retains authored hidden samples. The PDF writer extends the
      # visible neighbor into the transparent pixel for soft-mask interpolation.
      visible =
        for value <- List.update_at(values, 0, &(&1 + 1)), into: <<>>, do: <<value::size(depth)>>

      assert :binary.match(pdf, :zlib.compress(visible <> visible)) != :nomatch
      assert :binary.match(pdf, :zlib.compress(image.alpha_data)) != :nomatch
    end
  end

  test "opaque alpha is omitted and low depth grayscale transparency is preserved" do
    for type <- [4, 6], depth <- [8, 16] do
      pixel = if type == 4, do: [19, 2 ** depth - 1], else: [19, 20, 21, 2 ** depth - 1]
      assert {:ok, image} = decode(PNG.build(1, 1, type, depth, 0, fn _, _ -> pixel end))
      refute Map.has_key?(image, :alpha_data)
    end

    assert {:ok, %{data: <<0, 255>>, alpha_data: <<0, 255>>}} =
             decode(
               PNG.build(2, 1, 0, 1, 0, fn x, _ -> [x] end, chunks: PNG.chunk("tRNS", <<0::16>>))
             )
  end

  test "missing PNG signatures return diagnostics" do
    assert {:error, {:invalid_document, %{source: "PNG", message: message}}} = decode("not PNG")
    assert message =~ "signature"
  end

  test "invalid palettes and transparency fail with actionable diagnostics" do
    cases = [
      {3, 1, ""},
      {3, 1, PNG.chunk("PLTE", <<0, 0, 0, 1, 1, 1, 2, 2, 2>>)},
      {0, 8, PNG.chunk("PLTE", <<0, 0, 0>>)},
      {3, 1, PNG.chunk("tRNS", <<0>>)},
      {3, 1, PNG.chunk("PLTE", <<0, 0, 0>>) <> PNG.chunk("tRNS", <<0, 1>>)},
      {0, 1, PNG.chunk("tRNS", <<2::16>>)},
      {2, 8, PNG.chunk("tRNS", <<256::16, 0::16, 0::16>>)},
      {3, 1, PNG.chunk("PLTE", <<0, 0, 0>>)}
    ]

    for {type, depth, chunks} <- cases do
      samples = if type == 2, do: [1, 1, 1], else: [1]
      png = PNG.build(1, 1, type, depth, 0, fn _, _ -> samples end, chunks: chunks)
      assert {:error, {:invalid_document, %{source: "PNG", message: message}}} = decode(png)
      assert message != ""
    end
  end

  test "both PNG axes and cumulative pixels are admitted before inflation" do
    alias NativeElixirPdfUtilities.Validators.ResourceBudgetValidator, as: Budget
    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)
    Limits.install(%{limits | max_raster_dimension: 2})

    for {w, h} <- [{3, 1}, {1, 3}] do
      assert {:error, {:resource_limit_exceeded, %{message: message}}} =
               decode(PNG.solid_rgb(w, h))

      assert message =~ "max_raster_dimension"
    end

    Limits.install(%{limits | max_raster_pixels: 4})
    png = PNG.solid_rgb(2, 1)

    Budget.with_budget(fn ->
      assert {:ok, _} = decode(png)
      assert {:ok, _} = decode(png)
      assert {:error, {:resource_limit_exceeded, %{message: message}}} = decode(png)
      assert message =~ "max_raster_pixels"
    end)
  end

  test "retained PNG data chunks share one entry allowance across images" do
    alias NativeElixirPdfUtilities.Validators.{PngValidator, ResourceBudgetValidator}
    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)
    Limits.install(%{limits | max_entries: 4})
    <<_signature::64, chunks::binary>> = PNG.solid_rgb(1, 1)

    chunks =
      :binary.replace(
        chunks,
        PNG.chunk("IEND", ""),
        PNG.chunk("IDAT", "") <> PNG.chunk("IEND", "")
      )

    ResourceBudgetValidator.with_budget(fn ->
      assert {:ok, %{idat: [_, _]}} = PngValidator.prepare(chunks)
      assert {:ok, %{idat: [_, _]}} = PngValidator.prepare(chunks)

      assert {:error, {:resource_limit_exceeded, %{message: message}}} =
               PngValidator.prepare(chunks)

      assert message =~ "max_entries"
    end)
  end

  test "working and final buffer budgets are checked before decompression" do
    old = Limits.effective()
    on_exit(fn -> Limits.install(old) end)
    png = PNG.build(2, 2, 6, 16, 1, fn _, _ -> [1, 2, 3, 4] end)
    Limits.install(%{old | max_operation_memory_bytes: 1})
    assert {:error, {:resource_limit_exceeded, %{message: message}}} = decode(png)
    assert message =~ "work buffers"
    Limits.install(%{old | max_decoded_bytes: 31})
    assert {:error, {:resource_limit_exceeded, %{message: message}}} = decode(png)
    assert message =~ "decoded image"
  end

  defp decode(png) do
    PngDecoder.decode(png, HtmlValidator.new_image_budget(), true)
  end
end
