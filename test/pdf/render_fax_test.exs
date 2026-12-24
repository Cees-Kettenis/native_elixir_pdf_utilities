defmodule NativeElixirPdfUtilities.RenderFaxTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.Pdf.{IncrementalWriter, Reader}
  alias NativeElixirPdfUtilities.Render
  alias NativeElixirPdfUtilities.TestSupport.Paths
  alias NativeElixirPdfUtilities.Validators.RenderFaxValidator

  test "independent Group 4 and JBIG2 MMR scans reproduce every sample" do
    path = Paths.fixture("pdf_page_content/encoded-scans-and-colour.pdf")
    assert {:ok, context} = path |> File.read!() |> Reader.read_validated()
    [page] = context.pages
    {:ref, {id, generation}} = page.dictionary["Contents"]

    # Rows of the two rectangles in generate-page-content.py, checked with Poppler.
    samples =
      <<0::16>> <>
        :binary.copy(<<0x7E00::16>>, 8) <>
        :binary.copy(<<0x7EFF::16>>, 3) <> :binary.copy(<<0x00FF::16>>, 4)

    expected = for <<bit::1 <- samples>>, into: <<>>, do: <<-bit::24, 255>>

    for name <- ~w(Fax JBIG) do
      assert {:ok, pdf} =
               IncrementalWriter.write(context, [
                 {id, generation, {:stream, %{}, "240 0 0 240 0 0 cm /#{name} Do"}}
               ])

      assert {:ok, %{data: ^expected}} = Render.page(pdf, 1, width: 16, format: :rgba)
    end

    {:ref, {fax_id, gen} = ref} = page.resources["XObject"]["Fax"]
    %{value: original, stream: data} = context.document.objects[ref]
    dictionary = put_in(original, ["DecodeParms", "K"], 0)

    assert {:ok, invalid} =
             IncrementalWriter.write(context, [
               {id, generation, {:stream, %{}, "/Fax Do"}},
               {fax_id, gen, {:stream, dictionary, data}}
             ])

    assert {:error, {:unsupported_pdf_feature, %{stage: :image, source: "page 1"}}} =
             Render.page(invalid, 1)
  end

  test "vertical displacements track the previous row across byte alignment and BlackIs1 inversion" do
    data = <<2::7, 1::1, 2::3, 1::1, 0::4, 3::6, 1::1, 0::1>>

    assert {:ok, <<0b00111000, 0b01111000, 0b00011000>>} =
             decode(data, 5, 3, %{"EncodedByteAlign" => true, "BlackIs1" => true})

    # Two changes on the first row, followed by pass mode and vertical zero.
    assert {:ok, <<0b10111111, 255>>} = decode(<<1::3, 7::6, 2::3, 1::1, 1::4, 1::1, 0::6>>, 8, 2)
  end

  test "horizontal make-up codes precede a mandatory terminating code" do
    # White 64+0, black 64+1.
    assert {:ok, bits} = decode(<<1::3, 27::5, 53, 15::10, 2::3, 0::3>>, 129, 1)
    assert bits == <<-1::64, 0::72>>
  end

  test "oversized, truncated and non-advancing codes fail without a partial image" do
    for data <- [
          <<>>,
          <<0>>,
          <<1::3, 0::5>>,
          <<1::3, 19::5>>,
          <<3::3, 0::5>>,
          <<255>>,
          <<1::3, 53, 55::10, 0::3>>
        ] do
      assert {:error, {:invalid_pdf_input, %{stage: :image, source: "page 2"}}} =
               decode(data, 4, 1)
    end

    assert {:error, {:invalid_pdf_input, _}} = decode(<<128>>, 8, 1, %{"EndOfBlock" => true})
    assert {:error, {:unsupported_pdf_feature, _}} = decode(<<128>>, 8, 1, %{"Columns" => 7})
    assert {:error, {:resource_limit_exceeded, _}} = decode(<<128>>, 1728, 1)
    stream = %{dictionary: %{"Filter" => {:name, "JBIG2Decode"}}, stream: <<0>>}

    assert {:error, {:unsupported_pdf_feature, %{message: message}}} =
             RenderFaxValidator.decode(%{document: %{}, page: 2}, stream, 8, 1)

    assert message =~ "JBIG2"
  end

  defp decode(data, width, height, options \\ %{}) do
    params = Map.merge(%{"K" => -1, "Columns" => width, "EndOfBlock" => false}, options)

    stream = %{
      dictionary: %{"Filter" => [{:name, "CCITTFaxDecode"}], "DecodeParms" => [params]},
      stream: data
    }

    RenderFaxValidator.decode(%{document: %{}, page: 2}, stream, width, height)
  end
end
