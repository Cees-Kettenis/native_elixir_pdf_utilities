defmodule NativeElixirPdfUtilities.IccProfileValidatorTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.HtmlToPdf
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.TestSupport.Paths
  alias NativeElixirPdfUtilities.Validators.IccProfileValidator

  test "embeds usable matrix, gray and printer profiles with their declared component counts" do
    {header, rgb} = srgb()
    gray = Map.take(rgb, ~w(desc cprt wtpt)) |> Map.put("kTRC", <<"curv", 0::32, 0::32>>)
    printer = printer_tags(rgb)

    for {class, space, pcs, tags, components} <- [
          {"mntr", "RGB ", "XYZ ", rgb, 3},
          {"prtr", "GRAY", "XYZ ", gray, 1},
          {"prtr", "CMYK", "Lab ", printer, 4},
          {"spac", "RGB ", "XYZ ", lut_profiles(rgb), 3}
        ] do
      profile = profile(header, class, space, pcs, tags)
      assert {:ok, pdf} = render(profile)

      assert {:ok, context} = Reader.read_validated(pdf)
      [intent] = context.catalog["OutputIntents"]
      ref = intent["DestOutputProfile"]
      assert {:ok, %{"N" => ^components}} = Reader.dictionary(context.document, ref)
      assert {:ok, ^profile} = Reader.decoded_stream(context.document, ref)
    end
  end

  test "rejects ICC outputs with missing or unusable mandatory tags" do
    {header, rgb} = srgb()
    gray = Map.take(rgb, ~w(desc cprt wtpt))
    printer = printer_tags(rgb)

    for {class, space, pcs, tags, missing} <- [
          {"mntr", "RGB ", "XYZ ", %{"junk" => <<"junk", 0::32>>}, "cprt"},
          {"mntr", "RGB ", "XYZ ", Map.delete(rgb, "gTRC"), "gTRC"},
          {"mntr", "RGB ", "XYZ ", Map.put(rgb, "rXYZ", <<"text", 0::128>>), "rXYZ"},
          {"mntr", "RGB ", "XYZ ", Map.put(rgb, "bTRC", <<"para", 0::32, 3::16, 0::16>>), "bTRC"},
          {"mntr", "RGB ", "XYZ ", Map.put(rgb, "gXYZ", rgb["bXYZ"]), "singular"},
          {"mntr", "GRAY", "XYZ ", gray, "kTRC"},
          {"prtr", "GRAY", "XYZ ", Map.put(gray, "kTRC", <<"curv", 0::32, 10::32>>), "kTRC"},
          {"prtr", "CMYK", "Lab ", Map.delete(printer, "A2B1"), "A2B1"},
          {"prtr", "CMYK", "Lab ", Map.delete(printer, "B2A0"), "B2A0"},
          {"prtr", "CMYK", "Lab ", Map.delete(printer, "gamt"), "gamt"},
          {"prtr", "CMYK", "Lab ", Map.put(printer, "B2A1", printer["A2B1"]), "B2A1"},
          {"prtr", "CMYK", "Lab ", Map.update!(printer, "A2B2", &binary_part(&1, 0, 55)), "A2B2"},
          {"prtr", "CMYK", "Lab ", Map.update!(printer, "B2A2", &binary_part(&1, 0, 55)), "B2A2"},
          {"spac", "RGB ", "XYZ ",
           Map.put(
             lut_profiles(rgb),
             "B2A0",
             <<"mBA ", 0::32, 3, 3, 0::16, 32::32, 0::128, "junk", 0::64>>
           ), "B2A0"},
          {"spac", "RGB ", "XYZ ", Map.delete(lut_profiles(rgb), "B2A0"), "B2A0"},
          {"spac", "RGB ", "XYZ ",
           Map.put(lut_profiles(rgb), "A2B0", <<"mAB ", 0::32, 3, 3, 0::16, 200::32, 0::128>>),
           "A2B0"}
        ] do
      assert {:error, {:invalid_options, %{stage: :output_intent, message: message}}} =
               render(profile(header, class, space, pcs, tags))

      assert message =~ missing
    end
  end

  test "validates the common tags of older ICC profiles" do
    {<<first::binary-size(8), _version, rest::binary>>, tags} = srgb()
    header = first <> <<2>> <> rest

    tags =
      tags
      |> Map.put("desc", <<"desc", 0::32, 5::32, "Gray", 0, 0::size(78 * 8)>>)
      |> Map.put("cprt", <<"text", 0::32, "Fixture", 0>>)
      |> Map.put("kTRC", <<"curv", 0::32, 1::32, 512::16>>)

    assert {:ok, 1} = IccProfileValidator.validate(profile(header, "mntr", "GRAY", "XYZ ", tags))

    assert {:error, {:invalid_options, %{message: message}}} =
             IccProfileValidator.validate(
               profile(header, "mntr", "GRAY", "XYZ ", Map.delete(tags, "desc"))
             )

    assert message =~ "desc"
  end

  test "checks the precision, grid and byte count of ICC v4 lookup tables" do
    {header, rgb} = srgb()
    printer = printer_tags(rgb)
    grid = <<2, 3, 2, 0::104>>
    samples = :binary.copy(<<0>>, 2 * 3 * 2 * 4)

    for precision <- [1, 2] do
      output =
        lut_with_clut(
          "mBA ",
          3,
          4,
          <<grid::binary, precision, 0::24, samples::binary>> <>
            :binary.copy(samples, precision - 1)
        )

      # 243 samples and one alignment byte after the CLUT.
      input = lut_with_clut("mAB ", 4, 3, <<3, 3, 3, 3, 0::96, 1, 0::24, 0::size(244 * 8)>>)
      tags = Map.merge(printer, %{"B2A0" => output, "A2B0" => input})
      bytes = profile(header, "prtr", "CMYK", "Lab ", tags)
      assert {:ok, pdf} = render(bytes)
      assert {:ok, context} = Reader.read_validated(pdf)
      [intent] = context.catalog["OutputIntents"]
      assert {:ok, ^bytes} = Reader.decoded_stream(context.document, intent["DestOutputProfile"])
    end

    for table <- [
          <<grid::binary, 0, 0::24, samples::binary>>,
          <<grid::binary, 3, 0::24, samples::binary>>,
          <<2, 1, 2, 0::104, 1, 0::24, samples::binary>>,
          <<2, 3, 2, 2, 0::96, 1, 0::24, samples::binary>>,
          <<grid::binary, 2, 0::24, samples::binary>>,
          <<grid::binary, 1, 0::24, samples::binary, 0::32>>,
          <<grid::binary, 1, 0::24, binary_part(samples, 0, byte_size(samples) - 4)::binary>>
        ] do
      # The A curves follow the CLUT, so a short table cannot borrow their bytes.
      tags = Map.put(printer, "B2A0", lut_with_clut("mBA ", 3, 4, table))

      assert {:error, {:invalid_options, %{stage: :output_intent, message: message}}} =
               render(profile(header, "prtr", "CMYK", "Lab ", tags))

      assert message =~ "B2A0"
    end
  end

  defp render(profile) do
    HtmlToPdf.render("<p>Output intent</p>",
      output_intent: %{
        icc_profile: profile,
        subtype: :GTS_PDFA1,
        output_condition_identifier: "Proof",
        description: "Proof profile"
      }
    )
  end

  defp srgb do
    data = File.read!(Paths.fixture("pdf_page_content/srgb.icc"))
    <<header::binary-size(128), count::32, rest::binary>> = data
    entries = binary_part(rest, 0, count * 12)

    tags =
      for <<name::binary-size(4), offset::32, size::32 <- entries>>,
        into: %{},
        do: {name, binary_part(data, offset, size)}

    {header, tags}
  end

  defp profile(header, class, space, pcs, tags) do
    <<_size::32, first::binary-size(8), _::binary-size(12), last::binary>> = header
    start = 132 + map_size(tags) * 12

    {entries, {data, size}} =
      Enum.map_reduce(Enum.sort(tags), {[], start}, fn {name, tag}, {data, offset} ->
        length = byte_size(tag)
        padding = Integer.mod(-length, 4)

        {<<name::binary, offset::32, length::32>>,
         {[data, tag, <<0::size(padding * 8)>>], offset + length + padding}}
      end)

    IO.iodata_to_binary([
      <<size::32>>,
      first,
      class,
      space,
      pcs,
      last,
      <<map_size(tags)::32>>,
      entries,
      data
    ])
  end

  defp printer_tags(tags) do
    matrix = <<65536::32, 0::96, 65536::32, 0::96, 65536::32>>

    a_to_b =
      <<"mft2", 0::32, 4, 3, 2, 0, matrix::binary, 2::16, 2::16,
        0::size(2 * (4 * 2 + 16 * 3 + 3 * 2) * 8)>>

    b_to_a = <<"mft1", 0::32, 3, 4, 2, 0, matrix::binary, 0::size((256 * 7 + 8 * 4) * 8)>>
    gamut = <<"mft1", 0::32, 3, 1, 2, 0, matrix::binary, 0::size((256 * 4 + 8) * 8)>>

    Map.take(tags, ~w(desc cprt wtpt))
    |> Map.merge(%{
      "A2B0" => a_to_b,
      "A2B1" => a_to_b,
      "A2B2" => a_to_b,
      "B2A0" => b_to_a,
      "B2A1" => b_to_a,
      "B2A2" => b_to_a,
      "gamt" => gamut
    })
  end

  defp lut_profiles(tags) do
    b_curves = :binary.copy(<<"curv", 0::32, 0::32>>, 3)

    Map.take(tags, ~w(desc cprt wtpt))
    |> Map.merge(%{
      "A2B0" => <<"mAB ", 0::32, 3, 3, 0::16, 32::32, 0::128, b_curves::binary>>,
      "B2A0" => <<"mBA ", 0::32, 3, 3, 0::16, 32::32, 0::128, b_curves::binary>>
    })
  end

  defp lut_with_clut(type, input, output, clut) do
    {b_count, a_count} = if type == "mBA ", do: {input, output}, else: {output, input}
    curve = <<"curv", 0::64>>
    b_curves = :binary.copy(curve, b_count)
    a_curves = :binary.copy(curve, a_count)
    first = 32 + byte_size(b_curves)

    {clut_offset, a_offset, elements} =
      if type == "mBA " do
        {first, first + byte_size(clut), [clut, a_curves]}
      else
        {first + byte_size(a_curves), first, [a_curves, clut]}
      end

    IO.iodata_to_binary([
      <<type::binary, 0::32, input, output, 0::16, 32::32, 0::64, clut_offset::32, a_offset::32>>,
      b_curves,
      elements
    ])
  end
end
