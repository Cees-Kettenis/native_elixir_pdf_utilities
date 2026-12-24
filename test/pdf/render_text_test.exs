Code.require_file(NativeElixirPdfUtilities.TestSupport.Paths.support("font_fixture.ex"))

defmodule NativeElixirPdfUtilities.RenderTextTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{HtmlToPdf, Render}
  alias NativeElixirPdfUtilities.HtmlToPdf.Font.Cff
  alias NativeElixirPdfUtilities.Pdf.{IncrementalWriter, Reader}
  alias NativeElixirPdfUtilities.Render.{Canvas, Graphics, Text}
  alias NativeElixirPdfUtilities.TestSupport.{FontCorpus, FontFixture, Paths, PdfVisualCompare}

  alias NativeElixirPdfUtilities.Validators.{
    FontValidator,
    PdfValidator,
    RenderValidator,
    TextValidator
  }

  @standard %{"Subtype" => {:name, "Type1"}, "BaseFont" => {:name, "Helvetica"}}

  test "text matrices, spacing, leading, TJ and quote operators preserve their PDF advances" do
    font = Map.merge(@standard, %{"FirstChar" => 32, "Widths" => [250 | List.duplicate(500, 33)]})

    content = """
    BT /F 20 Tf 1 0 0 1 10 70 Tm 50 Tz 1 Tc 2 Tw 3 Ts
    (A A) Tj [(A) 100 (A)] TJ
    ET
    """

    assert {:ok, state, svg} = draw(content, font)
    assert state.text_matrix == [1, 0, 0, 1, 35, 70]
    assert svg =~ "10.0 73.0)"
    assert length(Regex.scan(~r/<path /, svg)) == 1
    assert length(Regex.scan(~r/<use /, svg)) == 4

    assert {:ok, state, svg} =
             draw(
               """
               BT /F 20 Tf 10 90 Td 5 -10 TD (A) ' 3 2 (A) " 15 TL T* (A) Tj ET
               """,
               font
             )

    assert state.text_matrix == [1, 0, 0, 1, 27, 45]
    assert state.word_spacing == 3
    assert svg =~ "15.0 70.0)"
    assert svg =~ "15.0 60.0)"
    assert svg =~ "15.0 45.0)"
  end

  test "fill, stroke, and invisible runs preserve subsequent placement" do
    font = %{@standard | "BaseFont" => {:name, "Courier-BoldOblique"}}
    assert {:ok, _, svg} = draw("BT /F 10 Tf 1 Tr (Q) Tj 2 Tr (Q) Tj 3 Tr (Q) Tj ET", font)
    assert length(Regex.scan(~r/<use /, svg)) == 2
    assert svg =~ ~s(fill="none")
    assert svg =~ ~s(fill="#000000")
    assert svg =~ ~s(stroke="#000000")
  end

  test "document fonts from HTML paint text and reuse glyphs across repeated runs" do
    assert {:ok, pdf} = HtmlToPdf.render("<p>office Ω café</p>", system_font_discovery: false)
    options = [dpi: 72, region: [0, 0, 120, 50], format: :rgba]
    assert {:ok, %{data: pixels}} = Render.page(pdf, 1, options)
    assert length(for <<r, _g, _b, 255 <- pixels>>, r < 128, do: true) > 100
    assert {:ok, %{data: ^pixels}} = Render.page(pdf, 1, options)
  end

  test "upright text snaps the painted baseline without accumulating errors across a crop" do
    pdf = document("BT /F 12 Tf 3.6 35.25 Td (office) Tj ET", @standard, "")
    aligned = document("BT /F 12 Tf 3.6 36 Td (office) Tj ET", @standard, "")
    assert {:ok, %{data: full}} = Render.page(pdf, 1, dpi: 72, format: :rgba)
    assert {:ok, %{data: ^full}} = Render.page(aligned, 1, dpi: 72, format: :rgba)

    assert {:ok, %{data: crop}} =
             Render.page(pdf, 1, dpi: 72, format: :rgba, region: [6, 15, 38, 32])

    expected = for y <- 15..31, into: <<>>, do: binary_part(full, (64 * y + 6) * 4, 32 * 4)
    assert crop == expected
  end

  test "a glyph can alternate between vector strokes and coloured coverage masks" do
    content = """
    BT /F 12 Tf 1 Tr 3 22 Td (O) Tj 0 Tr 1 0 0 rg 14 0 Td (O) Tj
    0 0 1 rg 14 0 Td (O) Tj 1 Tr 14 0 Td (O) Tj ET
    """

    pdf = document(content, @standard, "")

    assert {:ok, %{data: pixels}} =
             Render.page(pdf, 1, dpi: 72, format: :rgba, background: :transparent)

    for {left, rgb} <- [
          {3, <<0, 0, 0>>},
          {17, <<255, 0, 0>>},
          {31, <<0, 0, 255>>},
          {45, <<0, 0, 0>>}
        ] do
      ink =
        for y <- 30..44,
            x <- left..(left + 11),
            <<color::binary-size(3), alpha>> = binary_part(pixels, (y * 64 + x) * 4, 4),
            alpha > 100,
            do: color

      assert length(ink) > 12
      assert Enum.uniq(ink) == [rgb]
    end
  end

  test "unusually wide outline bounds fall back to the vector path" do
    font = %{face: %{bbox: {0, 0, 1000, 1000}, units_per_em: 1000}}
    state = %{Text.new() | font: font}
    graphics = Map.put(Graphics.new(), :device, [1, 0, 0, -1, 0, 64])

    svg =
      FontValidator.with_budget(fn ->
        NativeElixirPdfUtilities.Render.Glyph.draw(
          make_ref(),
          "M0 0L3000 0L0 400L0 0Z",
          [0.05, 0, 0, 0.05, 0, 0],
          state,
          graphics,
          0.05
        )
      end)

    assert IO.iodata_to_binary(svg) =~ "<path"
  end

  test "Q restores the font and colour without rewinding the text position" do
    expected = document("BT /F 16 Tf 5 10 Td (ABC) Tj ET", @standard, "")

    actual =
      document("BT /F 16 Tf 5 10 Td (A) Tj q (B) Tj /F 6 Tf 1 g Q (C) Tj ET", @standard, "")

    assert {:ok, preview} = Render.page(expected, 1)
    assert {:ok, ^preview} = Render.page(actual, 1)
  end

  test "repeated glyphs on different pages paint both separately and on one sheet" do
    pdf = document("BT /F 20 Tf 5 16 Td (AAA) Tj ET", @standard, "", 2)

    assert {:ok, [%{data: pixels}, %{data: pixels}]} =
             Render.pages(pdf, dpi: 72, format: :rgba)

    assert :binary.match(pixels, <<0, 0, 0, 255>>) != :nomatch

    assert {:ok, %{width: 136, height: 64, data: sheet}} =
             Render.contact_sheet(pdf, width: 136, columns: 2, format: :rgba)

    expected =
      for <<row::binary-size(256) <- pixels>>,
        into: <<>>,
        do: row <> :binary.copy(<<255>>, 32) <> row

    assert sheet == expected
  end

  test "CID-keyed CFF outlines select the charset glyph and use explicit vertical origins" do
    rectangle = %{
      width: 500,
      commands: [{:move, 0, 0}, {:line, 500, 0}, {:line, 500, 500}, {:line, 0, 500}, :close]
    }

    cff = Cff.static_face([<<14>>, Cff.program(rectangle, 0)], 1000, {0, 0, 500, 500}, [0, 9])
    descendant = cff_descendant() |> Map.put("W2", [9, [-1000, 250, 500]])
    font = composite(descendant, "Identity-V")
    pdf = document("BT /F 20 Tf 20 50 Td <00090009> Tj ET", font, cff)

    assert {:ok, %{width: 64, height: 64, data: bytes}} =
             Render.page(pdf, 1, dpi: 72, format: :rgba)

    for row <- [19, 39] do
      assert binary_part(bytes, 4 * (row * 64 + 20), 4) == <<0, 0, 0, 255>>
    end

    assert binary_part(bytes, 4 * (29 * 64 + 20), 4) == <<255, 255, 255, 255>>
  end

  test "TrueType simple encoding and direct CID glyph indices paint the same outline without ToUnicode" do
    data = File.read!(FontCorpus.path("selected-variable.ttf"))
    descriptor = %{"FontFile2" => {:ref, {5, 0}}}

    simple = %{
      "Subtype" => {:name, "TrueType"},
      "Encoding" => {:name, "WinAnsiEncoding"},
      "FontDescriptor" => descriptor
    }

    descendant = %{"Subtype" => {:name, "CIDFontType2"}, "FontDescriptor" => descriptor}
    simple_doc = document("BT /F 24 Tf 10 10 Td (H) Tj ET", simple, data)
    cid_doc = document("BT /F 24 Tf 10 10 Td <0002> Tj ET", composite(descendant), data)

    assert {:ok, image} = Render.page(simple_doc, 1)
    assert {:ok, ^image} = Render.page(cid_doc, 1)

    malformed = File.read!(FontCorpus.path("selected-variable-cff2.otf"))

    assert {:error, {:invalid_font, %{message: message}}} =
             Render.page(document("BT /F 24 Tf (H) Tj ET", simple, malformed), 1)

    assert message =~ "CFF"
    mapped = Map.put(descendant, "CIDToGIDMap", {:ref, {7, 0}})

    assert {:error, {:invalid_font, %{message: message}}} =
             Render.page(document("BT /F 24 Tf <FFFF> Tj ET", composite(mapped), data), 1)

    assert message =~ "glyph mapping"
  end

  test "symbolic TrueType subsets use the embedded byte map and PDF advances" do
    source = File.read!(FontCorpus.path("selected-variable.ttf"))
    # Code 7 is a control byte in standard encodings. The font selects
    # glyph 2 for it, and the PDF supplies the distance to the next glyph.
    data = FontFixture.rebuild(source, %{"cmap" => byte_cmap(2)})
    font = symbolic_font()
    simple = document("BT /F 20 Tf 8 12 Td <0707> Tj ET", font, data)

    descendant = %{
      "Subtype" => {:name, "CIDFontType2"},
      "FontDescriptor" => font["FontDescriptor"],
      "DW" => 850
    }

    cid = document("BT /F 20 Tf 8 12 Td <00020002> Tj ET", composite(descendant), source)
    assert {:ok, png} = Render.page(cid, 1)
    assert {:ok, ^png} = Render.page(simple, 1)

    assert {:error, {:unsupported_text_encoding, _}} =
             NativeElixirPdfUtilities.Text.extract(simple)
  end

  @tag :browser_parity
  test "symbolic text and half-point rules match the same PDF rasterized by Poppler" do
    data =
      FontFixture.rebuild(File.read!(FontCorpus.path("selected-variable.ttf")), %{
        "cmap" => byte_cmap(2)
      })

    pdf =
      document(
        """
        BT /F 20 Tf 8 12 Td <0707> Tj ET
        0.5 w 4 40.25 m 60 40.25 l S 4 44 m 4 4 l S
        """,
        symbolic_font(),
        data
      )

    for dpi <- [72, 144] do
      assert [reference] =
               PdfVisualCompare.rasterize_pdf!(pdf,
                 artifact_dir: Paths.project("tmp/browser_parity/symbolic_rules_#{dpi}"),
                 dpi: dpi
               )

      assert {:ok, png} = Render.page(pdf, 1, dpi: dpi)
      PdfVisualCompare.assert_preview!(png, reference)
    end
  end

  test "symbolic byte maps reject missing entries, invalid glyph IDs and truncated subtables" do
    source = File.read!(FontCorpus.path("selected-variable.ttf"))
    font = symbolic_font()

    for {map, reason} <- [
          {byte_cmap(0), :invalid_font},
          {byte_cmap(255), :invalid_font},
          {binary_part(byte_cmap(2), 0, 22), :unsupported_text_encoding}
        ] do
      data = FontFixture.rebuild(source, %{"cmap" => map})
      pdf = document("BT /F 20 Tf <07> Tj ET", font, data)
      assert {:error, {^reason, %{source: "page 1"}}} = Render.page(pdf, 1)
    end
  end

  defp symbolic_font do
    %{
      "Subtype" => {:name, "TrueType"},
      "BaseFont" => {:name, "ABCDEF+Subset"},
      "FontDescriptor" => %{"Flags" => 4, "FontFile2" => {:ref, {5, 0}}},
      "FirstChar" => 7,
      "LastChar" => 7,
      "Widths" => [850]
    }
  end

  defp byte_cmap(gid) do
    <<0::16, 1::16, 1::16, 0::16, 12::32, 0::16, 262::16, 0::16, 0::56, gid, 0::size(248 * 8)>>
  end

  test "missing and malformed font resources, unsupported modes and unmapped codes give diagnostics" do
    assert {:error, {:invalid_pdf_input, %{stage: :geometry}}} =
             draw("BT /F 24 Tf 1 0 0 1 4294967295 0 Tm (AA) Tj ET", @standard)

    for {content, font, reason} <- [
          {"BT (a) Tj ET", @standard, :invalid_pdf_input},
          {"BT 4 Tr ET", @standard, :unsupported_pdf_feature},
          {"BT /F 18 Tf <00> Tj ET", @standard, :unsupported_text_encoding},
          {"BT /F 18 Tf <0001> Tj ET", composite(@standard), :unsupported_pdf_feature},
          {"BT /F 10 Tf ET",
           Map.put(@standard, "FontDescriptor", %{"FontFile" => {:ref, {5, 0}}}),
           :unsupported_pdf_feature},
          {"BT /F 10 Tf ET", composite(%{"Subtype" => {:name, "CIDFontType2"}}),
           :unsupported_pdf_feature}
        ] do
      assert {:error, {^reason, diagnostic}} = draw(content, font)
      assert diagnostic.source == "page 1"
      assert diagnostic.message != ""
    end
  end

  test "malformed embedded font programs and truncated mappings fail before painting" do
    truetype = %{
      "Subtype" => {:name, "CIDFontType2"},
      "FontDescriptor" => %{"FontFile2" => {:ref, {5, 0}}}
    }

    content = "BT /F 12 Tf <0001> Tj ET"

    for {descendant, data} <- [
          {cff_descendant(), "bad"},
          {cff_descendant(), <<1, 0, 4, 1>>},
          {truetype, "bad"}
        ] do
      assert {:error, {:invalid_font, %{message: message}}} =
               Render.page(document(content, composite(descendant), data), 1)

      assert message != ""
    end

    cff = Cff.static_face([<<14>>], 1000, {0, 0, 0, 0})

    for code <- ["0001", "00"] do
      pdf = document("BT /F 12 Tf <#{code}> Tj ET", composite(cff_descendant()), cff)
      assert {:error, {:invalid_font, %{source: "page 1"}}} = Render.page(pdf, 1)
    end
  end

  # Inject a canvas at the renderer boundary so the command stream and
  # compatibility fallback can be checked even with the PNG-only release.
  def render(width, height, commands, options) do
    send(self(), {:canvas, width, height, commands, options})
    Process.get(:canvas_result, {:error, :canvas_unavailable})
  end

  test "canvas places the original coloured masks between snapped rectangles in paint order" do
    pdf =
      document(
        """
        1 0 0 rg 1.2 3.2 40 0.5 re f
        q 0 0 1 rg BT /F 12 Tf 4 25 Td (A A) Tj ET Q
        0 1 0 rg 0 0 2 2 re f
        """,
        @standard,
        ""
      )

    for format <- [:png, :rgba] do
      opts = [dpi: 72, format: format, background: :transparent]
      assert {:ok, expected} = preview(pdf, opts, ElixirResvg)
      assert {:ok, ^expected} = preview(pdf, opts, __MODULE__)
      assert_received {:canvas, 64, 64, commands, settings}
      assert settings[:format] == format
      refute Keyword.has_key?(settings, :background)
      assert settings[:max_pixels] >= 4096

      assert [
               {:fill, [{:rect, 1, 60, 40, 1}], {255, 0, 0, 255}, :nonzero},
               {:transform, {1, 0, 0, 1, x1, y}, [{:image, mask, :nearest}]},
               {:transform, {1, 0, 0, 1, x2, y}, [{:image, _, :nearest}]},
               {:fill, [{:rect, 0, 62, 2, 2}], {0, 255, 0, 255}, :nonzero}
             ] = commands

      assert x1 < x2
      assert byte_size(mask.data) == mask.width * mask.height * 4
      assert Enum.any?(for(<<0, 0, 255, a <- mask.data>>, do: a), &(&1 in 1..254))

      Process.put(:canvas_result, {:ok, expected})
      assert {:ok, ^expected} = preview(pdf, opts, __MODULE__)
      assert_received {:canvas, 64, 64, ^commands, ^settings}
      Process.delete(:canvas_result)
      assert {:ok, ^expected} = Render.page(pdf, 1, opts)
    end
  end

  test "unsupported paint retains earlier masks and later shapes on the same SVG" do
    for extra <- [
          "1 Tr (B) Tj ET",
          "ET 2 2 30 30 re W n 0 1 0 rg 0 0 64 64 re f",
          "ET 1 w 0 0 m 30 40 l S"
        ] do
      pdf = document("BT /F 12 Tf 4 19 Td (A A) Tj " <> extra, @standard, "")
      opts = [dpi: 72, format: :rgba, background: "#abc123"]
      assert {:ok, expected} = preview(pdf, opts, ElixirResvg)
      assert {:ok, ^expected} = preview(pdf, opts, __MODULE__)
      refute_received {:canvas, _, _, _, _}
    end
  end

  test "a canvas drawing error is reported without a second rasterization" do
    pdf = document("BT /F 12 Tf 3 12 Td (A) Tj ET", @standard, "")
    Process.put(:canvas_result, {:error, :allocation_failed})

    assert {:error, {:invalid_document, %{message: message}}} =
             preview(pdf, [dpi: 72], __MODULE__)

    assert message =~ "allocation failed"
    assert_received {:canvas, 64, 64, _, settings}
    assert settings[:background] == "#ffffff"

    for {format, image} <- [png: "bad", rgba: %{width: 64, height: 64, data: <<0>>}] do
      Process.put(:canvas_result, {:ok, image})

      assert {:error, {:invalid_document, %{stage: :render, message: message}}} =
               preview(pdf, [dpi: 72, format: format], __MODULE__)

      assert message =~ "invalid #{format}"
    end
  end

  defp preview(pdf, opts, engine) do
    PdfValidator.with_reader_budget(fn ->
      {:ok, options} = RenderValidator.options(:page, 1, opts)
      {:ok, context} = Reader.read_context(pdf, nil)
      {:ok, [layout]} = RenderValidator.layout(context, options)
      FontValidator.with_budget(fn -> Canvas.render(context, layout, options, engine) end)
    end)
  end

  defp cff_descendant do
    %{"Subtype" => {:name, "CIDFontType0"}, "FontDescriptor" => %{"FontFile3" => {:ref, {5, 0}}}}
  end

  defp composite(descendant, mode \\ "Identity-H") do
    %{
      "Subtype" => {:name, "Type0"},
      "Encoding" => {:name, mode},
      "DescendantFonts" => [descendant]
    }
  end

  defp draw(content, font) do
    context = %{document: %{}, resources: %{"Font" => %{"F" => font}}, page: 1}
    assert {:ok, instructions} = TextValidator.instructions(content, 1)

    FontValidator.with_budget(fn ->
      Enum.reduce_while(instructions, {:ok, Text.new(), ""}, fn instruction, {:ok, state, acc} ->
        case Text.execute(instruction, state, Graphics.new(), context) do
          {:ok, next, svg} -> {:cont, {:ok, next, acc <> IO.iodata_to_binary(svg)}}
          error -> {:halt, error}
        end
      end)
    end)
  end

  defp document(content, font, data, count \\ 1) do
    catalog = %{"Type" => {:name, "Catalog"}, "Pages" => {:ref, {2, 0}}}
    refs = Enum.take([{:ref, {3, 0}}, {:ref, {6, 0}}], count)
    pages = %{"Type" => {:name, "Pages"}, "Kids" => refs, "Count" => count}

    page = %{
      "Type" => {:name, "Page"},
      "Parent" => {:ref, {2, 0}},
      "MediaBox" => [0, 0, 64, 64],
      "Resources" => %{"Font" => %{"F" => font}},
      "Contents" => {:ref, {4, 0}}
    }

    assert {:ok, pdf} =
             IncrementalWriter.write_document("%PDF-1.7\n", %{"Root" => {:ref, {1, 0}}}, [
               {1, 0, {:value, catalog}},
               {2, 0, {:value, pages}},
               {3, 0, {:value, page}},
               {4, 0, {:stream, %{}, content}},
               {5, 0, {:stream, %{}, data}},
               {6, 0, {:value, page}},
               {7, 0, {:stream, %{}, <<0::16, 2::16>>}}
             ])

    pdf
  end
end
