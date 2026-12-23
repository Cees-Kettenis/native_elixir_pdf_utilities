defmodule NativeElixirPdfUtilities.ComparisonArtworkTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{Compare, HtmlToPdf, Text}
  alias NativeElixirPdfUtilities.Compare.{Artwork, Geometry}
  alias NativeElixirPdfUtilities.Pdf.{IncrementalWriter, Reader}
  alias NativeElixirPdfUtilities.TestSupport.Paths
  alias NativeElixirPdfUtilities.Validators.TextValidator

  @options %{compare_layout: true, compare_images: true}
  @image %{
    "Subtype" => {:name, "Image"},
    "Width" => 1,
    "Height" => 1,
    "BitsPerComponent" => 8,
    "ColorSpace" => {:name, "DeviceRGB"}
  }

  test "nested form boxes clip repeated fills in page space and restore the caller" do
    render = fn edge ->
      form = %{
        "Subtype" => {:name, "Form"},
        "BBox" => [0, 0, edge, 100],
        "Resources" => %{"XObject" => %{"Child" => ref(6)}}
      }

      child = %{"Subtype" => {:name, "Form"}, "BBox" => [0, 0, 100, 100]}

      document(
        "/Fm Do q 0 1 -1 0 100 0 cm /Fm Do Q 95 95 4 4 re f",
        %{"XObject" => %{"Fm" => ref(5)}},
        [
          {5, 0, {:stream, form, "/Child Do"}},
          {6, 0, {:stream, child, "25 25 60 50 re f"}}
        ]
      )
    end

    full = render.(100)

    for mode <- [:strict, :visual] do
      assert {:ok, %{changed?: false, complete?: true}} =
               Compare.compare(full, render.(90), mode: mode)

      assert {:ok, %{changes: [%{action: :removed}, %{action: :removed}], complete?: true}} =
               Compare.compare(full, render.(20), mode: mode)

      assert {:ok, %{changed?: true, complete?: true}} =
               Compare.compare(full, render.(50), mode: mode)
    end

    assert {:ok, %{changed?: false}} = Compare.compare(full, render.(20), mode: :content)
  end

  test "unresolved form clips retain the affected page in a changed-only review" do
    form = %{"Subtype" => {:name, "Form"}, "BBox" => [0, 0, 5, 5]}

    draw = fn matrix, content ->
      resources = %{
        "XObject" => %{"Fm" => ref(5), "Image" => ref(6)},
        "Font" => %{"F" => %{"Subtype" => {:name, "Type1"}, "BaseFont" => {:name, "Helvetica"}}}
      }

      document("/Fm Do", resources, [
        {5, 0, {:stream, Map.put(form, "Matrix", matrix), content}},
        {6, 0, {:stream, @image, <<1, 2, 3>>}}
      ])
    end

    for content <- ["10 0 0 10 0 0 cm /Image Do", "BT /F 12 Tf (A) Tj ET", "0 0 m 10 10 l S"] do
      assert {:ok, [%{warnings: [:form_clip]}]} = extract(draw.([1, 0, 0, 1, 0, 0], content))
    end

    a = draw.([1, 1, 0, 1, 0, 0], "1 1 1 1 re f")
    b = draw.([1, 1, 0, 1, 0, 0], "1 1 1 1 re F")

    assert {:ok, %{complete?: false, changed?: false, warnings: warnings, pdf: pdf}} =
             Compare.compare(a, b, include_pdf: true, pages: :changed, summary: false)

    assert [
             %{source: :original, page: 1, reason: :form_clip},
             %{source: :revised, page: 1, reason: :form_clip}
           ] = warnings

    assert {:ok, text} = Text.extract(pdf)
    assert text =~ "Side by side"
    assert text =~ "Partial comparison"
  end

  test "an inline image and a shared nested XObject match across encoding, translation and scale" do
    content = """
    1 2 3 4 re f
    q 10 0 0 20 10 30 cm /Group Do Q
    q 30 0 0 60 5 10 cm /Group Do Q
    BI /W 1 /H 1 /BPC 8 /CS /RGB /F /AHx ID 010203> EI
    BI /W 1 /H 1 /BPC 8 /CS /RGB /F /AHx ID 010204> EI
    """

    group = %{
      "Subtype" => {:name, "Form"},
      "BBox" => [0, 0, 1, 1],
      "Resources" => %{
        "XObject" => %{"Logo" => ref(6)},
        "ColorSpace" => %{"LogoSpace" => {:name, "DeviceRGB"}}
      }
    }

    image =
      Map.merge(@image, %{
        "Filter" => {:name, "FlateDecode"},
        "ColorSpace" => {:name, "LogoSpace"}
      })

    pdf =
      document(content, %{"XObject" => %{"Group" => ref(5)}}, [
        {5, 0, {:stream, group, "/Logo Do"}},
        {6, 0, {:stream, image, :zlib.compress(<<1, 2, 3>>)}}
      ])

    assert {:ok, [page]} = extract(pdf)
    assert page.warnings == []
    assert [first, second, inline, replaced] = page.images
    assert first.rect == [10, 50, 20, 70]
    assert second.rect == [5, 30, 35, 90]
    assert first.paint_index == 1
    assert second.paint_index == 2
    assert first.key == second.key
    assert inline.key == first.key
    assert inline.key != replaced.key
    refute inline.encoded?

    assert {:ok, [%{images: [], vectors: [_]}]} =
             extract(pdf, %{@options | compare_images: false})

    assert {:ok, [%{vectors: [], images: [_, _, _, _]}]} =
             extract(pdf, %{@options | compare_layout: false})
  end

  test "stencil color, image reflection and mask samples affect the fingerprint" do
    content = """
    /Logo Do
    1 0 0 rg /Logo Do
    -1 0 0 1 1 0 cm /Logo Do
    """

    mask =
      @image
      |> Map.delete("ColorSpace")
      |> Map.merge(%{"BitsPerComponent" => 1, "ImageMask" => true})

    images =
      for bytes <- [<<0>>, <<128>>] do
        pdf =
          document(content, %{"XObject" => %{"Logo" => ref(5)}}, [{5, 0, {:stream, mask, bytes}}])

        assert {:ok, [page]} = extract(pdf)
        assert Enum.uniq_by(page.images, & &1.rect) == [hd(page.images)]
        page.images
      end

    assert images |> List.flatten() |> Enum.uniq_by(& &1.key) |> length() == 6
  end

  test "explicit and implicit closing segments contribute both miter joins" do
    near = "0 0 1 rg 48 76 4 2 re f "
    far = "0 0 1 rg 111 40 4 2 re f "

    for operator <- ["s", "b", "b*", "h S", "50 70 l s", "50 70 l h S"] do
      path = "q 1 0 0 RG 1 0 0 rg 10 w 0 j 50 70 m 80 20 l 20 20 l #{operator} Q "

      for mode <- [:strict, :visual] do
        assert {:ok, %{changes: [%{subject: :paint_order}]}} =
                 Compare.compare(document(path <> near), document(near <> path), mode: mode)

        assert {:ok, %{changed?: false, complete?: true}} =
                 Compare.compare(document(path <> far), document(far <> path), mode: mode)
      end

      form = %{"Subtype" => {:name, "Form"}, "BBox" => [0, 0, 140, 75]}

      assert {:ok, [%{warnings: [:form_clip]}]} =
               extract(
                 document("/Fm Do", %{"XObject" => %{"Fm" => ref(5)}}, [
                   {5, 0, {:stream, form, path}}
                 ])
               )
    end
  end

  test "miter tips affect clipping and stacking until the join is beveled" do
    stroke = "q 1 0 0 RG 10 w 0 j 20 20 m 50 70 l 80 20 l S Q "
    fill = "q 0 0 1 rg 48 76 4 2 re f Q "

    form = fn edge ->
      attr = %{"Subtype" => {:name, "Form"}, "BBox" => [0, 0, 100, edge]}
      document("/Fm Do", %{"XObject" => %{"Fm" => ref(5)}}, [{5, 0, {:stream, attr, stroke}}])
    end

    for mode <- [:strict, :visual] do
      assert {:ok, %{changes: [%{subject: :paint_order}]}} =
               Compare.compare(document(stroke <> fill), document(fill <> stroke), mode: mode)

      assert {:ok, %{complete?: false, warnings: [%{source: :revised, reason: :form_clip}]}} =
               Compare.compare(form.(100), form.(75), mode: mode)

      assert {:ok, %{changed?: false, complete?: true}} =
               Compare.compare(
                 document("1.5 M " <> stroke <> fill),
                 document("1.5 M " <> fill <> stroke),
                 mode: mode
               )
    end

    red = "q 1 0 0 RG 10 w 1 J 20 50 m 40 50 l S Q "
    blue = "q 0 0 1 RG 10 w 1 J 48 58 m 80 58 l S Q "

    assert {:ok, %{changed?: false, complete?: true}} =
             Compare.compare(document(red <> blue), document(blue <> red))
  end

  test "paint order uses stroke coverage without changing placement or comparing invisible marks" do
    swap = fn setup, first, second ->
      red = "q 1 0 0 RG #{first} Q "
      blue = "q 0 0 1 RG #{second} Q "
      resources = %{"ExtGState" => %{"Clear" => %{"CA" => 0}}}
      {document(setup <> red <> blue, resources), document(setup <> blue <> red, resources)}
    end

    for {setup, first, second} <- [
          {"10 w ", "10 50 m 110 50 l S", "10 50 m 110 50 l S"},
          {"10 w ", "50 10 m 50 90 l S", "58 20 m 58 90 l S"},
          {"0 w ", "10 50 m 90 50 l S", "10 50 m 90 50 l S"},
          {"10 w 1 J ", "10 50 m 40 50 l S", "45 50 m 80 50 l S"},
          {"10 w 2 J ", "10 10 m 40 40 l S", "45 45 m 80 80 l S"},
          {"1 0 0 2 0 0 cm 5 w ", "10 25 m 90 25 l S", "20 29 m 90 29 l S"},
          {"10 w ", "10 50 m 90 50 l S", "20 51 40 10 re f"}
        ] do
      {a, b} = swap.(setup, first, second)

      for mode <- [:strict, :visual] do
        assert {:ok,
                %{
                  complete?: true,
                  changes: [
                    %{subject: :paint_order, original: %{page: 1, rect: [l, t, r, bottom]}}
                  ]
                }} = Compare.compare(a, b, mode: mode)

        assert l < r and t < bottom
      end

      assert {:ok, %{changed?: false}} = Compare.compare(a, b, mode: :content)
    end

    for {setup, second} <- [
          {"10 w ", "10 60 m 40 60 l S"},
          {"10 w ", "41 50 m 80 50 l S"},
          {"10 w ", "/Clear gs 10 50 m 40 50 l S"}
        ] do
      {a, b} = swap.(setup, "10 50 m 40 50 l S", second)
      assert {:ok, %{changed?: false, complete?: true}} = Compare.compare(a, b)
    end
  end

  test "vectors retain their shape and color independently of placement" do
    content = """
    S 10 20 m 10 50 l S
    q 2 w 0 G 10 20 m 10 50 l S Q
    10 20 30 40 re f
    0 g 30 20 50 40 re f
    1 0 0 rg 30 20 50 40 re f
    0 0 m 1 2 3 4 5 6 c 0 1 l h B
    """

    assert {:ok, [%{vectors: [vertical, heavy, a, b, red, curve]}]} = extract(document(content))
    assert vertical.rect == [10, 50, 10, 80]
    assert vertical.key != heavy.key
    assert a.key == b.key
    assert a.key != red.key
    assert curve.rect == [0, 94, 5, 100]
    assert curve.paint == "B"
  end

  test "equivalent fill aliases and line settings compare by effective stroke width" do
    content = """
    0 0 1 1 re f 0 0 1 1 re F
    20 10 m 30 40 l S
    1 w [] 0 d 20 10 m 30 40 l S
    1.0 w 20 10 m 30 40 l S
    2 0 0 2 0 0 cm 10 5 m 15 20 l S
    """

    assert {:ok, [%{vectors: [a, b, c, d, e, f]}]} = extract(document(content))
    assert a.key == b.key
    assert c.key == d.key and d.key == e.key
    assert e.rect == f.rect and e.key != f.key
    assert {:error, {:invalid_pdf_input, _}} = extract(document("[1 /X] 0 d"))
  end

  test "fully transparent paint does not activate a glyph mask" do
    resources = %{
      "Font" => %{"F" => %{"Subtype" => {:name, "Type1"}, "BaseFont" => {:name, "Helvetica"}}},
      "ExtGState" => %{"Zero" => %{"ca" => 0, "CA" => 0}}
    }

    for paint <- [
          "BT /F 28 Tf 2 Tr (A) Tj ET",
          "10 10 20 20 re f",
          "BI /W 1 /H 1 /BPC 8 /CS /RGB /F /AHx ID 010203> EI"
        ] do
      draw = fn word ->
        document("BT /F 28 Tf 7 Tr (#{word}) Tj ET /Zero gs #{paint}", resources)
      end

      assert {:ok, %{complete?: true, changed?: false}} =
               Compare.compare(draw.("USD"), draw.("EUR"), mode: :visual)
    end
  end

  test "visual comparison retains glyph masks only when later artwork uses them" do
    font = %{"Subtype" => {:name, "Type1"}, "BaseFont" => {:name, "Helvetica"}}

    draw = fn mode, word, tail ->
      document(
        "q BT /F 28 Tf #{mode} Tr 10 35 Td (#{word}) Tj ET #{tail}",
        %{"Font" => %{"F" => font}}
      )
    end

    for mode <- 4..7,
        paint <- [
          "0 0 100 100 re f",
          "BI /W 1 /H 1 /BPC 8 /CS /RGB /F /AHx ID 010203> EI",
          "BT /F 20 Tf 0 Tr (A) Tj ET"
        ] do
      tail = paint <> " 1 1 2 2 re f Q"
      a = draw.(mode, "USD", tail)
      b = draw.(mode, "EUR", tail)

      for comparison <- [:strict, :visual] do
        assert {:ok,
                %{
                  changed?: true,
                  complete?: false,
                  warnings: warnings,
                  changes: [%{type: :text, revised: %{page: 1, text: "EUR"}}]
                }} = Compare.compare(a, b, mode: comparison)

        assert [
                 %{source: :original, page: 1, reason: :text_clip},
                 %{source: :revised, page: 1, reason: :text_clip}
               ] = warnings
      end
    end

    for {mode, tail} <- [{3, "0 0 100 100 re f Q"}, {7, "Q 0 0 100 100 re f"}] do
      a = draw.(mode, "USD", tail)
      b = draw.(mode, "EUR", tail)
      assert {:ok, %{changed?: false, complete?: true}} = Compare.compare(a, b, mode: :visual)
      assert {:ok, %{changed?: true}} = Compare.compare(a, b)
    end
  end

  test "style changes keep their position within a word across operand boundaries" do
    assert {:ok, a} = HtmlToPdf.render("<span style='color:red'>1</span>234")
    assert {:ok, b} = HtmlToPdf.render("<span style='color:red'>123</span>4")

    for mode <- [:strict, :visual], ignore <- [true, false] do
      assert {:ok, %{changes: [%{action: :restyled, original: original, revised: revised}]}} =
               Compare.compare(a, b, mode: mode, ignore_whitespace: ignore)

      assert original.text == "1234" and revised.text == "1234"
      assert [%{offset: 0}, %{offset: 1}] = original.style.runs
      assert [%{offset: 0}, %{offset: 3}] = revised.style.runs
    end

    assert {:ok, %{changed?: false}} = Compare.compare(a, b, mode: :content)
    font = %{"Subtype" => {:name, "Type1"}, "BaseFont" => {:name, "Helvetica"}}

    draw = fn operand ->
      document("BT /F 12 Tf 1 0 0 rg #{operand} 0 g (4) Tj ET", %{"Font" => %{"F" => font}})
    end

    assert {:ok, %{changed?: false, complete?: true}} =
             Compare.compare(draw.("(123) Tj"), draw.("[(1)(2)(3)] TJ"))

    for text <- ["Å", "A\u030A"] do
      assert {:ok, pdf} = HtmlToPdf.render("<span style='color:red'>#{text}</span>23")
      assert {:ok, changed} = HtmlToPdf.render("<span style='color:red'>#{text}2</span>3")

      assert {:ok, %{changes: [%{original: %{style: %{runs: [_, %{offset: 2}]}}}]}} =
               Compare.compare(pdf, changed)
    end
  end

  test "glyph orientation survives equal bounds and equivalent text and page transforms" do
    font = %{
      "Subtype" => {:name, "Type1"},
      "BaseFont" => {:name, "Helvetica"},
      "FirstChar" => 65,
      "LastChar" => 67,
      "Widths" => [667, 667, 722]
    }

    draw = fn matrix ->
      document("BT /F 20 Tf #{matrix} (ABC) Tj ET", %{"Font" => %{"F" => font}})
    end

    normal = draw.("1 0 0 1 25 50 Tm")
    mirrored = draw.("-1 0 0 1 66.12 50 Tm")

    for mode <- [:strict, :visual] do
      assert {:ok, %{changes: [%{action: :restyled, original: a, revised: b}]}} =
               Compare.compare(normal, mirrored, mode: mode)

      assert Enum.zip(a.rect, b.rect) |> Enum.all?(fn {x, y} -> abs(x - y) < 0.0001 end)

      for transform <- ["0 1 -1 0 50 25 Tm", "1 0 0.2 1 25 50 Tm", "-100 Tz 66.12 50 Td"] do
        assert {:ok, %{changed?: true}} = Compare.compare(normal, draw.(transform), mode: mode)
      end

      assert {:ok, %{changed?: false}} =
               Compare.compare(mirrored, draw.("-100 Tz 66.12 50 Td"), mode: mode)

      assert {:ok, %{changed?: false}} = Compare.compare(normal, draw.("25.5 50 Td"), mode: mode)

      assert {:ok, %{changed?: true}} =
               Compare.compare(normal, draw.("25.5 50 Td"), mode: mode, position_tolerance: 0.4)
    end

    assert {:ok, %{changed?: false}} = Compare.compare(normal, mirrored, mode: :content)
  end

  test "dash lengths and phase follow the pen transform only for visible outlines" do
    resources = %{
      "Font" => %{"F" => %{"Subtype" => {:name, "Type1"}, "BaseFont" => {:name, "Helvetica"}}},
      "ExtGState" => %{"Clear" => %{"CA" => 0}}
    }

    original = document("2 w [4 4] 2 d BT /F 28 Tf 1 Tr 10 35 Td (USD) Tj ET", resources)

    draw = fn scale, dash ->
      document(
        "#{scale} 0 0 2 0 0 cm 1 w #{dash} d BT /F 14 Tf 1 Tr 5 17.5 Td (USD) Tj ET",
        resources
      )
    end

    assert {:ok, %{changed?: false}} = Compare.compare(original, draw.(2, "[2 2] 1"))

    for dash <- ["[4 4] 1", "[2 2] 2"] do
      assert {:ok, %{changes: [%{action: :restyled}]}} = Compare.compare(original, draw.(2, dash))
    end

    assert {:ok, [page]} = extract(draw.(1, "[2 2] 1"))
    assert page.text_styles[0].line.dash_transform == [0.25, 1, 0]

    clear = fn width ->
      document("/Clear gs #{width} w BT /F 28 Tf 2 Tr 10 35 Td (USD) Tj ET", resources)
    end

    assert {:ok, %{changed?: false}} = Compare.compare(clear.(1), clear.(4), mode: :visual)
  end

  test "outlined glyphs use the transformed pen while filled glyphs ignore it" do
    font = %{"Subtype" => {:name, "Type1"}, "BaseFont" => {:name, "Helvetica"}}

    draw = fn state, mode ->
      document("#{state} BT /F 28 Tf #{mode} Tr 10 35 Td (USD) Tj ET", %{"Font" => %{"F" => font}})
    end

    for mode <- [1, 2, 5, 6], comparison <- [:strict, :visual] do
      thin = draw.("1 w", mode)
      thick = draw.("4 w", mode)

      assert {:ok, %{changes: [%{action: :restyled, revised: %{page: 1}}]}} =
               Compare.compare(thin, thick, mode: comparison)

      assert {:ok, %{changed?: false, complete?: true}} =
               Compare.compare(thin, draw.("q 4 w Q", mode), mode: comparison)

      assert {:ok, %{changed?: false}} = Compare.compare(thin, thick, mode: :content)
    end

    assert {:ok, %{changed?: false}} = Compare.compare(draw.("1 w", 0), draw.("4 w", 0))
    assert {:ok, [page]} = extract(draw.("2 0 0 3 0 0 cm 4 w", 1))
    assert page.text_styles[0].line["w"] == [8, 12, 0]
  end

  test "text styles follow non-empty physical operands and graphics scopes" do
    resources = %{
      "Font" => %{
        "F" => %{"Subtype" => {:name, "Type1"}, "BaseFont" => {:name, "ABCDEZ+Helvetica"}},
        "G" => %{"Subtype" => {:name, "TrueType"}, "Encoding" => {:name, "WinAnsiEncoding"}}
      }
    }

    content = """
    BT /F 12 Tf 0 1 0 rg [(x) () -120 (y)] TJ ET
    q 1 0 0 RG BT /G 14 Tf 1 Tr (z) Tj ET Q
    BT (a) Tj ET
    """

    assert {:ok, [%{text_styles: styles}]} = extract(document(content, resources))
    assert map_size(styles) == 4
    assert styles[0] == %{font: "Helvetica", fill: [0, 1, 0], stroke: nil}
    assert styles[0] == styles[1]

    assert styles[2] == %{
             font: nil,
             fill: nil,
             stroke: [1, 0, 0],
             line: %{"w" => [1.0, 1.0, 0.0], "J" => 0, "j" => 0, "M" => 10, "d" => [[], 0]}
           }

    assert styles[3] == styles[0]
  end

  test "paint order includes text operands, and strict comparison flags semantic overrides" do
    content = """
    /Span << /ActualText (replacement) >> BDC
    BT /F 10 Tf (a) Tj ET
    0 0 1 1 re f
    BT /F 10 Tf (b) Tj ET
    EMC
    """

    font = %{"Subtype" => {:name, "Type1"}, "BaseFont" => {:name, "Helvetica"}}
    pdf = document(content, %{"Font" => %{"F" => font}})
    assert {:ok, [page]} = extract(pdf, Map.put(@options, :mode, :strict))
    assert page.warnings == [:actual_text]
    assert page.text_paint_indices == %{0 => 0, 1 => 2}
    assert hd(page.vectors).paint_index == 1
    assert {:ok, [%{warnings: [:actual_text]}]} = extract(pdf, Map.put(@options, :mode, :content))
    assert {:ok, [%{warnings: []}]} = extract(pdf, Map.put(@options, :mode, :visual))
  end

  test "opaque image filters, optional content and clipping indicate uncertain appearance" do
    pdf = File.read!(Paths.fixture("pdf_page_content/encoded-scans-and-colour.pdf"))
    assert {:ok, [page]} = extract(pdf)
    assert :encoded_image in page.warnings
    assert Enum.any?(page.images, & &1.encoded?)

    assert {:ok, [%{warnings: [:unsupported_graphics]}]} =
             extract(document("/OC BMC 0 0 10 10 re W n EMC"))

    for content <- [
          "0 0 m 2 2 l W n",
          "0 0 1 1 re W n 0 0 2 2 re f",
          "/Gradient sh"
        ] do
      assert {:ok, [%{warnings: [:unsupported_graphics]}]} = extract(document(content))
    end
  end

  test "graphics state opacity affects text and vector marks under rectangular clips" do
    resources = %{
      "ExtGState" => %{
        "A" => %{"ca" => 0.5, "CA" => 0.25, "Font" => [ref(5), 12]},
        "B" => %{"ca" => 1},
        "Bad" => %{"ca" => 10}
      }
    }

    font = {5, 0, {:value, %{"Subtype" => {:name, "Type1"}, "BaseFont" => {:name, "Helvetica"}}}}

    pdf =
      document(
        """
        1 1 5 5 re f
        /A gs BT (a) Tj ET
        1 1 5 5 re f
        /B gs 0 0 10 10 re W n 1 1 5 5 re f
        """,
        resources,
        [font]
      )

    assert {:ok, [%{warnings: [], vectors: [a, b, c], text_styles: styles}]} = extract(pdf)
    assert a.key == c.key
    assert a.key != b.key
    assert styles[0].fill_opacity == 0.5
    assert styles[0].stroke_opacity == 0.25
    assert {:error, {:invalid_pdf_input, _}} = extract(document("/Bad gs", resources, [font]))
  end

  test "rejected operands, transforms and image attributes give diagnostics" do
    huge = String.duplicate("1000000000 0 0 1000000000 0 0 cm ", 34)

    for {content, message} <- [
          {"10 m", "numeric operands"},
          {huge <> "1000 1000 m", "numeric range"}
        ] do
      assert {:error, {:invalid_pdf_input, diagnostic}} = extract(document(content))
      assert diagnostic.message =~ message
      assert diagnostic.source == "page 1"
    end

    for attributes <- [
          %{"Width" => 0},
          %{"Filter" => 1},
          %{"Mask" => ref(5)},
          %{"ColorSpace" => {:name, "Missing"}}
        ] do
      pdf =
        document("/Im Do", %{"XObject" => %{"Im" => ref(5)}}, [
          {5, 0, {:stream, Map.merge(@image, attributes), <<1, 2, 3>>}}
        ])

      assert {:error, {:invalid_pdf_input, _}} = extract(pdf)
    end
  end

  defp extract(pdf, opts \\ @options) do
    assert {:ok, context} = Reader.read_validated(pdf)
    assert {:ok, pages} = Geometry.pages(context)
    assert {:ok, prepared} = TextValidator.prepare(context)
    Artwork.extract(prepared, pages, opts)
  end

  defp document(content, resources \\ %{}, objects \\ []) do
    page = %{
      "Type" => {:name, "Page"},
      "Parent" => ref(2),
      "MediaBox" => [0, 0, 100, 100],
      "Contents" => ref(4),
      "Resources" => resources
    }

    objects = [
      {1, 0, {:value, %{"Type" => {:name, "Catalog"}, "Pages" => ref(2)}}},
      {2, 0, {:value, %{"Type" => {:name, "Pages"}, "Kids" => [ref(3)], "Count" => 1}}},
      {3, 0, {:value, page}},
      {4, 0, {:stream, %{}, content}}
      | objects
    ]

    assert {:ok, pdf} =
             IncrementalWriter.write_document("%PDF-1.7\n", %{"Root" => ref(1)}, objects)

    pdf
  end

  defp ref(number), do: {:ref, {number, 0}}
end
