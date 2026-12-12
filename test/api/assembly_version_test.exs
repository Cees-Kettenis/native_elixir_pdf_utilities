defmodule NativeElixirPdfUtilities.AssemblyVersionTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{Info, Limits, Merge, Split, Transform}
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.TestSupport.Paths
  alias NativeElixirPdfUtilities.Validators.{PdfAnnotationValidator, ResourceBudgetValidator}

  test "reuses the complete source identity and writes only generation zero" do
    source = File.read!(Paths.fixture("pdf_reader/reused-object-generation.pdf"))
    assert {:ok, %{objects: %{{4, 1} => _}}} = Reader.read(source)
    assert {:ok, output} = Merge.merge([source, source])
    assert {:ok, %{document: document, pages: [first, second]}} = Reader.read_validated(output)
    assert {:ref, {id, 0}} = first.dictionary["AuditProbe"]
    assert {:ref, {other_id, 0}} = second.dictionary["AuditProbe"]
    assert id != other_id

    for page <- [first, second] do
      assert {:ok, {:string, "reused object"}} =
               Reader.resolve(document, page.dictionary["AuditProbe"])
    end

    assert Enum.all?(document.objects, fn {{_, generation}, _} -> generation == 0 end)

    assert Enum.all?(Map.delete(document.xref, 0), fn {_, row} ->
             match?({:uncompressed, _, 0}, row)
           end)
  end

  test "rebuilds a compatible PDF 2.0 at either target and gives PDF 2.0 a fresh ID" do
    source = pdf(["", ""])
    assert {:ok, "2.0"} = Info.version(source)
    assert {:ok, legacy} = Merge.merge([source])
    assert {:ok, ^legacy} = Merge.merge([source], pdf_version: 1)
    assert_version(legacy, "1.7")
    assert {:ok, modern} = Merge.merge([source], pdf_version: 2)
    assert_version(modern, "2.0")

    assert {:ok, %{trailer: %{"ID" => [original, original]}}} = Reader.probe(source)
    assert {:ok, %{trailer: %{"ID" => [id, id]}}} = Reader.probe(modern)
    assert id != original
  end

  test "public object numbers and assembled references resolve reused source objects" do
    alias NativeElixirPdfUtilities.Validators.MergeValidator

    source = File.read!(Paths.fixture("pdf_reader/reused-object-generation.pdf"))
    assert {:ok, context} = Reader.read_validated(source)
    assert {:ok, input} = MergeValidator.prepare(context)
    assert {:ok, [first, second]} = MergeValidator.prepare_remapping([input, input], 19)
    # The second input reuses the same source identities in a new output range.
    assert first.map == %{{1, 0} => 19, {2, 0} => 20, {3, 0} => 21, {4, 1} => 22}
    assert second.map == Map.new(first.map, fn {ref, id} -> {ref, id + 4} end)

    for version <- [1, 2] do
      assert {:ok, [split]} = Split.by_page(source, pdf_version: version)
      assert {:ok, selected} = Transform.pick_pages(source, [1], pdf_version: version)

      for pdf <- [split, selected] do
        assert {:ok, %{document: doc, pages: [page]}} = Reader.read_validated(pdf)
        assert {:ref, {_, 0}} = ref = page.dictionary["AuditProbe"]
        assert Reader.resolve(doc, ref) == {:ok, {:string, "reused object"}}
      end
    end
  end

  test "threads the requested version through each split and transform entry point" do
    source = pdf(["", ""], tree: "/Rotate 90 /CropBox [10 10 90 90]")

    assert {:ok, [first, second]} = Split.by_page(source, pdf_version: 2)
    assert {:ok, [range]} = Split.by_ranges(source, [1..2], pdf_version: 2)
    assert {:ok, {before, after_pdf}} = Split.after_page(source, 1, pdf_version: 2)
    assert {:ok, picked} = Transform.pick_pages(source, [1], pdf_version: 2)
    assert {:ok, deleted} = Transform.delete_pages(source, [1], pdf_version: 2)
    assert {:ok, rotated} = Transform.rotate_pages(source, 90, pages: [2], pdf_version: 2)

    for output <- [first, second, range, before, after_pdf, picked, deleted, rotated] do
      assert_version(output, "2.0")
      assert {:ok, %{pages: pages}} = Reader.read_validated(output)
      assert Enum.all?(pages, &(&1.crop_box == [10, 10, 90, 90]))
    end

    assert {:ok, %{pages: [%{rotate: 90}, %{rotate: 180}]}} = Reader.read(rotated)

    invalid_options = [
      nil,
      [pdf_version: "1.7"],
      [pdf_version: 2, pdf_version: 1],
      [unknown: true]
    ]

    for options <- invalid_options do
      assert {:error, {:invalid_options, %{stage: :options}}} = Merge.merge([source], options)
      assert {:error, {:invalid_options, %{stage: :options}}} = Split.by_page(source, options)

      assert {:error, {:invalid_options, %{stage: :options}}} =
               Transform.pick_pages(source, [1], options)
    end
  end

  test "black-point compensation blocks only results with retained graphics states" do
    source =
      pdf(["", "/Resources 20 0 R"],
        objects: [{20, "<< /ExtGState << /GS1 21 0 R >> >>"}, {21, "<< /UseBlackPtComp /ON >>"}]
      )

    assert {:ok, first} = Transform.pick_pages(source, [1])
    assert_version(first, "1.7")
    refute first =~ "UseBlackPtComp"

    assert {:error,
            {:unsupported_pdf_feature,
             %{stage: :version, source: "split result 2", message: message}}} =
             Split.by_page(source)

    assert message =~ "/UseBlackPtComp"

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, source: "merge input 1"}}} =
             Merge.merge([source], pdf_version: 1)

    assert {:ok, [first, second]} = Split.by_page(source, pdf_version: 2)
    assert_version(first, "2.0")
    assert_version(second, "2.0")
    refute first =~ "UseBlackPtComp"
    assert second =~ "/UseBlackPtComp /ON"

    assert {:ok, merged} = Merge.merge([source], pdf_version: 2)
    assert merged =~ "/UseBlackPtComp /ON"

    # The page's effective resources come from its parent, with an indirect
    # shading pattern type in a shared retained resource.
    shared =
      pdf(["", ""],
        tree: "/Resources << /Pattern << /Paint 20 0 R >> >>",
        objects: [
          {20, "<< /Type /Pattern /PatternType 21 0 R /ExtGState << /UseBlackPtComp /ON >> >>"},
          {21, "2"}
        ]
      )

    for page <- [1, 2] do
      assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
               Transform.pick_pages(shared, [page])

      assert message =~ "/UseBlackPtComp"
    end
  end

  test "merges to 1.7 when only an unused object needs PDF 2.0" do
    unused = {20, "<< /Type /ExtGState /UseBlackPtComp /ON >>"}
    source = pdf([""], objects: [unused])

    assert {:ok, output} = Merge.merge([source])
    assert_version(output, "1.7")
    refute output =~ "/UseBlackPtComp"

    assert {:ok, output} = Merge.merge([source], pdf_version: 2)
    assert output =~ "/UseBlackPtComp /ON"

    malformed =
      pdf(["/Resources << /ExtGState << /GS1 20 0 R >> >>"],
        objects: [{20, "<< /UseBlackPtComp 21 0 R >>"}]
      )

    assert {:error, {:invalid_pdf_input, %{stage: :resolution, source: "merge input 1"}}} =
             Merge.merge([malformed])
  end

  test "merges equivalent catalog intents and remaps independent ICC references" do
    first =
      pdf(["", ""],
        catalog: "/OutputIntents [20 0 R]",
        objects: [{20, output_intent("Shared", 21)}, {21, icc_stream("profile A")}]
      )

    second =
      pdf([""],
        catalog: "/OutputIntents 25 0 R",
        objects: [
          {25, "[26 0 R]"},
          {26, output_intent("Shared", 27)},
          {27, stream(:zlib.compress("profile A"), "/N 3 /Filter /FlateDecode")}
        ]
      )

    for family <- [1, 2] do
      assert {:ok, output} = Merge.merge([first, second], pdf_version: family)

      assert {:ok, %{catalog: catalog, document: document, pages: pages}} =
               Reader.read_validated(output)

      assert intent(document, catalog) == {"Shared", "profile A"}
      assert Enum.all?(pages, &is_nil(&1.dictionary["OutputIntents"]))
    end
  end

  test "preserves the colour context across different catalog and page intent subtypes" do
    pdf =
      pdf(["/OutputIntents [21 0 R]", ""],
        catalog: "/OutputIntents [20 0 R]",
        objects: [
          {20, "<< /S /GTS_PDFA1 /OutputConditionIdentifier (archive) >>"},
          {21, "<< /S /GTS_PDFX /OutputConditionIdentifier (press) >>"}
        ]
      )

    assert {:ok, output} = Transform.pick_pages(pdf, [1], pdf_version: 1)

    assert {:ok, %{catalog: catalog, document: document, pages: [page]}} =
             Reader.read_validated(output)

    assert {:ok, entries} = Reader.resolve(document, catalog["OutputIntents"])

    assert [
             {:ok, %{"S" => {:name, "GTS_PDFX"}}},
             {:ok, %{"S" => {:name, "GTS_PDFA1"}}}
           ] = Enum.map(entries, &Reader.dictionary(document, &1))

    refute Map.has_key?(page.dictionary, "OutputIntents")
  end

  test "accepts an empty intent array and reports malformed or unresolved intents" do
    source = pdf(["", ""], catalog: "/OutputIntents []")
    assert {:ok, output} = Merge.merge([source])
    assert {:ok, %{catalog: catalog}} = Reader.read_validated(output)
    refute Map.has_key?(catalog, "OutputIntents")

    for {entry, objects, stage, message} <- [
          {"/bad", [], :version, "/OutputIntents must be an array"},
          {"[<< >>]", [], :version, "requires an /S name"},
          {"[false]", [], :resolution, "dictionary"},
          {"[<< /S /GTS_PDFX /Private [20 0 R] >>]", [{20, "20 0 R"}], :version,
           "unresolvable /OutputIntents dependency"},
          {"[<< /S /GTS_PDFX /DestOutputProfile 20 0 R >>]", [{20, "<< >>"}], :stream,
           "not a stream"}
        ] do
      source = pdf([""], catalog: "/OutputIntents #{entry}", objects: objects)
      assert {:error, {_reason, %{stage: ^stage, message: diagnostic}}} = Merge.merge([source])
      assert diagnostic =~ message
    end
  end

  test "retains opaque intent dependencies and defends the 1.7 version boundary" do
    output_intent = """
    << /S 21 0 R /OutputConditionIdentifier (Opaque) /DestOutputProfile 22 0 R
       /MixingHints << /PrintingOrder [/Spot] >> /SpectralData << /Spot 23 0 R >> >>
    """

    source =
      pdf(["/OutputIntents [20 0 R]"],
        objects: [
          {20, output_intent},
          {21, "/GTS_PDFX"},
          {22, stream("opaque profile", "/N 3 /Filter /DCTDecode")},
          {23, stream("spectral data", "")}
        ]
      )

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
             Transform.pick_pages(source, [1])

    assert message =~ "/MixingHints"

    assert {:ok, output} = Transform.pick_pages(source, [1], pdf_version: 2)
    assert {:ok, %{catalog: catalog, document: document}} = Reader.read_validated(output)
    assert {:ok, [entry]} = Reader.resolve(document, catalog["OutputIntents"])

    assert {:ok,
            %{
              "DestOutputProfile" => {:ref, profile},
              "MixingHints" => %{"PrintingOrder" => [{:name, "Spot"}]},
              "SpectralData" => %{"Spot" => spot}
            }} =
             Reader.dictionary(document, entry)

    assert {:ok, "spectral data"} = Reader.decoded_stream(document, spot)
    assert document.objects[profile].stream == "opaque profile"
  end

  test "keeps each effective intent and preserves pages with no intent" do
    source = differently_profiled_pages()

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
             Merge.merge([source])

    assert message =~ "/OutputIntents"

    assert {:ok, output} = Merge.merge([source], pdf_version: 2)

    assert {:ok, %{catalog: catalog, document: document, pages: [one, two]}} =
             Reader.read_validated(output)

    assert intent(document, catalog) == {"Press A", "profile A"}
    assert is_nil(one.dictionary["OutputIntents"])
    assert intent(document, two.dictionary) == {"Press B", "profile B"}

    plain = pdf([""])
    assert {:error, {:unsupported_pdf_feature, %{stage: :version}}} = Merge.merge([source, plain])
    assert {:ok, mixed} = Merge.merge([source, plain], pdf_version: 2)

    assert {:ok, %{catalog: catalog, document: document, pages: [one, two, three]}} =
             Reader.read_validated(mixed)

    assert is_nil(catalog["OutputIntents"])
    assert intent(document, one.dictionary) == {"Press A", "profile A"}
    assert intent(document, two.dictionary) == {"Press B", "profile B"}
    assert is_nil(three.dictionary["OutputIntents"])
  end

  test "promotes an eligible page output intent after splitting" do
    source = differently_profiled_pages()
    assert {:ok, [first, second]} = Split.by_page(source)

    for {output, expected} <- [
          {first, {"Press A", "profile A"}},
          {second, {"Press B", "profile B"}}
        ] do
      assert_version(output, "1.7")

      assert {:ok, %{document: document, catalog: catalog, pages: [page]}} =
               Reader.read_validated(output)

      assert intent(document, catalog) == expected
      refute Map.has_key?(page.dictionary, "OutputIntents")
    end
  end

  test "diagnoses an output intent with a PDF 2.0-only entry under PDF 1.7" do
    source =
      pdf(["/OutputIntents [20 0 R]"],
        objects: [
          {20,
           "<< /S /GTS_PDFX /OutputConditionIdentifier (Press) /DestOutputProfileRef << >> >>"}
        ]
      )

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
             Transform.pick_pages(source, [1])

    assert message =~ "/DestOutputProfileRef"
  end

  test "keeps PDF 2.0 UTF-8 output intent text in a compatible output" do
    entry = "<< /S /GTS_PDFX /OutputConditionIdentifier (Press) /Info <EFBBBFC3A9> >>"
    source = pdf(["/OutputIntents [#{entry}]"])

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
             Transform.pick_pages(source, [1])

    assert message =~ "/Info encoded as UTF-8"

    assert {:ok, output} = Transform.pick_pages(source, [1], pdf_version: 2)

    assert {:ok, %{catalog: %{"OutputIntents" => [%{"Info" => {:hex, info}}]}}} =
             Reader.read_validated(output)

    assert info == <<0xEF, 0xBB, 0xBF, 0xC3, 0xA9>>
  end

  test "diagnoses retained UTF-8 annotation text in PDF 1.7 rebuilds" do
    utf8 = <<0xEF, 0xBB, 0xBF>> <> "Résumé 🔖"
    contents = "<#{Base.encode16(utf8)}>"

    objects = [
      {20, "<< /Subtype /Text /Rect [1 1 5 5] /Contents 21 0 R /AP << /N 22 0 R >> >>"},
      {21, contents},
      {22, stream("0 0 4 4 re f", "/Type /XObject /Subtype /Form /BBox [0 0 4 4]")}
    ]

    source =
      pdf(["", "/Annots [20 0 R]"],
        version: "1.7",
        catalog: "/Version /2.0",
        objects: objects
      )

    for result <- [Merge.merge([source]), Transform.pick_pages(source, [2])] do
      assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} = result
      assert message =~ "source page 2 /Text annotation /Contents"
      assert message =~ "UTF-8"
    end

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, source: "split result 2"}}} =
             Split.by_page(source)

    assert {:ok, picked} = Transform.pick_pages(source, [1])
    assert_version(picked, "1.7")

    for result <- [
          Merge.merge([source], pdf_version: 2),
          Transform.pick_pages(source, [2], pdf_version: 2)
        ] do
      assert {:ok, modern} = result
      assert_version(modern, "2.0")
      assert {:ok, %{document: document, pages: pages}} = Reader.read_validated(modern)
      [note] = List.last(pages).dictionary["Annots"]
      assert {:ok, %{"Contents" => value}} = Reader.dictionary(document, note)
      assert {:ok, {:hex, ^utf8}} = Reader.resolve(document, value)
    end

    legacy = pdf(["/Annots [20 0 R]"], version: "1.7", objects: objects)
    assert {:ok, output} = Merge.merge([legacy])
    assert_version(output, "1.7")
    assert output =~ contents
  end

  test "requires PDF 2.0 for retained annotation blend mode, language and nonstroking opacity" do
    entries = [
      {"BM", "/Multiply", {:name, "Multiply"}},
      {"Lang", "(fr-CA)", {:string, "fr-CA"}},
      {"ca", "0.35", 0.35}
    ]

    for {key, value, expected} <- entries, version <- ["2.0", "1.7"] do
      entry = if version == "2.0", do: value, else: "21 0 R"

      source =
        pdf(["", "/Annots [20 0 R]"],
          version: version,
          objects: [
            {20, "<< /Subtype /Text /Rect [1 1 5 5] /#{key} #{entry} /AP << /N 22 0 R >> >>"},
            {21, value},
            {22, stream("0 0 4 4 re f", "/Type /XObject /Subtype /Form /BBox [0 0 4 4]")}
          ]
        )

      for result <- [
            Merge.merge([source]),
            Transform.pick_pages(source, [2]),
            Split.by_page(source)
          ] do
        assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} = result
        assert message =~ "source page 2 annotation /#{key}"
      end

      assert {:ok, first} = Transform.pick_pages(source, [1])
      assert_version(first, "1.7")

      assert {:ok, [_, split]} = Split.by_page(source, pdf_version: 2)

      for result <- [
            Merge.merge([source], pdf_version: 2),
            Transform.pick_pages(source, [2], pdf_version: 2),
            {:ok, split}
          ] do
        assert {:ok, output} = result
        assert_version(output, "2.0")
        assert {:ok, %{document: document, pages: pages}} = Reader.read_validated(output)
        [note] = List.last(pages).dictionary["Annots"]
        assert {:ok, %{^key => entry}} = Reader.dictionary(document, note)
        assert {:ok, ^expected} = Reader.resolve(document, entry)
      end
    end

    pages = [{{3, 0}, 1, %{"Annots" => [%{"BM" => {:ref, {20, 0}}}]}}]

    assert {:error, {:invalid_pdf_input, %{stage: :resolution}}} =
             PdfAnnotationValidator.validate_for_target(
               %{objects: %{}},
               pages,
               {2, 0},
               {1, 7},
               []
             )
  end

  test "tab order follows the retained page and target base version" do
    for mode <- ~w(A W R C S), entry <- ["/#{mode}", "5 0 R"] do
      input = pdf(["", "/Tabs #{entry}"], objects: [{5, "/#{mode}"}])
      assert {:ok, compatible} = Transform.pick_pages(input, [1])
      assert {:ok, %{pages: [page]}} = Reader.read_validated(compatible)
      refute Map.has_key?(page.dictionary, "Tabs")

      for {target, result} <- [
            {1, Transform.pick_pages(input, [2])},
            {2, Transform.pick_pages(input, [2], pdf_version: 2)}
          ] do
        if target == 1 and mode in ["A", "W"] do
          assert {:error, {:unsupported_pdf_feature, diagnostic}} = result
          assert diagnostic.stage == :version
          assert diagnostic.message =~ "source page 2 /Tabs /#{mode}"
        else
          assert {:ok, rebuilt} = result
          assert {:ok, %{document: doc, pages: [page]}} = Reader.read_validated(rebuilt)
          assert {:ok, {:name, ^mode}} = Reader.resolve(doc, page.dictionary["Tabs"])
        end
      end
    end

    assert {:ok, _} = Merge.merge([pdf(["/Tabs 4 0 R"], objects: [{4, "null"}])])
    cycle = pdf(["/Tabs 4 0 R"], objects: [{4, "4 0 R"}])
    assert {:error, {:invalid_pdf_input, %{stage: :resolution}}} = Merge.merge([cycle])
  end

  test "geometry paths require PDF 2.0 on their owning annotation subtypes" do
    path = "[[1 1] [2 4 5 6 7 8]]"

    for subtype <- ~w(Ink Polygon PolyLine Other) do
      fallback = if subtype == "Ink", do: "/InkList [[1 1 7 8]]", else: ""

      annotation =
        "<< /Subtype 6 0 R /Rect [0 0 10 10] /Path 7 0 R #{fallback} /AP << /N 8 0 R >> >>"

      input =
        pdf(["/Annots [5 0 R]", ""],
          objects: [
            {5, annotation},
            {6, "/#{subtype}"},
            {7, path},
            {8, stream("1 1 m 2 4 5 6 7 8 c S", "/Subtype /Form /BBox [0 0 10 10]")}
          ]
        )

      assert {:ok, _} = Transform.pick_pages(input, [2])
      assert {:ok, retained} = Transform.pick_pages(input, [1], pdf_version: 2)
      assert {:ok, %{document: doc, pages: [page]}} = Reader.read_validated(retained)
      [ref] = page.dictionary["Annots"]
      assert {:ok, annot} = Reader.dictionary(doc, ref)
      assert {:ok, [[1, 1], [2, 4, 5, 6, 7, 8]]} = Reader.resolve(doc, annot["Path"])

      for result <- [
            Merge.merge([input]),
            Split.by_page(input),
            Transform.rotate_pages(input, 90)
          ] do
        if subtype == "Other" do
          assert {:ok, _} = result
        else
          assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: msg}}} = result
          assert msg =~ "source page 1 annotation /Path"
        end
      end
    end

    for path <- ["", "/Path null", "/Path 5 0 R"] do
      input =
        pdf(["/Annots [4 0 R]"],
          objects: [
            {4, "<< /Subtype /Ink /Rect [0 0 10 10] /InkList [[1 1 7 8]] #{path} >>"},
            {5, "null"}
          ]
        )

      assert {:ok, _} = Merge.merge([input])
    end
  end

  test "accepts PDF 1.7 annotation opacity and null PDF 2.0 entries" do
    source =
      pdf(["/Annots [20 0 R]"],
        objects: [
          {20, "<< /Subtype /Text /Rect [1 1 5 5] /CA 0.4 /BM null /Lang null /ca null >>"}
        ]
      )

    assert {:ok, output} = Merge.merge([source])
    assert_version(output, "1.7")
    assert {:ok, %{document: document, pages: [page]}} = Reader.read_validated(output)
    [note] = page.dictionary["Annots"]
    assert {:ok, %{"CA" => opacity}} = Reader.dictionary(document, note)
    assert {:ok, 0.4} = Reader.resolve(document, opacity)
  end

  test "checks widget caption strings without treating arbitrary annotation bytes as text" do
    utf8 = "<EFBBBFC3A9>"
    utf16 = "<FEFF00E9>"
    annotation = "<< /Subtype /Widget /Rect [1 1 5 5] /Contents #{utf16} /Private #{utf8}"

    source =
      pdf(["/Annots [20 0 R 22 0 R]"],
        objects: [
          {20, annotation <> " >>"},
          {22, "<< /Subtype /Text /Rect [1 1 5 5] /Contents (Plain annotation) >>"}
        ]
      )

    assert {:ok, output} = Merge.merge([source])
    assert output =~ "/Private #{utf8}"
    assert output =~ "/Contents #{utf16}"
    assert output =~ "/Contents (Plain annotation)"

    source =
      pdf(["/Annots [20 0 R]"],
        objects: [{20, annotation <> " /MK 21 0 R >>"}, {21, "<< /CA #{utf8} >>"}]
      )

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
             Transform.pick_pages(source, [1])

    assert message =~ "/Widget annotation /MK /CA"

    missing = pdf(["/Annots [20 0 R]"], objects: [{20, "<< /Subtype /Text /Contents 21 0 R >>"}])
    assert {:error, {:invalid_pdf_input, %{stage: :resolution}}} = Merge.merge([missing])
  end

  test "rejects upgrades that would reinterpret a PDFDocEncoding comment as UTF-8" do
    source =
      pdf(["/Annots [23 0 R]", "/Annots [20 0 R]"],
        version: "1.7",
        objects: [
          {20, "<< /Subtype /Text /Rect [1 1 5 5] /Contents 21 0 R /AP << /N 22 0 R >> >>"},
          {21, "(\\357\\273\\277Hello)"},
          {22, stream("0 0 4 4 re f", "/Type /XObject /Subtype /Form /BBox [0 0 4 4]")},
          {23, "<< /Subtype /Text /Rect [1 1 5 5] /Contents (Plain note) /AP << /N 22 0 R >> >>"}
        ]
      )

    assert {:ok, legacy} = Merge.merge([source])
    assert {:ok, %{document: doc, pages: [_, page]}} = Reader.read_validated(legacy)
    [ref] = page.dictionary["Annots"]
    assert {:ok, %{"Contents" => contents}} = Reader.dictionary(doc, ref)
    assert {:ok, {:string, <<0xEF, 0xBB, 0xBF, "Hello">>}} = Reader.resolve(doc, contents)

    for result <- [
          Merge.merge([source], pdf_version: 2),
          Transform.pick_pages(source, [2], pdf_version: 2)
        ] do
      assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} = result
      assert message =~ "source page 2 /Text annotation /Contents"
      assert message =~ "PDFDocEncoding"
    end

    assert {:ok, selected} = Transform.pick_pages(source, [1], pdf_version: 2)
    assert_version(selected, "2.0")
    assert selected =~ "/Contents (Plain note)"
  end

  test "requires the selected normal appearance state for PDF 2.0 annotations" do
    for {field, state, other_state} <- [
          {"/Subtype /Text", "", ""},
          {"/Subtype /Text", "/AS /Missing", ""},
          {"/Subtype /Text", "/AS /Off", ""},
          {"/Subtype /Text", "/AS /Bad", "/Bad 22 0 R"},
          {"/Subtype /Widget", "/AS /Off", ""},
          {"/Subtype /Widget /FT /Btn /Ff 0", "/AS /Off", ""},
          {"/Subtype /Widget /FT /Btn /Ff 98304", "/AS /Off", ""},
          {"/Subtype /Widget /FT /Btn /Ff 32768", "/AS /Off", "/Off 22 0 R"}
        ] do
      source =
        pdf(["/Annots [20 0 R]"],
          objects: [
            {20,
             "<< #{field} /Rect [1 1 5 5] /AP << /N << /On 21 0 R #{other_state} >> >> #{state} >>"},
            {21, stream("0 0 4 4 re f", "/Type /XObject /Subtype /Form /BBox [0 0 4 4]")},
            {22, stream("bad appearance", "")}
          ]
        )

      for result <- [
            Merge.merge([source], pdf_version: 2),
            Transform.pick_pages(source, [1], pdf_version: 2)
          ] do
        assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} = result
        assert message =~ "source page 1"
        assert message =~ "/AP"
      end
    end
  end

  test "validates rollover and down state dictionaries alongside a normal stream" do
    for {key, optional} <- [{"R", "D"}, {"D", "R"}],
        subtype <- ~w(Text Link),
        {state, good?} <- [{"", false}, {"/AS /Other", false}, {"/AS 24 0 R", true}] do
      source =
        pdf(["/Annots [20 0 R]"],
          objects: [
            {20, "<< /Subtype /#{subtype} /Rect [1 1 5 5] /AP 21 0 R #{state} >>"},
            {21, "<< /N 22 0 R /#{key} 23 0 R /#{optional} 25 0 R >>"},
            {22, stream("0 0 4 4 re f", "/Type /XObject /Subtype /Form /BBox [0 0 4 4]")},
            {23, "<< /On 22 0 R >>"},
            {24, "/On"},
            {25, "null"}
          ]
        )

      for result <- [
            Merge.merge([source], pdf_version: 2),
            Transform.pick_pages(source, [1], pdf_version: 2)
          ] do
        if good? do
          assert {:ok, output} = result
          assert {:ok, %{document: doc, pages: [page]}} = Reader.read_validated(output)
          [ref] = page.dictionary["Annots"]
          assert {:ok, %{"AP" => ap, "AS" => selected}} = Reader.dictionary(doc, ref)
          assert {:ok, {:name, "On"}} = Reader.resolve(doc, selected)

          assert {:ok, %{"N" => normal, ^key => states, ^optional => unused}} =
                   Reader.dictionary(doc, ap)

          assert {:ok, nil} = Reader.resolve(doc, unused)
          assert {:ok, %{"On" => ^normal}} = Reader.dictionary(doc, states)
        else
          assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
                   result

          assert message =~ "source page 1 /#{subtype} annotation"
          assert message =~ "/AP /#{key}"
          assert message =~ "/AS"
        end
      end
    end
  end

  test "missing appearances block only retained annotations that require one for PDF 2.0" do
    source =
      pdf(["/Annots [20 0 R 21 0 R 22 0 R 23 0 R]", "/Annots [24 0 R]"],
        objects: [
          {20, "<< /Subtype 25 0 R /Rect [1 1 5 5] >>"},
          {21, "<< /Subtype /Popup /Rect [1 1 5 5] >>"},
          {22, "<< /Subtype /Projection /Rect [1 1 5 5] >>"},
          {23, "<< /Subtype /Text /Rect [26 0 R 1 1 1] >>"},
          {24, "<< /Subtype /Text /Rect [1 1 1 5] /Contents (Note) >>"},
          {25, "/Link"},
          {26, "1"}
        ]
      )

    legacy =
      pdf(["/Annots [20 0 R]"],
        version: "1.7",
        objects: [{20, "<< /Subtype /Text /Rect [1 1 5 5] /Contents (Note) >>"}]
      )

    assert {:ok, output} = Merge.merge([legacy])
    assert_version(output, "1.7")
    assert output =~ "(Note)"

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
             Merge.merge([source], pdf_version: 2)

    assert message =~ "source page 2 /Text"
    assert message =~ "/AP"

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, source: "split result 2"}}} =
             Split.by_page(source, pdf_version: 2)

    assert {:ok, output} = Transform.delete_pages(source, [2], pdf_version: 2)
    assert_version(output, "2.0")
    assert {:ok, %{pages: [page]}} = Reader.read_validated(output)
    assert length(page.dictionary["Annots"]) == 4
  end

  test "preserves normal appearances including an indirect appearance state dictionary" do
    appearance = "0 0 4 4 re f"

    source =
      pdf(["/Annots [20 0 R 21 0 R 25 0 R 26 0 R]"],
        objects: [
          {20, "<< /Subtype /Text /Rect [1 1 5 5] /AP << /N 24 0 R >> >>"},
          {21, "<< /Subtype /Text /Rect [1 1 5 5] /AS 30 0 R /AP 22 0 R >>"},
          {22, "<< /N 23 0 R /D 23 0 R >>"},
          {23, "<< /On 24 0 R >>"},
          {24, stream(appearance, "/Type /XObject /Subtype /Form /BBox [0 0 4 4]")},
          {25,
           "<< /Subtype /Widget /FT /Btn /Ff 32768 /T (Radio) /V /Off /AS /Off /Rect [1 1 5 5] /AP 22 0 R >>"},
          {26, "<< /Subtype /Widget /Parent 27 0 R /AS /Off /Rect [1 1 5 5] /AP 31 0 R >>"},
          {27, "<< /T (Radio) /FT /Btn /Parent 28 0 R /Kids [26 0 R] >>"},
          {28, "<< /T (Group) /Ff 29 0 R /Kids [27 0 R] >>"},
          {29, "32768"},
          {30, "/On"},
          {31, "<< /N << /On 24 0 R /Off 32 0 R >> >>"},
          {32, "null"}
        ]
      )

    assert {:ok, output} = Transform.pick_pages(source, [1], pdf_version: 2)
    assert {:ok, %{document: document, pages: [page]}} = Reader.read_validated(output)
    [direct, stateful, radio, inherited] = page.dictionary["Annots"]
    assert {:ok, %{"AP" => %{"N" => ref}}} = Reader.dictionary(document, direct)
    assert {:ok, ^appearance} = Reader.decoded_stream(document, ref)
    assert {:ok, %{"AP" => ap, "AS" => state}} = Reader.dictionary(document, stateful)
    assert {:ok, {:name, "On"}} = Reader.resolve(document, state)
    assert {:ok, %{"N" => states, "D" => down}} = Reader.dictionary(document, ap)
    assert states == down
    assert {:ok, %{"On" => ^ref}} = Reader.dictionary(document, states)
    assert {:ok, %{"AP" => ^ap, "AS" => {:name, "Off"}}} = Reader.dictionary(document, radio)

    assert {:ok, %{"AP" => inherited_ap, "AS" => {:name, "Off"}, "Parent" => parent}} =
             Reader.dictionary(document, inherited)

    assert {:ok, %{"N" => %{"On" => ^ref, "Off" => off}}} =
             Reader.dictionary(document, inherited_ap)

    assert {:ok, nil} = Reader.resolve(document, off)
    assert {:ok, %{"Parent" => grandparent}} = Reader.dictionary(document, parent)
    assert {:ok, %{"Ff" => flags}} = Reader.dictionary(document, grandparent)
    assert {:ok, 32768} = Reader.resolve(document, flags)
  end

  test "appearance validation keeps budget failures and identifies malformed annotations" do
    document = %{objects: %{}}
    ref = {:ref, {20, 0}}
    annotation = %{"Subtype" => {:name, "Text"}, "Rect" => [0, 0, 3, 3]}

    for entries <- [
          %{"Rect" => ref},
          %{"AP" => ref},
          %{"AP" => %{"N" => ref}},
          %{"AP" => %{"N" => %{"On" => ref}}, "AS" => {:name, "On"}},
          %{
            "Subtype" => {:name, "Widget"},
            "FT" => {:name, "Btn"},
            "Ff" => 32768,
            "AP" => %{"N" => %{"On" => ref}},
            "AS" => {:name, "Off"}
          }
        ] do
      pages = [{{3, 0}, 1, %{"Annots" => [Map.merge(annotation, entries)]}}]

      assert {:error, {:resource_limit_exceeded, %{stage: :limits}}} =
               ResourceBudgetValidator.with_budget(fn ->
                 :ok =
                   ResourceBudgetValidator.reserve(:max_work, Limits.get(:max_work) - 1, :limits)

                 PdfAnnotationValidator.validate_for_target(document, pages, {2, 0}, {2, 0}, [])
               end)
    end

    appearances = %{"AP" => %{"N" => %{"On" => nil}}}
    text = Map.merge(annotation, Map.put(appearances, "AS", {:name, "On"}))

    radio =
      Map.merge(
        annotation,
        Map.merge(appearances, %{
          "Subtype" => {:name, "Widget"},
          "FT" => {:name, "Btn"},
          "Ff" => 32768,
          "AS" => {:name, "Off"}
        })
      )

    missing_normal = Map.put(annotation, "AP", %{"R" => %{}})

    for annot <- [text, radio, missing_normal] do
      pages = [{{3, 0}, 1, %{"Annots" => [annot]}}]

      assert {:error, {:unsupported_pdf_feature, %{stage: :version}}} =
               PdfAnnotationValidator.validate_for_target(document, pages, {2, 0}, {2, 0}, [])
    end

    pages = [{{3, 0}, 1, %{"Annots" => [Map.delete(annotation, "Subtype")]}}]

    assert {:error, {:unsupported_pdf_feature, %{message: message}}} =
             PdfAnnotationValidator.validate_for_target(document, pages, {2, 0}, {2, 0}, [])

    assert message =~ "unknown subtype"

    pages = [{{3, 0}, 1, %{"Annots" => {:name, "Invalid"}}}]

    assert {:error, {:invalid_pdf_input, %{stage: :annotations}}} =
             PdfAnnotationValidator.validate_for_target(document, pages, {2, 0}, {2, 0}, [])
  end

  defp differently_profiled_pages do
    pdf(["", "/OutputIntents 22 0 R"],
      catalog: "/OutputIntents [20 0 R]",
      objects: [
        {20, output_intent("Press A", 21)},
        {21, icc_stream("profile A")},
        {22, "[23 0 R]"},
        {23, output_intent("Press B", 24)},
        {24, icc_stream("profile B")}
      ]
    )
  end

  defp assert_version(pdf, version) do
    assert pdf =~ "%PDF-#{version}\n"
    assert Info.version(pdf) == {:ok, version}
  end

  defp intent(document, dictionary) do
    assert {:ok, [entry]} = Reader.resolve(document, dictionary["OutputIntents"])

    assert {:ok,
            %{"OutputConditionIdentifier" => {:string, name}, "DestOutputProfile" => profile}} =
             Reader.dictionary(document, entry)

    assert {:ok, bytes} = Reader.decoded_stream(document, profile)
    {name, bytes}
  end

  defp output_intent(name, profile) do
    "<< /Type /OutputIntent /S /GTS_PDFX /OutputConditionIdentifier (#{name}) /DestOutputProfile #{profile} 0 R >>"
  end

  defp icc_stream(data), do: stream(data, "/N 3")

  test "replacement text and label ranges keep their source meaning under both target versions" do
    for {version, override, cross, expected} <- [
          {"1.7", "", 2, "ï»¿Ã©tat"},
          {"1.7", "/Version /2.0", 1, "état"},
          {"2.0", "", 1, "état"}
        ] do
      marker = "<EFBBBFC3A9746174>"

      resources =
        "/Resources << /Font << /F 8 0 R >> /XObject << /Child 5 0 R /Again 5 0 R /Image 13 0 R >> >>"

      draw = "BT /F 12 Tf (ink) Tj ET"
      inline = "/Span << /Actu#61lText (\\357\\273\\277\\303\\251tat) /MCID 2 >> BDC #{draw} EMC"

      source =
        pdf(["/Contents 14 0 R", "/Contents 14 0 R"],
          version: version,
          tree: resources,
          catalog: "#{override} /PageLabels << /Kids [9 0 R] >>",
          objects: [
            {14, stream(:zlib.compress(inline <> " /Child Do"), "/Filter /FlateDecode")},
            {5,
             stream(
               "/Span /Label BDC #{draw} EMC",
               "/Subtype /Form /BBox [0 0 30 30] /Resources << /Font << /F 8 0 R >> /Properties << /Label 6 0 R >> >>"
             )},
            {6, "<< /ActualText 7 0 R /MCID 1 >>"},
            {7, marker},
            {8, "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"},
            {9, "<< /Limits [0 1] /Nums [0 10 0 R 1 << /S /r /P (Stable) >>] >>"},
            {10, "<< /S /D /P 7 0 R /St 4 >>"},
            {13,
             stream(
               "x",
               "/Type /XObject /Subtype /Image /Width 1 /Height 1 /BitsPerComponent 8 /ColorSpace /DeviceGray"
             )}
          ]
        )

      assert {:ok, ^source} = Info.put(source, %{})
      assert {:ok, picked} = Transform.pick_pages(source, [1], pdf_version: cross)
      assert {:ok, merged} = Merge.merge([source], pdf_version: cross)
      assert {:ok, [split, _]} = Split.by_page(source, pdf_version: cross)
      same = if cross == 1, do: 2, else: 1
      assert {:ok, kept} = Transform.pick_pages(source, [1], pdf_version: same)

      outputs =
        if cross == 2 do
          assert {:ok, edited} = Info.put(source, %{title: "Title"}, pdf_version: 2)
          assert binary_part(edited, 0, byte_size(source)) == source
          [edited, picked, merged, split]
        else
          [picked, merged, split]
        end

      for value <- [source, kept | outputs] do
        assert {:ok, %{pages: [first | _]}} =
                 NativeElixirPdfUtilities.Text.extract_spans(value, actual_text: true)

        assert Enum.map(first.spans, & &1.text) == [expected, expected]
        assert {:ok, ctx} = Reader.read_validated(value)

        assert {:ok, entries} =
                 NativeElixirPdfUtilities.Validators.PdfTreeValidator.entries(
                   ctx.document,
                   ctx.catalog["PageLabels"],
                   "Nums"
                 )

        assert {:ok, label} = Reader.dictionary(ctx.document, entries[0])
        assert label["St"] == 4
        assert {:ok, {_, bytes}} = Reader.resolve(ctx.document, label["P"])

        if value in outputs do
          assert bytes ==
                   <<0xFE, 0xFF>> <>
                     :unicode.characters_to_binary(expected, :utf8, {:utf16, :big})
        else
          assert bytes == <<0xEF, 0xBB, 0xBF, "état">>
        end
      end
    end
  end

  test "version conversion distinguishes inline images, opaque operands and marked property lists" do
    payload = "/ActualText (abc)"
    image = "BI /W #{byte_size(payload)} /H 1 /BPC 8 /CS /G ID " <> payload <> " EI"
    opaque = "<< /ActualText <EFBBBF78> >> PrivateOp"
    content = image <> "\nBX " <> opaque <> " EX\n/Span << /ActualText <EFBBBF79> >> DP"
    source = pdf(["/Contents 4 0 R"], objects: [{4, stream(content, "")}])
    assert {:ok, output} = Transform.pick_pages(source, [1])
    assert {:ok, ctx} = Reader.read_validated(output)

    assert {:ok, bytes} =
             Reader.decoded_stream(ctx.document, hd(ctx.pages).dictionary["Contents"])

    assert bytes =~ image
    assert bytes =~ opaque
    assert bytes =~ "/ActualText (y)"
  end

  test "unconvertible content reports its object and leaves compatible selections usable" do
    for data <- [
          "/Span << /ActualText <EFBBBFFF> >> BDC EMC",
          "/Span << /ActualText (x)",
          "/ActualText (x) >> BDC",
          "/Span << /ActualText <EFBBBF78> >>",
          "/Span << /ActualText <EFBBBFFF> >>",
          "/Span << /ActualText >> BDC EMC",
          "/Span << /ActualText <xy> >> BDC EMC",
          "# /ActualText",
          "BI /W # /ActualText"
        ] do
      source = pdf(["/Contents 5 0 R", ""], objects: [{5, stream(data, "")}])
      assert {:error, {:unsupported_pdf_feature, diagnostic}} = Transform.pick_pages(source, [1])
      assert diagnostic.stage == :version
      assert diagnostic.message =~ "/ActualText"
      assert {:ok, _} = Transform.pick_pages(source, [2])
      assert {:ok, _} = Transform.pick_pages(source, [1], pdf_version: 2)
    end

    source = pdf([""], catalog: "/PageLabels << /Nums [0 << /P <EFBBBFFF> >>] >>")

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
             Merge.merge([source])

    assert message =~ "/P"

    source =
      pdf(["/Contents 4 0 R"],
        objects: [{4, stream("/Span << /ActualText <EFBBBFFF> >> BDC EMC", "")}]
      )

    assert {:error, {:invalid_pdf_input, %{stage: :content}}} =
             NativeElixirPdfUtilities.Text.extract(source)
  end

  test "upgrades retain active page properties, shared byte data and direct label prefixes" do
    marker = "<EFBBBF6C>"

    source =
      pdf(["/Contents 4 0 R"],
        version: "1.7",
        tree:
          "/Resources << /Font << /F 7 0 R >> /Properties << /Label << /ActualText 5 0 R >> >> >>",
        catalog: "/PageLabels << /Nums [0 << /P 5 0 R >>] /Private 5 0 R >>",
        objects: [
          {4, stream("/Span /Label BDC BT /F 10 Tf (ink) Tj ET EMC", "")},
          {5, marker},
          {7, "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"}
        ]
      )

    assert {:ok, output} = Info.put(source, %{title: "Revised"}, pdf_version: 2)
    assert {:ok, "ï»¿l"} = NativeElixirPdfUtilities.Text.extract(output)
    assert {:ok, ctx} = Reader.read_validated(output)

    assert {:ok, {:hex, <<0xEF, 0xBB, 0xBF, "l">>}} =
             Reader.resolve(ctx.document, ctx.catalog["PageLabels"]["Private"])

    assert {:ok, info} = Info.get(output)
    assert info.title == "Revised"
    assert {:ok, rebuilt} = Transform.pick_pages(source, [1], pdf_version: 2)
    assert {:ok, "ï»¿l"} = NativeElixirPdfUtilities.Text.extract(rebuilt)
  end

  test "an upgrade diagnoses overlapping pending changes to the same source property or stream" do
    source =
      pdf(["/Contents 4 0 R /Resources << /Properties << /A << /ActualText <EFBBBF61> >> >> >>"],
        version: "1.7",
        objects: [{4, stream("/Span << /ActualText <EFBBBF62> >> BDC EMC", "")}]
      )

    assert {:ok, ctx} = Reader.read_validated(source)

    for entry <- [
          {3, 0, {:value, Map.delete(hd(ctx.pages).dictionary, "Resources")}},
          {4, 0, {:stream, %{}, "q Q"}}
        ] do
      assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: msg}}} =
               NativeElixirPdfUtilities.Pdf.IncrementalWriter.write(ctx, [entry], {2, 0})

      assert msg =~ "concurrent revision"
    end
  end

  test "the active structure tree and stored annotation appearances retain replacement semantics" do
    marked = "/Span << /ActualText <EFBBBF78> >> BDC EMC"
    appearance = stream(marked, "/Type /XObject /Subtype /Form /BBox [0 0 10 10]")

    source =
      pdf(["/Annots [4 0 R]"],
        version: "1.7",
        objects: [
          {4,
           "<< /Type /Annot /Subtype /Stamp /Rect [0 0 10 10] /AS /On /AP << /N << /On 5 0 R >> /R 5 0 R >> >>"},
          {5, appearance}
        ]
      )

    assert {:ok, output} = Info.put(source, %{}, pdf_version: 2)
    assert {:ok, ctx} = Reader.read_validated(output)
    assert {:ok, content} = Reader.decoded_stream(ctx.document, {:ref, {5, 0}})
    assert String.downcase(content) =~ "feff00ef00bb00bf0078"

    for marker <- ["<EFBBBF78>", "<FEFF0078>"] do
      tagged =
        pdf([""],
          version: "1.7",
          catalog: "/StructTreeRoot 4 0 R",
          objects: [
            {4, "<< /Type /StructTreeRoot /K [5 0 R] >>"},
            {5, "<< /Type /StructElem /S /Span /P 4 0 R /K 0 /ActualText #{marker} >>"}
          ]
        )

      if marker == "<EFBBBF78>" do
        assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
                 Info.put(tagged, %{}, pdf_version: 2)

        assert message =~ "structure /ActualText"
      else
        assert {:ok, _} = Info.put(tagged, %{}, pdf_version: 2)
      end
    end
  end

  test "content migration charges decoded stream bytes and expanded replacement text together" do
    paint = "/Span << /ActualText <EFBBBF78> >> BDC EMC"
    source = pdf(["/Contents 4 0 R"], version: "1.7", objects: [{4, stream(paint, "")}])
    assert {:ok, ctx} = Reader.read_validated(source)
    needed = byte_size(paint) + byte_size("ï»¿x")

    for remaining <- [needed, needed - 1, byte_size(paint) - 1] do
      result =
        ResourceBudgetValidator.with_budget(fn ->
          :ok =
            ResourceBudgetValidator.reserve(
              :max_decoded_bytes,
              Limits.get(:max_decoded_bytes) - remaining,
              :limits
            )

          NativeElixirPdfUtilities.Validators.RetainedTextValidator.for_rebuild(ctx, :all, {2, 0})
        end)

      if remaining == needed do
        assert {:ok, _} = result
      else
        assert {:error, {:resource_limit_exceeded, diagnostic}} = result
        assert diagnostic.message =~ "max_decoded_bytes"
      end
    end
  end

  test "tiling patterns, mask groups and Type 3 glyph programs keep marked text across versions" do
    marker = "<EFBBBFC3A9746174>"
    marked = "/Span << /ActualText #{marker} >> BDC 0 0 1 1 re f EMC"
    gs = "<< /SMask << /S /Alpha /G 8 0 R >> /Font [6 0 R 12] >>"

    font =
      "<< /Type /Font /Subtype /Type3 /CharProcs << /A 9 0 R /Absent null >> /FontBBox [0 0 10 10] /FontMatrix [.001 0 0 .001 0 0] /FirstChar 65 /LastChar 65 /Widths [10] /Encoding << /Differences [65 /A] >> >>"

    resources =
      "/Resources << /Pattern << /Tile 5 0 R /Shade << /PatternType 2 /Shading << /ShadingType 2 /ColorSpace /DeviceGray /Coords [0 0 1 1] >> /ExtGState #{gs} >> >> /ExtGState << /G #{gs} >> /Font << /Glyph 6 0 R >> >>"

    for {version, target, expected} <- [{"1.7", 2, "ï»¿Ã©tat"}, {"2.0", 1, "état"}] do
      source =
        pdf(["#{resources} /Contents 4 0 R"],
          version: version,
          objects: [
            {4,
             stream(
               "q /G gs /Pattern cs /Tile scn 0 0 10 10 re f Q BT /Glyph 12 Tf (A) Tj ET",
               ""
             )},
            {5,
             stream(
               marked,
               "/Type /Pattern /PatternType 1 /PaintType 1 /TilingType 1 /BBox [0 0 1 1] /XStep 1 /YStep 1 /Resources << >>"
             )},
            {6, font},
            {8,
             stream(
               marked,
               "/Type /XObject /Subtype /Form /BBox [0 0 10 10] /Group << /S /Transparency /CS /DeviceGray >>"
             )},
            {9, stream("10 0 d0 " <> marked, "")}
          ]
        )

      assert {:ok, merged} = Merge.merge([source], pdf_version: target)
      assert {:ok, selected} = Transform.pick_pages(source, [1], pdf_version: target)
      assert {:ok, [split]} = Split.by_page(source, pdf_version: target)

      outputs =
        if target == 2 do
          assert {:ok, edited} = Info.put(source, %{}, pdf_version: 2)
          assert binary_part(edited, 0, byte_size(source)) == source
          [edited, merged, selected, split]
        else
          [merged, selected, split]
        end

      for output <- outputs do
        assert {:ok, ctx} = Reader.read_validated(output)
        assert {:ok, res} = Reader.dictionary(ctx.document, hd(ctx.pages).resources)
        assert {:ok, glyph} = Reader.dictionary(ctx.document, res["Font"]["Glyph"])

        refs = [
          res["Pattern"]["Tile"],
          res["ExtGState"]["G"]["SMask"]["G"],
          glyph["CharProcs"]["A"]
        ]

        utf16 =
          Base.encode16(
            <<0xFE, 0xFF>> <> :unicode.characters_to_binary(expected, :utf8, {:utf16, :big})
          )

        for ref <- refs do
          assert {:ok, bytes} = Reader.decoded_stream(ctx.document, ref)
          assert bytes =~ "/ActualText <#{utf16}>"
        end
      end
    end
  end

  test "unused null resource names and appearance states behave as absent entries" do
    for {version, target} <- [{"1.7", 2}, {"2.0", 1}] do
      table = "<< /Unused null /Indirect 7 0 R >>"

      resources =
        "/Resources << /Properties #{table} /Pattern #{table} /ExtGState #{table} /XObject #{table} /Font << /F 5 0 R /Empty null >> >>"

      source =
        pdf(["#{resources} /Contents 4 0 R /Annots [6 0 R]"],
          version: version,
          objects: [
            {4, stream("BT /F 10 Tf /Span << /ActualText null >> BDC (ink) Tj EMC ET", "")},
            {5, "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"},
            {6,
             "<< /Type /Annot /Subtype /Link /Rect [0 0 10 10] /Border [0 0 0] /AS /On /AP << /N 8 0 R /R << /On 8 0 R /Unused null /Empty 7 0 R >> /D null >> >>"},
            {7, "null"},
            {8, stream("q Q", "/Subtype /Form /BBox [0 0 10 10]")}
          ]
        )

      assert {:ok, ^source} = Info.put(source, %{})
      assert {:ok, merged} = Merge.merge([source], pdf_version: target)
      assert {:ok, picked} = Transform.pick_pages(source, [1], pdf_version: target)
      assert {:ok, [split]} = Split.by_page(source, pdf_version: target)

      for output <- [merged, picked, split],
          do: assert({:ok, "ink"} == NativeElixirPdfUtilities.Text.extract(output))

      if target == 2 do
        assert {:ok, upgraded} = Info.put(source, %{}, pdf_version: 2)
        assert {:ok, "ink"} = NativeElixirPdfUtilities.Text.extract(upgraded)
      end

      for key <- ~w(Properties XObject Pattern ExtGState Font) do
        invalid = pdf(["/Resources << /#{key} << /Invalid false >> >>"], version: version)

        assert {:error, {:invalid_pdf_input, %{stage: :resolution}}} =
                 Transform.pick_pages(invalid, [1], pdf_version: target)
      end
    end
  end

  defp stream(data, entries) do
    "<< /Length #{byte_size(data)} #{entries} >>\nstream\n#{data}\nendstream"
  end

  defp pdf(pages, opts \\ []) do
    version = Keyword.get(opts, :version, "2.0")
    catalog = Keyword.get(opts, :catalog, "")
    tree = Keyword.get(opts, :tree, "")

    page_entries =
      pages
      |> Enum.with_index(3)
      |> Enum.map(fn {entries, id} -> {id, "<< /Type /Page /Parent 2 0 R #{entries} >>"} end)

    kids = Enum.map_join(page_entries, " ", fn {id, _} -> "#{id} 0 R" end)

    objects =
      [
        {1, "<< /Type /Catalog /Pages 2 0 R #{catalog} >>"},
        {2,
         "<< /Type /Pages /Count #{length(pages)} /Kids [#{kids}] /MediaBox [0 0 100 100] #{tree} >>"}
      ] ++ page_entries ++ Keyword.get(opts, :objects, [])

    {body, offsets} =
      Enum.reduce(objects, {"%PDF-#{version}\n", %{}}, fn {id, value}, {body, offsets} ->
        {body <> "#{id} 0 obj\n#{value}\nendobj\n", Map.put(offsets, id, byte_size(body))}
      end)

    last = Enum.max(Map.keys(offsets))

    xref =
      Enum.map_join(1..last, fn id ->
        case Map.fetch(offsets, id) do
          {:ok, offset} -> String.pad_leading(Integer.to_string(offset), 10, "0") <> " 00000 n \n"
          :error -> "0000000000 00000 f \n"
        end
      end)

    id = " /ID [<0123456789ABCDEF0123456789ABCDEF> <0123456789ABCDEF0123456789ABCDEF>]"

    body <>
      "xref\n0 #{last + 1}\n0000000000 65535 f \n" <>
      xref <>
      "trailer\n<< /Size #{last + 1} /Root 1 0 R#{id} >>\nstartxref\n#{byte_size(body)}\n%%EOF\n"
  end
end
