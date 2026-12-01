alias NativeElixirPdfUtilities.TestSupport.Paths

defmodule NativeElixirPdfUtilities.Pdf.ReaderCrossReferencesTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.Pdf.Reader

  test "loads compressed Length objects before materializing ordinary streams" do
    stream = "length stored in an object stream"

    assert {:ok, document} = Reader.read(compressed_length_pdf(stream))
    assert document.objects[{3, 0}].stream == stream
    assert Reader.resolve(document, {:ref, {4, 0}}) == {:ok, byte_size(stream)}
    assert Reader.decoded_stream(document, {:ref, {3, 0}}) == {:ok, stream}
  end

  test "treats an unused unknown xref stream entry as null" do
    # Original boundary-audit bytes. Object 5 has xref type 23.
    source = File.read!(Paths.fixture("pdf_reader/unknown-xref-stream-entry.pdf"))
    assert {:ok, document} = Reader.read(source)
    assert document.xref[5] == :unavailable
    refute Map.has_key?(document.objects, {5, 0})
    assert {:ok, nil} = Reader.resolve(document, {:ref, {5, 0}})
  end

  defp compressed_length_pdf(stream) do
    header = "%PDF-1.7\n"

    content_stream =
      "3 0 obj\n<< /Length 4 0 R >>\nstream\n" <> stream <> "\nendstream\nendobj\n"

    catalog = "<< /Type /Catalog /Pages 2 0 R >>"
    pages = "<< /Type /Pages /Kids [] /Count 0 >>"
    length = Integer.to_string(byte_size(stream))
    pages_offset = byte_size(catalog) + 1
    length_offset = pages_offset + byte_size(pages) + 1
    object_stream_header = "1 0 2 #{pages_offset} 4 #{length_offset} "
    object_stream_data = object_stream_header <> catalog <> "\n" <> pages <> "\n" <> length

    length_object = "5 0 obj\n#{byte_size(object_stream_data)}\nendobj\n"

    object_stream =
      "6 0 obj\n<< /Type /ObjStm /N 3 /First #{byte_size(object_stream_header)} " <>
        "/Length 5 0 R >>\nstream\n" <>
        object_stream_data <> "\nendstream\nendobj\n"

    body = header <> content_stream <> length_object <> object_stream
    xref_offset = byte_size(body)

    offsets = %{
      3 => byte_size(header),
      5 => byte_size(header <> content_stream),
      6 => byte_size(header <> content_stream <> length_object),
      7 => xref_offset
    }

    entries =
      for object <- 0..7, into: <<>> do
        case object do
          0 -> <<0, 0::32, 65_535::16>>
          1 -> <<2, 6::32, 0::16>>
          2 -> <<2, 6::32, 1::16>>
          3 -> <<1, Map.fetch!(offsets, 3)::32, 0::16>>
          4 -> <<2, 6::32, 2::16>>
          5 -> <<1, Map.fetch!(offsets, 5)::32, 0::16>>
          6 -> <<1, Map.fetch!(offsets, 6)::32, 0::16>>
          7 -> <<1, Map.fetch!(offsets, 7)::32, 0::16>>
        end
      end

    xref_stream =
      "7 0 obj\n<< /Type /XRef /Size 8 /Root 1 0 R /W [1 4 2] " <>
        "/Length #{byte_size(entries)} >>\nstream\n" <>
        entries <> "\nendstream\nendobj\n"

    body <> xref_stream <> "startxref\n#{xref_offset}\n%%EOF\n"
  end
end

defmodule NativeElixirPdfUtilities.Pdf.ReaderCrossReferencesGlobalStateTest do
  use ExUnit.Case, async: false

  alias NativeElixirPdfUtilities.Limits
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.Validators.PdfValidator

  @fixture_directory Paths.fixture("pdf_reader")

  test "object capacity reports limits across xref encodings and retains exact boundaries" do
    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)

    classic =
      classic_pdf([
        {1, 0, "<< /Type /Catalog /Pages 2 0 R >>"},
        {2, 0, "<< /Type /Pages /Kids [] /Count 0 >>"}
      ])

    for source <- [
          classic.pdf,
          xref_stream_pdf(),
          xref_stream_pdf(index: [0, 2, 2, 2]),
          xref_stream_pdf(indirect_length: true),
          File.read!(Path.join(@fixture_directory, "hybrid-xref.pdf")),
          File.read!(Path.join(@fixture_directory, "object-stream.pdf")),
          File.read!(Path.join(@fixture_directory, "incremental-update.pdf"))
        ] do
      Limits.install(limits)
      assert {:ok, document} = Reader.read(source)
      required = max(map_size(document.xref), document.trailer["Size"] - 1)
      Limits.install(%{limits | max_entries: required})

      assert :ok =
               PdfValidator.validate_object_capacity(
                 map_size(document.xref),
                 document.trailer["Size"]
               )

      for allowance <- Enum.uniq([required - 1, 1]) do
        Limits.install(%{limits | max_entries: allowance})

        for {result, operation, module} <- [
              {Reader.read(source), :read, Reader},
              {NativeElixirPdfUtilities.Info.page_count(source), :page_count,
               NativeElixirPdfUtilities.Info}
            ] do
          assert {:error, {:resource_limit_exceeded, diagnostic}} = result
          assert diagnostic.stage == :limits
          assert diagnostic.reason == :resource_limit_exceeded
          assert diagnostic.operation == operation
          assert diagnostic.module == module
          assert diagnostic.message =~ "max_entries"
        end
      end
    end
  end

  test "sparse xrefs preserve the separate entry-count and allocated-ID limits" do
    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)

    classic =
      classic_pdf([
        {1, 0, "<< /Type /Catalog /Pages 2 0 R >>"},
        {2, 0, "<< /Type /Pages /Kids [] /Count 0 >>"}
      ])

    sparse =
      classic.pdf
      |> String.replace("trailer\n", "9 1\n" <> classic_entry(0, 0, "f") <> "trailer\n")
      |> String.replace("/Size 3", "/Size 10")

    assert {:ok, document} = Reader.read(sparse)
    Limits.install(%{limits | max_entries: 9})

    assert :ok =
             PdfValidator.validate_object_capacity(
               map_size(document.xref),
               document.trailer["Size"]
             )

    assert map_size(document.xref) == 4
    assert document.xref[9] == {:free, 0, 0}
    Limits.install(%{limits | max_entries: 8})

    assert {:error, {:resource_limit_exceeded, diagnostic}} =
             PdfValidator.validate_object_capacity(
               map_size(document.xref),
               document.trailer["Size"]
             )

    assert diagnostic.message == "PDF object IDs exceed max_entries"

    Limits.install(%{limits | max_entries: 3})

    for source <- [
          String.replace(classic.pdf, "xref\n0 3", "xref\n0 0\n0 3", global: false),
          xref_stream_pdf(index: [0, 0, 0, 3])
        ] do
      Limits.install(limits)
      assert {:ok, document} = Reader.read(source)
      assert map_size(document.xref) == 3
      Limits.install(%{limits | max_entries: 3})
      assert :ok = PdfValidator.validate_object_capacity(3, document.trailer["Size"])
    end

    for source <- [
          String.replace(
            classic.pdf,
            "trailer\n",
            "3 1\n" <> classic_entry(0, 0, "f") <> "trailer\n"
          )
          |> String.replace("/Size 3", "/Size 4"),
          xref_stream_pdf(index: [0, 2, 2, 2])
        ] do
      Limits.install(limits)
      assert {:ok, document} = Reader.read(source)
      Limits.install(%{limits | max_entries: 3})

      assert {:error, {:resource_limit_exceeded, diagnostic}} =
               PdfValidator.validate_object_capacity(
                 map_size(document.xref),
                 document.trailer["Size"]
               )

      assert diagnostic.message == "PDF object count including object zero exceeds max_entries"
    end
  end

  test "malformed xrefs remain input errors within the object allowance" do
    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)
    Limits.install(%{limits | max_entries: 1_000})

    classic =
      classic_pdf([
        {1, 0, "<< /Type /Catalog /Pages 2 0 R >>"},
        {2, 0, "<< /Type /Pages /Kids [] /Count 0 >>"}
      ])

    for source <- [
          String.replace(classic.pdf, "xref\n0 3", "xref\n-1 3", global: false),
          String.replace(classic.pdf, "xref\n0 3", "xref\n0 -1", global: false),
          String.replace(
            classic.pdf,
            "trailer\n",
            "0 1\n" <> classic_entry(0, 65_535, "f") <> "trailer\n"
          ),
          xref_stream_pdf(index: [0, 2, 1, 2]),
          xref_stream_pdf(index: [0, 5]),
          xref_stream_pdf(index: [0]),
          xref_stream_pdf(widths: [0, 0, 0]),
          xref_stream_pdf() |> String.replace("/Size 4", "/Size 0"),
          xref_stream_pdf() |> String.replace("/Size 4", "/Size /Invalid")
        ] do
      assert {:error, {:invalid_pdf_input, diagnostic}} = Reader.read(source)
      assert diagnostic.reason == :invalid_pdf_input
      assert diagnostic.stage == :xref
      assert diagnostic.operation == :read
      assert diagnostic.module == Reader
    end
  end

  test "revision admission preserves exact limits and diagnoses cycles before exhaustion" do
    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)

    base =
      classic_pdf([
        {1, 0, "<< /Type /Catalog /Pages 2 0 R >>"},
        {2, 0, "<< /Type /Pages /Kids [] /Count 0 >>"}
      ])

    updated = append_free_revision(base.pdf, base.xref, 3, 1, "/Root 1 0 R")

    cycle =
      String.replace(base.pdf, "/Root 1 0 R", "/Root 1 0 R /Prev #{base.xref}", global: false)

    assert {:ok, %{xref_revisions: 1}} = Reader.read(base.pdf)
    assert {:ok, %{xref_revisions: 2}} = Reader.read(updated)
    assert {:error, {:invalid_pdf_input, cycle_diagnostic}} = Reader.read(cycle)
    assert cycle_diagnostic.message == "xref revision chain contains a cycle"
    Limits.install(%{limits | max_entries: 1})
    opts = [operation: :read, module: Reader]
    assert :ok = PdfValidator.validate_xref_revision(base.xref, %{}, 0, opts)

    assert {:error, {:resource_limit_exceeded, diagnostic}} =
             PdfValidator.validate_xref_revision(base.xref, %{}, 1, opts)

    assert diagnostic.stage == :limits
    assert diagnostic.message == "2 xref revisions exceed max_entries (1)"

    assert {:error, {:invalid_pdf_input, diagnostic}} =
             PdfValidator.validate_xref_revision(base.xref, %{base.xref => true}, 1, opts)

    assert diagnostic.stage == :xref
    assert diagnostic.message == "xref revision chain contains a cycle"
    Limits.install(%{limits | max_entries: 2})
    assert :ok = PdfValidator.validate_xref_revision(base.xref, %{}, 1, opts)
  end

  test "incremental metadata, no-op writes and hybrid xrefs share the reader's revision depth" do
    alias NativeElixirPdfUtilities.Info

    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)
    depth = 8

    for name <- ["classic-xref.pdf", "hybrid-xref.pdf"] do
      Limits.install(%{limits | max_depth: depth})
      source = File.read!(Path.join(@fixture_directory, name))
      assert {:ok, %{xref_revisions: 1}} = Reader.read(source)

      pdf =
        Enum.reduce(2..depth, source, fn revision, current ->
          assert {:ok, updated} = Info.put(current, title: Integer.to_string(revision))
          updated
        end)

      assert {:ok, %{xref_revisions: ^depth}} = Reader.read(pdf)
      assert {:ok, %{title: "8"}} = Info.get(pdf)
      assert {:ok, ^pdf} = Info.put(pdf, [])

      assert {:error, {:resource_limit_exceeded, %{stage: :incremental_write, message: write}}} =
               Info.put(pdf, title: "Next")

      assert write == "9 xref revisions exceed max_depth (8)"
      Limits.install(%{limits | max_depth: depth - 1})

      assert {:error, {:resource_limit_exceeded, %{stage: :limits, message: read}}} =
               Reader.read(pdf)

      assert read == "8 xref revisions exceed max_depth (7)"
    end
  end

  test "selects active generations and removes objects freed by later revisions" do
    generated =
      classic_pdf(
        [
          {1, 2, "<< /Type /Catalog /Pages 2 4 R >>"},
          {2, 4, "<< /Type /Pages /Kids [] /Count 0 >>"},
          {3, 7, "(active generation)"}
        ],
        "/Root 1 2 R"
      )

    assert {:ok, document} = Reader.read(generated.pdf)
    assert Map.has_key?(document.objects, {1, 2})
    assert Map.has_key?(document.objects, {2, 4})
    assert Reader.resolve(document, {:ref, {3, 7}}) == {:ok, {:string, "active generation"}}
    refute Map.has_key?(document.objects, {3, 0})

    freed = append_free_revision(generated.pdf, generated.xref, 3, 8, "/Root 1 2 R")
    assert {:ok, document} = Reader.read(freed)
    assert document.xref[3] == {:free, 0, 8}
    refute Map.has_key?(document.objects, {3, 7})
    assert_error(Reader.resolve(document, {:ref, {3, 7}}), :invalid_pdf_input, :resolution)
  end

  test "an unknown xref entry shadows an object from a previous revision" do
    base =
      classic_pdf([
        {1, 0, "<< /Type /Catalog /Pages 2 0 R >>"},
        {2, 0, "<< /Type /Pages /Kids [] /Count 0 >>"},
        {3, 0, "(older object)"}
      ])

    assert {:ok, old} = Reader.read(base.pdf)
    assert {:ok, {:string, "older object"}} = Reader.resolve(old, {:ref, {3, 0}})
    offset = byte_size(base.pdf)

    updated =
      base.pdf <>
        "4 0 obj\n<< /Type /XRef /Size 5 /Index [3 2] /W [1 4 2] " <>
        "/Root 1 0 R /Prev #{base.xref} /Length 14 >>\nstream\n" <>
        <<23, 0::32, 0::16, 1, offset::32, 0::16>> <>
        "\nendstream\nendobj\nstartxref\n#{offset}\n%%EOF\n"

    assert {:ok, document} = Reader.read(updated)
    assert document.xref[3] == :unavailable
    refute Map.has_key?(document.objects, {3, 0})
    assert {:ok, nil} = Reader.resolve(document, {:ref, {3, 0}})

    # A known row with an out-of-bounds offset still produces a diagnostic.
    assert {:error, {:invalid_pdf_input, %{stage: :xref}}} =
             Reader.read(
               :binary.replace(updated, <<23, 0::32, 0::16>>, <<1, 999_999::32, 0::16>>)
             )

    # A catalog required to be a dictionary cannot resolve to an unknown row.
    assert {:error, {:invalid_pdf_input, %{stage: :resolution}}} =
             Reader.read(:binary.replace(updated, "/Root 1 0 R", "/Root 3 0 R", [:global]))
  end

  test "does not scan inactive indirect-length streams past a live object's endobj" do
    generated =
      classic_pdf([
        {1, 0, "<< /Type /Catalog /Pages 3 0 R >>"},
        {2, 0, "<< /Length 5 0 R >>\nstream\nold\nendstream"},
        {3, 0, "<< /Type /Pages /Kids [4 0 R] /Count 1 >>"},
        {4, 0, "<< /Type /Page /Parent 3 0 R /MediaBox [0 0 100 100] >>"},
        {5, 0, "3"}
      ])

    freed =
      generated.pdf
      |> String.replace(
        classic_entry(0, 65_535, "f"),
        classic_entry(2, 65_535, "f"),
        global: false
      )
      |> String.replace(
        classic_entry(generated.offsets[2], 0, "n"),
        classic_entry(0, 1, "f"),
        global: false
      )

    replacement = "2 0 obj\n(replacement)\nendobj\n"
    replacement_offset = byte_size(generated.pdf)
    xref = replacement_offset + byte_size(replacement)

    superseded =
      generated.pdf <>
        replacement <>
        "xref\n2 1\n" <>
        classic_entry(replacement_offset, 0, "n") <>
        "trailer\n<< /Size 6 /Root 1 0 R /Prev #{generated.xref} >>\n" <>
        "startxref\n#{xref}\n%%EOF\n"

    assert {:ok, freed_document} = Reader.read(freed)
    assert freed_document.xref[2] == {:free, 0, 1}
    assert length(freed_document.pages) == 1

    assert {:ok, superseded_document} = Reader.read(superseded)
    assert superseded_document.xref[2] == {:uncompressed, replacement_offset, 0}
    assert length(superseded_document.pages) == 1
  end

  test "rejects malformed classic xref sections and revision pointers" do
    valid =
      classic_pdf([
        {1, 0, "<< /Type /Catalog /Pages 2 0 R >>"},
        {2, 0, "<< /Type /Pages /Kids [] /Count 0 >>"}
      ])

    malformed_cases = [
      String.replace(valid.pdf, "xref\n0 3", "xref\ninvalid", global: false),
      String.replace(valid.pdf, "0000000000 65535 f", "not-an-xref-record ", global: false),
      String.replace(valid.pdf, "0000000000 65535 f", "0000009999 65535 f", global: false),
      String.replace(valid.pdf, "trailer\n<<", "0 1\n0000000000 65535 f \ntrailer\n<<",
        global: false
      ),
      String.replace(valid.pdf, "/Root 1 0 R", "/Root 1 0 R /Prev /bad", global: false),
      String.replace(valid.pdf, "/Root 1 0 R", "/Root 1 0 R /XRefStm /bad", global: false)
    ]

    for malformed <- malformed_cases do
      assert_error(Reader.read(malformed), :invalid_pdf_input, :xref)
    end

    malformed_trailer =
      String.replace(valid.pdf, "trailer\n<<", "trailer\n42", global: false)

    assert_error(Reader.read(malformed_trailer), :invalid_pdf_input, :trailer)

    cyclic =
      valid.pdf
      |> String.replace("/Root 1 0 R", "/Root 1 0 R /Prev #{valid.xref}", global: false)

    assert_error(Reader.read(cyclic), :invalid_pdf_input, :xref)
  end

  test "requires object zero to be a free classic xref entry" do
    in_use_zero =
      classic_pdf([
        {0, 0, "(reserved object)"},
        {1, 0, "<< /Type /Catalog /Pages 2 0 R >>"},
        {2, 0, "<< /Type /Pages /Kids [] /Count 0 >>"}
      ])

    assert {:error,
            {:invalid_pdf_input,
             %{
               stage: :xref,
               message: "xref object 0 must be a free entry with generation 65535"
             }}} = Reader.read(in_use_zero.pdf)

    valid =
      classic_pdf([
        {1, 0, "<< /Type /Catalog /Pages 2 0 R >>"},
        {2, 0, "<< /Type /Pages /Kids [] /Count 0 >>"}
      ])

    missing_zero =
      String.replace(
        valid.pdf,
        "xref\n0 3\n" <> classic_entry(0, 65_535, "f"),
        "xref\n1 2\n",
        global: false
      )

    assert_error(Reader.read(missing_zero), :invalid_pdf_input, :xref)
  end

  test "parses xref stream widths and Index ranges and rejects invalid records" do
    assert {:ok, document} = Reader.read(xref_stream_pdf())
    assert document.xref[0] == {:free, 0, 65_535}
    assert match?({:uncompressed, _, 0}, document.xref[3])

    assert {:ok, indirect_length_document} =
             Reader.read(xref_stream_pdf(indirect_length: true))

    assert indirect_length_document.xref[4] |> elem(0) == :uncompressed

    malformed = [
      xref_stream_pdf(widths: [0, 4, 2], index: [1, 3]),
      xref_stream_pdf(object_zero_type: 1),
      xref_stream_pdf(widths: [1, 4]),
      xref_stream_pdf(widths: [0, 0, 0]),
      xref_stream_pdf(index: [0, 2, 1, 2]),
      xref_stream_pdf(index: [0, 5]),
      xref_stream_pdf(index: [0]),
      xref_stream_pdf(widths: [1, 4, 3], generation: 65_536),
      xref_stream_pdf(data_suffix: <<0>>),
      xref_stream_pdf(type: "NotXRef")
    ]

    for pdf <- malformed do
      assert {:error, {_reason, diagnostic}} = Reader.read(pdf)
      assert diagnostic.stage in [:xref, :object]
    end
  end

  test "xref stream Index capacity includes object zero before allocating its ranges" do
    original = Limits.effective()
    on_exit(fn -> Limits.install(original) end)
    pdf = xref_stream_pdf(index: [0, 65]) |> String.replace("/Size 4", "/Size 65")
    Limits.install(%{original | max_entries: 64})

    assert {:error, {:resource_limit_exceeded, diagnostic}} = Reader.probe(pdf)
    assert diagnostic.message =~ "object count including object zero"
    assert diagnostic.operation == :read and diagnostic.module == Reader
  end

  test "indirect stream Length chains retain their reference-depth diagnostic" do
    original = Limits.effective()
    on_exit(fn -> Limits.install(original) end)

    pdf =
      classic_pdf([
        {1, 0, "<< /Type /Catalog /Pages 2 0 R >>"},
        {2, 0, "<< /Type /Pages /Kids [] /Count 0 >>"},
        {3, 0, "<< /Length 4 0 R >>\nstream\nx\nendstream"},
        {4, 0, "5 0 R"},
        {5, 0, "6 0 R"},
        {6, 0, "7 0 R"},
        {7, 0, "8 0 R"},
        {8, 0, "1"}
      ])

    Limits.install(%{original | max_depth: 3})

    assert {:error, {:resource_limit_exceeded, diagnostic}} = Reader.read(pdf.pdf)
    assert diagnostic.message =~ "indirect reference chain depth"
    assert diagnostic.operation == :read and diagnostic.module == Reader
  end

  test "stops parsing an xref stream object at endobj" do
    padding = "%" <> :binary.copy("x", 2_000_000) <> "\n"
    pdf = xref_stream_pdf(candidate_suffix: padding)

    {result, reductions} = measured_reductions(fn -> Reader.probe(pdf) end)

    assert {:ok, _probe} = result
    assert reductions < 500_000
  end

  test "expands fragmented xref stream Index ranges in linear work" do
    pdf = fragmented_xref_stream_pdf(40_000)

    {result, reductions} = measured_reductions(fn -> Reader.probe(pdf) end)

    assert {:ok, probe} = result
    assert map_size(probe.xref) == 40_000
    assert probe.xref[0] == {:free, 0, 65_535}
    assert probe.xref[39_999] == {:free, 39_999, 0}
    # Aggregate budget checks add fixed work per token. Compare growth as well as
    # a ceiling so coverage instrumentation on either runtime cannot hide quadratic work.
    smaller_pdf = fragmented_xref_stream_pdf(20_000)
    {{:ok, _}, smaller_reductions} = measured_reductions(fn -> Reader.probe(smaller_pdf) end)
    assert reductions < smaller_reductions * 2.5
    assert reductions < 35_000_000
  end

  test "candidate recovery cannot swallow budget failures or refund failed attempts" do
    alias NativeElixirPdfUtilities.Limits
    original = Limits.effective()
    on_exit(fn -> Limits.install(original) end)

    Limits.install(%{original | max_numeric_token_bytes: 10})

    for pdf <- [
          xref_stream_pdf(indirect_length: true, length_source: "11111111111"),
          xref_stream_pdf(indirect_length: true, widths: [1, 11, 2])
        ] do
      assert {:error, {:resource_limit_exceeded, diagnostic}} = Reader.read(pdf)
      assert diagnostic.stage == :limits
    end

    pdf = xref_stream_pdf(indirect_length: true, candidate_prefix: "4 0 obj\n35\nendobj\n")
    Limits.install(%{original | max_decoded_bytes: 70})
    assert {:ok, _} = Reader.read(pdf)
    Limits.install(%{original | max_decoded_bytes: 69})
    assert {:error, {:resource_limit_exceeded, diagnostic}} = Reader.read(pdf)
    assert diagnostic.stage == :limits
  end

  test "rejects unsafe indirect xref stream Length objects" do
    malformed = [
      xref_stream_pdf(indirect_length: true, length_source: "/bad"),
      xref_stream_pdf(indirect_length: true, length_source: "1"),
      xref_stream_pdf(indirect_length: true, data_suffix: <<0>>)
    ]

    for pdf <- malformed do
      assert {:error, {:invalid_pdf_input, diagnostic}} = Reader.read(pdf)
      assert diagnostic.stage == :xref
      assert diagnostic.message =~ "Length reference cannot be resolved safely"
    end

    assert {:error, {:invalid_pdf_input, unconfirmed_diagnostic}} =
             Reader.read(xref_stream_pdf(indirect_length: true, length_xref_offset: 0))

    assert unconfirmed_diagnostic.stage == :object

    assert {:ok, _document} =
             Reader.read(xref_stream_pdf(indirect_length: true, candidate_suffix: "\n4 0 obj\n"))

    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)
    Limits.install(%{limits | max_entries: 1_000})
    repeated_candidates = :binary.copy("4 0 obj\n35\nendobj\n", 1_001)

    assert {:error, {:resource_limit_exceeded, limit_diagnostic}} =
             Reader.read(
               xref_stream_pdf(indirect_length: true, candidate_prefix: repeated_candidates)
             )

    assert limit_diagnostic.stage == :limits
    assert limit_diagnostic.message =~ "max_entries"

    Limits.install(limits)

    missing_endobj =
      xref_stream_pdf()
      |> String.replace("\nendstream\nendobj\nstartxref", "\nendstream\nstartxref")

    assert_error(Reader.read(missing_endobj), :invalid_pdf_input, :object)
  end

  test "validates xref offsets against object headers and boundaries" do
    generated =
      classic_pdf([
        {1, 0, "<< /Type /Catalog /Pages 2 0 R >>"},
        {2, 0, "<< /Type /Pages /Kids [] /Count 0 >>"}
      ])

    wrong_object =
      String.replace(
        generated.pdf,
        classic_entry(generated.offsets[2], 0, "n"),
        classic_entry(0, 0, "f"),
        global: false
      )
      |> String.replace(
        classic_entry(generated.offsets[1], 0, "n"),
        classic_entry(generated.offsets[2], 0, "n"),
        global: false
      )

    assert_error(Reader.read(wrong_object), :invalid_pdf_input, :xref)

    duplicate_offsets =
      String.replace(
        generated.pdf,
        classic_entry(generated.offsets[2], 0, "n"),
        classic_entry(generated.offsets[1], 0, "n"),
        global: false
      )

    assert_error(Reader.read(duplicate_offsets), :invalid_pdf_input, :xref)

    non_object =
      String.replace(
        generated.pdf,
        classic_entry(generated.offsets[1], 0, "n"),
        classic_entry(0, 0, "n"),
        global: false
      )

    assert_error(Reader.read(non_object), :invalid_pdf_input, :object)
  end

  test "accepts xref offsets that point to whitespace before an object" do
    generated =
      classic_pdf([
        {1, 0, "<< /Type /Catalog /Pages 2 0 R >>"},
        {2, 0, "<< /Type /Pages /Kids [] /Count 0 >>"}
      ])

    whitespace = <<0, 9, 10, 12, 13, 32>>
    first_offset = generated.offsets[1]

    pdf =
      binary_part(generated.pdf, 0, first_offset) <>
        whitespace <>
        binary_part(generated.pdf, first_offset, byte_size(generated.pdf) - first_offset)

    shifted_second_offset = generated.offsets[2] + byte_size(whitespace)
    shifted_xref = generated.xref + byte_size(whitespace)

    pdf =
      pdf
      |> String.replace(
        classic_entry(generated.offsets[2], 0, "n"),
        classic_entry(shifted_second_offset, 0, "n"),
        global: false
      )
      |> String.replace(
        "startxref\n#{generated.xref}",
        "startxref\n#{shifted_xref}",
        global: false
      )

    assert {:ok, document} = Reader.read(pdf)
    assert document.objects[{1, 0}].offset == first_offset
  end

  test "validates object-stream containers and compressed entry indexes" do
    fixture = File.read!(Path.join(@fixture_directory, "object-stream.pdf"))

    assert_error(
      fixture |> String.replace("/N 4", "/N 5", global: false) |> Reader.read(),
      :invalid_pdf_input,
      :object_stream
    )

    assert_error(
      fixture |> String.replace("/ObjStm", "/BadStm", global: false) |> Reader.read(),
      :invalid_pdf_input,
      :object_stream
    )

    hybrid = File.read!(Path.join(@fixture_directory, "hybrid-xref.pdf"))

    no_direct_container =
      String.replace(hybrid, "0000000121 00000 n", "0000000000 00000 f", global: false)

    assert_error(Reader.read(no_direct_container), :invalid_pdf_input, :object_stream)

    mismatched_index =
      :binary.replace(
        hybrid,
        <<2, 6::32, 0::16, 2, 6::32, 1::16>>,
        <<2, 6::32, 3::16, 2, 6::32, 1::16>>
      )

    assert_error(Reader.read(mismatched_index), :invalid_pdf_input, :object_stream)

    catalog = "<< /Type /Catalog /Pages 2 0 R >>"
    pages = "<< /Type /Pages /Kids [] /Count 0 >>"
    header = "1 0 2 #{byte_size(catalog) + 1} "

    malformed_value = object_stream_pdf(header <> catalog <> "\ninvalid", byte_size(header))
    assert_error(Reader.read(malformed_value), :invalid_pdf_input, :object_stream)

    descending_offsets = object_stream_pdf("1 10 2 0 " <> catalog <> "\n" <> pages, 9)
    assert_error(Reader.read(descending_offsets), :invalid_pdf_input, :object_stream)

    duplicate_objects =
      object_stream_pdf(
        "1 0 1 #{byte_size(catalog) + 1} " <> catalog <> "\n" <> pages,
        byte_size(header)
      )

    assert_error(Reader.read(duplicate_objects), :invalid_pdf_input, :object_stream)

    malformed_header =
      object_stream_pdf(
        "1 0 X 2 #{byte_size(catalog) + 1} " <> catalog <> "\n" <> pages,
        byte_size(header) + 2
      )

    assert_error(Reader.read(malformed_header), :invalid_pdf_input, :object_stream)

    depth = Limits.get(:max_depth)
    nested = String.duplicate("[", depth) <> "0" <> String.duplicate("]", depth)
    nested_catalog = "<< /Type /Catalog /Pages 2 0 R /Deep #{nested} >>"
    nested_header = "1 0 2 #{byte_size(nested_catalog) + 1} "

    assert {:error, {:resource_limit_exceeded, nested_diagnostic}} =
             Reader.read(
               object_stream_pdf(
                 nested_header <> nested_catalog <> "\n" <> pages,
                 byte_size(nested_header)
               )
             )

    assert nested_diagnostic.stage == :limits

    assert nested_diagnostic.message =~
             "PDF value nesting depth exceeds max_depth (#{depth}-level limit)"
  end

  test "preserves tokenizer failures in decoded compressed objects" do
    catalog = "<< /Type /Catalog /Pages 2 0 R >>"
    header = "1 0 2 #{byte_size(catalog) + 1} "
    input = object_stream_pdf(header <> catalog <> "\n<GG>", byte_size(header))

    assert {:error, {:invalid_pdf_input, diagnostic}} = Reader.read(input)
    assert diagnostic.stage == :object_stream
    assert diagnostic.reason == :invalid_pdf_input
    assert diagnostic.module == Reader
    assert diagnostic.operation == :read
    assert diagnostic.line == 1
    assert diagnostic.column == 2
    assert diagnostic.message =~ "non-hexadecimal"
    assert diagnostic.message =~ "tokenizer input byte 1"
  end

  test "limits object-stream entries before scanning the decoded header" do
    excessive_entries = object_stream_pdf("", 0, Limits.get(:max_entries) + 1)

    assert {:error, {:resource_limit_exceeded, diagnostic}} = Reader.read(excessive_entries)
    assert diagnostic.stage == :limits
    assert diagnostic.reason == :resource_limit_exceeded

    assert diagnostic.message ==
             "PDF object stream entry count exceeds the limit; object 6 0"
  end

  test "rejects malformed parser fallbacks, bounds, and resource limits" do
    assert_error(Reader.read(:binary.copy("x", 50_000_001)), :resource_limit_exceeded, :limits)

    generated =
      classic_pdf([
        {1, 0, "<< /Type /Catalog /Pages 2 0 R >>"},
        {2, 0, "<< /Type /Pages /Kids [42] /Count 1 >>"}
      ])

    assert_error(Reader.read(generated.pdf), :invalid_pdf_input, :page_tree)

    malformed_size = String.replace(generated.pdf, "/Size 3", "/Size 0", global: false)
    assert_error(Reader.read(malformed_size), :invalid_pdf_input, :xref)

    outside_previous =
      String.replace(generated.pdf, "/Root 1 0 R", "/Root 1 0 R /Prev 999999", global: false)

    assert_error(Reader.read(outside_previous), :invalid_pdf_input, :xref)

    xref_prefix = byte_size("%PDF-1.7\n")
    malformed_xref = "%PDF-1.7\nxrefgarbage\nstartxref\n#{xref_prefix}\n%%EOF\n"
    assert_error(Reader.read(malformed_xref), :invalid_pdf_input, :xref)

    body_pointer =
      String.replace(generated.pdf, ~r/startxref\n\d+/, "startxref\n1", global: false)

    assert_error(Reader.read(body_pointer), :invalid_pdf_input, :xref)

    missing_page =
      classic_pdf([
        {1, 0, "<< /Type /Catalog /Pages 2 0 R >>"},
        {2, 0, "<< /Type /Pages /Kids [3 0 R] /Count 1 >>"}
      ])

    assert_error(Reader.read(missing_page.pdf), :invalid_pdf_input, :resolution)

    free_entry = classic_entry(0, 0, "f")
    xref = byte_size("%PDF-1.7\n")

    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)
    Limits.install(%{limits | max_entries: 100_000})

    too_many_objects =
      "%PDF-1.7\n" <>
        "xref\n0 100001\n" <>
        :binary.copy(free_entry, 100_001) <>
        "trailer\n<< /Size 100001 /Root 1 0 R >>\nstartxref\n#{xref}\n%%EOF\n"

    assert_error(Reader.read(too_many_objects), :resource_limit_exceeded, :limits)
  end

  test "limits incremental revision work" do
    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)
    Limits.install(%{limits | max_entries: 1_000})

    generated =
      classic_pdf([
        {1, 0, "<< /Type /Catalog /Pages 2 0 R >>"},
        {2, 0, "<< /Type /Pages /Kids [] /Count 0 >>"}
      ])

    {pdf, _xref} =
      Enum.reduce(1..1_000, {generated.pdf, generated.xref}, fn _revision, {pdf, previous_xref} ->
        xref = byte_size(pdf)

        revision =
          "xref\n0 1\n" <>
            classic_entry(0, 65_535, "f") <>
            "trailer\n<< /Size 3 /Root 1 0 R /Prev #{previous_xref} >>\n" <>
            "startxref\n#{xref}\n%%EOF\n"

        {pdf <> revision, xref}
      end)

    assert_error(Reader.read(pdf), :resource_limit_exceeded, :limits)
  end

  test "parses classic xref revisions without retokenizing later revisions" do
    generated =
      classic_pdf([
        {1, 0, "<< /Type /Catalog /Pages 2 0 R >>"},
        {2, 0, "<< /Type /Pages /Kids [] /Count 0 >>"}
      ])

    {pdf, _xref} =
      Enum.reduce(1..200, {generated.pdf, generated.xref}, fn revision, {pdf, previous_xref} ->
        padding = "%" <> :binary.copy("x", 5_000) <> "\n"
        xref = byte_size(pdf) + byte_size(padding)

        update =
          padding <>
            "xref\n0 1\n" <>
            classic_entry(0, 65_535, "f") <>
            "trailer\n" <>
            "<< /Size 3 /Root 1 0 R /Prev #{previous_xref} " <>
            "/Audit << /Revision #{revision} >> >>\n" <>
            "startxref\n#{xref}\n%%EOF\n"

        {pdf <> update, xref}
      end)

    {result, reductions} = measured_reductions(fn -> Reader.probe(pdf) end)

    assert {:ok, _probe} = result
    assert reductions < 1_000_000
  end

  test "limits the number of resolved pages" do
    assert_error(Reader.read(large_page_pdf(10_001)), :resource_limit_exceeded, :limits)
  end

  defp classic_pdf(objects, trailer \\ "/Root 1 0 R") do
    header = "%PDF-1.7\n"

    {body, offsets} =
      Enum.reduce(objects, {header, %{}}, fn {object, generation, value}, {body, offsets} ->
        rendered = "#{object} #{generation} obj\n#{value}\nendobj\n"
        {body <> rendered, Map.put(offsets, object, {byte_size(body), generation})}
      end)

    maximum = offsets |> Map.keys() |> Enum.max()
    xref = byte_size(body)

    entries =
      for object <- 0..maximum do
        case Map.get(offsets, object) do
          nil -> classic_entry(0, if(object == 0, do: 65_535, else: 0), "f")
          {offset, generation} -> classic_entry(offset, generation, "n")
        end
      end

    pdf =
      body <>
        "xref\n0 #{maximum + 1}\n" <>
        Enum.join(entries) <>
        "trailer\n<< /Size #{maximum + 1} #{trailer} >>\n" <>
        "startxref\n#{xref}\n%%EOF\n"

    %{pdf: pdf, xref: xref, offsets: Map.new(offsets, fn {key, {offset, _}} -> {key, offset} end)}
  end

  defp append_free_revision(pdf, previous_xref, object, generation, trailer) do
    xref = byte_size(pdf)

    pdf <>
      "xref\n#{object} 1\n" <>
      classic_entry(0, generation, "f") <>
      "trailer\n<< /Size #{object + 1} #{trailer} /Prev #{previous_xref} >>\n" <>
      "startxref\n#{xref}\n%%EOF\n"
  end

  defp xref_stream_pdf(options \\ []) do
    header = "%PDF-1.7\n"
    candidate_prefix = Keyword.get(options, :candidate_prefix, "")
    header = header <> candidate_prefix
    object1 = "1 0 obj\n<< /Type /Catalog /Pages 2 0 R >>\nendobj\n"
    object2 = "2 0 obj\n<< /Type /Pages /Kids [] /Count 0 >>\nendobj\n"
    widths = Keyword.get(options, :widths, [1, 4, 2])
    indirect_length? = Keyword.get(options, :indirect_length, false)
    size = if indirect_length?, do: 5, else: 4
    index = Keyword.get(options, :index, [0, size])
    entry_type = Keyword.get(options, :entry_type, 1)
    data_suffix = Keyword.get(options, :data_suffix, <<>>)

    objects =
      index
      |> Enum.chunk_every(2)
      |> Enum.flat_map(fn
        [first, count] when is_integer(first) and is_integer(count) and count > 0 ->
          Enum.to_list(first..(first + count - 1))

        _ ->
          []
      end)

    row_width = Enum.sum(widths)
    declared_length = length(objects) * row_width + byte_size(data_suffix)

    length_object =
      case indirect_length? do
        true ->
          source = Keyword.get(options, :length_source, Integer.to_string(declared_length))
          "4 0 obj\n#{source}\nendobj\n"

        false ->
          ""
      end

    base = header <> object1 <> object2
    body = base <> length_object

    offsets = %{
      1 => byte_size(header),
      2 => byte_size(header <> object1),
      3 => byte_size(body),
      4 => byte_size(base)
    }

    data =
      Enum.reduce(objects, <<>>, fn object, data ->
        type =
          if object == 0,
            do: Keyword.get(options, :object_zero_type, 0),
            else: entry_type

        offset =
          case object do
            0 -> Keyword.get(options, :object_zero_offset, 0)
            4 -> Keyword.get(options, :length_xref_offset, Map.get(offsets, object, 0))
            _ -> Map.get(offsets, object, 0)
          end

        generation =
          if object == 0,
            do: Keyword.get(options, :object_zero_generation, 65_535),
            else: Keyword.get(options, :generation, 0)

        data <>
          unsigned(type, Enum.at(widths, 0, 0)) <>
          unsigned(offset, Enum.at(widths, 1, 0)) <>
          unsigned(generation, Enum.at(widths, 2, 0))
      end) <> data_suffix

    type = Keyword.get(options, :type, "XRef")
    index_text = Enum.map_join(index, " ", &to_string/1)
    widths_text = Enum.map_join(widths, " ", &to_string/1)

    dictionary =
      "<< /Type /#{type} /Size #{size} /Root 1 0 R /W [#{widths_text}] " <>
        "/Index [#{index_text}] /Length " <>
        if(indirect_length?, do: "4 0 R >>", else: "#{byte_size(data)} >>")

    xref_object = "3 0 obj\n#{dictionary}\nstream\n" <> data <> "\nendstream\nendobj\n"
    candidate_suffix = Keyword.get(options, :candidate_suffix, "")
    body <> xref_object <> candidate_suffix <> "startxref\n#{offsets[3]}\n%%EOF\n"
  end

  defp fragmented_xref_stream_pdf(count) do
    header = "%PDF-1.7\n"
    xref_offset = byte_size(header)
    index = Enum.map_join(0..(count - 1), " ", &"#{&1} 1")

    data =
      for object <- 0..(count - 1), into: <<>> do
        generation = if object == 0, do: 65_535, else: 0
        <<0, object::unsigned-big-integer-size(24), generation::unsigned-big-integer-size(16)>>
      end

    xref_object =
      "#{count} 0 obj\n" <>
        "<< /Type /XRef /Size #{count} /Root 1 0 R /W [1 3 2] " <>
        "/Index [#{index}] /Length #{byte_size(data)} >>\n" <>
        "stream\n" <> data <> "\nendstream\nendobj\n"

    header <> xref_object <> "startxref\n#{xref_offset}\n%%EOF\n"
  end

  defp large_page_pdf(page_count) do
    kids = Enum.map_join(3..(page_count + 2), " ", &"#{&1} 0 R")

    objects =
      [
        {1, "<< /Type /Catalog /Pages 2 0 R >>"},
        {2, "<< /Type /Pages /Kids [#{kids}] /Count #{page_count} >>"}
      ] ++
        Enum.map(3..(page_count + 2), fn object ->
          {object, "<< /Type /Page /Parent 2 0 R >>"}
        end)

    header = "%PDF-1.7\n"

    {pieces, offsets, _position} =
      Enum.reduce(objects, {[], %{}, byte_size(header)}, fn {object, value},
                                                            {pieces, offsets, position} ->
        rendered = "#{object} 0 obj\n#{value}\nendobj\n"

        {[rendered | pieces], Map.put(offsets, object, position), position + byte_size(rendered)}
      end)

    body = IO.iodata_to_binary([header, Enum.reverse(pieces)])
    xref = byte_size(body)
    maximum = page_count + 2

    entries =
      [classic_entry(0, 65_535, "f")] ++
        Enum.map(1..maximum, &classic_entry(Map.fetch!(offsets, &1), 0, "n"))

    body <>
      "xref\n0 #{maximum + 1}\n" <>
      IO.iodata_to_binary(entries) <>
      "trailer\n<< /Size #{maximum + 1} /Root 1 0 R >>\n" <>
      "startxref\n#{xref}\n%%EOF\n"
  end

  defp object_stream_pdf(data, first, count \\ 2) do
    header = "%PDF-1.7\n"

    object_stream =
      "6 0 obj\n<< /Type /ObjStm /N #{count} /First #{first} /Length #{byte_size(data)} >>\n" <>
        "stream\n" <> data <> "\nendstream\nendobj\n"

    body = header <> object_stream
    xref_offset = byte_size(body)
    offsets = %{6 => byte_size(header), 7 => xref_offset}

    entries =
      for object <- 0..7, into: <<>> do
        case object do
          0 -> <<0, 0::32, 65_535::16>>
          1 -> <<2, 6::32, 0::16>>
          2 -> <<2, 6::32, 1::16>>
          object when object in 3..5 -> <<0, 0::32, 0::16>>
          object -> <<1, Map.fetch!(offsets, object)::32, 0::16>>
        end
      end

    xref_stream =
      "7 0 obj\n<< /Type /XRef /Size 8 /Root 1 0 R /W [1 4 2] " <>
        "/Length #{byte_size(entries)} >>\nstream\n" <>
        entries <> "\nendstream\nendobj\n"

    body <> xref_stream <> "startxref\n#{xref_offset}\n%%EOF\n"
  end

  defp unsigned(value, width) do
    case width do
      0 -> <<>>
      width -> <<value::unsigned-big-integer-size(width * 8)>>
    end
  end

  defp classic_entry(offset, generation, marker) do
    String.pad_leading(Integer.to_string(offset), 10, "0") <>
      " " <>
      String.pad_leading(Integer.to_string(generation), 5, "0") <>
      " #{marker} \n"
  end

  defp measured_reductions(fun) do
    NativeElixirPdfUtilities.Operation.run(__MODULE__, :measure_reader, fn ->
      :erlang.garbage_collect()
      {:reductions, reductions_before} = Process.info(self(), :reductions)
      result = fun.()
      {:reductions, reductions_after} = Process.info(self(), :reductions)

      {result, reductions_after - reductions_before}
    end)
  end

  defp assert_error({:error, {reason, diagnostic}}, reason, stage) do
    assert diagnostic.reason == reason
    assert diagnostic.stage == stage
  end
end
