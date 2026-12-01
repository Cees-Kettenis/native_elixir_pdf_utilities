defmodule NativeElixirPdfUtilities.PdfVersionTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{Forms, HtmlToPdf, Info, Merge, Text}
  alias NativeElixirPdfUtilities.HtmlToPdf.PdfWriter
  alias NativeElixirPdfUtilities.Pdf.{IncrementalWriter, Reader}
  alias NativeElixirPdfUtilities.TestSupport.Paths

  test "reports the header and valid upgrades from the active catalog" do
    source = File.read!(Paths.fixture("pdf_reader/classic-xref.pdf"))
    <<"%PDF-1.7", rest::binary>> = source
    legacy = "%PDF-1.4" <> rest
    intermediate = "%PDF-1.5" <> rest

    assert {:ok, "1.7"} = Info.version(source)
    assert {:ok, "1.4"} = Info.version(legacy)
    assert {:ok, "1.5"} = Info.version(intermediate)
    assert {:ok, "1.5"} = Info.version(revise_catalog(intermediate, %{"Version" => nil}))

    assert {:ok, "1.5"} =
             Info.version(revise_catalog(intermediate, %{"Version" => {:name, "1.4"}}))

    assert {:ok, "1.7"} =
             Info.version(revise_catalog(legacy, %{"Version" => {:name, "1.7"}}))

    assert {:ok, "2.0"} =
             Info.version(revise_catalog(legacy, %{"Version" => {:name, "2.0"}}))
  end

  test "resolves an indirect catalog version and treats a missing object as null" do
    source = File.read!(Paths.fixture("pdf_reader/classic-xref.pdf"))
    assert {:ok, %{trailer: %{"Size" => id}}} = Reader.probe(source)
    catalog = %{"Version" => {:ref, {id, 0}}}

    assert {:ok, "2.0"} =
             Info.version(revise_catalog(source, catalog, [{id, 0, {:value, {:name, "2.0"}}}]))

    assert {:ok, "1.7"} = Info.version(revise_catalog(source, catalog))

    assert {:ok, "1.7"} =
             Info.version(revise_catalog(source, catalog, [{id, 0, {:value, nil}}]))

    chained = revise_catalog(source, catalog, [{id, 0, {:value, {:ref, {id + 1, 0}}}}])
    assert {:ok, "1.7"} = Info.version(chained)
    assert {:ok, document} = Reader.read(chained)

    assert {:error, {:invalid_pdf_input, %{stage: :resolution}}} =
             Reader.resolve(document, catalog["Version"])

    assert {:error, {:invalid_pdf_input, %{stage: :version, message: message}}} =
             Info.version(revise_catalog(source, catalog, [{id, 0, {:value, {:string, "2.0"}}}]))

    assert message =~ "/Version"

    cycle = revise_catalog(source, catalog, [{id, 0, {:value, catalog["Version"]}}])

    assert {:error, {:invalid_pdf_input, %{stage: :version, message: cycle_message}}} =
             Info.version(cycle)

    assert cycle_message =~ "/Version"
  end

  test "diagnoses malformed catalog version and extension keys through the shared reader" do
    source = File.read!(Paths.fixture("pdf_reader/classic-xref.pdf"))

    for {key, value} <- [
          {"Version", {:string, "1.7"}},
          {"Version", {:name, "1.17"}},
          {"Extensions", {:name, "Vendor"}},
          {"Extensions", %{"Type" => {:name, "Catalog"}}},
          {"Extensions", %{"Vendor" => %{"BaseVersion" => {:name, "1.7"}}}},
          {"Extensions", %{"Vendor" => [developer_extension()]}},
          {"Extensions",
           %{"Vendor" => %{developer_extension() | "BaseVersion" => {:name, "1.8"}}}},
          {"Extensions",
           %{"Vendor" => %{developer_extension() | "BaseVersion" => {:name, "2.0"}}}}
        ] do
      invalid = revise_catalog(source, %{key => value})

      assert {:error, {:invalid_pdf_input, diagnostic}} = Info.version(invalid)
      assert diagnostic.stage == :version
      assert diagnostic.operation == :version
      assert diagnostic.module == Info
      assert diagnostic.message =~ "/#{key}"
      assert {:error, {:invalid_pdf_input, %{stage: :version}}} = Reader.read(invalid)
    end
  end

  test "records unknown extensions and only allows operations that preserve their effect" do
    source = File.read!(Paths.fixture("pdf_reader/classic-xref.pdf"))
    extensions = %{"Vendor" => %{developer_extension() | "BaseVersion" => {:name, "1.6"}}}
    pdf = revise_catalog(source, %{"Extensions" => extensions})

    assert {:ok, "1.7"} = Info.version(pdf)
    assert {:ok, %{declaration: %{extensions: ^extensions}}} = Reader.read_validated(pdf)
    assert {:ok, 1} = Info.page_count(pdf)
    assert {:ok, ^pdf} = Info.put(pdf, [])

    assert {:error, {:unsupported_pdf_feature, diagnostic}} = Merge.merge([pdf])
    assert diagnostic.stage == :version
    assert diagnostic.message =~ "/Extensions"
    assert diagnostic.message =~ "Vendor"

    too_new_for_catalog =
      revise_catalog(source, %{"Version" => {:name, "1.5"}, "Extensions" => extensions})

    assert {:error, {:invalid_pdf_input, %{message: message}}} = Info.version(too_new_for_catalog)
    assert message =~ "/Extensions"

    assert {:ok, "1.7"} =
             Info.version(
               revise_catalog(source, %{"Version" => {:name, "1.6"}, "Extensions" => extensions})
             )

    extension =
      Map.merge(developer_extension(), %{
        "BaseVersion" => {:name, "2.0"},
        "URL" => {:string, "https://example.test/pdf-extension"},
        "ExtensionRevision" => {:hex, "r1"}
      })

    pdf_2 =
      revise_catalog(source, %{
        "Version" => {:name, "2.0"},
        "Extensions" => %{"Type" => {:name, "Extensions"}, "Vendor" => [extension]}
      })

    assert {:ok, "2.0"} = Info.version(pdf_2)

    assert {:ok, %{declaration: %{extensions: %{"Vendor" => [^extension]}}}} =
             Reader.read_validated(pdf_2)

    for bad_entry <- [[], [developer_extension()], [%{extension | "URL" => 1}]] do
      malformed =
        revise_catalog(source, %{
          "Version" => {:name, "2.0"},
          "Extensions" => %{"Vendor" => bad_entry}
        })

      assert {:error, {:invalid_pdf_input, %{message: message}}} = Info.version(malformed)
      assert message =~ "/Extensions"
    end
  end

  test "renders an invoice under the default and explicitly selected targets" do
    html = "<h1>Invoice 42</h1><p>Example customer</p>"
    assert {:ok, pdf_1} = HtmlToPdf.render(html)
    assert {:ok, ^pdf_1} = HtmlToPdf.render(html, pdf_version: 1)
    assert {:ok, pdf_2} = HtmlToPdf.render(html, pdf_version: 2)

    for {pdf, version} <- [{pdf_1, "1.7"}, {pdf_2, "2.0"}] do
      assert String.starts_with?(pdf, "%PDF-" <> version <> "\n")
      assert {:ok, ^version} = Info.version(pdf)
      assert {:ok, 1} = Info.page_count(pdf)
      assert {:ok, "Invoice 42 Example customer"} = Text.extract(pdf, layout: false)
    end

    assert {:ok, %{trailer: trailer_1}} = Reader.probe(pdf_1)
    assert trailer_1["ID"] == nil
    assert {:ok, %{trailer: %{"ID" => [first, first]}}} = Reader.probe(pdf_2)
    assert {:hex, <<_::128>>} = first
  end

  @tag :tmp_dir
  test "rejects invalid version options and retains an existing render_file destination", %{
    tmp_dir: dir
  } do
    input = Path.join(dir, "source.html")
    output = Path.join(dir, "destination.pdf")
    html = "<p>Invoice</p>"
    File.write!(input, html)
    File.write!(output, "previous bytes")

    for invalid <- ["1.7", 1.7, nil, 0, 3, 1.0] do
      assert {:error, {:invalid_options, %{stage: :options, operation: :render}}} =
               HtmlToPdf.render(html, pdf_version: invalid)

      assert {:error, {:invalid_options, %{stage: :options, module: PdfWriter}}} =
               PdfWriter.render([%{size: {100, 100}, boxes: []}], pdf_version: invalid)

      assert {:error, {:invalid_options, %{stage: :options, source: ^input}}} =
               HtmlToPdf.render_file(input, output, pdf_version: invalid)

      assert File.read!(output) == "previous bytes"
    end

    assert :ok = HtmlToPdf.render_file(input, output, pdf_version: 2)
    assert {:ok, "2.0"} = output |> File.read!() |> Info.version()
  end

  test "the PDF 2.0 HTML approval form keeps its permanent ID through the widget revision" do
    html = File.read!(Paths.project("docs/assets/html-to-pdf-examples/approval-form.html"))

    assert {:ok, pdf} =
             HtmlToPdf.render(html, pdf_version: 2, margin: "18mm", system_font_discovery: false)

    assert {:ok, "2.0"} = Info.version(pdf)

    assert {:ok, %{xref_revisions: 2, trailer: %{"ID" => [first, revision], "Prev" => prev}}} =
             Reader.probe(pdf)

    assert {:hex, <<_::128>>} = first
    assert {:hex, <<_::128>>} = revision
    assert revision != first

    # The base revision ends before the widget objects. Decode its own
    # startxref and prove the final trailer's Prev points to that section.
    [{end_of_base, _} | _] = :binary.matches(pdf, "\n%%EOF")
    base = binary_part(pdf, 0, end_of_base + byte_size("\n%%EOF\n"))
    assert {:ok, %{xref_offset: ^prev, trailer: %{"ID" => [^first, ^first]}}} = Reader.probe(base)

    assert {:ok, fields} = Forms.fields(pdf)
    assert [%{type: :text, read_only: false}] = Enum.filter(fields, &(&1.name == "inspector"))
  end

  defp revise_catalog(source, changes, objects \\ []) do
    assert {:ok, context} = Reader.read_validated(source)
    {id, generation} = context.catalog_ref
    catalog = Map.merge(context.catalog, changes)

    assert {:ok, updated} =
             IncrementalWriter.write(context, [{id, generation, {:value, catalog}} | objects])

    updated
  end

  defp developer_extension do
    %{"BaseVersion" => {:name, "1.7"}, "ExtensionLevel" => 1}
  end
end
