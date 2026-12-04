defmodule NativeElixirPdfUtilities.MetadataStructureAssociationsTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{Attachments, Forms, HtmlToPdf, Info, Limits, Merge, Transform}
  alias NativeElixirPdfUtilities.HtmlToPdf.{PdfWriter, SemanticStructure, TaggedPdfWriter}
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.Validators.{PdfValidator, ResourceBudgetValidator, XmpValidator}

  @rdf "http://www.w3.org/1999/02/22-rdf-syntax-ns#"
  @dc "http://purl.org/dc/elements/1.1/"
  @xmp "http://ns.adobe.com/xap/1.0/"

  test "uses per-field XMP precedence and keeps alternate languages and custom XML through edits" do
    xmp = """
    <?xpacket begin="﻿" id="W5M0MpCehiHzreSzNTczkc9d"?>
    <x:xmpmeta xmlns:x="adobe:ns:meta/">
      <RDF xmlns="#{@rdf}">
        <Description xmlns:d="#{@dc}" xmlns:legacy="http://ns.adobe.com/pdf/1.3/"
                     xmlns:custom="urn:sample:custom" legacy:Keywords="" custom:value="a &amp; b">
          <d:title><Alt><li xml:lang="fr">Rapport</li><li xml:lang="x-default">XMP title</li></Alt></d:title>
          <d:creator><Seq><li>First</li><li>Second</li></Seq></d:creator>
          <custom:node custom:type="ex:foreign">keep &lt;tag&gt;</custom:node>
        </Description>
        <Description xmlns:dates="#{@xmp}" dates:CreateDate="2025-06" />
      </RDF>
    </x:xmpmeta>
    <?xpacket end="w"?>
    """

    pdf =
      pdf(
        catalog: "/Metadata 5 0 R",
        trailer: "/Info 6 0 R",
        objects: [
          stream(xmp, "/Type /Metadata /Subtype /XML"),
          "<< /Title (legacy title) /Subject (legacy subject) /Keywords (legacy) /Extra (keep) >>"
        ]
      )

    assert {:ok,
            %{
              title: "XMP title",
              subject: "legacy subject",
              author: "First",
              keywords: "",
              creation_date: ~N[2025-06-01 00:00:00]
            }} = Info.get(pdf, source: :prefer_xmp)

    assert {:ok, edited} =
             Info.put(pdf, %{title: "Updated & ready", author: "New author", subject: nil})

    assert {:ok, %{title: "Updated & ready", author: "New author", subject: nil}} =
             Info.get(edited)

    context = read(edited)

    assert {:ok, %{"Title" => {:string, "Updated & ready"}, "Extra" => {:string, "keep"}}} =
             PdfValidator.dictionary(context.document, context.document.trailer["Info"])

    assert {:ok, packet} = Reader.decoded_stream(context.document, context.catalog["Metadata"])
    assert packet =~ "Rapport"
    assert packet =~ "Second"
    assert packet =~ ~s(custom:value="a &amp; b")
    assert packet =~ "keep &lt;tag&gt;"

    assert {:ok, modern} =
             Info.put(edited, %{title: nil, creation_date: ~D[2024-01-07]}, pdf_version: 2)

    assert {:ok, %{title: nil, creation_date: ~N[2024-01-07 00:00:00]}} = Info.get(modern)

    context = read(modern)

    assert {:ok, %{"CreationDate" => _, "Extra" => _} = dictionary} =
             PdfValidator.dictionary(context.document, context.document.trailer["Info"])

    refute Map.has_key?(dictionary, "Title")
  end

  test "reads each field from the source preferred by the effective version" do
    xml =
      ~s(<RDF xmlns="#{@rdf}" xmlns:d="#{@dc}"><Description d:title="XMP" d:creator="Creator" d:description="Summary"/></RDF>)

    legacy = "<< /Title (Info) /Keywords (Keywords) /Subject () >>"

    for {header, catalog, title, subject} <- [
          {"1.4", "", "Info", ""},
          {"1.7", "", "Info", ""},
          {"1.7", "/Version /2.0", "XMP", "Summary"},
          {"2.0", "", "XMP", "Summary"}
        ] do
      source =
        pdf(
          version: header,
          catalog: "/Metadata 5 0 R #{catalog}",
          trailer: "/Info 6 0 R",
          objects: [stream(xml), legacy]
        )

      assert {:ok, %{title: ^title, subject: ^subject, author: "Creator", keywords: "Keywords"}} =
               Info.get(source)

      assert {:ok, %{title: "Info", subject: "", author: nil}} = Info.get(source, source: :info)

      assert {:ok, %{title: "XMP", subject: "Summary", keywords: "Keywords"}} =
               Info.get(source, source: :prefer_xmp)
    end

    for opts <- [
          [source: nil],
          [source: :typo],
          [source: :info, source: :info],
          [extra: true],
          :info
        ] do
      assert {:error, {:invalid_options, %{stage: :options, operation: :get_info}}} =
               Info.get(<<>>, opts)
    end
  end

  test "optional XMP errors preserve available legacy fields and strict reads report them" do
    for xml <- [
          "<RDF",
          ~s(<RDF xmlns="#{@rdf}" xmlns:xmp="#{@xmp}"><Description xmp:CreateDate="bad"/></RDF>)
        ] do
      for version <- ["1.7", "2.0"] do
        source =
          pdf(
            version: version,
            catalog: "/Metadata 5 0 R",
            trailer: "/Info 6 0 R",
            objects: [stream(xml), "<< /Title (Info) >>"]
          )

        assert {:ok, %{title: "Info", creation_date: nil}} = Info.get(source, source: :info)

        assert {:error, {:invalid_pdf_input, %{stage: :metadata}}} =
                 Info.get(source, source: :prefer_xmp)

        if version == "1.7" do
          assert {:ok, %{title: "Info", creation_date: nil}} = Info.get(source)
        else
          assert {:error, {:invalid_pdf_input, %{stage: :metadata}}} = Info.get(source)
        end
      end
    end
  end

  test "consults XMP only for missing legacy fields and preserves resource failures" do
    xml =
      "<RDF xmlns='#{@rdf}'><Description>" <>
        String.duplicate("<n>", Limits.get(:max_depth)) <>
        String.duplicate("</n>", Limits.get(:max_depth)) <> "</Description></RDF>"

    partial = "/Title (Info)"

    complete =
      partial <>
        " /Subject () /Author () /Producer () /Keywords () /CreationDate (D:2024) /ModDate (D:2024)"

    for {fields, expected} <- [{partial, :limited}, {complete, :ok}] do
      source =
        pdf(
          catalog: "/Metadata 5 0 R",
          trailer: "/Info 6 0 R",
          objects: [stream(xml), "<< #{fields} >>"]
        )

      assert {:ok, %{title: "Info"}} = Info.get(source, source: :info)

      case expected do
        :limited ->
          assert {:error, {:resource_limit_exceeded, %{operation: :get_info}}} = Info.get(source)

        :ok ->
          assert {:ok, %{title: "Info", author: ""}} = Info.get(source)
      end
    end
  end

  test "reads and patches XMP descriptions that identify the document" do
    subject = "urn:uuid:3879cc1e-ab46-4a2e-9173-41b77568c88c"

    xmp = """
    <rdf:RDF xmlns:rdf="#{@rdf}" xmlns:dc="#{@dc}" xmlns:xmp="#{@xmp}">
      <rdf:Description xmp:CreateDate="2025"/>
      <rdf:Description rdf:about="#{subject}" dc:title="Original XMP"/>
      <rdf:Description rdf:about="#{subject}" xmlns:custom="urn:custom" custom:proof="retained"/>
    </rdf:RDF>
    """

    source =
      pdf(
        catalog: "/Metadata 5 0 R",
        trailer: "/Info 6 0 R",
        objects: [stream(xmp), "<< /Title (Legacy title) >>"]
      )

    assert {:ok, %{title: "Original XMP", creation_date: ~N[2025-01-01 00:00:00]}} =
             Info.get(source, source: :prefer_xmp)

    for version <- [1, 2] do
      assert {:ok, edited} =
               Info.put(source, %{title: "Updated XMP", author: "Added author"},
                 pdf_version: version
               )

      assert {:ok, %{title: "Updated XMP", author: "Added author"}} = Info.get(edited)
      context = read(edited)
      assert {:ok, packet} = Reader.decoded_stream(context.document, context.catalog["Metadata"])
      assert length(:binary.matches(packet, ~s(rdf:about="#{subject}"))) == 2
      assert packet =~ ~s(custom:proof="retained")
      refute packet =~ "Original XMP"
      refute packet =~ ~s(rdf:about="")

      [legacy_description | identified_descriptions] =
        String.split(packet, ~s(rdf:about="#{subject}"))

      refute legacy_description =~ "Added author"
      assert Enum.any?(identified_descriptions, &String.contains?(&1, "Added author"))

      assert {:ok, erased} = Info.put(edited, %{title: nil}, pdf_version: version)
      assert {:ok, %{title: nil, author: "Added author"}} = Info.get(erased)
    end

    conflict =
      String.replace(
        xmp,
        ~s(rdf:about="#{subject}" xmlns:custom),
        ~s(rdf:about="urn:other" xmlns:custom)
      )

    source = pdf(catalog: "/Metadata 5 0 R", objects: [stream(conflict)])

    for result <- [Info.get(source), Info.put(source, title: "Updated")] do
      assert {:error, {:invalid_pdf_input, %{stage: :metadata, message: message}}} = result
      assert message =~ "rdf:about"
    end
  end

  test "updates XMP-only metadata and diagnoses unsafe XML and a required legacy date" do
    xmp = """
    <rdf:RDF xmlns:rdf="#{@rdf}" xmlns:dc="#{@dc}">
      <rdf:Description rdf:about="" dc:title="Only XML"/>
    </rdf:RDF>
    """

    only = pdf(catalog: "/Metadata 5 0 R", objects: [stream(xmp)])
    assert {:ok, %{title: "Only XML"}} = Info.get(only)

    assert {:ok, edited} =
             Info.put(only,
               title: "New title",
               creation_date: "D:2025Z",
               modification_date: "D:202511120809+01'45'"
             )

    assert {:ok,
            %{
              title: "New title",
              creation_date: ~N[2025-01-01 00:00:00],
              modification_date: ~N[2025-11-12 08:09:00]
            }} = Info.get(edited)

    assert read(edited).document.trailer["Info"] == nil

    for invalid <- [
          "<rdf:RDF",
          "<!DOCTYPE test>" <> xmp,
          "<!DOCTYPE test SYSTEM 'urn:external'>" <> xmp,
          xmp <> "<extra/>"
        ] do
      pdf = pdf(catalog: "/Metadata 5 0 R", objects: [stream(invalid)])

      assert {:error, {:invalid_pdf_input, %{stage: :metadata}}} =
               Info.put(pdf, title: "Can't write")
    end

    piece =
      pdf(
        catalog: "/PieceInfo << >>",
        trailer: "/Info 5 0 R",
        objects: ["<< /ModDate (D:20250101) >>"]
      )

    assert {:error, {:invalid_pdf_input, %{message: message}}} =
             Info.put(piece, %{modification_date: nil}, pdf_version: 2)

    assert message =~ "/ModDate"
  end

  test "extracts a compressed associated file absent from the name tree and preserves its page association" do
    bytes = <<0, 255, "source attachment">>
    id = "/ID [(permanent-id-123) (revision-id-1234)]"

    source =
      pdf(
        version: "2.0",
        second_page: "/AF 7 0 R",
        trailer: id,
        objects: [
          "<< /Type /Filespec /F (source.bin) /Desc (Original) /AFRelationship /Data /EF << /F 6 0 R /UF null >> >>",
          stream(
            :zlib.compress(bytes),
            "/Type /EmbeddedFile /Subtype /application#2Foctet-stream /Filter /FlateDecode"
          ),
          "[5 0 R]"
        ]
      )

    assert {:ok, [%{filename: "source.bin", relationship: :data, associations: [{:page, 2}]}]} =
             Attachments.list(source)

    assert {:ok, ^bytes} = Attachments.extract(source, "source.bin")

    assert {:error, {:invalid_attachment, %{operation: :extract}}} =
             Attachments.extract(source, "absent")

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
             Transform.pick_pages(source, [2])

    assert message =~ "/AF"
    assert {:ok, without} = Transform.pick_pages(source, [1])
    assert {:ok, []} = Attachments.list(without)

    assert {:ok, rebuilt} = Transform.pick_pages(source, [2, 1], pdf_version: 2)
    assert {:ok, [%{associations: [{:page, 1}]}]} = Attachments.list(rebuilt)
    assert {:ok, ^bytes} = Attachments.extract(rebuilt, "source.bin")
  end

  test "authors document and page associations and preserves them in incremental edits and merges" do
    source = pdf()
    data = %{filename: "data.txt", bytes: "hello\n", association: :document, relationship: :data}

    note = %{
      filename: "note.txt",
      bytes: "notes\n",
      association: {:page, 2},
      relationship: :supplement
    }

    assert {:error, {:unsupported_pdf_feature, %{stage: :version}}} =
             Attachments.embed(source, [data])

    assert {:error, {:invalid_attachment, _}} =
             Attachments.embed(source, [Map.delete(data, :relationship)], pdf_version: 2)

    assert {:error, {:invalid_attachment, _}} =
             Attachments.embed(source, [%{note | association: {:page, 3}}], pdf_version: 2)

    assert {:ok, edited} = Attachments.embed(source, [data, note], pdf_version: 2)

    assert {:ok,
            [
              %{relationship: :data, associations: [:document]},
              %{relationship: :supplement, associations: [{:page, 2}]}
            ]} =
             Attachments.list(edited)

    assert {:ok, revised} = Info.put(edited, %{title: "With attachments"}, pdf_version: 2)
    assert {:ok, merged} = Merge.merge([source, revised], pdf_version: 2)

    assert {:ok, [%{associations: [:document]}, %{associations: [{:page, 4}]}]} =
             Attachments.list(merged)

    assert {:ok, "hello\n"} = Attachments.extract(merged, "data.txt")
    assert {:ok, "notes\n"} = Attachments.extract(merged, "note.txt")
  end

  test "merge checks filenames in document and page associations alongside the name tree" do
    document =
      pdf(
        version: "2.0",
        catalog: "/AF [5 0 R]",
        objects: [
          "<< /Type /Filespec /F (shared.bin) /AFRelationship /Data /EF << /F 6 0 R >> >>",
          stream("document")
        ]
      )

    page =
      pdf(
        version: "2.0",
        second_page: "/AF 9 0 R",
        objects: [
          "<< /Type /Filespec /F (fallback.bin) /UF 8 0 R /AFRelationship /Data /EF << /F 6 0 R >> >>",
          stream("page"),
          "null",
          "(shared.bin)",
          "[5 0 R]"
        ]
      )

    assert {:ok, "document"} = Attachments.extract(document, "shared.bin")
    assert {:ok, "page"} = Attachments.extract(page, "shared.bin")
    assert {:ok, named} = Attachments.embed(pdf(), [%{filename: "shared.bin", bytes: "named"}])
    assert {:ok, empty} = Transform.pick_pages(page, [1], pdf_version: 2)
    assert {:ok, merged} = Merge.merge([document, empty], pdf_version: 2)
    assert {:ok, "document"} = Attachments.extract(merged, "shared.bin")

    for {inputs, expected} <- [
          {[document, page], ["document", "page"]},
          {[page, page], ["page", "page"]},
          {[page, named], ["page", "named"]},
          {[named, document], ["named", "document"]},
          {[named, document, named], ["named", "document", "named"]}
        ] do
      assert {:ok, merged} = Merge.merge(inputs, pdf_version: 2)

      for {bytes, index} <- Enum.with_index(expected, 1) do
        assert {:ok, ^bytes} = Attachments.extract(merged, "shared_#{index}.bin")
      end
    end

    assert {:ok, both} = Merge.merge([document, page], pdf_version: 2)
    assert {:ok, associated} = Attachments.list(both)

    assert Enum.sort(Enum.map(associated, &{&1.filename, &1.relationship, &1.associations})) ==
             [{"shared_1.bin", :data, [:document]}, {"shared_2.bin", :data, [{:page, 4}]}]

    shared_ref =
      pdf(
        version: "2.0",
        catalog: "/Names << /EmbeddedFiles << /Names [(alias.bin) 8 0 R] >> >> /AF [5 0 R 7 0 R]",
        second_page: "/AF [5 0 R]",
        objects: [
          "<< /Type /Filespec /F (shared.bin) /AFRelationship /Data /EF << /F 6 0 R >> >>",
          stream("single payload"),
          "<< /Type /Filespec /F (shared.bin) /AFRelationship /Supplement >>",
          "5 0 R"
        ]
      )

    assert {:ok, merged} = Merge.merge([empty, shared_ref], pdf_version: 2)

    assert {:ok, [%{filename: "shared.bin", associations: [:document, {:page, 3}]}]} =
             Attachments.list(merged)

    assert {:ok, "single payload"} = Attachments.extract(merged, "shared.bin")
  end

  test "tagged spans and block passages carry language overrides in both PDF versions" do
    html = """
    <html lang="en"><body>
      <p>English <span lang="fr">Bonjour <em>mon ami</em> <span lang="en">hello</span></span> again.</p>
      <p lang="de">Guten Tag. <span lang="DE">Hallo.</span></p>
      <div lang="it"><p>Buongiorno.</p></div>
      <p><span lang="">Unknown language</span></p>
    </body></html>
    """

    for version <- [1, 2] do
      assert {:ok, tagged} = HtmlToPdf.render(html, tagged: true, pdf_version: version)
      context = read(tagged)
      assert context.catalog["Lang"] == {:string, "en"}

      overrides =
        for {ref, %{value: %{"Type" => {:name, "StructElem"}, "Lang" => {:string, lang}} = value}} <-
              context.document.objects,
            into: %{},
            do: {lang, {ref, value}}

      assert map_size(overrides) == 5

      assert %{
               "fr" =>
                 {french_ref,
                  %{"S" => {:name, "Span"}, "P" => paragraph_ref, "K" => french_children}},
               "de" => {_, %{"S" => {:name, "P"}, "K" => [%{"Type" => {:name, "MCR"}} | _]}},
               "en" => {reset_ref, %{"S" => {:name, "Span"}, "P" => {:ref, french_ref}}},
               "it" => {_, %{"S" => {:name, "Div"}, "K" => [{:ref, italian_ref}]}},
               "" => {_, %{"S" => {:name, "Span"}}}
             } = overrides

      assert {:ref, reset_ref} == List.last(french_children)

      assert {:ok, %{"S" => {:name, "P"}, "K" => [before, {:ref, ^french_ref}, after_span]}} =
               PdfValidator.dictionary(context.document, paragraph_ref)

      assert before["Type"] == {:name, "MCR"}
      assert after_span["Type"] == {:name, "MCR"}

      assert {:ok, %{"S" => {:name, "P"}} = italian} =
               PdfValidator.dictionary(context.document, {:ref, italian_ref})

      refute Map.has_key?(italian, "Lang")
    end

    overridden = "<html lang='en'><body><p>Deutsch <em lang='en'>English</em>.</p></body></html>"
    assert {:ok, tagged} = HtmlToPdf.render(overridden, tagged: true, lang: "de")
    context = read(tagged)
    assert context.catalog["Lang"] == {:string, "de"}

    assert [%{"S" => {:name, "Span"}}] =
             for(
               %{value: %{"Lang" => {:string, "en"}} = element} <-
                 Map.values(context.document.objects),
               do: element
             )
  end

  test "tagged heading levels follow the computed level through nine and across boxless headings" do
    alias NativeElixirPdfUtilities.Outlines

    headings = Enum.map_join(1..6, fn level -> "<h#{level}>Level #{level}</h#{level}>" end)

    html = """
    #{headings}<div headingoffset=3>
      <h4>Seven</h4><h5>Eight</h5><h6 headingoffset=20>Maximum</h6>
      <h2 headingreset>Reset</h2>
      <h3 style="display:contents" lang="fr">Un <a href="https://example.org">lien</a></h3><h3 style="display:contents">Next</h3>
      <h1 style="display:contents" aria-hidden="true">Decorative</h1>
    </div>
    """

    for version <- [1, 2] do
      opts = [pdf_version: version, lang: "en", outlines: :headings]
      assert {:ok, ordinary} = HtmlToPdf.render(html, opts)
      assert {:ok, tagged} = HtmlToPdf.render(html, Keyword.put(opts, :tagged, true))
      assert {:ok, bookmarks} = Outlines.get(ordinary)
      assert {:ok, ^bookmarks} = Outlines.get(tagged)
      context = read(tagged)

      dictionary = fn ref ->
        assert {:ok, value} = Reader.dictionary(context.document, ref)
        value
      end

      root = dictionary.(context.catalog["StructTreeRoot"])
      elements = Enum.map(dictionary.(root["K"])["K"], dictionary)

      assert Enum.map(elements, & &1["S"]) ==
               Enum.map(~w(H1 H2 H3 H4 H5 H6 H7 H8 H9 H2 H6 H6), &{:name, &1})

      if version == 1 do
        assert root["RoleMap"] == Map.new(~w(H7 H8 H9), &{&1, {:name, "H6"}})
      else
        refute Map.has_key?(root, "RoleMap")
        assert [ns] = root["Namespaces"]
        assert Enum.all?(elements, &(&1["NS"] == ns))
      end

      french = Enum.at(elements, -2)
      assert french["Lang"] == {:string, "fr"}
      assert [%{"Type" => {:name, "MCR"}}, link_ref] = french["K"]

      assert %{
               "S" => {:name, "Link"},
               "K" => [
                 %{"Type" => {:name, "MCR"}},
                 %{"Type" => {:name, "OBJR"}, "Obj" => annotation}
               ]
             } =
               dictionary.(link_ref)

      assert dictionary.(annotation)["Contents"] == {:string, "lien"}
    end
  end

  test "wrapped tagged links keep one annotation per owner and page with their original hit regions" do
    label = "Read the cancellation policy and return instructions"

    html = """
    <p style="width:95pt;font-size:12pt;line-height:17pt">Start <a href="#end">Read the <strong>cancellation</strong> policy and return instructions</a> End.</p>
    <p id="end"><a href="#end" aria-label="Another link">Other</a></p>
    """

    for version <- [1, 2], height <- [180, 80] do
      opts = [page_size: {170, height}, margin: 8, pdf_version: version]
      assert {:ok, plain} = HtmlToPdf.render(html, opts)
      assert {:ok, tagged} = HtmlToPdf.render(html, [tagged: true, lang: "en"] ++ opts)
      context = read(tagged)
      reference = read(plain)
      dictionary = fn ref -> elem(Reader.dictionary(context.document, ref), 1) end
      tree = dictionary.(context.catalog["StructTreeRoot"])

      parents =
        dictionary.(tree["ParentTree"])["Nums"]
        |> Enum.chunk_every(2)
        |> Map.new(fn [k, v] -> {k, v} end)

      assert length(context.pages) == length(reference.pages)
      if height == 80, do: assert(length(context.pages) > 1)

      owners =
        for {page, base_page} <- Enum.zip(context.pages, reference.pages),
            reduce: %{} do
          owners ->
            fragments =
              Enum.map(base_page.dictionary["Annots"] || [], fn ref ->
                elem(Reader.dictionary(reference.document, ref), 1)
              end)

            refs = page.dictionary["Annots"] || []
            records = Enum.map(refs, dictionary)

            expected =
              for fragment <- fragments do
                [l, b, r, t] = fragment["Rect"]
                [l, b, r, b, r, t, l, t]
              end

            actual =
              Enum.flat_map(records, fn record ->
                [l, b, r, t] = record["Rect"]
                Enum.chunk_every(record["QuadPoints"] || [l, b, r, b, r, t, l, t], 8)
              end)

            assert actual == expected
            assert Enum.uniq_by(records, & &1["Contents"]) == records

            Enum.reduce(Enum.zip(refs, records), owners, fn {ref, record}, acc ->
              assert {:string, contents} = record["Contents"]
              assert contents in [label, "Another link"]
              owner = parents[record["StructParent"]]
              assert %{"S" => {:name, "Link"}, "K" => kids} = dictionary.(owner)
              page_ref = {:ref, page.ref}

              assert [%{"Obj" => ^ref}] =
                       Enum.filter(
                         kids,
                         &match?(%{"Type" => {:name, "OBJR"}, "Pg" => ^page_ref}, &1)
                       )

              assert Enum.any?(kids, &match?(%{"Type" => {:name, "MCR"}, "Pg" => ^page_ref}, &1))
              assert [{:ref, _}, {:name, "XYZ"} | _] = record["Dest"]
              if Map.has_key?(acc, contents), do: assert(acc[contents] == owner)
              Map.put(acc, contents, owner)
            end)
        end

      assert map_size(owners) == 2
      assert owners[label] != owners["Another link"]
    end
  end

  test "tagged link descriptions preserve inline boundaries, image alternatives and explicit line breaks" do
    html = """
    <a href="https://example.org">inter<strong>nation</strong>al<br>guide <span aria-hidden="true">private</span><svg aria-label="map" width="8" height="8"><rect width="8" height="8"/></svg></a>
    <a href="https://example.org" aria-label=" "><p>First</p><table><tr><td>North</td><td>America</td></tr><tr><td>South</td><td>America</td></tr></table><p>second</p></a>
    <a href="https://example.org"><svg width="8" height="8"><rect width="8" height="8"/></svg></a>
    """

    assert {:ok, output} = HtmlToPdf.render(html, tagged: true, lang: "en")
    context = read(output)
    [page] = context.pages

    assert Enum.map(page.dictionary["Annots"], fn ref ->
             {:ok, annotation} = Reader.dictionary(context.document, ref)
             annotation["Contents"]
           end) == [
             {:string, "international guide map"},
             {:string, "First North America South America second"},
             nil
           ]
  end

  test "tags HTML reading order across pages and links the table, figure, link and field to their content" do
    png =
      File.read!(
        NativeElixirPdfUtilities.TestSupport.Paths.fixture(
          "html_to_pdf/browser_parity/assets/initial-small.png"
        )
      )

    html = """
    <!DOCTYPE html>
    <html lang="en-GB"><head><title>Report</title></head><body>
    <article>
    <h1>Heading</h1>
    <p>Before <a href="https://example.com/">reference</a> after.</p>
    <ol><li>First item</li><li>Second item</li></ol>
    <table><tr><th scope="col">Year</th><th scope="col">Total</th></tr>
    <tr><td>2025</td><td>42</td></tr></table>
    <div style="break-before:page"><a href="https://example.com/chart"><img src="chart.png" alt="Annual chart"></a>
    <form><label for="approval">Approval</label>
    <input id="approval" name="approval" value="Pending"></form></div>
    </article></body></html>
    """

    for version <- [1, 2] do
      assert {:ok, tagged} =
               HtmlToPdf.render(html,
                 tagged: true,
                 pdf_version: version,
                 assets: %{"chart.png" => {:bytes, png}},
                 compress_streams: false
               )

      context = read(tagged)
      assert length(context.pages) == 2
      assert context.catalog["Lang"] == {:string, "en-GB"}
      assert context.catalog["MarkInfo"] == %{"Marked" => true}

      assert {:ok, root} =
               PdfValidator.dictionary(context.document, context.catalog["StructTreeRoot"])

      assert Map.has_key?(root, "Namespaces") == (version == 2)

      elements =
        for %{value: %{"Type" => {:name, "StructElem"}} = value} <-
              Map.values(context.document.objects),
            do: value

      roles = MapSet.new(elements, & &1["S"])

      assert MapSet.member?(roles, {:name, if(version == 2, do: "Part", else: "Art")})

      for role <- ~w(Document H1 P Link L LI Lbl LBody Table TR TH TD Figure Form) do
        assert MapSet.member?(roles, {:name, role}), "missing structure role #{role}"
      end

      assert Enum.any?(elements, &(&1["Alt"] == {:string, "Annual chart"}))
      assert Enum.any?(elements, &(&1["Alt"] == {:string, "Approval"}))

      assert {:ok, %{"Nums" => [0, [_ | _], 1, [_ | _] | objects]}} =
               PdfValidator.dictionary(context.document, root["ParentTree"])

      assert length(objects) >= 4

      for page <- context.pages, annotation <- page.dictionary["Annots"] || [] do
        assert {:ok, %{"StructParent" => parent}} =
                 PdfValidator.dictionary(context.document, annotation)

        assert is_integer(parent)
      end

      assert {:ok, edited} = Forms.fill(tagged, %{"approval" => "Approved"}, pdf_version: version)
      assert {:ok, [%{value: "Approved"}]} = Forms.fields(edited)
      assert read(edited).catalog["StructTreeRoot"] == context.catalog["StructTreeRoot"]
      assert {:ok, selected} = Transform.pick_pages(edited, [2], pdf_version: version)
      assert read(selected).catalog["MarkInfo"] == %{"Marked" => true}
      assert {:ok, [%{value: "Approved"}]} = Forms.fields(selected)
    end
  end

  test "binds accessible form names to their logical controls across shadow roots and slots" do
    html = """
    <div><template shadowrootmode=open>
      <label for=f>Shipping</label><input id=f name=shipping>
    </template></div>
    <div><template shadowrootmode=closed>
      <slot name=last></slot><label>Billing <slot name=control></slot><input id=f name=billing></label>
      <slot name=first></slot>
    </template>
      <label slot=first for=f>Light</label><input slot=control id=f name=light>
      <label slot=last for=f style="display:contents">address</label>
    </div>
    <label for=other>Explicit <input name=wrapped title="Own title"></label>
    <input id=other name=other>
    <input id=late name=late><label for=late><b>Late</b> label</label>
    <input aria-label="ARIA name" name=aria id=priority><label for=priority>Ignored</label>
    <span id=duplicate></span><label for=duplicate>Unbound</label><input name=fallback id=duplicate>
    <label><input name=empty title="Fallback title"></label>
    """

    expected = %{
      "shipping" => "Shipping",
      "billing" => "Billing",
      "light" => "Light address",
      "wrapped" => "Own title",
      "other" => "Explicit",
      "late" => "Late label",
      "aria" => "ARIA name",
      "fallback" => "fallback",
      "empty" => "Fallback title"
    }

    for version <- [1, 2] do
      assert {:ok, pdf} = HtmlToPdf.render(html, tagged: true, lang: "en", pdf_version: version)
      values = Map.new(expected, fn {name, _} -> {name, "Filled " <> name} end)
      assert {:ok, filled} = Forms.fill(pdf, values)
      assert {:ok, fields} = Forms.fields(filled)
      assert Map.new(fields, &{&1.name, &1.value}) == values

      for document <- [pdf, filled] do
        context = read(document)

        dictionary = fn ref ->
          assert {:ok, value} = PdfValidator.dictionary(context.document, ref)
          value
        end

        root = dictionary.(context.catalog["StructTreeRoot"])

        parents =
          dictionary.(root["ParentTree"])["Nums"]
          |> Enum.chunk_every(2)
          |> Map.new(fn [id, ref] -> {id, ref} end)

        names =
          for page <- context.pages, widget_ref <- page.dictionary["Annots"] || [], into: %{} do
            widget = dictionary.(widget_ref)
            owner = dictionary.(Map.fetch!(parents, widget["StructParent"]))
            field = dictionary.(widget["Parent"])
            assert owner["S"] == {:name, "Form"}

            assert Enum.any?(
                     List.wrap(owner["K"]),
                     &match?(%{"Type" => {:name, "OBJR"}, "Obj" => ^widget_ref}, &1)
                   )

            assert {:string, label} = owner["Alt"]
            assert field["TU"] == {:string, label}
            assert {:string, name} = field["T"]
            {name, label}
          end

        assert names == expected
      end
    end
  end

  test "a shared styled fragment retains each prepared label association" do
    first = make_ref()
    second = make_ref()
    style = %{display: :inline}
    text = fn word -> %{type: :text, text: word, style: style} end

    input = fn id ->
      %{type: :element, tag: "input", _selector_id: id, style: style, children: []}
    end

    fragments = SemanticStructure.bind_label([text.("Postal")], first, [1])
    fragments = SemanticStructure.bind_label(fragments ++ [text.(" code")], second, [2])
    tree = %{children: fragments ++ [input.(first), input.(second)]}
    %{children: [_, _, postal, code]} = SemanticStructure.prepare(tree, tagged: true)
    assert {[%{role: "Form", alt: "Postal"} | _], _} = postal.style._pdf_semantic
    assert {[%{role: "Form", alt: "Postal code"} | _], _} = code.style._pdf_semantic
  end

  test "requires a language only when tagging and accepts an explicit fragment language" do
    assert {:error, {:invalid_options, %{message: message}}} =
             HtmlToPdf.render("<p>Hello</p>", tagged: true)

    assert message =~ "<html lang>"
    assert {:error, {:invalid_options, _}} = HtmlToPdf.render("<p>Hello</p>", tagged: "true")

    assert {:error, {:invalid_options, _}} =
             HtmlToPdf.render("<p>Hello</p>", tagged: true, lang: "en_US")

    assert {:ok, pdf} = HtmlToPdf.render("<p>Bonjour</p>", tagged: true, lang: "fr-CA")
    assert read(pdf).catalog["Lang"] == {:string, "fr-CA"}
  end

  test "keeps unrelated XMP qualifiers and rejects duplicate or uneditable properties" do
    xml = """
    <rdf:RDF xmlns:rdf="#{@rdf}" xmlns:d="#{@dc}" xmlns:xmp="#{@xmp}">
      <rdf:Description>
        <d:title rdf:resource="urn:qualified" />
        <d:creator><rdf:Seq><!-- contributors --><?hint retained?><rdf:li>Author</rdf:li></rdf:Seq></d:creator>
        <xmp:CreateDate>2024</xmp:CreateDate>
      </rdf:Description>
    </rdf:RDF>
    """

    pdf = pdf(catalog: "/Metadata 5 0 R", objects: [stream(xml)])
    assert {:error, {:invalid_pdf_input, %{message: message}}} = Info.get(pdf)
    assert message =~ "/Title"
    assert {:error, {:invalid_pdf_input, %{message: message}}} = Info.put(pdf, title: "Unsafe")
    assert message =~ "cannot be safely updated"
    assert {:error, {:invalid_pdf_input, _}} = Info.put(pdf, subject: <<0>>)

    assert {:ok, updated} =
             Info.put(pdf, author: "Editor", modification_date: "D:20241225090401Z")

    context = read(updated)
    assert {:ok, packet} = Reader.decoded_stream(context.document, context.catalog["Metadata"])
    assert packet =~ "urn:qualified"
    assert packet =~ "<!-- contributors -->"
    assert packet =~ "<?hint retained?>"
    assert packet =~ "2024-12-25T09:04:01Z"

    for {description, expected} <- [
          {"<xmp:CreateDate>2024</xmp:CreateDate>",
           {:ok, %{creation_date: ~N[2024-01-01 00:00:00]}}},
          {"<xmp:CreateDate>wrong</xmp:CreateDate>", :invalid_date},
          {"<d:title>One</d:title><d:title>Two</d:title>", :duplicate},
          {~s(<d:title attr="x" attr="y">One</d:title>), :duplicate_attribute},
          {~s(<d:title xmlns:a="urn:common" xmlns:b="urn:common" a:k="x" b:k="y">One</d:title>),
           :duplicate_expanded_attribute}
        ] do
      xml = """
      <RDF xmlns="#{@rdf}" xmlns:d="#{@dc}" xmlns:xmp="#{@xmp}">
        <Description>#{description}</Description>
      </RDF>
      """

      input = pdf(catalog: "/Metadata 5 0 R", objects: [stream(xml)])

      case expected do
        {:ok, %{creation_date: date}} -> assert {:ok, %{creation_date: ^date}} = Info.get(input)
        _ -> assert {:error, {:invalid_pdf_input, %{stage: :metadata}}} = Info.get(input)
      end
    end
  end

  test "bounds XMP nesting and XML events independently of parsed PDF object limits" do
    limits = Limits.effective()
    opens = String.duplicate("<nested>", limits.max_depth)
    closes = String.duplicate("</nested>", limits.max_depth)
    xml = "<RDF xmlns='#{@rdf}'><Description>" <> opens <> closes <> "</Description></RDF>"
    context = read(pdf(catalog: "/Metadata 5 0 R", objects: [stream(xml)]))

    assert {:error, {:resource_limit_exceeded, %{message: "XMP exceeds max_depth"}}} =
             XmpValidator.load(context)

    ResourceBudgetValidator.with_budget(fn ->
      assert :ok = ResourceBudgetValidator.reserve(:max_entries, limits.max_entries, :metadata)

      assert {:error, {:resource_limit_exceeded, %{stage: :metadata}}} =
               XmpValidator.load(context)
    end)
  end

  test "XMP scan admits packet bytes and attribute work before calling the consumer" do
    xml = ~s(<report author="Editor" pages="1"/>)
    maximum = Limits.get(:max_work)

    scan = fn available ->
      ResourceBudgetValidator.with_budget(fn ->
        :ok = ResourceBudgetValidator.reserve(:max_work, maximum - available, :metadata)

        XmpValidator.scan(xml, [], fn event, events ->
          case event do
            {:startElement, _, _, _, _} ->
              send(self(), :admitted_element)
              [:element | events]

            _ ->
              events
          end
        end)
      end)
    end

    for available <- [byte_size(xml) - 1, byte_size(xml) + 1] do
      assert {:error, {:resource_limit_exceeded, %{stage: :metadata, message: message}}} =
               scan.(available)

      assert message =~ "max_work"
      refute_received :admitted_element
    end

    assert {:ok, [:element], ""} = scan.(byte_size(xml) + 2)
    assert_received :admitted_element
  end

  test "supplies the required legacy ModDate when an XMP update adds it to a PDF with PieceInfo" do
    xml = "<RDF xmlns='#{@rdf}'/>"
    source = pdf(catalog: "/Metadata 5 0 R /PieceInfo << >>", objects: [stream(xml)])
    assert {:ok, %{modification_date: nil}} = Info.get(source)

    for version <- [1, 2] do
      assert {:ok, edited} =
               Info.put(source, %{modification_date: ~D[2024-01-05]}, pdf_version: version)

      context = read(edited)

      assert {:ok, %{"ModDate" => {:string, "D:20240105"}}} =
               PdfValidator.dictionary(context.document, context.document.trailer["Info"])

      assert {:ok, %{modification_date: ~N[2024-01-05 00:00:00]}} = Info.get(edited)
    end
  end

  test "diagnoses malformed and ambiguous attachment references" do
    assert {:error, {:invalid_pdf_input, %{operation: :extract}}} =
             Attachments.extract("bad", "example")

    file = %{filename: "ok.txt", bytes: "ok", relationship: :unknown, association: :document}
    assert {:error, {:invalid_attachment, _}} = Attachments.embed(pdf(), [file], pdf_version: 2)

    for declaration <- ["3", "[<< /AFRelationship /Data >>]", "[99 0 R]", "5 0 R"] do
      source = pdf(catalog: "/AF #{declaration}", objects: ["5 0 R"])
      assert {:error, {:invalid_pdf_input, _}} = Attachments.list(source)
    end

    source =
      pdf(
        catalog: "/Names << /EmbeddedFiles << /Names [(first) 5 0 R (second) 6 0 R] >> >>",
        objects: [
          "<< /F (same.txt) /EF << /F 7 0 R >> >>",
          "<< /F (same.txt) /EF << /F 8 0 R >> >>",
          stream("first"),
          stream("second")
        ]
      )

    assert {:error, {:invalid_attachment, %{message: "embedded filename is ambiguous"}}} =
             Attachments.extract(source, "same.txt")

    assert {:error, {:unsupported_pdf_feature, %{source: "merge input 2", message: message}}} =
             Merge.merge([pdf(), source])

    assert message =~ "same.txt"

    source =
      pdf(
        catalog: "/AF [5 0 R]",
        objects: ["<< /F (bad) /AFRelationship /Data /EF 6 0 R >>", "6 0 R"]
      )

    assert {:error, {:invalid_pdf_input, _}} = Attachments.list(source)
    assert {:ok, _} = Transform.pick_pages(pdf(catalog: "/AF []"), [1])

    source =
      pdf(
        catalog: "/Names << /EmbeddedFiles << /Names [(a.txt) 5 0 R] >> >>",
        objects: ["<< /F (a.txt) /AFRelationship (Data) /EF << /F 6 0 R >> >>", stream("a")]
      )

    assert {:error, {:invalid_attachment, %{message: message}}} = Attachments.list(source)
    assert message =~ "/AFRelationship"
  end

  test "retains an annotation association and validates it against exact version targets" do
    objects = [
      "<< /Type /Annot /Subtype /Link /Rect [0 0 50 50] /A << /S /URI /URI (https://example.org/) >> /AF [6 0 R] >>",
      "<< /Type /Filespec /F (link.txt) /AFRelationship /Supplement /EF << /F 7 0 R >> >>",
      stream("association")
    ]

    source = pdf(version: "2.0", second_page: "/Annots [5 0 R]", objects: objects)

    assert {:error, {:unsupported_pdf_feature, %{stage: :version}}} =
             Transform.pick_pages(source, [2])

    assert {:ok, rebuilt} = Transform.pick_pages(source, [2], pdf_version: 2)
    context = read(rebuilt)
    [page] = context.pages
    [annotation] = page.dictionary["Annots"]
    assert {:ok, %{"AF" => [file]}} = PdfValidator.dictionary(context.document, annotation)

    assert {:ok, %{"AFRelationship" => {:name, "Supplement"}}} =
             PdfValidator.dictionary(context.document, file)

    one = %{filename: "one.txt", bytes: "one", association: :document, relationship: :schema}
    two = %{one | filename: "two.txt"}
    assert {:ok, pdf} = Attachments.embed(pdf(), [one, two], pdf_version: 2)

    assert {:ok, [%{associations: [:document]}, %{associations: [:document]}]} =
             Attachments.list(pdf)
  end

  test "tagged table cells retain resolved spans and header scopes across page breaks" do
    for version <- [1, 2], rowspan <- [0, 2, 5] do
      html = """
      <style>tbody tr {height:34pt}</style>
      <table><thead><tr><th scope="cOl" colspan="02">Columns</th></tr></thead>
      <tbody><tr><th scope="RoW" rowspan="#{rowspan}">Group</th><td>First</td></tr>
      <tr hidden><td>Hidden</td></tr><tr><td>Second</td></tr></tbody>
      <tbody><tr><td rowspan="4" colspan="2">Last group</td></tr></tbody></table>
      """

      assert {:ok, pdf} =
               HtmlToPdf.render(html,
                 tagged: true,
                 lang: "en",
                 pdf_version: version,
                 page_size: {180, 102},
                 margin: 12
               )

      context = read(pdf)
      assert length(context.pages) > 1
      owner = {:name, "Table"}

      assert table_cell_attributes(context) == [
               {"TH", %{"O" => owner, "ColSpan" => 2, "Scope" => {:name, "Column"}}},
               {"TH", %{"O" => owner, "RowSpan" => 2, "Scope" => {:name, "Row"}}},
               {"TD", nil},
               {"TD", nil},
               {"TD", %{"O" => owner, "ColSpan" => 2}}
             ]
    end
  end

  test "nested clipped cells keep separate PDF attributes" do
    html = """
    <table><tbody><tr><td rowspan="7"><table><tr><th rowspan="4" scope="COL">Inner</th></tr>
    </table></td><td>First</td></tr><tr><td>Second</td></tr></tbody>
    <tbody><tr><td rowspan="4">Last</td></tr></tbody></table>
    """

    for version <- [1, 2] do
      assert {:ok, pdf} = HtmlToPdf.render(html, tagged: true, lang: "en", pdf_version: version)
      context = read(pdf)

      expected = [
        {"TD", %{"O" => {:name, "Table"}, "RowSpan" => 2}},
        {"TH", %{"O" => {:name, "Table"}, "Scope" => {:name, "Column"}}},
        {"TD", nil},
        {"TD", nil},
        {"TD", nil}
      ]

      assert table_cell_attributes(context) == expected
      assert {:ok, selected} = Transform.pick_pages(pdf, [1], pdf_version: version)
      assert table_cell_attributes(read(selected)) == expected
    end
  end

  test "tags labeled static controls, table headers, blank pages and the PDF 2.0 grouping roles" do
    png =
      File.read!(
        NativeElixirPdfUtilities.TestSupport.Paths.fixture(
          "html_to_pdf/browser_parity/assets/initial-small.png"
        )
      )

    html = """
    <aside><blockquote><p>Quoted text</p></blockquote></aside>
    <table><tr><th scope="row" rowspan="2">Group</th><td>A</td></tr><tr><td>B</td></tr></table>
    <p hidden>Hidden content</p><img src="chart.png" alt="">
    <label><b>Label</b><input name="static" value="Sample"></label>
    """

    assert {:ok, pdf} =
             HtmlToPdf.render(html,
               tagged: true,
               lang: "i-default",
               pdf_version: 2,
               forms: :static,
               assets: %{"chart.png" => {:bytes, png}}
             )

    context = read(pdf)

    assert Enum.any?(
             Map.values(context.document.objects),
             &match?(%{value: %{"S" => {:name, "Span"}, "Alt" => {:string, "Label"}}}, &1)
           )

    assert Enum.any?(
             Map.values(context.document.objects),
             &match?(%{value: %{"A" => %{"Scope" => {:name, "Row"}, "RowSpan" => 2}}}, &1)
           )

    assert {:ok, blank} = HtmlToPdf.render("<div></div>", tagged: true, lang: "x-example")
    assert [page] = read(blank).pages
    refute Map.has_key?(page.dictionary, "StructParents")
    assert {:error, {:invalid_options, _}} = HtmlToPdf.render("<p>x</p>", tagged: true, lang: :en)

    styles = %{display: :none}

    tree = %{
      children: [
        %{type: :element, tag: "title", style: %{}, children: []},
        %{type: :element, tag: "p", style: styles, children: []},
        %{type: :processing_instruction}
      ]
    }

    assert SemanticStructure.prepare(tree, tagged: true) == tree
  end

  test "plain drawing boxes ignore private tagged-content metadata" do
    box = %{
      type: :rect,
      x: 0,
      y: 0,
      width: 20,
      height: 10,
      fill_color: {0, 1, 0},
      stroke_color: nil,
      stroke_width: 0,
      border_radius: 0
    }

    page = %{size: {100, 100}, boxes: [box]}
    assert {:ok, plain} = PdfWriter.render([page], compress_streams: false)

    assert {:ok, ^plain} =
             PdfWriter.render([%{page | boxes: [Map.put(box, :pdf_marked, :artifact)]}],
               compress_streams: false
             )
  end

  test "diagnoses tagged content inside a composited CSS group" do
    assert {:error, {:unsupported_pdf_feature, %{stage: :structure, message: message}}} =
             HtmlToPdf.render("<p style='opacity: 0.5'>Composited text</p>",
               tagged: true,
               lang: "en"
             )

    assert message =~ "composited CSS group"
  end

  test "requires semantic annotation bindings in the final tagged revision" do
    assert [%{boxes: [%{type: :drawing_group_start}]}] =
             TaggedPdfWriter.prepare_pages([%{boxes: [%{type: :drawing_group_start}]}],
               tagged: true
             )

    assert {:error, {:unsupported_pdf_feature, %{stage: :structure}}} =
             TaggedPdfWriter.finish(pdf(), [], [], tagged: true)

    assert {:ok, draft} = HtmlToPdf.render("<a href='https://example.org/'>Valid link</a>")
    empty = [%{size: {612, 792}, boxes: []}]

    assert {:error, {:unsupported_pdf_feature, %{message: message}}} =
             TaggedPdfWriter.finish(draft, empty, [], tagged: true, lang: "en")

    assert message =~ "annotations do not match"

    box = %{
      type: :link_region,
      x: 10,
      y: 10,
      width: 60,
      height: 12,
      link_url: "https://example.org/"
    }

    page = %{size: {612, 792}, boxes: [box]}

    assert {:error, {:unsupported_pdf_feature, %{stage: :structure, message: message}}} =
             TaggedPdfWriter.finish(draft, [page], [], tagged: true, lang: "en")

    assert message =~ "HTML Link structure"
  end

  defp table_cell_attributes(context) do
    walk = fn walk, kids ->
      Enum.flat_map(List.wrap(kids), fn kid ->
        case Reader.resolve(context.document, kid) do
          {:ok, %{"S" => {:name, role}, "K" => children} = element} ->
            cell = if role in ["TH", "TD"], do: [{role, element["A"]}], else: []
            cell ++ walk.(walk, children)

          _ ->
            []
        end
      end)
    end

    {:ok, root} = Reader.dictionary(context.document, context.catalog["StructTreeRoot"])
    walk.(walk, root["K"])
  end

  defp read(pdf) do
    assert {:ok, context} = Reader.read_validated(pdf)
    context
  end

  defp pdf(options \\ []) do
    objects =
      [
        "<< /Type /Catalog /Pages 2 0 R #{options[:catalog]} >>",
        "<< /Type /Pages /Kids [3 0 R 4 0 R] /Count 2 >>",
        "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 200 100] >>",
        "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 200 100] #{options[:second_page]} >>"
      ] ++ Keyword.get(options, :objects, [])

    header = "%PDF-#{options[:version] || "1.7"}\n"

    {entries, {xref, body}} =
      Enum.map_reduce(Enum.with_index(objects, 1), {byte_size(header), header}, fn {value, id},
                                                                                   {offset, body} ->
        object = "#{id} 0 obj\n#{value}\nendobj\n"
        entry = String.pad_leading(Integer.to_string(offset), 10, "0") <> " 00000 n \n"
        {entry, {offset + byte_size(object), body <> object}}
      end)

    size = length(objects) + 1

    IO.iodata_to_binary([
      body,
      "xref\n0 #{size}\n0000000000 65535 f \n",
      entries,
      "trailer\n<< /Size #{size} /Root 1 0 R #{options[:trailer]} >>\nstartxref\n#{xref}\n%%EOF\n"
    ])
  end

  defp stream(bytes, entries \\ "") do
    "<< /Length #{byte_size(bytes)} #{entries} >>\nstream\n#{bytes}\nendstream"
  end
end
