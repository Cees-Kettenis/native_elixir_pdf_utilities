defmodule NativeElixirPdfUtilities.IncrementalVersionTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{
    Annotations,
    Attachments,
    Forms,
    HtmlToPdf,
    Info,
    Limits,
    Outlines,
    Stamp,
    Text
  }

  alias NativeElixirPdfUtilities.Pdf.Reader

  test "metadata revisions upgrade legacy files and preserve the previous bytes" do
    source = pdf("1.4")

    for options <- [[], [pdf_version: 1], [pdf_version: 2]] do
      expected = if options == [pdf_version: 2], do: "2.0", else: "1.7"
      assert {:ok, updated} = Info.put(source, %{title: "Révision"}, options)
      assert_revision(source, updated, expected)
      assert {:ok, %{title: "Révision"}} = Info.get(updated)

      assert {:ok, %{catalog: %{"Version" => {:name, ^expected}}, document: document}} =
               Reader.read_validated(updated)

      if expected == "2.0" do
        assert [{:hex, <<_::128>>}, {:hex, <<_::128>>}] = document.trailer["ID"]
      end
    end
  end

  test "incremental upgrades preserve the version required by a retained XMP accessibility claim" do
    namespace = "http://www.aiim.org/pdfua/ns/id/"

    for claim <- [
          ~s(xmlns:ua="#{namespace}" ua:part="1"/>),
          ~s(xmlns:ua="#{namespace}"><ua:part>1</ua:part></rdf:Description>)
        ] do
      xml =
        ~s(<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"><rdf:Description rdf:about="" #{claim}</rdf:RDF>)

      source =
        pdf("1.7",
          catalog: "/Metadata 4 0 R",
          objects: [stream(xml, "/Type /Metadata /Subtype /XML")]
        )

      assert {:ok, ^source} = Info.put(source, %{})
      assert {:ok, updated} = Info.put(source, %{title: "Review"})
      assert_revision(source, updated, "1.7")

      for result <- [
            Info.put(source, %{}, pdf_version: 2),
            Info.put(source, %{title: "Review"}, pdf_version: 2),
            Outlines.put(source, [%{title: "First", page: 1}], pdf_version: 2)
          ] do
        assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} = result
        assert message =~ "PDF/UA-1 claim requires PDF 1.7"
      end
    end

    for body <- ["null", stream("opaque application metadata", "/Type /Metadata /Subtype /XML")] do
      source = pdf("1.7", catalog: "/Metadata 4 0 R", objects: [body])
      assert {:ok, updated} = Info.put(source, %{}, pdf_version: 2)
      assert_revision(source, updated, "2.0")
    end
  end

  test "rubber stamp appearances respect imported font embedding claims" do
    stamp = %{type: :stamp, rect: [0, 0, 80, 16], name: "Approved", contents: "Approved"}

    for {urn, part} <- [{"pdfua", 1}, {"pdfa", 2}] do
      packet =
        ~s(<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"><rdf:Description xmlns:id="http://www.aiim.org/#{urn}/ns/id/" id:part="#{part}"/></rdf:RDF>)

      source =
        pdf("1.7",
          catalog: "/Metadata 4 0 R",
          objects: [stream(packet, "/Type /Metadata /Subtype /XML")]
        )

      assert {:error, {:unsupported_pdf_feature, %{message: message}}} =
               Annotations.add(source, 1, stamp)

      assert message =~ "unembedded font"
    end

    source =
      pdf("1.7",
        catalog: "/Metadata 4 0 R",
        objects: [
          stream(
            ~s(<metadata xmlns:pdfaid="http://www.aiim.org/pdfa/ns/id/" pdfaid:part="unspecified"/>),
            "/Type /Metadata /Subtype /XML"
          )
        ]
      )

    assert {:ok, _} = Annotations.add(source, 1, stamp)

    broken =
      pdf("1.7",
        catalog: "/Metadata 4 0 R",
        objects: [stream("invalid", "/Type /Metadata /Subtype /XML /Filter /FlateDecode")]
      )

    assert {:error, _} = Annotations.add(broken, 1, stamp)
  end

  test "empty edits honor omission, matching, higher and lower explicit targets" do
    legacy = pdf("1.4")
    assert {:ok, ^legacy} = Info.put(legacy, %{})
    assert {:ok, upgraded} = Info.put(legacy, %{}, pdf_version: 1)
    assert_revision(legacy, upgraded, "1.7")
    assert {:ok, ^upgraded} = Info.put(upgraded, [], pdf_version: 1)
    assert {:ok, version_two} = Info.put(upgraded, [], pdf_version: 2)
    assert_revision(upgraded, version_two, "2.0")
    assert {:ok, ^version_two} = Info.put(version_two, %{}, pdf_version: 2)
    assert {:ok, ^version_two} = Info.put(version_two, %{})

    for fields <- [%{}, %{title: "Edited"}] do
      assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
               Info.put(version_two, fields, pdf_version: 1)

      assert message =~ "PDF 2.0" and message =~ "PDF 1.7"
    end
  end

  test "a title edit detects PDF 2.0 from the header or active catalog and writes XMP" do
    for source <- [pdf("2.0"), pdf("1.7", catalog: "/Version /2.0")] do
      assert {:ok, edited} = Info.put(source, %{title: "Révision"})
      assert_revision(source, edited, "2.0")
      assert {:ok, %{title: "Révision"}} = Info.get(edited)
      assert {:ok, context} = Reader.read_validated(edited)
      assert {:ref, _} = context.catalog["Metadata"]
      assert is_nil(context.document.trailer["Info"])
    end
  end

  test "a matching PDF 2.0 target repairs missing identifiers in one minimal revision" do
    source = pdf("2.0", catalog: "/PageMode /UseNone")

    assert {:ok, ^source} = Info.put(source, %{})
    assert {:ok, repaired} = Info.put(source, %{}, pdf_version: 2)
    assert_revision(source, repaired, "2.0")

    assert {:ok, before} = Reader.read_validated(source)
    assert {:ok, after_repair} = Reader.read_validated(repaired)
    assert before.catalog == after_repair.catalog
    assert before.pages == after_repair.pages
    assert before.document.trailer["Size"] == after_repair.document.trailer["Size"]
    assert after_repair.document.xref_revisions == 2
    assert [{:hex, <<_::128>>}, {:hex, <<_::128>>}] = after_repair.document.trailer["ID"]
    assert {:ok, ^repaired} = Info.put(repaired, %{}, pdf_version: 2)

    assert {:ok, edited} = Info.put(source, %{title: "Repair and edit"}, pdf_version: 2)
    assert_revision(source, edited, "2.0")
    assert {:ok, %{title: "Repair and edit"}} = Info.get(edited)

    assert {:ok, %{trailer: %{"ID" => [{:hex, <<_::128>>}, {:hex, <<_::128>>}]}}} =
             Reader.probe(edited)
  end

  test "repairs PDF 2.0 identifiers that resolve to PDF null" do
    for {entry, objects} <- [
          {"null", []},
          {"4 0 R", ["null"]},
          {"4 0 R", ["5 0 R", "null"]},
          {"99 0 R", []}
        ] do
      source = pdf("2.0", trailer: "/ID #{entry}", objects: objects)
      assert {:ok, repaired} = Info.put(source, %{}, pdf_version: 2)
      assert_revision(source, repaired, "2.0")

      assert {:ok, %{trailer: %{"ID" => [{:hex, <<_::128>>}, {:hex, <<_::128>>}]}}} =
               Reader.probe(repaired)
    end
  end

  test "resolves the active indirect identifier and keeps the first ID across revisions" do
    for {entry, objects} <- [
          {"[(permanent-id-123) (old-id-123456789)]", []},
          {"4 0 R", ["[(permanent-id-123) (old-id-123456789)]"]},
          {"4 0 R", ["[5 0 R (old-id-123456789)]", "(permanent-id-123)"]}
        ] do
      source = pdf("1.4", catalog: "/Version /2.0", trailer: "/ID #{entry}", objects: objects)
      assert {:ok, ^source} = Info.put(source, %{}, pdf_version: 2)
      assert {:ok, first_edit} = Info.put(source, %{title: "First"}, pdf_version: 2)
      assert_revision(source, first_edit, "2.0")

      assert {:ok, %{trailer: %{"ID" => [{:string, "permanent-id-123"}, {:hex, first_id}]}}} =
               Reader.probe(first_edit)

      assert {:ok, second_edit} = Info.put(first_edit, %{title: "First"}, pdf_version: 2)
      assert_revision(first_edit, second_edit, "2.0")

      assert {:ok, %{trailer: %{"ID" => [{:string, "permanent-id-123"}, {:hex, second_id}]}}} =
               Reader.probe(second_edit)

      assert byte_size(first_id) == 16 and byte_size(second_id) == 16
      refute first_id == second_id
    end
  end

  test "malformed identifiers are diagnosed for edits and matching explicit empty edits" do
    for {entry, objects} <- [
          {"[(first)]", []},
          {"[/First (old)]", []},
          {"[(first) /Old]", []},
          {"4 0 R", ["4 0 R"]},
          {"[99 0 R (old)]", []},
          {"[(first) null]", []}
        ] do
      source = pdf("2.0", trailer: "/ID #{entry}", objects: objects)
      assert {:ok, ^source} = Info.put(source, %{})

      for patch <- [%{}, %{title: "Ordinary edit"}] do
        assert {:error, {:invalid_pdf_input, %{message: message}}} =
                 Info.put(source, patch, pdf_version: 2)

        assert message =~ "/ID"
      end
    end
  end

  test "PDF 2.0 requires at least 16 bytes in each existing identifier" do
    for pair <- ["[(permanent) (old-id-123456789)]", "[(permanent-id-123) (old)]"],
        patch <- [%{}, %{author: "Edited"}] do
      source = pdf("1.7", catalog: "/Version /2.0", trailer: "/ID #{pair}")

      assert {:error, {:invalid_pdf_input, %{message: message}}} =
               Info.put(source, patch, pdf_version: 2)

      assert message =~ "/ID" and message =~ "16 bytes"
    end
  end

  test "legacy upgrades preserve the permanent ID when it fits PDF 2.0" do
    source = pdf("1.7", trailer: "/ID [(permanent) (old-id-123456789)]")
    assert {:ok, ^source} = Info.put(source, %{}, pdf_version: 1)

    for patch <- [%{}, %{author: "Edited"}] do
      assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
               Info.put(source, patch, pdf_version: 2)

      assert message =~ "/ID" and message =~ "16 bytes"
    end

    source = pdf("1.7", trailer: "/ID [(permanent-id-1234) (old)]")
    assert {:ok, updated} = Info.put(source, %{}, pdf_version: 2)
    assert_revision(source, updated, "2.0")

    assert {:ok, %{trailer: %{"ID" => [{:string, "permanent-id-1234"}, {:hex, <<_::128>>}]}}} =
             Reader.probe(updated)
  end

  test "upgrades diagnose retained legacy metadata that PDF 2.0 would reinterpret" do
    # PDFDocEncoding for ï»¿Hello. PDF 2.0 reads the same prefix as a UTF-8 BOM.
    for {body, extra} <- [{"<EFBBBF48656C6C6F>", []}, {"5 0 R", ["(\\357\\273\\277Hello)"]}] do
      source = pdf("1.7", trailer: "/Info 4 0 R", objects: ["<< /Title #{body} >>" | extra])
      assert {:ok, ^source} = Info.put(source, %{}, pdf_version: 1)

      for result <- [
            Info.put(source, %{}, pdf_version: 2),
            Info.put(source, %{author: "Edited"}, pdf_version: 2),
            Outlines.put(source, [{"Chapter", 1}], pdf_version: 2)
          ] do
        assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} = result
        assert message =~ "/Info /Title" and message =~ "UTF-8"
      end

      assert {:ok, updated} = Info.put(source, %{title: "Replacement"}, pdf_version: 2)
      assert_revision(source, updated, "2.0")
      assert {:ok, %{title: "Replacement"}} = Info.get(updated)

      assert {:ok, removed} = Info.put(source, %{title: nil}, pdf_version: 2)
      assert_revision(source, removed, "2.0")
      assert {:ok, %{title: nil}} = Info.get(removed)
    end
  end

  test "validates effective metadata on upgrade and accepts existing PDF 2.0 UTF-8" do
    source = pdf("1.7", trailer: "/Info 99 0 R")
    assert {:ok, updated} = Outlines.put(source, [{"Chapter", 1}], pdf_version: 2)
    assert_revision(source, updated, "2.0")

    source =
      pdf("1.7", trailer: "/Info 4 0 R", objects: ["<< /Title 5 0 R >>", "5 0 R"])

    assert {:error, {:invalid_pdf_input, %{stage: :resolution, message: message}}} =
             Outlines.put(source, [{"Chapter", 1}], pdf_version: 2)

    assert message =~ "cycle"

    source =
      pdf("2.0",
        trailer: "/Info 4 0 R /ID [(permanent-id-123) (old-id-123456789)]",
        objects: ["<< /Title <EFBBBF48656C6C6F> >>"]
      )

    assert {:ok, ^source} = Info.put(source, %{}, pdf_version: 2)
    assert {:ok, updated} = Info.put(source, %{author: "Edited"}, pdf_version: 2)
    assert {:ok, %{title: "Hello", author: "Edited"}} = Info.get(updated)
  end

  test "upgrades diagnose retained bookmark titles, including nested indirect titles" do
    source =
      pdf("1.7",
        catalog: "/Outlines 4 0 R",
        objects: [
          "<< /Type /Outlines /First 5 0 R /Last 5 0 R /Count 3 >>",
          "<< /Title (Parent) /Parent 4 0 R /First 6 0 R /Last 7 0 R /Count 2 >>",
          "<< /Title (First child) /Parent 5 0 R /Next 7 0 R /Dest [3 0 R /Fit] >>",
          "<< /Title 8 0 R /Parent 5 0 R /Prev 6 0 R /Dest [3 0 R /Fit] >>",
          "(\\357\\273\\277Hello)"
        ]
      )

    file = %{filename: "new.txt", bytes: "new"}

    for result <- [
          Info.put(source, %{}, pdf_version: 2),
          Attachments.embed(source, [file], pdf_version: 2),
          Outlines.automatic(source, pdf_version: 2)
        ] do
      assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} = result
      assert message =~ "/Outlines" and message =~ "/Title" and message =~ "UTF-8"
    end

    assert {:ok, ^source} = Info.put(source, %{}, pdf_version: 1)
    assert {:ok, updated} = Outlines.put(source, [{"Replacement", 1}], pdf_version: 2)
    assert_revision(source, updated, "2.0")
    assert {:ok, [%{title: "Replacement", page: 1}]} = Outlines.get(updated)

    assert {:ok, removed} = Outlines.put(source, [], pdf_version: 2)
    assert_revision(source, removed, "2.0")
    assert {:ok, []} = Outlines.get(removed)
  end

  test "upgrades diagnose retained attachment text in the embedded-file name tree" do
    file = %{filename: "new.txt", bytes: "new", description: "Résumé"}

    for {field, suffix} <- [{"Desc", "Hello"}, {"UF", "old.txt"}] do
      bytes = <<0xEF, 0xBB, 0xBF>> <> suffix

      source =
        pdf("1.7",
          catalog: "/Names 4 0 R",
          objects: [
            "<< /EmbeddedFiles 5 0 R >>",
            "<< /Kids [6 0 R] >>",
            "<< /Limits [(old.txt) (old.txt)] /Names [(old.txt) 7 0 R] >>",
            "<< /Type /Filespec /F (old.txt) /#{field} 8 0 R /EF << /F 9 0 R >> >>",
            "<#{Base.encode16(bytes)}>",
            stream("old", "/Type /EmbeddedFile")
          ]
        )

      for result <- [
            Info.put(source, %{}, pdf_version: 2),
            Attachments.embed(source, [file], pdf_version: 2)
          ] do
        assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} = result
        assert message =~ "/EmbeddedFiles" and message =~ "/#{field}" and message =~ "UTF-8"
      end

      assert {:ok, updated} = Attachments.embed(source, [file], pdf_version: 1)
      assert_revision(source, updated, "1.7")
      assert {:ok, %{objects: %{{8, 0} => %{value: {:hex, ^bytes}}}}} = Reader.read(updated)
    end
  end

  test "upgrades preserve compatible embedded-file descriptions and accept newly written UTF-8" do
    file = %{filename: "données.txt", bytes: "old", description: "Données"}
    assert {:ok, source} = Attachments.embed(pdf("1.7"), [file])
    assert {:ok, upgraded} = Info.put(source, %{}, pdf_version: 2)
    assert_revision(source, upgraded, "2.0")

    assert {:ok, [%{filename: "données.txt", description: "Données"}]} =
             Attachments.list(upgraded)

    file = %{filename: "new.txt", bytes: "new", description: "Résumé"}
    assert {:ok, updated} = Attachments.embed(source, [file], pdf_version: 2)
    assert_revision(source, updated, "2.0")

    assert {:ok, files} = Attachments.list(updated)

    assert Map.new(files, &{&1.filename, &1.description}) == %{
             "données.txt" => "Données",
             "new.txt" => "Résumé"
           }
  end

  test "upgrades allow an embedded-file name tree that resolves to PDF null" do
    for {entry, objects} <- [{"null", []}, {"4 0 R", ["null"]}, {"99 0 R", []}] do
      source = pdf("1.7", catalog: "/Names << /EmbeddedFiles #{entry} >>", objects: objects)
      assert {:ok, upgraded} = Info.put(source, %{}, pdf_version: 2)
      assert_revision(source, upgraded, "2.0")
    end

    source =
      pdf("1.7",
        catalog: "/Names << /EmbeddedFiles 4 0 R >>",
        objects: [
          "<< /Names null /Kids [5 0 R] >>",
          "<< /Limits [(old.txt) (old.txt)] /Names [(old.txt) 6 0 R] /Kids 7 0 R >>",
          "<< /Type /Filespec /F (old.txt) /Desc (Existing) /EF << /F 8 0 R >> >>",
          "null",
          stream("old", "/Type /EmbeddedFile")
        ]
      )

    assert {:ok, upgraded} = Info.put(source, %{}, pdf_version: 2)
    assert_revision(source, upgraded, "2.0")
    assert {:ok, [%{filename: "old.txt", description: "Existing"}]} = Attachments.list(upgraded)
  end

  test "upgrades also diagnose text on retained file attachment annotations" do
    for {field, bytes} <- [{"Desc", "EFBBBF48656C6C6F"}, {"UF", "EFBBBF6F6C642E747874"}] do
      source =
        pdf("1.7",
          page: "/Annots [4 0 R]",
          objects: [
            "<< /Type /Annot /Subtype /FileAttachment /Rect [0 0 0 0] /FS 5 0 R >>",
            "<< /Type /Filespec /F (old.txt) /#{field} <#{bytes}> /EF << /F 6 0 R >> >>",
            stream("old", "/Type /EmbeddedFile")
          ]
        )

      assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
               Info.put(source, %{}, pdf_version: 2)

      assert message =~ "/FileAttachment" and message =~ "/FS /#{field}"
    end
  end

  test "outline title checks stop at a cycle or traversal limit" do
    catalog = "/Outlines 4 0 R"
    root = "<< /Type /Outlines /First 5 0 R /Last 5 0 R >>"
    source = pdf("1.7", catalog: catalog, objects: [root, "<< /Title (Cyclic) /Next 5 0 R >>"])

    assert {:error, {:invalid_pdf_input, %{stage: :outlines, message: message}}} =
             Info.put(source, %{}, pdf_version: 2)

    assert message =~ "cycle"

    last = 5 + Limits.get(:max_depth)
    entries = Enum.map(5..(last - 1), &"<< /Title (Child) /First #{&1 + 1} 0 R >>")
    source = pdf("1.7", catalog: catalog, objects: [root | entries] ++ ["<< /Title (Last) >>"])

    assert {:error, {:resource_limit_exceeded, %{stage: :limits, message: message}}} =
             Info.put(source, %{}, pdf_version: 2)

    assert message =~ "outline"
  end

  test "retains the resolution limit diagnostic for long indirect identifier chains" do
    last = 4 + Limits.get(:max_depth)
    objects = Enum.map(5..last, &"#{&1} 0 R") ++ ["[(first) (last)]"]
    source = pdf("2.0", trailer: "/ID 4 0 R", objects: objects)

    assert {:error, {:resource_limit_exceeded, %{stage: :limits}}} =
             Info.put(source, %{}, pdf_version: 2)
  end

  test "upgrading checks retained annotations and unknown extension declarations" do
    with_note =
      pdf("1.7",
        page: "/Annots [4 0 R]",
        objects: ["<< /Type /Annot /Subtype /Text /Rect [10 10 30 30] /Contents (note) >>"]
      )

    assert {:ok, _} = Info.put(with_note, %{title: "Same version"})

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
             Info.put(with_note, %{}, pdf_version: 2)

    assert message =~ "page 1" and message =~ "/Text" and message =~ "/AP"

    extended =
      pdf("1.7", catalog: "/Extensions << /ACME << /BaseVersion /1.7 /ExtensionLevel 1 >> >>")

    assert {:ok, _} = Info.put(extended, %{title: "Same version"})

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
             Info.put(extended, %{}, pdf_version: 2)

    assert message =~ "/Extensions"
  end

  test "all stamp operations append at the selected effective version" do
    source = pdf("1.4")

    for {stamp, fragment} <- [
          {&Stamp.text(&1, "APPROVED", &2), "APPROVED"},
          {&Stamp.watermark(&1, "DRAFT", &2), "DRAFT"},
          {&Stamp.page_numbers/2, "Page 1 of 1"}
        ] do
      assert {:ok, ordinary} = stamp.(source, [])
      assert_revision(source, ordinary, "1.7")
      assert {:ok, explicit} = stamp.(source, pdf_version: 2)
      assert_revision(source, explicit, "2.0")
      assert {:ok, restamped} = stamp.(explicit, [])
      assert_revision(explicit, restamped, "2.0")
      assert {:ok, text} = Text.extract(restamped, layout: false)
      assert text =~ fragment

      assert {:error, {:unsupported_pdf_feature, %{stage: :version}}} =
               stamp.(explicit, pdf_version: 1)
    end
  end

  test "overlay checks retained graphics-state dependencies against its target" do
    artwork =
      pdf("2.0",
        page: "/Resources << /ExtGState << /GS1 4 0 R >> >> /Contents 5 0 R",
        objects: ["<< /UseBlackPtComp /ON >>", stream("/GS1 gs", "")]
      )

    source = pdf("1.4")

    for options <- [[], [pdf_version: 1]] do
      assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
               Stamp.overlay(source, artwork, options)

      assert message =~ "/UseBlackPtComp"
    end

    assert {:ok, updated} = Stamp.overlay(source, artwork, pdf_version: 2, opacity: 0.5)
    assert_revision(source, updated, "2.0")
    assert {:ok, restamped} = Stamp.overlay(updated, artwork)
    assert_revision(updated, restamped, "2.0")
    assert {:ok, document} = Reader.read(restamped)

    assert Enum.any?(document.objects, fn {_, object} ->
             object.value == %{"UseBlackPtComp" => {:name, "ON"}}
           end)
  end

  test "overlay keeps a matching output intent and diagnoses incompatible page color contexts" do
    intent = "<< /Type /OutputIntent /S /GTS_PDFX /OutputConditionIdentifier (press) >>"
    source = pdf("1.4", catalog: "/OutputIntents [4 0 R]", objects: [intent])
    artwork = pdf("2.0", page: "/OutputIntents [4 0 R]", objects: [intent])

    for family <- [1, 2] do
      assert {:ok, updated} = Stamp.overlay(source, artwork, pdf_version: family)

      assert {:ok, %{catalog: %{"OutputIntents" => [{:ref, {4, 0}}]}}} =
               Reader.read_validated(updated)

      assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
               Stamp.overlay(pdf("1.4"), artwork, pdf_version: family)

      assert message =~ "/OutputIntents" and message =~ "target page 1"
    end

    malformed = pdf("1.7", catalog: "/OutputIntents /Invalid")

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
             Stamp.overlay(malformed, artwork)

    assert message =~ "/OutputIntents must be an array"
  end

  test "attachment filename and description use the selected PDF text encoding" do
    source = pdf("1.4")
    filename = "Résumé ภาพ.bin"
    description = "Pièce jointe 🗂"
    bytes = <<0, 1, 127, 255>>
    file = %{filename: filename, description: description, bytes: bytes}

    for {family, version, bom} <- [{1, "1.7", <<0xFE, 0xFF>>}, {2, "2.0", <<0xEF, 0xBB, 0xBF>>}] do
      assert {:ok, updated} = Attachments.embed(source, [file], pdf_version: family)
      assert_revision(source, updated, version)

      assert {:ok, [%{filename: ^filename, description: ^description, size: 4}]} =
               Attachments.list(updated)

      assert {:ok, document} = Reader.read(updated)

      assert [spec] =
               for(
                 {_, %{value: %{"Type" => {:name, "Filespec"}} = spec}} <- document.objects,
                 do: spec
               )

      assert %{"F" => {:hex, ^filename}, "UF" => {:hex, unicode}, "Desc" => {:hex, desc}} = spec
      assert String.starts_with?(unicode, bom) and String.starts_with?(desc, bom)
      assert {:ok, ^bytes} = Reader.decoded_stream(document, spec["EF"]["UF"])
      assert {:ok, ^updated} = Attachments.embed(updated, [], pdf_version: family)
    end

    source20 = pdf("1.7", catalog: "/Version /2.0")
    associated = Map.merge(file, %{association: :document, relationship: :data})
    assert {:ok, updated} = Attachments.embed(source20, [associated])
    assert_revision(source20, updated, "2.0")

    assert {:ok, [%{filename: ^filename, description: ^description, relationship: :data}]} =
             Attachments.list(updated)

    assert {:ok, ^bytes} = Attachments.extract(updated, filename)
    assert {:ok, ordinary} = Attachments.embed(source, [file])
    assert_revision(source, ordinary, "1.7")
  end

  test "form fill and flatten keep their version through readback and combined edits" do
    assert {:ok, source} =
             HtmlToPdf.render(~s(<form><input name="approver" value="Pending"></form>))

    assert {:ok, ^source} = Forms.fill(source, %{}, pdf_version: 1)
    assert {:ok, ^source} = Forms.flatten(source, fields: [], pdf_version: 1)
    assert {:ok, empty_upgrade} = Forms.fill(source, %{}, pdf_version: 2)
    assert_revision(source, empty_upgrade, "2.0")

    assert {:ok, filled} = Forms.fill(source, %{"approver" => "Approved"}, pdf_version: 2)
    assert_revision(source, filled, "2.0")
    assert {:ok, [%{name: "approver", value: "Approved"}]} = Forms.fields(filled)

    assert {:error, {:unsupported_pdf_feature, %{stage: :version}}} =
             Forms.flatten(filled, pdf_version: 1)

    assert {:ok, flattened} = Forms.flatten(filled)
    assert_revision(filled, flattened, "2.0")
    assert {:ok, []} = Forms.fields(flattened)
    assert {:ok, text} = Text.extract(flattened)
    assert text =~ "Approved"

    assert {:ok, combined} =
             Forms.fill(empty_upgrade, %{"approver" => "Signed"}, flatten: true)

    assert {:ok, %{trailer: %{"Prev" => previous}}} = Reader.probe(combined)

    {end_of_fill, size} =
      :binary.match(combined, "\n%%EOF\n", scope: {previous, byte_size(combined) - previous})

    intermediate = binary_part(combined, 0, end_of_fill + size)
    assert_revision(empty_upgrade, intermediate, "2.0")
    assert_revision(intermediate, combined, "2.0")
    assert {:ok, []} = Forms.fields(combined)
    assert {:ok, text} = Text.extract(combined)
    assert text =~ "Signed"
  end

  test "outline replacement and detection preserve destinations through version upgrades" do
    source = pdf("1.4")
    assert {:ok, updated} = Outlines.put(source, [{"Chapter", 1}], pdf_version: 2)
    assert_revision(source, updated, "2.0")
    assert {:ok, [%{title: "Chapter", page: 1}]} = Outlines.get(updated)

    assert {:error, {:unsupported_pdf_feature, %{stage: :version}}} =
             Outlines.put(updated, [], pdf_version: 1)

    assert {:ok, removed} = Outlines.put(updated, [])
    assert_revision(updated, removed, "2.0")
    assert {:ok, []} = Outlines.get(removed)
    assert {:ok, ^removed} = Outlines.put(removed, [], pdf_version: 2)

    assert {:ok, headings} = HtmlToPdf.render("<h1>Chapter</h1><p>Text for the chapter</p>")
    assert {:ok, detected} = Outlines.automatic(headings, pdf_version: 2)
    assert_revision(headings, detected, "2.0")
    assert {:ok, [%{title: "Chapter", page: 1}]} = Outlines.get(detected)
  end

  test "incremental APIs reject invalid version values and repeated options" do
    source = pdf("1.7")

    for call <- [
          &Info.put(source, %{}, &1),
          &Outlines.put(source, [], &1),
          &Outlines.automatic(source, &1),
          &Attachments.embed(source, [], &1),
          &Forms.fill(source, %{}, &1),
          &Forms.flatten(source, &1),
          &Stamp.text(source, "Stamp", &1),
          &Stamp.overlay(source, source, &1)
        ],
        options <- [[pdf_version: "2"], [pdf_version: nil], [pdf_version: 1, pdf_version: 2]] do
      assert {:error, {:invalid_options, %{stage: stage}}} = call.(options)
      assert stage in [:options, :forms]
    end
  end

  defp assert_revision(source, output, version) do
    assert byte_size(output) > byte_size(source)
    assert binary_part(output, 0, byte_size(source)) == source
    assert {:ok, %{xref_offset: previous}} = Reader.probe(source)
    assert {:ok, %{trailer: %{"Prev" => ^previous}}} = Reader.probe(output)
    assert {:ok, ^version} = Info.version(output)
  end

  defp pdf(version, opts \\ []) do
    objects =
      [
        "<< /Type /Catalog /Pages 2 0 R #{opts[:catalog]} >>",
        "<< /Type /Pages /Kids [3 0 R] /Count 1 >>",
        "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 200 100] #{opts[:page]} >>"
      ] ++ Keyword.get(opts, :objects, [])

    header = "%PDF-#{version}\n"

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
      "trailer\n<< /Size #{size} /Root 1 0 R #{opts[:trailer]} >>\nstartxref\n#{xref}\n%%EOF\n"
    ])
  end

  defp stream(bytes, entries) do
    "<< /Length #{byte_size(bytes)} #{entries} >>\nstream\n#{bytes}\nendstream"
  end
end
