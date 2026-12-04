defmodule NativeElixirPdfUtilities.DocumentProtectionTest do
  use ExUnit.Case, async: false

  alias NativeElixirPdfUtilities.{
    Annotations,
    Attachments,
    Forms,
    HtmlToPdf,
    Info,
    Limits,
    Merge,
    Outlines,
    Split,
    Stamp,
    Text,
    Transform
  }

  alias NativeElixirPdfUtilities.Pdf.{IncrementalWriter, Reader, StandardSecurity}
  alias NativeElixirPdfUtilities.TestSupport.Paths
  alias NativeElixirPdfUtilities.Validators.ModificationValidator

  @encryption [owner_password: "owner", user_password: "reader"]
  @note %{type: :text, contents: "Review", rect: [10, 10, 28, 28]}
  @form ~s(<div><input name="editable" value="Open"><input name="locked" value="Fixed"></div>)

  test "reads independently encrypted strings and streams with both password roles" do
    for {name, version} <- [
          {"rc4-r2", "1.4"},
          {"rc4-r3", "1.4"},
          {"aes128-r4", "1.7"},
          {"aes256-r5", "1.7"},
          {"aes256-r6", "2.0"}
        ] do
      pdf = fixture(name)
      assert Info.encrypted?(pdf) == {:ok, true}
      assert {:error, {:encrypted_pdf, %{stage: :encryption}}} = Text.extract(pdf)

      assert {:error, {:encrypted_pdf, diagnostic}} =
               Info.get(pdf, password: "incorrect secret")

      refute inspect(diagnostic) =~ "incorrect secret"

      for password <- ["reader", "owner"] do
        assert {:ok, ^version} = Info.version(pdf, password: password)
        assert {:ok, %{title: "Protected title"}} = Info.get(pdf, password: password)

        assert {:ok, %{title: "Protected title"}} =
                 Info.get(pdf, password: password, source: :prefer_xmp)

        assert {:ok, "Independent protected text"} = Text.extract(pdf, password: password)
        assert {:ok, %{objects: _}} = Reader.read(pdf, password: password)
        assert {:ok, validated} = Reader.read_validated(pdf, password: password)
        refute Map.has_key?(validated, :protection)
      end
    end
  end

  test "writes the selected AES revision and preserves it across incremental edits and rebuilds" do
    for {target, version, revision, crypt_filter_length} <- [{1, "1.7", 4, 16}, {2, "2.0", 6, 32}] do
      opts = [pdf_version: target, encryption: @encryption]
      assert {:ok, pdf} = HtmlToPdf.render(@form, opts)
      assert {:ok, ^version} = Info.version(pdf, password: "reader")
      assert {:ok, context} = Reader.read_context(pdf, "reader")
      assert %{role: :user, revision: ^revision} = context.protection
      dictionary = context.protection.dictionary
      assert dictionary["Length"] == crypt_filter_length * 8
      assert dictionary["CF"]["StdCF"]["Length"] == crypt_filter_length
      assert [first_id, initial_id] = context.document.trailer["ID"]
      assert first_id == initial_id

      assert {:ok, edited} =
               Info.put(pdf, %{title: "Reviewed"}, password: "owner", pdf_version: target)

      assert binary_part(edited, 0, byte_size(pdf)) == pdf
      assert {:ok, %{title: "Reviewed"}} = Info.get(edited, password: "reader")
      assert {:ok, edited_context} = Reader.read_context(edited, "reader")
      assert edited_context.protection.dictionary == context.protection.dictionary
      assert [^first_id, last_id] = edited_context.document.trailer["ID"]
      refute last_id == first_id

      assert {:ok, [rebuilt]} = Split.by_page(edited, password: "reader", pdf_version: target)
      assert {:ok, rebuilt_context} = Reader.read_context(rebuilt, "owner")
      assert rebuilt_context.protection.dictionary == context.protection.dictionary

      assert {:ok, [%{name: "editable", value: "Open"}, %{name: "locked", value: "Fixed"}]} =
               Forms.fields(rebuilt, password: "reader")
    end
  end

  test "mixed stream and embedded-file filters survive revisions and object remapping" do
    for {target, security_fixture} <- [{1, "aes128-r4"}, {2, "aes256-r6"}],
        encrypted_file? <- [false, true] do
      source = mixed_filter_pdf(target, security_fixture, encrypted_file?)
      opts = [password: "owner", pdf_version: target]
      assert {:ok, metadata} = Info.put(source, %{title: "Edited"}, opts)
      assert binary_part(metadata, 0, byte_size(source)) == source
      assert {:ok, %{title: "Edited"}} = Info.get(metadata, password: "reader")
      assert {:ok, [split]} = Split.by_page(source, opts)
      assert {:ok, selected} = Transform.pick_pages(source, [1], opts)

      assert {:ok, merged} =
               Merge.merge([{source, password: "owner"}],
                 pdf_version: target,
                 encryption: @encryption
               )

      assert {:ok, %{protection: original}} = Reader.read_context(source, "reader")

      for output <- [source, metadata, split, selected, merged] do
        assert {:ok, "attachment bytes"} =
                 Attachments.extract(output, "sample.txt", password: "reader")

        assert {:ok, context} = Reader.read_context(output, "reader")
        assert {:ok, pages} = Reader.dictionary(context.document, context.catalog["Pages"])
        assert {:ok, page} = Reader.dictionary(context.document, hd(pages["Kids"]))
        assert {:ok, "q Q"} = Reader.decoded_stream(context.document, page["Contents"])

        if output == merged do
          assert context.protection.stream_method == context.protection.embedded_method
        else
          assert context.protection.dictionary == original.dictionary
        end
      end
    end
  end

  test "reads AES-256 encryption dictionaries without a Length entry" do
    for name <- ["aes256-r5", "aes256-r6"] do
      original = fixture(name)
      assert [_] = :binary.matches(original, "/Length 256")
      # Keep all cross-reference offsets intact while omitting the key.
      pdf = :binary.replace(original, "/Length 256", String.duplicate(" ", 11))

      for password <- ["reader", "owner"] do
        assert {:ok, "Independent protected text"} = Text.extract(pdf, password: password)
      end
    end
  end

  test "rejects writes that cannot preserve PDF MAC integrity protection" do
    source = fixture("aes256-r6-mac")
    opts = [password: "owner", pdf_version: 2]
    assert {:ok, "Independent protected text"} = Text.extract(source, password: "reader")
    assert {:ok, ^source} = Info.put(source, %{}, opts)

    for result <- [
          Info.put(source, %{title: "Edited"}, opts),
          Annotations.add(source, 1, @note, opts),
          Transform.pick_pages(source, [1], opts),
          Split.by_page(source, opts),
          Merge.merge([{source, password: "owner"}], pdf_version: 2, encryption: @encryption)
        ] do
      assert {:error, {:unsupported_pdf_feature, %{stage: :encryption, message: message}}} =
               result

      assert message =~ "ISO/TS 32004 integrity protection"
    end
  end

  test "protected merges require an explicit output policy and owner authentication" do
    pdf = fixture("aes128-r4")
    inputs = [{pdf, password: "owner"}, {pdf, password: "owner"}]

    assert {:error, {:unsupported_pdf_feature, diagnostic}} = Merge.merge(inputs)
    assert diagnostic.message =~ "explicit output encryption"
    assert diagnostic.source == "merge input 1"

    assert {:error, {:unsupported_pdf_feature, %{stage: :permissions, message: message}}} =
             Merge.merge([{pdf, password: "reader"}], encryption: @encryption)

    assert message =~ "owner password"

    assert {:ok, merged} =
             Merge.merge([fixture("source") | inputs], pdf_version: 2, encryption: @encryption)

    assert {:ok, 3} = Info.page_count(merged, password: "reader")
    assert {:ok, %{protection: %{revision: 6}}} = Reader.read_context(merged, "owner")
    assert {:error, {:encrypted_pdf, _}} = Info.get(merged)
  end

  test "a rebuild needs owner authentication to change protection and rejects incompatible preservation" do
    revision6 = fixture("aes256-r6")

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
             Transform.pick_pages(revision6, [1], password: "reader")

    assert message =~ "AES-256"

    assert {:error, {:unsupported_pdf_feature, %{stage: :permissions}}} =
             Transform.pick_pages(revision6, [1], password: "reader", encryption: @encryption)

    assert {:ok, reprotected} =
             Transform.pick_pages(revision6, [1], password: "owner", encryption: @encryption)

    assert {:ok, %{protection: %{revision: 4}}} = Reader.read_context(reprotected, "reader")

    revision5 = fixture("aes256-r5")

    assert {:error, {:unsupported_pdf_feature, %{stage: :encryption, message: message}}} =
             Info.put(revision5, %{title: "Changed"}, password: "owner")

    assert message =~ "revision 5"
    assert {:ok, ^revision5} = Info.put(revision5, %{}, password: "owner", pdf_version: 1)

    extended = fixture("aes256-r6-extension")
    assert {:ok, revised} = Info.put(extended, %{title: "Updated"}, password: "owner")
    assert binary_part(revised, 0, byte_size(extended)) == extended
    assert {:ok, "1.7"} = Info.version(revised, password: "reader")
    assert {:ok, %{title: "Updated"}} = Info.get(revised, password: "reader")
  end

  test "enforces user permissions on extraction, assembly, fills and annotation edits" do
    assert {:ok, pdf} = HtmlToPdf.render(@form, encryption: @encryption ++ [permissions: []])
    opts = [password: "reader"]

    for failure <- [
          Text.extract(pdf, opts),
          Text.extract_spans(pdf, opts),
          Reader.read(pdf, opts),
          Reader.read_validated(pdf, opts),
          Split.by_page(pdf, opts),
          Transform.pick_pages(pdf, [1], opts),
          Merge.merge([{pdf, opts}], encryption: @encryption),
          Forms.fill(pdf, %{"editable" => "Denied"}, opts),
          Annotations.add(pdf, 1, @note, opts),
          Info.put(pdf, %{title: "Denied"}, opts),
          Attachments.extract(pdf, "a.txt", opts)
        ] do
      assert {:error, {:unsupported_pdf_feature, %{stage: :permissions, message: message}}} =
               failure

      assert message =~ "user permissions prohibit"
    end

    assert {:ok, [_]} = Split.by_page(pdf, password: "owner")
    assert {:ok, filled} = Forms.fill(pdf, %{"editable" => "Allowed"}, password: "owner")
    assert {:ok, noted} = Annotations.add(filled, 1, @note, password: "owner")
    assert {:ok, [%{contents: "Review"}]} = Annotations.list(noted, password: "reader")

    assert {:ok, fillable} =
             HtmlToPdf.render(@form, encryption: @encryption ++ [permissions: [:fill_forms]])

    assert {:ok, filled} = Forms.fill(fillable, %{"editable" => "Allowed"}, opts)

    assert {:ok, [%{value: "Allowed"}, %{value: "Fixed"}]} = Forms.fields(filled, opts)

    assert {:error, {:unsupported_pdf_feature, %{stage: :permissions}}} =
             Annotations.add(filled, 1, @note, opts)
  end

  test "checks extraction permissions when the default user password opens a document" do
    assert {:ok, pdf} =
             HtmlToPdf.render("<p>Protected text</p>",
               encryption: [owner_password: "owner", permissions: []]
             )

    assert {:ok, 1} = Info.page_count(pdf)

    assert {:error, {:unsupported_pdf_feature, %{stage: :permissions}}} =
             Reader.read_validated(pdf)

    assert {:ok, %{document: %{objects: _}}} = Reader.read_validated(pdf, password: "owner")
  end

  test "preserves encrypted attachment bytes, outlines and annotation updates" do
    opts = [password: "reader"]
    owner = [password: "owner"]

    assert {:ok, pdf} =
             HtmlToPdf.render("<p>Report</p>",
               pdf_version: 2,
               encryption: @encryption ++ [permissions: [:extract, :annotate]]
             )

    assert {:ok, pdf} =
             Attachments.embed(pdf, [%{filename: "evidence.bin", bytes: <<0, 255, 1, 2>>}], owner)

    assert {:ok, [attachment]} = Attachments.list(pdf, password: "reader")
    assert attachment.filename == "evidence.bin"

    assert {:ok, <<0, 255, 1, 2>>} =
             Attachments.extract(pdf, attachment.filename, password: "reader")

    assert {:ok, pdf} = Outlines.put(pdf, [%{title: "Report", page: 1}], owner)
    assert {:ok, [%{title: "Report"}]} = Outlines.get(pdf, password: "reader")
    assert {:ok, pdf} = Stamp.text(pdf, "Stamped", owner)
    assert {:ok, text} = Text.extract(pdf, password: "reader")
    assert text =~ "Stamped"

    assert {:ok, pdf} = Annotations.add(pdf, 1, @note, opts)
    assert {:ok, [%{reference: ref}]} = Annotations.list(pdf, password: "reader")
    assert {:ok, updated} = Annotations.update(pdf, ref, %{contents: "Edited"}, opts)
    assert {:ok, [%{contents: "Edited"}]} = Annotations.list(updated, password: "reader")
    assert {:error, {:encrypted_pdf, _}} = Attachments.extract(updated, attachment.filename)
  end

  test "preserves clear catalog XMP while encrypting other edited content" do
    opts = [password: "owner", pdf_version: 2]

    assert {:ok, pdf} =
             HtmlToPdf.render("<p>Report</p>",
               pdf_version: 2,
               encryption: @encryption ++ [encrypt_metadata: false]
             )

    assert {:ok, pdf} = Info.put(pdf, %{title: "Clear metadata"}, opts)
    assert {:ok, pdf} = Info.put(pdf, %{title: "Revised metadata"}, opts)
    assert {:ok, %{title: "Revised metadata"}} = Info.get(pdf, password: "reader")
    assert {:ok, context} = Reader.read_context(pdf, "owner")
    {:ref, metadata} = context.catalog["Metadata"]
    assert context.protection.metadata_ref == metadata
    raw = context.document.objects[metadata].stream
    assert is_binary(raw) and byte_size(raw) > 0
    assert :binary.match(pdf, raw) != :nomatch

    assert {:ok, pdf} = Attachments.embed(pdf, [%{filename: "note.txt", bytes: "Note"}], opts)
    assert {:ok, %{title: "Revised metadata"}} = Info.get(pdf, password: "reader")

    note = %{type: :text, contents: "Encrypted annotation", rect: [0, 0, 20, 20]}
    assert {:ok, pdf} = Annotations.add(pdf, 1, note, opts)

    assert {:ok, [%{contents: "Encrypted annotation"}]} =
             Annotations.list(pdf, password: "reader")
  end

  test "DocMDP allows incremental fills under P 2 and P 3 and annotations only under P 3" do
    for level <- [1, 2, 3] do
      pdf = certified(level)
      fill = Forms.fill(pdf, %{"editable" => "Changed"})
      note = Annotations.add(pdf, 1, @note)

      if level == 1 do
        assert {:error, {:unsupported_form, %{message: message}}} = fill
        assert message =~ "DocMDP"
      else
        assert {:ok, filled} = fill
        assert binary_part(filled, 0, byte_size(pdf)) == pdf
        assert {:ok, [%{value: "Changed"}, %{value: "Fixed"}]} = Forms.fields(filled)

        assert {:ok, again} = Forms.fill(filled, %{"editable" => "Changed again"})
        assert binary_part(again, 0, byte_size(filled)) == filled
      end

      if level == 3 do
        assert {:ok, noted} = note
        assert binary_part(noted, 0, byte_size(pdf)) == pdf
        assert {:ok, [%{contents: "Review"}]} = Annotations.list(noted)
      else
        assert {:error, {:unsupported_form, %{message: message}}} = note
        assert message =~ "DocMDP"
      end
    end
  end

  test "signed edit policy rejects rebuilds, upgrades and fields locked by a signed transform" do
    pdf = certified(3, %{"Action" => {:name, "Include"}, "Fields" => [string("locked")]})
    assert {:ok, changed} = Forms.fill(pdf, %{"editable" => "Allowed"})

    assert {:error, {:unsupported_form, %{message: message}}} =
             Forms.fill(changed, %{"locked" => "Denied"})

    assert message =~ "FieldMDP"
    assert {:ok, _} = Annotations.add(changed, 1, @note)

    assert {:error, {:unsupported_form, %{message: message}}} =
             Forms.fill(pdf, %{"editable" => "Denied"}, pdf_version: 2)

    assert message =~ "catalog version"

    messages =
      for result <- [
            Merge.merge([pdf]),
            Split.by_page(pdf),
            Transform.pick_pages(pdf, [1]),
            Info.put(pdf, %{title: "Denied"}),
            Forms.flatten(pdf)
          ] do
        assert {:error, {:unsupported_form, %{stage: :validation, message: message}}} = result
        message
      end

    assert [_] = Enum.uniq(messages)
  end

  test "cannot use the owner password to override certification or the user password to bypass permissions" do
    pdf = certified(2, nil, @encryption ++ [permissions: []])

    assert {:error, {:unsupported_pdf_feature, %{stage: :permissions}}} =
             Forms.fill(pdf, %{"editable" => "Denied"}, password: "reader")

    assert {:error, {:unsupported_form, %{message: message}}} =
             Annotations.add(pdf, 1, @note, password: "owner")

    assert message =~ "DocMDP"
    assert {:ok, filled} = Forms.fill(pdf, %{"editable" => "Allowed"}, password: "owner")
    assert binary_part(filled, 0, byte_size(pdf)) == pdf
  end

  test "does not infer edit permission from malformed signature byte ranges" do
    pdf = :binary.replace(certified(3), "/ByteRange [0 ", "/ByteRange [1 ")
    assert {:error, {:unsupported_form, %{message: message}}} = Annotations.add(pdf, 1, @note)
    assert message =~ "byte range"

    assert {:ok, base} = HtmlToPdf.render(@form)
    assert {:ok, context} = Reader.read_validated(base)
    refs = [%{"TransformMethod" => {:name, "DocMDP"}, "TransformParams" => %{"P" => 3}}]
    invalid_gap = certify(context, refs, true)

    assert {:error, {:unsupported_form, %{message: message}}} =
             Annotations.add(invalid_gap, 1, @note)

    assert message =~ "byte range"

    invalid_transform = certify(context, [6])

    assert {:error, {:unsupported_form, %{message: message}}} =
             Annotations.add(invalid_transform, 1, @note)

    assert message =~ "could not be established"
  end

  test "bounds validation of the original signed revision" do
    assert {:ok, context} = Reader.read_validated(certified(3))
    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)
    Limits.install(%{limits | max_work: 100})

    context = Map.put(context, :protection_edit, :annotate)

    assert {:error, {:resource_limit_exceeded, _}} =
             ModificationValidator.revision(context, [], {1, 7})
  end

  test "rejects unestablished transforms and applies All and Exclude field locks" do
    for lock <- [
          %{"Action" => {:name, "All"}},
          %{"Action" => {:name, "Exclude"}, "Fields" => [string("editable")]}
        ] do
      pdf = certified(2, lock)

      assert {:error, {:unsupported_form, %{message: message}}} =
               Forms.fill(pdf, %{"locked" => "Denied"})

      assert message =~ "FieldMDP"
    end

    for lock <- [
          %{"Action" => {:name, "Other"}},
          %{"Action" => {:name, "Include"}, "Fields" => 7},
          %{"Action" => {:name, "Include"}, "Fields" => [7]}
        ] do
      pdf = certified(3, lock)
      assert {:error, {:unsupported_form, %{message: message}}} = Annotations.add(pdf, 1, @note)
      assert message =~ "FieldMDP"
    end

    unsupported =
      :binary.replace(certified(3), "/TransformMethod /DocMDP", "/TransformMethod /OtherX")

    assert {:error, {:unsupported_form, %{message: message}}} =
             Annotations.add(unsupported, 1, @note)

    assert message =~ "signature transform"

    uncertified = :binary.replace(certified(3), "/Perms", "/Other")

    assert {:error, {:unsupported_form, %{message: message}}} =
             Annotations.add(uncertified, 1, @note)

    assert message =~ "could not be established"
  end

  test "applies locks from the signed approval revision and its signature field" do
    pdf = certified(3)
    lock = %{"Action" => {:name, "Include"}, "Fields" => [string("locked")]}
    references = [%{"TransformMethod" => {:name, "FieldMDP"}, "TransformParams" => lock}]
    approved = approve(pdf, lock, references)

    assert {:ok, changed} = Forms.fill(approved, %{"editable" => "Allowed"})
    assert binary_part(changed, 0, byte_size(approved)) == approved

    assert {:error, {:unsupported_form, %{message: message}}} =
             Forms.fill(approved, %{"locked" => "Denied"})

    assert message =~ "FieldMDP"

    malformed =
      :binary.replace(approved, "/ByteRange [0 ", "/ByteRange [1 ",
        scope: {byte_size(pdf), byte_size(approved) - byte_size(pdf)}
      )

    assert {:error, {:unsupported_form, %{message: message}}} =
             Annotations.add(malformed, 1, @note)

    assert message =~ "byte range"
  end

  test "enforces the strictest document permission in signed approval fields" do
    assert {:ok, pdf} = HtmlToPdf.render(@form, pdf_version: 2)
    assert {:ok, context} = Reader.read_validated(pdf)

    certified =
      certify(context, [
        %{"TransformMethod" => {:name, "DocMDP"}, "TransformParams" => %{"P" => 3}}
      ])

    lock = %{"Action" => {:name, "Include"}, "Fields" => [string("locked")], "P" => 2}
    approved = approve(certified, lock, [])

    for input <- [approved, approve(approved, %{lock | "P" => 3}, [])] do
      assert {:ok, filled} = Forms.fill(input, %{"editable" => "Allowed"}, pdf_version: 2)
      assert binary_part(filled, 0, byte_size(input)) == input

      assert {:error, {:unsupported_form, %{message: message}}} =
               Annotations.add(filled, 1, @note, pdf_version: 2)

      assert message =~ "DocMDP"
    end

    locked = approve(approved, %{lock | "P" => 1}, [])

    assert {:error, {:unsupported_form, %{message: message}}} =
             Forms.fill(locked, %{"editable" => "Denied"}, pdf_version: 2)

    assert message =~ "DocMDP"

    malformed = approve(certified, %{lock | "P" => 0}, [])

    assert {:error, {:unsupported_form, %{message: message}}} =
             Forms.fill(malformed, %{"editable" => "Denied"}, pdf_version: 2)

    assert message =~ "/Lock /P"
  end

  test "rejects invalid password and encryption options without echoing their values" do
    pdf = fixture("source")

    for failure <- [
          Info.get(pdf, password: ["private"]),
          Info.get(pdf, password: "private", password: "private"),
          Merge.merge([{pdf, password: 1}]),
          Transform.pick_pages(pdf, [1], password: "", password: "private"),
          HtmlToPdf.render("<p>Test</p>",
            encryption: [owner_password: "private", extra: "private"]
          ),
          HtmlToPdf.render("<p>Test</p>",
            encryption: [owner_password: "private", permissions: [:unknown]]
          ),
          HtmlToPdf.render("<p>Test</p>",
            encryption: [owner_password: "private", user_password: "private"]
          )
        ] do
      assert {:error, {_reason, %{stage: _, message: message} = diagnostic}} = failure
      assert is_binary(message)
      refute inspect(diagnostic) =~ "private"
    end
  end

  # Reuse the independent qpdf fixture's security dictionary and file key.
  # Choose the ciphers for these known objects directly, bypassing stream classification.
  defp mixed_filter_pdf(target, fixture_name, encrypted_file?) do
    assert {:ok, context} = Reader.read_context(fixture(fixture_name), "owner")
    security = context.protection
    aes = security.stream_method
    {stm, eff} = if encrypted_file?, do: {"Identity", "StdCF"}, else: {"StdCF", "Identity"}

    dictionary =
      Map.merge(security.dictionary, %{
        "StrF" => {:name, "Identity"},
        "StmF" => {:name, stm},
        "EFF" => {:name, eff}
      })

    assert {:ok, contents} =
             StandardSecurity.crypt(
               :encrypt,
               security,
               if(encrypted_file?, do: :identity, else: aes),
               {4, 0},
               "q Q"
             )

    assert {:ok, bytes} =
             StandardSecurity.crypt(
               :encrypt,
               security,
               if(encrypted_file?, do: aes, else: :identity),
               {6, 0},
               "attachment bytes"
             )

    ref = fn id -> {:ref, {id, 0}} end
    names = %{"EmbeddedFiles" => %{"Names" => [string("sample.txt"), ref.(5)]}}

    file = %{
      "Type" => {:name, "Filespec"},
      "F" => string("sample.txt"),
      "EF" => %{"F" => ref.(6)}
    }

    attachment = if encrypted_file?, do: %{"Type" => ref.(7)}, else: %{}

    objects = [
      {1, 0, {:value, %{"Type" => {:name, "Catalog"}, "Pages" => ref.(2), "Names" => names}}},
      {2, 0, {:value, %{"Type" => {:name, "Pages"}, "Count" => 1, "Kids" => [ref.(3)]}}},
      {3, 0,
       {:value,
        %{
          "Type" => {:name, "Page"},
          "Parent" => ref.(2),
          "MediaBox" => [0, 0, 72, 72],
          "Resources" => %{},
          "Contents" => ref.(4)
        }}},
      {4, 0, {:stream, %{}, contents}},
      {5, 0, {:value, file}},
      {6, 0, {:stream, attachment, bytes}},
      {7, 0, {:value, {:name, "EmbeddedFile"}}},
      {8, 0, {:value, dictionary}}
    ]

    trailer = %{"Root" => ref.(1), "Encrypt" => ref.(8), "ID" => context.document.trailer["ID"]}
    version = if target == 2, do: "2.0", else: "1.7"
    assert {:ok, pdf} = IncrementalWriter.write_document("%PDF-#{version}\n", trailer, objects)
    pdf
  end

  defp fixture(name), do: File.read!(Paths.fixture("pdf_protection/#{name}.pdf"))

  test "legacy approval signatures produced by Poppler retain their bytes on edit and are absent from page copies" do
    pdf = fixture("approval-signed")
    assert {:ok, "1.4"} = Info.version(pdf)
    assert {:ok, [%{type: :signature}]} = Forms.fields(pdf)
    assert {:ok, edited} = Info.put(pdf, title: "Revised")
    assert binary_part(edited, 0, byte_size(pdf)) == pdf
    assert {:ok, %{title: "Revised"}} = Info.get(edited)
    assert {:ok, [%{type: :signature}]} = Forms.fields(edited)
    assert {:ok, [out]} = Split.by_page(edited)
    assert {:ok, []} = Forms.fields(out)
    assert {:ok, "Independent protected text"} = Text.extract(out)
    # The lower-level writer must still refuse an unclassified catalog edit.
    assert {:ok, ctx} = Reader.read_validated(edited)
    {catalog_id, generation} = ctx.catalog_ref
    catalog = Map.put(ctx.catalog, "PageMode", {:name, "FullScreen"})

    assert {:error, {:unsupported_form, _}} =
             IncrementalWriter.write(ctx, [{catalog_id, generation, {:value, catalog}}])

    assert {:error, {:unsupported_form, _}} = Info.put(pdf, %{title: "Upgrade"}, pdf_version: 2)
    assert {:error, {:unsupported_form, _}} = Forms.flatten(pdf)
  end

  test "unlocked approval edits append a revision and page copies retain only the signature artwork" do
    for version <- [1, 2] do
      {pdf, _} = approval_widget(version)

      for result <- [
            Info.put(pdf, title: "Revised"),
            Outlines.put(pdf, [%{title: "First", page: 1}]),
            Stamp.text(pdf, "Copy")
          ] do
        assert {:ok, changed} = result
        assert binary_part(changed, 0, byte_size(pdf)) == pdf
        assert {:ok, fields} = Forms.fields(changed)
        assert Enum.any?(fields, &(&1.type == :signature and &1.value != nil))
      end

      assert {:ok, titled} = Info.put(pdf, title: "Revised")
      assert {:ok, %{title: "Revised"}} = Info.get(titled)

      assert {:ok, [_]} =
               Outlines.get(elem(Outlines.put(titled, [%{title: "First", page: 1}]), 1))

      opts = [pdf_version: version]
      assert {:ok, merged} = Merge.merge([pdf, pdf], opts)
      assert {:ok, [split]} = Split.by_page(pdf, opts)
      assert {:ok, picked} = Transform.pick_pages(titled, [1], opts)

      for {copy, n} <- [{merged, 2}, {split, 1}, {picked, 1}] do
        assert {:ok, ^n} = Info.page_count(copy)
        assert {:ok, fields} = Forms.fields(copy)
        assert length(fields) == n * 2
        assert Enum.all?(fields, &(&1.type == :text))
        assert {:ok, ctx} = Reader.read_validated(copy)

        refute Enum.any?(ctx.document.objects, fn {_, obj} ->
                 is_map(obj.value) and Map.has_key?(obj.value, "ByteRange")
               end)

        assert {:ok, form} = Reader.dictionary(ctx.document, ctx.catalog["AcroForm"])
        refute Map.has_key?(form, "SigFlags")

        for page <- ctx.pages do
          annotations =
            Enum.map(page.dictionary["Annots"], fn ref ->
              elem(Reader.dictionary(ctx.document, ref), 1)
            end)

          assert [%{"AP" => %{"N" => normal}, "Rect" => [20, 20, 40, 40]} = stamp] =
                   Enum.filter(annotations, &(&1["Subtype"] == {:name, "Stamp"}))

          refute Map.has_key?(stamp, "V")
          assert Reader.decoded_stream(ctx.document, normal) == {:ok, "1 0 0 rg 0 0 20 20 re f"}
        end
      end
    end
  end

  test "empty signature areas are omitted and unsupported visible artwork yields a diagnostic" do
    for mode <- [:zero, :hidden, :state, :missing, :invalid, :tagged, :referenced, :blank_field] do
      {pdf, _} = approval_widget(1, mode)
      result = Transform.pick_pages(pdf, [1])

      case mode do
        m when m in [:hidden, :zero] ->
          assert {:ok, out} = result
          assert {:ok, ctx} = Reader.read_validated(out)
          assert length(hd(ctx.pages).dictionary["Annots"]) == 2

        :state ->
          assert {:ok, _} = result

        :blank_field ->
          assert {:ok, out} = result
          assert {:ok, fields} = Forms.fields(out)
          assert Enum.any?(fields, &(&1.type == :signature and is_nil(&1.value)))

        m when m in [:tagged, :missing] ->
          assert {:error, {:unsupported_pdf_feature, _}} = result

        :referenced ->
          assert {:error, {:unsupported_form, %{message: "retained content refers" <> _}}} =
                   result

        :invalid ->
          assert {:error, _} = result
      end
    end
  end

  test "approval copies and incremental edits respect signed restrictions and password permissions" do
    for mode <- [:lock, :transform] do
      {pdf, _} = approval_widget(1, mode)
      assert {:error, {:unsupported_form, _}} = Info.put(pdf, title: "Edited")
      assert {:error, {:unsupported_form, _}} = Split.by_page(pdf)
    end

    {secure, _} = approval_widget(2, :visible, @encryption ++ [permissions: []])

    assert {:error, {:unsupported_pdf_feature, %{stage: :permissions}}} =
             Info.put(secure, %{title: "Denied"}, password: "reader")

    assert {:error, {:unsupported_pdf_feature, %{stage: :permissions}}} =
             Transform.pick_pages(secure, [1], password: "reader", pdf_version: 2)

    assert {:ok, edited} = Info.put(secure, %{title: "Allowed"}, password: "owner")
    assert {:ok, %{title: "Allowed"}} = Info.get(edited, password: "owner")
    assert {:ok, copy} = Transform.pick_pages(secure, [1], password: "owner", pdf_version: 2)
    assert {:ok, true} = Info.encrypted?(copy)
    assert {:ok, fields} = Forms.fields(copy, password: "owner")
    refute Enum.any?(fields, &(&1.type == :signature))
  end

  test "approval checks require a readable form, a verified revision boundary and consistent field bindings" do
    {pdf, id} = approval_widget(1, :blank_field)
    {:ok, ctx} = Reader.read_validated(pdf)

    assert {:error, _} =
             ModificationValidator.prepare_copy(%{
               ctx
               | catalog: Map.put(ctx.catalog, "AcroForm", 3)
             })

    signature = ctx.document.objects[{id, 0}].value

    damaged =
      put_in(ctx, [:document, :objects, {id, 0}, :value], Map.put(signature, "ByteRange", []))

    assert {:error, {:unsupported_form, _}} = ModificationValidator.prepare_copy(damaged)
    # A blank field in the current form cannot serve as the signed field's original binding.
    moved = update_in(ctx, [:document, :objects, {id + 1, 0}, :value], &Map.delete(&1, "V"))

    moved =
      update_in(
        moved,
        [:document, :objects, {id + 3, 0}, :value],
        &Map.put(&1, "V", {:ref, {id, 0}})
      )

    assert {:error, {:unsupported_form, _}} = ModificationValidator.prepare_copy(moved)
  end

  defp approval_widget(version, mode \\ :visible, encryption \\ nil) do
    {:ok, pdf} = HtmlToPdf.render(@form, pdf_version: version, encryption: encryption)
    {:ok, ctx} = Reader.read_context(pdf, if(encryption, do: "owner"))
    [page] = ctx.pages
    id = ctx.document.trailer["Size"]
    signed = {:ref, {id + 1, 0}}
    appearance = {:ref, {id + 2, 0}}
    {:ref, {form_id, form_gen} = form_ref} = ctx.catalog["AcroForm"]
    form = ctx.document.objects[form_ref].value
    {page_id, page_gen} = page.ref

    ap =
      case mode do
        :state -> %{"N" => %{"On" => appearance}}
        :invalid -> %{"N" => %{"Off" => {:ref, {form_id, form_gen}}}}
        :missing -> %{}
        _ -> %{"N" => appearance}
      end

    field = %{
      "FT" => {:name, "Sig"},
      "T" => string("Approval"),
      "V" => {:ref, {id, 0}},
      "Subtype" => {:name, "Widget"},
      "Rect" => if(mode == :zero, do: [0, 0, 0, 0], else: [20, 20, 40, 40]),
      "F" => if(mode == :hidden, do: 2, else: 4),
      "P" => {:ref, page.ref},
      "AP" => ap
    }

    field =
      case mode do
        :lock -> Map.put(field, "Lock", %{"Action" => {:name, "All"}})
        :state -> Map.put(field, "AS", {:name, "On"})
        :tagged -> Map.put(field, "StructParent", 0)
        _ -> field
      end

    page_dict = Map.update!(page.dictionary, "Annots", &(&1 ++ [signed]))

    page_dict =
      if mode == :referenced,
        do: Map.put(page_dict, "OriginalSignature", {:ref, {id, 0}}),
        else: page_dict

    blank =
      if mode == :blank_field,
        do: [{id + 3, 0, {:value, %{"FT" => {:name, "Sig"}, "T" => string("Unsigned")}}}],
        else: []

    roots = form["Fields"] ++ [signed] ++ for {n, g, _} <- blank, do: {:ref, {n, g}}

    entries = [
      {page_id, page_gen, {:value, page_dict}},
      {form_id, form_gen, {:value, Map.merge(form, %{"SigFlags" => 3, "Fields" => roots})}},
      {id + 1, 0, {:value, field}},
      {id + 2, 0,
       {:stream,
        %{"Type" => {:name, "XObject"}, "Subtype" => {:name, "Form"}, "BBox" => [0, 0, 20, 20]},
        "1 0 0 rg 0 0 20 20 re f"}}
      | blank
    ]

    refs =
      if mode == :transform,
        do: [
          %{
            "TransformMethod" => {:name, "FieldMDP"},
            "TransformParams" => %{"Action" => {:name, "All"}}
          }
        ],
        else: []

    {sign(ctx, id, refs, entries), id}
  end

  defp certified(level, lock \\ nil, encryption \\ nil) do
    assert {:ok, pdf} = HtmlToPdf.render(@form, encryption: encryption)
    password = if encryption, do: "owner"
    assert {:ok, context} = Reader.read_context(pdf, password)

    references = [
      %{"TransformMethod" => {:name, "DocMDP"}, "TransformParams" => %{"P" => level}}
    ]

    references =
      if lock,
        do:
          references ++ [%{"TransformMethod" => {:name, "FieldMDP"}, "TransformParams" => lock}],
        else: references

    certify(context, references)
  end

  defp certify(context, references, wrong_gap? \\ false) do
    {catalog_id, generation} = context.catalog_ref
    id = context.document.trailer["Size"]
    catalog = Map.put(context.catalog, "Perms", %{"DocMDP" => {:ref, {id, 0}}})
    sign(context, id, references, [{catalog_id, generation, {:value, catalog}}], wrong_gap?)
  end

  defp approve(pdf, lock, references) do
    assert {:ok, context} = Reader.read_validated(pdf)
    id = context.document.trailer["Size"]
    {:ref, {form_id, form_generation} = form_ref} = context.catalog["AcroForm"]
    form = context.document.objects[form_ref].value
    field_ref = {:ref, {id + 1, 0}}
    form = Map.update!(form, "Fields", &(&1 ++ [field_ref]))

    field = %{
      "FT" => {:name, "Sig"},
      "T" => string("Approval #{id}"),
      "V" => {:ref, {id, 0}},
      "Lock" => Map.put(lock, "Type", {:name, "SigFieldLock"})
    }

    # Prepare a synthetic approval revision as a signing tool would.
    context = Map.put(context, :protection_edit, {:fill_forms, ["editable"]})
    entries = [{id + 1, 0, {:value, field}}, {form_id, form_generation, {:value, form}}]
    sign(context, id, references, entries)
  end

  defp sign(context, id, references, entries, wrong_gap? \\ false) do
    # Signature permissions are structural. The Contents marker is synthetic.
    signature = %{
      "Type" => {:name, "Sig"},
      "SubFilter" => {:name, "adbe.pkcs7.detached"},
      "Contents" => {:hex, <<0x42, 0xFA, 0xB7, 0xB1>>},
      "ByteRange" => [0, 1_000_000_001, 1_000_000_002, 1_000_000_003],
      "Reference" => references
    }

    signature =
      if wrong_gap?, do: Map.put(signature, "Other", signature["Contents"]), else: signature

    assert {:ok, pending} =
             IncrementalWriter.write(
               context,
               [{id, 0, {:value, signature}} | entries],
               context.declaration.version
             )

    prefix_size = byte_size(context.document.binary)

    {start, length} =
      :binary.matches(pending, "<42FAB7B1>",
        scope: {prefix_size, byte_size(pending) - prefix_size}
      )
      |> List.last()

    finish = start + length

    Enum.reduce(
      [
        {1_000_000_001, start},
        {1_000_000_002, finish},
        {1_000_000_003, byte_size(pending) - finish}
      ],
      pending,
      fn {placeholder, value}, output ->
        replacement = value |> Integer.to_string() |> String.pad_leading(10, "0")
        :binary.replace(output, Integer.to_string(placeholder), replacement)
      end
    )
  end

  defp string(value), do: {:string, value}
end
