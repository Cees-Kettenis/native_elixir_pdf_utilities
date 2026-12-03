defmodule NativeElixirPdfUtilities.AttachmentValidatorTest do
  use ExUnit.Case, async: true
  alias NativeElixirPdfUtilities.{Attachments, HtmlToPdf}

  alias NativeElixirPdfUtilities.Validators.{
    MimeValidator
  }

  setup do
    {:ok, pdf} = HtmlToPdf.render("<p>Attachment tests</p>")
    {:ok, attached} = Attachments.embed(pdf, [%{filename: "one.txt", bytes: "one"}])
    %{pdf: pdf, attached: attached}
  end

  test "validates every supported binary signature and MIME syntax" do
    for {bytes, mime} <- [
          {"GIF89a", "image/gif"},
          {"RIFF0000WEBP", "image/webp"},
          {"RIFF0000WAVE", "audio/wav"},
          {"BM", "image/bmp"},
          {<<"II", 42, 0>>, "image/tiff"},
          {<<"MM", 0, 42>>, "image/tiff"},
          {<<0, 0, 1, 0>>, "image/vnd.microsoft.icon"},
          {<<31, 139>>, "application/gzip"},
          {"ID3", "audio/mpeg"},
          {"OggS", "application/ogg"},
          {"0000ftypisom", "video/mp4"}
        ] do
      assert {:ok, ^mime} = MimeValidator.prepare(bytes, "file", nil)
    end

    ole = <<0xD0, 0xCF, 0x11, 0xE0, 0xA1, 0xB1, 0x1A, 0xE1>>
    assert {:ok, "application/vnd.ms-excel"} = MimeValidator.prepare(ole, "a.xls", nil)
    assert {:ok, "application/x-ole-storage"} = MimeValidator.prepare(ole, "a", nil)
    assert {:ok, "application/msword"} = MimeValidator.prepare(ole, "a", "application/msword")

    assert {:ok, "application/vnd.ms-excel"} =
             MimeValidator.prepare(ole, "a.xls", "application/x-ole-storage")

    assert {:ok, "image/avif"} = MimeValidator.prepare("0000ftypavif", "a.avif", "image/avif")
    assert {:ok, "application/octet-stream"} = MimeValidator.prepare("0000ftyp", "a", nil)

    assert {:error, _} = MimeValidator.prepare(ole, "a.pdf", nil)

    assert {:ok, "application/pdf"} =
             MimeValidator.prepare("%PDF-1.7", "a.pdf", "application/octet-stream")
  end
end

defmodule NativeElixirPdfUtilities.AttachmentValidatorGlobalStateTest do
  use ExUnit.Case, async: false
  alias NativeElixirPdfUtilities.{Attachments, HtmlToPdf, Limits}
  alias NativeElixirPdfUtilities.Pdf.{Reader, IncrementalWriter}

  alias NativeElixirPdfUtilities.Validators.{
    AttachmentValidator,
    MimeValidator,
    ModificationValidator
  }

  setup do
    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)
    {:ok, pdf} = HtmlToPdf.render("<p>Attachment tests</p>")
    {:ok, attached} = Attachments.embed(pdf, [%{filename: "one.txt", bytes: "one"}])
    %{pdf: pdf, attached: attached}
  end

  test "bounded ZIP metadata rejects ambiguous, forged and truncated directories" do
    {:ok, {_, zip}} =
      :zip.create(
        ~c"a.zip",
        [{~c"[Content_Types].xml", ""}, {~c"word/document.xml", ""}, {~c"xl/workbook.xml", ""}],
        [:memory]
      )

    assert {:error, _} = MimeValidator.prepare(zip, "a.zip", nil)
    {:ok, {_, zip}} = :zip.create(~c"a.zip", [{~c"a", ""}, {~c"b", ""}], [:memory])
    Limits.install(Map.put(Limits.effective(), :max_entries, 1))
    assert {:error, {:resource_limit_exceeded, _}} = MimeValidator.prepare(zip, "a.zip", nil)
    Limits.install(Map.put(Limits.defaults(), :max_input_bytes, 1))
    assert {:error, {:resource_limit_exceeded, _}} = MimeValidator.prepare(zip, "a.zip", nil)
    Limits.install(Limits.defaults())
    {:ok, {_, duplicate}} = :zip.create(~c"a.zip", [{~c"a", ""}, {~c"a", ""}], [:memory])
    assert {:error, _} = MimeValidator.prepare(duplicate, "a.zip", nil)
    assert {:error, _} = MimeValidator.prepare("PK\x03\x04PK\x05\x06", "a.zip", nil)
    {offset, _} = :binary.match(zip, "PK\x01\x02")

    corrupted =
      binary_part(zip, 0, offset) <>
        "BAD!" <> binary_part(zip, offset + 4, byte_size(zip) - offset - 4)

    assert {:error, _} = MimeValidator.prepare(corrupted, "a.zip", nil)
    # Forge an entry's filename length while preserving the end directory record.
    prefix = binary_part(zip, 0, offset + 28)

    truncated =
      prefix <>
        <<65535::little-16>> <> binary_part(zip, offset + 30, byte_size(zip) - offset - 30)

    assert {:error, _} = MimeValidator.prepare(truncated, "a.zip", nil)
  end

  test "preserves nested name trees and unrelated catalog names", %{attached: pdf} do
    {:ok, context} = Reader.read_validated(pdf)
    {:ok, names} = Reader.dictionary(context.document, context.catalog["Names"])
    tree = names["EmbeddedFiles"]

    pdf =
      patch_catalog(pdf, %{
        "Names" =>
          Map.merge(names, %{
            "EmbeddedFiles" => %{"Kids" => [tree]},
            "Unrelated" => %{"Names" => []}
          })
      })

    assert {:ok, [%{filename: "one.txt"}]} = Attachments.list(pdf)
    assert {:ok, updated} = Attachments.embed(pdf, [%{filename: "two.txt", bytes: "two"}])
    assert {:ok, context} = Reader.read_validated(updated)
    assert context.catalog["Names"]["Unrelated"] == %{"Names" => []}
    assert {:ok, [_, _]} = Attachments.list(updated)
  end

  test "nested attachment traversal preserves sibling order and charges each visit", %{pdf: pdf} do
    files = for name <- ["a", "b", "c"], do: %{filename: name, bytes: name}
    assert {:ok, attached} = Attachments.embed(pdf, files)
    assert {:ok, parsed} = Reader.read_validated(attached)
    assert {:ok, names} = Reader.dictionary(parsed.document, parsed.catalog["Names"])
    [a, ar, b, br, c, cr] = names["EmbeddedFiles"]["Names"]

    tree = %{
      "Kids" => [
        %{"Names" => [c, cr]},
        %{"Kids" => [nil, %{"Names" => [a, ar, b, br]}]}
      ]
    }

    nested = patch_catalog(attached, %{"Names" => %{"EmbeddedFiles" => tree}})
    assert {:ok, listed} = Attachments.list(nested)
    assert Enum.map(listed, & &1.filename) == ["c", "a", "b"]
    assert {:ok, updated} = Attachments.embed(nested, [%{filename: "d", bytes: "four"}])
    assert {:ok, listed} = Attachments.list(updated)
    assert Enum.map(listed, & &1.filename) == ["a", "b", "c", "d"]

    assert {:ok, context} = Reader.read_validated(nested)
    limits = Limits.effective()

    alias NativeElixirPdfUtilities.TestSupport.ResourceBudget

    # The same three files require four more visits than the flat tree's one root.
    assert {{:ok, _}, flat_work} =
             ResourceBudget.measure(:max_work, fn ->
               AttachmentValidator.inspect_document(parsed)
             end)

    assert {{:ok, _}, nested_work} =
             ResourceBudget.measure(:max_work, fn ->
               AttachmentValidator.inspect_document(context)
             end)

    assert nested_work == flat_work + 4

    assert {{:ok, _}, list_work} =
             ResourceBudget.measure_operation(:max_work, fn -> Attachments.list(nested) end)

    Limits.install(%{limits | max_work: list_work})
    assert {:ok, files_at_limit} = Attachments.list(nested)
    assert Enum.map(files_at_limit, & &1.filename) == ["c", "a", "b"]
    Limits.install(%{limits | max_work: list_work - 1})

    assert {:error, {:resource_limit_exceeded, %{operation: :list, message: message}}} =
             Attachments.list(nested)

    assert message =~ "max_work"

    Limits.install(%{limits | max_entries: 2})

    assert {:error,
            {:resource_limit_exceeded, %{message: "attachment count exceeds max_entries"}}} =
             AttachmentValidator.inspect_document(parsed)
  end

  test "rejects malformed trees, cyclic references and attachment metadata", %{attached: pdf} do
    {:ok, context} = Reader.read_validated(pdf)
    {:ok, names} = Reader.dictionary(context.document, context.catalog["Names"])
    [name, spec] = names["EmbeddedFiles"]["Names"]

    for tree <- [
          %{"Names" => [name]},
          %{"Names" => [name, spec, name, spec]},
          %{"Names" => [1, spec]},
          %{"Names" => [{:hex, <<254, 255, 1>>}, spec]},
          %{"Kids" => 1},
          %{"Kids" => [{:ref, {999, 0}}]},
          %{"Names" => [name, spec], "Kids" => [%{}]},
          %{"Names" => [name, {:ref, {999, 0}}]}
        ] do
      assert {:error, {_, %{module: Attachments, operation: :list}}} =
               Attachments.list(patch_catalog(pdf, %{"Names" => %{"EmbeddedFiles" => tree}}))
    end

    {catalog_id, gen} = context.catalog_ref
    next = context.document.trailer["Size"]
    catalog = Map.put(context.catalog, "Names", %{"EmbeddedFiles" => {:ref, {next, 0}}})

    {:ok, cyclic} =
      IncrementalWriter.write(context, [
        {next, 0, {:value, %{"Kids" => [{:ref, {next, 0}}]}}},
        {catalog_id, gen, {:value, catalog}}
      ])

    assert {:error, _} = Attachments.list(cyclic)
    {:ok, spec_dict} = Reader.dictionary(context.document, spec)
    {:ref, {spec_id, spec_gen}} = spec

    for patch <- [%{"UF" => 1}, %{"Desc" => {:hex, <<254, 255, 1>>}}, %{"EF" => %{}}] do
      {:ok, bad} =
        IncrementalWriter.write(context, [
          {spec_id, spec_gen, {:value, Map.merge(spec_dict, patch)}}
        ])

      assert {:error, _} = Attachments.list(bad)
    end

    {:ref, {stream_id, stream_gen}} = spec_dict["EF"]["F"]

    for patch <- [%{"Params" => %{"Size" => -1}}, %{"Subtype" => 1}, %{"Subtype" => nil}] do
      stream = context.document.objects[{stream_id, stream_gen}]

      {:ok, updated} =
        IncrementalWriter.write(context, [
          {stream_id, stream_gen, {:stream, Map.merge(stream.value, patch), stream.stream}}
        ])

      if patch["Subtype"] == nil and Map.has_key?(patch, "Subtype"),
        do: assert({:ok, [%{mime_type: nil}]} = Attachments.list(updated)),
        else: assert({:error, _} = Attachments.list(updated))
    end
  end

  test "checks aggregate and incremental limits", %{pdf: pdf, attached: attached} do
    file = %{filename: "two.txt", bytes: "two"}
    Limits.install(Map.put(Limits.defaults(), :max_entries, 1))
    assert {:error, _} = Attachments.embed(pdf, [file, %{file | filename: "three.txt"}])
    assert {:error, {:resource_limit_exceeded, _}} = Attachments.embed(attached, [file])
    Limits.install(Map.put(Limits.defaults(), :max_decoded_bytes, 1))
    assert {:error, {:resource_limit_exceeded, _}} = Attachments.embed(pdf, [file])
    Limits.install(Map.put(Limits.defaults(), :max_input_bytes, 2))
    assert {:error, {:resource_limit_exceeded, _}} = Attachments.embed(pdf, [file])
    assert {:error, {:resource_limit_exceeded, _}} = Attachments.list(attached)
    Limits.install(Limits.defaults())
    {:ok, context} = Reader.read_validated(attached)
    {:ok, names} = Reader.dictionary(context.document, context.catalog["Names"])

    nested =
      patch_catalog(attached, %{
        "Names" => %{"EmbeddedFiles" => %{"Kids" => [names["EmbeddedFiles"]]}}
      })

    Limits.install(Map.put(Limits.defaults(), :max_entries, 1))
    assert {:error, {:resource_limit_exceeded, _}} = Attachments.list(nested)
    Limits.install(Limits.defaults())
    {:ok, context} = Reader.read_validated(pdf)
    {:ok, existing} = AttachmentValidator.inspect_document(context)
    {:ok, prepared, nil} = AttachmentValidator.prepare([file], [])
    Limits.install(Map.put(Limits.defaults(), :max_entries, context.document.trailer["Size"]))

    assert {:error, {:resource_limit_exceeded, _}} =
             AttachmentValidator.prepare_write(context, existing, prepared, {1, 7})

    Limits.install(Map.put(Limits.defaults(), :max_input_bytes, byte_size(pdf)))

    assert {:error, {:resource_limit_exceeded, _}} =
             Attachments.embed(pdf, [file])
  end

  test "serialized output budget includes metadata and the complete incremental revision", %{
    pdf: pdf,
    attached: attached
  } do
    {:ok, context} = Reader.read_validated(attached)
    {:ok, names} = Reader.dictionary(context.document, context.catalog["Names"])

    nested =
      patch_catalog(attached, %{
        "Names" => %{
          "EmbeddedFiles" => %{"Kids" => [names["EmbeddedFiles"]]},
          "Unrelated" => %{"Names" => [{:string, "retained"}, {:string, "value"}]}
        }
      })

    for source <- [pdf, nested],
        file <- [
          %{filename: "empty.txt", bytes: ""},
          %{filename: "証拠😀.txt", bytes: "x", description: String.duplicate("説明😀", 80)}
        ] do
      Limits.install(Limits.defaults())
      assert {:ok, result} = Attachments.embed(source, [file])
      size = byte_size(result)
      assert size > byte_size(source) + byte_size(file.bytes)

      Limits.install(Map.put(Limits.defaults(), :max_input_bytes, size))
      assert {:ok, ^result} = Attachments.embed(source, [file])
      assert {:ok, files} = Attachments.list(result)
      assert Enum.any?(files, &(&1.filename == file.filename))

      Limits.install(Map.put(Limits.defaults(), :max_input_bytes, size - 1))

      assert {:error,
              {:resource_limit_exceeded,
               %{
                 reason: :resource_limit_exceeded,
                 stage: :incremental_write,
                 operation: :embed,
                 module: Attachments,
                 message: message
               }}} = Attachments.embed(source, [file])

      assert message =~ "requires #{size} bytes"
      assert message =~ "min(max_input_bytes, max_output_bytes) (#{size - 1})"

      Limits.install(Map.put(Limits.defaults(), :max_input_bytes, byte_size(source)))
      assert {:ok, ^source} = Attachments.embed(source, [])
    end
  end

  test "rejects modification of signed PDFs", %{pdf: pdf} do
    signed = patch_catalog(pdf, %{"Perms" => %{}})

    assert {:error, {:unsupported_form, _}} =
             Attachments.embed(signed, [%{filename: "a", bytes: "a"}])

    {:ok, context} = Reader.read_validated(pdf)
    context = put_in(context.document.objects[{999, 0}], %{value: 1})
    assert :ok = ModificationValidator.validate(context)
  end

  test "prepared attachment additions include the existing file count", %{attached: pdf} do
    assert {:ok, context} = Reader.read_validated(pdf)
    assert {:ok, existing} = AttachmentValidator.inspect_document(context)

    assert {:ok, prepared, nil} =
             AttachmentValidator.prepare([%{filename: "new.txt", bytes: "new"}], [])

    Limits.install(%{Limits.effective() | max_entries: 1})

    assert {:error, {:resource_limit_exceeded, diagnostic}} =
             AttachmentValidator.prepare_write(context, existing, prepared, {1, 7})

    assert diagnostic.stage == :limits and
             diagnostic.message == "attachment count exceeds max_entries"
  end

  test "aggregate budget includes files embedded by earlier calls", %{attached: pdf} do
    original = Limits.effective()
    assert {:ok, context} = Reader.read_validated(pdf)
    assert {:ok, existing} = AttachmentValidator.inspect_document(context)

    assert {:ok, two, nil} =
             AttachmentValidator.prepare([%{filename: "two.txt", bytes: "tw"}], [])

    assert {:ok, three, nil} =
             AttachmentValidator.prepare([%{filename: "two.txt", bytes: "two"}], [])

    Limits.install(%{original | max_input_bytes: 5})
    assert :ok = AttachmentValidator.prepare_write(context, existing, two, {1, 7})

    assert {:error, {:resource_limit_exceeded, diagnostic}} =
             AttachmentValidator.prepare_write(context, existing, three, {1, 7})

    assert diagnostic.message =~ "max_input_bytes"
    Limits.install(original)
    assert {:ok, _} = Attachments.embed(pdf, [%{filename: "two.txt", bytes: "tw"}])
  end

  test "name-tree traversal also bounds depth for an already parsed document", %{attached: pdf} do
    {:ok, context} = Reader.read_validated(pdf)
    {:ok, names} = Reader.dictionary(context.document, context.catalog["Names"])
    tree = %{"Kids" => [%{"Kids" => [names["EmbeddedFiles"]]}]}
    context = put_in(context.catalog["Names"], %{"EmbeddedFiles" => tree})
    Limits.install(Map.put(Limits.defaults(), :max_depth, 1))

    assert {:error, {:resource_limit_exceeded, %{message: message}}} =
             AttachmentValidator.inspect_document(context)

    assert message =~ "traversal limits"
  end

  defp patch_catalog(pdf, patch) do
    {:ok, context} = Reader.read_validated(pdf)
    {id, gen} = context.catalog_ref

    {:ok, pdf} =
      IncrementalWriter.write(context, [{id, gen, {:value, Map.merge(context.catalog, patch)}}])

    pdf
  end
end
