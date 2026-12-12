defmodule NativeElixirPdfUtilities.ProtectionTest do
  use ExUnit.Case, async: false

  alias NativeElixirPdfUtilities.{Annotations, Limits, Stamp}

  alias NativeElixirPdfUtilities.Pdf.{
    EncryptedObjects,
    ProtectionWriter,
    Reader,
    Saslprep,
    StandardSecurity
  }

  alias NativeElixirPdfUtilities.TestSupport.{Paths, ResourceBudget}
  alias NativeElixirPdfUtilities.Validators.ProtectionValidator

  @ref {16, 0}
  @crypt {:name, "Crypt"}
  @flate {:name, "FlateDecode"}
  @identity %{"Name" => {:name, "Identity"}}
  @settings [owner_password: "owner", user_password: "reader"]

  test "recognizes independent indicators of PDF MAC protection" do
    for context <- [
          %{document: %{trailer: %{"AuthCode" => %{"MACLocation" => {:name, "AttachedToSig"}}}}},
          %{protection: %{dictionary: %{"KDFSalt" => {:hex, <<0::256>>}}}},
          %{protection: %{revision: 6, permissions: -4100}}
        ] do
      assert {:error, {:unsupported_pdf_feature, %{stage: :encryption}}} =
               ProtectionValidator.validate_integrity_write(context)
    end
  end

  test "validates malformed and unsupported security dictionaries without including passwords" do
    context = context("aes128-r4")
    trailer = context.document.trailer
    objects = context.document.objects
    {:ref, ref} = trailer["Encrypt"]
    original = objects[ref].value
    stdcf = original["CF"]["StdCF"]

    cases = [
      {trailer, %{"Filter" => {:name, "Adobe.PubSec"}}, :unsupported_pdf_feature, "handler"},
      {trailer, %{"P" => "invalid"}, :invalid_pdf_input, "permissions"},
      {trailer, %{"EncryptMetadata" => 1}, :invalid_pdf_input, "metadata"},
      {Map.delete(trailer, "ID"), %{}, :invalid_pdf_input, "/ID"},
      {trailer, %{"Length" => 40}, :invalid_pdf_input, "/Length"},
      {trailer, %{"O" => {:hex, <<0>>}}, :invalid_pdf_input, "/O"},
      {trailer, %{"CF" => false, "StmF" => nil}, :unsupported_pdf_feature, "crypt filter"},
      {trailer, %{"CF" => 1}, :invalid_pdf_input, "/CF"},
      {trailer, %{"CF" => %{"StdCF" => %{}}}, :invalid_pdf_input, "/CF"},
      {trailer, %{"CF" => %{"StdCF" => %{stdcf | "CFM" => {:name, "Unknown"}}}},
       :unsupported_pdf_feature, "crypt filter"},
      {trailer, %{"StmF" => {:name, "Other"}}, :unsupported_pdf_feature, "crypt filter"}
    ]

    for {trailer, changes, reason, field} <- cases do
      objects = put_in(objects, [ref, :value], Map.merge(original, changes))

      assert {:error, {^reason, %{stage: :encryption, message: message}}} =
               ProtectionValidator.authenticate(trailer, objects, "private-credential")

      assert message =~ field
      refute message =~ "private-credential"
    end

    assert {:error, {:invalid_pdf_input, _}} =
             ProtectionValidator.authenticate(%{"Encrypt" => %{}}, objects, "owner")

    assert {:error, {:invalid_pdf_input, _}} =
             ProtectionValidator.authenticate(trailer, %{}, "owner")

    assert {:ok, nil} = ProtectionValidator.authenticate(%{}, objects, nil)

    assert {:error, {:invalid_pdf_input, _}} =
             ProtectionValidator.resume(trailer, %{}, context.protection)

    assert {:error, {:invalid_pdf_input, _}} =
             Reader.signing_revision(fixture("source"), context.protection)

    assert {:error, {:invalid_pdf_input, _}} =
             ProtectionValidator.source_version(%{version: {1, 4}}, context.protection)

    for {name, method} <- [{"V2", :rc4}, {"None", :identity}] do
      objects = put_in(objects, [ref, :value, "CF", "StdCF", "CFM"], {:name, name})

      assert {:ok, %{string_method: ^method}} =
               ProtectionValidator.authenticate(trailer, objects, "reader")
    end

    objects = put_in(objects, [ref, :value, "StmF"], nil)

    assert {:ok, %{stream_method: :identity}} =
             ProtectionValidator.authenticate(trailer, objects, "reader")
  end

  test "protects each stream with its applicable filter and restores explicit filters on revision" do
    security =
      %{context("aes128-r4").protection | metadata: false, embedded_method: :identity}
      |> EncryptedObjects.with_metadata_ref({:ref, @ref})

    for type <- ["Metadata", "EmbeddedFile"] do
      dictionary = %{"Type" => {:name, type}, "Length" => 5}

      assert {:ok, {16, 0, {:stream, ^dictionary, "clear"}}} =
               EncryptedObjects.encrypt_entry({16, 0, {:stream, dictionary, "clear"}}, security)

      assert {:ok, %{@ref => %{stream: "clear"}}, _} =
               EncryptedObjects.decrypt(objects(dictionary, "clear"), security, fn _ -> true end)
    end

    page_metadata = %{"Type" => {:name, "Metadata"}}

    assert {:ok, {17, 0, {:stream, ^page_metadata, ciphertext}}} =
             EncryptedObjects.encrypt_entry({17, 0, {:stream, page_metadata, "page"}}, security)

    refute ciphertext == "page"

    for {filters, parameters, remaining, remaining_params} <- [
          {@crypt, nil, nil, nil},
          {[@crypt], nil, nil, nil},
          {[@crypt, @flate], [@identity, %{"Predictor" => 1}], [@flate], [%{"Predictor" => 1}]},
          {[@crypt, @flate], nil, [@flate], nil}
        ] do
      dictionary = %{
        "Filter" => filters,
        "DecodeParms" => parameters,
        "Length" => 5,
        "Test" => nil
      }

      assert {:ok, %{@ref => %{stream: "clear", value: decrypted}}, updated} =
               EncryptedObjects.decrypt(objects(dictionary, "clear"), security, fn _ -> true end)

      assert decrypted["Filter"] == remaining
      assert decrypted["DecodeParms"] == remaining_params

      assert {:error, {:unsupported_pdf_feature, %{message: message}}} =
               ProtectionValidator.rebuild_request(%{protection: updated}, nil)

      assert message =~ "explicit stream crypt filters"

      assert {:ok, {16, 0, {:stream, restored, "clear"}}} =
               EncryptedObjects.encrypt_entry({16, 0, {:stream, decrypted, "clear"}}, updated)

      assert restored["Filter"] == [@crypt | List.wrap(remaining)]
      assert hd(restored["DecodeParms"]) == @identity

      assert {:ok, {16, 0, {:stream, _, "clear"}}} =
               EncryptedObjects.encrypt_entry(
                 {16, 0,
                  {:stream, %{"Filter" => @flate, "DecodeParms" => %{"Predictor" => 1}}, "clear"}},
                 updated
               )
    end
  end

  test "classifies terminal embedded-file references and optional related-file groups" do
    security = %{context("aes128-r4").protection | embedded_method: :identity}
    primary = {:ref, {1, 0}}
    related = {:ref, {2, 0}}
    missing = {:ref, {99, 0}}
    file_type = {:name, "EmbeddedFile"}
    name = {:string, "sidecar.txt"}
    document = %{objects: %{}}
    filespec = %{"Type" => {:name, "Filespec"}, "EF" => %{"UF" => primary}}

    prepare = fn spec ->
      ProtectionValidator.prepare_stream_types(document, security, [
        {1, 0, {:stream, %{}, "primary"}},
        {2, 0, {:stream, %{}, "sidecar"}},
        {3, 0, {:value, spec}},
        {4, 0, {:value, nil}},
        {5, 0, {:value, {:name, "Custom"}}},
        {6, 0, {:stream, %{"Type" => {:ref, {5, 0}}}, "ordinary"}},
        {7, 0, {:value, %{"Type" => {:name, "Other"}, "EF" => false}}}
      ])
    end

    assert {:ok, %{stream_types: %{{1, 0} => ^file_type, {2, 0} => ^file_type} = types}} =
             prepare.(Map.put(filespec, "RF", %{"UF" => [name, related]}))

    assert map_size(types) == 2

    for optional <- [nil, {:ref, {4, 0}}, %{"UF" => {:ref, {4, 0}}}] do
      assert {:ok, %{stream_types: %{{1, 0} => ^file_type} = types}} =
               prepare.(Map.put(filespec, "RF", optional))

      assert map_size(types) == 1
    end

    for invalid <- [
          %{"EF" => true},
          %{"RF" => missing},
          %{"EF" => %{"UF" => missing}},
          %{"EF" => %{"UF" => %{}}},
          %{"EF" => %{"UF" => {:ref, {6, 0}}}},
          %{"RF" => %{"UF" => false}},
          %{"RF" => %{"F" => [name, related]}},
          %{"RF" => %{"UF" => [name]}},
          %{"RF" => %{"UF" => [name, missing]}}
        ] do
      assert {:error, {:invalid_pdf_input, _}} = prepare.(Map.merge(filespec, invalid))
    end
  end

  test "rejects malformed explicit crypt filters and AES ciphertext" do
    security = context("aes128-r4").protection

    for {filters, params, reason} <- [
          {[@flate, @crypt], nil, :invalid_pdf_input},
          {[@crypt, @crypt], [@identity, @identity], :invalid_pdf_input},
          {[@crypt], @identity, :invalid_pdf_input},
          {@crypt, %{"Name" => {:name, "Unknown"}}, :unsupported_pdf_feature},
          {@crypt, 5, :invalid_pdf_input}
        ] do
      dictionary = %{"Filter" => filters, "DecodeParms" => params}

      assert {:error, {^reason, %{stage: :encryption}}} =
               EncryptedObjects.decrypt(objects(dictionary, ""), security, fn _ -> true end)
    end

    assert {:ok, <<iv::binary-15, last, ciphertext::binary>>} =
             StandardSecurity.crypt(:encrypt, security, :aes128, @ref, "one block")

    copy = iv <> <<Bitwise.bxor(last, 7)>> <> ciphertext

    for bytes <- [copy, "not blocks"] do
      assert {:error, {:invalid_pdf_input, %{message: message}}} =
               StandardSecurity.crypt(:decrypt, security, :aes128, @ref, bytes)

      assert message =~ "padding or length"
    end

    for value <- [{:hex, "not blocks"}, [{:hex, "not blocks"}], %{"Text" => {:hex, "not blocks"}}] do
      assert {:error, {:invalid_pdf_input, _}} =
               EncryptedObjects.decrypt(objects(value, nil), security, fn _ -> true end)
    end
  end

  test "validates normalized passwords and revision 6 permissions" do
    assert {:ok, "x y"} = Saslprep.prepare("x\u00AD\u00A0y")
    assert {:ok, "IX"} = Saslprep.prepare("\u2168")
    assert {:ok, "שלום"} = Saslprep.prepare("שלום")
    assert :error = Saslprep.prepare("אaא")
    assert :error = Saslprep.prepare("א1")
    assert :error = Saslprep.prepare("a\u0007")
    assert :error = Saslprep.prepare("\u{1F60A}")
    assert :error = Saslprep.prepare("\u{1D2C}")
    assert {:ok, "\u{2136A}"} = Saslprep.prepare("\u{2F868}")

    for {name, password} <- [{"aes128-r4", "東京"}, {"aes256-r6", <<255>>}, {"aes256-r6", "bad\a"}] do
      assert {:error, {:encrypted_pdf, %{stage: :encryption}}} =
               Reader.read_context(fixture(name), password)
    end

    context = context("aes256-r6")
    trailer = context.document.trailer
    {:ref, ref} = trailer["Encrypt"]
    permissions = context.document.objects[ref].value["P"]
    objects = put_in(context.document.objects, [ref, :value, "P"], Bitwise.bxor(permissions, 16))

    assert {:error, {:encrypted_pdf, %{stage: :encryption}}} =
             ProtectionValidator.authenticate(trailer, objects, "reader")
  end

  test "charges encryption work to the shared resource limit" do
    context = context("aes256-r6")
    pdf = fixture("source")
    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)
    Limits.install(%{limits | max_work: 100})

    assert {:error, {:resource_limit_exceeded, %{stage: :encryption}}} =
             ProtectionValidator.authenticate(
               context.document.trailer,
               context.document.objects,
               "reader"
             )

    assert {:error, {:resource_limit_exceeded, %{stage: :encryption}}} =
             StandardSecurity.crypt(:encrypt, context.protection, :aes256, @ref, pdf)
  end

  test "reports a resource limit reached during encryption of an output object" do
    pdf = fixture("source")
    security = context("aes128-r4").protection
    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)

    {{:ok, _}, reading_work} =
      ResourceBudget.measure_operation(:max_work, fn -> Reader.read_admitted(pdf) end)

    Limits.install(%{limits | max_work: reading_work})

    assert {{:error, {:resource_limit_exceeded, %{stage: :encryption}}}, _} =
             ResourceBudget.measure_operation(:max_work, fn ->
               ProtectionWriter.write(pdf, {:preserve, security})
             end)
  end

  test "accepts explicit encryption settings and enforces option shapes" do
    assert {:ok, %{permissions: -4}} = ProtectionValidator.output_options(Map.new(@settings))

    assert {:ok, %{permissions: mask}} =
             ProtectionValidator.output_options(@settings ++ [permissions: [:print, :assemble]])

    assert mask == -316

    for invalid <- [
          :invalid,
          [{:owner_password, "owner"}, {:owner_password, "other"}],
          @settings ++ [permissions: :invalid]
        ] do
      assert {:error, {:invalid_options, _}} = ProtectionValidator.output_options(invalid)
    end

    assert {:error, {:invalid_options, _}} =
             ProtectionValidator.rebuild_options(password: :invalid)

    assert {:error, {:invalid_options, _}} = ProtectionValidator.rebuild_options(:invalid)

    assert {:error, {:invalid_options, _}} = Annotations.list(fixture("source"), :invalid)

    assert {:error, {:invalid_options, _}} =
             Annotations.list(fixture("source"), password: :invalid)

    assert {:error, {:invalid_options, _}} = Stamp.page_numbers(fixture("source"), :invalid)

    assert {:error, {:invalid_options, _}} = Stamp.page_numbers(fixture("source"), [:invalid])

    assert {:error, {:invalid_options, _}} =
             Stamp.overlay(fixture("source"), fixture("source"), :invalid)

    assert {:ok, options} = ProtectionValidator.output_options(@settings)

    assert {:ok, protected} =
             ProtectionWriter.write(fixture("source-object-streams"), {:new, options})

    assert {:ok, %{protection: %{revision: 6}}} =
             Reader.read_for_import(protected, :new, "reader")

    assert {:error, {:unsupported_pdf_feature, _}} =
             ProtectionValidator.preserve(%{first_id: "short"}, {2, 0})
  end

  test "applies revision 2 permissions using the legacy permission bits" do
    security = %{context("rc4-r2").protection | permissions: -64}

    assert {:error, {:unsupported_pdf_feature, %{stage: :permissions}}} =
             ProtectionValidator.require_permission(%{protection: security}, :assemble)

    assert {:error, {:unsupported_pdf_feature, %{stage: :permissions}}} =
             ProtectionValidator.require_permission(%{protection: security}, :fill_forms)
  end

  defp objects(value, stream),
    do: %{@ref => %{value: value, stream: stream, tokens: [], offset: 0}}

  defp context(name) do
    assert {:ok, context} = Reader.read_context(fixture(name), "reader")
    context
  end

  defp fixture(name), do: File.read!(Paths.fixture("pdf_protection/#{name}.pdf"))
end
