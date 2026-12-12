defmodule NativeElixirPdfUtilities.DocumentRebuildTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{
    Attachments,
    Forms,
    HtmlToPdf,
    Info,
    Merge,
    Outlines,
    Split,
    Transform
  }

  alias NativeElixirPdfUtilities.Pdf.Reader

  test "retains a shared field's surviving values, appearances, and widget parents" do
    form = shared_form()
    assert {:ok, [%{name: "Order", value: "100"}]} = Forms.fields(form)
    assert {:ok, merged} = Merge.merge([pdf([""]), form])
    assert_field(merged, [2, 3], "100")

    assert {:ok, picked} = Transform.pick_pages(merged, [3, 2])
    assert_field(picked, [2, 1], "100")

    assert {:ok, rotated} = Transform.rotate_pages(picked, 90, pages: [1])
    assert {:ok, %{pages: [%{rotate: 180}, _]}} = Reader.read(rotated)
    assert_field(rotated, [2, 1], "100")

    assert {:ok, [first, second]} = Split.by_page(rotated)
    for split <- [first, second], do: assert_field(split, [1], "100")

    assert {:ok, filled} = Forms.fill(first, %{"Order" => "250"})
    assert_field(filled, [1], "250")

    assert {:ok, cover} = Transform.delete_pages(merged, [2, 3])
    assert {:ok, []} = Forms.fields(cover)
  end

  test "widget activation and additional actions follow their source destinations through assembly" do
    for target <- [1, 2], additional <- ["26 0 R", "<< /U 24 0 R /Fo 25 0 R >>"] do
      source =
        pdf(["/Annots [21 0 R 22 0 R 23 0 R]", ""],
          catalog:
            "/Names << /Dests << /Names [(Details) [4 0 R /FitH 42]] >> >> /AcroForm << /Fields [20 0 R] >> /URI << /Base (https://example.org/) >>",
          objects: [
            {20, "<< /FT /Btn /Ff 65536 /T (Go) /Kids [21 0 R 22 0 R] >>"},
            {21,
             "<< /Subtype /Widget /Rect [1 1 40 20] /P 3 0 R /Parent 20 0 R /A 24 0 R /AA #{additional} /AP << /N 27 0 R >> >>"},
            {22,
             "<< /Subtype /Widget /Rect [1 22 40 41] /P 3 0 R /Parent 20 0 R /AA #{additional} /AP << /N 27 0 R >> >>"},
            {23, "<< /Subtype /Link /Rect [1 42 40 61] /Dest (Details) >>"},
            {24, "<< /S /GoTo /D (Details) >>"},
            {25,
             "<< /S /URI /URI (guide) /Next [24 0 R << /S /GoToR /F (other.pdf) /D (Details) >>] >>"},
            {26, "<< /U 24 0 R /Fo 25 0 R >>"},
            {27, appearance()}
          ]
        )

      opts = [pdf_version: target]
      assert {:ok, merged} = Merge.merge([source, source], opts)
      assert {:ok, [%{name: "Go_1"}, %{name: "Go_2"}]} = Forms.fields(merged)
      assert {:ok, reordered} = Transform.pick_pages(merged, [4, 3, 1, 2], opts)
      assert {:ok, [single, _]} = Split.by_page(source, opts)

      for {output, owner, destination} <- [
            {merged, 1, 2},
            {merged, 3, 4},
            {reordered, 2, 1},
            {reordered, 3, 4},
            {single, 1, nil}
          ] do
        {doc, _catalog} = opened(output)
        [first, second | links] = page_dictionary(doc, Enum.at(doc.pages, owner - 1))["Annots"]
        assert {:ok, widget} = Reader.dictionary(doc, first)
        assert {:ok, other} = Reader.dictionary(doc, second)
        if destination, do: assert(widget["AA"] == other["AA"])
        assert widget["AP"] == other["AP"]
        assert {:ok, %{"Kids" => [^first, ^second]}} = Reader.dictionary(doc, widget["Parent"])
        assert {:ok, events} = Reader.dictionary(doc, widget["AA"])
        assert {:ok, focus} = Reader.dictionary(doc, events["Fo"])
        assert focus["URI"] == {:string, "https://example.org/guide"}

        remote = %{
          "S" => {:name, "GoToR"},
          "F" => {:string, "other.pdf"},
          "D" => {:string, "Details"}
        }

        if destination do
          expected = [{:ref, Enum.at(doc.pages, destination - 1).ref}, {:name, "FitH"}, 42]
          [link] = links
          assert {:ok, %{"Dest" => ^expected}} = Reader.dictionary(doc, link)
          assert widget["A"] == events["U"]
          assert {:ok, %{"D" => ^expected}} = Reader.dictionary(doc, events["U"])
          assert focus["Next"] == [widget["A"], remote]
        else
          assert links == []
          refute Map.has_key?(widget, "A")
          refute Map.has_key?(events, "U")
          assert focus["Next"] == [remote]
        end
      end
    end
  end

  test "removing a widget activation keeps its suppressed mouse-up action inactive" do
    events = "<< /U << /S /GoTo /D [3 0 R /Fit] >> /Fo << /S /Named /N /FirstPage >> >>"

    for additional <- [events, "24 0 R"], order <- ["20 0 R 21 0 R", "21 0 R 20 0 R"] do
      make_widget = fn name, primary ->
        "<< /Subtype /Widget /FT /Btn /Ff 65536 /T (#{name}) /P 3 0 R /Rect [0 0 40 20] /AP << /N 22 0 R >> /AA #{additional} #{primary} >>"
      end

      source =
        pdf(["/Annots [#{order}]", ""],
          catalog: "/AcroForm << /Fields [20 0 R 21 0 R] >>",
          objects: [
            {20, make_widget.("Primary", "/A << /S /GoTo /D [4 0 R /Fit] >>")},
            {21, make_widget.("MouseUp", "")},
            {22, appearance()},
            {24, events}
          ]
        )

      for target <- [1, 2], selection <- [[1], [2, 1]] do
        assert {:ok, output} = Transform.pick_pages(source, selection, pdf_version: target)
        {doc, catalog} = opened(output)

        assert {:ok, %{"Fields" => [primary, fallback]}} =
                 Reader.dictionary(doc, catalog["AcroForm"])

        assert {:ok, primary} = Reader.dictionary(doc, primary)
        assert {:ok, fallback} = Reader.dictionary(doc, fallback)
        assert {:ok, primary_events} = Reader.dictionary(doc, primary["AA"])
        assert {:ok, events} = Reader.dictionary(doc, fallback["AA"])
        assert events["U"]["D"] == [{:ref, List.last(doc.pages).ref}, {:name, "Fit"}]
        assert events["Fo"] == %{"S" => {:name, "Named"}, "N" => {:name, "FirstPage"}}
        assert primary_events["Fo"] == events["Fo"]

        if selection == [1] do
          refute Map.has_key?(primary, "A")
          refute Map.has_key?(primary_events, "U")
        else
          assert primary["A"]["D"] == [{:ref, hd(doc.pages).ref}, {:name, "Fit"}]
          assert primary_events["U"] == events["U"]
        end
      end
    end
  end

  test "widget additional actions accept PDF null and diagnose a non-dictionary" do
    for {entry, valid?} <- [{"null", true}, {"[]", false}] do
      source =
        pdf(["/Annots [20 0 R]"],
          catalog: "/AcroForm << /Fields [20 0 R] >>",
          objects: [
            {20,
             "<< /Subtype /Widget /FT /Btn /Ff 65536 /T (Go) /Rect [0 0 40 20] /P 3 0 R /AA 21 0 R /AP << /N 22 0 R >> >>"},
            {21, entry},
            {22, appearance()}
          ]
        )

      if valid? do
        assert {:ok, output} = Transform.pick_pages(source, [1])
        assert {:ok, [%{name: "Go"}]} = Forms.fields(output)
      else
        assert {:error, {:invalid_pdf_input, %{stage: :annotations, message: message}}} =
                 Transform.pick_pages(source, [1])

        assert message =~ "widget /AA"
      end
    end
  end

  test "two copies of a five-page form keep separate field values and repeated widgets" do
    assert {:ok, source} = Merge.merge([shared_form(), pdf(["", "", ""])])
    assert {:ok, merged} = Merge.merge([source, source])
    assert {:ok, "1.7"} = NativeElixirPdfUtilities.Info.version(merged)
    assert {:ok, 10} = NativeElixirPdfUtilities.Info.page_count(merged)
    assert {:ok, updated} = Forms.fill(merged, %{"Order_1" => "Bob", "Order_2" => "Alice"})
    assert {:ok, [first, second]} = Forms.fields(updated)

    assert {first.name, first.value, Enum.map(first.widgets, & &1.page)} ==
             {"Order_1", "Bob", [1, 2]}

    assert {second.name, second.value, Enum.map(second.widgets, & &1.page)} ==
             {"Order_2", "Alice", [6, 7]}
  end

  test "suffixes use input positions and reserve names already owned by other inputs" do
    make = fn names ->
      fields = Enum.with_index(names, 20)
      refs = Enum.map_join(fields, " ", fn {_, id} -> "#{id} 0 R" end)

      pdf([""],
        catalog: "/AcroForm << /Fields [#{refs}] >>",
        objects:
          Enum.map(fields, fn {name, id} -> {id, "<< /FT /Tx /T (#{name}) /V (same) >>"} end)
      )
    end

    source = make.(["customer"])
    reserved = make.(["customer_1"])
    assert {:ok, merged} = Merge.merge([source, reserved, pdf([""]), source])
    assert {:ok, fields} = Forms.fields(merged)
    assert Enum.map(fields, & &1.name) == ["customer_1_2", "customer_1", "customer_4"]

    assert {:error, {:invalid_form, %{source: "merge input 2"}}} =
             Merge.merge([source, make.(["customer_1", "customer_1"])])
  end

  test "reset and submit scope stays with the source across omissions, exclusions and field trees" do
    source =
      pdf(["/AA << /O 27 0 R /C 28 0 R >>"],
        catalog: "/AcroForm << /Fields [20 0 R 23 0 R 24 0 R] >>",
        objects: [
          {20, "<< /T (Customer) /Kids [21 0 R 22 0 R] >>"},
          {21, "<< /FT /Tx /Parent 20 0 R /T (Name) /V (Alice) >>"},
          {22, "<< /FT /Tx /Parent 20 0 R /T (Local) /Ff 4 >>"},
          {23, "<< /FT /Btn /T (Go) /Ff 65536 >>"},
          {24, "<< /FT /Tx /T (Order) >>"},
          {27,
           "<< /S /ResetForm /Flags 1 /Next [<< /S /ResetForm /Fields [20 0 R] >> << /S /ResetForm /Flags 1 /Fields [(Customer)] >>] >>"},
          {28,
           "<< /S /SubmitForm /F (example.invalid) /Flags 31 0 R /Fields null /Next << /S /SubmitForm /F (example.invalid) /Fields [(Foreign) 23 0 R 22 0 R] >> >>"},
          {31, "3"}
        ]
      )

    other =
      pdf(["/AA << /O << /S /ResetForm >> >>"],
        catalog: "/AcroForm << /Fields [20 0 R] >>",
        objects: [{20, "<< /FT /Tx /T (Foreign) >>"}]
      )

    plain = pdf(["/AA << /O << /S /ResetForm >> >>"])

    for target <- [1, 2] do
      assert {:ok, merged} = Merge.merge([source, other, plain], pdf_version: target)
      {doc, catalog} = opened(merged)

      assert {:ok, %{"Fields" => [parent, go, order, foreign]}} =
               Reader.dictionary(doc, catalog["AcroForm"])

      assert {:ok, %{"Kids" => [name, local]}} = Reader.dictionary(doc, parent)
      [a, b, c] = Enum.map(doc.pages, &page_dictionary(doc, &1)["AA"])
      assert {:ok, reset} = Reader.dictionary(doc, a["O"])

      assert %{
               "Flags" => 0,
               "Fields" => [^name, ^local, ^go, ^order],
               "Next" => [inclusion, exclusion]
             } = reset

      assert inclusion["Fields"] == [name, local]
      assert %{"Flags" => 0, "Fields" => [^go, ^order]} = exclusion
      assert {:ok, submit} = Reader.dictionary(doc, a["C"])

      assert %{
               "Flags" => 2,
               "Fields" => [^name, ^order],
               "F" => {:string, "example.invalid"},
               "Next" => explicit
             } = submit

      assert explicit["Fields"] == [go]
      assert b["O"]["Fields"] == [foreign]
      assert c["O"]["Flags"] == 1

      assert Enum.sort(c["O"]["Fields"]) ==
               Enum.map(~w(Customer.Local Customer.Name Foreign Go Order), &{:string, &1})
    end
  end

  test "shared reset action reached directly and via Next keeps an empty selection" do
    source =
      pdf(["/AA << /O 21 0 R /C << /S /Named /N /FirstPage /Next 21 0 R >> >>"],
        catalog: "/AcroForm << /Fields [20 0 R] >>",
        objects: [
          {20, "<< /FT /Tx /T (Customer) >>"},
          {21, "<< /S /ResetForm /Fields [(Customer)] /Flags 1 >>"}
        ]
      )

    assert {:ok, merged} = Merge.merge([source, source])
    {doc, _} = opened(merged)

    for page <- doc.pages do
      actions = page_dictionary(doc, page)["AA"]
      assert actions["C"]["Next"] == actions["O"]

      assert {:ok,
              %{"Flags" => 1, "Fields" => [{:string, "Customer_1"}, {:string, "Customer_2"}]}} =
               Reader.dictionary(doc, actions["O"])
    end
  end

  test "multi-input form merges diagnose invalid selection operands and document-wide submissions" do
    make = fn action ->
      pdf(["/AA << /O #{action} >>"],
        catalog: "/AcroForm << /Fields [20 0 R] >>",
        objects: [{20, "<< /FT /Tx /T (Name) >>"}]
      )
    end

    for flags <- [64, 128, 256] do
      source = make.("<< /S /SubmitForm /F (example.invalid) /Flags #{flags} >>")
      assert {:ok, _} = Merge.merge([source])

      assert {:error, {:unsupported_pdf_feature, %{message: message}}} =
               Merge.merge([source, source])

      assert message =~ "document-wide SubmitForm"
    end

    for bad <- ["/Flags (wrong)", "/Fields (Name)", "/Fields [<FEFF01>]"] do
      source = make.("<< /S /ResetForm #{bad} >>")
      assert {:error, {:invalid_pdf_input, %{stage: :form}}} = Merge.merge([source, source])
    end
  end

  test "FDF EmbedForm is document-wide even when the submit action selects one field" do
    make = fn flags, fields ->
      pdf(["/AA << /C << /S /Named /N /FirstPage /Next 21 0 R >> >>"],
        catalog: if(fields, do: "/AcroForm << /Fields [20 0 R] >>"),
        objects: [
          {20, "<< /FT /Tx /T (customer) >>"},
          {21,
           "<< /S /SubmitForm /F << /FS /URL /F (https://example.invalid/forms) >> /Fields [(customer)] /Flags 22 0 R >>"},
          {22, Integer.to_string(flags)}
        ]
      )
    end

    for target <- [1, 2] do
      for has_fields <- [true, false] do
        source = make.(8192, has_fields)
        assert {:ok, _} = Merge.merge([source], pdf_version: target)

        assert {:error,
                {:unsupported_pdf_feature, %{stage: :form, operation: :merge, message: message}}} =
                 Merge.merge([source, pdf([""])], pdf_version: target)

        assert message =~ "document-wide SubmitForm"
      end

      assert {:ok, plain} = Merge.merge([make.(0, false), pdf([""])], pdf_version: target)
      {plain_doc, _} = opened(plain)
      next = page_dictionary(plain_doc, hd(plain_doc.pages))["AA"]["C"]["Next"]
      assert {:ok, %{"Fields" => [{:string, "customer"}]}} = Reader.dictionary(plain_doc, next)

      for flags <- [8192 + 4, 8192 + 32] do
        source = make.(flags, true)
        assert {:ok, merged} = Merge.merge([source, source], pdf_version: target)
        {doc, catalog} = opened(merged)
        assert {:ok, form} = Reader.dictionary(doc, catalog["AcroForm"])

        for {page, field} <- Enum.zip(doc.pages, form["Fields"]) do
          action_ref = page_dictionary(doc, page)["AA"]["C"]["Next"]

          assert {:ok, %{"Fields" => [^field], "Flags" => bits}} =
                   Reader.dictionary(doc, action_ref)

          assert {:ok, ^flags} = Reader.resolve(doc, bits)
        end
      end
    end
  end

  test "FDF import survives a merge only when field names in its own input are preserved" do
    importing =
      pdf([""],
        catalog: "/AcroForm << /Fields [20 0 R] >>",
        objects: [
          {20,
           "<< /FT /Tx /T (customer) /AA << /K << /S /Named /N /FirstPage /Next [21 0 R] >> >> >>"},
          {21, "<< /S /ImportData /F (customer-data.fdf) >>"}
        ]
      )

    other =
      pdf([""],
        catalog: "/AcroForm << /Fields [20 0 R] >>",
        objects: [{20, "<< /FT /Tx /T (order) >>"}]
      )

    for target <- [1, 2] do
      assert {:error,
              {:unsupported_pdf_feature, %{stage: :form, operation: :merge, message: message}}} =
               Merge.merge([importing, importing], pdf_version: target)

      assert message =~ "ImportData"

      for inputs <- [[importing], [importing, other, other]] do
        assert {:ok, merged} = Merge.merge(inputs, pdf_version: target)
        {doc, catalog} = opened(merged)
        assert {:ok, %{"Fields" => [customer | _]}} = Reader.dictionary(doc, catalog["AcroForm"])

        assert {:ok, %{"T" => {:string, "customer"}, "AA" => %{"K" => %{"Next" => [entry]}}}} =
                 Reader.dictionary(doc, customer)

        assert {:ok, %{"S" => {:name, "ImportData"}, "F" => {:string, "customer-data.fdf"}}} =
                 Reader.dictionary(doc, entry)
      end
    end
  end

  test "form default appearance compatibility uses operator bytes across direct and indirect strings" do
    make = fn entry, object ->
      pdf([""],
        catalog: "/AcroForm << /Fields [20 0 R] /DA #{entry} >>",
        objects: [{20, "<< /FT /Tx /T (Name) >>"}, {21, object}]
      )
    end

    operators = "/Helv 10 Tf 0 g"
    literal = "(#{operators})"
    indirect = make.("21 0 R", literal)
    hex = make.("21 0 R", "<#{Base.encode16(operators)}>")
    direct = make.(literal, "null")

    for target <- [1, 2], copy <- [indirect, direct, hex] do
      assert {:ok, result} = Merge.merge([indirect, copy], pdf_version: target)
      {doc, catalog} = opened(result)
      assert {:ok, form} = Reader.dictionary(doc, catalog["AcroForm"])
      assert {:ok, {:string, ^operators}} = Reader.resolve(doc, form["DA"])
      assert {:ok, [%{name: "Name_1"}, %{name: "Name_2"}]} = Forms.fields(result)
    end

    assert {:error, {:unsupported_pdf_feature, %{message: message}}} =
             Merge.merge([indirect, make.("21 0 R", "(/Helv 20 Tf 0 g)")])

    assert message =~ "incompatible AcroForm /DA"
  end

  test "renamed field trees preserve nested hide targets and reject opaque or malformed actions" do
    make = fn action ->
      pdf(["/AA << /O #{action} >>"],
        catalog: "/AcroForm << /Fields [20 0 R] >>",
        objects: [
          {20, "<< /T (Contact) /Kids [21 0 R] >>"},
          {21, "<< /FT /Tx /T (Name) /Parent 20 0 R /V (Ada) >>"}
        ]
      )
    end

    source = make.("<< /S /Hide /T [(Contact.Name) (external) 21 0 R] >>")
    assert {:ok, merged} = Merge.merge([source, source])
    assert {:ok, fields} = Forms.fields(merged)
    assert Enum.map(fields, & &1.name) == ["Contact_1.Name", "Contact_2.Name"]
    {document, _catalog} = opened(merged)

    for {page, index} <- Enum.with_index(document.pages, 1) do
      name = "Contact_#{index}.Name"

      assert [{:string, ^name}, {:string, "external"}, {:ref, _}] =
               page_dictionary(document, page)["AA"]["O"]["T"]
    end

    malformed = make.("<< /S /Hide /T [<FEFF01>] >>")
    assert {:error, {:invalid_pdf_input, %{stage: :form}}} = Merge.merge([source, malformed])
    script = make.("<< /S /JavaScript /JS (example) >>")
    assert {:ok, _} = Merge.merge([script])

    assert {:error, {:unsupported_pdf_feature, %{message: message}}} =
             Merge.merge([source, script])

    assert message =~ "JavaScript"
  end

  test "unresolved resource cycles cannot establish that two default fonts are interchangeable" do
    source =
      pdf([""],
        catalog: "/AcroForm << /Fields [20 0 R] /DR << /Font << /F 21 0 R >> >> >>",
        objects: [{20, "<< /FT /Tx /T (Name) >>"}, {21, "<< /Type /Font /Related 21 0 R >>"}]
      )

    assert {:error, {:unsupported_pdf_feature, %{message: message}}} =
             Merge.merge([source, source])

    assert message =~ "AcroForm /DR"
  end

  test "combines compatible distinct fields without changing their names" do
    first =
      pdf([""],
        catalog: "/AcroForm << /Fields [20 0 R] >>",
        objects: [{20, "<< /FT /Tx /T (A) >>"}]
      )

    second =
      pdf([""],
        catalog: "/AcroForm << /Fields [20 0 R] >>",
        objects: [{20, "<< /FT /Tx /T (B) >>"}]
      )

    assert {:ok, merged} = Merge.merge([first, second])
    assert {:ok, [%{name: "A"}, %{name: "B"}]} = Forms.fields(merged)
  end

  test "rebuilds labels, named destinations, and reply chains after reorder and split" do
    source =
      pdf(["/Annots [20 0 R 21 0 R]", "/Annots [22 0 R]", ""],
        catalog:
          "/PageLabels 25 0 R /Dests << /Opening [3 0 R /Fit] >> /Names << /Dests 28 0 R >>",
        objects: [
          {20, "<< /Type /Annot /Subtype /Text /Rect [1 1 10 10] /Contents (parent) /P 3 0 R >>"},
          {21, "<< /Type /Annot /Subtype /Link /Rect [10 10 30 30] /Dest (Next) >>"},
          {22, "<< /Type /Annot /Subtype /Text /Rect [2 2 14 14] /P 4 0 R /IRT 20 0 R /RT /R >>"},
          {25, "<< /Kids [26 0 R 27 0 R] >>"},
          {26, "<< /Limits [0 0] /Nums [0 << /S /r >>] >>"},
          {27, "<< /Limits [1 1] /Nums [1 << /S /D /P (A-) /St 7 >>] >>"},
          {28, "<< /Names [(Next) [4 0 R /Fit] (Third) [5 0 R /Fit]] >>"}
        ]
      )

    assert {:ok, reordered} = Transform.pick_pages(source, [2, 1])
    {doc, catalog} = opened(reordered)
    [second, first] = doc.pages

    assert [0, %{"P" => {:string, "A-"}, "St" => 7}, 1, %{"S" => {:name, "r"}, "St" => 1}] =
             catalog["PageLabels"]["Nums"]

    assert %{"Opening" => [{:ref, first_ref}, {:name, "Fit"}]} = catalog["Dests"]
    assert first_ref == first.ref

    assert %{"Dests" => %{"Names" => [{:hex, "Next"}, [{:ref, second_ref}, {:name, "Fit"}]]}} =
             catalog["Names"]

    assert second_ref == second.ref
    assert {:ok, [note, link]} = Reader.resolve(doc, page_dictionary(doc, first)["Annots"])
    assert {:ok, %{"Dest" => [{:ref, ^second_ref}, {:name, "Fit"}]}} = Reader.resolve(doc, link)
    assert {:ok, [reply]} = Reader.resolve(doc, page_dictionary(doc, second)["Annots"])
    assert {:ok, %{"IRT" => ^note, "P" => {:ref, ^second_ref}}} = Reader.resolve(doc, reply)

    assert {:ok, [first_only, second_only, _]} = Split.by_page(source)
    {doc, _catalog} = opened(first_only)
    assert {:ok, [%{"Subtype" => {:name, "Text"}}]} = annotations(doc)
    {doc, catalog} = opened(second_only)
    assert {:ok, [reply]} = annotations(doc)
    refute Map.has_key?(reply, "IRT")
    refute Map.has_key?(reply, "RT")
    refute Map.has_key?(catalog, "Dests")
    assert [0, %{"St" => 7}] = catalog["PageLabels"]["Nums"]
  end

  test "qualifies duplicate destination names without changing their page targets" do
    pages = pdf(["", ""], catalog: "/Dests << /Chapter [4 0 R /Fit] >>")
    assert {:ok, merged} = Merge.merge([pages, pages])
    {doc, catalog} = opened(merged)
    [_, second, _, fourth] = doc.pages
    assert catalog["Dests"]["Chapter"] == [{:ref, second.ref}, {:name, "Fit"}]
    assert catalog["Dests"]["Chapter~2"] == [{:ref, fourth.ref}, {:name, "Fit"}]
    assert {:ok, one_page} = Transform.delete_pages(pages, [2])
    {_doc, catalog} = opened(one_page)
    refute Map.has_key?(catalog, "Dests")
  end

  test "preserves attachment bytes and reserves authored names before renaming duplicates" do
    source = embedded("item.xml", <<0, 1, 255>>)
    assert {:ok, picked} = Transform.pick_pages(source, [1])

    assert {:ok, [%{filename: "item.xml", description: "Data", size: 3}]} =
             Attachments.list(picked)

    assert {:ok, merged} = Merge.merge([source, embedded("other.txt", "other")])
    assert {:ok, files} = Attachments.list(merged)
    assert Enum.sort(Enum.map(files, & &1.filename)) == ["item.xml", "other.txt"]
    {document, catalog} = opened(merged)
    assert %{"EmbeddedFiles" => %{"Names" => names}} = catalog["Names"]

    assert Enum.map(Enum.chunk_every(names, 2), fn [{:hex, name}, ref] ->
             assert {:ok, %{"EF" => %{"F" => data}}} = Reader.resolve(document, ref)
             assert {:ok, bytes} = Reader.decoded_stream(document, data)
             {name, bytes}
           end) == [{"item.xml", <<0, 1, 255>>}, {"other.txt", "other"}]

    for version <- [1, 2] do
      assert {:ok, merged} =
               Merge.merge(
                 [
                   source,
                   embedded("item_1.xml", "reserved"),
                   pdf([""]),
                   embedded("item.xml", "fourth")
                 ],
                 pdf_version: version
               )

      assert {:ok, 4} = NativeElixirPdfUtilities.Info.page_count(merged)

      expected = %{
        "item_1_2.xml" => <<0, 1, 255>>,
        "item_1.xml" => "reserved",
        "item_4.xml" => "fourth"
      }

      assert {:ok, files} = Attachments.list(merged)
      assert MapSet.new(files, & &1.filename) == MapSet.new(Map.keys(expected))
      for {name, bytes} <- expected, do: assert({:ok, ^bytes} = Attachments.extract(merged, name))
    end
  end

  test "one metadata donor supplies Info, XMP, and remapped viewer preferences" do
    empty = pdf([""], catalog: "/ViewerPreferences << /HideToolbar true >>", info: "<< >>")

    info =
      pdf(["", ""],
        catalog: "/ViewerPreferences << /FitWindow true /PrintPageRange [1 2] >>",
        info: "<< /Title (Info only) >>"
      )

    xmp =
      pdf([""],
        catalog: "/Metadata 20 0 R /ViewerPreferences << /CenterWindow true >>",
        objects: [{20, xmp("XMP only")}]
      )

    both =
      pdf([""],
        catalog: "/Metadata 20 0 R",
        objects: [{20, xmp("Both")}],
        info: "<< /Title (Both) >>"
      )

    assert {:ok, output} = Merge.merge([empty, info, xmp, both])
    {document, catalog} = opened(output)

    assert {:ok, %{"Title" => {:string, "Info only"}}} =
             Reader.resolve(document, document.trailer["Info"])

    refute Map.has_key?(catalog, "Metadata")
    assert catalog["ViewerPreferences"] == %{"FitWindow" => true, "PrintPageRange" => [2, 3]}

    assert {:ok, output} = Merge.merge([empty, xmp, info])
    {document, catalog} = opened(output)
    refute Map.has_key?(document.trailer, "Info")
    assert {:ok, "XMP only"} = Reader.decoded_stream(document, catalog["Metadata"])
    assert catalog["ViewerPreferences"] == %{"CenterWindow" => true}

    assert {:ok, output} = Merge.merge([empty, both, info])
    {document, catalog} = opened(output)
    assert {:ok, "Both"} = Reader.decoded_stream(document, catalog["Metadata"])

    assert {:ok, %{"Title" => {:string, "Both"}}} =
             Reader.resolve(document, document.trailer["Info"])

    refute Map.has_key?(catalog, "ViewerPreferences")

    assert {:ok, selected} = Transform.pick_pages(info, [2])
    {document, catalog} = opened(selected)

    assert {:ok, %{"Title" => {:string, "Info only"}}} =
             Reader.resolve(document, document.trailer["Info"])

    assert catalog["ViewerPreferences"] == %{"FitWindow" => true, "PrintPageRange" => [1, 1]}
  end

  test "uses the first preference donor when no input supplies metadata" do
    preferred = pdf(["", "", ""], catalog: "/ViewerPreferences << /PrintPageRange [1 1 3 3] >>")
    later = pdf([""], catalog: "/ViewerPreferences << /FitWindow true >>")
    assert {:ok, output} = Merge.merge([pdf([""]), preferred, later])
    {_document, catalog} = opened(output)
    assert catalog["ViewerPreferences"] == %{"PrintPageRange" => [2, 2, 4, 4]}
    assert {:ok, output} = Transform.pick_pages(preferred, [2])
    {_document, catalog} = opened(output)
    assert catalog["ViewerPreferences"] == %{}
  end

  test "retains structure and parent-tree indices for retained page content and widgets" do
    source = tagged()
    assert {:ok, output} = Transform.pick_pages(source, [2, 1])
    assert_tags(output, [1, 2], [1, 0, 2])
    assert_field(output, [2], "100")

    assert {:ok, [first, second]} = Split.by_page(source)
    assert_tags(first, [1], [0, 2])
    assert_tags(second, [1], [1])
    assert_field(first, [1], "100")
    assert {:ok, []} = Forms.fields(second)

    assert {:ok, cover} = HtmlToPdf.render("<p>Cover</p>")
    assert {:ok, output} = Merge.merge([cover, source])
    assert_tags(output, [2, 3], [0, 1, 2])
    assert_field(output, [2], "100")
    {_doc, catalog} = opened(output)
    refute get_in(catalog, ["MarkInfo", "Marked"])

    assert {:ok, blank} = Merge.merge([pdf([""]), source])
    {_doc, catalog} = opened(blank)
    assert get_in(catalog, ["MarkInfo", "Marked"]) == true

    assert {:error, {:unsupported_pdf_feature, %{stage: :structure, message: message}}} =
             Merge.merge([cover, source, source])

    assert message =~ "merge input 2 and merge input 3"
  end

  test "diagnoses changed tagging claims and checks surviving tag namespaces against the version" do
    assert {:ok, cover} = HtmlToPdf.render("<p>Cover</p>")

    for part <- [1, 9] do
      claimed =
        tagged(
          metadata:
            ~s(<Description xmlns:ua="http://www.aiim.org/pdfua/ns/id/" ua:part="#{part}"/>)
        )

      assert {:error, {:unsupported_pdf_feature, %{message: message}}} =
               Merge.merge([cover, claimed])

      assert message =~ "XMP conformance"
    end

    plain_metadata = tagged(metadata: "<xmp>opaque</xmp>")
    assert {:ok, _} = Merge.merge([cover, plain_metadata])

    namespaced = tagged(namespace: true)

    assert {:error, {:unsupported_pdf_feature, %{stage: :version}}} =
             Transform.pick_pages(namespaced, [1])

    assert {:ok, result} = Transform.pick_pages(namespaced, [1], pdf_version: 2)
    {document, catalog} = opened(result)

    assert {:ok, %{"Namespaces" => [namespace]}} =
             Reader.resolve(document, catalog["StructTreeRoot"])

    assert {:ok, %{"Type" => {:name, "Namespace"}}} = Reader.resolve(document, namespace)
  end

  test "projects implicit label runs and orders print ranges by the selected pages" do
    source =
      pdf(["", "", "", ""],
        catalog:
          "/PageLabels << /Nums [0 << /P (Cover) >> 2 << /S /D /St 10 >>] >> /ViewerPreferences << /PrintPageRange [3 4 1 2] >>"
      )

    assert {:ok, merged} = Merge.merge([pdf([""]), source])
    {_doc, catalog} = opened(merged)

    assert [0, %{"S" => {:name, "D"}}, 1, %{"P" => {:string, "Cover"}}, 3, %{"St" => 10}] =
             catalog["PageLabels"]["Nums"]

    assert catalog["ViewerPreferences"]["PrintPageRange"] == [2, 5]

    assert {:ok, selected} = Transform.pick_pages(source, [4, 3, 2, 1])
    {_doc, catalog} = opened(selected)

    assert [0, %{"St" => 11}, 1, %{"St" => 10}, 2, %{"P" => {:string, "Cover"}}] =
             catalog["PageLabels"]["Nums"]
  end

  test "later destination names skip names explicitly supplied by any input" do
    source = pdf([""], catalog: "/Dests << /Chapter [3 0 R /Fit] /Chapter~2 [3 0 R /FitH 10] >>")
    assert {:ok, output} = Merge.merge([source, source])
    {doc, catalog} = opened(output)
    [a, b] = doc.pages
    assert catalog["Dests"]["Chapter"] == [{:ref, a.ref}, {:name, "Fit"}]
    assert catalog["Dests"]["Chapter~2"] == [{:ref, a.ref}, {:name, "FitH"}, 10]
    assert catalog["Dests"]["Chapter~3"] == [{:ref, b.ref}, {:name, "Fit"}]
  end

  test "an omitted annotation also removes its dependent popup" do
    direct = "<< /Subtype /Text /Rect [20 20 30 30] >>"

    source =
      pdf(["/Annots [20 0 R]", "/Annots [21 0 R " <> direct <> "]"],
        objects: [
          {20, "<< /Subtype /Text /Rect [1 1 10 10] /Popup 21 0 R >>"},
          {21, "<< /Subtype /Popup /Rect [20 20 40 40] /Parent 20 0 R >>"}
        ]
      )

    assert {:ok, [first, second]} = Split.by_page(source)
    {doc, _} = opened(first)
    assert {:ok, [note]} = annotations(doc)
    refute Map.has_key?(note, "Popup")
    {doc, _} = opened(second)
    assert {:ok, [%{"Subtype" => {:name, "Text"}}]} = annotations(doc)
  end

  test "diagnoses malformed label, information and preference data" do
    for entry <- [
          "/ViewerPreferences (invalid)",
          "/ViewerPreferences << /PrintPageRange [1] >>",
          "/PageLabels << /Nums [0 << /St 0 >>] >>",
          "/PageLabels << /Nums [0 true] >>"
        ] do
      assert {:error, {:invalid_pdf_input, _}} = Merge.merge([pdf([""], catalog: entry)])
    end

    assert {:error, {:invalid_pdf_input, _}} = Merge.merge([pdf([""], info: "42")])

    missing = pdf([""], info: "<< /Title 250 0 R >>")
    assert {:ok, output} = Merge.merge([missing])
    {document, _catalog} = opened(output)
    refute Map.has_key?(document.trailer, "Info")

    cycle = pdf([""], info: "<< /Title 20 0 R >>", objects: [{20, "21 0 R"}, {21, "20 0 R"}])
    assert {:error, {:invalid_pdf_input, %{stage: :resolution}}} = Merge.merge([cycle])

    assert {:ok, output} =
             Merge.merge([pdf([""], version: "2.0", info: "<< /Title <EFBBBFC3A9> >>")])

    {document, _catalog} = opened(output)

    assert {:ok, %{"Title" => {:hex, <<0xFE, 0xFF, 0, 0xE9>>}}} =
             Reader.resolve(document, document.trailer["Info"])

    assert {:error, {:invalid_pdf_input, _}} =
             Merge.merge([pdf([""], version: "2.0", info: "<< /Title <EFBBBFFF> >>")])

    assert {:error, {:unsupported_pdf_feature, %{stage: :version}}} =
             Merge.merge([pdf([""], info: "<< /Title <EFBBBF48656C6C6F> >>")], pdf_version: 2)
  end

  test "uses the target's retained attachment text rules" do
    for {version, field, target, result} <- [
          {"1.7", "(normal)", 2, :ok},
          {"1.7", "<EFBBBF6C6567616379>", 2, :unsupported_pdf_feature},
          {"2.0", "(normal)", 1, :ok},
          {"2.0", "<EFBBBF6D6F6465726E>", 1, :unsupported_pdf_feature},
          {"2.0", "250 0 R", 1, :invalid_pdf_input}
        ] do
      source =
        pdf([""],
          version: version,
          catalog: "/Names << /EmbeddedFiles << /Names [(item) 20 0 R] >> >>",
          objects: [
            {20, "<< /Type /Filespec /F (item.txt) /Desc #{field} /EF << /F 21 0 R >> >>"},
            {21, stream("test", "/Type /EmbeddedFile")}
          ]
        )

      case result do
        :ok -> assert {:ok, _} = Merge.merge([source], pdf_version: target)
        reason -> assert {:error, {^reason, _}} = Merge.merge([source], pdf_version: target)
      end
    end

    for filename <- ["42", "<FEFF00>"] do
      source =
        pdf([""],
          catalog: "/Names << /EmbeddedFiles << /Names [(item) << /F #{filename} >>] >> >>"
        )

      assert {:error, {:invalid_pdf_input, _}} = Merge.merge([source])
    end
  end

  test "retains qualified field names and diagnoses incompatible AcroForm settings" do
    nested =
      pdf([""],
        catalog: "/AcroForm << /Fields [20 0 R] >>",
        objects: [
          {20, "<< /T (Contact) /Kids [21 0 R] >>"},
          {21, "<< /FT /Tx /T (Name) /Parent 20 0 R /V (Ada) >>"}
        ]
      )

    assert {:ok, output} = Transform.pick_pages(nested, [1])
    assert {:ok, [%{name: "Contact.Name", value: "Ada"}]} = Forms.fields(output)

    make = fn name, extra ->
      pdf([""],
        catalog: "/AcroForm << /Fields [20 0 R] #{extra} >>",
        objects: [{20, "<< /FT /Tx /T (#{name}) >>"}]
      )
    end

    a =
      make.(
        "A",
        "/DR << /Font << /A << /Type /Font >> >> /ProcSet [/PDF] >> /NeedAppearances false /SigFlags 1"
      )

    b =
      make.(
        "B",
        "/DR << /Font << /B << /Type /Font >> >> /ProcSet [/PDF] /ColorSpace << /CS /DeviceRGB >> >> /NeedAppearances false /SigFlags 2"
      )

    assert {:ok, output} = Merge.merge([a, b])
    {_doc, catalog} = opened(output)

    assert %{"SigFlags" => 3, "DR" => %{"ColorSpace" => _, "Font" => %{"A" => _, "B" => _}}} =
             catalog["AcroForm"]

    for conflicting <- [
          "/DR << /Font << /A /Other >> >>",
          "/DR << /ProcSet [/Text] >>",
          "/DA (/Fm 12 Tf)"
        ] do
      first =
        make.("A", "/DR << /Font << /A << /Type /Font >> >> /ProcSet [/PDF] >> /DA (/A 12 Tf)")

      assert {:error, {:unsupported_pdf_feature, %{stage: :form}}} =
               Merge.merge([first, make.("B", conflicting)])
    end

    for malformed <- ["/CO true", "/DR true", "/DR << /Font 20 1 R >>"] do
      assert {:error, {:invalid_pdf_input, _}} = Merge.merge([make.("A", malformed)])
    end
  end

  test "checks malformed structure entries and prunes trees on omitted pages" do
    for {root, extra} <- [
          {"<< /K true >>", []},
          {"30 0 R", [{30, "<< /K true >>"}]},
          {"30 0 R", [{30, "<< /K 30 0 R >>"}]},
          {"30 0 R", [{30, "<< /K << /S /P >> >>"}]},
          {"30 0 R", [{30, "<< /K << /Type /Unexpected >> >>"}]},
          {"30 0 R", [{30, "<< /K 0 >>"}]}
        ] do
      source = pdf([""], catalog: "/StructTreeRoot #{root}", objects: extra)

      assert {:error, {:invalid_pdf_input, %{stage: :structure}}} =
               Transform.pick_pages(source, [1])
    end

    source =
      pdf(["", ""],
        catalog: "/StructTreeRoot 30 0 R /MarkInfo << /Marked true >>",
        objects: [
          {30, "<< /Type /StructTreeRoot /K [31 0 R null] >>"},
          {31, "<< /Type /StructElem /S /P /Pg 3 0 R /P 30 0 R >>"}
        ]
      )

    assert {:ok, selected} = Transform.pick_pages(source, [2])
    {_doc, catalog} = opened(selected)
    refute Map.has_key?(catalog, "StructTreeRoot")
    refute Map.has_key?(catalog, "MarkInfo")
  end

  test "remaps tagged XObjects, named element IDs, and parent-tree slots" do
    source =
      pdf(
        [
          "/Resources << /XObject << /Shape 22 0 R >> >> /Contents 20 0 R /StructParents 0",
          "/Contents 21 0 R /StructParents 1"
        ],
        catalog: "/StructTreeRoot 30 0 R /MarkInfo << /Marked true >>",
        objects: [
          {20, stream("/Shape Do")},
          {21, stream("/P <</MCID 0>> BDC 1 1 1 1 re f EMC")},
          {22,
           stream(
             "0 0 10 10 re f",
             "/Type /XObject /Subtype /Form /BBox [0 0 10 10] /StructParent 2"
           )},
          {30,
           "<< /Type /StructTreeRoot /K [31 0 R 32 0 R] /ParentTree 34 0 R /IDTree << /Names [(first) 31 0 R (second) 32 0 R] >> >>"},
          {31,
           "<< /S /Figure /P 30 0 R /Pg 3 0 R /ID (first) /K << /Type /OBJR /Obj 22 0 R >> >>"},
          {32, "<< /S /P /P 30 0 R /Pg 4 0 R /ID (second) /K 0 >>"},
          {34, "<< /Nums [0 32 0 R 1 [32 0 R] 2 31 0 R] >>"}
        ]
      )

    assert {:ok, result} = Transform.pick_pages(source, [1])
    {doc, catalog} = opened(result)

    assert {:ok,
            %{
              "K" => [figure],
              "IDTree" => %{"Names" => [{:hex, "first"}, figure_id]},
              "ParentTree" => %{"Nums" => [2, parent]}
            }} = Reader.resolve(doc, catalog["StructTreeRoot"])

    assert figure == figure_id
    assert figure == parent
    assert {:ok, %{"K" => [%{"Obj" => obj}]}} = Reader.resolve(doc, figure)
    assert {:ok, "0 0 10 10 re f"} = Reader.decoded_stream(doc, obj)
  end

  test "blank untagged covers preserve the marking flag across merge and selection" do
    for {version, target} <- [{"1.7", 1}, {"2.0", 2}] do
      opts = [pdf_version: target]

      assert {:ok, report} =
               HtmlToPdf.render("<h1>Report</h1>", [tagged: true, lang: "en"] ++ opts)

      for {contents, marked?} <- [
            {[stream("")], true},
            {[stream("% only a comment\r\n")], true},
            {[
               stream(:zlib.compress("q 1 0 0"), "/Filter /FlateDecode"),
               stream("rg 0 0 0 0 K Q")
             ], true},
            {[stream("q 1 0 0 rg"), stream("2 2 8 8 re f Q")], false},
            {[stream("/Span << /ActualText (Report) >> BDC EMC")], false},
            {[stream("/DeviceRGB cs /RelativeColorimetric ri")], true},
            {[stream("BX Unknown EX")], false},
            {[stream("1 2 rg")], false},
            {[stream("Q")], false},
            {[stream("invalid", "/Filter /FlateDecode")], false}
          ] do
        objects = Enum.with_index(contents, 20) |> Enum.map(fn {value, id} -> {id, value} end)
        refs = Enum.map_join(objects, " ", fn {id, _} -> "#{id} 0 R" end)
        cover = pdf(["/Contents [#{refs}]"], version: version, objects: objects)

        assert {:ok, merged} = Merge.merge([cover, report], opts)
        assert {:ok, selected} = Transform.pick_pages(merged, [1, 2], opts)

        for output <- [merged, selected] do
          {_, catalog} = opened(output)
          assert get_in(catalog, ["MarkInfo", "Marked"]) == true == marked?
          assert {:ref, _} = catalog["StructTreeRoot"]
        end
      end
    end
  end

  test "a cover too expensive to decode is copied without a whole-document marking claim" do
    padding = :zlib.compress(String.duplicate(" ", 8192))
    cover = pdf(["/Contents 20 0 R"], objects: [{20, stream(padding, "/Filter /FlateDecode")}])
    assert {:ok, _} = Merge.merge([cover])
    assert {:ok, _} = Transform.pick_pages(cover, [1])
    assert {:ok, output} = Merge.merge([cover, tagged()])
    {_, catalog} = opened(output)
    refute get_in(catalog, ["MarkInfo", "Marked"])
  end

  test "a rebuild that adds untagged content rejects level A identification by namespace" do
    uri = "http://www.aiim.org/pdfa/ns/id/"
    rdf = "http://www.w3.org/1999/02/22-rdf-syntax-ns#"
    assert {:ok, cover} = HtmlToPdf.render("<p>Cover</p>")

    for xml <- [
          ~s(<rdf:Description xmlns:rdf="#{rdf}" xmlns:archival="#{uri}" archival:part="2" archival:conformance="A"/>),
          ~s(<rdf:Description xmlns:rdf="#{rdf}" xmlns="#{uri}"><part>2</part><conformance> A </conformance></rdf:Description>)
        ] do
      source = tagged(metadata: xml)
      blank = pdf(["/Contents 20 0 R"], objects: [{20, stream("q 1 g Q")}])
      assert {:ok, with_cover} = Merge.merge([blank, source])
      {document, catalog} = opened(with_cover)
      assert get_in(catalog, ["MarkInfo", "Marked"]) == true
      assert {:ok, ^xml} = Reader.decoded_stream(document, catalog["Metadata"])

      assert {:error, {:unsupported_pdf_feature, %{stage: :structure, message: message}}} =
               Merge.merge([cover, source])

      assert message =~ "XMP conformance"

      assert {:ok, retained} = Transform.pick_pages(source, [2])
      {doc, catalog} = opened(retained)
      assert {:ok, ^xml} = Reader.decoded_stream(doc, catalog["Metadata"])
    end

    other_claim =
      ~s(<Description xmlns="#{uri}" xmlns:other="urn:other"><part>2</part><conformance>B</conformance><other:conformance>A</other:conformance></Description>)

    assert {:ok, result} = Merge.merge([cover, tagged(metadata: other_claim)])
    {doc, catalog} = opened(result)
    refute get_in(catalog, ["MarkInfo", "Marked"])
    assert {:ok, ^other_claim} = Reader.decoded_stream(doc, catalog["Metadata"])
  end

  test "PDF 1.7 rejects a retained PDF/A-4 claim and PDF 2.0 preserves its XMP" do
    uri = "http://www.aiim.org/pdfa/ns/id/"

    for xml <- [
          ~s(<Description xmlns="#{uri}"><part>4</part></Description>),
          ~s(<Description xmlns:archival="#{uri}" archival:part="4" archival:conformance="f"/>)
        ] do
      source =
        pdf([""], version: "2.0", catalog: "/Metadata 20 0 R", objects: [{20, xmp(xml)}])

      for build <- [&Merge.merge([source], &1), &Transform.pick_pages(source, [1], &1)] do
        assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
                 build.([])

        assert message =~ "XMP PDF/A-4"

        assert {:ok, result} = build.(pdf_version: 2)
        {doc, catalog} = opened(result)
        assert {:ok, ^xml} = Reader.decoded_stream(doc, catalog["Metadata"])
      end

      donor = pdf([""], info: "<< /Title (Selected) >>")
      assert {:ok, _} = Merge.merge([donor, source])

      already_legacy =
        pdf([""], catalog: "/Metadata 20 0 R", objects: [{20, xmp(xml)}])

      assert {:error, {:unsupported_pdf_feature, %{stage: :version}}} =
               Transform.pick_pages(already_legacy, [1])
    end
  end

  test "fails with the retained tag text or metadata stream diagnostic" do
    source =
      pdf([""],
        version: "2.0",
        catalog: "/StructTreeRoot 30 0 R",
        objects: [
          {30, "<< /Type /StructTreeRoot /K 31 0 R >>"},
          {31, "<< /S /Figure /Pg 3 0 R /P 30 0 R /Alt <EFBBBF617274> >>"}
        ]
      )

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
             Transform.pick_pages(source, [1])

    assert message =~ "/Alt"

    owner =
      pdf(["/Contents 22 0 R"],
        catalog: "/Metadata 20 0 R",
        objects: [
          {20, stream("encoded", "/Type /Metadata /Subtype /XML /Filter /Unknown")},
          {22, stream("1 1 1 1 re f")}
        ]
      )

    assert {:error, {:unsupported_pdf_feature, %{stage: :filter}}} =
             Merge.merge([owner, tagged()])
  end

  test "diagnoses a retained accessibility claim when selection removes the only tags" do
    xml = ~s(<Description xmlns:ua="http://www.aiim.org/pdfua/ns/id/" ua:part="1"/>)

    source =
      pdf(["/StructParents 0 /Contents 32 0 R", "/Contents 33 0 R"],
        catalog: "/StructTreeRoot 30 0 R /MarkInfo << /Marked true >> /Metadata 37 0 R",
        objects: [
          {30, "<< /Type /StructTreeRoot /K 31 0 R /ParentTree << /Nums [0 [31 0 R]] >> >>"},
          {31, "<< /S /P /Pg 3 0 R /P 30 0 R /K 0 >>"},
          {32, stream("/P <</MCID 0>> BDC 1 1 1 1 re f EMC")},
          {33, stream("1 1 1 1 re f")},
          {37, xmp(xml)}
        ]
      )

    assert {:error, {:unsupported_pdf_feature, %{stage: :structure}}} =
             Transform.pick_pages(source, [2])
  end

  test "checks retained parent-tree chains and annotation appearance states" do
    make = fn tree, appearance_entries ->
      pdf(["/StructParents 0 /Annots [20 0 R]"],
        catalog: "/StructTreeRoot 30 0 R",
        objects: [
          {20,
           "<< /Type /Annot /Subtype /Text /Rect [1 1 10 10] /AP << /N #{appearance_entries} >> >>"},
          {23, appearance()},
          {30, "<< /Type /StructTreeRoot /K 31 0 R /ParentTree << /Nums [#{tree}] >> >>"},
          {31, "<< /S /P /Pg 3 0 R /P 30 0 R >>"},
          {33, "34 0 R"},
          {34, "33 0 R"}
        ]
      )
    end

    assert {:ok, result} = Transform.pick_pages(make.("", "<< /On 23 0 R >>"), [1])
    {doc, catalog} = opened(result)
    assert {:ok, root} = Reader.resolve(doc, catalog["StructTreeRoot"])
    refute Map.has_key?(root, "ParentTree")

    assert {:error, {:invalid_pdf_input, %{stage: :resolution}}} =
             Transform.pick_pages(make.("0 33 0 R", "23 0 R"), [1])

    assert {:error, {:invalid_pdf_input, %{stage: :resolution}}} =
             Transform.pick_pages(make.("", "33 0 R"), [1])
  end

  test "later source metadata does not constrain the selected metadata donor" do
    first = pdf([""], info: "<< /Title (first) >>")
    later = pdf([""], info: "<< /Title <EFBBBF48656C6C6F> >>")

    assert {:ok, output} = Merge.merge([first, later], pdf_version: 2)
    {doc, _catalog} = opened(output)
    assert {:ok, %{"Title" => {:string, "first"}}} = Reader.resolve(doc, doc.trailer["Info"])
  end

  test "metadata, outline titles and Unicode filenames follow the effective source version" do
    marked = "<EFBBBF5265706F7274>"

    for {header, catalog_version, expected} <- [
          {"1.7", "", "ï»¿Report"},
          {"1.7", "/Version /2.0", "Report"},
          {"2.0", "", "Report"}
        ] do
      source =
        pdf([""],
          version: header,
          info: "<< /Title #{marked} >>",
          catalog:
            "#{catalog_version} /Outlines 23 0 R /Names << /EmbeddedFiles << /Names [#{marked} 20 0 R] >> >>",
          objects: [
            {20, "<< /F (platform) /UF #{marked} /Desc #{marked} /EF << /F 21 0 R >> >>"},
            {21, stream("payload", "/Type /EmbeddedFile")},
            {23, "<< /Type /Outlines /First 24 0 R /Last 24 0 R /Count 1 >>"},
            {24, "<< /Parent 23 0 R /Title #{marked} /Dest [3 0 R /Fit] >>"}
          ]
        )

      assert {:ok, %{title: ^expected}} = Info.get(source)
      assert {:ok, updated} = Info.put(source, %{author: "Editor"})
      assert {:ok, %{title: ^expected, author: "Editor"}} = Info.get(updated)
      assert {:ok, [%{title: ^expected}]} = Outlines.get(updated)

      assert {:ok, [%{filename: ^expected, description: ^expected}]} = Attachments.list(updated)
      assert {:ok, "payload"} = Attachments.extract(updated, expected)
    end
  end

  test "assembly validates attachment lookup keys under their effective encoding" do
    for {version, target} <- [{"1.7", 1}, {"2.0", 2}] do
      source =
        pdf([""],
          version: version,
          catalog: "/Names << /EmbeddedFiles << /Names [<EFBBBFFF> 20 0 R] >> >>",
          objects: [
            {20, "<< /F (report.txt) /EF << /F 21 0 R >> >>"},
            {21, stream("payload", "/Type /EmbeddedFile")}
          ]
        )

      case target do
        1 ->
          assert {:ok, output} = Merge.merge([source], pdf_version: target)
          assert attachment_key_contents(output) == %{<<0xEF, 0xBB, 0xBF, 0xFF>> => "payload"}
          assert {:ok, "payload"} = Attachments.extract(output, "report.txt")

        2 ->
          assert {:error, {:invalid_pdf_input, %{stage: :document_structure, message: message}}} =
                   Merge.merge([source], pdf_version: target)

          assert message =~ "lookup key has invalid text encoding"
      end
    end
  end

  test "legacy lookup keys retain their prefix when merging distinct and colliding filenames" do
    make = fn key, payload ->
      pdf([""],
        catalog: "/Names << /EmbeddedFiles << /Names [#{key} 20 0 R] >> >>",
        objects: [
          {20, "<< /UF #{key} /F (sample.txt) /EF << /F 21 0 R >> >>"},
          {21, stream(payload, "/Type /EmbeddedFile")}
        ]
      )
    end

    bytes = <<0xEF, 0xBB, 0xBF, "sample.txt">>
    marked = make.("<#{Base.encode16(bytes)}>", "first")
    plain = make.("(sample.txt)", "second")
    assert {:ok, distinct} = Merge.merge([marked, plain])
    assert {:ok, "first"} = Attachments.extract(distinct, "ï»¿sample.txt")
    assert {:ok, "second"} = Attachments.extract(distinct, "sample.txt")

    assert {:ok, repeated} = Merge.merge([marked, marked])

    for index <- 1..2 do
      assert attachment_key_contents(repeated)[<<0xEF, 0xBB, 0xBF, "sample_#{index}.txt">>] ==
               "first"

      assert {:ok, "first"} = Attachments.extract(repeated, "ï»¿sample_#{index}.txt")
    end
  end

  test "platform filenames retain display lookup and source bytes after page selection" do
    source =
      pdf([""],
        catalog: "/Names << /EmbeddedFiles << /Names [(key) 20 0 R] >> >>",
        objects: [
          {20, "<< /UF null /F 22 0 R /EF << /F 21 0 R >> >>"},
          {21, stream("payload", "/Type /EmbeddedFile")},
          {22, "<636166E92E747874>"}
        ]
      )

    assert {:ok, selected} = Transform.pick_pages(source, [1])

    for output <- [source, selected] do
      assert {:ok, [%{filename: "café.txt"}]} = Attachments.list(output)
      assert {:ok, "payload"} = Attachments.extract(output, "café.txt")
      {document, catalog} = opened(output)
      [_, spec] = catalog["Names"]["EmbeddedFiles"]["Names"]
      assert {:ok, %{"F" => platform}} = Reader.resolve(document, spec)
      assert {:ok, {:hex, <<"caf", 0xE9, ".txt">>}} = Reader.resolve(document, platform)
    end
  end

  test "an incremental upgrade diagnoses a legacy attachment lookup key that would change meaning" do
    source =
      pdf([""],
        catalog: "/Names << /EmbeddedFiles << /Names [<EFBBBF78> 20 0 R] >> >>",
        objects: [
          {20, "<< /F (x) /EF << /F 21 0 R >> >>"},
          {21, stream("payload", "/Type /EmbeddedFile")}
        ]
      )

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
             Info.put(source, %{author: "Editor"}, pdf_version: 2)

    assert message =~ "/Names /EmbeddedFiles key"
  end

  test "attachment keys are compared by the public filename lookup's decoded identity" do
    make = fn key, filename ->
      pdf([""],
        catalog: "/Names << /EmbeddedFiles << /Names [#{key} 20 0 R] >> >>",
        objects: [
          {20, "<< /Type /Filespec /F (#{filename}) /EF << /F 21 0 R >> >>"},
          {21, stream("payload", "/Type /EmbeddedFile")}
        ]
      )
    end

    assert {:ok, output} =
             Merge.merge([make.("(key)", "one"), make.("<FEFF006B00650079>", "two")])

    {_, catalog} = opened(output)

    assert [{:hex, "key_1"}, _, {:hex, <<0xFE, 0xFF, 0, ?k, 0, ?e, 0, ?y, 0, ?_, 0, ?2>>}, _] =
             catalog["Names"]["EmbeddedFiles"]["Names"]

    for name <- ["one", "two"], do: assert({:ok, "payload"} = Attachments.extract(output, name))
  end

  test "PDF 2.0 attachment keys keep their UTF-8 marker and byte ordering after suffixing" do
    make = fn name ->
      assert {:ok, source} =
               Attachments.embed(pdf([""]), [%{filename: name, bytes: "payload"}], pdf_version: 2)

      source
    end

    repeated = make.("invoice.pdf")

    assert {:ok, merged} =
             Merge.merge([repeated, make.("invoice_1.pdf"), repeated], pdf_version: 2)

    {_, catalog} = opened(merged)

    keys =
      for [{:hex, bytes}, _] <- Enum.chunk_every(catalog["Names"]["EmbeddedFiles"]["Names"], 2),
          do: bytes

    assert keys ==
             Enum.map(
               ["invoice_1.pdf", "invoice_1_2.pdf", "invoice_3.pdf"],
               &<<0xEF, 0xBB, 0xBF, &1::binary>>
             )
  end

  test "an unchanged child or grandchild can still open its original sibling after merge" do
    for version <- [1, 2], nested? <- [false, true] do
      key = if version == 2, do: <<0xEF, 0xBB, 0xBF, "sibling.pdf">>, else: "sibling.pdf"
      parent = if nested?, do: "<< /R /P /T 22 0 R >>", else: "22 0 R"

      child =
        pdf(["/AA << /O << /S /GoToE /D [0 /Fit] /T #{parent} >> >>"],
          objects: [
            {22, "<< /R /P /T << /R /C /N 23 0 R >> >>"},
            {23, "<#{Base.encode16(key)}>"}
          ]
        )

      child = if nested?, do: embedded("grandchild.pdf", child), else: child
      sibling = pdf(["/Rotate 90"])
      other_sibling = pdf(["/Rotate 180"])

      bundle = fn bytes, children ->
        assert {:ok, result} =
                 Attachments.embed(
                   pdf([""]),
                   [%{filename: "sibling.pdf", bytes: bytes} | children],
                   pdf_version: version
                 )

        result
      end

      first = bundle.(sibling, [%{filename: "child.pdf", bytes: child}])
      second = bundle.(other_sibling, [])

      for {inputs, index} <- [{[first, second], 1}, {[second, first], 2}] do
        assert {:ok, merged} = Merge.merge(inputs, pdf_version: version)
        assert attachment_key_contents(merged)[key] == sibling
        assert {:ok, ^child} = Attachments.extract(merged, "child.pdf")
        assert {:ok, ^sibling} = Attachments.extract(merged, "sibling_#{index}.pdf")
        assert {:ok, ^other_sibling} = Attachments.extract(merged, "sibling_#{3 - index}.pdf")
      end

      competing = bundle.(other_sibling, [%{filename: "another.pdf", bytes: child}])

      assert {:error, {:unsupported_pdf_feature, diagnostic}} =
               Merge.merge([first, competing], pdf_version: version)

      assert diagnostic.message =~ "same original attachment lookup key"
    end
  end

  test "adding attachments to a merged PDF preserves its exact embedded link targets" do
    sibling = pdf(["/Rotate 90"])

    child =
      pdf([
        "/AA << /O << /S /GoToE /D [0 /Fit] /T << /R /P /T << /R /C /N (sibling.pdf) >> >> >> >>"
      ])

    assert {:ok, bundle} =
             Attachments.embed(pdf([""]), [
               %{filename: "sibling.pdf", bytes: sibling},
               %{filename: "child.pdf", bytes: child}
             ])

    assert {:ok, other} =
             Attachments.embed(pdf([""]), [%{filename: "sibling.pdf", bytes: pdf([""])}],
               pdf_version: 2
             )

    assert {:ok, merged} = Merge.merge([bundle, other], pdf_version: 2)
    bindings = attachment_key_contents(merged)
    assert bindings["sibling.pdf"] == sibling

    for {source, opts} <- [{merged, []}, {bundle, [pdf_version: 2]}] do
      original = attachment_key_contents(source)

      updated =
        Enum.reduce(["added.txt", "zz.txt"], source, fn filename, current ->
          assert {:ok, output} =
                   Attachments.embed(current, [%{filename: filename, bytes: filename}], opts)

          assert {:ok, ^filename} = Attachments.extract(output, filename)
          assert Map.take(attachment_key_contents(output), Map.keys(original)) == original
          {_document, catalog} = opened(output)

          keys =
            for [{_, key}, _] <- Enum.chunk_every(catalog["Names"]["EmbeddedFiles"]["Names"], 2),
                do: key

          assert keys == Enum.sort(keys)

          names =
            Enum.map(keys, fn raw ->
              {:ok, name} = NativeElixirPdfUtilities.Pdf.InfoCodec.decode_text(raw)
              name
            end)

          assert names == Enum.sort(names)
          output
        end)

      assert {:ok, ^child} = Attachments.extract(updated, "child.pdf")

      assert {:error, {:invalid_attachment, _}} =
               Attachments.embed(updated, [%{filename: "sibling.pdf", bytes: "duplicate"}])
    end
  end

  test "PDF 1.7 retains distinct Unicode names when UTF-16 and decoded ordering disagree" do
    names = ["\uE000.txt", "🧾.txt"]
    inputs = Enum.map(names, &embedded(&1, &1))

    for order <- [inputs, Enum.reverse(inputs)] do
      assert {:ok, merged} = Merge.merge(order, pdf_version: 1)

      assert {:ok, updated} =
               Attachments.embed(merged, [%{filename: "extra.txt", bytes: "extra"}])

      assert {:ok, combined} = Merge.merge([merged, embedded("other.txt", "other")])

      for output <- [merged, updated, combined] do
        assert {:ok, files} = Attachments.list(output)

        for name <- names do
          assert Enum.any?(files, &(&1.filename == name))
          assert {:ok, ^name} = Attachments.extract(output, name)
          key = <<0xFE, 0xFF>> <> :unicode.characters_to_binary(name, :utf8, {:utf16, :big})
          assert attachment_key_contents(output)[key] == name
        end

        {_document, catalog} = opened(output)

        keys =
          for [{_, key}, _] <- Enum.chunk_every(catalog["Names"]["EmbeddedFiles"]["Names"], 2),
              do: key

        assert keys == Enum.sort(keys)
      end
    end
  end

  test "mixed key encodings retain raw and decoded order and local link destinations" do
    make = fn key, name, bytes, version ->
      hex = "<#{Base.encode16(key)}>"

      pdf(["/AA << /O << /S /GoToE /D [0 /Fit] /T << /R /C /N #{hex} >> >> >>"],
        version: version,
        catalog: "/Names << /EmbeddedFiles << /Names [#{hex} 20 0 R] >> >>",
        objects: [
          {20, "<< /Type /Filespec /F (#{name}) /EF << /F 21 0 R /UF 22 0 R >> >>"},
          {21, stream(bytes, "/Type /EmbeddedFile")},
          {22, "null"}
        ]
      )
    end

    for {new_name, old_name} <- [{"invoice.txt", "invoice.txt"}, {"alpha", "zebra"}] do
      new = make.(<<0xEF, 0xBB, 0xBF, new_name::binary>>, new_name, "new", "2.0")
      old = make.(old_name, old_name, "old", "1.7")

      for {inputs, expected} <- [{[new, old], ["new", "old"]}, {[old, new], ["old", "new"]}] do
        assert {:ok, merged} = Merge.merge(inputs, pdf_version: 2)
        {document, catalog} = opened(merged)
        contents = attachment_key_contents(merged)

        keys =
          for [{:hex, key}, _ref] <-
                Enum.chunk_every(catalog["Names"]["EmbeddedFiles"]["Names"], 2),
              do: key

        names =
          Enum.map(keys, fn key ->
            assert {:ok, name} = NativeElixirPdfUtilities.Pdf.InfoCodec.decode_text(key)
            name
          end)

        assert keys == Enum.sort(keys)
        assert names == Enum.sort(names)

        for {page, bytes} <- Enum.zip(document.pages, expected) do
          assert {_, key} = get_in(page_dictionary(document, page), ["AA", "O", "T", "N"])
          assert contents[key] == bytes
        end
      end
    end
  end

  test "embedded external targets do not reserve local keys, while opaque children do" do
    actions = [
      "<< /S /GoToE /F << /Type /Filespec /F (external.pdf) /EF null >> /T << /R /P /T << /R /C /N (child.pdf) >> >> >>",
      "<< /S /GoToE /T << /R /C /N (own-child.pdf) >> >>",
      "<< /S /GoToE /T << /R /P /T << /R /P >> >> >>",
      "<< /S /GoTo >>"
    ]

    other = embedded("child.pdf", "other")

    for action <- actions do
      bytes = pdf(["/AA << /O #{action} >>"])
      assert {:ok, merged} = Merge.merge([embedded("child.pdf", bytes), other])

      assert attachment_key_contents(merged) == %{
               "child_1.pdf" => bytes,
               "child_2.pdf" => "other"
             }
    end

    for bytes <- ["%PDF-1.7 incomplete", pdf(["/AA << /O << /S /JavaScript /JS () >> >>"])] do
      assert {:ok, merged} = Merge.merge([embedded("child.pdf", bytes), other])
      assert attachment_key_contents(merged) == %{"child.pdf" => bytes, "child_2.pdf" => "other"}
      assert {:ok, ^bytes} = Attachments.extract(merged, "child_1.pdf")
    end
  end

  test "incompatible immutable key orders are diagnosed and embedded parsing shares the input budget" do
    child = "%PDF-1.7 incomplete"
    first = embedded("z", child)

    assert {:ok, second} =
             Attachments.embed(pdf([""]), [%{filename: "a", bytes: child}], pdf_version: 2)

    assert {:error, {:unsupported_pdf_feature, diagnostic}} =
             Merge.merge([first, second], pdf_version: 2)

    assert diagnostic.message =~ "order attachment lookup keys"

    other = embedded("z", "other")

    assert {:error, {:resource_limit_exceeded, diagnostic}} =
             NativeElixirPdfUtilities.Operation.run(Merge, :merge, fn ->
               allowed = byte_size(first) + byte_size(other)
               alias NativeElixirPdfUtilities.Validators.ResourceBudgetValidator

               :ok =
                 ResourceBudgetValidator.reserve(
                   :max_input_bytes,
                   ResourceBudgetValidator.remaining(:max_input_bytes) - allowed,
                   :limits
                 )

               Merge.merge([first, other])
             end)

    assert diagnostic.message =~ "max_input_bytes"
  end

  defp attachment_key_contents(pdf) do
    {document, catalog} = opened(pdf)

    Map.new(Enum.chunk_every(catalog["Names"]["EmbeddedFiles"]["Names"], 2), fn [{_, key}, ref] ->
      assert {:ok, %{"EF" => %{"F" => data}}} = Reader.resolve(document, ref)
      assert {:ok, bytes} = Reader.decoded_stream(document, data)
      {key, bytes}
    end)
  end

  test "renamed files retain their file specification identity and local embedded go-to targets" do
    make = fn bytes, file_entry, action ->
      pdf(["/AA << /O #{action} >> /Annots [24 0 R]"],
        catalog: "/Names << /EmbeddedFiles << /Names [(item) #{file_entry}] >> >>",
        objects: [
          {20, "23 0 R"},
          {21, stream(bytes, "/Type /EmbeddedFile")},
          {22,
           "<< /R /C /N (item) /T << /R /C /N (item) /T << /R /P /T << /R /P /T << /R /C /N (item) >> >> >> >> >>"},
          {23, "<< /Type /Filespec /F (item) /EF << /F 21 0 R >> >>"},
          {24, "<< /Type /Annot /Subtype /FileAttachment /Rect [0 0 20 20] /FS 23 0 R >>"}
        ]
      )
    end

    goto = "<< /S /GoToE /D [0 /Fit] /T 22 0 R >>"
    file = "<< /Type /Filespec /F (item) /EF << /F 21 0 R >> >>"
    first = make.("first", "20 0 R", goto)
    external = "<< /S /GoToE /F (external.pdf) /D [0 /Fit] /T 22 0 R >>"
    second = make.("second", file, external)
    assert {:ok, merged} = Merge.merge([first, second])
    assert {:ok, "first"} = Attachments.extract(merged, "item_1")
    assert {:ok, "second"} = Attachments.extract(merged, "item_2")
    {doc, catalog} = opened(merged)
    [a, b] = Enum.map(doc.pages, &page_dictionary(doc, &1))
    assert %{"N" => {:hex, "item_1"}, "T" => %{"N" => {:string, "item"}}} = a["AA"]["O"]["T"]
    assert get_in(a["AA"]["O"]["T"], ["T", "T", "T", "T", "N"]) == {:hex, "item_1"}
    assert {:ok, %{"N" => {:string, "item"}}} = Reader.resolve(doc, b["AA"]["O"]["T"])

    assert [{:hex, "item_1"}, first_ref, {:hex, "item_2"}, direct] =
             catalog["Names"]["EmbeddedFiles"]["Names"]

    assert {:ok, spec} = Reader.resolve(doc, first_ref)
    assert {:ok, annotation} = Reader.resolve(doc, hd(a["Annots"]))
    assert {:ok, ^spec} = Reader.resolve(doc, annotation["FS"])
    assert spec["F"] == {:hex, "item_1"}
    assert direct["F"] == {:hex, "item_2"}

    short = make.("second", "20 0 R", "<< /S /GoToE /D [0 /Fit] /T << >> >>")
    assert {:ok, short_merge} = Merge.merge([first, short])
    {doc, _} = opened(short_merge)
    assert page_dictionary(doc, List.last(doc.pages))["AA"]["O"]["T"] == %{}

    script = make.("second", "20 0 R", "<< /S /JavaScript /JS () >>")

    assert {:error, {:unsupported_pdf_feature, %{message: message}}} =
             Merge.merge([first, script])

    assert message =~ "embedded file keys"
  end

  test "Unicode filenames and extensionless files survive a second rebuild" do
    for {original, expected} <- [
          {"請求書.pdf", ["請求書_1.pdf", "請求書_2.pdf"]},
          {".profile", [".profile_1", ".profile_2"]}
        ] do
      for target <- [1, 2] do
        assert {:ok, merged} =
                 Merge.merge([embedded(original, "A"), embedded(original, "B")],
                   pdf_version: target
                 )

        assert {:ok, picked} = Transform.pick_pages(merged, [2, 1], pdf_version: target)

        for {name, bytes} <- Enum.zip(expected, ["A", "B"]),
            do: assert({:ok, ^bytes} = Attachments.extract(picked, name))
      end
    end
  end

  test "retains annotation references through indirect aliases" do
    source =
      pdf(["/Annots [20 0 R]"],
        catalog: "/Lang (en)",
        objects: [
          {20, "21 0 R"},
          {21, "<< /Subtype /Text /Rect [1 1 10 10] /Contents (aliased) /P 3 0 R >>"}
        ]
      )

    assert {:ok, output} = Transform.pick_pages(source, [1])
    {doc, _catalog} = opened(output)
    assert {:ok, [%{"Contents" => {:string, "aliased"}, "P" => {:ref, page}}]} = annotations(doc)
    assert [%{ref: ^page}] = doc.pages
  end

  test "forms keep implicit, inherited, and overridden field alignment when merged" do
    left =
      pdf([""],
        catalog: "/AcroForm << /Fields [20 0 R] >>",
        objects: [{20, "<< /FT /Tx /T (Left) >>"}]
      )

    right =
      pdf([""],
        catalog: "/AcroForm << /Fields [20 0 R] /Q 25 0 R >>",
        objects: [
          {20, "<< /T (Contact) /Kids [21 0 R 22 0 R] >>"},
          {21, "<< /Parent 20 0 R /FT /Tx /T (Address) >>"},
          {22, "<< /Parent 20 0 R /FT /Ch /T (City) /Q 1 >>"},
          {25, "2"}
        ]
      )

    for inputs <- [[left, right], [right, left]] do
      assert {:ok, output} = Merge.merge(inputs)
      assert {:ok, context} = Reader.read_validated(output)

      assert {:ok, %{fields: fields}} =
               NativeElixirPdfUtilities.Validators.FormValidator.inspect_document(context)

      assert Map.new(fields, &{&1.name, Map.get(&1.effective, "Q", 0)}) ==
               %{"Left" => 0, "Contact.Address" => 2, "Contact.City" => 1}
    end
  end

  test "retained opening destinations follow reordered and shifted pages" do
    direct = pdf(["", ""], catalog: "/OpenAction [4 0 R /XYZ null 94 2]")
    assert {:ok, picked} = Transform.pick_pages(direct, [2, 1])
    {doc, catalog} = opened(picked)
    [target, _] = doc.pages
    assert catalog["OpenAction"] == [{:ref, target.ref}, {:name, "XYZ"}, nil, 94, 2]

    assert {:ok, [first, second]} = Split.by_page(direct)
    {_, catalog} = opened(first)
    refute Map.has_key?(catalog, "OpenAction")
    {doc, catalog} = opened(second)
    assert catalog["OpenAction"] == [{:ref, hd(doc.pages).ref}, {:name, "XYZ"}, nil, 94, 2]

    named =
      pdf(["", ""],
        catalog:
          "/Names << /Dests << /Names [(Target) [4 0 R /FitH 42]] >> >> /OpenAction 20 0 R",
        objects: [
          {20, "<< /S 22 0 R /D (Target) /Next 21 0 R >>"},
          {21, "<< /S /GoTo /D [3 0 R /Fit] >>"},
          {22, "/GoTo"}
        ]
      )

    assert {:ok, merged} = Merge.merge([pdf([""]), named, direct])
    {doc, catalog} = opened(merged)
    [_, later, target | _] = doc.pages

    assert %{"S" => type, "D" => [{:ref, target_ref}, {:name, "FitH"}, 42], "Next" => next} =
             catalog["OpenAction"]

    assert {:ok, {:name, "GoTo"}} = Reader.resolve(doc, type)
    assert target_ref == target.ref
    assert {:ok, %{"D" => [{:ref, later_ref}, {:name, "Fit"}]}} = Reader.resolve(doc, next)
    assert later_ref == later.ref

    assert {:ok, picked} = Transform.pick_pages(named, [2])
    {doc, catalog} = opened(picked)
    assert %{"D" => [{:ref, target}, {:name, "FitH"}, 42]} = action = catalog["OpenAction"]
    assert target == hd(doc.pages).ref
    refute Map.has_key?(action, "Next")
  end

  test "handles missing, malformed, and non-local opening actions without copying them" do
    for {value, objects} <- [
          {"null", []},
          {"<< /S /Named /N /NextPage >>", []},
          {"<< /S /GoTo /D (Unresolved) >>", []}
        ] do
      assert {:ok, output} =
               Merge.merge([pdf([""], catalog: "/OpenAction " <> value, objects: objects)])

      {_doc, catalog} = opened(output)
      refute Map.has_key?(catalog, "OpenAction")
    end

    for {value, objects} <- [
          {"true", []},
          {"<< /S 21 0 R /D [3 0 R /Fit] >>", [{21, "22 0 R"}, {22, "21 0 R"}]},
          {"21 0 R", [{21, "22 0 R"}, {22, "21 0 R"}]}
        ] do
      assert {:error, {:invalid_pdf_input, _}} =
               Merge.merge([pdf([""], catalog: "/OpenAction " <> value, objects: objects)])
    end

    source =
      pdf([""],
        catalog: "/OpenAction << /S /GoTo /D [3 0 R /Fit] /Next << /S /Named /N /NextPage >> >>"
      )

    assert {:error, {:unsupported_pdf_feature, %{message: message}}} = Merge.merge([source])
    assert message =~ "/OpenAction"
  end

  test "checks Enforce on the selected viewer-preference donor" do
    modern =
      pdf([""],
        version: "2.0",
        catalog: "/ViewerPreferences << /PrintScaling /None /Enforce 20 0 R >>",
        objects: [{20, "[/PrintScaling]"}]
      )

    for build <- [&Merge.merge([modern], &1), &Transform.pick_pages(modern, [1], &1)] do
      assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
               build.([])

      assert message =~ "/ViewerPreferences /Enforce"
      assert {:ok, output} = build.(pdf_version: 2)
      {doc, catalog} = opened(output)

      assert {:ok, [{:name, "PrintScaling"}]} =
               Reader.resolve(doc, catalog["ViewerPreferences"]["Enforce"])
    end

    donor =
      pdf([""],
        info: "<< /Title (Selected) >>",
        catalog: "/ViewerPreferences << /FitWindow true >>"
      )

    assert {:ok, output} = Merge.merge([modern, donor])
    {_doc, catalog} = opened(output)
    assert catalog["ViewerPreferences"] == %{"FitWindow" => true}

    null = pdf([""], catalog: "/ViewerPreferences << /Enforce 20 0 R >>", objects: [{20, "null"}])
    assert {:ok, output} = Transform.pick_pages(null, [1])
    {_doc, catalog} = opened(output)
    assert catalog["ViewerPreferences"] == %{}
  end

  test "the PDF 2.0 attachments panel preference is version checked through an indirect name" do
    modern =
      pdf([""],
        version: "2.0",
        catalog: "/ViewerPreferences << /NonFullScreenPageMode 20 0 R >>",
        objects: [{20, "/UseAttachments"}]
      )

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
             Transform.pick_pages(modern, [1])

    assert message =~ "/NonFullScreenPageMode /UseAttachments"

    assert {:ok, output} = Transform.pick_pages(modern, [1], pdf_version: 2)
    {_doc, catalog} = opened(output)
    assert catalog["ViewerPreferences"]["NonFullScreenPageMode"] == {:name, "UseAttachments"}
  end

  test "a downgrade rejects the selected XMP PDF/UA-2 identification" do
    uri = "http://www.aiim.org/pdfua/ns/id/"
    element = ~s(<Description xmlns:other="#{uri}"><other:part> 2 </other:part></Description>)
    attribute = ~s(<Description xmlns:other="#{uri}" other:part="2"/>)

    for xml <- [element, attribute] do
      source = tagged(metadata: xml, version: "2.0")

      for build <- [&Merge.merge([source], &1), &Transform.pick_pages(source, [2], &1)] do
        assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
                 build.([])

        assert message =~ "XMP PDF/UA-2"
        assert {:ok, output} = build.(pdf_version: 2)
        {doc, catalog} = opened(output)
        assert {:ok, ^xml} = Reader.decoded_stream(doc, catalog["Metadata"])
      end

      donor = pdf([""], info: "<< /Title (Selected) >>")
      assert {:ok, _} = Merge.merge([donor, source])
    end

    for other_claim <- [
          String.replace(element, " 2 ", "1"),
          ~s(<Description xmlns:ua="#{uri}" xmlns:unrelated="urn:unrelated" unrelated:part="2"/>)
        ] do
      source = tagged(metadata: other_claim, version: "2.0")
      assert {:ok, output} = Transform.pick_pages(source, [1])
      {doc, catalog} = opened(output)
      assert {:ok, ^other_claim} = Reader.decoded_stream(doc, catalog["Metadata"])
    end

    malformed = tagged(metadata: ~s(<Description xmlns:ua="#{uri}"><ua:part>), version: "2.0")

    assert {:error, {:unsupported_pdf_feature, %{message: message}}} =
             Transform.pick_pages(malformed, [1])

    assert message =~ "cannot verify the PDF/UA identification"
  end

  test "an upgrade rejects a retained PDF/UA-1 claim" do
    claim = ~s(<Description xmlns:ua="http://www.aiim.org/pdfua/ns/id/" ua:part="1"/>)
    source = tagged(metadata: claim)

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
             Transform.pick_pages(source, [2], pdf_version: 2)

    assert message =~ "XMP PDF/UA-1"

    opaque = tagged(metadata: "opaque metadata")
    assert {:ok, output} = Transform.pick_pages(opaque, [2], pdf_version: 2)
    {doc, catalog} = opened(output)
    assert {:ok, "opaque metadata"} = Reader.decoded_stream(doc, catalog["Metadata"])
  end

  defp embedded(name, contents) do
    assert {:ok, output} =
             Attachments.embed(pdf([""]), [
               %{filename: name, bytes: contents, description: "Data"}
             ])

    output
  end

  defp assert_field(pdf, pages, value) do
    assert {:ok, [%{value: ^value, widgets: widgets}]} = Forms.fields(pdf)
    assert Enum.map(widgets, & &1.page) == pages
    {document, catalog} = opened(pdf)
    assert {:ok, %{"Fields" => [_]}} = Reader.resolve(document, catalog["AcroForm"])

    for page <- pages do
      annotation_array = page_dictionary(document, Enum.at(document.pages, page - 1))["Annots"]
      assert {:ok, [widget | _]} = Reader.resolve(document, annotation_array)
      assert {:ok, %{"AP" => %{"N" => stream}}} = Reader.resolve(document, widget)
      assert {:ok, appearance} = Reader.decoded_stream(document, stream)
      assert byte_size(appearance) > 0
    end
  end

  defp assert_tags(output, numbers, tree_order) do
    {doc, catalog} = opened(output)
    assert catalog["Lang"] == {:string, "en-US"}

    assert {:ok, %{"K" => [root], "ParentTree" => %{"Nums" => entries}}} =
             Reader.resolve(doc, catalog["StructTreeRoot"])

    assert {:ok, %{"K" => children}} = Reader.resolve(doc, root)
    expected_pages = Enum.map(numbers, &Enum.at(doc.pages, &1 - 1).ref)

    contents =
      Enum.flat_map(children, fn ref ->
        assert {:ok, %{"Pg" => {:ref, page}, "K" => children, "P" => ^root}} =
                 Reader.resolve(doc, ref)

        for %{"Obj" => object, "Type" => {:name, "OBJR"}} <- children do
          assert {:ok, %{"Subtype" => {:name, "Widget"}, "P" => {:ref, ^page}}} =
                   Reader.resolve(doc, object)
        end

        if Enum.any?(children, &(is_integer(&1) or match?(%{"Type" => {:name, "MCR"}}, &1))),
          do: [page],
          else: []
      end)

    assert contents == expected_pages
    assert Enum.sort(Enum.take_every(entries, 2)) == Enum.sort(tree_order)

    for [_, entry] <- Enum.chunk_every(entries, 2) do
      for reference <- List.wrap(entry), do: assert(reference in children)
    end
  end

  defp annotations(doc) do
    [page] = doc.pages

    with {:ok, annotations} <- Reader.resolve(doc, page_dictionary(doc, page)["Annots"]) do
      {:ok,
       Enum.map(annotations, fn ref ->
         {:ok, ann} = Reader.resolve(doc, ref)
         ann
       end)}
    end
  end

  defp page_dictionary(document, %{ref: ref}) do
    assert {:ok, dictionary} = Reader.resolve(document, {:ref, ref})
    dictionary
  end

  defp opened(pdf) do
    assert {:ok, %{document: document, catalog: catalog}} = Reader.read_validated(pdf)
    {document, catalog}
  end

  defp shared_form do
    pdf(["/Annots [21 0 R]", "/Annots [22 0 R] /Rotate 90"],
      catalog:
        "/AcroForm << /Fields [20 0 R] /DR << /Font << /Helv 24 0 R >> >> /DA (/Helv 10 Tf 0 g) /CO [20 0 R] >>",
      objects: [
        {20, "<< /FT /Tx /T (Order) /V (100) /Kids [21 0 R 22 0 R] >>"},
        {21, widget(3, 20)},
        {22, widget(4, 20)},
        {23, appearance()},
        {24, "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"}
      ]
    )
  end

  defp tagged(opts \\ []) do
    namespace = if opts[:namespace], do: "/Namespaces [38 0 R]"
    metadata = if opts[:metadata], do: "/Metadata 37 0 R"

    pdf(
      ["/StructParents 0 /Annots [20 0 R] /Contents 32 0 R", "/StructParents 1 /Contents 33 0 R"],
      catalog:
        "/Lang (en-US) /MarkInfo << /Marked true >> /StructTreeRoot 30 0 R #{metadata} /AcroForm << /Fields [20 0 R] /DA (/Helv 10 Tf 0 g) >>",
      version: opts[:version] || if(namespace, do: "2.0", else: "1.7"),
      objects: [
        {20,
         "<< /Type /Annot /Subtype /Widget /Rect [1 1 40 20] /P 3 0 R /FT /Tx /T (Order) /V (100) /StructParent 2 /AP << /N 23 0 R >> >>"},
        {23, appearance()},
        {30,
         "<< /Type /StructTreeRoot /K 31 0 R /ParentTree 36 0 R /ParentTreeNextKey 3 #{namespace} >>"},
        {31, "<< /Type /StructElem /S /Document /P 30 0 R /K [34 0 R 35 0 R 39 0 R] >>"},
        {32, stream("/P <</MCID 0>> BDC 1 1 1 1 re f EMC")},
        {33, stream("/P <</MCID 0>> BDC 2 2 1 1 re f EMC")},
        {34, "<< /Type /StructElem /S /P /P 31 0 R /Pg 3 0 R /K 0 >>"},
        {35,
         "<< /Type /StructElem /S /P /P 31 0 R /Pg 4 0 R /K << /Type /MCR /MCID 0 /Pg 4 0 R >> >>"},
        {36, "<< /Nums [0 [34 0 R] 1 [35 0 R] 2 39 0 R] >>"},
        {37, xmp(opts[:metadata] || "")},
        {38, "<< /Type /Namespace /NS (http://iso.org/pdf2/ssn) >>"},
        {39,
         "<< /Type /StructElem /S /Form /P 31 0 R /Pg 3 0 R /K << /Type /OBJR /Obj 20 0 R >> >>"}
      ]
    )
  end

  defp widget(page, parent) do
    "<< /Type /Annot /Subtype /Widget /Rect [1 1 40 20] /Parent #{parent} 0 R /P #{page} 0 R /AP << /N 23 0 R >> >>"
  end

  defp appearance(), do: stream("0 0 38 19 re S", "/Subtype /Form /BBox [0 0 39 19]")
  defp xmp(bytes), do: stream(bytes, "/Type /Metadata /Subtype /XML")

  defp stream(bytes, entries \\ "") do
    "<< /Length #{byte_size(bytes)} #{entries} >>\nstream\n#{bytes}\nendstream"
  end

  defp pdf(pages, opts \\ []) do
    page_refs = Enum.with_index(pages, 3)
    kids = Enum.map_join(page_refs, " ", fn {_, id} -> "#{id} 0 R" end)

    objects =
      [
        {1, "<< /Type /Catalog /Pages 2 0 R #{opts[:catalog]} >>"},
        {2, "<< /Type /Pages /Count #{length(pages)} /Kids [#{kids}] /MediaBox [0 0 100 100] >>"}
      ] ++
        Enum.map(page_refs, fn {body, id} -> {id, "<< /Type /Page /Parent 2 0 R #{body} >>"} end) ++
        (opts[:objects] || [])

    {objects, trailer} =
      if opts[:info], do: {[{90, opts[:info]} | objects], " /Info 90 0 R"}, else: {objects, ""}

    {body, offsets} =
      Enum.reduce(objects, {"%PDF-#{opts[:version] || "1.7"}\n", %{}}, fn {id, value},
                                                                          {body, offsets} ->
        {body <> "#{id} 0 obj\n#{value}\nendobj\n", Map.put(offsets, id, byte_size(body))}
      end)

    size = Enum.max(Map.keys(offsets)) + 1

    xref =
      Enum.map_join(1..(size - 1), fn id ->
        case offsets[id] do
          nil -> "0000000000 00000 f \n"
          offset -> String.pad_leading(Integer.to_string(offset), 10, "0") <> " 00000 n \n"
        end
      end)

    body <>
      "xref\n0 #{size}\n0000000000 65535 f \n" <>
      xref <>
      "trailer\n<< /Size #{size} /Root 1 0 R#{trailer} >>\nstartxref\n#{byte_size(body)}\n%%EOF\n"
  end
end
