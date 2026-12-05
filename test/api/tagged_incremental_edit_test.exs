defmodule NativeElixirPdfUtilities.TaggedIncrementalEditTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{Annotations, HtmlToPdf, Stamp, Transform}
  alias NativeElixirPdfUtilities.Pdf.{IncrementalWriter, Reader}

  @comment %{type: :text, rect: [40, 40, 64, 64], contents: "Review this"}

  setup_all do
    html = "<p>First</p><p style='break-before:page'>Second</p>"

    sources =
      for v <- [1, 2],
          do: elem(HtmlToPdf.render(html, tagged: true, lang: "en", pdf_version: v), 1)

    %{sources: sources}
  end

  test "text stamps and watermarks follow the requested page in logical order", %{
    sources: sources
  } do
    for source <- sources, stamp <- [&Stamp.text/3, &Stamp.watermark/3] do
      assert {:ok, edited} = stamp.(source, "Approuvé", pages: [1])
      assert binary_part(edited, 0, byte_size(source)) == source
      t = tree(edited)
      [first, second] = t.ctx.pages
      [old, ref, last] = t.parent["K"]
      assert [^old, ^last] = tree(source).parent["K"]
      assert %{"Pg" => pg, "MCID" => mcid} = dict(t, ref)["K"]
      assert pg == {:ref, first.ref}
      assert dict(t, ref)["NS"] == t.parent["NS"]
      assert Enum.at(t.entries[first.dictionary["StructParents"]], mcid) == ref

      assert {:ok, paint} =
               Reader.decoded_stream(t.ctx.document, List.last(first.dictionary["Contents"]))

      assert paint =~ "/P <</MCID #{mcid}>> BDC"
      refute paint =~ "/ActualText"
      assert paint =~ " Do Q\nEMC"
      assert second.dictionary == List.last(tree(source).ctx.pages).dictionary

      assert {:ok, copy} =
               Transform.pick_pages(edited, [1], pdf_version: elem(t.ctx.declaration.version, 0))

      assert length(tree(copy).parent["K"]) == 2
    end
  end

  test "running page numbers paint as artifacts and imported overlays require an accessible equivalent",
       %{sources: sources} do
    {:ok, overlay} = HtmlToPdf.render("<p>Overlay</p>")

    for source <- sources do
      assert {:ok, edited} = Stamp.page_numbers(source)
      t = tree(edited)
      assert t.root == tree(source).root

      for page <- t.ctx.pages do
        {:ok, paint} =
          Reader.decoded_stream(t.ctx.document, List.last(page.dictionary["Contents"]))

        assert paint =~ "/Artifact <</Type /Pagination>> BDC"
      end

      assert {:error, {:unsupported_pdf_feature, %{stage: :structure}}} =
               Stamp.overlay(source, overlay, fit: :contain)
    end
  end

  test "comments, replies and markup own their annotations and preserve edited descriptions", %{
    sources: sources
  } do
    for source <- sources do
      assert {:ok, note} = Annotations.add(source, 1, @comment)
      assert {:ok, [%{reference: ref}]} = Annotations.list(note)

      for addition <- [
            %{type: :reply, reply_to: ref},
            %{type: :highlight},
            %{type: :underline},
            %{type: :strikeout},
            %{type: :stamp, name: "Approved"}
          ] do
        assert {:ok, reply} = Annotations.add(note, 1, Map.merge(@comment, addition))
        t = tree(reply)
        [page, _] = t.ctx.pages
        [^ref, added] = page.dictionary["Annots"]
        [_, para1, para2, _] = t.parent["K"]

        for {paragraph, annotation} <- [{para1, ref}, {para2, added}] do
          owner = dict(t, paragraph)["K"]

          assert dict(t, owner)["K"] == %{
                   "Type" => {:name, "OBJR"},
                   "Pg" => {:ref, page.ref},
                   "Obj" => annotation
                 }

          assert t.entries[dict(t, annotation)["StructParent"]] == owner
          assert dict(t, owner)["P"] == paragraph
        end

        assert page.dictionary["Tabs"] == {:name, "S"}
      end

      assert {:ok, updated} = Annotations.update(note, ref, %{contents: "Revised"})
      assert {:ok, [%{contents: "Revised"}]} = Annotations.list(updated)

      assert {:error, {:unsupported_pdf_feature, %{message: message}}} =
               Annotations.update(note, ref, %{contents: nil})

      assert message =~ "description"

      assert {:error, {:unsupported_pdf_feature, _}} =
               Annotations.add(source, 1, Map.delete(@comment, :contents))

      t = tree(note)
      owner = t.entries[dict(t, ref)["StructParent"]]

      for {alt, contents, expected} <- [
            {{:hex, "Review this"}, "New", {:string, "New"}},
            {{:string, "Separate alternative"}, nil, {:string, "Separate alternative"}}
          ] do
        with_alt = patch(t, [{owner, Map.put(dict(t, owner), "Alt", alt)}])
        assert {:ok, revised} = Annotations.update(with_alt, ref, %{contents: contents})
        assert dict(tree(revised), owner)["Alt"] == expected
      end
    end
  end

  test "a tagged rubber stamp uses its visible name unless the caller supplies a description", %{
    sources: sources
  } do
    for source <- sources do
      assert {:ok, stamped} = Annotations.add(source, 1, %{type: :stamp, rect: @comment.rect})
      assert {:ok, [%{contents: "Draft", reference: ref}]} = Annotations.list(stamped)
      assert {:ok, approved} = Annotations.update(stamped, ref, %{name: "Approved"})
      assert {:ok, [%{contents: "Approved"}]} = Annotations.list(approved)

      assert {:ok, revised} =
               Annotations.update(approved, ref, %{name: "Draft", contents: "Awaiting review"})

      assert {:ok, [%{contents: "Awaiting review"}]} = Annotations.list(revised)
    end
  end

  test "an ambiguous page boundary or unusable structure returns an explanation", %{
    sources: [source | _]
  } do
    t = tree(source)
    [page, _] = t.ctx.pages
    [a, b] = t.parent["K"]

    unsupported = [
      [{t.root_ref, Map.put(t.root, "K", [a, b])}],
      [{t.parent_ref, Map.put(t.parent, "NS", %{"NS" => {:string, "custom"}})}],
      [
        {t.parent_ref, Map.put(t.parent, "K", [a])},
        {a, Map.put(dict(t, a), "K", [b | dict(t, a)["K"]])}
      ],
      [{a, Map.put(dict(t, a), "K", 0)}],
      [{{:ref, page.ref}, Map.put(page.dictionary, "StructParents", 999)}],
      [{{:ref, t.ctx.catalog_ref}, Map.put(t.ctx.catalog, "Perms", %{"DocMDP" => a})}]
    ]

    for changes <- unsupported do
      edited = patch(t, changes)

      assert {:error, {:unsupported_pdf_feature, %{stage: :structure}}} =
               Stamp.text(edited, "New")
    end

    edited = patch(t, [{a, Map.put(dict(t, a), "K", a)}])
    assert {:error, {:resource_limit_exceeded, _}} = Stamp.text(edited, "New")

    for info <- [%{"Marked" => true}, {:name, "Invalid"}] do
      catalog = t.ctx.catalog |> Map.delete("StructTreeRoot") |> Map.put("MarkInfo", info)

      assert {:error, {:unsupported_pdf_feature, _}} =
               Stamp.text(patch(t, [{{:ref, t.ctx.catalog_ref}, catalog}]), "New")
    end
  end

  test "a blank tagged page can receive its first content owner" do
    {:ok, source} = HtmlToPdf.render("<p>First</p>", tagged: true, lang: "en")
    t = tree(source)
    [page] = t.ctx.pages

    blank =
      patch(t, [
        {{:ref, page.ref}, Map.drop(page.dictionary, ["StructParents", "Contents"])},
        {t.parent_ref, Map.put(t.parent, "K", [])},
        {t.root_ref,
         Map.merge(t.root, %{"ParentTree" => %{"Nums" => []}, "ParentTreeNextKey" => 0})}
      ])

    assert {:ok, edited} = Stamp.text(blank, "First")
    out = tree(edited)
    assert [ref] = out.parent["K"]
    assert out.entries == %{0 => [ref]}
    assert dict(out, ref)["K"]["MCID"] == 0
  end

  test "editing a comment diagnoses an unusable reverse owner and parent tree", %{
    sources: [source | _]
  } do
    {:ok, note} = Annotations.add(source, 1, @comment)
    {:ok, [%{reference: ref}]} = Annotations.list(note)
    t = tree(note)
    bad_owner = patch(t, [{ref, Map.put(dict(t, ref), "StructParent", 999)}])

    assert {:error, {:unsupported_pdf_feature, _}} =
             Annotations.update(bad_owner, ref, %{contents: "After"})

    bad_tree = patch(t, [{t.root_ref, Map.put(t.root, "ParentTree", %{"Nums" => [1]})}])

    assert {:error, {:invalid_pdf_input, _}} =
             Annotations.update(bad_tree, ref, %{contents: "After"})

    [page | _] = t.ctx.pages

    bad_key =
      patch(t, [{{:ref, page.ref}, Map.put(page.dictionary, "StructParents", {:ref, {9999, 0}})}])

    assert {:error, {:invalid_pdf_input, _}} = Stamp.text(bad_key, "Test")
    invalid_ns = patch(t, [{t.parent_ref, Map.put(t.parent, "NS", 1)}])
    assert {:error, {:unsupported_pdf_feature, _}} = Stamp.text(invalid_ns, "Test")
  end

  test "new and existing annotation tab orders respect the active profile", %{sources: sources} do
    for source <- sources do
      t = tree(source)
      version = elem(t.ctx.declaration.version, 0)
      [page | _] = t.ctx.pages
      ref = {:ref, page.ref}
      id = t.ctx.document.trailer["Size"]

      packet =
        ~s(<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"><rdf:Description xmlns:id="http://www.aiim.org/pdfua/ns/id/" id:part="#{version}"/></rdf:RDF>)

      {c, g} = t.ctx.catalog_ref
      catalog = Map.put(t.ctx.catalog, "Metadata", {:ref, {id, 0}})

      {:ok, claimed} =
        IncrementalWriter.write(t.ctx, [
          {c, g, {:value, catalog}},
          {id, 0,
           {:stream, %{"Type" => {:name, "Metadata"}, "Subtype" => {:name, "XML"}}, packet}},
          {id + 1, 0, {:value, nil}}
        ])

      t = tree(claimed)

      for tabs <- [nil, {:ref, {id + 1, 0}}, {:name, "R"}, {:name, "S"}] do
        empty =
          patch(t, [{ref, Map.merge(page.dictionary, %{"Tabs" => tabs, "Annots" => nil})}])

        assert {:ok, first} = Annotations.add(empty, 1, @comment)
        assert hd(tree(first).ctx.pages).dictionary["Tabs"] == {:name, "S"}
      end

      {:ok, first} = Annotations.add(claimed, 1, @comment)
      with_note = tree(first)
      [annotated | _] = with_note.ctx.pages

      bad_meta = Map.put(with_note.ctx.catalog, "Metadata", ref)

      broken =
        patch(with_note, [
          {ref, Map.put(annotated.dictionary, "Tabs", {:name, "R"})},
          {{:ref, with_note.ctx.catalog_ref}, bad_meta}
        ])

      assert {:error, {:invalid_pdf_input, _}} = Annotations.add(broken, 1, @comment)

      for mode <- ~w(R S) ++ if(version == 2, do: ~w(A W), else: []) do
        existing = patch(with_note, [{ref, Map.put(annotated.dictionary, "Tabs", {:name, mode})}])

        if mode == "R" do
          assert {:error, {:unsupported_pdf_feature, %{message: msg}}} =
                   Annotations.add(existing, 1, @comment)

          assert msg =~ "existing annotation tab order"
        else
          assert {:ok, next} = Annotations.add(existing, 1, @comment)
          assert hd(tree(next).ctx.pages).dictionary["Tabs"] == {:name, mode}
        end
      end
    end
  end

  defp tree(source) do
    {:ok, ctx} = Reader.read_validated(source)
    root_ref = ctx.catalog["StructTreeRoot"]
    {:ok, root} = Reader.dictionary(ctx.document, root_ref)
    [parent_ref] = List.wrap(root["K"])
    {:ok, parent} = Reader.dictionary(ctx.document, parent_ref)
    {:ok, tree} = Reader.dictionary(ctx.document, root["ParentTree"])
    entries = Map.new(Enum.chunk_every(tree["Nums"], 2), fn [key, v] -> {key, v} end)

    %{
      ctx: ctx,
      root_ref: root_ref,
      root: root,
      parent_ref: parent_ref,
      parent: parent,
      entries: entries
    }
  end

  defp dict(t, ref), do: elem(Reader.dictionary(t.ctx.document, ref), 1)

  defp patch(t, entries) do
    objects = for {{:ref, {id, gen}}, v} <- entries, do: {id, gen, {:value, v}}
    {:ok, pdf} = IncrementalWriter.write(t.ctx, objects)
    pdf
  end
end
