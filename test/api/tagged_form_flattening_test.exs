defmodule NativeElixirPdfUtilities.TaggedFormFlatteningTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{Forms, HtmlToPdf, Transform}
  alias NativeElixirPdfUtilities.Pdf.{IncrementalWriter, Reader}

  setup_all do
    html =
      "<p>Before</p><label>Name <input name='who' value='Initial'></label><p>Between</p><label>Location <input name='place' value='Town'></label><p>After</p>"

    sources =
      for version <- [1, 2],
          do: elem(HtmlToPdf.render(html, lang: "en", tagged: true, pdf_version: version), 1)

    %{sources: sources}
  end

  test "partial, combined and full flatten keep reciprocal reading-order and page links", %{
    sources: sources
  } do
    for source <- sources do
      original = tree(source)
      [first_widget, second_widget] = original.page.dictionary["Annots"]
      [{_, owners}, {widget_key, first}, {retained_key, second}] = Enum.sort(original.entries)
      assert {:ok, ^source} = Forms.flatten(source, fields: [])
      assert {:ok, partial} = Forms.fill(source, %{"who" => "Alice"}, flatten: true)
      assert {:ok, [%{name: "place"}]} = Forms.fields(partial)
      out = tree(partial)
      assert [^second_widget] = out.page.dictionary["Annots"]
      assert out.entries[retained_key] == second
      assert dict(out, second_widget)["StructParent"] == retained_key
      assert [%{"Obj" => ^second_widget}] = dict(out, second)["K"]
      refute Map.has_key?(out.entries, widget_key)
      assert out.entries[out.page.dictionary["StructParents"]] == owners ++ [first]

      assert [%{"Type" => {:name, "MCR"}, "Pg" => page_ref, "MCID" => mcid}] =
               dict(out, first)["K"]

      assert page_ref == {:ref, out.page.ref}
      assert mcid == length(owners)

      assert dict(out, first)["A"] == %{
               "O" => {:name, "PrintField"},
               "Role" => {:name, "tv"},
               "Desc" => {:string, "Name"}
             }

      refute Map.has_key?(dict(out, first), "Alt")

      assert {:ok, paint} =
               Reader.decoded_stream(out.ctx.document, List.last(out.page.dictionary["Contents"]))

      assert paint =~ "/Form <</MCID #{mcid}>> BDC"
      assert paint =~ " Do Q\nEMC"
      assert {:ok, full} = Forms.flatten(partial)
      full_tree = tree(full)

      assert full_tree.entries == %{
               out.page.dictionary["StructParents"] => owners ++ [first, second]
             }

      assert {:ok, []} = Forms.fields(full)

      assert {:ok, rebuilt} =
               Transform.pick_pages(partial, [1],
                 pdf_version: elem(original.ctx.declaration.version, 0)
               )

      rebuilt_tree = tree(rebuilt)
      [retained] = rebuilt_tree.page.dictionary["Annots"]

      assert [%{"Obj" => ^retained}] =
               dict(
                 rebuilt_tree,
                 rebuilt_tree.entries[dict(rebuilt_tree, retained)["StructParent"]]
               )["K"]

      assert dict(original, first_widget)["StructParent"] == widget_key
    end
  end

  test "a hidden control disappears from active structure and its visible sibling survives", %{
    sources: sources
  } do
    for source <- sources do
      t = tree(source)
      [widget, retained] = t.page.dictionary["Annots"]
      [{key, owners}, {_, first}, {other_key, second}] = Enum.sort(t.entries)
      parent = dict(t, first)["P"]
      hidden = patch(t, [{widget, Map.put(dict(t, widget), "F", 2)}])
      assert {:ok, pdf} = Forms.flatten(hidden, fields: ["who"])
      out = tree(pdf)
      assert out.entries == %{key => owners, other_key => second}
      assert dict(out, parent)["K"] == []
      assert out.page.dictionary["Annots"] == [retained]
      assert {:ok, all} = Forms.flatten(source)
      assert length(tree(all).entries[key]) == length(owners) + 2
    end
  end

  test "print field attributes encode buttons and list selections in the target version" do
    html =
      "<label><input type=checkbox name=agree checked>Agree</label><label><input type=radio name=r value=one>One</label><label>Pick <select name=list size=2><option selected>Red</option><option>Blue</option></select></label>"

    for version <- [1, 2] do
      assert {:ok, pdf} = HtmlToPdf.render(html, lang: "en", tagged: true, pdf_version: version)
      assert {:ok, flat} = Forms.flatten(pdf)
      t = tree(flat)

      attrs =
        t.entries[t.page.dictionary["StructParents"]]
        |> Enum.map(&dict(t, &1)["A"])
        |> Enum.filter(&is_map/1)

      state_key = if version == 1, do: "checked", else: "Checked"
      assert Enum.any?(attrs, &(&1["Role"] == {:name, "cb"} and &1[state_key] == {:name, "on"}))
      assert Enum.any?(attrs, &(&1["Role"] == {:name, "rb"} and &1[state_key] == {:name, "off"}))
      role = if version == 1, do: "tv", else: "lb"
      assert Enum.any?(attrs, &(&1["Role"] == {:name, role}))
    end
  end

  test "allocates a page parent key and accepts indirect content items and existing attributes",
       _context do
    {:ok, source} = HtmlToPdf.render("<input name=who aria-label=Name>", tagged: true, lang: "en")
    t = tree(source)
    assert is_nil(t.page.dictionary["StructParents"])
    [{_, first}] = Map.to_list(t.entries)
    leaf = dict(t, first)
    [objr] = leaf["K"]
    ref = {:ref, {t.ctx.document.trailer["Size"], 0}}
    attr = %{"O" => {:name, "Layout"}}

    pdf =
      patch(t, [
        {ref, Map.delete(objr, "Pg")},
        {first, leaf |> Map.delete("Alt") |> Map.merge(%{"K" => ref, "A" => attr})}
      ])

    assert {:ok, out} = Forms.flatten(pdf, fields: ["who"])
    after_edit = tree(out)
    assert after_edit.entries[after_edit.page.dictionary["StructParents"]] == [first]
    assert [^attr, %{"Role" => {:name, "tv"}}] = dict(after_edit, first)["A"]
  end

  test "inconsistent or ambiguous associations produce a diagnostic before any output", %{
    sources: [source | _]
  } do
    t = tree(source)
    [{_, _}, {_, first}, {_, second}] = Enum.sort(t.entries)
    [widget, _] = t.page.dictionary["Annots"]
    leaf = dict(t, first)
    [objr] = leaf["K"]
    root_ref = t.ctx.catalog["StructTreeRoot"]

    for {patches, reason} <- [
          {[{first, Map.put(leaf, "K", [])}], "no active /OBJR"},
          {[{first, Map.put(leaf, "K", [objr, 0])}], "dedicated"},
          {[{first, Map.put(leaf, "K", [Map.put(objr, "Type", {:name, "Other"})])}],
           "invalid widget"},
          {[{first, Map.put(leaf, "K", [Map.put(objr, "Pg", second)])}], "different page"},
          {[{widget, Map.delete(dict(t, widget), "StructParent")}], "does not match"},
          {[{second, Map.put(dict(t, second), "K", [objr])}], "more than once"},
          {[
             {widget, Map.put(dict(t, widget), "F", 2)},
             {first, Map.put(leaf, "ID", {:string, "unique"})}
           ], "structure ID"},
          {[{root_ref, Map.put(t.root, "ParentTreeNextKey", -1)}], "/ParentTreeNextKey"},
          {[{root_ref, Map.put(t.root, "K", [t.root["K"], t.root["K"]])}], "repeated structure"},
          {[{root_ref, Map.put(t.root, "K", [leaf])}], "direct structure"},
          {[{{:ref, t.page.ref}, Map.put(t.page.dictionary, "StructParents", -1)}], "MCID array"},
          {[{{:ref, t.ctx.catalog_ref}, Map.put(t.ctx.catalog, "StructTreeRoot", t.root)}],
           "must be indirect"}
        ] do
      assert {:error, {:unsupported_form, diagnostic}} =
               Forms.flatten(patch(t, patches), fields: ["who"])

      assert inspect(diagnostic) =~ reason
    end
  end

  test "an untagged widget in a tagged document has no new reading position", %{
    sources: [source | _]
  } do
    t = tree(source)
    [widget, _] = t.page.dictionary["Annots"]
    root_ref = t.ctx.catalog["StructTreeRoot"]

    pdf =
      patch(t, [
        {root_ref, Map.drop(t.root, ["K", "ParentTree", "ParentTreeNextKey"])},
        {widget, Map.delete(dict(t, widget), "StructParent")}
      ])

    assert {:ok, flat} = Forms.flatten(pdf, fields: ["who"])
    {:ok, ctx} = Reader.read_validated(flat)

    assert Reader.dictionary(ctx.document, root_ref) ==
             {:ok, Map.drop(t.root, ["K", "ParentTree", "ParentTreeNextKey"])}
  end

  test "unreadable parent tree or page owner array propagates the reader diagnostic", %{
    sources: [source | _]
  } do
    t = tree(source)
    broken = {:ref, {t.ctx.document.trailer["Size"] + 10, 0}}
    [_, _, k1, a, k2, b] = dict(t, t.root["ParentTree"])["Nums"]

    for change <- [%{"Nums" => [0]}, %{"Nums" => [0, broken, k1, a, k2, b]}] do
      assert {:error, {_, %{operation: :flatten}}} =
               Forms.flatten(patch(t, [{t.root["ParentTree"], change}]))
    end
  end

  test "structure depth is bounded even when every individual object is shallow", %{
    sources: [source | _]
  } do
    t = tree(source)
    start = t.ctx.document.trailer["Size"]
    count = NativeElixirPdfUtilities.Limits.get(:max_depth) + 1
    root_ref = t.ctx.catalog["StructTreeRoot"]

    parents =
      for i <- 0..(count - 1) do
        ref = {:ref, {start + i, 0}}
        child = if i + 1 == count, do: t.root["K"], else: {:ref, {start + i + 1, 0}}
        parent = if i == 0, do: root_ref, else: {:ref, {start + i - 1, 0}}

        {ref,
         %{"Type" => {:name, "StructElem"}, "S" => {:name, "Div"}, "P" => parent, "K" => child}}
      end

    changes = [
      {root_ref, Map.put(t.root, "K", {:ref, {start, 0}})},
      {t.root["K"], Map.put(dict(t, t.root["K"]), "P", {:ref, {start + count - 1, 0}})} | parents
    ]

    assert {:error, {:resource_limit_exceeded, %{stage: :structure}}} =
             Forms.flatten(patch(t, changes))
  end

  defp tree(pdf) do
    {:ok, ctx} = Reader.read_validated(pdf)
    [page] = ctx.pages
    {:ok, root} = Reader.dictionary(ctx.document, ctx.catalog["StructTreeRoot"])
    {:ok, table} = Reader.dictionary(ctx.document, root["ParentTree"])
    entries = Map.new(Enum.chunk_every(table["Nums"], 2), fn [key, owner] -> {key, owner} end)
    %{ctx: ctx, page: page, root: root, entries: entries}
  end

  defp dict(tree, ref) do
    {:ok, value} = Reader.dictionary(tree.ctx.document, ref)
    value
  end

  defp patch(tree, changes) do
    entries = for {{:ref, {id, gen}}, value} <- changes, do: {id, gen, {:value, value}}
    {:ok, output} = IncrementalWriter.write(tree.ctx, entries)
    output
  end
end
