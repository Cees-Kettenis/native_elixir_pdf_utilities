defmodule NativeElixirPdfUtilities.Compare.FieldsTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{Compare, Forms, HtmlToPdf, Info, Text}
  alias NativeElixirPdfUtilities.Compare.{Fields, Geometry}
  alias NativeElixirPdfUtilities.Pdf.{IncrementalWriter, Reader}
  alias NativeElixirPdfUtilities.Validators.PdfValidator

  @options %{
    compare_forms: true,
    compare_layout: true,
    ignore_metadata: true,
    ignore_case: false,
    ignore_whitespace: false,
    position_tolerance: 0.5
  }
  @pairs [%{original: 1, revised: 1, action: :matched}]

  test "visible appearance changes have their own location even when field values agree" do
    for {before, current} <- [
          {"placeholder='EUR'", "placeholder='USD'"},
          {"value='1234' style='color:red'", "value='1234' style='color:blue'"},
          {"value='1234' style='font-size:12px'", "value='1234' style='font-size:16px'"}
        ] do
      assert {:ok, a} = HtmlToPdf.render("<input name='qty' #{before}>")
      assert {:ok, b} = HtmlToPdf.render("<input name='qty' #{current}>")

      for mode <- [:strict, :visual] do
        assert {:ok, %{changed?: true, complete?: true, changes: [edit]}} =
                 Compare.compare(a, b, mode: mode)

        assert %{field: "qty", original: %{page: 1}, revised: %{page: 1}} = edit
        assert edit.original.value == edit.revised.value
      end

      assert {:ok, %{changed?: false}} = Compare.compare(a, b, mode: :content)
      assert {:ok, %{changed?: false}} = Compare.compare(a, b, compare_forms: false)
      assert {:ok, flat_a} = Forms.flatten(a)
      assert {:ok, flat_b} = Forms.flatten(b)
      assert {:ok, %{changed?: true}} = Compare.compare(flat_a, flat_b)
    end
  end

  test "ignoring case preserves changes to the paint of the same field" do
    render = fn value, color ->
      {:ok, pdf} = HtmlToPdf.render("<input name='a' value='#{value}' style='color:#{color}'>")
      pdf
    end

    a = render.("abc", "red")

    assert {:ok, %{changed?: false}} =
             Compare.compare(a, render.("ABC", "red"), ignore_case: true)

    assert {:ok, %{changes: [%{subject: :appearance}]}} =
             Compare.compare(a, render.("ABC", "blue"), ignore_case: true)
  end

  test "a changed CID to glyph map changes the displayed appearance even with identical Unicode" do
    {:ok, pdf} = HtmlToPdf.render("<input name='a' value='abc'>")
    ctx = context(pdf)
    [ref] = hd(ctx.pages).dictionary["Annots"]
    {:ok, widget} = Reader.dictionary(ctx.document, ref)
    {:ok, ap} = Reader.dictionary(ctx.document, widget["AP"])
    {:ok, normal} = Reader.dictionary(ctx.document, ap["N"])
    [font] = Map.values(normal["Resources"]["Font"])
    {:ok, type0} = Reader.dictionary(ctx.document, font)
    {:ok, child} = Reader.dictionary(ctx.document, hd(type0["DescendantFonts"]))
    {:ref, {id, gen}} = mapping = child["CIDToGIDMap"]
    {:ok, <<zero::16, a::16, b::16, rest::binary>>} = Reader.decoded_stream(ctx.document, mapping)
    assert a != b

    assert {:ok, revised} =
             IncrementalWriter.write(ctx, [
               {id, gen, {:stream, %{}, <<zero::16, b::16, a::16, rest::binary>>}}
             ])

    for mode <- [:strict, :visual] do
      assert {:ok, %{changes: [%{subject: :appearance}]}} =
               Compare.compare(pdf, revised, mode: mode)
    end

    # A fill-only appearance can declare the same font without using it.
    {:ref, {stream, stream_gen}} = ap["N"]

    fill =
      {stream, stream_gen,
       {:stream, Map.drop(normal, ["Filter", "DecodeParms"]), "0 0 20 20 re f"}}

    {:ok, before} = IncrementalWriter.write(ctx, [fill])
    {:ok, after_edit} = IncrementalWriter.write(context(revised), [fill])

    for mode <- [:strict, :visual] do
      assert {:ok, %{changed?: false, complete?: true}} =
               Compare.compare(before, after_edit, mode: mode)
    end

    compressed = :zlib.compress(String.duplicate(" ", 100_000))

    assert {:ok, over_budget} =
             IncrementalWriter.write(ctx, [
               {id, gen, {:stream, %{"Filter" => {:name, "FlateDecode"}}, compressed}}
             ])

    assert {:error, {:resource_limit_exceeded, %{operation: :compare}}} =
             Compare.compare(pdf, over_budget)

    assert {:ok, fallback} = IncrementalWriter.write(ctx, [{id, gen, {:stream, %{}, <<0, 0>>}}])
    assert {:ok, %{changed?: true}} = Compare.compare(pdf, fallback)
  end

  test "a shared font and repeated glyphs retain identical appearances across a metadata edit" do
    assert {:ok, pdf} =
             HtmlToPdf.render("<input name='a' value='abc'><input name='b' value='abc'>")

    assert {:ok, revised} = Info.put(pdf, title: "Revised")
    assert {:ok, %{changed?: false, complete?: true}} = Compare.compare(pdf, revised)
  end

  test "a normalized field edit still compares the background" do
    control = fn value, color ->
      {:ok, pdf} =
        HtmlToPdf.render("<input name='a' value='#{value}' style='background-color:#{color}'>")

      pdf
    end

    a = control.("abc", "red")

    assert {:ok, %{changed?: false}} =
             Compare.compare(a, control.("ABC", "red"), ignore_case: true)

    assert {:ok, %{changes: [%{subject: :appearance}]}} =
             Compare.compare(a, control.("ABC", "blue"), ignore_case: true)
  end

  test "changing one value does not count other fields sharing its subset font" do
    render = fn value ->
      {:ok, pdf} =
        HtmlToPdf.render("<input name='one' value='#{value}'><input name='two' value='123'>")

      pdf
    end

    for replacement <- ["USD", "AAA"], mode <- [:strict, :visual] do
      assert {:ok, %{complete?: true, changes: [%{field: "one", type: :form}]}} =
               Compare.compare(render.("EUR"), render.(replacement), mode: mode)
    end
  end

  test "active streams compare independently of object numbers and hidden appearances" do
    assert {:ok, source} =
             HtmlToPdf.render("<input name='qty' placeholder='EUR'><input name='other'>")

    ctx = context(source)
    [{:ref, {id, gen}} = ref | _] = hd(ctx.pages).dictionary["Annots"]
    {:ok, widget} = Reader.dictionary(ctx.document, ref)
    {:ok, ap} = Reader.dictionary(ctx.document, widget["AP"])

    {:ok, stream} =
      PdfValidator.validate_stream(ctx.document, ap["N"])

    new_id = ctx.document.trailer["Size"]

    replace = fn dictionary, bytes ->
      {:ok, updated} =
        IncrementalWriter.write(ctx, [
          {id, gen, {:value, dictionary}},
          {new_id, 0, {:stream, stream.dictionary, bytes}}
        ])

      updated
    end

    copy = Map.put(widget, "AP", %{"N" => {:ref, {new_id, 0}}})

    assert {:ok, %{changed?: false, complete?: true}} =
             Compare.compare(source, replace.(copy, stream.stream))

    {ap_id, ap_gen} = stream.ref
    compressed = Map.put(stream.dictionary, "Filter", {:name, "FlateDecode"})

    for {data, expected} <- [{stream.stream, :ok}, {String.duplicate(" ", 100_000), :limited}] do
      assert {:ok, encoded} =
               IncrementalWriter.write(ctx, [
                 {ap_id, ap_gen, {:stream, compressed, :zlib.compress(data)}}
               ])

      case expected do
        :ok ->
          assert {:ok, %{changed?: false, complete?: true}} = Compare.compare(source, encoded)

        :limited ->
          assert {:error, {:resource_limit_exceeded, %{operation: :compare}}} =
                   Compare.compare(source, encoded)
      end
    end

    for flags <- [2, 32] do
      a = replace.(Map.put(widget, "F", flags), stream.stream)
      b = replace.(Map.put(copy, "F", flags), "0 0 1 1 re f")
      assert {:ok, %{changed?: false, complete?: true}} = Compare.compare(a, b)
    end

    unsupported = replace.(copy, "10 m")

    assert {:ok, %{complete?: false, warnings: [%{reason: :widget_appearance, source: :revised}]}} =
             Compare.compare(source, unsupported)

    missing = replace.(Map.delete(widget, "AP"), stream.stream)

    assert {:ok,
            %{
              complete?: false,
              warnings: [%{source: :revised, page: 1, reason: :widget_appearance}],
              pdf: pdf
            }} =
             Compare.compare(source, missing, include_pdf: true, pages: :changed, summary: false)

    assert {:ok, text} = Text.extract(pdf)
    assert text =~ "Partial comparison"
  end

  test "only the selected normal state of each radio widget affects its appearance" do
    assert {:ok, source} =
             HtmlToPdf.render("""
             <input type="radio" name="shipping" value="mail" checked><input type="radio" name="shipping" value="pickup">
             """)

    ctx = context(source)
    [_, ref] = hd(ctx.pages).dictionary["Annots"]
    {:ok, widget} = Reader.dictionary(ctx.document, ref)
    {:ok, ap} = Reader.dictionary(ctx.document, widget["AP"])
    {:ok, states} = Reader.dictionary(ctx.document, ap["N"])

    for {state, entry} <- states do
      {:ok, stream} = PdfValidator.validate_stream(ctx.document, entry)
      {id, gen} = stream.ref

      {:ok, updated} =
        IncrementalWriter.write(ctx, [{id, gen, {:stream, stream.dictionary, "0 0 1 1 re f"}}])

      if state == "Off" do
        assert {:ok,
                %{
                  changes: [%{subject: :appearance, revised: %{rect: rect, widgets: [second]}}]
                }} = Compare.compare(source, updated)

        assert rect == second.rect
      else
        assert {:ok,
                %{changed?: false, warnings: [%{reason: :actual_text}, %{reason: :actual_text}]}} =
                 Compare.compare(source, updated)

        assert {:ok, %{changed?: false, complete?: true}} =
                 Compare.compare(source, updated, mode: :visual)
      end
    end
  end

  test "changed-only reviews follow the affected widgets and count shared values once" do
    ref = fn n -> {:ref, {n, 0}} end

    make = fn text, x, colors ->
      catalog = %{
        "Type" => {:name, "Catalog"},
        "Pages" => ref.(2),
        "AcroForm" => %{"Fields" => [ref.(3)]}
      }

      pages = %{"Type" => {:name, "Pages"}, "Count" => 2, "Kids" => [ref.(4), ref.(5)]}

      field = %{
        "FT" => {:name, "Tx"},
        "T" => {:string, "total"},
        "V" => {:string, text},
        "Kids" => [ref.(6), ref.(7)]
      }

      objects = [{1, 0, {:value, catalog}}, {2, 0, {:value, pages}}, {3, 0, {:value, field}}]

      widgets =
        for {color, i} <- Enum.with_index(colors) do
          left = if i == 1, do: x, else: 0

          page = %{
            "Type" => {:name, "Page"},
            "Parent" => ref.(2),
            "MediaBox" => [0, 0, 100, 100],
            "Annots" => [ref.(6 + i)]
          }

          widget = %{
            "Subtype" => {:name, "Widget"},
            "Parent" => ref.(3),
            "Rect" => [left, 20, left + 50, 40],
            "AP" => %{"N" => ref.(8 + i)}
          }

          form = %{"Subtype" => {:name, "Form"}, "BBox" => [0, 0, 50, 20], "Resources" => %{}}

          [
            {4 + i, 0, {:value, page}},
            {6 + i, 0, {:value, widget}},
            {8 + i, 0, {:stream, form, "#{color} g 0 0 50 20 re f"}}
          ]
        end

      assert {:ok, pdf} =
               IncrementalWriter.write_document(
                 "%PDF-1.7\n",
                 %{"Root" => ref.(1)},
                 objects ++ List.flatten(widgets)
               )

      pdf
    end

    original = make.("A", 0, [0, 0])
    opts = [include_pdf: true, pages: :changed, summary: false]

    for x <- [0, 5] do
      assert {:ok, %{changes: [%{revised: %{page: 2, widgets: [%{page: 2}]}}], pdf: review}} =
               Compare.compare(original, make.("A", x, [0, 1]), opts)

      assert {:ok, 1} = Info.page_count(review)
      assert {:ok, text} = Text.extract(review)
      assert text =~ "Page 2"
    end

    assert {:ok, %{summary: %{form_changes: 1}, pdf: review}} =
             Compare.compare(original, make.("B", 0, [1, 1]), opts)

    assert {:ok, 2} = Info.page_count(review)
  end

  test "coincident widgets of one field keep their distinct stacking positions" do
    ref = fn n -> {:ref, {n, 0}} end

    catalog = %{
      "Type" => {:name, "Catalog"},
      "Pages" => ref.(2),
      "AcroForm" => %{"Fields" => [ref.(3)]}
    }

    pages = %{"Type" => {:name, "Pages"}, "Count" => 1, "Kids" => [ref.(4)]}
    kids = [ref.(5), ref.(6)]

    field = %{
      "FT" => {:name, "Tx"},
      "T" => {:string, "test"},
      "V" => {:string, "A"},
      "Kids" => kids
    }

    form = %{"Subtype" => {:name, "Form"}, "BBox" => [0, 0, 50, 20], "Resources" => %{}}

    widget = fn n ->
      %{
        "Subtype" => {:name, "Widget"},
        "Parent" => ref.(3),
        "Rect" => [10, 20, 60, 40],
        "AP" => %{"N" => ref.(n)}
      }
    end

    make = fn order ->
      page = %{
        "Type" => {:name, "Page"},
        "Parent" => ref.(2),
        "MediaBox" => [0, 0, 100, 100],
        "Annots" => order
      }

      objects = [
        {1, 0, {:value, catalog}},
        {2, 0, {:value, pages}},
        {3, 0, {:value, field}},
        {4, 0, {:value, page}},
        {5, 0, {:value, widget.(7)}},
        {6, 0, {:value, widget.(8)}},
        {7, 0, {:stream, form, "1 0 0 rg 0 0 50 20 re f"}},
        {8, 0, {:stream, form, "0 0 1 rg 0 0 50 20 re f"}}
      ]

      assert {:ok, pdf} =
               IncrementalWriter.write_document("%PDF-1.7\n", %{"Root" => ref.(1)}, objects)

      pdf
    end

    assert {:ok, %{changes: [%{subject: :paint_order}]}} =
             Compare.compare(make.(kids), make.(Enum.reverse(kids)))
  end

  test "ignored case does not suppress the paint order of overlapping controls" do
    render = fn value, reverse ->
      html = """
      <input name="a" value="#{value}" style="background-color:red">
      <input name="b" value="123" style="background-color:blue">
      """

      {:ok, pdf} = HtmlToPdf.render(html)
      ctx = context(pdf)
      page = hd(ctx.pages)
      {id, gen} = page.ref
      [first, {:ref, {b, bg}} = second] = refs = page.dictionary["Annots"]
      {:ok, left} = Reader.dictionary(ctx.document, first)
      {:ok, right} = Reader.dictionary(ctx.document, second)
      order = if reverse, do: Enum.reverse(refs), else: refs

      {:ok, result} =
        IncrementalWriter.write(ctx, [
          {id, gen, {:value, Map.put(page.dictionary, "Annots", order)}},
          {b, bg, {:value, Map.put(right, "Rect", left["Rect"])}}
        ])

      result
    end

    original = render.("abc", false)

    for mode <- [:strict, :visual] do
      opts = [mode: mode, ignore_case: true]

      assert {:ok, %{changed?: false, complete?: true}} =
               Compare.compare(original, render.("ABC", false), opts)

      assert {:ok, %{changes: [%{subject: :paint_order}]}} =
               Compare.compare(original, render.("ABC", true), opts)
    end
  end

  test "overlapping widgets follow annotation order and NoRotate on rotated pages" do
    {:ok, pdf} = HtmlToPdf.render("<input name='a' value='one'><input name='b' value='two'>")
    ctx = context(pdf)
    page = hd(ctx.pages)
    {id, gen} = page.ref
    [{:ref, {a, ag}} = first, {:ref, {b, bg}} = second] = refs = page.dictionary["Annots"]
    {:ok, left} = Reader.dictionary(ctx.document, first)
    {:ok, right} = Reader.dictionary(ctx.document, second)

    render = fn order, widget ->
      {:ok, updated} =
        IncrementalWriter.write(ctx, [
          {id, gen, {:value, Map.merge(page.dictionary, %{"Annots" => order, "Rotate" => 90})}},
          {a, ag, {:value, widget}},
          {b, bg, {:value, Map.put(right, "Rect", left["Rect"])}}
        ])

      updated
    end

    original = render.(refs, left)

    assert {:ok, %{changes: [%{subject: :paint_order}]}} =
             Compare.compare(original, render.(Enum.reverse(refs), left))

    assert {:ok, %{changes: [%{field: "a", action: :moved}]}} =
             Compare.compare(original, render.(refs, Map.put(left, "F", 20)))

    assert {:ok, %{complete?: false, pdf: review}} =
             Compare.compare(original, render.(refs, Map.delete(left, "AP")),
               include_pdf: true,
               pages: :changed,
               summary: false
             )

    assert {:ok, text} = Text.extract(review)
    assert text =~ "Partial comparison"
  end

  test "protected form values compare once per name with the selected widget's location" do
    html = """
    <input name="approved" type="checkbox">
    <input name="customer" value="First">
    <input type="radio" name="delivery" value="mail" checked>
    <input type="radio" name="delivery" value="pickup">
    <select name="regions" multiple>
      <option selected>North</option><option>East</option><option>West</option>
    </select>
    """

    assert {:ok, source} =
             HtmlToPdf.render(html,
               encryption: [owner_password: "owner", user_password: "reader"]
             )

    values = %{
      "approved" => true,
      "customer" => "Second",
      "delivery" => "pickup",
      "regions" => ["East", "West"]
    }

    assert {:ok, filled} = Forms.fill(source, values, password: "owner")
    left = context(source, "reader")
    right = context(filled, "reader")
    assert {:ok, changes, []} = Fields.changes(left, right, @pairs, @options)

    assert Enum.map(changes, &{&1.field, &1.original.value, &1.revised.value}) == [
             {"approved", false, true},
             {"customer", "First", "Second"},
             {"delivery", "mail", "pickup"},
             {"regions", ["North"], ["East", "West"]}
           ]

    for change <- changes do
      assert %{type: :form, action: :modified, original: %{page: 1}, revised: %{page: 1}} = change
      assert [x, y, right, bottom] = change.revised.rect
      assert x < right and y < bottom
    end

    radio = Enum.find(changes, &(&1.field == "delivery"))
    assert radio.original.rect != radio.revised.rect
    assert {:ok, [], []} = Fields.changes(left, right, @pairs, %{@options | compare_forms: false})
  end

  test "field additions, removals and properties remain distinct from an empty value" do
    assert {:ok, plain} = HtmlToPdf.render("<p>Hello</p>")
    assert {:ok, empty} = HtmlToPdf.render("<input name='customer'>")
    assert {:ok, locked} = HtmlToPdf.render("<input name='customer' readonly>")
    left = context(plain)
    right = context(empty)

    assert {:ok, [%{field: "customer", action: :added, original: nil}], []} =
             Fields.changes(left, right, @pairs, @options)

    assert {:ok, [%{field: "customer", action: :removed, revised: nil}], []} =
             Fields.changes(right, left, @pairs, @options)

    assert {:ok, [%{type: :form, action: :modified, revised: %{read_only: true}}], []} =
             Fields.changes(right, context(locked), @pairs, @options)
  end

  test "case and whitespace options affect decoded text without changing the reported values" do
    assert {:ok, pdf} = HtmlToPdf.render("<input name='a' value='Ada Lovelace'>")
    assert {:ok, revised} = Forms.fill(pdf, %{"a" => "ADALOVELACE"})
    left = context(pdf)
    right = context(revised)

    assert {:ok, [%{original: %{value: "Ada Lovelace"}, revised: %{value: "ADALOVELACE"}}], []} =
             Fields.changes(left, right, @pairs, @options)

    opts = %{@options | ignore_case: true, ignore_whitespace: true}
    assert {:ok, [%{type: :form}], []} = Fields.changes(left, right, @pairs, opts)
    assert {:ok, spaced} = Forms.fill(pdf, %{"a" => "ADA   LOVELACE"})
    assert {:ok, [], []} = Fields.changes(left, context(spaced), @pairs, opts)
  end

  test "widget movement uses page correspondence and the display point tolerance" do
    assert {:ok, pdf} = HtmlToPdf.render("<input name='a'>")
    left = context(pdf)
    assert {:ok, [%{widgets: [%{rect: [x, y, r, b]}]}]} = Forms.fields(pdf)
    [page] = left.pages
    [{:ref, {id, generation}} = widget] = page.dictionary["Annots"]
    {:ok, dictionary} = Reader.dictionary(left.document, widget)
    shifted = Map.put(dictionary, "Rect", [x + 1, y, r + 1, b])
    assert {:ok, moved} = IncrementalWriter.write(left, [{id, generation, {:value, shifted}}])
    right = context(moved)

    assert {:ok, [%{type: :layout, field: "a", action: :moved}], []} =
             Fields.changes(left, right, @pairs, @options)

    assert {:ok, [], []} =
             Fields.changes(left, right, @pairs, %{@options | position_tolerance: 1.0})

    assert {:ok, [], []} =
             Fields.changes(left, right, @pairs, %{@options | compare_layout: false})

    inserted = %{page | dictionary: Map.delete(page.dictionary, "Annots")}
    pages = [%{original: nil, revised: 1}, %{original: 1, revised: 2}]

    revision = %{
      left
      | pages: [inserted, page],
        comparison_sizes: %{2 => left.comparison_sizes[1]}
    }

    assert {:ok, [], []} = Fields.changes(left, revision, pages, @options)
  end

  test "non-widget fields retain values and unsupported forms return actionable diagnostics" do
    assert {:ok, pdf} = HtmlToPdf.render("<p>Agreement</p>")
    left = context(pdf)
    id = left.document.trailer["Size"]
    {root, generation} = left.catalog_ref
    catalog = Map.put(left.catalog, "AcroForm", %{"Fields" => [{:ref, {id, 0}}]})

    field = fn type, value ->
      dictionary = %{"T" => {:string, "sign"}, "FT" => {:name, type}, "V" => value}

      assert {:ok, updated} =
               IncrementalWriter.write(left, [
                 {id, 0, {:value, dictionary}},
                 {root, generation, {:value, catalog}}
               ])

      context(updated)
    end

    assert {:ok, [%{revised: %{value: "A", widgets: []} = revised}], []} =
             Fields.changes(left, field.("Tx", {:string, "A"}), @pairs, @options)

    assert {:ok, visible} = HtmlToPdf.render("<input name='sign' value='A'>")

    assert {:ok, [%{type: :layout, action: :moved}], []} =
             Fields.changes(field.("Tx", {:string, "A"}), context(visible), @pairs, @options)

    refute Map.has_key?(revised, :page)

    for right <- [field.("Sig", %{}), field.("Unknown", nil)] do
      assert {:error, {:unsupported_form, diagnostic}} =
               Fields.changes(left, right, @pairs, @options)

      assert %{source: "sign", reason: :unsupported_form, stage: :forms} = diagnostic
      assert diagnostic.message =~ "compare_forms"
    end

    xfa = put_in(left, [:catalog, "AcroForm"], %{"XFA" => {:string, "xfa"}})
    assert {:error, {:unsupported_form, _}} = Fields.changes(left, xfa, @pairs, @options)
    assert {:ok, [], []} = Fields.changes(left, xfa, @pairs, %{@options | compare_forms: false})
  end

  test "metadata is opt-in and compares effective PDF 2.0 fields and normalized dates" do
    assert {:ok, pdf} =
             HtmlToPdf.render("<p>Contract</p>",
               pdf_version: 2,
               metadata: [title: "First", author: "Ada"]
             )

    date = ~N[2026-10-03 11:12:13]
    assert {:ok, updated} = Info.put(pdf, title: "Second", author: nil, creation_date: date)
    left = context(pdf)
    right = context(updated)
    assert {:ok, [], []} = Fields.changes(left, right, @pairs, @options)
    opts = %{@options | ignore_metadata: false}
    assert {:ok, changes, []} = Fields.changes(left, right, @pairs, opts)

    assert [
             %{type: :metadata, field: "author", action: :removed, original: %{value: "Ada"}},
             %{field: "creation_date", action: :added, revised: %{value: ^date}},
             %{field: "title", action: :modified, revised: %{value: "Second"}}
           ] = changes
  end

  defp context(pdf, password \\ nil) do
    assert {:ok, context} = Reader.read_context(pdf, password)
    assert {:ok, pages} = Geometry.pages(context)
    Map.put(context, :comparison_sizes, Map.new(pages, &{&1.number, &1}))
  end
end
