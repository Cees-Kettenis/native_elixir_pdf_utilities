defmodule NativeElixirPdfUtilities.Compare.FieldsTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{Forms, HtmlToPdf, Info}
  alias NativeElixirPdfUtilities.Compare.{Fields, Geometry}
  alias NativeElixirPdfUtilities.Pdf.{IncrementalWriter, Reader}

  @options %{
    compare_forms: true,
    compare_layout: true,
    ignore_metadata: true,
    ignore_case: false,
    ignore_whitespace: false,
    position_tolerance: 0.5
  }
  @pairs [%{original: 1, revised: 1, action: :matched}]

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
    assert {:ok, changes} = Fields.changes(left, right, @pairs, @options)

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
    assert {:ok, []} = Fields.changes(left, right, @pairs, %{@options | compare_forms: false})
  end

  test "field additions, removals and properties remain distinct from an empty value" do
    assert {:ok, plain} = HtmlToPdf.render("<p>Hello</p>")
    assert {:ok, empty} = HtmlToPdf.render("<input name='customer'>")
    assert {:ok, locked} = HtmlToPdf.render("<input name='customer' readonly>")
    left = context(plain)
    right = context(empty)

    assert {:ok, [%{field: "customer", action: :added, original: nil}]} =
             Fields.changes(left, right, @pairs, @options)

    assert {:ok, [%{field: "customer", action: :removed, revised: nil}]} =
             Fields.changes(right, left, @pairs, @options)

    assert {:ok, [%{type: :form, action: :modified, revised: %{read_only: true}}]} =
             Fields.changes(right, context(locked), @pairs, @options)
  end

  test "case and whitespace options affect decoded text without changing the reported values" do
    assert {:ok, pdf} = HtmlToPdf.render("<input name='a' value='Ada Lovelace'>")
    assert {:ok, revised} = Forms.fill(pdf, %{"a" => "ADALOVELACE"})
    left = context(pdf)
    right = context(revised)

    assert {:ok, [%{original: %{value: "Ada Lovelace"}, revised: %{value: "ADALOVELACE"}}]} =
             Fields.changes(left, right, @pairs, @options)

    opts = %{@options | ignore_case: true, ignore_whitespace: true}
    assert {:ok, [%{type: :form}]} = Fields.changes(left, right, @pairs, opts)
    assert {:ok, spaced} = Forms.fill(pdf, %{"a" => "ADA   LOVELACE"})
    assert {:ok, []} = Fields.changes(left, context(spaced), @pairs, opts)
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

    assert {:ok, [%{type: :layout, field: "a", action: :moved}]} =
             Fields.changes(left, right, @pairs, @options)

    assert {:ok, []} =
             Fields.changes(left, right, @pairs, %{@options | position_tolerance: 1.0})

    assert {:ok, []} =
             Fields.changes(left, right, @pairs, %{@options | compare_layout: false})

    inserted = %{page | dictionary: Map.delete(page.dictionary, "Annots")}
    pages = [%{original: nil, revised: 1}, %{original: 1, revised: 2}]

    revision = %{
      left
      | pages: [inserted, page],
        comparison_sizes: %{2 => left.comparison_sizes[1]}
    }

    assert {:ok, []} = Fields.changes(left, revision, pages, @options)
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

    assert {:ok, [%{revised: %{value: "A", widgets: []} = revised}]} =
             Fields.changes(left, field.("Tx", {:string, "A"}), @pairs, @options)

    refute Map.has_key?(revised, :page)

    for right <- [field.("Sig", %{}), field.("Unknown", nil)] do
      assert {:error, {:unsupported_form, diagnostic}} =
               Fields.changes(left, right, @pairs, @options)

      assert %{source: "sign", reason: :unsupported_form, stage: :forms} = diagnostic
      assert diagnostic.message =~ "compare_forms"
    end

    xfa = put_in(left, [:catalog, "AcroForm"], %{"XFA" => {:string, "xfa"}})
    assert {:error, {:unsupported_form, _}} = Fields.changes(left, xfa, @pairs, @options)
    assert {:ok, []} = Fields.changes(left, xfa, @pairs, %{@options | compare_forms: false})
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
    assert {:ok, []} = Fields.changes(left, right, @pairs, @options)
    opts = %{@options | ignore_metadata: false}
    assert {:ok, changes} = Fields.changes(left, right, @pairs, opts)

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
