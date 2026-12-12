defmodule NativeElixirPdfUtilities.ReleasedPdfCompatibilityTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{Forms, HtmlToPdf, Info, Merge, Outlines, Text, Transform}
  alias NativeElixirPdfUtilities.TestSupport.Paths

  test "renders HTML with the original arity and extracts its text" do
    assert {:ok, pdf} = HtmlToPdf.render("<h1>Invoice INV-2026-0042</h1><p>Example customer</p>")
    assert {:ok, 1} = Info.page_count(pdf)
    assert {:ok, "Invoice INV-2026-0042 Example customer"} = Text.extract(pdf, layout: false)
  end

  test "merges a released invoice and selects pages in the requested order" do
    invoice = released("invoice.pdf")
    packet = File.read!(Paths.fixture("pdf_transforms/assembled-multi-page.pdf"))

    assert {:ok, "Invoice INV-2026-0042 Example customer"} = Text.extract(invoice, layout: false)
    assert {:ok, merged} = Merge.merge([packet, invoice])
    assert {:ok, 5} = Info.page_count(merged)
    assert {:ok, selected} = Transform.pick_pages(merged, [4, 5, 2])

    assert {:ok, "Statement\nInvoice INV-2026-0042 Example customer\nLabel"} =
             Text.extract(selected, layout: false)
  end

  test "reads and fills fields in the released approval form" do
    source = released("approval-form.pdf")
    assert {:ok, fields} = Forms.fields(source)
    assert Enum.sort(Enum.map(fields, & &1.name)) == ["approved", "inspector", "notes"]
    assert {:ok, filled} = Forms.fill(source, %{"inspector" => "Example Inspector"})
    assert binary_part(filled, 0, byte_size(source)) == source
    assert {:ok, filled_fields} = Forms.fields(filled)

    assert %{name: "inspector", value: "Example Inspector"} =
             Enum.find(filled_fields, &(&1.name == "inspector"))
  end

  test "reads released outlines and keeps them through an incremental metadata edit" do
    source = released("bookmarked-report.pdf")

    assert {:ok,
            [
              %{
                title: "Operations report",
                children: [
                  %{title: "Production", children: [%{title: "Material usage"}]},
                  %{title: "Delivery", page: 2}
                ]
              }
            ]} = Outlines.get(source)

    assert {:ok, outlines} = Outlines.get(source)
    assert {:ok, ^source} = Info.put(source, [])
    assert {:ok, updated} = Info.put(source, title: "Released operations report")
    assert binary_part(updated, 0, byte_size(source)) == source
    assert {:ok, %{title: "Released operations report"}} = Info.get(updated)
    assert {:ok, ^outlines} = Outlines.get(updated)
  end

  defp released(name), do: File.read!(Paths.fixture("pdf_compatibility/#{name}"))
end
