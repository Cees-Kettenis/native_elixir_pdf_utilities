defmodule NativeElixirPdfUtilities.OutlinesTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.HtmlToPdf
  alias NativeElixirPdfUtilities.HtmlToPdf.HtmlParser
  alias NativeElixirPdfUtilities.HtmlToPdf.Layout
  alias NativeElixirPdfUtilities.HtmlToPdf.PdfWriter
  alias NativeElixirPdfUtilities.HtmlToPdf.Style
  alias NativeElixirPdfUtilities.Merge
  alias NativeElixirPdfUtilities.Outlines
  alias NativeElixirPdfUtilities.Pdf.OutlineBuilder
  alias NativeElixirPdfUtilities.Pdf.OutlineDetector
  alias NativeElixirPdfUtilities.Pdf.OutlineWriter
  alias NativeElixirPdfUtilities.Pdf.AssemblyWriter
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.Split
  alias NativeElixirPdfUtilities.Transform
  alias NativeElixirPdfUtilities.Validators.OutlineValidator
  alias NativeElixirPdfUtilities.Validators.WriterValidator

  test "creates semantic outlines from HTML headings" do
    html = """
    <h1>Quarterly Report</h1>
    <h2>Revenue</h2>
    <h3>Malaysia</h3>
    <h2 style="display: none">Hidden</h2>
    <h2>Expenses</h2>
    <p>Ordinary body copy.</p>
    """

    assert {:ok, pdf} = HtmlToPdf.render(html, outlines: :headings)
    assert {:ok, [report]} = Outlines.get(pdf)
    assert report.title == "Quarterly Report"
    assert Enum.map(report.children, & &1.title) == ["Revenue", "Expenses"]
    assert hd(report.children).children |> hd() |> Map.fetch!(:title) == "Malaysia"
    assert match?({:fit_h, _top}, report.view)

    assert {:ok, explicit} = HtmlToPdf.render("<p>Body</p>", outlines: [{"Start", 1}])
    assert {:ok, [%{title: "Start"}]} = Outlines.get(explicit)

    assert {:ok, none} = HtmlToPdf.render("<h1>Ignored</h1>", outlines: false)
    assert {:ok, []} = Outlines.get(none)
  end

  for {kind, bookmark_rules, options} <- [
        {"semantic headings", "", [outlines: :headings]},
        {"CSS bookmarks", "h1{bookmark-level:1} h2{bookmark-level:2}", []}
      ] do
    @bookmark_rules bookmark_rules
    @render_options options
    test "#{kind} retain their page and reading position after print rotation" do
      render = fn rules ->
        html = """
        <style>@page{size:220pt 280pt;margin:20pt}#{rules}#{@bookmark_rules}
        body,h1,h2{margin:0} .next{break-before:page}</style>
        <h1>Alpha</h1><h2>Beta</h2><h2 hidden>Hidden</h2><h2 class=next>Gamma</h2>
        """

        assert {:ok, pdf} = HtmlToPdf.render(html, @render_options)
        assert {:ok, [root]} = Outlines.get(pdf)
        assert %{title: "Alpha", page: 1, children: [first, second]} = root
        assert %{title: "Beta", page: 1, children: []} = first
        assert %{title: "Gamma", page: 2, children: []} = second
        Enum.map([root, first, second], & &1.view)
      end

      assert [{:fit_h, alpha}, {:fit_h, beta}, {:fit_h, gamma}] = render.("")
      assert alpha > beta

      assert [{:fit_v, l1}, {:fit_v, l2}, {:fit_v, l3}] =
               render.("@page{page-orientation:rotate-left}")

      for {x, y} <- [{l1, alpha}, {l2, beta}, {l3, gamma}], do: assert_in_delta(x, 280 - y, 0.001)

      assert [{:fit_v, ^alpha}, {:fit_v, ^beta}, {:fit_v, ^gamma}] =
               render.("@page{page-orientation:rotate-right}")

      assert [{:fit_v, ^l1}, {:fit_v, ^l2}, {:fit_h, ^gamma}] =
               render.("@page:first{page-orientation:rotate-left}")
    end
  end

  test "explicit outlines retain their requested destination on a CSS-rotated page" do
    html = "<style>@page{page-orientation:rotate-right}h1{bookmark-level:1}</style><h1>CSS</h1>"

    assert {:ok, pdf} =
             HtmlToPdf.render(html, outlines: [%{title: "Manual", page: 1, view: {:fit_h, 42}}])

    assert {:ok, [%{title: "Manual", view: {:fit_h, 42}}]} = Outlines.get(pdf)
  end

  test "headings in an embedded document stay out of the parent bookmark tree" do
    html = "<h1>Parent</h1><iframe srcdoc='<h2>Child</h2>'></iframe>"
    assert {:ok, pdf} = HtmlToPdf.render(html, outlines: :headings)
    assert {:ok, [%{title: "Parent", children: []}]} = Outlines.get(pdf)
  end

  test "heading bookmarks follow text visibility across descendants and page breaks" do
    html = """
    <h1>Alpha<span style="visibility:hidden">Secret</span> <em>Beta</em></h1>
    <h2 style="visibility:hidden">Omit</h2>
    <h2 style="visibility:collapse">Collapsed</h2>
    <h2 style="visibility:force-hidden"><span style="visibility:visible">Forced</span></h2>
    <h2 style="break-before:page;visibility:hidden">Hidden <span style="visibility:visible">Public <b>section</b></span></h2>
    <h3>Details</h3>
    """

    assert {:ok, pdf} = HtmlToPdf.render(html, outlines: :headings)

    assert {:ok,
            [
              %{
                title: "Alpha Beta",
                page: 1,
                children: [
                  %{title: "Public section", page: 2, children: [%{title: "Details", page: 2}]}
                ]
              }
            ]} = Outlines.get(pdf)

    assert {:ok, text} = NativeElixirPdfUtilities.Text.extract(pdf)
    assert String.split(text) == ~w(Alpha Beta Public section Details)
  end

  test "boxless headings anchor their outline to visible text after pagination" do
    html = """
    <p>Cover</p><h1 style="display:contents"><span style="visibility:hidden">Secret</span>
    <span style="display:block;break-before:page">Chapter <em>one</em></span></h1>
    <h2>Details</h2><h1 style="display:contents"><span hidden>Omit</span></h1>
    <h1 style="display:contents">Chapter<br><em>one</em></h1>
    """

    assert {:ok, pdf} = HtmlToPdf.render(html, outlines: :headings)

    assert {:ok,
            [
              %{title: "Chapter one", page: 2, children: [%{title: "Details", page: 2}]},
              %{title: "Chapter one", page: 2, children: []}
            ]} = Outlines.get(pdf)

    assert {:ok, text} = NativeElixirPdfUtilities.Text.extract(pdf)

    assert Enum.map(String.split(text, "\f"), &String.split/1) ==
             [~w(Cover), ~w(Chapter one Details Chapter one)]
  end

  test "preserves heading line breaks in semantic outline titles" do
    html = "<h1>Quarterly <span>sales</span><br><strong>Regional</strong> <em>report</em></h1>"

    assert {:ok, pdf} = HtmlToPdf.render(html, outlines: :headings)
    assert {:ok, [%{title: "Quarterly sales Regional report", page: 1}]} = Outlines.get(pdf)
  end

  test "creates semantic outlines for headings inside flex and grid containers" do
    html = """
    <div style="display: flex; flex-direction: column">
      <h2 style="order: 2">Flex section</h2>
      <h1 style="order: 1">Flex report</h1>
    </div>
    <div style="display: grid; grid-template-columns: 1fr">
      <h1>Grid report</h1>
      <h2>Grid section</h2>
    </div>
    """

    assert {:ok, pdf} = HtmlToPdf.render(html, outlines: :headings)
    assert {:ok, [flex_report, grid_report]} = Outlines.get(pdf)

    assert flex_report.title == "Flex report"
    assert Enum.map(flex_report.children, & &1.title) == ["Flex section"]
    assert grid_report.title == "Grid report"
    assert Enum.map(grid_report.children, & &1.title) == ["Grid section"]
  end

  test "keeps semantic outlines for headings with forced page breaks" do
    for break_style <- ["break-before: page", "page-break-before: always"] do
      html = """
      <h1>First</h1>
      <p>Body</p>
      <h1 style="#{break_style}">Second</h1>
      <p>Tail</p>
      """

      assert {:ok, pdf} = HtmlToPdf.render(html, outlines: :headings)
      assert {:ok, outlines} = Outlines.get(pdf)
      assert Enum.map(outlines, &{&1.title, &1.page}) == [{"First", 1}, {"Second", 2}]
    end
  end

  test "creates one semantic outline for a heading in a repeated table header" do
    rows =
      Enum.map_join(1..80, "", fn row ->
        "<tr><td>Row #{row}</td></tr>"
      end)

    html =
      "<table><thead><tr><th><h1>Repeated Heading</h1></th></tr></thead>" <>
        "<tbody>#{rows}</tbody></table>"

    assert {:ok, pdf} = HtmlToPdf.render(html, outlines: :headings)
    assert {:ok, document} = Reader.read(pdf)
    assert length(document.pages) == 2

    assert {:ok, [%{title: "Repeated Heading", page: 1}]} = Outlines.get(pdf)
  end

  test "detects visual headings and automatic writes the proposal" do
    assert {:ok, pdf} =
             HtmlToPdf.render("""
             <h1>Detected Report</h1>
             <p>Enough ordinary body text to establish the common body size.</p>
             <h2>Detected Section</h2>
             <p>More ordinary body text follows this section heading.</p>
             """)

    assert {:ok, [detected]} = Outlines.detect(pdf)
    assert detected.title == "Detected Report"
    assert hd(detected.children).title == "Detected Section"

    assert {:ok, automatic} = Outlines.automatic(pdf)
    assert Outlines.get(automatic) == {:ok, [detected]}

    assert {:ok, existing} = Outlines.put(pdf, [{"Existing", 1}])
    assert {:ok, [%{title: "Existing"}]} = Outlines.detect(existing)

    assert {:ok, plain} = HtmlToPdf.render("<p>Only ordinary text exists here.</p>")

    assert {:error,
            {:no_outline_source,
             %{stage: :outline_detection, operation: :detect_outlines, module: Outlines}}} =
             Outlines.detect(plain)
  end

  test "preserves and remaps outlines through merge, transform, and split" do
    assert {:ok, first} = HtmlToPdf.render("<h1>First</h1>", outlines: :headings)
    assert {:ok, second} = HtmlToPdf.render("<h1>Second</h1>", outlines: :headings)
    assert {:ok, merged} = Merge.merge([first, second])

    assert {:ok, merged_items} = Outlines.get(merged)
    assert Enum.map(merged_items, &{&1.title, &1.page}) == [{"First", 1}, {"Second", 2}]

    assert {:ok, picked} = Transform.pick_pages(merged, [2])
    assert {:ok, [%{title: "Second", page: 1}]} = Outlines.get(picked)

    assert {:ok, [first_page, second_page]} = Split.by_page(merged)
    assert {:ok, [%{title: "First", page: 1}]} = Outlines.get(first_page)
    assert {:ok, [%{title: "Second", page: 1}]} = Outlines.get(second_page)
  end

  test "covers detector, HTML option, writer, and assembly edge cases" do
    page = %{
      size: {200.0, 100.0},
      boxes: [
        text_box("A long body line establishes the ordinary body size", 10, 10, 10),
        text_box("Big", 10, 70, 20),
        text_box("Title", 70, 70, 20)
      ]
    }

    assert {:ok, visual_pdf} = PdfWriter.render([page])
    assert {:ok, [%{title: "Big Title"}]} = OutlineDetector.detect(visual_pdf)

    assert {:ok, empty_pdf} = PdfWriter.render([%{size: {100.0, 100.0}, boxes: []}])
    assert {:error, {:no_outline_source, _diagnostic}} = OutlineDetector.detect(empty_pdf)

    headings =
      OutlineDetector.from_paginated_headings([
        %{
          size: {100.0, 100.0},
          boxes: [
            %{y: 10.0, height: 5.0, outline_anchor: %{title: "Height", level: 1}},
            %{y: 20.0, line_height: 6.0, outline_anchor: %{title: "Line", level: 1}},
            %{y: 30.0, outline_anchor: %{title: "Y", level: 1}},
            %{outline_anchor: %{title: "Default", level: 1}}
          ]
        }
      ])

    assert Enum.map(headings, & &1.view) == [
             {:fit_h, 15.0},
             {:fit_h, 26.0},
             {:fit_h, 30.0},
             {:fit_h, 0.0}
           ]

    assert {:error, {:invalid_options, %{stage: :options}}} =
             HtmlToPdf.render("<p>Body</p>", outlines: :invalid)

    assert {:error, {:invalid_outlines, _diagnostic}} =
             WriterValidator.prepare([%{size: {10, 10}, boxes: []}], outlines: :invalid)

    assert {:ok, %{outlines: []}} =
             WriterValidator.prepare([%{size: {10, 10}, boxes: []}], outlines: false)

    assert {:ok, empty_assembly} =
             AssemblyWriter.write([], %{version: "1.7", id: nil, output_intents: nil})

    assert String.starts_with?(empty_assembly, "%PDF-")

    assert {:ok, dom} = HtmlParser.parse("<h1>Title</h1>")
    assert {:ok, styled} = Style.compute(dom)
    [heading] = styled.children

    hidden_heading = put_in(heading, [:style, :display], :none)
    assert {:ok, %{boxes: []}} = Layout.layout(%{styled | children: [hidden_heading]})

    ignored_child = %{type: :element, style: %{display: :none}}
    heading = Map.update!(heading, :children, &(&1 ++ [ignored_child]))
    assert {:ok, %{boxes: [_first | _rest]}} = Layout.layout(%{styled | children: [heading]})
  end

  test "outline writer reports invalid prepared object and trailer values" do
    base = %{
      catalog: %{},
      catalog_ref: {1, 0},
      pages: [],
      document: %{
        binary: "%PDF-1.7",
        xref_revisions: 1,
        trailer: %{"Size" => 2, "Root" => {:ref, {1, 0}}, "Info" => {:ref, {2, 0}}},
        xref_offset: 0
      }
    }

    assert {:ok, increment} = OutlineWriter.write(base, [])
    assert increment =~ "/Info 2 0 R"

    assert {:error, {:invalid_pdf_input, %{stage: :incremental_write}}} =
             OutlineWriter.write(%{base | catalog: %{"Invalid" => :atom}}, [])

    invalid_trailer = put_in(base, [:document, :trailer, "Root"], :atom)

    assert {:error, {:invalid_pdf_input, %{stage: :incremental_write}}} =
             OutlineWriter.write(invalid_trailer, [])

    for identifier <- [[:malformed], [{:string, "one"}, {:name, "two"}]] do
      invalid_identifier = put_in(base, [:document, :trailer, "ID"], identifier)

      assert {:error, {:invalid_pdf_input, %{stage: :incremental_write}}} =
               OutlineWriter.write(invalid_identifier, [])
    end
  end

  test "wide outline trees retain ordered sibling links with linear work" do
    build = fn count ->
      items =
        for index <- 1..count do
          %{title: "Item #{index}", page: index, view: :fit, open: true, children: []}
        end

      :erlang.garbage_collect()
      {:reductions, before_work} = Process.info(self(), :reductions)
      built = OutlineBuilder.build(items, fn page -> {page + 10_000, 0} end, 1)
      {:reductions, after_work} = Process.info(self(), :reductions)
      {built, after_work - before_work}
    end

    build.(10)
    {small, small_work} = build.(2_000)
    {large, large_work} = build.(4_000)
    assert large_work < small_work * 2.7

    for {built, count} <- [{small, 2_000}, {large, 4_000}] do
      assert built.next_id == count + 2
      [{1, 0, root} | objects] = built.objects
      assert root["Count"] == count
      assert root["First"] == {:ref, {2, 0}}
      assert root["Last"] == {:ref, {count + 1, 0}}

      for {{id, 0, dictionary}, index} <- Enum.with_index(objects, 1) do
        assert id == index + 1
        assert dictionary["Parent"] == {:ref, {1, 0}}
        assert dictionary["Dest"] == [{:ref, {index + 10_000, 0}}, {:name, "Fit"}]
        assert dictionary["Prev"] == if(index == 1, do: nil, else: {:ref, {id - 1, 0}})
        assert dictionary["Next"] == if(index == count, do: nil, else: {:ref, {id + 1, 0}})
      end
    end
  end

  test "internal outline components reject malformed prepared data" do
    assert {:error, {:invalid_pdf_input, %{stage: :incremental_write}}} =
             OutlineWriter.write(%{}, [])

    assert OutlineBuilder.build([], fn _page -> {1, 0} end, 4) == %{
             root_ref: nil,
             objects: [],
             next_id: 4
           }

    assert OutlineDetector.from_paginated_headings([
             %{size: {100.0, 100.0}, boxes: [%{y: 20.0}]}
           ]) == []

    assert {:error, {:invalid_outlines, _diagnostic}} = OutlineValidator.normalize([], :bad)
  end

  defp text_box(text, x, y, font_size) do
    %{
      type: :text,
      text: text,
      x: x,
      y: y,
      font: "Helvetica",
      font_face: %{type: :built_in, family: "Helvetica", pdf_name: "Helvetica"},
      font_size: font_size,
      color: {0, 0, 0}
    }
  end
end

defmodule NativeElixirPdfUtilities.OutlinesGlobalStateTest do
  use ExUnit.Case, async: false

  alias NativeElixirPdfUtilities.HtmlToPdf
  alias NativeElixirPdfUtilities.Limits
  alias NativeElixirPdfUtilities.Merge
  alias NativeElixirPdfUtilities.Outlines
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.Validators.MergeValidator
  alias NativeElixirPdfUtilities.Validators.OutlineValidator

  setup do
    original_limits = Limits.effective()
    on_exit(fn -> Limits.install(original_limits) end)
    :ok
  end

  test "outline detection and writing share one admitted input document" do
    assert {:ok, pdf} = HtmlToPdf.render("<h1>Chapter</h1><p>Body text for this chapter</p>")
    assert {:ok, [%{title: "Chapter"}] = expected} = Outlines.detect(pdf)
    assert {:ok, updated} = Outlines.put(pdf, expected)
    limits = Limits.effective()
    Limits.install(%{limits | max_input_bytes: byte_size(pdf) - 1})
    assert {:error, {:resource_limit_exceeded, _}} = Outlines.detect(pdf)
    Limits.install(%{limits | max_input_bytes: byte_size(pdf)})
    assert {:ok, ^expected} = Outlines.detect(pdf)
    Limits.install(%{limits | max_input_bytes: byte_size(updated)})
    assert {:ok, ^updated} = Outlines.automatic(pdf)
    assert {:ok, ^expected} = Outlines.detect(updated)
  end

  test "puts, gets, replaces, and removes nested outlines" do
    pdf = two_page_pdf()

    items = [
      %{
        title: "Résumé",
        page: 1,
        view: {:xyz, nil, 90, nil},
        open: false,
        children: [
          {"Fit", 1},
          %{title: "Horizontal", page: 2, view: {:fit_h, nil}},
          %{title: "Vertical", page: 2, view: {:fit_v, 12}},
          %{title: "Bounded H", page: 1, view: {:fit_bh, 80}},
          %{title: "Bounded V", page: 1, view: {:fit_bv, nil}},
          %{title: "Rectangle", page: 2, view: {:fit_r, 0, 0, 50, 80}},
          %{title: "Bounding box", page: 2, view: :fit_b}
        ]
      },
      %{title: "Group only", page: nil, children: []}
    ]

    assert {:ok, updated} = Outlines.put(pdf, items)
    assert {:ok, [root, group]} = Outlines.get(updated)
    assert root.title == "Résumé"
    assert root.open == false

    assert Enum.map(root.children, & &1.view) == [
             :fit,
             {:fit_h, nil},
             {:fit_v, 12},
             {:fit_bh, 80},
             {:fit_bv, nil},
             {:fit_r, 0, 0, 50, 80},
             :fit_b
           ]

    assert group.page == nil
    assert updated =~ "/Outlines"

    assert {:ok, replaced} = Outlines.put(updated, [{"Only", 2}])
    assert {:ok, [%{title: "Only", page: 2}]} = Outlines.get(replaced)

    assert {:ok, removed} = Outlines.put(replaced, [])
    assert {:ok, []} = Outlines.get(removed)
  end

  test "normalizes a closed leaf to its only representable open state" do
    leaf = %{title: "Leaf", page: 1, open: false, children: []}

    assert {:ok, [%{open: true}]} = OutlineValidator.normalize([leaf], 1)
    assert {:ok, updated} = Outlines.put(two_page_pdf(), [leaf])
    assert {:ok, [%{title: "Leaf", open: true, children: []}]} = Outlines.get(updated)
  end

  test "round trips outlines at the configured maximum depth" do
    pdf = two_page_pdf()
    original = Limits.effective()

    for max_depth <- [1, original.max_depth] do
      Limits.install(%{original | max_depth: max_depth})

      items =
        Enum.reduce(max_depth..1//-1, [], fn depth, children ->
          [%{title: "Level #{depth}", page: 1, children: children}]
        end)

      assert {:ok, expected} = OutlineValidator.normalize(items, 2)
      Limits.install(original)
      assert {:ok, updated} = Outlines.put(pdf, items)
      assert {:ok, ^expected} = Outlines.get(updated)
    end
  end

  test "preserves the permanent trailer identifier and updates its revision identifier" do
    first = "00112233445566778899AABBCCDDEEFF"
    second = "FFEEDDCCBBAA99887766554433221100"

    original =
      pdf(
        [
          {1, "<< /Type /Catalog /Pages 2 0 R >>"},
          {2, "<< /Type /Pages /Kids [3 0 R] /Count 1 >>"},
          {3, "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 100 100] >>"}
        ],
        "/ID [<#{first}> <#{second}>]"
      )

    assert {:ok, updated} = Outlines.put(original, [{"One", 1}])
    assert {:ok, document} = Reader.read(updated)

    assert [{:hex, decoded_first}, {:hex, decoded_second}] = document.trailer["ID"]
    assert Base.encode16(decoded_first) == first
    refute Base.encode16(decoded_second) == second
    assert byte_size(decoded_second) == 16
  end

  test "rejects a detected proposal that exceeds the configured outline limit" do
    assert {:ok, pdf} =
             HtmlToPdf.render("""
             <h1>First detected heading</h1>
             <p>Enough ordinary body text to establish the common body size.</p>
             <h1>Second detected heading</h1>
             <p>More ordinary body text follows this heading.</p>
             """)

    Limits.install(%{Limits.effective() | max_entries: 1})

    assert {:error,
            {:resource_limit_exceeded,
             %{stage: :limits, operation: :detect_outlines, module: Outlines}}} =
             Outlines.detect(pdf)

    assert {:error,
            {:resource_limit_exceeded,
             %{stage: :limits, operation: :automatic_outlines, module: Outlines}}} =
             Outlines.automatic(pdf)
  end

  test "nested outline preparation shares the item count and depth ceilings" do
    original = Limits.effective()
    Limits.install(%{original | max_entries: 2})
    input = [{"Parent", 1, [{"Child", 1}]}, {"Sibling", 1}]
    assert {:error, {:resource_limit_exceeded, diagnostic}} = OutlineValidator.normalize(input, 1)
    assert diagnostic.stage == :limits and diagnostic.message =~ "outline item count"
    Limits.install(%{original | max_depth: 1})

    assert {:error, {:resource_limit_exceeded, diagnostic}} =
             OutlineValidator.normalize(Enum.take(input, 1), 1)

    assert diagnostic.stage == :limits and diagnostic.message =~ "nesting depth"
  end

  test "decoded outline titles share the reader allowance with xref streams and siblings" do
    alias NativeElixirPdfUtilities.TestSupport.Paths

    titles = ["A", "😀"]
    items = Enum.map(titles, &{&1, 1})
    original = Limits.effective()

    # The stream fixture has seven 7-byte xref entries. The classic table
    # consumes no decoded stream bytes. The titles consume five UTF-8 bytes.
    for {fixture, index_bytes} <- [{"classic-xref.pdf", 0}, {"xref-stream.pdf", 49}] do
      Limits.install(original)
      source = File.read!(Paths.fixture("pdf_reader/#{fixture}"))
      assert {:ok, pdf} = Outlines.put(source, items)
      assert {:ok, merged} = Merge.merge([pdf])
      assert {:ok, merged_items} = Outlines.get(merged)
      assert Enum.map(merged_items, & &1.title) == titles

      Limits.install(%{original | max_decoded_bytes: index_bytes + 4})

      assert {:error, {:resource_limit_exceeded, diagnostic}} = Outlines.get(pdf)
      assert diagnostic.stage == :limits and diagnostic.operation == :get_outlines
      assert diagnostic.module == Outlines

      assert diagnostic.message =~ "max_decoded_bytes"

      Limits.install(%{original | max_decoded_bytes: index_bytes + 5})
      assert {:ok, bookmarks} = Outlines.get(pdf)
      assert Enum.map(bookmarks, & &1.title) == titles
    end
  end

  test "merged outlines share item and decoded-title allowances" do
    pdfs =
      Enum.map(["aa", "bb", "cc"], fn title ->
        assert {:ok, pdf} = HtmlToPdf.render("<p>#{title}</p>", outlines: [{title, 1}])
        pdf
      end)

    assert {:ok, combined} = Merge.merge(pdfs)
    assert {:ok, items} = Outlines.get(combined)
    assert Enum.map(items, & &1.title) == ["aa", "bb", "cc"]

    prepared =
      Enum.map(pdfs, fn pdf ->
        assert {:ok, context} = Reader.read_validated(pdf)
        assert {:ok, input} = MergeValidator.prepare(context)
        input
      end)

    original = Limits.effective()
    Limits.install(%{original | max_entries: 2})
    assert {:ok, _} = OutlineValidator.normalize(Enum.take(items, 2), 3)
    assert {:error, {:resource_limit_exceeded, diagnostic}} = OutlineValidator.normalize(items, 3)
    assert diagnostic.message =~ "outline item count"
    assert {:error, {:resource_limit_exceeded, diagnostic}} = Merge.merge(pdfs)
    assert diagnostic.operation == :merge and diagnostic.module == Merge
    assert diagnostic.message =~ "merge input count"
    Limits.install(%{original | max_decoded_bytes: 4})
    assert {:ok, _} = OutlineValidator.normalize(Enum.take(items, 2), 3)
    assert {:error, {:resource_limit_exceeded, diagnostic}} = OutlineValidator.normalize(items, 3)
    assert diagnostic.message =~ "aggregate outline title bytes"

    assert {:error, {:resource_limit_exceeded, diagnostic}} =
             MergeValidator.prepare_remapping(prepared, 3)

    assert diagnostic.operation == :merge and diagnostic.module == MergeValidator
    assert diagnostic.message =~ "aggregate outline title bytes"

    assert {:error, {:resource_limit_exceeded, diagnostic}} = Merge.merge(pdfs)
    assert diagnostic.operation == :merge and diagnostic.module == Merge
  end

  test "resolves legacy and name-tree destinations" do
    pdf =
      pdf([
        {1,
         "<< /Type /Catalog /Pages 2 0 R /Outlines 5 0 R /Dests << /legacy [3 0 R /Fit] >> /Names 10 0 R >>"},
        {2, "<< /Type /Pages /Kids [3 0 R 4 0 R] /Count 2 >>"},
        {3, "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 100 100] >>"},
        {4, "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 100 100] >>"},
        {5, "<< /Type /Outlines /First 6 0 R /Last 7 0 R /Count 2 >>"},
        {6, "<< /Title (Legacy) /Parent 5 0 R /Next 7 0 R /Dest /legacy >>"},
        {7, "<< /Title (Modern) /Parent 5 0 R /Prev 6 0 R /Dest (modern) >>"},
        {8, "null"},
        {9, "null"},
        {10, "<< /Dests 11 0 R >>"},
        {11, "<< /Names [(modern) [4 0 R /FitH 90]] >>"}
      ])

    assert {:ok, [legacy, modern]} = Outlines.get(pdf)
    assert {legacy.page, legacy.view} == {1, :fit}
    assert {modern.page, modern.view} == {2, {:fit_h, 90}}
  end

  test "validates exact input, source structures, and limits" do
    pdf = two_page_pdf()

    for invalid <- [
          :invalid,
          [:invalid],
          [%{title: "", page: 1}],
          [%{title: "Valid", page: 3}],
          [%{title: "Valid", page: 1, view: :unknown}],
          [%{title: "Valid", page: 1, open: :yes}],
          [%{title: "Valid", page: 1, children: :invalid}],
          [%{title: "Valid", page: 1, unknown: true}]
        ] do
      assert {:error, {:invalid_outlines, %{stage: :outlines}}} = Outlines.put(pdf, invalid)
    end

    assert {:error, {:invalid_pdf_input, %{operation: :get_outlines}}} = Outlines.get("bad")
    assert {:error, {:invalid_pdf_input, %{operation: :put_outlines}}} = Outlines.put("bad", [])

    assert {:error, {:invalid_pdf_input, %{operation: :automatic_outlines}}} =
             Outlines.automatic("bad")

    original = Limits.effective()
    Limits.install(%{original | max_entries: 1})

    assert {:error, {:resource_limit_exceeded, %{stage: :limits}}} =
             Outlines.put(pdf, [{"One", 1}, {"Two", 2}])

    Limits.install(%{original | max_decoded_bytes: 3})

    assert {:error, {:resource_limit_exceeded, %{stage: :limits}}} =
             Outlines.put(pdf, [{"Long", 1}])

    Limits.install(%{
      original
      | max_decoded_bytes: 3
    })

    assert {:error, {:resource_limit_exceeded, %{stage: :limits}}} =
             Outlines.put(pdf, [{"ab", 1, [{"cd", 1}]}])

    Limits.install(%{original | max_depth: 1})

    assert {:error, {:resource_limit_exceeded, %{stage: :limits}}} =
             Outlines.put(pdf, [{"Parent", 1, [{"Child", 1}]}])

    Limits.install(original)

    assert {:ok, [%{children: [%{title: "Child"}]}]} =
             OutlineValidator.normalize([{"Parent", 1, [{"Child", 1}]}], 1)
  end

  test "rejects malformed outline roots, links, titles, and destinations" do
    invalid_sources = [
      %{catalog: "<< /Type /Catalog /Pages 2 0 R /Outlines 42 >>"},
      %{root: "<< /Type /Bad /First 6 0 R /Last 6 0 R >>"},
      %{root: "<< /Type /Outlines /First 6 0 R >>"},
      %{root: "<< /Type /Outlines /First 42 /Last 42 >>"},
      %{root: "<< /Type /Outlines /First 6 0 R /Last 7 0 R >>"},
      %{item: "<< /Title (One) /Parent 5 0 R /Next 6 0 R /Dest [3 0 R /Fit] >>"},
      %{item: "<< /Title (One) /Parent 2 0 R /Dest [3 0 R /Fit] >>"},
      %{item: "<< /Title (One) /Parent 5 0 R /Prev 4 0 R /Dest [3 0 R /Fit] >>"},
      %{item: "<< /Title (One) /Parent 5 0 R /Count (bad) /Dest [3 0 R /Fit] >>"},
      %{item: "<< /Title (One) /Parent 5 0 R /First 7 0 R /Dest [3 0 R /Fit] >>"},
      %{item: "<< /Title (One) /Parent 5 0 R /Next 42 /Dest [3 0 R /Fit] >>"},
      %{item: "<< /Title 42 /Parent 5 0 R /Dest [3 0 R /Fit] >>"},
      %{item: "<< /Title (One) /Parent 5 0 R /Dest [3 0 R /Bad] >>"},
      %{item: "<< /Title (One) /Parent 5 0 R /Dest [3 0 R /FitH /bad] >>"},
      %{item: "<< /Title (One) /Parent 5 0 R /Dest [99 0 R /Fit] >>"},
      %{item: "<< /Title (One) /Parent 5 0 R /Dest 42 >>"},
      %{item: "<< /Title (One) /Parent 5 0 R /A 42 >>"},
      %{catalog: "<< /Type /Catalog /Pages 2 0 R /Outlines 5 0 R /Dests 42 >>"}
    ]

    for options <- invalid_sources do
      assert {:error, {:invalid_pdf_input, %{stage: :outlines}}} =
               options |> outlined_pdf() |> Outlines.get()
    end

    assert {:error, {:invalid_pdf_input, %{stage: :outlines}}} = OutlineValidator.extract(%{})
  end

  test "reads supported actions and destination name-tree shapes" do
    action_pdf =
      outlined_pdf(%{
        root: "<< /Type /Outlines /First 6 0 R /Last 8 0 R /Count 3 >>",
        item: "<< /Title (GoTo) /Parent 5 0 R /Next 7 0 R /A << /S /GoTo /D [3 0 R /Fit] >> >>",
        extras: [
          {7,
           "<< /Title (External) /Parent 5 0 R /Prev 6 0 R /Next 8 0 R /A << /S /URI /URI (https://example.com) >> >>"},
          {8, "<< /Title (Missing) /Parent 5 0 R /Prev 7 0 R /Dest /unknown >>"}
        ]
      })

    assert {:ok, [goto, external, missing]} = Outlines.get(action_pdf)
    assert {goto.page, goto.view} == {1, :fit}
    assert external.page == nil
    assert missing.page == nil

    direct_tree =
      outlined_pdf(%{
        catalog:
          "<< /Type /Catalog /Pages 2 0 R /Outlines 5 0 R /Names << /Dests << /Names [(named) << /D [3 0 R /FitB] >>] >> >> >>",
        item: "<< /Title (Named) /Parent 5 0 R /Dest (named) >>"
      })

    assert {:ok, [%{page: 1, view: :fit_b}]} = Outlines.get(direct_tree)

    indirect_tree =
      outlined_pdf(%{
        catalog: "<< /Type /Catalog /Pages 2 0 R /Outlines 5 0 R /Names << /Dests 10 0 R >> >>",
        item: "<< /Title (Named) /Parent 5 0 R /Dest (named) >>",
        extras: [
          {10, "<< /Kids [11 0 R] >>"},
          {11, "<< /Names [(named) [3 0 R /Fit]] >>"}
        ]
      })

    assert {:ok, [%{page: 1, view: :fit}]} = Outlines.get(indirect_tree)

    empty_tree =
      outlined_pdf(%{
        catalog: "<< /Type /Catalog /Pages 2 0 R /Outlines 5 0 R /Names << >> >>"
      })

    assert {:ok, [%{title: "One"}]} = Outlines.get(empty_tree)
  end

  test "rejects malformed destination name trees" do
    invalid_trees = [
      %{names: "42"},
      %{names: "<< /Dests 10 0 R >>", extra: {10, "<< /Kids [10 0 R] >>"}},
      %{names: "<< /Dests 10 0 R >>", extra: {10, "<< /Names 42 >>"}},
      %{names: "<< /Dests 10 0 R >>", extra: {10, "<< /Names [(odd)] >>"}},
      %{names: "<< /Dests 10 0 R >>", extra: {10, "<< /Names [42 [3 0 R /Fit]] >>"}},
      %{names: "<< /Dests 10 0 R >>", extra: {10, "<< /Kids 42 >>"}},
      %{names: "<< /Dests 10 0 R >>", extra: {10, "<< /Kids [42] >>"}},
      %{
        names: "<< /Dests 10 0 R >>",
        extra: {10, "<< /Names [(named) 99 0 R] >>"},
        destination: "(named)"
      }
    ]

    for %{names: names} = tree <- invalid_trees do
      destination = Map.get(tree, :destination, "[3 0 R /Fit]")

      pdf =
        outlined_pdf(%{
          catalog: "<< /Type /Catalog /Pages 2 0 R /Outlines 5 0 R /Names #{names} >>",
          item: "<< /Title (One) /Parent 5 0 R /Dest #{destination} >>",
          extras: List.wrap(Map.get(tree, :extra))
        })

      assert {:error, {reason, %{stage: stage}}} = Outlines.get(pdf)
      assert reason in [:invalid_pdf_input, :resource_limit_exceeded]
      assert stage in [:outlines, :limits, :resolution]
    end

    original = Limits.effective()

    node_limited =
      outlined_pdf(%{
        catalog: "<< /Type /Catalog /Pages 2 0 R /Outlines 5 0 R /Names << /Dests 10 0 R >> >>",
        extras: [{10, "<< /Kids [11 0 R] >>"}, {11, "<< /Names [] >>"}]
      })

    Limits.install(%{original | max_entries: 1})
    assert {:error, {:resource_limit_exceeded, %{stage: :limits}}} = Outlines.get(node_limited)
  end

  test "limits named destinations across legacy dictionaries and complete name trees" do
    original = Limits.effective()

    at_limit =
      outlined_pdf(%{
        catalog: "<< /Type /Catalog /Pages 2 0 R /Outlines 5 0 R /Names << /Dests 10 0 R >> >>",
        item: "<< /Title (One) /Parent 5 0 R /Dest (one) >>",
        extras: [{10, "<< /Names [(one) [3 0 R /Fit] (two) [3 0 R /Fit]] >>"}]
      })

    assert {:ok, [%{page: 1}]} = Outlines.get(at_limit)
    assert {:ok, context} = Reader.read_validated(at_limit)
    Limits.install(%{original | max_entries: 2})

    assert {:ok, destinations} =
             OutlineValidator.named_destinations(context.document, context.catalog)

    assert map_size(destinations) == 2
    Limits.install(original)

    wide_tree =
      outlined_pdf(%{
        catalog: "<< /Type /Catalog /Pages 2 0 R /Outlines 5 0 R /Names << /Dests 10 0 R >> >>",
        extras: [
          {10, "<< /Names [(one) [3 0 R /Fit] (two) [3 0 R /Fit] (three) [3 0 R /Fit]] >>"}
        ]
      })

    narrow_tree =
      outlined_pdf(%{
        catalog: "<< /Type /Catalog /Pages 2 0 R /Outlines 5 0 R /Names << /Dests 10 0 R >> >>",
        extras: [
          {10, "<< /Kids [11 0 R 12 0 R 13 0 R] >>"},
          {11, "<< /Names [(one) [3 0 R /Fit]] >>"},
          {12, "<< /Names [(two) [3 0 R /Fit]] >>"},
          {13, "<< /Names [(three) [3 0 R /Fit]] >>"}
        ]
      })

    legacy =
      outlined_pdf(%{
        catalog:
          "<< /Type /Catalog /Pages 2 0 R /Outlines 5 0 R /Dests << /One [3 0 R /Fit] /Two [3 0 R /Fit] /Three [3 0 R /Fit] >> >>"
      })

    combined =
      outlined_pdf(%{
        catalog:
          "<< /Type /Catalog /Pages 2 0 R /Outlines 5 0 R /Dests << /One [3 0 R /Fit] >> /Names << /Dests 10 0 R >> >>",
        extras: [
          {10, "<< /Names [(two) [3 0 R /Fit] (three) [3 0 R /Fit]] >>"}
        ]
      })

    for pdf <- [wide_tree, narrow_tree, legacy, combined] do
      Limits.install(original)
      assert {:ok, context} = Reader.read_validated(pdf)
      Limits.install(%{original | max_entries: 2})

      assert {:error, {:resource_limit_exceeded, diagnostic}} =
               OutlineValidator.named_destinations(context.document, context.catalog)

      assert diagnostic.stage == :limits

      assert diagnostic.message in [
               "named destination count exceeds the limit",
               "destination name tree node count exceeds the limit"
             ]
    end
  end

  test "enforces source outline and incremental object limits" do
    original = Limits.effective()

    nested =
      outlined_pdf(%{
        item:
          "<< /Title (Parent) /Parent 5 0 R /First 7 0 R /Last 7 0 R /Count 1 /Dest [3 0 R /Fit] >>",
        extras: [{7, "<< /Title (Child) /Parent 6 0 R /Dest [3 0 R /Fit] >>"}]
      })

    Limits.install(%{original | max_depth: 1})
    assert {:error, {:resource_limit_exceeded, %{stage: :limits}}} = Outlines.get(nested)

    siblings =
      outlined_pdf(%{
        root: "<< /Type /Outlines /First 6 0 R /Last 7 0 R /Count 2 >>",
        item: "<< /Title (One) /Parent 5 0 R /Next 7 0 R /Dest [3 0 R /Fit] >>",
        extras: [{7, "<< /Title (Two) /Parent 5 0 R /Prev 6 0 R /Dest [3 0 R /Fit] >>"}]
      })

    Limits.install(%{original | max_entries: 1})
    assert {:error, {:resource_limit_exceeded, %{stage: :limits}}} = Outlines.get(siblings)

    Limits.install(original)
    assert {:ok, context} = Reader.read_validated(two_page_pdf())
    size = context.document.trailer["Size"]
    Limits.install(%{original | max_entries: size - 1})

    assert {:error, {:resource_limit_exceeded, %{stage: :limits}}} =
             OutlineValidator.validate_incremental_capacity(context, [
               %{title: "ignored", page: 1, view: :fit, open: true, children: []}
             ])

    assert {:error, {:invalid_pdf_input, %{stage: :incremental_write}}} =
             OutlineValidator.validate_incremental_capacity(%{}, [])
  end

  test "merge remapping reserves capacity for generated outline objects" do
    original = Limits.effective()
    Limits.install(%{original | max_entries: 4})

    input = %{
      objects: [],
      pages: [],
      inherited: %{},
      outlines: [%{title: "One", page: nil, view: :fit, open: true, children: []}]
    }

    assert {:error, {:resource_limit_exceeded, %{stage: :limits}}} =
             MergeValidator.prepare_remapping([input], 3)
  end

  defp two_page_pdf do
    {:ok, pdf} =
      HtmlToPdf.render("""
      <h1>First page</h1>
      <div style="break-before: page"><h1>Second page</h1></div>
      """)

    pdf
  end

  defp outlined_pdf(options) do
    defaults = %{
      catalog: "<< /Type /Catalog /Pages 2 0 R /Outlines 5 0 R >>",
      root: "<< /Type /Outlines /First 6 0 R /Last 6 0 R /Count 1 >>",
      item: "<< /Title (One) /Parent 5 0 R /Dest [3 0 R /Fit] >>",
      extras: []
    }

    options = Map.merge(defaults, options)

    ([
       {1, options.catalog},
       {2, "<< /Type /Pages /Kids [3 0 R] /Count 1 >>"},
       {3, "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 100 100] >>"},
       {4, "null"},
       {5, options.root},
       {6, options.item}
     ] ++ options.extras)
    |> Enum.sort_by(&elem(&1, 0))
    |> pdf()
  end

  defp pdf(objects, trailer_extra \\ "") do
    header = "%PDF-1.7\n"

    {body, offsets} =
      Enum.reduce(objects, {header, %{}}, fn {id, source}, {body, offsets} ->
        rendered = "#{id} 0 obj\n#{source}\nendobj\n"
        {body <> rendered, Map.put(offsets, id, byte_size(body))}
      end)

    maximum = objects |> Enum.map(&elem(&1, 0)) |> Enum.max()
    xref_offset = byte_size(body)

    entries =
      Enum.map(0..maximum, fn object ->
        case Map.get(offsets, object) do
          nil -> "0000000000 " <> if(object == 0, do: "65535 f \n", else: "00000 f \n")
          offset -> String.pad_leading(Integer.to_string(offset), 10, "0") <> " 00000 n \n"
        end
      end)

    body <>
      "xref\n0 #{maximum + 1}\n" <>
      Enum.join(entries) <>
      "trailer\n<< /Size #{maximum + 1} /Root 1 0 R #{trailer_extra} >>\n" <>
      "startxref\n#{xref_offset}\n%%EOF\n"
  end
end
