defmodule NativeElixirPdfUtilities.HtmlToPdf.TaggedDocumentTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{HtmlToPdf, Limits}
  alias NativeElixirPdfUtilities.HtmlToPdf.{Font, PdfWriter}
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.Validators.PdfValidator

  test "sibling viewports retain source order, language and independent link and widget owners" do
    child = fn lang, label ->
      """
      <iframe style='width:450px;height:165px;display:block' srcdoc='
        <html lang="#{lang}"><body style="margin:0"><h1>#{label}</h1>
        <p>Words <a href="https://example.org/#{label}">#{label} link</a></p>
        <label for="x">#{label} field</label><input id="x" name="x" value="#{label}">
        <h2 style="margin-top:750px">Below viewport</h2></body></html>'></iframe>
      """
    end

    html =
      "<p>Before</p>" <>
        child.("fr", "First") <>
        "<p>Between</p>" <>
        child.("de", "Second") <> "<p>After</p>"

    for version <- [1, 2] do
      assert {:ok, pdf} = HtmlToPdf.render(html, tagged: true, lang: "en", pdf_version: version)
      assert {:ok, context} = Reader.read_validated(pdf)
      root = dictionary(context, context.catalog["StructTreeRoot"])
      document = dictionary(context, root["K"])
      assert roles(context, document) == ~w(P Div P Div P)
      [_, first, _, second, _] = document["K"]
      [page] = context.pages
      assert length(page.dictionary["Annots"]) == 4

      parents =
        dictionary(context, root["ParentTree"])["Nums"]
        |> Enum.chunk_every(2)
        |> Map.new(fn [key, value] -> {key, value} end)

      for {ref, lang, label} <- [{first, "fr", "First"}, {second, "de", "Second"}] do
        group = dictionary(context, ref)
        assert group["Lang"] == {:string, lang}
        assert roles(context, group) == ~w(H1 P P P)
        [heading, paragraph, _, field_paragraph] = group["K"]
        [%{"MCID" => mcid}] = dictionary(context, heading)["K"]
        assert Enum.at(parents[page.dictionary["StructParents"]], mcid) == heading
        [_, link] = dictionary(context, paragraph)["K"]
        [field] = dictionary(context, field_paragraph)["K"]
        assert dictionary(context, field)["Alt"] == {:string, label <> " field"}

        for {element, role, subtype} <- [{link, "Link", "Link"}, {field, "Form", "Widget"}] do
          structure = dictionary(context, element)
          assert structure["S"] == {:name, role}

          assert %{"Type" => {:name, "OBJR"}, "Obj" => annotation, "Pg" => {:ref, page_ref}} =
                   List.last(structure["K"])

          assert page_ref == page.ref
          assert annotation in page.dictionary["Annots"]
          annotation = dictionary(context, annotation)
          assert annotation["Subtype"] == {:name, subtype}
          assert parents[annotation["StructParent"]] == element

          if subtype == "Link" do
            assert annotation["A"]["URI"] == {:string, "https://example.org/" <> label}
          else
            assert dictionary(context, annotation["Parent"])["V"] == {:string, label}
          end
        end
      end
    end
  end

  test "inline child documents split the enclosing passage in source order and preserve language" do
    frame = "<iframe srcdoc='<h2>Heading</h2><p>Child words</p>'></iframe>"
    html = "<p lang='fr'>Before <span lang='de'>Eins #{frame} Zwei #{frame} Drei</span> After</p>"

    for version <- [1, 2] do
      assert {:ok, pdf} = HtmlToPdf.render(html, tagged: true, lang: "en", pdf_version: version)
      assert {:ok, context} = Reader.read_validated(pdf)
      root = dictionary(context, context.catalog["StructTreeRoot"])
      document = dictionary(context, root["K"])
      assert roles(context, document) == ~w(P Div P Div P)
      [before, first, between, second, after_text] = document["K"]

      for ref <- [first, second] do
        child = dictionary(context, ref)
        assert child["P"] == root["K"]
        assert child["Lang"] == {:string, "de"}
        assert roles(context, child) == ~w(H2 P)
      end

      [page] = context.pages
      %{"Nums" => [_, owners]} = dictionary(context, root["ParentTree"])

      for ref <- [before, between, after_text] do
        paragraph = dictionary(context, ref)
        assert paragraph["P"] == root["K"]
        assert paragraph["Lang"] == {:string, "fr"}
        [span_ref] = for {:ref, _} = child <- paragraph["K"], do: child
        span = dictionary(context, span_ref)
        assert span["P"] == ref
        assert span["S"] == {:name, "Span"}
        assert span["Lang"] == {:string, "de"}
        assert [%{"MCID" => mcid, "Pg" => {:ref, page_ref}}] = span["K"]
        assert page_ref == page.ref
        assert Enum.at(owners, mcid) == span_ref
      end
    end
  end

  test "aria-hidden excludes the composed subtree while retaining visible paint and siblings" do
    frame =
      "<iframe aria-hidden='false' srcdoc='<h2>Decorative heading</h2><p>Decorative words</p>'></iframe>"

    for version <- [1, 2],
        container <- [
          "<div aria-hidden='true'>",
          "<div style='display:contents' aria-hidden='TRUE'>"
        ] do
      html = "<p>Before</p>" <> container <> frame <> "</div><h1 aria-hidden='false'>After</h1>"
      assert {:ok, pdf} = HtmlToPdf.render(html, tagged: true, lang: "en", pdf_version: version)
      assert {:ok, context} = Reader.read_validated(pdf)
      root = dictionary(context, context.catalog["StructTreeRoot"])
      assert roles(context, dictionary(context, root["K"])) == ~w(P H1)
      assert {:ok, text} = NativeElixirPdfUtilities.Text.extract(pdf)
      assert text =~ "Decorative heading"
      assert text =~ "Decorative words"
    end
  end

  test "active annotations in an aria-hidden child still require a structure owner" do
    for {markup, role} <- [
          {"&lt;a href=&quot;https://example.org&quot;&gt;Go&lt;/a&gt;", "Link"},
          {"&lt;input name=x&gt;", "Form"}
        ] do
      html = "<iframe aria-hidden='true' srcdoc='#{markup}'></iframe>"

      assert {:error, {:unsupported_pdf_feature, %{stage: :structure, message: message}}} =
               HtmlToPdf.render(html, tagged: true, lang: "en")

      assert message =~ "missing its HTML #{role} structure"
    end
  end

  @tag :tmp_dir
  test "nested file documents and SVG retain their place alongside hidden and decorative children",
       %{tmp_dir: dir} do
    File.write!(Path.join(dir, "outer.html"), """
    <body style="margin:0"><object data="inner.html" type="text/html" style="display:block;width:180px;height:80px"></object></body>
    """)

    File.write!(Path.join(dir, "inner.html"), "<h2>Nested</h2>")

    File.write!(Path.join(dir, "icon.svg"), """
    <svg xmlns="http://www.w3.org/2000/svg" width="20" height="20"><rect width="20" height="20"/></svg>
    """)

    png =
      NativeElixirPdfUtilities.TestSupport.Paths.fixture(
        "html_to_pdf/browser_parity/assets/initial-small.png"
      )

    File.cp!(png, Path.join(dir, "small.png"))

    html = """
    <iframe lang="es" src="outer.html"></iframe>
    <iframe style="display:none" srcdoc="<h1>Hidden</h1>"></iframe>
    <iframe srcdoc="&lt;img src='small.png' alt=''&gt;"></iframe>
    <iframe title="Icon" src="icon.svg"></iframe>
    """

    for version <- [1, 2] do
      assert {:ok, pdf} =
               HtmlToPdf.render(html,
                 tagged: true,
                 lang: "en",
                 pdf_version: version,
                 base_url: dir
               )

      assert {:ok, context} = Reader.read_validated(pdf)
      root = dictionary(context, context.catalog["StructTreeRoot"])
      document = dictionary(context, root["K"])
      assert roles(context, document) == ~w(Div Figure)
      [group, figure] = document["K"]
      group = dictionary(context, group)
      assert group["Lang"] == {:string, "es"}
      assert roles(context, group) == ~w(Div)
      [nested] = group["K"]
      assert roles(context, dictionary(context, nested)) == ~w(H2)
      assert dictionary(context, figure)["Alt"] == {:string, "Icon"}
    end
  end

  @tag :tmp_dir
  test "a partially clipped heading in a legacy frame retains its tag", %{tmp_dir: dir} do
    File.write!(Path.join(dir, "frame.html"), """
    <body style="margin:0;overflow:hidden"><div style="height:12px;overflow:hidden;border-radius:3px">
      <h3 style="margin:0;line-height:18px">Visible slice</h3>
      <h4 style="margin:0">Outside</h4>
    </div></body>
    """)

    for version <- [1, 2] do
      assert {:ok, pdf} =
               HtmlToPdf.render(
                 "<frameset cols='*'><frame src='frame.html'></frameset>",
                 tagged: true,
                 lang: "en",
                 pdf_version: version,
                 base_url: dir
               )

      assert {:ok, context} = Reader.read_validated(pdf)
      root = dictionary(context, context.catalog["StructTreeRoot"])
      document = dictionary(context, root["K"])
      assert roles(context, document) == ~w(Div)
      [frame] = document["K"]
      assert roles(context, dictionary(context, frame)) == ~w(H3)
    end
  end

  test "an out-of-bounds glyph in tagged child paint returns a writer diagnostic" do
    assert {:ok, registry} = Font.load_registry(system_font_discovery: false)
    assert {:ok, _, face} = Font.resolve("DejaVu Sans", 400, :normal, registry)

    box = %{
      type: :text,
      text: "A",
      x: Limits.get(:max_numeric_magnitude),
      y: 20,
      width: 0,
      font_size: 12,
      font_face: face,
      font: Font.pdf_name(face),
      color: {0, 0, 0},
      pdf_semantic: {[%{id: [1, 1], role: "P"}], [2, 1]}
    }

    group = %{
      type: :drawing_group,
      width: 40,
      height: 40,
      transform: {1, 0, 0, 1, 0, 0},
      clip: %{x: 0, y: 0, width: 40, height: 40},
      boxes: [box]
    }

    assert {:error,
            {:resource_limit_exceeded, %{operation: :write_pdf, source: "A", message: message}}} =
             PdfWriter.render([%{size: {40, 40}, boxes: [group]}], tagged: true, lang: "en")

    assert message =~ "text ink rectangle exceeds max_numeric_magnitude"
  end

  defp dictionary(context, ref) do
    assert {:ok, value} = PdfValidator.dictionary(context.document, ref)
    value
  end

  defp roles(context, element) do
    Enum.map(element["K"], fn ref ->
      {:name, role} = dictionary(context, ref)["S"]
      role
    end)
  end
end
