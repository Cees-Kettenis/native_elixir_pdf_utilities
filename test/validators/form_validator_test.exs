defmodule NativeElixirPdfUtilities.FormValidatorTest do
  use ExUnit.Case, async: true
  alias NativeElixirPdfUtilities.{Forms, HtmlToPdf}
  alias NativeElixirPdfUtilities.HtmlToPdf.PdfWriter
  alias NativeElixirPdfUtilities.Pdf.{Reader, IncrementalWriter}
  alias NativeElixirPdfUtilities.Validators.{FormValidator, HtmlFormValidator}

  test "HTML fields reject reserved radio states, duplicate choices and repeated furniture" do
    for html <- [
          "<input type='radio' value='Off'>",
          "<input type='radio' value=''>",
          "<select><option value='a'>A</option><option value='a'>B</option></select>"
        ] do
      assert {:error, {:invalid_form, %{stage: :forms}}} = HtmlToPdf.render("<div>#{html}</div>")
    end

    control = %{
      id: make_ref(),
      order: [0],
      tag: "input",
      attributes: %{},
      children: [],
      initial_state: %{owner: nil, checked: false, disabled: false, value: ""}
    }

    page = %{size: {200, 200}, boxes: [%{form_control: control}]}

    assert {:error, {:unsupported_form, %{message: message}}} =
             HtmlFormValidator.prepare([page, page], [])

    assert message =~ "repeat"

    assert {:ok, pdf} =
             HtmlToPdf.render("<p>No control</p><div style='break-before:page'><input></div>")

    assert {:ok, [%{name: "TEXT_2_1"}]} = Forms.fields(pdf)
  end

  test "low-level writer rejects missing or malformed initial HTML control state" do
    alias NativeElixirPdfUtilities.HtmlToPdf.PdfWriter

    box = %{
      type: :rect,
      x: 10,
      y: 10,
      width: 20,
      height: 20,
      fill_color: nil,
      stroke_color: {0, 0, 0},
      stroke_width: 1,
      border_radius: 0
    }

    control = %{id: make_ref(), order: [0], tag: "input", attributes: %{}, children: []}

    for state <- [
          :missing,
          %{},
          %{checked: false, owner: nil},
          %{checked: false, owner: nil, disabled: "yes"},
          %{checked: "yes", owner: nil, disabled: false},
          %{checked: false, owner: "form", disabled: false}
        ],
        mode <- [:static, :interactive] do
      control = if state == :missing, do: control, else: Map.put(control, :initial_state, state)
      page = %{size: {200, 200}, boxes: [Map.put(box, :form_control, control)]}
      assert {:error, {:invalid_form, diagnostic}} = PdfWriter.render([page], forms: mode)
      assert diagnostic.stage == :forms and diagnostic.reason == :invalid_form
      assert diagnostic.source == "initial_state"
      assert diagnostic.operation == :write_pdf
      assert diagnostic.message =~ "validated initial"
    end

    for selection <- [
          :missing,
          %{},
          %{choices: "wrong", value: nil},
          %{choices: [], value: 42},
          %{choices: [%{}], value: nil},
          %{choices: [%{value: "a", label: nil, selected: true}], value: "a"},
          %{choices: [%{value: "a", label: "A", selected: "yes"}], value: "a"}
        ] do
      state = %{checked: false, owner: nil, disabled: false}
      state = if selection == :missing, do: state, else: Map.put(state, :selection, selection)
      control = %{control | tag: "select"} |> Map.put(:initial_state, state)
      page = %{size: {200, 200}, boxes: [Map.put(box, :form_control, control)]}
      assert {:error, {:invalid_form, diagnostic}} = PdfWriter.render([page], [])
      assert diagnostic.stage == :forms and diagnostic.source == "initial_state"
      assert diagnostic.operation == :write_pdf
      assert diagnostic.message =~ "selection state"
    end
  end

  test "transported HTML controls diagnose unsupported field kinds in both form modes" do
    alias NativeElixirPdfUtilities.HtmlToPdf.PdfWriter

    box = %{
      type: :rect,
      x: 0,
      y: 0,
      width: 20,
      height: 20,
      fill_color: nil,
      stroke_color: {0, 0, 0},
      stroke_width: 1,
      border_radius: 0
    }

    control = %{
      id: make_ref(),
      order: [0],
      tag: "input",
      children: [],
      initial_state: %{owner: nil, checked: false, disabled: false, value: ""}
    }

    for type <- ~w(date range color file image button submit reset hidden),
        mode <- [:static, :interactive] do
      page = %{
        size: {100, 100},
        boxes: [Map.put(box, :form_control, Map.put(control, :attributes, %{"type" => type}))]
      }

      assert {:error, {:invalid_form, diagnostic}} = PdfWriter.render([page], forms: mode)
      assert diagnostic.stage == :forms and diagnostic.operation == :write_pdf
      assert diagnostic.source == "initial_state" and diagnostic.message =~ "validated initial"
    end
  end

  test "flatten follows each page's annotation order across nested fields and repeated widgets" do
    for {rect, selected} <- [
          {[10, 10, 60, 60], :all},
          {[10, 10, 60, 60], ["group.blue", "group.red"]},
          {[60, 10, 85, 60], ["group.red"]},
          {[60, 10, 85, 60], ["group.blue"]}
        ] do
      pdf = overlapping_widgets_pdf(rect)
      {:ok, context} = Reader.read_validated(pdf)
      {:ok, form} = FormValidator.inspect_document(context)
      fields = Enum.filter(form.fields, &(selected == :all or &1.name in selected))
      widgets = fields |> Enum.flat_map(& &1.widgets) |> Map.new(&{&1.ref, &1})

      assert {:ok, placements} = FormValidator.prepare_flatten(context, fields)

      expected =
        Enum.flat_map(context.pages, fn page ->
          {:ok, annots} = Reader.resolve(context.document, page.dictionary["Annots"])
          Enum.filter(annots, &Map.has_key?(widgets, &1))
        end)

      assert Enum.map(placements, & &1.widget.ref) == expected
      assert {:ok, flat} = Forms.flatten(pdf, fields: selected)
      {:ok, flattened} = Reader.read_validated(flat)

      for {page, original} <- Enum.zip(flattened.pages, context.pages) do
        {:ok, annots} = Reader.resolve(context.document, original.dictionary["Annots"])
        assert page.dictionary["Annots"] == Enum.reject(annots, &Map.has_key?(widgets, &1))
        {:ok, resources} = Reader.dictionary(flattened.document, page.resources)
        {:ok, xobjects} = Reader.dictionary(flattened.document, resources["XObject"])

        {:ok, contents} =
          NativeElixirPdfUtilities.Validators.PdfValidator.content_references(
            flattened.document,
            page.dictionary
          )

        {:ok, commands} = Reader.decoded_stream(flattened.document, List.last(contents))

        painted =
          Regex.scan(~r/\/(NEPUForm\d+) Do/, commands, capture: :all_but_first)
          |> Enum.map(fn [name] -> Map.fetch!(xobjects, name) end)

        expected =
          annots
          |> Enum.filter(&Map.has_key?(widgets, &1))
          |> Enum.map(&widgets[&1].ap["N"])

        assert painted == expected
      end
    end
  end

  test "selective flattening rejects a visible layer reversal on either page" do
    pdf = overlapping_widgets_pdf([10, 10, 60, 60])

    for name <- ["group.red", "group.blue"],
        {operation, result} <- [
          {:flatten, Forms.flatten(pdf, fields: [name])},
          {:fill, Forms.fill(pdf, %{name => "Filled"}, flatten: true)}
        ] do
      assert {:error, {:unsupported_form, diagnostic}} = result
      assert diagnostic.module == Forms and diagnostic.operation == operation
      assert diagnostic.reason == :unsupported_form and diagnostic.stage == :forms
      assert diagnostic.source == if(name == "group.red", do: "page 1", else: "page 2")
      assert diagnostic.message =~ "overlapping retained annotation"
    end
  end

  @tag :tmp_dir
  test "flattening a lower widget keeps the live upper field and its visible color", %{
    tmp_dir: directory
  } do
    alias NativeElixirPdfUtilities.TestSupport.PdfVisualCompare
    source = overlapping_widgets_pdf([10, 10, 60, 60])
    assert {:ok, context} = Reader.read_validated(source)
    [_, second] = context.pages
    {id, generation} = second.ref
    assert {:ok, annotations} = Reader.resolve(context.document, second.dictionary["Annots"])

    assert {:ok, source} =
             IncrementalWriter.write(context, [
               {id, generation,
                {:value, Map.put(second.dictionary, "Annots", Enum.reverse(annotations))}}
             ])

    assert {:ok, partial} = Forms.flatten(source, fields: ["group.blue"])
    assert {:ok, [%{name: "group.red"}]} = Forms.fields(partial)
    assert {:ok, full} = Forms.flatten(source)
    assert {:ok, []} = Forms.fields(full)

    for pdf <- [source, partial, full] do
      pages = PdfVisualCompare.rasterize_pdf!(pdf, artifact_dir: Path.join(directory, "paint"))
      assert length(pages) == 2

      for page <- pages do
        assert binary_part(page.pixels, (70 * page.width + 30) * 3, 3) == <<255, 0, 0>>
      end
    end
  end

  test "retained non-widget annotations use resolved flags and normalized rectangles" do
    disjoint = [60, 10, 85, 60]

    for flags <- [0, 2, 32, {:name, "bad"}] do
      pdf =
        overlapping_widgets_pdf(disjoint, %{
          "Rect" => [55, 55, 15, 15],
          "F" => flags
        })

      case flags do
        0 ->
          assert {:error, {:unsupported_form, _}} = Forms.flatten(pdf, fields: ["group.red"])

        {:name, "bad"} ->
          assert {:error, {:invalid_form, %{stage: :forms}}} =
                   Forms.flatten(pdf, fields: ["group.red"])

        _ ->
          assert {:ok, _} = Forms.flatten(pdf, fields: ["group.red"])
      end
    end
  end

  test "only links without a visible border or normal appearance can overlap a selected upper widget" do
    base = %{"Subtype" => {:name, "Link"}, "Rect" => [20, 20, 40, 40], "Border" => [0, 0, 0]}

    for {changes, safe?} <- [
          {%{}, true},
          {%{"BS" => %{"W" => 0.0}, "Border" => [0, 0, 2]}, true},
          {%{"BS" => %{}}, false},
          {%{"BS" => 42}, false},
          {%{"AP" => %{"N" => %{}}}, false},
          {%{"Border" => nil}, false}
        ] do
      pdf = overlapping_widgets_pdf([60, 10, 85, 60], Map.merge(base, changes))
      result = Forms.flatten(pdf, fields: ["group.red"])

      if safe? do
        assert {:ok, output} = result
        assert {:ok, [%{name: "group.blue"}]} = Forms.fields(output)
      else
        assert {:error, {:unsupported_form, %{source: "page 1"}}} = result
      end
    end
  end

  defp overlapping_widgets_pdf(blue_rect, note \\ %{}) do
    {:ok, pdf} = PdfWriter.render(List.duplicate(%{size: {100.0, 100.0}, boxes: []}, 2))
    {:ok, context} = Reader.read_validated(pdf)
    next = context.document.trailer["Size"]
    ref = fn offset -> {:ref, {next + offset, 0}} end
    {catalog_id, catalog_gen} = context.catalog_ref

    fields = [
      {next, 0, {:value, %{"T" => {:string, "group"}, "Kids" => [ref.(1), ref.(2)]}}},
      {next + 1, 0,
       {:value,
        %{
          "Parent" => ref.(0),
          "FT" => {:name, "Tx"},
          "T" => {:string, "red"},
          "Kids" => [ref.(3), ref.(4)]
        }}},
      {next + 2, 0,
       {:value,
        %{
          "Parent" => ref.(0),
          "FT" => {:name, "Tx"},
          "T" => {:string, "blue"},
          "Kids" => [ref.(5), ref.(6)]
        }}}
    ]

    widgets =
      for {offset, parent, appearance} <- [{3, 1, 7}, {4, 1, 7}, {5, 2, 8}, {6, 2, 8}] do
        {next + offset, 0,
         {:value,
          %{
            "Type" => {:name, "Annot"},
            "Subtype" => {:name, "Widget"},
            "Parent" => ref.(parent),
            "Rect" => if(parent == 1, do: [10, 10, 60, 60], else: blue_rect),
            "F" => 4,
            "AP" => %{"N" => ref.(appearance)}
          }}}
      end

    appearances =
      for {offset, color} <- [{7, "1 0 0"}, {8, "0 0 1"}] do
        {next + offset, 0,
         {:stream,
          %{
            "Type" => {:name, "XObject"},
            "Subtype" => {:name, "Form"},
            "BBox" => [0, 0, 50, 50],
            "Resources" => %{}
          }, "#{color} rg 0 0 50 50 re f"}}
      end

    # The first page reverses field order and interleaves an unrelated annotation.
    # The second page uses an indirect Annots array in the opposite order.
    pages =
      Enum.zip(context.pages, [[ref.(5), ref.(9), ref.(3)], ref.(10)])
      |> Enum.map(fn {page, annots} ->
        {id, gen} = page.ref
        {id, gen, {:value, Map.put(page.dictionary, "Annots", annots)}}
      end)

    {:ok, pdf} =
      IncrementalWriter.write(
        context,
        fields ++
          widgets ++
          appearances ++
          pages ++
          [
            {next + 9, 0,
             {:value,
              Map.merge(
                %{
                  "Type" => {:name, "Annot"},
                  "Subtype" => {:name, "Text"},
                  "Rect" => [80, 80, 90, 90],
                  "Contents" => {:string, "Keep me"}
                },
                note
              )}},
            {next + 10, 0, {:value, [ref.(4), ref.(6)]}},
            {catalog_id, catalog_gen,
             {:value, Map.put(context.catalog, "AcroForm", %{"Fields" => [ref.(0)]})}}
          ]
      )

    pdf
  end
end

defmodule NativeElixirPdfUtilities.FormValidatorGlobalStateTest do
  use ExUnit.Case, async: false
  alias NativeElixirPdfUtilities.{Forms, Limits, HtmlToPdf}
  alias NativeElixirPdfUtilities.HtmlToPdf.PdfWriter
  alias NativeElixirPdfUtilities.Pdf.{Reader, IncrementalWriter}
  alias NativeElixirPdfUtilities.Validators.{FormValidator, HtmlFormValidator}

  setup do
    limits = Limits.effective()
    on_exit(fn -> Limits.install(limits) end)
    :ok
  end

  @tag :tmp_dir
  test "an installation missing bundled appearance fonts returns a recoverable diagnostic", %{
    tmp_dir: directory
  } do
    pdf = external_pdf()
    assert {:ok, _} = Forms.fill(pdf, %{"field" => "Warm font paths"})
    assert {:ok, dom} = NativeElixirPdfUtilities.HtmlToPdf.HtmlParser.parse("<p>Warm</p>")

    assert {:ok, _} =
             NativeElixirPdfUtilities.HtmlToPdf.Style.compute_detailed(dom,
               system_font_discovery: false
             )

    # Relocate this VM's application lookup only. No source or bundled asset is
    # removed, renamed or changed, and all modules remain available in memory.
    {:ok, modules} = :application.get_key(:native_elixir_pdf_utilities, :modules)
    for module <- modules, do: assert({:module, ^module} = :code.ensure_loaded(module))
    original = :code.lib_dir(:native_elixir_pdf_utilities)
    replacement = Path.join([directory, "native_elixir_pdf_utilities", "ebin"])
    File.mkdir_p!(replacement)

    assert true =
             :code.replace_path(:native_elixir_pdf_utilities, String.to_charlist(replacement))

    try do
      assert {:error, {:unsupported_form, diagnostic}} = Forms.fill(pdf, %{"field" => "Updated"})
      assert diagnostic.operation == :fill and diagnostic.message =~ "bundled appearance font"

      assert {:error, _} =
               NativeElixirPdfUtilities.HtmlToPdf.Style.compute_detailed(dom,
                 system_font_discovery: false
               )
    after
      assert true =
               :code.replace_path(
                 :native_elixir_pdf_utilities,
                 :filename.join(original, ~c"ebin")
               )
    end

    assert {:ok, _} = Forms.fill(pdf, %{"field" => "Restored"})
  end

  test "form field names and replacement text retain their own admitted byte diagnostics" do
    pdf = external_pdf()
    assert {:ok, context} = Reader.read_validated(pdf)
    original = Limits.effective()
    Limits.install(%{original | max_input_bytes: 2})

    assert {:error, {:resource_limit_exceeded, diagnostic}} =
             FormValidator.inspect_document(context)

    assert diagnostic.message =~ "field name exceeds max_input_bytes"
    limit = byte_size(pdf) + 1
    Limits.install(%{original | max_input_bytes: limit})

    assert {:error, {:resource_limit_exceeded, diagnostic}} =
             Forms.fill(pdf, %{"field" => String.duplicate("x", limit + 1)})

    assert diagnostic.operation == :fill and diagnostic.message =~ "text exceeds max_input_bytes"
  end

  test "malformed form trees and unresolved entries produce diagnostics" do
    for {field, widget, form} <- [
          {%{}, %{}, %{"Fields" => 1}},
          {%{}, %{}, %{"Fields" => [{:ref, {6, 0}}, {:ref, {6, 0}}]}},
          {%{"Kids" => 1}, %{}, %{}},
          {%{"Kids" => [{:ref, {999, 0}}]}, %{}, %{}},
          {%{"Kids" => [{:ref, {7, 0}}, {:ref, {7, 0}}]}, %{}, %{}},
          {%{"T" => {:string, ""}}, %{}, %{}},
          {%{"Ff" => -1}, %{}, %{}},
          {%{"T" => 123}, %{}, %{}},
          {%{"T" => {:hex, <<254, 255, 1>>}}, %{}, %{}},
          {%{"Opt" => 42}, %{}, %{}},
          {%{"Opt" => {:ref, {999, 0}}}, %{}, %{}},
          {%{"Opt" => [1]}, %{}, %{}},
          {%{"V" => [1]}, %{}, %{}},
          {%{}, %{"Rect" => [0, 0, 0, 0]}, %{}},
          {%{}, %{"Rect" => 1}, %{}},
          {%{}, %{"AP" => {:ref, {999, 0}}}, %{}}
        ] do
      assert {:error, {_, %{module: Forms, operation: :fields, message: message}}} =
               Forms.fields(external_pdf(field, widget, form))

      assert is_binary(message)
    end

    pdf = external_pdf()

    for annots <- [1, {:ref, {999, 0}}, []] do
      pdf = patch_page(pdf, %{"Annots" => annots})
      assert {:error, _} = Forms.fields(pdf)
    end

    {:ok, context} = Reader.read_validated(pdf)
    bad = %{context | catalog: Map.put(context.catalog, "AcroForm", {:ref, {999, 0}})}
    assert {:error, _} = FormValidator.inspect_document(bad)
  end

  test "resolves indirect text, button states and choice array values" do
    for {field, value, expected} <- [
          {%{}, {:string, "Indirect text"}, "Indirect text"},
          {%{}, {:hex, <<254, 255, 0, 65>>}, "A"},
          {%{"FT" => {:name, "Btn"}}, {:name, "Off"}, false},
          {%{"FT" => {:name, "Btn"}}, {:name, "Yes"}, true},
          {%{"FT" => {:name, "Btn"}, "Ff" => 32_768}, {:name, "Yes"}, "Yes"},
          {%{"FT" => {:name, "Ch"}}, [{:ref, {11, 0}}], ["Choice"]}
        ] do
      pdf = external_pdf(Map.put(field, "V", {:ref, {9, 0}}))
      {:ok, context} = Reader.read_validated(pdf)

      {:ok, pdf} =
        IncrementalWriter.write(context, [
          {9, 0, {:value, {:ref, {10, 0}}}},
          {10, 0, {:value, value}},
          {11, 0, {:value, {:string, "Choice"}}}
        ])

      assert {:ok, [%{value: ^expected}]} = Forms.fields(pdf)
    end
  end

  test "inspects indirect dictionaries for unsupported fields without allowing modification" do
    value = %{"CustomValue" => {:string, "retained"}}
    pdf = external_pdf(%{"FT" => {:name, "Custom"}, "V" => {:ref, {9, 0}}})
    {:ok, context} = Reader.read_validated(pdf)
    {:ok, pdf} = IncrementalWriter.write(context, [{9, 0, {:value, value}}])

    assert {:ok, [%{type: :unsupported, value: ^value}]} = Forms.fields(pdf)
    assert {:error, {:unsupported_form, _}} = Forms.fill(pdf, %{"field" => "changed"})
  end

  test "missing and cyclic field values return resolution diagnostics" do
    for {objects, fragment} <- [
          {[], "missing"},
          {[{9, 0, {:value, {:ref, {10, 0}}}}, {10, 0, {:value, {:ref, {9, 0}}}}], "cycle"}
        ],
        field <- [
          %{"V" => {:ref, {9, 0}}},
          %{"FT" => {:name, "Btn"}, "V" => {:ref, {9, 0}}},
          %{"FT" => {:name, "Ch"}, "V" => [{:ref, {9, 0}}]}
        ] do
      {:ok, context} = Reader.read_validated(external_pdf(field))
      {:ok, pdf} = IncrementalWriter.write(context, objects)

      assert {:error,
              {:invalid_pdf_input,
               %{
                 stage: :resolution,
                 reason: :invalid_pdf_input,
                 module: Forms,
                 operation: :fields,
                 message: message
               }}} = Forms.fields(pdf)

      assert message =~ fragment
    end
  end

  test "rejects resolved values that do not match the field type" do
    for {type, value} <- [
          {"Tx", {:name, "Off"}},
          {"Btn", {:string, "Off"}},
          {"Ch", %{}},
          {"Ch", [1]}
        ] do
      pdf = external_pdf(%{"FT" => {:name, type}, "V" => {:ref, {9, 0}}})
      {:ok, context} = Reader.read_validated(pdf)
      {:ok, pdf} = IncrementalWriter.write(context, [{9, 0, {:value, value}}])

      assert {:error,
              {:invalid_form,
               %{stage: :forms, reason: :invalid_form, operation: :fields, message: message}}} =
               Forms.fields(pdf)

      assert is_binary(message) and message != ""
    end
  end

  test "supports combined field widgets and partial nested flattening" do
    pdf =
      external_pdf(%{
        "Subtype" => {:name, "Widget"},
        "Kids" => [],
        "Rect" => [10, 10, 110, 30],
        "AP" => %{"N" => {:ref, {8, 0}}}
      })

    pdf = patch_page(pdf, %{"Annots" => [{:ref, {6, 0}}]})
    assert {:ok, [%{name: "field"}]} = Forms.fields(pdf)
    assert {:ok, updated} = Forms.fill(pdf, %{"field" => "Combined"})
    assert {:ok, [%{value: "Combined"}]} = Forms.fields(updated)
    {:ok, source} = HtmlToPdf.render("<div><input name=\"one\"><input name=\"two\"></div>")
    {:ok, context} = Reader.read_validated(source)
    {:ok, form} = Reader.dictionary(context.document, context.catalog["AcroForm"])
    parent = context.document.trailer["Size"]
    {id, gen} = context.catalog_ref
    catalog = Map.put(context.catalog, "AcroForm", Map.put(form, "Fields", [{:ref, {parent, 0}}]))

    {:ok, nested} =
      IncrementalWriter.write(context, [
        {parent, 0, {:value, %{"T" => {:string, "group"}, "Kids" => form["Fields"]}}},
        {id, gen, {:value, catalog}}
      ])

    assert {:ok, flat} = Forms.flatten(nested, fields: ["group.one"])
    assert {:ok, [%{name: "group.two"}]} = Forms.fields(flat)
  end

  test "rejects unsupported field semantics and signature changes" do
    for field <- [
          %{"FT" => {:name, "Btn"}, "Ff" => 65536},
          %{"FT" => {:name, "Sig"}, "V" => nil},
          %{"FT" => {:name, "Unknown"}},
          %{"Ff" => 16_777_216},
          %{"Ff" => 33_554_432},
          %{"FT" => {:name, "Ch"}, "Ff" => 262_144},
          %{"Kids" => []},
          %{"AA" => %{}}
        ] do
      assert {:error, {:unsupported_form, %{operation: :fill}}} =
               Forms.fill(external_pdf(field), %{"field" => "x"})
    end

    for widget <- [%{"AA" => %{}}, %{"MK" => %{"R" => 45}}] do
      assert {:error, {:unsupported_form, _}} =
               Forms.fill(external_pdf(%{}, widget), %{"field" => "x"})
    end

    for value <- [%{"Type" => {:name, "Sig"}}, {:ref, {8, 0}}] do
      pdf = external_pdf(%{"FT" => {:name, "Sig"}, "V" => value})
      assert {:ok, [%{type: :signature, value: ^value}]} = Forms.fields(pdf)
      assert {:error, {:unsupported_form, _}} = Forms.fill(pdf, %{})
    end
  end

  test "comb alignment places glyphs in the requested cells" do
    for {alignment, start_range} <- [{0, 10..30}, {2, 70..90}] do
      pdf = external_pdf(%{"Ff" => 16_777_216, "MaxLen" => 5, "Q" => alignment})
      assert {:ok, flat} = Forms.fill(pdf, %{"field" => "AB"}, flatten: true)

      assert {:ok, %{pages: [%{spans: [first, second]}]}} =
               NativeElixirPdfUtilities.Text.extract_spans(flat)

      assert first.text == "A" and second.text == "B"
      assert round(first.x) in start_range
      assert_in_delta second.x - first.x, 20, 1
    end
  end

  test "external password text fields fill with masked appearances" do
    pdf = external_pdf(%{"Ff" => 8192})
    assert {:ok, filled} = Forms.fill(pdf, %{"field" => "Aé🦊"})
    assert {:ok, [%{value: "Aé🦊", type: :text}]} = Forms.fields(filled)
    assert {:ok, flat} = Forms.flatten(filled)
    assert {:ok, text} = NativeElixirPdfUtilities.Text.extract(flat, layout: false)
    assert String.trim(text) == "•••"
  end

  test "rejects primary actions on selected fields and widgets including indirect chains" do
    script = %{"S" => {:name, "JavaScript"}, "JS" => {:string, "app.alert('test')"}}

    for location <- [:field, :widget],
        action <- [script, {:ref, {9, 0}}] do
      patch = %{"A" => action}

      pdf =
        case location do
          :field -> external_pdf(patch)
          :widget -> external_pdf(%{}, patch)
        end

      {:ok, context} = Reader.read_validated(pdf)

      {:ok, pdf} =
        IncrementalWriter.write(context, [
          {9, 0,
           {:value,
            %{
              "S" => {:name, "URI"},
              "URI" => {:string, "https://example.com"},
              "Next" => {:ref, {10, 0}}
            }}},
          {10, 0, {:value, script}}
        ])

      assert {:ok, [%{name: "field"}]} = Forms.fields(pdf)

      for {operation, result} <- [
            {:fill, Forms.fill(pdf, %{"field" => "new"})},
            {:flatten, Forms.flatten(pdf)}
          ] do
        assert {:error,
                {:unsupported_form,
                 %{
                   stage: :forms,
                   reason: :unsupported_form,
                   module: Forms,
                   operation: ^operation,
                   source: "field",
                   message: message
                 }}} = result

        assert message =~ "actions"
      end

      assert {:ok, ^pdf} = Forms.fill(pdf, %{})
      assert {:ok, ^pdf} = Forms.flatten(pdf, fields: [])
    end
  end

  test "validates values, max length, choice selection and glyph support" do
    assert {:error, {:invalid_form, _}} =
             Forms.fill(external_pdf(%{"MaxLen" => -1}), %{"field" => "x"})

    assert {:error, {:invalid_form_value, _}} =
             Forms.fill(external_pdf(%{"MaxLen" => 1}), %{"field" => "xx"})

    assert {:ok, _} = Forms.fill(external_pdf(%{"MaxLen" => 1}), %{"field" => "x"})
    assert {:error, {:invalid_form_value, _}} = Forms.fill(external_pdf(), %{"field" => false})
    assert {:error, {:unsupported_form, _}} = Forms.fill(external_pdf(), %{"field" => <<0>>})

    assert {:error, {:unsupported_form, _}} =
             Forms.fill(external_pdf(%{}, %{"Rect" => [0, 0, 1, 1]}), %{"field" => "x"})

    field = %{"FT" => {:name, "Ch"}, "Opt" => [{:string, "a"}, {:string, "b"}], "V" => nil}
    assert {:ok, _} = Forms.fill(external_pdf(field), %{"field" => nil})

    assert {:error, {:invalid_form_value, _}} =
             Forms.fill(external_pdf(field), %{"field" => ["a"]})

    assert {:error, {:invalid_form_value, _}} = Forms.fill(external_pdf(field), %{"field" => "c"})
    multi = external_pdf(Map.merge(field, %{"Ff" => 2_097_152, "V" => [{:string, "a"}]}))
    assert {:ok, [%{value: ["a"]}]} = Forms.fields(multi)
    assert {:ok, multi} = Forms.fill(multi, %{"field" => ["a", "b"]})
    assert {:ok, [%{value: ["a", "b"]}]} = Forms.fields(multi)

    assert {:error, {:invalid_form_value, diagnostic}} =
             Forms.fill(multi, %{"field" => ["a", "a"]})

    assert diagnostic.message =~ "distinct declared export values"
    assert {:ok, _} = Forms.fill(multi, %{"field" => nil})
    {:ok, radio} = HtmlToPdf.render("<div><input type=\"radio\" name=\"a\" value=\"x\"></div>")
    assert {:error, {:invalid_form_value, _}} = Forms.fill(radio, %{"a" => "bad"})
    assert {:ok, _} = Forms.flatten(radio)
  end

  test "flatten removes hidden widgets without requiring an appearance" do
    for flags <- [2, 32, 34, 36] do
      pdf = external_pdf(%{}, %{"F" => flags, "AP" => %{}})
      assert {:ok, flat} = Forms.flatten(pdf)
      assert {:ok, []} = Forms.fields(flat)
      assert {:ok, context} = Reader.read_validated(flat)
      assert hd(context.pages).dictionary["Annots"] == []
      refute Map.has_key?(context.catalog, "AcroForm")
    end
  end

  test "invalid annotation flags return actionable diagnostics" do
    for flags <- [-1, 1.5, {:name, "Hidden"}, nil] do
      assert {:error,
              {:invalid_form,
               %{stage: :forms, operation: :flatten, module: Forms, message: message}}} =
               Forms.flatten(external_pdf(%{}, %{"F" => flags}))

      assert message =~ "non-negative integer F flags"
    end
  end

  test "flatten validates appearances and handles missing AS as Off" do
    assert {:error, _} = Forms.flatten(external_pdf(%{}, %{"AP" => %{}}))
    pdf = external_pdf()
    {:ok, context} = Reader.read_validated(pdf)

    {:ok, bad} =
      IncrementalWriter.write(context, [
        {8, 0,
         {:stream,
          %{"Type" => {:name, "XObject"}, "Subtype" => {:name, "Form"}, "BBox" => [0, 0, 0, 0]},
          ""}}
      ])

    assert {:error, {:unsupported_form, _}} = Forms.flatten(bad)

    pdf =
      external_pdf(%{"FT" => {:name, "Btn"}, "V" => {:name, "Off"}}, %{
        "AP" => %{"N" => %{"Off" => {:ref, {8, 0}}, "Yes" => {:ref, {8, 0}}}}
      })

    assert {:ok, _} = Forms.flatten(pdf)
    {:ok, context} = Reader.read_validated(pdf)
    {id, gen} = hd(context.pages).ref

    {:ok, rotated} =
      IncrementalWriter.write(context, [
        {id, gen, {:value, Map.put(hd(context.pages).dictionary, "Rotate", 90)}}
      ])

    assert {:ok, _} = Forms.flatten(rotated)
  end

  test "form limits and HTML option diagnostics" do
    pdf = external_pdf()
    assert {:ok, source} = Reader.read_validated(pdf)
    assert {:ok, filled} = Forms.fill(pdf, %{"field" => "x"})
    assert {:ok, filled_context} = Reader.read_validated(filled)
    assert filled_context.document.trailer["Size"] <= 20

    Limits.install(Map.put(Limits.defaults(), :max_entries, source.document.trailer["Size"]))
    assert {:error, {:resource_limit_exceeded, diagnostic}} = Forms.fill(pdf, %{"field" => "x"})
    assert diagnostic.reason == :resource_limit_exceeded
    assert diagnostic.operation == :fill and diagnostic.module == NativeElixirPdfUtilities.Forms
    assert diagnostic.message =~ "max_entries"
    Limits.install(Map.put(Limits.defaults(), :max_entries, 1))
    assert {:error, _} = Forms.fields(pdf)
    Limits.install(Map.put(Limits.defaults(), :max_input_bytes, 1))

    assert {:error, {:resource_limit_exceeded, _}} =
             HtmlToPdf.render("<div><input name=\"long\"></div>")

    assert {:error, {:invalid_options, _}} = HtmlFormValidator.prepare([], forms: :bad)

    :sys.replace_state(NativeElixirPdfUtilities.HtmlToPdf.FontCache, fn state ->
      :ets.delete_all_objects(state.table)
      state
    end)

    Limits.install(Map.put(Limits.defaults(), :max_work, 1))
    assert {:error, _} = Forms.fill(pdf, %{"field" => "x"})
  end

  test "generated forms reserve field and widget objects after appearance resources" do
    html = "<div><input name='boundary' value='x'></div>"
    assert {:ok, pdf} = HtmlToPdf.render(html, system_font_discovery: false)
    assert {:ok, context} = Reader.read_validated(pdf)
    required = context.document.trailer["Size"]
    limits = Limits.effective()
    Limits.install(%{limits | max_entries: required})
    assert :ok = FormValidator.capacity(context, 0)
    Limits.install(limits)
    assert {:ok, ^pdf} = HtmlToPdf.render(html, system_font_discovery: false)

    Limits.install(%{limits | max_entries: required - 1})

    assert {:error, {:resource_limit_exceeded, diagnostic}} = FormValidator.capacity(context, 0)
    assert diagnostic.stage == :forms and diagnostic.reason == :resource_limit_exceeded
    assert diagnostic.message =~ "object count cannot accommodate form appearances"

    assert {:error, {:resource_limit_exceeded, _}} =
             HtmlToPdf.render(html, system_font_discovery: false)
  end

  test "button updates preserve artwork and reject unusable states" do
    {:ok, generated} = HtmlToPdf.render("<div><input type='checkbox' name='agree'></div>")
    {:ok, context} = Reader.read_validated(generated)
    {:ok, form} = FormValidator.inspect_document(context)
    original = hd(hd(form.fields).widgets).ap
    assert {:ok, filled} = Forms.fill(generated, %{"agree" => true})
    {:ok, context} = Reader.read_validated(filled)
    {:ok, form} = FormValidator.inspect_document(context)
    assert hd(hd(form.fields).widgets).ap == original
    assert {:ok, unchecked} = Forms.fill(filled, %{"agree" => false})
    assert {:ok, [%{value: false}]} = Forms.fields(unchecked)

    for normal <- [%{}, %{"Yes" => {:ref, {8, 0}}}] do
      assert {:error, {:unsupported_form, %{source: "field", operation: :fill}}} =
               Forms.fill(external_pdf(%{"FT" => {:name, "Btn"}}, %{"AP" => %{"N" => normal}}), %{
                 "field" => true
               })
    end

    pdf =
      external_pdf(%{"FT" => {:name, "Btn"}}, %{
        "AP" => %{"N" => %{"Off" => {:ref, {8, 0}}, "Yes" => {:ref, {999, 0}}}}
      })

    assert {:error, {_, %{source: "field", operation: :fill}}} =
             Forms.fill(pdf, %{"field" => true})

    pdf =
      external_pdf(
        %{"FT" => {:name, "Btn"}, "Kids" => [{:ref, {7, 0}}, {:ref, {9, 0}}]},
        %{"AP" => %{"N" => %{"Off" => {:ref, {8, 0}}, "Yes" => {:ref, {8, 0}}}}}
      )

    {:ok, context} = Reader.read_validated(pdf)
    {:ok, widget} = Reader.dictionary(context.document, {:ref, {7, 0}})

    {:ok, pdf} =
      IncrementalWriter.write(context, [
        {9, 0,
         {:value,
          Map.put(widget, "AP", %{"N" => %{"Off" => {:ref, {8, 0}}, "Other" => {:ref, {8, 0}}}})}}
      ])

    pdf = patch_page(pdf, %{"Annots" => [{:ref, {7, 0}}, {:ref, {9, 0}}]})

    assert {:error, {:unsupported_form, %{message: message}}} =
             Forms.fill(pdf, %{"field" => true})

    assert message =~ "same export state"
  end

  test "radio fills preserve exclusive selections and flatten only the selected appearances" do
    for {flags, initial, same_selection} <- [
          {32_768, ["Same", "Off", "Off"], [0]},
          {32_768, ["Off", "Off", "Same"], [2]},
          {32_768, ["Off", "Other", "Off"], [0]},
          {33_587_200, ["Same", "Off", "Same"], [0, 2]}
        ],
        indirect? <- [false, true] do
      states =
        Enum.with_index(initial, fn state, index ->
          if indirect?, do: {:ref, {15 + index, 0}}, else: {:name, state}
        end)

      state_objects =
        if indirect?,
          do:
            Enum.with_index(initial, fn state, index ->
              {15 + index, 0, {:value, {:name, state}}}
            end),
          else: []

      source =
        external_pdf(
          %{
            "FT" => {:name, "Btn"},
            "Ff" => flags,
            "V" => {:name, Enum.find(initial, &(&1 != "Off"))},
            "Kids" => [{:ref, {7, 0}}, {:ref, {9, 0}}, {:ref, {10, 0}}]
          },
          %{
            "Rect" => [10, 10, 50, 30],
            "AS" => Enum.at(states, 0),
            "AP" => %{"N" => %{"Off" => {:ref, {8, 0}}, "Same" => {:ref, {11, 0}}}}
          }
        )

      assert {:ok, context} = Reader.read_validated(source)
      assert {:ok, widget} = Reader.dictionary(context.document, {:ref, {7, 0}})

      appearance = %{
        "Type" => {:name, "XObject"},
        "Subtype" => {:name, "Form"},
        "BBox" => [0, 0, 100, 20],
        "Resources" => %{"Font" => %{"F1" => {:ref, {14, 0}}}}
      }

      assert {:ok, source} =
               IncrementalWriter.write(
                 context,
                 state_objects ++
                   [
                     {9, 0,
                      {:value,
                       Map.merge(widget, %{
                         "Rect" => [60, 10, 100, 30],
                         "AS" => Enum.at(states, 1),
                         "AP" => %{"N" => %{"Off" => {:ref, {8, 0}}, "Other" => {:ref, {12, 0}}}}
                       })}},
                     {10, 0,
                      {:value,
                       Map.merge(widget, %{
                         "Rect" => [110, 10, 150, 30],
                         "AS" => Enum.at(states, 2),
                         "AP" => %{"N" => %{"Off" => {:ref, {8, 0}}, "Same" => {:ref, {13, 0}}}}
                       })}},
                     {11, 0, {:stream, appearance, "BT /F1 10 Tf (First) Tj ET"}},
                     {12, 0, {:stream, appearance, "BT /F1 10 Tf (Other) Tj ET"}},
                     {13, 0, {:stream, appearance, "BT /F1 10 Tf (Last) Tj ET"}},
                     {14, 0,
                      {:value,
                       %{
                         "Type" => {:name, "Font"},
                         "Subtype" => {:name, "Type1"},
                         "BaseFont" => {:name, "Helvetica"},
                         "Encoding" => {:name, "WinAnsiEncoding"}
                       }}}
                   ]
               )

      source =
        patch_page(source, %{"Annots" => [{:ref, {7, 0}}, {:ref, {9, 0}}, {:ref, {10, 0}}]})

      assert {:ok, flattened} = Forms.flatten(source)
      assert {:ok, text} = NativeElixirPdfUtilities.Text.extract(flattened, layout: false)

      expected_labels =
        Enum.zip(initial, ["First", "Other", "Last"])
        |> Enum.reject(fn {state, _label} -> state == "Off" end)
        |> Enum.map(&elem(&1, 1))

      assert String.split(text) == expected_labels

      for value <- ["Same", "Other"] do
        selected = if value == "Same", do: same_selection, else: [1]
        expected_states = for index <- 0..2, do: if(index in selected, do: value, else: "Off")
        expected_labels = Enum.map(selected, &Enum.at(["First", "Other", "Last"], &1))

        assert {:ok, filled} = Forms.fill(source, %{"field" => value})
        assert {:ok, [%{value: ^value}]} = Forms.fields(filled)
        assert {:ok, context} = Reader.read_validated(filled)
        assert {:ok, %{fields: [field]}} = FormValidator.inspect_document(context)

        assert Enum.map(field.widgets, & &1.dictionary["AS"]) ==
                 Enum.map(expected_states, &{:name, &1})

        assert {:ok, original_context} = Reader.read_validated(source)
        assert {:ok, form} = FormValidator.inspect_document(original_context)

        assert {:ok, [prepared]} =
                 FormValidator.prepare_write(
                   original_context,
                   form,
                   %{"field" => value},
                   %{},
                   :fill
                 )

        assert Enum.map(prepared.widgets, & &1.new_state) == expected_states

        assert {:ok, flattened} = Forms.flatten(filled)
        assert {:ok, direct} = Forms.fill(source, %{"field" => value}, flatten: true)

        for flat <- [flattened, direct] do
          assert {:ok, []} = Forms.fields(flat)
          assert {:ok, text} = NativeElixirPdfUtilities.Text.extract(flat, layout: false)
          assert String.split(text) == expected_labels
        end
      end
    end
  end

  test "resolves indirect Kids when pruning and bounds tree depth" do
    pdf = external_pdf()
    {:ok, context} = Reader.read_validated(pdf)
    {:ok, field} = Reader.dictionary(context.document, {:ref, {6, 0}})

    {:ok, pdf} =
      IncrementalWriter.write(context, [
        {5, 0, {:value, %{"Fields" => [{:ref, {10, 0}}]}}},
        {6, 0, {:value, Map.put(field, "Kids", {:ref, {9, 0}})}},
        {9, 0, {:value, [{:ref, {7, 0}}]}},
        {10, 0, {:value, %{"T" => {:string, "parent"}, "Kids" => {:ref, {11, 0}}}}},
        {11, 0, {:value, [{:ref, {6, 0}}]}}
      ])

    assert {:ok, flattened} = Forms.flatten(pdf)
    assert {:ok, []} = Forms.fields(flattened)
    {:ok, context} = Reader.read_validated(pdf)

    {:ok, deep} =
      IncrementalWriter.write(context, [
        {5, 0, {:value, %{"Fields" => [{:ref, {12, 0}}]}}},
        {12, 0, {:value, %{"T" => {:string, "root"}, "Kids" => [{:ref, {13, 0}}]}}},
        {13, 0, {:value, %{"T" => {:string, "branch"}, "Kids" => [{:ref, {14, 0}}]}}},
        {14, 0, {:value, %{"T" => {:string, "leaf"}, "Kids" => [{:ref, {10, 0}}]}}}
      ])

    assert {:ok, prepared} = Reader.read_validated(deep)
    Limits.install(Map.put(Limits.defaults(), :max_depth, 2))

    assert {:error, {:resource_limit_exceeded, diagnostic}} =
             FormValidator.inspect_document(prepared)

    assert diagnostic.message == "field tree exceeds max_depth"
    assert {:error, {:resource_limit_exceeded, %{message: message}}} = Forms.fields(deep)
    assert message =~ "max_depth"
  end

  test "validates field alignment and applies left, center and right placement" do
    for alignment <- [0, 1, 2] do
      pdf = external_pdf(%{"Q" => alignment})
      assert {:ok, filled} = Forms.fill(pdf, %{"field" => "X"})
      assert {:ok, [%{value: "X"}]} = Forms.fields(filled)
    end

    assert {:error, {:invalid_form, %{message: message}}} =
             Forms.fields(external_pdf(%{"Q" => 3}))

    assert message =~ "alignment"
    pdf = external_pdf()
    Limits.install(Map.put(Limits.defaults(), :max_input_bytes, 2))
    assert {:error, {:resource_limit_exceeded, _}} = Forms.fields(pdf)
  end

  test "fills repeated widgets through inherited fields and preserves unrelated annotations" do
    pdf = external_pdf()
    {:ok, context} = Reader.read_validated(pdf)
    {:ok, field} = Reader.dictionary(context.document, {:ref, {6, 0}})
    {:ok, widget} = Reader.dictionary(context.document, {:ref, {7, 0}})

    field =
      field
      |> Map.delete("FT")
      |> Map.delete("V")
      |> Map.put("Kids", [{:ref, {7, 0}}, {:ref, {9, 0}}])

    {:ok, pdf} =
      IncrementalWriter.write(context, [
        {5, 0, {:value, %{"Fields" => [{:ref, {11, 0}}]}}},
        {6, 0, {:value, field}},
        {9, 0, {:value, Map.put(widget, "Rect", [10, 50, 110, 70])}},
        {10, 0,
         {:value,
          %{
            "Type" => {:name, "Annot"},
            "Subtype" => {:name, "Text"},
            "Rect" => [150, 10, 170, 30],
            "Contents" => {:string, "Keep me"}
          }}},
        {11, 0,
         {:value,
          %{
            "T" => {:string, "group"},
            "FT" => {:name, "Tx"},
            "V" => {:ref, {12, 0}},
            "Q" => 1,
            "Kids" => [{:ref, {6, 0}}]
          }}},
        {12, 0, {:value, {:string, "Inherited"}}}
      ])

    pdf = patch_page(pdf, %{"Annots" => [{:ref, {7, 0}}, {:ref, {9, 0}}, {:ref, {10, 0}}]})

    assert {:ok, [%{name: "group.field", value: "Inherited", widgets: [_, _]}]} =
             Forms.fields(pdf)

    assert {:ok, filled} = Forms.fill(pdf, %{"group.field" => "Repeated"})
    {:ok, context} = Reader.read_validated(filled)
    {:ok, form} = FormValidator.inspect_document(context)
    [first, second] = hd(form.fields).widgets
    refute first.ap["N"] == second.ap["N"]
    assert {:ok, flat} = Forms.flatten(filled)
    assert {:ok, []} = Forms.fields(flat)
    assert {:ok, text} = NativeElixirPdfUtilities.Text.extract(flat)
    assert length(Regex.scan(~r/Repeated/, text)) == 2
    {:ok, context} = Reader.read_validated(flat)
    assert hd(context.pages).dictionary["Annots"] == [{:ref, {10, 0}}]
  end

  test "flattened appearance matrices keep small nonzero scales in valid PDF syntax" do
    {:ok, context} = Reader.read_validated(external_pdf())

    for factor <- [1, 100_000_000] do
      {:ok, pdf} =
        IncrementalWriter.write(context, [
          {8, 0,
           {:stream,
            %{
              "Type" => {:name, "XObject"},
              "Subtype" => {:name, "Form"},
              "BBox" => [0, 0, 100_000_000, 100_000_000],
              "Matrix" => [factor, 0, 0, factor, 0, 0],
              "Resources" => %{}
            }, "0 0 100000000 100000000 re f"}}
        ])

      assert {:ok, flat} = Forms.flatten(pdf)
      assert {:ok, flattened} = Reader.read_validated(flat)

      assert {:ok, contents} =
               NativeElixirPdfUtilities.Validators.PdfValidator.content_references(
                 flattened.document,
                 hd(flattened.pages).dictionary
               )

      assert {:ok, invocation} = Reader.decoded_stream(flattened.document, List.last(contents))

      assert [
               {:op, "Q"},
               {:op, "q"},
               {:real, sx},
               {:int, 0},
               {:int, 0},
               {:real, sy},
               {:real, 10.0},
               {:real, 10.0},
               {:op, "cm"},
               {:name, _},
               {:op, "Do"},
               {:op, "Q"}
             ] =
               invocation
               |> NativeElixirPdfUtilities.Tokenizer.new()
               |> NativeElixirPdfUtilities.Tokenizer.tokenize_all()

      assert sx == 100 / (100_000_000 * factor)
      assert sy == 20 / (100_000_000 * factor)
    end
  end

  test "flatten rejects unrepresentable appearance scaling with widget context" do
    assert {:ok, context} = Reader.read_validated(external_pdf())

    for bbox <- [[0, 0, 1.0e-320, 20], [0, 0, 100, 1.0e-320], [0, 0, 1.0e-100, 20]] do
      assert {:ok, pdf} =
               IncrementalWriter.write(context, [
                 {8, 0,
                  {:stream,
                   %{
                     "Type" => {:name, "XObject"},
                     "Subtype" => {:name, "Form"},
                     "BBox" => bbox,
                     "Resources" => %{}
                   }, ""}}
               ])

      assert {:ok, _} = Forms.fields(pdf)
      assert {:error, {:invalid_form, diagnostic}} = Forms.flatten(pdf)
      assert diagnostic.stage == :forms and diagnostic.operation == :flatten
      assert diagnostic.module == Forms and is_binary(diagnostic.source)
      assert diagnostic.message =~ "appearance" and diagnostic.message =~ "geometry"
    end

    assert {:ok, pdf} =
             IncrementalWriter.write(context, [
               {8, 0,
                {:stream,
                 %{
                   "Type" => {:name, "XObject"},
                   "Subtype" => {:name, "Form"},
                   "BBox" => [0, 0, 1.0e-6, 20],
                   "Resources" => %{}
                 }, ""}}
             ])

    assert {:ok, flattened} = Forms.flatten(pdf)
    assert {:ok, _} = Reader.read_validated(flattened)
  end

  test "flatten admits complete composed geometry and preserves numeric-token diagnostics" do
    assert {:ok, pdf} = Reader.read_validated(external_pdf())

    assert {:ok, token_source} =
             IncrementalWriter.write(pdf, [
               {8, 0,
                {:stream,
                 %{
                   "Type" => {:name, "XObject"},
                   "Subtype" => {:name, "Form"},
                   "BBox" => [0, 0, 1_000_000, 1_000_000],
                   "Matrix" => [1_000_000, 0, 0, 1_000_000, 0, 0],
                   "Resources" => %{}
                 }, ""}}
             ])

    limits = Limits.effective()
    Limits.install(%{limits | max_numeric_token_bytes: 12})
    assert {:error, {:resource_limit_exceeded, diagnostic}} = Forms.flatten(token_source)
    assert diagnostic.message =~ "max_numeric_token_bytes" and diagnostic.source =~ "widget"
    Limits.install(limits)
    assert {:ok, _} = Forms.flatten(token_source)

    narrow = external_pdf(%{}, %{"Rect" => [0, 0, 1.0e-323, 20]})
    assert {:error, {:invalid_form, _}} = Forms.flatten(narrow)

    Limits.install(%{limits | max_numeric_magnitude: 1.0e308})

    assert {:ok, context} =
             Reader.read_validated(external_pdf(%{}, %{"Rect" => [0, 0, 1.0e-300, 20]}))

    assert {:ok, source} =
             IncrementalWriter.write(context, [
               {8, 0,
                {:stream,
                 %{
                   "Type" => {:name, "XObject"},
                   "Subtype" => {:name, "Form"},
                   "BBox" => [0, 0, 1.0e300, 20],
                   "Matrix" => [1.0e-300, 0, 0, 1, 0, 0],
                   "Resources" => %{}
                 }, ""}}
             ])

    assert {:error, {:invalid_form, diagnostic}} = Forms.flatten(source)
    assert diagnostic.message =~ "appearance geometry"
  end

  test "expanded parent names and decoded field metadata share one inspection allowance" do
    pdf = external_pdf()
    {:ok, context} = Reader.read_validated(pdf)

    {:ok, pdf} =
      IncrementalWriter.write(context, [
        {5, 0, {:value, %{"Fields" => [{:ref, {10, 0}}]}}},
        {10, 0, {:value, %{"T" => {:string, "root"}, "Kids" => [{:ref, {6, 0}}]}}}
      ])

    limits = Limits.effective()
    Limits.install(%{limits | max_decoded_bytes: 17})
    assert {:ok, [%{name: "root.field", value: "Old"}]} = Forms.fields(pdf)
    Limits.install(%{limits | max_decoded_bytes: 13})
    assert {:error, {:resource_limit_exceeded, diagnostic}} = Forms.fields(pdf)

    assert diagnostic.stage == :forms and diagnostic.operation == :fields and
             diagnostic.module == Forms

    assert diagnostic.message =~ "max_decoded_bytes"
    assert diagnostic.source == "field"
  end

  test "choice and selection preparation preserves order and admits entries and metadata cumulatively" do
    pdf =
      external_pdf(%{
        "FT" => {:name, "Ch"},
        "Ff" => 2_097_152,
        "Opt" => [{:string, "a"}, {:string, "b"}],
        "V" => [{:string, "b"}, {:string, "a"}]
      })

    limits = Limits.effective()

    assert {:ok, context} = Reader.read_validated(pdf)
    Limits.install(%{limits | max_decoded_bytes: 11, max_entries: 5})

    assert {:ok, [%{choices: [%{value: "a"}, %{value: "b"}], value: ["b", "a"]}]} =
             with({:ok, form} <- FormValidator.inspect_document(context), do: {:ok, form.fields})

    for changed <- [
          %{limits | max_decoded_bytes: 10},
          %{limits | max_entries: 4}
        ] do
      Limits.install(changed)

      assert {:error, {:resource_limit_exceeded, diagnostic}} =
               FormValidator.inspect_document(context)

      assert diagnostic.stage == :forms and diagnostic.source in ["Opt", "V"]
    end
  end

  test "choice preparation grows linearly for shallow sibling options" do
    measure = fn count ->
      pdf =
        external_pdf(%{
          "FT" => {:name, "Ch"},
          "Opt" => Enum.map(1..count, &{:string, Integer.to_string(&1)}),
          "V" => nil
        })

      {:ok, context} = Reader.read_validated(pdf)

      Task.async(fn ->
        :erlang.garbage_collect()
        {:reductions, before} = Process.info(self(), :reductions)
        assert {:ok, _} = FormValidator.inspect_document(context)
        {:reductions, after_work} = Process.info(self(), :reductions)
        after_work - before
      end)
      |> Task.await()
    end

    measure.(1)
    small = measure.(256)
    assert measure.(1024) < small * 6
  end

  test "external list boxes respect alignment and reject widgets too small for fitted rows" do
    for alignment <- [1, 2] do
      source =
        external_pdf(%{
          "FT" => {:name, "Ch"},
          "Opt" => [{:string, "Alpha"}, {:string, "Beta"}],
          "V" => nil,
          "Q" => alignment
        })

      assert {:ok, filled} = Forms.fill(source, %{"field" => "Beta"})
      assert {:ok, _} = Forms.flatten(filled)
    end

    source =
      external_pdf(%{"FT" => {:name, "Ch"}, "Opt" => [{:string, "Alpha"}], "V" => nil}, %{
        "Rect" => [1, 1, 2, 2]
      })

    assert {:error, {:unsupported_form, diagnostic}} = Forms.fill(source, %{"field" => "Alpha"})
    assert diagnostic.operation == :fill and diagnostic.source == "field"
  end

  defp external_pdf(field \\ %{}, widget \\ %{}, form \\ %{}) do
    {:ok, pdf} = PdfWriter.render([%{size: {200.0, 200.0}, boxes: []}])
    {:ok, context} = Reader.read_validated(pdf)
    page = hd(context.pages)
    {page_id, page_gen} = page.ref
    {catalog_id, catalog_gen} = context.catalog_ref

    objects = [
      {5, 0, {:value, Map.merge(%{"Fields" => [{:ref, {6, 0}}]}, form)}},
      {6, 0,
       {:value,
        Map.merge(
          %{
            "FT" => {:name, "Tx"},
            "T" => {:string, "field"},
            "V" => if(field["FT"] == {:name, "Btn"}, do: {:name, "Off"}, else: {:string, "Old"}),
            "Kids" => [{:ref, {7, 0}}]
          },
          field
        )}},
      {7, 0,
       {:value,
        Map.merge(
          %{
            "Type" => {:name, "Annot"},
            "Subtype" => {:name, "Widget"},
            "Parent" => {:ref, {6, 0}},
            "Rect" => [10, 10, 110, 30],
            "AP" => %{"N" => {:ref, {8, 0}}}
          },
          widget
        )}},
      {8, 0,
       {:stream,
        %{
          "Type" => {:name, "XObject"},
          "Subtype" => {:name, "Form"},
          "BBox" => [0, 0, 100, 20],
          "Resources" => %{}
        }, ""}},
      {page_id, page_gen, {:value, Map.put(page.dictionary, "Annots", [{:ref, {7, 0}}])}},
      {catalog_id, catalog_gen, {:value, Map.put(context.catalog, "AcroForm", {:ref, {5, 0}})}}
    ]

    {:ok, pdf} = IncrementalWriter.write(context, objects)
    pdf
  end

  defp patch_page(pdf, patch) do
    {:ok, context} = Reader.read_validated(pdf)
    page = hd(context.pages)
    {id, gen} = page.ref

    {:ok, pdf} =
      IncrementalWriter.write(context, [{id, gen, {:value, Map.merge(page.dictionary, patch)}}])

    pdf
  end
end
