defmodule NativeElixirPdfUtilities.PageContentTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{
    Annotations,
    Forms,
    HtmlToPdf,
    Info,
    Merge,
    Stamp,
    Text,
    Transform
  }

  alias NativeElixirPdfUtilities.Pdf.{IncrementalWriter, Reader}
  alias NativeElixirPdfUtilities.TestSupport.{Paths, PdfVisualCompare}
  alias NativeElixirPdfUtilities.Validators.PdfColorValidator

  @scan "encoded-scans-and-colour.pdf"
  @forms "rotated-form-fields.pdf"

  test "extracts Unicode and horizontal and vertical positions from independently authored CJK files" do
    for {collection, value} <- ~w(japan1 gb1 cns1 korea1) |> Enum.zip(~w(日本 中文 繁體 한글)) do
      source = fixture("cjk-#{collection}.pdf")
      assert {:ok, %{pages: [horizontal, vertical]}} = Text.extract_spans(source)

      for {page, geometry} <- [
            {horizontal, [{92, 70, 112, 70}, {112, 70, 132, 70}]},
            {vertical, [{82, 87.6, 82, 107.6}, {82, 107.6, 82, 127.6}]}
          ] do
        assert Enum.map_join(page.spans, & &1.text) == value
        assert length(page.spans) == length(geometry)

        for {span, {x, y, end_x, end_y}} <- Enum.zip(page.spans, geometry) do
          assert_in_delta span.x, x, 0.001
          assert_in_delta span.y, y, 0.001
          assert_in_delta span.end_x, end_x, 0.001
          assert_in_delta span.end_y, end_y, 0.001
        end
      end

      assert Enum.all?(vertical.spans, &(&1.writing_mode == 1))
      assert {:ok, text} = Text.extract(source, layout: false)
      assert String.replace(text, ~r/\s+/u, "") == value <> value
    end
  end

  @tag :tmp_dir
  test "copies encoded scans, profile, colour spaces and transparency with pixel equality", %{
    tmp_dir: tmp
  } do
    input = fixture(@scan)
    assert {:ok, original} = Reader.read_validated(input)
    [reference] = raster(input, tmp, "original")
    assert {reference.width, reference.height} == {240, 240}

    for target <- [1, 2] do
      assert {:ok, merged} = Merge.merge([input], pdf_version: target)
      assert {:ok, selected} = Transform.pick_pages(input, [1], pdf_version: target)
      assert {:ok, stamped} = Stamp.text(input, "COPY", position: {176, 206}, pdf_version: target)

      assert {:ok, blank} =
               NativeElixirPdfUtilities.HtmlToPdf.PdfWriter.render([
                 %{size: {240, 240}, boxes: []}
               ])

      assert {:ok, overlay} = Stamp.overlay(blank, input, pdf_version: target)
      assert raster(overlay, tmp, "overlay-#{target}") == [reference]

      for {output, operation} <- [{merged, "merge"}, {selected, "pick"}, {stamped, "stamp"}] do
        assert {:ok, context} = Reader.read_validated(output)
        assert image_signature(context) == image_signature(original)
        assert {:ok, sizes} = Info.page_sizes(output)
        assert [%{width: 240.0, height: 240.0}] = sizes
        [rendered] = raster(output, tmp, "#{operation}-#{target}")

        if operation == "stamp" do
          refute rendered.pixels == reference.pixels
          # The stamp is below the scans and right of the transparency group.
          assert binary_part(rendered.pixels, 0, 186 * 240 * 3) ==
                   binary_part(reference.pixels, 0, 186 * 240 * 3)
        else
          assert rendered == reference
        end
      end
    end
  end

  test "image measurement stays with a PDF 2.0 scan and receives an exact older-target diagnostic" do
    source = fixture(@scan)
    assert {:ok, context} = Reader.read_validated(source)
    {:ref, {id, generation}} = xobjects(context)["DCT"]
    image = context.document.objects[{id, generation}]
    units = [%{"U" => {:string, "cm"}, "C" => 1}]

    measure = %{
      "Type" => {:name, "Measure"},
      "Subtype" => {:name, "RL"},
      "R" => {:string, "1 cm = 1 cm"},
      "X" => units,
      "D" => units,
      "A" => units
    }

    dictionary = Map.put(image.value, "Measure", measure)

    assert {:ok, measured} =
             IncrementalWriter.write(
               context,
               [{id, generation, {:stream, dictionary, image.stream}}],
               {2, 0}
             )

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
             Merge.merge([measured])

    assert message =~ "image /Measure"

    assert {:ok, modern} = Merge.merge([measured], pdf_version: 2)
    assert {:ok, modern} = Reader.read_validated(modern)

    assert {:ok, %{"Measure" => ^measure}} =
             Reader.dictionary(modern.document, xobjects(modern)["DCT"])
  end

  test "image version checks distinguish image-only measurement entries from unrelated dictionaries" do
    assert {:ok, context} = Reader.read_validated(fixture(@scan))
    image = %{"Subtype" => {:name, "Image"}}
    ordinary = %{"Subtype" => {:name, "Link"}, "Measure" => %{}}

    assert :ok =
             PdfColorValidator.validate_values_for_target(
               context.document,
               [ordinary, Map.put(image, "Measure", nil)],
               {1, 7},
               []
             )

    assert {:error, {:unsupported_pdf_feature, %{message: message}}} =
             PdfColorValidator.validate_values_for_target(
               context.document,
               [Map.put(image, "PtData", %{})],
               {1, 7},
               []
             )

    assert message =~ "image /PtData"

    assert {:error, {:invalid_pdf_input, _}} =
             PdfColorValidator.validate_values_for_target(
               context.document,
               [Map.put(image, "Measure", {:ref, {999, 0}})],
               {1, 7},
               []
             )
  end

  test "authors document and paginated page output intents and preserves the selected context" do
    icc = fixture("srgb.icc")

    common = %{
      icc_profile: icc,
      subtype: :GTS_PDFA1,
      output_condition_identifier: "Common",
      description: "Shared RGB"
    }

    override = %{common | output_condition_identifier: "Page", description: "Page RGB"}
    html = ~s(<p>First</p><p style="break-before:page">Second</p>)
    assert {:ok, legacy} = HtmlToPdf.render(html, output_intent: Map.to_list(common))
    assert {:ok, context} = Reader.read_validated(legacy)

    assert {:ok, %{"S" => {:name, "GTS_PDFA1"}, "Info" => {:string, "Shared RGB"}}} =
             output_intent(context, context.catalog, icc)

    assert Enum.all?(context.pages, &(not Map.has_key?(&1.dictionary, "OutputIntents")))

    assert {:error, {:unsupported_pdf_feature, %{stage: :version}}} =
             HtmlToPdf.render(html, page_output_intents: %{2 => override})

    assert {:ok, modern} =
             HtmlToPdf.render(html,
               pdf_version: 2,
               output_intent: common,
               page_output_intents: %{2 => override}
             )

    assert {:ok, context} = Reader.read_validated(modern)
    assert {:ok, %{"DestOutputProfile" => profile}} = output_intent(context, context.catalog, icc)
    assert [first, second] = context.pages
    assert first.dictionary["OutputIntents"] == nil

    assert {:ok,
            %{"DestOutputProfile" => ^profile, "OutputConditionIdentifier" => {:string, "Page"}}} =
             output_intent(context, second.dictionary, icc)

    assert {:error, {:unsupported_pdf_feature, %{stage: :version, message: message}}} =
             Transform.pick_pages(modern, [1, 2])

    assert message =~ "output intent" or message =~ "OutputIntents"
    assert {:ok, picked} = Transform.pick_pages(modern, [2])
    assert {:ok, context} = Reader.read_validated(picked)

    assert {:ok, %{"OutputConditionIdentifier" => {:string, "Page"}}} =
             output_intent(context, context.catalog, icc)

    assert {:ok, different_subtype} =
             HtmlToPdf.render(html,
               pdf_version: 2,
               output_intent: common,
               page_output_intents: %{2 => %{override | subtype: :GTS_PDFX}}
             )

    assert {:ok, context} = Reader.read_validated(different_subtype)
    assert [first, second] = context.pages
    retained = [{first.ref, 1, first.dictionary}, {second.ref, 2, second.dictionary}]

    assert {:ok, prepared} =
             PdfColorValidator.prepare_output_intents(context, retained, {2, 0}, [])

    assert Enum.map(prepared.pages[first.ref].effective, & &1.subtype) == ["GTS_PDFA1"]

    assert Enum.sort(Enum.map(prepared.pages[second.ref].effective, & &1.subtype)) ==
             ["GTS_PDFA1", "GTS_PDFX"]

    assert {:ok, edited} = Stamp.text(modern, "proof", pdf_version: 2)
    assert {:ok, context} = Reader.read_validated(edited)

    assert {:ok, %{"OutputConditionIdentifier" => {:string, "Common"}}} =
             output_intent(context, context.catalog, icc)

    assert {:ok, %{"OutputConditionIdentifier" => {:string, "Page"}}} =
             output_intent(context, List.last(context.pages).dictionary, icc)
  end

  test "rejects malformed output intents and incorrect page numbers with diagnostics" do
    valid = %{
      icc_profile: fixture("srgb.icc"),
      subtype: "ISO_PDFE1",
      output_condition_identifier: "Test"
    }

    assert {:ok, _} =
             HtmlToPdf.render("<p>Page</p>",
               output_intent: Map.put(valid, :registry_name, "https://www.color.org")
             )

    for intent <- [
          :invalid,
          %{valid | subtype: "Vendor"} |> Map.put(:description, "Test"),
          %{valid | output_condition_identifier: ""},
          valid,
          %{valid | icc_profile: "invalid"} |> Map.put(:description, "Test")
        ] do
      assert {:error, {:invalid_options, %{stage: :output_intent}}} =
               HtmlToPdf.render("<p>Page</p>", output_intent: intent)
    end

    <<header::binary-size(136), _offset::32, tail::binary>> = valid.icc_profile

    invalid_tags =
      %{valid | icc_profile: header <> <<0::32>> <> tail} |> Map.put(:description, "Test")

    for {pages, source} <- [
          {[page: valid], nil},
          {%{2 => valid}, nil},
          {%{1 => invalid_tags}, "page 1"}
        ] do
      assert {:error, {:invalid_options, %{stage: :output_intent} = diagnostic}} =
               HtmlToPdf.render("<p>Page</p>", pdf_version: 2, page_output_intents: pages)

      assert diagnostic[:source] == source
    end
  end

  @tag :tmp_dir
  test "authors and edits each supported annotation with visible normal appearances", %{
    tmp_dir: tmp
  } do
    assert {:ok, blank} =
             NativeElixirPdfUtilities.HtmlToPdf.PdfWriter.render([
               %{size: {240, 240}, boxes: []},
               %{size: {240, 240}, boxes: []}
             ])

    for version <- [1, 2] do
      opts = [pdf_version: version]
      [clean | _] = raster(blank, tmp, "clean-#{version}")

      {annotated, refs} =
        [:text, :reply, :highlight, :underline, :strikeout, :stamp]
        |> Enum.with_index()
        |> Enum.reduce({blank, []}, fn {type, index}, {pdf, refs} ->
          left = 12 + rem(index, 2) * 102
          bottom = 20 + div(index, 2) * 56
          rect = [left, bottom, left + 84, bottom + 25]
          fields = %{type: type, rect: rect, contents: "Note é #{index}", author: "A. Reader"}
          fields = if type == :reply, do: Map.put(fields, :reply_to, hd(refs)), else: fields
          fields = if type == :stamp, do: Map.put(fields, :name, "Approved"), else: fields
          assert {:ok, edited} = Annotations.add(pdf, 1, fields, opts)
          assert {:ok, current} = Annotations.list(edited, page: 1)
          assert %{reference: reference, type: ^type, rect: ^rect} = List.last(current)

          {[edited_page | _], [before | _]} =
            {raster(edited, tmp, "#{type}-#{version}"),
             if(pdf == blank, do: [clean], else: raster(pdf, tmp, "before-#{type}-#{version}"))}

          refute edited_page.pixels == before.pixels
          {edited, refs ++ [reference]}
        end)

      assert {:ok, [%{reference: first}, %{reply_to: first} | _]} = Annotations.list(annotated)
      assert {:ok, []} = Annotations.list(annotated, page: 2)

      assert {:error, {:invalid_options, %{message: message}}} =
               Annotations.add(
                 annotated,
                 2,
                 %{type: :reply, reply_to: first, rect: [10, 10, 30, 30]},
                 opts
               )

      assert message =~ "same page"

      stamp = List.last(refs)

      assert {:ok, text_edited} =
               Annotations.update(annotated, first, %{contents: "Revised", author: nil}, opts)

      assert appearance_of(text_edited, first) == appearance_of(annotated, first)

      assert {:ok, visually_edited} =
               Annotations.update(text_edited, stamp, %{name: "Draft", color: [0, 0, 1]}, opts)

      refute appearance_of(visually_edited, stamp) == appearance_of(text_edited, stamp)

      assert {:ok, [%{reference: ^first, contents: "Revised", author: nil} | _] = records} =
               Annotations.list(visually_edited)

      assert List.last(records).name == "Draft"

      assert {:ok, reordered} = Transform.pick_pages(visually_edited, [2, 1], opts)

      assert {:ok, [%{page: 2, reference: parent}, %{page: 2, reply_to: parent} | _]} =
               Annotations.list(reordered)
    end
  end

  test "adding and updating annotations diagnose malformed colors" do
    source = File.read!(Paths.fixture("pdf_reader/classic-xref.pdf"))
    note = %{type: :text, rect: [0, 0, 10, 10]}
    assert {:ok, annotated} = Annotations.add(source, 1, note)
    assert {:ok, [%{reference: ref}]} = Annotations.list(annotated)

    for malformed <- [
          [0.5 | :tail],
          [0, 1, 0, 1 | :tail],
          [0, 0, 0, 0, 0],
          [0.4, 0.5],
          [-0.1],
          [1.1]
        ] do
      assert {:error, {:invalid_options, %{stage: :annotation, message: message}}} =
               Annotations.add(source, 1, Map.put(note, :color, malformed))

      assert {:error, {:invalid_options, %{stage: :annotation, message: ^message}}} =
               Annotations.update(annotated, ref, %{color: malformed})
    end
  end

  test "validates annotation edit options and supplies an appearance when upgrading a legacy note" do
    assert {:ok, source} =
             NativeElixirPdfUtilities.HtmlToPdf.PdfWriter.render([%{size: {100, 100}, boxes: []}])

    assert {:ok, context} = Reader.read_validated(source)
    [page] = context.pages
    {page_id, page_generation} = page.ref
    id = context.document.trailer["Size"]
    ref = {:ref, {id, 0}}

    note = %{
      "Type" => {:name, "Annot"},
      "Subtype" => {:name, "Text"},
      "Rect" => [10, 10, 25, 25],
      "Contents" => {:hex, <<0xEF, 0xBB, 0xBF, "Hello">>}
    }

    assert {:ok, legacy} =
             IncrementalWriter.write(context, [
               {id, 0, {:value, note}},
               {page_id, page_generation, {:value, Map.put(page.dictionary, "Annots", [ref])}}
             ])

    assert {:ok, [%{reference: ^ref, contents: "ï»¿Hello"}]} = Annotations.list(legacy)

    assert {:error, {:unsupported_pdf_feature, %{stage: :version}}} =
             Annotations.update(legacy, ref, %{}, pdf_version: 2)

    assert {:ok, upgraded} =
             Annotations.update(legacy, ref, %{contents: "ï»¿Hello"}, pdf_version: 2)

    assert {:ok, [%{contents: "ï»¿Hello"}]} = Annotations.list(upgraded)
    assert %{"BBox" => [0, 0, 15, 15]} = appearance_of(upgraded, ref)

    assert {:error, {:invalid_options, _}} = Annotations.list(source, page: 0)
    assert {:error, {:invalid_options, _}} = Annotations.list(source, page: 2)
    assert {:error, {:invalid_options, _}} = Annotations.update(legacy, nil, %{})
    assert {:error, {:invalid_options, _}} = Annotations.update(legacy, {:ref, {999, 0}}, %{})

    assert {:error, {:invalid_options, _}} =
             Annotations.update(upgraded, ref, %{contents: <<255>>}, pdf_version: 2)

    for options <- [
          nil,
          %{type: :text, rect: [0, 0, 10, 10], typo: true},
          %{type: :note, rect: [0, 0, 10, 10]},
          %{type: :reply, rect: [0, 0, 10, 10]},
          %{type: :text, rect: [0, 0, 10, 10], reply_to: ref},
          %{type: :text, rect: [10, 0, 0, 10]},
          %{type: :text},
          %{type: :text, rect: [0, 0, 10, 10], color: [0, 0, 2]},
          %{type: :text, rect: [0, 0, 10, 10], color: :black},
          %{type: :text, rect: [0, 0, 10, 10], author: <<255>>},
          %{type: :stamp, rect: [0, 0, 10, 10], name: "Custom"},
          %{type: :underline, rect: [0, 0, 10, 10], quad_points: [0, 0, 10, 10, 10, 0, 0, 10]},
          %{type: :highlight, rect: [0, 0, 10, 10], quad_points: [0, 0, 11, 0, 10, 10, 0, 10]},
          %{type: :text, rect: [0, 0, 10, 10], quad_points: []}
        ] do
      assert {:error, {:invalid_options, %{stage: :annotation}}} =
               Annotations.add(source, 1, options)
    end

    assert {:ok, stamp} = Annotations.add(source, 1, %{type: :stamp, rect: [0, 0, 50, 12]})
    assert {:ok, [%{name: "Draft"}]} = Annotations.list(stamp)

    assert {:ok, with_quad} =
             Annotations.add(stamp, 1, %{
               type: :highlight,
               rect: [1, 2, 12, 22],
               quad_points: [2, 3, 9, 4, 11, 18, 4, 17]
             })

    assert {:ok, [_, %{quad_points: [2, 3, 9, 4, 11, 18, 4, 17]}]} = Annotations.list(with_quad)

    assert {:ok, direct} =
             IncrementalWriter.write(context, [
               {page_id, page_generation,
                {:value,
                 Map.put(page.dictionary, "Annots", [note, %{"Subtype" => {:name, "Link"}}, %{}])}}
             ])

    assert {:ok, [%{reference: nil, type: :text}]} = Annotations.list(direct)

    for malformed <- [
          false,
          {:ref, {id + 3, 0}},
          [1],
          [Map.put(note, "Contents", {:ref, {id + 3, 0}})],
          [Map.put(note, "Contents", true)],
          [Map.put(note, "Contents", {:hex, <<0xFE, 0xFF, 0xD8>>})]
        ] do
      assert {:ok, bad} =
               IncrementalWriter.write(context, [
                 {page_id, page_generation,
                  {:value, Map.put(page.dictionary, "Annots", malformed)}}
               ])

      assert {:error, {:invalid_pdf_input, %{operation: :list}}} = Annotations.list(bad)
    end
  end

  @tag :tmp_dir
  test "keeps a grayscale note's color when moving it or upgrading its text", %{tmp_dir: tmp} do
    assert {:ok, blank} =
             NativeElixirPdfUtilities.HtmlToPdf.PdfWriter.render([%{size: {100, 100}, boxes: []}])

    assert {:ok, context} = Reader.read_validated(blank)
    [page] = context.pages
    {page_id, generation} = page.ref
    id = context.document.trailer["Size"]
    ref = {:ref, {id, 0}}
    color_ref = {:ref, {id + 1, 0}}

    note = %{
      "Type" => {:name, "Annot"},
      "Subtype" => {:name, "Text"},
      "P" => {:ref, page.ref},
      "Rect" => [10, 10, 40, 40],
      "Contents" => {:string, "Original"},
      "C" => color_ref
    }

    assert {:ok, legacy} =
             IncrementalWriter.write(context, [
               {id, 0, {:value, note}},
               {id + 1, 0, {:value, [{:ref, {id + 2, 0}}]}},
               {id + 2, 0, {:value, 0.65}},
               {page_id, generation, {:value, Map.put(page.dictionary, "Annots", [ref])}}
             ])

    assert {:ok, [%{color: [0.65], reference: ^ref}]} = Annotations.list(legacy)

    assert {:ok, moved} = Annotations.update(legacy, ref, %{rect: [45, 45, 75, 75]})

    assert {:ok, upgraded} =
             Annotations.update(legacy, ref, %{contents: "Revised"}, pdf_version: 2)

    assert {:ok, [%{color: [0.65], rect: [45, 45, 75, 75], contents: "Original"}]} =
             Annotations.list(moved)

    assert {:ok, "2.0"} = Info.version(upgraded)
    assert {:ok, [%{color: [0.65], contents: "Revised"}]} = Annotations.list(upgraded)

    for {pdf, x, y, label} <- [{moved, 60, 31, "moved"}, {upgraded, 25, 66, "upgraded"}] do
      assert {:ok, opened} = Reader.read_validated(pdf)

      assert {:ok, %{"AP" => %{"N" => normal}, "C" => ^color_ref}} =
               Reader.dictionary(opened.document, ref)

      assert {:ok, "q\n0.65 g 0.65 G\n" <> _} = Reader.decoded_stream(opened.document, normal)

      [image] = raster(pdf, tmp, label)
      assert <<gray, gray, gray>> = binary_part(image.pixels, (y * image.width + x) * 3, 3)
      assert gray in 160..172
    end

    for {type, color} <- [{:text, []}, {:highlight, []}, {:stamp, [0, 0.4, 0.7, 0]}] do
      assert {:ok, authored} =
               Annotations.add(blank, 1, %{type: type, rect: [5, 5, 80, 25], color: color})

      assert {:ok, [%{color: ^color, reference: annotation}]} = Annotations.list(authored)
      assert {:ok, opened} = Reader.read_validated(authored)
      assert {:ok, %{"AP" => %{"N" => normal}}} = Reader.dictionary(opened.document, annotation)
      assert {:ok, data} = Reader.decoded_stream(opened.document, normal)

      case type do
        :text -> assert data =~ " re S"
        :highlight -> assert data == "q\nQ\n"
        :stamp -> assert data =~ "0 0.4 0.7 0 k"
      end
    end
  end

  @tag :tmp_dir
  test "fills and flattens independent rotated widgets, comb fields and editable choices", %{
    tmp_dir: tmp
  } do
    form = fixture(@forms)
    values = %{"code" => "AB3", "selection" => "Typed choice", "plain" => "Rotated"}

    for version <- [1, 2] do
      opts = [pdf_version: version]
      assert {:ok, filled} = Forms.fill(form, values, opts)
      assert {:ok, fields} = Forms.fields(filled)
      assert Map.new(fields, &{&1.name, &1.value}) == values

      assert {:ok, context} = Reader.read_validated(filled)
      assert {:ok, acro_form} = Reader.dictionary(context.document, context.catalog["AcroForm"])
      [first_field, second_field, third_field] = acro_form["Fields"]

      assert {:ok, %{"Kids" => [normal, rotated]}} =
               Reader.dictionary(context.document, first_field)

      assert {:ok, %{"Kids" => [combo], "I" => nil}} =
               Reader.dictionary(context.document, second_field)
               |> then(fn {:ok, dict} -> {:ok, Map.put_new(dict, "I", nil)} end)

      assert {:ok, %{"Kids" => [twisted]}} = Reader.dictionary(context.document, third_field)

      assert {"BBox", [0, 0, 140, 30]} in appearance_of(filled, normal)
      assert {"Matrix", [0, 1, -1, 0, 34, 0]} in appearance_of(filled, rotated)
      assert {"Matrix", [-1, 0, 0, -1, 170, 30]} in appearance_of(filled, combo)
      assert {"Matrix", [0, -1, 1, 0, 0, 150]} in appearance_of(filled, twisted)

      assert {:ok, flat} = Forms.flatten(filled, opts)
      assert {:ok, []} = Forms.fields(flat)
      assert {:ok, flat_text} = Text.extract(flat, layout: false)
      assert flat_text =~ "Typed choice"
      for label <- ~w(A B 3), do: assert(flat_text =~ label)

      original_render = raster(form, tmp, "forms-input")
      filled_render = raster(filled, tmp, "forms-#{version}")
      refute original_render == filled_render
      assert raster(flat, tmp, "forms-flat-#{version}") == filled_render
    end

    assert {:error, {:unsupported_pdf_feature, %{stage: :version}}} =
             Forms.fill(form, %{"code" => "AB3"}, pdf_version: 2)

    assert {:ok, declared} = Forms.fill(form, %{"selection" => "A"})
    assert {:ok, fields} = Forms.fields(declared)
    assert %{value: "A"} = Enum.find(fields, &(&1.name == "selection"))
    assert {:ok, flat} = Forms.flatten(declared, fields: ["selection"])
    assert {:ok, "Alpha"} = Text.extract(flat, layout: false)

    assert {:error, {:invalid_form_value, %{source: "selection"}}} =
             Forms.fill(form, %{"selection" => ["A"]})

    assert {:error, {:invalid_form_value, %{source: "code"}}} =
             Forms.fill(form, %{"code" => "Too long"})
  end

  defp appearance_of(pdf, ref) do
    assert {:ok, context} = Reader.read_validated(pdf)
    assert {:ok, %{"AP" => %{"N" => {:ref, key}}}} = Reader.dictionary(context.document, ref)
    context.document.objects[key].value
  end

  defp image_signature(context) do
    for key <- ~w(DCT Fax JBIG JPX Indexed Soft Blend), into: %{} do
      {:ref, reference} = xobjects(context)[key]
      object = context.document.objects[reference]
      {key, {object.stream, content_value(context.document, object.value)}}
    end
  end

  defp content_value(document, value) do
    case value do
      {:ref, key} ->
        object = document.objects[key]
        {object.stream, content_value(document, object.value)}

      dictionary when is_map(dictionary) ->
        Map.new(dictionary, fn {key, value} -> {key, content_value(document, value)} end)

      array when is_list(array) ->
        Enum.map(array, &content_value(document, &1))

      value ->
        value
    end
  end

  defp xobjects(context) do
    [page] = context.pages
    assert {:ok, resources} = Reader.dictionary(context.document, page.dictionary["Resources"])
    assert {:ok, xobjects} = Reader.dictionary(context.document, resources["XObject"])
    xobjects
  end

  defp output_intent(context, owner, bytes) do
    assert {:ok, [intent]} = Reader.resolve(context.document, owner["OutputIntents"])

    assert {:ok, %{"DestOutputProfile" => profile} = dictionary} =
             Reader.dictionary(context.document, intent)

    assert {:ok, %{"N" => 3}} = Reader.dictionary(context.document, profile)
    assert {:ok, ^bytes} = Reader.decoded_stream(context.document, profile)
    {:ok, dictionary}
  end

  defp raster(pdf, tmp, key),
    do: PdfVisualCompare.rasterize_pdf!(pdf, artifact_dir: Path.join(tmp, key))

  defp fixture(name), do: File.read!(Paths.fixture("pdf_page_content/#{name}"))
end
