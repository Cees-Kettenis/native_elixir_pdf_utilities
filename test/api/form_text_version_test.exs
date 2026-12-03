defmodule NativeElixirPdfUtilities.FormTextVersionTest do
  use ExUnit.Case, async: true

  alias NativeElixirPdfUtilities.{Forms, Info, Merge, Split, Transform}
  alias NativeElixirPdfUtilities.Pdf.{IncrementalWriter, InfoCodec, Reader}
  alias NativeElixirPdfUtilities.Validators.FormValidator

  @marked {:hex, <<0xEF, 0xBB, 0xBF, "état">>}
  @legacy "ï»¿Ã©tat"
  @appearance "0 0 10 10 re f"

  test "rebuilds preserve inherited text, choice selections and their defaults in both directions" do
    for {version, target, text} <- [{"2.0", 1, "état"}, {"1.7", 2, @legacy}] do
      source = form_pdf(version)
      assert_values(source, text, @marked)
      assert {:ok, picked} = Transform.pick_pages(source, [1], pdf_version: target)
      assert {:ok, merged} = Merge.merge([source], pdf_version: target)
      assert {:ok, [split]} = Split.by_page(source, pdf_version: target)

      for output <- [picked, merged, split] do
        assert_values(output, text, utf16(text))
      end
    end
  end

  test "same-version rebuilds and UTF-16 values preserve their string bytes" do
    for {version, target, text} <- [{"2.0", 2, "état"}, {"1.7", 1, @legacy}] do
      assert {:ok, output} = Transform.pick_pages(form_pdf(version), [1], pdf_version: target)
      assert_values(output, text, @marked)
    end

    assert {:ok, output} = Transform.pick_pages(form_pdf("2.0", utf16("état")), [1])
    assert_values(output, "état", utf16("état"))
  end

  test "incremental upgrades preserve untouched field values and edits made in the same revision" do
    source = form_pdf("1.7")
    assert {:ok, upgraded} = Info.put(source, %{}, pdf_version: 2)
    assert binary_part(upgraded, 0, byte_size(source)) == source
    assert {:ok, "2.0"} = Info.version(upgraded)
    assert_values(upgraded, @legacy, utf16(@legacy))

    assert {:ok, filled} = Forms.fill(source, %{"group.text" => "Edited"}, pdf_version: 2)
    assert {:ok, [text, choice, _button]} = Forms.fields(filled)
    assert text.value == "Edited"
    assert choice.value == [@legacy]
    assert {:ok, context} = Reader.read_validated(filled)
    assert {:ok, %{fields: [field | _]}} = FormValidator.inspect_document(context)
    assert {:ok, default} = Reader.resolve(context.document, field.effective["DV"])
    assert default == utf16(@legacy)
  end

  test "incremental upgrades also convert inherited form-level defaults" do
    source = form_pdf("1.7", @marked, %{"DV" => @marked})
    assert {:ok, upgraded} = Info.put(source, %{}, pdf_version: 2)
    assert {:ok, context} = Reader.read_validated(upgraded)
    assert {:ok, form} = Reader.dictionary(context.document, context.catalog["AcroForm"])
    assert form["DV"] == utf16(@legacy)
  end

  test "malformed retained defaults and field trees return diagnostics before writing" do
    source = form_pdf("2.0", @marked, %{"DV" => {:hex, <<0xEF, 0xBB, 0xBF, 0xFF>>}})
    assert {:error, {:invalid_form, %{message: message}}} = Transform.pick_pages(source, [1])
    assert message =~ "/DV"

    source = form_pdf("1.7", @marked, %{"Opt" => [[[@marked]]]})
    assert {:error, {:invalid_form, %{message: message}}} = Info.put(source, %{}, pdf_version: 2)
    assert message =~ "/Opt"

    for form <- [
          %{"Fields" => 1},
          %{"Fields" => [ref(4), ref(4)]},
          %{"Fields" => [ref(99)]},
          %{"DV" => [ref(99)]}
        ] do
      source = form_pdf("1.7", @marked, form)
      assert {:error, {reason, _}} = Info.put(source, %{}, pdf_version: 2)
      assert reason in [:invalid_form, :invalid_pdf_input]
    end
  end

  test "field names use the effective source version while signature contents stay opaque" do
    source = form_pdf("1.7")
    assert {:ok, context} = Reader.read_validated(source)
    signature = %{"Contents" => @marked}
    field = %{"T" => @marked, "FT" => {:name, "Sig"}, "DV" => signature}
    assert {:ok, source} = IncrementalWriter.write(context, [{7, 0, {:value, field}}])
    assert {:ok, fields} = Forms.fields(source)
    assert List.last(fields).name == @legacy
    assert {:ok, upgraded} = Info.put(source, %{}, pdf_version: 2)
    assert {:ok, fields} = Forms.fields(upgraded)
    assert List.last(fields).name == @legacy
    assert {:ok, context} = Reader.read_validated(upgraded)
    assert {:ok, %{"DV" => ^signature}} = Reader.dictionary(context.document, ref(7))
  end

  test "reset and submit actions target the same fields across rebuilds and incremental upgrades" do
    for {version, target, expected} <- [{"2.0", 1, "état"}, {"1.7", 2, @legacy}] do
      source = form_actions_pdf(version)
      assert_form_actions(source, expected)
      assert {:ok, picked} = Transform.pick_pages(source, [1], pdf_version: target)
      assert {:ok, merged} = Merge.merge([source], pdf_version: target)
      assert {:ok, [split]} = Split.by_page(source, pdf_version: target)
      for output <- [picked, merged, split], do: assert_form_actions(output, expected)

      if target == 2 do
        assert {:ok, upgraded} = Info.put(source, %{}, pdf_version: 2)
        assert_form_actions(upgraded, expected)
        assert {:ok, ctx} = Reader.read_validated(upgraded)
        assert ctx.catalog["OpenAction"] == ref(14)
        assert {:ok, targets} = Reader.resolve(ctx.document, ctx.catalog["AA"]["WC"]["Fields"])
        assert [target_name, _] = targets
        assert text_entry(ctx, target_name) == expected
        [_, js_action] = ctx.catalog["Names"]["JavaScript"]["Names"]
        assert {:ok, [js_name, _]} = Reader.resolve(ctx.document, js_action["Next"]["Fields"])
        assert text_entry(ctx, js_name) == expected
      end
    end
  end

  test "merging two forms keeps named reset and submit actions with their own input" do
    source = form_actions_pdf("2.0")

    for options <- [[], [pdf_version: 2]] do
      assert {:ok, merged} = Merge.merge([source, source], options)
      assert {:ok, ctx} = Reader.read_validated(merged)
      assert {:ok, form} = Reader.dictionary(ctx.document, ctx.catalog["AcroForm"])

      for {{page, [field_ref, button_ref]}, index} <-
            Enum.zip(ctx.pages, Enum.chunk_every(form["Fields"], 2)) |> Enum.with_index(1) do
        [^field_ref, link_ref] = page.dictionary["Annots"]
        assert {:ok, field} = Reader.dictionary(ctx.document, field_ref)
        assert {:ok, link} = Reader.dictionary(ctx.document, link_ref)
        name = "état_#{index}"
        assert text_entry(ctx, field["T"]) == name

        for entry <- [link["A"], page.dictionary["AA"]["O"] | field["AA"]["U"]["Next"]] do
          assert {:ok, action} = Reader.dictionary(ctx.document, entry)
          assert {:ok, targets} = Reader.resolve(ctx.document, action["Fields"])

          if action["Flags"] == 5 do
            # Both local fields were excluded, so this action must select none.
            assert Enum.sort(Enum.map(targets, &text_entry(ctx, &1))) ==
                     ["check_1", "check_2", "état_1", "état_2"]
          else
            assert targets == [field_ref, button_ref]
          end
        end
      end
    end
  end

  test "current values stored in compressed streams survive inspection, filling and conversion" do
    source = form_actions_pdf("2.0")
    assert {:ok, ctx} = Reader.read_validated(source)
    assert {:ok, field} = Reader.dictionary(ctx.document, ref(5))

    assert {:ok, source} =
             IncrementalWriter.write(ctx, [
               {5, 0, {:value, field |> Map.delete("AA") |> Map.put("V", ref(12))}}
             ])

    assert {:ok, [%{value: "état"} | _]} = Forms.fields(source)
    assert {:ok, rebuilt} = Transform.pick_pages(source, [1])
    assert {:ok, [%{value: "état"} | _]} = Forms.fields(rebuilt)
    assert {:ok, filled} = Forms.fill(rebuilt, %{"état" => "New"})
    assert {:ok, [%{value: "New"} | _]} = Forms.fields(filled)
  end

  test "unreadable text streams and malformed named targets diagnose the conversion" do
    assert {:ok, ctx} = Reader.read_validated(form_actions_pdf("2.0"))

    for {dictionary, bytes, reason} <- [
          {%{"Filter" => {:name, "FlateDecode"}}, "invalid", :invalid_pdf_input},
          {%{"F" => {:string, "external.dat"}}, "", :unsupported_pdf_feature},
          {%{}, <<239, 187, 191, 255>>, :invalid_form}
        ] do
      assert {:ok, source} = IncrementalWriter.write(ctx, [{12, 0, {:stream, dictionary, bytes}}])
      assert {:error, {^reason, _}} = Transform.pick_pages(source, [1])
    end

    assert {:ok, source} = IncrementalWriter.write(ctx, [{16, 0, {:value, [ref(99)]}}])
    assert {:error, {:invalid_pdf_input, _}} = Transform.pick_pages(source, [1])
  end

  defp form_actions_pdf(version) do
    assert {:ok, ctx} = Reader.read_validated(form_pdf(version))
    assert {:ok, widget} = Reader.dictionary(ctx.document, ref(5))
    assert {:ok, form} = Reader.dictionary(ctx.document, ref(11))
    form = Map.put(form, "DV", @marked)
    [page] = ctx.pages
    reset = %{"S" => {:name, "ResetForm"}, "Fields" => ref(16), "Flags" => 0}

    submit = %{
      "S" => {:name, "SubmitForm"},
      "F" => %{"FS" => {:name, "URL"}, "F" => {:string, "https://example.invalid/form"}},
      "Fields" => ref(16),
      "Flags" => 4
    }

    chain = %{
      "S" => {:name, "URI"},
      "URI" => {:string, "https://example.org"},
      "Next" => [ref(14), submit, ref(15)]
    }

    private = %{"S" => {:name, "ResetForm"}, "Fields" => [@marked]}

    link = %{
      "Type" => {:name, "Annot"},
      "Subtype" => {:name, "Link"},
      "Rect" => [0, 12, 10, 22],
      "A" => reset
    }

    # The merged field/widget owns its partial name. The reset link uses the
    # fully qualified name, and another field is targeted by indirect reference.
    widget =
      widget
      |> Map.delete("Parent")
      |> Map.merge(%{
        "T" => @marked,
        "FT" => {:name, "Tx"},
        "V" => {:string, "Current"},
        "DV" => ref(12),
        "AA" => %{"U" => chain}
      })

    page =
      Map.merge(page.dictionary, %{
        "Annots" => [ref(5), ref(13)],
        "SharedStream" => ref(12),
        "Private" => private,
        "AA" => %{"O" => ref(14)}
      })

    catalog =
      Map.merge(ctx.catalog, %{"OpenAction" => ref(14), "AA" => %{"WC" => reset}})

    js = %{"S" => {:name, "JavaScript"}, "JS" => {:string, ""}, "Next" => reset}
    catalog = Map.put(catalog, "Names", %{"JavaScript" => %{"Names" => [{:string, "start"}, js]}})

    assert {:ok, source} =
             IncrementalWriter.write(ctx, [
               {1, 0, {:value, catalog}},
               {3, 0, {:value, page}},
               {5, 0, {:value, widget}},
               {11, 0, {:value, Map.put(form, "Fields", [ref(5), ref(7)])}},
               {12, 0,
                {:stream, %{"Filter" => {:name, "FlateDecode"}}, :zlib.compress(elem(@marked, 1))}},
               {13, 0, {:value, link}},
               {14, 0, {:value, reset}},
               {15, 0, {:value, Map.put(submit, "Flags", 5)}},
               {16, 0, {:value, [ref(9), ref(7)]}}
             ])

    source
  end

  defp assert_form_actions(pdf, expected) do
    assert {:ok, [%{name: ^expected, value: "Current"}, %{name: "check"}]} = Forms.fields(pdf)
    assert {:ok, ctx} = Reader.read_validated(pdf)
    [page] = ctx.pages
    [widget_ref, link_ref] = page.dictionary["Annots"]
    assert {:ok, widget} = Reader.dictionary(ctx.document, widget_ref)
    assert {:ok, link} = Reader.dictionary(ctx.document, link_ref)
    assert text_entry(ctx, widget["DV"]) == expected
    assert {:ok, form} = Reader.dictionary(ctx.document, ctx.catalog["AcroForm"])
    assert text_entry(ctx, form["DV"]) == expected
    assert [^widget_ref, button_ref] = form["Fields"]
    [chained, include, exclude] = widget["AA"]["U"]["Next"]
    reset_actions = [link["A"], chained, page.dictionary["AA"]["O"]]

    actions =
      Enum.map(reset_actions, &{&1, "ResetForm", 0}) ++
        [{include, "SubmitForm", 4}, {exclude, "SubmitForm", 5}]

    for {entry, kind, flags} <- actions do
      assert {:ok, %{"S" => {:name, ^kind}, "Fields" => fields, "Flags" => ^flags} = action} =
               Reader.dictionary(ctx.document, entry)

      if kind == "SubmitForm" do
        assert action["F"] == %{
                 "FS" => {:name, "URL"},
                 "F" => {:string, "https://example.invalid/form"}
               }
      end

      assert {:ok, [target, ^button_ref]} = Reader.resolve(ctx.document, fields)
      assert text_entry(ctx, target) == text_entry(ctx, widget["T"])
    end

    assert page.dictionary["Private"]["Fields"] == [@marked]
    assert {:ok, bytes} = Reader.decoded_stream(ctx.document, page.dictionary["SharedStream"])
    assert bytes == elem(@marked, 1)
  end

  defp text_entry(ctx, entry) do
    assert {:ok, value} = Reader.resolve(ctx.document, entry)

    bytes =
      case value do
        {kind, bytes} when kind in [:hex, :string] ->
          bytes

        dictionary when is_map(dictionary) ->
          assert {:ok, bytes} = Reader.decoded_stream(ctx.document, entry)
          bytes
      end

    assert {:ok, text} = InfoCodec.decode_text_for_version(bytes, ctx.declaration.version)
    text
  end

  defp assert_values(pdf, text, encoded) do
    assert {:ok, [text_field, choice, button]} = Forms.fields(pdf)
    assert %{name: "group.text", value: ^text} = text_field
    assert %{value: [^text], choices: [%{value: ^text, label: ^text}]} = choice
    assert %{type: :checkbox, value: true} = button
    assert {:ok, context} = Reader.read_validated(pdf)
    assert {:ok, %{fields: [field, choice, button]}} = FormValidator.inspect_document(context)

    for key <- ["V", "DV"] do
      assert {:ok, ^encoded} = Reader.resolve(context.document, field.effective[key])
      assert {:ok, [entry]} = Reader.resolve(context.document, choice.effective[key])
      assert {:ok, ^encoded} = Reader.resolve(context.document, entry)
      assert button.effective[key] == {:name, "Yes"}
    end

    assert [widget] = field.widgets
    assert {:ok, @appearance} = Reader.decoded_stream(context.document, widget.ap["N"])
    # An unrelated byte string shares the input's value object.
    [page] = context.pages
    assert {:ok, @marked} = Reader.resolve(context.document, page.dictionary["PrivateBytes"])
  end

  defp form_pdf(version, value \\ @marked, form_patch \\ %{}) do
    form = Map.merge(%{"Fields" => Enum.map([4, 6, 7], &ref/1)}, form_patch)

    objects = [
      %{"Type" => {:name, "Catalog"}, "Pages" => ref(2), "AcroForm" => ref(11)},
      %{"Type" => {:name, "Pages"}, "Kids" => [ref(3)], "Count" => 1},
      %{
        "Type" => {:name, "Page"},
        "Parent" => ref(2),
        "Annots" => [ref(5)],
        "Resources" => %{},
        "MediaBox" => [0, 0, 100, 100],
        "PrivateBytes" => if(value == @marked, do: ref(9), else: ref(10))
      },
      %{
        "T" => {:string, "group"},
        "FT" => {:name, "Tx"},
        "Kids" => [ref(5)],
        "V" => ref(9),
        "DV" => ref(9)
      },
      %{
        "T" => {:string, "text"},
        "Parent" => ref(4),
        "Type" => {:name, "Annot"},
        "Subtype" => {:name, "Widget"},
        "Rect" => [0, 0, 10, 10],
        "AP" => %{"N" => ref(8)}
      },
      %{
        "T" => {:string, "choice"},
        "FT" => {:name, "Ch"},
        "Ff" => 2_097_152,
        "V" => [ref(9)],
        "DV" => [ref(9)],
        "Opt" => [[ref(9), ref(9)]]
      },
      %{
        "T" => {:string, "check"},
        "FT" => {:name, "Btn"},
        "V" => {:name, "Yes"},
        "DV" => {:name, "Yes"}
      },
      {:stream,
       %{
         "Type" => {:name, "XObject"},
         "Subtype" => {:name, "Form"},
         "BBox" => [0, 0, 10, 10],
         "Resources" => %{}
       }, @appearance},
      value,
      @marked,
      form
    ]

    entries =
      Enum.with_index(objects, 1)
      |> Enum.map(fn {value, id} ->
        body = if match?({:stream, _, _}, value), do: value, else: {:value, value}
        {id, 0, body}
      end)

    id = {:hex, "1234567890abcdef"}

    assert {:ok, pdf} =
             IncrementalWriter.write_document(
               "%PDF-#{version}\n",
               %{"Root" => ref(1), "ID" => [id, id]},
               entries
             )

    pdf
  end

  defp ref(id), do: {:ref, {id, 0}}

  defp utf16(text),
    do: {:hex, <<0xFE, 0xFF>> <> :unicode.characters_to_binary(text, :utf8, {:utf16, :big})}
end
