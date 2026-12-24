defmodule NativeElixirPdfUtilities.Validators.RenderAnnotationValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.TextEncoding

  alias NativeElixirPdfUtilities.Validators.{
    FontValidator,
    FormValidator,
    PdfAnnotationValidator,
    PdfValidator,
    RenderFontValidator,
    TextValidator
  }

  @typep appearance ::
           {:ref, PdfValidator.ref()}
           | {:widget, map(), {number(), number()}, [TextValidator.instruction()]}

  @invisible_hidden_no_view 1 + 2 + 32

  @doc "Selects visible normal appearances in page paint order, with each placement in PDF user space."
  @spec appearances(PdfValidator.context(), map()) ::
          {:ok, [{appearance(), [number()]}]}
          | {:error, Diagnostics.detailed_error()}
  def appearances(source, page) do
    document = source.document

    with {:ok, annotations} <-
           PdfValidator.optional_entry(document, page.dictionary, "Annots", []) do
      if is_list(annotations) do
        Enum.reduce_while(annotations, {:ok, []}, fn ref, {:ok, items} ->
          PdfValidator.charge_reader_budget(:max_work, 1)

          case appearance(source, page, ref) do
            :skip ->
              {:cont, {:ok, items}}

            {:ok, placement} ->
              {:cont, {:ok, [placement | items]}}

            {:error, {reason, diagnostic}} ->
              source = "page #{page.page_number}"
              {:halt, {:error, {reason, Diagnostics.with_context(diagnostic, source: source)}}}
          end
        end)
        |> case do
          {:ok, items} -> {:ok, Enum.reverse(items)}
          error -> error
        end
      else
        Diagnostics.error(:annotations, :invalid_pdf_input, "page /Annots must be an array",
          source: "page #{page.page_number}"
        )
      end
    end
  end

  defp appearance(source, page, ref) do
    document = source.document

    with {:ok, annotation} <- PdfValidator.dictionary(document, ref),
         {:ok, flags} <- PdfValidator.optional_entry(document, annotation, "F", 0),
         {:ok, subtype} <- PdfValidator.resolve(document, annotation["Subtype"]) do
      cond do
        not is_integer(flags) or flags < 0 ->
          Diagnostics.error(
            :annotations,
            :invalid_pdf_input,
            "annotation /F must be a non-negative integer"
          )

        Bitwise.band(flags, @invisible_hidden_no_view) != 0 or subtype == {:name, "Popup"} ->
          :skip

        subtype == {:name, "Link"} and FormValidator.borderless_link?(document, annotation) ->
          :skip

        true ->
          place(source, page, ref, annotation, flags, subtype)
      end
    end
  end

  defp place(source, page, ref, annotation, flags, subtype) do
    document = source.document

    with {:ok, [x0, y0, x1, y1]} <- PdfValidator.number_array(document, annotation["Rect"], 4),
         true <- x0 != x1 and y0 != y1,
         {:ok, selected} <- normal(document, annotation, page.page_number),
         # Reuse the transformed BBox and NoRotate rules from form flattening.
         widget = %{
           ref: ref,
           dictionary: annotation,
           page: page.page_number,
           rect: [min(x0, x1), min(y0, y1), max(x0, x1), max(y0, y1)],
           flags: flags,
           hidden: false,
           ap: %{"N" => selected},
           states: []
         },
         {:ok, %{layer: layer, stream: id, matrix: matrix}} <-
           FormValidator.flatten_placement(document, widget, %{page: %{rotate: page.rotation}}),
         form = document.objects[id].value,
         {:ok, subtype} <- PdfValidator.resolve(document, form["Subtype"]),
         {:ok, membership} <- PdfValidator.resolve(document, form["OC"]) do
      cond do
        subtype != {:name, "Form"} ->
          Diagnostics.error(
            :annotations,
            :invalid_pdf_input,
            "annotation appearance must be a /Form XObject"
          )

        layer != nil or membership != nil ->
          unsupported("annotation visibility depends on optional content")

        true ->
          {:ok, {{:ref, id}, matrix}}
      end
    else
      false -> :skip
      :missing when subtype == {:name, "Widget"} -> widget_appearance(source, page, ref)
      :missing -> unsupported("visible annotation has no normal /AP /N appearance")
      other -> other
    end
  end

  defp normal(document, annotation, page) do
    with {:ok, %{"N" => normal}} when not is_nil(normal) <-
           PdfValidator.resolve(document, annotation["AP"]),
         {:ok, ref, dictionary} <- PdfValidator.dictionary_with_ref(document, normal) do
      case ref do
        {:ref, id}
        when is_binary(:erlang.map_get(id, document.objects).stream) ->
          {:ok, ref}

        _ ->
          with {:ok, state} <- PdfValidator.resolve(document, annotation["AS"]) do
            case state do
              {:name, name} when is_map_key(dictionary, name) ->
                {:ok, dictionary[name]}

              {:name, "Off"} ->
                # Only radio widgets may omit their Off stream. Reuse the field
                # inheritance checks before treating this as an unpainted state.
                with :ok <-
                       PdfAnnotationValidator.validate_appearance(document, annotation, page, []) do
                  :skip
                end

              _ ->
                unsupported("annotation /AS must select an existing /AP /N state")
            end
          end
      end
    else
      {:ok, nil} -> :missing
      {:ok, _} -> unsupported("visible annotation has no normal /AP /N appearance")
      error -> error
    end
  end

  # Index the AcroForm tree only if a visible widget actually needs its inherited
  # value. The render operation owns this memo, including across contact-sheet tiles.
  defp widgets(source) do
    FontValidator.memo(:preview_widgets, fn ->
      with {:ok, %{form: form, fields: fields}} <- FormValidator.inspect_document(source) do
        index =
          for field <- fields,
              widget <- field.widgets,
              into: %{},
              do: {widget.ref, {field, widget}}

        {:ok, form, index}
      end
    end)
  end

  defp widget_appearance(source, page, ref) do
    document = source.document

    with {:ok, form, index} <- widgets(source),
         {field, widget} <- index[ref],
         true <- Map.drop(widget.mk, ["R"]) == %{},
         true <- Map.take(widget.dictionary, ~w(BS Border OC A AA NEPUBackground)) == %{},
         true <- Map.take(field.dictionary, ~w(A AA)) == %{},
         {:ok, frame} when frame.text != "" <-
           FormValidator.preview_frame(document, field, widget, page.rotation),
         {:ok, {kind, da}} when kind in [:string, :hex] <-
           PdfValidator.resolve(document, field.effective["DA"]),
         :ok <- PdfValidator.charge_reader_budget(:max_work, byte_size(da)),
         {:ok, [%{operator: "Tf", operands: [{:name, name}, size]} | colors] = style}
         when size > 0 <- TextValidator.instructions(da, page.page_number),
         true <- colors == [] or match?([%{operator: op}] when op in ~w(g rg k), colors),
         true <- not is_nil(form["DR"]),
         {:ok, resources} <- PdfValidator.dictionary(document, form["DR"]),
         context = %{document: document, page: page.page_number, resources: resources},
         {:ok, %{cid_encoding: nil, simple_encoding: {_, _}} = font} <-
           RenderFontValidator.prepare(context, name),
         {:ok, instructions} <- widget_text(frame, font, size, page.page_number) do
      {:ok, {{:widget, resources, frame.size, style ++ instructions}, frame.matrix}}
    else
      {:ok, %{text: ""}} -> :skip
      {:error, _} = error -> error
      _ -> unsupported("widget has no normal /AP /N and needs an unsupported field appearance")
    end
  end

  defp widget_text(frame, font, size, page) do
    %{size: {width, height}, text: text, alignment: alignment, cells: cells} = frame
    {encoding, differences} = font.simple_encoding
    PdfValidator.charge_reader_budget(:max_entries, byte_size(text))

    # Only pass character codes that round-trip through the actual simple font.
    codes = :binary.bin_to_list(text)

    measured =
      Enum.reduce_while(codes, {:ok, []}, fn code, {:ok, widths} ->
        with true <- code in 32..126,
             {:ok, <<^code>>} <- TextEncoding.character(encoding, code, differences),
             {:ok, _, advance, _, _, _, _} <- RenderFontValidator.glyph(font, <<code>>, page) do
          {:cont, {:ok, [advance * size / 1000 | widths]}}
        else
          _ -> {:halt, :unsupported}
        end
      end)

    with {:ok, widths} <- measured,
         :ok <- PdfValidator.validate_geometry_numbers([width, height | frame.matrix]) do
      # Center the baseline as in a single-line viewer appearance. Comb alignment
      # centers the occupied span, including half a cell for odd unused counts.
      y = height / 2 - 0.4 * size

      runs =
        if cells do
          step = width / cells
          start = (width - byte_size(text) * step) * alignment / 2

          Enum.zip(codes, Enum.reverse(widths))
          |> Enum.with_index(fn {code, advance}, i ->
            {start + (i + 0.5) * step - advance / 2, <<code>>}
          end)
        else
          [{2 + (width - 4 - Enum.sum(widths)) * alignment / 2, text}]
        end

      {:ok,
       Enum.flat_map(runs, fn {x, bytes} ->
         [
           %{operator: "Tm", operands: [1, 0, 0, 1, x, y]},
           %{operator: "Tj", operands: [{:string, bytes}]}
         ]
       end)}
    end
  end

  defp unsupported(message) do
    Diagnostics.error(
      :annotations,
      :unsupported_pdf_feature,
      message <> ". Set annotations: false to render only page content."
    )
  end
end
