defmodule NativeElixirPdfUtilities.Validators.CompareFieldValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics

  alias NativeElixirPdfUtilities.Validators.{
    FormValidator,
    PdfValidator,
    TextResourceValidator,
    TextValidator,
    TrueTypeSubsetValidator
  }

  @doc false
  @spec fields(map(), boolean()) :: {:ok, [map()]} | {:error, Diagnostics.detailed_error()}
  def fields(context, layout?) do
    with {:ok, form} <- FormValidator.inspect_document(context) do
      # A signature can be an opaque, document-local reference. Object numbers
      # cannot establish whether signatures in different documents are equal.
      unsupported =
        Enum.find(form.fields, fn field ->
          field.type == :unsupported or (field.type == :signature and field.value != nil)
        end)

      cond do
        unsupported ->
          Diagnostics.error(
            :forms,
            :unsupported_form,
            "Cannot compare this field type or signed signature. Set compare_forms: false to skip forms.",
            source: unsupported.name,
            module: __MODULE__
          )

        layout? ->
          appearances(context, form.fields)

        true ->
          {:ok, form.fields}
      end
    end
  end

  # Prepare each selected normal stream in its own resource scope. Controls
  # that use the same font share the reader's decoding and font caches.
  defp appearances(context, fields) do
    preparation = TextValidator.new_preparation_context(context.declaration.version)

    {fields, _} =
      Enum.map_reduce(fields, {preparation, %{}}, fn field, cache ->
        {widgets, cache} =
          Enum.map_reduce(field.widgets, cache, fn widget, cache ->
            if widget.hidden do
              {widget, cache}
            else
              appearance(context.document, widget, cache)
            end
          end)

        {%{field | widgets: widgets}, cache}
      end)

    {:ok, fields}
  end

  defp appearance(document, widget, {preparation, fonts} = cache) do
    ref = FormValidator.normal_appearance(widget)
    page = widget.page

    with {:ok, stream} <- PdfValidator.validate_stream(document, ref),
         {:ok, box} <- PdfValidator.number_array(document, stream.dictionary["BBox"], 4),
         {:ok, resources} <-
           PdfValidator.dictionary(document, Map.get(stream.dictionary, "Resources", %{})),
         {:ok, ops, next} <-
           TextValidator.prepare_content_stream(document, ref, page, preparation, resources),
         :ok <- TextValidator.validate_scopes([ops], page),
         {:ok, contents, next} <-
           TextResourceValidator.prepare_contents(document, resources, [ops], page, next),
         {:ok, attributes} <- attributes(document, stream.dictionary, resources),
         {:ok, font_key, {next, _} = updated} <-
           font_key(document, resources, hd(contents), page, {next, fonts}) do
      source = %{
        number: page,
        ref: stream.ref,
        media_box: box,
        rotation: 0,
        contents: contents,
        resources: resources
      }

      context = %{
        document: document,
        pages: [source],
        preparation_stats: TextValidator.preparation_stats(next)
      }

      {Map.put(widget, :appearance, {context, {attributes, font_key}}), updated}
    else
      error -> {Map.put(widget, :appearance, unavailable(error)), cache}
    end
  end

  @doc false
  @spec unavailable(term()) :: :unresolved
  def unavailable(error) do
    case error do
      {:error, {:resource_limit_exceeded, _}} -> PdfValidator.abort_reader_budget(error)
      _ -> :unresolved
    end
  end

  # A single Identity-H subset is common in generated text fields. Include the
  # displayed glyph IDs and their composite dependencies. Hashing the entire
  # subset here would also count glyphs belonging only to neighbouring fields.
  defp font_key(document, resources, instructions, page, {preparation, signatures} = cache) do
    fonts = for %{font: font} <- instructions, uniq: true, do: font.source_ref

    # Nested forms may inherit fonts from the appearance's resources.
    nested = Enum.any?(instructions, &match?(%{form: %{instructions: _}}, &1))

    case {fonts, nested} do
      {[], false} ->
        {:ok, nil, cache}

      {[ref], false} ->
        codes =
          Enum.flat_map(instructions, fn instruction ->
            case instruction do
              %{decoded: decoded} ->
                decoded.width_codes

              %{prepared_values: values} ->
                for {:text, text} <- values, code <- text.width_codes, do: code

              _ ->
                []
            end
          end)

        key = {ref, codes}

        case Map.fetch(signatures, key) do
          {:ok, digest} ->
            {:ok, digest, cache}

          :error ->
            with {:ok, digest, next} <- glyphs(document, ref, codes, page, preparation) do
              {:ok, digest, {next, Map.put(signatures, key, digest)}}
            end
        end

      _ ->
        with {:ok, signature} <- PdfValidator.value_signature(document, resources["Font"]) do
          {:ok, signature, cache}
        end
    end
  end

  defp glyphs(document, ref, codes, page, cache) do
    with {:ok, %{"Encoding" => {:name, "Identity-H"}, "DescendantFonts" => [child]}} <-
           PdfValidator.dictionary(document, ref),
         {:ok, %{"CIDToGIDMap" => {:ref, _} = mapping, "FontDescriptor" => descriptor}} <-
           PdfValidator.dictionary(document, child),
         {:ok, %{"FontFile2" => file}} <- PdfValidator.dictionary(document, descriptor),
         {:ok, ids, next} <- TextValidator.decoded_stream(document, mapping, page, cache),
         true <- Enum.all?(codes, &(&1 >= 0 and &1 * 2 + 2 <= byte_size(ids))),
         glyphs =
           Enum.map(codes, fn code -> :binary.decode_unsigned(binary_part(ids, 2 * code, 2)) end),
         {:ok, data, next} <- TextValidator.decoded_stream(document, file, page, next),
         {:ok, %{} = plan} <- TrueTypeSubsetValidator.prepare(%{data: data}, glyphs) do
      outlines =
        for gid <- Enum.sort(plan.retained) do
          start = elem(plan.offsets, gid)
          size = elem(plan.offsets, gid + 1) - start
          PdfValidator.charge_reader_budget(:max_work, size)
          {gid, :crypto.hash(:sha256, binary_part(plan.glyf, start, size))}
        end

      {:ok, {glyphs, outlines}, next}
    else
      {:error, {:resource_limit_exceeded, _}} = error ->
        error

      _ ->
        with {:ok, signature} <- PdfValidator.value_signature(document, ref) do
          {:ok, signature, cache}
        end
    end
  end

  defp attributes(document, dictionary, resources) do
    # The text pass compares the glyphs used here. A shared subset can also
    # contain unrelated glyphs that changed in a different field.
    attributes =
      dictionary
      |> Map.drop(~w(Length Filter DecodeParms))
      |> Map.put("Resources", Map.delete(resources, "Font"))

    PdfValidator.value_signature(document, attributes)
  end
end
