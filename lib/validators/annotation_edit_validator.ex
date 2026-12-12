defmodule NativeElixirPdfUtilities.Validators.AnnotationEditValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.{Diagnostics, Limits}
  alias NativeElixirPdfUtilities.Pdf.{AnnotationAppearance, IncrementalWriter, InfoCodec}

  alias NativeElixirPdfUtilities.Validators.{
    CollectionValidator,
    IncrementalValidator,
    PdfAnnotationValidator,
    TaggedEditValidator,
    TaggedStructureValidator,
    PdfValidator
  }

  @subtypes %{
    text: "Text",
    reply: "Text",
    highlight: "Highlight",
    underline: "Underline",
    strikeout: "StrikeOut",
    stamp: "Stamp"
  }
  @markup [:highlight, :underline, :strikeout]
  @visual_fields [:rect, :color, :name, :quad_points]
  @edit_fields @visual_fields ++ [:contents, :author]
  @stamp_names ~w(Approved AsIs Confidential Departmental Draft Experimental Expired
    Final ForComment ForPublicRelease NotApproved NotForPublicRelease Sold TopSecret)

  @doc false
  @spec list(PdfValidator.context(), keyword()) ::
          {:ok, [map()]} | {:error, Diagnostics.detailed_error()}
  def list(context, opts) do
    with_reader(fn ->
      with {:ok, pages} <- selected_pages(context.pages, opts),
           {:ok, entries} <- annotations(context, pages) do
        collect(entries, fn {_page, number, reference, dictionary, type} ->
          with {:ok, fields} <- inspect_fields(context, dictionary, type) do
            {:ok, Map.merge(fields, %{page: number, reference: reference, type: type})}
          end
        end)
      end
    end)
  end

  @doc false
  @spec add(PdfValidator.context(), term(), term()) ::
          {:ok, [IncrementalWriter.object_entry()]} | {:error, Diagnostics.detailed_error()}
  def add(context, number, input) do
    with_reader(fn ->
      with {:ok, [{page, ^number}]} <- selected_pages(context.pages, page: number),
           :ok <- patch_keys(input, [:type, :reply_to | @edit_fields]),
           {:ok, type} <- annotation_type(input[:type]),
           {:ok, entries} <- page_annotations(context, page),
           :ok <- reply_parent(type, input[:reply_to], entries),
           {:ok, fields} <- validate_fields(type, input),
           :ok <- appearance_font(context, type, fields, true),
           :ok <- IncrementalValidator.validate_object_capacity(context, 2) do
        id = context.document.trailer["Size"]
        reference = {:ref, {id, 0}}
        page_ref = {:ref, page.ref}

        dictionary =
          %{"Type" => {:name, "Annot"}, "Subtype" => {:name, @subtypes[type]}, "P" => page_ref}
          |> put_reply(type, input[:reply_to])
          |> apply_patch(fields)
          |> Map.put("AP", %{"N" => {:ref, {id + 1, 0}}})

        description = fields.contents || fields.name

        with {:ok, {tags, structure}} <-
               TaggedEditValidator.prepare(
                 context,
                 [page],
                 {:annotation, reference, description},
                 id + 2
               ),
             {:ok, page_dict} <-
               tagged_tab_order(context, page.dictionary, entries, tags[page.ref]) do
          dictionary =
            case tags[page.ref] do
              nil ->
                dictionary

              %{key: key} ->
                dictionary |> Map.put("StructParent", key) |> put_text("Contents", description)
            end

          {:ok,
           [
             {id, 0, {:value, dictionary}},
             appearance_object(id + 1, type, fields),
             object(page.ref, Map.put(page_dict, "Annots", entries ++ [reference]))
             | structure
           ]}
        end
      end
    end)
  end

  @doc false
  @spec update(PdfValidator.context(), term(), term()) ::
          {:ok, [IncrementalWriter.object_entry()]} | {:error, Diagnostics.detailed_error()}
  def update(context, reference, patch) do
    with_reader(fn ->
      with :ok <- edit_reference(reference),
           :ok <- patch_keys(patch, @edit_fields),
           {:ok, entries} <- annotations(context, Enum.with_index(context.pages, 1)),
           {:ok, {_page, number, ^reference, dictionary, type}} <- find_entry(entries, reference),
           {:ok, original} <- inspect_fields(context, dictionary, type),
           {:ok, regenerate?} <- regenerate?(context, number, dictionary, patch),
           {:ok, fields} <- update_fields(type, original, patch, regenerate?) do
        patch =
          if type == :stamp and dictionary["StructParent"] != nil and
               Map.has_key?(patch, :name) and not Map.has_key?(patch, :contents) and
               original.contents == original.name do
            Map.put(patch, :contents, fields.name)
          else
            patch
          end

        edited =
          if regenerate? do
            keys = Enum.uniq(Map.keys(patch) ++ [:rect, :name, :quad_points])

            apply_patch(
              dictionary,
              Map.take(fields, keys) |> Map.merge(Map.take(patch, [:contents]))
            )
          else
            apply_patch(dictionary, patch)
          end

        with :ok <- appearance_font(context, type, fields, regenerate?),
             {:ok, tags} <-
               TaggedEditValidator.update_annotation(context, reference, dictionary, edited),
             {:ok, objects} <- revise(context, reference, edited, type, fields, regenerate?) do
          {:ok, objects ++ tags}
        end
      end
    end)
  end

  defp tagged_tab_order(context, page, entries, tag) do
    cond do
      is_nil(tag) ->
        {:ok, page}

      entries == [] ->
        {:ok, Map.put(page, "Tabs", {:name, "S"})}

      true ->
        with {:ok, tabs} <- PdfValidator.optional_entry(context.document, page, "Tabs", nil),
             :ok <- TaggedStructureValidator.allow_annotation_tabs(context, tabs),
             do: {:ok, page}
    end
  end

  defp appearance_font(context, type, fields, regenerate?) do
    if regenerate? and type == :stamp and fields.color != [],
      do: TaggedStructureValidator.allow_standard_annotation_font(context),
      else: :ok
  end

  defp edit_reference(reference) do
    if match?(
         {:ref, {id, generation}}
         when is_integer(id) and id > 0 and is_integer(generation) and generation >= 0,
         reference
       ),
       do: :ok,
       else: error("expected an annotation reference from list/2")
  end

  defp with_reader(fun) do
    PdfValidator.with_reader_budget(fn ->
      PdfValidator.with_reference_resolution([], fn _opts -> fun.() end)
    end)
  end

  defp selected_pages(pages, opts) do
    case opts do
      [] ->
        {:ok, Enum.with_index(pages, 1)}

      [page: number] when is_integer(number) and number > 0 ->
        case Enum.fetch(pages, number - 1) do
          {:ok, page} -> {:ok, [{page, number}]}
          :error -> error("annotation page is outside the document")
        end

      _ ->
        error("expected a positive one-based page number")
    end
  end

  defp page_annotations(context, page) do
    with {:ok, entries} <-
           PdfValidator.optional_entry(context.document, page.dictionary, "Annots", []),
         true <- is_list(entries) do
      {:ok, entries}
    else
      false -> Diagnostics.error(:annotation, :invalid_pdf_input, "page /Annots must be an array")
      {:error, _} = failure -> failure
    end
  end

  defp annotations(context, pages) do
    with {:ok, groups} <-
           collect(pages, fn {page, number} ->
             with {:ok, entries} <- page_annotations(context, page) do
               collect(entries, &annotation(context.document, page, number, &1))
             end
           end) do
      {:ok, groups |> List.flatten() |> Enum.reject(&is_nil/1)}
    end
  end

  defp annotation(document, page, number, entry) do
    PdfValidator.charge_reader_budget(:max_work, 1)

    with {:ok, dictionary} <- PdfValidator.dictionary(document, entry),
         {:ok, subtype} <- PdfValidator.resolve(document, dictionary["Subtype"]) do
      type =
        case {subtype, dictionary["IRT"]} do
          {{:name, "Text"}, reference} when not is_nil(reference) ->
            :reply

          {{:name, "Text"}, nil} ->
            :text

          {{:name, name}, _} ->
            Enum.find_value(@subtypes, fn {type, tag} -> tag == name && type end)

          _ ->
            nil
        end

      reference = if match?({:ref, _}, entry), do: entry, else: nil
      {:ok, if(type, do: {page, number, reference, dictionary, type})}
    end
  end

  defp inspect_fields(context, dictionary, type) do
    document = context.document
    version = context.declaration.version

    with {:ok, rectangle} <- PdfValidator.number_array(document, dictionary["Rect"], 4),
         {:ok, contents} <- read_text(document, dictionary["Contents"], version),
         {:ok, author} <- read_text(document, dictionary["T"], version),
         {:ok, color} <- PdfValidator.resolve(document, dictionary["C"]),
         {:ok, color} <-
           if(is_list(color) and length(color) in [1, 3, 4],
             do: PdfValidator.number_array(document, color, length(color)),
             else: {:ok, color}
           ),
         {:ok, name} <- PdfValidator.resolve(document, dictionary["Name"]),
         {:ok, quad_points} <- PdfValidator.resolve(document, dictionary["QuadPoints"]) do
      [x1, y1, x2, y2] = rectangle

      {:ok,
       %{
         rect: [min(x1, x2), min(y1, y2), max(x1, x2), max(y1, y2)],
         contents: contents,
         author: author,
         reply_to: dictionary["IRT"],
         color: color || default_color(type),
         quad_points: quad_points,
         name: if(match?({:name, _}, name), do: elem(name, 1), else: "Draft")
       }}
    end
  end

  defp read_text(document, value, version) do
    case PdfValidator.resolve(document, value) do
      {:ok, nil} ->
        {:ok, nil}

      {:ok, {kind, bytes}} when kind in [:string, :hex] ->
        PdfValidator.charge_reader_budget(:max_decoded_bytes, byte_size(bytes) * 4)
        InfoCodec.decode_text_for_version(bytes, version)

      {:ok, _} ->
        :error

      {:error, _} = failure ->
        failure
    end
    |> case do
      :error ->
        Diagnostics.error(:annotation, :invalid_pdf_input, "invalid annotation text string")

      result ->
        result
    end
  end

  defp find_entry(entries, reference) do
    case Enum.filter(entries, fn {_, _, ref, _, _} -> ref == reference end) do
      [entry] -> {:ok, entry}
      _ -> error("annotation reference must identify one supported indirect annotation")
    end
  end

  defp patch_keys(patch, allowed) do
    if is_map(patch) and Enum.all?(Map.keys(patch), &(&1 in allowed)),
      do: :ok,
      else: error("annotation fields must be a map with supported keys")
  end

  defp annotation_type(type) do
    if Map.has_key?(@subtypes, type),
      do: {:ok, type},
      else: error("unsupported annotation type")
  end

  defp reply_parent(type, parent, entries) do
    case {type, parent} do
      {:reply, {:ref, _}} ->
        if parent in entries,
          do: :ok,
          else: error("reply parent must be an annotation on the same page")

      {type, nil} when type != :reply ->
        :ok

      _ ->
        error("only replies accept a parent annotation reference")
    end
  end

  defp put_reply(dictionary, type, parent) do
    if type == :reply,
      do: Map.merge(dictionary, %{"IRT" => parent, "RT" => {:name, "R"}}),
      else: dictionary
  end

  defp update_fields(type, original, patch, regenerate?) do
    cond do
      regenerate? -> validate_fields(type, Map.merge(original, patch))
      Enum.all?(Map.values(patch), &valid_text?/1) -> {:ok, patch}
      true -> error("annotation text must be UTF-8 within max_input_bytes")
    end
  end

  defp validate_fields(type, input) do
    with {:ok, rect} <- rect(input[:rect]),
         {:ok, quads} <- quads(type, input[:quad_points], rect),
         {:ok, color} <- color(Map.get(input, :color, default_color(type))),
         true <- Enum.all?([input[:contents], input[:author]], &valid_text?/1),
         {:ok, stamp} <- stamp(type, input[:name]) do
      {:ok,
       %{
         rect: rect,
         quad_points: quads,
         color: color,
         contents: input[:contents],
         author: input[:author],
         name: stamp
       }}
    else
      false -> error("annotation text must be UTF-8 within max_input_bytes")
      {:error, _} = failure -> failure
    end
  end

  defp rect(rect) do
    with [left, bottom, right, top] <- rect,
         true <-
           Enum.all?(rect, &bounded_number?/1) and left < right and bottom < top and
             bounded_number?(right - left) and bounded_number?(top - bottom) do
      {:ok, rect}
    else
      _ -> error("annotation rectangle must contain four ordered, bounded coordinates")
    end
  end

  defp quads(type, points, [left, bottom, right, top]) do
    cond do
      type not in @markup and is_nil(points) ->
        {:ok, nil}

      type not in @markup ->
        error("quad_points requires a text-markup annotation")

      is_nil(points) ->
        {:ok, [left, bottom, right, bottom, right, top, left, top]}

      true ->
        with {:ok, count} <- CollectionValidator.bounded_length(points, Limits.get(:max_entries)),
             true <- count > 0 and rem(count, 8) == 0,
             true <-
               points
               |> Enum.chunk_every(2)
               |> Enum.all?(fn [x, y] ->
                 bounded_number?(x) and bounded_number?(y) and x >= left and x <= right and
                   y >= bottom and y <= top
               end),
             true <- Enum.all?(Enum.chunk_every(points, 8), &counterclockwise?/1) do
          {:ok, points}
        else
          _ -> error("markup quadrilaterals must be counterclockwise and inside the rectangle")
        end
    end
  end

  defp counterclockwise?([ax, ay, bx, by, cx, cy, dx, dy]) do
    sides = [{bx - ax, by - ay}, {cx - bx, cy - by}, {dx - cx, dy - cy}, {ax - dx, ay - dy}]

    Enum.zip(sides, tl(sides) ++ [hd(sides)])
    |> Enum.all?(fn {{x, y}, {u, v}} -> x * v > y * u end)
  end

  defp color(color) do
    with {:ok, count} when count in [0, 1, 3, 4] <- CollectionValidator.bounded_length(color, 4),
         true <- Enum.all?(color, &(is_number(&1) and &1 >= 0 and &1 <= 1)) do
      {:ok, color}
    else
      _ ->
        error(
          "annotation color must be empty or contain one Gray, three RGB or four CMYK components between zero and one"
        )
    end
  end

  defp default_color(type), do: if(type == :stamp, do: [0.75, 0.12, 0.12], else: [1, 0.8, 0])

  defp stamp(type, name) do
    cond do
      type != :stamp -> {:ok, nil}
      is_nil(name) -> {:ok, "Draft"}
      name in @stamp_names -> {:ok, name}
      true -> error("expected a standard annotation stamp name")
    end
  end

  defp valid_text?(text) do
    is_nil(text) or
      (is_binary(text) and byte_size(text) <= Limits.get(:max_input_bytes) and String.valid?(text))
  end

  defp bounded_number?(value),
    do: is_number(value) and abs(value) <= Limits.get(:max_numeric_magnitude)

  defp apply_patch(dictionary, fields) do
    Enum.reduce(fields, dictionary, fn
      {:contents, value}, dictionary -> put_text(dictionary, "Contents", value)
      {:author, value}, dictionary -> put_text(dictionary, "T", value)
      {:name, nil}, dictionary -> dictionary
      {:name, name}, dictionary -> Map.put(dictionary, "Name", {:name, name})
      {:rect, value}, dictionary -> Map.put(dictionary, "Rect", value)
      {:color, value}, dictionary -> Map.put(dictionary, "C", value)
      {:quad_points, nil}, dictionary -> dictionary
      {:quad_points, value}, dictionary -> Map.put(dictionary, "QuadPoints", value)
    end)
  end

  defp put_text(dictionary, key, text) do
    if is_nil(text),
      do: Map.delete(dictionary, key),
      else: Map.put(dictionary, key, InfoCodec.encode_text(text))
  end

  defp regenerate?(context, number, dictionary, patch) do
    if Enum.any?(@visual_fields, &Map.has_key?(patch, &1)) do
      {:ok, true}
    else
      case PdfAnnotationValidator.validate_appearance(context.document, dictionary, number, []) do
        :ok -> {:ok, false}
        {:error, {:unsupported_pdf_feature, _}} -> {:ok, true}
        {:error, _} = failure -> failure
      end
    end
  end

  defp revise(context, {:ref, ref}, dictionary, type, fields, regenerate?) do
    if regenerate? do
      with :ok <- IncrementalValidator.validate_object_capacity(context, 1) do
        id = context.document.trailer["Size"]
        dictionary = dictionary |> Map.put("AP", %{"N" => {:ref, {id, 0}}}) |> Map.delete("AS")
        {:ok, [object(ref, dictionary), appearance_object(id, type, fields)]}
      end
    else
      {:ok, [object(ref, dictionary)]}
    end
  end

  defp object({id, generation}, dictionary), do: {id, generation, {:value, dictionary}}

  defp appearance_object(id, type, fields) do
    {dictionary, content} = AnnotationAppearance.normal(type, fields)
    {id, 0, {:stream, dictionary, content}}
  end

  defp collect(items, prepare) do
    Enum.reduce_while(items, {:ok, []}, fn item, {:ok, acc} ->
      case prepare.(item) do
        {:ok, value} -> {:cont, {:ok, [value | acc]}}
        failure -> {:halt, failure}
      end
    end)
    |> case do
      {:ok, values} -> {:ok, Enum.reverse(values)}
      failure -> failure
    end
  end

  defp error(message), do: Diagnostics.error(:annotation, :invalid_options, message)
end
