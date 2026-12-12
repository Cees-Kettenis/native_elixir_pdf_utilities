defmodule NativeElixirPdfUtilities.HtmlToPdf.TaggedPdfWriter do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.{IncrementalWriter, InfoCodec, Reader}

  alias NativeElixirPdfUtilities.Validators.{
    HtmlValidator,
    IncrementalValidator,
    PdfValidator,
    WriterValidator
  }

  @boundaries [
    :actual_text_start,
    :actual_text_end,
    :drawing_group_start,
    :drawing_group_end,
    :link_region
  ]

  @doc false
  @spec prepare_pages([map()], keyword()) :: [map()]
  def prepare_pages(pages, opts) do
    if Keyword.get(opts, :tagged, false) do
      Enum.map(pages, fn page ->
        {boxes, _} =
          Enum.map_reduce(page.boxes, 0, fn box, mcid ->
            HtmlValidator.reserve_render_resource(:max_work, 1, :writer)

            case box do
              %{type: type} when type in @boundaries ->
                {Map.delete(box, :pdf_marked), mcid}

              %{pdf_semantic: _, css_compositing_scopes: [_ | _]} ->
                throw(
                  {:render_resource_limit,
                   error("tagged content within a composited CSS group cannot be preserved")}
                )

              %{pdf_semantic: {[%{role: role} | _], _}} when is_binary(role) ->
                {Map.put(box, :pdf_marked, {role, mcid}), mcid + 1}

              _ ->
                {Map.put(box, :pdf_marked, :artifact), mcid}
            end
          end)

        %{page | boxes: boxes}
      end)
    else
      pages
    end
  end

  @doc false
  @spec marked({binary(), non_neg_integer()} | :artifact, iodata()) :: iodata()
  def marked(tag, piece) do
    case tag do
      {role, id} ->
        [
          "/",
          InfoCodec.encode_name(role),
          " <</MCID ",
          Integer.to_string(id),
          ">> BDC\n",
          piece,
          "\nEMC"
        ]

      :artifact ->
        ["/Artifact BMC\n", piece, "\nEMC"]
    end
  end

  @doc false
  @spec finish(binary(), [map()], [map()], keyword()) ::
          {:ok, binary()} | {:error, Diagnostics.detailed_error()}
  def finish(pdf, pages, controls, opts) do
    if Keyword.get(opts, :tagged, false) do
      with {:ok, context} <- Reader.read_admitted(pdf),
           :ok <- check_language(opts[:lang]),
           {:ok, prepared} <- collect(context, pages, controls) do
        write(context, prepared, opts[:lang])
      end
    else
      {:ok, pdf}
    end
  end

  defp check_language(lang) do
    if is_binary(lang), do: :ok, else: error("tagged rendering requires a language")
  end

  defp collect(context, pages, controls) do
    document = context.document
    version = context.declaration.version

    widget_order =
      controls
      |> Enum.group_by(& &1.name)
      |> then(fn groups -> Enum.flat_map(Enum.uniq_by(controls, & &1.name), &groups[&1.name]) end)
      |> Enum.group_by(& &1.page)

    initial = %{
      elements: %{},
      cell_attributes: %{},
      parents: [],
      objects: [],
      next_parent: length(pages)
    }

    pages
    |> Enum.zip(context.pages)
    |> Enum.with_index()
    |> Enum.reduce_while({:ok, initial}, fn {{source, page}, number}, {:ok, state} ->
      links = WriterValidator.prepare_link_annotations(source, version, true)
      widgets = Map.get(widget_order, number + 1, [])

      case collect_page(document, source, page, number, links, widgets, state) do
        {:ok, state} -> {:cont, {:ok, state}}
        error -> {:halt, error}
      end
    end)
  end

  defp collect_page(document, source, page, number, links, widgets, state) do
    {id, gen} = page.ref
    reference = {:ref, page.ref}

    {marked, state} =
      Enum.flat_map_reduce(source.boxes, state, fn box, state ->
        state =
          case box do
            %{pdf_cell_attributes: entries} ->
              %{state | cell_attributes: Enum.into(entries, state.cell_attributes)}

            _ ->
              state
          end

        case box do
          %{pdf_marked: {_role, mcid}, pdf_semantic: {[%{id: parent} | _], _} = semantic} ->
            item = %{"Type" => {:name, "MCR"}, "Pg" => reference, "MCID" => mcid}
            {[parent], add_item(state, semantic, {number, mcid}, item)}

          _ ->
            {[], state}
        end
      end)

    annotations = page.dictionary["Annots"] || []
    labels = link_labels(source.boxes)

    bindings =
      Enum.map(links, fn link ->
        {Map.get(link, :pdf_semantic), "Link", link_label(link, labels)}
      end) ++
        Enum.map(widgets, fn widget ->
          {Map.get(widget, :pdf_semantic), "Widget", nil}
        end)

    if length(annotations) == length(bindings) do
      dictionary = Map.put(page.dictionary, "Tabs", {:name, "S"})

      {dictionary, parents} =
        case marked do
          [] ->
            {dictionary, state.parents}

          _ ->
            {Map.put(dictionary, "StructParents", number),
             [{number, {:page, marked}} | state.parents]}
        end

      state = %{
        state
        | objects: [{id, gen, {:value, dictionary}} | state.objects],
          parents: parents
      }

      annotations
      |> Enum.zip(bindings)
      |> Enum.with_index()
      |> Enum.reduce_while({:ok, state}, fn {{annotation, binding}, index}, {:ok, state} ->
        case collect_annotation(document, annotation, reference, {number, index}, binding, state) do
          {:ok, state} -> {:cont, {:ok, state}}
          error -> {:halt, error}
        end
      end)
    else
      error("page #{number + 1} annotations do not match the HTML structure")
    end
  end

  defp link_labels(boxes) do
    boxes
    |> Enum.reduce(%{}, fn
      %{type: :text, text: text, pdf_semantic: {path, _}}, labels ->
        case Enum.find(path, &(&1.role == "Link")) do
          %{id: id} -> Map.update(labels, id, [text], &[text | &1])
          _ -> labels
        end

      _, labels ->
        labels
    end)
    |> Map.new(fn {id, text} ->
      {id, text |> Enum.reverse() |> IO.iodata_to_binary() |> String.trim()}
    end)
  end

  defp link_label(link, labels) do
    case Map.get(link, :pdf_semantic) do
      {[%{role: "Link", alt: label} | _], _} when is_binary(label) ->
        label

      {path, _} ->
        link = Enum.find(path, &(&1.role == "Link"))

        (link && (link.alt || Map.get(link, :link_text))) ||
          Enum.find_value(path, fn node ->
            if node.role == "Figure", do: node.alt, else: Map.get(labels, node.id)
          end)

      _ ->
        nil
    end
  end

  defp collect_annotation(document, annotation, page, position, {semantic, subtype, label}, state) do
    role = if subtype == "Widget", do: "Form", else: "Link"

    with {:ref, {id, gen}} <- annotation,
         {path, order} <- semantic,
         [%{id: parent, alt: alt} | _] = path <- Enum.drop_while(path, &(&1.role != role)),
         {:ok, %{"Subtype" => {:name, ^subtype}} = dictionary} <-
           PdfValidator.dictionary(document, annotation) do
      key = state.next_parent
      item = %{"Type" => {:name, "OBJR"}, "Obj" => annotation, "Pg" => page}
      state = add_item(state, {path, order}, position, item)
      dictionary = Map.put(dictionary, "StructParent", key)

      dictionary =
        if is_binary(label) and label != "",
          do: Map.put(dictionary, "Contents", InfoCodec.encode_text(label)),
          else: dictionary

      state = %{
        state
        | parents: [{key, {:annotation, parent}} | state.parents],
          next_parent: key + 1,
          objects: [{id, gen, {:value, dictionary}} | state.objects]
      }

      field_label(document, subtype, dictionary, alt, state)
    else
      _ -> error("page annotation is missing its HTML #{role} structure")
    end
  end

  defp field_label(document, subtype, annotation, alt, state) do
    case {subtype, annotation, alt} do
      {"Widget", %{"Parent" => {:ref, {id, gen}} = reference}, alt} when is_binary(alt) ->
        with {:ok, dictionary} <- PdfValidator.dictionary(document, reference) do
          fields = Map.get(state, :fields, %{})

          {:ok,
           Map.put(
             state,
             :fields,
             Map.put_new(fields, {id, gen}, Map.put(dictionary, "TU", InfoCodec.encode_text(alt)))
           )}
        end

      _ ->
        {:ok, state}
    end
  end

  defp add_item(state, {[element | _] = path, order}, position, item) do
    elements = add_path(state.elements, path)
    elements = Map.update!(elements, element.id, &add_child(&1, order, position, item))
    %{state | elements: elements}
  end

  defp add_path(elements, path) do
    case path do
      [%{id: id} | _] when is_map_key(elements, id) ->
        elements

      [element] ->
        Map.put(elements, element.id, Map.merge(element, %{kids: [], parent: nil}))

      [element, parent | _] ->
        elements
        |> add_path(tl(path))
        |> Map.put(element.id, Map.merge(element, %{kids: [], parent: parent.id}))
        |> Map.update!(parent.id, &add_child(&1, element.id, {0, 0}, {:element, element.id}))
    end
  end

  defp add_child(element, order, position, item) do
    group = if match?(%{"Type" => {:name, "OBJR"}}, item), do: 1, else: 0
    %{element | kids: [{group, order, position, item} | element.kids]}
  end

  defp write(context, state, lang) do
    version = context.declaration.version
    root = context.document.trailer["Size"]
    parent_tree = root + 1
    ns = if version == {2, 0}, do: root + 2
    first_element = if ns, do: root + 3, else: root + 2

    elements =
      Map.put_new(state.elements, 0, %{
        id: 0,
        parent: nil,
        role: "Document",
        kids: [],
        attributes: nil,
        alt: nil
      })

    ids = elements |> Map.keys() |> Enum.sort() |> Enum.with_index(first_element) |> Map.new()

    with :ok <-
           IncrementalValidator.validate_object_capacity(
             context,
             first_element - root + map_size(ids)
           ) do
      parent_tree_value =
        Enum.flat_map(Enum.sort(state.parents), fn
          {key, {:page, elements}} -> [key, Enum.map(elements, &ref(Map.fetch!(ids, &1)))]
          {key, {:annotation, element}} -> [key, ref(Map.fetch!(ids, element))]
        end)

      root_value = %{
        "Type" => {:name, "StructTreeRoot"},
        "K" => ref(Map.fetch!(ids, 0)),
        "ParentTree" => ref(parent_tree),
        "ParentTreeNextKey" => state.next_parent
      }

      root_value =
        if version == {1, 7} do
          roles =
            for {_, %{role: role}} <- elements,
                role in ~w(H7 H8 H9),
                into: %{},
                do: {role, {:name, "H6"}}

          if map_size(roles) == 0, do: root_value, else: Map.put(root_value, "RoleMap", roles)
        else
          root_value
        end

      catalog =
        context.catalog
        |> Map.put("StructTreeRoot", ref(root))
        |> Map.put("Lang", InfoCodec.encode_text(lang))
        |> Map.put("MarkInfo", %{"Marked" => true})

      {catalog_id, gen} = context.catalog_ref

      objects = [
        {catalog_id, gen, {:value, catalog}},
        {root, 0, {:value, optional(root_value, "Namespaces", if(ns, do: [ref(ns)]))}},
        {parent_tree, 0, {:value, %{"Nums" => parent_tree_value}}}
      ]

      objects =
        if ns do
          [
            {ns, 0,
             {:value,
              %{"Type" => {:name, "Namespace"}, "NS" => {:string, "http://iso.org/pdf2/ssn"}}}}
            | objects
          ]
        else
          objects
        end

      fields =
        Enum.map(Map.get(state, :fields, %{}), fn {{id, gen}, dictionary} ->
          {id, gen, {:value, dictionary}}
        end)

      elements =
        Enum.map(elements, fn {id, element} ->
          attributes = Map.get(state.cell_attributes, id, element.attributes)

          {Map.fetch!(ids, id), 0,
           {:value, element_value(%{element | attributes: attributes}, ids, root, ns)}}
        end)

      IncrementalWriter.write(context, objects ++ elements ++ fields ++ state.objects, version)
    end
  end

  defp element_value(element, ids, root, ns) do
    parent = if is_nil(element.parent), do: root, else: Map.fetch!(ids, element.parent)

    kids =
      element.kids
      |> Enum.sort()
      |> Enum.map(fn
        {_, _, _, {:element, id}} -> ref(Map.fetch!(ids, id))
        {_, _, _, item} -> item
      end)

    %{
      "Type" => {:name, "StructElem"},
      "S" => {:name, element.role},
      "P" => ref(parent),
      "K" => kids
    }
    |> optional("NS", if(ns, do: ref(ns)))
    |> optional("Alt", if(element.alt, do: InfoCodec.encode_text(element.alt)))
    |> optional("Lang", if(lang = Map.get(element, :lang), do: InfoCodec.encode_text(lang)))
    |> optional("A", element.attributes)
  end

  defp ref(id), do: {:ref, {id, 0}}

  defp optional(dictionary, key, value),
    do: if(is_nil(value), do: dictionary, else: Map.put(dictionary, key, value))

  defp error(message), do: Diagnostics.error(:structure, :unsupported_pdf_feature, message)
end
