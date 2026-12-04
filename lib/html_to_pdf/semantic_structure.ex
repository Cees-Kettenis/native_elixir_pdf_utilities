defmodule NativeElixirPdfUtilities.HtmlToPdf.SemanticStructure do
  @moduledoc false

  alias NativeElixirPdfUtilities.HtmlToPdf.StyledText
  alias NativeElixirPdfUtilities.Validators.{HtmlValidator, LanguageValidator}

  @container_roles ~w(Document Art Part Sect Aside Div LBody TH TD)
  @passage_roles ~w(P H1 H2 H3 H4 H5 H6 H7 H8 H9 Span Link)
  @skipped ~w(head title meta style script template source track)
  @roles %{
    "article" => "Art",
    "main" => "Sect",
    "section" => "Sect",
    "nav" => "Sect",
    "aside" => "Sect",
    "p" => "P",
    "blockquote" => "BlockQuote",
    "pre" => "P",
    "ul" => "L",
    "ol" => "L",
    "li" => "LI",
    "table" => "Table",
    "caption" => "Caption",
    "thead" => "THead",
    "tbody" => "TBody",
    "tfoot" => "TFoot",
    "tr" => "TR",
    "td" => "TD",
    "th" => "TH",
    "figure" => "Div",
    "figcaption" => "Caption",
    "img" => "Figure",
    "svg" => "Figure",
    "input" => "Form",
    "textarea" => "Form",
    "select" => "Form"
  }

  @doc false
  @spec prepare(map(), keyword()) :: map()
  def prepare(tree, opts) do
    if Keyword.get(opts, :tagged, false) do
      path = [%{id: 0, role: "Document", alt: nil, attributes: nil}]

      context = %{
        labels: labels(tree.children),
        lang: opts[:lang] || "",
        forms: Keyword.get(opts, :forms, :interactive),
        version: Keyword.get(opts, :pdf_version, 1)
      }

      {children, _} = walk(tree.children, path, [1], context)
      %{tree | children: children}
    else
      tree
    end
  end

  @doc "Tags a styled child at its host position, including after viewport reflow."
  @spec prepare_child(map(), map()) :: map()
  def prepare_child(tree, surface) do
    case surface do
      %{semantic_parent: {[%{id: host} | _] = path, lang, forms, version}} ->
        context = %{
          labels: labels(tree.children),
          lang: lang,
          forms: forms,
          version: version
        }

        {children, _} = walk(tree.children, path, [1 | host], context)
        %{tree | children: children}

      _ ->
        tree
    end
  end

  # Siblings sort by their local ordinal. The tail identifies the owning
  # viewport instance even when the same child document appears twice.
  defp advance([ordinal | scope], count \\ 1), do: [ordinal + count | scope]

  defp language_override(lang, inherited) do
    if String.downcase(lang, :ascii) != String.downcase(inherited, :ascii), do: lang
  end

  # A display:contents label can produce several sibling boxes. Carry its
  # association once, including when the first fragment is the control itself.
  @doc false
  @spec bind_label([map()], reference(), [non_neg_integer()]) :: [map()]
  def bind_label(rendered, target, order) do
    text =
      rendered
      |> NativeElixirPdfUtilities.HtmlToPdf.StyledText.descendant_text(:label)
      |> String.replace(~r/\s+/u, " ")
      |> String.trim()

    case {text, rendered} do
      {"", _} ->
        rendered

      {text, [first | rest]} ->
        labels = [{target, order, text} | Map.get(first, :_pdf_labels, [])]
        [Map.put(first, :_pdf_labels, labels) | rest]
    end
  end

  defp labels(children) do
    children
    |> collect_labels(%{})
    |> Map.new(fn {target, labels} ->
      {target, labels |> Enum.sort_by(&elem(&1, 0)) |> Enum.map_join(" ", &elem(&1, 1))}
    end)
  end

  defp collect_labels(children, acc) do
    Enum.reduce(children, acc, fn node, acc ->
      acc =
        Enum.reduce(Map.get(node, :_pdf_labels, []), acc, fn {target, order, text}, acc ->
          Map.update(acc, target, [{order, text}], &[{order, text} | &1])
        end)

      collect_labels(Map.get(node, :children, []), acc)
    end)
  end

  defp walk(children, path, next, context) do
    children
    |> Enum.chunk_by(&Map.get(&1, :_pdf_contents_heading))
    |> Enum.flat_map_reduce({path, next}, fn
      [%{_pdf_contents_heading: {owner, level}} | _] = group, {path, next} ->
        lang = element_language(owner, :heading, context.lang)

        heading =
          Map.put(descriptor(next, "H#{level}"), :lang, language_override(lang, context.lang))

        {group, {[_heading | parent], next}} =
          walk_siblings(group, [heading | path], advance(next), %{context | lang: lang})

        {group, {parent, next}}

      group, {path, next} ->
        walk_siblings(group, path, next, context)
    end)
  end

  defp walk_siblings(children, path, next, context) do
    Enum.map_reduce(children, {path, next}, fn child, {path, next} ->
      HtmlValidator.reserve_render_resource(:max_work, 1, :layout)
      node(child, path, next, context)
    end)
  end

  defp node(node, path, next, context) do
    case node do
      %{_pdf_aria_hidden: true} ->
        # Hidden descendants still occupy their enclosing anchor's hit area.
        # Carry only that annotation owner; the paint remains an artifact.
        case Enum.drop_while(path, &(&1.role != "Link")) do
          [] -> {node, {path, next}}
          owner -> {hidden_link_region(node, {owner, next}), {path, advance(next)}}
        end

      %{tag: tag} when tag in @skipped ->
        {node, {path, next}}

      %{style: %{display: :none}} ->
        {node, {path, next}}

      %{type: :text, style: style, text: text} ->
        if hd(path).role in @container_roles and String.trim(text) == "" do
          {node, {path, next}}
        else
          {text_path, next} = paragraph_path(path, next)

          {%{node | style: Map.put(style, :_pdf_semantic, {text_path, next})},
           {path, advance(next)}}
        end

      %{type: :element, style: %{embedded_document: surface}} ->
        host_lang = element_language(node, node.tag, context.lang)
        attrs = Map.get(node, :attributes, %{})

        {surface, resume} =
          case surface do
            %{svg_image: _} ->
              figure = %{descriptor(next, "Figure") | alt: attrs["aria-label"] || attrs["title"]}
              figure = Map.put(figure, :lang, language_override(host_lang, context.lang))

              {Map.put(surface, :_pdf_semantic, {[figure | path], [1 | next]}),
               {path, advance(next)}}

            %{prepared_dom: dom} ->
              root = Enum.find(dom.children, %{}, &match?(%{tag: "html"}, &1))
              lang = element_language(root, :embedded_root, host_lang)

              # ISO 32000-2 Annex L excludes a Div under P or Span. Lift the
              # document above the surrounding inline passage, then resume
              # that passage with fresh IDs after the host's source position.
              {passage, parent} = Enum.split_while(path, &(&1.role in @passage_roles))
              override = if passage == [], do: language_override(lang, context.lang), else: lang
              group = Map.put(descriptor(next, "Div"), :lang, override)

              surface =
                Map.put(
                  surface,
                  :semantic_parent,
                  {[group | parent], lang, context.forms, context.version}
                )

              resume =
                Enum.reduce(Enum.reverse(passage), {parent, advance(next)}, fn element,
                                                                               {path, id} ->
                  HtmlValidator.reserve_render_resource(:max_work, 1, :layout)
                  {[%{element | id: id} | path], advance(id)}
                end)

              {surface, resume}
          end

        {put_in(node.style.embedded_document, surface), resume}

      %{type: :element, tag: tag, children: children} ->
        element(node, tag, children, path, next, context)

      _ ->
        {node, {path, next}}
    end
  end

  defp hidden_link_region(node, semantic) do
    HtmlValidator.reserve_render_resource(:max_work, 1, :layout)
    node = Map.update!(node, :style, &Map.put(&1, :_pdf_semantic, {:link_region, semantic}))

    case Map.fetch(node, :children) do
      {:ok, children} -> %{node | children: Enum.map(children, &hidden_link_region(&1, semantic))}
      :error -> node
    end
  end

  defp element(node, tag, children, parent_path, next, context) do
    attrs = Map.get(node, :attributes, %{})

    role =
      case StyledText.heading_level(node) do
        nil -> role(tag, attrs, context)
        level -> "H#{level}"
      end

    lang = element_language(node, tag, context.lang)

    override = language_override(lang, context.lang)

    descriptor =
      cond do
        role ->
          element_descriptor(next, role, attrs, context.labels, node)

        not is_nil(override) and tag != "img" ->
          # A language scope on ordinary HTML needs a structure element of its own.
          role =
            if node.style.display in [:inline, :inline_block, :inline_flex, :inline_grid] or
                 hd(parent_path).role not in @container_roles,
               do: "Span",
               else: "Div"

          descriptor(next, role)

        true ->
          nil
      end

    {path, next} =
      case descriptor do
        nil ->
          {parent_path, next}

        descriptor ->
          {path, next} =
            if descriptor.role in ["Link", "Form", "Span"],
              do: paragraph_path(parent_path, next),
              else: {parent_path, next}

          {[Map.merge(descriptor, %{id: next, lang: override}) | path], advance(next)}
      end

    context = %{context | lang: lang}

    {style, path, next} =
      case role do
        "LI" ->
          marker = {[descriptor(next, "Lbl") | path], next}

          {Map.put(node.style, :_pdf_list_marker, marker),
           [descriptor(advance(next), "LBody") | path], advance(next, 2)}

        role when role in ["TH", "TD"] ->
          {Map.put(node.style, :_pdf_cell_id, hd(path).id), path, next}

        role when role in ["Figure", "Form", "Span", "Link"] ->
          {Map.put(node.style, :_pdf_semantic, {path, next}), path, advance(next)}

        _ ->
          {node.style, path, next}
      end

    # A reused map gets a fresh range of Link IDs at each image's source
    # position. Keep the original area list shared, including its no-link masks.
    {style, next} =
      case style do
        %{_image_map: %{areas: areas} = model} ->
          {link_parent, first} = paragraph_path(parent_path, next)
          count = length(areas)
          HtmlValidator.reserve_render_resource(:max_work, count, :layout)
          model = Map.put(model, :semantic_links, {link_parent, first, override})
          {%{style | _image_map: model}, advance(first, count)}

        _ ->
          {style, next}
      end

    {children, {resumed_path, next}} = walk(children, path, next, context)

    # Discard the roles introduced by this element while retaining any
    # continuation of an enclosing paragraph or inline language scope.
    parent_path =
      if resumed_path == path,
        do: parent_path,
        else: Enum.drop(resumed_path, length(path) - length(parent_path))

    {%{node | style: style, children: children}, {parent_path, next}}
  end

  defp element_language(node, tag, inherited) do
    # The root language was resolved before styling, including the caller's override.
    case LanguageValidator.language_attribute(node) do
      {:ok, value} when tag != "html" ->
        if LanguageValidator.valid_identifier?(value), do: value, else: ""

      _ ->
        inherited
    end
  end

  defp paragraph_path([%{role: role} | _] = path, next) do
    if role in @container_roles,
      do: {[descriptor(next, "P") | path], advance(next)},
      else: {path, next}
  end

  defp role(tag, attrs, context) do
    case {tag, attrs, context} do
      {"article", _, %{version: 2}} -> "Part"
      {"aside", _, %{version: 2}} -> "Aside"
      {"blockquote", _, %{version: 2}} -> "Div"
      {"img", %{"alt" => ""}, _} -> nil
      {"a", %{"href" => _}, _} -> "Link"
      {tag, _, %{forms: :static}} when tag in ["input", "textarea", "select"] -> "Span"
      _ -> Map.get(@roles, tag)
    end
  end

  defp element_descriptor(next, role, attrs, labels, node) do
    case role do
      "Link" ->
        text =
          node.children
          |> StyledText.descendant_text(:link)
          |> String.replace(~r/[\t\n\f\r ]+/, " ")
          |> String.trim()

        label = String.trim(attrs["aria-label"] || "")
        link = %{descriptor(next, role) | alt: if(label != "", do: label)}
        Map.put(link, :link_text, if(text != "", do: text))

      "Figure" ->
        %{descriptor(next, role) | alt: attrs["alt"] || attrs["aria-label"]}

      role when role in ["Form", "Span"] ->
        alt =
          Enum.find(
            [
              attrs["aria-label"],
              labels[Map.get(node, :_selector_id)],
              attrs["title"],
              attrs["name"]
            ],
            &(is_binary(&1) and String.trim(&1) != "")
          )

        %{descriptor(next, role) | alt: alt}

      role when role in ["TH", "TD"] ->
        %{descriptor(next, role) | attributes: table_attributes(node.style[:_table_cell])}

      _ ->
        descriptor(next, role)
    end
  end

  defp table_attributes(cell) do
    scope =
      case {cell[:tag], cell[:scope]} do
        {"th", :row} -> %{"Scope" => {:name, "Row"}}
        {"th", :col} -> %{"Scope" => {:name, "Column"}}
        _ -> %{}
      end

    spans =
      for {key, span} <- [{"RowSpan", cell[:rowspan]}, {"ColSpan", cell[:colspan]}],
          is_integer(span) and span > 1,
          into: scope,
          do: {key, span}

    if map_size(spans) > 0, do: Map.put(spans, "O", {:name, "Table"})
  end

  @doc false
  @spec placed_cell([map()], map(), pos_integer()) :: [map()]
  def placed_cell(boxes, style, rowspan) do
    # HTML can imply rows beyond the last painted row of a group. Keep the
    # logical model intact and record the actual PDF cell attributes on its
    # fragments, including any fragments shared with a nested table.
    case style do
      %{_pdf_cell_id: id, _table_cell: cell} when cell.rowspan != rowspan ->
        entry = {id, table_attributes(%{cell | rowspan: rowspan})}

        Enum.map(
          boxes,
          &Map.put(&1, :pdf_cell_attributes, [entry | Map.get(&1, :pdf_cell_attributes, [])])
        )

      _ ->
        boxes
    end
  end

  defp descriptor(id, role), do: %{id: id, role: role, alt: nil, attributes: nil}

  @doc false
  @spec image_map_link(map(), map(), non_neg_integer(), map()) :: map()
  def image_map_link(box, model, index, area) do
    case model do
      %{semantic_links: {parent, first, lang}} ->
        id = advance(first, index)
        link = Map.merge(descriptor(id, "Link"), %{alt: area.alt, lang: lang})
        Map.put(box, :pdf_semantic, {[link | parent], id})

      _ ->
        box
    end
  end

  @doc false
  @spec paint(map(), map()) :: map()
  def paint(box, style) do
    case style do
      %{_pdf_semantic: {:link_region, owner}} -> Map.put(box, :pdf_link_semantic, owner)
      %{_pdf_semantic: semantic} -> Map.put(box, :pdf_semantic, semantic)
      _ -> box
    end
  end

  @doc false
  @spec marker_nodes([map()], map()) :: [map()]
  def marker_nodes(nodes, style) do
    case style do
      %{_pdf_list_marker: marker} ->
        Enum.map(
          nodes,
          &Map.update!(&1, :style, fn paint -> Map.put(paint, :_pdf_semantic, marker) end)
        )

      _ ->
        nodes
    end
  end
end
