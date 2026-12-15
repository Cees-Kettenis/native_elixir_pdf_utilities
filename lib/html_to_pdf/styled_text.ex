defmodule NativeElixirPdfUtilities.HtmlToPdf.StyledText do
  @moduledoc false

  alias NativeElixirPdfUtilities.HtmlToPdf.Visibility

  @doc false
  @spec heading_level(map()) :: 1..9 | nil
  def heading_level(node) do
    case node do
      %{type: :element, tag: <<"h", base>>, style: style, children: children}
      when base in ?1..?6 and is_list(children) ->
        Map.get(style, :heading_level, base - ?0)

      _ ->
        nil
    end
  end

  @doc false
  @spec heading_anchor(map()) :: map() | nil
  def heading_anchor(block) do
    if level = heading_level(block) do
      title =
        block.children
        |> descendant_text(:bookmark)
        |> String.replace(~r/\s+/u, " ")
        |> String.trim()

      if title != "", do: %{title: title, level: level}
    end
  end

  # Layout receives the promoted children. A tagged render also needs the
  # heading that owns them, including non-text children such as linked images.
  @doc false
  @spec contents_children(map(), map() | nil) :: [map()]
  def contents_children(element, tagged_owner) do
    children =
      case heading_anchor(element) do
        nil -> element.children
        heading -> mark_heading_text(element.children, Map.put(heading, :id, make_ref()))
      end

    case {tagged_owner, heading_level(element)} do
      {owner, level} when is_map(owner) and is_integer(level) ->
        owner = Map.take(owner, [:_selector_id, :attributes, :attribute_namespaces])
        Enum.map(children, &Map.put(&1, :_pdf_contents_heading, {owner, level}))

      _ ->
        children
    end
  end

  defp mark_heading_text(children, anchor) do
    Enum.map(children, fn child ->
      case child do
        %{type: :text, style: style} ->
          if Visibility.hidden?(style),
            do: child,
            else: %{child | style: Map.put(style, :_contents_heading, anchor)}

        %{style: style, children: [_ | _] = nested} when style.display != :none ->
          %{child | children: mark_heading_text(nested, anchor)}

        _ ->
          child
      end
    end)
  end

  @doc false
  @spec descendant_text([map()], :baseline | :bookmark | :label | :link) :: String.t()
  def descendant_text(children, purpose) do
    Enum.map_join(children, "", fn child ->
      case child do
        %{style: %{display: :none}} ->
          ""

        %{_pdf_aria_hidden: true} when purpose == :link ->
          ""

        %{tag: tag, attributes: attrs, style: style}
        when purpose == :link and tag in ["img", "svg"] ->
          if Visibility.hidden?(style), do: "", else: attrs["aria-label"] || attrs["alt"] || ""

        %{tag: tag} when purpose == :label and tag in ["input", "select", "textarea"] ->
          ""

        %{type: :text, text: text, style: style} when purpose in [:bookmark, :label, :link] ->
          if Visibility.hidden?(style), do: "", else: text

        %{type: :text, text: text} ->
          text

        %{type: :element, tag: "br"} ->
          " "

        %{children: nested, style: %{display: display}}
        when purpose == :link and
               display in [
                 :block,
                 :flex,
                 :grid,
                 :list_item,
                 :table,
                 :table_row_group,
                 :table_row,
                 :table_cell
               ] ->
          " " <> descendant_text(nested, purpose) <> " "

        %{children: nested} when is_list(nested) ->
          descendant_text(nested, purpose)

        _ ->
          ""
      end
    end)
  end
end
