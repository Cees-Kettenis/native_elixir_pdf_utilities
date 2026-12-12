defmodule NativeElixirPdfUtilities.Validators.XmpValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.{Diagnostics, Limits}
  alias NativeElixirPdfUtilities.Pdf.{InfoCodec, Reader}

  alias NativeElixirPdfUtilities.Validators.{
    PdfDateValidator,
    PdfValidator,
    ResourceBudgetValidator
  }

  @rdf "http://www.w3.org/1999/02/22-rdf-syntax-ns#"
  @xml "http://www.w3.org/XML/1998/namespace"
  @meta "adobe:ns:meta/"
  @dc "http://purl.org/dc/elements/1.1/"
  @pdf "http://ns.adobe.com/pdf/1.3/"
  @xmp "http://ns.adobe.com/xap/1.0/"
  @properties %{
    "Title" => {@dc, "dc", "title", "Alt"},
    "Subject" => {@dc, "dc", "description", "Alt"},
    "Author" => {@dc, "dc", "creator", "Seq"},
    "Keywords" => {@pdf, "pdf", "Keywords", nil},
    "Producer" => {@pdf, "pdf", "Producer", nil},
    "CreationDate" => {@xmp, "xmp", "CreateDate", nil},
    "ModDate" => {@xmp, "xmp", "ModifyDate", nil}
  }

  @doc false
  @spec load(map()) :: {:ok, map() | nil} | {:error, Diagnostics.detailed_error()}
  def load(%{document: document} = context) do
    reference = get_in(context, [:catalog, "Metadata"])

    with {:ok, value} <- PdfValidator.resolve(document, reference, missing_reference: :null) do
      case value do
        nil ->
          {:ok, nil}

        _ ->
          with {:ok, stream} <- PdfValidator.validate_stream(document, reference),
               {:ok, packet} <- Reader.decoded_stream(document, reference),
               {:ok, root} <- parse(packet),
               [children] = rdf_roots(root),
               descriptions = descriptions(children),
               {:ok, subject} <- document_subject(descriptions),
               {:ok, fields} <- fields(descriptions) do
            {:ok, %{tree: root, dictionary: stream.dictionary, fields: fields, subject: subject}}
          end
      end
    end
  end

  @doc false
  @spec update(map() | nil, map()) ::
          {:ok, {:stream, map(), binary()}} | {:error, Diagnostics.detailed_error()}
  def update(metadata, patch) do
    %{tree: tree, dictionary: dictionary, fields: fields, subject: subject} =
      metadata || new_packet()

    with {:ok, edits} <- edits(patch, fields),
         tree <- rewrite_packet(tree, edits, subject),
         :ok <- ResourceBudgetValidator.reserve(:max_work, map_size(edits), :metadata) do
      packet = serialize(tree)

      dictionary =
        dictionary
        |> Map.drop(~w(Length Filter DecodeParms F FFilter FDecodeParms))
        |> Map.merge(%{"Type" => {:name, "Metadata"}, "Subtype" => {:name, "XML"}})

      {:ok, {:stream, dictionary, IO.iodata_to_binary(packet)}}
    end
  end

  defp new_packet do
    description = {@rdf, "Description", "rdf", [{@rdf, "about", "rdf", ""}], []}
    rdf = {@rdf, "RDF", "rdf", [{nil, "rdf", "xmlns", @rdf}], [description]}
    metadata = {@meta, "xmpmeta", "x", [{nil, "x", "xmlns", @meta}], [rdf]}

    tree = [
      {:pi, "xpacket", ~s(begin="﻿" id="W5M0MpCehiHzreSzNTczkc9d")},
      metadata,
      {:pi, "xpacket", ~s(end="w")}
    ]

    %{tree: tree, dictionary: %{}, fields: %{}, subject: ""}
  end

  @doc "Scans XMP events under shared XML limits, leaving packet interpretation to the caller."
  @spec scan(binary(), state, (term(), state -> state)) ::
          {:ok, state, binary()} | :invalid_xml | {:error, Diagnostics.detailed_error()}
        when state: term()
  def scan(packet, initial, handler) do
    ResourceBudgetValidator.with_budget(fn ->
      with :ok <- ResourceBudgetValidator.reserve(:max_work, byte_size(packet), :metadata) do
        event_fun = fn event, _location, {state, depth} ->
          with :ok <- ResourceBudgetValidator.reserve(:max_entries, 1, :metadata),
               {:ok, depth} <- event_depth(event, depth) do
            {handler.(event, state), depth}
          else
            failure -> throw({:xmp_error, failure})
          end
        end

        case :xmerl_sax_parser.stream(packet, [
               :disallow_entities,
               {:external_entities, :none},
               {:event_fun, event_fun},
               {:event_state, {initial, 0}}
             ]) do
          {:ok, {state, 0}, rest} -> {:ok, state, rest}
          {:xmp_error, _, failure, _, _} -> failure
          _ -> :invalid_xml
        end
      end
    end)
  end

  defp event_depth(event, depth) do
    case event do
      {:startElement, _, _, _, attributes} ->
        if depth >= Limits.get(:max_depth) do
          Diagnostics.error(:limits, :resource_limit_exceeded, "XMP exceeds max_depth")
        else
          with :ok <- ResourceBudgetValidator.reserve(:max_work, length(attributes), :metadata),
               do: {:ok, depth + 1}
        end

      {:endElement, _, _, _} ->
        {:ok, depth - 1}

      _ ->
        {:ok, depth}
    end
  end

  defp parse(packet) do
    state = %{stack: [], nodes: [], declarations: []}

    case scan(packet, state, &xml_event/2) do
      {:ok, %{nodes: nodes, stack: []}, rest} ->
        if Regex.match?(~r/\A(?:[ \r\t\n]|<\?xpacket[ \t]+end=["'][rw]["'][ \t]*\?>)*\z/, rest) do
          nodes = Enum.reverse(nodes, [{:raw, rest}])
          if length(rdf_roots(nodes)) == 1, do: {:ok, nodes}, else: invalid_packet()
        else
          invalid_packet()
        end

      {:error, _} = error ->
        error

      :invalid_xml ->
        invalid_packet()
    end
  end

  defp xml_event(event, state) do
    case event do
      {:startPrefixMapping, [], uri} ->
        %{state | declarations: [{nil, "xmlns", "", to_string(uri)} | state.declarations]}

      {:startPrefixMapping, prefix, uri} ->
        %{
          state
          | declarations: [{nil, to_string(prefix), "xmlns", to_string(uri)} | state.declarations]
        }

      {:startElement, uri, name, {prefix, _}, attrs} ->
        attrs =
          Enum.map(attrs, fn {uri, prefix, name, value} ->
            {to_string(uri), to_string(name), to_string(prefix), to_string(value)}
          end)

        if length(Enum.uniq_by(attrs, fn {uri, name, _, _} -> {uri, name} end)) != length(attrs) do
          throw({:xmp_error, invalid_packet()})
        end

        node =
          {to_string(uri), to_string(name), to_string(prefix), state.declarations ++ attrs, []}

        %{state | stack: [node | state.stack], declarations: []}

      {:endElement, _, _, _} ->
        [{uri, name, prefix, attrs, children} | stack] = state.stack

        append(
          %{state | stack: stack},
          {uri, name, prefix, attrs, Enum.reverse(children)}
        )

      {type, chars} when type in [:characters, :ignorableWhitespace] ->
        append(state, {:text, to_string(chars)})

      {:comment, chars} ->
        append(state, {:comment, to_string(chars)})

      {:processingInstruction, target, data} ->
        append(state, {:pi, to_string(target), to_string(data)})

      {:startDTD, _, _, _} ->
        throw({:xmp_error, invalid_packet()})

      :endDTD ->
        throw({:xmp_error, invalid_packet()})

      _ ->
        state
    end
  end

  defp append(state, node) do
    case state.stack do
      [] ->
        %{state | nodes: [node | state.nodes]}

      [{uri, name, prefix, attrs, nodes} | stack] ->
        %{state | stack: [{uri, name, prefix, attrs, [node | nodes]} | stack]}
    end
  end

  defp rdf_roots(nodes) do
    Enum.flat_map(nodes, fn
      {@rdf, "RDF", _, _, children} -> [children]
      {@meta, "xmpmeta", _, _, children} -> rdf_roots(children)
      _ -> []
    end)
  end

  defp fields(descriptions) do
    Enum.reduce_while(@properties, {:ok, %{}}, fn {key, property}, {:ok, fields} ->
      case find_property(descriptions, property) do
        [] -> {:cont, {:ok, fields}}
        [entry] -> {:cont, {:ok, Map.put(fields, key, entry)}}
        _ -> {:halt, error("XMP contains multiple values for /#{key}")}
      end
    end)
  end

  defp descriptions(nodes), do: Enum.filter(nodes, &match?({@rdf, "Description", _, _, _}, &1))

  defp document_subject(descriptions) do
    # Legacy packets can mix empty or missing identifiers with a single AboutURI.
    subjects =
      descriptions
      |> Enum.map(fn {_, _, _, attrs, _} -> attribute(attrs, @rdf, "about") end)
      |> Enum.reject(&(&1 in [nil, ""]))
      |> Enum.uniq()

    case subjects do
      [] -> {:ok, ""}
      [subject] -> {:ok, subject}
      _ -> error("XMP contains conflicting document rdf:about identifiers")
    end
  end

  defp find_property(descriptions, {uri, _prefix, name, _container}) do
    Enum.flat_map(descriptions, fn {_, _, _, attrs, children} ->
      elements = Enum.filter(children, &match?({^uri, ^name, _, _, _}, &1))

      case attribute(attrs, uri, name) do
        nil -> elements
        value -> [{:attribute, value} | elements]
      end
    end)
  end

  @doc false
  @spec value(map() | nil, binary()) ::
          {:ok, binary() | NaiveDateTime.t()} | :absent | {:error, Diagnostics.detailed_error()}
  def value(metadata, key) do
    with %{fields: %{^key => entry}} <- metadata,
         {_uri, _prefix, _name, container} <- Map.fetch!(@properties, key),
         {:ok, value} <- property_text(entry, container) do
      if key in ["CreationDate", "ModDate"], do: xmp_date(value, key), else: {:ok, value}
    else
      :error -> error("XMP /#{key} uses an unsupported property representation")
      _ -> :absent
    end
  end

  defp property_text(entry, container) do
    case entry do
      {:attribute, value} ->
        {:ok, value}

      {_, _, _, attrs, children} ->
        if Enum.any?(attrs, fn {uri, name, _, _} ->
             uri == @rdf and name in ["resource", "parseType", "datatype"]
           end) do
          :error
        else
          read_property_children(children, container)
        end
    end
  end

  defp read_property_children(children, container) do
    case Enum.reject(children, &whitespace?/1) do
      [{@rdf, ^container, _, _, items}] when not is_nil(container) ->
        items = Enum.reject(items, &whitespace?/1)

        if items != [] and Enum.all?(items, &match?({@rdf, "li", _, _, _}, &1)) do
          property_text(Enum.find(items, &default_language?/1) || hd(items), nil)
        else
          :error
        end

      _ ->
        text_content(children)
    end
  end

  defp text_content(nodes) do
    if Enum.all?(nodes, &match?({:text, _}, &1)),
      do: {:ok, Enum.map_join(nodes, &elem(&1, 1))},
      else: :error
  end

  defp default_language?({_, _, _, attrs, _}), do: attribute(attrs, @xml, "lang") == "x-default"

  defp whitespace?(node) do
    case node do
      {:text, text} -> String.trim(text) == ""
      {:comment, _} -> true
      {:pi, _, _} -> true
      _ -> false
    end
  end

  defp attribute(attrs, uri, name) do
    Enum.find_value(attrs, fn
      {^uri, ^name, _, value} -> value
      _ -> nil
    end)
  end

  defp xmp_date(date, key) do
    normalized =
      case date do
        <<year::binary-size(4)>> ->
          {:ok, "D:" <> year}

        <<year::binary-size(4), "-", month::binary-size(2)>> ->
          {:ok, "D:" <> year <> month}

        date ->
          date = Regex.replace(~r/(T\d{2}:\d{2})(Z|[+-]\d{2}:\d{2})?\z/, date, ~S(\1:00\2))
          PdfDateValidator.normalize_date(date)
      end

    with {:ok, date} <- normalized,
         {:ok, value, _} <- PdfDateValidator.parse_date(date) do
      {:ok, value}
    else
      _ -> error("XMP /#{key} is not a valid date")
    end
  end

  defp edits(patch, fields) do
    Enum.reduce_while(patch, {:ok, %{}}, fn {key, value}, {:ok, edits} ->
      {uri, _prefix, name, container} = property = Map.fetch!(@properties, key)
      old = Map.get(fields, key)

      with :ok <- editable(old, container),
           {:ok, replacement} <- replacement(key, property, value, old) do
        {:cont, {:ok, Map.put(edits, {uri, name}, replacement)}}
      else
        :error -> {:halt, error("XMP /#{key} cannot be safely updated")}
      end
    end)
  end

  defp editable(old, container) do
    if is_nil(old) or match?({:ok, _}, property_text(old, container)), do: :ok, else: :error
  end

  defp replacement(key, {uri, prefix, name, container}, value, old) do
    case value do
      :remove ->
        {:ok, nil}

      {_kind, bytes} ->
        with {:ok, text} <- InfoCodec.decode_text(bytes),
             true <- valid_xml_text?(text) do
          text = if key in ["CreationDate", "ModDate"], do: iso_date(text), else: text
          children = property_children(container, text, old)

          {prefix, attrs} =
            case old do
              {^uri, ^name, existing_prefix, attrs, _} -> {existing_prefix, attrs}
              _ -> {prefix, [{nil, prefix, "xmlns", uri}]}
            end

          {:ok, {uri, name, prefix, attrs, children}}
        else
          _ -> :error
        end
    end
  end

  defp valid_xml_text?(text),
    do: not Regex.match?(~r/[\x00-\x08\x0B\x0C\x0E-\x1F\x{FFFE}\x{FFFF}]/u, text)

  defp iso_date(text) do
    {:ok, date, details} = PdfDateValidator.parse_date(text)
    lengths = %{year: 4, month: 7, day: 10, hour: 16, minute: 16, second: 19}
    length = Map.fetch!(lengths, details.precision)
    # ISO 8601 in XMP allows a zone on timestamps. Use the PDF date's
    # implicit components when its timezone accompanies a partial date.
    length = if details.timezone, do: max(length, 16), else: length
    iso = binary_part(NaiveDateTime.to_iso8601(date), 0, length)

    case details.timezone do
      nil ->
        iso

      :utc ->
        iso <> "Z"

      {sign, hour, minute} ->
        pad = &String.pad_leading(Integer.to_string(&1), 2, "0")
        iso <> Atom.to_string(sign) <> pad.(hour) <> ":" <> pad.(minute)
    end
  end

  defp property_children(container, text, old) do
    if is_nil(container), do: [{:text, text}], else: list_property_children(container, text, old)
  end

  defp list_property_children(container, text, old) do
    old_container =
      case old do
        {_, _, _, _, children} ->
          Enum.find(children, &match?({@rdf, ^container, _, _, _}, &1))

        _ ->
          nil
      end

    {uri, name, prefix, attrs, items} =
      old_container || {@rdf, container, "rdf", [{nil, "rdf", "xmlns", @rdf}], []}

    item_attrs = if container == "Alt", do: [{@xml, "lang", "xml", "x-default"}], else: []
    item = {@rdf, "li", "rdf", [{nil, "rdf", "xmlns", @rdf} | item_attrs], [{:text, text}]}

    items =
      if container == "Alt" do
        [
          item
          | Enum.reject(items, fn node ->
              match?({@rdf, "li", _, _, _}, node) and default_language?(node)
            end)
        ]
      else
        case Enum.split_while(items, &(not match?({@rdf, "li", _, _, _}, &1))) do
          {before, [_old | rest]} -> before ++ [item | rest]
          {before, []} -> before ++ [item]
        end
      end

    [{uri, name, prefix, attrs, items}]
  end

  defp rewrite_packet(nodes, edits, subject) do
    Enum.map(nodes, fn
      {@meta, "xmpmeta", prefix, attrs, children} ->
        {@meta, "xmpmeta", prefix, attrs, rewrite_packet(children, edits, subject)}

      {@rdf, "RDF", prefix, attrs, children} ->
        descriptions = descriptions(children)

        missing =
          Map.reject(edits, fn {{uri, name}, _} ->
            find_property(descriptions, {uri, nil, name, nil}) != []
          end)

        children =
          if descriptions == [] do
            children ++
              [
                {@rdf, "Description", "rdf",
                 [{nil, "rdf", "xmlns", @rdf}, {@rdf, "about", "rdf", ""}], []}
              ]
          else
            children
          end

        {children, _} =
          Enum.map_reduce(children, missing, fn
            {@rdf, "Description", prefix, attrs, children}, pending ->
              {changed_attrs, attrs} =
                Enum.split_with(attrs, fn {uri, name, _, _} ->
                  Map.has_key?(edits, {uri, name})
                end)

              children =
                Enum.flat_map(children, fn
                  {uri, name, _, _, _} = child -> as_nodes(Map.get(edits, {uri, name}, child))
                  child -> [child]
                end)

              converted_attrs =
                Enum.flat_map(changed_attrs, fn {uri, name, _, _} ->
                  as_nodes(edits[{uri, name}])
                end)

              {additions, pending} =
                if (attribute(attrs, @rdf, "about") || "") == subject do
                  {pending |> Enum.sort() |> Enum.flat_map(fn {_, value} -> as_nodes(value) end),
                   %{}}
                else
                  {[], pending}
                end

              {{@rdf, "Description", prefix, attrs, children ++ converted_attrs ++ additions},
               pending}

            node, pending ->
              {node, pending}
          end)

        {@rdf, "RDF", prefix, attrs, children}

      node ->
        node
    end)
  end

  defp as_nodes(node), do: if(is_nil(node), do: [], else: [node])

  defp serialize(nodes), do: Enum.map(nodes, &serialize_node/1)

  defp serialize_node(node) do
    case node do
      {:raw, text} ->
        text

      {:text, text} ->
        escape(text)

      {:comment, text} ->
        ["<!--", text, "-->"]

      {:pi, name, data} ->
        ["<?", name, " ", data, "?>"]

      {_, name, prefix, attrs, children} ->
        name = qualified(prefix, name)

        attrs =
          Enum.map(attrs, fn {_, name, prefix, value} ->
            [" ", qualified(prefix, name), "=\"", escape(value), "\""]
          end)

        ["<", name, attrs, ">", serialize(children), "</", name, ">"]
    end
  end

  defp qualified(prefix, name), do: if(prefix == "", do: name, else: [prefix, ":", name])

  defp escape(text) do
    text
    |> String.replace("&", "&amp;")
    |> String.replace("<", "&lt;")
    |> String.replace(">", "&gt;")
    |> String.replace("\"", "&quot;")
    |> String.replace("\r", "&#13;")
    |> String.replace("\n", "&#10;")
    |> String.replace("\t", "&#9;")
  end

  defp invalid_packet, do: error("document /Metadata is not a supported XMP RDF packet")
  defp error(message), do: Diagnostics.error(:metadata, :invalid_pdf_input, message)
end
