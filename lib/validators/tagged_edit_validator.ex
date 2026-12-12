defmodule NativeElixirPdfUtilities.Validators.TaggedEditValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.{Diagnostics, Limits}
  alias NativeElixirPdfUtilities.Pdf.InfoCodec

  alias NativeElixirPdfUtilities.Validators.{
    IncrementalValidator,
    PdfTreeValidator,
    TaggedStructureValidator,
    PdfValidator
  }

  @doc "Prepares incremental reading-order and parent-tree changes for new page content."
  @spec prepare(map(), [map()], term(), pos_integer()) ::
          {:ok, {map(), list()}} | {:error, Diagnostics.detailed_error()}
  def prepare(context, pages, edit, first_id) do
    PdfValidator.with_reader_budget(fn ->
      doc = context.document

      with {:ok, root} <- PdfValidator.optional_entry(doc, context.catalog, "StructTreeRoot", nil) do
        cond do
          is_nil(root) ->
            with {:ok, info} <- PdfValidator.optional_entry(doc, context.catalog, "MarkInfo", %{}),
                 {:ok, marked} <- marked_info(doc, info),
                 :ok <-
                   TaggedStructureValidator.check_revision_claims(
                     doc,
                     context.catalog,
                     context.declaration.version,
                     IncrementalValidator.effective_target(context, nil),
                     true
                   ) do
              if marked == true, do: unsupported("missing structure tree"), else: {:ok, {%{}, []}}
            end

          edit == :overlay ->
            unsupported("an imported overlay has no supplied reading order or text equivalent")

          edit == :pagination ->
            {:ok,
             {Map.new(pages, &{&1.ref, %{opening: "/Artifact <</Type /Pagination>> BDC"}}), []}}

          true ->
            prepare_tree(context, pages, edit, first_id, root)
        end
      end
    end)
  end

  defp marked_info(doc, info) do
    if is_map(info),
      do: PdfValidator.optional_entry(doc, info, "Marked", false),
      else: unsupported("invalid /MarkInfo dictionary")
  end

  @doc "Preserves the accessible description when changing the contents of a bound annotation."
  @spec update_annotation(map(), tuple(), map(), map()) ::
          {:ok, list()} | {:error, Diagnostics.detailed_error()}
  def update_annotation(ctx, ref, before, edited) do
    doc = ctx.document

    with true <- before["Contents"] != edited["Contents"],
         {:ok, root} <- PdfValidator.optional_entry(doc, ctx.catalog, "StructTreeRoot", nil),
         false <- is_nil(root),
         %{} <- root,
         {:ok, key} <- PdfValidator.resolve(doc, before["StructParent"]),
         {:ok, tree} <- PdfTreeValidator.entries(doc, root["ParentTree"], "Nums"),
         {:ref, _} = owner <- tree[key],
         {:ok, %{"S" => {:name, "Annot"}} = node} <- PdfValidator.dictionary(doc, owner),
         {:ok, [child]} <- children(doc, node),
         {:ok, %{"Type" => {:name, "OBJR"}, "Obj" => ^ref}} <- PdfValidator.resolve(doc, child),
         {:ok, alt} <- PdfValidator.resolve(doc, node["Alt"]),
         {:ok, prior} <- PdfValidator.resolve(doc, before["Contents"]) do
      alt = description(alt, ctx.declaration.version)
      prior = description(prior, ctx.declaration.version)
      contents = description(edited["Contents"], ctx.declaration.version)

      cond do
        alt != "" and alt == prior and contents != "" ->
          with :ok <- permit_structure_revision(ctx),
               do: {:ok, [object(owner, Map.put(node, "Alt", edited["Contents"]))]}

        alt != "" and alt != prior ->
          {:ok, []}

        contents != "" ->
          {:ok, []}

        true ->
          unsupported("the edit would remove the annotation's accessible description")
      end
    else
      false -> {:ok, []}
      true -> {:ok, []}
      {:error, _} = error -> error
      _ -> unsupported("cannot locate a dedicated annotation owner in the parent tree")
    end
  end

  defp description(value, version) do
    with {kind, bytes} when kind in [:string, :hex] <- value,
         {:ok, text} <- InfoCodec.decode_text_for_version(bytes, version) do
      String.trim(text)
    else
      _ -> ""
    end
  end

  defp prepare_tree(ctx, pages, edit, id, root) do
    doc = ctx.document
    root_ref = ctx.catalog["StructTreeRoot"]

    with :ok <- permit_structure_revision(ctx),
         {:ref, _} <- root_ref,
         true <- is_map(root),
         {:ok, [parent_ref]} <- children(doc, root),
         {:ref, _} <- parent_ref,
         {:ok, parent} <- PdfValidator.dictionary(doc, parent_ref),
         true <- parent["S"] == {:name, "Document"} and parent["P"] == root_ref,
         true <- is_nil(parent["ActualText"]) and is_nil(parent["Alt"]),
         :ok <- standard_namespace(doc, parent),
         {:ok, kids} <- children(doc, parent),
         {:ok, anchors} <- anchors(doc, kids, parent["Pg"]),
         {:ok, entries} <- PdfTreeValidator.entries(doc, root["ParentTree"], "Nums"),
         {:ok, next} <- PdfValidator.optional_entry(doc, root, "ParentTreeNextKey", 0),
         true <- is_integer(next) and next >= 0,
         state = %{
           rows: %{},
           after_child: %{},
           objects: [],
           entries: entries,
           key: max(next, 1 + Enum.max(Map.keys(entries), fn -> -1 end)),
           id: id
         },
         {:ok, state} <- add_pages(pages, edit, state, ctx, anchors, kids, parent_ref, parent),
         :ok <-
           IncrementalValidator.validate_object_capacity(
             ctx,
             state.id - ctx.document.trailer["Size"]
           ) do
      pairs = state.entries |> Enum.sort() |> Enum.flat_map(fn {k, v} -> [k, v] end)

      root =
        Map.merge(root, %{"ParentTree" => %{"Nums" => pairs}, "ParentTreeNextKey" => state.key})

      kids = Enum.flat_map([nil | kids], &(List.wrap(&1) ++ List.wrap(state.after_child[&1])))
      parent = Map.put(parent, "K", kids)
      {:ok, {state.rows, [object(root_ref, root), object(parent_ref, parent) | state.objects]}}
    else
      {:error, _} = error ->
        error

      _ ->
        unsupported(
          "expected an indirect structure root and a single Document element without replacement text"
        )
    end
  end

  defp permit_structure_revision(ctx) do
    with {:ok, permissions} <-
           PdfValidator.optional_entry(ctx.document, ctx.catalog, "Perms", %{}) do
      if is_map(permissions) and not is_nil(permissions["DocMDP"]),
        do: unsupported("certification permissions do not cover changes to the structure tree"),
        else: :ok
    end
  end

  defp standard_namespace(doc, parent) do
    with {:ok, ns} <- PdfValidator.optional_entry(doc, parent, "NS", nil) do
      case ns do
        nil ->
          :ok

        %{} ->
          with {:ok, uri} <- PdfValidator.resolve(doc, ns["NS"]) do
            if description(uri, {2, 0}) in ["http://iso.org/pdf2/ssn", "http://iso.org/pdf/ssn"],
              do: :ok,
              else: unsupported("the Document element uses a custom structure namespace")
          end

        _ ->
          unsupported("invalid structure namespace")
      end
    end
  end

  defp children(doc, node) do
    with {:ok, value} <- PdfValidator.resolve(doc, node["K"]) do
      {:ok, if(is_list(value) or is_nil(value), do: List.wrap(value), else: [node["K"]])}
    end
  end

  # A new paragraph follows the last document child on its page. A child spanning
  # pages can only be followed on the page where its last content item occurs.
  defp anchors(doc, kids, inherited) do
    Enum.reduce_while(kids, {:ok, %{}}, fn kid, {:ok, acc} ->
      case visit(doc, kid, inherited, 0, {%{}, nil}) do
        {:ok, {pages, last}} ->
          {:cont,
           {:ok,
            Map.merge(
              acc,
              Map.new(pages, fn {pg, _} -> {pg, if(pg == last, do: kid, else: :ambiguous)} end)
            )}}

        error ->
          {:halt, error}
      end
    end)
  end

  defp visit(doc, kid, page, depth, acc) do
    PdfValidator.charge_reader_budget(:max_work, 1)

    if depth > Limits.get(:max_depth) do
      Diagnostics.error(:structure, :resource_limit_exceeded, "reading order exceeds max_depth")
    else
      with {:ok, value} <- PdfValidator.resolve(doc, kid) do
        case value do
          %{"S" => _} ->
            with {:ok, kids} <- children(doc, value) do
              Enum.reduce_while(kids, {:ok, acc}, fn child, {:ok, state} ->
                case visit(doc, child, Map.get(value, "Pg", page), depth + 1, state) do
                  {:ok, _} = success -> {:cont, success}
                  error -> {:halt, error}
                end
              end)
            end

          _ ->
            pg = if is_map(value), do: Map.get(value, "Pg", page), else: page

            if match?({:ref, _}, pg),
              do: {:ok, {Map.put(elem(acc, 0), pg, true), pg}},
              else: unsupported("a structure content item has no page")
        end
      end
    end
  end

  defp add_pages(pages, edit, state, ctx, anchors, kids, parent_ref, parent) do
    fallback = if match?([_], ctx.pages), do: List.last(kids), else: :ambiguous

    Enum.reduce_while(pages, {:ok, state}, fn page, {:ok, state} ->
      pg = {:ref, page.ref}

      anchor = Map.get(anchors, pg, fallback)

      if anchor == :ambiguous do
        {:halt, unsupported("no unambiguous reading-order insertion point on the target page")}
      else
        paragraph = {:ref, {state.id, 0}}

        node =
          Map.merge(Map.take(parent, ["NS"]), %{
            "Type" => {:name, "StructElem"},
            "S" => {:name, "P"},
            "Pg" => pg,
            "P" => parent_ref
          })

        binding =
          case edit do
            :text -> bind_stamp(ctx.document, page, paragraph, node, state)
            {:annotation, ref, contents} -> bind_annotation(ref, contents, paragraph, node, state)
          end

        case binding do
          {:ok, {k, row, state}} ->
            state = %{
              state
              | after_child: Map.put(state.after_child, anchor, paragraph),
                rows: Map.put(state.rows, page.ref, row),
                objects: [object(paragraph, Map.put(node, "K", k)) | state.objects]
            }

            {:cont, {:ok, state}}

          error ->
            {:halt, error}
        end
      end
    end)
  end

  defp bind_stamp(doc, page, paragraph, node, state) do
    with {:ok, key} <- PdfValidator.optional_entry(doc, page.dictionary, "StructParents", nil),
         {:ok, owners} <- PdfValidator.resolve(doc, state.entries[key]),
         true <- is_nil(key) or (is_integer(key) and is_list(owners)) do
      owners = owners || []
      key = key || state.key
      mcid = length(owners)
      # The generated form already maps its glyphs to Unicode. Replacing the
      # entire Do invocation with ActualText discards individual word bounds.
      row = %{
        opening: "/P <</MCID #{mcid}>> BDC",
        page: %{"StructParents" => key}
      }

      item = %{"Type" => {:name, "MCR"}, "Pg" => node["Pg"], "MCID" => mcid}

      {:ok,
       {item, row,
        %{
          state
          | entries: Map.put(state.entries, key, owners ++ [paragraph]),
            key: max(state.key, key + 1),
            id: state.id + 1
        }}}
    else
      false -> unsupported("page /StructParents requires an MCID array")
      error -> error
    end
  end

  defp bind_annotation(ref, contents, paragraph, node, state) do
    if is_binary(contents) and String.trim(contents) != "" do
      owner = {:ref, {state.id + 1, 0}}
      item = %{"Type" => {:name, "OBJR"}, "Pg" => node["Pg"], "Obj" => ref}
      annot = Map.merge(node, %{"S" => {:name, "Annot"}, "P" => paragraph, "K" => item})
      row = %{key: state.key}

      {:ok,
       {owner, row,
        %{
          state
          | entries: Map.put(state.entries, state.key, owner),
            objects: [object(owner, annot) | state.objects],
            key: state.key + 1,
            id: state.id + 2
        }}}
    else
      unsupported("supply nonempty :contents to describe a tagged annotation")
    end
  end

  defp object({:ref, {id, gen}}, node), do: {id, gen, {:value, node}}

  defp unsupported(detail),
    do:
      Diagnostics.error(
        :structure,
        :unsupported_pdf_feature,
        "cannot preserve tagged edit: " <> detail
      )
end
