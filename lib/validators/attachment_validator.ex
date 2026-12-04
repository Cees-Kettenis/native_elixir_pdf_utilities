defmodule NativeElixirPdfUtilities.Validators.AttachmentValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.{Diagnostics, Limits}

  alias NativeElixirPdfUtilities.Validators.{
    AssociatedFileValidator,
    InfoValidator,
    IncrementalValidator,
    MimeValidator,
    PdfValidator,
    PdfVersionValidator,
    ResourceBudgetValidator
  }

  @doc false
  @spec prepare(term(), term(), term()) ::
          {:ok, [map()], IncrementalValidator.request()} | {:error, {atom(), map()}}
  def prepare(attachments, opts, pdf \\ <<>>) do
    with {:ok, target} <- IncrementalValidator.target(opts),
         {:ok, files} <- prepare_input(attachments, pdf) do
      {:ok, files, target}
    end
  end

  defp prepare_input(attachments, pdf) do
    count =
      NativeElixirPdfUtilities.Validators.CollectionValidator.bounded_length(
        attachments,
        Limits.get(:max_entries)
      )

    cond do
      count == :invalid ->
        error("attachments must be a list of maps")

      count == :limit_exceeded ->
        limit("attachment count exceeds max_entries")

      not is_binary(pdf) ->
        PdfValidator.validate_input(pdf)

      true ->
        with {:ok, bytes} <- source_bytes(attachments, byte_size(pdf)),
             :ok <- ResourceBudgetValidator.reserve(:max_input_bytes, bytes, :limits) do
          prepare_files(attachments)
        end
    end
  end

  # Admit the PDF and every new payload together before MIME detection reads
  # any of the files. Existing embedded streams are already part of the PDF.
  defp source_bytes(attachments, pdf_size) do
    Enum.reduce_while(attachments, {:ok, pdf_size}, fn attachment, {:ok, total} ->
      case attachment do
        %{bytes: bytes} when is_binary(bytes) -> {:cont, {:ok, total + byte_size(bytes)}}
        _ -> {:halt, error("each attachment requires binary bytes and a filename")}
      end
    end)
  end

  defp prepare_files(attachments) do
    Enum.reduce_while(attachments, {:ok, [], MapSet.new()}, fn attachment, {:ok, acc, names} ->
      with {:ok, prepared} <- prepare_attachment(attachment),
           false <- MapSet.member?(names, prepared.filename) do
        {:cont, {:ok, [prepared | acc], MapSet.put(names, prepared.filename)}}
      else
        true -> {:halt, error("attachment filenames must be unique")}
        {:error, _} = failure -> {:halt, failure}
      end
    end)
    |> case do
      {:ok, prepared, _names} -> {:ok, Enum.reverse(prepared)}
      failure -> failure
    end
  end

  @doc false
  @spec inspect_document(PdfValidator.context()) :: {:ok, map()} | {:error, {atom(), map()}}
  def inspect_document(context) do
    ResourceBudgetValidator.with_budget(fn -> inspect_files(context) end)
  end

  @doc "Checks filenames and descriptions of existing embedded files before a PDF 2.0 upgrade."
  @spec validate_pdf20_upgrade(PdfValidator.document(), map(), PdfValidator.version() | nil) ::
          :ok | {:error, Diagnostics.detailed_error()}
  def validate_pdf20_upgrade(document, catalog, version) do
    PdfValidator.with_reference_resolution([missing_reference: :null], fn opts ->
      with {:ok, names} <- PdfValidator.optional_entry(document, catalog, "Names", %{}, opts),
           {:ok, names} <- PdfValidator.dictionary(document, names, opts),
           {:ok, tree} <- PdfValidator.optional_entry(document, names, "EmbeddedFiles", nil, opts),
           {:ok, entries, keys} <- name_tree(document, tree, version) do
        Enum.reduce_while(entries, :ok, fn {name, spec}, :ok ->
          checked =
            with :ok <-
                   PdfVersionValidator.validate_legacy_text(
                     document,
                     {:string, Map.fetch!(keys, name)},
                     "/Names /EmbeddedFiles key",
                     opts
                   ),
                 do: validate_file_spec_text(document, spec, "/Names /EmbeddedFiles", opts)

          case checked do
            :ok -> {:cont, :ok}
            {:error, _} = failure -> {:halt, failure}
          end
        end)
      end
    end)
  end

  @doc "Checks a retained file specification's Unicode filename and description for a PDF 2.0 upgrade."
  @spec validate_file_spec_text(
          PdfValidator.document(),
          PdfValidator.value(),
          binary(),
          keyword()
        ) ::
          :ok | {:error, Diagnostics.detailed_error()}
  def validate_file_spec_text(document, value, path, opts) do
    with {:ok, spec} <- PdfValidator.dictionary(document, value, opts),
         :ok <-
           PdfVersionValidator.validate_legacy_text(
             document,
             spec["Desc"],
             path <> " /Desc",
             opts
           ) do
      PdfVersionValidator.validate_legacy_text(document, spec["UF"], path <> " /UF", opts)
    end
  end

  defp inspect_files(context) do
    document = context.document
    version = get_in(context, [:declaration, :version])

    with {:ok, names_value} <-
           PdfValidator.optional_entry(document, context.catalog, "Names", %{}),
         {:ok, names} <- PdfValidator.dictionary(document, names_value),
         {:ok, entries, keys} <- name_tree(document, Map.get(names, "EmbeddedFiles"), version),
         {:ok, associations} <- associations(context),
         locations = index_locations(associations),
         {:ok, inspected_entries} <- inspect_entries(document, entries, locations) do
      Enum.reduce_while(inspected_entries, {:ok, [], 0}, fn {name, value}, {:ok, files, total} ->
        with {:ok, spec} <- PdfValidator.dictionary(document, value),
             {:ok, filename} <- filename(document, spec, version),
             {:ok, description_value} <-
               PdfValidator.optional_entry(document, spec, "Desc", {:string, ""}),
             {:ok, description} <- text(description_value, version),
             {:ok, ef} <- PdfValidator.dictionary(document, Map.get(spec, "EF")),
             {:ok, unicode_stream} <-
               PdfValidator.resolve(document, ef["UF"], missing_reference: :null),
             stream_ref = if(is_nil(unicode_stream), do: ef["F"], else: ef["UF"]),
             {:ok, stream} <- PdfValidator.validate_stream(document, stream_ref),
             {:ok, params_value} <-
               PdfValidator.optional_entry(document, stream.dictionary, "Params", %{}),
             {:ok, params} <- PdfValidator.dictionary(document, params_value),
             {:ok, subtype} <-
               PdfValidator.resolve(document, Map.get(stream.dictionary, "Subtype")),
             {:ok, mime} <- existing_mime(subtype),
             {:ok, size} <- PdfValidator.resolve(document, Map.get(params, "Size")),
             true <- is_nil(size) or (is_integer(size) and size >= 0),
             :ok <- byte_budget(total + byte_size(stream.stream)),
             {:ok, association} <- file_association(document, spec, Map.get(locations, value, [])) do
          file =
            Map.merge(association, %{
              name: name,
              filename: filename,
              description: description,
              mime_type: mime,
              size: size,
              reference: value,
              stream: {:ref, stream.ref}
            })

          {:cont, {:ok, [file | files], total + byte_size(stream.stream)}}
        else
          false -> {:halt, error("embedded file Size must be a non-negative integer")}
          {:error, _} = failure -> {:halt, failure}
        end
      end)
      |> case do
        {:ok, files, total} ->
          {:ok,
           %{
             names: names,
             entries: entries,
             keys: keys,
             files: Enum.reverse(files),
             stored_bytes: total,
             associations: associations
           }}

        failure ->
          failure
      end
    end
  end

  defp associations(context) do
    owners =
      [
        {:document, context.catalog}
        | Enum.with_index(context.pages, 1)
          |> Enum.map(fn {page, number} -> {{:page, number}, page.dictionary} end)
      ]

    Enum.reduce_while(owners, {:ok, %{}}, fn {location, owner}, {:ok, associations} ->
      case AssociatedFileValidator.read(context.document, owner) do
        {:ok, []} -> {:cont, {:ok, associations}}
        {:ok, refs} -> {:cont, {:ok, Map.put(associations, location, refs)}}
        error -> {:halt, error}
      end
    end)
  end

  defp index_locations(associations) do
    associations
    |> Enum.sort(:desc)
    |> Enum.reduce(%{}, fn {location, refs}, index ->
      Enum.reduce(
        Enum.uniq(refs),
        index,
        &Map.update(&2, &1, [location], fn locations ->
          [location | locations]
        end)
      )
    end)
  end

  defp inspect_entries(document, entries, locations) do
    named = MapSet.new(entries, &elem(&1, 1))

    associated =
      locations |> Map.keys() |> Enum.reject(&MapSet.member?(named, &1)) |> Enum.sort()

    with {:ok, specs} <- AssociatedFileValidator.embedded_specs(document, associated),
         do: {:ok, Enum.map(specs, fn {ref, _spec} -> {nil, ref} end) ++ entries}
  end

  defp file_association(document, spec, locations) do
    with {:ok, relationship} <-
           PdfValidator.resolve(document, spec["AFRelationship"], missing_reference: :null) do
      case relationship do
        {:name, name} ->
          {:ok,
           %{relationship: AssociatedFileValidator.relationship(name), associations: locations}}

        nil ->
          {:ok, %{}}

        _ ->
          error("associated file /AFRelationship must be a name")
      end
    end
  end

  @doc false
  @spec prepare_write(PdfValidator.context(), map(), [map()], PdfVersionValidator.target()) ::
          :ok | {:error, {atom(), map()}}
  def prepare_write(context, existing, attachments, target) do
    existing_names = MapSet.new(Enum.flat_map(existing.files, &[&1.name, &1.filename]))

    with :ok <- NativeElixirPdfUtilities.Validators.ModificationValidator.validate(context),
         :ok <-
           byte_budget(
             existing.stored_bytes + Enum.reduce(attachments, 0, &(byte_size(&1.bytes) + &2))
           ) do
      page_count = length(context.pages)

      cond do
        target == {1, 7} and Enum.any?(attachments, &Map.has_key?(&1, :association)) ->
          PdfVersionValidator.require_version(target, {2, 0}, "associated files (/AF)")

        Enum.any?(attachments, &match?(%{association: {:page, n}} when n > page_count, &1)) ->
          error("associated file page number is outside the document")

        Enum.any?(attachments, &MapSet.member?(existing_names, &1.filename)) ->
          error("an attachment with this filename already exists")

        length(existing.files) + length(attachments) > Limits.get(:max_entries) ->
          limit("attachment count exceeds max_entries")

        context.document.trailer["Size"] + 2 * length(attachments) > Limits.get(:max_entries) ->
          limit("PDF object count cannot accommodate attachments")

        true ->
          :ok
      end
    end
  end

  defp prepare_attachment(input) do
    case input do
      %{filename: filename, bytes: bytes} when is_binary(filename) and is_binary(bytes) ->
        description = Map.get(input, :description, "")

        cond do
          Enum.any?(
            Map.keys(input),
            &(&1 not in [:filename, :bytes, :description, :mime_type, :association, :relationship])
          ) ->
            error("unknown attachment metadata key")

          not String.valid?(filename) or filename in ["", ".", ".."] or
              String.contains?(filename, ["/", "\\", <<0>>]) ->
            error("filename must be valid UTF-8 without path separators or NUL")

          not is_binary(description) or not String.valid?(description) ->
            error("description must be valid UTF-8")

          byte_size(filename) + byte_size(description) > Limits.get(:max_decoded_bytes) ->
            limit("attachment metadata exceeds max_decoded_bytes")

          true ->
            with {:ok, association} <- AssociatedFileValidator.prepare(input),
                 {:ok, mime} <- MimeValidator.prepare(bytes, filename, Map.get(input, :mime_type)) do
              {:ok,
               Map.merge(association, %{
                 filename: filename,
                 bytes: bytes,
                 description: description,
                 mime_type: mime
               })}
            end
        end

      _ ->
        error("each attachment requires binary bytes and a filename")
    end
  end

  defp name_tree(document, root, version) do
    if is_nil(root) do
      {:ok, [], %{}}
    else
      state = %{nodes: 0, seen: MapSet.new(), keys: %{}, entries: [], version: version}

      with {:ok, state} <- collect_node(document, root, 0, state),
           do: {:ok, Enum.reverse(state.entries), state.keys}
    end
  end

  defp collect_node(document, value, depth, state) do
    with :ok <- ResourceBudgetValidator.reserve(:max_work, 1, :limits) do
      cond do
        is_nil(value) ->
          {:ok, state}

        depth > Limits.get(:max_depth) or state.nodes >= Limits.get(:max_entries) ->
          limit("embedded file name tree exceeds traversal limits")

        match?({:ref, _}, value) and MapSet.member?(state.seen, value) ->
          error("embedded file name tree contains a cycle or shared node")

        true ->
          # Indirect references identify PDF objects. Inline dictionaries have no object identity.
          seen = if match?({:ref, _}, value), do: MapSet.put(state.seen, value), else: state.seen
          state = %{state | nodes: state.nodes + 1, seen: seen}

          with {:ok, node} <- PdfValidator.dictionary(document, value),
               {:ok, pairs} <-
                 PdfValidator.optional_entry(document, node, "Names", [],
                   missing_reference: :null
                 ),
               {:ok, kids} <-
                 PdfValidator.optional_entry(document, node, "Kids", [], missing_reference: :null) do
            case {pairs, kids} do
              {pairs, []} -> collect_pairs(document, pairs, state)
              {[], kids} -> collect_children(document, kids, depth + 1, state)
              _ -> invalid_tree()
            end
          end
      end
    end
  end

  defp collect_children(document, kids, depth, state) do
    case kids do
      [] ->
        {:ok, state}

      [child | rest] ->
        with {:ok, state} <- collect_node(document, child, depth, state),
             do: collect_children(document, rest, depth, state)

      _ ->
        invalid_tree()
    end
  end

  defp collect_pairs(document, pairs, state) do
    case pairs do
      [] ->
        {:ok, state}

      [key, ref | rest] ->
        with true <- map_size(state.keys) < Limits.get(:max_entries),
             :ok <- ResourceBudgetValidator.reserve(:max_work, 1, :limits),
             {:ok, name} <- text(key, state.version),
             false <- Map.has_key?(state.keys, name),
             {:ok, ref, _spec} <- PdfValidator.dictionary_with_ref(document, ref) do
          collect_pairs(document, rest, %{
            state
            | keys: Map.put(state.keys, name, elem(key, 1)),
              entries: [{name, ref} | state.entries]
          })
        else
          false -> limit("attachment count exceeds max_entries")
          true -> error("embedded file names must be unique")
          failure -> failure
        end

      _ ->
        invalid_tree()
    end
  end

  defp invalid_tree, do: error("embedded file name tree requires Names pairs or Kids")

  @doc "Reads the Unicode filename or the display name of a platform file specification."
  @spec filename(PdfValidator.document(), map(), PdfValidator.version() | nil) ::
          {:ok, String.t()} | {:error, Diagnostics.detailed_error()}
  def filename(document, spec, version) do
    with {:ok, unicode} <- PdfValidator.resolve(document, spec["UF"]) do
      if is_nil(unicode) do
        # /F is a platform byte string. Keep the established display and lookup
        # convention independently of the PDF version used for text strings.
        with {:ok, platform} <- PdfValidator.resolve(document, spec["F"]),
             do: decode_text(platform, &InfoValidator.decode_metadata_text/1)
      else
        text(unicode, version)
      end
    end
  end

  defp text(value, version),
    do: decode_text(value, &InfoValidator.decode_metadata_text(&1, version))

  defp decode_text(value, decode) do
    case value do
      {kind, bytes} when kind in [:string, :hex] ->
        case decode.(bytes) do
          :error -> error("attachment text has invalid encoding")
          result -> result
        end

      _ ->
        error("attachment name and description must be PDF strings")
    end
  end

  defp existing_mime(value) do
    case value do
      nil ->
        {:ok, nil}

      {:name, mime} ->
        with {:ok, mime} <- MimeValidator.validate(mime),
             :ok <- ResourceBudgetValidator.reserve(:max_decoded_bytes, byte_size(mime), :limits),
             do: {:ok, mime}

      _ ->
        error("embedded file Subtype must be a MIME name")
    end
  end

  defp byte_budget(total) do
    if total <= Limits.get(:max_input_bytes),
      do: :ok,
      else: limit("attachments exceed max_input_bytes")
  end

  defp error(message), do: Diagnostics.error(:attachments, :invalid_attachment, message)
  defp limit(message), do: Diagnostics.error(:limits, :resource_limit_exceeded, message)
end
