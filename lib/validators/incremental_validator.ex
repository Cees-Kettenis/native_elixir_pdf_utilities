defmodule NativeElixirPdfUtilities.Validators.IncrementalValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Limits
  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.IncrementalWriter

  alias NativeElixirPdfUtilities.Validators.{
    AttachmentValidator,
    FormTextValidator,
    InfoValidator,
    OutlineValidator,
    PdfAnnotationValidator,
    PdfValidator,
    PdfVersionValidator,
    RetainedTextValidator,
    TaggedStructureValidator
  }

  @type request :: PdfVersionValidator.target() | nil
  @identifier_bytes 16

  @doc "Validates revision options and distinguishes omission from an explicit version target."
  @spec target(term()) :: {:ok, request()} | {:error, Diagnostics.detailed_error()}
  def target(options) do
    if Keyword.keyword?(options) and
         Enum.all?(Keyword.keys(options), &(&1 in [:pdf_version, :password])) and
         length(options) == length(Enum.uniq(Keyword.keys(options))) do
      with :ok <-
             NativeElixirPdfUtilities.Validators.ProtectionValidator.validate_password(
               options[:password]
             ) do
        if Keyword.has_key?(options, :pdf_version),
          do: PdfVersionValidator.target(options),
          else: {:ok, nil}
      end
    else
      Diagnostics.error(
        :options,
        :invalid_options,
        "expected unique pdf_version and password options"
      )
    end
  end

  @doc "Selects the write version of an incremental edit from its request and the effective source declaration."
  @spec effective_target(map(), request()) :: PdfVersionValidator.target()
  def effective_target(context, request) do
    request || if(match?(%{declaration: %{version: {2, 0}}}, context), do: {2, 0}, else: {1, 7})
  end

  @doc "Prepares the catalog and trailer for a versioned incremental edit."
  @spec prepare_revision(PdfValidator.context(), [IncrementalWriter.object_entry()], request()) ::
          {:ok,
           :unchanged | {map(), [IncrementalWriter.object_entry()], PdfVersionValidator.target()}}
          | {:error, Diagnostics.detailed_error()}
  def prepare_revision(context, objects, requested) do
    if objects == [] and is_nil(requested) do
      {:ok, :unchanged}
    else
      target = effective_target(context, requested)
      source = context.declaration.version

      with :ok <-
             PdfVersionValidator.require_version(target, source, "incremental edit of source PDF"),
           :ok <- validate_extensions(context.declaration, target),
           {:ok, identifier} <- resolve_identifier(context.document),
           :ok <- validate_identifier_size(identifier, source, target),
           {:ok, objects} <- prepare_revision_features(context, objects, target) do
        repair_identifier? = target == {2, 0} and is_nil(identifier)

        if objects == [] and source == target and not repair_identifier? do
          {:ok, :unchanged}
        else
          identifier = identifier || PdfValidator.fresh_file_identifier(target)
          trailer = Map.put(context.document.trailer, "ID", identifier)
          {:ok, {trailer, revise_catalog(context, objects, target), target}}
        end
      end
    end
  end

  defp validate_extensions(declaration, target) do
    if target > declaration.version and map_size(declaration.extensions) > 0 do
      Diagnostics.error(
        :version,
        :unsupported_pdf_feature,
        "cannot upgrade to PDF #{PdfVersionValidator.format(target)} while preserving unknown /Extensions"
      )
    else
      :ok
    end
  end

  defp revise_catalog(context, objects, target) do
    {id, generation} = context.catalog_ref

    cond do
      target > context.declaration.version ->
        version = {:name, PdfVersionValidator.format(target)}

        case List.keytake(objects, id, 0) do
          {{^id, ^generation, {:value, catalog}}, remaining} ->
            [{id, generation, {:value, Map.put(catalog, "Version", version)}} | remaining]

          nil ->
            [{id, generation, {:value, Map.put(context.catalog, "Version", version)}} | objects]
        end

      objects == [] ->
        # A trailer-only change still needs a cross-reference subsection.
        [{id, generation, {:value, context.catalog}}]

      true ->
        objects
    end
  end

  @doc false
  @spec object_changes(list()) :: map()
  def object_changes(objects) do
    Map.new(objects, fn {id, generation, body} ->
      object =
        case body do
          {:value, value} ->
            %{value: value, stream: nil}

          {:stream, value, stream} ->
            %{value: Map.put(value, "Length", byte_size(stream)), stream: stream}
        end

      {{id, generation}, object}
    end)
  end

  defp prepare_revision_features(context, objects, target) do
    if target == {2, 0} do
      source = context.declaration.version

      with {:ok, objects} <-
             if(source != target,
               do: RetainedTextValidator.upgrade(context, objects),
               else: {:ok, objects}
             ),
           changes = object_changes(objects),
           document = %{context.document | objects: Map.merge(context.document.objects, changes)},
           catalog = Map.get(changes, context.catalog_ref, %{value: context.catalog}).value,
           pages =
             Enum.with_index(context.pages, fn page, index ->
               {page.ref, index + 1, Map.get(changes, page.ref, %{value: page.dictionary}).value}
             end),
           :ok <- validate_upgrade(context, document, catalog),
           {:ok, {objects, document}} <-
             if(source != target and catalog["AcroForm"] != nil,
               do: prepare_form_upgrade(context, catalog, document, objects, source),
               else: {:ok, {objects, document}}
             ),
           :ok <- PdfAnnotationValidator.validate_for_target(document, pages, source, target, []) do
        {:ok, objects}
      end
    else
      {:ok, objects}
    end
  end

  defp prepare_form_upgrade(context, catalog, document, objects, source) do
    catalog_ref = context.catalog_ref
    roots = [{:catalog, catalog_ref} | Enum.map(context.pages, &{:page, &1.ref})]

    with {:ok, form} <-
           PdfValidator.optional_entry(document, catalog, "AcroForm", %{},
             missing_reference: :null
           ),
         {:ok, form} <- PdfValidator.dictionary(document, form),
         {:ok, {updated, patches}} <-
           FormTextValidator.prepare(document, form, %{}, source, {2, 0}, roots) do
      patches =
        if updated == form,
          do: patches,
          else:
            Map.update(
              patches,
              catalog_ref,
              Map.put(catalog, "AcroForm", updated),
              &Map.put(&1, "AcroForm", updated)
            )

      # Patches were prepared from the pending revision, including any new field values.
      entries = for {{id, gen}, value} <- patches, do: {id, gen, {:value, value}}

      objects =
        entries ++ Enum.reject(objects, fn {id, gen, _} -> Map.has_key?(patches, {id, gen}) end)

      {:ok, {objects, PdfValidator.with_object_values(document, patches)}}
    end
  end

  defp validate_upgrade(context, document, catalog) do
    if context.declaration.version < {2, 0} do
      with :ok <-
             TaggedStructureValidator.check_revision_claims(
               document,
               catalog,
               context.declaration.version,
               {2, 0},
               false
             ),
           :ok <- InfoValidator.validate_pdf20_upgrade(document),
           :ok <- OutlineValidator.validate_pdf20_upgrade(document, catalog) do
        # Attachment writes retain the existing file specifications when they
        # rebuild the name tree. Newly authored file text uses the target encoding.
        AttachmentValidator.validate_pdf20_upgrade(
          context.document,
          context.catalog,
          context.declaration.version
        )
      end
    else
      :ok
    end
  end

  @doc "Admits new objects against the active xref, retaining object zero and sparse ID bounds."
  @spec validate_object_capacity(term(), non_neg_integer()) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_object_capacity(context, additional) do
    case context do
      %{document: %{trailer: %{"Size" => size}, xref: xref}}
      when is_integer(size) and size > 0 and is_map(xref) ->
        PdfValidator.validate_object_capacity(map_size(xref) + additional, size + additional)

      _ ->
        error("prepared incremental context is missing a validated xref and Size")
    end
  end

  @doc "Checks the active trailer Root reference before shared incremental serialization."
  @spec validate_root(map()) :: :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_root(trailer) do
    case Map.get(trailer, "Root") do
      {:ref, {object, generation}}
      when is_integer(object) and object >= 0 and
             is_integer(generation) and generation >= 0 ->
        :ok

      _ ->
        error("active trailer Root is malformed")
    end
  end

  @doc false
  @spec validate_revision_capacity(PdfValidator.context(), pos_integer()) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_revision_capacity(context, additional \\ 1) do
    case context do
      %{document: %{xref_revisions: count}}
      when is_integer(count) and count > 0 and is_integer(additional) and additional > 0 ->
        PdfValidator.validate_revision_count(count + additional, :incremental_write,
          module: __MODULE__
        )

      _ ->
        error("prepared incremental context is missing a validated xref revision count")
    end
  end

  @doc false
  @spec validate_output_size(non_neg_integer()) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_output_size(bytes) do
    limit = min(Limits.get(:max_input_bytes), Limits.get(:max_output_bytes))

    if bytes <= limit do
      :ok
    else
      Diagnostics.error(
        :incremental_write,
        :resource_limit_exceeded,
        "incremental PDF output requires #{bytes} bytes, exceeding min(max_input_bytes, max_output_bytes) (#{limit})"
      )
    end
  end

  @doc false
  @spec prepare_identifier(PdfValidator.value(), iodata()) ::
          {:ok, [PdfValidator.value()] | nil}
          | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_identifier(identifier, revision_content) do
    case identifier do
      nil ->
        {:ok, nil}

      [first, second] ->
        case {pdf_string_value?(first), pdf_string_value?(second)} do
          {true, true} ->
            digest = :crypto.hash(:sha256, revision_content) |> binary_part(0, @identifier_bytes)
            {:ok, [first, {:hex, digest}]}

          _ ->
            error("active trailer /ID is malformed")
        end

      _ ->
        error("active trailer /ID is malformed")
    end
  end

  defp resolve_identifier(document) do
    PdfValidator.with_reference_resolution([], fn opts ->
      # ISO 32000-2, 7.3.9. Null is equivalent to an absent dictionary entry.
      # The two members of a present pair must still resolve to byte strings.
      case PdfValidator.resolve(
             document,
             document.trailer["ID"],
             [missing_reference: :null] ++ opts
           ) do
        {:ok, nil} ->
          {:ok, nil}

        {:ok, [first, second]} ->
          with {:ok, first} <- PdfValidator.resolve(document, first, opts),
               {:ok, second} <- PdfValidator.resolve(document, second, opts),
               true <- pdf_string_value?(first) and pdf_string_value?(second) do
            {:ok, [first, second]}
          else
            failure -> identifier_error(failure)
          end

        failure ->
          identifier_error(failure)
      end
    end)
  end

  defp identifier_error(failure) do
    case failure do
      {:error, {:resource_limit_exceeded, _}} -> failure
      _ -> error("active trailer /ID is malformed")
    end
  end

  defp validate_identifier_size(identifier, source, target) do
    # ISO 32000-2, Table 15. A legacy revision ID is replaced on upgrade.
    case identifier do
      [{_, first}, {_, second}] when target == {2, 0} ->
        cond do
          source == {2, 0} and
              (byte_size(first) < @identifier_bytes or byte_size(second) < @identifier_bytes) ->
            error(
              "active PDF 2.0 trailer /ID requires at least #{@identifier_bytes} bytes per identifier"
            )

          byte_size(first) < @identifier_bytes ->
            Diagnostics.error(
              :version,
              :unsupported_pdf_feature,
              "cannot upgrade to PDF 2.0 while preserving a permanent /ID shorter than #{@identifier_bytes} bytes"
            )

          true ->
            :ok
        end

      _ ->
        :ok
    end
  end

  defp pdf_string_value?(value) do
    case value do
      {kind, bytes} when kind in [:string, :hex] and is_binary(bytes) -> true
      _ -> false
    end
  end

  defp error(message) do
    Diagnostics.error(:incremental_write, :invalid_pdf_input, message, module: __MODULE__)
  end
end
