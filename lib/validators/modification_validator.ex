defmodule NativeElixirPdfUtilities.Validators.ModificationValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.{InfoCodec, Reader}
  alias NativeElixirPdfUtilities.Tokenizer
  alias NativeElixirPdfUtilities.Validators.{FormValidator, PdfValidator, ProtectionValidator}

  @doc false
  @spec validate(map(), atom() | {atom(), list()}) :: :ok | {:error, Diagnostics.detailed_error()}
  def validate(context, edit \\ :context) do
    edit = if edit == :context, do: Map.get(context, :protection_edit, :modify), else: edit
    action = if is_tuple(edit), do: elem(edit, 0), else: edit

    with :ok <-
           if(action == :assemble,
             do: ProtectionValidator.validate_integrity_write(context),
             else: :ok
           ),
         :ok <- ProtectionValidator.require_permission(context, action) do
      cond do
        not signed?(context) -> :ok
        action in [:fill_forms, :annotate] and edit != {:fill_forms, []} -> :ok
        true -> rejected("signed PDF permits only supported incremental form or annotation edits")
      end
    end
  end

  @doc "Admits unsigned assembly and identifies unlocked approval signatures to remove from rebuilt copies."
  @spec prepare_copy(map()) :: {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def prepare_copy(context) do
    with :ok <- ProtectionValidator.validate_integrity_write(context),
         :ok <- ProtectionValidator.require_permission(context, :assemble) do
      if signed?(context) do
        with {:ok, bindings} <- unlocked_approvals(context),
             do: {:ok, Map.put(context, :approval_fields, bindings)}
      else
        {:ok, context}
      end
    end
  end

  @doc false
  @spec revision(map(), list(), term()) :: :ok | {:error, Diagnostics.detailed_error()}
  def revision(context, objects, target) do
    edit = Map.get(context, :protection_edit, :modify)
    action = if is_tuple(edit), do: elem(edit, 0), else: edit

    approval_edit? = context[:approval_edit] in [:metadata, :outlines, :stamp]

    with :ok <- ProtectionValidator.validate_integrity_write(context),
         :ok <- ProtectionValidator.require_permission(context, action) do
      cond do
        not signed?(context) ->
          :ok

        is_tuple(target) and target > context.declaration.version and
            not (approval_edit? and target == {1, 7} and is_nil(context.catalog["Perms"])) ->
          rejected("signed PDF cannot be upgraded by changing its catalog version")

        action in [:fill_forms, :annotate] ->
          validate_signed_edit(context, edit, objects)

        approval_edit? ->
          with {:ok, _bindings} <- unlocked_approvals(context), do: :ok

        true ->
          rejected("signed PDF permits only supported incremental form or annotation edits")
      end
    end
  end

  defp signed?(context) do
    not is_nil(get_in(context, [:catalog, "Perms"])) or
      Enum.any?(get_in(context, [:document, :objects]) || %{}, fn {_ref, object} ->
        case object.value do
          dictionary when is_map(dictionary) ->
            signature?(dictionary) or
              (dictionary["FT"] == {:name, "Sig"} and not is_nil(dictionary["V"]))

          _ ->
            false
        end
      end)
  end

  defp signature?(dictionary) do
    dictionary["Type"] in [{:name, "Sig"}, {:name, "DocTimeStamp"}] or
      (Map.has_key?(dictionary, "ByteRange") and Map.has_key?(dictionary, "Contents"))
  end

  defp validate_signed_edit(context, edit, entries) do
    document = context.document

    with {:ok, %{"DocMDP" => {:ref, _} = cert_ref} = permissions} <-
           PdfValidator.dictionary(document, context.catalog["Perms"]),
         true <- Map.keys(permissions) == ["DocMDP"],
         {:ok, cert} <- PdfValidator.dictionary(document, cert_ref),
         {:ok, original} <- original_revision(context, cert_ref, cert),
         {:ok, %{"DocMDP" => ^cert_ref}} <-
           PdfValidator.dictionary(original.document, original.catalog["Perms"]),
         {:ok, level, certificate_locks} when level in [1, 2, 3] <-
           transforms(original, cert, true),
         {:ok, {effective_level, locks}} <-
           signature_restrictions(context, cert_ref, original, {level, certificate_locks}),
         :ok <- permit_document_level(effective_level, edit) do
      validate_locks(context, original, edit, entries, locks)
    else
      {:error, {:resource_limit_exceeded, _}} = error ->
        error

      {:error, {:unsupported_form, _}} = error ->
        error

      _ ->
        rejected(
          "signed PDF edit permissions could not be established from its certification revision"
        )
    end
  end

  # Inspect the signed revisions as well as the active form. A later revision
  # cannot remove a certification or field lock and thereby grant permission.
  defp unlocked_approvals(context) do
    signatures =
      for {ref, %{value: value}} <- context.document.objects,
          is_map(value) and signature?(value),
          into: %{},
          do: {{:ref, ref}, value}

    with {:ok, bindings} <- approval_bindings(context, signatures) do
      Enum.reduce_while(signatures, {:ok, bindings}, fn {ref, signature}, acc ->
        with {:ok, original} <- original_revision(context, ref, signature),
             {:ok, signed_bindings} <- approval_bindings(original, signatures),
             true <- Enum.all?(signed_bindings, fn {field, value} -> bindings[field] == value end),
             true <- ref in Map.values(signed_bindings) do
          {:cont, acc}
        else
          false -> {:halt, approval_error()}
          failure -> {:halt, failure}
        end
      end)
    end
  end

  defp approval_bindings(context, signatures) do
    with true <- is_nil(context.catalog["Perms"]),
         {:ok, form} <- FormValidator.inspect_document(context) do
      signed =
        for field <- form.fields, field.type == :signature and field.value != nil, do: field

      bindings = Map.new(signed, &{&1.ref, &1.value})

      signed_objects =
        for {ref, %{value: value}} <- context.document.objects,
            is_map(value) and signature?(value),
            do: {{:ref, ref}, value}

      if signed != [] and
           MapSet.new(Map.values(bindings)) == MapSet.new(signed_objects, &elem(&1, 0)) and
           Enum.all?(signed, fn field ->
             is_nil(field.dictionary["Lock"]) and
               Enum.all?(field.widgets, &is_nil(&1.dictionary["Lock"]))
           end) and
           Enum.all?(signed_objects, fn {ref, value} ->
             signatures[ref] == value and value["Type"] in [nil, {:name, "Sig"}] and
               value["SubFilter"] in [
                 {:name, "adbe.pkcs7.detached"},
                 {:name, "ETSI.CAdES.detached"},
                 {:name, "adbe.pkcs7.sha1"},
                 {:name, "adbe.x509.rsa_sha1"}
               ] and
               value["Reference"] in [nil, []]
           end) do
        {:ok, bindings}
      else
        approval_error()
      end
    else
      false -> rejected("signed PDF permits only supported incremental form or annotation edits")
      failure -> failure
    end
  end

  defp approval_error,
    do:
      rejected(
        "operation requires an approval-signed PDF without certification, field locks or other signature restrictions"
      )

  defp original_revision(context, {:ref, ref}, signature) do
    pdf = context.document.binary

    with [0, first, second, count] <- signature["ByteRange"],
         true <- is_integer(first) and is_integer(second) and is_integer(count),
         true <- first > 0 and second > first and count > 0 and second + count <= byte_size(pdf),
         {:hex, signature_bytes} when byte_size(signature_bytes) > 0 <- signature["Contents"],
         gap = binary_part(pdf, first, second - first),
         true <- Regex.match?(~r/\A<[\da-fA-F\x00\x09\x0A\x0C\x0D\x20]+>\z/, gap),
         [{:hex_string, ^signature_bytes}] <- Tokenizer.tokenize_all(Tokenizer.new(gap)),
         {:ok, original} <-
           Reader.signing_revision(
             binary_part(pdf, 0, second + count),
             Map.get(context, :protection)
           ),
         %{value: ^signature, offset: offset, stream: nil} <-
           Map.get(original.document.objects, ref),
         true <- is_integer(offset) and offset < first,
         true <- signature_gap?(pdf, offset, second, signature_bytes) do
      {:ok, original}
    else
      {:error, _} = error -> error
      _ -> rejected("signed PDF has an invalid signature byte range or certification reference")
    end
  end

  defp signature_gap?(pdf, offset, second, contents) do
    # Token positions tie the unsigned gap to this signature's own /Contents.
    tokenizer = Tokenizer.new(binary_part(pdf, offset, second - offset))

    Stream.unfold(tokenizer, fn state ->
      case Tokenizer.next(state) do
        {token, %Tokenizer{} = next} when token != {:eof, nil} and token != :endobj ->
          {{token, state.dict_depth, next.pos + offset}, next}

        _ ->
          nil
      end
    end)
    |> Stream.chunk_every(2, 1, :discard)
    |> Enum.any?(
      &match?([{{:name, "Contents"}, 1, _}, {{:hex_string, ^contents}, 1, ^second}], &1)
    )
  end

  defp transforms(context, signature, certified?) do
    document = context.document

    with {:ok, references} when is_list(references) <-
           PdfValidator.optional_entry(document, signature, "Reference", []),
         {:ok, {level, locks}} <-
           Enum.reduce_while(references, {:ok, {nil, []}}, fn reference, {:ok, {level, locks}} ->
             result =
               with {:ok, dictionary} <- PdfValidator.dictionary(document, reference),
                    {:ok, method} <- PdfValidator.resolve(document, dictionary["TransformMethod"]),
                    {:ok, params} <-
                      PdfValidator.dictionary(document, dictionary["TransformParams"]),
                    {:ok, permission} <- PdfValidator.optional_entry(document, params, "P", 2) do
                 case {method, level, permission} do
                   {{:name, "DocMDP"}, nil, level} when certified? and level in [1, 2, 3] ->
                     {:ok, {level, locks}}

                   {{:name, "FieldMDP"}, level, _} ->
                     with {:ok, lock} <- field_lock(context, params),
                          do: {:ok, {level, [lock | locks]}}

                   _ ->
                     rejected(
                       "signed PDF contains an unsupported or conflicting signature transform"
                     )
                 end
               end

             case result do
               {:ok, _} -> {:cont, result}
               error -> {:halt, error}
             end
           end) do
      {:ok, level, locks}
    end
  end

  defp permit_document_level(level, edit) do
    case {level, edit} do
      {level, {:fill_forms, _}} when level in [2, 3] -> :ok
      {3, :annotate} -> :ok
      _ -> rejected("effective DocMDP permission level #{level} prohibits this PDF edit")
    end
  end

  defp signature_restrictions(context, cert_ref, original, restrictions) do
    context.document.objects
    |> Enum.reduce_while({:ok, restrictions}, fn {ref, object}, {:ok, restrictions} ->
      result =
        if is_map(object.value) and signature?(object.value) do
          snapshot =
            if {:ref, ref} == cert_ref,
              do: {:ok, original},
              else: original_revision(context, {:ref, ref}, object.value)

          with {:ok, snapshot} <- snapshot,
               {:ok, {level, locks}} <-
                 signature_field_restrictions(snapshot, {:ref, ref}, restrictions),
               {:ok, transform_locks} <-
                 approval_locks(snapshot, object.value, {:ref, ref} == cert_ref) do
            {:ok, {level, transform_locks ++ locks}}
          end
        else
          {:ok, restrictions}
        end

      case result do
        {:ok, _} -> {:cont, result}
        error -> {:halt, error}
      end
    end)
  end

  defp approval_locks(context, signature, certified?) do
    if certified? do
      {:ok, []}
    else
      with {:ok, nil, locks} <- transforms(context, signature, false), do: {:ok, locks}
    end
  end

  defp signature_field_restrictions(context, signature, restrictions) do
    document = context.document

    Enum.reduce_while(document.objects, {:ok, restrictions}, fn
      {_ref, %{value: value}}, {:ok, {level, locks} = restrictions} ->
        case value do
          %{"V" => ^signature, "Lock" => lock} ->
            with {:ok, lock} <- PdfValidator.dictionary(document, lock),
                 {:ok, permission} <- PdfValidator.optional_entry(document, lock, "P", level),
                 {:ok, field_lock} <- field_lock(context, lock) do
              # A signed lock can only tighten the document permissions already in effect.
              if is_number(permission) and permission >= 1 and permission <= 3 and
                   permission == trunc(permission) do
                {:cont, {:ok, {min(level, trunc(permission)), [field_lock | locks]}}}
              else
                {:halt, rejected("signed PDF contains an invalid signature field /Lock /P")}
              end
            else
              error -> {:halt, error}
            end

          _ ->
            {:cont, {:ok, restrictions}}
        end
    end)
  end

  defp field_lock(context, dictionary) do
    document = context.document

    case dictionary["Action"] do
      {:name, "All"} ->
        {:ok, {"All", []}}

      {:name, action} when action in ["Include", "Exclude"] ->
        with {:ok, fields} when is_list(fields) <-
               PdfValidator.resolve(document, dictionary["Fields"]) do
          fields
          |> Enum.reduce_while({:ok, []}, fn field, {:ok, names} ->
            with {:ok, {kind, bytes}} when kind in [:string, :hex] <-
                   PdfValidator.resolve(document, field),
                 {:ok, name} when name != "" <-
                   InfoCodec.decode_text_for_version(bytes, context.declaration.version) do
              {:cont, {:ok, [name | names]}}
            else
              _ -> {:halt, rejected("signed PDF contains a malformed FieldMDP field name")}
            end
          end)
          |> case do
            {:ok, names} -> {:ok, {action, names}}
            error -> error
          end
        else
          _ -> rejected("signed PDF contains a malformed FieldMDP field list")
        end

      _ ->
        rejected("signed PDF contains an unsupported FieldMDP field action")
    end
  end

  defp validate_locks(context, original, edit, entries, locks) do
    if locks == [] do
      :ok
    else
      with {:ok, current_form} <- FormValidator.inspect_document(context),
           {:ok, original_form} <- FormValidator.inspect_document(original),
           touched = touched_fields(current_form.fields, edit, entries),
           originals = Map.new(original_form.fields, &{&1.ref, &1.name}),
           true <- Enum.all?(touched, &(Map.get(originals, &1.ref) == &1.name)),
           false <- Enum.any?(touched, fn field -> Enum.any?(locks, &locked?(&1, field.name)) end) do
        :ok
      else
        _ ->
          rejected(
            "FieldMDP locks prohibit this edit or its affected fields cannot be established"
          )
      end
    end
  end

  defp touched_fields(fields, edit, entries) do
    case edit do
      {:fill_forms, names} ->
        selected = MapSet.new(names)
        Enum.filter(fields, &MapSet.member?(selected, &1.name))

      :annotate ->
        changed = MapSet.new(entries, fn {id, generation, _} -> {:ref, {id, generation}} end)

        Enum.filter(fields, fn field ->
          MapSet.member?(changed, field.ref) or
            Enum.any?(field.widgets, &MapSet.member?(changed, &1.ref))
        end)
    end
  end

  defp locked?({action, names}, name) do
    match = Enum.any?(names, &(name == &1 or String.starts_with?(name, &1 <> ".")))
    action == "All" or (action == "Include" and match) or (action == "Exclude" and not match)
  end

  defp rejected(message), do: Diagnostics.error(:validation, :unsupported_form, message)
end
