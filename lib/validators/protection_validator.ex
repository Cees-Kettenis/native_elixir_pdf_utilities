defmodule NativeElixirPdfUtilities.Validators.ProtectionValidator do
  @moduledoc false

  import Bitwise

  alias NativeElixirPdfUtilities.{Diagnostics, Limits}
  alias NativeElixirPdfUtilities.Pdf.StandardSecurity

  alias NativeElixirPdfUtilities.Validators.{
    IncrementalValidator,
    PdfValidator,
    PdfVersionValidator,
    ResourceBudgetValidator
  }

  @name_keys %{print: 3, modify: 4, extract: 5, annotate: 6, fill_forms: 9, assemble: 11}
  @all_permissions -4
  @mac_optional 1 <<< 12

  @doc false
  @spec validate_integrity_write(map()) :: :ok | {:error, Diagnostics.detailed_error()}
  def validate_integrity_write(context) do
    security = Map.get(context, :protection)

    # ISO/TS 32004 marks MAC protection in the trailer and encryption dictionary.
    # Permission bit 13 is clear when a MAC is required.
    if not is_nil(get_in(context, [:document, :trailer, "AuthCode"])) or
         not is_nil(get_in(security, [:dictionary, "KDFSalt"])) or
         match?(%{revision: 6, permissions: p} when (p &&& @mac_optional) == 0, security) do
      unsupported("PDF writes cannot preserve ISO/TS 32004 integrity protection (PDF MAC)")
    else
      :ok
    end
  end

  @doc false
  @spec input_options(term()) :: {:ok, keyword()} | {:error, Diagnostics.detailed_error()}
  def input_options(options) do
    if Keyword.keyword?(options) and Keyword.keys(options) in [[], [:password]] do
      with :ok <- validate_password(options[:password]), do: {:ok, options}
    else
      Diagnostics.error(:options, :invalid_options, "expected an optional password")
    end
  end

  @doc false
  @spec validate_password(term()) :: :ok | {:error, Diagnostics.detailed_error()}
  def validate_password(password) do
    cond do
      is_nil(password) ->
        :ok

      is_binary(password) and byte_size(password) <= Limits.get(:max_input_bytes) ->
        :ok

      true ->
        Diagnostics.error(
          :options,
          :invalid_options,
          "password must be a binary within the input limit"
        )
    end
  end

  @doc false
  @spec authenticate(map(), map(), binary() | nil) ::
          {:ok, map() | nil} | {:error, Diagnostics.detailed_error()}
  def authenticate(trailer, objects, password) do
    case Map.get(trailer, "Encrypt") do
      nil ->
        {:ok, nil}

      {:ref, ref} ->
        result =
          with %{value: dictionary, stream: nil} when is_map(dictionary) <- Map.get(objects, ref),
               {:ok, config} <- input_dictionary(dictionary, trailer["ID"]),
               {:ok, session} <- StandardSecurity.authenticate(config, password || "") do
            {:ok, Map.merge(session, %{ref: ref, dictionary: dictionary})}
          else
            {:error, _} = error -> error
            _ -> malformed("PDF /Encrypt does not reference an encryption dictionary")
          end

        if is_nil(password) and
             match?(
               {:error, {reason, _}}
               when reason in [:invalid_pdf_input, :unsupported_pdf_feature],
               result
             ),
           do:
             Diagnostics.error(
               :encryption,
               :encrypted_pdf,
               "encrypted PDF requires a valid password and encryption dictionary"
             ),
           else: result

      _ ->
        malformed("PDF /Encrypt must be an indirect dictionary")
    end
  end

  @doc false
  @spec resume(map(), map(), map() | nil) :: {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def resume(trailer, objects, security) do
    with %{ref: ref, first_id: first_id, dictionary: dictionary} <- security,
         {:ref, ^ref} <- trailer["Encrypt"],
         %{value: ^dictionary} <- Map.get(objects, ref),
         {:ok, ^first_id} <- permanent_id(trailer["ID"]) do
      {:ok, Map.drop(security, [:overrides, :stream_types])}
    else
      _ -> malformed("signed revision has different protection")
    end
  end

  defp input_dictionary(dictionary, file_id) do
    revision = dictionary["R"]
    version = dictionary["V"] || 0
    default_bits = Map.get(%{4 => 128, 5 => 256}, version, 40)
    bits = Map.get(dictionary, "Length", default_bits)
    permissions = dictionary["P"]
    metadata = Map.get(dictionary, "EncryptMetadata", true)

    with :ok <- supported_handler(dictionary["Filter"], revision, version),
         true <-
           is_integer(permissions) and permissions in -2_147_483_648..2_147_483_647 and
             is_boolean(metadata),
         {:ok, id} <- permanent_id(file_id),
         {:ok, length} <- key_bytes(revision, bits),
         {:ok, credentials} <- credentials(dictionary, revision),
         {:ok, methods} <- methods(dictionary, revision, length) do
      {:ok,
       Map.merge(Map.merge(credentials, methods), %{
         revision: revision,
         key_bytes: length,
         permissions: permissions,
         metadata: metadata,
         first_id: id
       })}
    else
      false -> malformed("PDF encryption permissions or metadata flag are malformed")
      error -> error
    end
  end

  defp supported_handler(handler, revision, version) do
    if handler == {:name, "Standard"} and
         {revision, version} in [{2, 1}, {3, 2}, {4, 4}, {5, 5}, {6, 5}],
       do: :ok,
       else: unsupported("unsupported PDF security handler or revision")
  end

  defp permanent_id(value) do
    case value do
      [{kind, bytes}, _] when kind in [:string, :hex] and byte_size(bytes) > 0 -> {:ok, bytes}
      _ -> malformed("encrypted PDF requires a permanent file identifier in /ID")
    end
  end

  defp key_bytes(revision, bits) do
    case {revision, bits} do
      {2, 40} ->
        {:ok, 5}

      {3, bits} when is_integer(bits) and bits in 40..128 and rem(bits, 8) == 0 ->
        {:ok, div(bits, 8)}

      {4, 128} ->
        {:ok, 16}

      {revision, 256} when revision in [5, 6] ->
        {:ok, 32}

      _ ->
        malformed("PDF /Encrypt /Length is incompatible with the security handler revision")
    end
  end

  defp credentials(dictionary, revision) do
    entries =
      if revision < 5,
        do: [{"O", :owner, 32}, {"U", :user, 32}],
        else: [
          {"O", :owner, 48},
          {"U", :user, 48},
          {"OE", :owner_key, 32},
          {"UE", :user_key, 32},
          {"Perms", :perms, 16}
        ]

    Enum.reduce_while(entries, {:ok, %{}}, fn {name, key, size}, {:ok, values} ->
      case dictionary[name] do
        {kind, bytes} when kind in [:string, :hex] and byte_size(bytes) == size ->
          {:cont, {:ok, Map.put(values, key, bytes)}}

        _ ->
          {:halt, malformed("PDF /Encrypt /#{name} has an invalid byte length")}
      end
    end)
  end

  @doc false
  @spec prepare_stream_types(map(), map() | nil, list()) ::
          {:ok, map() | nil} | {:error, Diagnostics.detailed_error()}
  def prepare_stream_types(document, security, changes \\ []) do
    if security && (security.embedded_method != security.stream_method or not security.metadata) do
      objects = Map.merge(document.objects, IncrementalValidator.object_changes(changes))
      document = %{document | objects: objects}
      mixed = security.embedded_method != security.stream_method

      with :ok <- ResourceBudgetValidator.reserve(:max_work, map_size(objects), :encryption) do
        Enum.reduce_while(objects, {:ok, %{}}, fn {ref, object}, {:ok, types} ->
          result =
            case object do
              %{stream: nil, value: %{"EF" => _} = spec} when mixed ->
                with {:ok, type} <- PdfValidator.resolve(document, spec["Type"]) do
                  if type == {:name, "Filespec"},
                    do: embedded_stream_types(document, spec, types),
                    else: {:ok, types}
                end

              %{stream: data, value: %{"Type" => {:ref, _} = indirect}} when is_binary(data) ->
                with {:ok, type} <- PdfValidator.resolve(document, indirect) do
                  if type in [{:name, "EmbeddedFile"}, {:name, "Metadata"}],
                    do: {:ok, Map.put(types, ref, type)},
                    else: {:ok, types}
                end

              _ ->
                {:ok, types}
            end

          case result do
            {:ok, types} -> {:cont, {:ok, types}}
            error -> {:halt, error}
          end
        end)
        |> case do
          {:ok, types} -> {:ok, Map.put(security, :stream_types, types)}
          error -> error
        end
      end
    else
      {:ok, security}
    end
  end

  # Table 44 identifies the attachment by its file-specification reference,
  # even when the stream omits its optional Type (Table 45).
  defp embedded_stream_types(document, spec, types) do
    with {:ok, files} when is_map(files) <- PdfValidator.optional_entry(document, spec, "EF", %{}),
         {:ok, related} when is_map(related) <-
           PdfValidator.optional_entry(document, spec, "RF", %{}) do
      Enum.reduce_while(~w(F UF DOS Mac Unix), {:ok, types}, fn key, {:ok, types} ->
        with {:ok, value} <- PdfValidator.resolve(document, files[key]),
             {:ok, pairs} <- PdfValidator.optional_entry(document, related, key, []),
             {:ok, types} <- file_group_types(document, files[key], value, pairs, types) do
          {:cont, {:ok, types}}
        else
          error -> {:halt, error}
        end
      end)
    else
      {:ok, _} -> malformed("file specification /EF and /RF must resolve to dictionaries")
      error -> error
    end
  end

  defp file_group_types(document, primary, value, pairs, types) do
    case {value, pairs} do
      {nil, []} ->
        {:ok, types}

      {%{}, pairs} when is_list(pairs) ->
        with {:ok, types} <- embedded_stream(document, primary, types),
             :ok <- ResourceBudgetValidator.reserve(:max_work, length(pairs), :encryption) do
          related_stream_types(document, pairs, types)
        end

      _ ->
        malformed("file specification requires an embedded stream and an optional /RF array")
    end
  end

  # Each related stream uses the embedded-file default unless its own /Crypt
  # filter selects the group's filter explicitly (ISO 32000-1, 7.6.5).
  defp related_stream_types(document, pairs, types) do
    case pairs do
      [] ->
        {:ok, types}

      [_name, stream | rest] ->
        with {:ok, types} <- embedded_stream(document, stream, types),
             do: related_stream_types(document, rest, types)

      _ ->
        malformed("file specification /RF requires pairs of names and streams")
    end
  end

  defp embedded_stream(document, entry, types) do
    with {:ok, {:ref, ref}, dictionary} <- PdfValidator.dictionary_with_ref(document, entry),
         %{stream: data} when is_binary(data) <- document.objects[ref],
         {:ok, type} <- PdfValidator.resolve(document, dictionary["Type"]),
         true <- type in [nil, {:name, "EmbeddedFile"}] do
      {:ok, Map.put(types, ref, {:name, "EmbeddedFile"})}
    else
      {:error, _} = error -> error
      _ -> malformed("file specification must identify an embedded file stream")
    end
  end

  defp methods(dictionary, revision, length) do
    if revision < 4 do
      {:ok,
       %{
         string_method: :rc4,
         stream_method: :rc4,
         embedded_method: :rc4,
         filters: %{"Identity" => :identity}
       }}
    else
      with {:ok, filters} <- crypt_filters(dictionary["CF"], revision, length),
           {:ok, strings} <- crypt_method(filters, dictionary["StrF"]),
           {:ok, streams} <- crypt_method(filters, dictionary["StmF"]),
           {:ok, embedded} <- crypt_method(filters, dictionary["EFF"] || dictionary["StmF"]) do
        {:ok,
         %{
           string_method: strings,
           stream_method: streams,
           embedded_method: embedded,
           filters: filters
         }}
      end
    end
  end

  defp crypt_filters(dictionary, revision, length) do
    case dictionary || %{} do
      filters when is_map(filters) ->
        Enum.reduce_while(filters, {:ok, %{"Identity" => :identity}}, fn {name, entry},
                                                                         {:ok, acc} ->
          case {name, entry} do
            {name, %{"CFM" => cfm} = filter} when name != "Identity" ->
              method =
                case {revision, cfm, Map.get(filter, "Length", length)} do
                  {4, {:name, "V2"}, ^length} -> :rc4
                  {4, {:name, "AESV2"}, 16} -> :aes128
                  {revision, {:name, "AESV3"}, 32} when revision in [5, 6] -> :aes256
                  {_, {:name, "None"}, _} -> :identity
                  _ -> nil
                end

              if not is_nil(method) and
                   Map.get(filter, "AuthEvent", {:name, "DocOpen"}) in [
                     {:name, "DocOpen"},
                     {:name, "EFOpen"}
                   ],
                 do: {:cont, {:ok, Map.put(acc, name, method)}},
                 else:
                   {:halt,
                    unsupported("unsupported PDF crypt filter method or authentication event")}

            _ ->
              {:halt, malformed("PDF /Encrypt /CF contains an invalid crypt filter")}
          end
        end)

      _ ->
        malformed("PDF /Encrypt /CF must be a dictionary")
    end
  end

  @doc false
  @spec crypt_method(map(), PdfValidator.value()) ::
          {:ok, atom()} | {:error, Diagnostics.detailed_error()}
  def crypt_method(filters, name) do
    case name do
      nil -> {:ok, :identity}
      {:name, name} when is_map_key(filters, name) -> {:ok, Map.fetch!(filters, name)}
      _ -> unsupported("PDF encryption refers to an unsupported crypt filter")
    end
  end

  @doc false
  @spec source_version(map(), map() | nil) :: :ok | {:error, Diagnostics.detailed_error()}
  def source_version(declaration, security) do
    case security do
      %{revision: revision, filters: filters} ->
        minimum =
          cond do
            revision >= 5 -> {1, 7}
            revision == 4 and :aes128 in Map.values(filters) -> {1, 6}
            revision == 4 -> {1, 5}
            revision == 3 -> {1, 4}
            true -> {1, 3}
          end

        if declaration.version >= minimum do
          :ok
        else
          malformed("PDF security handler is incompatible with the effective source version")
        end

      nil ->
        :ok
    end
  end

  @doc false
  @spec require_permission(map(), atom()) :: :ok | {:error, Diagnostics.detailed_error()}
  def require_permission(context, action) do
    case Map.get(context, :protection) do
      %{role: :user, permissions: permissions, revision: revision} ->
        bit =
          case {action, revision} do
            {:assemble, 2} -> 4
            {:fill_forms, 2} -> 6
            _ -> Map.fetch!(@name_keys, action)
          end

        allowed =
          (permissions &&& 1 <<< (bit - 1)) != 0 or
            (action == :fill_forms and (permissions &&& 1 <<< 5) != 0)

        if allowed,
          do: :ok,
          else:
            Diagnostics.error(
              :permissions,
              :unsupported_pdf_feature,
              "PDF user permissions prohibit #{permission_name(action)}"
            )

      _ ->
        :ok
    end
  end

  defp permission_name(action), do: action |> Atom.to_string() |> String.replace("_", " ")

  @doc false
  @spec output_options(term()) :: {:ok, map() | nil} | {:error, Diagnostics.detailed_error()}
  def output_options(value) do
    case value do
      nil ->
        {:ok, nil}

      value when is_list(value) ->
        if Keyword.keyword?(value) and Enum.uniq(Keyword.keys(value)) == Keyword.keys(value),
          do: output_options(Map.new(value)),
          else: invalid_output()

      options when is_map(options) ->
        user = Map.get(options, :user_password, "")
        owner = Map.get(options, :owner_password)
        metadata = Map.get(options, :encrypt_metadata, true)
        permissions = Map.get(options, :permissions)

        with true <-
               Map.keys(options) --
                 [:user_password, :owner_password, :encrypt_metadata, :permissions] == [],
             true <- is_binary(user) and is_binary(owner) and owner != "" and is_boolean(metadata),
             :ok <- validate_password(user),
             :ok <- validate_password(owner),
             {:ok, mask} <- permission_mask(permissions) do
          {:ok,
           %{
             user_password: user,
             owner_password: owner,
             permissions: mask,
             encrypt_metadata: metadata
           }}
        else
          {:error, _} = error -> error
          _ -> invalid_output()
        end

      _ ->
        invalid_output()
    end
  end

  defp permission_mask(permissions) do
    case permissions do
      nil ->
        {:ok, @all_permissions}

      permissions when is_list(permissions) ->
        if Enum.all?(permissions, &is_map_key(@name_keys, &1)) do
          mask =
            Enum.reduce(permissions, -3392, fn name, mask ->
              mask ||| 1 <<< (Map.fetch!(@name_keys, name) - 1)
            end)

          mask = if :print in permissions, do: mask ||| 1 <<< 11, else: mask
          {:ok, mask}
        else
          invalid_output()
        end

      _ ->
        invalid_output()
    end
  end

  @doc false
  @spec preserve(
          map() | nil,
          PdfVersionValidator.target(),
          PdfVersionValidator.declaration() | nil
        ) ::
          :ok | {:error, Diagnostics.detailed_error()}
  def preserve(security, target, source \\ nil) do
    case security do
      %{revision: 5} ->
        unsupported("AES-256 revision 5 is supported for reading only")

      %{first_id: id} when target == {2, 0} and byte_size(id) < 16 ->
        unsupported("preserving encryption would keep a permanent /ID shorter than 16 bytes")

      %{revision: 6} ->
        if target == {1, 7} and adobe_aes256_extension?(source) do
          :ok
        else
          PdfVersionValidator.require_version(target, {2, 0}, "preserving AES-256 protection")
        end

      _ ->
        :ok
    end
  end

  defp adobe_aes256_extension?(declaration) do
    case get_in(declaration, [:extensions, "ADBE"]) do
      %{"BaseVersion" => {:name, "1.7"}, "ExtensionLevel" => level} -> level >= 8
      _ -> false
    end
  end

  @doc false
  @spec owner(map() | nil) :: :ok | {:error, Diagnostics.detailed_error()}
  def owner(protection) do
    if match?(%{role: :user}, protection),
      do:
        Diagnostics.error(
          :permissions,
          :unsupported_pdf_feature,
          "changing output encryption requires the source owner password"
        ),
      else: :ok
  end

  @doc false
  @spec rebuild_options(term()) ::
          {:ok, keyword(), binary() | nil, map() | nil} | {:error, Diagnostics.detailed_error()}
  def rebuild_options(opts) do
    if Keyword.keyword?(opts) do
      {protection, options} = Keyword.split(opts, [:password, :encryption])

      with true <- length(protection) == length(Enum.uniq(Keyword.keys(protection))),
           :ok <- validate_password(protection[:password]),
           {:ok, encryption} <- output_options(protection[:encryption]) do
        {:ok, options, protection[:password], encryption}
      else
        false ->
          Diagnostics.error(:options, :invalid_options, "repeated password or encryption option")

        error ->
          error
      end
    else
      Diagnostics.error(:options, :invalid_options, "PDF options must be a keyword list")
    end
  end

  @doc false
  @spec rebuild_request(map(), map() | nil) ::
          {:ok, term()} | {:error, Diagnostics.detailed_error()}
  def rebuild_request(context, encryption) do
    security = Map.get(context, :protection)

    cond do
      encryption ->
        with :ok <- owner(security), do: {:ok, {:new, encryption}}

      match?(%{overrides: overrides} when map_size(overrides) > 0, security) ->
        unsupported(
          "rebuilding cannot preserve explicit stream crypt filters; supply owner-authorized output encryption"
        )

      security ->
        {:ok, {:preserve, security}}

      true ->
        {:ok, nil}
    end
  end

  @doc false
  @spec merge_input(map(), map() | nil) :: :ok | {:error, Diagnostics.detailed_error()}
  def merge_input(context, encryption) do
    security = Map.get(context, :protection)

    if not is_nil(security) and is_nil(encryption),
      do: unsupported("merging an encrypted PDF requires explicit output encryption"),
      else: owner(security)
  end

  defp invalid_output do
    Diagnostics.error(
      :encryption,
      :invalid_options,
      "encryption requires an owner password and valid output settings"
    )
  end

  defp unsupported(message), do: Diagnostics.error(:encryption, :unsupported_pdf_feature, message)
  defp malformed(message), do: Diagnostics.error(:encryption, :invalid_pdf_input, message)
end
