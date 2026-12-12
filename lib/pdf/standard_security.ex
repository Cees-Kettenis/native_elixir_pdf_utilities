defmodule NativeElixirPdfUtilities.Pdf.StandardSecurity do
  @moduledoc false

  import Bitwise

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.TextEncoding
  alias NativeElixirPdfUtilities.Validators.ResourceBudgetValidator

  @padding <<0x28, 0xBF, 0x4E, 0x5E, 0x4E, 0x75, 0x8A, 0x41, 0x64, 0x00, 0x4E, 0x56, 0xFF, 0xFA,
             0x01, 0x08, 0x2E, 0x2E, 0x00, 0xB6, 0xD0, 0x68, 0x3E, 0x80, 0x2F, 0x0C, 0xA9, 0xFE,
             0x64, 0x53, 0x69, 0x7A>>
  @zero_iv <<0::128>>

  @doc false
  @spec authenticate(map(), binary()) :: {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def authenticate(config, password) do
    with {:ok, password} <- password_bytes(password, config.revision) do
      result =
        if config.revision < 5,
          do: legacy_credentials(config, password),
          else: modern_credentials(config, password)

      case result do
        {:ok, key, role} -> {:ok, Map.merge(config, %{key: key, role: role})}
        :error -> authentication_error()
        {:error, _} = error -> error
      end
    else
      :error -> authentication_error()
    end
  end

  @doc false
  @spec create(map(), {1, 7} | {2, 0}, binary()) ::
          {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def create(options, target, id) do
    revision = if target == {1, 7}, do: 4, else: 6
    method = if revision == 4, do: :aes128, else: :aes256
    length = if revision == 4, do: 16, else: 32

    with {:ok, user} <- password_bytes(options.user_password, revision),
         {:ok, owner} <- password_bytes(options.owner_password, revision),
         true <- owner not in ["", @padding] and owner != user do
      config = %{
        revision: revision,
        key_bytes: length,
        permissions: options.permissions,
        metadata: options.encrypt_metadata,
        first_id: id,
        string_method: method,
        stream_method: method,
        embedded_method: method,
        filters: %{"StdCF" => method, "Identity" => :identity},
        role: :owner
      }

      dictionary = %{
        "Filter" => {:name, "Standard"},
        "V" => if(revision == 4, do: 4, else: 5),
        "R" => revision,
        # Released readers such as qpdf 12.4.2 still expect this entry for AES.
        "Length" => length * 8,
        "P" => config.permissions,
        "EncryptMetadata" => config.metadata,
        "CF" => %{
          "StdCF" => %{
            "CFM" => {:name, if(revision == 4, do: "AESV2", else: "AESV3")},
            "Length" => length,
            "AuthEvent" => {:name, "DocOpen"}
          }
        },
        "StmF" => {:name, "StdCF"},
        "StrF" => {:name, "StdCF"}
      }

      result =
        if revision == 4,
          do: create_legacy(config, user, owner),
          else: create_modern(config, user, owner)

      with {:ok, key, entries} <- result do
        {:ok, Map.merge(config, %{key: key, dictionary: Map.merge(dictionary, entries)})}
      end
    else
      _ ->
        Diagnostics.error(
          :encryption,
          :invalid_options,
          "output encryption requires valid passwords and a distinct non-empty owner password"
        )
    end
  end

  defp password_bytes(password, revision) do
    cond do
      revision < 5 ->
        if String.valid?(password) do
          table =
            Map.new(0..255, fn byte ->
              {TextEncoding.character("PDFDocEncoding", byte, %{}), byte}
            end)

          password
          |> String.codepoints()
          |> Enum.reduce_while({:ok, []}, fn character, {:ok, bytes} ->
            case Map.fetch(table, {:ok, character}) do
              {:ok, byte} -> {:cont, {:ok, [byte | bytes]}}
              :error -> {:halt, :error}
            end
          end)
          |> case do
            {:ok, bytes} -> {:ok, pad_password(:erlang.list_to_binary(Enum.reverse(bytes)))}
            :error -> :error
          end
        else
          {:ok, pad_password(password)}
        end

      String.valid?(password) ->
        with {:ok, prepared} <- NativeElixirPdfUtilities.Pdf.Saslprep.prepare(password) do
          {:ok, prefix(prepared, 127)}
        end

      true ->
        :error
    end
  end

  defp pad_password(password), do: binary_part(prefix(password, 32) <> @padding, 0, 32)
  defp prefix(bytes, size), do: binary_part(bytes, 0, min(byte_size(bytes), size))

  defp create_legacy(config, user, owner) do
    owner_entry = legacy_rc4(:encrypt, user, owner_key(config, owner), config.revision)
    config = Map.put(config, :owner, owner_entry)
    key = legacy_key(config, user)
    user_entry = legacy_user_value(config, key) <> <<0::128>>
    {:ok, key, %{"O" => {:hex, owner_entry}, "U" => {:hex, user_entry}}}
  end

  defp legacy_credentials(config, password) do
    candidate =
      legacy_rc4(:decrypt, config.owner, owner_key(config, password), config.revision)

    owner_file_key = legacy_key(config, candidate)
    user_file_key = legacy_key(config, password)

    cond do
      legacy_match?(config, owner_file_key) -> {:ok, owner_file_key, :owner}
      legacy_match?(config, user_file_key) -> {:ok, user_file_key, :user}
      true -> :error
    end
  end

  defp legacy_match?(config, key) do
    expected = legacy_user_value(config, key)
    :crypto.hash_equals(expected, prefix(config.user, byte_size(expected)))
  end

  defp owner_key(config, password) do
    digest = :crypto.hash(:md5, password)
    digest = if config.revision >= 3, do: md5_rounds(digest, 16), else: digest
    prefix(digest, config.key_bytes)
  end

  defp legacy_key(config, password) do
    metadata_flag =
      if config.revision >= 4 and not config.metadata, do: <<255, 255, 255, 255>>, else: <<>>

    input = [
      password,
      config.owner,
      <<config.permissions::little-signed-32>>,
      config.first_id,
      metadata_flag
    ]

    digest = :crypto.hash(:md5, input)
    digest = if config.revision >= 3, do: md5_rounds(digest, config.key_bytes), else: digest
    prefix(digest, config.key_bytes)
  end

  defp md5_rounds(digest, bytes) do
    Enum.reduce(1..50, digest, fn _, value -> :crypto.hash(:md5, prefix(value, bytes)) end)
  end

  defp legacy_user_value(config, key) do
    if config.revision == 2 do
      rc4(key, @padding)
    else
      digest = :crypto.hash(:md5, [@padding, config.first_id])
      legacy_rc4(:encrypt, digest, key, config.revision)
    end
  end

  defp legacy_rc4(direction, value, key, revision) do
    rounds =
      case {revision, direction} do
        {2, _} -> [0]
        {_, :encrypt} -> 0..19
        {_, :decrypt} -> 19..0//-1
      end

    Enum.reduce(rounds, value, fn round, value ->
      round_key = for <<byte <- key>>, into: <<>>, do: <<bxor(byte, round)>>
      rc4(round_key, value)
    end)
  end

  defp rc4(key, value), do: :crypto.crypto_one_time(:rc4, key, value, true)

  defp modern_credentials(config, password) do
    with {:ok, owner} <- modern_match(config.revision, password, config.owner, config.user),
         {:ok, user} <- modern_match(config.revision, password, config.user, <<>>) do
      match =
        cond do
          owner -> {config.owner, config.owner_key, config.user, :owner}
          user -> {config.user, config.user_key, <<>>, :user}
          true -> nil
        end

      case match do
        {<<_::binary-40, salt::binary-8>>, encrypted_key, extra, role} ->
          with {:ok, hash} <- password_hash(config.revision, password, salt, extra) do
            key = :crypto.crypto_one_time(:aes_256_cbc, hash, @zero_iv, encrypted_key, false)
            permissions = :crypto.crypto_one_time(:aes_256_ecb, key, config.perms, false)

            if prefix(permissions, 12) == permission_block(config),
              do: {:ok, key, role},
              else: authentication_error()
          end

        nil ->
          :error
      end
    end
  end

  defp modern_match(
         revision,
         password,
         <<expected::binary-32, salt::binary-8, _::binary-8>>,
         extra
       ) do
    with {:ok, hash} <- password_hash(revision, password, salt, extra),
         do: {:ok, :crypto.hash_equals(hash, expected)}
  end

  defp create_modern(config, user, owner) do
    key = :crypto.strong_rand_bytes(32)

    with {:ok, {user_entry, user_key}} <- modern_entry(user, <<>>, key),
         {:ok, {owner_entry, owner_key}} <- modern_entry(owner, user_entry, key) do
      perms =
        :crypto.crypto_one_time(
          :aes_256_ecb,
          key,
          permission_block(config) <> :crypto.strong_rand_bytes(4),
          true
        )

      {:ok, key,
       %{
         "O" => {:hex, owner_entry},
         "U" => {:hex, user_entry},
         "OE" => {:hex, owner_key},
         "UE" => {:hex, user_key},
         "Perms" => {:hex, perms}
       }}
    end
  end

  defp modern_entry(password, extra, key) do
    <<validation_salt::binary-8, key_salt::binary-8>> = :crypto.strong_rand_bytes(16)

    with {:ok, validation} <- password_hash(6, password, validation_salt, extra),
         {:ok, key_hash} <- password_hash(6, password, key_salt, extra) do
      encrypted = :crypto.crypto_one_time(:aes_256_cbc, key_hash, @zero_iv, key, true)
      {:ok, {validation <> validation_salt <> key_salt, encrypted}}
    end
  end

  defp permission_block(config) do
    flag = if config.metadata, do: ?T, else: ?F
    <<config.permissions::little-signed-32, 255, 255, 255, 255, flag, "adb">>
  end

  defp password_hash(revision, password, salt, extra) do
    hash = :crypto.hash(:sha256, [password, salt, extra])
    if revision == 5, do: {:ok, hash}, else: strengthen(password, extra, hash, 0)
  end

  # ISO 32000-2 algorithm 2.B. The last ciphertext byte bounds the rounds.
  defp strengthen(password, extra, hash, round) do
    base = password <> hash <> extra

    with :ok <- ResourceBudgetValidator.reserve(:max_work, 64 * byte_size(base), :encryption) do
      <<key::binary-16, iv::binary-16, _::binary>> = hash
      data = :crypto.crypto_one_time(:aes_128_cbc, key, iv, :binary.copy(base, 64), true)
      <<first::unsigned-big-128, _::binary>> = data
      algorithm = elem({:sha256, :sha384, :sha512}, rem(first, 3))
      next_hash = :crypto.hash(algorithm, data)
      next = round + 1

      if next >= 64 and :binary.last(data) <= next - 32,
        do: {:ok, prefix(next_hash, 32)},
        else: strengthen(password, extra, next_hash, next)
    end
  end

  @doc false
  @spec crypt(:encrypt | :decrypt, map(), atom(), {integer(), integer()}, binary()) ::
          {:ok, binary()} | {:error, Diagnostics.detailed_error()}
  def crypt(direction, security, method, {object, generation}, bytes) do
    with :ok <- ResourceBudgetValidator.reserve(:max_work, byte_size(bytes), :encryption) do
      case method do
        :identity ->
          {:ok, bytes}

        :rc4 ->
          key = object_key(security.key, object, generation, <<>>)
          {:ok, rc4(key, bytes)}

        :aes128 ->
          aes(
            direction,
            :aes_128_cbc,
            object_key(security.key, object, generation, "sAlT"),
            bytes
          )

        :aes256 ->
          aes(direction, :aes_256_cbc, security.key, bytes)
      end
    end
  end

  defp object_key(key, object, generation, suffix) do
    bytes = [key, <<object::little-24, generation::little-16>>, suffix]
    prefix(:crypto.hash(:md5, bytes), byte_size(key) + 5)
  end

  defp aes(direction, algorithm, key, bytes) do
    case {direction, bytes} do
      {:encrypt, data} ->
        iv = :crypto.strong_rand_bytes(16)
        padding = 16 - rem(byte_size(data), 16)

        {:ok,
         iv <>
           :crypto.crypto_one_time(
             algorithm,
             key,
             iv,
             [data, :binary.copy(<<padding>>, padding)],
             true
           )}

      {:decrypt, <<iv::binary-16, encoded::binary>>}
      when byte_size(encoded) >= 16 and rem(byte_size(encoded), 16) == 0 ->
        decoded = :crypto.crypto_one_time(algorithm, key, iv, encoded, false)
        padding = :binary.last(decoded)
        length = byte_size(decoded) - padding

        if padding in 1..16 and
             binary_part(decoded, length, padding) == :binary.copy(<<padding>>, padding),
           do: {:ok, binary_part(decoded, 0, length)},
           else: invalid_ciphertext()

      _ ->
        invalid_ciphertext()
    end
  end

  defp authentication_error do
    Diagnostics.error(:encryption, :encrypted_pdf, "PDF password authentication failed")
  end

  defp invalid_ciphertext do
    Diagnostics.error(
      :encryption,
      :invalid_pdf_input,
      "encrypted PDF data has invalid AES block padding or length"
    )
  end
end
