defmodule NativeElixirPdfUtilities.Pdf.EncryptedObjects do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.StandardSecurity
  alias NativeElixirPdfUtilities.Validators.{PdfValidator, ProtectionValidator}

  @doc false
  @spec with_metadata_ref(map(), PdfValidator.value()) :: map()
  def with_metadata_ref(security, metadata) do
    case metadata do
      {:ref, ref} -> Map.put(security, :metadata_ref, ref)
      _ -> Map.delete(security, :metadata_ref)
    end
  end

  @doc false
  @spec decrypt(map(), map(), (map() -> boolean())) ::
          {:ok, map(), map()} | {:error, Diagnostics.detailed_error()}
  def decrypt(objects, security, selected?) do
    document = %{objects: objects}

    Enum.reduce_while(objects, {:ok, objects, security}, fn {ref, object}, {:ok, output, state} ->
      if ref != security.ref and not xref_stream?(object.value) and selected?.(object) do
        case decrypt_object(document, object, ref, security) do
          {:ok, decrypted, nil} ->
            {:cont, {:ok, Map.put(output, ref, decrypted), state}}

          {:ok, decrypted, override} ->
            state = Map.update(state, :overrides, %{ref => override}, &Map.put(&1, ref, override))
            {:cont, {:ok, Map.put(output, ref, decrypted), state}}

          error ->
            {:halt, error}
        end
      else
        {:cont, {:ok, output, state}}
      end
    end)
  end

  defp xref_stream?(value), do: match?(%{"Type" => {:name, "XRef"}}, value)

  defp decrypt_object(document, object, ref, security) do
    with {:ok, value} <- transform(object.value, :decrypt, ref, security),
         {:ok, value, stream, override} <-
           decrypt_stream(document, value, object.stream, ref, security) do
      tokens =
        if is_binary(stream),
          do: [tokens(value), :stream, {:stream_data, stream}, :endstream],
          else: [tokens(value)]

      {:ok, %{object | value: value, stream: stream, tokens: List.flatten(tokens)}, override}
    end
  end

  defp decrypt_stream(document, value, stream, ref, security) do
    if is_binary(stream) do
      with {:ok, type} <- PdfValidator.resolve(document, value["Type"]),
           {:ok, filter} <- PdfValidator.resolve(document, value["Filter"]),
           {:ok, parms} <- PdfValidator.resolve(document, value["DecodeParms"]),
           default = default_stream_method(type, ref, security),
           {:ok, value, method, override} <-
             stream_filters(document, value, filter, parms, default, security),
           {:ok, data} <- StandardSecurity.crypt(:decrypt, security, method, ref, stream) do
        {:ok, Map.put(value, "Length", byte_size(data)), data, override}
      end
    else
      {:ok, value, nil, nil}
    end
  end

  defp default_stream_method(type, ref, security) do
    type =
      if is_nil(type) or match?({:ref, _}, type),
        do: get_in(security, [:stream_types, ref]),
        else: type

    case type do
      {:name, "Metadata"} when not security.metadata and security.metadata_ref == ref -> :identity
      {:name, "EmbeddedFile"} -> security.embedded_method
      _ -> security.stream_method
    end
  end

  defp stream_filters(document, value, filters, parameters, default, security) do
    case filters do
      {:name, "Crypt"} ->
        with {:ok, method, name} <- explicit_method(document, parameters, security) do
          {:ok, Map.drop(value, ["Filter", "DecodeParms"]), method, name}
        end

      [{:name, "Crypt"} | rest] ->
        {own, tail} =
          case parameters do
            [first | others] -> {first, others}
            nil -> {nil, nil}
            _ -> {:malformed, nil}
          end

        if :lists.member({:name, "Crypt"}, rest) do
          invalid_filters()
        else
          with {:ok, method, name} <- explicit_method(document, own, security) do
            value =
              value
              |> put_entry("Filter", if(rest == [], do: nil, else: rest))
              |> put_entry("DecodeParms", if(rest == [], do: nil, else: tail))

            {:ok, value, method, name}
          end
        end

      _ ->
        if {:name, "Crypt"} in List.wrap(filters),
          do: invalid_filters(),
          else: {:ok, value, default, nil}
    end
  end

  defp explicit_method(document, raw, security) do
    with {:ok, params} when is_nil(params) or is_map(params) <-
           PdfValidator.resolve(document, raw),
         {:ok, name} <- PdfValidator.resolve(document, Map.get(params || %{}, "Name")),
         {:ok, method} <- ProtectionValidator.crypt_method(security.filters, name) do
      {:ok, method, name || {:name, "Identity"}}
    else
      {:error, _} = error -> error
      _ -> invalid_filters()
    end
  end

  defp put_entry(dictionary, key, value) do
    if is_nil(value), do: Map.delete(dictionary, key), else: Map.put(dictionary, key, value)
  end

  defp invalid_filters do
    Diagnostics.error(
      :encryption,
      :invalid_pdf_input,
      "PDF stream has an invalid explicit /Crypt filter"
    )
  end

  @doc false
  @spec encrypt_entry(tuple(), map() | nil) ::
          {:ok, tuple()} | {:error, Diagnostics.detailed_error()}
  def encrypt_entry(entry, security) do
    case {entry, security} do
      {entry, nil} ->
        {:ok, entry}

      {{id, gen, {:value, value}}, security} ->
        with {:ok, value} <- transform(value, :encrypt, {id, gen}, security),
             do: {:ok, {id, gen, {:value, value}}}

      {{id, gen, {:stream, dictionary, data}}, security} ->
        ref = {id, gen}

        with {:ok, dictionary} <- transform(dictionary, :encrypt, ref, security),
             default = default_stream_method(dictionary["Type"], ref, security),
             {:ok, dictionary, method} <-
               restore_stream_filter(dictionary, default, security, ref),
             {:ok, data} <- StandardSecurity.crypt(:encrypt, security, method, ref, data) do
          {:ok, {id, gen, {:stream, dictionary, data}}}
        end
    end
  end

  defp restore_stream_filter(dictionary, default, security, ref) do
    case get_in(security, [:overrides, ref]) do
      nil ->
        {:ok, dictionary, default}

      name ->
        filters = List.wrap(dictionary["Filter"])

        parameters =
          case dictionary["DecodeParms"] do
            nil -> List.duplicate(nil, length(filters))
            list when is_list(list) -> list
            map -> [map]
          end

        with {:ok, method} <- ProtectionValidator.crypt_method(security.filters, name) do
          dictionary =
            dictionary
            |> Map.put("Filter", [{:name, "Crypt"} | filters])
            |> Map.put("DecodeParms", [%{"Name" => name} | parameters])

          {:ok, dictionary, method}
        end
    end
  end

  defp transform(value, direction, ref, security) do
    case value do
      {kind, bytes} when kind in [:hex, :string] ->
        with {:ok, bytes} <-
               StandardSecurity.crypt(direction, security, security.string_method, ref, bytes) do
          # Ciphertext is serialized in hex so all byte values survive PDF literal escaping.
          {:ok, {if(direction == :encrypt, do: :hex, else: kind), bytes}}
        end

      dictionary when is_map(dictionary) ->
        signature = signature?(dictionary)

        Enum.reduce_while(dictionary, {:ok, %{}}, fn {key, value}, {:ok, acc} ->
          if signature and key == "Contents" do
            {:cont, {:ok, Map.put(acc, key, value)}}
          else
            case transform(value, direction, ref, security) do
              {:ok, child} -> {:cont, {:ok, Map.put(acc, key, child)}}
              error -> {:halt, error}
            end
          end
        end)

      values when is_list(values) ->
        values
        |> Enum.reduce_while({:ok, []}, fn value, {:ok, acc} ->
          case transform(value, direction, ref, security) do
            {:ok, child} -> {:cont, {:ok, [child | acc]}}
            error -> {:halt, error}
          end
        end)
        |> case do
          {:ok, values} -> {:ok, Enum.reverse(values)}
          error -> error
        end

      value ->
        {:ok, value}
    end
  end

  defp signature?(value) do
    value["Type"] in [{:name, "Sig"}, {:name, "DocTimeStamp"}] or
      (Map.has_key?(value, "ByteRange") and Map.has_key?(value, "SubFilter"))
  end

  defp tokens(value) do
    case value do
      {:ref, {object, generation}} ->
        [{:int, object}, {:int, generation}, :R]

      {:hex, bytes} ->
        {:hex_string, bytes}

      {kind, _} = token when kind in [:name, :string] ->
        token

      value when is_integer(value) ->
        {:int, value}

      value when is_float(value) ->
        {:real, value}

      value when is_boolean(value) ->
        value

      nil ->
        :null

      dictionary when is_map(dictionary) ->
        [
          :dict_start,
          Enum.map(Enum.sort(dictionary), fn {name, item} -> [{:name, name}, tokens(item)] end),
          :dict_end
        ]

      array when is_list(array) ->
        [:lbracket, Enum.map(array, &tokens/1), :rbracket]
    end
  end
end
