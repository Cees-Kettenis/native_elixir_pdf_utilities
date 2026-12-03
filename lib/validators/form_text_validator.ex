defmodule NativeElixirPdfUtilities.Validators.FormTextValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.InfoCodec

  alias NativeElixirPdfUtilities.Validators.{
    FormActionValidator,
    PdfValidator,
    PdfVersionValidator
  }

  @doc "Preserves text at its owning field when retained AcroForm data crosses the PDF 2.0 encoding boundary."
  @spec prepare(
          map(),
          map(),
          map(),
          PdfVersionValidator.version() | nil,
          PdfVersionValidator.target(),
          list()
        ) ::
          {:ok, {map(), map()}} | {:error, Diagnostics.detailed_error()}
  def prepare(document, form, overrides, source, target, action_roots) do
    if source != target and {2, 0} in [source, target] do
      PdfValidator.with_reader_budget(fn ->
        with {:ok, type} <- PdfValidator.resolve(document, form["FT"]),
             {:ok, form} <- convert_entries(document, form, type, source),
             {:ok, roots} <- PdfValidator.optional_entry(document, form, "Fields", []),
             {:ok, {overrides, fields}} <-
               walk(document, roots, type, source, 0, {overrides, %{}}),
             {:ok, overrides} <-
               FormActionValidator.prepare(
                 document,
                 action_roots,
                 fields,
                 overrides,
                 &convert_value(document, &1, source, "Fields", 1)
               ) do
          {:ok, {form, overrides}}
        end
      end)
    else
      {:ok, {form, overrides}}
    end
  end

  defp walk(document, refs, inherited_type, source, depth, state) do
    case refs do
      refs when is_list(refs) ->
        Enum.reduce_while(refs, {:ok, state}, fn ref, {:ok, state} ->
          case walk_node(document, ref, inherited_type, source, depth, state) do
            {:ok, state} -> {:cont, {:ok, state}}
            error -> {:halt, error}
          end
        end)

      _ ->
        invalid("field Fields and Kids must be arrays")
    end
  end

  defp walk_node(document, ref, inherited_type, source, depth, {overrides, seen}) do
    PdfValidator.charge_reader_budget(:max_work, 1)

    with {:ref, id} <- ref,
         false <- Map.has_key?(seen, id),
         :ok <- PdfValidator.validate_value_depth(depth),
         {:ok, dictionary} <- PdfValidator.dictionary(document, Map.get(overrides, id, ref)),
         {:ok, type} <- PdfValidator.optional_entry(document, dictionary, "FT", inherited_type),
         {:ok, updated} <- convert_entries(document, dictionary, type, source),
         {:ok, kids} <- PdfValidator.optional_entry(document, dictionary, "Kids", []) do
      overrides = if updated == dictionary, do: overrides, else: Map.put(overrides, id, updated)
      walk(document, kids, type, source, depth + 1, {overrides, Map.put(seen, id, true)})
    else
      {:error, _} = error -> error
      _ -> invalid("field tree requires unique indirect field references")
    end
  end

  defp convert_entries(document, dictionary, type, source) do
    # Untyped ancestors can supply inherited values to typed descendants.
    # Button states are names and signature values are opaque dictionaries.
    keys =
      case type do
        type when type in [nil, {:name, "Ch"}] -> ~w(T TU TM V DV Opt)
        {:name, "Tx"} -> ~w(T TU TM V DV)
        {:name, "Btn"} -> ~w(T TU TM Opt)
        _ -> ~w(T TU TM)
      end

    Enum.reduce_while(Map.take(dictionary, keys), {:ok, dictionary}, fn {key, value},
                                                                        {:ok, acc} ->
      depth =
        cond do
          key == "Opt" -> 2
          key in ["V", "DV"] and type != {:name, "Tx"} -> 1
          true -> 0
        end

      text_stream? = type in [nil, {:name, "Tx"}] and key in ["V", "DV"]

      case convert_value(document, value, source, key, depth, text_stream?) do
        {:ok, converted} -> {:cont, {:ok, Map.put(acc, key, converted)}}
        error -> {:halt, error}
      end
    end)
  end

  defp convert_value(document, entry, source, key, depth, text_stream? \\ false) do
    PdfValidator.charge_reader_budget(:max_work, 1)

    resolved =
      if text_stream?,
        do: PdfValidator.resolve_text_or_stream(document, entry),
        else: PdfValidator.resolve(document, entry)

    with {:ok, value} <- resolved do
      case value do
        {kind, <<0xEF, 0xBB, 0xBF, _::binary>> = bytes} when kind in [:hex, :string] ->
          PdfValidator.charge_reader_budget(:max_work, byte_size(bytes))

          case InfoCodec.decode_text_for_version(bytes, source) do
            {:ok, text} ->
              PdfValidator.charge_reader_budget(:max_decoded_bytes, byte_size(text))
              {:ok, InfoCodec.encode_text(text)}

            :error ->
              invalid("invalid source text encoding in field /#{key}")
          end

        values when is_list(values) and depth > 0 ->
          Enum.reduce_while(values, {:ok, []}, fn item, {:ok, acc} ->
            case convert_value(document, item, source, key, depth - 1) do
              {:ok, item} -> {:cont, {:ok, [item | acc]}}
              error -> {:halt, error}
            end
          end)
          |> case do
            {:ok, reversed} ->
              converted = Enum.reverse(reversed)
              {:ok, if(converted == values, do: entry, else: converted)}

            error ->
              error
          end

        values when is_list(values) ->
          invalid("unexpected nesting in field /#{key}")

        _ ->
          {:ok, entry}
      end
    end
  end

  defp invalid(message), do: Diagnostics.error(:forms, :invalid_form, message)
end
