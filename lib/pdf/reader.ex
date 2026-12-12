defmodule NativeElixirPdfUtilities.Pdf.Reader do
  @moduledoc """
  Strict, native PDF object reader shared by PDF utilities.

  The reader resolves direct and compressed objects, validates the final xref
  pointer, decodes the standard non-encryption stream filters, and walks the
  page tree with inherited resources. Password authentication is shared by PDF operations.
  """

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Limits
  alias NativeElixirPdfUtilities.Pdf.EncryptedObjects
  alias NativeElixirPdfUtilities.Tokenizer
  alias NativeElixirPdfUtilities.Validators.FlateValidator
  alias NativeElixirPdfUtilities.Validators.OptionalContentValidator
  alias NativeElixirPdfUtilities.Validators.PdfValidator
  alias NativeElixirPdfUtilities.Validators.ProtectionValidator
  import Bitwise

  # The 256-byte alphabet is fixed by LZW, not a configurable resource ceiling.
  @lzw_initial_dictionary Map.new(0..255, fn value -> {value, <<value>>} end)

  @type ref :: {non_neg_integer(), non_neg_integer()}
  @type value ::
          nil
          | boolean()
          | integer()
          | float()
          | {:name, binary()}
          | {:string, binary()}
          | {:hex, binary()}
          | {:ref, ref()}
          | [value()]
          | %{optional(binary()) => value()}
  @type object :: %{
          value: value(),
          stream: binary() | nil,
          offset: non_neg_integer() | nil,
          tokens: [Tokenizer.token()]
        }
  @type page :: %{
          ref: ref(),
          resources: value() | nil,
          rotate: number() | nil,
          media_box: [number()] | nil
        }
  @type document :: %{
          required(:objects) => %{optional(ref()) => object()},
          optional(atom()) => term()
        }
  @type xref_entry ::
          {:free, non_neg_integer(), non_neg_integer()}
          | {:uncompressed, non_neg_integer(), non_neg_integer()}
          | {:compressed, pos_integer(), non_neg_integer()}
          | :unavailable
  @type probe_context :: PdfValidator.probe_context()
  @type error_reason ::
          :operation_worker_failed
          | :encrypted_pdf
          | :invalid_options
          | :invalid_pdf_input
          | :unsupported_pdf_feature
          | :resource_limit_exceeded

  @doc """
  Parses a PDF binary into a resolver document.

  Supply `password:` for protected PDFs. User-password access requires the
  extraction permission because this API returns the resolved document objects.
  """
  @spec read(binary()) ::
          {:ok, document()} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  @spec read(binary(), keyword()) ::
          {:ok, document()} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def read(pdf, opts \\ []) do
    NativeElixirPdfUtilities.Operation.run(__MODULE__, :read, fn ->
      with {:ok, context} <- read_validated(pdf, opts) do
        {:ok, context.document}
      end
    end)
  end

  @doc false
  @spec parse_object_bodies(term()) ::
          {:ok, [NativeElixirPdfUtilities.Pdf.IncrementalWriter.object_entry()]}
          | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def parse_object_bodies(objects) do
    PdfValidator.with_reader_budget(fn ->
      with {:ok, objects} <-
             PdfValidator.prepare_object_bodies(objects, operation: :read, module: __MODULE__) do
        Enum.reduce_while(objects, {:ok, []}, fn {id, serialized}, {:ok, entries} ->
          result =
            with tokens when is_list(tokens) <-
                   Tokenizer.new(serialized) |> Tokenizer.tokenize_all(),
                 {:ok, value, rest} <- parse_value(tokens),
                 {:ok, stream, remaining_tokens} <- parse_optional_stream(rest),
                 :ok <-
                   PdfValidator.validate_object_body(value, stream, remaining_tokens,
                     operation: :read,
                     module: __MODULE__,
                     source: "object #{id} 0"
                   ) do
              body =
                if is_binary(stream),
                  do: {:stream, Map.delete(value, "Length"), stream},
                  else: {:value, value}

              {:ok, {id, 0, body}}
            else
              {:error, {_reason, _diagnostic}} = failure ->
                tokenizer_error(failure, :object)

              _ ->
                error(
                  :object,
                  :invalid_pdf_input,
                  "serialized object body has malformed or trailing data"
                )
            end

          case result do
            {:ok, entry} ->
              {:cont, {:ok, [entry | entries]}}

            {:error, {reason, diagnostic}} ->
              {:halt, {:error, {reason, Map.put(diagnostic, :source, "object #{id} 0")}}}
          end
        end)
        |> case do
          {:ok, entries} -> {:ok, Enum.reverse(entries)}
          failure -> failure
        end
      end
    end)
  end

  @doc false
  @spec parse_value_tokens([Tokenizer.token()]) ::
          {:ok, value(), [Tokenizer.token()]}
          | :error
          | {:error, {atom(), Diagnostics.diagnostic()}}
  def parse_value_tokens(tokens), do: parse_value(tokens)

  @doc """
  Parses and semantically validates a PDF into a reusable prepared context.

  PDF-consuming operations can use this function to retain the shared catalog,
  page-tree, reference, and inherited-value work performed for `read/1`.
  It accepts the same `password:` option and requires extraction permission.
  """
  @spec read_validated(binary()) ::
          {:ok, PdfValidator.context()}
          | {:error, {error_reason(), Diagnostics.diagnostic()}}
  @spec read_validated(binary(), keyword()) ::
          {:ok, PdfValidator.context()}
          | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def read_validated(pdf, opts \\ []) do
    with {:ok, opts} <- ProtectionValidator.input_options(opts),
         {:ok, context} <- read_context(pdf, opts[:password]),
         :ok <- ProtectionValidator.require_permission(context, :extract) do
      {:ok, Map.delete(context, :protection)}
    end
  end

  @doc false
  @spec read_context(binary(), binary() | nil) ::
          {:ok, PdfValidator.context()} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def read_context(pdf, password), do: read_validated(pdf, :new, false, password)

  @doc false
  @spec read_admitted(binary(), binary() | nil) ::
          {:ok, PdfValidator.context()} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def read_admitted(pdf, password \\ nil), do: read_validated(pdf, :admitted, false, password)

  @doc false
  @spec read_for_import(binary(), :new | :admitted, binary() | nil) ::
          {:ok, PdfValidator.context()} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def read_for_import(pdf, admission, password),
    do: read_validated(pdf, admission, true, password)

  @doc false
  @spec signing_revision(binary(), map() | nil) ::
          {:ok, PdfValidator.context()} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def signing_revision(pdf, protection) do
    read_validated(pdf, :admitted, false, {:authenticated, protection})
  end

  defp read_validated(pdf, admission, import?, password) do
    NativeElixirPdfUtilities.Operation.run(__MODULE__, :read, fn ->
      PdfValidator.with_reader_budget(fn ->
        with :ok <- validate_authentication(password),
             {:ok, probe} <- probe(pdf, admission),
             xref = probe.xref,
             trailer = probe.trailer,
             {:ok, objects, protection} <- load_payload(pdf, probe, password),
             objects =
               if(import?,
                 do: OptionalContentValidator.import_objects(objects, xref, trailer),
                 else: objects
               ),
             {:ok, context} <-
               PdfValidator.validate(
                 %{
                   binary: pdf,
                   objects: objects,
                   trailer: trailer,
                   xref: xref,
                   xref_offset: probe.xref_offset,
                   xref_revisions: probe.xref_revisions
                 },
                 operation: :read,
                 module: __MODULE__
               ),
             :ok <- ProtectionValidator.source_version(context.declaration, protection) do
          {:ok, if(protection, do: Map.put(context, :protection, protection), else: context)}
        else
          {:error, {_reason, _diagnostic}} = reader_error -> reader_error
        end
      end)
    end)
  end

  defp validate_authentication(authentication) do
    case authentication do
      {:authenticated, _} -> :ok
      password -> ProtectionValidator.validate_password(password)
    end
  end

  @doc false
  @spec probe(term()) ::
          {:ok, probe_context()} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def probe(pdf), do: probe(pdf, :new)

  defp probe(pdf, admission) do
    NativeElixirPdfUtilities.Operation.run(__MODULE__, :read, fn ->
      PdfValidator.with_reader_budget(fn ->
        with :ok <-
               PdfValidator.validate_input(pdf, [operation: :read, module: __MODULE__], admission),
             {:ok, xref_offset} <- final_xref_offset(pdf),
             {:ok, xref, trailer, revisions} <- parse_xref_chain(pdf, xref_offset, %{}, 0),
             :ok <-
               PdfValidator.validate_xref_structure(xref, trailer, pdf,
                 operation: :read,
                 module: __MODULE__
               ) do
          {:ok,
           %{
             binary: pdf,
             xref_offset: xref_offset,
             xref_revisions: revisions,
             xref: xref,
             trailer: trailer,
             encrypted?: not is_nil(Map.get(trailer, "Encrypt"))
           }}
        else
          {:error, {_reason, _diagnostic}} = reader_error -> reader_error
        end
      end)
    end)
  end

  @doc """
  Resolves an indirect value in a parsed document.
  """
  @spec resolve(document(), value()) ::
          {:ok, value()} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def resolve(document, value) do
    PdfValidator.resolve(document, value, operation: :read, module: __MODULE__)
  end

  @doc """
  Resolves an indirect stream and decodes its declared filters.

  Standalone calls run in a bounded operation worker. Nested calls share the
  owning operation's deadline, memory allowance, and active reader budget.
  """
  @spec decoded_stream(document(), value()) ::
          {:ok, binary()} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def decoded_stream(document, value) do
    NativeElixirPdfUtilities.Operation.run(__MODULE__, :read, fn ->
      PdfValidator.with_reader_budget(fn ->
        with {:ok, stream_context} <-
               PdfValidator.prepare_decoded_stream(document, value,
                 operation: :read,
                 module: __MODULE__
               ) do
          decode_stream(stream_context.stream, stream_context.filters, stream_context.ref)
        end
      end)
    end)
  end

  @doc false
  @spec decode_prepared_stream(PdfValidator.stream_context()) ::
          {:ok, binary()} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def decode_prepared_stream(stream_context) do
    PdfValidator.with_reader_budget(fn ->
      case stream_context do
        %{stream: stream, filters: filters, ref: ref}
        when is_binary(stream) and is_list(filters) and is_tuple(ref) ->
          decode_stream(stream, filters, ref)

        _ ->
          Diagnostics.error(
            :stream,
            :invalid_pdf_input,
            "prepared stream context is malformed",
            operation: :read,
            module: __MODULE__
          )
      end
    end)
  end

  @doc """
  Resolves a dictionary value, returning an error when it is not a dictionary.
  """
  @spec dictionary(document(), value()) ::
          {:ok, map()} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def dictionary(document, value) do
    PdfValidator.dictionary(document, value, operation: :read, module: __MODULE__)
  end

  @doc """
  Returns a dictionary key after resolving the dictionary itself.
  """
  @spec fetch(document(), value(), binary()) ::
          {:ok, value() | nil} | {:error, {error_reason(), Diagnostics.diagnostic()}}
  def fetch(document, dictionary, key) do
    PdfValidator.fetch(document, dictionary, key, operation: :read, module: __MODULE__)
  end

  defp final_xref_offset(pdf) do
    PdfValidator.charge_reader_budget(:max_work, byte_size(pdf))

    case Regex.scan(~r/startxref\s*(\d+)\s*%%EOF\s*\z/s, pdf) do
      [[_, offset_text]] ->
        offset = PdfValidator.reader_integer(offset_text)

        if offset < byte_size(pdf) do
          {:ok, offset}
        else
          error(:xref, :invalid_pdf_input, "final startxref offset is outside the PDF")
        end

      _ ->
        error(:xref, :invalid_pdf_input, "PDF is missing a valid final startxref section")
    end
  end

  defp parse_xref_chain(pdf, offset, seen, depth) do
    with :ok <-
           PdfValidator.validate_xref_revision(offset, seen, depth,
             operation: :read,
             module: __MODULE__
           ),
         {:ok, entries, trailer} <- parse_xref_revision(pdf, offset),
         {:ok, previous_entries, previous_trailer, revisions} <-
           previous_xref_revision(
             pdf,
             Map.get(trailer, "Prev"),
             Map.put(seen, offset, true),
             depth
           ) do
      {:ok, Map.merge(previous_entries, entries), Map.merge(previous_trailer, trailer), revisions}
    end
  end

  defp previous_xref_revision(pdf, offset, seen, depth) do
    case offset do
      nil ->
        {:ok, %{}, %{}, depth + 1}

      offset when is_integer(offset) and offset >= 0 ->
        parse_xref_chain(pdf, offset, seen, depth + 1)

      _ ->
        error(:xref, :invalid_pdf_input, "xref Prev offset is malformed")
    end
  end

  defp parse_xref_revision(pdf, offset) do
    if offset >= 0 and offset < byte_size(pdf) do
      tail = binary_part(pdf, offset, byte_size(pdf) - offset)

      cond do
        String.starts_with?(tail, "xref") ->
          parse_classic_xref(pdf, offset, tail)

        Regex.match?(~r/\A\d+\s+\d+\s+obj\b/, tail) ->
          parse_xref_stream(pdf, offset)

        true ->
          error(:xref, :invalid_pdf_input, "xref offset does not point to an xref section")
      end
    else
      error(:xref, :invalid_pdf_input, "xref offset is outside the PDF")
    end
  end

  defp parse_classic_xref(pdf, offset, tail) do
    tokens = tokenize_classic_xref_revision(tail)

    with [:xref | rest] <- tokens,
         {:ok, entries, trailer} <- parse_classic_sections(rest, %{}),
         {:ok, supplemental_entries, supplemental_trailer} <-
           supplemental_xref_stream(pdf, Map.get(trailer, "XRefStm"), offset, entries) do
      {:ok, Map.merge(entries, supplemental_entries), Map.merge(supplemental_trailer, trailer)}
    else
      {:error, _} = xref_error -> xref_error
      _ -> error(:xref, :invalid_pdf_input, "classic xref table is malformed")
    end
  end

  defp tokenize_classic_xref_revision(tail) do
    tail
    |> Tokenizer.new()
    |> take_classic_xref_tokens(:sections, [])
  end

  defp take_classic_xref_tokens(tokenizer, state, tokens) do
    with {token, %Tokenizer{} = tokenizer} <- Tokenizer.next(tokenizer) do
      case {state, token} do
        {_state, {:eof, nil}} ->
          Enum.reverse(tokens)

        {:sections, :trailer} ->
          take_classic_xref_tokens(tokenizer, :trailer_value, [:trailer | tokens])

        {:trailer_value, :dict_start} ->
          take_classic_xref_tokens(tokenizer, {:trailer_dictionary, 1}, [:dict_start | tokens])

        {:trailer_value, token} ->
          Enum.reverse([token | tokens])

        {{:trailer_dictionary, 1}, :dict_end} ->
          Enum.reverse([:dict_end | tokens])

        {{:trailer_dictionary, depth}, :dict_start} ->
          take_classic_xref_tokens(
            tokenizer,
            {:trailer_dictionary, depth + 1},
            [:dict_start | tokens]
          )

        {{:trailer_dictionary, depth}, :dict_end} ->
          take_classic_xref_tokens(
            tokenizer,
            {:trailer_dictionary, depth - 1},
            [:dict_end | tokens]
          )

        {state, token} ->
          take_classic_xref_tokens(tokenizer, state, [token | tokens])
      end
    else
      {:error, _} = error -> tokenizer_error(error, :xref)
    end
  end

  defp parse_classic_sections(tokens, entries) do
    case tokens do
      [:trailer | rest] ->
        with {:ok, trailer, _rest} <- parse_value(rest),
             true <- is_map(trailer) do
          {:ok, entries, trailer}
        else
          {:error, {_reason, _diagnostic}} = error -> error
          _ -> error(:trailer, :invalid_pdf_input, "trailer dictionary is malformed")
        end

      [{:int, first}, {:int, count} | rest]
      when first >= 0 and count >= 0 ->
        with :ok <-
               PdfValidator.validate_object_capacity(
                 map_size(entries) + count,
                 max(first + count, 1),
                 operation: :read,
                 module: __MODULE__
               ),
             {:ok, entries, rest} <- parse_classic_entries(rest, first, count, entries) do
          parse_classic_sections(rest, entries)
        end

      _ ->
        error(:xref, :invalid_pdf_input, "classic xref subsection is malformed")
    end
  end

  defp parse_classic_entries(tokens, object, remaining, entries) do
    case remaining do
      0 ->
        {:ok, entries, tokens}

      _ ->
        case tokens do
          [{:int, offset}, {:int, generation}, {:op, marker} | rest]
          when offset >= 0 and generation in 0..65_535 and marker in ["n", "f"] ->
            if Map.has_key?(entries, object) do
              error(:xref, :invalid_pdf_input, "classic xref subsections overlap")
            else
              entry =
                if marker == "n",
                  do: {:uncompressed, offset, generation},
                  else: {:free, offset, generation}

              parse_classic_entries(
                rest,
                object + 1,
                remaining - 1,
                Map.put(entries, object, entry)
              )
            end

          _ ->
            error(:xref, :invalid_pdf_input, "classic xref entry is malformed")
        end
    end
  end

  defp supplemental_xref_stream(pdf, stream_offset, classic_offset, classic_entries) do
    case stream_offset do
      nil ->
        {:ok, %{}, %{}}

      stream_offset
      when is_integer(stream_offset) and stream_offset >= 0 and stream_offset != classic_offset ->
        parse_xref_stream(pdf, stream_offset, classic_entries)

      _ ->
        error(:xref, :invalid_pdf_input, "trailer XRefStm offset is malformed")
    end
  end

  defp parse_xref_stream(pdf, offset, bootstrap_entries \\ %{}) do
    with {:ok, ref, object} <- parse_indirect_object_at(pdf, offset, byte_size(pdf), nil),
         true <- is_map(object.value) and name?(Map.get(object.value, "Type"), "XRef") do
      case Map.get(object, :pending_stream) do
        nil ->
          decode_xref_stream_object(object, ref)

        source ->
          decode_xref_stream_with_indirect_length(
            pdf,
            object,
            ref,
            source,
            bootstrap_entries
          )
      end
    else
      false -> error(:xref, :invalid_pdf_input, "xref stream object is malformed")
      {:error, _} = xref_error -> xref_error
    end
  end

  defp decode_xref_stream_object(object, ref, supporting_objects \\ %{}) do
    objects = Map.put(supporting_objects, ref, object)

    with {:ok, stream_context} <-
           PdfValidator.prepare_decoded_stream(%{objects: objects}, {:ref, ref},
             operation: :read,
             module: __MODULE__
           ),
         {:ok, decoded} <- decode_stream(object.stream, stream_context.filters, ref),
         {:ok, entries} <- xref_stream_entries(decoded, object.value) do
      {:ok, entries, object.value}
    else
      {:error, _} = xref_error -> xref_error
    end
  end

  defp decode_xref_stream_with_indirect_length(pdf, object, ref, source, bootstrap_entries) do
    case xref_length_candidates(pdf, source.length_ref) do
      {:ok, candidates} ->
        decoded_candidates =
          Enum.reduce(candidates, [], fn candidate, decoded_candidates ->
            objects = %{ref => object, source.length_ref => candidate}
            pending = Map.delete(object, :pending_stream)

            case materialize_indirect_stream(pdf, objects, ref, pending, source) do
              {:ok, materialized} ->
                case decode_xref_stream_object(materialized, ref, objects) do
                  {:ok, entries, _trailer} = decoded ->
                    [{decoded, entries, candidate.offset} | decoded_candidates]

                  {:error, {:resource_limit_exceeded, _}} = error ->
                    PdfValidator.abort_reader_budget(error)

                  {:error, _} ->
                    decoded_candidates
                end

              {:error, _} ->
                decoded_candidates
            end
          end)

        confirmed =
          Enum.find(decoded_candidates, fn {_decoded, entries, candidate_offset} ->
            confirms_xref_length_candidate?(
              pdf,
              entries,
              bootstrap_entries,
              source.length_ref,
              candidate_offset
            )
          end)

        case {confirmed, decoded_candidates} do
          {{decoded, _entries, _offset}, _candidates} ->
            decoded

          {nil, [{decoded, _entries, _offset}]} ->
            decoded

          _ ->
            error(
              :xref,
              :invalid_pdf_input,
              "xref stream Length reference cannot be resolved safely",
              object: ref
            )
        end

      {:error, _} = candidate_error ->
        candidate_error
    end
  end

  defp xref_length_candidates(pdf, {object, generation}) do
    PdfValidator.charge_reader_budget(:max_work, byte_size(pdf))
    whitespace = "[\\x00\\t\\n\\f\\r ]"

    {:ok, pattern} =
      Regex.compile(
        "(?:\\A|#{whitespace})(#{object}#{whitespace}+#{generation}#{whitespace}+obj\\b)"
      )

    with {:ok, offsets} <- xref_candidate_offsets(pdf, pattern, 0, [], 0) do
      candidates =
        Enum.reduce(offsets, [], fn offset, candidates ->
          case candidate_object_limit(pdf, offset) do
            {:ok, limit} ->
              case parse_indirect_object_at(pdf, offset, limit, {object, generation}) do
                {:ok, {^object, ^generation}, %{value: value, stream: nil} = candidate}
                when is_integer(value) and value >= 0 ->
                  [candidate | candidates]

                {:error, {:resource_limit_exceeded, _}} = error ->
                  PdfValidator.abort_reader_budget(error)

                _ ->
                  candidates
              end

            :error ->
              candidates
          end
        end)

      {:ok, Enum.reverse(candidates)}
    end
  end

  # Stop searching before constructing an unbounded list of candidate offsets.
  defp xref_candidate_offsets(pdf, pattern, position, offsets, count) do
    case Regex.run(pattern, pdf, offset: position, return: :index, capture: :all_but_first) do
      [{offset, length}] ->
        with :ok <- PdfValidator.validate_reader_size(count + 1, :max_entries) do
          xref_candidate_offsets(pdf, pattern, offset + length, [offset | offsets], count + 1)
        end

      nil ->
        {:ok, Enum.reverse(offsets)}
    end
  end

  defp candidate_object_limit(pdf, offset) do
    PdfValidator.charge_reader_budget(:max_work, byte_size(pdf) - offset)
    tail = binary_part(pdf, offset, byte_size(pdf) - offset)

    case Regex.run(~r/\bendobj\b/, tail, return: :index) do
      [{end_offset, end_length}] -> {:ok, offset + end_offset + end_length}
      _ -> :error
    end
  end

  defp confirms_xref_length_candidate?(
         pdf,
         entries,
         bootstrap_entries,
         {object, generation},
         candidate_offset
       ) do
    expected_entries = [Map.get(entries, object), Map.get(bootstrap_entries, object)]

    Enum.any?(expected_entries, fn entry ->
      case entry do
        {:uncompressed, xref_offset, ^generation} ->
          xref_offset <= candidate_offset and
            pdf_whitespace_between?(pdf, xref_offset, candidate_offset)

        _ ->
          false
      end
    end)
  end

  defp pdf_whitespace_between?(pdf, first, last) do
    pdf
    |> binary_part(first, last - first)
    |> String.match?(~r/\A[\x00\t\n\f\r ]*\z/)
  end

  defp xref_stream_entries(data, dictionary) do
    size = Map.get(dictionary, "Size")
    widths = Map.get(dictionary, "W")
    index = Map.get(dictionary, "Index", if(is_integer(size), do: [0, size], else: nil))

    with :ok <-
           PdfValidator.validate_object_capacity(0, size, operation: :read, module: __MODULE__),
         [type_width, field_width, generation_width] <- widths,
         true <-
           Enum.all?(
             [type_width, field_width, generation_width],
             &(is_integer(&1) and &1 >= 0)
           ),
         :ok <- PdfValidator.validate_reader_size(Enum.max(widths), :max_numeric_token_bytes),
         row_width when row_width > 0 <- type_width + field_width + generation_width,
         {:ok, object_numbers} <- xref_index_objects(index, size),
         true <- byte_size(data) == length(object_numbers) * row_width do
      object_numbers
      |> Enum.with_index()
      |> Enum.reduce_while({:ok, %{}}, fn {object, row}, {:ok, entries} ->
        record = binary_part(data, row * row_width, row_width)

        case xref_stream_entry(record, type_width, field_width, generation_width) do
          {:ok, {:free, 0, 0}} when object == 0 and generation_width == 1 ->
            # qpdf uses a one-byte generation field when every live generation fits.
            {:cont, {:ok, Map.put(entries, 0, {:free, 0, 65_535})}}

          {:ok, entry} ->
            {:cont, {:ok, Map.put(entries, object, entry)}}

          {:error, _} = entry_error ->
            {:halt, entry_error}
        end
      end)
    else
      {:error, _} = error -> error
      false -> error(:xref, :invalid_pdf_input, "xref stream dimensions are malformed")
      _ -> error(:xref, :invalid_pdf_input, "xref stream dictionary is malformed")
    end
  end

  defp xref_index_objects(index, size) do
    case index do
      index when is_list(index) and rem(length(index), 2) == 0 ->
        index
        |> Enum.chunk_every(2)
        |> Enum.reduce_while({:ok, [], MapSet.new()}, fn pair, {:ok, objects, seen} ->
          case pair do
            [first, count]
            when is_integer(first) and first >= 0 and is_integer(count) and count >= 0 and
                   first + count <= size ->
              with :ok <-
                     PdfValidator.validate_object_capacity(MapSet.size(seen) + count, size,
                       operation: :read,
                       module: __MODULE__
                     ) do
                PdfValidator.charge_reader_budget(:max_entries, count)
                range = if count == 0, do: [], else: Enum.to_list(first..(first + count - 1))

                if Enum.any?(range, &MapSet.member?(seen, &1)) do
                  {:halt, error(:xref, :invalid_pdf_input, "xref stream Index ranges overlap")}
                else
                  {:cont,
                   {:ok, Enum.reverse(range, objects),
                    Enum.reduce(range, seen, &MapSet.put(&2, &1))}}
                end
              else
                {:error, _} = capacity_error -> {:halt, capacity_error}
              end

            _ ->
              {:halt, error(:xref, :invalid_pdf_input, "xref stream Index is malformed")}
          end
        end)
        |> case do
          {:ok, objects, _seen} -> {:ok, Enum.reverse(objects)}
          {:error, _} = index_error -> index_error
        end

      _ ->
        error(:xref, :invalid_pdf_input, "xref stream Index is malformed")
    end
  end

  defp xref_stream_entry(record, type_width, field_width, generation_width) do
    <<type_bytes::binary-size(^type_width), field_bytes::binary-size(^field_width),
      generation_bytes::binary-size(^generation_width)>> = record

    type = if type_width == 0, do: 1, else: :binary.decode_unsigned(type_bytes)
    field = if field_width == 0, do: 0, else: :binary.decode_unsigned(field_bytes)
    generation = if generation_width == 0, do: 0, else: :binary.decode_unsigned(generation_bytes)

    case type do
      0 when generation <= 65_535 ->
        {:ok, {:free, field, generation}}

      1 when generation <= 65_535 ->
        {:ok, {:uncompressed, field, generation}}

      type when type in [0, 1] ->
        error(:xref, :invalid_pdf_input, "xref stream generation is malformed")

      2 ->
        {:ok, {:compressed, field, generation}}

      _ ->
        # ISO 32000-1, 7.5.8.3: unknown types resolve to null. Keep the entry
        # through revision merging so it shadows older definitions.
        {:ok, :unavailable}
    end
  end

  defp parse_optional_stream(tokens) do
    case tokens do
      [:stream, {:stream_data, stream}, :endstream | rest] -> {:ok, stream, rest}
      [:stream | _] -> :error
      rest -> {:ok, nil, rest}
    end
  end

  defp parse_value(tokens) do
    parse_value(tokens, 0)
  end

  defp parse_value(tokens, depth) do
    PdfValidator.charge_reader_budget(:max_entries, 1)

    case tokens do
      [{:int, first}, {:int, second}, :R | rest] ->
        {:ok, {:ref, {first, second}}, rest}

      [{:int, value} | rest] ->
        {:ok, value, rest}

      [{:real, value} | rest] ->
        {:ok, value, rest}

      [{:name, name} | rest] ->
        {:ok, {:name, name}, rest}

      [{:string, value} | rest] ->
        {:ok, {:string, value}, rest}

      [{:hex_string, value} | rest] ->
        {:ok, {:hex, value}, rest}

      [true | rest] ->
        {:ok, true, rest}

      [false | rest] ->
        {:ok, false, rest}

      [:null | rest] ->
        {:ok, nil, rest}

      [:lbracket | rest] ->
        with :ok <-
               PdfValidator.validate_value_depth(depth + 1,
                 operation: :read,
                 module: __MODULE__
               ) do
          parse_array(rest, [], depth + 1, 0, Limits.effective())
        end

      [:dict_start | rest] ->
        with :ok <-
               PdfValidator.validate_value_depth(depth + 1,
                 operation: :read,
                 module: __MODULE__
               ) do
          parse_dictionary(rest, %{}, depth + 1, 0, Limits.effective())
        end

      _ ->
        :error
    end
  end

  defp parse_array(tokens, values, depth, count, limits) do
    case tokens do
      [:rbracket | rest] ->
        {:ok, Enum.reverse(values), rest}

      _ ->
        with :ok <-
               PdfValidator.validate_container_entries(
                 count + 1,
                 [operation: :read, module: __MODULE__],
                 limits
               ),
             {:ok, value, rest} <- parse_value(tokens, depth) do
          parse_array(rest, [value | values], depth, count + 1, limits)
        end
    end
  end

  defp parse_dictionary(tokens, dictionary, depth, count, limits) do
    case tokens do
      [:dict_end | rest] ->
        {:ok, dictionary, rest}

      [{:name, key} | rest] ->
        with :ok <-
               PdfValidator.validate_container_entries(
                 count + 1,
                 [operation: :read, module: __MODULE__],
                 limits
               ),
             {:ok, value, rest} <- parse_value(rest, depth) do
          parse_dictionary(rest, Map.put(dictionary, key, value), depth, count + 1, limits)
        end

      _ ->
        :error
    end
  end

  defp load_payload(pdf, probe, password) do
    if probe.encrypted? do
      load_encrypted_objects(pdf, probe.xref, probe.trailer, password)
    else
      case password do
        {:authenticated, security} when not is_nil(security) ->
          error(:encryption, :invalid_pdf_input, "signed revision has different protection")

        _ ->
          with {:ok, objects} <- load_objects(pdf, probe.xref), do: {:ok, objects, nil}
      end
    end
  end

  defp load_encrypted_objects(pdf, xref, trailer, password) do
    object_stream? = &match?(%{value: %{"Type" => {:name, "ObjStm"}}}, &1)

    with {:ok, objects} <- load_uncompressed_objects(pdf, uncompressed_entries(xref), %{}),
         {:ok, security} <- authenticate(trailer, objects, password),
         {:ok, objects} <- materialize_indirect_streams(pdf, objects, object_stream?),
         {:ok, objects, security} <- EncryptedObjects.decrypt(objects, security, object_stream?),
         {:ok, objects} <- load_compressed_objects(xref, objects),
         {:ok, objects} <- materialize_indirect_streams(pdf, objects, fn _ -> true end),
         security = document_metadata_protection(security, trailer, objects),
         {:ok, security} <-
           ProtectionValidator.prepare_stream_types(%{objects: objects}, security) do
      EncryptedObjects.decrypt(objects, security, fn object ->
        not is_nil(object.offset) and not object_stream?.(object)
      end)
    end
  end

  defp document_metadata_protection(security, trailer, objects) do
    {:ref, root} = trailer["Root"]

    case Map.get(objects, root) do
      %{value: %{"Metadata" => metadata}} ->
        EncryptedObjects.with_metadata_ref(security, metadata)

      _ ->
        EncryptedObjects.with_metadata_ref(security, nil)
    end
  end

  defp authenticate(trailer, objects, authentication) do
    case authentication do
      {:authenticated, security} -> ProtectionValidator.resume(trailer, objects, security)
      password -> ProtectionValidator.authenticate(trailer, objects, password)
    end
  end

  defp uncompressed_entries(xref) do
    xref
    |> Enum.flat_map(fn
      {object, {:uncompressed, offset, generation}} -> [{offset, object, generation}]
      _ -> []
    end)
    |> Enum.sort()
  end

  defp load_objects(pdf, xref) do
    with {:ok, objects} <- load_uncompressed_objects(pdf, uncompressed_entries(xref), %{}),
         {:ok, objects} <-
           materialize_indirect_streams(pdf, objects, fn parsed ->
             name?(Map.get(parsed.value, "Type"), "ObjStm")
           end),
         {:ok, objects} <- load_compressed_objects(xref, objects),
         {:ok, objects} <-
           materialize_indirect_streams(pdf, objects, fn _parsed -> true end) do
      {:ok, objects}
    end
  end

  defp load_uncompressed_objects(pdf, pending, objects) do
    case pending do
      [] ->
        {:ok, objects}

      [{offset, object, generation} | rest] ->
        limit =
          case rest do
            [{next_offset, _next_object, _next_generation} | _] -> next_offset
            [] -> byte_size(pdf)
          end

        with {:ok, {^object, ^generation}, parsed} <-
               parse_indirect_object_at(pdf, offset, limit, {object, generation}) do
          load_uncompressed_objects(pdf, rest, Map.put(objects, {object, generation}, parsed))
        else
          {:ok, actual_ref, _parsed} ->
            error(
              :xref,
              :invalid_pdf_input,
              "xref entry points to object #{elem(actual_ref, 0)} #{elem(actual_ref, 1)} instead of #{object} #{generation}"
            )

          {:error, {reason, diagnostic}} ->
            {:error,
             {reason, Map.update!(diagnostic, :message, &"#{&1}; object #{object} #{generation}")}}
        end
    end
  end

  defp parse_indirect_object_at(pdf, offset, limit, _expected_ref) do
    if offset >= 0 and limit > offset and limit <= byte_size(pdf) do
      slice = binary_part(pdf, offset, limit - offset)
      header = Regex.run(~r/\A[\x00\t\n\f\r ]*(\d+)\s+(\d+)\s+obj\b/, slice)

      case header do
        [_, object_text, generation_text] ->
          object = PdfValidator.reader_integer(object_text)
          generation = PdfValidator.reader_integer(generation_text)
          ref = {object, generation}

          case indirect_stream_source(slice, offset, limit) do
            {:error, _} = error ->
              error

            {:ok, prefix, source} ->
              with true <- generation in 0..65_535,
                   [{:int, ^object}, {:int, ^generation}, :obj | body] <- prefix,
                   {:ok, value, [:stream]} <- parse_value(body),
                   true <- is_map(value),
                   true <- Map.get(value, "Length") == {:ref, source.length_ref} do
                {:ok, ref,
                 %{
                   value: value,
                   stream: nil,
                   offset: offset,
                   tokens: body,
                   pending_stream: source
                 }}
              else
                {:error, {_reason, _diagnostic}} = error -> error
                _ -> error(:object, :invalid_pdf_input, "indirect object boundary is malformed")
              end

            {:tokens, tokens} ->
              with [{:int, ^object}, {:int, ^generation}, :obj | body] <- tokens,
                   true <- generation in 0..65_535,
                   {:ok, value, value_rest} <- parse_value(body),
                   {:ok, stream, []} <- parse_optional_stream(value_rest) do
                {:ok, ref, %{value: value, stream: stream, offset: offset, tokens: body}}
              else
                {:error, {_reason, _diagnostic}} = error -> error
                _ -> error(:object, :invalid_pdf_input, "indirect object boundary is malformed")
              end
          end

        _ ->
          error(:object, :invalid_pdf_input, "xref offset does not point to an indirect object")
      end
    else
      error(:xref, :invalid_pdf_input, "indirect object offset is outside the PDF")
    end
  end

  defp take_indirect_object_tokens(tokenizer, tokens) do
    case Tokenizer.next(tokenizer) do
      {:error, _} = error -> tokenizer_error(error, :object)
      {:endobj, _tokenizer} -> {:ok, Enum.reverse(tokens)}
      {{:eof, nil}, _tokenizer} -> :error
      {token, tokenizer} -> take_indirect_object_tokens(tokenizer, [token | tokens])
    end
  end

  defp indirect_stream_source(slice, offset, limit) do
    slice
    |> Tokenizer.new()
    |> find_indirect_stream([], offset, limit)
  end

  defp find_indirect_stream(tokenizer, tokens, offset, limit) do
    with {token, %Tokenizer{} = tokenizer} <- Tokenizer.next(tokenizer) do
      case token do
        :stream ->
          case Tokenizer.pending_stream_length(tokenizer) do
            {:indirect, length_ref} ->
              {{_stream_data, span}, _tokenizer} = Tokenizer.next_with_span(tokenizer)

              {:ok, Enum.reverse([:stream | tokens]),
               %{from: offset + span.from, limit: limit, length_ref: length_ref}}

            _ ->
              case take_indirect_object_tokens(tokenizer, [:stream | tokens]) do
                {:ok, tokens} ->
                  {:tokens, tokens}

                {:error, _} = error ->
                  error

                :error ->
                  error(:object, :invalid_pdf_input, "indirect object boundary is malformed")
              end
          end

        :endobj ->
          {:tokens, Enum.reverse(tokens)}

        {:eof, nil} ->
          error(:object, :invalid_pdf_input, "indirect object boundary is malformed")

        _ ->
          find_indirect_stream(tokenizer, [token | tokens], offset, limit)
      end
    else
      {:error, _} = error -> tokenizer_error(error, :object)
    end
  end

  defp materialize_indirect_streams(pdf, objects, selected?) do
    PdfValidator.with_reference_resolution([operation: :read, module: __MODULE__], fn opts ->
      Enum.reduce_while(objects, {:ok, %{}}, fn {ref, parsed}, {:ok, resolved} ->
        case Map.pop(parsed, :pending_stream) do
          {nil, parsed} ->
            {:cont, {:ok, Map.put(resolved, ref, parsed)}}

          {source, parsed} ->
            case selected?.(parsed) do
              true ->
                case materialize_indirect_stream(pdf, objects, ref, parsed, source, opts) do
                  {:ok, parsed} -> {:cont, {:ok, Map.put(resolved, ref, parsed)}}
                  {:error, _} = stream_error -> {:halt, stream_error}
                end

              false ->
                parsed = Map.put(parsed, :pending_stream, source)
                {:cont, {:ok, Map.put(resolved, ref, parsed)}}
            end
        end
      end)
    end)
  end

  defp materialize_indirect_stream(
         pdf,
         objects,
         ref,
         parsed,
         source,
         opts \\ [operation: :read, module: __MODULE__]
       ) do
    result =
      PdfValidator.resolve(%{objects: objects}, {:ref, source.length_ref}, opts)

    case result do
      {:ok, length} when is_integer(length) and length >= 0 ->
        with true <- source.from + length <= source.limit,
             data <- binary_part(pdf, source.from, length),
             tail_length = source.limit - source.from - length,
             tail <- binary_part(pdf, source.from + length, tail_length),
             tokenizer = Tokenizer.new(tail),
             {:endstream, tokenizer} <- Tokenizer.next(tokenizer),
             {:endobj, _tokenizer} <- Tokenizer.next(tokenizer) do
          {:ok,
           %{
             parsed
             | stream: data,
               tokens: parsed.tokens ++ [{:stream_data, data}, :endstream]
           }}
        else
          {:error, _} = error ->
            tokenizer_error(error, :object)

          _ ->
            error(
              :object,
              :invalid_pdf_input,
              "indirect stream boundary does not match its Length",
              object: ref
            )
        end

      {:error, {:resource_limit_exceeded, _}} = error ->
        error

      _ ->
        error(
          :object,
          :invalid_pdf_input,
          "indirect stream Length does not resolve to a non-negative integer",
          object: ref
        )
    end
  end

  defp load_compressed_objects(xref, objects) do
    xref
    |> Enum.flat_map(fn
      {object, {:compressed, object_stream, index}} -> [{object, object_stream, index}]
      _ -> []
    end)
    |> Enum.group_by(fn {_object, object_stream, _index} -> object_stream end)
    |> Enum.reduce_while({:ok, objects}, fn {object_stream, requested}, {:ok, objects} ->
      with {:ok, stream_ref} <- object_stream_ref(xref, object_stream),
           %{value: dictionary, stream: stream} <- Map.get(objects, stream_ref),
           true <-
             is_map(dictionary) and is_binary(stream) and
               name?(Map.get(dictionary, "Type"), "ObjStm"),
           {:ok, stream_context} <-
             PdfValidator.prepare_decoded_stream(%{objects: objects}, {:ref, stream_ref},
               operation: :read,
               module: __MODULE__
             ),
           {:ok, decoded} <- decode_stream(stream, stream_context.filters, stream_ref),
           {:ok, contained} <- parse_object_stream(decoded, dictionary, stream_ref),
           {:ok, objects} <- add_compressed_objects(requested, contained, objects, stream_ref) do
        {:cont, {:ok, objects}}
      else
        {:error, _} = stream_error ->
          {:halt, stream_error}

        _ ->
          {:halt,
           error(:object_stream, :invalid_pdf_input, "object stream is malformed",
             object: {object_stream, 0}
           )}
      end
    end)
  end

  defp object_stream_ref(xref, object_stream) do
    case Map.get(xref, object_stream) do
      {:uncompressed, _offset, generation} -> {:ok, {object_stream, generation}}
      _ -> error(:object_stream, :invalid_pdf_input, "object stream has no direct xref entry")
    end
  end

  defp parse_object_stream(data, dictionary, ref) do
    with {:ok, %{count: count, first: first}} <-
           PdfValidator.validate_object_stream_header(dictionary, byte_size(data), ref,
             operation: :read,
             module: __MODULE__
           ),
         :ok <- PdfValidator.charge_reader_budget(:max_work, first),
         header <- binary_part(data, 0, first),
         tokens when is_list(tokens) <- Tokenizer.new(header) |> Tokenizer.tokenize_all(),
         true <- length(tokens) == count * 2,
         true <- Enum.all?(tokens, &match?({:int, number} when number >= 0, &1)) do
      pairs = tokens |> Enum.map(fn {:int, value} -> value end) |> Enum.chunk_every(2)

      pairs
      |> Enum.reverse()
      |> Enum.reduce_while(
        {:ok, %{}, MapSet.new(), count - 1, byte_size(data) - first},
        fn [object, relative_offset], {:ok, acc, seen, index, next_offset} ->
          length = next_offset - relative_offset

          if length >= 0 and first + relative_offset + length <= byte_size(data) do
            slice = binary_part(data, first + relative_offset, length)

            with tokens when is_list(tokens) <- Tokenizer.new(slice) |> Tokenizer.tokenize_all() do
              case parse_value(tokens) do
                {:ok, value, []} when object > 0 ->
                  case MapSet.member?(seen, object) do
                    false ->
                      parsed = %{value: value, stream: nil, offset: nil, tokens: tokens}

                      {:cont,
                       {:ok, Map.put(acc, index, {object, parsed}), MapSet.put(seen, object),
                        index - 1, relative_offset}}

                    true ->
                      {:halt,
                       error(:object_stream, :invalid_pdf_input, "compressed object is malformed",
                         object: ref
                       )}
                  end

                {:error, {_reason, _diagnostic}} = error ->
                  {:halt, error}

                _ ->
                  {:halt,
                   error(:object_stream, :invalid_pdf_input, "compressed object is malformed",
                     object: ref
                   )}
              end
            else
              {:error, _} = error -> {:halt, tokenizer_error(error, :object_stream)}
            end
          else
            {:halt,
             error(:object_stream, :invalid_pdf_input, "compressed object offset is invalid",
               object: ref
             )}
          end
        end
      )
      |> case do
        {:ok, contained, _seen, _index, _next_offset} -> {:ok, contained}
        {:error, _} = object_stream_error -> object_stream_error
      end
    else
      {:error, _} = validation_error ->
        validation_error

      _ ->
        error(:object_stream, :invalid_pdf_input, "object stream header is invalid", object: ref)
    end
  end

  defp add_compressed_objects(requested, contained, objects, stream_ref) do
    Enum.reduce_while(requested, {:ok, objects}, fn {object, _object_stream, index},
                                                    {:ok, objects} ->
      case Map.fetch(contained, index) do
        {:ok, {^object, parsed}} ->
          {:cont, {:ok, Map.put(objects, {object, 0}, parsed)}}

        _ ->
          {:halt,
           error(
             :object_stream,
             :invalid_pdf_input,
             "compressed xref entry does not match object stream index #{index}",
             object: stream_ref
           )}
      end
    end)
  end

  defp decode_stream(stream, filters, ref) do
    if filters == [] do
      PdfValidator.charge_reader_budget(:max_decoded_bytes, byte_size(stream))
    end

    with {:ok, decoded} <-
           Enum.reduce_while(filters, {:ok, stream}, &decode_filter(&1, &2, ref)),
         :ok <-
           PdfValidator.validate_decoded_stream_size(byte_size(stream), byte_size(decoded)) do
      {:ok, decoded}
    else
      {:error, _} = error -> error
    end
  end

  defp decode_filter(%{name: filter, parameters: parameters}, {:ok, data}, ref) do
    PdfValidator.charge_reader_budget(:max_work, byte_size(data))

    result =
      case filter do
        "FlateDecode" ->
          inflate(data, ref)

        "ASCIIHexDecode" ->
          ascii_hex(data, ref)

        "ASCII85Decode" ->
          ascii85(data, ref)

        "RunLengthDecode" ->
          run_length(data, ref)

        "LZWDecode" ->
          lzw(data, parameters, ref)
      end

    with {:ok, data} <- result,
         :ok <- PdfValidator.charge_reader_budget(:max_decoded_bytes, byte_size(data)),
         :ok <-
           if(filter == "FlateDecode",
             do: :ok,
             else: PdfValidator.charge_reader_budget(:max_work, byte_size(data))
           ),
         {:ok, data} <- apply_predictor(data, parameters, ref) do
      {:cont, {:ok, data}}
    else
      {:error, _} = error -> {:halt, error}
    end
  end

  defp inflate(data, ref) do
    limit = PdfValidator.reader_decode_limit(byte_size(data))

    case FlateValidator.inflate(data, 15, fn _status, size, bytes ->
           with :ok <- PdfValidator.validate_decoding_progress(size, limit, ref),
                do: PdfValidator.charge_stream_work(bytes, ref)
         end) do
      :invalid_data ->
        error(:filter, :invalid_pdf_input, "FlateDecode data is invalid", object: ref)

      result ->
        result
    end
  end

  defp ascii_hex(data, ref) do
    decode_ascii_hex(data, nil, [], 0, ref)
  end

  defp decode_ascii_hex(bytes, high, acc, size, ref) do
    case bytes do
      <<byte, rest::binary>> when byte in [0, 9, 10, 12, 13, 32] ->
        decode_ascii_hex(rest, high, acc, size, ref)

      <<?>, _rest::binary>> ->
        with :ok <- PdfValidator.validate_reader_decoded_size(size + if(high, do: 1, else: 0)) do
          acc = if high, do: [<<high * 16>> | acc], else: acc
          {:ok, acc |> Enum.reverse() |> IO.iodata_to_binary()}
        end

      <<byte, rest::binary>> ->
        cond do
          not hex_digit?(byte) ->
            error(:filter, :invalid_pdf_input, "ASCIIHexDecode data contains a non-hex digit",
              object: ref
            )

          is_nil(high) ->
            decode_ascii_hex(rest, hex_value(byte), acc, size, ref)

          true ->
            with :ok <- PdfValidator.validate_reader_decoded_size(size + 1) do
              decode_ascii_hex(rest, nil, [<<high * 16 + hex_value(byte)>> | acc], size + 1, ref)
            end
        end

      <<>> ->
        error(:filter, :invalid_pdf_input, "ASCIIHexDecode data is missing its terminator",
          object: ref
        )
    end
  end

  defp ascii85(data, ref) do
    case data do
      <<byte, rest::binary>> when byte in [0, 9, 10, 12, 13, 32] -> ascii85(rest, ref)
      <<"<~", rest::binary>> -> decode_ascii85(rest, [], [], ref, 0)
      _ -> decode_ascii85(data, [], [], ref, 0)
    end
  end

  defp decode_ascii85(bytes, group, acc, ref, size) do
    case bytes do
      <<byte, rest::binary>> when byte in [0, 9, 10, 12, 13, 32] ->
        decode_ascii85(rest, group, acc, ref, size)

      <<"~>", _rest::binary>> ->
        case group do
          [] ->
            {:ok, acc |> Enum.reverse() |> IO.iodata_to_binary()}

          [_byte] ->
            error(:filter, :invalid_pdf_input, "ASCII85Decode final group is too short",
              object: ref
            )

          group ->
            group = Enum.reverse(group)
            padded = group ++ List.duplicate(?u, 5 - length(group))

            with :ok <- PdfValidator.validate_reader_decoded_size(size + length(group) - 1),
                 {:ok, decoded} <- decode_ascii85_group(padded, ref) do
              {:ok,
               [binary_part(decoded, 0, length(group) - 1) | acc]
               |> Enum.reverse()
               |> IO.iodata_to_binary()}
            end
        end

      <<?z, rest::binary>> ->
        case group do
          [] ->
            with :ok <- PdfValidator.validate_reader_decoded_size(size + 4) do
              decode_ascii85(rest, [], [<<0, 0, 0, 0>> | acc], ref, size + 4)
            end

          _group ->
            error(:filter, :invalid_pdf_input, "ASCII85Decode z appears inside a group",
              object: ref
            )
        end

      <<byte, rest::binary>> ->
        case byte in 33..117 do
          true ->
            group = [byte | group]

            case length(group) == 5 do
              true ->
                with :ok <- PdfValidator.validate_reader_decoded_size(size + 4),
                     {:ok, decoded} <- decode_ascii85_group(Enum.reverse(group), ref) do
                  decode_ascii85(rest, [], [decoded | acc], ref, size + 4)
                end

              false ->
                decode_ascii85(rest, group, acc, ref, size)
            end

          false ->
            error(:filter, :invalid_pdf_input, "ASCII85Decode byte is out of range", object: ref)
        end

      <<>> ->
        error(:filter, :invalid_pdf_input, "ASCII85Decode data is missing its terminator",
          object: ref
        )
    end
  end

  defp decode_ascii85_group(group, ref) do
    value = Enum.reduce(group, 0, fn byte, value -> value * 85 + byte - 33 end)

    case value <= 0xFFFFFFFF do
      true ->
        {:ok, <<value::unsigned-big-integer-size(32)>>}

      false ->
        error(
          :filter,
          :invalid_pdf_input,
          "ASCII85Decode group exceeds the 32-bit range",
          object: ref
        )
    end
  end

  defp run_length(data, ref) do
    limit = PdfValidator.reader_decode_limit(byte_size(data))

    decode_run_length(data, 0, limit, [], ref)
  end

  defp decode_run_length(bytes, decoded_size, limit, acc, ref) do
    case bytes do
      <<128, _rest::binary>> ->
        {:ok, acc |> Enum.reverse() |> IO.iodata_to_binary()}

      <<>> ->
        error(:filter, :invalid_pdf_input, "RunLengthDecode data has no end marker", object: ref)

      <<length, rest::binary>> when length <= 127 ->
        count = length + 1

        if byte_size(rest) >= count do
          <<literal::binary-size(^count), rest::binary>> = rest
          decoded_size = decoded_size + count

          with :ok <- PdfValidator.validate_decoding_progress(decoded_size, limit, ref) do
            decode_run_length(rest, decoded_size, limit, [literal | acc], ref)
          end
        else
          error(:filter, :invalid_pdf_input, "RunLengthDecode literal run is truncated",
            object: ref
          )
        end

      <<length, byte, rest::binary>> ->
        count = 257 - length
        decoded_size = decoded_size + count

        with :ok <- PdfValidator.validate_decoding_progress(decoded_size, limit, ref) do
          decode_run_length(
            rest,
            decoded_size,
            limit,
            [:binary.copy(<<byte>>, count) | acc],
            ref
          )
        end

      _ ->
        error(:filter, :invalid_pdf_input, "RunLengthDecode repeat run is truncated", object: ref)
    end
  end

  defp lzw(data, parameters, ref) do
    decode_lzw(data, parameters["EarlyChange"], ref)
  end

  defp decode_lzw(data, early_change, ref) do
    dictionary = @lzw_initial_dictionary

    limit = PdfValidator.reader_decode_limit(byte_size(data))

    decode_lzw_bits(data, 0, 9, dictionary, 258, nil, early_change, 0, limit, [], ref)
  end

  defp decode_lzw_bits(
         data,
         bit_offset,
         width,
         dictionary,
         next_code,
         previous,
         early_change,
         decoded_size,
         limit,
         acc,
         ref
       ) do
    if bit_offset + width > bit_size(data) do
      error(:filter, :invalid_pdf_input, "LZWDecode data ends before its end code", object: ref)
    else
      <<_::bitstring-size(^bit_offset), code::unsigned-big-integer-size(^width), _::bitstring>> =
        data

      PdfValidator.charge_stream_work(1, ref)

      case code do
        256 ->
          decode_lzw_bits(
            data,
            bit_offset + width,
            9,
            @lzw_initial_dictionary,
            258,
            nil,
            early_change,
            decoded_size,
            limit,
            acc,
            ref
          )

        257 ->
          {:ok, acc |> Enum.reverse() |> IO.iodata_to_binary()}

        _ ->
          value =
            case Map.fetch(dictionary, code) do
              {:ok, value} ->
                value

              :error when is_binary(previous) and code == next_code ->
                previous <> binary_part(previous, 0, 1)

              :error ->
                nil
            end

          if is_binary(value) do
            decoded_size = decoded_size + byte_size(value)

            with :ok <- PdfValidator.validate_decoding_progress(decoded_size, limit, ref) do
              {dictionary, next_code} =
                if previous && next_code < 4096 do
                  {Map.put(dictionary, next_code, previous <> binary_part(value, 0, 1)),
                   next_code + 1}
                else
                  {dictionary, next_code}
                end

              next_width =
                if width < 12 and next_code + early_change == 1 <<< width,
                  do: width + 1,
                  else: width

              decode_lzw_bits(
                data,
                bit_offset + width,
                next_width,
                dictionary,
                next_code,
                value,
                early_change,
                decoded_size,
                limit,
                [value | acc],
                ref
              )
            end
          else
            error(:filter, :invalid_pdf_input, "LZWDecode dictionary reference is invalid",
              object: ref
            )
          end
      end
    end
  end

  defp apply_predictor(data, parameters, ref) do
    case parameters["Predictor"] do
      1 ->
        {:ok, data}

      _ ->
        with {:ok, plan} <- PdfValidator.prepare_predictor(data, parameters, ref) do
          case plan do
            %{rows: 0} ->
              {:ok, <<>>}

            %{predictor: 2} ->
              row_bytes = plan.row_bytes

              decoded =
                for <<row::binary-size(^row_bytes) <- data>>, into: <<>> do
                  tiff_row(row, <<0::size(plan.pixel_bits)>>, plan, plan.columns, <<>>)
                end

              {:ok, decoded}

            _ ->
              {:ok, decode_png_rows(data, plan, :binary.copy(<<0>>, plan.row_bytes), <<>>)}
          end
        end
    end
  end

  defp tiff_row(data, previous, plan, columns, acc) do
    case columns do
      0 ->
        <<acc::bitstring, data::bitstring>>

      _ ->
        pixel_bits = plan.pixel_bits
        <<pixel::bitstring-size(^pixel_bits), remaining::bitstring>> = data
        decoded = tiff_pixel(pixel, previous, plan.bits, <<>>)
        tiff_row(remaining, decoded, plan, columns - 1, <<acc::bitstring, decoded::bitstring>>)
    end
  end

  defp tiff_pixel(data, previous, bits, acc) do
    case data do
      <<>> ->
        acc

      <<sample::unsigned-big-size(^bits), remaining::bitstring>> ->
        <<left::unsigned-big-size(^bits), previous::bitstring>> = previous
        value = rem(sample + left, 1 <<< bits)
        tiff_pixel(remaining, previous, bits, <<acc::bitstring, value::unsigned-big-size(bits)>>)
    end
  end

  defp decode_png_rows(data, plan, previous, acc) do
    row_bytes = plan.row_bytes

    case data do
      <<>> ->
        acc

      <<filter, encoded::binary-size(^row_bytes), remaining::binary>> ->
        zeros = :binary.copy(<<0>>, plan.pixel_bytes)
        row = png_row(encoded, previous, zeros, zeros, filter, plan.pixel_bytes, <<>>)
        decode_png_rows(remaining, plan, row, <<acc::binary, row::binary>>)
    end
  end

  defp png_row(data, previous, left, up_left, filter, pixel_bytes, acc) do
    case data do
      <<>> ->
        acc

      _ ->
        size = min(pixel_bytes, byte_size(data))
        <<pixel::binary-size(^size), remaining::binary>> = data
        <<up::binary-size(^size), previous::binary>> = previous
        decoded = png_pixel(pixel, up, left, up_left, filter, <<>>)

        png_row(
          remaining,
          previous,
          decoded,
          up,
          filter,
          pixel_bytes,
          <<acc::binary, decoded::binary>>
        )
    end
  end

  defp png_pixel(data, up, left, up_left, filter, acc) do
    case data do
      <<>> ->
        acc

      <<byte, remaining::binary>> ->
        <<above, up::binary>> = up
        <<before, left::binary>> = left
        <<diagonal, up_left::binary>> = up_left

        value =
          case filter do
            0 -> byte
            1 -> rem(byte + before, 256)
            2 -> rem(byte + above, 256)
            3 -> rem(byte + div(before + above, 2), 256)
            4 -> rem(byte + paeth(before, above, diagonal), 256)
          end

        png_pixel(remaining, up, left, up_left, filter, <<acc::binary, value>>)
    end
  end

  defp paeth(left, up, up_left) do
    prediction = left + up - up_left
    left_distance = abs(prediction - left)
    up_distance = abs(prediction - up)
    diagonal_distance = abs(prediction - up_left)

    cond do
      left_distance <= up_distance and left_distance <= diagonal_distance -> left
      up_distance <= diagonal_distance -> up
      true -> up_left
    end
  end

  defp name?(value, expected) do
    match?({:name, ^expected}, value)
  end

  defp hex_digit?(byte), do: byte in ?0..?9 or byte in ?A..?F or byte in ?a..?f

  defp hex_value(byte) do
    cond do
      byte in ?0..?9 -> byte - ?0
      byte in ?A..?F -> byte - ?A + 10
      true -> byte - ?a + 10
    end
  end

  # Keep the reader's public reason while retaining the tokenizer's explanation and location.
  defp tokenizer_error({:error, {reason, diagnostic}}, stage) do
    if reason == :resource_limit_exceeded do
      {:error, {reason, %{diagnostic | operation: :read, module: __MODULE__}}}
    else
      {:error,
       {:invalid_pdf_input,
        %{
          diagnostic
          | reason: :invalid_pdf_input,
            stage: stage,
            operation: :read,
            module: __MODULE__
        }}}
    end
  end

  defp error(stage, reason, message, details \\ []) do
    {pdf_details, diagnostic_options} = Keyword.split(details, [:object])

    message =
      Enum.reduce(pdf_details, message, fn {:object, {object, generation}}, message ->
        "#{message}; object #{object} #{generation}"
      end)

    Diagnostics.error(
      stage,
      reason,
      message,
      Keyword.merge([operation: :read, module: __MODULE__], diagnostic_options)
    )
  end
end
