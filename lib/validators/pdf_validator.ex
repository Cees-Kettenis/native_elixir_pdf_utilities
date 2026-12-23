defmodule NativeElixirPdfUtilities.Validators.PdfValidator do
  @moduledoc """
  Shared semantic validation for parsed PDF documents.

  Document validation consumes the object model produced by the PDF reader.
  Successful validation returns a
  prepared context containing the resolved catalog, page-tree root, semantic
  page traversal, inherited page values, and the reader-compatible document.

  Operation validators should consume this context instead of walking the raw
  page tree or resolving document structure independently.

  Shared output admission also checks newly generated object containers against
  the same limits, using the reader's value grammar when their size requires it.
  """

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Limits
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.Pdf.InfoCodec
  alias NativeElixirPdfUtilities.Tokenizer
  alias NativeElixirPdfUtilities.Validators.CollectionValidator
  alias NativeElixirPdfUtilities.Validators.PdfVersionValidator

  @doc "Prepares the permanent and initial revision IDs for a new PDF trailer."
  @spec fresh_file_identifier(output_version()) :: [value()] | nil
  def fresh_file_identifier(version) do
    # ISO 32000-2, Tables 15 and 17, and 14.4. Both IDs start with the same value.
    case version do
      {2, 0} ->
        id = {:hex, :crypto.strong_rand_bytes(16)}
        [id, id]

      {1, 7} ->
        nil
    end
  end

  @doc "Checks the shared entry ceiling for one PDF array or dictionary."
  @spec validate_container_entries(non_neg_integer(), [diagnostic_option()]) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_container_entries(count, opts) do
    validate_container_entries(count, opts, Limits.effective())
  end

  @doc "Checks an entry count using the owning parser's snapshot of the shared limits."
  @spec validate_container_entries(non_neg_integer(), [diagnostic_option()], Limits.t()) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_container_entries(count, opts, limits) do
    maximum = limits.max_entries

    if count <= maximum do
      :ok
    else
      error(
        :limits,
        :resource_limit_exceeded,
        "PDF container entry count exceeds max_entries (#{maximum})",
        opts
      )
    end
  end

  @doc "Admits an array or dictionary before its entries are traversed or copied."
  @spec validate_container(list() | map(), [diagnostic_option()]) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_container(value, opts \\ []) do
    maximum = Limits.get(:max_entries)

    case value do
      dictionary when is_map(dictionary) ->
        validate_container_entries(map_size(dictionary), opts)

      values when is_list(values) ->
        case CollectionValidator.bounded_length(values, maximum) do
          {:ok, _count} -> :ok
          :limit_exceeded -> validate_container_entries(maximum + 1, opts)
          :invalid -> error(:object, :invalid_pdf_input, "PDF array is not a proper list", opts)
        end
    end
  end

  @doc "Checks generated object containers with the reader's value grammar, leaving stream bytes opaque."
  @spec validate_output_containers(iodata(), [diagnostic_option()]) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_output_containers(body, opts \\ []) do
    # Every entry occupies at least one byte. Small generated bodies therefore
    # cannot exceed the entry ceiling, even when all bytes belong to one array.
    if IO.iodata_length(body) <= Limits.get(:max_entries) do
      :ok
    else
      with tokens when is_list(tokens) <-
             body |> IO.iodata_to_binary() |> Tokenizer.new() |> output_value_tokens([]),
           {:ok, _value, _rest} <- Reader.parse_value_tokens(tokens) do
        :ok
      else
        {:error, {reason, diagnostic}} ->
          {:error, {reason, Map.merge(diagnostic, Map.new(opts))}}

        :error ->
          error(:object, :invalid_pdf_input, "generated PDF object is malformed", opts)
      end
    end
  end

  # An indirect /Length cannot be resolved from one generated object body.
  # Stop at the stream keyword so embedded endstream text and arbitrary binary
  # payloads can never be interpreted as dictionary or array syntax.
  defp output_value_tokens(tokenizer, tokens) do
    case Tokenizer.next(tokenizer) do
      {token, _tokenizer} when token in [:stream, {:eof, nil}] -> Enum.reverse(tokens)
      {:error, _} = error -> error
      {token, tokenizer} -> output_value_tokens(tokenizer, [token | tokens])
    end
  end

  @doc "Checks cross-reference capacity, including the free object-zero entry and the allocated ID range."
  @spec validate_object_capacity(non_neg_integer(), pos_integer(), [diagnostic_option()]) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_object_capacity(entries, size, opts \\ []) do
    cond do
      not is_integer(size) or size <= 0 ->
        error(:xref, :invalid_pdf_input, "xref Size is malformed", opts)

      entries > Limits.get(:max_entries) ->
        error(
          :limits,
          :resource_limit_exceeded,
          "PDF object count including object zero exceeds max_entries",
          opts
        )

      size - 1 > Limits.get(:max_entries) ->
        error(:limits, :resource_limit_exceeded, "PDF object IDs exceed max_entries", opts)

      true ->
        :ok
    end
  end

  @doc "Admits a cross-reference revision, rejecting cycles before checking the revision limit."
  @spec validate_xref_revision(integer(), map(), non_neg_integer(), [diagnostic_option()]) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_xref_revision(offset, seen, depth, opts) do
    if Map.has_key?(seen, offset) do
      error(:xref, :invalid_pdf_input, "xref revision chain contains a cycle", opts)
    else
      validate_revision_count(depth + 1, :limits, opts)
    end
  end

  @doc "Checks both recursive history depth and the number of retained revision offsets."
  @spec validate_revision_count(pos_integer(), :limits | :incremental_write, [diagnostic_option()]) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_revision_count(count, stage, opts) do
    depth = Limits.get(:max_depth)
    entries = Limits.get(:max_entries)
    {setting, limit} = if depth <= entries, do: {:max_depth, depth}, else: {:max_entries, entries}

    if count <= limit do
      :ok
    else
      error(
        stage,
        :resource_limit_exceeded,
        "#{count} xref revisions exceed #{setting} (#{limit})",
        opts
      )
    end
  end

  @doc "Checks a numeric output value against the shared magnitude and serialized-token limits."
  @spec validate_serialized_number(number()) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_serialized_number(value) do
    if valid_number?(value) do
      {:ok, encoded} = InfoCodec.serialize_value(value)

      case validate_reader_size(IO.iodata_length(encoded), :max_numeric_token_bytes) do
        :ok ->
          :ok

        {:error, {reason, _diagnostic}} ->
          Diagnostics.error(
            :limits,
            reason,
            "PDF output number exceeds max_numeric_token_bytes",
            module: __MODULE__
          )
      end
    else
      Diagnostics.error(
        :limits,
        :resource_limit_exceeded,
        "PDF output number exceeds max_numeric_magnitude",
        module: __MODULE__
      )
    end
  end

  # Reader work is synchronous. The scope is local to its process and shared by
  # nested probes and stream decoders. An exhausted budget aborts candidate
  # recovery too, and the outer scope always deletes it, including on exceptions.
  @reader_budget_key {__MODULE__, :reader_budget}

  @doc "Parses a bounded PDF numeric token, rejecting exponent notation and unrepresentable reals."
  @spec parse_numeric_token(binary()) ::
          {:ok, {:int, integer()} | {:real, float()}} | :error | {:error, {atom(), map()}}
  def parse_numeric_token(word) do
    with :ok <- validate_reader_size(byte_size(word), :max_numeric_token_bytes) do
      if :binary.match(word, ".") == :nomatch do
        try do
          {:ok, {:int, :erlang.binary_to_integer(word)}}
        rescue
          ArgumentError -> :error
        end
      else
        if :binary.match(word, ["e", "E"]) == :nomatch do
          normalized =
            case word do
              "." <> rest -> "0." <> rest
              "+." <> rest -> "+0." <> rest
              "-." <> rest -> "-0." <> rest
              _ -> if String.ends_with?(word, "."), do: word <> "0", else: word
            end

          try do
            {:ok, {:real, :erlang.binary_to_float(normalized)}}
          rescue
            ArgumentError -> :error
          end
        else
          :error
        end
      end
    end
  end

  @doc false
  @spec with_reader_budget((-> result)) :: result | {:error, {atom(), Diagnostics.diagnostic()}}
        when result: var
  def with_reader_budget(fun) do
    NativeElixirPdfUtilities.Validators.ResourceBudgetValidator.with_budget(fn ->
      case Process.get(@reader_budget_key) do
        nil ->
          Process.put(@reader_budget_key, true)

          try do
            fun.()
          catch
            {:pdf_reader_budget, error} -> error
          after
            Process.delete(@reader_budget_key)
          end

        _budget ->
          fun.()
      end
    end)
  end

  @doc false
  @spec charge_reader_budget(Limits.key(), non_neg_integer()) :: :ok
  def charge_reader_budget(key, amount) do
    case Process.get(@reader_budget_key) do
      nil ->
        :ok

      _active ->
        case NativeElixirPdfUtilities.Validators.ResourceBudgetValidator.reserve(
               key,
               amount,
               :limits,
               operation: :read,
               module: Reader
             ) do
          :ok -> :ok
          error -> abort_reader_budget(error)
        end
    end
  end

  @doc "Charges one token and its scanned bytes together, preserving both reader budgets."
  @spec charge_reader_token(non_neg_integer()) :: :ok
  def charge_reader_token(bytes) do
    case Process.get(@reader_budget_key) do
      nil ->
        :ok

      _active ->
        with :ok <-
               NativeElixirPdfUtilities.Validators.ResourceBudgetValidator.reserve(
                 :max_work,
                 bytes,
                 :limits,
                 operation: :read,
                 module: Reader
               ),
             :ok <-
               NativeElixirPdfUtilities.Validators.ResourceBudgetValidator.reserve(
                 :max_entries,
                 1,
                 :limits,
                 operation: :read,
                 module: Reader
               ) do
          :ok
        else
          error -> abort_reader_budget(error)
        end
    end
  end

  @doc false
  @spec remaining_reader_decoded_bytes() :: non_neg_integer()
  def remaining_reader_decoded_bytes do
    NativeElixirPdfUtilities.Validators.ResourceBudgetValidator.remaining(:max_decoded_bytes)
  end

  @doc false
  @spec charge_stream_work(non_neg_integer(), ref()) :: :ok
  def charge_stream_work(amount, ref) do
    charge_reader_budget(:max_work, amount)
  catch
    {:pdf_reader_budget, {:error, {reason, diagnostic}}} ->
      abort_reader_budget(
        {:error,
         {reason,
          Diagnostics.with_context(diagnostic,
            source: "object #{elem(ref, 0)} #{elem(ref, 1)}"
          )}}
      )
  end

  @doc false
  @spec prepare_predictor(binary(), map(), ref()) ::
          {:ok, map()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_predictor(data, parameters, ref) do
    predictor = parameters["Predictor"]
    colors = parameters["Colors"]
    bits = parameters["BitsPerComponent"]
    columns = parameters["Columns"]
    pixel_bits = colors * bits
    sample_count = colors * columns
    row_bytes = div(sample_count * bits + 7, 8)
    pixel_bytes = div(pixel_bits + 7, 8)
    encoded_row_bytes = row_bytes + if(predictor == 2, do: 0, else: 1)
    rows = div(byte_size(data), encoded_row_bytes)
    output_bytes = rows * row_bytes

    # Admission covers packed input/output, row construction and predecessor
    # buffers. It is a buffer allowance, not an exact BEAM heap measurement.
    working_bytes =
      if rows == 0,
        do: 0,
        else: byte_size(data) + 2 * output_bytes + 2 * row_bytes + 2 * pixel_bytes

    opts = [operation: :read, module: Reader, source: "object #{elem(ref, 0)} #{elem(ref, 1)}"]

    cond do
      row_bytes > Limits.get(:max_decoded_bytes) ->
        error(
          :limits,
          :resource_limit_exceeded,
          "predictor row exceeds the decoded-stream safety limit",
          opts,
          object: ref
        )

      rem(byte_size(data), encoded_row_bytes) != 0 ->
        kind = if predictor == 2, do: "TIFF", else: "PNG"

        error(:filter, :invalid_pdf_input, "#{kind} predictor rows are truncated", opts,
          object: ref
        )

      working_bytes > Limits.get(:max_operation_memory_bytes) ->
        error(
          :limits,
          :resource_limit_exceeded,
          "predictor buffers exceed max_operation_memory_bytes",
          opts,
          object: ref
        )

      true ->
        work =
          if predictor == 2,
            do: rows * (sample_count + columns),
            else: rows * (row_bytes + 1 + div(row_bytes + pixel_bytes - 1, pixel_bytes))

        charge_stream_work(work, ref)

        with :ok <-
               if(predictor == 2,
                 do: :ok,
                 else: validate_predictor_filters(data, row_bytes, opts, ref)
               ) do
          {:ok,
           %{
             predictor: predictor,
             bits: bits,
             columns: columns,
             pixel_bits: pixel_bits,
             pixel_bytes: pixel_bytes,
             row_bytes: row_bytes,
             rows: rows
           }}
        end
    end
  end

  defp validate_predictor_filters(data, row_bytes, opts, ref) do
    case data do
      <<>> ->
        :ok

      <<filter, _row::binary-size(^row_bytes), remaining::binary>> ->
        if filter in 0..4 do
          validate_predictor_filters(remaining, row_bytes, opts, ref)
        else
          error(:filter, :invalid_pdf_input, "PNG predictor row has an invalid filter", opts,
            object: ref
          )
        end
    end
  end

  @doc false
  @spec validate_reader_size(non_neg_integer(), Limits.key()) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_reader_size(size, key) do
    if size <= Limits.get(key), do: :ok, else: reader_limit_error(key)
  end

  @doc false
  @spec validate_reader_decoded_size(non_neg_integer()) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_reader_decoded_size(size) do
    cond do
      size > remaining_reader_decoded_bytes() -> reader_limit_error(:max_decoded_bytes)
      true -> validate_reader_size(size, :max_decoded_bytes)
    end
  end

  @doc "Prepares a decoder's output allowance from byte, ratio and remaining operation limits."
  @spec reader_decode_limit(non_neg_integer()) :: non_neg_integer()
  def reader_decode_limit(encoded_size) do
    min(
      min(Limits.get(:max_decoded_bytes), remaining_reader_decoded_bytes()),
      decompression_allowance(encoded_size)
    )
  end

  @doc "Checks an incremental decoder's output before retaining or expanding the next chunk."
  @spec validate_decoding_progress(non_neg_integer(), non_neg_integer(), ref()) ::
          :ok | {:error, Diagnostics.detailed_error()}
  def validate_decoding_progress(decoded_size, allowance, ref) do
    if decoded_size <= allowance do
      :ok
    else
      error(
        :limits,
        :resource_limit_exceeded,
        "decoded stream exceeds its safety limit",
        [operation: :read, module: Reader],
        object: ref
      )
    end
  end

  @doc "Checks final stream size and ratio after its stages have already charged aggregate bytes."
  @spec validate_decoded_stream_size(non_neg_integer(), non_neg_integer()) ::
          :ok | {:error, Diagnostics.detailed_error()}
  def validate_decoded_stream_size(encoded_size, decoded_size) do
    with :ok <- validate_reader_size(decoded_size, :max_decoded_bytes) do
      if encoded_size > 0 and decoded_size > decompression_allowance(encoded_size),
        do: reader_limit_error(:max_decompression_ratio),
        else: :ok
    end
  end

  defp decompression_allowance(encoded_size) do
    max(encoded_size * Limits.get(:max_decompression_ratio), 1)
  end

  @doc false
  @spec reader_integer(binary()) :: integer()
  def reader_integer(text) do
    case validate_reader_size(byte_size(text), :max_numeric_token_bytes) do
      :ok -> String.to_integer(text)
      error -> abort_reader_budget(error)
    end
  end

  @doc false
  @spec abort_reader_budget({:error, {atom(), Diagnostics.diagnostic()}}) :: no_return()
  def abort_reader_budget(error) do
    throw({:pdf_reader_budget, error})
  end

  defp reader_limit_error(key) do
    Diagnostics.error(:limits, :resource_limit_exceeded, "PDF reader exceeds #{key}",
      operation: :read,
      module: Reader
    )
  end

  @inheritable_page_keys ["Resources", "MediaBox", "CropBox", "Rotate"]
  @reference_resolution_option :__reference_resolution__

  @typedoc "An indirect PDF object reference."
  @type ref :: {non_neg_integer(), non_neg_integer()}

  @typedoc "A parsed PDF value."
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

  @typedoc "A parsed cross-reference entry."
  @type xref_entry ::
          {:free, non_neg_integer(), non_neg_integer()}
          | {:uncompressed, non_neg_integer(), non_neg_integer()}
          | {:compressed, pos_integer(), non_neg_integer()}
          | :unavailable

  @typedoc "Validated cross-reference and trailer data available before object loading."
  @type probe_context :: %{
          required(:binary) => binary(),
          required(:xref_offset) => non_neg_integer(),
          required(:xref_revisions) => pos_integer(),
          required(:xref) => %{optional(integer()) => xref_entry()},
          required(:trailer) => map(),
          required(:encrypted?) => boolean()
        }

  @typedoc "Diagnostic ownership supplied by the public operation."
  @type diagnostic_option ::
          {:operation, atom()} | {:module, module()} | {:source, String.t() | nil}

  @typedoc "A parsed reader document before or after semantic validation."
  @type document :: %{
          required(:objects) => %{optional(ref()) => map()},
          optional(atom()) => term()
        }

  @typedoc "The nearest inherited value and the page-tree node that declared it."
  @type inherited_value :: %{required(:value) => value(), required(:source_ref) => ref()}

  @typedoc "A semantically identified page prepared during page-tree traversal."
  @type page_context :: %{
          required(:ref) => ref(),
          required(:dictionary) => map(),
          required(:resources) => value(),
          required(:rotate) => value(),
          required(:media_box) => value(),
          required(:crop_box) => value(),
          required(:inherited) => %{optional(binary()) => inherited_value()}
        }

  @typedoc "A PDF version as a major and minor number."
  @type version :: {non_neg_integer(), non_neg_integer()}

  @typedoc "The normalized output version for PDF 1.7 or PDF 2.0."
  @type output_version :: {1, 7} | {2, 0}

  @typedoc "The effective source version and the extension declarations from the active catalog."
  @type declaration :: %{version: version() | nil, extensions: map()}

  @typedoc "Reusable validated PDF structure consumed by operation validators."
  @type context :: %{
          required(:document) => document(),
          required(:catalog) => map(),
          required(:declaration) => declaration(),
          required(:catalog_ref) => ref() | nil,
          required(:page_tree_ref) => ref(),
          required(:pages) => [page_context()],
          optional(:comparison_sizes) => %{pos_integer() => map()},
          optional(:widget_artwork) => %{pos_integer() => {map(), iodata()}},
          optional(:protection) => map(),
          optional(:approval_edit) => :metadata | :outlines | :stamp,
          optional(:approval_fields) => %{optional({:ref, ref()}) => {:ref, ref()}},
          optional(:protection_edit) => :modify | :annotate | {:fill_forms, [binary()]}
        }

  @typedoc "A structurally validated indirect stream."
  @type stream_context :: %{
          required(:ref) => ref(),
          required(:dictionary) => map(),
          required(:stream) => binary(),
          optional(:filters) => [filter_context()]
        }

  @typedoc "A normalized stream filter and its validated decoding parameters."
  @type filter_context :: %{
          required(:name) => binary(),
          required(:parameters) => map() | nil
        }

  @doc """
  Validates the public PDF reader input boundary.
  """
  @spec validate_input(term(), [diagnostic_option()]) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  @spec validate_input(term(), [diagnostic_option()], :admitted | :new) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_input(pdf, opts \\ [], admission \\ :admitted) do
    cond do
      not is_binary(pdf) ->
        error(:input, :invalid_pdf_input, "PDF input must be a binary", opts)

      byte_size(pdf) > Limits.get(:max_input_bytes) ->
        error(
          :limits,
          :resource_limit_exceeded,
          "PDF input exceeds max_input_bytes (the byte limit)",
          opts
        )

      PdfVersionValidator.header_version(pdf) != nil ->
        if admission == :new,
          do:
            NativeElixirPdfUtilities.Validators.ResourceBudgetValidator.reserve(
              :max_input_bytes,
              byte_size(pdf),
              :limits,
              opts
            ),
          else: :ok

      true ->
        error(
          :header,
          :invalid_pdf_input,
          "PDF header is missing or has an unsupported version",
          opts
        )
    end
  end

  @doc false
  @spec prepare_object_bodies(term(), [diagnostic_option()]) ::
          {:ok, [{pos_integer(), binary()}]} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_object_bodies(objects, opts) do
    case objects do
      objects when is_list(objects) ->
        with :ok <- validate_reader_size(length(objects), :max_entries) do
          Enum.reduce_while(objects, {:ok, MapSet.new(), 0}, fn entry, {:ok, seen, bytes} ->
            case entry do
              {id, body} when is_integer(id) and id > 0 and is_binary(body) ->
                cond do
                  MapSet.member?(seen, id) ->
                    {:halt,
                     error(
                       :object,
                       :invalid_pdf_input,
                       "serialized object IDs must be unique",
                       opts
                     )}

                  id > Limits.get(:max_entries) ->
                    {:halt, reader_limit_error(:max_entries)}

                  true ->
                    case validate_reader_size(bytes + byte_size(body), :max_input_bytes) do
                      :ok -> {:cont, {:ok, MapSet.put(seen, id), bytes + byte_size(body)}}
                      failure -> {:halt, failure}
                    end
                end

              _ ->
                {:halt,
                 error(
                   :object,
                   :invalid_pdf_input,
                   "serialized objects require positive IDs and binary bodies",
                   opts
                 )}
            end
          end)
          |> case do
            {:ok, _seen, _bytes} -> {:ok, objects}
            failure -> failure
          end
        end

      _ ->
        error(:object, :invalid_pdf_input, "serialized objects must be a list", opts)
    end
  end

  @doc false
  @spec validate_object_body(term(), binary() | nil, term(), [diagnostic_option()]) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_object_body(value, stream, remaining_tokens, opts \\ []) do
    cond do
      remaining_tokens != [] ->
        error(:object, :invalid_pdf_input, "serialized object body has trailing data", opts)

      not is_map(value) ->
        error(
          :object,
          :invalid_pdf_input,
          "serialized resource objects must contain a dictionary",
          opts
        )

      not (is_nil(stream) or is_binary(stream)) ->
        error(
          :object,
          :invalid_pdf_input,
          "serialized object streams must be binary or absent",
          opts
        )

      is_binary(stream) and Map.get(value, "Length") != byte_size(stream) ->
        error(
          :object,
          :invalid_pdf_input,
          "serialized streams require their exact direct Length",
          opts
        )

      not valid_object_value?(value) ->
        error(
          :object,
          :invalid_pdf_input,
          "serialized objects require PDF values and references with positive IDs and 16-bit generations",
          opts
        )

      true ->
        :ok
    end
  end

  defp valid_object_value?(value) do
    case value do
      {:ref, {id, generation} = ref} ->
        # PDF generations are fixed unsigned 16-bit values, not a tunable limit.
        valid_ref?(ref) and id > 0 and generation <= 65_535

      dictionary when is_map(dictionary) ->
        Enum.all?(dictionary, fn {key, value} -> is_binary(key) and valid_object_value?(value) end)

      values when is_list(values) ->
        Enum.all?(values, &valid_object_value?/1)

      {kind, bytes} when kind in [:name, :string, :hex] and is_binary(bytes) ->
        true

      value when is_number(value) or is_boolean(value) or is_nil(value) ->
        true

      _ ->
        false
    end
  end

  @doc """
  Parses and validates a PDF binary into the reusable shared context.

  This is the utility entry point for future public PDF validation and other
  PDF-consuming features. Existing callers can continue using
  `NativeElixirPdfUtilities.Pdf.Reader.read/1` for its compatibility document.
  """
  @spec validate_pdf(binary()) ::
          {:ok, context()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_pdf(pdf) do
    case Reader.read_validated(pdf) do
      {:ok, context} ->
        {:ok, context}

      {:error, {reason, diagnostic}} ->
        {:error,
         {reason,
          diagnostic
          |> Map.put(:operation, :validate_pdf)
          |> Map.put(:module, __MODULE__)}}
    end
  end

  @doc """
  Validates a parsed cross-reference table and its trailer.

  Object zero must be present as the free-list head with generation 65535.
  All remaining entries must fit the trailer's declared object and byte bounds.
  """
  @spec validate_xref(
          %{optional(integer()) => xref_entry()},
          map(),
          binary(),
          [diagnostic_option()]
        ) :: :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_xref(entries, trailer, pdf, opts \\ []) do
    with :ok <- validate_xref_structure(entries, trailer, pdf, opts),
         :ok <- validate_unencrypted(trailer, opts) do
      :ok
    end
  end

  @doc false
  @spec validate_xref_structure(
          %{optional(integer()) => xref_entry()},
          map(),
          binary(),
          [diagnostic_option()]
        ) :: :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_xref_structure(entries, trailer, pdf, opts \\ []) do
    case {entries, trailer, pdf} do
      {entries, trailer, pdf} when is_map(entries) and is_map(trailer) and is_binary(pdf) ->
        size = Map.get(trailer, "Size")

        with :ok <- validate_object_capacity(map_size(entries), size, opts) do
          cond do
            not match?({:ref, _}, Map.get(trailer, "Root")) ->
              error(
                :trailer,
                :invalid_pdf_input,
                "trailer does not contain a catalog reference",
                opts
              )

            not valid_object_zero_entry?(Map.get(entries, 0), size) ->
              error(
                :xref,
                :invalid_pdf_input,
                "xref object 0 must be a free entry with generation 65535",
                opts
              )

            Enum.any?(entries, fn {object, entry} ->
              not is_integer(object) or object < 0 or object >= size or
                  not valid_xref_entry?(entry, pdf, size)
            end) ->
              error(:xref, :invalid_pdf_input, "xref entry is outside its declared bounds", opts)

            true ->
              :ok
          end
        end

      _ ->
        error(:xref, :invalid_pdf_input, "parsed xref context is malformed", opts)
    end
  end

  @doc false
  @spec validate_unencrypted(map(), [diagnostic_option()]) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_unencrypted(trailer, opts \\ []) do
    case trailer do
      trailer when is_map(trailer) ->
        case is_nil(Map.get(trailer, "Encrypt")) do
          true -> :ok
          false -> error(:encryption, :encrypted_pdf, "encrypted PDFs are not supported", opts)
        end

      _ ->
        error(:trailer, :invalid_pdf_input, "parsed trailer context is malformed", opts)
    end
  end

  @doc """
  Validates object-stream metadata before its decoded header is scanned.

  Object streams are limited independently from the document-wide object count
  so attacker-controlled entry counts cannot create excessive parsing work.
  """
  @spec validate_object_stream_header(term(), term(), term(), [diagnostic_option()]) ::
          {:ok, %{count: non_neg_integer(), first: non_neg_integer()}}
          | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_object_stream_header(dictionary, decoded_size, ref, opts \\ []) do
    case {dictionary, decoded_size, ref} do
      {dictionary, decoded_size, {object, generation}}
      when is_map(dictionary) and is_integer(decoded_size) and decoded_size >= 0 and
             is_integer(object) and object >= 0 and is_integer(generation) and generation >= 0 ->
        count = Map.get(dictionary, "N")
        first = Map.get(dictionary, "First")

        cond do
          not is_integer(count) or count < 0 ->
            error(:object_stream, :invalid_pdf_input, "object stream header is invalid", opts,
              object: ref
            )

          count > Limits.get(:max_entries) ->
            error(
              :limits,
              :resource_limit_exceeded,
              "PDF object stream entry count exceeds the limit",
              opts,
              object: ref
            )

          not is_integer(first) or first < 0 or first > decoded_size ->
            error(:object_stream, :invalid_pdf_input, "object stream header is invalid", opts,
              object: ref
            )

          true ->
            {:ok, %{count: count, first: first}}
        end

      _ ->
        error(:object_stream, :invalid_pdf_input, "object stream header is invalid", opts)
    end
  end

  @doc false
  @spec validate_value_depth(term(), [diagnostic_option()]) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_value_depth(depth, opts \\ []) do
    max_value_depth = Limits.get(:max_depth)

    case depth do
      depth when is_integer(depth) and depth >= 0 and depth <= max_value_depth ->
        :ok

      depth when is_integer(depth) and depth > max_value_depth ->
        error(
          :limits,
          :resource_limit_exceeded,
          "PDF value nesting depth exceeds max_depth (#{max_value_depth}-level limit)",
          opts
        )

      _ ->
        error(:object, :invalid_pdf_input, "PDF value nesting depth is invalid", opts)
    end
  end

  @doc """
  Validates reusable catalog, page-tree, reference, and inherited-value invariants.

  The returned context contains `:document` in the same shape returned by
  `NativeElixirPdfUtilities.Pdf.Reader.read/1`.
  """
  @spec validate(document(), [diagnostic_option()]) ::
          {:ok, context()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate(document, opts \\ []) do
    with_reference_resolution(opts, fn opts -> validate_document(document, opts) end)
  end

  defp validate_document(document, opts) do
    case document do
      %{objects: objects, trailer: trailer} when is_map(objects) and is_map(trailer) ->
        root = Map.get(trailer, "Root")

        traversal = %{
          seen: %{},
          pages: [],
          page_count: 0
        }

        with {:ok, catalog} <- dictionary(document, root, opts),
             {:ok, type} <- resolve(document, Map.get(catalog, "Type"), opts),
             true <- named?(type, "Catalog"),
             {:ok, declaration} <- PdfVersionValidator.read_declaration(document, catalog, opts),
             {:ok, page_tree_ref} <- required_reference(catalog, "Pages", opts),
             {:ok, traversal, _descendant_count} <-
               walk_page_tree(
                 document,
                 page_tree_ref,
                 nil,
                 %{},
                 %{},
                 traversal,
                 0,
                 opts
               ) do
          pages = Enum.reverse(traversal.pages)

          reader_pages =
            Enum.map(pages, fn page ->
              %{
                ref: page.ref,
                resources: page.resources,
                rotate: page.rotate,
                media_box: page.media_box
              }
            end)

          {:ok,
           %{
             document: Map.put(document, :pages, reader_pages),
             catalog: catalog,
             declaration: declaration,
             catalog_ref: reference_identity(root),
             page_tree_ref: reference_identity(page_tree_ref),
             pages: pages
           }}
        else
          false -> error(:page_tree, :invalid_pdf_input, "catalog object is malformed", opts)
          {:error, _} = validation_error -> validation_error
        end

      _ ->
        error(:validation, :invalid_pdf_input, "parsed PDF document is malformed", opts)
    end
  end

  @doc """
  Resolves an indirect value with missing-reference and cycle diagnostics.

  Use `missing_reference: :null` for an optional value whose missing indirect
  object has the semantics of PDF null.
  """
  @spec resolve(document(), value(), [diagnostic_option() | {:missing_reference, :null}]) ::
          {:ok, value()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def resolve(document, value, opts \\ []) do
    with_reference_resolution(opts, fn opts ->
      case value do
        {:ref, ref} ->
          case resolve_reference(document, ref, %{}, 0, opts) do
            {:ok, resolved, _terminal_ref, _chain_depth} -> {:ok, resolved}
            :optional_null -> {:ok, nil}
            {:error, _} = resolution_error -> resolution_error
          end

        value ->
          {:ok, value}
      end
    end)
  end

  @doc "Returns the canonical reference (or inline value) together with its resolved dictionary."
  @spec dictionary_with_ref(document(), value()) ::
          {:ok, value(), map()} | {:error, Diagnostics.detailed_error()}
  def dictionary_with_ref(document, value) do
    case value do
      {:ref, ref} ->
        with {:ok, id, dictionary} <-
               with_reference_resolution([], &referenced_dictionary(document, ref, &1)),
             do: {:ok, {:ref, id}, dictionary}

      _ ->
        with {:ok, dictionary} <- dictionary(document, value), do: {:ok, dictionary, dictionary}
    end
  end

  @doc "Compares retained PDF resources by their resolved content, including encoded stream bytes."
  @spec value_signature(document(), value()) :: {:ok, term()} | :unresolved
  def value_signature(document, value), do: value_signature(document, value, %{})

  defp value_signature(document, value, seen) do
    charge_reader_budget(:max_work, 1)

    case value do
      {:ref, ref} ->
        with false <- Map.has_key?(seen, ref),
             {:ok, object} <- Map.fetch(document.objects, ref) do
          seen = Map.put(seen, ref, true)

          if is_binary(object.stream) do
            with {:ok, signature} <-
                   value_signature(
                     document,
                     Map.delete(object.value, "Length"),
                     seen
                   ) do
              charge_stream_work(byte_size(object.stream), ref)
              {:ok, {:stream, signature, :crypto.hash(:sha256, object.stream)}}
            end
          else
            value_signature(document, object.value, seen)
          end
        else
          _ -> :unresolved
        end

      collection when is_map(collection) or is_list(collection) ->
        collection
        |> Enum.reduce_while({:ok, []}, fn item, {:ok, result} ->
          {key, child} = if is_map(collection), do: item, else: {nil, item}

          case value_signature(document, child, seen) do
            {:ok, signature} -> {:cont, {:ok, [{key, signature} | result]}}
            :unresolved -> {:halt, :unresolved}
          end
        end)
        |> case do
          {:ok, result} when is_map(collection) -> {:ok, Map.new(result)}
          {:ok, result} -> {:ok, Enum.reverse(result)}
          :unresolved -> :unresolved
        end

      {kind, bytes} when kind in [:string, :hex] ->
        {:ok, {:bytes, bytes}}

      _ ->
        {:ok, value}
    end
  end

  @doc "Overlays prepared indirect values for checks that must see the pending document."
  @spec with_object_values(document(), %{ref() => value()}) :: document()
  def with_object_values(document, overrides) do
    objects =
      Enum.reduce(overrides, document.objects, fn {ref, value}, objects ->
        Map.update!(objects, ref, &%{&1 | value: value})
      end)

    %{document | objects: objects}
  end

  @doc "Resolves a field value, reading decoded bytes for a text stream (ISO 32000, 7.9.3)."
  @spec resolve_text_or_stream(document(), value()) ::
          {:ok, value()} | {:error, Diagnostics.detailed_error()}
  def resolve_text_or_stream(document, entry) do
    case entry do
      {:ref, ref} ->
        with_reference_resolution([], fn opts ->
          with {:ok, value, terminal, _} <- resolve_reference(document, ref, %{}, 0, opts) do
            if match?(%{stream: bytes} when is_binary(bytes), document.objects[terminal]) do
              with {:ok, nil} <- resolve(document, value["F"], opts),
                   {:ok, prepared} <- prepare_decoded_stream(document, {:ref, terminal}, opts),
                   {:ok, bytes} <- Reader.decode_prepared_stream(prepared) do
                {:ok, {:string, bytes}}
              else
                {:ok, _file} ->
                  Diagnostics.error(
                    :forms,
                    :unsupported_pdf_feature,
                    "external-file text streams cannot be read"
                  )

                error ->
                  error
              end
            else
              {:ok, value}
            end
          end
        end)

      value ->
        {:ok, value}
    end
  end

  @doc "Checks selected artwork and retained annotations against the layer configuration available to the output."
  @spec validate_artwork_import(context()) :: :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  @spec validate_artwork_import(context(), :all | Enumerable.t()) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  @spec validate_artwork_import(context(), :all | Enumerable.t(), :pages | :overlay) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  @spec validate_artwork_import(
          context(),
          :all | Enumerable.t(),
          :pages | :overlay,
          :preserve | :discard
        ) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_artwork_import(context, selection \\ :all, kind \\ :pages, layers \\ :discard) do
    case context do
      %{declaration: %{extensions: extensions} = declaration} when map_size(extensions) > 0 ->
        PdfVersionValidator.unsupported_extension_import(declaration)

      %{catalog: %{"OCProperties" => entry}} ->
        with_reader_budget(fn ->
          with_reference_resolution([preserve_layers: layers == :preserve], fn opts ->
            with {:ok, properties} <- resolve(context.document, entry, opts) do
              case properties do
                nil ->
                  :ok

                %{"OCGs" => groups} ->
                  check_selected_artwork(context, groups, selection, kind, opts)

                _ ->
                  layer_import_error()
              end
            end
          end)
        end)

      _ ->
        :ok
    end
  end

  defp check_selected_artwork(context, groups, selection, kind, opts) do
    with {:ok, groups} <- resolve(context.document, groups, opts) do
      if is_list(groups) do
        selected = if selection == :all, do: :all, else: MapSet.new(selection)

        roots =
          for {page, index} <- Enum.with_index(context.pages, 1),
              selected == :all or MapSet.member?(selected, index) do
            annotations = if kind == :pages, do: {:annotations, page.dictionary["Annots"]}
            [page.resources, page.dictionary["Group"], annotations]
          end

        # Annotation page pointers and link destinations can lead back into
        # the page tree. Only the selected pages contribute artwork here.
        pages = MapSet.new(context.pages, & &1.ref)
        check_layer_dependencies(roots, context.document, pages, MapSet.new(groups), opts)
      else
        layer_import_error()
      end
    end
  end

  # ISO 32000-1, 8.11.3: marked content binds to a named Properties resource.
  # Forms, patterns, glyphs and annotation appearances can have nested resources.
  # Their stream data and image pixels do not need to be decoded for this check.
  defp check_layer_dependencies(values, document, seen, groups, opts) do
    case values do
      [] ->
        :ok

      [value | rest] ->
        charge_reader_budget(:max_work, 1)

        case value do
          {:annotations, entry} ->
            with {:ok, annotations} <- resolve(document, entry, opts) do
              children = Enum.map(List.wrap(annotations), &{:annotation, &1})
              check_layer_dependencies(children ++ rest, document, seen, groups, opts)
            end

          {:annotation, entry} ->
            with {:ok, annotation} <- resolve(document, entry, opts),
                 :ok <- check_artwork_membership(document, annotation, opts) do
              check_layer_dependencies([entry | rest], document, seen, groups, opts)
            end

          {:ref, ref} ->
            cond do
              MapSet.member?(groups, value) ->
                if opts[:preserve_layers],
                  do: check_layer_dependencies(rest, document, seen, groups, opts),
                  else: layer_import_error()

              MapSet.member?(seen, ref) ->
                check_layer_dependencies(rest, document, seen, groups, opts)

              true ->
                with {:ok, resolved, terminal, _depth} <-
                       resolve_reference(document, ref, %{}, 0, opts),
                     :ok <- check_stream_membership(document, terminal, resolved, opts) do
                  check_layer_dependencies(
                    [resolved | rest],
                    document,
                    MapSet.put(seen, ref),
                    groups,
                    opts
                  )
                end
            end

          dictionary when is_map(dictionary) ->
            preserve = opts[:preserve_layers]

            with {:ok, type} when type != {:name, "OCG"} and (preserve or type != {:name, "OCMD"}) <-
                   resolve(document, dictionary["Type"], opts) do
              check_layer_dependencies(
                Map.values(dictionary) ++ rest,
                document,
                seen,
                groups,
                opts
              )
            else
              {:ok, _} -> layer_import_error()
              {:error, _} = error -> error
            end

          array when is_list(array) ->
            check_layer_dependencies(array ++ rest, document, seen, groups, opts)

          _ ->
            check_layer_dependencies(rest, document, seen, groups, opts)
        end
    end
  end

  # ISO 32000-1, 8.11.3.3: /OC denotes membership on annotations and on
  # Form and Image XObjects. Elsewhere it can be an author-chosen name.
  defp check_stream_membership(document, ref, dictionary, opts) do
    case dictionary do
      %{"OC" => _, "Subtype" => subtype} ->
        with {:ok, subtype} <- resolve(document, subtype, opts) do
          if subtype in [{:name, "Form"}, {:name, "Image"}] and
               match?(%{stream: stream} when is_binary(stream), document.objects[ref]) do
            check_artwork_membership(document, dictionary, opts)
          else
            :ok
          end
        end

      _ ->
        :ok
    end
  end

  defp check_artwork_membership(document, dictionary, opts) do
    if is_map(dictionary) and Map.has_key?(dictionary, "OC") do
      preserve = opts[:preserve_layers]

      with {:ok, membership} <- resolve(document, dictionary["OC"], opts) do
        case membership do
          nil ->
            :ok

          %{"Type" => type} when preserve ->
            with {:ok, name} <- resolve(document, type, opts) do
              if name in [{:name, "OCG"}, {:name, "OCMD"}], do: :ok, else: layer_import_error()
            end

          _ ->
            layer_import_error()
        end
      end
    else
      :ok
    end
  end

  defp layer_import_error do
    error(
      :optional_content,
      :unsupported_pdf_feature,
      "page import cannot preserve layer visibility from the source catalog's OCProperties",
      []
    )
  end

  @doc "Resolves a link's explicit destination or local GoTo action, treating a PDF null as absent."
  @spec link_destination(document(), map()) ::
          :none
          | {:ok, {:destination | {:action, map()}, value()}}
          | {:error, {atom(), Diagnostics.diagnostic()}}
  def link_destination(document, annotation) do
    with {:ok, nil} <- optional_entry(document, annotation, "Dest", nil),
         {:ok, action} <- optional_entry(document, annotation, "A", nil) do
      case action do
        nil ->
          :none

        action when is_map(action) ->
          case resolved_name?(document, Map.get(action, "S"), "GoTo") do
            true ->
              with {:ok, target} <- resolve(document, Map.get(action, "D")) do
                {:ok, {{:action, action}, target}}
              end

            false ->
              :none

            error ->
              error
          end

        _ ->
          error(:annotations, :invalid_pdf_input, "link action must resolve to a dictionary", [])
      end
    else
      {:ok, destination} -> {:ok, {:destination, destination}}
      {:error, _} = error -> error
    end
  end

  @doc "Checks whether a direct or indirect value resolves to the expected PDF name."
  @spec named?(document(), value(), binary()) :: boolean()
  def named?(document, value, expected) do
    resolved_name?(document, value, expected) == true
  end

  @doc false
  @spec resolved_name?(document(), value(), binary()) :: boolean() | {:error, {atom(), map()}}
  def resolved_name?(document, value, expected) do
    case value do
      {:ref, _} ->
        with {:ok, resolved} <- resolve(document, value), do: named?(resolved, expected)

      value ->
        named?(value, expected)
    end
  end

  @doc """
  Resolves an optional dictionary entry, applying its default after resolving PDF null.
  Null operands inside arrays and required values retain their original semantics.
  """
  @spec optional_entry(document(), map(), binary(), value(), [
          diagnostic_option() | {:missing_reference, :null}
        ]) ::
          {:ok, value()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def optional_entry(document, dictionary, key, default, opts \\ []) do
    with {:ok, value} <- resolve(document, Map.get(dictionary, key), opts) do
      {:ok, if(is_nil(value), do: default, else: value)}
    end
  end

  @doc """
  Resolves a value and requires the resulting semantic value to be a dictionary.
  """
  @spec dictionary(document(), value(), [diagnostic_option()]) ::
          {:ok, map()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def dictionary(document, value, opts \\ []) do
    with {:ok, resolved} <- resolve(document, value, opts),
         true <- is_map(resolved) do
      {:ok, resolved}
    else
      false -> error(:resolution, :invalid_pdf_input, "expected a PDF dictionary", opts)
      {:error, _} = resolution_error -> resolution_error
    end
  end

  @doc """
  Resolves a page's Contents value into an ordered list of validated stream references.
  Accepts an absent value, a stream reference, or a direct or indirect stream array.
  """
  @spec content_references(document(), map(), [diagnostic_option()]) ::
          {:ok, [value()]} | {:error, {atom(), Diagnostics.diagnostic()}}
  def content_references(document, dictionary, opts \\ []) do
    value = Map.get(dictionary, "Contents")

    with {:ok, resolved} <- resolve(document, value, opts) do
      references =
        case resolved do
          nil -> []
          references when is_list(references) -> references
          _ -> [value]
        end

      case Enum.all?(references, &match?({:ref, _}, &1)) do
        true ->
          references
          |> Enum.reduce_while({:ok, []}, fn reference, {:ok, streams} ->
            case validate_stream(document, reference, opts) do
              {:ok, stream} -> {:cont, {:ok, [{:ref, stream.ref} | streams]}}
              {:error, _} = stream_error -> {:halt, stream_error}
            end
          end)
          |> case do
            {:ok, streams} -> {:ok, Enum.reverse(streams)}
            {:error, _} = stream_error -> stream_error
          end

        false ->
          error(
            :content,
            :invalid_pdf_input,
            "page Contents must be a stream reference or an array of stream references",
            opts
          )
      end
    end
  end

  @doc """
  Resolves a dictionary and returns one of its values.
  """
  @spec fetch(document(), value(), binary(), [diagnostic_option()]) ::
          {:ok, value()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def fetch(document, dictionary_value, key, opts \\ []) do
    case key do
      key when is_binary(key) ->
        with {:ok, dictionary} <- dictionary(document, dictionary_value, opts) do
          {:ok, Map.get(dictionary, key)}
        end

      _ ->
        error(:resolution, :invalid_pdf_input, "dictionary key must be a binary", opts)
    end
  end

  @doc """
  Resolves and validates an indirect stream and its declared byte length.

  This validates structure shared by PDF-consuming operations but does not
  decode operation-specific filters.
  """
  @spec validate_stream(document(), value(), [diagnostic_option()]) ::
          {:ok, stream_context()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_stream(document, value, opts \\ []) do
    with_reference_resolution(opts, fn opts ->
      case value do
        {:ref, ref} ->
          with {:ok, stream_ref, object} <- resolve_stream_object(document, ref, opts),
               %{value: dictionary, stream: stream} <- object,
               true <- is_map(dictionary) and is_binary(stream),
               :ok <- validate_stream_length(stream, dictionary, document, stream_ref, opts) do
            {:ok, %{ref: stream_ref, dictionary: dictionary, stream: stream}}
          else
            false ->
              error(:stream, :invalid_pdf_input, "object is not a stream", opts, object: ref)

            {:error, _} = stream_error ->
              stream_error
          end

        _ ->
          error(:stream, :invalid_pdf_input, "stream must be an indirect object", opts)
      end
    end)
  end

  @doc """
  Resolves a stream and prepares its semantic filter chain for byte decoding.

  The returned filter names are canonical and their parameters have validated
  predictor dimensions and LZW settings. Encoded-byte integrity and resource
  limits remain the reader's responsibility.
  """
  @spec prepare_decoded_stream(document(), value(), [diagnostic_option()]) ::
          {:ok, stream_context()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_decoded_stream(document, value, opts \\ []) do
    with_reference_resolution(opts, fn opts ->
      with {:ok, stream_context} <- validate_stream(document, value, opts) do
        prepare_stream_filters(document, stream_context, opts)
      end
    end)
  end

  @doc false
  @spec prepare_stream_filters(document(), stream_context(), [diagnostic_option()]) ::
          {:ok, stream_context()} | {:error, Diagnostics.detailed_error()}
  def prepare_stream_filters(document, stream_context, opts) do
    with {:ok, filter_value} <- resolve(document, stream_context.dictionary["Filter"], opts),
         {:ok, parameter_value} <-
           resolve(document, stream_context.dictionary["DecodeParms"], opts),
         {:ok, filters} <- filter_names(filter_value, opts),
         {:ok, parameters} <- filter_parameters(document, parameter_value, length(filters), opts),
         {:ok, filters} <- prepare_filters(Enum.zip(filters, parameters), opts) do
      {:ok, Map.put(stream_context, :filters, filters)}
    end
  end

  @doc false
  @spec valid_number?(term()) :: boolean()
  def valid_number?(value) do
    is_number(value) and abs(value) <= Limits.get(:max_numeric_magnitude)
  end

  @doc false
  @spec float_number(term()) :: {:ok, float()} | :error
  def float_number(value) do
    if valid_number?(value) do
      try do
        {:ok, value * 1.0}
      rescue
        ArithmeticError -> :error
      end
    else
      :error
    end
  end

  @doc "Checks derived PDF geometry for representable operands and shared output number bounds."
  @spec validate_geometry_numbers([number()]) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_geometry_numbers(values) do
    Enum.reduce_while(values, :ok, fn value, :ok ->
      case float_number(value) do
        {:ok, _} ->
          case validate_serialized_number(value) do
            :ok -> {:cont, :ok}
            error -> {:halt, error}
          end

        :error ->
          {:halt,
           Diagnostics.error(
             :geometry,
             :invalid_pdf_input,
             "PDF geometry must be representable within max_numeric_magnitude",
             module: __MODULE__
           )}
      end
    end)
  end

  @doc "Composes validator-admitted six-value PDF matrices without rounding their operands."
  @spec multiply_matrices([number()], [number()]) :: [number()]
  def multiply_matrices(left, right) do
    case {left, right} do
      {[a, b, c, d, e, f], [a2, b2, c2, d2, e2, f2]} ->
        [
          a * a2 + c * b2,
          b * a2 + d * b2,
          a * c2 + c * d2,
          b * c2 + d * d2,
          a * e2 + c * f2 + e,
          b * e2 + d * f2 + f
        ]
    end
  end

  @doc """
  Resolves a fixed-length array whose elements must all be numbers.

  Operation validators can use this helper for page rectangles, matrices, and
  other shared PDF number-array structures.
  """
  @spec number_array(document(), value(), non_neg_integer(), [diagnostic_option()]) ::
          {:ok, [number()]} | {:error, {atom(), Diagnostics.diagnostic()}}
  def number_array(document, value, expected_length, opts \\ []) do
    with_reference_resolution(opts, fn opts ->
      with {:ok, values} <- resolve(document, value, opts),
           true <- is_list(values) and length(values) == expected_length do
        values
        |> Enum.reduce_while({:ok, []}, fn item, {:ok, numbers} ->
          case resolve(document, item, opts) do
            {:ok, number} ->
              case valid_number?(number) do
                true -> {:cont, {:ok, [number | numbers]}}
                false -> {:halt, :invalid}
              end

            {:error, _} = resolution_error ->
              {:halt, resolution_error}
          end
        end)
        |> case do
          {:ok, numbers} -> {:ok, Enum.reverse(numbers)}
          :invalid -> error(:validation, :invalid_pdf_input, "expected a PDF number array", opts)
          {:error, _} = resolution_error -> resolution_error
        end
      else
        false -> error(:validation, :invalid_pdf_input, "expected a PDF number array", opts)
        {:error, _} = resolution_error -> resolution_error
      end
    end)
  end

  defp filter_names(value, opts) do
    names =
      case value do
        nil ->
          {:ok, []}

        {:name, filter} ->
          {:ok, [filter]}

        filters when is_list(filters) ->
          case Enum.all?(filters, &match?({:name, _}, &1)) do
            true -> {:ok, Enum.map(filters, fn {:name, filter} -> filter end)}
            false -> :error
          end

        _ ->
          :error
      end

    case names do
      {:ok, names} -> {:ok, names}
      :error -> error(:filter, :invalid_pdf_input, "Filter is malformed", opts)
    end
  end

  defp filter_parameters(document, parameters, count, opts) do
    case parameters do
      nil ->
        {:ok, List.duplicate(nil, count)}

      parameters when is_map(parameters) and count == 1 ->
        {:ok, [parameters]}

      parameters when is_list(parameters) and length(parameters) == count ->
        parameters
        |> Enum.reduce_while({:ok, []}, fn parameter, {:ok, resolved} ->
          case resolve(document, parameter, opts) do
            {:ok, parameter} when is_map(parameter) or is_nil(parameter) ->
              {:cont, {:ok, [parameter | resolved]}}

            _ ->
              {:halt, error(:filter, :invalid_pdf_input, "DecodeParms array is malformed", opts)}
          end
        end)
        |> case do
          {:ok, resolved} -> {:ok, Enum.reverse(resolved)}
          {:error, _} = parameter_error -> parameter_error
        end

      _ ->
        error(:filter, :invalid_pdf_input, "DecodeParms does not match Filter", opts)
    end
  end

  defp prepare_filters(filters, opts) do
    Enum.reduce_while(filters, {:ok, []}, fn {filter, parameters}, {:ok, prepared} ->
      canonical =
        case filter do
          filter when filter in ["FlateDecode", "Fl"] -> "FlateDecode"
          filter when filter in ["ASCIIHexDecode", "AHx"] -> "ASCIIHexDecode"
          filter when filter in ["ASCII85Decode", "A85"] -> "ASCII85Decode"
          filter when filter in ["RunLengthDecode", "RL"] -> "RunLengthDecode"
          filter when filter in ["LZWDecode", "LZW"] -> "LZWDecode"
          _ -> nil
        end

      case canonical do
        nil ->
          {:halt,
           error(
             :filter,
             :unsupported_pdf_feature,
             "unsupported PDF stream filter #{filter}",
             opts
           )}

        canonical ->
          parameters = parameters || %{}
          predictor = Map.get(parameters, "Predictor", 1)
          colors = Map.get(parameters, "Colors", 1)
          bits = Map.get(parameters, "BitsPerComponent", 8)
          columns = Map.get(parameters, "Columns", 1)
          early_change = Map.get(parameters, "EarlyChange", 1)

          cond do
            predictor not in [1, 2, 10, 11, 12, 13, 14, 15] ->
              {:halt,
               error(:filter, :unsupported_pdf_feature, "unsupported stream predictor", opts)}

            not is_integer(colors) or colors <= 0 or bits not in [1, 2, 4, 8, 16] or
              not is_integer(columns) or columns <= 0 ->
              {:halt,
               error(:filter, :invalid_pdf_input, "predictor dimensions are invalid", opts)}

            canonical == "LZWDecode" and early_change not in [0, 1] ->
              {:halt, error(:filter, :invalid_pdf_input, "LZW EarlyChange must be 0 or 1", opts)}

            true ->
              normalized = %{
                "Predictor" => predictor,
                "Colors" => colors,
                "BitsPerComponent" => bits,
                "Columns" => columns,
                "EarlyChange" => early_change
              }

              {:cont, {:ok, [%{name: canonical, parameters: normalized} | prepared]}}
          end
      end
    end)
    |> case do
      {:ok, prepared} -> {:ok, Enum.reverse(prepared)}
      {:error, _} = filter_error -> filter_error
    end
  end

  defp walk_page_tree(
         document,
         page_ref,
         expected_parent,
         inherited,
         ancestors,
         traversal,
         depth,
         opts
       ) do
    initial_ref = reference_identity(page_ref)

    with {:ok, ref, dictionary} <- referenced_dictionary(document, initial_ref, opts) do
      cond do
        Map.has_key?(ancestors, ref) ->
          error(:page_tree, :invalid_pdf_input, "page tree contains a cycle", opts, object: ref)

        Map.has_key?(traversal.seen, ref) ->
          error(
            :page_tree,
            :invalid_pdf_input,
            "page tree contains a duplicate reference",
            opts,
            object: ref
          )

        depth >= Limits.get(:max_depth) ->
          error(:limits, :resource_limit_exceeded, "PDF page tree depth exceeds the limit", opts,
            object: ref
          )

        traversal.page_count >= Limits.get(:max_pages) ->
          error(:limits, :resource_limit_exceeded, "PDF page count exceeds the limit", opts)

        true ->
          with {:ok, traversal} <-
                 validate_page_tree_parent(
                   document,
                   dictionary,
                   ref,
                   expected_parent,
                   traversal,
                   opts
                 ),
               {:ok, type} <- resolve(document, Map.get(dictionary, "Type"), opts) do
            inherited = inherit_page_values(dictionary, ref, inherited)
            ancestors = Map.put(ancestors, ref, true)
            traversal = %{traversal | seen: Map.put(traversal.seen, ref, true)}

            case type do
              {:name, "Page"} ->
                page = %{
                  ref: ref,
                  dictionary: dictionary,
                  resources: inherited_value(inherited, "Resources"),
                  rotate: inherited_value(inherited, "Rotate"),
                  media_box: inherited_value(inherited, "MediaBox"),
                  crop_box: inherited_value(inherited, "CropBox"),
                  inherited: inherited
                }

                traversal = %{
                  traversal
                  | pages: [page | traversal.pages],
                    page_count: traversal.page_count + 1
                }

                {:ok, traversal, 1}

              {:name, "Pages"} ->
                with {:ok, declared_count} <- page_tree_count(document, dictionary, ref, opts),
                     {:ok, kids} <- page_tree_kids(document, dictionary, opts),
                     {:ok, traversal, actual_count} <-
                       walk_kids(
                         document,
                         kids,
                         inherited,
                         ancestors,
                         traversal,
                         ref,
                         depth + 1,
                         opts
                       ),
                     :ok <- validate_page_tree_count(declared_count, actual_count, ref, opts) do
                  {:ok, traversal, actual_count}
                end

              _ ->
                error(:page_tree, :invalid_pdf_input, "page tree node has an invalid Type", opts,
                  object: ref
                )
            end
          end
      end
    end
  end

  defp walk_kids(document, kids, inherited, ancestors, traversal, parent_ref, depth, opts) do
    Enum.reduce_while(
      kids,
      {:ok, traversal, 0},
      fn kid, {:ok, traversal, descendant_count} ->
        case reference_identity(kid) do
          nil ->
            {:halt,
             error(
               :page_tree,
               :invalid_pdf_input,
               "Pages Kids array contains a non-reference",
               opts
             )}

          _ref ->
            case walk_page_tree(
                   document,
                   kid,
                   parent_ref,
                   inherited,
                   ancestors,
                   traversal,
                   depth,
                   opts
                 ) do
              {:ok, traversal, child_count} ->
                {:cont, {:ok, traversal, descendant_count + child_count}}

              {:error, _} = page_error ->
                {:halt, page_error}
            end
        end
      end
    )
  end

  defp page_tree_kids(document, dictionary, opts) do
    with {:ok, kids} <- resolve(document, Map.get(dictionary, "Kids"), opts),
         true <- is_list(kids) do
      {:ok, kids}
    else
      false ->
        error(:page_tree, :invalid_pdf_input, "Pages node is missing a valid Kids array", opts)

      {:error, _} = resolution_error ->
        resolution_error
    end
  end

  defp page_tree_count(document, dictionary, ref, opts) do
    case resolve(document, Map.get(dictionary, "Count"), opts) do
      {:ok, count} when is_integer(count) and count >= 0 ->
        {:ok, count}

      _ ->
        error(:page_tree, :invalid_pdf_input, "Pages node is missing a valid Count", opts,
          object: ref
        )
    end
  end

  defp validate_page_tree_parent(
         document,
         dictionary,
         ref,
         expected_parent,
         traversal,
         opts
       ) do
    case expected_parent do
      nil ->
        case Map.get(dictionary, "Parent") do
          nil ->
            {:ok, traversal}

          _parent ->
            error(
              :page_tree,
              :invalid_pdf_input,
              "page tree root must not declare Parent",
              opts,
              object: ref
            )
        end

      expected_parent ->
        case Map.get(dictionary, "Parent") do
          {:ref, parent_ref} ->
            case resolve_reference(document, parent_ref, %{}, 0, opts) do
              {:ok, _parent, ^expected_parent, _chain_depth} ->
                {:ok, traversal}

              {:error, {:resource_limit_exceeded, _diagnostic}} = limit_error ->
                limit_error

              _ ->
                error(
                  :page_tree,
                  :invalid_pdf_input,
                  "page tree node Parent does not match its containing Pages node",
                  opts,
                  object: ref
                )
            end

          nil ->
            error(
              :page_tree,
              :invalid_pdf_input,
              "page tree node is missing its required Parent",
              opts,
              object: ref
            )

          _parent ->
            error(
              :page_tree,
              :invalid_pdf_input,
              "page tree node has a malformed Parent",
              opts,
              object: ref
            )
        end
    end
  end

  defp validate_page_tree_count(declared_count, actual_count, ref, opts) do
    case declared_count == actual_count do
      true ->
        :ok

      false ->
        error(
          :page_tree,
          :invalid_pdf_input,
          "Pages node Count #{declared_count} does not match #{actual_count} descendant pages",
          opts,
          object: ref
        )
    end
  end

  defp inherit_page_values(dictionary, ref, inherited) do
    Enum.reduce(@inheritable_page_keys, inherited, fn key, inherited ->
      case Map.get(dictionary, key) do
        nil -> inherited
        value -> Map.put(inherited, key, %{value: value, source_ref: ref})
      end
    end)
  end

  defp valid_object_zero_entry?(entry, size) do
    case entry do
      {:free, next, 65_535} when is_integer(next) and next >= 0 and next < size -> true
      _ -> false
    end
  end

  defp valid_xref_entry?(entry, pdf, size) do
    case entry do
      :unavailable ->
        true

      {:free, next, generation}
      when is_integer(next) and is_integer(generation) ->
        next >= 0 and next < size and generation in 0..65_535

      {:uncompressed, offset, generation}
      when is_integer(offset) and is_integer(generation) ->
        offset >= 0 and offset < byte_size(pdf) and generation in 0..65_535

      {:compressed, object_stream, index}
      when is_integer(object_stream) and is_integer(index) ->
        object_stream > 0 and object_stream < size and index >= 0

      _ ->
        false
    end
  end

  defp inherited_value(inherited, key) do
    case Map.get(inherited, key) do
      nil -> nil
      %{value: value} -> value
    end
  end

  defp required_reference(dictionary, key, opts) do
    case Map.get(dictionary, key) do
      {:ref, _ref} = reference -> {:ok, reference}
      _ -> error(:page_tree, :invalid_pdf_input, "required #{key} reference is missing", opts)
    end
  end

  @doc false
  @spec with_reference_resolution(keyword(), (keyword() -> result)) :: result when result: var
  def with_reference_resolution(opts, operation) do
    NativeElixirPdfUtilities.Validators.ResourceBudgetValidator.with_budget(fn ->
      case Keyword.fetch(opts, @reference_resolution_option) do
        {:ok, _resolution} ->
          operation.(opts)

        :error ->
          cache = :ets.new(__MODULE__, [:set, :private])
          resolution = %{cache: cache}

          try do
            operation.(Keyword.put(opts, @reference_resolution_option, resolution))
          after
            :ets.delete(cache)
          end
      end
    end)
  end

  defp reserve_reference_work(ref, opts) do
    case NativeElixirPdfUtilities.Validators.ResourceBudgetValidator.reserve(
           :max_work,
           1,
           :limits,
           operation: :read,
           module: Reader
         ) do
      :ok ->
        :ok

      {:error, {reason, diagnostic}} ->
        error(:limits, reason, diagnostic.message, opts, object: ref)
    end
  end

  defp cached_reference(document, ref, opts) do
    %{cache: cache} = Keyword.fetch!(opts, @reference_resolution_option)

    case :ets.lookup(cache, ref) do
      [{^ref, terminal_ref, chain_depth}] ->
        {:ok, %{value: value}} = fetch_object_record(document, terminal_ref)
        {:ok, value, terminal_ref, chain_depth}

      [] ->
        :missing
    end
  end

  defp cache_reference(ref, terminal_ref, chain_depth, opts) do
    %{cache: cache} = Keyword.fetch!(opts, @reference_resolution_option)
    true = :ets.insert(cache, {ref, terminal_ref, chain_depth})
    :ok
  end

  defp resolve_reference(document, ref, seen, depth, opts) do
    cond do
      not valid_ref?(ref) ->
        error(:resolution, :invalid_pdf_input, "indirect reference is malformed", opts)

      Map.has_key?(seen, ref) ->
        error(:resolution, :invalid_pdf_input, "indirect reference chain contains a cycle", opts,
          object: ref
        )

      depth >= Limits.get(:max_depth) ->
        error(
          :limits,
          :resource_limit_exceeded,
          "indirect reference chain depth exceeds the limit",
          opts,
          object: ref
        )

      true ->
        with :ok <- reserve_reference_work(ref, opts) do
          case cached_reference(document, ref, opts) do
            {:ok, value, terminal_ref, chain_depth} ->
              case depth + chain_depth < Limits.get(:max_depth) do
                true ->
                  {:ok, value, terminal_ref, chain_depth}

                false ->
                  error(
                    :limits,
                    :resource_limit_exceeded,
                    "indirect reference chain depth exceeds the limit",
                    opts,
                    object: ref
                  )
              end

            :missing ->
              case fetch_object_record(document, ref) do
                {:ok, %{value: {:ref, next_ref}}} ->
                  case resolve_reference(
                         document,
                         next_ref,
                         Map.put(seen, ref, true),
                         depth + 1,
                         opts
                       ) do
                    {:ok, value, terminal_ref, chain_depth} ->
                      chain_depth = chain_depth + 1
                      cache_reference(ref, terminal_ref, chain_depth, opts)
                      {:ok, value, terminal_ref, chain_depth}

                    failure ->
                      failure
                  end

                {:ok, %{value: value}} ->
                  cache_reference(ref, ref, 0, opts)
                  {:ok, value, ref, 0}

                {:ok, _object} ->
                  error(
                    :resolution,
                    :invalid_pdf_input,
                    "indirect object record is malformed",
                    opts,
                    object: ref
                  )

                :missing ->
                  # ISO 32000-1, 7.3.10. A missing optional value must never
                  # enter the cache used by required references.
                  if Keyword.get(opts, :missing_reference) == :null do
                    :optional_null
                  else
                    error(
                      :resolution,
                      :invalid_pdf_input,
                      "indirect object reference is missing",
                      opts,
                      object: ref
                    )
                  end

                :malformed_document ->
                  error(
                    :resolution,
                    :invalid_pdf_input,
                    "parsed PDF document object table is malformed",
                    opts
                  )
              end
          end
        end
    end
  end

  defp referenced_dictionary(document, ref, opts) do
    with {:ok, resolved, terminal_ref, _chain_depth} <-
           resolve_reference(document, ref, %{}, 0, opts),
         true <- is_map(resolved) do
      {:ok, terminal_ref, resolved}
    else
      false -> error(:resolution, :invalid_pdf_input, "expected a PDF dictionary", opts)
      {:error, _} = resolution_error -> resolution_error
    end
  end

  defp resolve_stream_object(document, ref, opts) do
    case valid_ref?(ref) do
      true ->
        with {:ok, _value, stream_ref, _chain_depth} <-
               resolve_reference(document, ref, %{}, 0, opts) do
          case fetch_object_record(document, stream_ref) do
            {:ok, %{stream: stream} = object} when is_binary(stream) ->
              {:ok, stream_ref, object}

            {:ok, %{stream: _stream}} ->
              error(:stream, :invalid_pdf_input, "object is not a stream", opts,
                object: stream_ref
              )

            {:ok, _object} ->
              error(:stream, :invalid_pdf_input, "stream object record is malformed", opts,
                object: stream_ref
              )
          end
        else
          {:error,
           {:invalid_pdf_input,
            %{stage: :resolution, message: "indirect object record is malformed; object " <> _}}} ->
            error(:stream, :invalid_pdf_input, "stream object record is malformed", opts,
              object: ref
            )

          {:error, _} = resolution_error ->
            resolution_error
        end

      false ->
        error(:resolution, :invalid_pdf_input, "indirect stream reference is malformed", opts)
    end
  end

  defp fetch_object_record(document, ref) do
    case document do
      %{objects: objects} when is_map(objects) ->
        case Map.fetch(objects, ref) do
          {:ok, object} ->
            {:ok, object}

          :error ->
            case document do
              %{xref: xref} when is_map_key(xref, elem(ref, 0)) ->
                if Map.fetch!(xref, elem(ref, 0)) == :unavailable,
                  do: {:ok, %{value: nil, stream: nil}},
                  else: :missing

              _ ->
                :missing
            end
        end

      _ ->
        :malformed_document
    end
  end

  defp validate_stream_length(stream, dictionary, document, ref, opts) do
    case Map.get(dictionary, "Length") do
      length when is_integer(length) and length == byte_size(stream) ->
        :ok

      {:ref, _} = length_ref ->
        with {:ok, length} <- resolve(document, length_ref, opts),
             true <- is_integer(length) and length == byte_size(stream) do
          :ok
        else
          _ ->
            error(:stream, :invalid_pdf_input, "stream length does not match stream bytes", opts,
              object: ref
            )
        end

      _ ->
        error(:stream, :invalid_pdf_input, "stream has an invalid Length", opts, object: ref)
    end
  end

  defp reference_identity(value) do
    case value do
      {:ref, ref} -> ref
      _ -> nil
    end
  end

  defp valid_ref?(ref) do
    case ref do
      {object, generation}
      when is_integer(object) and object >= 0 and is_integer(generation) and generation >= 0 ->
        true

      _ ->
        false
    end
  end

  defp named?(value, expected) do
    case value do
      {:name, name} -> name == expected
      _ -> false
    end
  end

  defp error(stage, reason, message, opts, details \\ []) do
    message =
      Enum.reduce(details, message, fn detail, message ->
        case detail do
          {:object, {object, generation}} -> "#{message}; object #{object} #{generation}"
        end
      end)

    Diagnostics.error(stage, reason, message, opts)
  end
end
