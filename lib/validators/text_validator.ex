defmodule NativeElixirPdfUtilities.Validators.TextValidator do
  @moduledoc """
  Text-extraction validation and preparation for parsed PDF documents.

  The validator consumes a shared PDF validation context, validates effective
  page geometry and content-stream references, decodes the streams once, and
  converts content syntax into operation instructions. The extractor consumes
  those prepared values instead of reopening page dictionaries or tokenizing
  content independently.
  """

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Limits
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.Tokenizer
  alias NativeElixirPdfUtilities.Validators.PdfValidator
  alias NativeElixirPdfUtilities.Validators.TextResourceValidator

  @validated_operators ~w(q Q cm gs BT ET Tf Tm Td TD T* TL Tc Tw Tz Tr Ts Tj TJ ' " Do BMC BDC EMC)
  @text_showing_operators ~w(Tj TJ ' ")
  @typedoc "A validated content instruction with operands in source order."
  @type instruction :: %{required(:operator) => binary(), required(:operands) => [term()]}

  @typedoc false
  @type instruction_cache_key :: PdfValidator.ref() | {:contents, [PdfValidator.ref()]}

  @typedoc "One page prepared for strict text extraction."
  @type page_context :: %{
          required(:number) => pos_integer(),
          required(:ref) => PdfValidator.ref(),
          required(:media_box) => [number()],
          required(:rotation) => integer(),
          required(:resources) => PdfValidator.value(),
          required(:contents) => [[instruction()]]
        }

  @typedoc false
  @type preparation_context :: %{
          required(:source_version) => PdfValidator.version() | nil,
          required(:stream_refs) => %{optional(PdfValidator.value()) => PdfValidator.ref()},
          required(:decoded_streams) => %{optional(PdfValidator.ref()) => binary()},
          required(:instructions) => %{
            optional(instruction_cache_key()) => [instruction()]
          },
          required(:prepared_fonts) => map(),
          required(:predefined_cmaps) => map(),
          required(:font_encodings) => map(),
          required(:cid_metrics) => map(),
          required(:font_work) => non_neg_integer(),
          required(:parsed_tokens) => non_neg_integer(),
          required(:parsed_values) => non_neg_integer(),
          required(:extracted_bytes) => non_neg_integer(),
          required(:cmap_work) => non_neg_integer(),
          required(:cmap_bytes) => non_neg_integer(),
          required(:decoded_bytes) => non_neg_integer(),
          required(:parsed_instructions) => non_neg_integer(),
          required(:stream_uses) => non_neg_integer(),
          required(:instruction_uses) => non_neg_integer(),
          required(:form_expansions) => non_neg_integer()
        }

  @typedoc false
  @type preparation_stats :: %{
          required(:unique_streams) => non_neg_integer(),
          required(:decoded_bytes) => non_neg_integer(),
          required(:parsed_instructions) => non_neg_integer(),
          required(:stream_uses) => non_neg_integer(),
          required(:instruction_uses) => non_neg_integer(),
          required(:form_expansions) => non_neg_integer()
        }

  @typedoc "A text-specific context prepared from the shared PDF context."
  @type context :: %{
          required(:document) => PdfValidator.document(),
          required(:pages) => [page_context()],
          required(:preparation_stats) => preparation_stats()
        }

  @typedoc "A validated public text-extraction request."
  @type request :: %{
          required(:pdf) => binary(),
          required(:options) => %{
            optional(:layout) => boolean(),
            optional(:order) => atom(),
            optional(:actual_text) => boolean()
          }
        }

  @doc """
  Validates and normalizes a public text-extraction request.
  """
  @spec validate_request(term(), term(), :extract | :extract_spans) ::
          {:ok, request()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_request(pdf, opts, operation) do
    case {pdf, opts, operation} do
      {pdf, opts, :extract} when is_binary(pdf) and is_list(opts) ->
        case Keyword.keyword?(opts) do
          true ->
            unknown =
              opts |> Keyword.keys() |> Enum.reject(&(&1 in [:layout, :password])) |> Enum.uniq()

            layout = Keyword.get(opts, :layout, true)

            cond do
              unknown != [] ->
                error(
                  :options,
                  :invalid_options,
                  "extract options contain unsupported keys: #{inspect(Enum.sort(unknown))}",
                  operation: operation
                )

              not is_boolean(layout) ->
                error(:options, :invalid_options, "layout option must be a boolean",
                  operation: operation
                )

              true ->
                {:ok, put_password(%{pdf: pdf, options: %{layout: layout}}, opts)}
            end

          false ->
            error(:options, :invalid_options, "extract options must be a keyword list",
              operation: operation
            )
        end

      {pdf, opts, :extract_spans} when is_binary(pdf) and is_list(opts) ->
        case Keyword.keyword?(opts) do
          true ->
            unknown =
              opts
              |> Keyword.keys()
              |> Enum.reject(&(&1 in [:order, :actual_text, :password]))
              |> Enum.uniq()

            order = Keyword.get(opts, :order, :source)
            actual_text = Keyword.get(opts, :actual_text, false)

            cond do
              unknown != [] ->
                error(
                  :options,
                  :invalid_options,
                  "extract span options contain an unknown option",
                  operation: operation
                )

              order not in [:source, :visual] ->
                error(:options, :invalid_options, "span order must be :source or :visual",
                  operation: operation
                )

              not is_boolean(actual_text) ->
                error(:options, :invalid_options, "actual_text option must be a boolean",
                  operation: operation
                )

              true ->
                {:ok,
                 put_password(
                   %{pdf: pdf, options: %{order: order, actual_text: actual_text}},
                   opts
                 )}
            end

          false ->
            error(:options, :invalid_options, "extract span options must be a keyword list",
              operation: operation
            )
        end

      {_pdf, _opts, operation} when operation in [:extract, :extract_spans] ->
        error(:input, :invalid_pdf_input, "PDF input must be a binary", operation: operation)

      _ ->
        error(:input, :invalid_pdf_input, "text extraction request is malformed")
    end
  end

  @doc """
  Validates a public file-extraction path before file access.
  """
  @spec validate_path(term(), atom()) ::
          {:ok, String.t()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_path(path, operation) do
    case {path, operation} do
      {path, operation} when is_binary(path) and is_atom(operation) ->
        {:ok, path}

      {_path, operation} when is_atom(operation) ->
        error(:file, :invalid_path, "path must be a string", operation: operation)

      _ ->
        error(:file, :invalid_path, "file extraction request is malformed")
    end
  end

  @doc "Admits the complete extracted UTF-8 output through the indicated page."
  @spec validate_output_size(non_neg_integer(), pos_integer()) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_output_size(bytes, page_number) do
    if bytes <= Limits.get(:max_output_bytes),
      do: :ok,
      else:
        resource_limit_error(
          "extracted text including separators exceeds max_output_bytes",
          page_number
        )
  end

  @doc false
  @spec validate_layout_whitespace([{pos_integer(), non_neg_integer()}]) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_layout_whitespace(page_whitespace) do
    case is_list(page_whitespace) do
      true ->
        page_whitespace
        |> Enum.reduce_while({:ok, 0}, fn page_entry, {:ok, total} ->
          case page_entry do
            {page_number, whitespace_bytes}
            when is_integer(page_number) and page_number > 0 and
                   is_integer(whitespace_bytes) and whitespace_bytes >= 0 ->
              total = total + whitespace_bytes

              case total <= Limits.get(:max_output_bytes) do
                true ->
                  {:cont, {:ok, total}}

                false ->
                  {:halt,
                   resource_limit_error(
                     "reconstructed layout whitespace exceeds the limit",
                     page_number
                   )}
              end

            _ ->
              {:halt,
               error(
                 :text_validation,
                 :invalid_pdf_input,
                 "layout whitespace projection is malformed"
               )}
          end
        end)
        |> case do
          {:ok, _total} -> :ok
          {:error, _} = validation_error -> validation_error
        end

      false ->
        error(
          :text_validation,
          :invalid_pdf_input,
          "layout whitespace projection is malformed"
        )
    end
  end

  @doc """
  Prepares all resolved pages and their content streams for text extraction.
  """
  @spec prepare(PdfValidator.context()) ::
          {:ok, context()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare(pdf_context) do
    case pdf_context do
      %{document: document, pages: pages} ->
        pages
        |> Enum.with_index(1)
        |> Enum.reduce_while(
          {:ok, [], new_preparation_context(get_in(pdf_context, [:declaration, :version]))},
          fn {page, page_number}, {:ok, prepared_pages, preparation_context} ->
            case prepare_page(document, page, page_number, preparation_context) do
              {:ok, prepared, preparation_context} ->
                {:cont, {:ok, [prepared | prepared_pages], preparation_context}}

              {:error, _} = page_error ->
                {:halt, page_error}
            end
          end
        )
        |> case do
          {:ok, prepared_pages, preparation_context} ->
            {:ok,
             %{
               document: document,
               pages: Enum.reverse(prepared_pages),
               preparation_stats: preparation_stats(preparation_context)
             }}

          {:error, _} = preparation_error ->
            preparation_error
        end

      _ ->
        error(:text_validation, :invalid_pdf_input, "shared PDF validation context is malformed")
    end
  end

  @doc false
  @spec new_preparation_context() :: preparation_context()
  @spec new_preparation_context(PdfValidator.version() | nil) :: preparation_context()
  def new_preparation_context(source_version \\ nil) do
    %{
      source_version: source_version,
      stream_refs: %{},
      decoded_streams: %{},
      instructions: %{},
      prepared_fonts: %{},
      predefined_cmaps: %{},
      font_encodings: %{},
      cid_metrics: %{},
      font_work: 0,
      parsed_tokens: 0,
      parsed_values: 0,
      extracted_bytes: 0,
      cmap_bytes: 0,
      cmap_work: 0,
      decoded_bytes: 0,
      parsed_instructions: 0,
      stream_uses: 0,
      instruction_uses: 0,
      form_expansions: 0
    }
  end

  @doc false
  @spec prepare_content_stream(
          PdfValidator.document(),
          PdfValidator.value(),
          pos_integer(),
          preparation_context(),
          PdfValidator.value()
        ) ::
          {:ok, [instruction()], preparation_context()}
          | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_content_stream(document, value, page_number, preparation_context, resources \\ nil) do
    with {:ok, stream_ref, content, preparation_context} <-
           cached_stream(document, value, page_number, preparation_context),
         {:ok, operations, preparation_context} <-
           cached_instructions(
             {stream_ref, resources},
             content,
             preparation_context,
             page_number,
             {document, resources}
           ) do
      {:ok, operations, preparation_context}
    end
  end

  @doc false
  @spec decoded_stream(
          PdfValidator.document(),
          PdfValidator.value(),
          pos_integer(),
          preparation_context()
        ) ::
          {:ok, binary(), preparation_context()}
          | {:error, {atom(), Diagnostics.diagnostic()}}
  def decoded_stream(document, value, page_number, preparation_context) do
    with {:ok, _stream_ref, content, preparation_context} <-
           cached_stream(document, value, page_number, preparation_context) do
      {:ok, content, preparation_context}
    end
  end

  @doc false
  @spec charge_stream_uses(preparation_context(), non_neg_integer(), pos_integer()) ::
          {:ok, preparation_context()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def charge_stream_uses(preparation_context, count, page_number) do
    stream_uses = preparation_context.stream_uses + count

    case stream_uses <= Limits.get(:max_entries) do
      true ->
        {:ok, %{preparation_context | stream_uses: stream_uses}}

      false ->
        resource_limit_error("content stream reference count exceeds the limit", page_number)
    end
  end

  @doc false
  @spec charge_form_expansion(preparation_context(), pos_integer()) ::
          {:ok, preparation_context()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def charge_form_expansion(preparation_context, page_number) do
    form_expansions = preparation_context.form_expansions + 1

    case form_expansions <= Limits.get(:max_entries) do
      true ->
        {:ok, %{preparation_context | form_expansions: form_expansions}}

      false ->
        resource_limit_error("Form XObject expansion count exceeds the limit", page_number)
    end
  end

  @doc """
  Validates and tokenizes one decoded PDF content stream, or a page's ordered
  content streams, into instructions.
  """
  @spec instructions(binary() | [binary()], pos_integer()) ::
          {:ok, [instruction()]} | {:error, {atom(), Diagnostics.diagnostic()}}
  def instructions(content, page_number) do
    case instructions(content, page_number, new_preparation_context()) do
      {:ok, operations, _preparation} -> {:ok, operations}
      error -> error
    end
  end

  @doc false
  @spec instructions(binary() | [binary()], pos_integer(), preparation_context()) ::
          {:ok, [instruction()], preparation_context()}
          | {:error, {atom(), Diagnostics.diagnostic()}}
  def instructions(content, page_number, preparation) do
    parse_instructions(content, page_number, preparation, nil)
  end

  defp put_password(request, opts) do
    if Keyword.has_key?(opts, :password),
      do: Map.put(request, :password, opts[:password]),
      else: request
  end

  defp parse_instructions(content, page_number, preparation, resource_scope) do
    valid_content? = is_binary(content) or (is_list(content) and Enum.all?(content, &is_binary/1))

    if valid_content? and is_integer(page_number) and page_number > 0 do
      contents = if is_binary(content), do: [content], else: content
      context = {page_number, Limits.get(:max_entries), resource_scope}

      initial =
        {:ok, [], [], 0, 0, preparation.parsed_tokens, preparation.parsed_values,
         preparation.parsed_instructions}

      Enum.reduce_while(contents, initial, fn content, state ->
        case content_instructions(Tokenizer.new(content), state, context) do
          {:ok, _, _, _, _, _, _, _} = next -> {:cont, next}
          error -> {:halt, error}
        end
      end)
      |> case do
        {:ok, operations, [], 0, 0, tokens, values, count} ->
          {:ok, Enum.reverse(operations),
           %{
             preparation
             | parsed_tokens: tokens,
               parsed_values: values,
               parsed_instructions: count
           }}

        {:ok, _operations, _operands, _nesting, _dictionaries, _, _, _} ->
          content_error("content stream has dangling operands", page_number)

        error ->
          error
      end
    else
      error(:content, :invalid_pdf_input, "content stream input is malformed")
    end
  end

  defp content_instructions(tokenizer, state, {page, max_entries, resource_scope} = context) do
    {:ok, operations, operands, nesting, dictionaries, tokens, values, count} = state

    case Tokenizer.next(tokenizer) do
      {{:eof, nil}, _} ->
        state

      {{:op, "BI"}, next} ->
        if operands == [] and nesting == 0 and dictionaries == 0 do
          with {:ok, next, image, tokens} <-
                 NativeElixirPdfUtilities.Validators.InlineImageValidator.skip(
                   next,
                   tokens + 1,
                   page,
                   resource_scope
                 ) do
            instruction = %{operator: "BI", operands: [], form: image}

            content_instructions(
              next,
              {:ok, [instruction | operations], [], 0, 0, tokens, values, count + 1},
              context
            )
          end
        else
          content_error("BI cannot have operands or occur in an inline dictionary", page)
        end

      {:error, {reason, diagnostic}} ->
        reason = if reason == :resource_limit_exceeded, do: reason, else: :invalid_pdf_input

        {:error,
         {reason,
          %{
            diagnostic
            | reason: reason,
              stage: :content,
              message: diagnostic.message <> "; page #{page}",
              operation: :extract,
              module: __MODULE__
          }}}

      {token, tokenizer} ->
        tokens = tokens + 1

        {values, count} =
          case token do
            {:op, _} -> {values, count + 1}
            token when token in [:dict_end, :rbracket] -> {values, count}
            _ -> {values + 1, count}
          end

        admission =
          cond do
            tokens > max_entries ->
              resource_limit_error("parsed content token count exceeds max_entries", page)

            true ->
              :ok
          end

        with :ok <- admission,
             {:ok, operations, operands, nesting, dictionaries} <-
               instruction_token(token, operations, operands, nesting, dictionaries, page) do
          content_instructions(
            tokenizer,
            {:ok, operations, operands, nesting, dictionaries, tokens, values, count},
            context
          )
        end
    end
  end

  @compile {:inline, instruction_token: 6}
  defp instruction_token(
         token,
         operations,
         operands,
         depth,
         dictionaries,
         page
       ) do
    case token do
      token when token in [:dict_start, :lbracket] ->
        with :ok <-
               PdfValidator.validate_value_depth(depth + 1,
                 operation: :extract,
                 module: __MODULE__
               ) do
          marker = if token == :dict_start, do: :dictionary_start, else: :array_start
          dictionaries = dictionaries + if(token == :dict_start, do: 1, else: 0)

          {:ok, operations, [marker | operands], depth + 1, dictionaries}
        end

      :dict_end ->
        case close_dictionary(operands) do
          {:ok, operands} ->
            {:ok, operations, operands, depth - 1, dictionaries - 1}

          :error ->
            content_error("content dictionary is malformed", page)
        end

      :rbracket ->
        case close_array(operands) do
          {:ok, operands} ->
            {:ok, operations, operands, depth - 1, dictionaries}

          :error ->
            content_error("content array is unbalanced", page)
        end

      {:op, operator} ->
        if dictionaries > 0 do
          content_error("content dictionary contains an operator or is unbalanced", page)
        else
          with {:ok, operation} <- prepare_instruction(operator, Enum.reverse(operands), page) do
            {:ok, [operation | operations], [], depth, dictionaries}
          end
        end

      token ->
        # Every array element and dictionary key/value has already consumed a
        # parsed-token slot. That shared cap also bounds every container's entries.
        {:ok, operations, [token | operands], depth, dictionaries}
    end
  end

  @doc """
  Validates balanced graphics-state and text-object scopes across instruction streams.

  The instruction lists are treated as one logical sequence so page scopes may
  cross `/Contents` stream boundaries. Form XObjects should pass their single
  instruction list separately because their scopes are independent.
  """
  @spec validate_scopes([[instruction()]], pos_integer()) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_scopes(contents, page_number) do
    case is_list(contents) and Enum.all?(contents, &is_list/1) and is_integer(page_number) and
           page_number > 0 do
      true ->
        contents
        |> Enum.reduce_while({:ok, {0, false, 0}}, fn instructions, {:ok, scope} ->
          case validate_scope_instructions(instructions, scope, page_number) do
            {:ok, scope} -> {:cont, {:ok, scope}}
            {:error, _} = scope_error -> {:halt, scope_error}
          end
        end)
        |> case do
          {:ok, {0, false, 0}} ->
            :ok

          {:ok, {_graphics_depth, true, _marked_depth}} ->
            content_error("BT has no matching ET", page_number)

          {:ok, {graphics_depth, false, _marked_depth}} when graphics_depth > 0 ->
            content_error("q has no matching Q", page_number)

          {:ok, {0, false, _marked_depth}} ->
            content_error("BMC or BDC has no matching EMC", page_number)

          {:error, _} = scope_error ->
            scope_error
        end

      false ->
        error(:content, :invalid_pdf_input, "content scope input is malformed")
    end
  end

  @doc """
  Converts one PDF numeric token into its semantic number.
  """
  @spec number(term()) :: {:ok, number()} | :error
  def number(value) do
    case value do
      {kind, value} when kind in [:int, :real] ->
        case PdfValidator.valid_number?(value) do
          true -> {:ok, value}
          false -> :error
        end

      _ ->
        :error
    end
  end

  @doc """
  Converts an exact-length list of PDF numeric tokens into floating-point values.
  """
  @spec numbers([term()], non_neg_integer()) :: {:ok, [float()]} | :error
  def numbers(values, count) do
    converted = Enum.map(values, &number/1)

    case length(converted) == count and Enum.all?(converted, &match?({:ok, _}, &1)) do
      true -> {:ok, Enum.map(converted, fn {:ok, value} -> value * 1.0 end)}
      false -> :error
    end
  end

  @doc """
  Composes validated matrices using the current execution state and returns a
  diagnostic if the result cannot be represented by floating-point arithmetic.

  This checks representability, not the configurable limit on input operands.
  Callers consume the returned matrix without repeating the arithmetic.
  """
  @spec compose_matrix([float()], [float()], pos_integer(), String.t()) ::
          {:ok, [float()]} | {:error, {atom(), Diagnostics.diagnostic()}}
  def compose_matrix(matrix, current, page, operator) do
    geometry_result(fn -> multiply(matrix, current) end, page, operator)
  end

  @doc false
  @spec translate_matrix([float()], number(), number(), pos_integer(), String.t()) ::
          {:ok, [float()]} | {:error, {atom(), Diagnostics.diagnostic()}}
  def translate_matrix(matrix, x, y, page, operator) do
    compose_matrix([1.0, 0.0, 0.0, 1.0, x, y], matrix, page, operator)
  end

  @doc false
  @spec adjust_text_matrix(map(), number(), pos_integer()) ::
          {:ok, [float()]} | {:error, {atom(), Diagnostics.diagnostic()}}
  def adjust_text_matrix(state, value, page) do
    geometry_result(
      fn ->
        adjustment = -value / 1000.0 * state.font_size

        if get_in(state, [:font, :vertical]),
          do: translate(state.text_matrix, 0.0, adjustment),
          else: translate(state.text_matrix, adjustment * state.horizontal_scale / 100.0, 0.0)
      end,
      page,
      "TJ"
    )
  end

  @doc "Checks whether another shown text or image replacement span fits the shared limit."
  @spec validate_next_span(non_neg_integer(), pos_integer()) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_next_span(count, page) do
    if count >= Limits.get(:max_entries) do
      resource_limit_error("text span count exceeds the limit", page)
    else
      :ok
    end
  end

  @doc false
  @spec span_geometry(map(), map(), pos_integer()) ::
          {:ok, map()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def span_geometry(state, decoded, page) do
    geometry_result(
      fn ->
        next_state = advance_text(state, decoded)
        {offset_x, offset_y} = glyph_origin_offset(state, decoded)

        [_, _, _, _, x, y] =
          state.text_matrix |> translate(offset_x, state.rise + offset_y) |> multiply(state.ctm)

        [_, _, _, _, end_x, end_y] =
          next_state.text_matrix
          |> translate(offset_x, state.rise + offset_y)
          |> multiply(state.ctm)

        {x, y} = display_position(x, y, state.page)
        {end_x, end_y} = display_position(end_x, end_y, state.page)

        %{x: x, y: y, end_x: end_x, end_y: end_y, next_text_matrix: next_state.text_matrix}
      end,
      page,
      "text positioning"
    )
  end

  @doc false
  @spec image_span_geometry(map(), map(), pos_integer()) ::
          {:ok, map()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def image_span_geometry(state, image, page) do
    if is_integer(image.width) and image.width > 0 and is_integer(image.height) and
         image.height > 0 do
      geometry_result(
        fn ->
          [_, _, _, _, x, y] = multiply([1.0, 0.0, 0.0, 1.0, 0.0, 0.0], state.ctm)
          [_, _, _, _, end_x, end_y] = multiply([1.0, 0.0, 0.0, 1.0, 1.0, 0.0], state.ctm)
          {x, y} = display_position(x, y, state.page)
          {end_x, end_y} = display_position(end_x, end_y, state.page)
          [a, b, c, d, _, _] = state.ctm

          %{
            x: x,
            y: y,
            end_x: end_x,
            end_y: end_y,
            height: :math.sqrt(c * c + d * d),
            paints?: a * d - b * c != 0
          }
        end,
        page,
        "Do Image positioning"
      )
    else
      content_error("ActualText image requires positive integer Width and Height", page)
    end
  end

  defp geometry_result(calculate, page, operator) do
    {:ok, calculate.()}
  rescue
    ArithmeticError ->
      content_error(
        "#{operator} produces text geometry outside the supported numeric range; " <>
          "reduce the composed transforms or text positioning values",
        page
      )
  end

  defp advance_text(state, decoded) do
    distance = text_advance(state, decoded)

    text_matrix =
      if state.font.vertical,
        do: translate(state.text_matrix, 0.0, distance),
        else: translate(state.text_matrix, distance, 0.0)

    %{state | text_matrix: text_matrix}
  end

  @doc false
  @spec text_advance(map(), map()) :: float()
  def text_advance(state, decoded) do
    width_codes = Map.get(decoded, :width_codes, decoded.codes)

    spacing =
      if state.char_spacing == 0 and state.word_spacing == 0 do
        0.0
      else
        spaces =
          case Map.fetch(decoded, :source_codes) do
            {:ok, source_codes} -> Enum.count(source_codes, &(&1 == <<32>>))
            :error -> Enum.count(decoded.codes, &(&1 == 32))
          end

        state.char_spacing * length(decoded.codes) + state.word_spacing * spaces
      end

    if state.font.vertical do
      advance =
        Enum.reduce(width_codes, 0, fn cid, advance ->
          {displacement, _, _} = vertical_metric(state.font, cid)
          advance + displacement
        end)

      advance / 1000.0 * state.font_size + spacing
    else
      width = Enum.reduce(width_codes, 0, &(font_width(state.font, &1) + &2))
      (width / 1000.0 * state.font_size + spacing) * state.horizontal_scale / 100.0
    end
  end

  defp glyph_origin_offset(state, decoded) do
    if state.font.vertical do
      [first | _] = decoded.width_codes
      {_, x, y} = vertical_metric(state.font, first)

      {-x / 1000.0 * state.font_size * state.horizontal_scale / 100.0,
       -y / 1000.0 * state.font_size}
    else
      {0.0, 0.0}
    end
  end

  defp vertical_metric(font, cid) do
    {advance, origin_y} = font.vertical.default
    Map.get(font.vertical.metrics, cid, {advance, font_width(font, cid) / 2, origin_y})
  end

  defp font_width(font, code) do
    Map.get(font.widths, code, font.default_width)
  end

  defp display_position(x, y, page) do
    [left, bottom, right, top] = page.media_box

    case page.rotation do
      0 -> {x - left, top - y}
      90 -> {y - bottom, x - left}
      180 -> {right - x, y - bottom}
      270 -> {top - y, right - x}
    end
  end

  defp translate([a, b, c, d, e, f], x, y),
    do: [a, b, c, d, x * a + y * c + e, x * b + y * d + f]

  defp multiply([a, b, c, d, e, f], [a2, b2, c2, d2, e2, f2]),
    do: [
      a * a2 + b * c2,
      a * b2 + b * d2,
      c * a2 + d * c2,
      c * b2 + d * d2,
      e * a2 + f * c2 + e2,
      e * b2 + f * d2 + f2
    ]

  defp prepare_instruction(operator, operands, page_number) do
    normalized =
      case {operator, operands} do
        {operator, []} when operator in ["q", "Q", "BT", "ET", "T*", "EMC"] ->
          {:ok, []}

        {operator, operands} when operator in ["cm", "Tm"] ->
          numbers(operands, 6)

        {"Tf", [{:name, font_name}, size]} ->
          case number(size) do
            {:ok, size} -> {:ok, [{:name, font_name}, size * 1.0]}
            :error -> :error
          end

        {operator, operands} when operator in ["Td", "TD"] ->
          numbers(operands, 2)

        {operator, operands} when operator in ["TL", "Tc", "Tw", "Tz", "Ts"] ->
          numbers(operands, 1)

        {"Tr", operands} ->
          case numbers(operands, 1) do
            {:ok, [mode]} when mode >= 0 and mode <= 7 and trunc(mode) == mode ->
              {:ok, [trunc(mode)]}

            _ ->
              :error
          end

        {"Tj", [string]} ->
          if string_token?(string), do: {:ok, [string]}, else: :error

        {"TJ", [{:array, values}]} ->
          if Enum.all?(values, &(string_token?(&1) or match?({:ok, _}, number(&1)))) do
            {:ok, [{:array, values}]}
          else
            :error
          end

        {"'", [string]} ->
          if string_token?(string), do: {:ok, [string]}, else: :error

        {"\"", [word_spacing, char_spacing, string]} ->
          with {:ok, word_spacing} <- number(word_spacing),
               {:ok, char_spacing} <- number(char_spacing),
               true <- string_token?(string) do
            {:ok, [word_spacing * 1.0, char_spacing * 1.0, string]}
          else
            _ -> :error
          end

        {operator, [{:name, name}]} when operator in ["gs", "Do"] ->
          {:ok, [{:name, name}]}

        {"BMC", [{:name, tag}]} ->
          {:ok, [{:name, tag}]}

        {"BDC", [{:name, tag}, properties]} ->
          case properties do
            {:name, _name} -> {:ok, [{:name, tag}, properties]}
            properties when is_map(properties) -> {:ok, [{:name, tag}, properties]}
            _ -> :error
          end

        {operator, _operands} ->
          if operator in @validated_operators, do: :error, else: {:ok, operands}
      end

    case normalized do
      {:ok, operands} -> {:ok, %{operator: operator, operands: operands}}
      :error -> content_error("#{operator} has invalid operands", page_number)
    end
  end

  defp string_token?(value) do
    case value do
      {kind, bytes} when kind in [:string, :hex_string] -> is_binary(bytes)
      _ -> false
    end
  end

  defp prepare_page(document, page, page_number, preparation_context) do
    with {:ok, media_box} <- page_rectangle(document, page.media_box, page_number),
         {:ok, rotation} <- page_rotation(document, page.rotate, page_number),
         {:ok, content_refs} <-
           PdfValidator.content_references(document, page.dictionary,
             operation: :extract,
             module: __MODULE__
           ),
         {:ok, contents, preparation_context} <-
           prepare_contents(
             document,
             page.resources,
             content_refs,
             page_number,
             preparation_context
           ),
         {:ok, contents, preparation_context} <-
           TextResourceValidator.prepare_contents(
             document,
             page.resources,
             contents,
             page_number,
             preparation_context
           ) do
      {:ok,
       %{
         number: page_number,
         ref: page.ref,
         media_box: media_box,
         rotation: rotation,
         resources: page.resources,
         contents: contents
       }, preparation_context}
    end
  end

  defp page_rectangle(document, value, page_number) do
    case PdfValidator.number_array(document, value, 4) do
      {:ok, [left, bottom, right, top] = media_box}
      when right > left and top > bottom ->
        {:ok, media_box}

      _ ->
        error(:page_tree, :invalid_pdf_input, "page MediaBox or Rotate value is malformed",
          page: page_number
        )
    end
  end

  defp page_rotation(document, value, page_number) do
    value = value || 0

    case PdfValidator.resolve(document, value) do
      {:ok, rotation} when is_integer(rotation) and rem(rotation, 90) == 0 ->
        {:ok, Integer.mod(rotation, 360)}

      _ ->
        error(:page_tree, :invalid_pdf_input, "page MediaBox or Rotate value is malformed",
          page: page_number
        )
    end
  end

  @doc false
  @spec prepare_contents(
          PdfValidator.document(),
          PdfValidator.value(),
          [PdfValidator.value()],
          pos_integer(),
          preparation_context()
        ) ::
          {:ok, [[instruction()]], preparation_context()} | {:error, Diagnostics.detailed_error()}
  def prepare_contents(document, resources, content_refs, page_number, preparation_context) do
    case content_refs do
      [] ->
        {:ok, [], preparation_context}

      content_refs ->
        content_refs
        |> Enum.reduce_while(
          {:ok, [], [], preparation_context},
          fn content_ref, {:ok, stream_refs, content_parts, preparation_context} ->
            case cached_stream(document, content_ref, page_number, preparation_context) do
              {:ok, stream_ref, content, preparation_context} ->
                {:cont,
                 {:ok, [stream_ref | stream_refs], [content | content_parts], preparation_context}}

              {:error, {reason, diagnostic}} ->
                diagnostic = append_details(diagnostic, page: page_number)
                {:halt, {:error, {reason, diagnostic}}}
            end
          end
        )
        |> case do
          {:ok, stream_refs, content_parts, preparation_context} ->
            stream_refs = Enum.reverse(stream_refs)
            content_parts = Enum.reverse(content_parts)

            cache_key =
              case stream_refs do
                [stream_ref] -> stream_ref
                stream_refs -> {:contents, stream_refs}
              end

            with {:ok, operations, preparation_context} <-
                   cached_instructions(
                     {cache_key, resources},
                     content_parts,
                     preparation_context,
                     page_number,
                     {document, resources}
                   ),
                 :ok <- validate_scopes([operations], page_number) do
              {:ok, [operations], preparation_context}
            end

          {:error, _} = content_error ->
            content_error
        end
    end
  end

  defp cached_decoded_stream(stream_context, preparation_context, page_number) do
    case Map.fetch(preparation_context.decoded_streams, stream_context.ref) do
      {:ok, content} ->
        {:ok, content, preparation_context}

      :error ->
        with {:ok, content} <- Reader.decode_prepared_stream(stream_context),
             {:ok, preparation_context} <-
               cache_decoded_stream(
                 preparation_context,
                 stream_context.ref,
                 content,
                 page_number
               ) do
          {:ok, content, preparation_context}
        end
    end
  end

  defp cached_stream(document, value, page_number, preparation_context) do
    with {:ok, preparation_context} <- charge_stream_uses(preparation_context, 1, page_number) do
      case Map.fetch(preparation_context.stream_refs, value) do
        {:ok, stream_ref} ->
          {:ok, stream_ref, Map.fetch!(preparation_context.decoded_streams, stream_ref),
           preparation_context}

        :error ->
          with {:ok, stream_context} <-
                 PdfValidator.prepare_decoded_stream(document, value,
                   operation: :read,
                   module: Reader
                 ),
               {:ok, content, preparation_context} <-
                 cached_decoded_stream(stream_context, preparation_context, page_number) do
            preparation_context = %{
              preparation_context
              | stream_refs: Map.put(preparation_context.stream_refs, value, stream_context.ref)
            }

            {:ok, stream_context.ref, content, preparation_context}
          end
      end
    end
  end

  defp cache_decoded_stream(preparation_context, stream_ref, content, page_number) do
    decoded_bytes = preparation_context.decoded_bytes + byte_size(content)

    case decoded_bytes <= Limits.get(:max_decoded_bytes) do
      true ->
        {:ok,
         %{
           preparation_context
           | decoded_streams: Map.put(preparation_context.decoded_streams, stream_ref, content),
             decoded_bytes: decoded_bytes
         }}

      false ->
        resource_limit_error("aggregate decoded content bytes exceed the limit", page_number)
    end
  end

  # An unfiltered inline image can have a different byte count when the same
  # stream is used with another resource dictionary.
  defp cached_instructions(cache_key, content, preparation_context, page_number, resource_scope) do
    case Map.fetch(preparation_context.instructions, cache_key) do
      {:ok, operations} ->
        with {:ok, preparation_context} <-
               charge_instruction_uses(preparation_context, length(operations), page_number) do
          {:ok, operations, preparation_context}
        end

      :error ->
        with {:ok, operations, preparation_context} <-
               parse_instructions(content, page_number, preparation_context, resource_scope),
             {:ok, preparation_context} <-
               charge_instruction_uses(preparation_context, length(operations), page_number) do
          preparation_context = %{
            preparation_context
            | instructions: Map.put(preparation_context.instructions, cache_key, operations)
          }

          {:ok, operations, preparation_context}
        end
    end
  end

  defp charge_instruction_uses(preparation_context, count, page_number) do
    instruction_uses = preparation_context.instruction_uses + count

    case instruction_uses <= Limits.get(:max_entries) do
      true -> {:ok, %{preparation_context | instruction_uses: instruction_uses}}
      false -> resource_limit_error("content instruction work exceeds the limit", page_number)
    end
  end

  @doc false
  @spec preparation_stats(preparation_context()) :: preparation_stats()
  def preparation_stats(preparation_context) do
    %{
      unique_streams: map_size(preparation_context.decoded_streams),
      decoded_bytes: preparation_context.decoded_bytes,
      parsed_instructions: preparation_context.parsed_instructions,
      stream_uses: preparation_context.stream_uses,
      instruction_uses: preparation_context.instruction_uses,
      form_expansions: preparation_context.form_expansions
    }
  end

  defp resource_limit_error(message, page_number) do
    error(:limits, :resource_limit_exceeded, message, page: page_number)
  end

  defp validate_scope_instructions(instructions, scope, page_number) do
    Enum.reduce_while(instructions, {:ok, scope}, fn instruction, {:ok, scope} ->
      case {instruction, scope} do
        {%{operator: operator}, {graphics_depth, in_text?, marked_depth}}
        when operator in ["BMC", "BDC"] ->
          case marked_depth < Limits.get(:max_depth) do
            true ->
              {:cont, {:ok, {graphics_depth, in_text?, marked_depth + 1}}}

            false ->
              {:halt,
               resource_limit_error("marked-content nesting depth exceeds the limit", page_number)}
          end

        {%{operator: "EMC"}, {graphics_depth, in_text?, marked_depth}} when marked_depth > 0 ->
          {:cont, {:ok, {graphics_depth, in_text?, marked_depth - 1}}}

        {%{operator: "EMC"}, {_graphics_depth, _in_text?, 0}} ->
          {:halt, content_error("EMC has no matching BMC or BDC", page_number)}

        {%{operator: "q"}, {graphics_depth, in_text?, marked_depth}} ->
          {:cont, {:ok, {graphics_depth + 1, in_text?, marked_depth}}}

        {%{operator: "Q"}, {graphics_depth, in_text?, marked_depth}} when graphics_depth > 0 ->
          {:cont, {:ok, {graphics_depth - 1, in_text?, marked_depth}}}

        {%{operator: "Q"}, {0, _in_text?, _marked_depth}} ->
          {:halt, content_error("Q has no matching q", page_number)}

        {%{operator: "BT"}, {graphics_depth, false, marked_depth}} ->
          {:cont, {:ok, {graphics_depth, true, marked_depth}}}

        {%{operator: "BT"}, {_graphics_depth, true, _marked_depth}} ->
          {:halt, content_error("BT appears inside a text object", page_number)}

        {%{operator: "ET"}, {graphics_depth, true, marked_depth}} ->
          {:cont, {:ok, {graphics_depth, false, marked_depth}}}

        {%{operator: "ET"}, {_graphics_depth, false, _marked_depth}} ->
          {:halt, content_error("ET has no matching BT", page_number)}

        {%{operator: operator}, {graphics_depth, in_text?, marked_depth}}
        when operator in @text_showing_operators and in_text? ->
          {:cont, {:ok, {graphics_depth, in_text?, marked_depth}}}

        {%{operator: operator}, {_graphics_depth, false, _marked_depth}}
        when operator in @text_showing_operators ->
          {:halt, content_error("#{operator} appears outside a text object", page_number)}

        {%{operator: operator}, _scope} when is_binary(operator) ->
          {:cont, {:ok, scope}}

        _ ->
          {:halt, content_error("content scope instruction is malformed", page_number)}
      end
    end)
  end

  defp close_array(operands) do
    {values, rest} = Enum.split_while(operands, &(&1 != :array_start))

    case rest do
      [] -> :error
      [_array_start | rest] -> {:ok, [{:array, Enum.reverse(values)} | rest]}
    end
  end

  defp close_dictionary(operands) do
    {values, rest} = Enum.split_while(operands, &(&1 != :dictionary_start))

    case rest do
      [:dictionary_start | rest] ->
        pairs = values |> Enum.reverse() |> Enum.chunk_every(2)

        if Enum.all?(pairs, fn pair ->
             case pair do
               [{:name, _key}, value] -> content_value?(value)
               _ -> false
             end
           end) do
          dictionary = Map.new(pairs, fn [{:name, key}, value] -> {key, value} end)
          {:ok, [dictionary | rest]}
        else
          :error
        end

      _ ->
        :error
    end
  end

  defp content_value?(value) do
    case value do
      {kind, value} when kind in [:int, :real] -> is_number(value)
      {kind, value} when kind in [:name, :string, :hex_string] -> is_binary(value)
      {:array, values} -> Enum.all?(values, &content_value?/1)
      value when is_map(value) -> true
      value -> value in [true, false, :null]
    end
  end

  defp content_error(message, page_number) do
    error(:content, :invalid_pdf_input, message, page: page_number)
  end

  defp error(stage, reason, message, details \\ []) do
    {pdf_details, diagnostic_options} = Keyword.split(details, [:object, :page])

    {:error, {reason, diagnostic}} =
      Diagnostics.error(
        stage,
        reason,
        message,
        Keyword.merge(
          [operation: Keyword.get(details, :operation, :extract), module: __MODULE__],
          diagnostic_options
        )
      )

    {:error, {reason, append_details(diagnostic, pdf_details)}}
  end

  defp append_details(diagnostic, details) do
    message =
      Enum.reduce(details, diagnostic.message, fn detail, message ->
        case detail do
          {:page, page} -> "#{message}; page #{page}"
        end
      end)

    Map.put(diagnostic, :message, message)
  end
end
