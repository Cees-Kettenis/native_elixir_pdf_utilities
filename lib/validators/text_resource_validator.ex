defmodule NativeElixirPdfUtilities.Validators.TextResourceValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Limits
  alias NativeElixirPdfUtilities.Pdf.Reader
  alias NativeElixirPdfUtilities.Pdf.InfoCodec
  alias NativeElixirPdfUtilities.Pdf.TextEncoding
  alias NativeElixirPdfUtilities.Validators.PdfValidator
  alias NativeElixirPdfUtilities.Validators.TextValidator
  alias NativeElixirPdfUtilities.Validators.ResourceBudgetValidator
  import Bitwise

  @predefined_cmaps ~w(UniJIS-UTF16-H UniJIS-UTF16-V UniGB-UTF16-H UniGB-UTF16-V
                       UniCNS-UTF16-H UniCNS-UTF16-V UniKS-UTF16-H UniKS-UTF16-V)
  @max_cid 65_535
  @cmap_whitespace ~S(\x00\t\n\f\r )
  @cmap_space "[#{@cmap_whitespace}]"
  @cmap_hex_body "#{@cmap_space}*[0-9A-Fa-f][0-9A-Fa-f#{@cmap_whitespace}]*"
  @unicode_mapping_section ~r/(\d+)#{@cmap_space}+begin(bfchar|bfrange)#{@cmap_space}*.*?#{@cmap_space}*end\2/s
  @codespace_section ~r/(\d+)#{@cmap_space}+begincodespacerange#{@cmap_space}*(.*?)#{@cmap_space}*endcodespacerange/s
  @cid_mapping_section ~r/(\d+)#{@cmap_space}+begin(cidchar|cidrange|notdefchar|notdefrange)#{@cmap_space}*.*?#{@cmap_space}*end\2/s

  @doc """
  Prepares reachable fonts, strings, and Form XObjects for text execution.
  """
  @spec prepare_contents(map(), term(), [[TextValidator.instruction()]], pos_integer()) ::
          {:ok, [[map()]]} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_contents(document, resources, contents, page_number) do
    case prepare_contents(
           document,
           resources,
           contents,
           page_number,
           TextValidator.new_preparation_context()
         ) do
      {:ok, contents, _preparation_context} -> {:ok, contents}
      {:error, _} = preparation_error -> preparation_error
    end
  end

  @doc false
  @spec prepare_contents(
          map(),
          term(),
          [[TextValidator.instruction()]],
          pos_integer(),
          TextValidator.preparation_context()
        ) ::
          {:ok, [[map()]], TextValidator.preparation_context()}
          | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_contents(document, resources, contents, page_number, preparation_context) do
    contents
    |> Enum.reduce_while(
      {:ok, [], %{font: nil, stack: [], preparation: preparation_context}},
      fn instructions, {:ok, prepared, state} ->
        case prepare_instructions(
               instructions,
               document,
               resources,
               state,
               page_number,
               0
             ) do
          {:ok, instructions, state} ->
            {:cont, {:ok, [instructions | prepared], state}}

          {:error, _} = preparation_error ->
            {:halt, preparation_error}
        end
      end
    )
    |> case do
      {:ok, prepared, state} ->
        {:ok, Enum.reverse(prepared), state.preparation}

      {:error, {reason, diagnostic}} ->
        {:error, {reason, with_debug_details(diagnostic, page: page_number)}}
    end
  end

  defp prepare_instructions(instructions, document, resources, state, page, depth) do
    instructions
    |> Enum.reduce_while({:ok, [], state}, fn instruction, {:ok, prepared, state} ->
      case prepare_instruction(instruction, document, resources, state, page, depth) do
        {:ok, instruction, state} -> {:cont, {:ok, [instruction | prepared], state}}
        {:error, _} = preparation_error -> {:halt, preparation_error}
      end
    end)
    |> case do
      {:ok, prepared, state} -> {:ok, Enum.reverse(prepared), state}
      {:error, _} = preparation_error -> preparation_error
    end
  end

  defp prepare_instruction(instruction, document, resources, state, page, depth) do
    case instruction do
      %{operator: "BDC", operands: [_tag, properties]} ->
        with {:ok, properties} <- marked_properties(document, resources, properties, page),
             {:ok, text, preparation} <-
               replacement_text(document, properties, page, state.preparation) do
          {:ok, Map.put(instruction, :actual_text, text), %{state | preparation: preparation}}
        end

      %{operator: "q"} ->
        {:ok, instruction, %{state | stack: [state.font | state.stack]}}

      %{operator: "Q"} ->
        [font | stack] = state.stack
        {:ok, instruction, %{state | font: font, stack: stack}}

      %{operator: "Tf", operands: [{:name, font_name}, _size]} ->
        with {:ok, font, preparation} <-
               resolve_font(document, resources, font_name, page, state.preparation) do
          {:ok, Map.put(instruction, :font, font),
           %{state | font: font, preparation: preparation}}
        end

      %{operator: "gs", operands: [{:name, name}]} ->
        with {:ok, ext_state, font_state, preparation} <-
               prepare_ext_graphics_state(
                 document,
                 resources,
                 name,
                 page,
                 state.preparation
               ) do
          instruction = Map.put(instruction, :graphics_state, ext_state)

          case font_state do
            nil ->
              {:ok, instruction, %{state | preparation: preparation}}

            %{font: font} = font_state ->
              {:ok, Map.merge(instruction, font_state),
               %{state | font: font, preparation: preparation}}
          end
        end

      %{operator: operator, operands: [string]} when operator in ["Tj", "'"] ->
        with {:ok, decoded, preparation} <-
               decode_string(string, state.font, page, state.preparation) do
          {:ok, Map.put(instruction, :decoded, decoded), %{state | preparation: preparation}}
        end

      %{operator: "\"", operands: [_word_spacing, _char_spacing, string]} ->
        with {:ok, decoded, preparation} <-
               decode_string(string, state.font, page, state.preparation) do
          {:ok, Map.put(instruction, :decoded, decoded), %{state | preparation: preparation}}
        end

      %{operator: "TJ", operands: [{:array, values}]} ->
        values
        |> Enum.reduce_while({:ok, [], state.preparation}, fn value,
                                                              {:ok, prepared, preparation} ->
          case TextValidator.number(value) do
            {:ok, number} ->
              {:cont, {:ok, [{:adjustment, number} | prepared], preparation}}

            :error ->
              case decode_string(value, state.font, page, preparation) do
                {:ok, decoded, preparation} ->
                  {:cont, {:ok, [{:text, decoded} | prepared], preparation}}

                {:error, _} = decoding_error ->
                  {:halt, decoding_error}
              end
          end
        end)
        |> case do
          {:ok, prepared, preparation} ->
            {:ok, Map.put(instruction, :prepared_values, Enum.reverse(prepared)),
             %{state | preparation: preparation}}

          {:error, _} = decoding_error ->
            decoding_error
        end

      %{operator: "Do", operands: [{:name, name}]} ->
        with {:ok, form, preparation} <-
               prepare_form(
                 name,
                 document,
                 resources,
                 state.font,
                 page,
                 depth,
                 state.preparation
               ) do
          {:ok, Map.put(instruction, :form, form), %{state | preparation: preparation}}
        end

      _ ->
        {:ok, instruction, state}
    end
  end

  defp marked_properties(document, resources, properties, page) do
    case properties do
      {:name, name} ->
        with {:ok, resources} <- Reader.dictionary(document, resources),
             {:ok, properties} <- Reader.dictionary(document, Map.get(resources, "Properties")),
             {:ok, value} <- required_value(properties, name, "marked-content property", page),
             {:ok, dictionary} <- Reader.dictionary(document, value) do
          {:ok, dictionary}
        end

      properties ->
        {:ok, properties}
    end
  end

  defp replacement_text(document, properties, page, preparation) do
    with {:ok, value} <-
           PdfValidator.resolve(document, properties["ActualText"], missing_reference: :null) do
      case value do
        absent when absent in [nil, :null] ->
          {:ok, nil, preparation}

        {kind, bytes} when kind in [:string, :hex, :hex_string] and is_binary(bytes) ->
          remaining = Limits.get(:max_output_bytes) - preparation.extracted_bytes

          case InfoCodec.decode_text(bytes, remaining, preparation.source_version) do
            {:ok, text} ->
              {:ok, text,
               %{preparation | extracted_bytes: preparation.extracted_bytes + byte_size(text)}}

            :limit_exceeded ->
              error(
                :limits,
                :resource_limit_exceeded,
                "decoded ActualText bytes exceed the extraction limit",
                page: page
              )

            :error ->
              error(
                :content,
                :invalid_pdf_input,
                "ActualText must contain a valid PDF text string",
                page: page
              )
          end

        _ ->
          error(:content, :invalid_pdf_input, "ActualText must be a PDF text string", page: page)
      end
    end
  end

  defp prepare_form(
         name,
         document,
         resources,
         inherited_font,
         page,
         depth,
         preparation_context
       ) do
    case depth >= Limits.get(:max_depth) do
      true ->
        error(:limits, :resource_limit_exceeded, "Form XObject nesting exceeds the limit",
          page: page
        )

      false ->
        with {:ok, resources} <- Reader.dictionary(document, resources),
             {:ok, xobjects} <- Reader.dictionary(document, Map.get(resources, "XObject")),
             {:ok, xobject_ref} <- required_value(xobjects, name, "XObject", page),
             {:ok, xobject} <- Reader.dictionary(document, xobject_ref),
             {:ok, subtype} <- Reader.resolve(document, Map.get(xobject, "Subtype")) do
          case name?(subtype, "Form") do
            true ->
              form_resources = Map.get(xobject, "Resources", resources)

              with {:ok, preparation_context} <-
                     TextValidator.charge_form_expansion(preparation_context, page),
                   {:ok, instructions, preparation_context} <-
                     TextValidator.prepare_content_stream(
                       document,
                       xobject_ref,
                       page,
                       preparation_context,
                       form_resources
                     ),
                   :ok <- TextValidator.validate_scopes([instructions], page),
                   {:ok, matrix} <- matrix_value(document, Map.get(xobject, "Matrix")),
                   {:ok, instructions, state} <-
                     prepare_instructions(
                       instructions,
                       document,
                       form_resources,
                       %{font: inherited_font, stack: [], preparation: preparation_context},
                       page,
                       depth + 1
                     ) do
                {:ok, %{instructions: instructions, matrix: matrix, source_ref: xobject_ref},
                 state.preparation}
              end

            false ->
              if name?(subtype, "Image") do
                with {:ok, width} <- Reader.resolve(document, Map.get(xobject, "Width")),
                     {:ok, height} <- Reader.resolve(document, Map.get(xobject, "Height")) do
                  {:ok, %{image: name, width: width, height: height, source_ref: xobject_ref},
                   preparation_context}
                end
              else
                {:ok, nil, preparation_context}
              end
          end
        end
    end
  end

  defp resolve_font(document, resources, font_name, page, preparation_context) do
    with {:ok, resources} <- Reader.dictionary(document, resources),
         {:ok, fonts} <- Reader.dictionary(document, Map.get(resources, "Font")),
         {:ok, font_ref} <- required_value(fonts, font_name, "font", page),
         {:ok, font} <- Reader.dictionary(document, font_ref) do
      prepare_font(document, font_ref, font, font_name, page, preparation_context)
    else
      {:error, {reason, diagnostic}} ->
        {:error, {reason, with_debug_details(diagnostic, page: page, font: font_name)}}
    end
  end

  defp prepare_ext_graphics_state(document, resources, name, page, preparation_context) do
    with {:ok, resources} <- Reader.dictionary(document, resources),
         ext_graphics_states when not is_nil(ext_graphics_states) <-
           Map.get(resources, "ExtGState"),
         {:ok, ext_graphics_states} <- Reader.dictionary(document, ext_graphics_states),
         {:ok, ext_graphics_state_ref} <-
           required_value(ext_graphics_states, name, "ExtGState", page),
         {:ok, ext_graphics_state} <- Reader.dictionary(document, ext_graphics_state_ref) do
      case Map.get(ext_graphics_state, "Font") do
        nil ->
          {:ok, ext_graphics_state, nil, preparation_context}

        font_value ->
          case Reader.resolve(document, font_value) do
            {:ok, [{:ref, _ref} = font_ref, size]} when is_number(size) ->
              with true <- PdfValidator.valid_number?(size),
                   {:ok, font_dictionary} <- Reader.dictionary(document, font_ref),
                   {:ok, font, preparation_context} <-
                     prepare_font(
                       document,
                       font_ref,
                       font_dictionary,
                       name,
                       page,
                       preparation_context
                     ) do
                {:ok, ext_graphics_state, %{font: font, font_size: size * 1.0},
                 preparation_context}
              else
                false ->
                  error(
                    :resources,
                    :invalid_pdf_input,
                    "ExtGState resource #{name} font size exceeds the numeric magnitude limit",
                    page: page
                  )

                {:error, _} = font_error ->
                  font_error
              end

            {:ok, _malformed} ->
              error(
                :resources,
                :invalid_pdf_input,
                "ExtGState resource #{name} Font entry is malformed",
                page: page
              )

            {:error, _} = resolution_error ->
              resolution_error
          end
      end
    else
      nil ->
        error(:resources, :invalid_pdf_input, "ExtGState resources are missing", page: page)

      {:error, _} = resource_error ->
        resource_error
    end
  end

  defp prepare_font(document, font_ref, font, font_name, page, preparation_context) do
    case font_ref do
      {:ref, ref} ->
        case Map.fetch(preparation_context.prepared_fonts, ref) do
          {:ok, {prepared_font, stream_uses}} ->
            case TextValidator.charge_stream_uses(preparation_context, stream_uses, page) do
              {:ok, preparation_context} ->
                {:ok, Map.merge(prepared_font, %{name: font_name, source_ref: font_ref}),
                 preparation_context}

              {:error, {reason, diagnostic}} ->
                {:error, {reason, with_debug_details(diagnostic, page: page, font: font_name)}}
            end

          :error ->
            original_stream_uses = preparation_context.stream_uses

            with {:ok, prepared_font, preparation_context} <-
                   parse_font(document, font, font_name, page, preparation_context) do
              cached =
                {Map.delete(prepared_font, :name),
                 preparation_context.stream_uses - original_stream_uses}

              preparation_context = %{
                preparation_context
                | prepared_fonts: Map.put(preparation_context.prepared_fonts, ref, cached)
              }

              {:ok, Map.put(prepared_font, :source_ref, font_ref), preparation_context}
            end
        end

      _ ->
        parse_font(document, font, font_name, page, preparation_context)
    end
  end

  @doc "Resolves drawing metrics and character codes without requiring a Unicode extraction map."
  @spec drawing_font(map(), map(), binary(), pos_integer()) ::
          {:ok, map()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def drawing_font(document, dictionary, name, page) do
    with {:ok, font, preparation} <-
           parse_font(
             document,
             Map.delete(dictionary, "ToUnicode"),
             name,
             page,
             TextValidator.new_preparation_context()
           ),
         {:ok, built_in?} <- built_in_encoding(document, dictionary) do
      if built_in? do
        {:ok, Map.put(font, :simple_encoding, :built_in)}
      else
        with {:ok, font, _} <- prepare_decoding_font(font, preparation, page), do: {:ok, font}
      end
    end
  end

  # A symbolic TrueType subset without /Encoding supplies its own byte
  # mapping. This identifies outlines only, never Unicode for extraction.
  defp built_in_encoding(document, dictionary) do
    if dictionary["Subtype"] == {:name, "TrueType"} and is_nil(dictionary["Encoding"]) do
      with {:ok, descriptor} <- Reader.dictionary(document, dictionary["FontDescriptor"] || %{}),
           {:ok, flags} <- Reader.resolve(document, descriptor["Flags"]) do
        {:ok, not is_nil(descriptor["FontFile2"]) and is_integer(flags) and (flags &&& 4) != 0}
      end
    else
      {:ok, false}
    end
  end

  defp parse_font(document, font, font_name, page, preparation_context) do
    cmap =
      read_unicode_cmap(document, font["ToUnicode"], page, font_name, preparation_context, %{})

    with {:ok, cmap, preparation_context} <- cmap,
         {:ok, cid_encoding, preparation_context} <-
           type0_cid_encoding(document, font, page, font_name, preparation_context),
         {:ok, preparation_context} <- reserve_font_work(preparation_context, 1),
         {:ok, widths, default_width, preparation_context} <-
           font_metrics(document, font, preparation_context),
         {:ok, vertical, preparation_context} <-
           vertical_metrics(document, font, cid_encoding, preparation_context) do
      {:ok,
       %{
         name: font_name,
         dictionary: font,
         cmap: cmap,
         cid_encoding: cid_encoding,
         vertical: vertical,
         document: document,
         encoding_key: make_ref(),
         widths: widths,
         default_width: default_width
       }, preparation_context}
    end
  end

  defp font_metrics(document, font, preparation) do
    case name?(Map.get(font, "Subtype"), "Type0") do
      true -> type0_font_metrics(document, font, preparation)
      false -> simple_font_metrics(document, font, preparation)
    end
  end

  defp type0_cid_encoding(document, font, page, font_name, preparation) do
    if name?(font["Subtype"], "Type0") do
      case font["Encoding"] do
        nil ->
          error(:font, :invalid_pdf_input, "Type0 font Encoding entry is missing",
            page: page,
            font: font_name
          )

        value ->
          read_cid_cmap(document, value, page, font_name, preparation, %{})
      end
    else
      {:ok, nil, preparation}
    end
  end

  defp read_cid_cmap(document, value, page, font, preparation, seen) do
    with {:ok, seen} <- visit_cmap(value, seen, page, font),
         {:ok, resolved} <- Reader.resolve(document, value) do
      case resolved do
        {:name, identity} when identity in ["Identity-H", "Identity-V"] ->
          {:ok,
           %{
             codespaces: [{<<0, 0>>, <<255, 255>>}],
             mappings: %{},
             notdef: %{},
             identity: true,
             sizes: [2],
             mode: if(identity == "Identity-V", do: 1, else: 0)
           }, preparation}

        {:name, predefined} when predefined in @predefined_cmaps ->
          read_predefined_cmap(document, predefined, page, font, preparation, seen)

        {:name, name} ->
          error(
            :cmap,
            :unsupported_text_encoding,
            "Type0 Encoding usecmap or predefined map /#{name} is unsupported",
            page: page,
            font: font
          )

        _ ->
          with {:ok, dictionary} <- Reader.dictionary(document, value),
               {:ok, data, preparation} <-
                 TextValidator.decoded_stream(document, value, page, preparation) do
            prepare_cid_cmap(document, data, dictionary, page, font, preparation, seen)
          end
      end
    end
  end

  defp read_predefined_cmap(document, name, page, font, preparation, seen) do
    case Map.fetch(preparation.predefined_cmaps, name) do
      {:ok, cmap} ->
        {:ok, cmap, preparation}

      :error ->
        data =
          :native_elixir_pdf_utilities
          |> Application.app_dir("priv/cmaps/#{name}.gz")
          |> File.read!()
          |> :zlib.gunzip()

        with {:ok, cmap, preparation} <-
               prepare_cid_cmap(document, data, %{}, page, font, preparation, seen) do
          cmap = Map.put(cmap, :unicode_mappings, cmap.mappings)
          {:ok, cmap, put_in(preparation.predefined_cmaps[name], cmap)}
        end
    end
  end

  defp prepare_cid_cmap(document, stream, dictionary, page, font, preparation, seen) do
    with {:ok, preparation} <-
           reserve_cmap_work(stream, preparation, page, font, "Type0 Encoding"),
         stream = strip_cmap_comments(stream),
         dependency = dictionary["UseCMap"] || named_base(stream),
         {:ok, parent, preparation} <-
           if(dependency,
             do: read_cid_cmap(document, dependency, page, font, preparation, seen),
             else: {:ok, nil, preparation}
           ),
         {:ok, dictionary_mode} <- Reader.resolve(document, dictionary["WMode"]),
         {:ok, mode} <- cmap_mode(dictionary_mode, stream, parent, page, font),
         {:ok, local} <- parse_cid_cmap(stream, page, font, parent && parent.codespaces) do
      base = parent || %{mappings: %{}, notdef: %{}, identity: false}

      cmap = %{
        local
        | mappings: Map.merge(base.mappings, local.mappings),
          notdef: Map.merge(base.notdef, local.notdef)
      }

      # A derived Encoding can retain the predefined Unicode codes whose CID
      # mapping is unchanged. An override needs its own ToUnicode mapping.
      unicode_mappings =
        case base[:unicode_mappings] do
          nil ->
            nil

          inherited ->
            overridden = for {code, cid} <- local.mappings, inherited[code] != cid, do: code
            Map.drop(inherited, overridden)
        end

      {:ok,
       Map.merge(cmap, %{identity: base.identity, mode: mode, unicode_mappings: unicode_mappings}),
       preparation}
    end
  end

  defp cmap_mode(dictionary_mode, stream, parent, page, font) do
    mode =
      dictionary_mode ||
        case Regex.run(
               ~r/\/WMode#{@cmap_space}+([^#{@cmap_whitespace}]+)#{@cmap_space}+def\b/,
               stream
             ) do
          [_, "0"] -> 0
          [_, "1"] -> 1
          [_, _] -> :invalid
          nil -> if parent, do: parent.mode, else: 0
        end

    if mode in [0, 1],
      do: {:ok, mode},
      else:
        error(:cmap, :invalid_pdf_input, "Type0 Encoding WMode must be 0 or 1",
          page: page,
          font: font
        )
  end

  defp read_unicode_cmap(document, value, page, font, preparation, seen) do
    if is_nil(value) do
      {:ok, nil, preparation}
    else
      with {:ok, seen} <- visit_cmap(value, seen, page, font),
           {:ok, dictionary} <- Reader.dictionary(document, value),
           {:ok, stream, preparation} <-
             TextValidator.decoded_stream(document, value, page, preparation),
           {:ok, preparation} <- reserve_cmap_work(stream, preparation, page, font, "ToUnicode"),
           stream = strip_cmap_comments(stream),
           {:ok, base} <- unicode_base(dictionary, stream, page, font),
           {:ok, parent, preparation} <-
             read_unicode_cmap(document, base, page, font, preparation, seen),
           {:ok, cmap, count} <- parse_cmap(stream, page, font, preparation.cmap_bytes, parent) do
        {:ok, cmap, %{preparation | cmap_bytes: count}}
      end
    end
  end

  defp unicode_base(dictionary, stream, page, font) do
    case dictionary["UseCMap"] || named_base(stream) do
      nil ->
        {:ok, nil}

      {:ref, _} = parent ->
        {:ok, parent}

      _ ->
        error(
          :cmap,
          :unsupported_text_encoding,
          "ToUnicode usecmap requires an embedded Unicode CMap",
          page: page,
          font: font
        )
    end
  end

  defp named_base(stream) do
    case Regex.run(~r/\/([^#{@cmap_whitespace}]+)#{@cmap_space}+usecmap\b/, stream) do
      [_, name] -> {:name, name}
      nil -> nil
    end
  end

  defp visit_cmap(value, seen, page, font) do
    cond do
      map_size(seen) >= Limits.get(:max_depth) ->
        error(:cmap, :resource_limit_exceeded, "UseCMap inheritance exceeds max_depth",
          page: page,
          font: font
        )

      Map.has_key?(seen, value) ->
        error(:cmap, :invalid_pdf_input, "UseCMap inheritance contains a cycle",
          page: page,
          font: font
        )

      true ->
        {:ok, Map.put(seen, value, true)}
    end
  end

  defp simple_font_metrics(document, font, preparation) do
    first_char = Map.get(font, "FirstChar", 0)

    with true <- is_integer(first_char) and first_char >= 0,
         {:ok, widths} <- Reader.resolve(document, Map.get(font, "Widths")),
         true <-
           is_nil(widths) or
             (is_list(widths) and Enum.all?(widths, &PdfValidator.valid_number?/1)),
         {:ok, scale, default_width} <- simple_width_scale(document, font),
         {:ok, preparation} <-
           reserve_font_work(preparation, if(is_list(widths), do: length(widths), else: 0)) do
      width_map =
        case widths do
          nil ->
            %{}

          widths ->
            widths
            |> Enum.with_index(first_char)
            |> Map.new(fn {width, code} -> {code, width * scale} end)
        end

      {:ok, width_map, default_width, preparation}
    else
      false -> error(:font, :invalid_pdf_input, "simple font width metrics are malformed")
      {:error, _} = metric_error -> metric_error
    end
  end

  defp simple_width_scale(document, font) do
    if name?(Map.get(font, "Subtype"), "Type3") do
      with {:ok, matrix} <-
             PdfValidator.number_array(document, Map.get(font, "FontMatrix"), 6,
               operation: :extract,
               module: __MODULE__,
               source: "Type3 FontMatrix"
             ) do
        # Type 3 Widths are in glyph space. Only FontMatrix's horizontal
        # component contributes to text advance, even for a rotated glyph.
        {:ok, hd(matrix) * 1000, 0}
      end
    else
      with {:ok, width} <- simple_default_width(document, font) do
        {:ok, 1, width}
      end
    end
  end

  defp simple_default_width(document, font) do
    case Map.get(font, "FontDescriptor") do
      nil ->
        {:ok, 500}

      descriptor ->
        with {:ok, descriptor} <- Reader.dictionary(document, descriptor) do
          width = Map.get(descriptor, "MissingWidth", 500)

          case PdfValidator.valid_number?(width) do
            true -> {:ok, width}
            false -> error(:font, :invalid_pdf_input, "font MissingWidth is malformed")
          end
        end
    end
  end

  defp type0_font_metrics(document, font, preparation) do
    with {:ok, descendants} <- Reader.resolve(document, Map.get(font, "DescendantFonts")),
         [descendant_ref | _] <- descendants do
      cached =
        case descendant_ref do
          {:ref, ref} -> Map.fetch(preparation.cid_metrics, ref)
          _ -> :error
        end

      case cached do
        {:ok, {widths, default_width}} ->
          {:ok, widths, default_width, preparation}

        :error ->
          with {:ok, descendant} <- Reader.dictionary(document, descendant_ref),
               default_width = Map.get(descendant, "DW", 1000),
               true <- PdfValidator.valid_number?(default_width),
               {:ok, values} <- Reader.resolve(document, Map.get(descendant, "W")),
               {:ok, widths, preparation} <- cid_widths(values, preparation) do
            preparation =
              case descendant_ref do
                {:ref, ref} ->
                  %{
                    preparation
                    | cid_metrics: Map.put(preparation.cid_metrics, ref, {widths, default_width})
                  }

                _ ->
                  preparation
              end

            {:ok, widths, default_width, preparation}
          else
            {:error, _} = metric_error -> metric_error
            _ -> error(:font, :invalid_pdf_input, "Type0 descendant font metrics are malformed")
          end
      end
    else
      {:error, _} = metric_error -> metric_error
      _ -> error(:font, :invalid_pdf_input, "Type0 descendant font metrics are malformed")
    end
  end

  defp vertical_metrics(document, font, encoding, preparation) do
    if match?(%{mode: 1}, encoding) do
      with {:ok, [descendant_ref]} <- Reader.resolve(document, font["DescendantFonts"]),
           {:ok, descendant} <- Reader.dictionary(document, descendant_ref),
           {:ok, [origin_y, advance]} <-
             PdfValidator.number_array(document, Map.get(descendant, "DW2", [880, -1000]), 2),
           {:ok, values} <- Reader.resolve(document, descendant["W2"]),
           {:ok, metrics, preparation} <- vertical_widths(values || [], %{}, 0, preparation) do
        {:ok, %{default: {advance, origin_y}, metrics: metrics}, preparation}
      else
        {:error, _} = failure -> failure
        _ -> error(:font, :invalid_pdf_input, "vertical CID font metrics are malformed")
      end
    else
      {:ok, nil, preparation}
    end
  end

  defp vertical_widths(values, metrics, used, preparation) do
    case values do
      [] ->
        {:ok, metrics, preparation}

      [first, listed | rest] when is_integer(first) and first >= 0 and is_list(listed) ->
        count = div(length(listed), 3)

        with true <-
               rem(length(listed), 3) == 0 and Enum.all?(listed, &PdfValidator.valid_number?/1),
             :ok <- validate_cid_width_entries(first, count, used),
             {:ok, preparation} <- reserve_font_work(preparation, count) do
          additions =
            listed
            |> Enum.chunk_every(3)
            |> Enum.with_index(first)
            |> Map.new(fn {[advance, x, y], cid} -> {cid, {advance, x, y}} end)

          vertical_widths(rest, Map.merge(metrics, additions), used + count, preparation)
        else
          false -> error(:font, :invalid_pdf_input, "CID font W2 metrics are malformed")
          {:error, _} = failure -> failure
        end

      [first, last, advance, x, y | rest]
      when is_integer(first) and first >= 0 and is_integer(last) and last >= first ->
        count = last - first + 1

        with true <- Enum.all?([advance, x, y], &PdfValidator.valid_number?/1),
             :ok <- validate_cid_width_entries(first, count, used),
             {:ok, preparation} <- reserve_font_work(preparation, count) do
          additions = Map.new(first..last, &{&1, {advance, x, y}})
          vertical_widths(rest, Map.merge(metrics, additions), used + count, preparation)
        else
          false -> error(:font, :invalid_pdf_input, "CID font W2 metrics are malformed")
          {:error, _} = failure -> failure
        end

      _ ->
        error(:font, :invalid_pdf_input, "CID font W2 array is malformed")
    end
  end

  defp cid_widths(values, preparation) do
    case values do
      nil ->
        {:ok, %{}, preparation}

      values when is_list(values) ->
        parse_cid_widths(values, %{}, 0, preparation)

      _ ->
        error(:font, :invalid_pdf_input, "CID font W array is malformed")
    end
  end

  defp parse_cid_widths(values, widths, entry_count, preparation) do
    case values do
      [] ->
        {:ok, widths, preparation}

      [first, listed | rest] when is_integer(first) and first >= 0 and is_list(listed) ->
        count = length(listed)

        with true <- Enum.all?(listed, &PdfValidator.valid_number?/1),
             :ok <- validate_cid_width_entries(first, count, entry_count),
             {:ok, preparation} <- reserve_font_work(preparation, count) do
          listed_widths =
            Map.new(Enum.with_index(listed, first), fn {width, code} -> {code, width} end)

          parse_cid_widths(
            rest,
            Map.merge(widths, listed_widths),
            entry_count + count,
            preparation
          )
        else
          false -> error(:font, :invalid_pdf_input, "CID font listed widths are malformed")
          {:error, _} = width_error -> width_error
        end

      [first, last, width | rest]
      when is_integer(first) and first >= 0 and is_integer(last) and last >= first and
             is_number(width) ->
        count = last - first + 1

        with true <- PdfValidator.valid_number?(width),
             :ok <- validate_cid_width_entries(first, count, entry_count),
             {:ok, preparation} <- reserve_font_work(preparation, count) do
          range_widths = Map.new(first..last, &{&1, width})

          parse_cid_widths(
            rest,
            Map.merge(widths, range_widths),
            entry_count + count,
            preparation
          )
        else
          false ->
            error(
              :font,
              :invalid_pdf_input,
              "CID font range width exceeds the numeric magnitude limit"
            )

          {:error, _} = width_error ->
            width_error
        end

      _ ->
        error(:font, :invalid_pdf_input, "CID font W array is malformed")
    end
  end

  defp reserve_font_work(preparation, count) do
    work = preparation.font_work + count

    admitted =
      if ResourceBudgetValidator.active?(),
        do:
          ResourceBudgetValidator.reserve(:max_work, count, :font,
            operation: :extract,
            module: __MODULE__
          ),
        else: if(work <= Limits.get(:max_work), do: :ok, else: :error)

    if admitted == :ok do
      {:ok, %{preparation | font_work: work}}
    else
      error(
        :font,
        :resource_limit_exceeded,
        "aggregate font preparation work exceeds max_work"
      )
    end
  end

  defp validate_cid_width_entries(first, count, entry_count) do
    cond do
      entry_count + count > Limits.get(:max_entries) ->
        error(:font, :resource_limit_exceeded, "CID font width entry count exceeds the limit")

      first > @max_cid or (count > 0 and first + count - 1 > @max_cid) ->
        error(:font, :invalid_pdf_input, "CID font W array contains an out-of-range CID")

      true ->
        :ok
    end
  end

  defp decode_string(string, font, page, preparation) do
    remaining = Limits.get(:max_output_bytes) - preparation.extracted_bytes

    {_kind, bytes} = string

    work =
      case font do
        %{cmap: %{lookup_work: work, min_width: width}} ->
          div(byte_size(bytes), width) * work

        %{cid_encoding: %{unicode_mappings: mappings, lookup_work: work, min_width: width}}
        when is_map(mappings) ->
          div(byte_size(bytes), width) * work

        _ ->
          0
      end

    with {:ok, font, preparation} <- prepare_decoding_font(font, preparation, page),
         {:ok, preparation} <- charge_cmap_work(preparation, work, page, font && font.name),
         {:ok, decoded} <- decode_string_bytes(string, font, page, remaining) do
      {:ok, decoded,
       %{preparation | extracted_bytes: preparation.extracted_bytes + byte_size(decoded.text)}}
    end
  end

  defp decode_string_bytes(string, font, page, remaining) do
    {_kind, bytes} = string

    cond do
      is_nil(font) ->
        error(
          :text_encoding,
          :unsupported_text_encoding,
          "text is shown without an active font",
          page: page
        )

      font.cmap ->
        with {:ok, decoded} <- decode_cmap(bytes, font.cmap, page, font.name, remaining) do
          {:ok, Map.put(decoded, :width_codes, width_codes(font, decoded))}
        end

      is_map(font.cid_encoding) and is_map(font.cid_encoding[:unicode_mappings]) ->
        with {:ok, decoded} <- decode_cmap(bytes, font.cid_encoding, page, font.name, remaining) do
          {:ok, Map.put(decoded, :width_codes, width_codes(font, decoded))}
        end

      name?(Map.get(font.dictionary, "Subtype"), "Type0") ->
        error(:text_encoding, :unsupported_text_encoding, "Type0 font has no ToUnicode CMap",
          page: page,
          font: font.name
        )

      true ->
        decode_simple_font(bytes, font, page, remaining)
    end
  end

  defp decode_simple_font(bytes, font, page, remaining) do
    {encoding, differences} = font.simple_encoding

    with {:ok, decoded} <- decode_simple_bytes(bytes, encoding, differences, remaining) do
      {:ok, decoded}
    else
      {:error, {reason, diagnostic}} ->
        {:error, {reason, with_debug_details(diagnostic, page: page, font: font.name)}}
    end
  end

  defp prepare_decoding_font(font, preparation, page) do
    cond do
      is_nil(font) or not is_nil(font.cmap) or name?(Map.get(font.dictionary, "Subtype"), "Type0") ->
        {:ok, font, preparation}

      true ->
        case Map.fetch(preparation.font_encodings, font.encoding_key) do
          {:ok, encoding} ->
            {:ok, Map.put(font, :simple_encoding, encoding), preparation}

          :error ->
            with {:ok, base, differences, preparation} <-
                   font_encoding(font.document, font.dictionary, preparation) do
              encoding = {base, differences}

              preparation = %{
                preparation
                | font_encodings: Map.put(preparation.font_encodings, font.encoding_key, encoding)
              }

              {:ok, Map.put(font, :simple_encoding, encoding), preparation}
            else
              {:error, {reason, diagnostic}} ->
                {:error, {reason, with_debug_details(diagnostic, page: page, font: font.name)}}
            end
        end
    end
  end

  defp font_encoding(document, font, preparation) do
    case Map.get(font, "Encoding") do
      nil ->
        with {:ok, encoding} <- default_font_encoding(font) do
          {:ok, encoding, %{}, preparation}
        end

      {:name, name} ->
        if TextEncoding.supported?(name) do
          {:ok, name, %{}, preparation}
        else
          error(:text_encoding, :unsupported_text_encoding, "simple font encoding is unsupported")
        end

      encoding_ref ->
        with {:ok, encoding} <- Reader.dictionary(document, encoding_ref) do
          base =
            case Map.get(encoding, "BaseEncoding") do
              {:name, name} -> {:ok, name}
              nil -> default_font_encoding(font)
              _ -> :error
            end

          with {:ok, base} <- base,
               true <- TextEncoding.supported?(base),
               {:ok, differences, preparation} <-
                 differences(Map.get(encoding, "Differences"), preparation) do
            {:ok, base, differences, preparation}
          else
            false ->
              error(
                :text_encoding,
                :unsupported_text_encoding,
                "simple font base encoding is unsupported"
              )

            :error ->
              error(:text_encoding, :invalid_pdf_input, "simple font Encoding is malformed")

            {:error, _} = encoding_error ->
              encoding_error
          end
        end
    end
  end

  defp default_font_encoding(font) do
    case Map.get(font, "BaseFont") do
      {:name, base_font} when is_binary(base_font) ->
        if String.valid?(base_font) do
          base_font = base_font |> String.split("+") |> List.last()

          case base_font do
            "Symbol" ->
              {:ok, "SymbolEncoding"}

            "ZapfDingbats" ->
              {:ok, "ZapfDingbatsEncoding"}

            base_font
            when base_font in [
                   "Times-Roman",
                   "Times-Bold",
                   "Times-Italic",
                   "Times-BoldItalic",
                   "Helvetica",
                   "Helvetica-Bold",
                   "Helvetica-Oblique",
                   "Helvetica-BoldOblique",
                   "Courier",
                   "Courier-Bold",
                   "Courier-Oblique",
                   "Courier-BoldOblique"
                 ] ->
              {:ok, "StandardEncoding"}

            _ ->
              error(
                :text_encoding,
                :unsupported_text_encoding,
                "custom simple font has no reliable Unicode encoding"
              )
          end
        else
          error(:text_encoding, :invalid_pdf_input, "font BaseFont name is malformed")
        end

      _ ->
        error(
          :text_encoding,
          :unsupported_text_encoding,
          "simple font has no declared or standard base encoding"
        )
    end
  end

  defp differences(values, preparation) do
    case values do
      nil ->
        {:ok, %{}, preparation}

      values when is_list(values) ->
        with {:ok, preparation} <- reserve_font_work(preparation, length(values)) do
          values
          |> Enum.reduce_while({:ok, %{}, nil}, fn value, {:ok, mappings, code} ->
            case value do
              value when is_integer(value) and value in 0..255 ->
                {:cont, {:ok, mappings, value}}

              {:name, glyph} when is_integer(code) and code in 0..255 ->
                {:cont, {:ok, Map.put(mappings, code, glyph), code + 1}}

              _ ->
                {:halt,
                 error(:text_encoding, :invalid_pdf_input, "font Differences array is malformed")}
            end
          end)
          |> case do
            {:ok, mappings, _code} -> {:ok, mappings, preparation}
            {:error, _} = differences_error -> differences_error
          end
        end

      _ ->
        error(:text_encoding, :invalid_pdf_input, "font Differences entry is malformed")
    end
  end

  defp decode_simple_bytes(bytes, encoding, differences, remaining) do
    bytes
    |> :binary.bin_to_list()
    |> Enum.reduce_while({:ok, [], remaining}, fn code, {:ok, characters, remaining} ->
      case TextEncoding.character(encoding, code, differences) do
        {:ok, character} ->
          case charge_bytes(remaining, byte_size(character), :text) do
            {:ok, remaining} -> {:cont, {:ok, [character | characters], remaining}}
            {:error, _} = limit_error -> {:halt, limit_error}
          end

        :error ->
          {:halt,
           error(
             :text_encoding,
             :unsupported_text_encoding,
             "font encoding cannot be converted to Unicode"
           )}
      end
    end)
    |> case do
      {:ok, characters, _remaining} ->
        {:ok,
         %{text: characters |> Enum.reverse() |> Enum.join(), codes: :binary.bin_to_list(bytes)}}

      decoding_error ->
        decoding_error
    end
  end

  @doc "Reads one encoded composite font character and its CID, independently of ToUnicode."
  @spec drawing_cid(map(), binary()) :: {binary(), non_neg_integer(), binary()} | nil
  def drawing_cid(encoding, bytes) do
    if candidate = next_code(encoding, bytes) do
      {code, rest} = candidate
      {code, cid(encoding, code), rest}
    end
  end

  defp cid(encoding, source) do
    Map.get_lazy(encoding.mappings, source, fn ->
      if encoding.identity,
        do: :binary.decode_unsigned(source),
        else: Map.get(encoding.notdef, source, 0)
    end)
  end

  defp width_codes(font, decoded) do
    case font.cid_encoding do
      %{} = encoding ->
        Enum.map(decoded.source_codes, &cid(encoding, &1))

      nil ->
        decoded.codes
    end
  end

  defp parse_cmap(stream, page, font, cmap_bytes, parent) do
    allowance =
      if ResourceBudgetValidator.active?(),
        do: ResourceBudgetValidator.remaining(:max_decoded_bytes),
        else: Limits.get(:max_decoded_bytes) - cmap_bytes

    with {:ok, codespaces} <-
           parse_codespaces(stream, "ToUnicode", font, parent && parent.codespaces),
         {:ok, mappings, remaining} <- parse_unicode_mappings(stream, allowance),
         mappings = Map.merge((parent && parent.mappings) || %{}, mappings),
         true <- map_size(mappings) > 0,
         :ok <-
           if(ResourceBudgetValidator.active?(),
             do:
               ResourceBudgetValidator.reserve(
                 :max_decoded_bytes,
                 allowance - remaining,
                 :limits,
                 operation: :extract,
                 module: __MODULE__
               ),
             else: :ok
           ) do
      {:ok, with_lookup_cost(%{codespaces: codespaces, mappings: mappings}),
       cmap_bytes + allowance - remaining}
    else
      false ->
        error(:cmap, :unsupported_text_encoding, "ToUnicode CMap has no usable Unicode mappings",
          page: page,
          font: font
        )

      {:error, _} = error ->
        error
    end
  catch
    {:pdf_reader_budget, {:error, {reason, diagnostic}}} ->
      error(:cmap, reason, diagnostic.message, page: page, font: font)
  end

  defp with_lookup_cost(cmap) do
    sizes =
      cmap.codespaces
      |> Enum.map(fn {first, _} -> byte_size(first) end)
      |> Enum.uniq()
      |> Enum.sort(:desc)

    Map.merge(cmap, %{
      sizes: sizes,
      min_width: List.last(sizes),
      lookup_work: length(sizes) * (length(cmap.codespaces) + 1)
    })
  end

  defp parse_cid_cmap(stream, page, font, inherited) do
    with {:ok, codespaces} <- parse_codespaces(stream, "Type0 Encoding", font, inherited),
         {:ok, mappings} <- parse_cid_mappings(stream, ["cidchar", "cidrange"], 0),
         {:ok, notdef} <-
           parse_cid_mappings(stream, ["notdefchar", "notdefrange"], map_size(mappings)) do
      {:ok, with_lookup_cost(%{codespaces: codespaces, mappings: mappings, notdef: notdef})}
    else
      :limit ->
        error(
          :cmap,
          :resource_limit_exceeded,
          "Type0 Encoding CMap entry count exceeds the limit",
          page: page,
          font: font
        )

      :error ->
        error(:cmap, :invalid_pdf_input, "Type0 Encoding CMap mappings are malformed",
          page: page,
          font: font
        )

      {:error, _} = cmap_error ->
        cmap_error
    end
  catch
    {:pdf_reader_budget, {:error, {reason, diagnostic}}} ->
      error(:cmap, reason, diagnostic.message, page: page, font: font)
  end

  defp strip_cmap_comments(stream) do
    # A percent byte inside a hexadecimal string is invalid data, not a comment.
    Regex.replace(~r/<<|<[^>]*>|%[^\r\n\f]*/, stream, fn token ->
      if String.starts_with?(token, "%"), do: "", else: token
    end)
  end

  # Reserve expansion and lookup work independently of retained map cardinality.
  # The normal parsers below remain responsible for syntax and mapping validity.
  defp reserve_cmap_work(stream, preparation, page, font, label) do
    if byte_size(stream) > Limits.get(:max_input_bytes) do
      error(:cmap, :resource_limit_exceeded, "#{label} CMap exceeds max_input_bytes",
        page: page,
        font: font
      )
    else
      reserve_cmap_sections(stream, preparation, page, font, label)
    end
  end

  defp reserve_cmap_sections(stream, preparation, page, font, label) do
    uncommented = strip_cmap_comments(stream)

    mapping_pattern =
      if label == "ToUnicode", do: @unicode_mapping_section, else: @cid_mapping_section

    sections =
      Regex.scan(mapping_pattern, uncommented) ++
        Enum.map(Regex.scan(@codespace_section, uncommented), fn [section, count, _body] ->
          [section, count, "codespacerange"]
        end)

    with {:ok, preparation} <- charge_cmap_work(preparation, byte_size(stream), page, font) do
      Enum.reduce_while(sections, {:ok, preparation}, fn [section, _count, operator],
                                                         {:ok, preparation} ->
        entries =
          case operator do
            range when range in ["bfrange", "cidrange", "notdefrange"] ->
              Regex.scan(
                ~r/<(#{@cmap_hex_body})>#{@cmap_space}*<(#{@cmap_hex_body})>#{@cmap_space}*(?:\[[^\]]*\]|<#{@cmap_hex_body}>|\d+)/,
                section
              )

            _ ->
              Regex.scan(
                ~r/<#{@cmap_hex_body}>#{@cmap_space}*(?:<#{@cmap_hex_body}>|\d+)/,
                section
              )
          end

        Enum.reduce_while(entries, {:ok, preparation}, fn entry, {:ok, preparation} ->
          count =
            case entry do
              [_, first, last] ->
                max(
                  :binary.decode_unsigned(hex_bytes(last)) -
                    :binary.decode_unsigned(hex_bytes(first)) + 1,
                  0
                )

              [_] ->
                1
            end

          case charge_cmap_work(preparation, count, page, font) do
            {:ok, preparation} -> {:cont, {:ok, preparation}}
            error -> {:halt, error}
          end
        end)
        |> case do
          {:ok, preparation} -> {:cont, {:ok, preparation}}
          error -> {:halt, error}
        end
      end)
    end
  end

  defp charge_cmap_work(preparation, work, page, font) do
    used = preparation.cmap_work + work

    admitted =
      if ResourceBudgetValidator.active?(),
        do:
          ResourceBudgetValidator.reserve(:max_work, work, :limits,
            operation: :extract,
            module: __MODULE__
          ),
        else: if(used <= Limits.get(:max_work), do: :ok, else: :error)

    if admitted == :ok do
      {:ok, %{preparation | cmap_work: used}}
    else
      error(
        :limits,
        :resource_limit_exceeded,
        "aggregate CMap processing work exceeds max_work",
        page: page,
        font: font
      )
    end
  end

  defp parse_unicode_mappings(stream, remaining) do
    @unicode_mapping_section
    |> Regex.scan(stream)
    |> Enum.reduce_while({:ok, %{}, remaining}, fn [section, _count, operator],
                                                   {:ok, mappings, remaining} ->
      parsed =
        case operator do
          "bfchar" -> parse_bfchar(section, remaining)
          "bfrange" -> parse_bfrange(section, map_size(mappings), remaining)
        end

      case parsed do
        {:ok, section_mappings, remaining} ->
          mappings = Map.merge(mappings, section_mappings)

          case map_size(mappings) <= Limits.get(:max_entries) do
            true ->
              {:cont, {:ok, mappings, remaining}}

            false ->
              {:halt,
               error(
                 :cmap,
                 :resource_limit_exceeded,
                 "ToUnicode CMap entry count exceeds the limit"
               )}
          end

        {:error, _} = mapping_error ->
          {:halt, mapping_error}
      end
    end)
  end

  defp parse_cid_mappings(stream, operators, existing) do
    @cid_mapping_section
    |> Regex.scan(stream)
    |> Enum.filter(fn [_section, _count, operator] -> operator in operators end)
    |> Enum.reduce_while({:ok, %{}}, fn [section, _count, operator], {:ok, mappings} ->
      parsed =
        case operator do
          "cidchar" ->
            parse_cid_char(section, operator, existing + map_size(mappings))

          "cidrange" ->
            parse_cid_range(section, operator, existing + map_size(mappings), :sequential)

          "notdefchar" ->
            parse_cid_char(section, operator, existing + map_size(mappings))

          "notdefrange" ->
            parse_cid_range(section, operator, existing + map_size(mappings), :constant)
        end

      case parsed do
        {:ok, section_mappings} ->
          {:cont, {:ok, Map.merge(mappings, section_mappings)}}

        failure ->
          {:halt, failure}
      end
    end)
  end

  defp parse_codespaces(stream, label, font, inherited) do
    sections = Regex.scan(@codespace_section, stream)

    sections
    |> Enum.reduce_while({:ok, []}, fn [_, count, section], {:ok, values} ->
      entries = Regex.scan(~r/<(#{@cmap_hex_body})>#{@cmap_space}*<(#{@cmap_hex_body})>/, section)

      valid? =
        PdfValidator.reader_integer(count) == length(entries) and
          cmap_section_consumed?(
            section,
            ~r/<#{@cmap_hex_body}>#{@cmap_space}*<#{@cmap_hex_body}>/
          )

      if valid? do
        parsed =
          Enum.map(entries, fn [_, first, last] -> {hex_bytes(first), hex_bytes(last)} end)

        if Enum.all?(parsed, fn {first, last} ->
             byte_size(first) == byte_size(last) and first <= last
           end) do
          {:cont, {:ok, Enum.reverse(parsed, values)}}
        else
          {:halt,
           error(:cmap, :invalid_pdf_input, "#{label} codespace range is malformed", font: font)}
        end
      else
        {:halt,
         error(:cmap, :invalid_pdf_input, "#{label} codespace count is malformed", font: font)}
      end
    end)
    |> case do
      {:ok, []} when is_nil(inherited) ->
        error(:cmap, :invalid_pdf_input, "#{label} codespace range is missing", font: font)

      {:ok, values} ->
        {:ok, Enum.uniq(Enum.reverse(values, inherited || []))}

      result ->
        result
    end
  end

  defp parse_cid_char(stream, operator, existing) do
    pattern =
      Regex.compile!(
        "(\\d+)#{@cmap_space}+begin#{operator}#{@cmap_space}*(.*?)#{@cmap_space}*end#{operator}",
        "s"
      )

    Regex.scan(pattern, stream)
    |> Enum.reduce_while({:ok, %{}}, fn [_, count, section], {:ok, mappings} ->
      entries = Regex.scan(~r/<(#{@cmap_hex_body})>#{@cmap_space}+(\d+)/, section)

      valid? =
        PdfValidator.reader_integer(count) == length(entries) and
          cmap_section_consumed?(section, ~r/<#{@cmap_hex_body}>#{@cmap_space}+\d+/)

      case valid? do
        true ->
          parsed =
            Enum.map(entries, fn [_, source, cid] ->
              {hex_bytes(source), PdfValidator.reader_integer(cid)}
            end)

          case Enum.all?(parsed, fn {_source, cid} ->
                 cid in 0..@max_cid
               end) do
            true ->
              mappings = Map.merge(mappings, Map.new(parsed))

              case existing + map_size(mappings) <= Limits.get(:max_entries) do
                true -> {:cont, {:ok, mappings}}
                false -> {:halt, :limit}
              end

            false ->
              {:halt, :error}
          end

        false ->
          {:halt, :error}
      end
    end)
  end

  defp parse_cid_range(stream, operator, existing, mapping_type) do
    pattern =
      Regex.compile!(
        "(\\d+)#{@cmap_space}+begin#{operator}#{@cmap_space}*(.*?)#{@cmap_space}+end#{operator}",
        "s"
      )

    Regex.scan(pattern, stream)
    |> Enum.reduce_while({:ok, %{}}, fn [_, declared_count, section], {:ok, mappings} ->
      entries =
        Regex.scan(
          ~r/<(#{@cmap_hex_body})>#{@cmap_space}*<(#{@cmap_hex_body})>#{@cmap_space}*(\d+)/,
          section
        )

      valid? =
        PdfValidator.reader_integer(declared_count) == length(entries) and
          cmap_section_consumed?(
            section,
            ~r/<#{@cmap_hex_body}>#{@cmap_space}*<#{@cmap_hex_body}>#{@cmap_space}*\d+/
          )

      case valid? do
        true ->
          Enum.reduce_while(entries, {:ok, mappings}, fn [_, first, last, cid], {:ok, mappings} ->
            first = hex_bytes(first)
            last = hex_bytes(last)
            cid = PdfValidator.reader_integer(cid)

            case byte_size(first) == byte_size(last) and first <= last do
              true ->
                count = :binary.decode_unsigned(last) - :binary.decode_unsigned(first) + 1

                cond do
                  cid > @max_cid or
                      (mapping_type == :sequential and cid + count - 1 > @max_cid) ->
                    {:halt, :error}

                  existing + map_size(mappings) + count > Limits.get(:max_entries) ->
                    {:halt, :limit}

                  true ->
                    range =
                      0..(count - 1)
                      |> Map.new(fn offset ->
                        mapped_cid =
                          case mapping_type do
                            :sequential -> cid + offset
                            :constant -> cid
                          end

                        {increment_binary(first, offset), mapped_cid}
                      end)

                    {:cont, {:ok, Map.merge(mappings, range)}}
                end

              false ->
                {:halt, :error}
            end
          end)
          |> case do
            {:ok, mappings} -> {:cont, {:ok, mappings}}
            failure -> {:halt, failure}
          end

        false ->
          {:halt, :error}
      end
    end)
  end

  defp parse_bfchar(stream, remaining) do
    Regex.scan(
      ~r/(\d+)#{@cmap_space}+beginbfchar#{@cmap_space}*(.*?)#{@cmap_space}*endbfchar/s,
      stream
    )
    |> Enum.reduce_while({:ok, %{}, remaining}, fn [_, count, section],
                                                   {:ok, mappings, remaining} ->
      entries = Regex.scan(~r/<(#{@cmap_hex_body})>#{@cmap_space}*<(#{@cmap_hex_body})>/, section)

      if PdfValidator.reader_integer(count) == length(entries) and
           cmap_section_consumed?(
             section,
             ~r/<#{@cmap_hex_body}>#{@cmap_space}*<#{@cmap_hex_body}>/
           ) do
        Enum.reduce_while(entries, {:ok, mappings, remaining}, fn [_, source, target],
                                                                  {:ok, mappings, remaining} ->
          source = hex_bytes(source)

          with {:ok, target} <- utf16(hex_bytes(target)),
               {:ok, remaining} <-
                 charge_bytes(remaining, byte_size(source) + byte_size(target), :cmap) do
            {:cont, {:ok, Map.put(mappings, source, target), remaining}}
          else
            {:error, _} = limit_error ->
              {:halt, limit_error}

            _ ->
              {:halt, error(:cmap, :invalid_pdf_input, "ToUnicode bfchar mapping is malformed")}
          end
        end)
        |> case do
          {:ok, mappings, remaining} -> {:cont, {:ok, mappings, remaining}}
          {:error, _} = bfchar_error -> {:halt, bfchar_error}
        end
      else
        {:halt, error(:cmap, :invalid_pdf_input, "ToUnicode bfchar count is malformed")}
      end
    end)
  end

  defp parse_bfrange(stream, existing, remaining) do
    Regex.scan(
      ~r/(\d+)#{@cmap_space}+beginbfrange#{@cmap_space}*(.*?)#{@cmap_space}*endbfrange/s,
      stream
    )
    |> Enum.reduce_while({:ok, %{}, remaining}, fn [_, declared_count, section],
                                                   {:ok, mappings, remaining} ->
      entries =
        Regex.scan(
          ~r/<(#{@cmap_hex_body})>#{@cmap_space}*<(#{@cmap_hex_body})>#{@cmap_space}*(\[[^\]]*\]|<#{@cmap_hex_body}>)/,
          section
        )

      declared_count = PdfValidator.reader_integer(declared_count)

      section_valid? =
        declared_count == length(entries) and
          cmap_section_consumed?(
            section,
            ~r/<#{@cmap_hex_body}>#{@cmap_space}*<#{@cmap_hex_body}>#{@cmap_space}*(?:\[[^\]]*\]|<#{@cmap_hex_body}>)/
          )

      if section_valid? do
        entries
        |> Enum.reduce_while({:ok, mappings, remaining}, fn [_, first, last, target],
                                                            {:ok, mappings, remaining} ->
          first = hex_bytes(first)
          last = hex_bytes(last)

          with true <- byte_size(last) == byte_size(first),
               true <- first <= last,
               count <- :binary.decode_unsigned(last) - :binary.decode_unsigned(first) + 1,
               true <- count + existing + map_size(mappings) <= Limits.get(:max_entries),
               {:ok, entries, remaining} <- bfrange_entries(first, count, target, remaining) do
            {:cont, {:ok, Map.merge(mappings, entries), remaining}}
          else
            {:error, _} = limit_error ->
              {:halt, limit_error}

            _ ->
              {:halt, error(:cmap, :invalid_pdf_input, "ToUnicode bfrange mapping is malformed")}
          end
        end)
        |> case do
          {:ok, mappings, remaining} -> {:cont, {:ok, mappings, remaining}}
          {:error, _} = bfrange_error -> {:halt, bfrange_error}
        end
      else
        {:halt, error(:cmap, :invalid_pdf_input, "ToUnicode bfrange count is malformed")}
      end
    end)
  end

  defp cmap_section_consumed?(section, entry_pattern) do
    section
    |> then(&Regex.replace(entry_pattern, &1, ""))
    |> then(&Regex.match?(~r/\A#{@cmap_space}*\z/, &1))
  end

  defp bfrange_entries(first, count, target, remaining) do
    case target do
      "[" <> array ->
        targets = for [_, target] <- Regex.scan(~r/<(#{@cmap_hex_body})>/, array), do: target

        if length(targets) == count and
             cmap_section_consumed?(
               String.trim_trailing(array, "]"),
               ~r/<#{@cmap_hex_body}>/
             ) do
          Enum.with_index(targets)
          |> Enum.reduce_while({:ok, %{}, remaining}, fn {target, offset},
                                                         {:ok, mappings, remaining} ->
            with {:ok, target} <- utf16(hex_bytes(target)),
                 {:ok, remaining} <-
                   charge_bytes(remaining, byte_size(first) + byte_size(target), :cmap) do
              {:cont,
               {:ok, Map.put(mappings, increment_binary(first, offset), target), remaining}}
            else
              error -> {:halt, error}
            end
          end)
        else
          error(
            :cmap,
            :invalid_pdf_input,
            "ToUnicode bfrange array is malformed or its length is invalid"
          )
        end

      target ->
        target = target |> String.trim_leading("<") |> String.trim_trailing(">") |> hex_bytes()

        0..(count - 1)
        |> Enum.reduce_while({:ok, %{}, remaining}, fn offset, {:ok, mappings, remaining} ->
          with source when is_binary(source) <- increment_binary(first, offset),
               destination when is_binary(destination) <- increment_binary(target, offset),
               {:ok, text} <- utf16(destination),
               {:ok, remaining} <-
                 charge_bytes(remaining, byte_size(source) + byte_size(text), :cmap) do
            {:cont, {:ok, Map.put(mappings, source, text), remaining}}
          else
            {:error, _} = limit_error ->
              {:halt, limit_error}

            _ ->
              {:halt, error(:cmap, :invalid_pdf_input, "ToUnicode bfrange destination overflows")}
          end
        end)
    end
  end

  defp decode_cmap(bytes, cmap, page, font, remaining) do
    decode_cmap_bytes(bytes, cmap, page, font, [], [], [], remaining)
  end

  defp next_code(cmap, bytes) do
    Enum.find_value(cmap.sizes, fn size ->
      if byte_size(bytes) >= size do
        <<code::binary-size(^size), rest::binary>> = bytes

        if cmap.codespaces == [] or
             Enum.any?(cmap.codespaces, fn {first, last} ->
               byte_size(first) == size and code >= first and code <= last
             end),
           do: {code, rest}
      end
    end)
  end

  defp decode_cmap_bytes(bytes, cmap, page, font, text_acc, codes, source_codes, remaining) do
    case bytes do
      <<>> ->
        {:ok,
         %{
           text: text_acc |> Enum.reverse() |> Enum.join(),
           codes: Enum.reverse(codes),
           source_codes: Enum.reverse(source_codes)
         }}

      bytes ->
        candidate = next_code(cmap, bytes)

        if candidate do
          {code, rest} = candidate

          case unicode_mapping(cmap, code) do
            mapped_text when is_binary(mapped_text) ->
              with {:ok, remaining} <- charge_bytes(remaining, byte_size(mapped_text), :text) do
                decode_cmap_bytes(
                  rest,
                  cmap,
                  page,
                  font,
                  [mapped_text | text_acc],
                  [:binary.decode_unsigned(code) | codes],
                  [code | source_codes],
                  remaining
                )
              else
                {:error, {reason, diagnostic}} ->
                  {:error, {reason, with_debug_details(diagnostic, page: page, font: font)}}
              end

            _ ->
              error(
                :text_encoding,
                :unsupported_text_encoding,
                "CMap has no Unicode mapping for a shown character code",
                page: page,
                font: font
              )
          end
        else
          error(
            :text_encoding,
            :unsupported_text_encoding,
            "shown character code is outside the CMap codespace",
            page: page,
            font: font
          )
        end
    end
  end

  defp unicode_mapping(cmap, code) do
    case Map.get(cmap[:unicode_mappings] || cmap.mappings, code) do
      cid when is_integer(cid) ->
        :unicode.characters_to_binary(code, {:utf16, :big}, :utf8)

      value ->
        value
    end
  end

  defp charge_bytes(remaining, bytes, kind) do
    if bytes <= remaining do
      {:ok, remaining - bytes}
    else
      message =
        case kind do
          :text -> "aggregate extracted text bytes exceed the limit"
          :cmap -> "aggregate expanded CMap bytes exceed the limit"
        end

      error(:limits, :resource_limit_exceeded, message)
    end
  end

  defp matrix_value(document, values) do
    case values do
      nil ->
        {:ok, [1.0, 0.0, 0.0, 1.0, 0.0, 0.0]}

      values ->
        with {:ok, matrix} <-
               PdfValidator.number_array(document, values, 6,
                 operation: :extract,
                 module: __MODULE__
               ) do
          {:ok, Enum.map(matrix, &(&1 * 1.0))}
        end
    end
  end

  defp required_value(dictionary, key, label, page) do
    case Map.get(dictionary, key) do
      nil ->
        error(:resources, :invalid_pdf_input, "#{label} resource #{key} is missing", page: page)

      value ->
        {:ok, value}
    end
  end

  defp name?(value, expected) do
    case value do
      {:name, value} -> value == expected
      _ -> false
    end
  end

  defp hex_bytes(hex) do
    # Callers admit only hex digits and the specified whitespace bytes.
    # Padding applies after whitespace removal, including embedded CMaps.
    hex = Regex.replace(~r/[#{@cmap_whitespace}]/, hex, "")
    hex = if rem(byte_size(hex), 2) == 1, do: hex <> "0", else: hex
    Base.decode16!(hex, case: :mixed)
  end

  defp utf16(bytes) do
    case :unicode.characters_to_binary(bytes, {:utf16, :big}, :utf8) do
      value when is_binary(value) -> {:ok, value}
      _ -> :error
    end
  end

  defp increment_binary(binary, offset) do
    size = bit_size(binary)
    value = :binary.decode_unsigned(binary) + offset

    case value < 1 <<< size do
      true -> <<value::unsigned-big-size(size)>>
      false -> nil
    end
  end

  defp with_debug_details(diagnostic, details) do
    message =
      Enum.reduce(details, diagnostic.message, fn detail, message ->
        case detail do
          {:page, page} -> "#{message}; page #{page}"
          {:font, font} -> "#{message}; font #{font}"
        end
      end)

    Map.put(diagnostic, :message, message)
  end

  defp error(stage, reason, message, details \\ []) do
    {pdf_details, diagnostic_options} = Keyword.split(details, [:page, :font])

    {:error, {reason, diagnostic}} =
      Diagnostics.error(
        stage,
        reason,
        message,
        Keyword.merge([operation: :extract, module: __MODULE__], diagnostic_options)
      )

    message =
      Enum.reduce(pdf_details, diagnostic.message, fn detail, message ->
        case detail do
          {:page, page} -> "#{message}; page #{page}"
          {:font, font} -> "#{message}; font #{font}"
        end
      end)

    {:error, {reason, Map.put(diagnostic, :message, message)}}
  end
end
