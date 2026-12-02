defmodule NativeElixirPdfUtilities.Validators.PdfColorValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.{InfoCodec, ObjectMapping, Reader}

  alias NativeElixirPdfUtilities.Validators.{
    IccProfileValidator,
    PdfValidator,
    PdfVersionValidator,
    ResourceBudgetValidator
  }

  @type intent :: %{
          subtype: binary(),
          value: PdfValidator.value(),
          signature: term(),
          pdf20: [binary()]
        }
  @type page_intents :: %{local: [intent()], effective: [intent()]}
  @type intents :: %{catalog: [intent()], pages: %{PdfValidator.ref() => page_intents()}}

  @intent_subtypes ~w(GTS_PDFX GTS_PDFA1 ISO_PDFE1)
  @intent_keys [
    :icc_profile,
    :subtype,
    :output_condition_identifier,
    :description,
    :registry_name
  ]

  @doc "Prepares generated output intents against the final page count and PDF target."
  @spec prepare_authored_intents(keyword(), non_neg_integer(), PdfVersionValidator.target()) ::
          {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def prepare_authored_intents(options, page_count, target) do
    document = Keyword.get(options, :output_intent)
    pages = Keyword.get(options, :page_output_intents, %{})

    cond do
      not is_map(pages) ->
        authored_error("page_output_intents must map one-based page numbers to output intents")

      Enum.any?(Map.keys(pages), &(not is_integer(&1) or &1 < 1 or &1 > page_count)) ->
        authored_error(
          "page_output_intents contains a page number outside the paginated document"
        )

      true ->
        with :ok <-
               if(map_size(pages) > 0,
                 do:
                   PdfVersionValidator.require_version(
                     target,
                     {2, 0},
                     "page-level output intents"
                   ),
                 else: :ok
               ),
             {:ok, catalog} <-
               if(is_nil(document), do: {:ok, nil}, else: authored_intent(document)),
             {:ok, pages} <- authored_page_intents(pages) do
          {:ok, %{catalog: catalog, pages: pages}}
        end
    end
  end

  defp authored_page_intents(pages) do
    Enum.reduce_while(pages, {:ok, %{}}, fn {number, value}, {:ok, prepared} ->
      case authored_intent(value) do
        {:ok, intent} ->
          {:cont, {:ok, Map.put(prepared, number, intent)}}

        {:error, {reason, diagnostic}} ->
          {:halt,
           {:error, {reason, Diagnostics.with_context(diagnostic, source: "page #{number}")}}}
      end
    end)
  end

  defp authored_intent(intent) do
    intent = if Keyword.keyword?(intent), do: Map.new(intent), else: intent

    case intent do
      %{icc_profile: bytes, subtype: subtype, output_condition_identifier: identifier}
      when is_binary(bytes) ->
        subtype = if is_atom(subtype), do: Atom.to_string(subtype), else: subtype
        description = intent[:description]
        registry = intent[:registry_name]

        cond do
          Enum.any?(Map.keys(intent), &(&1 not in @intent_keys)) or
              subtype not in @intent_subtypes ->
            authored_error("output intent requires supported options and subtype")

          not intent_text?(identifier) or (description != nil and not intent_text?(description)) or
              (registry != nil and not intent_text?(registry)) ->
            authored_error(
              "output intent identifier, description and registry must be non-empty UTF-8 text"
            )

          is_nil(registry) and is_nil(description) ->
            authored_error("a custom output condition requires a human-readable description")

          true ->
            with :ok <-
                   ResourceBudgetValidator.reserve(
                     :max_input_bytes,
                     byte_size(bytes),
                     :output_intent
                   ),
                 {:ok, components} <- IccProfileValidator.validate(bytes) do
              values =
                [
                  {"OutputConditionIdentifier", identifier},
                  {"Info", description},
                  {"RegistryName", registry}
                ]
                |> Enum.reject(fn {_key, value} -> is_nil(value) end)
                |> Map.new(fn {key, text} -> {key, InfoCodec.encode_text(text)} end)
                |> Map.put("Type", {:name, "OutputIntent"})
                |> Map.put("S", {:name, subtype})

              {:ok, %{dictionary: values, profile: bytes, components: components}}
            end
        end

      _ ->
        authored_error(
          "output intent requires ICC bytes, subtype and output_condition_identifier"
        )
    end
  end

  defp intent_text?(value),
    do: is_binary(value) and String.valid?(value) and String.trim(value) != ""

  defp authored_error(message), do: Diagnostics.error(:output_intent, :invalid_options, message)

  @doc "Resolves a source's retained page output intents and keeps their original references."
  @spec prepare_output_intents(
          map(),
          [{PdfValidator.ref(), pos_integer(), map()}],
          tuple(),
          keyword()
        ) ::
          {:ok, intents()} | {:error, Diagnostics.detailed_error()}
  def prepare_output_intents(source, pages, target, opts) do
    catalog = Map.get(source.catalog, "OutputIntents")

    if pages == [] or
         (is_nil(catalog) and
            Enum.all?(pages, fn {_, _, page} -> not Map.has_key?(page, "OutputIntents") end)) do
      {:ok, %{catalog: [], pages: %{}}}
    else
      PdfValidator.with_reader_budget(fn ->
        PdfValidator.with_reference_resolution(opts, fn opts ->
          with {:ok, catalog} <- read_intents(source.document, catalog, opts) do
            pages
            |> Enum.reduce_while({:ok, %{}, %{}}, fn {ref, number, page}, {:ok, result, cache} ->
              entry = Map.get(page, "OutputIntents")

              local_result =
                case Map.fetch(cache, entry) do
                  {:ok, intents} -> {:ok, intents}
                  :error -> read_intents(source.document, entry, opts)
                end

              with {:ok, local} <- local_result,
                   effective = effective_intents(catalog, local),
                   :ok <- validate_intent_version(effective, target, number, opts) do
                {:cont,
                 {:ok, Map.put(result, ref, %{local: local, effective: effective}),
                  Map.put(cache, entry, local)}}
              else
                {:error, _} = error -> {:halt, error}
              end
            end)
            |> case do
              {:ok, result, _cache} -> {:ok, %{catalog: catalog, pages: result}}
              {:error, _} = error -> error
            end
          end
        end)
      end)
    end
  end

  @doc "Checks that the target pages supply the output intents required by imported artwork."
  @spec validate_overlay_intents(map(), map(), [{map(), map()}], PdfVersionValidator.target()) ::
          :ok | {:error, Diagnostics.detailed_error()}
  def validate_overlay_intents(source, destination, pairs, target) do
    source_pages = overlay_intent_pages(pairs, 0)

    with {:ok, source_intents} <- prepare_output_intents(source, source_pages, target, []),
         true <- map_size(source_intents.pages) > 0,
         {:ok, destination_intents} <-
           prepare_output_intents(destination, overlay_intent_pages(pairs, 1), target, []) do
      validate_each(pairs, fn {source_page, target_page} ->
        source = Map.fetch!(source_intents.pages, source_page.ref).effective

        destination =
          Map.get(destination_intents.pages, target_page.ref, %{effective: []}).effective

        if intent_signatures(source) -- intent_signatures(destination) == [] do
          :ok
        else
          intent_error(
            "overlay page #{source_page.page_number} /OutputIntents cannot be preserved on target page #{target_page.page_number}",
            []
          )
        end
      end)
    else
      false -> :ok
      {:error, _} = failure -> failure
    end
  end

  defp overlay_intent_pages(pairs, index) do
    pairs
    |> Stream.map(&elem(&1, index))
    |> Enum.uniq_by(& &1.ref)
    |> Enum.map(&{&1.ref, &1.page_number, &1.dictionary})
  end

  @doc "Returns original indirect objects needed by the effective retained output intents."
  @spec output_intent_references(intents()) :: [PdfValidator.ref()]
  def output_intent_references(intents) do
    intents.pages
    |> Map.values()
    |> Enum.flat_map(fn page -> Enum.map(page.effective, & &1.value) end)
    |> Enum.uniq()
    |> ObjectMapping.references()
  end

  @doc "Places compatible source intents at catalog or page scope in the rebuilt document."
  @spec plan_output_intents([map()], PdfVersionValidator.target(), keyword()) ::
          {:ok, {non_neg_integer(), list()} | nil, [map()]}
          | {:error, Diagnostics.detailed_error()}
  def plan_output_intents(inputs, target, opts) do
    if Enum.all?(inputs, &(map_size(&1.output_intents.pages) == 0)) do
      {:ok, nil, place_intents(inputs, nil, fn _ -> nil end)}
    else
      pages =
        inputs
        |> Enum.with_index()
        |> Enum.flat_map(fn {input, index} ->
          for ref <- input.pages do
            page = Map.get(input.output_intents.pages, ref, %{effective: []})
            {index, page.effective}
          end
        end)

      case Enum.uniq_by(pages, fn {_, intents} -> intent_signatures(intents) end) do
        [{index, intents}] ->
          catalog = catalog_plan(index, intents)
          {:ok, catalog, place_intents(inputs, catalog, fn _ -> nil end)}

        _different when target == {1, 7} ->
          PdfVersionValidator.require_version(
            target,
            {2, 0},
            "different retained page /OutputIntents",
            opts
          )

        _different ->
          case common_catalog(inputs, pages) do
            nil -> {:ok, nil, place_intents(inputs, nil, &intent_values(&1.effective))}
            catalog -> {:ok, catalog, place_intents(inputs, catalog, &intent_values(&1.local))}
          end
      end
    end
  end

  defp common_catalog(inputs, pages) do
    # Keep the original catalog baseline when every retained source shares it,
    # including a retained page that uses the entire baseline.
    shared =
      for input <- inputs, input.pages != [], do: intent_signatures(input.output_intents.catalog)

    with [[_ | _] = signature] <- Enum.uniq(shared),
         {index, intents} <-
           Enum.find(pages, fn {_, intents} -> intent_signatures(intents) == signature end) do
      catalog_plan(index, intents)
    else
      _ -> nil
    end
  end

  defp place_intents(inputs, catalog, page_value) do
    inputs
    |> Enum.with_index()
    |> Enum.map(fn {input, index} ->
      %{
        catalog:
          case catalog do
            {^index, values} -> values
            _ -> nil
          end,
        pages:
          Map.new(input.output_intents.pages, fn {ref, intent} -> {ref, page_value.(intent)} end)
      }
    end)
  end

  defp catalog_plan(index, intents) do
    case intent_values(intents) do
      nil -> nil
      values -> {index, values}
    end
  end

  defp intent_values(intents) do
    case intents do
      [] -> nil
      intents -> Enum.map(intents, & &1.value)
    end
  end

  defp intent_signatures(intents), do: Enum.map(intents, & &1.signature)

  defp effective_intents(catalog, local) do
    # ISO 32000-2, 14.11.5. A page intent takes priority over the catalog
    # intent for its output standard. Other output standards still apply.
    overrides = MapSet.new(local, & &1.subtype)
    local ++ Enum.reject(catalog, &MapSet.member?(overrides, &1.subtype))
  end

  defp read_intents(document, entry, opts) do
    with {:ok, array} <- PdfValidator.resolve(document, entry, opts) do
      case array do
        nil ->
          {:ok, []}

        array when is_list(array) ->
          array
          |> Enum.reduce_while({:ok, []}, fn value, {:ok, intents} ->
            case read_intent(document, value, opts) do
              {:ok, intent} -> {:cont, {:ok, [intent | intents]}}
              {:error, _} = error -> {:halt, error}
            end
          end)
          |> case do
            {:ok, intents} -> {:ok, Enum.reverse(intents)}
            {:error, _} = error -> error
          end

        _ ->
          intent_error("/OutputIntents must be an array", opts)
      end
    end
  end

  defp read_intent(document, value, opts) do
    with {:ok, dictionary} <- PdfValidator.dictionary(document, value, opts),
         {:ok, {:name, subtype}} <- PdfValidator.resolve(document, dictionary["S"], opts),
         {:ok, profile} <- profile_signature(document, dictionary["DestOutputProfile"], opts),
         dictionary_signature = Map.drop(dictionary, ["Type", "DestOutputProfile"]),
         {:ok, signature} <-
           intent_signature(document, dictionary_signature, %{}, opts) do
      # ISO 32000-2, Table 401 introduced these output intent entries.
      pdf20 =
        for key <- ~w(DestOutputProfileRef MixingHints SpectralData),
            Map.has_key?(dictionary, key),
            do: "/#{key}"

      # ISO 32000-2, 7.9.2.2 added UTF-8 as a text string encoding.
      utf8 =
        for key <- ~w(OutputCondition OutputConditionIdentifier RegistryName Info),
            match?({:bytes, <<0xEF, 0xBB, 0xBF, _::binary>>}, signature[key]),
            do: "/#{key} encoded as UTF-8"

      {:ok,
       %{subtype: subtype, signature: {signature, profile}, value: value, pdf20: pdf20 ++ utf8}}
    else
      {:ok, _} -> intent_error("an /OutputIntents dictionary requires an /S name", opts)
      {:error, _} = error -> error
    end
  end

  defp profile_signature(document, value, opts) do
    with {:ok, profile} <- PdfValidator.resolve(document, value, opts) do
      if is_nil(profile) do
        {:ok, nil}
      else
        # Compression and source object numbers do not change the ICC profile.
        # If its filter is outside the decoder's support, only identical
        # encoded profiles and stream dictionaries can be treated as equal.
        case Reader.decoded_stream(document, value) do
          {:ok, bytes} ->
            dictionary = Map.drop(profile, ["Length", "Filter", "DecodeParms"])

            with {:ok, signature} <- intent_signature(document, dictionary, %{}, opts) do
              {:ok, {:decoded_profile, signature, :crypto.hash(:sha256, bytes)}}
            end

          {:error, {:unsupported_pdf_feature, _}} ->
            intent_signature(document, value, %{}, opts)

          {:error, {reason, diagnostic}} ->
            {:error, {reason, Diagnostics.with_context(diagnostic, opts)}}
        end
      end
    end
  end

  defp intent_signature(document, value, seen, opts) do
    PdfValidator.charge_reader_budget(:max_work, 1)

    case value do
      {:ref, ref} ->
        with false <- Map.has_key?(seen, ref),
             {:ok, object} <- Map.fetch(document.objects, ref) do
          seen = Map.put(seen, ref, true)

          if is_binary(object.stream) do
            with {:ok, signature} <-
                   intent_signature(
                     document,
                     Map.delete(object.value, "Length"),
                     seen,
                     opts
                   ) do
              {:ok, {:stream, signature, :crypto.hash(:sha256, object.stream)}}
            end
          else
            intent_signature(document, object.value, seen, opts)
          end
        else
          _ -> intent_error("unresolvable /OutputIntents dependency", opts)
        end

      collection when is_map(collection) or is_list(collection) ->
        collection
        |> Enum.reduce_while({:ok, []}, fn item, {:ok, result} ->
          {key, child} = if is_map(collection), do: item, else: {nil, item}

          case intent_signature(document, child, seen, opts) do
            {:ok, signature} -> {:cont, {:ok, [{key, signature} | result]}}
            {:error, _} = error -> {:halt, error}
          end
        end)
        |> case do
          {:ok, result} when is_map(collection) -> {:ok, Map.new(result)}
          {:ok, result} -> {:ok, Enum.reverse(result)}
          {:error, _} = error -> error
        end

      {kind, bytes} when kind in [:string, :hex] ->
        {:ok, {:bytes, bytes}}

      _ ->
        {:ok, value}
    end
  end

  defp validate_intent_version(intents, target, number, opts) do
    validate_each(intents, fn intent ->
      validate_each(intent.pdf20, fn key ->
        PdfVersionValidator.require_version(
          target,
          {2, 0},
          "source page #{number} output intent #{key}",
          opts
        )
      end)
    end)
  end

  defp intent_error(message, opts) do
    Diagnostics.error(:version, :unsupported_pdf_feature, message, opts)
  end

  @doc "Checks colour features in the parsed objects retained for artwork import."
  @spec validate_import(map(), PdfVersionValidator.version(), keyword()) ::
          :ok | {:error, Diagnostics.detailed_error()}
  def validate_import(document, target, opts) do
    values = Stream.map(document.objects, fn {_ref, object} -> object.value end)
    validate_values_for_target(document, values, target, opts)
  end

  @doc "Checks colour settings in prepared values against the selected output version."
  @spec validate_values_for_target(map(), Enumerable.t(), PdfVersionValidator.target(), keyword()) ::
          :ok | {:error, Diagnostics.detailed_error()}
  def validate_values_for_target(document, values, target, opts) do
    if target < {2, 0} do
      PdfValidator.with_reader_budget(fn ->
        PdfValidator.with_reference_resolution(opts, fn opts ->
          # ISO 32000-2, 8.6.5.9 and Table 57. Look at parsed values, including
          # nested resource dictionaries, while leaving encoded streams opaque.
          validate_values(values, document, target, opts)
        end)
      end)
    else
      :ok
    end
  end

  defp validate_values(values, document, target, opts) do
    validate_each(values, fn
      dictionary when is_map(dictionary) ->
        with :ok <- validate_dictionary(dictionary, document, target, opts) do
          validate_values(Map.values(dictionary), document, target, opts)
        end

      array when is_list(array) ->
        validate_values(array, document, target, opts)

      _ ->
        :ok
    end)
  end

  defp validate_dictionary(dictionary, document, target, opts) do
    with :ok <- validate_shading_pattern(dictionary, document, target, opts),
         :ok <- validate_typed_state(dictionary, document, target, opts),
         :ok <- validate_image_measurement(dictionary, document, target, opts) do
      case Map.fetch(dictionary, "Resources") do
        {:ok, entry} ->
          # ISO 32000-1, 7.8.3: the ExtGState category maps resource names to
          # parameter dictionaries, which may omit their Type entry.
          with {:ok, %{"ExtGState" => states}} <- PdfValidator.resolve(document, entry, opts),
               {:ok, names} when is_map(names) <- PdfValidator.resolve(document, states, opts) do
            validate_each(Map.values(names), &validate_graphics_state(&1, document, target, opts))
          else
            {:ok, _} -> :ok
            {:error, _} = error -> error
          end

        :error ->
          :ok
      end
    end
  end

  defp validate_image_measurement(dictionary, document, target, opts) do
    if Map.has_key?(dictionary, "Subtype") and
         (Map.has_key?(dictionary, "Measure") or Map.has_key?(dictionary, "PtData")) do
      with {:ok, {:name, "Image"}} <- PdfValidator.resolve(document, dictionary["Subtype"], opts),
           {:ok, measure} <- PdfValidator.resolve(document, dictionary["Measure"], opts),
           {:ok, points} <- PdfValidator.resolve(document, dictionary["PtData"], opts) do
        case {measure, points} do
          {nil, nil} -> :ok
          {nil, _} -> PdfVersionValidator.require_version(target, {2, 0}, "image /PtData", opts)
          {_, _} -> PdfVersionValidator.require_version(target, {2, 0}, "image /Measure", opts)
        end
      else
        {:ok, _} -> :ok
        {:error, _} = error -> error
      end
    else
      :ok
    end
  end

  defp validate_shading_pattern(dictionary, document, target, opts) do
    case dictionary do
      %{"PatternType" => type, "ExtGState" => state} ->
        validate_state_for_type(type, 2, state, document, target, opts)

      _ ->
        :ok
    end
  end

  defp validate_typed_state(dictionary, document, target, opts) do
    case dictionary do
      %{"Type" => type, "UseBlackPtComp" => _setting} ->
        validate_state_for_type(type, {:name, "ExtGState"}, dictionary, document, target, opts)

      _ ->
        :ok
    end
  end

  defp validate_state_for_type(type, expected, state, document, target, opts) do
    # ISO 32000-1, 7.3.10 permits indirect objects. Apply the same rule to
    # direct and resolved dictionary types and pattern type integers.
    with {:ok, ^expected} <- PdfValidator.resolve(document, type, opts) do
      validate_graphics_state(state, document, target, opts)
    else
      {:ok, _} -> :ok
      {:error, _} = error -> error
    end
  end

  defp validate_graphics_state(value, document, target, opts) do
    with {:ok, %{"UseBlackPtComp" => setting}} <- PdfValidator.resolve(document, value, opts),
         {:ok, {:name, _}} <- PdfValidator.resolve(document, setting, opts) do
      PdfVersionValidator.require_version(target, {2, 0}, "/UseBlackPtComp", opts)
    else
      {:ok, _} -> :ok
      {:error, _} = error -> error
    end
  end

  defp validate_each(values, validate) do
    Enum.reduce_while(values, :ok, fn value, :ok ->
      PdfValidator.charge_reader_budget(:max_work, 1)

      case validate.(value) do
        :ok -> {:cont, :ok}
        {:error, _} = error -> {:halt, error}
      end
    end)
  end
end
