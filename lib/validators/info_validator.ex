defmodule NativeElixirPdfUtilities.Validators.InfoValidator do
  @moduledoc """
  Validation and normalization for PDF information inspection and updates.

  The validator consumes the shared reader context, resolves the active
  information dictionary, validates supported field values, prepares effective
  page geometry, and produces metadata patches that writers can serialize
  without reinterpreting caller input.
  """

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Limits
  alias NativeElixirPdfUtilities.Pdf.InfoCodec
  alias NativeElixirPdfUtilities.Validators.PdfDateValidator
  alias NativeElixirPdfUtilities.Validators.PdfValidator
  alias NativeElixirPdfUtilities.Validators.PdfVersionValidator
  alias NativeElixirPdfUtilities.Validators.CollectionValidator

  alias NativeElixirPdfUtilities.Validators.ProtectionValidator
  alias NativeElixirPdfUtilities.Validators.ResourceBudgetValidator
  alias NativeElixirPdfUtilities.Validators.XmpValidator

  @field_keys %{
    title: "Title",
    author: "Author",
    subject: "Subject",
    keywords: "Keywords",
    producer: "Producer",
    creation_date: "CreationDate",
    modification_date: "ModDate"
  }

  @text_fields [:title, :author, :subject, :keywords, :producer]
  @date_fields [:creation_date, :modification_date]

  @typedoc "Normalized common PDF information fields."
  @type info :: %{
          required(:title) => String.t() | nil,
          required(:author) => String.t() | nil,
          required(:subject) => String.t() | nil,
          required(:keywords) => String.t() | nil,
          required(:producer) => String.t() | nil,
          required(:creation_date) => NaiveDateTime.t() | nil,
          required(:modification_date) => NaiveDateTime.t() | nil
        }

  @typedoc """
  One effective page size.

  Width and height are PDF points. MediaBox coordinates remain in the page's
  default user-space units before applying its UserUnit scale.
  """
  @type page_size :: %{
          required(:page_number) => pos_integer(),
          required(:width) => float(),
          required(:height) => float(),
          required(:unit) => :point,
          required(:rotation) => 0 | 90 | 180 | 270,
          required(:media_box) => %{
            required(:left) => float(),
            required(:bottom) => float(),
            required(:right) => float(),
            required(:top) => float()
          }
        }

  @typedoc "Validated caller patch keyed by PDF information dictionary names."
  @type patch :: %{optional(binary()) => PdfValidator.value() | :remove}

  @doc false
  @spec validate_incremental_object_capacity(term(), term()) ::
          :ok | {:error, {atom(), Diagnostics.diagnostic()}}
  def validate_incremental_object_capacity(trailer, xref) do
    case NativeElixirPdfUtilities.Validators.IncrementalValidator.validate_object_capacity(
           %{document: %{trailer: trailer, xref: xref}},
           1
         ) do
      {:error, {:resource_limit_exceeded, _}} ->
        Diagnostics.error(
          :limits,
          :resource_limit_exceeded,
          "PDF object count cannot accommodate an information update"
        )

      result ->
        result
    end
  end

  @doc false
  @spec read_options(term()) :: {:ok, keyword()} | {:error, Diagnostics.detailed_error()}
  def read_options(opts) do
    if Keyword.keyword?(opts) and
         Keyword.get_values(opts, :source) in [[], [:auto], [:info], [:prefer_xmp]] do
      with {:ok, _} <- ProtectionValidator.input_options(Keyword.delete(opts, :source)),
           do: {:ok, opts}
    else
      Diagnostics.error(
        :options,
        :invalid_options,
        "expected an optional password and a metadata source of :auto, :info or :prefer_xmp"
      )
    end
  end

  @doc """
  Reads common fields using the effective PDF version or an explicit metadata source.
  """
  @spec prepare_info(PdfValidator.context(), :auto | :info | :prefer_xmp) ::
          {:ok, info()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_info(context, source \\ :auto) do
    ResourceBudgetValidator.with_budget(fn ->
      with {:ok, _document, dictionary} <- information_dictionary(context) do
        cond do
          source == :info ->
            normalized_info(context, dictionary, nil)

          source == :prefer_xmp or get_in(context, [:declaration, :version]) == {2, 0} ->
            with {:ok, metadata} <- XmpValidator.load(context),
                 do: normalized_info(context, dictionary, metadata)

          true ->
            with {:ok, info} <- normalized_info(context, dictionary, nil),
                 do: fill_missing_from_xmp(context, info)
        end
      end
    end)
  end

  defp fill_missing_from_xmp(context, info) do
    missing = Enum.filter(@field_keys, fn {field, _} -> is_nil(info[field]) end)

    if missing == [] do
      {:ok, info}
    else
      optional = length(missing) < map_size(@field_keys)

      case XmpValidator.load(context) do
        {:ok, metadata} ->
          Enum.reduce_while(missing, {:ok, info}, fn {field, key}, {:ok, info} ->
            case XmpValidator.value(metadata, key) do
              :absent -> {:cont, {:ok, info}}
              {:ok, value} -> {:cont, {:ok, Map.put(info, field, value)}}
              {:error, {:invalid_pdf_input, _}} when optional -> {:cont, {:ok, info}}
              failure -> {:halt, failure}
            end
          end)

        {:error, {:invalid_pdf_input, _}} when optional ->
          {:ok, info}

        failure ->
          failure
      end
    end
  end

  defp normalized_info(context, dictionary, metadata) do
    version = get_in(context, [:declaration, :version])

    Enum.reduce_while(@field_keys, {:ok, %{}}, fn {field, key}, {:ok, info} ->
      value =
        case XmpValidator.value(metadata, key) do
          :absent -> normalized_existing_value(context.document, dictionary, field, key, version)
          value -> value
        end

      case value do
        {:ok, value} -> {:cont, {:ok, Map.put(info, field, value)}}
        {:error, _} = info_error -> {:halt, info_error}
      end
    end)
  end

  @doc false
  @spec prepare_metadata_revision(PdfValidator.context(), patch(), tuple() | nil) ::
          {:ok, {map() | nil, tuple() | nil}} | {:error, Diagnostics.detailed_error()}
  def prepare_metadata_revision(context, patch, target) do
    ResourceBudgetValidator.with_budget(fn ->
      with {:ok, document, dictionary} <- information_dictionary(context),
           {:ok, metadata} <- XmpValidator.load(context),
           {:ok, _info} <- normalized_info(context, dictionary, nil),
           {:ok, piece_info} <-
             PdfValidator.optional_entry(document, context.catalog, "PieceInfo", nil),
           {:ok, legacy} <- PdfValidator.optional_entry(document, document.trailer, "Info", nil),
           legacy_patch = legacy_patch(legacy, patch, target, metadata, piece_info),
           :ok <- required_modification_date(document, dictionary, legacy_patch, piece_info),
           {:ok, dictionary} <- prepare_legacy_patch(dictionary, legacy_patch),
           {:ok, stream} <- prepare_xmp_patch(metadata, patch, target) do
        {:ok, {dictionary, stream}}
      end
    end)
  end

  defp legacy_patch(legacy, patch, target, metadata, piece_info) do
    cond do
      target == {2, 0} and legacy ->
        Map.new(patch, fn
          {key, value} when key in ["CreationDate", "ModDate"] -> {key, value}
          {key, _value} -> {key, :remove}
        end)

      target != {2, 0} and (legacy || is_nil(metadata)) ->
        patch

      piece_info && Map.has_key?(patch, "ModDate") ->
        Map.take(patch, ["ModDate"])

      true ->
        nil
    end
  end

  defp required_modification_date(document, legacy, patch, piece_info) do
    if is_nil(piece_info) do
      :ok
    else
      with {:ok, existing} <- PdfValidator.optional_entry(document, legacy, "ModDate", nil) do
        if Map.get(patch || %{}, "ModDate", existing) in [nil, :remove],
          do: error(:info, "PDF /PieceInfo requires an /Info /ModDate"),
          else: :ok
      end
    end
  end

  defp prepare_legacy_patch(dictionary, patch) do
    if is_nil(patch) do
      {:ok, nil}
    else
      updated =
        Enum.reduce(patch, dictionary, fn
          {key, :remove}, updated -> Map.delete(updated, key)
          {key, value}, updated -> Map.put(updated, key, value)
        end)

      case InfoCodec.serialize_value(updated) do
        {:ok, _iodata} -> {:ok, updated}
        :error -> error(:info, "information dictionary contains an unsupported value")
        {:error, _} = limit_error -> limit_error
      end
    end
  end

  defp prepare_xmp_patch(metadata, patch, target) do
    if is_nil(metadata) and target != {2, 0},
      do: {:ok, nil},
      else: XmpValidator.update(metadata, patch)
  end

  @doc """
  Resolves and validates effective page sizes from a shared PDF context.
  """
  @spec prepare_page_sizes(PdfValidator.context()) ::
          {:ok, [page_size()]} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_page_sizes(context) do
    case context do
      %{document: document, pages: pages} when is_map(document) and is_list(pages) ->
        pages
        |> Enum.with_index(1)
        |> Enum.reduce_while({:ok, []}, fn {page, page_number}, {:ok, sizes} ->
          case prepare_page_size(document, page, page_number) do
            {:ok, size} -> {:cont, {:ok, [size | sizes]}}
            {:error, _} = page_error -> {:halt, page_error}
          end
        end)
        |> case do
          {:ok, sizes} -> {:ok, Enum.reverse(sizes)}
          {:error, _} = page_error -> page_error
        end

      _ ->
        error(:validation, "shared PDF validation context is malformed")
    end
  end

  @doc """
  Validates and normalizes a caller-provided information patch.
  """
  @spec prepare_patch(term()) ::
          {:ok, patch()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_patch(input) do
    case normalized_input(input) do
      {:ok, input} -> normalize_patch(input)
      :error -> error(:input, "Info.put/2 expects a map or keyword list of supported fields")
    end
  end

  @doc """
  Applies a prepared patch to a validated existing information dictionary.
  """
  @spec prepare_write(PdfValidator.context(), patch()) ::
          {:ok, map()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def prepare_write(context, patch) do
    with {:ok, document, dictionary} <- information_dictionary(context),
         {:ok, _info} <-
           ResourceBudgetValidator.with_budget(fn ->
             normalized_info(context, dictionary, nil)
           end),
         true <- is_map(patch) do
      with {:ok, updated} <- prepare_legacy_patch(dictionary, patch),
           do: {:ok, %{document: document, dictionary: updated}}
    else
      false -> error(:input, "prepared information patch is malformed")
      {:error, _} = write_error -> write_error
    end
  end

  @doc "Checks the resulting information dictionary for text affected by a PDF 2.0 upgrade."
  @spec validate_pdf20_upgrade(PdfValidator.document()) ::
          :ok | {:error, Diagnostics.detailed_error()}
  def validate_pdf20_upgrade(document) do
    PdfValidator.with_reference_resolution([missing_reference: :null], fn opts ->
      with {:ok, value} <-
             PdfValidator.optional_entry(document, document.trailer, "Info", %{}, opts),
           {:ok, dictionary} <- PdfValidator.dictionary(document, value, opts) do
        Enum.reduce_while(dictionary, :ok, fn {key, value}, :ok ->
          case PdfVersionValidator.validate_legacy_text(document, value, "/Info /#{key}", opts) do
            :ok -> {:cont, :ok}
            {:error, _} = failure -> {:halt, failure}
          end
        end)
      end
    end)
  end

  @doc false
  @spec normalize_new_metadata(term()) ::
          {:ok, %{optional(atom()) => binary()}}
          | {:error, {atom(), Diagnostics.diagnostic()}}
  def normalize_new_metadata(input) do
    with {:ok, patch} <- prepare_patch(input),
         false <- Enum.any?(patch, fn {_key, value} -> value == :remove end) do
      reverse_keys = Map.new(@field_keys, fn {field, key} -> {key, field} end)

      patch
      |> Enum.reduce_while({:ok, %{}}, fn {key, value}, {:ok, metadata} ->
        {_kind, bytes} = value
        {:ok, value} = InfoCodec.decode_text(bytes)
        {:cont, {:ok, Map.put(metadata, Map.fetch!(reverse_keys, key), value)}}
      end)
    else
      _ -> error(:info, "PDF metadata must use supported fields and value types")
    end
  end

  defp information_dictionary(context) do
    case context do
      %{document: %{trailer: trailer} = document} when is_map(trailer) ->
        with {:ok, value} <- PdfValidator.optional_entry(document, trailer, "Info", %{}),
             {:ok, dictionary} <- PdfValidator.dictionary(document, value) do
          {:ok, document, dictionary}
        else
          {:error, _reason} -> error(:info, "PDF Info entry does not resolve to a dictionary")
        end

      _ ->
        error(:validation, "shared PDF validation context is malformed")
    end
  end

  defp normalized_existing_value(document, dictionary, field, key, version) do
    case PdfValidator.optional_entry(document, dictionary, key, nil) do
      {:ok, nil} -> {:ok, nil}
      {:ok, value} -> decode_existing_value(field, value, version)
      {:error, _reason} -> error(:info, "PDF information field #{field} cannot be resolved")
    end
  end

  @doc "Decodes and charges the UTF-8 bytes retained from one PDF metadata string."
  @spec decode_metadata_text(binary()) ::
          {:ok, String.t()} | :error | {:error, {atom(), Diagnostics.diagnostic()}}
  @spec decode_metadata_text(binary(), PdfValidator.version() | nil) ::
          {:ok, String.t()} | :error | {:error, {atom(), Diagnostics.diagnostic()}}
  def decode_metadata_text(bytes, version \\ {2, 0}) do
    case InfoCodec.decode_text(
           bytes,
           ResourceBudgetValidator.remaining(:max_decoded_bytes),
           version
         ) do
      {:ok, text} ->
        with :ok <- ResourceBudgetValidator.reserve(:max_decoded_bytes, byte_size(text), :limits),
             do: {:ok, text}

      :limit_exceeded ->
        limit_error("decoded PDF metadata exceeds max_decoded_bytes")

      :error ->
        :error
    end
  end

  defp decode_existing_value(field, value, version) do
    case {field, value} do
      {field, {kind, bytes}} when field in @text_fields and kind in [:string, :hex] ->
        case decode_metadata_text(bytes, version) do
          :error -> error(:info, "PDF information field #{field} has invalid text encoding")
          result -> result
        end

      {field, {kind, bytes}} when field in @date_fields and kind in [:string, :hex] ->
        with {:ok, date_text} <- decode_metadata_text(bytes, version),
             {:ok, date_time, _date} <- PdfDateValidator.parse_date(date_text) do
          {:ok, date_time}
        else
          {:error, _} = failure -> failure
          _ -> error(:info, "PDF information field #{field} has an invalid PDF date")
        end

      _ ->
        error(:info, "PDF information field #{field} has an unsupported value")
    end
  end

  defp prepare_page_size(document, page, page_number) do
    case page do
      %{dictionary: dictionary, media_box: media_box, rotate: rotate} ->
        with {:ok, [left, bottom, right, top]} <-
               PdfValidator.number_array(document, media_box, 4),
             true <- right > left and top > bottom,
             {:ok, rotation} <- normalized_rotation(document, rotate),
             {:ok, user_unit} <- normalized_user_unit(document, dictionary),
             {:ok, media_left} <- PdfValidator.float_number(left),
             {:ok, media_bottom} <- PdfValidator.float_number(bottom),
             {:ok, media_right} <- PdfValidator.float_number(right),
             {:ok, media_top} <- PdfValidator.float_number(top) do
          unrotated_width = (right - left) * user_unit
          unrotated_height = (top - bottom) * user_unit

          {width, height} =
            case rotation in [90, 270] do
              true -> {unrotated_height, unrotated_width}
              false -> {unrotated_width, unrotated_height}
            end

          if width > 0 and height > 0 do
            {:ok,
             %{
               page_number: page_number,
               width: width,
               height: height,
               unit: :point,
               rotation: rotation,
               media_box: %{
                 left: media_left,
                 bottom: media_bottom,
                 right: media_right,
                 top: media_top
               }
             }}
          else
            page_error(page_number, "has unrepresentable physical page geometry")
          end
        else
          {:error, :user_unit} ->
            page_error(page_number, "has a UserUnit value that is not a positive number")

          {:error, :user_unit_range} ->
            page_error(
              page_number,
              "has a UserUnit outside the representable max_numeric_magnitude range"
            )

          :error ->
            page_error(page_number, "has unrepresentable MediaBox geometry")

          _ ->
            page_error(page_number, "has a malformed effective MediaBox or Rotate value")
        end

      _ ->
        page_error(page_number, "context is malformed")
    end
  rescue
    ArithmeticError -> page_error(page_number, "has unrepresentable physical page geometry")
  end

  defp normalized_rotation(document, value) do
    case PdfValidator.resolve(document, value || 0) do
      {:ok, rotation} when is_integer(rotation) and rem(rotation, 90) == 0 ->
        {:ok, Integer.mod(rotation, 360)}

      _ ->
        :error
    end
  end

  defp normalized_user_unit(document, dictionary) do
    case PdfValidator.optional_entry(document, dictionary, "UserUnit", 1) do
      {:ok, user_unit} when is_number(user_unit) and user_unit > 0 ->
        case PdfValidator.float_number(user_unit) do
          {:ok, value} -> {:ok, value}
          :error -> {:error, :user_unit_range}
        end

      _ ->
        {:error, :user_unit}
    end
  end

  defp normalized_input(input) do
    case input do
      input when is_map(input) ->
        {:ok, input}

      input when is_list(input) ->
        case Keyword.keyword?(input) and
               length(input) == length(Keyword.keys(input) |> Enum.uniq()) do
          true -> {:ok, Map.new(input)}
          false -> :error
        end

      _ ->
        :error
    end
  end

  defp normalize_patch(input) do
    case Enum.all?(Map.keys(input), &Map.has_key?(@field_keys, &1)) do
      true ->
        input
        |> Enum.reduce_while({:ok, %{}, 0}, fn {field, value}, {:ok, patch, total_bytes} ->
          case normalized_patch_value(field, value) do
            {:ok, normalized, value_bytes} ->
              total_bytes = total_bytes + value_bytes

              cond do
                value_bytes > Limits.get(:max_decoded_bytes) ->
                  {:halt, limit_error("PDF information field #{field} exceeds the byte limit")}

                total_bytes > Limits.get(:max_decoded_bytes) ->
                  {:halt, limit_error("PDF information values exceed the aggregate byte limit")}

                true ->
                  {:cont,
                   {:ok, Map.put(patch, Map.fetch!(@field_keys, field), normalized), total_bytes}}
              end

            {:error, _} = failure ->
              {:halt, failure}

            :error ->
              message =
                if field in @date_fields,
                  do:
                    "PDF information field #{field} requires a valid date with a year from 0000 to 9999",
                  else: "PDF information field #{field} has an invalid value"

              {:halt, error(:info, message)}
          end
        end)
        |> case do
          {:ok, patch, _bytes} -> {:ok, patch}
          {:error, _} = patch_error -> patch_error
        end

      false ->
        error(:input, "Info.put/2 received an unknown information field")
    end
  end

  defp normalized_patch_value(field, value) do
    case value do
      nil ->
        {:ok, :remove, 0}

      value ->
        case field in @text_fields do
          true -> normalized_text_value(field, value)
          false -> normalized_date_value(value)
        end
    end
  end

  defp normalized_text_value(field, value) do
    case {field, value} do
      {:keywords, values} when is_list(values) ->
        # Even empty keywords require two separator bytes between entries.
        maximum_count = div(Limits.get(:max_decoded_bytes), 2) + 1

        case CollectionValidator.bounded_length(values, maximum_count) do
          {:ok, _count} ->
            case Enum.all?(values, &(is_binary(&1) and String.valid?(&1))) do
              true ->
                joined = Enum.join(values, ", ")
                {:ok, InfoCodec.encode_text(joined), byte_size(joined)}

              false ->
                :error
            end

          :invalid ->
            :error

          :limit_exceeded ->
            limit_error("PDF information field keywords exceeds the byte limit")
        end

      {_field, value} when is_binary(value) ->
        case String.valid?(value) do
          true -> {:ok, InfoCodec.encode_text(value), byte_size(value)}
          false -> :error
        end

      _ ->
        :error
    end
  end

  defp normalized_date_value(value) do
    with {:ok, value} <- PdfDateValidator.normalize_date(value),
         {:ok, _date_time, _components} <- PdfDateValidator.parse_date(value) do
      {:ok, InfoCodec.encode_text(value), byte_size(value)}
    end
  end

  defp page_error(page_number, message) do
    Diagnostics.error(
      :page_tree,
      :invalid_pdf_input,
      "page #{page_number} #{message}",
      source: "page #{page_number}"
    )
  end

  defp limit_error(message) do
    Diagnostics.error(:limits, :resource_limit_exceeded, message)
  end

  defp error(stage, message) do
    Diagnostics.error(stage, :invalid_pdf_input, message)
  end
end
