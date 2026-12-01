defmodule NativeElixirPdfUtilities.Validators.PdfColorValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Validators.{PdfValidator, PdfVersionValidator}

  @doc "Checks colour features in the parsed objects retained for artwork import."
  @spec validate_import(map(), PdfVersionValidator.version(), keyword()) ::
          :ok | {:error, Diagnostics.detailed_error()}
  def validate_import(document, target, opts) do
    if target < {2, 0} do
      PdfValidator.with_reader_budget(fn ->
        PdfValidator.with_reference_resolution(opts, fn opts ->
          # ISO 32000-2, 8.6.5.9 and Table 57. Look at parsed values, including
          # nested resource dictionaries, while leaving encoded streams opaque.
          document.objects
          |> Stream.map(fn {_ref, object} -> object.value end)
          |> validate_values(document, target, opts)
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
         :ok <- validate_typed_state(dictionary, document, target, opts) do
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
