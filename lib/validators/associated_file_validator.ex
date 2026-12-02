defmodule NativeElixirPdfUtilities.Validators.AssociatedFileValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.Diagnostics

  alias NativeElixirPdfUtilities.Validators.{
    PdfValidator,
    PdfVersionValidator,
    ResourceBudgetValidator
  }

  @relationships [
    source: "Source",
    data: "Data",
    alternative: "Alternative",
    supplement: "Supplement",
    form_data: "FormData",
    schema: "Schema",
    unspecified: "Unspecified"
  ]

  @spec prepare(map(), tuple() | nil) :: {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def prepare(file, target) do
    case {Map.fetch(file, :association), Map.fetch(file, :relationship)} do
      {:error, :error} ->
        {:ok, %{}}

      {{:ok, location}, {:ok, relationship}} ->
        with true <-
               location == :document or match?({:page, n} when is_integer(n) and n > 0, location),
             {:ok, name} <- Map.fetch(Map.new(@relationships), relationship),
             :ok <-
               PdfVersionValidator.require_version(
                 target || {1, 7},
                 {2, 0},
                 "associated files (/AF)"
               ) do
          {:ok, %{association: location, relationship: name}}
        else
          {:error, {_reason, _diagnostic}} = failure -> failure
          _ -> invalid_options()
        end

      _ ->
        invalid_options()
    end
  end

  @spec relationship(binary()) :: atom() | binary()
  def relationship(name) do
    Enum.find_value(@relationships, name, fn {relationship, value} ->
      if value == name, do: relationship
    end)
  end

  @spec read(map(), map()) :: {:ok, list()} | {:error, Diagnostics.detailed_error()}
  def read(document, owner) do
    with {:ok, values} <-
           PdfValidator.optional_entry(document, owner, "AF", [], missing_reference: :null),
         true <- is_list(values) do
      Enum.reduce_while(values, {:ok, []}, fn value, {:ok, refs} ->
        with :ok <- ResourceBudgetValidator.reserve(:max_work, 1, :attachments),
             {:ref, _} <- value,
             {:ok, spec} <- PdfValidator.dictionary(document, value),
             {:ok, {:name, _}} <- PdfValidator.resolve(document, spec["AFRelationship"]) do
          {:cont, {:ok, [value | refs]}}
        else
          {:error, _} = failure ->
            {:halt, failure}

          _ ->
            {:halt,
             invalid("each /AF entry needs an indirect file specification and /AFRelationship")}
        end
      end)
      |> case do
        {:ok, refs} -> {:ok, Enum.reverse(refs)}
        error -> error
      end
    else
      false -> invalid("/AF must be an array of file specification references")
      error -> error
    end
  end

  @doc false
  @spec embedded_specs(PdfValidator.document(), list()) ::
          {:ok, [{PdfValidator.value(), map()}]} | {:error, Diagnostics.detailed_error()}
  def embedded_specs(document, refs) do
    refs
    |> Enum.reduce_while({:ok, []}, fn ref, {:ok, specs} ->
      with {:ok, spec} <- PdfValidator.dictionary(document, ref),
           {:ok, ef} <- PdfValidator.resolve(document, spec["EF"], missing_reference: :null) do
        {:cont, {:ok, if(ef, do: [{ref, spec} | specs], else: specs)}}
      else
        failure -> {:halt, failure}
      end
    end)
    |> case do
      {:ok, specs} -> {:ok, Enum.reverse(specs)}
      failure -> failure
    end
  end

  @spec retained(map(), map(), tuple(), String.t(), keyword()) ::
          {:ok, list() | nil} | {:error, Diagnostics.detailed_error()}
  def retained(document, owner, target, source, opts) do
    if Map.has_key?(owner, "AF") do
      with {:ok, values} <- read(document, owner) do
        case values do
          [] ->
            {:ok, nil}

          values ->
            case PdfVersionValidator.require_version(
                   target,
                   {2, 0},
                   "#{source} associated files (/AF)",
                   opts
                 ) do
              :ok -> {:ok, values}
              error -> error
            end
        end
      end
    else
      {:ok, nil}
    end
  end

  @doc "Validates associations reachable through retained objects, including annotations and XObjects."
  @spec validate_objects(map(), list(), tuple(), keyword()) ::
          :ok | {:error, Diagnostics.detailed_error()}
  def validate_objects(document, objects, target, opts) do
    Enum.reduce_while(objects, :ok, fn object, :ok ->
      value = Map.get(object, :value_override, object.value)

      result =
        case value do
          %{"AFRelationship" => relationship}
          when not is_nil(relationship) and
                 (is_map_key(value, "EF") or is_map_key(value, "F")) ->
            PdfVersionValidator.require_version(
              target,
              {2, 0},
              "file specification /AFRelationship",
              opts
            )

          %{"AF" => _, "Type" => {:name, type}}
          when type in ["Annot", "XObject", "StructElem", "StructTreeRoot", "DPart"] ->
            with {:ok, _} <-
                   retained(document, value, target, "retained object #{object.obj}", opts),
                 do: :ok

          _ ->
            :ok
        end

      case result do
        :ok -> {:cont, :ok}
        error -> {:halt, error}
      end
    end)
  end

  defp invalid_options do
    Diagnostics.error(
      :attachments,
      :invalid_attachment,
      "associated files require a supported :relationship and :association of :document or {:page, number}"
    )
  end

  defp invalid(message), do: Diagnostics.error(:attachments, :invalid_pdf_input, message)
end
