defmodule NativeElixirPdfUtilities.Forms do
  @moduledoc """
  Inspects, fills and flattens supported AcroForm fields in existing PDFs.

  Values use fully qualified field names. Filling generates self-contained
  appearances using bundled DejaVu Sans, black text, and automatic sizing.
  Set `appearance: :source` to use validated embedded HTML editor fonts and style
  when available.
  Flattening removes active interactivity, not historical data or revisions.
  Existing PDFs accept `password:`. Certified PDFs permit incremental fills
  where DocMDP, FieldMDP, and password permissions allow them. XFA is unsupported.
  """
  alias NativeElixirPdfUtilities.Diagnostics
  alias NativeElixirPdfUtilities.Pdf.{FormWriter, IncrementalWriter, Reader}

  alias NativeElixirPdfUtilities.Validators.{
    FormFlattenStructureValidator,
    FormValidator,
    IncrementalValidator,
    ProtectionValidator
  }

  @doc "Returns field names, types, values, choices, read-only flags and widget page rectangles."
  @spec fields(binary()) ::
          {:ok, [map()]} | {:error, {atom(), Diagnostics.diagnostic()}}
  @spec fields(binary(), keyword()) ::
          {:ok, [map()]} | {:error, {atom(), Diagnostics.diagnostic()}}
  def fields(pdf, opts \\ []) do
    NativeElixirPdfUtilities.Operation.run(__MODULE__, :fields, fn ->
      result =
        with {:ok, opts} <- ProtectionValidator.input_options(opts),
             {:ok, context} <- Reader.read_context(pdf, opts[:password]),
             {:ok, form} <- FormValidator.inspect_document(context) do
          {:ok,
           Enum.map(form.fields, fn field ->
             field
             |> Map.take([:name, :type, :value, :read_only, :choices])
             |> Map.put(:widgets, Enum.map(field.widgets, &Map.take(&1, [:page, :rect])))
             |> Map.put(
               :export_values,
               Enum.flat_map(field.widgets, & &1.states)
               |> Enum.reject(&(&1 == "Off"))
               |> Enum.uniq()
             )
           end)}
        end

      own_error(result, :fields)
    end)
  end

  @doc """
  Fills named fields, shrinking text to fit with bundled DejaVu Sans by default.

  Set `appearance: :source` to retain supported HTML fields' original fonts,
  style and clipping rules instead. Fields without a supported source template
  still use the default fitted appearance. `appearance: :fit` selects the
  default explicitly. `flatten: true` removes interactivity for the supplied
  fields after filling. Revisions keep PDF 2.0 inputs at 2.0 and otherwise default to 1.7.
  """
  @spec fill(binary(), map(), keyword()) ::
          {:ok, binary()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def fill(pdf, values, opts \\ []) do
    NativeElixirPdfUtilities.Operation.run(__MODULE__, :fill, fn ->
      result =
        with {:ok, opts, target} <- FormValidator.options(opts, :fill),
             {:ok, values} <- FormValidator.prepare_values(values),
             {:ok, context} <- Reader.read_context(pdf, Map.get(opts, :password)),
             context =
               Map.put(
                 context,
                 :protection_edit,
                 if(Map.get(opts, :flatten, false),
                   do: :modify,
                   else: {:fill_forms, Map.keys(values)}
                 )
               ),
             {:ok, form} <- FormValidator.inspect_document(context),
             {:ok, fields} <- FormValidator.prepare_write(context, form, values, opts, :fill) do
          case fields do
            [] ->
              IncrementalWriter.write(context, [], target)

            _ ->
              target = IncrementalValidator.effective_target(context, target)

              with {:ok, updated} <- FormWriter.fill(context, form, fields, target) do
                if Map.get(opts, :flatten, false),
                  do:
                    flatten_fields(
                      updated,
                      [fields: Map.keys(values)] ++
                        Map.to_list(Map.take(opts, [:pdf_version, :password])),
                      &Reader.read_admitted/2
                    ),
                  else: {:ok, updated}
              end
          end
        end

      own_error(result, :fill)
    end)
  end

  @doc """
  Flattens all supported fields, or the names supplied in `fields: [...]`.

  Uses current screen appearances. Hidden and NoView widgets are removed without
  painting. The Print flag does not affect flattening, so print-only widgets are
  omitted and screen-only widgets become page content. Flattened appearances retain
  their optional-content membership when a layer controls visibility. A tagged widget’s
  appearance keeps its reading position. If the widget cannot be associated safely
  with its structure element, flattening returns an error. Version selection
  follows the same rules as `fill/3`.
  """
  @spec flatten(binary(), keyword()) ::
          {:ok, binary()} | {:error, {atom(), Diagnostics.diagnostic()}}
  def flatten(pdf, opts \\ []) do
    NativeElixirPdfUtilities.Operation.run(__MODULE__, :flatten, fn ->
      own_error(flatten_fields(pdf, opts, &Reader.read_context/2), :flatten)
    end)
  end

  defp flatten_fields(pdf, opts, read) do
    with {:ok, opts, target} <- FormValidator.options(opts, :flatten),
         {:ok, context} <- read.(pdf, Map.get(opts, :password)),
         {:ok, form} <- FormValidator.inspect_document(context),
         {:ok, fields} <- FormValidator.prepare_write(context, form, %{}, opts, :flatten),
         {:ok, placements} <- FormValidator.prepare_flatten(context, fields, form) do
      case fields do
        [] ->
          IncrementalWriter.write(context, [], target)

        _ ->
          with {:ok, structure} <-
                 FormFlattenStructureValidator.prepare(
                   context,
                   placements,
                   fields,
                   IncrementalValidator.effective_target(context, target)
                 ) do
            FormWriter.flatten(context, form, fields, placements, target, structure)
          end
      end
    end
  end

  defp own_error(result, operation) do
    case result do
      {:error, {reason, diagnostic}} ->
        {:error, {reason, Map.merge(diagnostic, %{module: __MODULE__, operation: operation})}}

      success ->
        success
    end
  end
end
