defmodule NativeElixirPdfUtilities.Validators.CompareValidator do
  @moduledoc false

  alias NativeElixirPdfUtilities.{Diagnostics, Limits}

  alias NativeElixirPdfUtilities.Validators.{
    CollectionValidator,
    PdfValidator,
    ProtectionValidator
  }

  @defaults %{
    mode: :strict,
    ignore_metadata: true,
    ignore_whitespace: false,
    ignore_case: false,
    position_tolerance: 0.5,
    compare_images: true,
    compare_forms: true,
    compare_layout: true,
    original_password: nil,
    revised_password: nil,
    include_pdf: false,
    presentation: :side_by_side,
    pages: :all,
    summary: true
  }
  @flags for {key, value} <- @defaults, is_boolean(value), do: key

  @doc false
  @spec options(term(), atom()) :: {:ok, map()} | {:error, Diagnostics.detailed_error()}
  def options(opts, operation) do
    with {:ok, count} <- CollectionValidator.bounded_length(opts, map_size(@defaults)),
         true <- Keyword.keyword?(opts),
         provided = Map.new(opts),
         true <- map_size(provided) == count,
         [] <- Map.keys(provided) -- Map.keys(@defaults) do
      defaults =
        if provided[:mode] == :content,
          do: %{@defaults | compare_layout: false, ignore_whitespace: true},
          else: @defaults

      options = Map.merge(defaults, provided)
      invalid_flag = Enum.find(@flags, &(not is_boolean(options[&1])))

      cond do
        invalid_flag ->
          invalid("#{invalid_flag} must be a boolean")

        options.mode not in [:strict, :content, :visual] ->
          invalid("mode must be :strict, :content or :visual")

        options.presentation not in [:side_by_side, :tracked_changes, :overlay] ->
          invalid("presentation must be :side_by_side, :tracked_changes or :overlay")

        options.pages not in [:all, :changed] ->
          invalid("pages must be :all or :changed")

        not is_number(options.position_tolerance) or options.position_tolerance < 0 or
            options.position_tolerance > Limits.get(:max_numeric_magnitude) ->
          invalid(
            "position_tolerance must be a nonnegative distance in points within the numeric limit"
          )

        operation == :visual and Map.has_key?(provided, :include_pdf) ->
          invalid("visual always returns a PDF, omit include_pdf")

        operation != :visual and not options.include_pdf and
            Enum.any?([:presentation, :summary, :pages], &Map.has_key?(provided, &1)) ->
          invalid("set include_pdf: true to supply PDF presentation options")

        true ->
          with :ok <- ProtectionValidator.validate_password(options.original_password),
               :ok <- ProtectionValidator.validate_password(options.revised_password) do
            {:ok, options}
          end
      end
    else
      _ -> invalid("expected a keyword list of supported comparison options without duplicates")
    end
  end

  defp invalid(message), do: Diagnostics.error(:options, :invalid_options, message)

  @doc false
  @spec annotation_warnings(map(), map()) :: [atom()]
  def annotation_warnings(document, page) do
    # Widget values and positions are handled by the form comparison. Other
    # annotation appearances can alter the page independently of its contents.
    with {:ok, entries} when is_list(entries) <-
           PdfValidator.optional_entry(document, page.dictionary, "Annots", []),
         true <-
           Enum.all?(entries, fn entry ->
             PdfValidator.charge_reader_budget(:max_work, 1)

             with {:ok, subtype} <- PdfValidator.fetch(document, entry, "Subtype") do
               PdfValidator.named?(document, subtype, "Widget")
             else
               _ -> false
             end
           end) do
      []
    else
      _ -> [:unsupported_annotations]
    end
  end
end
