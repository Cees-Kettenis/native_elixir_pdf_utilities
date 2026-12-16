defmodule NativeElixirPdfUtilities.Compare do
  @moduledoc """
  Compares the content and placement of two PDFs. Pages start at one.
  Rectangles use [left, top, right, bottom] in points from the top left
  of the rotated crop box. Text boundaries are estimated from font metrics.
  """

  alias NativeElixirPdfUtilities.{Diagnostics, FileReader, Operation}

  alias NativeElixirPdfUtilities.Compare.{
    Artwork,
    Fields,
    Geometry,
    Graphics,
    Pages,
    Text,
    Tokens
  }

  alias NativeElixirPdfUtilities.Pdf.{ComparisonWriter, Reader}

  alias NativeElixirPdfUtilities.Validators.{
    CompareValidator,
    PdfValidator,
    ProtectionValidator,
    TextValidator
  }

  @type mode :: :strict | :content | :visual
  @type option ::
          {:mode, mode()}
          | {:ignore_case | :ignore_whitespace | :ignore_metadata, boolean()}
          | {:compare_images | :compare_layout | :compare_forms, boolean()}
          | {:original_password | :revised_password, binary()}
          | {:position_tolerance, number()}
          | {:include_pdf | :summary, boolean()}
          | {:pages, :all | :changed}
          | {:presentation, :side_by_side | :tracked_changes | :overlay}
  @type page_pair :: %{
          original: pos_integer() | nil,
          revised: pos_integer() | nil,
          action: :matched | :added | :removed | :moved
        }
  @type change :: %{
          required(:type) => :text | :image | :layout | :page | :form | :metadata,
          required(:action) => atom(),
          required(:original) => map() | nil,
          required(:revised) => map() | nil,
          optional(:field) => String.t(),
          optional(:subject) => atom()
        }
  @type report :: %{
          required(:mode) => mode(),
          required(:changed?) => boolean(),
          required(:complete?) => boolean(),
          required(:warnings) => [
            %{source: :original | :revised, page: pos_integer(), reason: atom()}
          ],
          required(:summary) => %{atom() => non_neg_integer()},
          required(:pages) => [page_pair()],
          required(:changes) => [change()],
          optional(:pdf) => binary()
        }
  @type result(value) :: {:ok, value} | {:error, Diagnostics.detailed_error()}

  @doc """
  Returns a change report for two PDF binaries. Check `:complete?` and
  `:warnings` before accepting a match. A complete comparison covers the
  selected features only. Bookmarks and attachments are outside its scope.

  The default `:strict` mode compares text, images, layout, page order and
  form fields. `:content` ignores whitespace and layout by default. `:visual`
  compares drawing instructions and skips non-painting text. These comparisons
  do not rasterize pages. Set `ignore_metadata: false` to include metadata.
  The default position tolerance is 0.5 points.

  Pass `include_pdf: true` to include the review PDF under `:pdf`. The page
  selection and summary rules in `visual/3` also apply to embedded reviews.
  """
  @spec compare(binary(), binary(), [option()]) :: result(report())
  def compare(original, revised, opts \\ []), do: run(:compare, original, revised, opts)

  @doc "Reads two file paths under the shared input limit and returns the same report as compare/3."
  @spec compare_files(String.t(), String.t(), [option()]) :: result(report())
  def compare_files(original, revised, opts \\ []),
    do: run(:compare_files, original, revised, opts)

  @doc """
  Returns a review PDF. Choose `presentation: :side_by_side` (default),
  `:tracked_changes` or `:overlay`. Use `pages: :changed` to keep changed pages
  and pages with warnings. Set `summary: false` to omit the summary when there
  are review pages. If no pages qualify, the PDF still contains a status page,
  for example when the documents match or only metadata changed.
  """
  @spec visual(binary(), binary(), [option()]) :: result(binary())
  def visual(original, revised, opts \\ []), do: run(:visual, original, revised, opts)

  defp run(operation, original, revised, opts) do
    Operation.run(__MODULE__, operation, fn ->
      result =
        PdfValidator.with_reader_budget(fn ->
          with {:ok, options} <- CompareValidator.options(opts, operation),
               {:ok, left} <- open(original, operation, options.original_password, :original),
               {:ok, right} <- open(revised, operation, options.revised_password, :revised),
               {:ok, report} <- compare_contexts(left, right, options) do
            cond do
              operation == :visual ->
                ComparisonWriter.write(left, right, report, options)

              options.include_pdf ->
                with {:ok, pdf} <- ComparisonWriter.write(left, right, report, options) do
                  {:ok, Map.put(report, :pdf, pdf)}
                end

              true ->
                {:ok, report}
            end
          end
        end)

      case result do
        {:error, {reason, diagnostic}} ->
          {:error, {reason, Map.merge(diagnostic, %{operation: operation, module: __MODULE__})}}

        success ->
          success
      end
    end)
  end

  defp open(input, operation, password, side) do
    result =
      with {:ok, pdf} <- read_input(input, operation),
           {:ok, context} <- Reader.read_context(pdf, password),
           :ok <- ProtectionValidator.require_permission(context, :extract),
           {:ok, pages} <- Geometry.pages(context) do
        {:ok, Map.put(context, :comparison_sizes, Map.new(pages, &{&1.number, &1}))}
      end

    case result do
      {:error, {reason, diagnostic}} ->
        source =
          if operation == :compare_files and is_binary(input), do: input, else: to_string(side)

        {:error, {reason, Map.put(diagnostic, :source, source)}}

      success ->
        success
    end
  end

  defp read_input(input, operation) do
    if operation == :compare_files do
      case FileReader.read(input, :remaining_input) do
        {:error, reason} when is_atom(reason) ->
          Diagnostics.error(:file, reason, "file read failed: #{reason}")

        result ->
          result
      end
    else
      {:ok, input}
    end
  end

  defp compare_contexts(left, right, options) do
    if left.document.binary == right.document.binary do
      pairs =
        Enum.with_index(left.pages, fn _, index ->
          %{original: index + 1, revised: index + 1, action: :matched}
        end)

      {:ok, report(options.mode, pairs, [], [])}
    else
      with {:ok, originals} <- extract(left, :original, options),
           {:ok, revisions} <- extract(right, :revised, options),
           pairs = Pages.match(originals, revisions, options),
           {:ok, fields, form_warnings} <- Fields.changes(left, right, pairs, options) do
        changes =
          Pages.changes(originals, revisions, pairs, options) ++
            Text.changes(originals, revisions, pairs, options) ++
            Graphics.changes(originals, revisions, pairs, options) ++ fields

        warnings = Enum.flat_map(originals ++ revisions, & &1.warnings) ++ form_warnings
        {:ok, report(options.mode, pairs, changes, warnings)}
      end
    end
  end

  defp extract(context, side, options) do
    geometry = for number <- 1..length(context.pages)//1, do: context.comparison_sizes[number]

    with {:ok, prepared} <- TextValidator.prepare(context),
         {:ok, artwork} <- Artwork.extract(prepared, geometry, options),
         pages = Enum.zip_with(geometry, artwork, &Map.merge/2),
         {:ok, tokens} <- Tokens.extract(prepared, pages, options) do
      {:ok,
       Enum.zip_with([pages, tokens, context.pages], fn [page, words, source] ->
         annotations = CompareValidator.annotation_warnings(context.document, source)

         warnings =
           for reason <- page.warnings ++ annotations,
               do: %{source: side, page: page.number, reason: reason}

         page
         |> Map.drop([:text_styles, :text_paint_indices, :applied_clip])
         |> Map.merge(%{tokens: words, warnings: warnings})
       end)}
    else
      {:error, {reason, diagnostic}} ->
        {:error, {reason, Diagnostics.with_context(diagnostic, source: to_string(side))}}
    end
  end

  defp report(mode, pairs, changes, warnings) do
    types = Enum.frequencies_by(changes, & &1.type)
    actions = Enum.frequencies_by(pairs, & &1.action)

    %{
      mode: mode,
      changed?: changes != [],
      complete?: warnings == [],
      warnings: warnings,
      pages: pairs,
      changes: changes,
      summary: %{
        pages_added: actions[:added] || 0,
        pages_removed: actions[:removed] || 0,
        pages_moved: actions[:moved] || 0,
        page_changes: types[:page] || 0,
        text_changes: types[:text] || 0,
        layout_changes: types[:layout] || 0,
        image_changes: types[:image] || 0,
        form_changes: types[:form] || 0,
        metadata_changes: types[:metadata] || 0
      }
    }
  end
end
