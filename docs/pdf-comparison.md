# Comparing PDFs

Use `NativeElixirPdfUtilities.Compare` to find changes between two versions
of a document. Check whether the comparison was complete before treating
an empty change list as a match.

```elixir
alias NativeElixirPdfUtilities.Compare

case Compare.compare_files("original.pdf", "revised.pdf") do
  {:ok, %{complete?: false} = report} -> {:review, report.warnings, report.changes}
  {:ok, %{changed?: false}} -> :unchanged
  {:ok, report} -> {:changed, report.changes}
  {:error, {reason, diagnostic}} -> {:error, reason, diagnostic.message}
end
```

Each warning identifies the input, page and reason. For example, a
`:text_clip` warning means glyphs mask later drawing and Compare cannot
determine exactly which marks remain visible. Inspect the original pages
when a warning concerns content you rely on. See [Diagnostics](diagnostics.md)
for failures that prevent comparison.

## Choose what to compare

The default `:strict` mode checks text, images, layout, page order and form
fields. Set `ignore_metadata: false` to include metadata. Page numbers start
at one. Rectangles use points from the top left of the rotated crop box.
The default position tolerance is 0.5 points.

Use `mode: :content` to ignore whitespace and layout by default, or
`mode: :visual` to skip invisible text. Visual mode compares drawing
instructions. Equivalent pixels can come from different instructions or
form resources. Text bounds are estimates.

## Create a review PDF

For PDF binaries, request the report and review together.

```elixir
alias NativeElixirPdfUtilities.Compare

{:ok, original} = File.read("original.pdf")
{:ok, revised} = File.read("revised.pdf")

{:ok, report} =
  Compare.compare(original, revised,
    include_pdf: true,
    pages: :changed,
    summary: false,
    presentation: :side_by_side
  )

{report.complete?, report.warnings, report.pdf}
```

Use `Compare.visual(original, revised, presentation: :overlay)` for just
`{:ok, pdf}`. The presentation is independent of the comparison mode.
Choose `:side_by_side` for both pages, `:overlay` for red and cyan differences,
or `:tracked_changes` for a page with margin notes.

By default the PDF includes a summary and all pages. `pages: :changed`
keeps changed pages and pages with warnings. When no pages qualify, both
APIs keep a status page even with `summary: false`.

Both inputs require extraction permission. Supply `:original_password`
and `:revised_password` separately for protected PDFs. Keep reports and
review PDFs private. They can contain text and field values from both
documents, and the review PDF does not inherit their encryption.
