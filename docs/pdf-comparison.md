# Comparing PDFs

Compare two versions of a document and get a change report, a review PDF, or both.

## Compare two files

```elixir
alias NativeElixirPdfUtilities.Compare

case Compare.compare_files("quote.pdf", "revised-quote.pdf") do
  {:ok, %{complete?: false} = report} -> {:review, report.warnings, report.changes}
  {:ok, %{changed?: false}} -> :unchanged
  {:ok, report} -> {:changed, report.changes}
  {:error, {reason, diagnostic}} -> {:error, reason, diagnostic.message}
end
```

**Check `complete?` first.** An incomplete comparison can return an empty
change list. Inspect the pages listed in `report.warnings` before accepting a match.

| In the report | What to look for |
| --- | --- |
| `report.summary` | Counts by category, such as `text_changes` and `pages_added` |
| `report.changes` | What changed, with the original and revised values or locations |
| `report.pages` | How pages match up, including additions, removals and moves |
| `report.warnings` | Which input and page to inspect, and why. For example, `:text_clip` means text masks part of a drawing. |

Page numbers start at 1. Rectangles use points from the top left of the
rotated crop box. Text bounds are estimates.

## Save a review PDF

Use `include_pdf: true` to get the review PDF in the same call as the report.

```elixir
alias NativeElixirPdfUtilities.Compare

{:ok, report} =
  Compare.compare_files("quote.pdf", "revised-quote.pdf",
    include_pdf: true,
    pages: :changed,
    summary: false
  )

File.write!("review.pdf", report.pdf)
```

| `presentation` | Review layout |
| --- | --- |
| `:side_by_side` (default) | Original on the left, revision on the right |
| `:overlay` | Both versions on one page, original in red and revision in cyan |
| `:tracked_changes` | Changes listed in the page margin |

- By default, the review includes a summary and all pages.
- `pages: :changed` keeps changed pages and pages with warnings.
- `summary: false` skips the summary. If no pages qualify, you still get one status page.

## Compare PDF binaries

If `original` and `revised` contain PDF bytes, choose the result you need.

| Result | Call |
| --- | --- |
| Report | `Compare.compare(original, revised)` |
| Report with PDF | `Compare.compare(original, revised, include_pdf: true)` |
| PDF only | `Compare.visual(original, revised)` |

## Choose what to compare

`mode` controls which differences count. Even `Compare.visual/3` uses
`mode: :strict` by default.

| `mode` | What it checks |
| --- | --- |
| `:strict` | Text, images, layout, page order and form fields |
| `:content` | Ignores whitespace and layout by default |
| `:visual` | Compares drawing instructions and skips invisible text |

Visual mode can flag different drawing instructions that produce identical pixels.

- Set `ignore_metadata: false` to include changes such as a new document title.
- Set `position_tolerance` to adjust the movement threshold. The default is 0.5 points.

## Protected PDFs

Both PDFs must allow extraction. Pass `original_password:` and
`revised_password:` separately when needed.

**Review PDFs are unencrypted.** Keep both the report and the review PDF
private. They can contain text and form values from either input.

See [Diagnostics](diagnostics.md) for errors that prevent comparison.
