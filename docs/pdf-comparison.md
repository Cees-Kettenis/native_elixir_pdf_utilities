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

**Check `complete?` first.** If it is `false`, inspect the pages in
`report.warnings` even when the change list is empty. For example, a PDF
note can trigger `:unsupported_annotations`.

A complete comparison covers only the features you chose to compare.
Changes to bookmarks or attachments alone can still return
`changed?: false` and `complete?: true`.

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

To set `presentation`, `pages` or `summary`, pass `include_pdf: true` to
`compare/3` or `compare_files/3`. Omit `include_pdf` with `visual/3`.

## Choose what to compare

`mode` controls which differences count. Even `Compare.visual/3` uses
`mode: :strict` by default.

| `mode` | What it checks |
| --- | --- |
| `:strict` | Text, images, layout, page order and form fields |
| `:content` | Ignores whitespace and layout by default |
| `:visual` | Compares drawing instructions and skips invisible text |

Visual mode can flag different drawing instructions that produce identical pixels.

Override the mode defaults with these options.

| Option | Default | What it controls |
| --- | --- | --- |
| `ignore_case` | `false` | Ignore capitalization in text, text fields and any metadata you include |
| `ignore_whitespace` | `true` in `:content`, otherwise `false` | Ignore differences in spacing between words |
| `ignore_metadata` | `true` | Skip document information such as the title and author |
| `compare_images` | `true` | Check images on the page |
| `compare_forms` | `true` | Check form fields and their values |
| `compare_layout` | `false` in `:content`, otherwise `true` | Check placement, vector artwork and form field appearance |
| `position_tolerance` | `0.5` | How far an item can move, in points, before it counts as a change |

Use `mode: :content, ignore_case: true` to compare wording without flagging
changes in capitalization, whitespace or layout.

## Protected PDFs

Both PDFs must allow extraction. Pass `original_password:` and
`revised_password:` separately when needed.

**Review PDFs are unencrypted.** Keep both the report and the review PDF
private. They can contain text and form values from either input.

See [Diagnostics](diagnostics.md) for errors that prevent comparison.
