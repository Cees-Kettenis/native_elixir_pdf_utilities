# Selecting, rotating, and splitting pages

`Transform` changes which pages appear in a PDF. `Split` returns separate PDFs.
Both accept PDF binaries and return new binaries. Selected pages keep their optional-content layers,
including their visibility settings and layer-panel controls.

```elixir
alias NativeElixirPdfUtilities.{Split, Transform}

{:ok, pdf} = File.read("report.pdf")
```

## Select, reorder, or delete pages

```elixir
{:ok, selected} = Transform.pick_pages(pdf, [4, 1..2])
{:ok, shortened} = Transform.delete_pages(pdf, [8..10])
```

The first example produces pages 4, 1, and 2 in that order. The second removes
pages 8 through 10 and keeps the remaining order. Save a result with
`File.write/2`.

Selections use one-based page numbers from the input. Mix numbers and ascending,
unit-step ranges. Duplicates and out-of-range pages are rejected. You cannot
pick an empty selection or delete every page. Deleting an empty selection
rebuilds the document without removing pages.

## Rotation

```elixir
{:ok, rotated} = Transform.rotate_pages(pdf, 90, pages: [1, 3..5])
{:ok, all_rotated} = Transform.rotate_pages(pdf, -90)
```

Positive angles rotate clockwise relative to the existing page rotation.
Use an integer multiple of 90. The `:pages` option defaults to `:all`.
Check the result with [Info.page_sizes/1](pdf-information.md#page-count-and-geometry).

## Splitting

| Function | Result on success |
| --- | --- |
| `Split.by_page(pdf)` | `{:ok, [page_pdf, ...]}` |
| `Split.by_ranges(pdf, [1..3, 8..10])` | `{:ok, [first_pdf, second_pdf]}` |
| `Split.after_page(pdf, 5)` | `{:ok, {first_pdf, second_pdf}}` |

`after_page/2` puts the selected page at the end of the first output. The split
point must leave at least one page in each output. `by_ranges/2` requires a
non-empty list of ascending, unit-step ranges; ranges may overlap because
each output is independent. `by_page/1` returns `{:ok, []}` for a zero-page PDF.

## Rebuild behavior

Every selection, deletion, rotation, and split accepts `pdf_version:` in its
options. Omit it or pass `1` for PDF 1.7. Pass `2` for PDF 2.0.
The retained pages and their dependencies determine whether the result fits
the selected version. Each split result uses the same requested version.
If any result cannot fit, the split returns a diagnostic identifying that result.

- Pages keep their artwork, geometry, labels, and supported annotations.
  Replies keep their relationship when the parent annotation survives.
- Bookmarks keep their destinations when the target page survives. Bookmarks
  with retained children or a retained layer action remain available.
- A local opening destination follows its target page. Removing that page
  removes the opening destination.
- Form fields keep their values and share one field across surviving widgets.
  Removed pages take their widgets with them.
- Attachments and document metadata stay with each result. Viewer preferences
  follow the selected pages, including print page ranges.
- A retained tag tree follows the selected content, annotations, and fields.
  Reordered pages move the corresponding structure branches.

Within a link’s action sequence, a jump to an omitted page or unresolved name
is dropped together with its own follow-on actions. Other actions in the same
sequence keep their order.

Outputs omit unselected pages and resources used only by those pages.
Retained pages can still share resources with removed pages, so deletion is
not secure redaction. See [bookmark preservation](pdf-outlines.md#merge-and-transform-behavior).

Failures return [diagnostics](diagnostics.md). Invalid selections, unsupported
page dependencies, and [split limits](resource-limits.md#shared-processing-budgets)
can prevent an operation from completing.
