# PDF annotations

`NativeElixirPdfUtilities.Annotations` lists and edits text notes, replies,
highlights, underlines, strikeouts and named stamps. Annotation edits append a
PDF revision. Existing PDF bytes remain in the file history.

```elixir
alias NativeElixirPdfUtilities.Annotations

{:ok, annotated} =
  Annotations.add(pdf, 1, %{
    type: :text,
    rect: [36, 660, 60, 684],
    contents: "Confirm the quantity before sending.",
    author: "Reviewer"
  }, pdf_version: 2)

{:ok, notes} = Annotations.list(annotated, page: 1)
note = Enum.find(notes, &(&1.contents == "Confirm the quantity before sending."))

{:ok, updated} =
  Annotations.update(annotated, note.reference, %{contents: "Quantity confirmed."},
    pdf_version: 2
  )
```

Pages start at one. Rectangles use `[left, bottom, right, top]` in the page's
default PDF user space. Optional `:quad_points` for text markup are flat lists
of coordinate pairs, ordered bottom-left, bottom-right, top-right, top-left
for each quadrilateral. Without explicit quads, markup covers the rectangle.
Set `:color` to one Gray, three RGB or four CMYK components from zero to one.
Use an empty list for a transparent color. Named
stamps accept the standard PDF names, such as `"Approved"`, `"Draft"` and
`"Confidential"`. A reply uses `type: :reply` with the parent in `:reply_to`.
Both annotations must be on the same page.

On a tagged page, supply nonempty `:contents` to describe the new annotation.
A named rubber stamp can use its visible name as the description. The comment
follows that page’s existing content in reading order. An edit
that would remove its only accessible description returns
`unsupported_pdf_feature`. On a PDF/UA document, use `Stamp.text/3` to
paint a status such as “APPROVED” with an embedded font.

References are local to a PDF's active object table. List annotations again
after merging or selecting pages. A directly stored annotation has no reference
for updates. Edits generate usable normal appearances. Text-only edits keep
existing usable appearances. Edited visible markup gets a new one.

Edits keep PDF 2.0 inputs at 2.0 and otherwise default to 1.7. If another
retained annotation needs an appearance for PDF 2.0, the edit returns an
[unsupported feature diagnostic](diagnostics.md).
