# Combining PDFs

Use `NativeElixirPdfUtilities.Merge.merge/1` to combine PDF binaries in order.

```elixir
alias NativeElixirPdfUtilities.Merge

with {:ok, first} <- File.read("first.pdf"),
     {:ok, second} <- File.read("second.pdf"),
     {:ok, combined} <- Merge.merge([first, second]) do
  File.write("combined.pdf", combined)
end
```

The list must contain at least one PDF. All pages from the first input appear
before all pages from the second. For only part of a document, use
[page selection](pdf-page-transforms.md#select-reorder-or-delete-pages) first.

## What the output keeps

- Pages retain their artwork, geometry, and annotations. Bookmarks, page
  labels, and named destinations follow the pages they describe.
- The first retained local opening destination determines which page opens
  and how it is displayed.
- Resolved named links become explicit page links, including jumps later in
  an action sequence. If two inputs use the same destination name, the first
  keeps it. The later destination gets an available numbered suffix, such as
  `Chapter~2`. See [bookmark behavior](pdf-outlines.md#merge-and-transform-behavior).
- Interactive forms keep their retained fields, widgets, values, and
  appearances. When a top-level field name occurs in multiple inputs, each copy gets
  the one-based input number as a suffix. For example, two copies of a five-page
  form produce `customer_1` and `customer_2`. If `customer_1` already exists,
  the generated name becomes `customer_1_2`. Child names follow their renamed
  parent. Multiple widgets of one field continue to share its value and alignment.
  Reset and submit actions select fields only from their own input, including
  actions that originally selected every field. Named hide actions follow
  renamed fields. A multi-input merge rejects submit actions that send the whole
  PDF directly or embed it in FDF, or include all markup annotations or incremental
  updates. If an input needs field renaming, retained FDF import and JavaScript
  actions return a diagnostic because they can depend on the original names.
  Incompatible form-wide settings also return a diagnostic.
- Embedded files keep their bytes and associations. When filenames collide
  across inputs, merge inserts the input number before the last extension:
  two attachments named `invoice.pdf` become `invoice_1.pdf` and
  `invoice_2.pdf`. If `invoice_1.pdf` is already in use, the first copy becomes
  `invoice_1_2.pdf`. Unique filenames keep their names. The same rule applies
  to duplicate attachment lookup keys, with one exception. If an embedded PDF
  links to a sibling, merge keeps the original key for that sibling. Its
  extractable filename still receives the suffix. Links in the containing PDF
  follow any key changes. Merge chooses key encodings that also sort by decoded
  name when possible.
  Some Unicode names in PDF 1.7 can only use UTF-16 and have a different
  byte order. Merge retains those names in PDF name-tree byte order.

  Merge returns a diagnostic if two inputs need the same original key, if
  required keys cannot be ordered compatibly, or if an input has ambiguous
  names. An unreadable embedded PDF or one with JavaScript requires its
  parent's original keys. Retained JavaScript in the containing PDF also
  prevents changes to its lookup keys.
- The first input with a non-empty information dictionary or a document-level
  XMP stream supplies both the output metadata and viewer preferences. If that
  input has no preferences, the output uses PDF defaults. If no input supplies
  metadata, the first input with preferences supplies them. Print page ranges
  follow the output page numbers. Retaining `/ViewerPreferences /Enforce`
  requires PDF 2.0.
- One input can contribute a retained tag tree. Empty covers, comments and
  recognized graphics-state changes preserve the report's tagging claim.
  An annotation, paint operation or content that cannot be verified as blank
  clears the whole-document claim and retains the report's tree. A conflicting
  XMP conformance claim or a second retained tree returns a diagnostic. Version
  checks cover retained PDF/UA identification and PDF/A-4 claims.

Optional-content layers retain their artwork, initial visibility and layer-panel
controls. Layers with the same display name in different inputs remain independent.
Choosing an alternate configuration from one input applies that preset and the
defaults of the other inputs. Matching Layers panel modes are kept. When modes
differ, the panel uses `AllPages` and lists the groups in the combined panel order.
Each layer keeps its visibility and lock settings. Combining presets that require
incompatible document-wide viewing intents returns a diagnostic.

Merging defaults to PDF 1.7. Pass `pdf_version: 2` to `Merge.merge/2` for PDF 2.0.
The selected version must support the retained features. When pages need
different output intents, PDF 2.0 can carry them on individual pages. PDF 2.0
also requires usable appearances for most annotation types. The merge returns
a version diagnostic if it cannot preserve the retained result.

For a protected input, pass `{pdf, password: owner_password}` in the input list
and supply explicit `encryption:` for the output. Plain binaries can appear in
the same input list. See [document protection](pdf-reader.md#document-protection)
for output settings.

Merging can retain unused source objects. Use a dedicated redaction workflow
to remove confidential content. Unlocked approval-signed inputs produce unsigned copies. Visible signature artwork is retained as a stamp. See [document protection](pdf-reader.md#document-protection).

## Errors and limits

An empty list returns `:empty_pdf_list`. Malformed or unsupported inputs and
failed authentication return a [diagnostic](diagnostics.md). Reader and preparation failures
retain their original reason, stage, and message, with `:operation` set to
`:merge`. If the failure has no source, `:source` identifies the one-based input,
such as `"merge input 2"`. No partial merged PDF is returned.

See [supported PDF inputs](pdf-reader.md#supported-inputs) and
[merge limits](resource-limits.md#shared-processing-budgets).
