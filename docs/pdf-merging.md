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

| Kept | Not preserved as document features |
| --- | --- |
| Page content, images, resources, and page geometry | Metadata, viewer preferences, portfolios, and form configuration |
| Bookmarks, in input order, with updated page targets | Original document signatures |
| External URI links and resolvable internal page links | Source destination dictionaries and name trees |

Resolved named links become explicit page links, including jumps later in a link’s action sequence. Unresolved names remain in
copied annotations and may not work. See [bookmark behavior](pdf-outlines.md#merge-and-transform-behavior).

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

Merging can retain unused source objects,
so it is not a way to remove confidential content. Use
[stamping](pdf-stamping.md) to add content while preserving a target document's
metadata and form configuration.

## Errors and limits

An empty list returns `:empty_pdf_list`. Encrypted, malformed, or unsupported
inputs return a [diagnostic](diagnostics.md). Reader and preparation failures
retain their original reason, stage, and message, with `:operation` set to
`:merge`. If the failure has no source, `:source` identifies the one-based input,
such as `"merge input 2"`. No partial merged PDF is returned.

See [supported PDF inputs](pdf-reader.md#supported-inputs) and
[merge limits](resource-limits.md#shared-processing-budgets).
