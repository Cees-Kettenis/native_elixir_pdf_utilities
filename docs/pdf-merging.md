# Combining PDFs

Pass a non-empty list of PDF binaries to `Merge.merge/1`. The output contains
each document's pages in the order you supply them.

```elixir
alias NativeElixirPdfUtilities.Merge

first = File.read!("first.pdf")
second = File.read!("second.pdf")
{:ok, combined} = Merge.merge([first, second])
File.write!("combined.pdf", combined)
```

To merge only part of a document, [select its pages](pdf-page-transforms.md#select-reorder-or-delete-pages)
before merging.

## Choose the output version

Merge writes PDF 1.7 by default. Use `Merge.merge(inputs, pdf_version: 2)`
for PDF 2.0. For example, if pages need different colour profiles as output
intents, 2.0 can keep them per page. If the target cannot preserve a retained
feature, the merge returns a diagnostic. [PDF version support](pdf-validation.md#pdf-version-support)

## What the output keeps

| Feature | What happens in a merge |
| --- | --- |
| Pages and navigation | Artwork, page sizes, comments, bookmarks, labels and links follow their pages. The first retained opening destination is used. Duplicate destination names get a suffix such as `Chapter~2`. See [bookmark behavior](pdf-outlines.md#merge-and-transform-behavior). |
| Forms | Supported fields stay editable. Matching field names across two inputs become names such as `customer_1` and `customer_2`. Reset and submit selections stay within their input. Actions that depend on original field names, such as JavaScript or FDF import, can block renaming. |
| Attachments | Files and their associations are kept. Duplicate filenames become names such as `invoice_1.pdf` and `invoice_2.pdf`. If an embedded PDF needs its original attachment lookup key to reach a sibling, the merge keeps that key. Conflicting required keys return a diagnostic. |
| Metadata and viewer preferences | Both come from the first input with document metadata. If no input has metadata, the first input with viewer preferences supplies them. |
| Accessibility tags | One input can contribute a tag tree. A blank cover can preserve its tagging claim. Adding untagged content can clear the claim while keeping the tree. Two retained tag trees return a diagnostic. |

Layers keep their visibility and lock settings. Layers from different inputs
stay independent even if they share a display name. An alternate layer
configuration applies its own input's preset and the other inputs' defaults.
If the Layers panel modes differ, the output uses `AllPages`. Incompatible
viewing settings return a diagnostic.

## Passwords and signatures

For each protected input, pass `{pdf, password: owner_password}` in the input
list and set `encryption:` for the output. The same list can include plain
PDF binaries. [Encryption options](pdf-reader.md#write-a-protected-pdf)

An unlocked approval-signed input can produce an unsigned copy with usable
signature artwork kept as a stamp. Certification or field locks prevent the
merge. [Signed documents](pdf-reader.md#edit-a-signed-pdf)

## Errors and limits

An empty list returns `:empty_pdf_list`. For input-specific failures, the
diagnostic can name the input, such as `"merge input 2"`. A merge can keep
unused source objects. To remove confidential content, use a dedicated
redaction tool.
[Diagnostics](diagnostics.md) · [Supported inputs](pdf-reader.md#supported-inputs) · [Resource limits](resource-limits.md#shared-processing-budgets)
