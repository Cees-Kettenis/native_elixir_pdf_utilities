# User guide

Choose the task you want to perform.

| I want to | Guide |
| --- | --- |
| Create a PDF from HTML | [Rendering examples](html-to-pdf-examples.md) |
| Protect a PDF with a password and set permissions | [AES-128 and AES-256 encryption](pdf-reader.md#write-a-protected-pdf) |
| Check which HTML and CSS I can use | [HTML and CSS support](html-to-pdf-compatibility.md) |
| Read or change a PDF's title, author, or dates | [PDF information](pdf-information.md) |
| Get page counts and dimensions | [Page geometry](pdf-information.md#page-count-and-geometry) |
| Extract text or its position on a page | [Text extraction](text-extraction.md) |
| Preview PDF pages, regions or a sheet of thumbnails | [PDF previews](pdf-rendering.md) |
| Compare revisions and create a review PDF | [PDF comparison](pdf-comparison.md) |
| Combine PDFs | [Merging](pdf-merging.md) |
| Select, reorder, delete, rotate, or split pages | [Page transforms](pdf-page-transforms.md) |
| Add or read bookmarks | [Outlines](pdf-outlines.md) |
| Add a watermark, stamp, letterhead, or page numbers | [Stamping](pdf-stamping.md) |
| Inspect, fill, or flatten form fields | [PDF forms](pdf-forms.md) |
| Add or edit notes, replies, and highlights | [PDF annotations](pdf-annotations.md) |
| Embed files or list attachments | [PDF attachments](pdf-attachments.md) |
| Choose a PDF output version or check feature support | [PDF version support](pdf-validation.md#pdf-version-support) |
| Check whether a PDF can be read | [PDF validation](pdf-validation.md) |
| Use image assets and handle image failures | [Image processing](image-processing.md) |
| Handle an error | [Diagnostics](diagnostics.md) |
| Adjust document size or processing limits | [Resource limits](resource-limits.md) |

## Working with files

Most PDF operations accept file contents as a binary:

```elixir
alias NativeElixirPdfUtilities.Info

with {:ok, pdf} <- File.read("report.pdf") do
  Info.page_count(pdf)
end
```

HTML rendering, PDF previews, text extraction and PDF comparison also provide file helpers. Each task guide
shows the relevant function and its return value.

## Inspecting PDF syntax

For access to individual PDF objects, use the [PDF reader](pdf-reader.md).
For raw syntax tokens and byte positions, use the [tokenizer](pdf-tokenizer.md).
Neither is needed for the common tasks above.

See [Licenses](licenses.md) for the project and bundled-data notices, and the
[Changelog](../CHANGELOG.md) for released changes.

To work on the library, start with the [contributor guide](../CONTRIBUTING.md).
