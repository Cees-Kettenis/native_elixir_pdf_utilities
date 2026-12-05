# Checking a PDF

Use `Reader.read/1` to check that the library can read a PDF's document
structure:

```elixir
alias NativeElixirPdfUtilities.Pdf.Reader

with {:ok, pdf} <- File.read("report.pdf"),
     {:ok, document} <- Reader.read(pdf) do
  {:ok, length(document.pages)}
end
```

You do not need to call this before another PDF operation. Each operation
checks its own input.

## What success means

A successful read means the library can parse the active PDF objects and page
tree. It does not certify PDF/A compliance, visual correctness, digital
signatures, or support for every operation on the document.

For example, a PDF can have a readable page tree but a font encoding that
[text extraction](text-extraction.md) cannot decode. Call the operation you
intend to use and handle its result.

## Common problems

| Problem | Result |
| --- | --- |
| Missing or malformed document structure | `:invalid_pdf_input` |
| Encrypted PDF that cannot be opened with the supplied or default password | `:encrypted_pdf` |
| A feature the operation cannot process, including an unsupported security handler when a password is supplied | `:unsupported_pdf_feature` |
| Input or processing limits exceeded | `:resource_limit_exceeded` |

Failures include a [diagnostic](diagnostics.md) explaining the problem. The
library does not repair damaged PDFs. For authenticated reading, see
[document protection](pdf-reader.md#document-protection). To check encryption
without loading encrypted content, use [Info.encrypted?/1](pdf-information.md#encryption-status).

See [PDF reader](pdf-reader.md) for object inspection and supported structures,
and [Resource limits](resource-limits.md) for size and processing bounds.

## PDF version support

Read an input according to its effective version. A valid higher catalog
`/Version` takes precedence over the header. Supported older files, including
PDF 1.4, can be opened directly. An older input can use features introduced
in its own version or a supported extension. The reader reports well-formed
extension declarations. A compatible same-version revision can keep them. A
rebuild that cannot preserve their effect returns a diagnostic. [Reader guide](pdf-reader.md#supported-inputs)

| Operation | Default output in v1.3.0 | Explicit target |
| --- | --- | --- |
| Render HTML, merge, split, select or rotate pages | PDF 1.7. Earlier releases could render ordinary HTML as PDF 1.4. | `pdf_version: 1` selects 1.7. `pdf_version: 2` selects 2.0. Rebuilding a 2.0 file as 1.7 requires every retained feature to fit. |
| Append an edit to an existing PDF | Keep an effective PDF 2.0 input at 2.0. Target 1.7 for older inputs. | An incremental revision can keep or raise the effective version. Lowering it requires a rebuild. A supported empty edit can return the original bytes. |

For example, a metadata edit and a page selection on the same input can produce
different versions. This single-page file has no features requiring 2.0.

```elixir
alias NativeElixirPdfUtilities.{HtmlToPdf, Info, Transform}

{:ok, source} = HtmlToPdf.render("<p>Invoice 42</p>", pdf_version: 2)
{:ok, edited} = Info.put(source, %{title: "Invoice 42"})
{:ok, "2.0"} = Info.version(edited)
{:ok, selected} = Transform.pick_pages(edited, [1])
{:ok, "1.7"} = Info.version(selected)
```

### Read, write and preserve

The input column includes supported older PDFs. The two output columns describe
what the named operation creates or keeps. A feature's introduction in PDF 1.5,
for example, does not select a 1.5 output target. Clause numbers refer to the
[PDF 1.7 specification][pdf17] and the [PDF 2.0 specification][pdf20].

| Feature and ISO 32000 clause | Read, including older inputs | Write or preserve in PDF 1.7 | Write or preserve in PDF 2.0 | Reproducible checks |
| --- | --- | --- | --- | --- |
| File structure and revisions (§§7.5, 7.7, 14.4) | Read the active revision of classic, hybrid and cross-reference-stream files. Object and cross-reference streams start at 1.5. | Rebuild live references with output generations. Append edits after the original bytes. | Also write file identifiers and preserve the permanent identifier on a supported revision. | [Reader fixtures][xref], [version and ID cases][revisions] |
| Text and replacement text (§§7.9.2, 9.10, 14.9.4) | Extract supported simple and composite fonts, including horizontal and vertical CJK. Interpret text strings and `/ActualText` using the effective version. | Retain supported fonts. Rebuilds convert supported form text, page-label prefixes and retained `/ActualText`. Other conversions, such as a UTF-8 annotation description that cannot be retained in 1.7, return a version diagnostic. | Read and write supported UTF-8 text strings with the version marker. Preserve the meaning of older text on upgrade. | [CJK and position cases][content], [replacement text and page labels][assembly], [form strings][forms] |
| Images, colour and transparency (§§8.6, 8.9, 11, 14.11.5) | Read supported page resources. Assembly can copy encoded JPEG, JPEG 2000, CCITT and JBIG2 artwork without decoding its pixels. | Render supported 16-bit image and soft-mask samples (PDF 1.5). Write a document ICC output intent. | Also write page-specific output intents and retain supported image measurement data. | [Image samples][samples], [scan, ICC and page-intent cases][content] |
| Navigation, layers and page selection (§§8.11, 12.3–12.6) | Inspect outlines and page geometry. Resolve retained named and explicit destinations. | Keep supported page labels, bookmarks, layer settings and link or widget actions tied to retained pages. Link quadrilaterals are available from 1.6. | Also retain page tab modes `/A` and `/W` and supported Ink, Polygon and PolyLine `/Path` geometry. Selecting only compatible pages can still produce 1.7. | [Rebuild and action cases][rebuild], [target limits][assembly], [link geometry][quads], [layer settings after selection][layers] |
| Forms and comments (§§12.5, 12.7) | Inspect supported AcroForm fields, widgets and review annotations. | Render interactive fields from supported HTML controls. Fill and flatten supported fields. Add or update notes, replies, markup and named stamps with appearances. | Render, fill and flatten the same supported fields. Supply usable appearances for retained annotations where 2.0 requires them. | [HTML form creation and fill][htmlforms], [independent form and annotation cases][content], [retained values and defaults][forms] |
| Metadata (§§14.3.2–14.3.3) | `Info.get/1` prefers the Info dictionary on 1.x and XMP on 2.0, falling back per field. XMP metadata streams start at 1.4. | Update supported metadata fields. Keep unrelated XMP on supported edits. | Write metadata updates to XMP. An incompatible retained PDF/UA-1 claim blocks an upgrade. | [Source precedence and XMP round trips][metadata], [upgrade diagnostics][revisions] |
| Embedded and associated files (§7.11; PDF 2.0 §14.13) | List embedded files and extract supported payloads. Ordinary embedded file streams start at 1.3. | Embed named files and preserve their payloads on assembly. Standard document/page associations require 2.0. | Also create and retain document or page associations with a relationship. Page associations follow retained pages. | [Association and extraction cases][metadata], [merge collisions][rebuild] |
| Tagged content (§§14.7–14.9) | Read and retain supported logical structure. Tagged PDF dates to 1.4. | Generate tagged HTML with a language. Preserve one supported tag tree on assembly. Accessible page edits can append a stamp paragraph or a review annotation. | Also write native structure namespaces and deeper heading roles. Both targets mark running page numbers as artifacts. An ambiguous reading-order insertion returns a diagnostic. | [HTML and rebuild cases][metadata], [edit ownership][tags], [stamp reading order and word positions][stamps] |
| Passwords and signatures (§§7.6, 12.8) | Authenticate supported Standard handler revisions 2–6. Inspect approval or certification restrictions before editing. | Write new AES-128 (R4). Permitted revisions preserve the supported input protection and the original signed bytes. | Write new AES-256 (R6). Both targets can make explicitly unsigned copies of unrestricted approval-signed inputs, preserving supported visible signature artwork. | [Credentials, permissions and signed workflows][protection], [protection limits](pdf-reader.md#document-protection) |

An invalid target gives `:invalid_options`. When a retained feature needs a
different output version, expect `:unsupported_pdf_feature` at `:version`.
Other diagnostics identify unsupported form operations, protection restrictions
or structures the edit cannot preserve. An R5-encrypted input, for example,
can be read and migrated by an owner-authorized rebuild with replacement
encryption. Appending a revision under its original R5 policy is unsupported.
[Diagnostics](diagnostics.md) · [Rebuild behaviour](pdf-merging.md#what-the-output-keeps)

PDF/A, PDF/UA and PDF/X profile authoring and certification are outside this
release. Preserving an imported claim or generating tags alone cannot establish
conformance. Other unsupported workflows include digital signing and signature
verification, OCR, secure redaction, full form authoring, XFA, JavaScript or
launch-action execution, public-key and proprietary encryption, 3D and rich
media authoring, geospatial authoring, Web Capture and advanced print production.

[pdf17]: https://opensource.adobe.com/dc-acrobat-sdk-docs/standards/pdfstandards/pdf/PDF32000_2008.pdf
[pdf20]: https://pdfa.org/resource/iso-32000-2/
[xref]: https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/pdf/reader_cross_references_test.exs
[revisions]: https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/incremental_version_test.exs
[content]: https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/page_content_test.exs
[assembly]: https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/assembly_version_test.exs
[samples]: https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/html_to_pdf/images/png_decoder_test.exs
[rebuild]: https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/document_rebuild_test.exs
[quads]: https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/html_to_pdf/layout/affine_drawing_geometry_test.exs
[forms]: https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/form_text_version_test.exs
[metadata]: https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/metadata_structure_associations_test.exs
[tags]: https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/tagged_incremental_edit_test.exs
[stamps]: https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/stamp_raster_test.exs
[protection]: https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/document_protection_test.exs
[htmlforms]: https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/forms_test.exs
[layers]: https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/transform_test.exs
