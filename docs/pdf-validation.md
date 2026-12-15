# Checking a PDF

Use `Reader.read/1` to check whether the library can read a PDF's objects and
page tree. If you want to extract text, fill a form, or merge pages, call that
operation directly. Each operation checks what it needs from the file.

```elixir
alias NativeElixirPdfUtilities.Pdf.Reader

{:ok, pdf} = File.read("report.pdf")
{:ok, document} = Reader.read(pdf)
length(document.pages)
```

| Error | What to check |
| --- | --- |
| `:invalid_pdf_input` | Check that the file is complete and readable. |
| `:encrypted_pdf` | Try a valid user or owner password. |
| `:unsupported_pdf_feature` | Check the feature named in `diagnostic.message`. |
| `:resource_limit_exceeded` | Check the file size and the limit named in the diagnostic. |

Use `Info.encrypted?/1` to check whether a file is encrypted.
[PDF information](pdf-information.md#encryption-status) · [Passwords](pdf-reader.md#document-protection) · [Diagnostics](diagnostics.md) · [Resource limits](resource-limits.md)

## PDF feature index

| Feature | API and guide |
| --- | --- |
| HTML and CSS to PDF, forms, tags, ICC output intents and encryption | `HtmlToPdf.render/2`, `HtmlToPdf.render_file/3`. [HTML and CSS support](html-to-pdf-compatibility.md) |
| Cross-reference tables, cross-reference streams, hybrid references, object streams, dictionaries and decoded streams | `Reader.read/2`, `Reader.read_validated/2`, `Reader.resolve/2`, `Reader.dictionary/2`, `Reader.fetch/3`, `Reader.decoded_stream/2`. [PDF reader](pdf-reader.md) |
| Stream filters and predictors | `FlateDecode`, `ASCIIHexDecode`, `ASCII85Decode`, `RunLengthDecode`, `LZWDecode`, TIFF predictor 2 and PNG predictors 10–15. [Streams](pdf-reader.md#streams) |
| Syntax tokens, byte spans and stream lengths | `Tokenizer.new/1`, `Tokenizer.next/1`, `Tokenizer.peek/1`, `Tokenizer.next_with_span/1`, `Tokenizer.tokenize_all/1`, `Tokenizer.tokenize_all_with_spans/1`, `Tokenizer.pending_stream_length/1`. [Tokenizer](pdf-tokenizer.md) |
| Metadata, `/Info`, XMP, version, encryption status, page count, MediaBox and UserUnit | `Info.get/2`, `Info.put/3`, `Info.version/2`, `Info.encrypted?/1`, `Info.page_count/2`, `Info.page_sizes/2`. [PDF information](pdf-information.md) |
| Plain text, positioned spans, CJK CMaps, `ToUnicode`, `Identity-H`, `Identity-V`, Type 3 text and `/ActualText` | `Text.extract/2`, `Text.extract_file/2`, `Text.extract_spans/2`, `Text.extract_file_spans/2`. [Text extraction](text-extraction.md) |
| Compare two revisions and create a review PDF | `Compare.compare/3`, `Compare.compare_files/3`, `Compare.visual/3`. [PDF comparison](pdf-comparison.md) |
| Merge, page labels, named destinations, layers, forms and attachment collisions | `Merge.merge/2`. [Combining PDFs](pdf-merging.md#what-the-output-keeps) |
| Split by page, range or cut point. Select, reorder, delete or rotate pages. | `Split.by_page/2`, `Split.by_ranges/3`, `Split.after_page/3`, `Transform.pick_pages/3`, `Transform.delete_pages/3`, `Transform.rotate_pages/3`. [Page transforms](pdf-page-transforms.md) |
| Outline bookmarks, destinations and heading detection | `Outlines.get/2`, `Outlines.put/3`, `Outlines.detect/2`, `Outlines.automatic/2`. [Outlines](pdf-outlines.md) |
| Text stamps, watermarks, PDF overlays, letterhead and page numbers | `Stamp.text/3`, `Stamp.watermark/3`, `Stamp.overlay/3`, `Stamp.page_numbers/2`. [Stamping](pdf-stamping.md) |
| AcroForm text, checkbox, radio, choice fields, fill and flatten | `Forms.fields/2`, `Forms.fill/3`, `Forms.flatten/2`. [PDF forms](pdf-forms.md) |
| Text notes, replies, highlights, underlines, strikeouts and named rubber stamps | `Annotations.list/2`, `Annotations.add/4`, `Annotations.update/4`. [PDF annotations](pdf-annotations.md) |
| Embedded files, MIME types, document and page associated files | `Attachments.list/2`, `Attachments.extract/3`, `Attachments.embed/3`. [PDF attachments](pdf-attachments.md) |
| RC4, AES-128, AES-256, user and owner passwords, permissions, approval and certification signatures | [Document protection](pdf-reader.md#document-protection) |

## PDF version support

Supported inputs include PDF 1.4, 1.7, and 2.0. Use `Info.version/1` to find
the effective version. A valid higher catalog `/Version` takes precedence over
the file header. [PDF reader](pdf-reader.md#supported-inputs)

The reader reports well-formed extension declarations. Compatible same-version
edits can preserve them. A rebuild returns a diagnostic if it cannot keep their
effect.

| Operation | Default output |
| --- | --- |
| Render HTML, merge, split, select or rotate pages | PDF 1.7. Earlier releases could render ordinary HTML as PDF 1.4. |
| Append an edit | PDF 2.0 for 2.0 inputs. PDF 1.7 for older inputs. An empty edit can return the original bytes. |

Pass `pdf_version: 1` for PDF 1.7 or `pdf_version: 2` for PDF 2.0. An edit can
keep or raise the version. Lowering it requires a rebuild, and every retained
feature must fit the target. An invalid option returns `:invalid_options`.
An incompatible feature returns `:unsupported_pdf_feature` at `:version`.

Here a title edit keeps PDF 2.0, and selecting the page rebuilds it as 1.7.

```elixir
alias NativeElixirPdfUtilities.{HtmlToPdf, Info, Transform}

{:ok, source} = HtmlToPdf.render("<p>Invoice 42</p>", pdf_version: 2)
{:ok, edited} = Info.put(source, %{title: "Invoice 42"})
{:ok, "2.0"} = Info.version(edited)
{:ok, selected} = Transform.pick_pages(edited, [1])
{:ok, "1.7"} = Info.version(selected)
```

### Read, write and preserve

The read column includes older inputs. The output columns show what each target
can create or keep. Clause numbers refer to the [PDF 1.7 specification](https://opensource.adobe.com/dc-acrobat-sdk-docs/standards/pdfstandards/pdf/PDF32000_2008.pdf)
and the [PDF 2.0 specification](https://pdfa.org/resource/iso-32000-2/).

| Feature | Read | PDF 1.7 output | PDF 2.0 output | Checks |
| --- | --- | --- | --- | --- |
| File structure (§§7.5, 7.7, 14.4) | Read the latest revision, including object and cross-reference streams (PDF 1.5). | Rebuild references or append edits after the original bytes. | Also write file IDs and keep the permanent ID on supported revisions. | [Reader](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/pdf/reader_cross_references_test.exs), [revisions](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/incremental_version_test.exs) |
| Text (§§7.9.2, 9.10, 14.9.4) | Extract supported fonts, including horizontal and vertical CJK. Decode `/ActualText` for the input version. | Convert supported form text, page labels, and `/ActualText`. Some strings, such as UTF-8 annotation descriptions, need 2.0. | Supports UTF-8 PDF text strings and preserves supported older text on upgrade. | [CJK](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/page_content_test.exs), [conversion](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/assembly_version_test.exs), [forms](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/form_text_version_test.exs) |
| Images and colour (§§8.6, 8.9, 11, 14.11.5) | Inspect page images and colour profiles. | Copy encoded JPEG, JPEG 2000, CCITT, and JBIG2. Write 16-bit image and mask samples (PDF 1.5) and a document ICC output intent. | Also write per-page output intents and retain supported image measurements. | [Samples](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/html_to_pdf/images/png_decoder_test.exs), [colour](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/page_content_test.exs) |
| Page navigation (§§8.11, 12.3–12.6) | Inspect outlines, destinations, and page geometry. | Keep supported labels, bookmarks, layers, and link or widget actions on retained pages. Link quadrilaterals date to PDF 1.6. | Also keep `/Tabs /A`, `/Tabs /W`, and `/Path` for Ink, Polygon, and PolyLine annotations. | [Actions](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/document_rebuild_test.exs), [versions](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/assembly_version_test.exs), [quads](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/html_to_pdf/layout/affine_drawing_geometry_test.exs), [layers](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/transform_test.exs) |
| Forms and comments (§§12.5, 12.7) | Inspect supported fields, widgets, and annotations. | Generate HTML form fields, fill or flatten fields, and add or edit comments, markup, and named stamps. | Same operations, with usable appearances required for applicable retained annotations. | [HTML fields](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/forms_test.exs), [annotations](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/page_content_test.exs), [values](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/form_text_version_test.exs) |
| Metadata (§§14.3.2–14.3.3) | Prefer `/Info` on 1.x and XMP on 2.0, with fallback per field. XMP dates to PDF 1.4. | Update common fields and keep unrelated XMP. | Update common fields in XMP. A retained PDF/UA-1 claim blocks upgrade to 2.0. | [Metadata](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/metadata_structure_associations_test.exs), [upgrades](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/incremental_version_test.exs) |
| Attachments (§7.11, PDF 2.0 §14.13) | List and extract embedded files (PDF 1.3). | Embed files and keep their bytes through assembly. | Also associate files with the document or a page. Page associations move with the page. | [Associations](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/metadata_structure_associations_test.exs), [merges](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/document_rebuild_test.exs) |
| Tagged PDFs (§§14.7–14.9) | Read tags that describe document structure and reading order (PDF 1.4). | Generate tagged HTML, retain one supported tag tree, and add supported stamps and comments in reading order. Running page numbers stay outside it. | Also write native tag namespaces and deeper headings. | [HTML](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/metadata_structure_associations_test.exs), [edits](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/tagged_incremental_edit_test.exs), [stamps](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/stamp_raster_test.exs) |
| Passwords and signatures (§§7.6, 12.8) | Open supported password-protected files. Check signed edit permissions. | Write AES-128 (R4). Permitted edits keep the original signed bytes. | Write AES-256 (R6). Both targets can produce unsigned copies of unlocked approval-signed PDFs. | [Protection](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/3eac5eb2cd435c5d1a4252868563b3184eb3658b/test/api/document_protection_test.exs) |

Each operation has its own limits. For example, a readable file can still have
a font that text extraction cannot decode. PDF repair, OCR, secure redaction,
digital signing and verification, and PDF/A, PDF/UA, or PDF/X authoring are
outside this release. The same applies to full form authoring, XFA, JavaScript
or launch-action execution, public-key and proprietary encryption, 3D, media
and geospatial authoring, Web Capture, and advanced print production.
[Text extraction](text-extraction.md) · [Rebuild behaviour](pdf-merging.md#what-the-output-keeps)
