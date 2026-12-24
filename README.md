<p align="center">
  <img src="assets/readme-banner.svg" alt="Native Elixir PDF Utilities" />
</p>

<p align="center">
  <a href="https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/main/LICENSE"><img src="https://img.shields.io/badge/license-MIT-blue.svg" alt="MIT license" /></a> <a href="https://hex.pm/packages/native_elixir_pdf_utilities"><img src="https://img.shields.io/hexpm/v/native_elixir_pdf_utilities.svg" alt="Hex.pm" /></a> <a href="https://native-elixir-pdf-utilities.hexdocs.pm/api-reference.html"><img src="https://img.shields.io/badge/hex-docs-blue.svg" alt="HexDocs" /></a> <img src="https://img.shields.io/badge/elixir-~%3E%201.19-4B275F.svg" alt="Elixir ~> 1.19" />
</p>

# Native Elixir PDF Utilities

You shouldn't have to run a browser just to send someone an invoice.

For v1.4.0, we rendered 71 HTML templates with this library and Chromium,
using the same fonts and page settings. **Less than 1% of pixels differed
on each of the 85 pages** at 72 DPI, counting a pixel as changed when any
RGB channel differed by more than 12 out of 255.

## Package and docs

- Package: https://hex.pm/packages/native_elixir_pdf_utilities
- API docs: https://native-elixir-pdf-utilities.hexdocs.pm/api-reference.html
- Contributing: [Setup, architecture and testing](CONTRIBUTING.md)

## What it does

1. [Tokenizer](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/main/docs/pdf-tokenizer.md) - turns PDF byte streams into structured Elixir tokens.
2. [PDF information](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/main/docs/pdf-information.md) - reads page geometry and document metadata, detects encryption, and updates common metadata fields.
3. [Merger](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/main/docs/pdf-merging.md) - combines multiple PDF binaries into a fresh PDF with rewritten object references.
4. [Page transforms and splitting](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/main/docs/pdf-page-transforms.md) - rebuild PDFs after selecting, reordering, deleting, rotating, or splitting pages.
5. [Outlines and bookmarks](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/main/docs/pdf-outlines.md) - read or replace bookmarks, detect headings in existing PDFs, and generate bookmarks from HTML headings. Merging, transforms, and splitting preserve supported outlines.
6. [Stamping and page numbers](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/main/docs/pdf-stamping.md) - adds text stamps, translucent watermarks, page numbers, and PDF artwork overlays to existing PDFs through incremental updates.
7. [Reader](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/main/docs/pdf-reader.md) and [text extraction](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/main/docs/text-extraction.md) - strictly resolve embedded Unicode text from classic and modern PDFs.
8. [HTML to PDF](docs/html-to-pdf-compatibility.md) - renders paged layouts, forms and [tagged PDFs](docs/html-to-pdf-examples.md#tagged-html) with a reading order for assistive technology.
9. [PDF forms](docs/pdf-forms.md) - generates named AcroForm fields from HTML by default, inspects and fills existing fields, and flattens selected fields.
10. [Annotations](docs/pdf-annotations.md) - lists and edits PDF notes, replies, text markup and named stamps.
11. [Attachments](docs/pdf-attachments.md) - embeds caller-approved file bytes with MIME detection and lists embedded metadata.
12. [PDF comparison](docs/pdf-comparison.md) - finds changes between revisions and creates a review PDF.
13. [Password protection](docs/pdf-reader.md#write-a-protected-pdf) - sets passwords and permissions for PDF 1.7 and 2.0.
14. [PDF previews](docs/pdf-rendering.md) - renders pages, crops, thumbnails and contact sheets to PNG or RGBA pixels.

HTML rendering includes native [MathML equations](docs/html-to-pdf-compatibility.md#mathml-in-html),
with the bundled STIX Two Math font, matrices and equation fragment links.

See the [user guide](docs/README.md) for more examples.

## Installation

```elixir
def deps do
  [
    {:native_elixir_pdf_utilities, "~> 1.4.0"}
  ]
end
```

- **Required.** Install `xmerl` if your Erlang/OTP installation doesn't include it.
- **Optional on Linux.** Install Fontconfig to use system fonts.

## License

The library code uses the [MIT license](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/main/LICENSE).
See [third-party notices](docs/licenses.md) for bundled fonts, artwork and data.
