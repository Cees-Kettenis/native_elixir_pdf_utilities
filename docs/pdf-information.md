# PDF information and metadata

Use `NativeElixirPdfUtilities.Info` to read metadata, count pages, check page
sizes, inspect the declared PDF version, or update document information.

```elixir
alias NativeElixirPdfUtilities.Info

{:ok, pdf} = File.read("report.pdf")
{:ok, information} = Info.get(pdf)
{:ok, page_count} = Info.page_count(pdf)
```

## Read the declared PDF version

`Info.version(pdf)` returns the effective declaration as `{:ok, "1.7"}` or
another supported version. A valid higher `/Version` in the active catalog
takes precedence over the header. Malformed declarations return
`:invalid_pdf_input` and identify the catalog key. Inspecting the declaration
does not certify that every document feature conforms to that version.

## Read metadata

`Info.get/1` returns a map with these keys. Missing fields are `nil`.

| Keys | Returned value |
| --- | --- |
| `:title`, `:author`, `:subject`, `:keywords`, `:producer` | String or `nil` |
| `:creation_date`, `:modification_date` | `NaiveDateTime` or `nil` |

The effective PDF version determines which store wins when a field appears in
both. PDF 1.x prefers the active `/Info` dictionary and uses document-level XMP
for missing fields. PDF 2.0 prefers XMP and uses `/Info` for missing fields.
An empty string counts as a value. Dates retain the document's wall-clock time
after validation of the timezone suffix.

Pass `source: :info` for the v1.2 dictionary-only behavior, or
`source: :prefer_xmp` for XMP-first reads on any version. When PDF 1.x supplies
a common field in `/Info`, malformed optional XMP leaves the available fields
readable. XMP-first reads and XMP-only documents report malformed XMP.
Resource limits apply whenever the selected mode reads a store.

## Updating information

```elixir
{:ok, updated_pdf} =
  Info.put(pdf,
    title: "Monthly statement",
    author: "Finance team",
    keywords: ["statement", "monthly"],
    modification_date: DateTime.utc_now()
  )

File.write!("updated.pdf", updated_pdf)
```

Pass a map or keyword list using the fields above. Omitted fields keep their
values. A `nil` patch removes the field from both metadata stores where
permitted. Keywords accept a string or a list of strings.
Text must be valid UTF-8. Dates accept `Date`, `NaiveDateTime`, `DateTime`,
ISO 8601 strings, or valid PDF date strings. Dates must fit the supported PDF
representation with a four-digit year from 0000 to 9999. Negative years return
a diagnostic before any metadata is written.

PDF 1.7 updates each existing metadata store. A PDF 1.7 file without either
store receives an Info dictionary. PDF 2.0 writes patched properties to XMP,
removes patched descriptive fields from `/Info`, and synchronizes applicable
legacy dates. A catalog with `/PieceInfo` requires `/Info /ModDate`.

Updates preserve unrelated XML properties and metadata. An XMP packet that
cannot be safely updated returns a diagnostic. Earlier revisions still
contain their original metadata. On an unlocked approval-signed PDF, the
updated metadata is outside the original signature.

Incremental edits keep PDF 2.0 when the header or active catalog declares it.
Edits to 1.x inputs default to PDF 1.7. Use `pdf_version: 1` to
select 1.7 explicitly or `pdf_version: 2` to select 2.0. A revision that
would lower the effective version returns a diagnostic. The original header
stays in place and an upgrade is declared in the active catalog.

An empty patch with the version option omitted returns the input bytes. An
explicit matching target returns those bytes when the file meets the write
requirements. A missing `/ID` on an otherwise supported PDF 2.0 input
requires a minimal revision. A higher explicit target appends an upgrade
revision even for an empty patch. A lower explicit target returns a diagnostic.

Both identifiers in an existing PDF 2.0 `/ID` pair must be at least 16 bytes.
An upgrade diagnoses a shorter permanent identifier. It also diagnoses retained
information strings, bookmark titles, and attachment filenames or descriptions
whose PDFDocEncoding bytes would be read as a UTF-8 marker in PDF 2.0.

## Page count and geometry

```elixir
{:ok, count} = Info.page_count(pdf)
{:ok, pages} = Info.page_sizes(pdf)

Enum.each(pages, fn page ->
  IO.inspect({page.page_number, page.width, page.height, page.rotation})
end)
```

Each size entry contains:

| Field | Meaning |
| --- | --- |
| `:page_number` | One-based page number |
| `:width`, `:height` | MediaBox dimensions after rotation and UserUnit scaling |
| `:unit` | Always `:point`, or 1/72 inch |
| `:rotation` | `0`, `90`, `180`, or `270` degrees |
| `:media_box` | `%{left: ..., bottom: ..., right: ..., top: ...}` before UserUnit scaling |

Dimensions use the MediaBox, not the visible CropBox. For placing stamps, see
[stamp coordinates](pdf-stamping.md#coordinates-and-page-geometry).

## Encryption status

```elixir
{:ok, encrypted?} = Info.encrypted?(pdf)
```

This checks encryption without decrypting the document. Pass `password:` to
other information operations when opening a protected PDF. Metadata updates
require permission to modify the document.

Failures return the shared [diagnostic tuple](diagnostics.md). See
[PDF input support](pdf-reader.md#supported-inputs) and
[metadata limits](resource-limits.md#shared-processing-budgets) for restrictions.
