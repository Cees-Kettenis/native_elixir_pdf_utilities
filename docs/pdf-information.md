# PDF information and metadata

Use `Info` to read a PDF's metadata, version and page sizes, or to change
fields such as its title and author.

```elixir
alias NativeElixirPdfUtilities.Info

pdf = File.read!("report.pdf")
{:ok, metadata} = Info.get(pdf)
{:ok, version} = Info.version(pdf)
```

`Info.version/1` returns a string such as `"1.7"`. A valid higher version in
the document catalog takes precedence over the file header.
[PDF version support](pdf-validation.md#pdf-version-support)

## Read metadata

`Info.get/1` returns a map. Missing fields are `nil`.

| Fields | Value |
| --- | --- |
| `:title`, `:author`, `:subject`, `:keywords`, `:producer` | String |
| `:creation_date`, `:modification_date` | `NaiveDateTime` using the time recorded in the PDF |

PDFs can store metadata in an Info dictionary and in an XML packet called XMP.
PDF 1.x reads the dictionary first. PDF 2.0 reads XMP first. Both use the other
store for missing fields. An empty string counts as a value. Pass
`source: :info` to read only the dictionary, as in v1.2, or
`source: :prefer_xmp` to read XMP first for any version.

## Updating information

```elixir
{:ok, updated} = Info.put(pdf, title: "Monthly statement", author: "Finance team")
File.write!("updated.pdf", updated)
```

Pass a map or keyword list. Omit fields to keep their values or pass `nil` to
remove them where permitted. Keywords accept a string or a list of strings.
Dates accept Elixir date and datetime values, ISO 8601 strings, and PDF date
strings. Text must be valid UTF-8. See `NativeElixirPdfUtilities.Info.put/3`
for the accepted date types.

The edit appends a revision, so earlier metadata remains in the file. PDF
1.7 updates existing metadata stores or creates an Info dictionary if
needed. PDF 2.0 moves edited descriptive fields into XMP and synchronizes
dates in the Info dictionary where required.

Edits keep PDF 2.0 inputs at 2.0 and otherwise default to 1.7. Pass
`pdf_version: 1` for 1.7 or `pdf_version: 2` for 2.0. A revision can raise
the version or keep it. An empty patch returns the original bytes when you
omit the target. An explicit target can still append a revision to upgrade
the version or supply missing PDF 2.0 file identifiers.
[PDF version support](pdf-validation.md#pdf-version-support) · [Signed documents](pdf-reader.md#edit-a-signed-pdf)

## Page count and geometry

```elixir
{:ok, count} = Info.page_count(pdf)
{:ok, pages} = Info.page_sizes(pdf)
```

Each entry has a one-based `:page_number`, `:width` and `:height` in PDF points
(1/72 inch), `:unit` set to `:point`, and `:rotation` in degrees. The dimensions
come from the full page box (MediaBox) and include rotation and scaling.
`:media_box` gives the original left, bottom, right and top coordinates.
[Stamp coordinates](pdf-stamping.md#coordinates-and-page-geometry)

## Encryption status

`Info.encrypted?(pdf)` checks whether the file declares encryption and works
without a password. Pass `password:` to open a protected PDF for other
`Info` calls. Updating metadata requires permission to modify the file.
[Document protection](pdf-reader.md#document-protection) · [Diagnostics](diagnostics.md) · [Resource limits](resource-limits.md#shared-processing-budgets)
