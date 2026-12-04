# Inspecting PDF objects

Use `NativeElixirPdfUtilities.Pdf.Reader` when you need individual PDF
objects. For common tasks, use [information](pdf-information.md),
[text extraction](text-extraction.md), or [merging](pdf-merging.md) directly.

## Read a PDF

```elixir
alias NativeElixirPdfUtilities.Pdf.Reader

{:ok, pdf} = File.read("report.pdf")
{:ok, document} = Reader.read(pdf)
{:ok, catalog} = Reader.dictionary(document, document.trailer["Root"])
```

The document contains `:pages`, `:objects`, `:trailer`, `:xref`, `:xref_offset`,
and the original `:binary`. Objects are keyed by `{object_number, generation}`.
Each object has a parsed `:value`, optional raw `:stream`, `:tokens`, and
`:offset`. Superseded and free objects are omitted.

## Inspecting values

Dictionary keys are strings. Values can be numbers, booleans, `nil`, lists,
dictionaries, or tagged PDF values:

| Value | Meaning |
| --- | --- |
| `{:name, "Page"}` | A PDF name |
| `{:string, bytes}` or `{:hex, bytes}` | String bytes; not necessarily UTF-8 |
| `{:ref, {object, generation}}` | An indirect reference |

`resolve/2` follows a reference. `dictionary/2` also checks that the resolved
value is a dictionary. `fetch/3` resolves a dictionary and returns a key's value,
or `nil` if absent; it does not resolve the returned value.

```elixir
{:ok, pages_ref} = Reader.fetch(document, catalog, "Pages")
{:ok, page_tree} = Reader.dictionary(document, pages_ref)
```

Each `document.pages` entry has `:ref`, `:resources`, `:media_box`, and
`:rotate`. Resolve `{:ref, page.ref}` for its dictionary. For page dimensions,
use [Info.page_sizes/1](pdf-information.md#page-count-and-geometry).

`read_validated/1` returns a richer context with `:document`, `:catalog`,
`:catalog_ref`, `:declaration`, `:page_tree_ref`, and `:pages`. The declaration
records the effective version and well-formed extensions. Its page entries
also expose the page dictionary, CropBox, and inherited values.
Pass `password:` to `read_validated/2` for protected documents. The same
extraction permission governs both reader interfaces.

## Streams

`Reader.decoded_stream(document, stream_reference)` returns `{:ok, bytes}`.
Supported filters are `FlateDecode`, `ASCIIHexDecode`, `ASCII85Decode`,
`RunLengthDecode`, and `LZWDecode`, including their PDF abbreviations. TIFF
predictor 2 and PNG predictors 10 through 15 are supported.

Unknown filters return `:unsupported_pdf_feature`. Malformed or truncated
compressed streams return an error rather than partial decoded bytes.

Standalone decoding uses the operation time and memory limits described in
[Resource limits](resource-limits.md#operation-allowance). Decoding inside
another document operation shares that operation's allowance.

## Supported inputs

The reader supports classic cross-reference tables, cross-reference streams,
object streams, hybrid files, and incremental revisions. It reads the active
revision. For password-protected input, pass `password:` to `Reader.read/2`.
User-password access needs the extraction permission to return resolved objects.

An unknown cross-reference stream entry resolves to `nil` and shadows any
older entry for the same object. If a required object resolves to `nil`, the
reader reports the missing structure. Operations that cannot preserve an
unknown extension's effect return `:unsupported_pdf_feature`.

Object zero is the free-list head. The reader also accepts the narrow free
record written by qpdf 12.4.2 when all live generations fit in one byte.
See [qpdf’s cross-reference stream documentation](https://qpdf.readthedocs.io/en/stable/object-streams.html#cross-reference-stream-data).

## Document protection

The standard password handler supports RC4 revisions 2 and 3, revision 4
including AES-128, and AES-256 revisions 5 and 6. A revision 5 PDF can be
read with its password. Writing a new revision or a new file under that
policy returns a diagnostic. To migrate it, rebuild with the source owner
password and an explicit replacement `encryption:` policy.
Omitting `password:` tries the empty user password. Authentication failures
return `:encrypted_pdf` without including credentials.

```elixir
{:ok, text} = NativeElixirPdfUtilities.Text.extract(pdf, password: user_password)

{:ok, encrypted_pdf} =
  NativeElixirPdfUtilities.HtmlToPdf.render("<p>Report</p>",
    pdf_version: 2,
    encryption: [
      owner_password: owner_password,
      user_password: user_password,
      permissions: [:extract, :fill_forms]
    ]
  )
```

New encryption uses AES-128 revision 4 in PDF 1.7 and AES-256 revision 6 in
PDF 2.0. Supply a distinct, non-empty owner password. The user password
defaults to the empty string. Omitting `permissions:` allows all operations.
An explicit list can include `:print`, `:modify`, `:extract`, `:annotate`,
`:fill_forms`, and `:assemble`. Use `encrypt_metadata: false` to leave document
metadata streams readable without a password.

New AES output includes the top-level `/Encrypt /Length` for compatibility
with released readers such as qpdf 12.4.2. This is an exception to Table 20,
which limits that entry to `/V 2` or `/V 3`. The crypt-filter dictionary also
records its own length in bytes.

Single-source edits and rebuilds preserve compatible protection. Rebuilds can
replace it using explicit `encryption:` and the source owner password. Merging
protected inputs requires explicit output encryption and an owner password
for each protected input. A user password allows only operations permitted
by the source. An owner password removes password restrictions.

Edits and rebuilds of PDFs with ISO/TS 32004 integrity protection return a
diagnostic. Password-authenticated reads can open these inputs. Integrity
verification requires a PDF MAC-aware reader.

Certified files allow supported incremental fills under effective permission
level 2 or 3, and supported annotation edits under level 3, subject to
FieldMDP locks. The strictest level from DocMDP and signed signature field
locks applies. Allowed edits append to the original signed bytes. An approval-signed PDF
without certification or field locks also permits metadata, outline and stamp
updates. The original signature covers its signed revision. Later changes are
outside that signature.

Merge, split and page selection produce unsigned copies of an unlocked
approval-signed input. A visible signature becomes a stamp using its original
appearance. A visible widget with no usable appearance, or one whose reading
order cannot be preserved, returns a diagnostic. Assembly of certified or field-locked
inputs returns a diagnostic. An unlocked legacy approval-signed input can
receive the usual PDF 1.7 incremental revision. Upgrading a signed PDF to
2.0 returns a diagnostic. Permission checks use the
signed revision’s structure. Cryptographic signature verification is a
separate feature.

See [Checking a PDF](pdf-validation.md), [Diagnostics](diagnostics.md), and
[Resource limits](resource-limits.md) for failure handling.
