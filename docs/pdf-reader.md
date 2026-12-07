# Inspecting PDF objects

Use `Pdf.Reader` when you need to look inside a PDF, for example to inspect
its page dictionaries or read a content stream. For common tasks, call the
module that does the job directly. [Page count and metadata](pdf-information.md) · [Text extraction](text-extraction.md) · [Merging](pdf-merging.md)

## Read a PDF

```elixir
alias NativeElixirPdfUtilities.Pdf.Reader

{:ok, pdf} = File.read("report.pdf")
{:ok, document} = Reader.read(pdf)
{:ok, catalog} = Reader.dictionary(document, document.trailer["Root"])
```

`document.pages` lists the pages. The catalog is the PDF's top-level
dictionary. Use `document.objects` to look up an object by
`{object_number, generation}` and get its parsed value or raw stream.

## Inspecting values

Dictionary keys are strings. In addition to ordinary Elixir values, you may see
these PDF values in tuples.

| Value | Meaning |
| --- | --- |
| `{:name, "Page"}` | A PDF name |
| `{:string, bytes}` or `{:hex, bytes}` | Raw string bytes in the PDF's encoding |
| `{:ref, {object, generation}}` | A reference to another PDF object |

`resolve/2` follows references. `dictionary/2` also checks that the result is a
dictionary. `fetch/3` returns the value as stored, including any reference.

```elixir
{:ok, pages_ref} = Reader.fetch(document, catalog, "Pages")
{:ok, page_tree} = Reader.dictionary(document, pages_ref)
```

Use `Reader.read_validated/1` to get the catalog, effective version, extension
declarations, and page dictionaries with inherited values in one call. For
width, height, and rotation, use `Info.page_sizes/1`. [Page geometry](pdf-information.md#page-count-and-geometry)

## Streams

A stream holds bytes such as page drawing instructions or an embedded file.
Use `Reader.decoded_stream(document, ref)` to decode them. It supports
`FlateDecode`, `ASCIIHexDecode`, `ASCII85Decode`, `RunLengthDecode`, and
`LZWDecode`, including their PDF abbreviations. It also supports TIFF predictor
2 and PNG predictors 10 through 15.

Unsupported filters return `:unsupported_pdf_feature`. Damaged streams return
an error. Decoding shares the calling operation's limits. [Resource limits](resource-limits.md#operation-allowance)

## Supported inputs

The reader opens the latest revision of a PDF. It supports classic
cross-reference tables, cross-reference streams, object streams, and hybrid
files. An unknown cross-reference entry hides any older entry for that object.
If the object is required, the reader reports it as missing.

Compatible edits can keep an extension declared in the file. Rebuilds that
cannot preserve its effect return `:unsupported_pdf_feature`. [PDF version support](pdf-validation.md#pdf-version-support)

## Document protection

### Open a protected PDF

Pass `password:` to `Reader.read/2`, `Reader.read_validated/2`, or the operation
you want to run. Omitting it tries the empty user password. A user password
allows the operations permitted by the file. An owner password grants full
password access. Reading objects with a user password requires extraction
permission. A failed login returns `:encrypted_pdf`.

```elixir
{:ok, text} = NativeElixirPdfUtilities.Text.extract(pdf, password: user_password)
```

The reader supports standard password encryption revisions 2 through 6,
including RC4, AES-128, and AES-256. For an AES-256 revision 5 file, use the
owner password and explicit replacement `encryption:` to rebuild it under
new protection. Editing it under its original policy returns a diagnostic.

### Write a protected PDF

```elixir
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

PDF 1.7 uses AES-128 (revision 4). PDF 2.0 uses AES-256 (revision 6). Use a
distinct, non-empty owner password. The user password defaults to empty.
Omit `permissions:` to allow all operations, or list `:print`, `:modify`,
`:extract`, `:annotate`, `:fill_forms`, and `:assemble` as needed. Set
`encrypt_metadata: false` to leave metadata readable without a password.

Single-source edits and rebuilds keep compatible protection. To replace it,
rebuild with the source owner password and `encryption:`. A protected merge
requires an owner password for each protected input and an output policy.

New AES output includes a top-level `/Encrypt /Length` for compatibility with
qpdf 12.4.2, an exception to the ISO 32000 Table 20 rule that limits the entry
to `/V 2` or `/V 3`. The library can open password-authenticated files with
ISO/TS 32004 integrity protection. Edits and rebuilds return a diagnostic.

### Edit a signed PDF

Allowed edits append to the original bytes. The signature still covers the
revision it signed. Signature permissions and field locks apply even with the
owner password.

| Input | What the library can do |
| --- | --- |
| Certified PDF | Fill supported fields at permission level 2 or 3. Edit supported annotations at level 3. Field locks still apply. |
| Approval-signed PDF with no certification or field locks | Edit metadata, outlines, or stamps. Merge, split, or select pages into an unsigned copy and keep usable signature artwork as a stamp. |

Rebuilds of certified or field-locked files return a diagnostic. Copying a
visible signature requires usable artwork and a reading order the library can
preserve. Upgrading a signed PDF to 2.0 returns a diagnostic. Use a signature
verifier to check cryptographic validity.
