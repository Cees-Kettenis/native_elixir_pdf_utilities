# PDF previews

Use `Render` to display an existing PDF in an application, save thumbnails,
or read the pixels of a selected region. Page numbers start at one.

## Save a page as PNG

```elixir
alias NativeElixirPdfUtilities.Render

with {:ok, png} <- Render.page_file("invoice.pdf", 1) do
  File.write("invoice.png", png)
end
```

For PDF bytes, call `Render.page(pdf, 1)`. The default is a white background
at 144 DPI. At that resolution, a 612 by 792 point page produces a 1224 by
1584 pixel image. The renderer respects page rotation, crop offsets and
`UserUnit`. It rounds fractional output dimensions up to whole pixels.

Choose one sizing option per call. A pixel width or height preserves the
aspect ratio. A thumbnail defaults to a width of 200 pixels.

```elixir
{:ok, thumbnail} = Render.thumbnail(pdf, 1, width: 160)
{:ok, preview} = Render.page(pdf, 2, height: 960, background: "#f4f4f4")
{:ok, scan} = Render.page(pdf, 3, dpi: 300)
```

## Render every page as a separate PNG

`Render.pages(pdf)` reads the PDF once and returns a list of PNG binaries in
page order. Only the file writes need a loop.

```elixir
with {:ok, pdf} <- File.read("report.pdf"),
     {:ok, images} <- Render.pages(pdf) do
  images
  |> Enum.with_index(1)
  |> Enum.each(fn {png, page} -> File.write!("page-#{page}.png", png) end)
end
```

The call returns the full list in memory. For large documents, use
`pages:` to render smaller selections.

## Preview a region

Use `[left, top, right, bottom]` in points measured from the top left of
the rotated crop box, the same convention as [comparison reports](pdf-comparison.md).
The rectangle must fit the page. This example renders a 300 by 60 point
area at 144 DPI to a 600 by 120 pixel PNG.

```elixir
{:ok, total} = Render.page(pdf, 1, region: [250, 350, 550, 410])
```

The renderer allocates a canvas for the requested region. It still interprets
the page's drawing instructions, including artwork outside the rectangle.

## Select pages or make a contact sheet

```elixir
{:ok, [cover, last]} = Render.pages(pdf, pages: [1, 5], width: 320)
{:ok, sheet} = Render.contact_sheet(pdf, pages: [5, 1..4], columns: 3, width: 960)
```

Both calls default to all pages. Selections preserve the requested order.
Use positive page numbers or ascending unit-step ranges. Repeated, empty
and out-of-bounds selections return errors.

A contact sheet is a single image. Its default width is 1200 pixels with
up to four columns. The width includes eight-pixel gutters. Pages scale to
a common width and center vertically in each row. Use `width` and `columns`
to size the sheet. Sheets always include the full visible area of each page.

## Read pixels

```elixir
{:ok, %{width: width, height: height, data: pixels}} =
  Render.page(pdf, 1, format: :rgba, background: :transparent)

true = byte_size(pixels) == width * height * 4
```

Each pixel has four bytes in red, green, blue, alpha order, with straight
alpha. Rows run left to right starting at the top, with no padding.
A transparent background leaves painted white objects white.

## Appearance and limits

Visible form widgets and annotations use their saved normal appearance.
If a widget has no saved appearance, the renderer can draw a borderless
single-line text field, a comb field (one character per cell) or a combo
box label. This requires a fixed font size, a simple font in the form's
default resources and printable ASCII text that the font can represent.
Other missing appearances can return an error. Pass `annotations: false` to
omit **all** annotations, including form values. Content already flattened
into the page remains visible.

| Content | Preview support |
| --- | --- |
| Text | Embedded TrueType and CID-keyed CFF outlines. Symbolic TrueType subsets without a PDF encoding can use a single Macintosh format 0 byte map. Simple fonts without an embedded program use bundled DejaVu substitutes. Text clipping, Type 3 fonts, embedded Type 1 and missing CID font programs are unsupported. |
| Artwork | Filled and stroked paths, clipping, transforms, nested forms, opacity, supported blend modes and isolated transparency groups. Axial and focal radial gradients support linear and stitched ramps. |
| Images | Sampled grayscale, RGB, CMYK and indexed images, supported masks, grayscale and RGB JPEG, CCITT Group 4, and single full-page JBIG2 MMR generic regions. JPEG 2000, four-channel JPEG, Group 3 and general JBIG2 streams are unsupported. |
| Colour | Device colours with approximate CMYK conversion. Supported ICC grayscale and RGB images use their component values without profile conversion. |

For close comparisons, render the same PDF at the same DPI and crop box
in both viewers. Compare the PNG at its original size. Scaling it in a
browser introduces an extra filtering step. Text smoothing, image sampling
and substituted fonts can still differ across viewers. Check fine details
such as totals, barcodes and form values separately.

Pattern fills, optional-content visibility and unsupported graphics states
can return `:unsupported_pdf_feature`. A failure
in a selection returns a [diagnostic](diagnostics.md) for the operation.

Pass `password:` for [protected documents](pdf-reader.md#open-a-protected-pdf).
Exporting images requires extraction permission. **The output is unencrypted.**

The operation shares [resource limits](resource-limits.md) across selected pages,
including output bytes, image decoding, raster pixels and drawing work. For
large documents, select fewer pages or reduce the target dimensions. The
renderer works in memory and requires no browser or PDF viewer.

When the installed ElixirResvg build supports canvas drawing, the renderer
can paint an unclipped page of glyph masks and solid, axis-aligned
rectangles directly into the output canvas. It uses the same glyph coverage
and positioning as the SVG route. Pages that need other artwork, clipping
or blending use SVG for the entire page to preserve paint order. Older
builds use SVG automatically. Both routes support PNG and RGBA output.
