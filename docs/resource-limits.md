# Resource limits

If an operation returns `:resource_limit_exceeded`, check the setting named
in the [diagnostic](diagnostics.md). The tables below show what each setting
controls and its default.

## Configuration

Set only the limits you want to change in `config/config.exs` or
`config/runtime.exs`, then restart the application.

```elixir
config :native_elixir_pdf_utilities, limits: [max_input_bytes: 75_000_000]
```

Limits apply application-wide. Values must be positive integers. Unknown keys
warn and are ignored. Duplicate or invalid recognized settings prevent startup.
The maximum timeout and memory-check interval is 4,294,967,295 ms.

## Operation allowance

| Setting | Default | Controls |
| --- | ---: | --- |
| `max_operation_timeout_ms` | 300,000 | Deadline for the whole operation, including nested work and form-pattern checks |
| `max_operation_memory_bytes` | 1,073,741,824 | Observed BEAM worker memory, referenced binaries and estimated working buffers |
| `operation_memory_check_interval_ms` | 25 | Milliseconds between memory checks |

High-level operations run in disposable workers. Nested work shares one
deadline and memory allowance. Form-value helpers use the same cap, checked
per helper. A direct `HtmlToPdf.PdfWriter.render/2` call writes noninteractive
pages in the caller with byte and work limits. Interactive readback starts a
worker with the shared budget.

`HtmlToPdf.render_file/3` stages output within the allowance and installs it by
rename. A timeout before installation leaves the previous file intact. The
output directory must allow file creation and rename, even when the destination
already exists. A failed installation reports the path and filesystem reason.

| Failure or limit | What to expect |
| --- | --- |
| Observed memory or deadline exceeded | `:resource_limit_exceeded` |
| Unexpected worker exit, including a GC heap kill | `:operation_worker_failed` |
| Short-lived or native allocations | Memory sampling can miss peaks and excludes native allocations, persistent caches and helper processes. Native calls can finish after a timeout. |

ElixirResvg runs canvas drawing, SVG conversion, bounds queries and font database setup on
BEAM dirty CPU schedulers. Limit concurrent conversions to avoid queuing
other CPU-intensive native work. For hard CPU, memory or cancellation limits,
run the renderer in a separate OS process with OS-level limits.

Resolvers and font-cache loaders run in the operation worker. Cancelling a
worker stops its font-cache loader without blocking unrelated misses.
[Resolver process context](html-to-pdf-compatibility.md#resolver-process-context)

## Shared processing budgets

| Setting | Default | Controls |
| --- | ---: | --- |
| `max_input_bytes` | 50,000,000 | Source bytes, including PDFs, stylesheets, fonts, images and attachments |
| `max_output_bytes` | 50,000,000 | Generated PDF, split results, text and converted image bytes |
| `max_decoded_bytes` | 100,000,000 | Decoded streams, images, fonts, maps, CSS substitutions and metadata |
| `max_entries` | 1,000,000 | Values, tokens, nodes, glyphs, fields, layout entries and temporary cache entries |
| `max_depth` | 1,000 | Document, CSS, font, reference, drawing and PDF revision depth |
| `max_work` | 1,000,000,000 | Counted processing steps, including scans, lookups, substitutions, reference visits and layout searches |
| `max_pages` | 10,000 | Input, generated and assembled pages |
| `max_numeric_magnitude` | 4,294,967,295 | Absolute numeric operands and derived coordinates |
| `max_numeric_token_bytes` | 1,024 | Bytes per numeric token, including digits in CMap counts and character IDs |
| `max_decompression_ratio` | 100 | Decoded-to-encoded PDF stream ratio |
| `max_cache_bytes` | 100,000,000 | Bytes retained by persistent font, discovery and measurement caches |
| `max_cache_entries` | 64 | Entries retained per persistent cache |

- **Per operation.** Nested stages share the budget. Each ceiling applies to
  individual collections and the running total. Repeated work can count on a
  cache hit. Cache-retention limits evict entries. Temporary measurements use
  the operation's entry allowance.
- **Byte counts.** Compressed data can fit the input limit and exceed the
  decoded limit. Intermediate decoded output counts too. Generated PDFs must
  also fit the input limit. Split output counts across all results.
- **PDF revisions and XMP.** Each revision counts toward `max_depth`. A hybrid
  table and its supplemental stream count as one. An unchanged PDF adds no
  revision. XMP events count toward `max_entries`, nesting toward `max_depth`,
  and packet bytes and attributes toward `max_work`.
- **CSS and initial form URLs.** `HtmlToPdf.CssParser.parse_detailed/1` charges
  the stylesheet and each declaration block to `max_input_bytes`.
  `p{color:red}` uses 21 bytes (12 for the source and 9 for the declaration).
  URL validation charges source bytes and Punycode traversal to `max_work`.

A read after an edit can need more entries or work because it reads the new
revision too. These counts are processing guards. The deadline, memory cap
and fixed format limits also apply, including the 65,535 PDF CID maximum,
16-bit glyph IDs and HTML table span maxima.

## Raster resources and precision

| Setting | Default | Controls |
| --- | ---: | --- |
| `max_raster_dimension` | 8,192 | Raster width or height |
| `max_raster_pixels` | 134,217,728 | Pixels and estimated intermediate surfaces |
| `max_raster_work` | 250,000,000,000 | Estimated pixel-neighborhood visits for SVG filters and canvas work for PDF previews |
| `svg_raster_scale` | 2 | Raster samples per CSS output unit |
| `clip_curve_precision` | 1,024 | Reciprocal of the maximum curve-to-chord deviation in PDF points |
| `font_color_sweep_segments` | 2,048 | Segments used to approximate color glyph sweep gradients |

Raster checks include estimated working buffers. A 16-bit RGBA image needs
eight decoded bytes per pixel before additional PNG buffers. Each SVG use
charges for parsing, geometry and drawing surfaces. A cached raster skips
repeated conversion. Direct RGB output reserves four decoded bytes per
pixel even when the image is opaque. The SVG renderer accepts at most 32,768 pixels
per axis and a parser depth of 1,024, even if you raise the shared limits.

[PDF previews](pdf-rendering.md) share raster pixels and output bytes across a
selection. Nested clips and Form XObjects also check the estimated peak
number of live canvas pixels and working bytes. A contact sheet uses one
output canvas. Embedded scans still need decoding at their source dimensions.
Resampled images and small glyph masks also count toward the raster and
decoded byte budgets.

SVG transforms, filters and embedded content count in the estimates.
Patterns, markers, masks and filter images can produce intermediate regions
that the renderer cannot bound. These return `:resource_limit_exceeded`
regardless of the configured ceiling.

## Migrating feature-specific settings

Replace retired keys such as `max_pdf_input_bytes` with their shared
equivalents, such as `max_input_bytes`. Retired keys warn at startup.
Use `max_work` for processing steps, `max_entries` for collection sizes,
`max_depth` for nesting and `max_cache_bytes` for retained data.

`Limits.defaults()` lists built-in values. `Limits.effective()` includes your
overrides. `Limits.fetch(name)` returns `{:ok, value}` or
`{:error, {:setting_not_found, diagnostic}}`.
