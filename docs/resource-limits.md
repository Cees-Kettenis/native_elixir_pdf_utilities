# Resource limits

Use these settings to limit the size of a document and the work the library can
do in one operation. When an operation exceeds a limit, it usually returns a
[diagnostic](diagnostics.md) with reason `:resource_limit_exceeded`.

## Configuration

Override only the settings you need in `config/config.exs` or
`config/runtime.exs`, then restart the application:

```elixir
config :native_elixir_pdf_utilities,
  limits: [
    max_input_bytes: 75_000_000,
    max_operation_timeout_ms: 300_000,
    max_operation_memory_bytes: 1_073_741_824
  ]
```

Settings apply across the application and cannot be overridden per call.
Unknown settings produce a warning and are ignored. Recognized settings still
apply; the remaining settings keep their defaults. Repeated recognized settings
or invalid recognized values prevent startup. Values must be positive integers.
Timeouts and the memory-check interval cannot exceed 4,294,967,295
milliseconds, the BEAM runtime's fixed maximum.

## Operation allowance

| Setting | Default | Resource |
| --- | ---: | --- |
| `max_operation_timeout_ms` | 300,000 | Deadline for the complete operation, including nested work and form-pattern evaluation |
| `max_operation_memory_bytes` | 1,073,741,824 | Observed BEAM worker memory and referenced binaries; also the ceiling for estimated working buffers |
| `operation_memory_check_interval_ms` | 25 | Interval between worker-memory checks |

High-level document operations such as `HtmlToPdf.render/2` run in disposable
workers. If you call `HtmlToPdf.PdfWriter.render/2` directly with noninteractive
pages, serialization runs in the calling process. Its byte and work limits
still apply. Interactive PDF readback starts a worker with the shared budget.
Nested calls within a high-level operation share the
operation's deadline and memory allowance. Starting another loop or processing
another format does not create a new allowance. Applications control concurrent
operations. Form-value helpers check their own observed working set against the
same memory setting. Sequential helper peaks are not added after their workers
have exited.

`HtmlToPdf.render_file/3` stages the PDF within the operation allowance.
After a successful top-level operation, a filesystem rename installs the file.
A timeout before installation leaves the previous destination intact.
The output directory must permit creating and renaming files even when the
destination already exists. If you previously granted access only to a
preallocated PDF, use a writable output directory or grant those permissions
on its parent. A denied installation returns a write diagnostic with the
output path and filesystem reason.

Observed excess returns `:resource_limit_exceeded`. Unexpected worker exits,
including GC heap kills, return `:operation_worker_failed`. Sampling can miss
peaks and excludes native allocations, persistent caches and helper processes.
Native work may continue after the operation times out. A hard memory limit or
termination deadline for native work requires an external process boundary.

On x86-64 GNU/Linux, the Resvg 0.6.0 binary runs SVG rasterization, bounds
queries and font database initialization on ordinary BEAM schedulers. Each call
occupies one scheduler until it returns. Concurrent conversions can delay
unrelated requests and timeout handling in the same VM. Limit simultaneous
conversions. If a service must stay responsive while rendering untrusted SVGs,
run the renderer in its own BEAM instance and enforce CPU and memory limits
on that OS process. Its supervisor can terminate the renderer at the deadline.

Resolvers execute in the requesting worker. See
[resolver process context](html-to-pdf-compatibility.md#resolver-process-context)
for caller-local data and messaging behavior. Font-cache misses execute in that
worker too; cancelling it stops its loader without blocking unrelated misses.

## Shared processing budgets

| Setting | Default | Resource |
| --- | ---: | --- |
| `max_input_bytes` | 50,000,000 | Source bytes admitted across processing stages, including documents, stylesheets, fonts, images and attachments |
| `max_output_bytes` | 50,000,000 | Generated PDF, split output, extracted/generated text and converted image bytes |
| `max_decoded_bytes` | 100,000,000 | Decoded streams, images, fonts, expanded maps, CSS substitutions and extracted metadata |
| `max_entries` | 1,000,000 | Parsed values, tokens, nodes, glyphs, fields, collections, intermediate layout entries and temporary cache entries |
| `max_depth` | 1,000 | Recursive document, CSS, font, PDF, reference, embedded-content and drawing nesting |
| `max_work` | 1,000,000,000 | Scanned bytes, repeated parsing, lookups, substitutions, reference visits, layout searches and other explicitly counted processing steps |
| `max_pages` | 10,000 | Input, generated and assembled document pages |
| `max_numeric_magnitude` | 4,294,967,295 | Absolute numeric operands and derived coordinates |
| `max_numeric_token_bytes` | 1,024 | Bytes per numeric token before integer or floating-point conversion, including leading zeroes in decimal CMap section counts and character IDs |
| `max_decompression_ratio` | 100 | Decoded-to-encoded PDF stream ratio |
| `max_cache_bytes` | 100,000,000 | Retained font, discovery and layout measurement cache data |
| `max_cache_entries` | 64 | Entries retained in a persistent cache between operations |

A shared ceiling bounds both individual collections and cumulative resource
accounting. Nested rendering, font preparation and PDF parsing reserve from the
same active budget. Repeated work counts even when a result is cached. Standalone
preparation starts a budget when no enclosing one exists. Cache-retention checks
apply to the cache's lifetime; exceeding them evicts entries rather than failing
an otherwise valid document.

When a metadata read or PDF assembly parses XMP, XML events count toward
`max_entries`, element nesting uses `max_depth`, and the packet bytes and
element attributes count toward `max_work`.

Initial URL form values charge their source bytes to `max_work`. When validating
an internationalized host requires Punycode decoding, the same budget also
covers the characters traversed to insert each decoded character.

Persistent caches need a separate retained-entry ceiling because their metadata
outlives operation workers, including negative discovery results with tiny byte
payloads. All persistent cache types reuse the same setting. Temporary layout
measurements use the operation's shared entry allowance instead.

PDF cross-reference history counts the original revision and each incremental update
against `max_depth`. A hybrid table and its supplemental stream form one revision.
An operation that returns the original PDF without an update consumes no new revision.

Input, output and decoded bytes describe different resources. A compressed
source can fit the input allowance while exceeding its decoded allowance.
Intermediate filter output counts too. Generated PDFs must also fit the input
ceiling. Splitting checks cumulative output before retaining another result.

When `HtmlToPdf.CssParser.parse_detailed/1` parses a stylesheet, the whole
stylesheet counts toward `max_input_bytes`. Each style rule's declaration block
counts again when parsed. For example, `p{color:red}` uses 12 bytes for the
stylesheet and 9 for `color:red`. A limit of 21 admits it. A limit of 20
returns `:resource_limit_exceeded`. A separate top-level call starts with a
fresh allowance.

Entry and work allowances apply separately to each operation. For example,
a metadata update reads the original PDF and appends a revision. A later read
parses the revised file, which can require a larger allowance even when the
write succeeded. For workflows with tight limits, check the write and read
against representative documents.

Counts and work estimates are deterministic guards, not measurements of CPU time
or exact heap usage. A larger byte budget does not remove the entry, depth, work,
deadline or memory checks. Failure diagnostics identify the active setting and
include the operation, format or source when that information is available.

Format bounds remain fixed independently of configuration. For example, PDF CIDs
cannot exceed 65,535, glyph IDs remain unsigned 16-bit values, and HTML table
spans retain their specified maxima. Raising `max_entries` does not change those
bounds.

## Raster resources and precision

| Setting | Default | Resource |
| --- | ---: | --- |
| `max_raster_dimension` | 8,192 | Raster width or height |
| `max_raster_pixels` | 134,217,728 | Raster pixels and estimated intermediate surfaces across rendering |
| `max_raster_work` | 250,000,000,000 | Estimated native pixel-neighborhood visits for SVG filters |
| `svg_raster_scale` | 2 | Raster samples per CSS output unit |
| `clip_curve_precision` | 1,024 | Reciprocal of maximum clipping curve-to-chord deviation in PDF points |
| `font_color_sweep_segments` | 2,048 | Sweep-gradient approximation segments for color glyphs |

Raster work has a separate setting because native pixel-neighborhood estimates
use different units from parser and layout steps. Raster dimensions, pixels and
estimated working buffers are checked before conversion where their sizes can
be determined. PNG estimates include scanlines, reconstruction, output and row
buffers. A 16-bit RGBA sample needs eight decoded bytes per pixel.

Each use of an embedded SVG counts its native parsing, geometry and drawing
surfaces. Reusing a cached PNG skips those conversion charges. A pattern that
draws another SVG needs a tile size the converter can bound in device pixels.

SVG estimates include transforms, reused filters and embedded content. Some
combinations involving patterns, markers, masks, filter images or indeterminate
intermediate regions cannot be bounded and return `:resource_limit_exceeded`.
Increasing a setting cannot make an indeterminate estimate safe. Accepted SVGs
still run synchronously in the native converter, and these checks do not cap all
native allocations or rendering work.

## Migrating feature-specific settings

When upgrading from v1.1.0, replace retired keys in your configuration. The
application warns about each retired key and starts without applying its value.
For example, replace `max_pdf_input_bytes` with `max_input_bytes`. The new
setting applies to other inputs too.

Use `max_work` for processing steps, `max_entries` for collection sizes,
`max_depth` for nesting and `max_cache_bytes` for cached data. The tables above
list the current defaults, which can differ from the old ones.

`Limits.defaults()` lists active keys and their defaults. `Limits.effective()`
includes your overrides. To look up a key that might have been retired, use
`Limits.fetch(name)`. It returns `{:ok, value}` or
`{:error, {:setting_not_found, diagnostic}}`.
