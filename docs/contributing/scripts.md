# Contributor scripts

Run from the repository root. See [Contributing](../../CONTRIBUTING.md) for setup
and [testing](testing.md) for requirements. Paths below are relative to `scripts/`.

| Path | Purpose |
| --- | --- |
| `quality-matrix` | Supported-runtime checks, then latest-runtime performance |
| `test-quality-matrix` | Orchestration tests using simulated containers and Mix commands |
| `check-performance` | Benchmarks with CI's VM settings |
| `check-pdf-previews.exs` | Compare PNG previews against Poppler page by page |
| `performance-regression.exs` | Guarded workloads and fixed-baseline comparisons |
| `benchmarks/` | Focused rendering/image benchmarks |
| `fixtures/` | Browser sheets and PNG/PDF cases |
| `data/` | HTML entities, Unicode text tables and bidi, grapheme and line-break test vectors, CFF mappings and Brotli tables. The Unicode and Brotli source manifests pin the inputs. |
| Historical generators | The [quotation exporter](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/8c7ea9206657d1d887cc77c6633ab49ca0d4d075/scripts/data/quotation/generate.py) and [math token metrics exporter](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/8c7ea9206657d1d887cc77c6633ab49ca0d4d075/scripts/data/math-token-metrics/generate.py) are available at their pinned revision. |
| `examples/` | Documented HTML/PDF examples |

## Common commands

| Task | Command |
| --- | --- |
| Full matrix, serial runtime lanes | `./scripts/quality-matrix` |
| Optional concurrent runtime lanes | `QUALITY_MATRIX_JOBS=2 ./scripts/quality-matrix` |
| Validate/print runtime config without Docker | `./scripts/quality-matrix --matrix-json` |
| Performance | `mise exec -- ./scripts/check-performance` |
| Browser parity telemetry | `MIX_ENV=test mise exec -- mix run --no-start scripts/browser-parity-report.exs <evidence-directory>` |
| Browser sheet equivalence | `MIX_ENV=test mise exec -- mix run scripts/fixtures/check-browser-sheet-equivalence.exs` |
| Browser page equivalence | `MIX_ENV=test mise exec -- mix run scripts/fixtures/check-browser-page-equivalence.exs` |
| Browser sheets | `MIX_ENV=test mise exec -- mix run scripts/fixtures/build-browser-sheets.exs` |
| CFF font corpus and Type 2 reference vectors | `python scripts/fixtures/build-cff-fonts.py` with fontTools 4.66.1 |
| CFF standard character mappings | `python scripts/data/build-cff-mappings.py` with fontTools 4.66.1, then `mise exec -- mix format lib/html_to_pdf/font/cff_data.ex` |
| PDF password preparation tables (Unicode 3.2) | `python3 scripts/data/build-saslprep-tables.py` rebuilds the RFC 4013 character classes from Python’s standard library. Add `--check` to verify the checked-in ranges. |
| HTML/PDF examples and previews | `mise exec -- mix run scripts/examples/generate-html-to-pdf.exs`. Previews require Poppler's `pdftoppm`. |

Raise `QUALITY_MATRIX_JOBS` for additional runtimes only when resources allow.

## PDF preview fidelity

Run from the project root with Poppler's `pdftoppm` on the path, or set
`PDFTOPPM_BIN` to its location. Use trusted local PDFs. The script saves
unencrypted page images in a new directory under `.quality/pdf-previews/`.

```sh
MIX_ENV=test mise exec -- mix run scripts/check-pdf-previews.exs invoice.pdf report.pdf
```

To check every document fixture, pass the `tmp/browser_parity` directory
from a completed parity run. The command reads both the native and Chromium
PDFs for each fixture and generates fresh reference images. Missing PDFs
fail the check. This example uses the browser suite's 72 DPI. Omit `--dpi`
to check the preview default of 144 DPI.

```sh
MIX_ENV=test mise exec -- mix run scripts/check-pdf-previews.exs --dpi 72 --documents tmp/browser_parity
```

For each page, the script compares the decoded `Render.page/3` PNG with
Poppler's crop-box raster at the same resolution. Dimensions must match.
A pixel counts as changed if any RGB channel differs by more than 12 out
of 255. Fewer than 1% of pixels may change, and the mean absolute channel
difference divided by 255 must be at most 0.01. Each page must pass.
Rendering errors and mismatches both produce a nonzero exit code.

The number beside each input identifies its output directory. Compare
`page-1.png` with `page-1.ppm` there. When a pixel comparison fails,
`page-1-diff.ppm` marks changed pixels in red. Whole-page scores can miss
small details such as a printed amount. Check those regions separately
as in `test/html_to_pdf/browser_parity/pdf_preview_browser_parity_test.exs`.

## Variable-font and WOFF2 references

The two six-glyph “Authored Variable” faces in `test/fixtures/fonts/` are the
source artwork for `variable-fonts.json` and `variable-cff2-fonts.json`.
The original binaries are in commit `229a20f77a77f4bf8af51eb66fec703b080fba59`
at those same paths. Each manifest pins the corresponding source SHA-256.
To edit the artwork in TTX, preserve its bounding boxes and timestamps:

```sh
fonts=test/fixtures/fonts
out=tmp/font-references
mkdir -p "$out"
for face in selected-variable.ttf selected-variable-cff2.otf; do
  ttx -q -o "$out/$face.ttx" "$fonts/$face"
  ttx -q -b --no-recalc-timestamp -o "$out/$face" "$out/$face.ttx"
  cmp "$fonts/$face" "$out/$face"
done
```

Use fontTools 4.66.1 and Brotli 1.2.0. The following command regenerates both
instance manifests, the three WOFF2 encodings in `woff2-fonts.json`, and their
reference manifest. It samples four weight/width coordinates, reads serialized
TrueType points and metrics, and records CFF2 pen commands at the original
fractional blend coordinates.

```sh
python scripts/fixtures/build-font-references.py "$out/generated"
for file in "$out"/generated/*; do cmp "$file" "$fonts/${file##*/}" || exit 1; done
```

The transformed and literal WOFF2 files use the DejaVu Sans and Mono subsets
from `build-font-containers.py`. The CFF encoding uses the Sans derivative
from `build-cff-fonts.py`. Keep `selected-container-LICENSE.txt` with these
fixtures. The three “Authored WOFF2 Edges” inputs in `woff2-edge-fonts.json`
are separate originals from the same commit. That manifest pins their encoded
hashes, decoded table hashes and glyph geometry. The test corpus builds the
multi-face wrappers from the registered inputs at suite startup.
