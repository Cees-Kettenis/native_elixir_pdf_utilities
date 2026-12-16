# Testing

Run commands from the repository root. Omit `mise exec --` if Elixir and Erlang
are already on your PATH. [Setup](../../CONTRIBUTING.md)

## Focused checks

| Task | Command |
| --- | --- |
| One test suite | `./scripts/quality-matrix --check test test/html_to_pdf/tables/atomic_table_overflow_test.exs` |
| Compile, format and unused dependencies | `./scripts/quality-matrix --check format` |
| 100% coverage | `./scripts/quality-matrix --check coverage` |
| One browser parity suite | `./scripts/quality-matrix --check parity test/html_to_pdf/browser_parity/curved_border_browser_parity_test.exs` |
| All browser parity suites | `./scripts/quality-matrix --check parity` |
| Dialyzer | `MIX_ENV=test mise exec -- mix dialyzer` |
| Performance | `mise exec -- ./scripts/check-performance` |
| Development app routes | Run `mix deps.get && mix test --warnings-as-errors` from `dev/manual_web/`. |

The runner freezes the current source and uses CI images. Test, format and
coverage use the canonical runtime. Parity uses all supported runtimes.
Pass paths or Mix test arguments to `test` and `parity` to narrow the run.
Check logs under `.quality/checks/<check>/logs/<run>/`.

Independent checks can run together. Each has its own build and cache.
`QUALITY_MATRIX_JOBS=2` lets parity run two runtimes together when resources
allow. Finish other checks before running performance or the full matrix.

Run the full matrix before submitting changes to code, configuration, tests or
fixtures. Documentation-only edits, including `@doc` and `@spec`, are exempt.
Review the changed text and state the exemption in the handoff.

## Full quality matrix

```bash
./scripts/quality-matrix
```

Requires Docker, Git, `tar`, `jq`, Bash 4+ and a writable checkout and `.quality/`.
On macOS use Docker Desktop. On Windows use WSL2 with Docker Desktop integration.

| Elixir | CI image | Checks |
| --- | --- | --- |
| 1.19 | `sigdevelopers/native-elixir-pdf-ci:elixir-1.19` | Compile with warnings as errors, ordinary tests and Chromium parity |
| 1.20 (canonical) | `sigdevelopers/sigportal-ci:v2.8` | The same checks plus 100% coverage, formatting, unused dependencies, Dialyzer and performance. Coverage runs the ordinary suite. |

The runner and CI share [ci/runtime-matrix.json](https://github.com/Cees-Kettenis/native_elixir_pdf_utilities/blob/HEAD/ci/runtime-matrix.json).
Use `./scripts/quality-matrix --matrix-json` to inspect it. The latest supported
minor is canonical. When the 1.21 image is available, add it, retain three
supported minors and measure its performance baseline.

- The runner freezes tracked and unignored untracked files in
  `.quality/logs/<run>/source.tar`. Each runtime gets an isolated workspace,
  build and cache. The runner records immutable image IDs and pulls missing
  images. Use `docker pull <image>` to refresh one.
- Correctness lanes run serially by default. Performance starts after the
  correctness containers exit and runs in isolation. A failed stage skips the
  later stages for that runtime.
- For a stale lock, check the PID in `.quality/matrix.lock` and the
  `pdf-quality-<run>-*` containers. Remove the lock only after verifying the
  run has stopped.
- CI also runs development app route tests. Use `scripts/test-quality-matrix`
  to check runner behavior with simulated containers.

### Results and warnings

`results.tsv` lists each runtime, stage, result, warning count, log path and
duration. The run directory also has container logs, frozen inputs and image IDs.
The canonical performance lane writes `container-performance.log` and
`performance.json`.

| Result | Action |
| --- | --- |
| `PASS` | Check the warning count. |
| `FAIL` or `WARN` | Read the stage log, fix project issues and identify any third-party warnings. |
| `SKIP` | Fix the failed prerequisite. |
| `N/A` | Expected for canonical-only checks or tests run under coverage. |

A successful exit can still include warnings. Use the source path and build
context to identify their origin. Report commands, runtimes, results and
unresolved issues. Rerun affected checks after changes. For work covered by
the matrix, require a green full run on the final source.

The runner retains the current run and four previous runs in `.quality/logs/`.
Copy evidence you need before starting another run. Caches and records outside
those run directories have their own lifetimes.

## Publishing documentation

Use the latest supported runtime.

```bash
MIX_ENV=dev mise exec -- mix deps.compile
MIX_ENV=dev mise exec -- mix docs --warnings-as-errors
```

Resolve documentation errors before publishing. Routine matrix and CI checks
exclude documentation builds.

## Browser parity

Visible rendering changes require focused unit coverage and a Chromium fixture.
Pin the CSS requirement to a dated specification or draft commit and identify
draft or historical syntax. Verify Chromium renders the expected result. For
features it lacks, record an independent reference such as a WPT reference,
specification-derived geometry, font metrics or numerical vectors.

| Task | Command |
| --- | --- |
| Full host suite | `CHROMIUM_BIN=/usr/bin/chromium mise exec -- mix test.browser_parity` |
| One host suite | `mise exec -- mix test.browser_parity test/html_to_pdf/browser_parity/curved_border_browser_parity_test.exs` |
| One form fixture | `mise exec -- mix test --only reference_fixture:html_initial_number_controls.html --warnings-as-errors` |
| One tagged scenario | `mise exec -- mix test --only css_text_atomic_intrinsics --warnings-as-errors` |
| Diagnose CLI printing | `BROWSER_PARITY_BROWSER=cli mise exec -- mix test.browser_parity` |

The matrix runs one complete parity suite per runtime and clears
`MIX_TEST_PARTITION`. Use ordinary `mix test --only <feature>` for feature
selection because the parity alias already selects the `browser_parity` tag.
CI runs parity and ordinary checks in separate jobs and caches. Only the
ordinary checks job populates the canonical dependency PLT cache.

- Use Chromium and Poppler with matching fonts. The matrix includes
  DejaVu and Liberation. Preserve source, fonts, viewport, geometry, scale
  and existing thresholds for page bounds, text, ink and pixels.
- Capture in a fresh browser process and context with print media and author
  JavaScript disabled. Compare both rasters using the same Poppler settings.
  Reference input encoding, readiness checks, broken-resource fallback,
  wall-clock deadlines and capture diagnostics are part of the harness.
  Let comparison failures surface on the first run.
- Reuse approved shared references when input, transformed HTML, fonts,
  geometry, density, resource base and toolchain match. Each native variant
  still renders and verifies its original input. Keep root and pagination
  cases separate from text or table sheets.

### Pixel limits

The default is **less than 1% changed pixels per page**. A pixel counts when
any RGB channel differs by more than 12 out of 255. Keep the separate mean
color, page size, text and visible ink checks. Small regions use their own
pixel counts and can have explicit limits for glyphs, gradients and filters.
A region allowance never raises the page limit.

Ordinary pages have a 2% ceiling. Fitted fields and CSS compositing use 1.25%
because the PDF backends sample fractional glyph positions and filter edges
differently. Three SVG text fixtures use 2% for [glyph rasterization](https://www.w3.org/TR/SVG2/painting.html#TextRenderingProperty).
The README benchmark uses the original 71 templates at 72 DPI. All 85 pages
must pass the 1% limit.

Only these SVG comparisons can exceed the 2% page ceiling.

| Fixture | Limit | Independent check |
| --- | ---: | --- |
| `inline_svg_filter_offsets` | 10% | Chromium rescales local text in [feImage](https://www.w3.org/TR/filter-effects-1/#feImageElement) and clips filter inputs differently. Compare the group with a direct `use` copy. |
| `inline_svg_filter_text_inputs` | 3% | The same Chromium scaling affects both sharp and blurred text. Check the original glyph dimensions. |
| `fractional_pattern` at 2× | 4.5% | Standalone Resvg reproduces the stripe sampling difference. Check the 13 one-column edges and repeated PNG bytes. |
| `small_canvas_stroke` at 1× | 26% | Standalone Resvg drops the single red row on a four-row page. The 2× control must pass 1%. |

The separate `filter_input_region` test expects a mismatch with Chromium.
[Filter Effects §9.4](https://www.w3.org/TR/filter-effects-1/#FilterPrimitiveSubRegion)
clips the input before the offset. Keep this case out of passing page counts.

### Shared page and sheet fixtures

Keep original fixtures, page and region bounds, assertions and provenance.
Use `pages.json` and `sheets.json` for the grouping metadata. Grouped pages
fall back to independent captures when the toolchain or options differ.
Fixtures with conflicting IDs or document-dependent behavior keep independent
captures. Use page groups without frames.
`BROWSER_PARITY_PAGES=off` selects independent captures for comparison.

| Change | Check on every supported runtime |
| --- | --- |
| Grouped pages or page compiler | `MIX_ENV=test mise exec -- mix run scripts/fixtures/check-browser-page-equivalence.exs` |
| Shared sheets or samples | `MIX_ENV=test mise exec -- mix run scripts/fixtures/check-browser-sheet-equivalence.exs` |

Page checks compare raster bytes, page bounds, text and positioned text.
Sheet checks compare native and Chromium output independently. Extensions may
paint only previously white space and must preserve existing pixels, text
positions and public form fields. Set `BROWSER_SHEET_BASELINE` to reuse saved
baseline artifacts. Inspect the affected regions before recording updated
fixture hashes and provenance. [Fixture commands](scripts.md)

### Compositor references for static effects

Use `compositor_reference: :png` for the marked viewports whose Chromium
screen and print results differ. The harness verifies geometry and styles,
captures the print-media viewports, then prints their PNG replacements.
The native input stays intact. Vector regions keep their 1% thresholds.
Raster regions use SVG tolerances and independent geometry or channel checks.

### Persistent Chromium references

The matrix stores references in `.quality/browser-reference-cache/elixir-<minor>/`
with a 64 MiB cap per runtime. It evicts least recently used entries. Use
`BROWSER_PARITY_CACHE=off` for fresh captures, or an ignored absolute directory
for a separate cache.

Reuse requires an immutable `BROWSER_PARITY_TOOLCHAIN` ID and matching captured
inputs, resources, fonts, geometry and tool versions. Only registered static
HTML fixtures with eligible local dependencies can reuse references. Network
resources, incompatible toolchains or damaged entries trigger fresh captures.
`reference_cache: false` disables persistence for a comparison. Every native
render and assertion still runs. Use separate caches for independent runs.

The matrix and CI put Chromium profiles in a 128 MiB `/browser-profiles` tmpfs.
Host probes use the system temporary directory or `CHROMIUM_PROFILE_ROOT`.
Captures wait for Chromium to exit before removing its profile.

### Parity evidence and release checks

Telemetry lives in `.quality/browser-parity/<run>/` or the matrix runtime's
`parity-events/` directory. Set `BROWSER_PARITY_TELEMETRY` to an evidence
directory or `off`. Summarize the evidence with
`MIX_ENV=test mise exec -- mix run --no-start scripts/browser-parity-report.exs <directory>`.
Report elapsed time separately from overlapping phase times. Justify added
browser launches, raster work and unexpected reference fallbacks.

All nine SVG discrepancy cases compare against Chromium. The fractional-pattern
case also checks repeated PNG bytes. Before publishing, run every repeat on
both supported runtimes.

```bash
SVG_DISCREPANCY_REPEATS=all ./scripts/quality-matrix --check parity test/html_to_pdf/browser_parity/svg_converter_discrepancy_browser_parity_test.exs
```

Release CI runs every repeat. Push and PR CI use representative repeats only
when the base archive matches the toolchain and source inputs. Record parity
elapsed time and cache telemetry for each runtime. The target is 300 seconds
per runtime with one active Chromium capture. Capture both cold and warm
runs when changing the cache format.

## Performance measurements

Use `scripts/check-performance` with 4 normal, 4 dirty CPU and 10 dirty IO
schedulers. Keep workloads at or below the recorded v1.0.0 reduction baselines,
the one-second workload ceiling and the output-size guard.

```bash
PERFORMANCE_REPORT=.quality/performance/candidate.json mise exec -- ./scripts/check-performance
```

To compare against the original capture, also set
`PERFORMANCE_BASELINE_REPORT=.quality/performance/baselines/reports.json`.
A bundle selects `elixir-<minor>` by default. Use `PERFORMANCE_BASELINE_KEY`
to choose another entry.

- Measure on the same idle host with matching runtime, scheduler settings,
  workloads, fixture and font hashes and dependency lock. Retain complete
  reports, including failures. Compare whole workload sets on retries.
- Keep workload IDs, logical input keys, hashes and guard membership.
  `input_sources` records paths. Moving an input keeps its existing baseline.
  Change baselines only for intentional workload changes or measured,
  explained tradeoffs.
- Compare elapsed time against the original baseline across the whole change.
  Investigate reproducible slowdowns or obtain an explicit exception. Measure
  memory separately and use OS profiling for native allocations.

## Test organization

| Directory under `test/` | Coverage |
| --- | --- |
| `api/`, `core/`, `pdf/`, `validators/`, `project/` | Public operations, diagnostics and limits, PDF internals, validation and project structure |
| `html_to_pdf/{parsing,css,layout,tables,ruby}/` | DOM, style, layout and pagination |
| `html_to_pdf/{forms,images,fonts,composition,embedded,mathml,svg}/` | Feature behavior |
| `html_to_pdf/{resources,writing,integration,browser_parity}/` | Resources, PDF painting, cross-feature behavior and Chromium parity |
| `support/` | Shared builders, paths, geometry and browser helpers |

Assert the `{:error, {reason, diagnostic}}` shape and actionable fields for
new or changed public failures. [Diagnostic contract](architecture.md#public-failures)

Use `async: true` for independent suites and `async: false` for tests that change
application limits or process-wide state, or inspect shared inventories.
Synchronize worker lifecycle assertions with messages. Use an injected clock
for deadline assertions to avoid dependence on browser startup time.

## Naming

Name suites `<feature>_<scenario>_test.exs` and modules
`FeatureScenarioTest`. Use the same feature and scenario names for fixtures,
tags and artifacts. Write test descriptions around observable behavior.
Keep batch labels in local work records.

## Shared paths and fixtures

Use `TestSupport.Paths` for stable fixture lookup.

```elixir
alias NativeElixirPdfUtilities.TestSupport.Paths

html = File.read!(Paths.fixture("html_to_pdf/browser_parity/atomic_table_overflow.html"))
font = Paths.project("priv/fonts/dejavu/DejaVuSans.ttf")
```

| Location under `test/fixtures/` | Contents |
| --- | --- |
| `html_to_pdf/browser_parity/` | Registered HTML comparisons, feature sheets and reference inputs. Preserve the shared `assets/` base. |
| `html_to_pdf/documents/` | Invoices, orders, labels and reports |
| `images/jpeg/` | JPEG encoding fixtures |
| `pdf_page_content/` | Independent CJK, scan, colour and widget fixtures |

Use unique feature/scenario directories in `tmp/` for temporary outputs and
`.quality/` for evidence. Keep original fixture bytes, generators and license
notices. Browser sibling files use the authored resource base and are removed
after capture.

`test/support/font_corpus.ex` derives variants from registered font inputs in
`tmp/font-corpus/`. Unicode data and the 766 grapheme conformance cases use
Unicode 17.0.0. `scripts/data/unicode-text-source.json` pins the local inputs.
