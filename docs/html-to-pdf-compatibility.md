# HTML and CSS support

Render the supported static HTML and CSS subset to PDF for reports, invoices,
labels and forms.
[Working examples](html-to-pdf-examples.md)

| To check | See |
| --- | --- |
| Elements and styles | [HTML elements](#html-element-index), [CSS features](#css-support), [CSS properties](#css-property-index) |
| Page sizes, breaks and headers | [Page setup](#page-size-and-margins), [pagination](#pagination), [tables](#table-page-breaks) |
| Images and fonts | [Images](#images-and-backgrounds), [asset loading](#assets-and-local-files), [fonts](#fonts-and-text) |
| Editable or tagged output | [Forms](#forms), [PDF options](#pdf-output-options) |

## HTML support

| Content | Support |
| --- | --- |
| Text and lists | Headings, paragraphs, inline formatting, quotes, preformatted text and nested lists |
| Tables | Captions, row and column groups, spanning cells and repeating headers |
| Images and links | PNG, JPEG, SVG, responsive `<picture>`, `srcset` and `sizes`, URI and fragment links, static image maps |
| Forms | Editable fields and static controls |
| Embedded documents | Authorized local HTML, text and images, plus iframe `srcdoc` |
| Equations | [MathML](#mathml-in-html) |

Use UTF-8 and close nonvoid elements. Set `html_recovery: true` to allow
supported omitted closing tags and trailing slashes. Supply CSS in
`<style>` blocks, `style` attributes or `:stylesheets`.

### HTML element index

These elements are recognized in the static HTML renderer. Placement,
attributes and fallback content still follow the rules for each element.

| Use | Elements |
| --- | --- |
| Document and sections | `<html>`, `<head>`, `<body>`, `<title>`, `<meta>`, `<base>`, `<style>`, `<main>`, `<article>`, `<aside>`, `<nav>`, `<section>`, `<search>`, `<header>`, `<footer>`, `<address>`, `<hgroup>`, `<h1>`, `<h2>`, `<h3>`, `<h4>`, `<h5>`, `<h6>`, `<div>` |
| Text and figures | `<p>`, `<span>`, `<pre>`, `<blockquote>`, `<q>`, `<figure>`, `<figcaption>`, `<hr>`, `<br>`, `<wbr>`, `<b>`, `<strong>`, `<i>`, `<em>`, `<u>`, `<s>`, `<mark>`, `<small>`, `<sub>`, `<sup>`, `<ins>`, `<del>`, `<abbr>`, `<cite>`, `<code>`, `<data>`, `<dfn>`, `<kbd>`, `<samp>`, `<time>`, `<var>`, `<bdi>`, `<bdo>`, `<ruby>`, `<rb>`, `<rt>`, `<rp>`, `<rtc>` |
| Lists | `<ul>`, `<ol>`, `<li>`, `<menu>`, `<dir>`, `<dl>`, `<dt>`, `<dd>` |
| Tables | `<table>`, `<caption>`, `<colgroup>`, `<col>`, `<thead>`, `<tbody>`, `<tfoot>`, `<tr>`, `<th>`, `<td>` |
| Images and links | `<img>`, `<picture>`, `<source>`, `<a>`, `<map>`, `<area>` |
| Forms | `<form>`, `<input>`, `<textarea>`, `<select>`, `<option>`, `<optgroup>`, `<button>`, `<label>`, `<fieldset>`, `<legend>`, `<datalist>`, `<output>`, `<meter>`, `<progress>`, `<selectedcontent>` |
| Disclosure and composition | `<details>`, `<summary>`, `<dialog>`, `<template>`, `<slot>` |
| Embedded content and fallback | `<iframe>`, `<object>`, `<embed>`, `<frame>`, `<frameset>`, `<noframes>`, `<noembed>`, `<noscript>`, `<canvas>` |
| Legacy markup | `<acronym>`, `<basefont>`, `<bgsound>`, `<big>`, `<blink>`, `<center>`, `<font>`, `<keygen>`, `<listing>`, `<nobr>`, `<plaintext>`, `<strike>`, `<tt>`, `<xmp>` |
| Script markup | `<script>` |

Frames and embedded content have restricted static behavior. Elements such as
`<canvas>` can supply fallback content. `<script>` can hold data but does not
execute. Custom HTML element names can be styled as static containers.

For tagged output, `lang` sets the document language. `aria-hidden` can
exclude content from the tag tree while leaving it visible.
[Tagged HTML example](html-to-pdf-examples.md#tagged-html)

#### Input types

Recognized `type` values for `<input>` are `button`, `checkbox`, `color`, `date`, `datetime-local`, `email`, `file`, `hidden`, `image`, `month`, `number`, `password`, `radio`, `range`, `reset`, `search`, `submit`, `tel`, `text`, `time`, `url`, `week`.
See the [forms guide](pdf-forms.md#html-field-names-and-compatibility) for which
types produce editable fields.

### Visibility and composition

The renderer uses the document's initial state, including hidden content,
disclosures, dialogs, declarative shadow roots, slots and named templates.
Ordinary images in hidden content can be skipped. Visible inert content still
loads images, and template replacement still validates resources in the original
content.

`display: contents` removes a container's box and keeps its children. It
suppresses inputs, textareas, selects, iframes, images and HTML-hosted SVG.
Suppressed controls produce no PDF widget. Eager images still need a valid source.

### Forms

Text inputs, textareas, checkboxes, radios and supported selects become
editable fields. Use `forms: :static` to print their values as artwork.
Buttons print as artwork and hidden inputs produce no output. Sliders and
date/time pickers lack editable PDF controls. Editable controls in child
documents cannot repeat across pages or in headers and footers.
[PDF forms](pdf-forms.md)

## CSS support

| Area | Support |
| --- | --- |
| Selectors | Tags, classes, IDs, attributes, namespaces, combinators, `:is()`, `:where()`, `:not()`, `:has()`, position filters, language and direction, and initial control states |
| Layout | Block, inline, flex, grid, subgrid, multi-column, floats, logical sizing, and print positioning |
| Generated content | `::before`, `::after`, `::marker`, images, quotes, attributes, counters and visual counter styles |
| Printing | Print media queries, static `@supports`, named pages, margin boxes, footnotes and floats |
| Box painting | [Backgrounds](#images-and-backgrounds), [borders and colors](#colors-and-box-painting), [effects](#compositing-effects-and-static-transforms) |

Invalid selector lists and malformed declarations are skipped. An invalid value
for a supported property can stop the render. `::first-line` and unsupported
control parts can return `:not_implemented`. [Diagnostics](diagnostics.md)

### Selectors and at-rules by name

| Area | Supported syntax |
| --- | --- |
| Tree and position | `:root`, `:scope`, `:empty`, `:first-child`, `:last-child`, `:only-child`, `:first-of-type`, `:last-of-type`, `:only-of-type`, `:nth-child()`, `:nth-last-child()`, `:nth-of-type()`, `:nth-last-of-type()` |
| Selector functions | `:is()`, `:where()`, `:not()`, `:has()`, `:lang()`, `:dir()`, `:host`, `:host()`, `:host-context()`, `::slotted()`, `::part()` |
| Initial state | `:enabled`, `:disabled`, `:checked`, `:unchecked`, `:indeterminate`, `:required`, `:optional`, `:valid`, `:invalid`, `:in-range`, `:out-of-range`, `:read-only`, `:read-write`, `:default`, `:placeholder-shown`, `:open`, `:popover-open`, `:modal`, `:defined`, `:any-link`, `:link`, `:local-link` |
| Painted pseudo-elements | `::before`, `::after`, `::marker`, `::first-letter`, `::footnote-call`, `::footnote-marker`, `::placeholder`, `::-webkit-input-placeholder`, `::picker-icon`, `::checkmark`, `::file-selector-button`, `::color-swatch`, `::slider-fill`, `::slider-thumb`, `::slider-track`, `::fill`, `::thumb`, `::track` |
| Stylesheets | `@namespace`, `@media`, `@supports`, `@container`, `@layer`, `@scope`, `@property`, `@custom-media`, `@custom-selector`, `@function`, `@mixin`, `@apply`, `@contents`, `@private`, `@when`, `@else` |
| Fonts and print | `@font-face`, `@font-feature-values`, `@font-palette-values`, `@counter-style`, `@color-profile`, `@position-try`, `@page`, `@footnote` |
| Feature queries | `selector()`, `font-format()` and `font-tech()` |
| Page geometry queries | `width`, `height`, `inline-size`, `block-size`, `aspect-ratio`, `orientation`, `resolution` and range comparisons |
| Static media features | `color`, `color-index`, `monochrome`, `prefers-color-scheme`, `prefers-contrast`, `prefers-reduced-motion`, `prefers-reduced-transparency`, `prefers-reduced-data`, `forced-colors`, `inverted-colors`, `dynamic-range`, `color-gamut`, `update`, `overflow-block`, `overflow-inline`, `scripting` |

Pointer, focus and visited-link states use static print behavior.

### Cascade and custom properties

Supports inheritance, `!important`, cascade layers, nesting, `@scope`,
`@container`, CSS-wide keywords, `all`, `var()`, typed `@property` and
`currentColor`. Layers support `revert-layer`, and nested selectors support
`&`. Shadow styles support `:host()`, `:host-context()`,
`::slotted()` and explicit `::part()` exports. `@supports selector(...)`
checks one complex selector, including its nested selectors.
Use gradients directly in `background-image`. A gradient assigned to a
registered `<image>` custom property returns `:not_implemented`.

### Containment and container queries

Size, layout and paint containment apply in print. Size queries use the
laid-out content box, style queries use custom properties, and container
units fall back to the print viewport. `content-visibility: auto` shows child
content in print. `content-visibility: hidden` skips child paint.
Scroll-state queries have no initial print state.

### Static controls and viewport panels

`field-sizing: content` fits initial field values. Selected control parts and
embedded scrollbars support styling. Static `zoom` scales computed lengths.
Reading flows can set the PDF text order without moving the artwork.

### Advanced static layout

| Feature | Support |
| --- | --- |
| Anchors | `anchor()`, `anchor-size()`, `position-area`, scoped names and position fallbacks |
| Regions | Named flows across block regions of equal definite widths, with region breaks |
| Shapes | Float shapes and images, basic `shape-inside` with a definite height, and positioned exclusions |
| Line and block rhythm | `line-grid`, `line-snap`, `box-snap`, `line-height-step` and `block-step-size` |
| Grid lanes | `grid-lanes` and `inline-grid-lanes` pack items into rows or columns with spans and `fit-tolerance`. Both grid layouts support gap rules. |
| Flex and grid | Flex supports intrinsic and percentage bases, reverse wrapping and baseline alignment. Grid supports named lines and areas, `auto-fill`, `auto-fit`, dense placement and `subgrid`. |

### Declarative CSS values

Supports typed calculations, `min-content`, `max-content`, `fit-content` and
static `calc-size()`. Viewport units use the static print viewport or the
embedded document's own viewport.

| Feature | Support |
| --- | --- |
| Numeric functions | `calc()`, `min()`, `max()`, `clamp()`, `round()`, `mod()`, `rem()`, `abs()`, `sign()`, `hypot()`, `pow()`, `sqrt()`, `log()`, `exp()`, `sin()`, `cos()`, `tan()`, `asin()`, `acos()`, `atan()`, `atan2()` |
| Physical and font units | `pt`, `px`, `in`, `cm`, `mm`, `pc`, `q`, `em`, `rem`, `ex`, `rex`, `cap`, `rcap`, `ch`, `rch`, `ic`, `ric`, `lh`, `rlh` |
| Viewport units | `vw`, `vh`, `vi`, `vb`, `vmin`, `vmax` and their small (`svw`, `svh`, `svi`, `svb`, `svmin`, `svmax`), large (`lvw`, `lvh`, `lvi`, `lvb`, `lvmin`, `lvmax`) and dynamic (`dvw`, `dvh`, `dvi`, `dvb`, `dvmin`, `dvmax`) forms |
| Container units | `cqw`, `cqh`, `cqi`, `cqb`, `cqmin`, `cqmax` |
| Substitution | Typed `attr()` with fallbacks and selected `env()` values. Put resource URLs directly in declarations. |
| Reuse | `@custom-media`, `@custom-selector`, typed `@function`, `@mixin`, `@apply`, `@contents` and `@private` |
| Conditions and tree values | `@when`, `@else`, `if()`, `first-valid()`, `inherit()`, `sibling-index()` and `sibling-count()` |
| Static numeric and style values | `progress()`, `calc-mix()`, interpolation, easing, `random()`, `random-item()` and `cycle()`. Use `fixed <number>` for repeatable random values. |

### Positioning and transforms

Static, relative, absolute, fixed and sticky positioning work in print.
Fixed artwork repeats on each page. Native controls appear on their first
page only. Sticky uses the initial scroll position. Transforms change paint
without reflow. [Effects and form limits](#compositing-effects-and-static-transforms)

Clipping applies to artwork and interactive regions. `visibility: hidden`
reserves space and allows visible descendants. `force-hidden` hides the whole
subtree. Static line clamping supports
`max-lines`, `block-ellipsis` and `continue: discard` from the 21 March 2023
Overflow 4 draft.

## Render options

Pass options to `HtmlToPdf.render/2` or `HtmlToPdf.render_file/3`.

### HTML and layout options

| Option | Default or use |
| --- | --- |
| `:page_size`, `:margin` | A4, zero margin. See [page setup](#page-size-and-margins). |
| `:print_viewport` | Derived from the page. Override with positive `{width, height}` in CSS pixels. |
| `:html_recovery` | `false` |
| `:stylesheets` | List of `{:css, css}` or `{:file, path}` |
| `:page_furniture` | Header and footer templates. Disabled by default. |

### Image and font options

| Option | Default or use |
| --- | --- |
| `:base_url`, `:assets`, `:asset_resolver` | Optional [asset sources](#assets-and-local-files) |
| `:image_selection_density` | `1`, used for responsive images and `image-set()` |
| `:default_font`, `:fonts` | DejaVu Sans by default. Register fonts with `:family` and `:path` or `:data`. |
| `:system_font_discovery` | `true`. Set to `false` and supply fonts for reproducible output. |
| `:hyphenation_dictionaries` | Language patterns or exceptions supplied by the caller. [Example](html-to-pdf-examples.md#automatic-hyphenation-and-tabs) |
| `:unsupported_glyphs` | `:replace` or `:error` |

### PDF output options

| Option | Default or use |
| --- | --- |
| `:pdf_version` | `1` for PDF 1.7 by default. Set `2` for PDF 2.0. |
| `:encryption` | Optional password protection. [Encryption options](pdf-reader.md#write-a-protected-pdf) |
| `:compress_streams`, `:subset_fonts` | Both `true` |
| `:forms` | `:interactive` or `:static` |
| `:tagged`, `:lang` | Set `tagged: true` for reading order and semantics. `:lang` overrides root `<html lang>`. Supply a valid BCP 47 tag for a fragment or a document without a valid root language. Tagged content inside a composited CSS group returns `:unsupported_pdf_feature`. [Example](html-to-pdf-examples.md#tagged-html) |
| `:metadata` | Title, author and other document information. Defaults to the HTML title and supported meta tags. |
| `:outlines` | CSS bookmarks by default. Pass `false` to disable, `:headings` for visible headings, or a list for explicit bookmarks. |
| `:output_intent`, `:page_output_intents` | Optional ICC profiles for the document or, in PDF 2.0, for individual pages keyed by one-based page number. |

For an output intent, supply `:icc_profile`, `:subtype` and
`:output_condition_identifier`. Supported subtypes are `GTS_PDFX`,
`GTS_PDFA1` and `ISO_PDFE1`. Use an ICC v2 or v4 Gray, RGB or CMYK profile
with the tags its model and class require. LUT profiles need both transform
directions. Supply `:description` for a custom condition and optionally
`:registry_name` for a registered one. A page intent overrides the matching
document subtype on that page.

### Page size and margins

| Setting | Examples |
| --- | --- |
| Page size | `:a4`, `:letter`, `{:a4, :landscape}`, `"100mm 60mm"` |
| Numeric sizes | Inches when both values are at most 20. Points otherwise. |
| Margins | `36`, `"18mm 12mm"`, `%{top: 36, bottom: "12mm"}` |
| `@page` | Named pages, `:first`, `:left`, `:right`, `:blank`, `size`, `page-orientation`, `marks` and `bleed` |

Explicit size and margin options override CSS. Media queries use the requested
page size before `@page` applies. Set `:print_viewport` to override the query
size. A quarter turn swaps the finished page dimensions. Marks and bleed can
make the sheet larger than the trimmed page.

### Paged publishing

| Feature | Support |
| --- | --- |
| Page groups | Physical `:nth(An+B)` and named `:nth(An+B of name)` |
| Running content | All 16 margin boxes, `counter(page)`, `counter(pages)`, `string-set`, `position: running(name)` and draft `running: name` |
| Margin boxes | `@top-left-corner`, `@top-left`, `@top-center`, `@top-right`, `@top-right-corner`, `@bottom-left-corner`, `@bottom-left`, `@bottom-center`, `@bottom-right`, `@bottom-right-corner`, `@left-top`, `@left-middle`, `@left-bottom`, `@right-top`, `@right-middle`, `@right-bottom` |
| Cross-references | `target-counter()`, `target-text()` and `leader()`. Give each target a same-document ID. |
| Breaks | Page and column breaks, recto/verso pages, selected `box-decoration-break` and `margin-break` |
| Footnotes and floats | `float: footnote`, page and column floats, placement, deferral and continuation. Continuations use one page size and margin configuration. |
| Bookmarks | `bookmark-level`, `bookmark-label` and `bookmark-state` |

## Tables

Tables support automatic and fixed layout, nesting, separate or collapsed
borders, `rowspan` and `colspan`. `empty-cells` applies to separate borders.
`rowspan="0"` extends to the end of its
row group. PDF tags carry `scope="row"` and `scope="col"`. They omit
`headers` references and row or column group scopes.

Use an explicit width for compact tables. Wide cell contents can still push a
table past that width and clip at the page edge. Widen the page or narrow the
content if needed. Put `script` and `template` outside table cells and captions.

### Table page breaks

- Ordinary tables repeat `<thead>`. Oversized inline-block tables split
  without repeating headers.
- `break-inside: avoid` keeps a `<tbody>` together when it fits. Larger groups
  split between rows, and oversized rows split at whole-line or atomic boundaries.

[Paginated table example](html-to-pdf-examples.md#paginate-a-table-with-row-groups)

## Images and backgrounds

| Feature | Support |
| --- | --- |
| Formats | PNG, JPEG and SVG. SVG renders as pixels with inactive internal links. [Image restrictions](image-processing.md) |
| Image styling | `object-fit`, `object-position`, rectangular `object-view-box`, Exif orientation, `image-resolution: from-image` and `image-rendering` (`smooth`, `high-quality`, `crisp-edges`, `pixelated`) |
| CSS images | `linear-gradient()`, `radial-gradient()`, `conic-gradient()`, `repeating-linear-gradient()`, `repeating-radial-gradient()`, `repeating-conic-gradient()`, `image-set()`, `-webkit-image-set()`, static `image()`, `cross-fade()`, `element(#id)` |
| Backgrounds | Multiple layers, independent sizes and positions, repeated tiles, clipping and fixed page attachment |
| SVG parameters | `link-parameters: param(--name, value)`, `#param(--name,value)` fragments and quoted `url()` modifiers. SVG paint reads them with `env()`. Values are literal colors, numbers or simple lengths. |

`image-set()` loads the selected source. Static `image()` can use a color
fallback or crop PNG and SVG surfaces with `#xywh`. Use PNG, SVG, colors or gradients in
`cross-fade()`. `element(#id)` needs a same-document `img` with a static
source and a document without shadow roots.

### Colors and box painting

| Feature | Supported inputs |
| --- | --- |
| Colors | Named and system colors, hex, `rgb()`, `rgba()`, `hsl()`, `hsla()`, `hwb()`, `lab()`, `lch()`, `oklab()`, `oklch()`, `color()`, relative colors, `color-mix()`, `light-dark()` |
| Color spaces | `srgb`, `srgb-linear`, `display-p3`, `display-p3-linear`, `a98-rgb`, `prophoto-rgb`, `rec2020`, `xyz`, `xyz-d50`, `xyz-d65`, Lab/LCH, Oklab/Oklch, HSL and HWB |
| Profiles, CMYK and HDR | `@color-profile` with authorized ICC RGB matrix profiles, `device-cmyk()`, `hdr-color()`, `rec2100-linear`, `rec2100-pq`, `rec2100-hlg`, `ictcp()`, `jzazbz()` and `jzczhz()` |

Paint converts to sRGB. Gradients accept an explicit interpolation space.
Print uses the light palette by default. `color-scheme: dark` selects the dark
palette. Both `economy` and `exact` keep authored colors.

Boxes support rounded corners, selected contours, border images, outlines,
shadows, text fill and text stroke.

### Compositing, effects and static transforms

Supports opacity and blend modes, filters, clips, image masks, affine and
static 3D transforms, and offset paths. Ordinary affine artwork stays
vector where possible. Rasterized effects retain logical text and links.

| Feature | Examples of supported values |
| --- | --- |
| Filters | `blur()`, `drop-shadow()`, `brightness()`, `contrast()`, `grayscale()`, `hue-rotate()`, `invert()`, `opacity()`, `saturate()`, `sepia()` and supported same-document SVG filter graphs |
| Clip and shape functions | `circle()`, `ellipse()`, `inset()`, `polygon()` and supported `path()` clips |
| Offset paths | `path()`, `ray()`, basic shapes and geometry boxes |
| 3D | `matrix3d()`, `perspective()`, `preserve-3d`, `backface-visibility` and flattened 3D groups |

Use `forms: :static` for controls in rasterized effects, 3D scenes and
opacity or blend groups. Text in those effects needs embedded glyph
outlines. Mask URLs must load images. SVG `<mask>` and URL offset paths
are unsupported.

### Assets and local files

| Source | How to use it |
| --- | --- |
| `:assets` | Map a reference to `{:bytes, bytes}` or `{:file, path}`. |
| Local files | Set a directory as `:base_url` to allow files beneath it. `render_file/3` does not infer the directory. |
| `:asset_resolver` | Accept `%{reference: reference, kind: kind}`. Return `{:ok, bytes}`, `:not_found` or `{:error, reason}`. Kinds are `:image`, `:background_image`, `:font` and `:color_profile`. |
| Data URIs | Supported for eligible resources. Remote URLs require caller-supplied assets. |

The renderer checks mappings first, then authorized local files, then the
resolver. Resource-limit failures stop resolution. A local `:base_url` can
also put absolute `file:` links in the output. Use HTTPS links for published
documents. [Asset examples](html-to-pdf-examples.md#load-local-images)

Use local asset directories managed by your application or another trusted
service. If untrusted users can replace files or directories during rendering,
pass approved bytes through `:assets` instead.

### Resolver process context

Callbacks run in a worker. Read process dictionary or private ETS values
before rendering and capture the values in the callback. Capture the caller
PID if you need to send messages back. [Resource limits](resource-limits.md#operation-allowance)

## Fonts and text

DejaVu Sans is bundled. You can supply embeddable TrueType, CFF/CFF2
OpenType, WOFF/WOFF2 or a collection face. `:collection_index` starts at
zero. Missing glyphs use fallback fonts before replacement.
[Register a font](html-to-pdf-examples.md#register-a-font)

| What you need | Support |
| --- | --- |
| Variable fonts | Static instances selected by weight, width, style, optical sizing or explicit axes. Named instances, `avar`, TrueType `gvar` and CFF2 blends are supported. [Example](html-to-pdf-examples.md#variable-fonts-and-controls) |
| Shaping | OpenType GSUB and GPOS, ligatures, kerning, Arabic joining, Syriac contextual forms and supported Indic syllable shaping |
| Font metrics | `size-adjust`, `ascent-override`, `descent-override`, `line-gap-override` and `font-size-adjust` |
| Color glyphs | COLR v0/v1, CPAL palettes, `sbix` PNG/JPEG, supported CBDT/CBLC PNG and BGRA strikes, and static SVG glyphs. Color text stays selectable. |
| Emoji | Variation selectors and supported ZWJ sequences need a font that covers the whole sequence. Missing sequences follow `:unsupported_glyphs`. |
| Wrapping | Unicode 17 line breaking, `word-break`, `overflow-wrap`, `line-break` and static `text-wrap` values `auto`, `stable`, `balance` and `pretty` |
| Spaces and tabs | `white-space`, `tab-size`, `word-spacing`, `text-indent`, justification and hanging punctuation |
| Hyphenation | Supply language dictionaries for `hyphens: auto`. [Example](html-to-pdf-examples.md#automatic-hyphenation-and-tabs) |
| Writing direction | `dir`, `<bdi>`, `<bdo>`, `direction`, `unicode-bidi` and horizontal, vertical and sideways `writing-mode`. Copied text keeps its logical order. |
| Text styling | Text decorations, shadows, emphasis, ruby, initial letters, line-edge trimming and baseline alignment |

In a horizontal document, place a page break on the whole vertical block to
move it to the next page. Blurred text shadows need an embedded font with
glyph outlines.

## MathML in HTML

STIX Two Math is bundled. Custom fonts need MATH metrics. Equations stay
together and oversized equations return a diagnostic.

| Feature | Elements |
| --- | --- |
| Tokens and operators | `<math>`, `<mi>`, `<mn>`, `<mo>`, `<ms>`, `<mtext>` |
| Fractions and roots | `<mfrac>`, `<msqrt>`, `<mroot>` |
| Scripts, limits and accents | `<msub>`, `<msup>`, `<msubsup>`, `<munder>`, `<mover>`, `<munderover>`, `<mmultiscripts>`, `<mprescripts>` |
| Groups and spacing | `<mrow>`, `<mstyle>`, `<mspace>`, `<mpadded>`, `<mphantom>`, `<merror>` |
| Matrices | `<mtable>`, `<mtr>`, `<mtd>` |
| Initial content and annotations | `<maction>`, `<semantics>`, `<annotation>`, `<annotation-xml>` |

[MathML examples](html-to-pdf-examples.md#mathml-equations)

## Pagination

Pages break automatically or at supported CSS breaks. Reserve margin space
for headers and footers. Templates support first, odd and even page variants
and the `{{page}}` and `{{pages}}` tokens.
[Header and footer example](html-to-pdf-examples.md#add-headers-footers-and-page-numbers)

## Draft features in the static print profile

| Feature | Syntax to use |
| --- | --- |
| Backgrounds | Use `background` or its longhands. The draft `background-tbd` is deferred. |
| Regions | Named flows and region breaks from the 9 October 2014 draft. Region-only styles are unsupported. |
| Anchor positioning and grid lanes | `position-area`, `position-try-fallbacks`, `grid-lanes` and `fit-tolerance` |
| Functions and mixins | Typed `@function` and static mixins. Use colon-delimited `if()` branches separated by semicolons. |
| Paged selectors | `@page :nth(An+B of name)`. GCPM 4 `copy-into`, `:nth-of-page()`, `:first-of-page`, `:last-of-page` and `:start-of-page` are deferred. |
| Draft extensions | `color-layers()`, `wcag2()`, `text-autospace` and `text-spacing-trim` are deferred. Use the supported color and text controls above. |

## CSS property index

Search for the spelling used in your stylesheet. These names have a static
print grammar. The feature sections above describe the supported values and
contexts. Custom properties use the `--name` form.

| Area | Properties |
| --- | --- |
| Border images and corners | `border-bottom-left-radius`, `border-bottom-right-radius`, `border-end-end-radius`, `border-end-start-radius`, `border-image`, `border-image-outset`, `border-image-repeat`, `border-image-slice` |
|  | `border-image-source`, `border-image-width`, `border-radius`, `border-start-end-radius`, `border-start-start-radius`, `border-top-left-radius`, `border-top-right-radius`, `corner-bottom-left-shape` |
|  | `corner-bottom-right-shape`, `corner-end-end-shape`, `corner-end-start-shape`, `corner-shape`, `corner-start-end-shape`, `corner-start-start-shape`, `corner-top-left-shape`, `corner-top-right-shape` |
| Borders and outlines | `border`, `border-block`, `border-block-clip`, `border-block-color`, `border-block-end`, `border-block-end-clip`, `border-block-end-color`, `border-block-end-style`, `border-block-end-width` |
|  | `border-block-start`, `border-block-start-clip`, `border-block-start-color`, `border-block-start-style`, `border-block-start-width`, `border-block-style`, `border-block-width`, `border-bottom` |
|  | `border-bottom-clip`, `border-bottom-color`, `border-bottom-style`, `border-bottom-width`, `border-clip`, `border-collapse`, `border-color`, `border-inline`, `border-inline-clip`, `border-inline-color` |
|  | `border-inline-end`, `border-inline-end-clip`, `border-inline-end-color`, `border-inline-end-style`, `border-inline-end-width`, `border-inline-start`, `border-inline-start-clip` |
|  | `border-inline-start-color`, `border-inline-start-style`, `border-inline-start-width`, `border-inline-style`, `border-inline-width`, `border-left`, `border-left-clip`, `border-left-color` |
|  | `border-left-style`, `border-left-width`, `border-limit`, `border-right`, `border-right-clip`, `border-right-color`, `border-right-style`, `border-right-width`, `border-shape`, `border-spacing` |
|  | `border-style`, `border-top`, `border-top-clip`, `border-top-color`, `border-top-style`, `border-top-width`, `border-width`, `outline`, `outline-color`, `outline-offset`, `outline-style`, `outline-width` |
| Box sizes and containment | `aspect-ratio`, `block-size`, `box-sizing`, `contain`, `contain-intrinsic-block-size`, `contain-intrinsic-height`, `contain-intrinsic-inline-size`, `contain-intrinsic-size`, `contain-intrinsic-width` |
|  | `container`, `container-name`, `container-type`, `height`, `inline-size`, `max-block-size`, `max-height`, `max-inline-size`, `max-width`, `min-block-size`, `min-height`, `min-inline-size`, `min-width` |
|  | `width` |
| Margins, padding and placement | `anchor-name`, `anchor-scope`, `bottom`, `inset`, `inset-block`, `inset-block-end`, `inset-block-start`, `inset-inline`, `inset-inline-end`, `inset-inline-start`, `left`, `margin`, `margin-block` |
|  | `margin-block-end`, `margin-block-start`, `margin-bottom`, `margin-inline`, `margin-inline-end`, `margin-inline-start`, `margin-left`, `margin-right`, `margin-top`, `padding`, `padding-block` |
|  | `padding-block-end`, `padding-block-start`, `padding-bottom`, `padding-inline`, `padding-inline-end`, `padding-inline-start`, `padding-left`, `padding-right`, `padding-top`, `position`, `position-anchor` |
|  | `position-area`, `position-try`, `position-try-fallbacks`, `position-try-order`, `position-visibility`, `right`, `top`, `z-index` |
| Flex and grid | `align-content`, `align-items`, `align-self`, `fit-tolerance`, `flex`, `flex-basis`, `flex-direction`, `flex-flow`, `flex-grow`, `flex-shrink`, `flex-wrap`, `gap`, `grid`, `grid-area`, `grid-auto-columns` |
|  | `grid-auto-flow`, `grid-auto-rows`, `grid-column`, `grid-column-end`, `grid-column-start`, `grid-row`, `grid-row-end`, `grid-row-start`, `grid-template`, `grid-template-areas`, `grid-template-columns` |
|  | `grid-template-rows`, `justify-content`, `justify-items`, `justify-self`, `order`, `place-content`, `place-items`, `place-self`, `row-gap` |
| Columns and gap rules | `column-count`, `column-fill`, `column-gap`, `column-rule`, `column-rule-break`, `column-rule-color`, `column-rule-inset`, `column-rule-inset-end`, `column-rule-inset-start`, `column-rule-style` |
|  | `column-rule-visibility-items`, `column-rule-width`, `column-span`, `column-width`, `columns`, `row-rule`, `row-rule-break`, `row-rule-color`, `row-rule-inset`, `row-rule-inset-end` |
|  | `row-rule-inset-start`, `row-rule-style`, `row-rule-visibility-items`, `row-rule-width`, `rule`, `rule-break`, `rule-color`, `rule-inset`, `rule-inset-end`, `rule-inset-start`, `rule-overlap` |
|  | `rule-style`, `rule-visibility-items`, `rule-width` |
| Floats, exclusions and regions | `clear`, `float`, `float-defer`, `float-offset`, `float-reference`, `flow-from`, `flow-into`, `region-fragment`, `shape-image-threshold`, `shape-inside`, `shape-margin`, `shape-outside`, `shape-padding` |
|  | `wrap-flow`, `wrap-through` |
| Page breaks and running content | `bookmark-label`, `bookmark-level`, `bookmark-state`, `box-decoration-break`, `break-after`, `break-before`, `break-inside`, `footnote-display`, `footnote-policy`, `margin-break`, `orphans`, `page` |
|  | `running`, `string-set`, `widows` |
| Display and visibility | `block-ellipsis`, `content-visibility`, `continue`, `display`, `line-clamp`, `max-lines`, `overflow`, `overflow-clip-margin`, `overflow-x`, `overflow-y`, `reading-flow`, `reading-order`, `resize` |
|  | `visibility`, `zoom` |
| Backgrounds and images | `background`, `background-attachment`, `background-blend-mode`, `background-clip`, `background-color`, `background-image`, `background-origin`, `background-position`, `background-repeat` |
|  | `background-size`, `image-orientation`, `image-rendering`, `image-resolution`, `link-parameters`, `object-fit`, `object-position`, `object-view-box` |
| Colors and box effects | `accent-color`, `box-shadow`, `box-shadow-blur`, `box-shadow-color`, `box-shadow-offset`, `box-shadow-position`, `box-shadow-spread`, `color`, `color-scheme`, `forced-color-adjust`, `isolation` |
|  | `mix-blend-mode`, `opacity`, `print-color-adjust` |
| Clipping, filters and masks | `backdrop-filter`, `clip-path`, `filter`, `mask`, `mask-border`, `mask-border-mode`, `mask-border-outset`, `mask-border-repeat`, `mask-border-slice`, `mask-border-source`, `mask-border-width`, `mask-clip` |
|  | `mask-composite`, `mask-image`, `mask-mode`, `mask-origin`, `mask-position`, `mask-repeat`, `mask-size` |
| Transforms and offset paths | `backface-visibility`, `offset`, `offset-anchor`, `offset-distance`, `offset-path`, `offset-position`, `offset-rotate`, `perspective`, `perspective-origin`, `rotate`, `scale`, `transform`, `transform-box` |
|  | `transform-origin`, `transform-style`, `translate` |
| Font selection and features | `font`, `font-family`, `font-feature-settings`, `font-kerning`, `font-language-override`, `font-optical-sizing`, `font-palette`, `font-size`, `font-size-adjust`, `font-style`, `font-synthesis` |
|  | `font-synthesis-position`, `font-synthesis-small-caps`, `font-synthesis-style`, `font-synthesis-weight`, `font-variant`, `font-variant-alternates`, `font-variant-caps`, `font-variant-east-asian` |
|  | `font-variant-emoji`, `font-variant-ligatures`, `font-variant-numeric`, `font-variant-position`, `font-variation-settings`, `font-weight`, `font-width` |
| Lines, whitespace and hyphenation | `hanging-punctuation`, `hyphenate-character`, `hyphenate-limit-chars`, `hyphenate-limit-last`, `hyphenate-limit-lines`, `hyphenate-limit-zone`, `hyphens`, `letter-spacing`, `line-break`, `line-fit-edge` |
|  | `line-grid`, `line-height`, `line-height-step`, `line-snap`, `overflow-wrap`, `tab-size`, `text-align`, `text-align-last`, `text-indent`, `text-justify`, `text-overflow`, `text-wrap`, `text-wrap-mode` |
|  | `text-wrap-style`, `white-space`, `white-space-collapse`, `white-space-trim`, `word-break`, `word-spacing` |
| Writing direction and ruby | `direction`, `ruby-align`, `ruby-merge`, `ruby-overhang`, `ruby-position`, `text-combine-upright`, `text-orientation`, `unicode-bidi`, `writing-mode` |
| Text styling and metrics | `-webkit-text-fill-color`, `-webkit-text-stroke`, `-webkit-text-stroke-color`, `-webkit-text-stroke-width`, `alignment-baseline`, `baseline-shift`, `baseline-source`, `block-step-align` |
|  | `block-step-insert`, `block-step-round`, `block-step-size`, `box-snap`, `dominant-baseline`, `initial-letter`, `initial-letter-align`, `initial-letter-wrap`, `math-depth`, `math-shift`, `math-style` |
|  | `text-box`, `text-box-edge`, `text-box-trim`, `text-decoration`, `text-decoration-color`, `text-decoration-line`, `text-decoration-skip-ink`, `text-decoration-style`, `text-decoration-thickness` |
|  | `text-emphasis`, `text-emphasis-color`, `text-emphasis-position`, `text-emphasis-style`, `text-fit`, `text-shadow`, `text-transform`, `text-underline-offset`, `text-underline-position`, `vertical-align` |
| Generated content and lists | `content`, `counter-increment`, `counter-reset`, `counter-set`, `list-style`, `list-style-image`, `list-style-position`, `list-style-type`, `quotes` |
| Tables and controls | `appearance`, `caption-side`, `empty-cells`, `field-sizing`, `scrollbar-color`, `scrollbar-gutter`, `scrollbar-width`, `table-layout` |
| Cascade | `all` |

### CSS aliases

`-webkit-align-content`, `-webkit-align-items`, `-webkit-align-self`, `-webkit-appearance`,
`-webkit-background-clip`, `-webkit-background-origin`, `-webkit-background-size`,
`-webkit-border-bottom-left-radius`, `-webkit-border-bottom-right-radius`, `-webkit-border-radius`,
`-webkit-border-top-left-radius`, `-webkit-border-top-right-radius`, `-webkit-box-align`,
`-webkit-box-flex`, `-webkit-box-ordinal-group`, `-webkit-box-orient`, `-webkit-box-pack`,
`-webkit-box-shadow`, `-webkit-box-sizing`, `-webkit-column-count`, `-webkit-column-gap`,
`-webkit-column-rule`, `-webkit-column-rule-color`, `-webkit-column-rule-style`,
`-webkit-column-rule-width`, `-webkit-column-width`, `-webkit-columns`, `-webkit-flex`,
`-webkit-flex-basis`, `-webkit-flex-direction`, `-webkit-flex-flow`, `-webkit-flex-grow`,
`-webkit-flex-shrink`, `-webkit-flex-wrap`, `-webkit-hyphens`, `-webkit-justify-content`,
`-webkit-line-clamp`, `-webkit-order`, `-webkit-print-color-adjust`, `-webkit-text-emphasis`,
`-webkit-text-emphasis-color`, `-webkit-text-emphasis-position`, `-webkit-text-emphasis-style`,
`-webkit-text-orientation`, `-webkit-transform`, `-webkit-transform-origin`, `-webkit-writing-mode`,
`font-stretch`, `page-break-after`, `page-break-before`, `page-break-inside`, `word-wrap`

### SVG presentation properties

These apply in SVG. Geometry properties apply to the corresponding shapes.

`clip-path`, `clip-rule`, `color-interpolation`, `color-interpolation-filters`, `color-rendering`,
`cx`, `cy`, `fill`, `fill-opacity`, `fill-rule`, `filter`, `flood-color`, `flood-opacity`, `height`,
`image-rendering`, `lighting-color`, `marker-end`, `marker-knockout-left`, `marker-knockout-right`,
`marker-mid`, `marker-pattern`, `marker-segment`, `marker-start`, `mask`, `mask-type`,
`mix-blend-mode`, `opacity`, `paint-order`, `r`, `rx`, `ry`, `shape-rendering`, `stop-color`,
`stop-opacity`, `stroke`, `stroke-alignment`, `stroke-dashadjust`, `stroke-dasharray`,
`stroke-dashcorner`, `stroke-dashoffset`, `stroke-linecap`, `stroke-linejoin`, `stroke-miterlimit`,
`stroke-opacity`, `stroke-width`, `text-anchor`, `text-rendering`, `transform`, `vector-effect`,
`visibility`, `width`, `x`, `y`

## Known limits

Use static content in place of JavaScript, canvas drawing or media playback.
Linked stylesheets and `@import` are outside the supported subset. Embedded
PDFs, XFA and JavaScript form actions are unsupported. Embedded documents,
SVG, control styling and page layout can differ from browser output.

[Resource limits](resource-limits.md) · [Diagnostics](diagnostics.md)
