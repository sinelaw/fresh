# Markdown export with fewer external programs

Status: written as research against PR #4019 ("Markdown: Export…"), before
the built-in typesetter. Option **D′** below (our own layout in the plugin,
with a thin host backend) was chosen and is now implemented. The rest of the
note is kept as the reasoning behind that choice; see *What was built* at the
end.

The focus is the export itself: **making the PDF** and **drawing the dialog's
preview**. The drawn code blocks (math, mermaid, music) get a short section
at the end.

## TL;DR

- **The preview's `pdftocairo` step: replace it with `hayro`** (a pure-Rust PDF
  rasteriser, MIT/Apache) behind one host call. This is small, low-risk and
  self-contained. It renders page 1 in about 11 ms, against about 50 ms for a
  `pdftocairo` process, and the output looks the same. It only removes the
  second program, though. A browser or WeasyPrint is still needed to make the
  PDF.
- **The PDF itself: build Typst into the host** (the `typst`, `typst-pdf` and
  `typst-render` crates, Apache-2.0) as a built-in PDF engine. The plugin
  converts its existing Markdown tree into Typst markup in TypeScript, and the
  host compiles it in-process to a PDF, or to a PNG for the preview.
  - Measured on the sample page: compile about 40 ms, PDF writing about 5 ms,
    page-1 PNG about 45 ms. Headless Chrome takes about 380 ms, plus about
    50 ms for `pdftocairo`.
  - Typesetting is better: optimal line breaking, hyphenation, real math, and
    tagged PDF with bookmarks.
  - Costs:
    - About +30 MB of binary (+9 MB compressed). The editor is 55 MB today.
    - About 5 minutes more for a from-scratch release build.
    - The five page designs have to be rewritten as Typst templates.
    - The Magazine design loses balanced columns.
    - Raw HTML and the user's `export_css` do nothing on this path.
  - Make it an optional cargo feature that is on in the full build. Keep the
    browser engine as a choice, and as the engine for a user who sets
    `export_css`.
- **Not worth it:**
  - A Rust HTML/CSS engine (Blitz has no pagination or multi-column layout,
    and is a beta that needs Rust 1.96).
  - Our own layout on printpdf/krilla/pdf-writer (it would rebuild most of
    Typst).
  - pdfium (it swaps one external library for another).
- **HTML export** needs no program for the page itself. Its preview, the page
  as a browser shows it, still needs a browser. Without one, show the Typst
  print page labelled "as printed", not an error.

## What the export runs today

From `plugins/markdown_compose.ts` (§ Export, § The preview):

| Step | Program | How the result comes back |
|---|---|---|
| HTML → PDF | `export_pdf_command`, else the first found of Chrome / Chromium / Edge / Brave (`--headless --print-to-pdf`), WeasyPrint, wkhtmltopdf (`printPdf`, `CHROME_COMMANDS`) | a file in a scratch dir; "Open when done" hands it to the system opener |
| Preview, PDF format | the PDF program, then `pdftocairo -png -f 1 -l 1 -r 110` (`pdfFirstPage`) | `page.png` → `editor.loadImageFile(png, cols, rows)` → picture handle shown by `showExportPreview` (kitty / sixel / half blocks) |
| Preview, HTML format | headless browser `--screenshot` at 1000 CSS px (`chromeScreenshot`), else the PDF route | same `loadImageFile` |
| Drawn blocks | pdflatex + pdftocairo, lilypond, typst, termaid, utftex (`DEFAULT_TOOLS`), each run through `spawnHostProcess` | PNGs inlined as `data:` URLs, or text in `<pre>` |
| Font listing for the dialog | `fc-list` | names |

The dialog redraws the preview each time a choice changes (350 ms debounce),
and each redraw starts a browser. That is the slowest part of the dialog, and
it does not work at all on a machine without a browser.

The page designs (`page_designs.ts`) depend on print CSS:
- `@page` margin boxes for the running title and the page number;
- `hyphens: auto` and `text-align: justify`;
- `column-count: 2` with `column-span: all` (Magazine);
- `break-*` rules, `::first-letter` drop capitals and `:has()`.

Only Chromium (131+) prints all of it. WeasyPrint prints most of it, but has
no `:has()` and draws math as text. wkhtmltopdf prints much less: no margin
boxes and no CSS variables (which is why `pageStyle` fills the variables in
itself).

## Measurements (scratch crates outside the repo)

Machine: 4-core x86_64 Linux container. Binaries are built with the repo's
release profile (`opt-level = "z"`, fat LTO, `codegen-units = 1`) and
stripped. For scale, the fresh 0.5.11 release binary is **54.8 MB** (15.6 MB
as `.tar.xz`).

| Crate set | Stripped size | xz | Clean build |
|---|---|---|---|
| typst + typst-pdf + typst-render + typst-kit, bundled fonts (9.2 MB of fonts) | 38.0 MB | 12.8 MB | 4 m 55 s |
| the same, system fonts + only the math font (NewCM Math, 1.3 MB) | **29.7 MB** | **9.4 MB** | 4 m 53 s |
| hayro 0.10 (default features: embedded standard-14 fonts and CMaps) | 5.6 MB | – | 72 s |
| ratex-svg + resvg (LaTeX math → SVG → PNG) | 5.8 MB | – | 51 s |
| merman 0.12, all diagram types + ascii + png | 23.5 MB | – | ~100 s |
| merman, 7 common diagram types + ascii, with resvg | 15.5 MB | – | ~4 min |
| pulldown-latex (LaTeX → MathML) + mitex (LaTeX → Typst math) | 0.7 MB | – | 17 s |

The sizes are each crate set alone, so they overlap with each other and with
the editor. Typst already contains `usvg`/`resvg`, `tiny-skia`, `rustybuzz`,
`image` and `fontdb`. The editor already links `image`, `png`, `flate2`, and
in the GUI `fontdb` and `rustybuzz`. Typst 0.15 needs Rust 1.92, and the repo
pins 1.95.

**Speed, sample page.** The sample is A4, two columns, justified and
hyphenated, with headings, display math, a Hebrew paragraph, a Japanese
paragraph, a code block, a table and a page-number footer. Files:
`magazine.typ` and an equivalent `magazine.html`.

| Path | Time |
|---|---|
| Chrome 158 `--headless --print-to-pdf` | 350–410 ms (warm), 0.7–1.3 s under load |
| `pdftocairo` page 1 at 110 dpi | 50–55 ms (process) |
| hayro page 1 at 110 dpi, in-process | **10–13 ms** |
| Typst compile (first) / recompile (cached, same source) | **36–48 ms** / 0.08 ms |
| `typst_pdf::pdf` | 4–5 ms (51 KB PDF) |
| `typst_render` page 1 at 1.5 px/pt → PNG | 40–54 ms |
| Font discovery: bundled / system scan | 2 ms / 23–77 ms (once per session) |

Whole process, from launch to both a PDF and a PNG: 90–120 ms, against about
430 ms for Chrome plus `pdftocairo`. Inside the editor the fonts and the
`Library` stay loaded, so a preview redraw costs compile + render, about
80–100 ms.

Quality, judged by eye on the rendered page 1:
- **Typst:** better justification than Chrome (Knuth–Plass, fewer loose
  lines), correct hyphenation, proper display math, correct Hebrew bidi
  (`English` and `123` placed correctly), and Japanese line breaking.
- **hayro on Chrome's PDF:** the same page as `pdftocairo`, at the same pixel
  size, with slightly softer text (no hinting).

Two problems the prototype showed:
- **Escaping.** Typst markup gives special meaning to `~`, `#`, `$`, `*`,
  `_`, `@`, `<` and `` ` ``. In the sample, `~150 MB` printed as a
  non-breaking space. The converter has to escape all plain text, or build
  content with `#text("…")`.
- **Paragraph direction.** An RTL paragraph needs `text(dir: rtl)` (or `lang`)
  on the paragraph, not on an inline span, to be aligned to the right.

## Supply chain and binary contents

These figures are measured against the editor's `Cargo.lock` (749 packages).
A crate counts as "new" only if no semver-compatible version is already there,
because cargo would merge those. `cargo deny` ran with the repo's own
`deny.toml`.

| Option | New crates | Their source | Upstream repos | `cargo deny` with our `deny.toml` |
|---|---|---|---|---|
| Typst (typst, -pdf, -render, -kit) | **162** | 140 MB, ~2.6 M lines of Rust | 132 | **bans fail**: see below |
| hayro 0.10 alone | 38 | 37 MB | 40 | clean |
| hayro 0.10 on top of Typst | 20 | – | – | clean. **0 extra if pinned to Typst's own hayro 0.7.1** |
| merman (7 diagram types + ascii) | 107 (62 on top of Typst) | 67 MB | 83 | clean (MPL-2.0 cssparser, allowed) |
| RaTeX + resvg | 32 (22 on top of Typst) | 10 MB | 48 | clean |
| pulldown-latex + mitex | 37 | 10 MB | 44 | **advisory fails**: RUSTSEC-2026-0235 in `rkyv` 0.8 (via mitex) |

Typst also adds:
- 27 build scripts and 15 proc-macros;
- no C libraries, but `psm`/`stacker` assemble stack-switching code through
  `cc`;
- 27 crates from ICU4X, 14 from typst, 11 from hayro, and 4 each from wasmi,
  vello and fontations.

The Typst crates have **no cargo features**, so nothing below can be switched
off without a fork.

**Policy conflicts Typst brings:**
1. `[bans] deny image, wrappers = ["fresh-editor"]`: `typst-library`,
   `typst-pdf`, `typst-render`, `typst-svg`, `hayro` and `hayro-svg` all
   depend on `image` directly. Typst also enables `image/png`, which breaks
   the `exact = true` feature list (bmp, gif, jpeg, webp). Allowing it means
   untrusted images get decoded outside `services::image_decode`, which is
   the thing that rule exists to prevent.
2. The two `quick-xml` advisories (RUSTSEC-2026-0194 and -0195) are ignored
   today as "build-time only, via wayland-scanner". With Typst, `quick-xml`
   becomes a runtime dependency twice: through bibliographies
   (hayagriva → citationberg) and through syntax highlighting
   (syntect → plist). The ignore's reason would no longer be true.

**What the 29.7 MB Typst binary (no bundled text fonts) is made of:**
- 12.6 MB code;
- 9.7 MB read-only data;
- about 5 MB of relocations and unwind tables.

Embedded files, matched byte-for-byte against the binary, total 7.4 MB. By
use to us:

| Part | Code | Data | Needed by the export? |
|---|---|---|---|
| Typst core (library, layout, eval, pdf, render) | ~4 MB | – | yes |
| Text: ICU segmentation and line-break data, `hypher` hyphenation tries | – | ~2.3 MB ICU + 1.05 MB hyphenation | yes |
| Math font (NewCM Math) | – | 1.3 MB | yes |
| Bibliographies (hayagriva, citationberg, biblatex, CSL styles) | 1.45 MB | 2.66 MB (112 citation styles) | **no** |
| Syntax highlighting (syntect, two-face, regex) | 0.66 MB | 1.76 MB | **no**: we highlight with tree-sitter and can pass colours in |
| WASM plugin runtime (wasmi, wasmparser) | 0.67 MB | – | **no**: we disable packages |
| PDF files as images (hayro 0.7: jbig2, jpeg2000, cmaps, Foxit fonts) | 1.28 MB | 0.26 MB | no, but the same crate can draw the browser-made PDF's preview |
| Raster images (image, moxcms, pic-scale, pxfm) | 0.67 MB | – | yes (document images) |
| HTML/SVG export, csv/toml/yaml/json loaders, lipsum | 0.23 MB | 0.05 MB | no |

That makes about **7.5 MB (about 25%) of the Typst addition dead weight** for
us: bibliographies, a second syntax highlighter, a WASM runtime and data
loaders. It can only be removed by forking `typst-library`.

**Implications for the plan:**
- **Phase 1 (hayro):** pin hayro to the version Typst uses (0.7.1 for
  Typst 0.15.1), not 0.10. Phase 2 then adds no second copy. The cost is an
  older hayro, and a version bump has to wait for Typst to bump it.
- **Phase 2 (Typst):** needs a deliberate `deny.toml` change: `image`
  wrappers for the six Typst/hayro crates, the `png` feature, and honest
  reasons for the `quick-xml` ignores. Better still, keep the Typst World from
  ever handing raw document images to Typst: decode them through
  `image_decode` and pass Typst plain pixels (PNG re-encoded by the host). The
  ban then still protects the untrusted input, even though `image` is linked.
- **Math:** use pulldown-latex alone, or a TS converter, rather than `mitex`
  until its `rkyv` advisory is fixed.

## Options for the PDF

### A. Typst in the host (recommended for the PDF)

**What it replaces:**
- the browser, WeasyPrint and wkhtmltopdf for PDF output;
- `pdftocairo` and the browser screenshot for the PDF preview;
- the `typst` CLI for `typst` blocks;
- pdflatex for math in a PDF (LaTeX math → Typst math through `mitex`, or
  through a small converter in TS).

**How it fits:**
- **Host, `fresh-editor`, behind a cargo feature `typst-export`** (on in
  `default`, off in the min-size build). It adds a `World` with:
  - fonts from a `typst_kit::fonts::FontStore` (system scan plus the bundled
    NewCM Math), built once and cached;
  - a virtual root that serves only the files the plugin hands over: the main
    source, the drawings' PNG/SVG bytes, and images under the document's
    folder;
  - no packages and no network (`@preview/…` imports fail with a clear
    message).
- **One new plugin API, run off the editor thread** like `loadImageFile`:
  ```ts
  editor.typstCompile({ source, files: {path: bytes|localPath}, root?, out: {pdf?: path, png?: {page, pxPerPt}} })
    : Promise<{ pages: number, pdf?: string, png?: string, picture?: Picture, errors: {message, line?}[] }>
  ```
  Returning a `Picture` handle directly saves the PNG round trip through
  `loadImageFile` for the preview. The host keeps the last compile's
  `PagedDocument`, so "draw page n" is a cheap follow-up call.
- **Plugin, TypeScript:**
  - a `toTypst(blocks, opts)` emitter next to the HTML one in `export.ts`. It
    walks the same block and inline tree, so it should be roughly the same
    size, ~400–600 lines. cmarker is not needed: we already have the parser.
  - Each design in `page_designs.ts` gains a Typst template: `set page(...)`
    with header and footer for the running title and page number,
    `set text(font: (...), lang, hyphenate)`, `set par(justify, leading,
    first-line-indent)`, and `show heading` rules.
  - The design variables (`text`, `heading`, `code`, `measure`, `leading`,
    `gap`, `paper`) map over directly.
  - Drawings are passed as files and placed with `image()`. Text drawings,
    such as termaid's, become `raw` blocks.
- **Choosing the engine:**
  - the default is Typst when the feature is built in and `export_pdf_command`
    is empty;
  - the dialog gets a "PDF engine: Built-in / Browser" choice;
  - Browser is chosen automatically when `export_css` is set, or when the
    document contains raw HTML blocks.

**Licence:**
- Typst crates: Apache-2.0, which is compatible with GPL-3.0-or-later, the
  repo's licence.
- Bundled fonts: NewCM Math is GUST Font License; Libertinus and DejaVu are
  OFL / free. All of these may be redistributed.

**Size and build:** +29.7 MB stripped (+9.4 MB xz) with system text fonts, or
+38 MB bundling the text fonts too. That takes the editor from about 55 to
about 85 MB, before subtracting crates the two already share. A clean release
build takes about 5 more minutes on 4 cores. Every fat-LTO release link gets
slower too, which matters more for CI than for dev builds (`debug = 0`,
incremental).

**Quality against Chrome, design by design:**

| Concern | Chrome (today) | Typst |
|---|---|---|
| Justification | greedy | Knuth–Plass (better) |
| Hyphenation | `hyphens: auto`, language-dependent | built-in patterns for ~35 languages (`hypher`) |
| RTL / bidi | good | good; `dir` per paragraph from the emitter |
| CJK | good with system fonts | good with system fonts; CJK line-breaking rules |
| Math | MathML or pictures | native, best of all the options |
| Images | everything a browser reads | PNG, JPEG, GIF, SVG; other formats converted by the host first (it already has `image`) |
| Running title, page number | `@page` margin boxes | `header` / `footer` + `counter(page)`, full equivalent |
| Book (justified, indented paragraphs, booktabs) | ✓ | ✓ (`first-line-indent`, table strokes) |
| Article, Modern | ✓ | ✓ |
| Terminal (framed text rows) | ✓ | ✓ (monospace `raw` blocks) |
| Magazine: 2 columns, spanning section heads | ✓, balanced | per-section `columns(2)[…]` and parent-scoped floats for the title. **No column balancing**: a short section fills the left column first |
| Magazine drop capital (`::first-letter`) | ✓ | hand-written (`box` + `place`), or the `droplet` approach re-implemented locally |
| Raw HTML in the Markdown | rendered | dropped, or shown as code: **a gap** |
| User's `export_css` | ✓ | **not applied**; use the Browser engine |
| Links, outline | links | links, PDF bookmarks, tagged PDF (better accessibility) |
| Security | runs a browser on generated HTML | sandboxed: reads only what the World serves, no network |

**Effort:**
- host API and World: about 3 days;
- emitter, designs and tests: about 2 weeks;
- dialog engine choice: about 1 day.

**Risks:**
- binary size, so keep it feature-gated;
- Typst's API changes between minor versions, so pin it and expect a small
  port per upgrade;
- the two engines produce visibly different pages, so the designs need a
  side-by-side check;
- Typst errors from bad escaping are possible. Mitigate with an emitter that
  escapes all text and a fuzz test (any Markdown must compile).

### B. hayro for the preview only (do first)

**What it replaces:** `pdftocairo` in `pdfFirstPage`, and the TeX tools'
`then: PDF_TO_PNG` step. That leaves pdflatex as the only program those tools
need.

**How it fits:**
- a host API `editor.renderPdfPage(pdfPath, page, dpi) → Picture` (or a PNG
  path);
- `hayro::render_pdf` plus `Pixmap::into_png`, run on the same worker as
  `loadImageFile`.

**Licence:** MIT / Apache-2.0.

**Size:**
- 5.6 MB with the default features, which embed the standard-14 fonts and the
  CMaps;
- less with `default-features = false`, since browser-made PDFs embed their
  own fonts;
- smaller again if Typst is also built in: both use `kurbo`-based crates, but
  hayro adds `vello_cpu`.

**Effort:** 1–2 days. **Risk:** low. Untested PDF features (transparency
groups, odd fonts) only affect the preview picture, never the exported file.

Once A lands, B is only for the Browser engine.

### C. Rust HTML/CSS engine (Blitz) — not viable for print

Blitz 0.3.0-beta.7 (MIT/Apache) leaves "multi-column or paginated layout" to
the embedder (`blitz-dom/src/layout/mod.rs`). It does no automatic
hyphenation, needs Rust 1.96 (the repo pins 1.95), and pulls in Stylo. It
could draw the HTML *screen* preview, but not a PDF. Not recommended.

### D. Own layout on printpdf / krilla / pdf-writer — no

krilla is what `typst-pdf` uses underneath. Doing our own layout means
re-implementing line breaking, hyphenation, bidi, tables, columns and math,
which is all of Typst's layout. That is months of work for a worse result.

### D′. Our own layout in the plugin, with a thin host backend (alternative to Typst)

The idea: the plugin does the layout itself, the host draws the result, and
the HTML stays as today.
- **The plugin (TS)** lays out pages: line breaking, hyphenation,
  pagination, columns, headers. It produces a display list: glyph runs, rules
  and boxes, images, and vector paths.
- **The host (Rust)** writes that list as a PDF, and draws it as pixels for
  the preview.
- **The HTML** stays the current CSS page. The five designs become data
  (fonts, sizes, margins, columns, rules) that both the CSS and the layout are
  generated from.

**What the host provides:**

| Host piece | Crate | Already in `Cargo.lock`? |
|---|---|---|
| Find fonts by family, with fallback per script | `fontdb` | yes (GUI) |
| Shape a run → glyph ids, advances, clusters (kerning, ligatures, Arabic) | `rustybuzz` | yes (GUI) |
| Bidi levels; line-break opportunities (CJK rules) | `unicode-bidi`, `unicode-linebreak` | yes |
| Hyphenation points | `hypher` (per-language features) | new |
| Write the PDF: text with subset fonts and ToUnicode, images, links, outline | `pdf-writer`, `subsetter` | new (+ fontations' read/write-fonts, kurbo) |
| Preview pixels: the same display list → `tiny-skia`, glyph outlines from `ttf-parser` | `tiny-skia`, `ttf-parser` | yes (GUI) |

**Measured cost:**
- 10 new crates, all MIT/Apache, no build scripts beyond `syn`;
- 1.5 MB of binary for everything in the table (1.77 MB against a 0.29 MB
  empty binary, same profile);
- nothing that conflicts with `deny.toml`.

hayro is not needed for our own PDFs, because the preview draws the same
display list. It would only be for the preview of a browser-made PDF. Drawing
the PDF itself with hayro would show exactly what was written, at about
5 MB more.

**What the plugin implements (TS, roughly 3–5k lines):**
- block layout for paragraphs, headings, lists, quotes, code, tables and
  figures;
- Knuth–Plass justification with hyphenation;
- bidi reordering per line, and font fallback by glyph coverage;
- pagination with widows, orphans and keep-with-next;
- columns, with balancing, which Typst lacks;
- running headers and page numbers, and drop capitals;
- math as RaTeX vector paths, or as the existing pictures.

The host side is about 1.5–2.5k lines.

**Quality against Chrome:**
- Equal or better on our own five designs: justification, column balancing,
  and our own control of page breaks.
- Worse on anything general: raw HTML, `export_css`, complex tables, and
  Arabic justification. The browser engine stays for those.

**Effort:** about 6–10 weeks to reach Chrome's quality on the five designs,
then a typesetter to maintain. The long tail is mixed-script lines (bidi with
line breaking and font fallback) and tables.

**Risk:** the work is in our own code, not in dependencies. QuickJS speed
for long documents is not measured; shaping calls must be batched per
paragraph.

### E. pdfium-render — no

It needs the pdfium shared library per platform. That is still an external
binary, just a different one.

### F. Keep the external engines as fallbacks

The `export_pdf_command` / Chrome / WeasyPrint / wkhtmltopdf code stays. It
becomes the "Browser" engine and the `export_css` path.

## The HTML-format preview

An HTML export needs no program to write the page. Its preview, the page as a
browser shows it, does. The options:
1. Keep the browser screenshot when a browser exists.
2. Without a browser, render the same design through Typst as a continuous
   page (`height: auto`, width = the design's measure), captioned "as
   printed". This is an approximation, but it beats today's "no PDF program"
   message.
3. A screen-only Blitz render: not worth the dependency (see C).

Recommended: 1, falling back to 2.

## Drawn blocks (brief)

These matter to the export, because a page with math or a mermaid diagram
needs them, but they are second to the engine.

| Block | Today | In-process option | Notes |
|---|---|---|---|
| math in the **PDF** | pdflatex + pdftocairo → PNG | Typst math via `mitex::convert_math` (Apache-2.0, 0.7 MB with pulldown-latex) | `mitex` output uses helpers such as `mitexsqrt` that its Typst prelude defines; ship that prelude in the template. Vector, crisp, no tool needed |
| math in the **HTML** | same PNGs | MathML Core via `pulldown-latex` (MIT; host) or `temml` (MIT, pure JS, ~170 KB min; its `renderToString` builds strings, so it should run in QuickJS, but this was not run here) | Chrome, Firefox and Safari render MathML. WeasyPrint does not, so math stays pictures on the browser fallback path |
| math pictures (compose view, WeasyPrint path) | pdflatex | RaTeX (`ratex-svg` + resvg, MIT): about 1 ms per formula to SVG, 2–3 ms to PNG, 5.8 MB; KaTeX-compatible including `\ce` | covers `math`/`latex`/`katex`, not TikZ |
| mermaid | termaid (text) | `merman` (MIT/Apache, used by Zed, targets Mermaid 12): SVG in about 2 ms, PNG through resvg in about 130 ms, and an ASCII/Unicode output that could replace termaid too | 15.5 MB for 7 diagram types, 23.5 MB for all; a separate optional feature, after Typst |
| typst blocks | `typst` CLI | the same host Typst | free once A lands |
| lilypond | lilypond | none realistic (Guile/Scheme, GPL program) | stays optional |
| abc | lilypond via the `abc.ts` translation | abc2svg (LGPL-3.0, pure JS, ships an `abcqjs` QuickJS launcher) → SVG → resvg | possible later; LGPL-3.0 is compatible with GPL-3.0 |
| tikz | pdflatex | none | stays optional |

## Recommendation and phased plan

1. **Phase 1 (days, low risk): hayro preview.**
   - Add `renderPdfPage` to the host and use it in `pdfFirstPage` and for the
     TeX tools' PNG step.
   - Result: no `pdftocairo` anywhere, and faster preview redraws.
2. **Phase 2 (about 3 weeks): built-in Typst PDF engine.**
   - Feature `typst-export`; the `typstCompile` API; the `toTypst` emitter;
     the five designs as Typst templates; "PDF engine: Built-in / Browser" in
     the dialog.
   - The preview draws the PDF's page straight from the compiled document.
   - Result: no program needed for a PDF or its preview. Browser kept for
     `export_css` and raw HTML.
   - Start with Article and Book, since they map one to one. Leave Magazine
     until the column-balancing trade-off is accepted.
3. **Phase 3: math without TeX.**
   - Typst math in the PDF (mitex).
   - MathML in the HTML (pulldown-latex in the host, or temml in TS).
   - Optionally RaTeX for the compose view's pictures.
   - pdflatex then only matters for TikZ.
4. **Phase 4 (optional, size-gated): mermaid.**
   - `merman` behind its own feature, as SVG for the HTML and Typst `image()`
     for the PDF, and ASCII for the terminal.
   - Music stays external.

Not recommended: Blitz, our own layout on top of krilla or pdf-writer, and
pdfium.

## Reproducing the measurements

The scratch crates were built outside the repo:
- `typstpoc`: a minimal `World` over one in-memory source, compiled to PDF
  and page-1 PNG, plus a timed recompile;
- `typstlean`: the same with system fonts and the math font only;
- `hayropoc`, `ratexpoc`, `mermanlean` and `mathmlpoc`.

All are built with:

```toml
[profile.fresh]
inherits = "release"
lto = "fat"
codegen-units = 1
opt-level = "z"
strip = true
```

The core of the Typst prototype:

```rust
struct W { lib: LazyHash<Library>, fonts: FontStore, src: Source }
impl World for W { /* library, book, main, source (only src), file (denied), font, today */ }

let mut fonts = FontStore::new();
fonts.extend(typst_kit::fonts::embedded());      // or system() + the math font
let world = W { lib: LazyHash::new(Library::default()), fonts, src: Source::detached(text) };
let doc: typst_layout::PagedDocument = typst::compile(&world).output?;
let pdf = typst_pdf::pdf(&doc, &typst_pdf::PdfOptions::default())?;
let png = typst_render::render(&doc.pages()[0], &RenderOptions { pixel_per_pt: 1.5.into(), ..Default::default() })
    .encode_png()?;
```

## What was built

Option D′, with the split it describes, and with no external engine kept:
the editor typesets every PDF and draws every preview itself. No browser,
`pdftocairo` or `fc-list` is run.

- **The host** (`crates/fresh-editor/src/services/typeset/`, part of the
  `runtime` feature):
  - `fonts.rs`: finds families (`fontdb`) with per-character fallback.
    It reads the system's fonts and Fresh's own folder
    (`<config>/fonts`). A family that comes as several files of one
    weight and slant, one per script as Fontsource ships them, is used as
    one.
  - `measure.rs`: shapes (`rustybuzz`), gives bidi levels
    (`unicode-bidi`), break opportunities (`unicode-linebreak`) and
    hyphenation points (`hypher`).
  - `pdf.rs`: writes pages with subset fonts and ToUnicode, images, links
    and the outline (`pdf-writer`, `subsetter`).
  - `raster.rs`: draws one page as a PNG for the preview (`tiny-skia`).
  - The plugin calls these through `editor.typesetMeasure()`,
    `editor.typesetRender()` and `editor.typesetFonts()`. The workspace
    server serves them too (`typeset.measure`, `typeset.render`,
    `typeset.fonts`).
- **The plugin** (`plugins/markdown_compose/typeset/`) lays out the parsed
  Markdown blocks in the five designs:
  - `design.ts`: each design as data.
  - `paragraph.ts`: Knuth–Plass line breaking with hyphenation, and bidi
    reordering per line.
  - `blocks.ts`, `code.ts`, `nested.ts`, `tables.ts`: the block types.
  - `flow.ts`: pages, columns (balanced), keeps, widows and orphans.
  - `index.ts`: running heads and folios.
- **Fonts** (`font_offer.ts`, `font_download.ts`): a design's own faces
  that aren't installed are offered in the dialog. On the user's word they
  are downloaded from Fontsource's CDN, only under the OFL or the Apache
  License, with the license file. Each family is installed as a `font`
  package (`installScratch`), so a failed download leaves nothing behind.
- **`export_css`** restyles the HTML page only; a PDF keeps the design.
