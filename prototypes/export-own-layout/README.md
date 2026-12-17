# Export prototype: our own page layout

A throwaway prototype for the "own layout" option in
`docs/internal/export-without-external-tools.md`. It is not part of the
editor or the workspace.

The work is split the way it would be in the editor:

- **`layout.mjs`**: the plugin's half, in JavaScript. It lays out a sample
  document and produces a display list (glyph runs and rectangles, by page).
  - Knuth–Plass line breaking with hyphenation.
  - Bidi reordering per line.
  - Keep-with-next and widow/orphan rules.
  - Balanced columns and a drop capital.
  - Two designs (Article, Magazine) given as data.
- **`host/`**: the editor's half, in Rust, as a command-line tool that reads
  JSON on stdin.
  - `measure`: fonts with per-script fallback (`fontdb`), shaping
    (`rustybuzz`), bidi levels (`unicode-bidi`), break opportunities
    (`unicode-linebreak`), hyphenation points (`hypher`). All paragraphs go in
    one call.
  - `render`: display list → PDF (`pdf-writer`, subset fonts via
    `subsetter`, TrueType and CFF, ToUnicode), and page 1 → PNG from the same
    list (`tiny-skia`).

## Run

```sh
(cd host && cargo build --release)
cd output && node ../layout.mjs article && node ../layout.mjs magazine
```

This writes `article.pdf`/`.png` and `magazine.pdf`/`.png`.

It needs these fonts installed: Liberation Serif, Inter, JetBrains Mono,
FreeSerif (Hebrew) and IPAGothic (Japanese).

The committed `output/` holds:
- the two PDFs;
- `article.png`: the host's own preview drawing;
- `magazine-pdf.png`: the Magazine PDF as `pdftocairo` draws it, to check
  the file itself.

## Measured (sample page)

- `measure`: 20–30 ms.
- `render` (PDF and preview PNG): about 35 ms.
- Layout in Node: under 10 ms. It is not measured in QuickJS, which is
  slower.
- Each PDF is about 65 KB. `pdffonts` reports every font embedded, subset,
  with Unicode maps; text extracts correctly.

## Left out

- Content: tables, images, links, footnotes and math.
- More than one page: the sample is hard-coded and the prototype makes one
  page only.
- Rough edges:
  - Some fonts have placeholder PDF names ("Font0").
  - The space after inline code takes the code font's width.
  - Ligatures copy out as one letter.
