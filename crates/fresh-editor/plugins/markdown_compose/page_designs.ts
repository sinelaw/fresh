/**
 * The typeset page's designs, for "Export…".
 *
 * Every design is the one base sheet (`BASE_CSS`: what a page is made of —
 * lists, tables, code, pictures, the title block, where pages break, page
 * numbers) and a sheet of its own that only sets type: its faces, sizes,
 * spacing, rules and ornaments, written against the base's variables. A
 * design never restates what the base does, and a user's own sheet
 * (`export_css`) goes after both, so it too only says what it changes.
 *
 * The variables are filled in before the page is written (`pageStyle` in
 * `export.ts`): the editor's own layout (`typeset/`) reads the same
 * colors from `pagePalette`.
 */

export type DesignId = "book" | "article" | "modern" | "magazine";

export type Design = {
  /** The text's typefaces, best first; the headings' and the code's. */
  text: string;
  heading: string;
  code: string;
  /** The line's length on screen (`max-width`), the leading, and the space
   * between blocks. */
  measure: string;
  leading: number;
  gap: string;
  /** Its ink and paper, and its links' color, as six hex digits each: what
   * "Light page" prints in. "Editor theme" replaces them. */
  paper: { fg: string; bg: string; link: string };
  css: string;
};

const MONO = `"JetBrains Mono", "IBM Plex Mono", "Source Code Pro", ui-monospace, SFMono-Regular, Menlo, Consolas, ` +
  `"DejaVu Sans Mono", "Liberation Mono", monospace`;

/** Faces for Hebrew and Arabic, after a design's own (which have none):
 * a book face with the serifs, a grotesque with the sans. Each script's
 * first is the one Fresh can download (`font_download.ts`). */
export const HEBREW_SERIF = `"Noto Serif Hebrew", "Frank Ruehl CLM", "Taamey Frank CLM", "David CLM", David`;
export const ARABIC_SERIF = `"Noto Naskh Arabic", Amiri, "Scheherazade New", "Times New Roman"`;
export const HEBREW_SANS = `"Noto Sans Hebrew", Rubik, Assistant, Heebo`;
export const ARABIC_SANS = `"Noto Sans Arabic", Vazirmatn, "Noto Kufi Arabic"`;
const RTL_SERIF = `${HEBREW_SERIF}, ${ARABIC_SERIF}`;
const RTL_SANS = `${HEBREW_SANS}, ${ARABIC_SANS}`;

/** What every typeset page is made of. */
export const BASE_CSS = `body { font-family: var(--text); line-height: var(--leading); font-kerning: normal;
  font-variant-ligatures: common-ligatures contextual; text-rendering: optimizeLegibility; }
main { max-width: var(--measure); margin: 0 auto; padding: 3.5em 1.5em 5em; }
main > :first-child { margin-top: 0; }
h1, h2, h3, h4, h5, h6 { font-family: var(--heading); line-height: 1.2; margin: 1.8em 0 0.6em; }
p, ul, ol, blockquote, pre, table, figure, .math.display { margin: 0 0 var(--gap); }
code, pre { font-family: var(--code); }
code { font-size: 0.85em; }
pre { font-size: 0.82em; line-height: 1.5; overflow-x: auto; position: relative; text-align: start; hyphens: none; }
pre code { font-size: 1em; }
pre.drawing { background: none; border: 0; padding: 0; line-height: 1.2; }
figure.drawing, figure.figure { text-align: center; }
.math.display { text-align: center; overflow-x: auto; margin: 1.1em 0; }
span.math { white-space: nowrap; } span.math.display { display: block; white-space: normal; }
sup, sub { line-height: 0; }
ul, ol { padding-left: 1.5em; }
li + li { margin-top: 0.15em; }
li > p { margin: 0.35em 0; }
li > ul, li > ol { margin: 0.15em 0 0; }
li.task { list-style: none; }
li.task > input { margin: 0 0.5em 0 -1.5em; vertical-align: middle; }
table { border-collapse: collapse; margin-left: auto; margin-right: auto; font-variant-numeric: lining-nums tabular-nums; }
th, td { padding: 0.35em 0.9em; vertical-align: top; }
blockquote { margin-left: 0; margin-right: 0; }
hr { border: 0; margin: 2em 0; }
header.title-block { text-align: center; margin: 0 0 2.6em; }
header.title-block h1 { margin: 0; }
header.title-block p { margin: 0.5em 0 0; text-indent: 0; }
.subtitle { font-size: 1.2em; }
.author { margin-top: 1.2em; }
.date { color: var(--muted); }
@page { margin: 24mm 22mm 26mm;
  @bottom-center { content: counter(page); font-family: var(--text); font-size: 9pt; color: var(--muted); } }
@media print {
  main { max-width: none; padding: 0; }
  a { color: inherit; }
  p { orphans: 3; widows: 3; }
  /* Room above a heading's letters for those that rise past the line (Hebrew's lamed, an accented capital):
     without it, a heading that opens a page prints their tops at the foot of the page before. */
  h1, h2, h3, h4, h5, h6 { break-after: avoid; break-inside: avoid; padding-top: 0.25em; }
  pre, figure, table, img, .math.display, blockquote, header.title-block { break-inside: avoid; }
  /* A line that introduces a drawing ("A scale in LilyPond:") stays with it. */
  p:has(+ figure, + pre, + .math.display, + table) { break-after: avoid; }
}`;

/** Paragraphs as a book sets them: justified, hyphenated, the first line of
 * each after the first indented rather than a blank line between them.
 * One set in lines of its own (a sign-off, an address) isn't indented: its
 * first line would stand out from the rest. */
const BOOK_PARAGRAPHS = `main { text-align: justify; hyphens: auto; -webkit-hyphens: auto; }
p + p { margin-top: calc(-1 * var(--gap)); text-indent: 1.5em; }
p + p:has(br) { text-indent: 0; }`;

/** Tables ruled as typesetters rule them (booktabs): a heavy rule above
 * and below, a light one under the head, none between columns. */
const BOOKTABS = `table { border-top: 1.4px solid var(--fg); border-bottom: 1.4px solid var(--fg); }
thead th { border-bottom: 0.7px solid var(--fg); }`;

export const DESIGNS: Record<DesignId, Design> = {
  // A book's page: an old-style serif, centred small-capital headings, a
  // drop capital opening the text, an asterism between sections, the
  // title at the head of every page but the first.
  book: {
    text: `"EB Garamond", "Garamond Premier Pro", "Adobe Garamond Pro", "Cormorant Garamond", "Libertinus Serif", ` +
      `"Linux Libertine O", "Palatino Linotype", Palatino, P052, "URW Palladio L", "Book Antiqua", Georgia, ${RTL_SERIF}, serif`,
    heading: "",
    code: MONO,
    measure: "33em",
    leading: 1.55,
    gap: "1em",
    paper: { fg: "2A2521", bg: "FFFFFF", link: "7A2E1E" },
    css: `${BOOK_PARAGRAPHS}
${BOOKTABS}
main { font-variant-numeric: oldstyle-nums proportional-nums; }
h1, h2, h3 { font-weight: normal; text-align: center; }
h1 { font-size: 2.1em; font-variant: small-caps; letter-spacing: 0.06em; line-height: 1.15; margin: 0.6em 0 1.5em; }
h1::after { content: ""; display: block; width: 2.5em; margin: 0.5em auto 0; border-top: 1px solid var(--muted); }
h2 { font-size: 1.3em; font-variant: small-caps; letter-spacing: 0.08em; margin-top: 2.3em; }
h3 { font-size: 1.12em; font-style: italic; }
h4, h5, h6 { font-size: 1em; font-weight: normal; font-style: italic; }
h1:not(.title) + p:not(.short)::first-letter, header.title-block + p:not(.short)::first-letter { float: left; font-size: 3.5em; line-height: 0.8; padding: 0.07em 0.08em 0 0; color: var(--link); }
h1:not(.title) + p::first-line, header.title-block + p::first-line { font-variant: small-caps; letter-spacing: 0.04em; }
header.title-block .title { font-size: 2.4em; font-variant: small-caps; letter-spacing: 0.06em; font-weight: normal; }
header.title-block .title::after { content: none; }
.author { font-style: italic; font-size: 1.1em; }
blockquote { margin: 0 2em var(--gap); font-style: italic; }
blockquote em, blockquote i { font-style: normal; }
:not(pre) > code { font-size: 0.8em; }
pre { padding: 0.8em 1em; background: var(--shade); border-radius: 2px; }
th { font-weight: normal; font-variant: small-caps; letter-spacing: 0.05em; }
a { text-decoration: none; border-bottom: 0.5px solid var(--line); }
hr { text-align: center; }
hr::before { content: "*\\2003*\\2003*"; color: var(--muted); }
@page { margin: 24mm 27mm 28mm;
  @top-center { content: var(--runningtitle); font-family: var(--text); font-variant: small-caps; letter-spacing: 0.08em;
    font-size: 9pt; color: var(--muted); } }
@page :first { @top-center { content: none; } @bottom-center { content: none; } }`,
  },

  // A paper as LaTeX sets it: Computer Modern (Latin Modern), the face the
  // formulas are drawn in, so text and mathematics match.
  article: {
    text: `"Latin Modern Roman", "LM Roman 10", "CMU Serif", "Computer Modern Serif", "Computer Modern", ` +
      `Charter, "Bitstream Charter", "Charis SIL", "Iowan Old Style", Georgia, ${RTL_SERIF}, serif`,
    heading: "",
    code: `"Latin Modern Mono", "LM Mono 10", "CMU Typewriter Text", ${MONO}`,
    measure: "36em",
    leading: 1.45,
    gap: "0.9em",
    paper: { fg: "111111", bg: "FFFFFF", link: "1A3D8F" },
    css: `${BOOK_PARAGRAPHS}
${BOOKTABS}
h1 { font-size: 1.55em; font-weight: bold; margin-top: 2em; }
main > h1:first-child { font-size: 2em; font-weight: normal; text-align: center; margin: 0.4em 0 1.3em; }
h2 { font-size: 1.3em; font-weight: bold; margin-top: 1.8em; }
h3 { font-size: 1.12em; font-weight: bold; }
h4, h5, h6 { font-size: 1em; font-weight: bold; }
header.title-block .title { font-size: 2em; font-weight: normal; }
.author { font-size: 1.15em; }
blockquote { margin: 0 2.5em var(--gap); font-size: 0.95em; }
pre { padding: 0.15em 0 0.15em 1.2em; border-left: 0.7px solid var(--line); }
th { font-weight: normal; }
hr { border-top: 0.7px solid var(--fg); width: 40%; margin: 2em auto; }`,
  },

  // A modern report: a grotesque at a generous size, ragged right, tight
  // heavy headings each under a short bar of the accent color.
  modern: {
    text: `Inter, "Source Sans 3", "Source Sans Pro", "IBM Plex Sans", ${RTL_SANS}, "Segoe UI", "Helvetica Neue", Helvetica, Arial, sans-serif`,
    heading: `"Inter Display", Inter, "Source Sans 3", "IBM Plex Sans", ${RTL_SANS}, "Segoe UI", "Helvetica Neue", Helvetica, Arial, sans-serif`,
    code: MONO,
    measure: "40em",
    leading: 1.62,
    gap: "1.05em",
    paper: { fg: "1C2330", bg: "FFFFFF", link: "2F5BD9" },
    css: `h1, h2, h3, h4 { font-weight: 700; letter-spacing: -0.02em; }
h1 { font-size: 2.6em; line-height: 1.08; letter-spacing: -0.03em; margin: 0 0 0.8em; }
h2 { font-size: 1.45em; margin-top: 2.3em; }
h2::before { content: ""; display: block; width: 2em; height: 3px; border-radius: 2px; background: var(--link); margin-bottom: 0.75em; }
h3 { font-size: 1.15em; }
h4, h5, h6 { font-size: 0.8em; text-transform: uppercase; letter-spacing: 0.09em; color: var(--muted); }
header.title-block { text-align: start; }
header.title-block .title { font-size: 3em; }
.subtitle { color: var(--muted); }
.author { font-weight: 600; }
:not(pre) > code { background: var(--shade2); padding: 0.12em 0.35em; border-radius: 4px; }
pre { background: var(--shade); padding: 1em 1.2em; border-radius: 8px; }
pre[data-lang]:not(.drawing)::before { content: attr(data-lang); position: absolute; top: 0.6em; right: 0.9em;
  font-family: var(--text); font-size: 0.72em; letter-spacing: 0.09em; text-transform: uppercase; color: var(--muted); }
blockquote { padding: 0.1em 0 0.1em 1.1em; border-left: 3px solid var(--link); color: var(--muted); }
table { margin-left: 0; font-size: 0.92em; }
thead th { text-align: start; font-size: 0.8em; font-weight: 600; letter-spacing: 0.08em; text-transform: uppercase;
  color: var(--muted); border-bottom: 1.5px solid var(--fg); }
td { border-bottom: 1px solid var(--line); }
li::marker { color: var(--link); }
a { text-decoration: underline; text-decoration-thickness: 1px; text-underline-offset: 0.18em; }
hr { height: 1px; background: var(--line); }
@page { @bottom-center { content: none; }
  @bottom-right { content: counter(page); font-family: var(--text); font-size: 8.5pt; color: var(--muted); } }`,
  },

  // A magazine's page: the text in two justified columns under a thin rule,
  // a heavy grotesque for the headline and each section's head across both
  // columns, a lead paragraph opened by a drop capital, pull quotes.
  magazine: {
    text: `"Source Serif 4", "Source Serif Pro", Charter, "Bitstream Charter", "Iowan Old Style", "Charis SIL", ` +
      `Georgia, "DejaVu Serif", ${RTL_SERIF}, serif`,
    heading: `"Inter Display", Inter, "Source Sans 3", "IBM Plex Sans", ${RTL_SANS}, "Segoe UI", "Helvetica Neue", Helvetica, Arial, sans-serif`,
    code: MONO,
    measure: "64em",
    leading: 1.45,
    gap: "0.85em",
    paper: { fg: "1A1A1A", bg: "FFFFFF", link: "C8102E" },
    css: `${BOOK_PARAGRAPHS}
${BOOKTABS}
main { column-count: 2; column-gap: 2.4em; column-rule: 0.6px solid var(--line); }
/* What spans the page: the title, and each top-level section's head. */
header.title-block, h1 { column-span: all; -webkit-column-span: all; }
/* A column breaks where a page would: not after a heading, not inside a picture or a table. */
h1, h2, h3, h4, h5, h6 { break-after: avoid; break-inside: avoid; }
pre, figure, table, img, .math.display, blockquote { break-inside: avoid; }
h1, h2, h3, h4 { font-weight: 800; letter-spacing: -0.015em; text-align: start; hyphens: none; }
h1 { font-size: 2.3em; line-height: 1.05; letter-spacing: -0.03em; margin: 1.4em 0 0.8em; padding-top: 0.35em;
  border-top: 3px solid var(--fg); }
h2 { font-size: 1.05em; text-transform: uppercase; letter-spacing: 0.06em; color: var(--link); margin: 1.5em 0 0.45em; }
h3 { font-size: 1em; margin: 1.2em 0 0.3em; }
h4, h5, h6 { font-size: 0.95em; font-weight: 600; font-style: italic; font-family: var(--text); }
header.title-block { text-align: start; margin-bottom: 2.2em; padding-bottom: 1.1em; border-bottom: 0.7px solid var(--fg); }
header.title-block .title { font-size: 3.6em; font-weight: 900; line-height: 0.98; letter-spacing: -0.04em;
  border: 0; padding: 0; margin: 0; }
.subtitle { font-size: 1.35em; font-style: italic; line-height: 1.3; margin-top: 0.6em; }
.author { font-family: var(--heading); font-size: 0.8em; font-weight: 700; text-transform: uppercase; letter-spacing: 0.1em;
  color: var(--link); margin-top: 1.1em; }
.date { font-family: var(--heading); font-size: 0.8em; text-transform: uppercase; letter-spacing: 0.1em; }
/* The lead: the first paragraph of a section, larger, opened by a drop
   capital in the headline's face. */
h1:not(.title) + p, header.title-block + p { font-size: 1.12em; line-height: 1.4; }
h1:not(.title) + p:not(.short)::first-letter, header.title-block + p:not(.short)::first-letter { float: left; font-family: var(--heading); font-weight: 900; font-size: 3.4em; line-height: 0.82;
  padding: 0.05em 0.08em 0 0; color: var(--link); }
blockquote { margin: 1.1em 0; padding: 0.55em 0; border-top: 2px solid var(--link); border-bottom: 2px solid var(--link);
  font-family: var(--heading); font-size: 1.2em; font-weight: 600; line-height: 1.3; letter-spacing: -0.01em;
  text-align: start; hyphens: none; }
blockquote p { text-indent: 0; margin: 0; }
pre { white-space: pre-wrap; overflow-wrap: anywhere; font-size: 0.74em; padding: 0.7em 0.9em; background: var(--shade); }
pre.drawing { white-space: pre; }
table { width: 100%; font-size: 0.85em; }
th { text-align: start; font-family: var(--heading); font-size: 0.85em; font-weight: 700; text-transform: uppercase;
  letter-spacing: 0.06em; }
li::marker { color: var(--link); }
a { color: var(--link); }
hr { text-align: center; margin: 1.4em 0; }
hr::before { content: "\\25A0"; color: var(--link); font-size: 0.7em; }
@media screen and (max-width: 46em) { main { column-count: 1; } }
@media print { main { font-size: 0.86em; } }
@page { margin: 18mm 16mm 20mm;
  @top-left { content: var(--runningtitle); font-family: var(--heading); font-size: 7.5pt; font-weight: 700;
    text-transform: uppercase; letter-spacing: 0.12em; color: var(--muted); }
  @bottom-center { content: none; }
  @bottom-right { content: counter(page); font-family: var(--heading); font-size: 8pt; font-weight: 700; color: var(--fg); } }
@page :first { @top-left { content: none; } }`,
  },
};

/** The design a style names; an earlier version's "document" is the
 * article. */
export function designFor(style: string): Design {
  return DESIGNS[(style === "document" ? "article" : style) as DesignId] ?? DESIGNS.article;
}
