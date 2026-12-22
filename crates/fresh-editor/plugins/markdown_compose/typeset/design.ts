/**
 * The typeset page's designs as data: what `page_designs.ts` says in CSS
 * for the HTML page, said here in points for the editor's own layout — the
 * page and its margins, the faces, sizes and leading, the headings, the
 * ornaments, where the page number goes.
 *
 * The faces are the designs' own stacks (and the dialog's choice before
 * them), so the PDF and the HTML page look for the same fonts; the colors
 * are the HTML page's (`pagePalette`).
 */

import { CODE_FONTS, pagePalette, printSize, TEXT_FONTS, type PagePalette, type PageOptions } from "../export.ts";
import { designFor } from "../page_designs.ts";

/** One of the page's three faces. */
export type Face = "text" | "heading" | "code";

/** How a heading, or a line of the title block, is set. Sizes are of the
 * body's; space before and after is of the heading's own size, as CSS's
 * `em` is. */
export type HeadStyle = {
  face: Face;
  size: number;
  weight: number;
  italic?: boolean;
  smcp?: boolean;
  upper?: boolean;
  /** Letter spacing, ems. */
  track?: number;
  color: string;
  align: "start" | "center";
  before: number;
  after: number;
  leading: number;
  /** A short bar above it (`w` ems wide, `h` points tall). */
  bar?: { w: number; h: number; color: string };
  /** A rule above it across the column (`h` points), `pad` ems above the text. */
  rule?: { h: number; color: string; pad: number };
  /** A short centered rule under it, `w` ems wide. */
  ornament?: { w: number; color: string };
};

export type Spec = {
  /** The compose view's page: one monospace face, framed code. */
  terminal: boolean;
  page: { w: number; h: number };
  margin: { top: number; side: number; bottom: number };
  /** The text block's widest (points), the page's margins widened to it. */
  measure: number;
  /** The body's size (points), its leading, the space between blocks
   * (points), and a following paragraph's first-line indent (points; 0: a
   * blank line between paragraphs instead). */
  body: number;
  leading: number;
  gap: number;
  indent: number;
  justify: boolean;
  hyphenate: boolean;
  columns: number;
  columnGap: number;
  /** The rule between columns' color, or none. */
  columnRule: string | null;
  families: Record<Face, string[]>;
  ink: PagePalette;
  /** `h1`…`h6`. */
  headings: HeadStyle[];
  /** The first heading of a paper set apart (the article's centred title). */
  firstHeading?: HeadStyle;
  /** The title block: title, subtitle, author, date. */
  title: { title: HeadStyle; subtitle: HeadStyle; author: HeadStyle; date: HeadStyle; align: "start" | "center";
    after: number; rule?: { h: number; color: string; pad: number } };
  /** The first paragraph after a section's heading: a drop capital `lines`
   * tall, and the paragraph's own size (× body) and leading. */
  dropCap: null | { face: Face; weight: number; color: string; lines: number; size: number; leading: number };
  quote: { kind: "indent" | "bar" | "pull"; inset: number; size: number; italic: boolean; color: string;
    face: Face; weight: number; bar?: { w: number; color: string; pad: number } };
  code: { size: number; leading: number; pad: number; back: string | null; rule: string | null; label: boolean };
  inlineCode: { size: number; back: string | null };
  table: { kind: "booktabs" | "modern" | "box"; size: number; align: "center" | "start" | "full";
    head: { face: Face; weight: number; smcp?: boolean; upper?: boolean; size: number; color: string; track?: number } };
  hr: "asterism" | "rule" | "line" | "square" | "chars";
  link: { color: string; underline: string | null };
  list: { indent: number; marker: string };
  /** The page number, and the title at the head of pages after the first. */
  folio: null | { align: "center" | "end"; face: Face; weight: number; size: number; color: string; first: boolean };
  running: null | { align: "center" | "start"; face: Face; weight: number; size: number; color: string;
    smcp?: boolean; upper?: boolean; track?: number };
};

const MM = 72 / 25.4;
/** A4, in points. */
export const A4 = { w: 210 * MM, h: 297 * MM };

/** The families of a CSS font stack, best first, quotes taken off. */
export function families(stack: string): string[] {
  return stack.split(",").map((f) => f.trim().replace(/^["']|["']$/g, "")).filter((f) => f !== "");
}

/** The dialog's face, if one was chosen, before `stack`'s. */
function chosen(name: string, stack: string): string[] {
  const n = name.replace(/["'\\;{}<>]/g, "").trim();
  return n === "" ? families(stack) : [n, ...families(stack)];
}

const head = (h: Partial<HeadStyle> & { size: number }, ink: PagePalette): HeadStyle => ({
  face: "heading", weight: 700, color: ink.fg, align: "start", before: 1.8, after: 0.6, leading: 1.2, ...h,
});

/** The spec of `opts`' page. */
export function specFor(opts: PageOptions): Spec {
  const ink = pagePalette(opts);
  const px = opts.fonts && opts.fonts.size > 0 ? opts.fonts.size : 16;
  const style = opts.style === "document" || opts.style === undefined ? "article" : opts.style;
  const joined = opts.joined === true;
  if (style === "terminal") return terminalSpec(opts, ink, px);
  const design = designFor(style);
  const text = chosen(opts.fonts?.text ?? "", design.text);
  // A style's own heading face stays when a text face is chosen, that face
  // behind it for what it lacks (the HTML page's rule).
  const heading = design.heading === "" ? text : [...new Set([...families(design.heading), ...text])];
  const code = chosen(opts.fonts?.code ?? "", design.code);
  // A page is printed smaller than a screen shows it: 16px reads as a
  // book's 11 points.
  const k = px / 16;
  const base: Spec = {
    terminal: false,
    page: A4,
    margin: { top: 24 * MM, side: 22 * MM, bottom: 26 * MM },
    measure: 0,
    body: 10.5 * k,
    leading: design.leading,
    gap: 0,
    indent: 0,
    justify: true,
    hyphenate: true,
    columns: 1,
    columnGap: 0,
    columnRule: null,
    families: { text, heading, code },
    ink,
    headings: [],
    title: {
      title: head({ size: 2, face: "heading", weight: 400, align: "center", before: 0, after: 0 }, ink),
      subtitle: head({ size: 1.2, face: "text", weight: 400, align: "center", before: 0.5, after: 0 }, ink),
      author: head({ size: 1, face: "text", weight: 400, align: "center", before: 1.2, after: 0 }, ink),
      date: head({ size: 1, face: "text", weight: 400, align: "center", before: 0.5, after: 0, color: ink.muted }, ink),
      align: "center",
      after: 2.6,
    },
    dropCap: null,
    quote: { kind: "indent", inset: 2, size: 1, italic: false, color: ink.fg, face: "text", weight: 400 },
    code: { size: 0.82, leading: 1.5, pad: 0, back: null, rule: null, label: false },
    inlineCode: { size: 0.85, back: null },
    table: { kind: "booktabs", size: 1, align: "center", head: { face: "text", weight: 700, size: 1, color: ink.fg } },
    hr: "rule",
    link: { color: ink.link, underline: null },
    list: { indent: 1.5, marker: ink.fg },
    folio: { align: "center", face: "text", weight: 400, size: 9, color: ink.muted, first: true },
    running: null,
  };
  const s = (() => {
    switch (style) {
      case "book": return book(base, ink, k);
      case "modern": return modern(base, ink, k);
      case "magazine": return magazine(base, ink, k);
      default: return article(base, ink, k);
    }
  })();
  if (joined) {
    // Letters that join are not spaced apart, nor set as a drop capital.
    s.dropCap = null;
    const plain = (h: HeadStyle): HeadStyle => ({ ...h, track: 0, smcp: false });
    s.headings = s.headings.map(plain);
    s.title = { ...s.title, title: plain(s.title.title), author: plain(s.title.author), date: plain(s.title.date) };
  }
  return s;
}

/** Paragraphs as a book sets them: justified, hyphenated, a following
 * paragraph's first line indented rather than a blank line before it. */
function indented(s: Spec): Spec {
  return { ...s, justify: true, hyphenate: true, indent: 1.5 * s.body, gap: s.body };
}

function book(base: Spec, ink: PagePalette, k: number): Spec {
  const body = 11 * k;
  const s = indented({ ...base, body, margin: { top: 24 * MM, side: 27 * MM, bottom: 28 * MM }, measure: 33 * body });
  const h = (x: Partial<HeadStyle> & { size: number }) => head({ face: "heading", weight: 400, align: "center", ...x }, ink);
  return {
    ...s,
    headings: [
      h({ size: 2.1, smcp: true, track: 0.06, before: 0.6, after: 1.5, leading: 1.15, ornament: { w: 2.5, color: ink.muted } }),
      h({ size: 1.3, smcp: true, track: 0.08, before: 2.3, after: 0.6 }),
      h({ size: 1.12, italic: true }),
      h({ size: 1, italic: true }), h({ size: 1, italic: true }), h({ size: 1, italic: true }),
    ],
    title: {
      ...s.title,
      title: { ...s.title.title, size: 2.4, smcp: true, track: 0.06 },
      author: { ...s.title.author, italic: true, size: 1.1 },
    },
    dropCap: { face: "heading", weight: 400, color: ink.link, lines: 3, size: 1, leading: s.leading },
    quote: { kind: "indent", inset: 2, size: 1, italic: true, color: ink.fg, face: "text", weight: 400 },
    code: { size: 0.82, leading: 1.5, pad: 0.8, back: ink.shade, rule: null, label: false },
    inlineCode: { size: 0.8, back: null },
    table: { kind: "booktabs", size: 1, align: "center", head: { face: "text", weight: 400, smcp: true, size: 1, color: ink.fg, track: 0.05 } },
    hr: "asterism",
    link: { color: ink.fg, underline: ink.line },
    folio: { align: "center", face: "text", weight: 400, size: 9, color: ink.muted, first: false },
    running: { align: "center", face: "text", weight: 400, size: 9, color: ink.muted, smcp: true, track: 0.08 },
  };
}

function article(base: Spec, ink: PagePalette, k: number): Spec {
  const body = 10.5 * k;
  const s = indented({ ...base, body, measure: 36 * body });
  const h = (x: Partial<HeadStyle> & { size: number }) => head({ face: "heading", weight: 700, ...x }, ink);
  return {
    ...s,
    headings: [h({ size: 1.55, before: 2 }), h({ size: 1.3 }), h({ size: 1.12 }), h({ size: 1 }), h({ size: 1 }), h({ size: 1 })],
    firstHeading: h({ size: 2, weight: 400, align: "center", before: 0.4, after: 1.3 }),
    title: { ...s.title, author: { ...s.title.author, size: 1.15 } },
    quote: { kind: "indent", inset: 2.5, size: 0.95, italic: false, color: ink.fg, face: "text", weight: 400 },
    code: { size: 0.82, leading: 1.5, pad: 0.15, back: null, rule: ink.line, label: false },
    table: { ...s.table, head: { face: "text", weight: 400, size: 1, color: ink.fg } },
    hr: "rule",
    link: { color: ink.link, underline: null },
  };
}

function modern(base: Spec, ink: PagePalette, k: number): Spec {
  const body = 10.5 * k;
  const s: Spec = { ...base, body, justify: false, hyphenate: false, gap: 1.05 * body, measure: 40 * body };
  const h = (x: Partial<HeadStyle> & { size: number }) => head({ face: "heading", weight: 700, track: -0.02, ...x }, ink);
  const small = h({ size: 0.8, upper: true, track: 0.09, color: ink.muted });
  return {
    ...s,
    headings: [
      h({ size: 2.6, leading: 1.08, track: -0.03, before: 0, after: 0.8 }),
      h({ size: 1.45, before: 2.3, bar: { w: 2, h: 3, color: ink.link } }),
      h({ size: 1.15 }),
      small, small, small,
    ],
    title: {
      ...s.title,
      align: "start",
      title: { ...s.title.title, face: "heading", size: 3, weight: 700, align: "start", track: -0.03, leading: 1.08 },
      subtitle: { ...s.title.subtitle, align: "start", color: ink.muted },
      author: { ...s.title.author, align: "start", weight: 600 },
      date: { ...s.title.date, align: "start" },
    },
    quote: { kind: "bar", inset: 1.1, size: 1, italic: false, color: ink.muted, face: "text", weight: 400,
      bar: { w: 3, color: ink.link, pad: 0.1 } },
    code: { size: 0.82, leading: 1.5, pad: 1.1, back: ink.shade, rule: null, label: true },
    inlineCode: { size: 0.85, back: ink.shade2 },
    table: { kind: "modern", size: 0.92, align: "start",
      head: { face: "text", weight: 600, upper: true, size: 0.8, color: ink.muted, track: 0.08 } },
    hr: "line",
    link: { color: ink.link, underline: ink.link },
    list: { indent: 1.5, marker: ink.link },
    folio: { align: "end", face: "text", weight: 400, size: 8.5, color: ink.muted, first: true },
  };
}

function magazine(base: Spec, ink: PagePalette, k: number): Spec {
  const body = 9.4 * k;
  const s = indented({ ...base, body, margin: { top: 18 * MM, side: 16 * MM, bottom: 20 * MM }, columns: 2,
    columnGap: 2.4 * body, columnRule: ink.line });
  const h = (x: Partial<HeadStyle> & { size: number }) => head({ face: "heading", weight: 800, track: -0.015, ...x }, ink);
  return {
    ...s,
    gap: 0.85 * body,
    headings: [
      h({ size: 2.3, leading: 1.05, track: -0.03, before: 1.4, after: 0.8, rule: { h: 2.25, color: ink.fg, pad: 0.35 } }),
      h({ size: 1.05, upper: true, track: 0.06, color: ink.link, before: 1.5, after: 0.45 }),
      h({ size: 1, before: 1.2, after: 0.3 }),
      h({ size: 0.95, face: "text", weight: 600, italic: true }),
      h({ size: 0.95, face: "text", weight: 600, italic: true }),
      h({ size: 0.95, face: "text", weight: 600, italic: true }),
    ],
    title: {
      align: "start",
      title: h({ size: 3.6, weight: 900, leading: 0.98, track: -0.04, before: 0, after: 0 }),
      subtitle: head({ size: 1.35, face: "text", weight: 400, italic: true, leading: 1.3, before: 0.6, after: 0 }, ink),
      author: head({ size: 0.8, face: "heading", weight: 700, upper: true, track: 0.1, color: ink.link, before: 1.1, after: 0 }, ink),
      date: head({ size: 0.8, face: "heading", weight: 400, upper: true, track: 0.1, color: ink.muted, before: 0.4, after: 0 }, ink),
      after: 2.2,
      rule: { h: 0.55, color: ink.fg, pad: 1.1 },
    },
    dropCap: { face: "heading", weight: 900, color: ink.link, lines: 3, size: 1.12, leading: 1.4 },
    quote: { kind: "pull", inset: 0, size: 1.2, italic: false, color: ink.fg, face: "heading", weight: 600,
      bar: { w: 1.5, color: ink.link, pad: 0.55 } },
    code: { size: 0.74, leading: 1.45, pad: 0.8, back: ink.shade, rule: null, label: false },
    table: { kind: "booktabs", size: 0.85, align: "full",
      head: { face: "heading", weight: 700, upper: true, size: 0.85, color: ink.fg, track: 0.06 } },
    hr: "square",
    link: { color: ink.link, underline: null },
    list: { indent: 1.5, marker: ink.link },
    folio: { align: "end", face: "heading", weight: 700, size: 8, color: ink.fg, first: true },
    running: { align: "start", face: "heading", weight: 700, size: 7.5, color: ink.muted, upper: true, track: 0.12 },
  };
}

/** The compose view's page: everything in one monospace face at one size,
 * `columns` of it wide, headings told apart by color. */
function terminalSpec(opts: PageOptions, ink: PagePalette, px: number): Spec {
  const columns = Math.max(20, opts.columns ?? 80);
  const body = printSize(px, columns) * 0.75;
  const code = chosen(opts.fonts?.code ?? "", CODE_FONTS);
  const text = (opts.fonts?.text ?? "").trim() !== "" ? chosen(opts.fonts!.text, TEXT_FONTS) : code;
  const h = (level: number): HeadStyle => ({
    face: "code", size: 1, weight: level === 6 ? 400 : 700, italic: level >= 4, color: ink.headings[level - 1],
    align: "start", before: 0, after: 1.3, leading: 1.3,
  });
  const line = (x: Partial<HeadStyle>): HeadStyle => ({ ...h(6), weight: 400, italic: false, color: ink.fg, after: 0, ...x });
  return {
    terminal: true,
    page: A4,
    margin: { top: 18 * MM, side: 16 * MM, bottom: 18 * MM },
    measure: 0,
    body,
    leading: 1.3,
    gap: 1.3 * body,
    indent: 0,
    justify: false,
    hyphenate: false,
    columns: 1,
    columnGap: 0,
    columnRule: null,
    families: { text, heading: text, code },
    ink,
    headings: [1, 2, 3, 4, 5, 6].map(h),
    title: {
      title: h(1), subtitle: line({ italic: true }), author: line({ color: ink.muted }), date: line({ color: ink.muted }),
      align: "start", after: 1.3,
    },
    dropCap: null,
    quote: { kind: "bar", inset: 2, size: 1, italic: false, color: ink.fg, face: "code", weight: 400,
      bar: { w: 0.5, color: ink.muted, pad: 0 } },
    code: { size: 1, leading: 1.15, pad: 0, back: null, rule: null, label: false },
    inlineCode: { size: 1, back: ink.shade2 },
    table: { kind: "box", size: 1, align: "start", head: { face: "code", weight: 700, size: 1, color: ink.fg } },
    hr: "chars",
    link: { color: ink.link, underline: ink.link },
    list: { indent: 2, marker: ink.fg },
    folio: null,
    running: null,
  };
}
