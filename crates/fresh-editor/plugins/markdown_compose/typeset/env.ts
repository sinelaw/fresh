/**
 * What laying out a block needs once the text is measured: the spec, the
 * measurements, the column's and the page's widths, and the helpers every
 * block uses.
 */

import type { Spec } from "./design.ts";
import type { FlowLine } from "./draw.ts";
import type { Line, Piece } from "./paragraph.ts";
import type { Attrs, Collector, Measured } from "./text.ts";

/** Insets from a column's start and end sides (points): a list item's, a
 * quote's. */
export type Box = { start: number; end: number };

/** A block laid out: its lines, and the space it wants before and after
 * it. `glued`: its first line stays with the text before it (a figure
 * with the line that introduces it). `prose`: it ends in running text,
 * which may introduce what follows; after anything else (a table, a
 * code block, another figure) a glued block may begin a page. */
export type Laid = { lines: FlowLine[]; before: number; after: number; glued?: boolean; prose?: boolean };

/** A block's layout, once the text is measured, in a box of a column. */
export type Prep = (env: Env, box: Box) => Laid;

/** Glyphs for numbers (line numbers, page numbers): the digits in a
 * look, measured once and set side by side. */
export type Digits = { id: number; attrs: Attrs };

export function digits(c: Collector, attrs: Attrs): Digits {
  return { id: c.para([{ text: "0123456789", attrs }], { dir: "ltr" }), attrs };
}

export class Env {
  readonly spec: Spec;
  readonly m: Measured;
  readonly dir: "ltr" | "rtl";
  /** A column's width and the page's text width. */
  readonly col: number;
  readonly full: number;
  /** A column's height: the tallest a picture may be. */
  readonly colH: number;
  /** A character's width in the code face at the body's size. */
  readonly ch: number;

  constructor(spec: Spec, m: Measured, dir: "ltr" | "rtl", col: number, full: number, colH: number, ch: number) {
    this.spec = spec;
    this.m = m;
    this.dir = dir;
    this.col = col;
    this.full = full;
    this.colH = colH;
    this.ch = ch;
  }

  /** `n` of the spec's units: ems of the body, or characters in the
   * terminal style. */
  unit(n: number): number {
    return this.spec.terminal ? n * this.ch : n * this.spec.body;
  }

  /** Where a box's content starts from the column's left, and how wide it
   * is, in a line `W` wide. */
  left(box: Box): number {
    return this.dir === "rtl" ? box.end : box.start;
  }

  inner(box: Box, W: number): number {
    return Math.max(10, W - box.start - box.end);
  }

  /** `x` (from the start side, `w` wide) as from the left of a line `W` wide. */
  side(x: number, w: number, W: number): number {
    return this.dir === "rtl" ? W - x - w : x;
  }

  /** The ascent and descent (ems) of a paragraph's first face: what its
   * leading centres. */
  primary(id: number): { ascent: number; descent: number } {
    const run = this.m.para(id).p.segments.find((s) => s.runs.length > 0)?.runs[0];
    const f = run ? this.m.font(run.font) : this.m.font(-1);
    return { ascent: f.ascent, descent: f.descent };
  }

  /** `text`, of digits and anything else in `d`'s first digit's face, as a
   * line: a number, set without a measure of its own. */
  number(d: Digits, text: string): Line {
    const { p } = this.m.para(d.id);
    const run = p.segments[0]?.runs[0];
    if (!run) return { pieces: [], ascent: 0, descent: 0, rtl: false, width: 0 };
    const glyph = new Map<string, [number, number]>();
    for (const g of run.glyphs) glyph.set(run.text[g[4]], [g[0], g[1]]);
    const glyphs: [number, number, number, number, number][] = [];
    let w = 0;
    for (let k = 0; k < text.length; k++) {
      const g = glyph.get(text[k]) ?? glyph.get("0")!;
      glyphs.push([g[0], g[1], 0, 0, k]);
      w += g[1] * d.attrs.size;
    }
    const f = this.m.font(run.font);
    const piece: Piece = { kind: "text", x: 0, w, font: run.font, size: d.attrs.size, text, glyphs, a: d.attrs };
    return { pieces: [piece], ascent: f.ascent * d.attrs.size, descent: -f.descent * d.attrs.size, rtl: false, width: w };
  }
}

/** `line`'s content moved down by `dy` within it, the line made `dy`
 * taller. */
export function padTop(line: FlowLine, dy: number): void {
  if (dy === 0) return;
  line.h += dy;
  if (line.base !== undefined) line.base += dy;
  line.items = line.items.map((it) => ({ ...it, y: it.y + dy }));
}

/** A line with nothing on it, `h` tall: an empty line of code. */
export const EMPTY_LINE: Line = { pieces: [], ascent: 0, descent: 0, rtl: false, width: 0 };

/** Laid blocks one after another, the space between two the larger each
 * asks for (none between paragraphs marked `flush`). */
export function sequence(parts: { laid: Laid; flush?: boolean }[]): Laid {
  const lines: FlowLine[] = [];
  let before = 0;
  let after = 0;
  let glued: boolean | undefined;
  let prose: boolean | undefined;
  for (const { laid, flush } of parts) {
    if (laid.lines.length === 0) continue;
    if (lines.length === 0) {
      before = laid.before;
      glued = laid.glued;
    } else {
      laid.lines[0].before = flush ? 0 : Math.max(after, laid.before);
      if (laid.glued && prose) laid.lines[0].canBreak = false;
    }
    for (const one of laid.lines) lines.push(one);
    after = laid.after;
    prose = laid.prose;
  }
  return { lines, before, after, glued, prose };
}
