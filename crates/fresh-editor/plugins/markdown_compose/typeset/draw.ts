/**
 * Lines as what a page draws: glyphs, the backgrounds and rules under and
 * through them, pictures, and the places a click follows a link.
 */

import type { Line } from "./paragraph.ts";
import type { Attrs } from "./text.ts";

/** A line of a column (or across the page): its height, the space before
 * it (left out at the top of a column), whether a column may begin with
 * it, and what it draws, in points from its top left. */
export type FlowLine = {
  h: number;
  before: number;
  canBreak: boolean;
  /** Across every column (a magazine's headline). */
  span?: boolean;
  /** The next line goes with it to the next column (a heading). */
  keep?: boolean;
  items: TypesetItem[];
  /** Bars beside the line down its whole height and, with `before`, the
   * space above it too: a block quote's rule, a code block's shading. */
  bars?: { x: number; w: number; color: string; before: boolean }[];
  /** A heading: its entry in the PDF's outline. */
  outline?: { title: string; level: number };
  /** Its text's baseline, from its top. */
  base?: number;
};

/** Draws `line` with its left at `x` and its baseline at `y`. */
export function drawLine(line: Line, x: number, y: number, out: TypesetItem[]): void {
  // Backgrounds first, a span's in one piece across its words.
  for (const g of groups(line, (a) => (a.back ? a : null))) {
    const pad = g.a.size * 0.18;
    out.push({ t: "rect", x: x + g.x - pad, y: y - g.a.size * 0.82, w: g.w + 2 * pad, h: g.a.size * 1.1, color: g.a.back! });
  }
  for (const p of line.pieces) {
    if (p.kind === "text") {
      out.push({ t: "glyphs", font: p.font, size: p.size, x: x + p.x, y: y - (p.a.rise ?? 0), color: p.a.color, text: p.text, end: p.end, glyphs: p.glyphs });
    } else {
      const top = p.a.object!.align === "middle" ? y - p.a.size * 0.3 - p.h / 2 : y - p.h;
      out.push({ t: "image", x: x + p.x, y: top, w: p.w, h: p.h, image: p.a.object!.image });
    }
  }
  for (const g of groups(line, (a) => (a.underline ? a.href ?? a : null))) {
    const t = Math.max(0.4, g.a.size * 0.055);
    out.push({ t: "rect", x: x + g.x, y: y + g.a.size * 0.13, w: g.w, h: t, color: g.a.underline! });
  }
  for (const g of groups(line, (a) => (a.strike ? a : null))) {
    const t = Math.max(0.4, g.a.size * 0.055);
    out.push({ t: "rect", x: x + g.x, y: y - g.a.size * 0.3, w: g.w, h: t, color: g.a.color });
  }
  for (const g of groups(line, (a) => a.href ?? null)) {
    out.push({ t: "link", x: x + g.x, y: y - g.a.size * 0.9, w: g.w, h: g.a.size * 1.2, href: g.a.href! });
  }
}

/** Runs of pieces side by side that `key` puts together (one link, one
 * code span): where each starts and how wide it is. */
function groups(line: Line, key: (a: Attrs) => unknown): { x: number; w: number; a: Attrs }[] {
  const out: { x: number; w: number; a: Attrs; k: unknown }[] = [];
  for (const p of line.pieces) {
    const k = key(p.a);
    if (k === null) continue;
    const last = out[out.length - 1];
    // Joined when nothing but white space is between them.
    if (last && last.k === k && p.x >= last.x + last.w - 0.01 && p.x - (last.x + last.w) < p.a.size * 1.2) {
      last.w = p.x + p.w - last.x;
    } else {
      out.push({ x: p.x, w: p.w, a: p.a, k });
    }
  }
  return out;
}

/** Text lines as flow lines `size` × `leading` tall (taller for what
 * rises above or hangs below that), each `x(i)` from the left. `primary`:
 * the ascent and descent (ems) the leading centres. */
export function textLines(
  lines: Line[], o: { size: number; leading: number; x: (i: number) => number; primary: { ascent: number; descent: number } },
): FlowLine[] {
  const lead = o.size * o.leading;
  const a0 = o.primary.ascent * o.size;
  const d0 = -o.primary.descent * o.size;
  return lines.map((line, i) => {
    let base = (lead - (a0 + d0)) / 2 + a0;
    let h = lead;
    if (line.ascent > base) {
      h += line.ascent - base;
      base = line.ascent;
    }
    if (line.descent > h - base) h = base + line.descent;
    const items: TypesetItem[] = [];
    drawLine(line, o.x(i), base, items);
    return { h, before: 0, canBreak: true, items, base };
  });
}

/** `items` moved by `dx`, `dy`. */
export function moved(items: TypesetItem[], dx: number, dy: number): TypesetItem[] {
  return items.map((it) => {
    switch (it.t) {
      case "anchor": return { ...it, y: it.y + dy };
      default: return { ...it, x: it.x + dx, y: it.y + dy };
    }
  });
}
