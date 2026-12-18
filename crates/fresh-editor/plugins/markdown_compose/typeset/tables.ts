/**
 * Tables: columns as wide as their cells want where the page has room,
 * shared out by what each wants beyond its widest word where it hasn't;
 * ruled as the design rules them (booktabs, or a light rule under each
 * row); drawn in box-drawing lines in the terminal style.
 */

import { type Align, type Inline, plainText } from "../export.ts";
import { type Ctx, type Doc, paraDir } from "./context.ts";
import { rowLines } from "./code.ts";
import { textLines, type FlowLine } from "./draw.ts";
import type { Laid, Prep } from "./env.ts";
import { inlineSpans } from "./inline.ts";
import { setParagraph, widths } from "./paragraph.ts";
import { boxTable } from "./terminal.ts";
import type { Look, Span } from "./text.ts";

/** Columns' widths, for room `room`: what each wants, or its widest word
 * and a share of what is left. */
export function columnWidths(want: number[], least: number[], room: number, fill: boolean): number[] {
  const natural = want.reduce((s, w) => s + w, 0);
  if (natural <= room) return fill && natural > 0 ? want.map((w) => w * room / natural) : want;
  const min = least.reduce((s, w) => s + w, 0);
  if (min >= room) return least.map((w) => w * room / Math.max(1, min));
  const k = (room - min) / Math.max(1e-6, natural - min);
  return want.map((w, i) => least[i] + (w - least[i]) * k);
}

export function prepareTable(b: { align: Align[]; head: Inline[][]; rows: Inline[][][] }, doc: Doc, ctx: Ctx): Prep {
  const spec = doc.spec;
  if (spec.table.kind === "box") {
    const look: Look = { face: "code", size: spec.body, color: spec.ink.fg };
    const ids = boxTable(b.align, b.head, b.rows).map((row) => doc.c.para(row.filter((p) => p.text !== "").map((p): Span => ({
      text: p.text, attrs: p.bold ? { ...look, weight: 700 } : look,
    })), { dir: "ltr" }));
    return (env, box): Laid => {
      const lines = rowLines(env, ids, spec.body, spec.code.leading, env.left(box));
      lines.forEach((l, i) => (l.canBreak = i === 0 || (lines.length > 10 && i >= 4 && lines.length - i >= 3)));
      return { lines, before: 0, after: spec.gap, glued: true };
    };
  }
  const t = spec.table;
  const size = ctx.look.size * t.size;
  const body: Look = { ...ctx.look, size };
  const headLook: Look = { ...ctx.look, face: t.head.face, weight: t.head.weight, smcp: t.head.smcp, upper: t.head.upper,
    track: t.head.track, size: ctx.look.size * t.head.size * t.size, color: t.head.color, italic: false };
  const n = b.head.length;
  const cell = (c: Inline[], look: Look) => doc.c.para(inlineSpans(c, look, doc), { lang: doc.lang, dir: paraDir(plainText(c), doc) });
  const head = b.head.map((c) => cell(c, headLook));
  const rows = b.rows.map((r) => Array.from({ length: n }, (_, k) => cell(r[k] ?? [], body)));
  return (env, box): Laid => {
    const inner = env.inner(box, env.col);
    const padH = 0.9 * size;
    const padV = 0.35 * size;
    const all = [head, ...rows];
    const want = Array.from({ length: n }, (_, k) => all.reduce((most, r) => Math.max(most, widths(env.m, r[k]).natural), -Infinity) + 2 * padH);
    const least = Array.from({ length: n }, (_, k) => all.reduce((most, r) => Math.max(most, widths(env.m, r[k]).least), -Infinity) + 2 * padH);
    const cols = columnWidths(want, least, inner, t.align === "full");
    const tableW = cols.reduce((s, w) => s + w, 0);
    const rtl = env.dir === "rtl";
    // Where the table starts, and each column, from the left.
    const at = t.align === "center" ? (inner - tableW) / 2 : rtl ? inner - tableW : 0;
    const xs: number[] = [];
    let x = env.left(box) + at;
    for (let k = 0; k < n; k++) {
      const j = rtl ? n - 1 - k : k;
      xs[j] = x;
      x += cols[j];
    }
    const alignOf = (k: number, isHead: boolean): "start" | "center" | "end" => {
      const a = b.align[k];
      if (a === "center") return "center";
      if (a === "left") return rtl ? "end" : "start";
      if (a === "right") return rtl ? "start" : "end";
      return isHead && t.align === "center" ? "center" : "start";
    };
    const heavy = 1.05;
    const light = 0.5;
    const lines: FlowLine[] = all.map((row, r) => {
      const isHead = r === 0;
      const cells = row.map((id, k) => {
        const set = setParagraph(env.m, id, { width: () => cols[k] - 2 * padH, justify: false, align: alignOf(k, isHead), maxObject: cols[k] - 2 * padH });
        return textLines(set, { size: isHead ? headLook.size : size, leading: 1.35, x: () => xs[k] + padH, primary: env.primary(id) });
      });
      const h = Math.max(size * 1.35, ...cells.map((c) => c.reduce((s, l) => s + l.h, 0))) + 2 * padV;
      const items: TypesetItem[] = [];
      cells.forEach((c) => {
        let y = padV;
        for (const l of c) {
          for (const it of l.items) items.push({ ...it, y: it.y + y });
          y += l.h;
        }
      });
      const left = xs[rtl ? n - 1 : 0] ?? env.left(box);
      const rule = (y: number, th: number, color: string) => items.push({ t: "rect", x: left, y, w: tableW, h: th, color });
      if (t.kind === "booktabs") {
        if (isHead) rule(0, heavy, spec.ink.fg);
        if (isHead) rule(h - light, light, spec.ink.fg);
        if (r === all.length - 1) rule(h - heavy, heavy, spec.ink.fg);
      } else if (isHead) {
        rule(h - 1.1, 1.1, spec.ink.fg);
      } else {
        rule(h - 0.75, 0.75, spec.ink.line);
      }
      return { h, before: 0, canBreak: true, items };
    });
    // The head stays with the first row; a short table stays whole.
    lines.forEach((l, i) => (l.canBreak = i === 0 || (lines.length > 6 && i >= 2 && lines.length - i >= 2)));
    return { lines, before: 0, after: spec.gap || spec.body, glued: true };
  };
}
