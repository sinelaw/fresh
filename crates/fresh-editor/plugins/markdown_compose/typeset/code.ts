/**
 * Code and pictures: a fenced block as the design sets code (shaded,
 * ruled, framed in the terminal style), what a program drew of a block
 * (a picture, or text drawn in characters), display math, images on their
 * own, and a whole file as a listing under line numbers.
 */

import { drawKey, type Listing } from "../export.ts";
import type { Ctx, Doc } from "./context.ts";
import { drawLine, textLines, type FlowLine } from "./draw.ts";
import { digits, EMPTY_LINE, padTop, type Env, type Laid, type Prep } from "./env.ts";
import { objectSize, oneLine, setParagraph, widths } from "./paragraph.ts";
import { formulaSpans } from "./inline.ts";
import type { Attrs, Look, Span } from "./text.ts";
import { framedRows, type Row } from "./terminal.ts";

/** `line` with its tabs as spaces, to stops every `tab` columns, from
 * column `col`. */
export function expandTabs(line: string, tab = 4, col = 0): string {
  if (!line.includes("\t")) return line;
  let out = "";
  for (const ch of line) {
    if (ch === "\t") {
      const n = tab - ((col + out.length) % tab);
      out += " ".repeat(n);
    } else {
      out += ch;
    }
  }
  return out;
}

/** A fenced block: what a program drew of it, else its code. */
export function prepareCode(lang: string, source: string, doc: Doc, ctx: Ctx): Prep {
  const d = lang !== "" ? doc.drawings.get(drawKey(lang, source, false)) : undefined;
  if (d?.kind === "picture") return prepareDrawing({ image: doc.c.image(d.src), w: d.width * doc.drawingScale, h: d.height * doc.drawingScale }, doc, ctx);
  if (d?.kind === "text") return prepareTextDrawing(d.text, d.title ?? lang, doc, ctx);
  return prepareSource(source, lang, doc, ctx);
}

/** Display math: its drawing, else its source as code. */
export function prepareMath(source: string, doc: Doc, ctx: Ctx): Prep {
  const d = doc.drawings.get(drawKey("math", source, false));
  if (d?.kind === "picture") {
    const fig = prepareDrawing({ image: doc.c.image(d.src), w: d.width * doc.drawingScale, h: d.height * doc.drawingScale }, doc, ctx);
    const space = 1.1 * doc.spec.body;
    return (env, box) => {
      const laid = fig(env, box);
      return { ...laid, before: Math.max(laid.before, space), after: Math.max(laid.after, space) };
    };
  }
  if (d?.kind === "text") return prepareTextDrawing(d.text, d.title ?? "math", doc, ctx);
  const spans = formulaSpans(source, ctx.look);
  return spans ? prepareFormula(spans, doc, ctx) : prepareSource(source, "", doc, ctx);
}

/** A formula no program drew, set as text on lines of its own: centred
 * (at the start in the terminal style), left to right on any page. */
function prepareFormula(spans: Span[], doc: Doc, ctx: Ctx): Prep {
  const spec = doc.spec;
  const id = doc.c.para(spans, { lang: doc.lang, dir: "ltr" });
  const space = 1.1 * spec.body;
  return (env, box) => {
    const inner = env.inner(box, env.col);
    const lines = setParagraph(env.m, id, { width: () => inner, justify: false, align: spec.terminal ? "start" : "center" });
    const fl = textLines(lines, { size: ctx.look.size, leading: spec.leading, x: () => env.left(box), primary: env.primary(id) });
    fl.forEach((l, i) => (l.canBreak = i === 0));
    return { lines: fl, before: space, after: space };
  };
}

/** A picture on its own line: no wider than the column nor taller than a
 * page, centred (at the start in the terminal style). */
export function prepareDrawing(pic: { image: number; w?: number; h?: number }, doc: Doc, _ctx: Ctx): Prep {
  const spec = doc.spec;
  const attrs: Attrs = { face: "text", size: spec.body, color: spec.ink.fg, object: { image: pic.image, w: pic.w || undefined, h: pic.h || undefined, align: "bottom" } };
  return (env, box) => {
    const inner = env.inner(box, env.col);
    let { w, h } = objectSize(env.m, attrs, inner);
    const most = env.colH * 0.92;
    if (h > most) {
      w = w * most / h;
      h = most;
    }
    const at = spec.terminal ? 0 : (inner - w) / 2;
    const x = env.left(box) + (env.dir === "rtl" ? inner - at - w : at);
    const line: FlowLine = { h, before: 0, canBreak: true, items: [{ t: "image", x, y: 0, w, h, image: pic.image }] };
    // Space about it, in a design whose paragraphs have none between them.
    return { lines: [line], before: 0.5 * spec.body, after: spec.gap || spec.body, glued: true };
  };
}

/** Rows of text in the code face, measured one paragraph a row. */
function rowParas(doc: Doc, rows: Row[], look: Look): number[] {
  const spec = doc.spec;
  return rows.map((row) => doc.c.para(row.filter((p) => p.text !== "").map((p): Span => ({
    text: p.text,
    attrs: p.rail ? { ...look, color: spec.ink.fg } : p.bold ? { ...look, weight: 700 } : look,
  })), { dir: "ltr" }));
}

/** Rows set as they are, one line each (a frame, a box table). */
export function rowLines(env: Env, ids: number[], size: number, leading: number, x: number): FlowLine[] {
  const first = ids.find((id) => env.m.para(id).p.segments.length > 0) ?? ids[0];
  const primary = env.primary(first);
  return ids.map((id) => {
    const line = oneLine(env.m, id) ?? EMPTY_LINE;
    return textLines([line], { size, leading, x: () => x, primary })[0];
  });
}

/** Lines that keep together, unless there are many: then broken where
 * neither part is left a line or two. */
function keepTogether(lines: FlowLine[], starts: boolean[] = lines.map(() => true)): void {
  const n = starts.filter((s) => s).length;
  let k = -1;
  lines.forEach((l, i) => {
    if (starts[i]) k++;
    l.canBreak = i === 0 || (n > 8 && starts[i] && k >= 2 && n - k >= 2);
  });
}

/** A text drawing (a diagram in characters): framed in the terminal style;
 * else as it is, made smaller where it is too wide. */
function prepareTextDrawing(text: string, label: string, doc: Doc, ctx: Ctx): Prep {
  const spec = doc.spec;
  const look: Look = { face: "code", size: spec.body * (spec.terminal ? 1 : spec.code.size), color: spec.ink.fg };
  const rows: Row[] = spec.terminal
    ? framedRows(text.split("\n"), ctx.cols - 4, label)
    : text.replace(/\n$/, "").split("\n").map((l) => [{ text: expandTabs(l) }]);
  const ids = rowParas(doc, rows, look);
  return (env, box) => {
    const inner = env.inner(box, env.col);
    const widest = ids.reduce((most, id) => Math.max(most, widths(env.m, id).natural), 1);
    const scale = Math.min(1, inner / widest);
    const first = ids.find((id) => env.m.para(id).p.segments.length > 0) ?? ids[0];
    const primary = env.primary(first);
    const at = spec.terminal ? 0 : Math.max(0, (inner - widest * scale) / 2);
    const x = env.left(box) + at;
    const lines = ids.map((id) => {
      const line = oneLine(env.m, id, scale) ?? EMPTY_LINE;
      return textLines([line], { size: look.size * scale, leading: spec.terminal ? spec.code.leading : 1.2, x: () => x, primary })[0];
    });
    keepTogether(lines);
    return { lines, before: 0, after: spec.gap || spec.body, glued: true };
  };
}

/** Code as the design sets it: shaded or ruled, long lines wrapped, a
 * line's wraps kept together; framed in the terminal style. */
function prepareSource(source: string, lang: string, doc: Doc, ctx: Ctx): Prep {
  const spec = doc.spec;
  const cs = spec.body * spec.code.size;
  const look: Look = { face: "code", size: cs, color: spec.ink.fg };
  const src = source.replace(/\n$/, "").split("\n").map((l) => expandTabs(l));
  if (spec.terminal) {
    const ids = rowParas(doc, framedRows(src, ctx.cols - 4), look);
    return (env, box) => {
      const lines = rowLines(env, ids, cs, spec.code.leading, env.left(box));
      keepTogether(lines);
      return { lines, before: 0, after: spec.gap, glued: true };
    };
  }
  const ids = src.map((l) => doc.c.para(l === "" ? [] : [{ text: l, attrs: look }], { dir: "ltr" }));
  const label = spec.code.label && lang !== ""
    ? doc.c.para([{ text: lang.toUpperCase(), attrs: { face: "text", size: cs * 0.72, color: spec.ink.muted, track: 0.09 } }], { dir: "ltr" })
    : -1;
  return (env, box) => {
    const inner = env.inner(box, env.col);
    const padV = spec.code.pad * cs;
    const padH = spec.code.rule ? 1.2 * cs : spec.code.pad * 1.25 * cs;
    const ruled = spec.code.rule !== null;
    const rtl = env.dir === "rtl";
    // Code reads left to right; a rule is on the page's start side.
    const x = env.left(box) + (ruled && rtl ? 0 : padH);
    const room = inner - (ruled ? padH : 2 * padH);
    const first = ids.find((id) => env.m.para(id).p.segments.length > 0) ?? ids[0];
    const primary = env.primary(first);
    const lines: FlowLine[] = [];
    const starts: boolean[] = [];
    for (const id of ids) {
      let set = setParagraph(env.m, id, { width: () => room, justify: false, align: "start", greedy: true });
      if (set.length === 0) set = [EMPTY_LINE];
      const fl = textLines(set, { size: cs, leading: spec.code.leading, x: () => x, primary });
      fl.forEach((_, i) => starts.push(i === 0));
      for (const one of fl) lines.push(one);
    }
    padTop(lines[0], padV);
    lines[lines.length - 1].h += padV;
    const bars = [];
    if (spec.code.back) bars.push({ x: env.left(box), w: inner, color: spec.code.back, before: false });
    if (ruled) bars.push({ x: env.left(box) + (rtl ? inner - 0.55 : 0), w: 0.55, color: spec.code.rule!, before: false });
    for (const l of lines) l.bars = bars;
    if (label >= 0) {
      const set = oneLine(env.m, label);
      if (set) drawLine(set, env.left(box) + inner - 0.9 * cs - set.width, 0.6 * cs + set.ascent, lines[0].items);
    }
    keepTogether(lines, starts);
    return { lines, before: 0, after: spec.gap, glued: true };
  };
}

/** A file as a listing: its lines in their colors, long ones wrapped under
 * the line's start, numbered in a gutter of their own when asked. */
export function prepareListing(b: Listing, doc: Doc, _ctx: Ctx): Prep {
  const spec = doc.spec;
  const size = spec.terminal ? spec.body : spec.body * 0.85;
  const base: Look = { face: "code", size, color: spec.ink.fg };
  // One look a color, weight and slant.
  const looks = new Map<string, Look>();
  const lookOf = (color: string, bold?: boolean, italic?: boolean): Look => {
    const key = `${color}${bold ? "b" : ""}${italic ? "i" : ""}`;
    let l = looks.get(key);
    if (!l) looks.set(key, (l = { ...base, color: color || spec.ink.fg, weight: bold ? 700 : 400, italic: italic === true }));
    return l;
  };
  const spans = b.spans.filter((x) => /^(?:[0-9a-fA-F]{6})?$/.test(x.color)).sort((x, y) => x.start - y.start);
  const rows: Span[][] = [[]];
  let col = 0;
  const put = (text: string, look: Look) => {
    text.split("\n").forEach((part, k) => {
      if (k > 0) {
        rows.push([]);
        col = 0;
      }
      if (part === "") return;
      const t = expandTabs(part, 4, col);
      col += t.length;
      rows[rows.length - 1].push({ text: t, attrs: look });
    });
  };
  let at = 0;
  for (const x of spans) {
    const start = Math.max(at, x.start);
    const end = Math.min(b.source.length, x.end);
    if (end <= start) continue;
    put(b.source.slice(at, start), base);
    put(b.source.slice(start, end), lookOf(x.color, x.bold, x.italic));
    at = end;
  }
  put(b.source.slice(at), base);
  // The file's last newline ends its last line; it opens none.
  if (rows.length > 1 && rows[rows.length - 1].length === 0 && b.source.endsWith("\n")) rows.pop();
  const ids = rows.map((r) => doc.c.para(r, { dir: "ltr" }));
  const numbers = b.numbered ? digits(doc.c, { face: "code", size, color: spec.ink.muted }) : null;
  return (env, box): Laid => {
    const inner = env.inner(box, env.col);
    const ch = env.ch * size / spec.body;
    const gutter = numbers ? 6 * ch : 0;
    const room = inner - gutter;
    const first = ids.find((id) => env.m.para(id).p.segments.length > 0) ?? ids[0];
    const primary = env.primary(first);
    const lines: FlowLine[] = [];
    ids.forEach((id, n) => {
      let set = setParagraph(env.m, id, { width: () => room, justify: false, align: "start", greedy: true });
      if (set.length === 0) set = [EMPTY_LINE];
      const fl = textLines(set, { size, leading: 1.45, x: () => env.left(box) + gutter, primary });
      fl.forEach((l, i) => (l.canBreak = i === 0));
      if (numbers) {
        const num = env.number(numbers, String(n + 1));
        drawLine(num, env.left(box) + gutter - 2 * ch - num.width, fl[0].base ?? size, fl[0].items);
      }
      for (const one of fl) lines.push(one);
    });
    return { lines, before: 0, after: 0 };
  };
}
