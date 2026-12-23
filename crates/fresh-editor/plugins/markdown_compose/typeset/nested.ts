/**
 * Blocks that hold blocks: lists, their items under a bullet, a number or
 * a check box; and block quotes, set in from the sides, beside a rule, or
 * as a magazine's pull quote between two.
 */

import type { Block, ListItem, Note } from "../export.ts";
import type { Ctx, Doc } from "./context.ts";
import { drawLine } from "./draw.ts";
import { padTop, sequence, type Laid, type Prep } from "./env.ts";
import { oneLine } from "./paragraph.ts";
import type { Look } from "./text.ts";

/** A list: each item's blocks set in from the start side, its marker
 * hanging in the space before them on its first line. */
export function prepareList(b: { ordered: boolean; start: number; tight: boolean; items: ListItem[] }, doc: Doc, ctx: Ctx): Prep {
  const spec = doc.spec;
  const term = spec.terminal;
  const last = b.start + b.items.length - 1;
  const items = b.items.map((it, k) => {
    const marker = it.task !== null
      ? term ? (it.task ? "[x]" : "[ ]") : it.task ? "\u2611" : "\u2610"
      : b.ordered ? `${b.start + k}.` : "\u2022";
    // Characters in the terminal style (the number's and a space, a task's
    // box and a space); ems in a design.
    const indent = term ? (it.task !== null ? 4 : b.ordered ? String(last).length + 2 : 2) : spec.list.indent;
    const look: Look = { ...ctx.look, color: it.task !== null || b.ordered ? ctx.look.color : spec.list.marker, href: undefined,
      underline: undefined, strike: false };
    if (b.ordered && !term) look.color = spec.list.marker;
    const markerId = doc.c.para([{ text: marker, attrs: look }], { dir: "" });
    // An item's text reads its own way, but starts beside its marker, on
    // the page's start side.
    const body = doc.prepare(it.c, { ...ctx, tight: b.tight, prev: null, top: false, cols: ctx.cols - indent, first: false, side: doc.dir });
    return { markerId, indent, body, look };
  });
  return (env, box): Laid => {
    const laid = items.map(({ markerId, indent, body, look }) => {
      const ind = env.unit(indent);
      const inner = body(env, { start: box.start + ind, end: box.end });
      const lead = look.size * spec.leading;
      if (inner.lines.length === 0) inner.lines.push({ h: lead, before: 0, canBreak: true, items: [], base: lead * 0.75 });
      const mark = oneLine(env.m, markerId);
      const first = inner.lines[0];
      if (mark) {
        const from = term ? box.start : box.start + ind - mark.width - 0.45 * look.size;
        drawLine(mark, env.side(from, mark.width, env.col), first.base ?? lead * 0.75, first.items);
      }
      return { ...inner, before: 0, after: 0 };
    });
    const between = b.tight ? (term ? 0 : 0.15 * spec.body) : spec.gap;
    const out = sequence(laid.map((l, k) => ({ laid: k > 0 ? { ...l, before: between } : l })));
    return { ...out, before: 0, after: ctx.tight ? 0 : spec.gap };
  };
}

/** The footnotes, after the text: numbered as the text cites them, in
 * smaller type set ragged, under a short rule. */
export function prepareNotes(notes: Note[], doc: Doc, ctx: Ctx): Prep {
  const spec = doc.spec;
  const look: Look = { ...ctx.look, size: ctx.look.size * 0.85 };
  const list = prepareList({
    ordered: true, start: 1, tight: notes.every((n) => n.c.length <= 1),
    items: notes.map((n) => ({ task: null, c: n.c })),
  }, doc, { ...ctx, look, plain: true, prev: null });
  return (env, box): Laid => {
    const laid = list(env, box);
    if (laid.lines.length === 0) return laid;
    const w = env.inner(box, env.col) * 0.3;
    const rule = 0.55;
    const top = laid.lines[0];
    padTop(top, rule + 0.9 * spec.body);
    top.items.unshift({ t: "rect", x: env.side(box.start, w, env.col), y: 0, w, h: rule, color: spec.ink.line });
    return { ...laid, before: 1.6 * spec.body };
  };
}

/** A block quote, in the design's way. */
export function prepareQuote(children: Block[], doc: Doc, ctx: Ctx): Prep {
  const spec = doc.spec;
  const q = spec.quote;
  const pull = q.kind === "pull";
  const look: Look = {
    ...ctx.look,
    face: q.face === "text" ? ctx.look.face : q.face,
    weight: q.face === "text" ? ctx.look.weight : q.weight,
    italic: q.italic ? !ctx.look.italic : ctx.look.italic,
    size: ctx.look.size * q.size,
    color: q.color,
  };
  const inner = doc.prepare(children, { ...ctx, look, prev: null, top: false, cols: ctx.cols - 2, plain: pull || ctx.plain, first: false });
  return (env, box): Laid => {
    if (q.kind === "indent") {
      const laid = inner(env, { start: box.start + env.unit(q.inset), end: box.end + env.unit(q.inset) });
      return { ...laid, before: Math.max(laid.before, spec.gap), after: spec.gap };
    }
    if (q.kind === "bar") {
      const laid = inner(env, { start: box.start + env.unit(q.inset), end: box.end });
      if (laid.lines.length === 0) return laid;
      const w = spec.terminal ? q.bar!.w * env.ch : q.bar!.w;
      const x = env.side(box.start, w, env.col);
      const pad = q.bar!.pad * look.size;
      padTop(laid.lines[0], pad);
      laid.lines[laid.lines.length - 1].h += pad;
      laid.lines.forEach((l, i) => (l.bars = [...(l.bars ?? []), { x, w, color: q.bar!.color, before: i > 0 }]));
      return { ...laid, before: Math.max(laid.before, spec.gap), after: spec.gap };
    }
    // A pull quote: between two rules of the accent, across the column.
    const laid = inner(env, box);
    if (laid.lines.length === 0) return laid;
    const rule = q.bar!.w;
    const pad = q.bar!.pad * look.size;
    const left = env.left(box);
    const w = env.inner(box, env.col);
    const top = laid.lines[0];
    padTop(top, rule + pad);
    top.items.unshift({ t: "rect", x: left, y: 0, w, h: rule, color: q.bar!.color });
    const bottom = laid.lines[laid.lines.length - 1];
    bottom.items.push({ t: "rect", x: left, y: bottom.h + pad, w, h: rule, color: q.bar!.color });
    bottom.h += pad + rule;
    laid.lines.forEach((l, i) => (l.canBreak = i === 0));
    const space = 1.1 * spec.body;
    return { ...laid, before: space, after: space };
  };
}
