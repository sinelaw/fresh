/**
 * A measured paragraph set in lines.
 *
 * Prose is broken as TeX breaks it (Knuth and Plass): the breaks of the
 * whole paragraph chosen together, for the most even spacing, a hyphen
 * where the language's patterns allow and nothing better is found. Code
 * is broken first-fit, its white space kept. Each line is then put in
 * reading order (the Unicode bidirectional algorithm's rules L1 and L2 on
 * the editor's levels), justified or not, and aligned.
 */

import type { Attrs, Measured } from "./text.ts";

type Glyph = [number, number, number, number, number];

/** Something drawn on a line, `x` points from its left. */
export type Piece =
  | { kind: "text"; x: number; w: number; font: number; size: number; text: string; end?: number; glyphs: Glyph[]; a: Attrs }
  | { kind: "object"; x: number; w: number; h: number; a: Attrs };

/** A line: its pieces left to right, how far it reaches above and below
 * its baseline, and whether it reads right to left. */
export type Line = { pieces: Piece[]; ascent: number; descent: number; rtl: boolean; width: number };

export type SetOptions = {
  /** The line's room, and how far in from its start side it begins
   * (a first-line indent, a drop capital). */
  width: (line: number) => number;
  indent?: (line: number) => number;
  justify: boolean;
  align: "start" | "center" | "end";
  /** The side lines start from: the paragraph's own by default. A list
   * item's text, whichever way it reads, sits on the list's side. */
  side?: "ltr" | "rtl";
  /** First fit, white space kept: code. */
  greedy?: boolean;
  /** The widest an inline picture may be. */
  maxObject?: number;
  /** Every size times this (a text drawing shrunk to fit). */
  scale?: number;
};

/** A piece of a run: some of its glyphs (all, or one side of a hyphen). */
type Part = { run: TypesetRun; glyphs: Glyph[]; end?: number; w: number; size: number; a: Attrs; obj?: { w: number; h: number }; text?: string };

type Item =
  | { t: "box"; w: number; parts: Part[] }
  | { t: "glue"; w: number; y: number; z: number; level: number; fill?: boolean }
  | { t: "pen"; w: number; p: number; flagged: boolean; hyphen?: Part };

const INF = 10000;
const FILL = 1e6;
const HYPHEN_PENALTY = 50;
const FLAGGED_DEMERITS = 3000;
/** A hyphen ending the line before the last: the last is then a word's
 * tail ("ter."), alone. TeX's `\finalhyphendemerits`. */
const FINAL_HYPHEN_DEMERITS = 5000;
const FITNESS_DEMERITS = 100;
const LINE_PENALTY = 10;
/** A ragged line's stretch, ems: how unequal its lines may be. */
const RAGGED = 3;

const DEFAULT_ATTRS: Attrs = { face: "text", size: 10, color: "000000" };

/** `id`'s paragraph in lines. */
export function setParagraph(m: Measured, id: number, o: SetOptions): Line[] {
  const { p, attrs } = m.para(id);
  if (p.segments.length === 0) return [];
  const items = itemsOf(m, p, attrs, o);
  const width = (l: number) => Math.max(1, o.width(l) - (o.indent?.(l) ?? 0));
  let breaks = o.greedy ? firstFit(items, width) : null;
  // As TeX does: first without hyphens, if no line need stretch past its
  // glue; only then with them. A narrow column is then hyphenated only
  // where its spacing would otherwise suffer.
  if (!breaks) breaks = bestBreaks(items, width, o.justify, 1, false) ?? bestBreaks(items, width, o.justify, 2) ??
    bestBreaks(items, width, o.justify, 8) ?? bestBreaks(items, width, o.justify, Infinity) ?? firstFit(items, width);
  const lines: Line[] = [];
  let start = 0;
  breaks.forEach((b, li) => {
    // A line after a break starts at its first box (prose), or right
    // after it (code keeps its indentation).
    let s = start;
    if (!o.greedy) while (s < b && items[s].t !== "box") s++;
    lines.push(setLine(m, items, s, b, width(li), o.indent?.(li) ?? 0, p.rtl, o));
    start = b + 1;
  });
  return lines;
}

/** `id`'s paragraph on one line, as long as it is, from its left: a
 * marker, a label, a drop capital, a row of code. */
export function oneLine(m: Measured, id: number, scale = 1): Line | null {
  const line = setParagraph(m, id, { width: () => 1e6, justify: false, align: "start", greedy: true, scale })[0];
  if (!line) return null;
  const left = line.pieces.reduce((x, p) => Math.min(x, p.x), Infinity);
  if (Number.isFinite(left)) for (const p of line.pieces) p.x -= left;
  return line;
}

/** The paragraph's boxes, glue and penalties. */
function itemsOf(m: Measured, p: TypesetMeasuredParagraph, attrs: Attrs[], o: SetOptions): Item[] {
  const items: Item[] = [];
  const room = Math.max(1, Math.min(o.width(0), o.width(1), o.width(2)) - Math.max(o.indent?.(0) ?? 0, o.indent?.(1) ?? 0));
  const ragged = !o.justify;
  p.segments.forEach((seg, si) => {
    const frags = fragments(m, seg, attrs, o.maxObject ?? room, o.scale ?? 1);
    frags.forEach((parts, fi) => {
      if (parts.length > 0) for (const box of fitted(parts, room)) {
        if (items.length > 0 && items[items.length - 1].t === "box") items.push({ t: "pen", w: 0, p: 0, flagged: false });
        items.push(box);
      }
      if (fi < frags.length - 1 && parts.length > 0) {
        const last = parts[parts.length - 1];
        const hy: Part = { run: last.run, glyphs: [[last.run.hyphen[0], last.run.hyphen[1], 0, 0, 0]], w: last.run.hyphen[1] * last.size,
          size: last.size, a: last.a, text: "-" };
        items.push({ t: "pen", w: hy.w, p: HYPHEN_PENALTY, flagged: true, hyphen: hy });
      }
    });
    const lastSeg = si === p.segments.length - 1;
    const runs = seg.runs;
    const a = runs.length > 0 ? attrs[runs[runs.length - 1].span] ?? DEFAULT_ATTRS : attrs[0] ?? DEFAULT_ATTRS;
    if (seg.hard && !lastSeg) {
      items.push({ t: "glue", w: 0, y: FILL, z: 0, level: p.rtl ? 1 : 0, fill: true });
      items.push({ t: "pen", w: 0, p: -INF, flagged: false });
    } else if (!lastSeg || (o.greedy && seg.space > 0)) {
      const w = seg.space * a.size * (o.scale ?? 1);
      if (w > 0) items.push({ t: "glue", w, y: ragged ? 0 : w / 2, z: ragged ? 0 : w / 3, level: seg.spaceLevel });
      // No space, but a line may break here (after a hyphen, between
      // ideographs): a little stretch, for a justified line of them.
      else items.push({ t: "glue", w: 0, y: ragged ? 0 : a.size * 0.05 * (o.scale ?? 1), z: 0, level: seg.spaceLevel });
    }
  });
  items.push({ t: "glue", w: 0, y: FILL, z: 0, level: p.rtl ? 1 : 0, fill: true });
  items.push({ t: "pen", w: 0, p: -INF, flagged: false });
  return items;
}

/** A segment's runs as parts, cut at its hyphenation points. */
function fragments(m: Measured, seg: TypesetSegment, attrs: Attrs[], maxObject: number, scale: number): Part[][] {
  const cuts = new Map<number, number[]>();
  for (const [ri, at] of seg.hyphens) {
    const list = cuts.get(ri) ?? [];
    list.push(at);
    cuts.set(ri, list);
  }
  const frags: Part[][] = [[]];
  seg.runs.forEach((run, ri) => {
    const a = attrs[run.span] ?? DEFAULT_ATTRS;
    const size = a.size * scale;
    if (a.object) {
      const box = objectSize(m, a, maxObject);
      frags[frags.length - 1].push({ run, glyphs: [], w: box.w, size, a, obj: box });
      return;
    }
    const track = a.track ?? 0;
    let glyphs: Glyph[] = track === 0 ? run.glyphs : run.glyphs.map((g) => [g[0], g[1] + track, g[2], g[3], g[4]]);
    const part = (gs: Glyph[], end?: number): Part =>
      ({ run, glyphs: gs, end, w: gs.reduce((s, g) => s + g[1], 0) * size, size, a });
    // Code is not hyphenated.
    for (const at of a.face === "code" ? [] : (cuts.get(ri) ?? []).sort((x, y) => x - y)) {
      // Not inside a glyph of several letters (a ligature).
      if (!glyphs.some((g) => g[4] === at)) continue;
      const head = glyphs.filter((g) => g[4] < at);
      if (head.length === 0) continue;
      glyphs = glyphs.filter((g) => g[4] >= at);
      frags[frags.length - 1].push(part(head, at));
      frags.push([]);
    }
    frags[frags.length - 1].push(part(glyphs));
  });
  return frags;
}

/** An inline picture's size: as asked, else its own (a pixel a CSS
 * pixel, ¾ of a point), no wider than `max`. */
export function objectSize(m: Measured, a: Attrs, max: number): { w: number; h: number } {
  const o = a.object!;
  const px = m.image(o.image);
  const asked = o.w ?? (o.share !== undefined && Number.isFinite(max) ? max * o.share : undefined);
  let w = asked ?? (px ? px.width * 0.75 : a.size);
  let h = o.h ?? (px ? px.height * 0.75 : a.size);
  // One side asked for: the other keeps the picture's shape.
  if (asked !== undefined && o.h === undefined && px) h = w * px.height / Math.max(1, px.width);
  if (asked === undefined && o.h !== undefined && px) w = h * px.width / Math.max(1, px.height);
  if (w > max) {
    h = h * max / w;
    w = max;
  }
  return { w, h };
}

/** `parts` as boxes no wider than `room`: a word too long for any line
 * (a long URL, a line of code) is cut between its glyphs. */
function fitted(parts: Part[], room: number): Extract<Item, { t: "box" }>[] {
  const total = parts.reduce((s, x) => s + x.w, 0);
  if (total <= room + 0.01) return [{ t: "box", w: total, parts }];
  const out: Extract<Item, { t: "box" }>[] = [];
  let cur: Part[] = [];
  let w = 0;
  const flush = () => {
    if (cur.length > 0) out.push({ t: "box", w, parts: cur });
    cur = [];
    w = 0;
  };
  for (const part of parts) {
    if (part.obj || part.w <= room - w) {
      if (w + part.w > room) flush();
      cur.push(part);
      w += part.w;
      continue;
    }
    // A right-to-left run's glyphs are in the order they are drawn, its
    // last letter first: the word is cut from its first letter, so the
    // first line has its start, and each piece is drawn as it was.
    const rtl = part.run.level % 2 === 1;
    let gs: Glyph[] = [];
    let gw = 0;
    const take = (last: boolean) => {
      if (gs.length === 0) return;
      cur.push({ ...part, glyphs: rtl ? gs.reverse() : gs, w: gw, end: last ? part.end : undefined });
      w += gw;
      gs = [];
      gw = 0;
    };
    for (const g of rtl ? [...part.glyphs].reverse() : part.glyphs) {
      const a = g[1] * part.size;
      if (w + gw + a > room && (gs.length > 0 || cur.length > 0)) {
        take(false);
        flush();
      }
      gs.push(g);
      gw += a;
    }
    take(true);
  }
  flush();
  // Each piece but the last ends where the next begins, for the text a
  // reader copies out.
  for (let k = 0; k + 1 < out.length; k++) {
    const last = out[k].parts[out[k].parts.length - 1];
    const next = out[k + 1].parts[0];
    if (last.run === next.run && last.end === undefined && last.run.level % 2 === 0 && next.glyphs.length > 0) {
      last.end = next.glyphs[0][4];
    }
  }
  return out;
}

/** A paragraph's width on one line (`natural`), and its widest word
 * (`least`): what a table's column needs. */
export function widths(m: Measured, id: number): { natural: number; least: number } {
  const { p, attrs } = m.para(id);
  let natural = 0;
  let least = 0;
  p.segments.forEach((seg, i) => {
    let w = 0;
    for (const run of seg.runs) {
      const a = attrs[run.span] ?? DEFAULT_ATTRS;
      w += a.object ? objectSize(m, a, Infinity).w : run.glyphs.reduce((s, g) => s + g[1] + (a.track ?? 0), 0) * a.size;
    }
    least = Math.max(least, w);
    const last = seg.runs.length > 0 ? attrs[seg.runs[seg.runs.length - 1].span] ?? DEFAULT_ATTRS : DEFAULT_ATTRS;
    natural += w + (i < p.segments.length - 1 ? seg.space * last.size : 0);
  });
  return { natural, least };
}

type Node = { pos: number; line: number; fit: number; total: number; prev: Node | null };

/** The best breaks (each an index into `items`) by Knuth and Plass, no
 * line stretched past `tolerance`, words hyphenated only if `hyphens`;
 * null when there are none such. */
function bestBreaks(items: Item[], width: (l: number) => number, justify: boolean, tolerance: number, hyphens = true): number[] | null {
  const n = items.length;
  const sw = new Float64Array(n + 1);
  const sy = new Float64Array(n + 1);
  const sz = new Float64Array(n + 1);
  for (let i = 0; i < n; i++) {
    const it = items[i];
    sw[i + 1] = sw[i] + (it.t === "pen" ? 0 : it.w);
    sy[i + 1] = sy[i] + (it.t === "glue" ? it.y : 0);
    sz[i + 1] = sz[i] + (it.t === "glue" ? it.z : 0);
  }
  /** Where a line after a break at `pos` starts: its first box. */
  const startAfter = (pos: number) => {
    let s = pos + 1;
    while (s < n && items[s].t !== "box" && !(items[s].t === "pen" && (items[s] as { p: number }).p <= -INF)) s++;
    return s;
  };
  let active: Node[] = [{ pos: -1, line: 0, fit: 1, total: 0, prev: null }];
  const starts = new Map<Node, number>([[active[0], startAfter(-1)]]);
  for (let i = 0; i < n; i++) {
    const it = items[i];
    // Not at the glue that fills a paragraph's (or a hard break's) last
    // line: the line after it would be empty, as TeX's \parfillskip
    // forbids.
    const legal = it.t === "pen" ? it.p < INF && (hyphens || !it.hyphen) : it.t === "glue" && !it.fill && i > 0 && items[i - 1].t === "box";
    if (!legal) continue;
    const forced = it.t === "pen" && it.p <= -INF;
    const best: (Node | null)[] = [null, null, null, null];
    const keep: Node[] = [];
    for (const a of active) {
      const s = starts.get(a)!;
      const L = width(a.line);
      const w = sw[i] - sw[s] + (it.t === "pen" ? it.w : 0);
      const y = sy[i] - sy[s] + (justify ? 0 : RAGGED * L / 30);
      const z = sz[i] - sz[s];
      // A forced break ends its line with glue that fills it.
      // (A line as long as its room, give or take a rounding, fits it.)
      const r = forced && w <= L + 0.01 ? 0 : w < L ? (y > 0 ? (L - w) / y : INF) : w > L + 0.01 ? (z > 0 ? (L - w) / z : -INF) : 0;
      if (r >= -1 && r <= tolerance) {
        const bad = Math.min(INF, 100 * Math.pow(Math.min(Math.abs(r), 10), 3));
        const pen = it.t === "pen" ? it.p : 0;
        let d = Math.pow(LINE_PENALTY + bad, 2);
        if (pen > 0) d += pen * pen;
        else if (pen > -INF) d -= pen * pen;
        const prev = a.pos >= 0 ? items[a.pos] : null;
        if (it.t === "pen" && it.flagged && prev?.t === "pen" && prev.flagged) d += FLAGGED_DEMERITS;
        if (forced && prev?.t === "pen" && prev.hyphen) d += FINAL_HYPHEN_DEMERITS;
        const fit = r < -0.5 ? 0 : r <= 0.5 ? 1 : r <= 1 ? 2 : 3;
        if (Math.abs(fit - a.fit) > 1) d += FITNESS_DEMERITS;
        const total = a.total + d;
        if (!best[fit] || total < best[fit]!.total) best[fit] = { pos: i, line: a.line + 1, fit, total, prev: a };
      }
      // A line from `a` that is already too long only gets longer.
      if (r >= -1 && !forced) keep.push(a);
    }
    active = keep;
    for (const b of best) {
      if (b) {
        active.push(b);
        starts.set(b, startAfter(i));
      }
    }
    if (active.length === 0) return null;
  }
  const end = active.filter((a) => a.pos === n - 1).sort((x, y) => x.total - y.total)[0];
  if (!end) return null;
  const out: number[] = [];
  for (let a: Node | null = end; a && a.pos >= 0; a = a.prev) out.unshift(a.pos);
  return out;
}

/** Breaks first-fit: as much on each line as fits. */
function firstFit(items: Item[], width: (l: number) => number): number[] {
  const out: number[] = [];
  let w = 0;
  let lastGlue = -1;
  let line = 0;
  for (let i = 0; i < items.length; i++) {
    const it = items[i];
    if (it.t === "pen") {
      if (it.p <= -INF) {
        out.push(i);
        line++;
        w = 0;
        lastGlue = -1;
      } else if (it.w === 0) {
        lastGlue = i;
      }
      continue;
    }
    if (it.t === "glue") {
      if (!it.fill) {
        lastGlue = i;
        w += it.w;
      }
      continue;
    }
    if (w + it.w > width(line) + 0.01 && lastGlue >= 0) {
      out.push(lastGlue);
      line++;
      // What follows the break: the boxes and glue after it.
      w = 0;
      for (let k = lastGlue + 1; k < i; k++) {
        const x = items[k];
        if (x.t !== "pen" && !(x.t === "glue" && x.fill)) w += x.w;
      }
      lastGlue = -1;
    }
    w += it.w;
  }
  if (out.length === 0 || out[out.length - 1] !== items.length - 1) out.push(items.length - 1);
  return out;
}

type Atom = { part: Part; level: number } | { glue: Extract<Item, { t: "glue" }>; level: number };

/** Items `s..b` (`b` the break) as a line `L` wide. */
function setLine(m: Measured, items: Item[], s: number, b: number, L: number, indent: number, rtl: boolean, o: SetOptions): Line {
  const atoms: Atom[] = [];
  let nat = 0;
  let y = 0;
  let z = 0;
  const end = items[b].t === "glue" ? b : b + 1;
  for (let k = s; k < end; k++) {
    const it = items[k];
    if (it.t === "box") {
      for (const part of it.parts) atoms.push({ part, level: part.run.level });
      nat += it.w;
    } else if (it.t === "glue") {
      y += it.y;
      z += it.z;
      if (it.fill) continue;
      atoms.push({ glue: it, level: it.level });
      nat += it.w;
    } else if (k === b && it.hyphen) {
      atoms.push({ part: it.hyphen, level: it.hyphen.run.level });
      nat += it.w;
    }
  }
  let r = 0;
  if (o.justify) r = nat < L ? (y > 0 ? (L - nat) / y : 0) : z > 0 ? Math.max(-1, (L - nat) / z) : 0;
  // L1: white space at the line's end takes the paragraph's level (and,
  // here, is not drawn); L2: runs reversed from the highest level down.
  if (!o.greedy) while (atoms.length > 0 && "glue" in atoms[atoms.length - 1]) atoms.pop();
  const base = rtl ? 1 : 0;
  for (const a of atoms) if (a.level < base) a.level = base;
  // From the line's highest level down to the lowest odd one at or above
  // its lowest: a line all of Latin in a right-to-left paragraph (level 2
  // throughout) is not turned round at all.
  const top = atoms.reduce((h, a) => Math.max(h, a.level), base);
  const low = atoms.reduce((h, a) => Math.min(h, a.level), top);
  const lowestOdd = low % 2 === 1 ? low : low + 1;
  for (let k = top; k >= lowestOdd; k--) {
    for (let i = 0; i < atoms.length;) {
      if (atoms[i].level < k) {
        i++;
        continue;
      }
      let j = i;
      while (j < atoms.length && atoms[j].level >= k) j++;
      const rev = atoms.slice(i, j).reverse();
      atoms.splice(i, j - i, ...rev);
      i = j;
    }
  }
  const pieces: Piece[] = [];
  let x = 0;
  let ascent = 0;
  let descent = 0;
  for (const a of atoms) {
    if ("glue" in a) {
      x += a.glue.w + (r > 0 ? r * a.glue.y : r * a.glue.z);
      continue;
    }
    const p = a.part;
    if (p.obj) {
      pieces.push({ kind: "object", x, w: p.obj.w, h: p.obj.h, a: p.a });
      const mid = p.a.object!.align === "middle" ? p.size * 0.3 : 0;
      ascent = Math.max(ascent, p.a.object!.align === "middle" ? p.obj.h / 2 + mid : p.obj.h);
      descent = Math.max(descent, p.a.object!.align === "middle" ? p.obj.h / 2 - mid : 0);
    } else if (p.glyphs.length > 0) {
      const f = m.font(p.run.font);
      pieces.push({ kind: "text", x, w: p.w, font: p.run.font, size: p.size, text: p.text ?? p.run.text, end: p.end, glyphs: p.glyphs, a: p.a });
      ascent = Math.max(ascent, f.ascent * p.size);
      descent = Math.max(descent, -f.descent * p.size);
    }
    x += p.w;
  }
  // Where the line sits in its room: its start side, its middle, or its
  // end; a justified line fills it.
  const free = Math.max(0, L - x);
  const fromRight = o.side ? o.side === "rtl" : rtl;
  const atEnd = o.align === "center" ? 0.5 : (o.align === "start") === !fromRight ? 0 : 1;
  const shift = free * atEnd + (fromRight ? 0 : indent);
  for (const piece of pieces) piece.x += shift;
  return { pieces, ascent, descent, rtl, width: x };
}
