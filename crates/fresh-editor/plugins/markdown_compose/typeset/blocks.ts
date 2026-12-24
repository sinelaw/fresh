/**
 * A document's blocks as lines of a column: what each block asks to have
 * measured is gathered first (`prepare*`), and each returns its layout,
 * run once the measurements are back.
 *
 * This module has the blocks of text — paragraphs, headings, rules, the
 * title block — and puts blocks in sequence; code and pictures are in
 * `code.ts`, lists and quotes in `nested.ts`, tables in `tables.ts`.
 */

import { figureOf, plainText, slug, type Block, type FrontMatter, type Inline } from "../export.ts";
import { decodeEntities, htmlContent, htmlImageSources } from "../html_image.ts";
import type { HeadStyle } from "./design.ts";
import { drawLine, textLines, type FlowLine } from "./draw.ts";
import { type Ctx, type Doc, paraDir } from "./context.ts";
import { padTop, sequence, type Box, type Env, type Prep } from "./env.ts";
import { askedSize, inlineSpans, inlineText } from "./inline.ts";
import { oneLine, setParagraph, type Line } from "./paragraph.ts";
import type { Look, Span } from "./text.ts";
import { prepareCode, prepareDrawing, prepareListing, prepareMath } from "./code.ts";
import { prepareList, prepareNotes, prepareQuote } from "./nested.ts";
import { prepareTable } from "./tables.ts";

/** `blocks` in sequence. */
export function prepareBlocks(blocks: Block[], doc: Doc, ctx: Ctx): Prep {
  const preps = blocks.map((b, k) => ({
    prep: prepareBlock(b, doc, { ...ctx, prev: k > 0 ? blocks[k - 1] : ctx.prev, first: ctx.first === true && k === 0 }),
    // A figure is no paragraph of the text's: no run-on after it.
    para: isTextParagraph(b),
  }));
  const indented = doc.spec.indent > 0;
  return (env, box) => sequence(preps.map((p, k) => ({
    laid: p.prep(env, box),
    // A paragraph after a paragraph: no space, its first line indented.
    flush: indented && !ctx.plain && !ctx.tight && p.para && k > 0 && preps[k - 1].para,
  })));
}

/** A paragraph of text, which the next runs on from: not a figure. */
function isTextParagraph(b: Block): boolean {
  return b.t === "para" && figureOf(b.c) === null;
}

function prepareBlock(b: Block, doc: Doc, ctx: Ctx): Prep {
  switch (b.t) {
    case "heading": return prepareHeading(b.level, b.c, doc, ctx);
    case "para": return prepareParagraph(b.c, doc, ctx);
    case "code": return prepareCode(b.lang, b.source, doc, ctx);
    case "math": return prepareMath(b.source, doc, ctx);
    case "hr": return prepareRule(doc, ctx);
    case "quote": return prepareQuote(b.c, doc, ctx);
    case "list": return prepareList(b, doc, ctx);
    case "table": return prepareTable(b, doc, ctx);
    case "listing": return prepareListing(b, doc, ctx);
    case "notes": return prepareNotes(b.items, doc, ctx);
    case "html": {
      if (htmlImageSources(b.v, false).length > 0) return prepareHtmlImages(b.v, doc, ctx);
      // Raw HTML: its text, without the tags and comments.
      const text = b.v.replace(/<!--[\s\S]*?-->/g, "").replace(/<br\s*\/?>/gi, "\n").replace(/<\/(?:p|div|li|h\d)>/gi, "\n")
        .replace(/<[^>]*>/g, "").replace(/\n{2,}/g, "\n").trim();
      return text === "" ? () => ({ lines: [], before: 0, after: 0 }) : prepareParagraph([{ t: "text", v: text }], doc, ctx);
    }
  }
}

/** Raw HTML with images in it: each of its lines a paragraph, one of an
 * image alone the picture. An image that isn't there is its alt text. */
function prepareHtmlImages(html: string, doc: Doc, ctx: Ctx): Prep {
  const paras: Inline[][] = [[]];
  for (const p of htmlContent(html)) {
    if (p.t === "break") paras.push([]);
    else if (p.t === "image") paras[paras.length - 1].push({ t: "img", ...p.image });
    else paras[paras.length - 1].push({ t: "text", v: decodeEntities(p.v.replace(/\s+/g, " ")) });
  }
  const blank = (n: Inline | undefined) => n?.t === "text" && n.v.trim() === "";
  const preps = paras.flatMap((c) => {
    while (blank(c[0])) c.shift();
    while (blank(c[c.length - 1])) c.pop();
    if (c.length === 0) return [];
    const img = c.length === 1 && c[0].t === "img" ? c[0] : null;
    const src = img ? doc.images.get(img.src) : undefined;
    if (img && src) return [prepareDrawing({ image: doc.c.image(src), ...askedSize(img) }, doc, ctx)];
    return [prepareParagraph(c, doc, ctx)];
  });
  return (env, box) => sequence(preps.map((prep) => ({ laid: prep(env, box) })));
}

/** Whether `c` breaks its line where written (two spaces or a backslash
 * at a line's end). */
function hasHardBreak(c: Inline[]): boolean {
  return c.some((x) => x.t === "br" || ("c" in x && hasHardBreak(x.c)));
}

/** A paragraph: justified or ragged as the design sets it, its first line
 * indented after another paragraph, opened by a drop capital after a
 * section's heading when it has as many lines as the capital; an image
 * alone in it is a figure, under it its caption. */
function prepareParagraph(c: Inline[], doc: Doc, ctx: Ctx): Prep {
  const spec = doc.spec;
  const fig = figureOf(c);
  const src = fig ? doc.images.get(fig.img.src) : undefined;
  if (fig && src) {
    const pic = prepareDrawing({ image: doc.c.image(src) }, doc, ctx);
    return fig.caption === "" ? pic : prepareCaption(pic, fig.caption, doc, ctx);
  }
  const afterSection = ctx.prev?.t === "heading" && ctx.prev.level === 1;
  const cap = spec.dropCap && afterSection && ctx.top ? spec.dropCap : null;
  const look: Look = cap ? { ...ctx.look, size: ctx.look.size * cap.size } : ctx.look;
  let spans: Span[] = inlineSpans(c, look, doc);
  let capId = -1;
  if (cap && spans.length > 0 && !spans[0].attrs.object) {
    const m = spans[0].text.match(/^\p{P}*[\p{L}\p{N}]/u);
    if (m) {
      capId = doc.c.para([{ text: m[0], attrs: { face: cap.face, weight: cap.weight, size: look.size, color: cap.color } }], { dir: "" });
      spans = [{ ...spans[0], text: spans[0].text.slice(m[0].length) }, ...spans.slice(1)];
    }
  }
  const justify = spec.justify && !ctx.plain;
  const id = doc.c.para(spans, { lang: doc.lang, hyphenate: spec.hyphenate && justify, dir: paraDir(c, doc) });
  // A paragraph shorter than the capital, such as a byline under the
  // title, is set without it.
  const uncapped = capId >= 0 ? prepareParagraph(c, doc, { ...ctx, top: false }) : null;
  const leading = cap ? cap.leading : spec.leading;
  // One set in lines of its own (a sign-off, an address) isn't indented:
  // its first line would stand out from the rest.
  const firstIndent = spec.indent > 0 && !ctx.plain && !ctx.tight && ctx.prev !== null && isTextParagraph(ctx.prev) &&
    !hasHardBreak(c);
  return (env, box) => {
    const inner = env.inner(box, env.col);
    const lineH = look.size * leading;
    let capLine: Line | null = null;
    let capLines = 0;
    let capW = 0;
    if (capId >= 0 && cap) {
      const run = env.m.para(capId).p.segments[0]?.runs[0];
      const bodyRun = env.m.para(id).p.segments.find((s) => s.runs.length > 0)?.runs[0];
      if (run) {
        const capHeight = env.m.font(run.font).capHeight || 0.7;
        const bodyCap = bodyRun ? env.m.font(bodyRun.font).capHeight || 0.7 : 0.7;
        // Its top level with the first line's capitals, its foot on the
        // `lines`th line's baseline.
        const size = (lineH * (cap.lines - 1) + bodyCap * look.size) / capHeight;
        capLine = oneLine(env.m, capId, size / look.size);
        capLines = cap.lines;
        capW = capLine ? capLine.width + look.size * 0.18 : 0;
      }
    }
    const lines = setParagraph(env.m, id, {
      width: () => inner,
      indent: (l) => (capLine && l < capLines ? capW : l === 0 && firstIndent ? spec.indent : 0),
      justify, align: "start", maxObject: inner, side: ctx.side,
    });
    const fl = textLines(lines, { size: look.size, leading, x: () => env.left(box), primary: env.primary(id) });
    if (capLine && uncapped && fl.length < capLines) return uncapped(env, box);
    if (capLine && fl.length > 0) {
      const x = env.left(box) + ((ctx.side ?? (lines[0].rtl ? "rtl" : "ltr")) === "rtl" ? inner - capLine.width : 0);
      let y = fl[0].base ?? 0;
      for (let k = 1; k < capLines; k++) y += fl[k].h;
      drawLine(capLine, x, y, fl[0].items);
    }
    // No line left alone at the foot or the head of a column; a drop
    // capital's lines together.
    fl.forEach((l, i) => (l.canBreak = i === 0 || (i >= 2 && fl.length - i >= 2 && i >= capLines)));
    return { lines: fl, before: 0, after: ctx.tight ? 0 : spec.gap, prose: true };
  };
}

/** A figure's caption: under it, smaller, in italic and the muted ink,
 * kept on its page. */
function prepareCaption(pic: Prep, caption: string, doc: Doc, ctx: Ctx): Prep {
  const spec = doc.spec;
  const look: Look = { ...ctx.look, size: ctx.look.size * 0.88, italic: !ctx.look.italic, color: spec.ink.muted };
  const id = doc.c.para([{ text: caption, attrs: look }], { lang: doc.lang, dir: paraDir(caption, doc) });
  return (env, box) => {
    const laid = pic(env, box);
    const set = setParagraph(env.m, id, { width: () => env.inner(box, env.col), justify: false, align: spec.terminal ? "start" : "center" });
    const fl = textLines(set, { size: look.size, leading: spec.leading, x: () => env.left(box), primary: env.primary(id) });
    fl.forEach((l, i) => {
      l.canBreak = false;
      if (i === 0) l.before = 0.45 * spec.body;
    });
    return { ...laid, lines: [...laid.lines, ...fl] };
  };
}

/** The look of text set in `hs` at the body's size `body`. */
export function headLook(hs: HeadStyle, body: number): Look {
  return { face: hs.face, weight: hs.weight, italic: hs.italic, smcp: hs.smcp, upper: hs.upper, track: hs.track, size: body * hs.size, color: hs.color };
}

/** A heading, with its anchor and its outline entry; a magazine's section
 * heading across the page. */
function prepareHeading(level: number, c: Inline[], doc: Doc, ctx: Ctx): Prep {
  const spec = doc.spec;
  const hs = ctx.first && level === 1 && spec.firstHeading ? spec.firstHeading : spec.headings[Math.min(6, Math.max(1, level)) - 1];
  const look = headLook(hs, spec.body);
  const id = doc.c.para(inlineSpans(c, look, doc), { lang: doc.lang, dir: paraDir(c, doc) });
  const title = inlineText(c);
  const anchor = slug(plainText(c), doc.anchors);
  const wide = spec.columns > 1 && level === 1 && ctx.top;
  return (env, box) => {
    const W = wide ? env.full : env.col;
    const inner = env.inner(box, W);
    const size = look.size;
    const lines = setParagraph(env.m, id, { width: () => inner, justify: false, align: hs.align });
    const fl = textLines(lines, { size, leading: hs.leading, x: () => env.left(box), primary: env.primary(id) });
    if (fl.length === 0) return { lines: [], before: 0, after: 0 };
    decorate(fl, hs, env, box, W);
    fl[0].items.unshift({ t: "anchor", name: anchor, y: 0 });
    fl[0].outline = { title, level };
    fl.forEach((l, i) => {
      l.canBreak = i === 0;
      l.keep = true;
      l.span = wide;
    });
    return { lines: fl, before: hs.before * size, after: hs.after * size };
  };
}

/** A heading's bar, rule or ornament. */
function decorate(fl: FlowLine[], hs: HeadStyle, env: Env, box: Box, W: number): void {
  const size = env.spec.body * hs.size;
  const inner = env.inner(box, W);
  if (hs.bar) {
    padTop(fl[0], hs.bar.h + 0.6 * size);
    const w = hs.bar.w * size;
    fl[0].items.unshift({ t: "rect", x: env.side(box.start, w, W), y: 0, w, h: hs.bar.h, color: hs.bar.color });
  }
  if (hs.rule) {
    padTop(fl[0], hs.rule.h + hs.rule.pad * size);
    fl[0].items.unshift({ t: "rect", x: env.left(box), y: 0, w: inner, h: hs.rule.h, color: hs.rule.color });
  }
  if (hs.ornament) {
    const last = fl[fl.length - 1];
    const w = hs.ornament.w * size;
    const y = last.h + 0.3 * size;
    last.items.push({ t: "rect", x: env.left(box) + (hs.align === "center" ? (inner - w) / 2 : 0), y, w, h: 0.6, color: hs.ornament.color });
    last.h = y + 0.6;
  }
}

/** A thematic break, in the design's ornament. */
function prepareRule(doc: Doc, ctx: Ctx): Prep {
  const spec = doc.spec;
  const kind = spec.hr;
  const ornament = kind === "asterism" ? "*\u2003*\u2003*" : kind === "square" ? "\u25A0" : "";
  const look: Look = kind === "square"
    ? { face: "text", size: spec.body * 0.7, color: spec.ink.link }
    : kind === "chars"
    ? { face: "code", size: spec.body, color: spec.ink.line }
    : { face: "text", size: spec.body, color: spec.ink.muted };
  const text = kind === "chars" ? "─".repeat(Math.max(1, ctx.cols - 2)) : ornament;
  const id = text === "" ? -1 : doc.c.para([{ text, attrs: look }], { dir: "ltr" });
  const space = kind === "chars" ? 0 : kind === "square" ? 1.4 * spec.body : 2 * spec.body;
  return (env, box) => {
    const inner = env.inner(box, env.col);
    let line: FlowLine;
    if (id >= 0) {
      const lines = setParagraph(env.m, id, { width: () => inner, justify: false, align: kind === "chars" ? "start" : "center", greedy: true });
      line = textLines(lines.slice(0, 1), { size: look.size, leading: spec.terminal ? spec.leading : 1, x: () => env.left(box), primary: env.primary(id) })[0];
    } else {
      // A hairline: across the text, or a short one in its middle.
      const w = kind === "rule" ? inner * 0.4 : inner;
      const t = kind === "rule" ? 0.55 : 0.75;
      line = { h: t, before: 0, canBreak: true, items: [{ t: "rect", x: env.left(box) + (inner - w) / 2, y: 0, w, h: t, color: kind === "rule" ? spec.ink.fg : spec.ink.line }] };
    }
    return { lines: line ? [line] : [], before: space, after: Math.max(space, spec.terminal ? spec.gap : 0) };
  };
}

/** The front matter's title block: title, subtitle, author and date,
 * across the page in a magazine, ruled off in some designs. */
export function prepareTitleBlock(meta: FrontMatter, doc: Doc, ctx: Ctx): Prep | null {
  if (!meta.title) return null;
  const spec = doc.spec;
  const t = spec.title;
  const parts = ([["title", t.title], ["subtitle", t.subtitle], ["author", t.author], ["date", t.date]] as const)
    .filter(([k]) => (meta[k] ?? "") !== "")
    .map(([k, hs]) => {
      const look = headLook(hs, spec.body);
      return { hs, look, id: doc.c.para([{ text: meta[k]!, attrs: look }], { lang: doc.lang, dir: paraDir(meta[k]!, doc) }) };
    });
  const ruleId = spec.terminal
    ? doc.c.para([{ text: "─".repeat(Math.max(1, ctx.cols - 2)), attrs: { face: "code", size: spec.body, color: spec.ink.line } }], { dir: "ltr" })
    : -1;
  const wide = spec.columns > 1;
  return (env, box) => {
    const W = wide ? env.full : env.col;
    const inner = env.inner(box, W);
    const lines: FlowLine[] = [];
    for (const p of parts) {
      const set = setParagraph(env.m, p.id, { width: () => inner, justify: false, align: p.hs.align });
      const fl = textLines(set, { size: p.look.size, leading: p.hs.leading, x: () => env.left(box), primary: env.primary(p.id) });
      if (fl.length > 0 && lines.length > 0) fl[0].before = p.hs.before * p.look.size;
      for (const one of fl) lines.push(one);
    }
    if (ruleId >= 0) {
      const set = setParagraph(env.m, ruleId, { width: () => inner, justify: false, align: "start", greedy: true });
      const fl = textLines(set.slice(0, 1), { size: spec.body, leading: spec.leading, x: () => env.left(box), primary: env.primary(ruleId) });
      if (fl.length > 0) fl[0].before = 0.65 * spec.body;
      for (const one of fl) lines.push(one);
    }
    if (t.rule && lines.length > 0) {
      const last = lines[lines.length - 1];
      const y = last.h + t.rule.pad * spec.body;
      last.items.push({ t: "rect", x: env.left(box), y, w: inner, h: t.rule.h, color: t.rule.color });
      last.h = y + t.rule.h;
    }
    lines.forEach((l, i) => {
      l.canBreak = i === 0;
      l.span = wide;
    });
    return { lines, before: 0, after: t.after * spec.body };
  };
}
