// A view in compose mode, drawn as a web document: headings, paragraphs the
// browser wraps, lists, quotes, code blocks and tables, in a proportional
// font. The structure is what the buffer's plugin declares each line to be
// (`addDocumentLine`; nothing here knows Markdown): a line that `continues`
// joins the block above when it can (a paragraph line a paragraph or a
// list item, a quote line a quote as deep, a code or table line a block of
// its kind); a line that `underlines` joins a paragraph above as its
// underline, all markup, making it a heading; every other line starts a
// block; a line with no document line is a paragraph of its own. A list
// item sits at its source indent. No line is drawn before the buffer's
// plugins have had it (`render`'s `pending`).
//
// The blocks take the place of the buffer's compose-only conceals, soft
// breaks, virtual lines and virtual text (they draw the same document in
// character cells); its overlays still style the text, and decorations for
// every mode still draw. A line's markup is hidden (or drawn as its
// `text`), except on a line holding a cursor, where it shows as written,
// dim.
//
// Every drawn piece of source text is a span carrying its first byte
// (`data-p`) whose text is that source substring (a joined line break draws
// as a space: one byte either way). Hidden markup (or a conceal) draws as a
// span with its range (`data-at`, `data-e`) and its text; a line with nothing
// to show gets a zero-width anchor (`data-a`). The spans, in byte order, are
// the map between bytes and the page: a caret is a collapsed Range at a
// byte's text offset, and a point is a byte through the browser's
// caret-from-point.
//
// Scrolling is a source line (`v.top`) plus a pixel offset from that line's
// drawn top (`v.topPx`). A frame draws the blocks from one above the top's
// block down to what fills the view, measures each line's top once after
// writing, and translates the document so the scroll position is at the top.
//
// The scrollbar is the document's: each block's height is kept in the
// view's DocIndex (docindex.js) and the view's place read from their sums.
// A block is laid out unseen and measured only when what it draws changed
// (`size`): its lines' text, their declarations or decorations, a fold
// over it, a cursor entering or leaving it (its markup shows), or the
// width. An edit asks the plugins again only for the lines it touched
// (editor_plugins.js); a view opened asks once for every line.
//
// Folds are the view's, as in a source view: a fold hides the lines after
// its first. A block offers one over what belongs to it: a heading its
// section, an item or quote the deeper ones after it, a code block or table
// its lines after the first shown. A joined block holding a fold's first
// line is drawn whole (its lines read as one).

import { byteLen, byteToIdx, pairAt } from "./utf8.js";
import { applies, active } from "./layout.js";
import { synAt, cssFor, styleKey, drawnOf, restyler, asMarkup, cssOf, linkAttrs, EMPTY } from "./paint.js";
import { within, escapeHtml } from "./dom.js";
import { poolOf, take, sameDrawn } from "./pool.js";
import { some, listOf, found } from "./maybe.js";
import { refresh } from "./docindex.js";
import { picturesOf } from "./pictures.js";

// Block kinds that keep their lines (the others are joined into one run).
const LINES = new Set(["code", "table"]);
// Pixels kept clear left (and right) of the document for fold toggles.
const FOLD_MARGIN = 40;

const PLAIN = styleKey(EMPTY);
const anchor = (p) => `<span data-a="${p}">​</span>`;

// Whether view `v` is drawn as a document: a compose view of a buffer
// whose plugin declares its document lines.
export function drawsDocument(v) { return v.mode === "compose" && v.buf.decor.hasDocLines(); }

// Whether decoration `d` (a conceal, soft break, inline text or virtual
// line) lays out the text of view `v`: as its mode has it, but in a
// document only one for every mode (the blocks take the compose-only
// ones' place).
export function laysOut(v, d) { return drawsDocument(v) ? d.when === "always" : applies(d, v.mode); }

// Whether document line `line` joins the block of line `above` (its
// document line; none: it has none), as `addDocumentLine` says.
/** function joins(above: DocLine[], line: DocLine) => Boolean */
function joins(above, line) {
  if (!line.continues) return false;
  return above.some((a) => {
    if (line.kind === "paragraph") return a.kind === "paragraph" || a.kind === "item";
    if (line.kind === "quote") return a.kind === "quote" && a.depth === line.depth;
    if (LINES.has(line.kind)) return a.kind === line.kind;
    return false;
  });
}

// A drawn piece of the document: text (`p`, its bytes), an anchor (`a`,
// a position drawing nothing) or a concealed range drawn as other text
// (`at`).
/** type Piece = {el: El, kind: String, start: Number, end: Number} */
/** function noPieces() => Piece[] */
function noPieces() { return []; }
/** const NO_PIECE: Piece | Null */
const NO_PIECE = null;
// No byte there.
/** const NO_POS: Number | Null */
const NO_POS = null;
// The DOM point at client (x, y), if the browser finds one.
function caretAt(x, y) {
  if (typeof document.caretPositionFromPoint === "function") {
    return listOf(document.caretPositionFromPoint(x, y)).map((c) => ({ node: c.offsetNode, off: c.offset }));
  }
  return listOf(document.caretRangeFromPoint(x, y)).map((r) => ({ node: r.startContainer, off: r.startOffset }));
}
// The element a DOM point's node is in: a text node's parent, or the node.
/** function elementAt(node: El) => El[] */
function elementAt(node) { return node.nodeType === 3 ? listOf(node.parentElement) : [node]; }
// A caret's box (none: not drawn).
/** type CaretBox = {left: Number, top: Number, height: Number} */
/** const NO_RECT: CaretBox | Null */
const NO_RECT = null;

// No syntax colours (a line's spans, for text that is not code).
/** const NO_SYNTAX: (Number) => Span[] */
const NO_SYNTAX = (_li) => [];

// What was drawn (pool.js); each drawn line's top.
/** function noDrawn() => {el: El, html: String}[] */
function noDrawn() { return []; }
/** type LineTop = {line: Number, y: Number} */
/** function noLineTops() => LineTop[] */
function noLineTops() { return []; }

// No fold there.
/** const NO_FOLD: Range | Null */
const NO_FOLD = null;

// Decorations by line, and inline texts by position and side, typed.
/** function noLines() => Map<Number, VirtualLine[]> */
function noLines() { return new Map(); }
/** function noInlines() => Map<String, InlineText[]> */
function noInlines() { return new Map(); }
// Document lines and blocks by line, typed.
/** function noDocLines() => Map<Number, DocLine[]> */
function noDocLines() { return new Map(); }
/** function noBlocks() => Map<Number, DocBlock> */
function noBlocks() { return new Map(); }
/** function noUps() => Map<Number, Boolean> */
function noUps() { return new Map(); }
// The blocks drawn, typed.
/** function noDocBlocks() => DocBlock[] */
function noDocBlocks() { return []; }
// What hides or replaces source text in a line: a conceal's or markup's
// range, its text and its text's styled parts.
/** type Hide = {start: Number, end: Number, text: String, parts: TextPart[]} */

// The fold hiding line `li` (of `folds`, keeping lines up to `keeps`
// each) and the last line it keeps (none: the line shows).
/** function hiddenBy(folds: Range[], keeps: Number[], li: Number) => Hidden[] */
export function hiddenBy(folds, keeps, li) {
  const i = folds.findIndex((f, k) => li > keeps[k] && li <= f.end);
  return i < 0 ? [] : [{ fold: folds[i], keep: keeps[i] }];
}

// The next line drawn after (dir 1) or before (dir -1) line `k`, past the
// folds: -1 or L.count at the ends.
function shownFrom(ctx, k, dir) {
  while (k >= 0 && k < ctx.L.count) {
    const h = ctx.hidden(k);
    if (h.length === 0) break;
    k = dir > 0 ? h[0].fold.end + 1 : h[0].keep;
  }
  return k;
}

// Line `li`'s document line (none: it has none), found once a frame.
function docAt(ctx, li) {
  for (const hit of found(ctx.docs.get(li))) return hit;
  const x = ctx.d.docLineAt(ctx.L.starts[li]);
  ctx.docs.set(li, x);
  return x;
}
// Whether line `li` joins the block of the line above it, found once a
// frame: as a paragraph's underline, or as its kind continues one; nothing
// joins below an underline.
function joinsAbove(ctx, li) {
  for (const hit of found(ctx.ups.get(li))) return hit;
  const x = li > 0 && !underlined(ctx, li - 1) && (underlined(ctx, li) || docAt(ctx, li).some((line) => joins(docAt(ctx, li - 1), line)));
  ctx.ups.set(li, x);
  return x;
}
// Whether line `li` is an underline (`underlines`) joined to a paragraph
// right above it, found once a frame.
function underlined(ctx, li) {
  for (const hit of found(ctx.unders.get(li))) return hit;
  const x = li > 0 && docAt(ctx, li).some((line) => line.underlines > 0) && docAt(ctx, li - 1).length > 0
    && !underlined(ctx, li - 1) && headAbove(ctx, li).some((h) => h.kind === "paragraph");
  ctx.unders.set(li, x);
  return x;
}
// The document line heading the block of the line above `li` (looking
// only upwards, so the block need not be known below).
function headAbove(ctx, li) {
  let k = li - 1;
  while (joinsAbove(ctx, k)) k--;
  return docAt(ctx, k);
}

// The block holding line `li`: its first line's document line (none: a
// line with none, a paragraph of its own) and its lines; found once a
// frame.
function blockAt(ctx, li) {
  for (const hit of found(ctx.blocks.get(li))) return hit;
  let first = li, last = li;
  while (joinsAbove(ctx, first)) first--;
  while (last + 1 < ctx.L.count && joinsAbove(ctx, last + 1)) last++;
  // A paragraph underlined is a heading of the underline's level.
  const under = underlined(ctx, last) ? docAt(ctx, last) : [];
  /** const blk: DocBlock */
  const blk = { head: docAt(ctx, first).map((h) => (under.length > 0 ? { ...h, kind: "heading", level: under[0].underlines } : h)), first, last };
  for (let k = first; k <= last; k++) ctx.blocks.set(k, blk);
  return blk;
}

// A block of the document: its first line's document line (none: a line
// with none) and its first and last line.
/** type DocBlock = {head: DocLine[], first: Number, last: Number} */
// Its first line's document line, as a list of at most one.
/** function nodeOf(b: DocBlock) => DocLine[] */
function nodeOf(b) { return b.head; }

// A height the block surely has at least, from line `from` on: a line
// draws at least a line height; a code block's fences and a table's
// delimiter row may draw nothing.
function atLeastHeight(ctx, blk, lh, from) {
  for (const node of nodeOf(blk)) {
    let n = 0;
    for (let k = from; k <= blk.last; k++) if (ctx.hidden(k).length === 0) n++;
    // A picture may be smaller than a line (an image's, or a program's in a
    // code block's place); a drawing has its own rows.
    if (node.kind === "image") return 0;
    if (node.kind === "code" && picturesIn(ctx, ctx.L.starts[blk.first], ctx.L.lineEnd(blk.last)).length > 0) return 0;
    for (const d of node.drawing) n = Math.min(n, d.rows.length + 2);
    if (node.kind === "code") n -= 2;
    if (node.kind === "table") n -= 1;
    return Math.max(0, n) * lh;
  }
  return from > blk.last ? 0 : lh;
}

function vline(x) {
  const st = cssOf(drawnOf(x.style));
  return `<div class="vline"${st ? ` style="${st}"` : ""}>${escapeHtml(x.text || "")}​</div>`;
}

// Text drawn in style `base`, its parts styled their way (the last
// covering a byte winning).
/** function partsHTML(text: String, parts: TextPart[], base: Drawn) => String */
function partsHTML(text, parts, base) {
  let body = "";
  const len = byteLen(text);
  const cuts = [...new Set([0, len, ...parts.flatMap((p) => [p.start, p.end]).filter((n) => n > 0 && n < len)])].sort((a, b) => a - b);
  for (let k = 0; k + 1 < cuts.length; k++) {
    const a = cuts[k], z = cuts[k + 1];
    const part = parts.filter((p) => p.start <= a && a < p.end).at(-1);
    const st = cssOf(part === undefined ? base : restyler(part.style)(base));
    const piece = escapeHtml(text.slice(byteToIdx(text, a), byteToIdx(text, z)));
    body += st ? `<span style="${st}">${piece}</span>` : piece;
  }
  return body;
}

// Hidden text drawn as its text (in style `base`, its parts styled; a
// line break as one).
/** function concealHTML(c: Hide, base: Drawn) => String */
function concealHTML(c, base) {
  const body = c.text === "\n" ? "<br>" : partsHTML(c.text, c.parts, base);
  return `<span class="cc" data-at="${c.start}" data-e="${c.end}">${body}</span>`;
}

// Whether a cursor of the frame is on source bytes [ls, le].
function cursorIn(ctx, ls, le) { return ctx.cursors.some((c) => c >= ls && c <= le); }

// The source bytes of the block a program drew at page point (x, y) in
// `content` (a list of at most one: none, no drawing there).
/** function drawnBlockAt(
 *   content: El,
 *   x: Number,
 *   y: Number,
 * ) => {start: Number, end: Number}[] */
function drawnBlockAt(content, x, y) {
  const hit = document.elementFromPoint(x, y);
  if (hit === null || !content.contains(hit)) return [];
  const drawing = hit.closest(".doc-drawing");
  if (drawing === null) return [];
  const cc = drawing.querySelector(":scope > .cc");
  if (cc === null) return [];
  const start = Number(cc.getAttribute("data-at")), end = Number(cc.getAttribute("data-e"));
  return Number.isFinite(start) && Number.isFinite(end) ? [{ start, end }] : [];
}

// An image line `n` of bytes [ls, le]: its picture, read from its file
// (pictures.js) and laid out at its size, all of the line hidden under
// it; while there is none (being read, or none to read) or a cursor is on
// the line, the line as `walk` draws it (its markup names the image, or
// shows as written). `joined`: that line's HTML.
function imageHTML(ctx, n, ls, le, tog, joined) {
  const v = ctx.v, d = ctx.d;
  // Once it is read, the block is laid out again and drawn.
  const ready = () => { d.touched(ls, ls); v.pane.scheduleRender(); };
  const pic = n.src === "" || cursorIn(ctx, ls, le) ? [] : picturesOf(v.buf.window).of(n.src, ready);
  for (const p of pic) {
    return `<div class="doc-img l">${tog}<div class="cc" data-at="${ls}" data-e="${le}"><img src="${p.url}" alt="${escapeHtml(n.alt)}" width="${p.width}" height="${p.height}" draggable="false"></div></div>`;
  }
  return `<p class="l">${joined()}</p>`;
}

// A code block's drawing (`d`: rows a program drew, of bytes [ls, le])
// in its place, the source hidden under it.
/** function drawingHTML(d: DocDrawing, ls: Number, le: Number, tog: String) => String */
function drawingHTML(d, ls, le, tog) {
  const base = EMPTY;
  let rows = "";
  for (const r of d.rows) rows += `<div class="ln">${partsHTML(r.text, r.parts, base)}​</div>`;
  return `<div class="doc-code doc-drawing" data-lang="${escapeHtml(d.title)}">${tog}<div class="cc" data-at="${ls}" data-e="${le}">${rows}</div></div>`;
}

// The programs' pictures (`placeProgramImage`, compose's) placed on source
// bytes [ls, le].
function picturesIn(ctx, ls, le) {
  return ctx.d.picturesShown().filter((x) => x.picture.compose && x.pos >= ls && x.pos <= le).map((x) => x.picture);
}

// A picture at the size it was drawn for: its cells at the view's cell
// size, scaled down to the page's width.
function pictureHTML(ctx, p) {
  const { cw, lh } = ctx.v.pane.metrics();
  return `<img class="doc-picture-img" src="${p.url}" alt="" draggable="false" width="${Math.round(p.cols * cw)}" height="${Math.round(p.rows * lh)}">`;
}

// A code block's pictures in its place (bytes [ls, le]), the source hidden
// under them, as a drawing is: on the page, as an image line's picture is,
// not in the block's frame (its source, and its language, show once the
// cursor is in it).
function pictureBlockHTML(ctx, pics, ls, le, tog) {
  let imgs = "";
  for (const p of pics) imgs += pictureHTML(ctx, p);
  return `<div class="doc-drawing doc-picture">${tog}<div class="cc" data-at="${ls}" data-e="${le}">${imgs}</div></div>`;
}

// A check's report under its block's code: the program's name over its
// rows. Not source text, so nothing in it maps to a byte.
/** function reportHTML(r: DocDrawing) => String */
function reportHTML(r) {
  let rows = "";
  for (const row of r.rows) rows += `<div class="ln">${partsHTML(row.text, row.parts, EMPTY)}​</div>`;
  return `<div class="doc-report"><div class="doc-report-title">${escapeHtml(r.title)}</div>${rows}</div>`;
}

// hidden(li): the fold hiding line `li` and the last line it keeps
// ({fold, keep}; none: the line shows).
function hider(ctx) {
  const keeps = ctx.folds.map((f) => {
    const sb = blockAt(ctx, f.start);
    return nodeOf(sb).some((n) => !LINES.has(n.kind)) ? Math.max(f.start, sb.last) : f.start;
  });
  return (li) => hiddenBy(ctx.v.folds, keeps, li);
}

// `probe`: only whether there is one (looks no further than needed).
function foldOf(ctx, blk, probe) {
  const { L } = ctx;
  const nodes = nodeOf(blk);
  if (nodes.length === 0) return NO_FOLD;
  const n = nodes[0];
  if (n.kind === "code") return blk.last - blk.first >= 3 ? some({ start: blk.first + 1, end: blk.last }) : NO_FOLD;
  if (n.kind === "table") return blk.last - blk.first >= 2 ? some({ start: blk.first, end: blk.last }) : NO_FOLD;
  if (n.kind !== "heading" && n.kind !== "item" && n.kind !== "quote") return NO_FOLD;
  // A heading's section runs to the next heading as high; an item or a
  // quote holds the deeper ones after it. Blank lines in between belong.
  const child = (b) => n.kind === "heading"
    ? !nodeOf(b).some((x) => x.kind === "heading" && x.level <= n.level)
    : nodeOf(b).some((x) => x.kind === n.kind && (n.kind === "item" ? x.indent > n.indent : x.depth > n.depth));
  let end = -1;
  for (let k = blk.last + 1; k < L.count;) {
    const b = blockAt(ctx, k);
    if (nodeOf(b).length === 0 && L.lines[k].trim() === "") { k++; continue; }
    if (!child(b)) break;
    end = b.last;
    k = b.last + 1;
    if (probe) break;
  }
  return end < 0 ? NO_FOLD : some({ start: blk.first, end });
}

// The HTML of source [a, z): runs of equally styled text as spans, each
// with its first byte; concealed ranges as their replacement; inline text.
// A line break inside the range draws as a space (or, concealed with
// "\n", as a line break). `syn(li)`: syntax spans for a line.
function walk(ctx, a, z, syn) {
  const { L, o } = ctx;
  let out = "", shown = false;
  let li = L.indexOf(a), b = a;
  while (li >= 0 && li < L.count && b <= z) {
    const text = L.lines[li], ls = L.starts[li], le = L.lineEnd(li);
    const { act, rev, inl } = ctx.lineInfo(li);
    const spans = syn(li);
    let run = "", at = 0, key = "", style = "", link = "";
    const flush = () => {
      if (!run) return;
      out += `<span data-p="${at}"${style ? ` style="${style}"` : ""}${link}>${escapeHtml(run)}</span>`;
      shown = true;
      run = "";
    };
    const put = (ch, p, st) => {
      const k = styleKey(st);
      if (k !== key || !run) { flush(); key = k; style = k === PLAIN ? "" : cssFor(st, k); link = linkAttrs(st); at = p; }
      run += ch;
    };
    const inline = (p, side) => {
      for (const t of inl.get(`${p}${side}`) ?? []) {
        flush();
        const st = cssOf(drawnOf(t.style));
        out += `<span class="vt${t.edge ? " edge" : ""}"${st ? ` style="${st}"` : ""}>${escapeHtml(t.text)}</span>`;
      }
    };
    const styleAt = (p, idx) => {
      let st = o.decoStyle(p, li, idx, synAt(spans, idx));
      for (const c of rev) if (p >= c.start && p < c.end) { st = asMarkup(st); break; }
      return st;
    };
    let ci = 0;
    const concealAt = (p) => {
      while (ci < act.length && act[ci].end <= p) ci++;
      return ci < act.length && act[ci].start <= p ? act[ci] : null;
    };
    let i = L.idxOf(li, b);
    let jumped = false;
    const stop = Math.min(z, le);
    while (b < stop) {
      inline(b, "b");
      const c = concealAt(b);
      if (c) {
        flush();
        out += concealHTML(c, styleAt(b, i));
        if (c.text) shown = true;
        b = c.end;
        if (b > le) { jumped = true; break; }
        i = L.idxOf(li, b);
        continue;
      }
      const cp = text.codePointAt(i);
      const ch = String.fromCodePoint(cp);
      put(ch, b, styleAt(b, i));
      inline(b, "a");
      b += byteLen(ch);
      i += ch.length;
    }
    if (jumped) { flush(); li = L.indexOf(b); continue; }
    if (b === le) {
      inline(le, "b");
      inline(le, "a");
      if (z > le && L.hasNewline(li)) {
        // The line break inside a joined block (before an underline, the
        // underline's markup: hidden with it, or shown with it).
        const next = ctx.lineInfo(li + 1);
        const c = [...listOf(concealAt(le)), ...next.act.filter((x) => x.start === le)].at(0);
        if (c) {
          flush();
          out += concealHTML(c, styleAt(le, i));
          if (c.text) shown = true;
          b = c.end;
          li = L.indexOf(b);
          continue;
        }
        put(" ", le, next.rev.some((x) => x.start === le) ? asMarkup(styleAt(le, i)) : styleAt(le, i));
      }
    }
    flush();
    b = le + 1;
    li++;
  }
  return { html: out, shown };
}

// The places of cursors `cs`.
/** function positionsOf(cs: Cursor[]) => Number[] */
function positionsOf(cs) { return cs.map((c) => c.pos); }

// What drawing needs for the whole frame: decorations by line, styles.
function context(v) {
  const buf = v.buf;
  const L = buf.held;
  const d = buf.decor;
  const cursors = positionsOf(v.cursors);
  /** const folds: Range[] */
  const folds = v.folds;
  const o = v.pane.layoutOpts(v, 0);
  const vlineCache = noLines();
  // The virtual lines at line `li`.
  /** const vlines: (Number) => VirtualLine[] */
  const vlines = (li) => {
    const hit = vlineCache.get(li);
    if (hit !== undefined) return hit;
    const x = d.linesIn(L.starts[li], L.lineEnd(li) + 1).filter((l) => laysOut(v, l));
    vlineCache.set(li, x);
    return x;
  };
  // The frame's document lines and blocks, found as asked.
  const base = { v, L, d, mode: v.mode, folds, docs: noDocLines(), blocks: noBlocks(), ups: noUps(), unders: noUps() };
  const lineCache = new Map();
  // What a line hides (its active conceals and, unless a cursor is on
  // it, its markup; sorted, the longest first at one start), its markup
  // shown as written (drawn dim) and its inline texts by position.
  const lineInfo = (li) => {
    for (const hit of found(lineCache.get(li))) return hit;
    const ls = L.starts[li], le = L.lineEnd(li);
    /** const act: Hide[] */
    const act = [];
    /** const rev: Range[] */
    const rev = [];
    for (const c of d.concealsIn(ls, le + 1)) {
      if (c.end > c.start && laysOut(v, c) && active(c.scope, c.ifCursorIn, cursors)) act.push({ start: c.start, end: c.end, text: c.text, parts: c.parts });
    }
    const here = cursors.some((c) => c >= ls && c <= le);
    // An underline joined to its paragraph is all markup, from the line
    // break before it.
    const marks = (line) => (underlined(base, li) ? [{ start: ls - 1, end: le, text: "" }] : line.markup);
    for (const line of docAt(base, li)) {
      for (const m of marks(line)) {
        if (m.end <= m.start) continue;
        if (here) rev.push({ start: m.start, end: m.end });
        else act.push({ start: m.start, end: m.end, text: m.text, parts: [] });
      }
    }
    act.sort((a, b) => (a.start !== b.start ? a.start - b.start : b.end - a.end));
    const inl = noInlines();
    for (const t of d.inlinesIn(ls, le + 1)) {
      if (!laysOut(v, t) || t.pos < ls || t.pos > le) continue;
      const k = `${t.pos}${t.side === "after" ? "a" : "b"}`;
      inl.set(k, [...(inl.get(k) ?? []), t]);
    }
    const x = { act, rev, inl };
    lineCache.set(li, x);
    return x;
  };
  // The folds hide lines by the blocks they fold, which takes only the
  // view, its text and its decorations (as `hiding` asks).
  const hidden = hider(base);
  return { base, v, L, d, o, cursors, folds, vlines, lineInfo, mode: v.mode, hidden };
}

// The fold hiding line `li` of view `v`, as `hidden` gives it.
export function hiding(v, li) {
  /** const folds: Range[] */
  const folds = v.folds;
  return hider({ v, L: v.buf.held, d: v.buf.decor, mode: v.mode, folds, docs: noDocLines(), blocks: noBlocks(), ups: noUps(), unders: noUps() })(li);
}

// The fold the block holding line `li` offers: {start, end} lines, or null.
export function foldRange(v, li) {
  /** const folds: Range[] */
  const folds = v.folds;
  const ctx = { v, L: v.buf.held, d: v.buf.decor, mode: v.mode, folds, docs: noDocLines(), blocks: noBlocks(), ups: noUps(), unders: noUps() };
  return foldOf(ctx, blockAt(ctx, li), false);
}

// Blocks `blocks` drawn, each with the virtual lines above and below its
// lines, an element reused from `pool` where its HTML is unchanged; and
// each block's group: its element and all the elements drawn for it.
/** type DrawnGroup = {el: El, els: El[]} */
function drawBlocks(ctx, blocks, pool) {
  const drawn = [];
  /** const groups: DrawnGroup[] */
  const groups = [];
  for (const blk of blocks) {
    const at = drawn.length;
    for (let k = blk.first; k <= blk.last; k++) for (const x of ctx.vlines(k)) if (x.above) drawn.push(take(pool, vline(x)));
    const b = take(pool, blockHTML(ctx, blk));
    drawn.push(b);
    for (let k = blk.first; k <= blk.last; k++) for (const x of ctx.vlines(k)) if (!x.above) drawn.push(take(pool, vline(x)));
    groups.push({ el: b.el, els: drawn.slice(at).map((d) => d.el) });
  }
  return { drawn, groups };
}

// The height element `el` adds to the document: its box and its margins
// (the document being a column whose margins do not collapse).
/** function outerHeight(el: El) => Number */
function outerHeight(el) {
  const cs = getComputedStyle(el);
  return el.getBoundingClientRect().height + parseFloat(cs.getPropertyValue("margin-top")) + parseFloat(cs.getPropertyValue("margin-bottom"));
}

// Where group `g` begins: its first element's top less its margin, in
// px below `y0`.
/** function groupTop(g: DrawnGroup, y0: Number) => Number */
function groupTop(g, y0) { return g.els[0].getBoundingClientRect().top - y0 - parseFloat(getComputedStyle(g.els[0]).getPropertyValue("margin-top")); }

// A table block `blk`; `tog`: its fold toggle. Its columns' alignment is
// its delimiter row's.
function tableHTML(ctx, blk, tog) {
  const { L } = ctx;
  const lineOf = (k) => docAt(ctx.base, k);
  let ncol = 1;
  /** let align: (String | Null)[] */
  let align = [];
  for (let k = blk.first; k <= blk.last; k++) {
    for (const x of lineOf(k)) {
      ncol = Math.max(ncol, x.cells.length);
      if (x.row === "delimiter") align = x.align;
    }
  }
  let html = `<table class="doc-table"><tbody>`;
  for (let k = blk.first; k <= blk.last; k++) {
    if (ctx.hidden(k).length > 0) continue;
    const ls = L.starts[k], le = L.lineEnd(k);
    /** const list: Range[] */
    const list = lineOf(k).flatMap((x) => x.cells);
    // The fold toggle sits in the first cell drawn, placed by the table.
    const t = tog;
    tog = "";
    if (!list.length) {
      // A row without cells (the delimiter row): its text across the table.
      const r = walk(ctx, ls, le, NO_SYNTAX);
      if (!r.shown && L.lines[k] !== "") continue;
      html += `<tr class="raw"><td class="l" colspan="${ncol}">${t}${r.html}${r.shown ? "" : anchor(le)}</td></tr>`;
      continue;
    }
    const tag = lineOf(k).some((x) => x.row === "header") ? "th" : "td";
    html += "<tr>";
    list.forEach((c, i) => {
      const a = i === 0 ? ls : c.start, z = i + 1 < list.length ? list[i + 1].start : le;
      const r = walk(ctx, a, z, NO_SYNTAX);
      const al = align.slice(i, i + 1).flatMap((x) => listOf(x)).map((x) => ` style="text-align:${x}"`).at(0) ?? "";
      html += `<${tag} class="l"${al}>${i === 0 ? t : ""}${r.html}${r.shown ? "" : anchor(z)}</${tag}>`;
    });
    for (let i = list.length; i < ncol; i++) html += `<${tag}></${tag}>`;
    html += "</tr>";
  }
  return html + "</tbody></table>";
}

function blockHTML(ctx, blk) {
  const { L } = ctx;
  const nodes = nodeOf(blk);
  const ls = L.starts[blk.first], le = L.lineEnd(blk.last);
  // The fold toggle (shown on hover, or while folded) and, while folded,
  // an ellipsis where the hidden part was.
  const folded = ctx.folds.some((f) => f.start >= blk.first && f.start <= blk.last);
  const tog = folded || foldOf(ctx.base, blk, true) !== null ? `<span class="doc-fold${folded ? " folded" : ""}" data-fold="${blk.first}">${folded ? "▸" : "▾"}</span>` : "";
  const more = folded ? `<span class="doc-more" data-fold="${blk.first}">⋯</span>` : "";
  const joined = () => { const r = walk(ctx, ls, le, NO_SYNTAX); return tog + r.html + (r.shown ? "" : anchor(le)) + more; };
  if (nodes.length === 0) return `<p class="l">${joined()}</p>`;
  const n = nodes[0];
  const type = n.kind;
  if (type === "heading") {
    const lv = Math.max(1, Math.min(6, n.level || 1));
    return `<h${lv} class="l">${joined()}</h${lv}>`;
  }
  if (type === "item") {
    const m = n.marker || "•";
    const cls = m === "☑" ? " done" : m === "☐" ? " todo" : /\d/.test(m) ? " num" : "";
    return `<div class="doc-li" style="--indent:${n.indent}"><div class="l"><span class="mk${cls}">${escapeHtml(m)}</span>${joined()}</div></div>`;
  }
  if (type === "quote") return `<blockquote class="l" style="--depth:${n.depth || 1}">${joined()}</blockquote>`;
  if (type === "rule") return `<div class="doc-hr l">${joined()}</div>`;
  if (type === "image") return imageHTML(ctx, n, ls, le, tog, joined);
  if (type === "code") {
      // A program's drawing of it in its place, unless a cursor is in it
      // (its source shows, to edit) or it is folded.
      if (!folded && !cursorIn(ctx, ls, le)) for (const d of n.drawing) return drawingHTML(d, ls, le, tog);
      // A program's picture of it (`placeProgramImage`) likewise; while a
      // cursor is in it, under its source, as the editor keeps it there.
      const pics = folded ? [] : picturesIn(ctx, ls, le);
      if (pics.length > 0 && !cursorIn(ctx, ls, le)) return pictureBlockHTML(ctx, pics, ls, le, tog);
      // The grammar colours a fenced block in its own language.
      const syn = ctx.o.syntax;
      let html = `<div class="doc-code"${n.lang ? ` data-lang="${escapeHtml(n.lang)}"` : ""}>${tog}`;
      for (let k = blk.first; k <= blk.last; k++) {
        if (ctx.hidden(k).length > 0) continue;
        const r = walk(ctx, L.starts[k], L.lineEnd(k), syn);
        // A line whose text is all concealed draws nothing.
        if (!r.shown && L.lines[k] !== "") continue;
        html += `<div class="ln l">${r.html}${r.shown ? "" : anchor(L.lineEnd(k))}</div>`;
      }
      // Under it, a check's report (what the program said and its
      // verdict), in its frame below a divider naming the program; or the
      // picture its program drew, while it is edited.
      if (!folded) for (const r of n.report) html += reportHTML(r);
      for (const p of pics) html += pictureHTML(ctx, p);
      return html + (folded ? `<div class="ln">${more}</div>` : "") + "</div>";
  }
  if (type === "table") return tableHTML(ctx, blk, tog);
  return `<p class="l">${joined()}</p>`;
}

// Where a caret at byte `p` of piece `e` is drawn, in client coordinates
// (`range`: one to measure text with): as tall as its line's box (the
// line height of the line element holding it), centred on the glyphs.
function caretRectOf(range, e, p) {
  // Inside text: the range at the byte; else the piece's box.
  const rects = [];
  for (const tn of e.kind === "p" ? listOf(e.el.firstChild) : []) {
    const idx = byteToIdx(tn.textContent, p - e.start);
    range.setStart(tn, idx);
    range.setEnd(tn, idx);
    const rs = range.getClientRects();
    if (rs.length > 0) rects.push(rs[rs.length > 1 && idx > 0 ? rs.length - 1 : 0]);
  }
  const b = e.el.getBoundingClientRect();
  const r = rects.map((x) => ({ left: x.left, top: x.top, height: x.height })).at(0) ?? { left: e.kind === "at" && p > e.start ? b.right : b.left, top: b.top, height: b.height };
  const box = e.el.closest(".l");
  const lh = box !== null ? parseFloat(getComputedStyle(box).lineHeight) : NaN;
  return lh > 0 ? { left: r.left, top: r.top + r.height / 2 - lh / 2, height: lh } : r;
}

export class DocView {
  constructor() {
    this.el = document.createElement("div");
    this.el.className = "doc";
    this.el.innerHTML = `<div class="doc-content"><div class="doc-body"></div><div class="doc-carets"></div></div><div class="doc-sizer"><div class="doc-content"><div class="doc-body"></div></div></div>`;
    this.content = within(this.el, ".doc-content");
    this.body = within(this.el, ".doc-body");
    this.caretsEl = within(this.el, ".doc-carets");
    // Where the blocks whose height changed are laid out unseen to be
    // measured (`size`); the document's height and its top padding; where
    // the first block drawn begins, in document px.
    this.sizerContent = within(this.el, ".doc-sizer .doc-content");
    this.sizerBody = within(this.el, ".doc-sizer .doc-body");
    this.total = 0;
    this.padTop = 0;
    this.firstTop = 0;
    // Where the view is in the document (a list of at most one: none
    // while the document is not laid out): the scrollbar's thumb.
    /** this.place: {at: Number, size: Number}[] */
    this.place = [];
    this.drawn = noDrawn(); // the drawn blocks and rows, with their HTML
    this.caretsHtml = ""; // the carets drawn
    this.map = noPieces(); // drawn pieces in byte order
    this.dom = noPieces(); // the same, in document order
    this.lineY = noLineTops(); // each drawn line's top, in order, in document px
    this.blocks = noDocBlocks(); // the blocks drawn
    this.sy = 0; // the scroll position, in document px
    this.want = "none"; // keep the primary cursor in view: "keep", "center" or "none"
    this.moved = 0; // how far the last frame went past the asked scroll, in px
    this.range = document.createRange();
  }

  clear() {
    this.body.textContent = "";
    this.sizerBody.textContent = "";
    this.place = [];
    this.caretsEl.textContent = "";
    this.caretsHtml = "";
    this.drawn = [];
    this.map = [];
    this.dom = [];
    this.lineY = [];
  }

  // ---------------------------------------------------------------- frame

  // A frame: `pending(lines)` gives those of `lines` whose document lines
  // are still to come from the buffer's plugins (editor_plugins.js). A
  // frame that would draw one is not drawn (the last stays as it was)
  // and gives the lines to offer, `drawn` false; the frame drawn once
  // they are declared draws them. The document's height waits (the thumb
  // kept) for every line's declaration.
  render(v, pending) {
    const pane = v.pane;
    const { cw, lh } = pane.metrics();
    const g = pane.geometry(v);
    // The compose width, leaving a margin on each side for fold toggles.
    const room = pane.textWidth() - 2 * FOLD_MARGIN;
    const w = `${Math.max(10 * cw, Math.min(g.width * cw, room))}px`;
    if (this.content.style.width !== w) this.content.style.width = w;
    if (this.sizerContent.style.width !== w) this.sizerContent.style.width = w;
    const ctx = context(v);
    // A frame is normally one pass; a jump (keeping a far cursor in view)
    // or an offset beyond what was drawn takes another, from the new top.
    // A pass that would draw a pending line puts back what was drawn.
    const before = { drawn: this.drawn, dom: this.dom, map: this.map, lineY: this.lineY, blocks: this.blocks, want: this.want, sy: this.sy, firstTop: this.firstTop, top: v.top, topPx: v.topPx, scrolledTo: v.scrolledTo };
    let last;
    this.moved = 0;
    for (let pass = 0; pass < 4; pass++) {
      last = this.pass(v, ctx, lh, pending);
      if (last.wait.length > 0) {
        if (!sameDrawn(before.drawn, this.drawn)) this.body.replaceChildren(...before.drawn.map((d) => d.el));
        this.drawn = before.drawn; this.dom = before.dom; this.map = before.map; this.lineY = before.lineY; this.blocks = before.blocks; this.want = before.want; this.sy = before.sy; this.firstTop = before.firstTop;
        v.setDocTop(before.top, before.topPx);
        v.scrolledTo = before.scrolledTo;
        return { drawn: false, wait: last.wait };
      }
      if (!last.again) break;
    }
    const wait = this.size(v, ctx, w, lh, pending);
    // Writes only from here: the translation and the carets.
    this.content.style.transform = `translateY(${-this.sy}px)`;
    let html = "";
    if (pane.active && v.opts.cursors) {
      for (const c of last.carets) html += `<div class="caret" style="left:${c.x}px;top:${c.y}px;height:${c.h}px"></div>`;
    }
    if (this.caretsHtml !== html) { this.caretsEl.innerHTML = html; this.caretsHtml = html; }
    return { drawn: true, wait };
  }

  // The document's height kept (view `v`'s DocIndex): the blocks whose
  // drawing changed since (their lines edited or redeclared, their
  // decorations, a fold over them, a cursor come or gone; every block
  // when the width or line height changed) laid out unseen and measured,
  // nothing else. Then where the view is in it, for the scrollbar: the
  // height above the first block drawn, plus how far the view is below
  // that block's start. Gives the lines pending (measured once they are
  // declared).
  size(v, ctx, w, lh, pending) {
    const { L } = ctx;
    if (!v.buf.full) { this.place = []; return []; }
    const ix = v.docIndex;
    if (!ix.ready) ix.reset(L.count);
    const key = `${w}:${lh}`;
    if (ix.key !== key) { ix.dirtyAll(); ix.key = key; }
    ix.cursorsAt(L, ctx.d, ctx.cursors);
    ix.foldsAre(v.folds);
    const shows = (b) => { for (let k = b.first; k <= b.last; k++) if (ctx.hidden(k).length === 0) return true; return false; };
    const wait = refresh(ix, (li) => blockAt(ctx.base, li), pending, shows, (blocks) => this.measure(ctx, blocks));
    if (wait.length > 0) return wait;
    const cs = getComputedStyle(this.content);
    this.padTop = parseFloat(cs.getPropertyValue("padding-top"));
    this.total = this.padTop + ix.total() + parseFloat(cs.getPropertyValue("padding-bottom"));
    const h = v.pane.size.h > 0 ? v.pane.size.h : v.pane.surfaceEl.clientHeight;
    const y = this.padTop + ix.before(this.blocks[0].first) + this.sy - this.firstTop;
    this.place = [{ at: Math.max(0, Math.min(1, y / Math.max(1, this.total))), size: Math.min(1, h / Math.max(1, this.total)) }];
    return [];
  }

  // Blocks `blocks`' heights: laid out unseen, each with its virtual lines.
  measure(ctx, blocks) {
    if (blocks.length === 0) return [];
    const { drawn, groups } = drawBlocks(ctx, blocks, poolOf(noDrawn()));
    this.sizerBody.replaceChildren(...drawn.map((d) => d.el));
    const hs = groups.map((g) => g.els.reduce((sum, el) => sum + outerHeight(el), 0));
    this.sizerBody.textContent = "";
    return hs;
  }

  // View `v`'s top for the scrollbar's place `f` (a fraction of the
  // document's height): the block there and how far into it (a list of
  // at most one: none while the height is not known).
    topAt(v, f) {
    if (this.place.length === 0) return [];
    return v.docIndex.lineAt(f * this.total - this.padTop);
  }

  pass(v, ctx, lh, pending) {
    const { L } = ctx;
    const h = v.pane.size.h > 0 ? v.pane.size.h : v.pane.surfaceEl.clientHeight;
    for (const k of ctx.hidden(L.indexOf(v.top))) v.setDocTop(L.starts[k.keep], 0);
    const ti = L.indexOf(v.top);
    // The blocks to draw: one above the top's block (more when the offset
    // is negative), and down to what surely fills the view.
    const top = blockAt(ctx.base, ti);
    const blocks = [top];
    let cur = top, above = 0;
    for (let k; (k = shownFrom(ctx, cur.first - 1, -1)) >= 0 && (blocks.length === 1 || above < -v.topPx);) {
      cur = blockAt(ctx.base, k);
      blocks.unshift(cur);
      above += atLeastHeight(ctx, cur, lh, cur.first);
    }
    let below = atLeastHeight(ctx, top, lh, ti);
    cur = top;
    for (let k; below < h + Math.max(0, v.topPx) + lh && (k = shownFrom(ctx, cur.last + 1, 1)) < L.count;) {
      cur = blockAt(ctx.base, k);
      blocks.push(cur);
      below += atLeastHeight(ctx, cur, lh, cur.first);
    }

    // No line is drawn before its plugins had it.
    const lines = [];
    for (const blk of blocks) for (let k = blk.first; k <= blk.last; k++) lines.push(k);
    const wait = pending(lines);
    if (wait.length > 0) return { again: false, carets: [], wait };

    // Write: each block's HTML, its element reused while that is unchanged.
    const { drawn, groups } = drawBlocks(ctx, blocks, poolOf(this.drawn));
    if (!sameDrawn(drawn, this.drawn)) this.body.replaceChildren(...drawn.map((d) => d.el));
    this.drawn = drawn;
    this.blocks = blocks;

    // Read: the pieces, and each line's top (a block's first line: where
    // its group begins, as the document's height counts it (docindex.js);
    // others: their first piece; a line drawing nothing: the line before
    // it).
    const cr = this.content.getBoundingClientRect();
    const y0 = cr.top;
    const dom = noPieces();
    for (const el of this.body.querySelectorAll("[data-p],[data-a],[data-at]")) {
      const ds = el.dataset;
      const p = ds.p, a = ds.a;
      if (p !== undefined) { const s = Number(p); dom.push({ el, kind: "p", start: s, end: s + byteLen(el.textContent) }); }
      else if (a !== undefined) dom.push({ el, kind: "a", start: Number(a), end: Number(a) });
      else dom.push({ el, kind: "at", start: Number(ds.at), end: Number(ds.e) });
    }
    this.dom = dom;
    this.map = [...dom].sort((a, b) => a.start - b.start);
    const ys = new Map();
    blocks.forEach((blk, i) => { ys.set(blk.first, groupTop(groups[i], y0)); });
    this.firstTop = ys.get(blocks[0].first) ?? 0;
    for (const e of dom) {
      const li = L.indexOf(e.start);
      if (li >= 0 && !ys.has(li)) ys.set(li, e.el.getBoundingClientRect().top - y0);
    }
    const first = blocks[0].first, lastLine = blocks[blocks.length - 1].last;
    // Each drawn line's top (a folded line has none).
    const lineY = noLineTops(), yAt = new Map();
    let prev = ys.get(first) ?? 0;
    for (let k = first; k <= lastLine; k++) {
      if (ctx.hidden(k).length > 0) continue;
      const y = Math.max(prev, ys.get(k) ?? prev);
      lineY.push({ line: k, y });
      yAt.set(k, y);
      prev = y;
    }
    this.lineY = lineY;
    const yOf = (li) => yAt.get(li) ?? 0;
    const atEnd = shownFrom(ctx, lastLine + 1, 1) >= L.count;
    const bottom = this.body.getBoundingClientRect().bottom - y0;

    // The scroll position, kept on the primary cursor when asked.
    const asked = yOf(ti) + v.topPx;
    let sy = asked;
    const carets = [];
    for (const c of v.cursors) {
      const r = this.caretRect(c.pos);
      for (const b of listOf(r)) carets.push({ x: b.left - cr.left, y: b.top - y0, h: b.height || lh, c });
    }
    if (this.want !== "none") {
      // A cursor in a fold is kept in view at the line before the fold.
      const folded = ctx.hidden(L.indexOf(v.primary.pos));
      const ci = folded.length > 0 ? folded[0].keep : L.indexOf(v.primary.pos);
      // Where the primary caret is drawn (none: not drawn).
      const drawnCaret = carets.find((x) => x.c === v.primary);
      const pcs = drawnCaret !== undefined ? [{ y: drawnCaret.y, h: drawnCaret.h }] : folded.length > 0 && yAt.has(ci) ? [{ y: yOf(ci), h: lh }] : [];
      // A caret on the document's first or last line keeps that end in
      // view, its padding with it: the view is then at the end.
      const firstOne = first === 0 && L.bof && shownFrom(ctx, ci - 1, -1) < 0;
      const lastOne = atEnd && L.eof && shownFrom(ctx, ci + 1, 1) >= L.count;
      for (const pc of pcs) {
        if (this.want === "center") sy = pc.y - h / 2;
        else if (pc.y < sy) sy = pc.y;
        else if (pc.y + pc.h > sy + h) sy = pc.y + pc.h - h;
        if (firstOne) sy = Math.min(sy, 0);
        if (lastOne) sy = Math.max(sy, cr.height - h);
      }
      if (!pcs.length) {
        // Not drawn: start again from its line.
        const back = this.want === "center" ? h / 2 : ci < ti ? lh : h - 3 * lh;
        v.setDocTop(L.starts[ci], -Math.max(0, back));
        return { again: true, carets: [], wait: [] };
      }
      this.want = "none";
    }
    // At the document's ends: its end stops at the view's bottom; there is
    // no space above its start.
    if (atEnd && L.eof) sy = Math.min(sy, cr.height - h);
    if (first === 0 && L.bof) sy = Math.max(sy, 0);
    // The new top: the last line starting at or above the scroll position.
    let k = 0;
    while (k + 1 < lineY.length && lineY[k + 1].y <= sy) k++;
    v.setDocTop(L.starts[lineY[k].line], sy - lineY[k].y);
    this.sy = sy;
    // How far the view went past what was asked (held at an end, or kept
    // on the cursor), in pixels.
    this.moved += sy - asked;
    // Drawn too little above or below (an offset past what was estimated)?
    const again = (sy < lineY[0].y && first > 0) || (sy + h > bottom && !atEnd);
    return { again, carets, wait: [] };
  }

  // ---------------------------------------------------------------- blocks

  // ---------------------------------------------------------------- bytes and points

  // The drawn piece for a caret at `p`: inside text, then at its end, an
  // anchor, then beside a concealed range.
  find(p) {
    const m = this.map;
    let lo = 0, hi = m.length;
    while (lo < hi) { const mid = (lo + hi) >> 1; if (m[mid].start <= p) lo = mid + 1; else hi = mid; }
    // The candidates by rank, the first found winning a tie.
    const ranked = [];
    for (let i = lo - 1; i >= 0 && i >= lo - 8; i--) {
      const e = m[i];
      if (p < e.start || p > e.end) continue;
      ranked.push({ rank: e.kind === "p" ? (p < e.end ? 0 : 1) : e.kind === "a" ? 2 : p === e.start ? 3 : p === e.end ? 4 : 5, e });
    }
    return ranked.sort((x, y) => x.rank - y.rank).map((x) => x.e).at(0) ?? NO_PIECE;
  }

  // Where a caret at byte `p` is drawn, in client coordinates, or null when
  // it is not drawn: as tall as its line's box (the line height of the line
  // element holding it), centred on the glyphs there.
  caretRect(p) {
    for (const e of listOf(this.find(p))) return some(caretRectOf(this.range, e, p));
    return NO_RECT;
  }

  // The byte at client point (x, y), held to the document's box.
  posFromPoint(v, x0, y0) {
    const cr = this.content.getBoundingClientRect();
    const sr = v.pane.surfaceEl.getBoundingClientRect();
    let x = Math.max(cr.left + 1, Math.min(cr.right - 1, x0));
    let y = Math.max(sr.top + 1, Math.min(sr.bottom - 1, y0));
    // Off the text (right of a short table, between blocks): into the
    // nearest line box, vertically first.
    const hit = document.elementFromPoint(x, y);
    if (hit === null || hit.closest(".l") === null || !this.body.contains(hit)) {
      const lines = this.drawn.flatMap((d) => (d.el.matches(".l") ? [d.el] : [...d.el.querySelectorAll(".l")]));
      const near = lines.map((l) => {
        const r = l.getBoundingClientRect();
        return { r, dy: y < r.top ? r.top - y : y >= r.bottom ? y - r.bottom + 1 : 0, dx: x < r.left ? r.left - x : x > r.right ? x - r.right : 0 };
      }).sort((a, b) => a.dy - b.dy || a.dx - b.dx);
      for (const n of near.slice(0, 1)) {
        x = Math.max(n.r.left + 1, Math.min(n.r.right - 1, x));
        y = Math.max(n.r.top + 1, Math.min(n.r.bottom - 1, y));
      }
    }
    for (const c of caretAt(x, y)) {
      if (this.body.contains(c.node)) return this.posAt(c.node, c.off);
    }
    return NO_POS;
  }

  // The byte at DOM point (`node`, `off`) in the body.
  posAt(node, off) {
    const text = node.nodeType === 3;
    const within = elementAt(node);
    if (within.length === 0) return NO_POS;
    const el = within[0];
    const ent = el.closest("[data-p],[data-a],[data-at]");
    if (ent !== null && this.body.contains(ent) && (ent.dataset.at === undefined || ent.firstChild !== null)) {
      const ds = ent.dataset;
      const p = ds.p, a = ds.a;
      if (p !== undefined) return some(Number(p) + byteLen(text ? node.textContent.slice(0, off) : off ? ent.textContent : ""));
      if (a !== undefined) return some(Number(a));
      return some(text && off * 2 > node.textContent.length ? Number(ds.e) : Number(ds.at));
    }
    // Between pieces (a list marker, a cell's padding) or on markup drawn as
    // nothing: the shown piece after the point in its line, else the one
    // before it.
    this.range.setStart(node, off);
    this.range.setEnd(node, off);
    const dom = this.dom;
    let lo = 0, hi = dom.length;
    while (lo < hi) { const mid = (lo + hi) >> 1; if (this.range.comparePoint(dom[mid].el, 0) < 0) lo = mid + 1; else hi = mid; }
    const box = el.closest(".l");
    const inBox = (i) => i >= 0 && i < dom.length && (box === null || box.contains(dom[i].el));
    // From piece `i` on in direction `d`, past empty concealed ranges.
    const near = (i, d) => {
      let k = i;
      while (dom[k].kind === "at" && dom[k].el.firstChild === null && inBox(k + d)) k += d;
      return dom[k];
    };
    if (inBox(lo)) return some(near(lo, 1).start);
    if (inBox(lo - 1)) return some(near(lo - 1, -1).end);
    return NO_POS;
  }

  // ---------------------------------------------------------------- motion

  // The byte at the start (`dir` -1) or end (1) of the visual line holding
  // `p` as drawn (a paragraph's wrapped line, its markup as drawn): where
  // the browser puts a point at that line's edge. An end the browser draws
  // on the next line (a wrap after a space) is the byte before it.
  rowEdge(v, p, dir) {
    const lh = v.pane.metrics().lh;
    for (const e of listOf(this.find(p))) {
      for (const box of listOf(e.el.closest(".l"))) for (const r of listOf(this.caretRect(p))) {
        const b = box.getBoundingClientRect();
        const y = r.top + (r.height > 0 ? r.height : lh) / 2;
        for (const q of listOf(this.posFromPoint(v, dir < 0 ? b.left + 1 : b.right - 1, y))) {
          const onRow = listOf(this.caretRect(q)).some((c) => Math.abs(c.top + (c.height > 0 ? c.height : lh) / 2 - y) < lh / 2);
          if (dir < 0 || onRow) return some(q);
          // (The character before it is in the text piece that holds the
          // byte before it, which may end where the next piece starts.)
          for (const before of q > 0 ? listOf(this.find(q - 1)) : []) {
            if (before.kind !== "p" || q <= before.start || q > before.end) return some(q);
            const t = before.el.textContent;
            const i = byteToIdx(t, q - before.start);
            return some(before.start + byteLen(t.slice(0, i - (i > 1 && pairAt(t, i - 2) ? 2 : 1))));
          }
          return some(q);
        }
      }
    }
    return NO_POS;
  }

  // The byte one visual line above or below `p`, at x `goal` (document px):
  // probe points beyond the caret's line until one lands on another line,
  // scrolling when the probe leaves the view.
  lineFrom(v, p, dir, goal) {
    const lh = v.pane.metrics().lh;
    const r = listOf(this.caretRect(p)).at(0);
    if (r === undefined) return NO_POS;
    let top = r.top, bot = r.top + (r.height > 0 ? r.height : lh);
    let y = dir > 0 ? bot : top;
    for (let guard = 0; guard < 2000; guard++) {
      y += dir * 3;
      const sr = v.pane.surfaceEl.getBoundingClientRect();
      if (y <= sr.top + 1 || y >= sr.bottom - 1) {
        const shift = this.scrollBy(v, dir * Math.max(lh, (v.pane.size.h > 0 ? v.pane.size.h : sr.height) / 2));
        if (shift === 0) return NO_POS;
        y -= shift; top -= shift; bot -= shift;
        continue;
      }
      const x = this.content.getBoundingClientRect().left + goal;
      // A block drawn by its program is stepped into, as the editor steps
      // into one: onto its first line going down, its last going up, where
      // the cursor shows its source.
      for (const at of drawnBlockAt(this.content, x, y)) {
        if (dir > 0) return some(at.start);
        const L = v.buf.held;
        const i = L.indexOf(at.end);
        return some(i < 0 ? at.end : L.starts[i]);
      }
      for (const q of listOf(this.posFromPoint(v, x, y))) {
        const below = listOf(this.caretRect(q)).some((b) => (dir > 0 ? b.top >= bot - 2 : b.top + (b.height > 0 ? b.height : lh) <= top + 2));
        if (below) return some(q);
      }
    }
    return NO_POS;
  }

  // Scroll by `dy` pixels and draw: how far the view really moved (less at
  // the document's ends).
  scrollBy(v, dy) {
    v.setDocTop(v.top, v.topPx + dy);
    v.pane.renderDoc(v);
    return dy + this.moved;
  }

  // The caret's x in document px.
  caretX(p) {
    return listOf(this.caretRect(p)).map((r) => r.left - this.content.getBoundingClientRect().left).at(0) ?? NO_POS;
  }
}

