// Visual layout of a buffer: source lines and decorations to rows of
// monospace cells, at the view's own width (a compose view's is its page
// width). This is the one wrap rule: painting, scrolling, motions, clicks
// and the scrollbar all read rows from here (rows.js keeps where the rows of
// long lines start), so they agree. It follows the editor's view pipeline
// (soft breaks, then conceals, then inline text, then wrapping).
//
//  * A cell is a grapheme cluster (clusters.js), as many columns wide as
//    the terminal editor measures it; a tab reaches the next tab stop.
//  * A soft break ends a row before its byte; the next row starts with the
//    break's prefix and indent. A space at its byte is the break and is not
//    drawn.
//  * A conceal draws its text instead of [start, end) (its parts styled
//    their own way); one that covers a newline joins the next source line
//    onto the same row.
//  * A conceal or a soft break with a scope is active while a cursor is in
//    that range, or while none is, as it asks (`active`), so the source
//    shows where the user is editing.
//  * Inline text is drawn before or after the character at its position
//    (`spaced`: held off its neighbours by a space, as the editor pads it),
//    with `edge` at the right edge of the row it falls in, or with `pad` at
//    the end of the row, padded out to that column.
//  * Lines are whole rows above or below their position's line.
//  * With wrapping on, a row breaks after the last space or tab that fits
//    (else before the cluster that does not fit). A row's state at its
//    start is its byte alone, so rows can be laid out from any row start
//    and come out as they would from the line's start.
//  * A view's folds hide whole lines after a fold's first line.
// A decoration with `when` applies only to a view in that mode.
//
// A block is what is laid out as one: a source line, with the lines that
// conceals covering its newlines join onto it.

/** import type { Decor } from "./decor.js" */
import { listOf, found } from "./maybe.js";
import { Lines } from "./buffer.js";
import { EMPTY, restyler, drawnOf, plainStyle } from "./paint.js";
import { clustersIn, unitsOf, bytesOf, widthOf, widthFrom, textWidth, drawnByteAt, byteCell } from "./clusters.js";
import { byteToIdx, byteLen } from "./utf8.js";

// A folded line's marker; a shown tab or space.
const FOLD_MARK = drawnOf(plainStyle("editor.line_number_fg", null));
const WHITESPACE = restyler(plainStyle("editor.whitespace_indicator_fg", null));

// UTF-16 units of a line read for clusters at a time.
const SLICE_UNITS = 4096;

export const applies = (d, mode) => d.when === "always" || d.when === mode;
export const cursorIn = (cursors, r) => cursors.some((c) => c >= r.start && c < Math.max(r.end, r.start + 1));
// Whether a conceal or a soft break is active for carets `cursors`: always
// without a scope, else while a caret is in [start, end) of it or while
// none is, as `ifCursorIn` says (the editor's activation).
/** function active(scope: Range | Null, ifCursorIn: Boolean, cursors: Number[]) => Boolean */
export function active(scope, ifCursorIn, cursors) {
  return scope === null || cursors.some((c) => c >= scope.start && c < scope.end) === ifCursorIn;
}

// A row's cell: its cluster, the byte it shows (none: text that is not the
// buffer's), its style and its width in columns.
// A row: of source text ("text": its block's first line, whether it
// continues a wrapped line, the byte where its line ends when it does
// (none: it wraps, a conceal runs on, or it is cut short), the background
// its last overlay carries to the edge) or a plugin's whole row ("virtual",
// no line). A text row records the source bytes it shows, [start, end):
// one row's end is the next one's start. `col0`: the column its first cell
// is at (a long line drawn without wrapping is drawn from the columns on
// screen); `col`: the column after its last. `edge`: inline texts held for
// the row's right edge, each with the index of the cell it goes with (a
// word moved to the next row takes those of its cells along).
/** type Row = {
 *   kind: String,
 *   cells: Cell[],
 *   col0: Number,
 *   col: Number,
 *   lineIdx: Number | Null,
 *   cont: Boolean,
 *   eol: Number | Null,
 *   fill: String | Null,
 *   edge: {text: InlineText, at: Number}[],
 *   start: Number | Null,
 *   end: Number | Null,
 *   glyph: GutterGlyph[],
 *   tab: Number,
 *   rtl: Boolean,
 *   lv: Number[],
 * } */
/** function textRow(
 *   lineIdx: Number,
 *   cont: Boolean,
 *   start: Number,
 *   col0: Number,
 *   tab: Number,
 * ) => Row */
function textRow(lineIdx, cont, start, col0, tab) { return { kind: "text", cells: [], col0, col: col0, lineIdx, cont, eol: null, fill: null, edge: [], start, end: start, glyph: [], tab, rtl: false, lv: [] }; }
// (`glyph`: its virtual line's mark in the gutter.)
/** function virtualRow(glyph: GutterGlyph[], tab: Number) => Row */
function virtualRow(glyph, tab) { return { kind: "virtual", cells: [], col0: 0, col: 0, lineIdx: null, cont: false, eol: null, fill: null, edge: [], start: null, end: null, glyph, tab, rtl: false, lv: [] }; }

// Decorations by position, typed.
/** function noConceals() => Map<Number, Conceal> */
function noConceals() { return new Map(); }
/** function noInlines() => Map<Number, InlineText[]> */
function noInlines() { return new Map(); }
/** function noBreaks() => Map<Number, SoftBreak> */
function noBreaks() { return new Map(); }
// A line's active decorations: its conceals, soft breaks and inline texts
// by position, and the virtual lines at it in their order.
/** type LineDecor = {
 *   conceals: Map<Number, Conceal>,
 *   breaks: Map<Number, SoftBreak>,
 *   inlines: Map<Number, InlineText[]>,
 *   vlines: VirtualLine[],
 * } */
/** function noLineDecor() => Map<Number, LineDecor> */
function noLineDecor() { return new Map(); }

// What rows are laid out from: a buffer's held lines `L`, its decorations
// `d` (decor.js), asked for the lines the layout reaches, and the view's
// options. `o`: {mode, wrap, width, tab, cursors, folds:[{start,end}]
// (line indices), styleAt(b, li, idx), styleAtByte(b), whitespace,
// extendAt(start, b)}.
/** type TextLayout = {L: Lines, d: Decor, o: LayoutOptions, decor: Map<Number, LineDecor>} */
/** function layoutOf(L: Lines, d: Decor, o: LayoutOptions) => TextLayout */
export function layoutOf(L, d, o) { return { L, d, o, decor: noLineDecor() }; }
// The same layout without styles: for walking rows, which only their
// places matter for.
/** function measuring(x: TextLayout) => TextLayout */
export function measuring(x) {
  const o = x.o;
  return { L: x.L, d: x.d, decor: x.decor, o: { ...o, styleAt: () => EMPTY, styleAtByte: () => EMPTY, extendAt: () => null } };
}
// What a layout's rows depend on, but for the text itself: rows laid out
// under one key can be kept while the text changes (rows.js).
/** function layoutKey(x: TextLayout, gen: Number) => String */
export function layoutKey(x, gen) {
  const o = x.o;
  return `${o.mode}:${o.wrap ? String(o.width) : "-"}:${o.tab}:${gen}`;
}

// Line `li`'s active decorations, gathered when a layout first reaches it.
/** function decorOf(x: TextLayout, li: Number) => LineDecor */
function decorOf(x, li) {
  const hit = x.decor.get(li);
  if (hit !== undefined) return hit;
  const { L, d, o } = x;
  const ls = L.starts[li], le = L.lineEnd(li) + 1;
  const conceals = noConceals();
  for (const c of d.concealsIn(ls, le)) {
    if (c.end <= c.start || !applies(c, o.mode) || !active(c.scope, c.ifCursorIn, o.cursors)) continue;
    const prev = conceals.get(c.start);
    if (prev === undefined || prev.end < c.end) conceals.set(c.start, c);
  }
  const breaks = noBreaks();
  for (const k of d.breaksIn(ls, le)) if (applies(k, o.mode) && active(k.scope, k.ifCursorIn, o.cursors) && !breaks.has(k.pos)) breaks.set(k.pos, k);
  const inlines = noInlines();
  for (const v of d.inlinesIn(ls, le)) {
    if (applies(v, o.mode)) inlines.set(v.pos, [...(inlines.get(v.pos) ?? []), v]);
  }
  const vlines = d.linesIn(ls, le).filter((v) => applies(v, o.mode)).sort((a, b) => a.order - b.order);
  const made = { conceals, breaks, inlines, vlines };
  x.decor.set(li, made);
  return made;
}

// The active conceal covering line `li`'s newline (a list of at most one):
// what joins the next line onto its block.
/** function joinerOf(x: TextLayout, li: Number) => Conceal[] */
function joinerOf(x, li) {
  const { L, d, o } = x;
  if (!L.hasNewline(li)) return [];
  const nl = L.lineEnd(li);
  return d.concealsIn(nl, nl + 1).filter((c) => c.start <= nl && c.end > nl && applies(c, o.mode) && active(c.scope, c.ifCursorIn, o.cursors)).slice(0, 1);
}
// The first line of the block holding line `li`.
/** function blockOf(x: TextLayout, li: Number) => Number */
export function blockOf(x, li) {
  let k = li;
  while (k > 0 && joinerOf(x, k - 1).length > 0) k--;
  return k;
}
// The last line of the block starting at line `li`.
/** function blockLast(x: TextLayout, li: Number) => Number */
export function blockLast(x, li) {
  let k = li;
  for (;;) {
    const j = joinerOf(x, k).map((c) => x.L.indexOf(c.end)).at(0) ?? -1;
    if (j <= k) return k;
    k = j;
  }
}

// The fold whose first line is `li` (a list of at most one).
/** function foldAt(x: TextLayout, li: Number) => Range[] */
function foldAt(x, li) { return x.o.folds.filter((f) => f.start === li).slice(0, 1); }
// The line drawn after block [li, last]: past a fold starting at `li`.
/** function nextShown(x: TextLayout, li: Number, last: Number) => Number */
export function nextShown(x, li, last) {
  return foldAt(x, li).reduce((m, f) => Math.max(m, f.end), last) + 1;
}
// The first line of the block drawn before line `li` (-1: none): before a
// fold hiding that line, its first line.
/** function prevShown(x: TextLayout, li: Number) => Number */
export function prevShown(x, li) {
  if (li <= 0) return -1;
  let k = blockOf(x, li - 1);
  for (const f of x.o.folds) if (k > f.start && k <= f.end) k = blockOf(x, f.start);
  return k;
}

// The rows of the block starting at line `li`, from byte `from` (its start,
// or where one of its rows starts), in order. Rows from the block's start
// begin with the virtual lines above it; the last ones are those below.
//
// Without wrapping, a row starts at column `col0` (the column of `from`)
// and is cut short once it reaches column `stopCol`; `mark(col, b)` is told
// the column of a cluster boundary now and then on the way (rows.js keeps
// them for long lines).
/** function blockRows(
 *   x: TextLayout,
 *   li: Number,
 *   from: Number,
 *   col0: Number,
 *   stopCol: Number,
 *   mark: (Number, Number) => Undefined,
 * ) => Iterator<Row> */
export function* blockRows(x, li, from, col0, stopCol, mark) {
  const { L, o } = x;
  const width = Math.max(8, o.width);
  const atStart = from === L.starts[li] && L.startsLine(li);
  if (atStart) for (const v of decorOf(x, li).vlines) if (v.above) yield virtualOf(v, o.tab);
  let row = textRow(li, !atStart, from, col0, o.tab);
  // (Its start: a text row's is a byte, unlike a virtual row's.)
  let rowStart = from;
  let hasSrc = false;
  const put = (ch, src, style, w) => {
    row.cells.push({ ch, src, style, w });
    row.col += w;
    if (src !== null) hasSrc = true;
  };
  const putText = (text, src, style) => { putCells(row, text, src, style); if (src !== null) hasSrc = true; };
  const inlinesAt = (k, b, side) => (decorOf(x, k).inlines.get(b) ?? []).filter((v) => v.side === side);
  // The columns of the rows wrapped since the last line break (real or
  // soft): where a padded text's column is counted from, as the editor
  // counts it before it wraps.
  let segCol = 0;
  // Texts waiting for the end of the row (`pad`), padded out to their
  // column then.
  /** let pads: InlineText[] */
  let pads = [];
  const flushPads = () => {
    for (const v of pads) {
      const end = segCol + row.col + textWidth(v.text);
      const to = v.pad ?? end;
      putText(" ".repeat(Math.max(0, to - end)) + v.text, null, drawnOf(v.style));
    }
    pads = [];
  };
  // An edge text belongs to the cell it is before, or after (the one
  // before it); a padded one waits for the row's end. `atNewline`: the
  // texts are at a line break.
  const putInlines = (vs, atNewline) => {
    for (const v of vs) {
      if (v.pad !== null) pads.push(v);
      else if (v.edge) row.edge.push({ text: v, at: v.side === "after" ? row.cells.length - 1 : row.cells.length });
      else putText(spacedText(v, atNewline, row.cells.length === 0), null, drawnOf(v.style));
    }
  };
  // A row is done: the next starts at `next` with `cells` carried over (a
  // word moved down).
  const nextRow = (next, cells) => {
    const done = row;
    const kept = done.cells.length;
    const moved = done.edge.filter((e) => e.at >= kept && cells.length > 0).map((e) => ({ text: e.text, at: e.at - kept }));
    done.edge = done.edge.filter((e) => !(e.at >= kept && cells.length > 0));
    done.end = next;
    done.col = done.cells.reduce((n, c) => n + c.w, done.col0);
    segCol += done.col;
    finishRow(done, width);
    row = textRow(li, true, next, 0, o.tab);
    rowStart = next;
    hasSrc = false;
    for (const c of cells) put(c.ch, c.src, c.style, c.w);
    row.edge = moved;
    return done;
  };
  // A soft break: the row ends, its padded texts put, and the next starts
  // at `next` with the break's prefix and indent.
  // The byte a row was last soft-broken before (a list of at most one):
  // the break is not taken again there.
  /** let brokeAt: Number[] */
  let brokeAt = [];
  const softBreak = (k, next, at) => {
    flushPads();
    const done = nextRow(next, []);
    segCol = 0;
    putIndent(row, k);
    brokeAt = [at];
    return done;
  };
  // A row that starts right after a soft break starts with its indent, as
  // it does when laid out from the line's start.
  if (!atStart) {
    for (const k of breakBefore(x, from)) {
      putIndent(row, k.brk);
      brokeAt = [k.at];
    }
  }

  let cur = L.indexOf(from), last = li;
  let text = L.lines[cur], i = L.idxOf(cur, from), b = from;
  // The clusters of `text` read from `clFrom`, and the one at `i` (k).
  let cl = clustersIn(text, i, i + SLICE_UNITS), clFrom = i, k = 0, ci = i;
  const seek = (to) => { cl = clustersIn(text, to, to + SLICE_UNITS); clFrom = to; k = 0; ci = to; };
  // Where the row may break: the cell index after the last space, and the
  // byte there (a list of at most one: none yet).
  /** let breakAt: {cell: Number, byte: Number}[] */
  let breakAt = [];
  let sinceMark = 0;
  const fold = foldAt(x, li);
  let cut = false;
  for (;;) {
    // A soft break before byte b (not at the start of a row: that is where
    // the row already starts).
    const sb = hasSrc && !brokeAt.includes(b) ? found(decorOf(x, cur).breaks.get(b)) : [];
    if (sb.length > 0) {
      // A space there is the break (and is not drawn).
      if (i < text.length && text.charCodeAt(i) === 32 && decorOf(x, cur).conceals.get(b) === undefined) {
        yield softBreak(sb[0], b + 1, b);
        i += 1;
        b += 1;
        seek(i);
        breakAt = [];
        continue;
      }
      yield softBreak(sb[0], b, b);
      breakAt = [];
    }
    if (i >= text.length) {
      // End of a source line; b is its newline (or the end of the text).
      putInlines(inlinesAt(cur, b, "before"), true);
      const c = decorOf(x, cur).conceals.get(b);
      if (c !== undefined && L.hasNewline(cur)) {
        putParts(row, c.text, b, o.styleAtByte(b), c.parts);
        hasSrc = true;
        const j = L.indexOf(c.end);
        if (j < 0) { row.eol = b; break; }
        last = cur = j;
        text = L.lines[cur];
        i = L.idxOf(cur, c.end);
        b = c.end;
        seek(i);
        breakAt = [{ cell: row.cells.length, byte: b }];
        continue;
      }
      flushPads();
      if (fold.length > 0) putText(" ⋯", null, FOLD_MARK);
      putInlines(inlinesAt(cur, b, "after"), true);
      // The end of a window cut inside the line is not the line's end; a
      // CRLF's carriage return is the line break's, so the caret's end of
      // the line is before it.
      if (L.hasNewline(cur) || cur < L.count - 1 || !L.tailCut) {
        row.eol = crBefore(text, L.hasNewline(cur)) ? b - 1 : b;
        row.fill = o.extendAt(rowStart, b);
      }
      break;
    }
    const before = inlinesAt(cur, b, "before");
    const c = decorOf(x, cur).conceals.get(b);
    if (c !== undefined) {
      putInlines(before, false);
      putParts(row, c.text, b, o.styleAt(b, cur, i), c.parts);
      hasSrc = true;
      const j = L.indexOf(c.end);
      if (j < 0) { row.eol = b; break; }
      if (j !== cur) {
        last = cur = j;
        text = L.lines[cur];
      }
      i = L.idxOf(cur, c.end);
      b = c.end;
      seek(i);
      continue;
    }
    if (ci !== i) seek(i);
    if (k >= cl.n) { seek(i); }
    const units = unitsOf(cl, k), bytes = bytesOf(cl, k);
    const code = text.charCodeAt(i);
    const tab = code === 9;
    // A carriage return ending a line draws no cell (CRLF is one break).
    const crlf = code === 13 && i + 1 === text.length && crBefore(text, L.hasNewline(cur));
    let w = tab ? o.tab - (row.col % o.tab) : crlf ? 0 : widthOf(cl, k);
    const shown = before.filter((v) => !v.edge && v.pad === null).reduce((n, v) => n + textWidth(spacedText(v, false, false)), 0);
    while (o.wrap && hasSrc && row.col + shown + w > width) {
      // Move the word that does not fit onto the next row (none to move:
      // the row just ends here; a moved word this cluster still does not
      // fit after ends its row too, as a row started there would).
      const at = breakAt.filter((p) => p.cell > 0 && p.cell < row.cells.length);
      if (at.length > 0) yield nextRow(at[0].byte, row.cells.splice(at[0].cell));
      else yield nextRow(b, []);
      breakAt = [];
      if (tab) w = o.tab - (row.col % o.tab);
    }
    putInlines(before, false);
    const st = o.styleAt(b, cur, i);
    if (tab) {
      put(o.whitespace ? "→" : " ", b, o.whitespace ? WHITESPACE(st) : st, 1);
      for (let n = 1; n < w; n++) put(" ", null, st, 1);
    } else if (code === 32 && o.whitespace) put("·", b, WHITESPACE(st), 1);
    else put(drawnText(text, i, units, crlf), b, st, w);
    putInlines(inlinesAt(cur, b, "after"), false);
    i += units;
    b += bytes;
    k++;
    ci = i;
    if (code === 32 || tab) breakAt = [{ cell: row.cells.length, byte: b }];
    if (!o.wrap) {
      if (++sinceMark >= MARK_EVERY) { sinceMark = 0; mark(row.col, b); }
      if (row.col >= stopCol) { cut = true; break; }
    }
  }
  if (!cut) flushPads();
  row.end = b;
  finishRow(row, width);
  yield row;
  // The rest of a block cut short: its last line, for what follows it.
  if (cut) last = blockLast(x, li);
  // A fold hides the lines after its first.
  if (fold.length > 0) return;
  for (let n = li; n <= last; n++) for (const v of decorOf(x, n).vlines) if (!v.above) yield virtualOf(v, o.tab);
}
// Whether a line of text `text` ends in a CRLF's carriage return (it has
// a newline, held after it).
/** function crBefore(text: String, newline: Boolean) => Boolean */
export function crBefore(text, newline) { return newline && text.endsWith("\r"); }
// What the cell of the cluster of `units` UTF-16 units at index `i` of
// `text` shows: the cluster, or a byte as the editor draws it, `<XX>`
// (clusters.js `drawnByteAt`), but a CRLF's carriage return (`crlf`),
// which is drawn as none.
/** function drawnText(text: String, i: Number, units: Number, crlf: Boolean) => String */
function drawnText(text, i, units, crlf) {
  const b = crlf ? -1 : drawnByteAt(text, i);
  return b >= 0 ? byteCell(b) : text.slice(i, i + units);
}

// How many clusters apart, without wrapping, columns are marked.
const MARK_EVERY = 1024;

// A virtual line's row.
/** function virtualOf(v: VirtualLine, tab: Number) => Row */
function virtualOf(v, tab) {
  const r = virtualRow(v.glyph, tab);
  putParts(r, v.text, null, drawnOf(v.style), v.parts);
  return r;
}
// Inline text as drawn: held off its neighbours as the editor pads it
// (`spaced`) — before a character "text ", before a line break " text "
// (on an empty line, as it is), after a character " text".
/** function spacedText(v: InlineText, atNewline: Boolean, empty: Boolean) => String */
function spacedText(v, atNewline, empty) {
  if (!v.spaced) return v.text;
  if (v.side === "after") return ` ${v.text}`;
  if (!atNewline) return `${v.text} `;
  return empty ? v.text : ` ${v.text} `;
}
// A soft break's prefix and indent at the start of row `r`: the prefix,
// then spaces out to the indent (which a wider prefix overruns).
/** function putIndent(r: Row, k: SoftBreak) => Undefined */
function putIndent(r, k) {
  let n = k.indent;
  for (const p of k.prefix) {
    putCells(r, p.text, null, drawnOf(p.style));
    n -= textWidth(p.text);
  }
  if (n > 0) putCells(r, " ".repeat(n), null, EMPTY);
}
// The active soft break a row starting at byte `p` follows (a list of at
// most one): one at `p`, or one at a space just before it (which the break
// took), with the byte it is at.
/** function breakBefore(x: TextLayout, p: Number) => {brk: SoftBreak, at: Number}[] */
function breakBefore(x, p) {
  const { L } = x;
  const li = L.indexOf(p);
  if (li < 0) return [];
  const dec = decorOf(x, li);
  for (const k of found(dec.breaks.get(p))) return [{ brk: k, at: p }];
  // A space at p - 1 on the same line: the character before p, which may
  // be a wider one (p - 1 is then inside it, and no break's).
  if (dec.breaks.size === 0 || p <= L.starts[li] || !L.startsLine(li)) return [];
  if (L.lines[li].charCodeAt(L.idxOf(li, p) - 1) !== 32) return [];
  return found(dec.breaks.get(p - 1)).filter((_k) => found(dec.conceals.get(p - 1)).length === 0).map((k) => ({ brk: k, at: p - 1 }));
}
// `text` at the end of row `r`, standing for byte `src` (none: not the
// buffer's), in style `base` but where its `parts` (byte ranges of it)
// style it their way, the last covering a byte winning (as the editor
// draws a conceal's replacement overlays and a virtual line's).
/** function putParts(
 *   r: Row,
 *   text: String,
 *   src: Number | Null,
 *   base: Drawn,
 *   parts: TextPart[],
 * ) => Undefined */
function putParts(r, text, src, base, parts) {
  if (parts.length === 0) { putCells(r, text, src, base); return; }
  const len = byteLen(text);
  const cuts = [...new Set([0, len, ...parts.flatMap((p) => [p.start, p.end]).filter((n) => n > 0 && n < len)])].sort((a, b) => a - b);
  for (let k = 0; k + 1 < cuts.length; k++) {
    const a = cuts[k], z = cuts[k + 1];
    const part = parts.filter((p) => p.start <= a && a < p.end).at(-1);
    const st = part === undefined ? base : restyler(part.style)(base);
    putCells(r, text.slice(byteToIdx(text, a), byteToIdx(text, z)), src, st);
  }
}
// The cells of `text` (not the buffer's: `src` is that of what it stands
// for, or none) at the end of row `r`.
/** function putCells(r: Row, text: String, src: Number | Null, style: Drawn) => Undefined */
function putCells(r, text, src, style) {
  const c = clustersIn(text, 0, text.length);
  let i = 0;
  for (let k = 0; k < c.n; k++) {
    const u = unitsOf(c, k);
    const ch = drawnText(text, i, u, false);
    const w = ch === "\t" ? r.tab - (r.col % r.tab) : widthOf(c, k);
    r.cells.push({ ch, src, style, w });
    r.col += w;
    i += u;
  }
}
// Edge text waits for the end of its row, then sits against the width.
/** function finishRow(r: Row, width: Number) => Undefined */
function finishRow(r, width) {
  for (const { text: v } of r.edge) {
    const pad = width - r.col - widthFrom(v.text, r.col, r.tab);
    if (pad > 0) putCells(r, " ".repeat(pad), null, EMPTY);
    putCells(r, v.text, null, drawnOf(v.style));
  }
  r.edge = [];
}

// The rows from byte `top` (where a row starts) on, the first `skip` of
// them scrolled past (a top inside the virtual rows drawn with it: below
// its line, a comparison's filler rows), at most `maxRows`, across blocks
// and folds. Without wrapping, `from(li)` says where each block's row
// starts drawing: its byte and column (a long line is drawn from the
// columns on screen), and `stopCol` where it may stop.
/** function rowsFrom(
 *   x: TextLayout,
 *   top: Number,
 *   skip: Number,
 *   maxRows: Number,
 *   from: (Number) => {at: Number, col: Number},
 *   stopCol: Number,
 * ) => Row[] */
export function rowsFrom(x, top, skip, maxRows, from, stopCol) {
  const { L } = x;
  /** const rows: Row[] */
  const rows = [];
  const li0 = L.indexOf(top);
  if (li0 < 0 || maxRows <= 0) return rows;
  let li = blockOf(x, li0);
  let at = { at: top, col: 0 };
  if (!x.o.wrap) at = from(li);
  let passed = 0;
  for (;;) {
    for (const r of blockRows(x, li, at.at, at.col, stopCol, ignoreMark)) {
      if (passed < skip) { passed++; continue; }
      rows.push(r);
      if (rows.length >= maxRows) return rows;
    }
    li = nextShown(x, li, blockLast(x, li));
    if (li >= L.count) return rows;
    at = x.o.wrap ? { at: L.starts[li], col: 0 } : from(li);
  }
}
// No columns to mark.
/** function ignoreMark(col: Number, b: Number) => Undefined */
export function ignoreMark(_col, _b) {}

// ---------------------------------------------------------------- a row's cells

// The column byte `p` is drawn at in row `r` (its end: past the row).
/** function columnIn(r: Row, p: Number) => Number */
export function columnIn(r, p) {
  let col = r.col0;
  for (const c of r.cells) {
    const src = c.src;
    if (src !== null && src >= p) return col;
    col += c.w;
  }
  return col;
}
// The byte drawn at column `x` of row `r`: the cell there (its nearer
// edge), else the row's line end, else its last cell (a wrapped row keeps
// the caret on it).
/** function byteAtColumn(r: Row, x: Number) => Number */
export function byteAtColumn(r, x) {
  // A row drawn reordered (bidi; `lv` holds each cell's embedding level,
  // in the order seen): the caret goes before the cell under `x` when `x`
  // is on that cell's leading half (its right half when the cell runs right
  // to left), else after it. A right-to-left row's line ends left of its
  // cells and starts right of them.
  if (r.lv.length > 0) {
    if (r.rtl && x < r.col0) for (const b of listOf(r.eol)) return b;
    let at = r.col0;
    for (let i = 0; i < r.cells.length; i++) {
      const c = r.cells[i];
      if (x < at + c.w) {
        const rtl = (r.lv[i] ?? 0) % 2 === 1;
        const before = rtl === x >= at + c.w / 2;
        for (const b of listOf(c.src)) return before ? b : byteAfter(r, b);
      }
      at += c.w;
    }
    if (r.rtl) for (const b of listOf(r.start)) return b;
  }
  let col = r.col0;
  let last = listOf(r.start);
  for (const c of r.cells) {
    for (const b of listOf(c.src)) {
      if (col + c.w / 2 > x) return b;
      last = [b];
    }
    col += c.w;
  }
  for (const b of listOf(r.eol)) return b;
  for (const b of last) return b;
  throw new Error("a text row shows no byte");
}
// The byte after cell byte `b` of row `r`: the next cell's in logical
// order, else its line's end, else `b` (a wrapped row keeps the caret).
/** function byteAfter(r: Row, b: Number) => Number */
function byteAfter(r, b) {
  let next = listOf(r.eol);
  for (const c of r.cells) for (const s of listOf(c.src)) if (s > b && (next.length === 0 || s < next[0])) next = [s];
  for (const n of next) return n;
  return b;
}
// The column of the caret before byte `p` on row `r` (a cell running right
// to left has its leading edge on its right).
/** function caretColumn(r: Row, p: Number) => Number */
export function caretColumn(r, p) {
  let x = r.col0;
  for (let i = 0; i < r.cells.length; i++) {
    const c = r.cells[i];
    if (c.src === p) return (r.lv[i] ?? 0) % 2 === 1 ? x + c.w : x;
    x += c.w;
  }
  if (r.rtl) return r.col0;
  return x;
}
// Where End leaves the caret on row `r`: its line's end, or before its
// last cluster (a wrapped row's next row starts right after it).
/** function rowEndOf(r: Row) => Number */
export function rowEndOf(r) {
  for (const b of listOf(r.eol)) return b;
  const srcs = r.cells.flatMap((c) => listOf(c.src));
  return srcs.at(-1) ?? r.start ?? 0;
}
