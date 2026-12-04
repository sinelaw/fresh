// Where rows start, for scrolling, motions and the scrollbar: rows found
// by walking the layout's own rows (layout.js) from a place a row is known
// to start, never by a wrap rule of their own.
//
// A short line is walked from its start. A long one keeps a row index: the
// byte where every ROWS_PER_MARK-th row starts (a wrap checkpoint), so rows
// near any byte are found by walking forward from the nearest checkpoint.
// Without wrapping, it keeps the column of a cluster boundary now and then
// instead, so the columns on screen are drawn without laying the line out
// from its start.
//
// The index is built lazily: the rows a view needs first, the rest in
// background slices bounded in bytes (`work`). It is kept under one layout
// key (width, tab size, the generation of layout-changing decorations):
// another key starts it afresh. An edit inside a long line keeps the
// checkpoints before it and holds those after it aside, moved through the
// edit; the next walk past the edit re-wraps from a checkpoint before it
// until a row starts where a held one did, and takes the rest back with
// their row numbers moved (a line with no break opportunities never
// realigns, so its rows after the edit are found again in the background).

import { blockRows, blockOf, blockLast, nextShown, prevShown, ignoreMark, columnIn } from "./layout.js";
import { byteLen } from "./utf8.js";
import { found } from "./maybe.js";
import { clustersAround, TAB } from "./clusters.js";
import { Lines } from "./buffer.js";

// A line this long, in bytes, is indexed.
export const LONG_LINE = 16 * 1024;
// Rows between wrap checkpoints.
const ROWS_PER_MARK = 32;
// Bytes walked by one background slice.
const WORK_BYTES = 64 * 1024;

// A checkpoint: a row's number in its line and the byte (from the line's
// start) where it starts; without wrapping, a column and the byte of the
// cluster boundary there.
/** type Mark = {ord: Number, at: Number} */
/** function markOf(ord: Number, at: Number) => Mark */
function markOf(ord, at) { return { ord, at }; }
// A long line's index: its length in bytes; its checkpoints, in order;
// the last row start (or marked column) walked to, every one before it
// known; whether the walk reached the line's end. `held`: checkpoints from
// before an edit, past `upto`, moved through it, to take back once a walk
// meets one; `heldDone` whether they reached the line's end.
/** type LineRows = {
 *   len: Number,
 *   marks: Mark[],
 *   upto: Mark,
 *   done: Boolean,
 *   held: Mark[],
 *   heldDone: Boolean,
 * } */
/** function freshRows(len: Number) => LineRows */
function freshRows(len) { return { len, marks: [markOf(0, 0)], upto: markOf(0, 0), done: false, held: [], heldDone: false }; }

// The last checkpoint of `marks` at or before byte `at`.
/** function markBefore(marks: Mark[], at: Number) => Mark */
function markBefore(marks, at) {
  let lo = 0, hi = marks.length - 1;
  while (lo < hi) {
    const mid = (lo + hi + 1) >> 1;
    if (marks[mid].at <= at) lo = mid; else hi = mid - 1;
  }
  return marks[lo];
}

// A view's row index, for its layout key; its lines by where they start,
// in bytes from the held text's start (an edit before the held window
// moves neither).
export class RowIndex {
  constructor() {
    this.key = "";
    this.wrap = false;
    /** this.lines: Map<Number, LineRows> */
    this.lines = new Map();
  }
  // Rows laid out under `key` from now on (another key: start afresh).
  use(key, wrap) {
    if (key === this.key) return;
    this.key = key;
    this.wrap = wrap;
    this.lines = new Map();
  }
  // The held text changed (a buffer's TextChange): the lines an edit
  // touched keep what is still true of them.
  /** method change(c: TextChange) => Undefined */
  change(c) {
    if (c.kind === "held") { this.lines = new Map(); return; }
    const n = byteLen(c.text), at = c.at, gone = c.removed;
    /** const kept: Map<Number, LineRows> */
    const kept = new Map();
    for (const [start, e] of this.lines) {
      const r = at - start;
      // Before the line (and not into it), after it, or in it; an edit
      // that makes it other lines (a newline typed, or its own removed)
      // leaves it to be indexed again.
      if (start > at + gone) kept.set(start + n - gone, e);
      else if (r > e.len) kept.set(start, e);
      else if (r >= 0 && !c.text.includes("\n") && r + gone <= e.len) kept.set(start, this.wrap ? edited(e, r, gone, n) : cutAt(e, r, n - gone));
    }
    this.lines = kept;
  }

  // Line `li`'s index, when it has one (a long line on its own): made when
  // first asked for. A list of at most one.
  /** method of(x: TextLayout, li: Number) => LineRows[] */
  of(x, li) {
    const L = x.L;
    if (L.lens[li] < LONG_LINE || blockOf(x, li) !== li || blockLast(x, li) !== li) return [];
    const key = L.starts[li] - L.start;
    const have = this.lines.get(key);
    if (have !== undefined) return [have];
    const made = freshRows(L.lens[li]);
    this.lines.set(key, made);
    return [made];
  }

  // Walk line `li`'s rows (an indexed one, `e`) from checkpoint `from`:
  // `visit(row, ord)` for each, until it answers false or the line ends.
  // What the walk passes beyond `upto` goes into the index.
  /** method walk(
   *   x: TextLayout,
   *   e: LineRows,
   *   li: Number,
   *   from: Mark,
   *   visit: (Row, Number) => Boolean,
   * ) => Undefined */
  walk(x, e, li, from, visit) {
    const ls = x.L.starts[li];
    let ord = from.ord;
    for (const row of blockRows(x, li, ls + from.at, 0, Infinity, ignoreMark)) {
      if (row.kind !== "text") continue;
      const at = (row.start ?? ls) - ls;
      if (at > e.upto.at) {
        if (ord - e.marks[e.marks.length - 1].ord >= ROWS_PER_MARK) e.marks.push(markOf(ord, at));
        e.upto = markOf(ord, at);
        rejoin(e, ord, at);
      }
      if (endsLine(x, li, row)) e.done = true;
      if (!visit(row, ord)) return;
      ord++;
    }
  }
  // Index line `li` (`e`) up to byte `at` from its start (or its end).
  /** method reach(x: TextLayout, e: LineRows, li: Number, at: Number) => Undefined */
  reach(x, e, li, at) {
    if (e.done || e.upto.at >= at) return;
    if (this.wrap) this.walk(x, e, li, e.upto, () => !e.done && e.upto.at < at);
    // A cluster takes at most TAB columns a byte (a tab), so a walk to
    // that column has passed `at`.
    else this.reachColumn(x, e, li, e.upto.ord + TAB * (at - e.upto.at) + 1);
  }
  // Without wrapping: index line `li` (`e`) up to column `col`.
  /** method reachColumn(x: TextLayout, e: LineRows, li: Number, col: Number) => Undefined */
  reachColumn(x, e, li, col) {
    if (e.done || e.upto.ord >= col) return;
    const ls = x.L.starts[li];
    const mark = (c, b) => {
      e.upto = markOf(c, b - ls);
      e.marks.push(e.upto);
    };
    for (const row of blockRows(x, li, ls + e.upto.at, e.upto.ord, col, mark)) {
      if (row.kind === "text" && endsLine(x, li, row)) e.done = true;
    }
  }

  // Index the long lines not done yet a slice further: whether any is
  // still not done.
  /** method work(x: TextLayout) => Boolean */
  work(x) {
    const L = x.L;
    for (const [start, e] of this.lines) {
      if (e.done) continue;
      const li = L.indexOf(L.start + start);
      if (li < 0 || L.starts[li] !== L.start + start) { this.lines.delete(start); continue; }
      this.reach(x, e, li, e.upto.at + WORK_BYTES);
      return true;
    }
    return false;
  }
}

// Whether text row `r` is the last of line `li`: it ends the line, or
// the held part of a line a window cuts.
/** function endsLine(x: TextLayout, li: Number, r: Row) => Boolean */
function endsLine(x, li, r) { return r.eol !== null || r.end === x.L.lineEnd(li); }

// Checkpoints `e` through an edit at byte `r` of its line that removed
// `gone` bytes and inserted `n`: those before the row holding the edit
// kept; those after it held aside, moved (any held from an edit before
// are dropped: their row numbers are another edit's).
/** function edited(e: LineRows, r: Number, gone: Number, n: Number) => LineRows */
function edited(e, r, gone, n) {
  // The row holding the edit may start elsewhere now: keep the checkpoints
  // before the last one before it.
  const before = e.marks.filter((m) => m.at < r);
  const marks = before.length > 1 ? before.slice(0, -1) : [markOf(0, 0)];
  const held = e.marks.filter((m) => m.at >= r + gone && m.at > 0).map((m) => markOf(m.ord, m.at + n - gone));
  return { len: e.len + n - gone, marks, upto: marks[marks.length - 1], done: false, held, heldDone: e.done };
}
// Column checkpoints `e` cut at byte `r` (the line `d` bytes longer):
// those before it kept.
/** function cutAt(e: LineRows, r: Number, d: Number) => LineRows */
function cutAt(e, r, d) {
  const kept = e.marks.filter((m) => m.at < r);
  const marks = kept.length > 0 ? kept : [markOf(0, 0)];
  return { len: e.len + d, marks, upto: marks[marks.length - 1], done: false, held: [], heldDone: false };
}
// A walk reached row `ord` at byte `at`: a checkpoint held from before an
// edit there realigns the rows, and the held ones after it come back,
// their row numbers moved; those it passed are gone.
/** function rejoin(e: LineRows, ord: Number, at: Number) => Undefined */
function rejoin(e, ord, at) {
  if (e.held.length === 0) return;
  const k = e.held.findIndex((m) => m.at >= at);
  if (k < 0) { e.held = []; return; }
  const m = e.held[k];
  if (m.at !== at) { e.held = e.held.slice(k); return; }
  const d = ord - m.ord;
  const rest = e.held.slice(k + 1).map((h) => markOf(h.ord + d, h.at));
  e.marks.push(...rest);
  e.upto = rest.length > 0 ? rest[rest.length - 1] : e.upto;
  e.done = e.heldDone;
  e.held = [];
  e.heldDone = false;
}

// ---------------------------------------------------------------- walking rows

// Where a walk of rows cuts a row short: with wrapping, nowhere; without,
// at once (each block is one row, and only its place matters).
/** function walkCol(x: TextLayout) => Number */
function walkCol(x) { return x.o.wrap ? Infinity : 0; }

// A text row's address: the byte it starts at.
/** function startOf(r: Row) => Number */
function startOf(r) { return r.start ?? 0; }

// The rows of block `li` from where `from` is, as far as the row holding
// byte `to` (`to` past the block: all of them). From the block's start, the
// virtual lines above it come first.
/** function rowsTo(x: TextLayout, idx: RowIndex, li: Number, from: Number, to: Number) => Row[] */
function rowsTo(x, idx, li, from, to) {
  /** const out: Row[] */
  const out = [];
  for (const r of blockRows(x, li, from, 0, walkCol(x), ignoreMark)) {
    if (r.kind === "text" && startOf(r) > to) break;
    out.push(r);
  }
  return out;
}
// The checkpoint to walk line `li`'s rows from to reach byte `p`: the
// line's start, or its index's nearest checkpoint (indexed that far).
/** function walkFrom(x: TextLayout, idx: RowIndex, li: Number, p: Number) => Number */
function walkFrom(x, idx, li, p) {
  const ls = x.L.starts[li];
  for (const e of idx.of(x, li)) {
    idx.reach(x, e, li, p - ls);
    return ls + markBefore(e.marks, p - ls).at;
  }
  return ls;
}

// The byte where the row holding byte `p` starts (wrapping).
/** function rowStart(x: TextLayout, idx: RowIndex, p: Number) => Number */
export function rowStart(x, idx, p) {
  const L = x.L;
  const li = blockOf(x, L.indexOf(p));
  let at = L.starts[li];
  for (const r of rowsTo(x, idx, li, walkFrom(x, idx, li, p), p)) if (r.kind === "text") at = startOf(r);
  return at;
}

// Where a view's top row starts, for the byte the view was scrolled to
// (`top`): the start of the row holding it, when the rows there are known
// (a short line, or a long one indexed that far); else `top` itself,
// trusted as a row start until they are (a long line drawn first where the
// view is, after a width change or a jump, its index built behind).
/** function settledTop(x: TextLayout, idx: RowIndex, top: Number) => Number */
export function settledTop(x, idx, top) {
  const L = x.L;
  const li = blockOf(x, L.indexOf(top));
  if (!x.o.wrap) return L.starts[li];
  for (const e of idx.of(x, li)) if (!e.done && e.upto.at < top - L.starts[li]) return top;
  return rowStart(x, idx, top);
}

// A place in the rows, as a view's top is: the start of a text row and how
// many rows drawn from there come before it (`skip`). A virtual row is
// drawn from the text row it goes with: those above a block from the
// block's start (which draws them first), those below it from its last
// text row (after the text). Without virtual rows, `skip` is 0.
/** type Placed = {row: Row, top: Number, skip: Number} */

// The rows of block `li` from byte `from` (its start, or where one of its
// rows starts), each with its place.
/** function placed(x: TextLayout, li: Number, from: Number) => Iterator<Placed> */
function* placed(x, li, from) {
  let top = from, skip = 0;
  for (const row of blockRows(x, li, from, 0, walkCol(x), ignoreMark)) {
    if (row.kind === "text" && startOf(row) !== top) { top = startOf(row); skip = 0; }
    yield { row, top, skip };
    skip++;
  }
}

// Whether place (`top`, `skip`) comes before (`top2`, `skip2`).
/** function earlier(top: Number, skip: Number, top2: Number, skip2: Number) => Boolean */
export function earlier(top, skip, top2, skip2) { return top < top2 || (top === top2 && skip < skip2); }

// The `skip` of the text row starting at `p`'s place: the virtual rows
// above its block when it starts the block (drawn from there first), else
// none.
/** function textPlace(x: TextLayout, p: Number) => Number */
export function textPlace(x, p) {
  const L = x.L;
  for (const at of placed(x, blockOf(x, L.indexOf(p)), p)) if (at.row.kind === "text") return at.skip;
  return 0;
}

// A walk of rows: where it landed (a place) and how many rows it moved.
/** type Landed = {top: Number, skip: Number, moved: Number} */

// From the row at place (`top`, `skip`), `n` rows down, as drawn from
// there (`text`: counting only text rows, from the text row at or after
// it, and landing on one; else virtual ones too, and landing on any). It
// stops at the last row (`text`: the last text row).
/** function rowsDown(
 *   x: TextLayout,
 *   idx: RowIndex,
 *   top: Number,
 *   skip: Number,
 *   n: Number,
 *   text: Boolean,
 * ) => Landed */
export function rowsDown(x, idx, top, skip, n, text) {
  const L = x.L;
  let li = blockOf(x, L.indexOf(top));
  let from = top, passed = 0, moved = 0;
  /** let last: Landed */
  let last = { top, skip, moved: 0 };
  while (li < L.count) {
    for (const at of placed(x, li, from)) {
      if (passed < skip) { passed++; continue; }
      if (text && at.row.kind !== "text") continue;
      if (moved >= n) return { top: at.top, skip: at.skip, moved };
      last = { top: at.top, skip: at.skip, moved };
      moved++;
    }
    li = nextShown(x, li, blockLast(x, li));
    if (li < L.count) from = L.starts[li];
  }
  return last;
}

// The rows before the one at place (`top`, `skip`), nearest first: a
// checkpoint's worth of a long line at a time.
/** function rowsBefore(
 *   x: TextLayout,
 *   idx: RowIndex,
 *   top: Number,
 *   skip: Number,
 * ) => Iterator<Placed> */
function* rowsBefore(x, idx, top, skip) {
  const L = x.L;
  let li = blockOf(x, L.indexOf(top));
  // Those drawn from `top` before it.
  /** const passed: Placed[] */
  const passed = [];
  for (const at of placed(x, li, top)) {
    if (passed.length >= skip) break;
    passed.push(at);
  }
  for (let k = passed.length - 1; k >= 0; k--) yield passed[k];
  let hi = top;
  for (;;) {
    const ls = L.starts[li];
    if (hi === Infinity || hi > ls) {
      const lo = hi === Infinity ? walkFrom(x, idx, li, L.lineEnd(blockLast(x, li))) : walkFrom(x, idx, li, hi - 1);
      /** const rows: Placed[] */
      const rows = [];
      for (const at of placed(x, li, lo)) {
        if (at.row.kind === "text" && startOf(at.row) >= hi) break;
        rows.push(at);
      }
      for (let k = rows.length - 1; k >= 0; k--) yield rows[k];
      hi = lo;
      if (lo > ls) continue;
    }
    li = prevShown(x, li);
    if (li < 0) return;
    hi = Infinity;
  }
}

// From the row at place (`top`, `skip`), `n` rows up (`text` as for
// rowsDown). It stops at the first row.
/** function rowsUp(
 *   x: TextLayout,
 *   idx: RowIndex,
 *   top: Number,
 *   skip: Number,
 *   n: Number,
 *   text: Boolean,
 * ) => Landed */
export function rowsUp(x, idx, top, skip, n, text) {
  let moved = 0, at = top, atSkip = skip;
  if (n <= 0) return { top, skip, moved };
  for (const b of rowsBefore(x, idx, top, skip)) {
    if (text && b.row.kind !== "text") continue;
    moved++;
    at = b.top;
    atSkip = b.skip;
    if (moved >= n) break;
  }
  return { top: at, skip: atSkip, moved };
}

// Without wrapping: where block `li` is drawn from to show column `col`
// on: the line's start, or for a long line the nearest marked column
// before it (its byte and column).
/** function columnStart(
 *   x: TextLayout,
 *   idx: RowIndex,
 *   li: Number,
 *   col: Number,
 * ) => {at: Number, col: Number} */
export function columnStart(x, idx, li, col) {
  const ls = x.L.starts[li];
  for (const e of idx.of(x, li)) {
    idx.reachColumn(x, e, li, col);
    let m = e.marks[0];
    for (const k of e.marks) if (k.ord <= col) m = k;
    return { at: ls + m.at, col: m.ord };
  }
  return { at: ls, col: 0 };
}
// Without wrapping: the column byte `p` is drawn at in its line.
/** function columnOf(x: TextLayout, idx: RowIndex, p: Number) => Number */
export function columnOf(x, idx, p) {
  const L = x.L;
  const li = blockOf(x, L.indexOf(p));
  const ls = L.starts[li];
  let from = { at: ls, col: 0 };
  for (const e of idx.of(x, li)) {
    idx.reach(x, e, li, p - ls);
    const m = markBefore(e.marks, p - ls);
    from = { at: ls + m.at, col: m.ord };
  }
  // A cluster takes at most TAB columns a byte (a tab): a row cut there
  // has passed `p`.
  for (const r of blockRows(x, li, from.at, from.col, from.col + TAB * (p - from.at) + 1, ignoreMark)) {
    if (r.kind === "text") return columnIn(r, p);
  }
  return 0;
}

// ---------------------------------------------------------------- scrolling together

// The rows each held line takes, virtual rows included (a block's on its
// first line; none for its other lines, or for lines folded away): a
// pane's layout as the editor's scroll sync lines two panes of one text
// up by (wasm.js `syncRows`).
/** function lineRows(x: TextLayout) => Number[] */
export function lineRows(x) {
  const L = x.L;
  /** const out: Number[] */
  const out = new Array(L.count).fill(0);
  for (let li = 0; li < L.count;) {
    let n = 0;
    for (const _r of blockRows(x, li, L.starts[li], 0, walkCol(x), ignoreMark)) n++;
    out[li] = n;
    li = nextShown(x, li, blockLast(x, li));
  }
  return out;
}
// How many of the rows `lineRows` gives each held line are drawn above
// its text (the virtual rows above a block, on its first line): with
// them, an unwrapped pane's rows as the editor lines a comparison's two
// panes up by (wasm.js `syncFlatRows`).
/** function rowsAbove(x: TextLayout) => Number[] */
export function rowsAbove(x) {
  const L = x.L;
  /** const out: Number[] */
  const out = new Array(L.count).fill(0);
  for (let li = 0; li < L.count;) {
    out[li] = textPlace(x, L.starts[li]);
    li = nextShown(x, li, blockLast(x, li));
  }
  return out;
}
// How many rows of its block are above the row starting at `top` (the
// virtual rows above the block's first line drawn when the top is its
// start, so none then).
/** function rowsInto(x: TextLayout, top: Number) => Number */
export function rowsInto(x, top) {
  const L = x.L;
  const li = blockOf(x, L.indexOf(top));
  if (top === L.starts[li]) return 0;
  let n = 0;
  for (const r of blockRows(x, li, L.starts[li], 0, walkCol(x), ignoreMark)) {
    if (r.kind === "text" && startOf(r) >= top) break;
    n++;
  }
  return n;
}

// ---------------------------------------------------------------- the scrollbar

// Where row `top` is in the held text, from 0 to 1: without wrapping by
// lines (each a row); with it by bytes, as rows are not all counted (a
// screen shows `shown` bytes).
/** function fractionOf(
 *   x: TextLayout,
 *   top: Number,
 *   rows: Number,
 *   shown: Number,
 * ) => {at: Number, size: Number} */
export function fractionOf(x, top, rows, shown) {
  const L = x.L;
  if (!x.o.wrap) {
    const n = Math.max(1, L.count);
    return { at: L.indexOf(top) / n, size: Math.min(1, rows / n) };
  }
  const held = Math.max(1, L.lineEnd(L.count - 1) - L.start);
  return { at: (top - L.start) / held, size: Math.min(1, shown / held) };
}
// The top for fraction `f` of the held text (the inverse of fractionOf):
// a line's start, or with wrapping the start of the row holding the byte
// there.
/** function topAtFraction(x: TextLayout, idx: RowIndex, f: Number) => Number */
export function topAtFraction(x, idx, f) {
  const L = x.L;
  const t = Math.max(0, Math.min(1, f));
  if (!x.o.wrap) return L.starts[Math.min(L.count - 1, Math.floor(t * L.count))];
  const p = L.start + Math.floor(t * (L.lineEnd(L.count - 1) - L.start));
  const li = L.indexOf(p);
  const ls = L.starts[li];
  const text = L.lines[li];
  // The character there (in a line's text: a newline's byte is its end).
  const n = L.idxBefore(li, p - ls);
  const around = clustersAround(text, n);
  return rowStart(x, idx, L.posAt(li, around.on || n >= text.length ? n : around.prev));
}
