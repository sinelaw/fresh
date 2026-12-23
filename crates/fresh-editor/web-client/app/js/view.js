// A pane and the views in it: one view per buffer tab, each with its own
// scroll, cursors, options and folds — all of it this client's.

/** import type { FlatSide, SyncSide } from "./wasm.js" */
import { listOf, found, some } from "./maybe.js";

import { setClass, escapeHtml } from "./dom.js";
import { layoutOf, measuring, layoutKey, rowsFrom, blockRows, blockOf, ignoreMark, applies, active, columnIn, byteAtColumn, caretColumn, rowEndOf } from "./layout.js";
import { RowIndex, rowStart, settledTop, rowsDown, rowsUp, earlier, textPlace, columnStart, columnOf, fractionOf, topAtFraction, lineRows, rowsAbove, rowsInto } from "./rows.js";
import { byteLen } from "./utf8.js";
import { clustersAround, widthFrom, wordCharAt, cellHtml } from "./clusters.js";
import { shiftPos } from "./ot.js";
import { ENSURE_AFTER, terminalOf, filePath, Lines } from "./buffer.js";
import { color, themed } from "./highlight.js";
import { OPEN, balanceOf } from "./brackets.js";
import { EMPTY, synAt, cssFor, styleKey, restyler, collisionRestyler, withWavy, plainStyle, linkAttrs } from "./paint.js";
import { LineSyntax } from "./hl.js";
import { poolOf, take, sameDrawn } from "./pool.js";
import { DocView, drawsDocument, laysOut, hiding } from "./doc.js";
import { DocIndex } from "./docindex.js";
import { PluginPanel } from "./widget_runtime.js";
import { CompositeView } from "./composite.js";
import { hasRtl, paragraphRtl, levelsOf, visualOrder, mirror, shapeUnits } from "./bidi.js";


let nextPaneId = 1;

// What a view draws over the text's own style: a bracket in the colour of
// its depth, the occurrences of the word at the cursor, the bracket pair at
// the cursor, the selection.
const RAINBOW = [1, 2, 3, 4, 5, 6].map((n) => restyler(plainStyle(`editor.bracket_rainbow_${n}`, null)));
const OCCURRENCE = restyler(plainStyle(null, "editor.occurrence_bg"));
const BRACKET = restyler({ ...plainStyle("editor.bracket_match_fg", null), bold: true, underline: true });
// The selection: its ground, and its text in `--selection-fg` where the
// skin gives one (inverse video), else in the text's own colour.
const SELECTED_GROUND = restyler(plainStyle(null, "editor.selection_bg"));
/** const SELECTED: (Drawn) => Drawn */
const SELECTED = (st) => { const s = SELECTED_GROUND(st); return { ...s, fg: `var(--selection-fg, ${s.fg ?? "var(--fg)"})` }; };
// Each buffer's bracket depth at every line start, for what its syntax
// says (`syn`: its text and colours as of `syn.gen`).
const depthCache = new WeakMap();
function rainbowDepths(buf, syn) {
  const hit = depthCache.get(buf);
  if (hit !== undefined && hit.text === buf.textGen && hit.colours === syn.gen) return hit.depths;
  const L = buf.held;
  const depths = new Int32Array(L.count + 1);
  for (let i = 0; i < L.count; i++) depths[i + 1] = depths[i] + balanceOf(syn.brackets(i));
  depthCache.set(buf, { text: buf.textGen, colours: syn.gen, depths });
  return depths;
}

// `make()` for `key`, remembered while `key` is the last one asked.
/** function remember<K, V>(memo: Map<K, V>, key: K, make: () => V) => V */
function remember(memo, key, make) {
  if (memo.has(key)) {
    const hit = memo.get(key);
    if (hit !== undefined) return hit;
  }
  const v = make();
  memo.clear();
  memo.set(key, v);
  return v;
}

// A scrollbar mark: its rank (lower wins a row) and colour.
/** type Mark = {rank: Number, color: String} */
// A view's folds: none at first (each its first and last line, as window
// line indices).
/** function noFoldSpans() => Range[] */
function noFoldSpans() { return []; }
/** function noMarks() => Map<Number, Mark> */
function noMarks() { return new Map(); }
// The theme key of a diagnostic's severity (1 error … 4 hint; an unknown
// one: an error's).
/** function diagKey(severity: Number) => String */
function diagKey(severity) { return ["diagnostic.error", "diagnostic.warning", "diagnostic.info", "diagnostic.hint"].at(severity - 1) ?? "diagnostic.error"; }

// A row's HTML: its cells in runs of one style, each run a span (a run
// of no style, key "", plain text); `fill`: the background to its edge;
// `col0`: the column its first cell is at. A cell of anything but one
// printable ASCII character is drawn in a box exactly its columns wide, so
// a fallback font that draws it wider cannot move the columns after it.
/** type Run = {key: String, style: Drawn, html: String} */
/** function rowHtml(
 *   cls: String,
 *   fill: String | Null,
 *   cells: Cell[],
 *   col0: Number,
 *   rtl: Boolean,
 * ) => String */
function rowHtml(cls, fill, cells, col0, rtl) {
  /** const runs: Run[] */
  const runs = [];
  for (const c of cells) {
    const key = c.style === EMPTY ? "" : styleKey(c.style);
    const html = cellHtml(c.ch, c.w);
    const last = runs.at(-1);
    if (last !== undefined && last.key === key) last.html += html;
    else runs.push({ key, style: c.style, html });
  }
  const spans = runs.map((x) => (x.key !== "" ? `<span style="${cssFor(x.style, x.key)}"${linkAttrs(x.style)}>${x.html}</span>` : x.html)).join("");
  const css = [fill === null ? "" : `background:${fill}`, col0 > 0 ? `${rtl ? "padding" : "margin"}-left:calc(${col0} * var(--cw))` : ""].filter((x) => x !== "").join(";");
  return `<div class="${cls}"${css === "" ? "" : ` style="${css}"`}>${cells.length > 0 ? spans : "\u200b"}</div>`;
}
// Row `r` as it is seen: its cells reordered (Unicode bidi), Arabic
// joined, and a right-to-left paragraph's row drawn up to column `right`.
// Its line's first strong character gives the paragraph's direction.
// `seen` remembers, by line, whether it has right-to-left text, so a long
// line wrapped into many rows is scanned once.
/** function bidiRow(r: Row, L: Lines, right: Number, seen: Map<Number, Boolean>) => Undefined */
function bidiRow(r, L, right, seen) {
  for (const li of listOf(r.lineIdx)) {
    const text = L.lines[li] ?? "";
    const known = seen.get(li);
    const any = known === undefined ? hasRtl(text) : known;
    if (known === undefined) seen.set(li, any);
    if (!any) return;
    const rtl = paragraphRtl(text);
    const units = r.cells.map((c) => c.ch);
    const shaped = shapeUnits(units);
    const levels = levelsOf(units, rtl);
    const order = visualOrder(levels);
    r.cells = order.map((i) => ({ ...r.cells[i], ch: levels[i] % 2 === 1 ? mirror(shaped[i]) : shaped[i] }));
    r.lv = order.map((i) => levels[i]);
    if (rtl) {
      const w = r.col - r.col0;
      r.col0 = Math.max(0, right - w);
      r.col = r.col0 + w;
      r.rtl = true;
    }
  }
}
// No screen place.
/** function noXY() => XY[] */
function noXY() { return []; }
/** function noByte() => Number | Null */
function noByte() { return null; }
/** function noCorner() => Corner[] */
function noCorner() { return []; }
/** function noFrame() => Number[] */
function noFrame() { return []; }
// A row of a wrapped line, for Home (`rowSpan`): where it starts, where
// End leaves the caret on it, and where the row before it starts.
/** type RowSpan = {start: Number, end: Number, prev: Number} */
/** function noRow() => RowSpan[] */
function noRow() { return []; }

// Presses in a row (a double or triple click): the last one's time and
// place, and how many came each close after the one before.
/** function nextClicks(last: Clicks, t: Number, x: Number, y: Number) => Clicks */
function nextClicks(last, t, x, y) {
  const close = t - last.t < 500 && Math.abs(x - last.x) < 4 && Math.abs(y - last.y) < 4;
  return { t, x, y, n: close ? last.n + 1 : 1 };
}


// The scrollbar's width (style.css `.scrollbar`).
const SCROLLBAR_PX = 12;

// A line's decorations are gathered this many UTF-16 units at a time.
const DECO_UNITS = 4096;
// Text held past a view's top, in bytes, enough for a screen of a huge
// line (fewer: the window is fetched again around the top).
const READY_BYTES = 64 * 1024;

// The scrollbar's width, in px (style.css `.scrollbar`): text stops short
// of it.
const SCROLLBAR_WIDTH = 12;

// No draw asked for yet (a pane's `pending` frame).
/** const NO_FRAME: Number | Null */
const NO_FRAME = null;

// Pane surfaces made so far for widget panels (each a new id).
let widgetSurfaces = 0;

// What a split last drew, for a miniature of it (the workspace gallery,
// gallery.js): its text rows' and gutter rows' HTML as drawn, the
// gutter's width and where the text starts (in px) and a cell's width; or
// the terminal it shows (a list of at most one id). A split that drew no
// rows (nothing shown, a plugin's panel, a document, text still loading)
// has neither.
/** type PanePicture = {
 *   rows: String[],
 *   gutter: String[],
 *   gutterW: Number,
 *   left: Number,
 *   cw: Number,
 *   terminal: Number[],
 * } */
/** function noPicture() => PanePicture */
export function noPicture() { return { rows: [], gutter: [], gutterW: 0, left: 0, cw: 0, terminal: [] }; }

// A <div> of class `cls` holding `kids`.
function div(cls, kids) {
  const d = document.createElement("div");
  d.className = cls;
  for (const k of kids) d.appendChild(k);
  return d;
}

/** function cursorWith(pos: Number, anchor: Number | Null, goalX: Number | Null) => Cursor */
export function cursorWith(pos, anchor, goalX) { return { pos, anchor, goalX }; }
// `c` moved by an edit: `move(p, after)` is where position `p` goes
// (`after`: a position at the edit's place goes after its insertion).
/** function shiftCursor(c: Cursor, move: (Number, Boolean) => Number) => Cursor */
export function shiftCursor(c, move) {
  const a = c.anchor;
  return cursorWith(move(c.pos, true), a === null ? null : move(a, false), c.goalX);
}
/** function cursorAt(pos: Number) => Cursor */
export function cursorAt(pos) { return { pos, anchor: null, goalX: null }; }
// A cursor at `pos` selecting from `anchor` (none when they meet).
/** function selecting(pos: Number, anchor: Number | Null) => Cursor */
export function selecting(pos, anchor) { return { pos, anchor: anchor === pos ? null : anchor, goalX: null }; }

// A cursor's selection, or null for none.
/** function sel(c: Cursor) => {start: Number, end: Number} | Null */
export function sel(c) {
  const a = c.anchor;
  return a === null || a === c.pos ? null : { start: Math.min(a, c.pos), end: Math.max(a, c.pos) };
}


// Copies of a view's cursors, options and folds (for another split's view).
/** function copyCursors(cs: Cursor[]) => Cursor[] */
function copyCursors(cs) { return cs.map((c) => ({ pos: c.pos, anchor: c.anchor, goalX: c.goalX })); }
/** function copyOptions(o: ViewOptions) => ViewOptions */
function copyOptions(o) { return { composeWidth: o.composeWidth, wrap: o.wrap, lineNumbers: o.lineNumbers, lineNumbersPinned: o.lineNumbersPinned, cursors: o.cursors, scrollable: o.scrollable, currentLine: [...o.currentLine], columnGuides: [...o.columnGuides] }; }
/** function copyFolds(fs: Range[]) => Range[] */
function copyFolds(fs) { return fs.map((f) => ({ start: f.start, end: f.end })); }

// A view's options: its compose width (none: the pane's), wrapping, line
// numbers (pinned: the user's own choice, which a plugin's default for the
// buffer does not override), whether its carets are drawn, and whether the
// user may scroll it (not one a widget panel owns the scrolling of);
// whether the cursor's line is highlighted (none said: the setting); a
// plugin's column guides.
/** function viewOptions(lineNumbers: Boolean) => ViewOptions */
function viewOptions(lineNumbers) { return { composeWidth: null, wrap: false, lineNumbers, lineNumbersPinned: false, cursors: true, scrollable: true, currentLine: [], columnGuides: [] }; }

// Whether view `v` shows line numbers: the user's choice once made, else
// a plugin's default for its buffer (`setLineNumbersDefault`), else the
// view's own, as the editor resolves them.
/** function showsLineNumbers(v: View) => Boolean */
export function showsLineNumbers(v) { return v.opts.lineNumbersPinned ? v.opts.lineNumbers : v.buf.lineNumbersDefault.at(0) ?? v.opts.lineNumbers; }

// One buffer as shown in one pane.
export class View {
  constructor(pane, buf) {
    // The pane it is shown in, and its buffer.
    /** this.pane: Pane */
    this.pane = pane;
    /** this.buf: Buffer */
    this.buf = buf;
    // The scroll position: the byte where the top row starts (any byte of
    // a line: a row of a wrapped line starts inside it).
    this._top = 0;
    // The byte the view was scrolled to: the top row is the one holding it
    // (at another width, another row; a resize keeps it at the top).
    this.scrolledTo = 0;
    // The rows drawn from the top row's start scrolled past (rows.js
    // `Placed`): a top inside the virtual rows above its block, or below
    // its line (the text row then scrolled past too) — a comparison's
    // filler rows, which its two panes scroll through row for row.
    this.topSkip = 0;
    // A document view's (doc.js) pixels scrolled past the top line's drawn
    // top (elsewhere 0).
    this.topPx = 0;
    // Where the rows of its long lines start, at its width (rows.js).
    this.index = new RowIndex();
    // Its height as a document (doc.js), kept line by line.
    this.docIndex = new DocIndex();
    // Every cursor: position, selection anchor (or null) and the column
    // vertical motion aims for. The first is the primary.
    this.cursors = [cursorAt(0)];
    this.mode = "source"; // or "compose"
    this.opts = viewOptions(!buf.isVirtual);
    this.folds = noFoldSpans(); // window line indices; start's line stays
    this.left = 0; // columns scrolled sideways (no wrap)
    this.preview = false; // the split's preview tab: the next preview replaces it
    // The selections Expand Selection grew from (Shrink goes back), while
    // the cursors are as it left them (`key`): none at first.
    /** this.expansions: {stack: Cursor[][], key: String} */
    this.expansions = { stack: [], key: "" };
    // The rectangle the cursors are (Alt+Shift+arrows grow it), while they
    // are as it left them: a list of at most one.
    /** this.block: {anchor: {line: Number, col: Number}, head: {line: Number, col: Number}, key: String}[] */
    this.block = [];
  }
  get primary() { return this.cursors[0]; }
  get top() { return this._top; }
  // Show the row starting at `b` at the top.
  setTop(b) { this.setRowTop(b, 0); }
  // Show the row at place (`b`, `skip`) at the top: the rows drawn from
  // the row starting at `b`, the first `skip` scrolled past.
  setRowTop(b, skip) { this._top = b; this.scrolledTo = b; this.topPx = 0; this.topSkip = skip; }
  // Show the line starting at `b` at the top of a document view, `px`
  // pixels of it scrolled past.
  setDocTop(b, px) { this._top = b; this.scrolledTo = b; this.topPx = px; this.topSkip = 0; }
  // The top row found to start at `b` (the view still scrolled to the
  // byte it was; elsewhere, the rows scrolled past it no longer its).
  rowTop(b) {
    if (b !== this._top) this.topSkip = 0;
    this._top = b;
  }
  // The primary cursor alone (the others dropped).
  keepPrimary() { this.cursors = [this.primary]; }
  // A preview tab made a tab of its own: whether it was a preview.
  /** method keepOpen() => Boolean */
  keepOpen() {
    const was = this.preview;
    this.preview = false;
    return was;
  }
  // Move the cursors and scroll through `op`, applied to the buffer
  // already. An edit (typed here, another client's) moves the cursors along;
  // a read of the file on disk leaves them where they are, for `reread` to
  // place them once all of it is applied.
  /** method shift(op: Op, from: EditFrom) => Undefined */
  shift(op, from) {
    const sp = (p, r) => shiftPos(p, op, r);
    if (from === "edit") this.cursors = this.cursors.map((c) => shiftCursor(c, sp));
    this._top = sp(this._top, false);
    this.scrolledTo = sp(this.scrolledTo, false);
    this.docIndex.shift(op);
  }
  // The cursors in the text a read of the file on disk made, as the
  // editor's `CursorsBeforeReread::after` places them. A lone cursor at the
  // end of a text that grew there follows it to the new end, as `tail -f`
  // does (a build log growing on disk); not in a text that was empty, where
  // the end is also the start (a diff streaming into a file shows from its
  // first line). Any other stays where it was, clamped to the text, its
  // selection dropped. Moving off the end stops following; returning to it
  // resumes. Returns whether it followed.
  /** method reread(read: Reread) => Boolean */
  reread(read) {
    const c = this.cursors[0];
    const follows = read.kind === "grown" && read.from > 0 && read.len > read.from
      && this.cursors.length === 1 && c.anchor === null && c.pos === read.from;
    this.cursors = this.cursors.map((c) => cursorAt(follows ? read.len : Math.min(c.pos, read.len)));
    this.normalize();
    return follows;
  }
  selection() { return sel(this.cursors[0]); }
  selections() { return this.cursors.flatMap((c) => listOf(sel(c))); }
  // Sort cursors by position (primary kept first) and merge any that met.
  normalize() {
    const prim = this.cursors[0];
    const lo = (x) => Math.min(x.pos, x.anchor ?? x.pos), hi = (x) => Math.max(x.pos, x.anchor ?? x.pos);
    const out = [];
    for (const c of [...this.cursors].sort((a, b) => lo(a) - lo(b))) {
      const last = out.length - 1;
      if (last >= 0 && (out[last].pos === c.pos || lo(c) < hi(out[last]))) { if (c === prim) out[last] = c; continue; }
      out.push(c);
    }
    const i = out.indexOf(prim);
    if (i > 0) { out.splice(i, 1); out.unshift(prim); }
    this.cursors = out.length ? out : [prim];
  }
}

// A tab of split `to` at `index` that is a copy of view `v` (of another
// split): its cursors, scroll, mode, options and folds.
export function copyTab(v, to, index) {
  const nv = new View(to, v.buf);
  to.track(nv);
  nv.cursors = copyCursors(v.cursors);
  nv.setDocTop(v.top, v.topPx);
  nv.mode = v.mode;
  nv.opts = copyOptions(v.opts);
  nv.folds = copyFolds(v.folds);
  to.views.splice(Math.min(index, to.views.length), 0, nv);
}

// What a pane asks of the editor it is in (main.js): focus, the settings
// and cell size, the editing a click or drag does, the tab, menu, hover
// and scroll events it passes on, and that its tabs changed (the page
// draws them).
/** type PaneEditor = {
 *   isActive: (Pane) => Boolean,
 *   focus: (Pane) => Undefined,
 *   drive: (Pane) => Undefined,
 *   settings: () => Settings,
 *   metrics: () => {cw: Number, lh: Number},
 *   shown: (Pane, View) => Undefined,
 *   dropIfUnshown: (Buffer) => Undefined,
 *   updateStatus: () => Undefined,
 *   syncScroll: (Pane, View) => Undefined,
 *   scrollTo: (Pane, Number) => Undefined,
 *   hover: (Pane, Number | Null, Number, Number) => Undefined,
 *   editorMenu: (Pane, Point) => Undefined,
 *   tabMenu: (Pane, View, Point) => Undefined,
 *   tabPress: (Ev, Pane, View) => Undefined,
 *   tabsChanged: () => Undefined,
 *   closeTab: (Pane, View) => Undefined,
 *   showGroup: (Group) => Undefined,
 *   closeGroup: (Group) => Undefined,
 *   run: (String) => Undefined,
 *   place: (Pane, Number, Boolean) => Undefined,
 *   selectWord: (Pane) => Undefined,
 *   selectLine: (Pane) => Undefined,
 *   setBlock: (Pane, Corner, Corner) => Undefined,
 *   toggleFold: (Pane, Number) => Undefined,
 *   viewMade: (View) => Undefined,
 *   mountTerminal: (Number, El, Boolean) => Undefined,
 *   unmountTerminal: (El) => Undefined,
 *   widgetPanel: (Buffer) => PluginPanel[],
 *   viewport: (Pane, View) => Undefined,
 *   offerLines: (Pane, View, Number[]) => Undefined,
 *   pendingLines: (Buffer, Number[]) => Number[],
 *   wordAt: (Buffer, Number) => Range | Null,
 *   lspOffers: (Buffer, String) => Boolean,
 *   bracketPair: (Buffer, Number) => {at: Number, match: Number} | Null,
 *   syntaxOf: (Buffer) => LineSyntax,
 *   indentationOf: (Buffer) => Indentation,
 *   wantColours: (Buffer, Number, Number) => Undefined,
 *   compositeOf: (Buffer) => CompositeView[],
 *   compositeSyntax: (CompositeView, Number, Number) => Span[],
 *   mouseClick: (Pane, Buffer, Number | Null, MouseAt) => Undefined,
 *   drawn: (Pane) => Undefined,
 * } */

// A press on a pane: where (the page's coordinates), its button, and
// whether Shift was held.
/** type MouseAt = {x: Number, y: Number, button: Number, shift: Boolean} */

// Where a dragged tab would drop: in split `pane`, at `index` among its
// tabs; over its tab `tab` (on its `side`, "before" or "after"), into the
// split (`tab` -1, `side` "into"), or against an edge of it (`tab` -1,
// `side` "left", "right", "top" or "bottom": a new split on that side,
// taking half of it).
/** type TabDrop = {pane: Pane, index: Number, tab: Number, side: String} */

// A plugin's buffer group (`createGroup`, app.js): its panels, each a
// split of its own, laid out in `tree`; a tab of split `host` (or shown in
// the tab of `tabOf`'s buffer).
/** type Group = {
 *   id: Number,
 *   title: String,
 *   segments: TitleSegment[],
 *   mode: String,
 *   tree: Layout<Pane>,
 *   host: Pane,
 *   panels: Map<String, Pane>,
 *   first: Pane[],
 *   tabOf: Buffer[],
 *   hidden: Pane[],
 * } */

// Each view's rows per line as a pane of two scrolled together last
// counted them (Pane `lineRowsOf`), and those above each line's text
// (Pane `rowsAboveOf`: none until asked for), and what they were counted
// for.
/** type KeptRows = {key: String, rows: Number[], above: Number[]} */
/** const lineRowsKept: WeakMap<View, KeptRows> */
const lineRowsKept = new WeakMap();

export class Pane {
  /** method constructor(editor: PaneEditor) => Undefined */
  constructor(editor) {
    /** this.editor: PaneEditor */
    this.editor = editor;
    this.id = nextPaneId++;
    // Whether it is the utility dock (the split the plugins' panels that
    // ask for it share, as the editor's `SplitRole::UtilityDock`): a file
    // opened while it is active goes to another split (`App.fileTarget`).
    /** this.dock: Boolean */
    this.dock = false;
    this.views = []; // tabs
    this.shown = []; // the view shown: one of `views`, or none
    this.unfollow = new Map(); // each view's unfollow of its buffer's edits
    // Its tabs, drawn by the page over the surface (`tabsView`), and how
    // far they are scrolled; its box as laid out (the page's resizes).
    this.tabsLeft = 0;
    /** this.box: DOMRect */
    this.box = { left: 0, top: 0, width: 0, height: 0, right: 0, bottom: 0, x: 0, y: 0 };
    // The surface: rulers, gutter, text and carets, then the scrollbar.
    this.rulersEl = div("rulers", []);
    this.gutterEl = div("gutter", []);
    this.textEl = div("text", []);
    this.caretsEl = div("carets", []);
    // Programs' pictures over the rows (`placeProgramImage`).
    this.picturesEl = div("pictures", []);
    this.marksEl = div("marks", []);
    this.thumbEl = div("thumb", []);
    this.scrollbarEl = div("scrollbar", [this.marksEl, this.thumbEl]);
    // A plugin's panel mounted into the buffer shown is drawn here instead
    // of its text (widget_runtime.js).
    this.panelEl = div("widget-panel", []);
    // (Its id names it to the tree library, which draws the panel in it.)
    widgetSurfaces += 1;
    this.panelEl.id = `widget-surface-${widgetSurfaces}`;
    // A compose view whose buffer declares its document lines is drawn as
    // a document instead of rows (doc.js).
    this.doc = new DocView();
    // A composite buffer (a side-by-side diff) is drawn here instead, as
    // the server lays it out (composite.js).
    this.compositeEl = div("composite-view", []);
    /** this.compositeShown: CompositeView[] */
    this.compositeShown = [];
    this.surfaceEl = div("surface", [this.rulersEl, this.gutterEl, this.textEl, this.picturesEl, this.caretsEl, this.doc.el, this.scrollbarEl, this.panelEl, this.compositeEl]);
    // The panel drawn in `panelEl` (a list of at most one).
    /** this.panelShown: PluginPanel[] */
    this.panelShown = [];
    // A terminal's tab shows the terminal's screen here instead. (The page
    // places the surface and this under the tabs.)
    this.termEl = div("term-box", []);
    this.marksSig = "";
    this.rows = [];
    // The rows and gutter rows on screen (pool.js), and the rulers' and
    // carets' HTML.
    this.rowsDrawn = [];
    this.gutterDrawn = [];
    this.drawn = { rulers: "", carets: "", pictures: "", cw: 0 };
    // What it drew last, as data (`PanePicture`).
    /** this.picture: PanePicture */
    this.picture = noPicture();
    // Sizes come from a ResizeObserver, never read while drawing: reading
    // layout after writing rows would force a synchronous reflow.
    this.size = { w: 0, h: 0, sb: 0 };
    this.wantX = false; // keep the cursor in view sideways at the next draw
    // The bracket pair at the cursor, by the cursor position and text it
    // was found for (the last one only).
    this.brackets = new Map();
    this.maxCols = 0; // the widest row drawn, in columns
    // The edits to the shown buffer since the rows were drawn: what a click
    // on them is mapped through (rows drawn before an edit name the bytes
    // as they were).
    /** this.sinceDrawn: Op[] */
    this.sinceDrawn = [];
    // A slice of row index work asked for (none: none).
    /** this.indexing: Number[] */
    this.indexing = [];
    this.frame = { id: NO_FRAME }; // the frame the next draw is asked for
    this.clicks = { t: -Infinity, x: 0, y: 0, n: 0 }; // presses in a row
    // The plugins' buffer groups that are tabs of this split, and the one
    // it shows in its place (a list of at most one: none, its own tab).
    /** this.groups: Group[] */
    this.groups = [];
    /** this.groupShown: Group[] */
    this.groupShown = [];
    // The group this split is a panel of (a list of at most one).
    /** this.panelOf: Group[] */
    this.panelOf = [];
  }

  // The view shown, if any.
  // The view shown, where the caller knows there is one (the commands on
  // a view run only then): it throws when the split shows none.
  get view() {
    for (const v of this.shown) return v;
    throw new Error("the split shows no view");
  }

  // Take the surface's resizes and mouse (once, after `new`).
  // Whether the editor's keys go to this pane.
  get active() { return this.editor.isActive(this); }

  listen() {
    new ResizeObserver(() => {
      // Taken off the page (its window hidden: another is shown), it keeps
      // the size and the rows it was drawn at: what a miniature of its
      // window shows (gallery.js), and what it is shown at again.
      if (!this.surfaceEl.isConnected) return;
      this.size = { w: this.surfaceEl.clientWidth, h: this.surfaceEl.clientHeight, sb: this.scrollbarEl.clientHeight };
      this.scheduleRender();
    }).observe(this.surfaceEl);
    this.surfaceEl.addEventListener("mousedown", (e) => this.onMouseDown(e));
    // A press in a terminal's tab makes this the active split (whose box
    // its screen is in, terminal.js); the press is the screen's.
    this.termEl.addEventListener("mousedown", () => { this.editor.focus(this); });
    // The middle button drags a block, and does not paste (as X does).
    this.surfaceEl.addEventListener("mouseup", (e) => { if (e.button === 1) e.preventDefault(); });
    this.surfaceEl.addEventListener("auxclick", (e) => { if (e.button === 1) e.preventDefault(); });
    // The wheel scrolls lines; sideways (a tilt, or with Shift) it scrolls
    // columns.
    this.surfaceEl.addEventListener("wheel", (e) => {
      e.preventDefault();
      // A composite scrolls on the server, which lays it out.
      for (const c of this.compositeShown) { if (e.deltaY !== 0) c.send(this.id, { kind: "scroll", delta: Math.sign(e.deltaY) * 3 }, false); return; }
      if (this.shown.some((v) => !v.opts.scrollable)) return;
      // The split scrolled leads the ones that scroll with it.
      this.editor.drive(this);
      const dx = e.shiftKey ? e.deltaY || e.deltaX : Math.abs(e.deltaX) > Math.abs(e.deltaY) ? e.deltaX : 0;
      if (dx) this.scrollCols(Math.sign(dx) * 6);
      else this.scrollRows(Math.sign(e.deltaY) * 3);
    }, { passive: false });
    this.surfaceEl.addEventListener("mousemove", (e) => this.onHover(e));
    this.scrollbarEl.addEventListener("mousedown", (e) => this.onScrollbar(e));
    this.gutterEl.addEventListener("mousedown", (e) => this.onGutter(e));
    this.surfaceEl.addEventListener("contextmenu", (e) => { e.preventDefault(); if (this.shown.length > 0) this.editor.editorMenu(this, { x: e.clientX, y: e.clientY }); });
  }

  // Whether it shows a terminal's screen.
  /** method showsTerminal() => Boolean */
  showsTerminal() { return this.shown.some((x) => terminalOf(x.buf.source).length > 0); }

  // ---------------------------------------------------------------- tabs

  // Show `buf` in its tab here, made if there is none. `preview`: a new
  // tab is the split's preview tab, in the place of the one there was
  // (unless that one holds unsaved changes: it is kept).
  show(buf, preview) {
    const v = this.tabOf(buf, preview);
    this.shown = [v];
    this.editor.shown(this, v);
    this.renderTabs();
    this.scheduleRender();
    return v;
  }
  // `buf`'s tab here, made (a kept one, behind the one shown) if there is
  // none.
  /** method behind(buf: Buffer) => View */
  behind(buf) {
    const v = this.tabOf(buf, false);
    this.renderTabs();
    return v;
  }
  /** method tabOf(buf: Buffer, preview: Boolean) => View */
  tabOf(buf, preview) { return this.views.find((x) => x.buf === buf) ?? this.newTab(buf, preview); }
  // A view of this split follows its buffer's edits (its cursors and
  // scroll move through them) until it is closed.
  track(v) {
    const offOps = v.buf.follow((op, from) => {
      v.shift(op, from);
      if (this.shown.includes(v)) this.sinceDrawn.push(op);
    }, (read) => {
      // A cursor that follows the end stays in sight, unless the view was
      // scrolled away from it (reading what came earlier), as the editor's
      // view holds where a scroll left it.
      const inSight = this.shown.includes(v) && this.caretInSight(v);
      if (v.reread(read) && inSight) this.reveal(false);
      if (this.shown.includes(v)) this.scheduleRender();
    });
    const offText = v.buf.followText((c) => { v.index.change(c); v.docIndex.change(c, v.buf); });
    const offDecor = v.buf.decor.watch((s, e) => { for (const L of listOf(v.buf.text)) v.docIndex.touch(L, s, e); });
    this.unfollow.set(v, () => { offOps(); offText(); offDecor(); });
  }
  untrack(v) {
    for (const off of found(this.unfollow.get(v))) off();
    this.unfollow.delete(v);
  }
  // A new tab of `buf`: the preview tab (in place of the one there was,
  // unless that one holds unsaved changes: it is kept), or a kept one.
  newTab(buf, preview) {
    const v = new View(this, buf);
    this.track(v);
    this.editor.viewMade(v);
    const old = preview ? this.views.find((x) => x.preview) : undefined;
    if (old !== undefined && !old.buf.modified) {
      this.views.splice(this.views.indexOf(old), 1, v);
      this.untrack(old);
      this.editor.dropIfUnshown(old.buf);
    } else {
      if (old !== undefined) old.preview = false;
      this.views.push(v);
    }
    v.preview = preview;
    return v;
  }
  closeView(v) {
    const i = this.views.indexOf(v);
    if (i < 0) return;
    this.views.splice(i, 1);
    this.untrack(v);
    if (this.shown.includes(v)) this.shown = this.views.slice(Math.max(0, i - 1), Math.max(0, i - 1) + 1);
    for (const s of this.shown) this.editor.shown(this, s);
    this.renderTabs();
    this.scheduleRender();
  }
  // Its tabs changed: the page draws them again.
  renderTabs() { this.editor.tabsChanged(); }

  // Its tabs: a buffer's view's, then its buffer groups'. A tab is active
  // while it is shown: its buffer, or the group shown in its tab. `drop`:
  // where a tab dragged over them would go (a list of at most one).
  // `dragOver(e, place)` hears the pointer moving over a tab while one is
  // dragged.
  /** method tabsView(
   *   b: Builder,
   *   drop: TabDrop[],
   *   dragOver: (Ev, TabDrop) => Undefined,
   * ) => Undefined */
  tabsView(b, drop, dragOver) {
    b.open("div", "tabs", "tabs");
    b.prop("scrollLeft", String(this.tabsLeft));
    // The wheel over the tabs scrolls them sideways.
    b.on("wheel", (e) => {
      if (e.deltaX !== 0) return;
      this.tabsLeft = Math.max(0, e.scrollLeft + e.deltaY);
      this.renderTabs();
    });
    // A buffer group's panel has no tabs: the group's (or the buffer's it
    // is shown in) is the split's.
    if (this.panelOf.length > 0) { b.close(); return; }
    // Dragged over the strip past its tabs: at its end.
    b.on("pointermove", (e) => { dragOver(e, { pane: this, index: this.views.length, tab: -1, side: "into" }); });
    const names = this.views.map((v) => v.buf.name);
    const grouped = this.groupShown.length > 0;
    const inTab = (v) => this.groupShown.some((g) => g.tabOf.includes(v.buf));
    this.views.forEach((v, i) => {
      if (v.buf.hiddenFromTabs) return;
      const marked = drop.filter((d) => d.tab === i).map((d) => ` drop-${d.side}`).at(0) ?? "";
      // Tabs of files with one name show their parent folder.
      // Two tabs of one name: each says its folder too.
      const dup = names.filter((n) => n === v.buf.name).length > 1;
      const label = (dup ? filePath(v.buf.origin).map((p) => p.split("/").slice(-2).join("/")).at(0) : undefined) ?? v.buf.name;
      b.open("div", `v${v.buf.id}`, "tab" + (this.shown.includes(v) && (!grouped || inTab(v)) ? " active" : "") + (v.preview ? " preview" : "") + marked);
      b.attr("data-i", String(i));
      b.attr("title", (filePath(v.buf.origin).at(0) ?? v.buf.name) + (v.preview ? " (preview: the next preview replaces it; edit, double-click or Keep Open to keep it)" : ""));
      // A press shows it (and may drag it: app.tabPress); the middle button
      // closes it; the right one opens its menu.
      b.on("mousedown", (e) => {
        e.preventDefault();
        if (e.button === 1) this.editor.closeTab(this, v);
        else if (e.button === 0) this.editor.tabPress(e, this, v);
      });
      b.on("contextmenu", (e) => {
        e.preventDefault();
        this.show(v.buf, false);
        this.editor.focus(this);
        this.editor.tabMenu(this, v, { x: e.clientX, y: e.clientY });
      });
      // Dragged over: before it or after it, by the half it is over.
      b.on("pointermove", (e) => {
        const after = e.clientX > e.targetLeft + e.targetWidth / 2;
        dragOver(e, { pane: this, index: i + (after ? 1 : 0), tab: i, side: after ? "after" : "before" });
      });
      b.text((v.buf.modified ? "● " : "") + label + (v.buf.readOnly && !v.buf.isVirtual ? " [RO]" : ""));
      b.leaf("span", "x", "x", "×");
      b.on("mousedown", (e) => {
        e.stopPropagation();
        e.preventDefault();
        this.editor.closeTab(this, v);
      });
      b.close();
    });
    // A buffer group's tab shows the group; its × closes it. Its title is
    // its segments' text when it has them, each naming a panel followed by
    // `*` while that panel's file has unsaved changes. (A group shown in a
    // buffer's tab has no tab of its own.)
    for (const g of this.groups.filter((x) => x.tabOf.length === 0)) {
      const unsaved = (panel) => listOf(panel).flatMap((id) => found(g.panels.get(id))).some((p) => p.shown.some((v) => v.buf.modified));
      const title = g.segments.length > 0 ? g.segments.map((x) => x.text + (unsaved(x.panel) ? "*" : "")).join("") : g.title;
      b.open("div", `g${g.id}`, "tab group" + (this.groupShown.includes(g) ? " active" : ""));
      b.attr("title", title);
      b.on("mousedown", (e) => {
        e.preventDefault();
        if (e.button === 1) this.editor.closeGroup(g);
        else if (e.button === 0) this.editor.showGroup(g);
      });
      b.text(title);
      b.leaf("span", "x", "x", "×");
      b.on("mousedown", (e) => {
        e.stopPropagation();
        e.preventDefault();
        this.editor.closeGroup(g);
      });
      b.close();
    }
    b.close();
  }

  // ---------------------------------------------------------------- geometry

  // The width text may take, in px: the surface's, less the scrollbar.
  textWidth() { return (this.size.w > 0 ? this.size.w : this.surfaceEl.clientWidth) - SCROLLBAR_WIDTH; }

  metrics() {
    const m = this.editor.metrics();
    const w = this.textWidth();
    const h = this.size.h > 0 ? this.size.h : this.surfaceEl.clientHeight;
    return { cols: Math.max(10, Math.floor(w / m.cw)), rows: Math.max(1, Math.floor(h / m.lh)), cw: m.cw, lh: m.lh };
  }

  geometry(v) {
    const { cols, rows } = this.metrics();
    const compose = v.mode === "compose";
    // Line numbers, when the text's place in the file is known: the last
    // one's digits.
    // A diff stream's numbers (`setBufferDiffGutter`) take their place.
    const last = showsLineNumbers(v) ? listOf(v.buf.text).flatMap((L) => listOf(L.firstLine).map((f) => f + L.count)) : [];
    const diff = v.buf.diffGutter.map((d) => d.width);
    const nums = last.length > 0 || diff.length > 0;
    const digits = [...diff, ...last.map((n) => String(n).length)].at(0) ?? 0;
    const gutter = (nums ? digits + 1 : 0) + 2;
    const avail = cols - gutter;
    // A compose view's text is its compose width (`setLayoutHints`; none:
    // the pane's), centred, as the editor lays it out.
    const width = compose ? Math.max(1, Math.min(v.opts.composeWidth ?? avail, avail)) : avail;
    const margin = compose ? Math.max(0, Math.floor((avail - width) / 2)) : 0;
    return { cols, rows, gutter, digits, width, margin, nums };
  }

  scheduleRender() {
    if (this.frame.id !== null) return;
    this.frame.id = requestAnimationFrame(() => { this.frame.id = null; this.render(); });
  }

  // ---------------------------------------------------------------- render

  /** method layoutOpts(v: View, width: Number) => LayoutOptions */
  layoutOpts(v, width) {
    const buf = v.buf;
    const L = buf.held;
    const sels = v.selections();
    const s = this.editor.settings();
    // The syntax colours (fenced blocks in Markdown come in their own
    // language: the grammar embeds it).
    const syn = this.editor.syntaxOf(buf);
    const synFor = (li) => syn.spans(li);
    // Each line's decorations, gathered a stretch of DECO_UNITS at a time
    // where the layout reaches it (the interval index makes that cost what
    // the stretch has), in order of precedence: overlays, occurrences,
    // diagnostics, selection, then the overlays drawn above the selection.
    // A selection's text, else the word at the cursor: where the language
    // server highlights the symbol there (`textDocument/documentHighlight`,
    // web/plugins/lsp.js) its answer does instead.
    const symbolic = this.editor.lspOffers(buf, "textDocument/documentHighlight");
    const w = s.flags.highlight_occurrences === true ? v.selection() ?? (symbolic ? null : this.editor.wordAt(buf, v.primary.pos)) : null;
    const t /*: String | Null */ = w !== null ? buf.textRange(w.start, w.end) : null;
    /** const occ: String | Null */
    const occ = t !== null && t.length >= 2 && !t.includes("\n") ? t : null;
    // The bracket at the cursor and its match, drawn bold in the theme's
    // colour for them (found once per cursor position and text).
    const brackets = s.flags.highlight_brackets === true
      ? remember(this.brackets, `${buf.id}:${buf.textGen}:${v.primary.pos}`, () => this.editor.bracketPair(buf, v.primary.pos))
      : null;
    // Rainbow brackets: each bracket in the colour of its nesting depth,
    // counted from the start of the file (a buffer held whole), strings
    // and comments left out.
    const depths = s.flags.rainbow_brackets === true && buf.full ? rainbowDepths(buf, syn) : null;
    const stretches = new Map();
    const decosAt = (li, idx) => {
      const n = Math.floor(idx / DECO_UNITS);
      const key = `${li}:${n}`;
      const hit = stretches.get(key);
      if (hit !== undefined) return hit;
      const text = L.lines[li];
      // The stretch [i0, i1) of the line's text, and its bytes.
      const i0 = L.idxFrom(li, n * DECO_UNITS), i1 = L.idxFrom(li, (n + 1) * DECO_UNITS);
      const ls = L.posAt(li, i0), le = i1 >= text.length ? L.lineEnd(li) + 1 : L.posAt(li, i1);
      const out = [];
      const above = [];
      for (const o of buf.decor.overlaysIn(ls, le)) if (applies(o, v.mode)) (o.above ? above : out).push({ s: o.start, e: Math.max(o.end, o.start), f: o.fgOnCollision ? collisionRestyler(o.style) : restyler(o.style) });
      for (const ds of listOf(depths)) {
        let depth = ds[li];
        for (const x of syn.brackets(li)) {
          const opens = OPEN.has(x.c);
          if (!opens) depth--;
          if (x.k >= i0 && x.k < i1) {
            const at = L.posAt(li, x.k);
            out.push({ s: at, e: at + 1, f: RAINBOW[Math.max(0, depth) % RAINBOW.length] });
          }
          if (opens) depth++;
        }
      }
      for (const word of listOf(occ)) {
        // Occurrences that start in the stretch (read a word's length past it).
        const from = Math.max(0, i0 - 1), part = text.slice(from, Math.min(text.length, i1 + word.length + 1));
        for (let k = part.indexOf(word, i0 - from); k >= 0 && from + k < i1; k = part.indexOf(word, k + word.length)) {
          const at = from + k;
          if (!wordCharAt(text, at - 1) && !wordCharAt(text, at + word.length)) {
            const st0 = L.posAt(li, at);
            out.push({ s: st0, e: st0 + byteLen(word), f: OCCURRENCE });
          }
        }
      }
      if (brackets) for (const x of [brackets.at, brackets.match]) if (x >= ls && x < le) out.push({ s: x, e: x + 1, f: BRACKET });
      for (const g of buf.decor.diagsIn(ls, le)) { const wavy = themed(diagKey(g.severity)); out.push({ s: g.start, e: Math.max(g.end, g.start + 1), f: (st) => withWavy(st, wavy) }); }
      for (const x of sels) if (x.start < le && x.end > ls) out.push({ s: x.start, e: x.end, f: SELECTED });
      out.push(...above);
      stretches.set(key, out);
      return out;
    };
    // Decorations over style `st` (the syntax style) at byte b, UTF-16
    // index `idx` of line li.
    const decoStyle = (b, li, idx, st) => {
      for (const x of decosAt(li, idx)) if (b >= x.s && x.e > b) st = x.f(st);
      return st;
    };
    return {
      // Line `li`'s syntax spans.
      syntax: synFor,
      mode: v.mode,
      wrap: v.opts.wrap,
      width,
      tab: this.editor.indentationOf(buf).tab_size,
      cursors: v.cursors.map((c) => c.pos),
      folds: v.folds,
      whitespace: s.flags.show_whitespace === true,
      // The background an overlay carries to the end of the row from
      // `start` to its line's end `b`, as the editor's tail fill has it:
      // one that touches the row (its text or its line break), else the
      // syntax's row fill there (a diff's added or removed line).
      extendAt: (start, b) => {
        for (const o of found(buf.decor.overlaysIn(start, b + 1).find((x) => x.style.extendToLineEnd && x.style.bg !== null))) return color(o.style.bg);
        const li = L.indexOf(b);
        return li < 0 ? null : synFor(li).map((x) => x.style.bg).find((bg) => bg !== null) ?? null;
      },
      decoStyle,
      // The style at byte `b`, the `idx`th UTF-16 unit of line `li`.
      styleAt: (b, li, idx) => (li >= 0 ? decoStyle(b, li, idx, synAt(synFor(li), idx)) : EMPTY),
      // The style at byte `b`, its line found.
      styleAtByte: (b) => {
        const li = L.indexOf(b);
        if (li < 0) return EMPTY;
        const idx = L.idxOf(li, Math.min(b, L.lineEnd(li)));
        return decoStyle(b, li, idx, synAt(synFor(li), idx));
      },
    };
  }

  // The layout of view `v` as it is now (its rows' index keyed to it).
  layoutFor(v) {
    const buf = v.buf;
    const g = this.geometry(v);
    const x = layoutOf(buf.held, buf.decor, this.layoutOpts(v, g.width));
    v.index.use(layoutKey(x, buf.decor.layoutGen), v.opts.wrap);
    return x;
  }

  // View `v` (shown here) as one of two panes of one text scrolled
  // together lines up (wasm.js `syncRows`), in pixels: each held line's
  // height (its rows', or its block's in a document), its top and its
  // height (a list of at most one: none while a document is not measured
  // through).
  /** method syncSide(v: View) => SyncSide[] */
  syncSide(v) {
    const L = v.buf.held;
    const height = Math.round(this.size.h > 0 ? this.size.h : this.surfaceEl.clientHeight);
    const li = Math.max(0, L.indexOf(v.top));
    if (drawsDocument(v)) {
      const ix = v.docIndex;
      if (!ix.ready || ix.count !== L.count || ix.nextDirty(0) >= 0) return [];
      return [{ rows: ix.heights(), top: Math.max(0, Math.round(ix.before(li) + v.topPx)), height }];
    }
    const { lh } = this.metrics();
    const x = measuring(this.layoutFor(v));
    const rows = this.lineRowsOf(v, x);
    // In whole pixels, rounded where the rows add up to (so the lines'
    // heights sum to the text's).
    const px = (r) => Math.round(r * lh);
    /** const heights: Number[] */
    const heights = [];
    let at = 0;
    for (const n of rows) {
      heights.push(px(at + n) - px(at));
      at += n;
    }
    return [{ rows: heights, top: px(this.topRow(v, x, rows)), height }];
  }
  // View `v`'s top (in layout `x`, its held lines taking `rows` each) as
  // a row of the held text.
  /** method topRow(v: View, x: TextLayout, rows: Number[]) => Number */
  topRow(v, x, rows) {
    const block = blockOf(x, Math.max(0, x.L.indexOf(v.top)));
    let above = 0;
    for (let k = 0; k < block; k++) above += rows[k];
    return above + rowsInto(x, v.top) + v.topSkip;
  }
  // View `v` (shown here) scrolled so its top is at `top`, as `syncSide`
  // measures it: where its top then is.
  /** method syncTo(v: View, top: Number) => Number */
  syncTo(v, top) {
    const L = v.buf.held;
    if (drawsDocument(v)) {
      for (const at of v.docIndex.lineAt(top)) v.setDocTop(L.starts[at.line], at.px);
      return top;
    }
    const { lh } = this.metrics();
    const x = measuring(this.layoutFor(v));
    const rows = this.lineRowsOf(v, x);
    const row = Math.round(top / lh);
    // The line drawn on that row, and how far into its rows.
    let line = 0, first = 0;
    for (let k = 0, at = 0; k < rows.length; at += rows[k], k++) {
      if (rows[k] === 0) continue;
      line = k;
      first = at;
      if (row < at + rows[k]) break;
    }
    const into = Math.max(0, Math.min(rows[line] - 1, row - first));
    const to = rowsDown(x, v.index, L.starts[line], 0, into, false);
    v.setRowTop(to.top, to.skip);
    return Math.round((first + rowsInto(x, to.top) + to.skip) * lh);
  }

  // View `v` (shown here) as one of a comparison's two panes, which line
  // up row for row (wasm.js `syncFlatRows`): each held line's rows and how
  // many are drawn above its text, and its top row (a list of at most one:
  // none for a pane the editor does not line up so either — a document, a
  // compose view, a wrapped or folded one — or one not held whole).
  /** method flatSide(v: View) => FlatSide[] */
  flatSide(v) {
    if (drawsDocument(v) || v.mode !== "source" || v.opts.wrap || v.folds.length > 0 || !v.buf.full) return [];
    const x = measuring(this.layoutFor(v));
    const rows = this.lineRowsOf(v, x);
    const above = this.rowsAboveOf(v, x);
    return [{ lines: rows.map((n, k) => [n, above[k]]), top: this.topRow(v, x, rows) }];
  }
  // View `v` (shown here) scrolled to its rows of line `line` from the
  // `into`th on, as `flatSide` counts them.
  /** method flatTo(v: View, line: Number, into: Number) => Undefined */
  flatTo(v, line, into) {
    const L = v.buf.held;
    v.setRowTop(L.starts[blockOf(measuring(this.layoutFor(v)), Math.min(line, L.count - 1))], into);
  }
  // The rows each held line of view `v` takes in layout `x` (rows.js
  // `lineRows`), kept while the text and its layout are as they were.
  /** method lineRowsOf(v: View, x: TextLayout) => Number[] */
  lineRowsOf(v, x) { return this.keptRowsOf(v, x).rows; }
  // How many of them are drawn above each line's text (rows.js
  // `rowsAbove`), kept likewise.
  /** method rowsAboveOf(v: View, x: TextLayout) => Number[] */
  rowsAboveOf(v, x) {
    const kept = this.keptRowsOf(v, x);
    if (kept.above.length !== kept.rows.length) kept.above = rowsAbove(x);
    return kept.above;
  }
  /** method keptRowsOf(v: View, x: TextLayout) => KeptRows */
  keptRowsOf(v, x) {
    const key = `${layoutKey(x, v.buf.decor.layoutGen)}:${v.buf.version}:${x.L.count}:${v.folds.map((f) => `${f.start}-${f.end}`).join(",")}`;
    for (const kept of found(lineRowsKept.get(v))) if (kept.key === key) return kept;
    /** const made: KeptRows */
    const made = { key, rows: lineRows(x), above: [] };
    lineRowsKept.set(v, made);
    return made;
  }

  // The rows from view `v`'s top, at most `n` (a long line drawn without
  // wrapping from the columns on screen, `left` on).
  rowsOf(v, x, n) {
    const g = this.geometry(v);
    const from = (li) => columnStart(x, v.index, li, v.left);
    return rowsFrom(x, v.top, v.topSkip, n, from, v.left + g.width + 1);
  }

  // The rows view `v` draws (layout `x`), its colours asked for.
  computeRows(v, x) {
    const L = v.buf.held;
    const g = this.geometry(v);
    const top = Math.max(0, L.indexOf(v.top));
    this.editor.wantColours(v.buf, top, Math.min(L.count, top + g.rows));
    return { rows: this.rowsOf(v, x, g.rows), g };
  }

  // Whether the text at view `v`'s top is held, with a screen's worth past
  // it (in lines, or in a huge line READY_BYTES).
  ready(v) {
    return listOf(v.buf.text).some((L) => {
      const i = L.indexOf(v.top);
      return i >= 0 && (v.buf.full || L.eof || L.count - i > this.metrics().rows + 2 || L.heldEnd() - v.top > READY_BYTES);
    });
  }

  // Fetch the text at view `v`'s top (and a screen past it), then draw.
  async fetch(v) {
    await v.buf.ensure(v.top, this.metrics().rows + 50);
    for (const L of listOf(v.buf.text)) {
      if (L.indexOf(v.top) < 0) v.setTop(L.starts[0]);
      if (this.ready(v) || L.eof) this.render();
    }
  }
  // Fetch the text from byte `p` (before the held window), then scroll `n`
  // rows.
  async scrollPast(v, p, n) {
    await v.buf.ensure(Math.max(0, p), ENSURE_AFTER);
    this.scrollRows(n);
  }

  // Clear the drawn rows (a pane with nothing to show, or still loading).
  clearRows() {
    this.textEl.textContent = "";
    this.gutterEl.textContent = "";
    this.caretsEl.textContent = "";
    this.picturesEl.textContent = "";
    this.drawn.pictures = "";
    this.rowsDrawn = [];
    this.gutterDrawn = [];
    this.rows = [];
    this.doc.clear();
  }

  // Draw now, not at the next frame (motion that measures what is drawn).
  renderNow() {
    const asked = this.frame.id;
    if (asked !== null) { cancelAnimationFrame(asked); this.frame.id = null; }
    this.render();
  }

  // Draw it, then say what it drew (`picture`).
  render() {
    this.picture = noPicture();
    this.draw();
    this.editor.drawn(this);
  }

  draw() {
    if (this.shown.length === 0) { this.editor.unmountTerminal(this.termEl); this.clearRows(); return; }
    const v = this.shown[0];
    const buf = v.buf;
    // One the user may not scroll has no scrollbar.
    setClass(this.surfaceEl, "pinned", !v.opts.scrollable);
    // Where it is scrolled to, and how big: told as it is drawn.
    this.editor.viewport(this, v);
    for (const id of terminalOf(buf.source)) {
      this.picture = { rows: [], gutter: [], gutterW: 0, left: 0, cw: 0, terminal: [id] };
      this.editor.mountTerminal(id, this.termEl, this.active);
      this.editor.updateStatus();
      return;
    }
    this.editor.unmountTerminal(this.termEl);
    const panel = this.editor.widgetPanel(buf);
    for (const p of this.panelShown) if (!panel.includes(p)) p.hide(this.panelEl);
    this.panelShown = panel;
    setClass(this.surfaceEl, "panel", panel.length > 0);
    for (const p of panel) {
      this.clearRows();
      // The whole surface, its controls in the column the buffer is
      // composed into.
      p.compose = v.opts.composeWidth;
      p.show(this.panelEl);
      p.redraw();
      this.editor.updateStatus();
      return;
    }
    const composite = this.editor.compositeOf(buf);
    for (const c of this.compositeShown) if (!composite.includes(c)) c.hide(this.id);
    this.compositeShown = composite;
    setClass(this.surfaceEl, "composite", composite.length > 0);
    for (const c of composite) {
      this.clearRows();
      const { rows, cw } = this.metrics();
      const cols = Math.max(1, Math.floor((this.size.w > 0 ? this.size.w : this.surfaceEl.clientWidth) / cw));
      c.show(this.id, this.compositeEl, cols, rows, { active: this.active, cw, syntax: (pane, line) => this.editor.compositeSyntax(c, pane, line) });
      this.editor.updateStatus();
      return;
    }
    if (!this.ready(v)) {
      this.fetch(v);
      if (!listOf(buf.text).some((L) => L.indexOf(v.top) >= 0)) { this.clearRows(); this.textEl.textContent = "Loading…"; return; }
    }
    const L = buf.held;
    const doc = drawsDocument(v);
    if (this.surfaceEl.classList.contains("document") !== doc) { this.clearRows(); setClass(this.surfaceEl, "document", doc); }
    if (doc) { v.setDocTop(L.starts[L.indexOf(v.top)], v.topPx); this.renderDoc(v); return; }
    const { cw, lh } = this.metrics();
    if (this.drawn.cw !== cw) { this.surfaceEl.style.setProperty("--cw", `${cw}px`); this.drawn.cw = cw; }
    const g0 = this.geometry(v);
    const x = this.layoutFor(v);
    // The top: where the row holding the byte scrolled to starts, once the
    // rows there are known.
    v.rowTop(settledTop(measuring(x), v.index, v.scrolledTo));
    // Sideways: a cursor that moved is kept in view (a few columns in from
    // the edge), and the widest row on screen bounds the scroll.
    if (v.opts.wrap) v.left = 0;
    else if (this.wantX) {
      const col = columnOf(measuring(x), v.index, v.primary.pos);
      if (col < v.left) v.left = Math.max(0, col - 4);
      else if (col > v.left + g0.width - 2) v.left = col - g0.width + 6;
    }
    this.wantX = false;
    let { rows, g } = this.computeRows(v, x);
    this.maxCols = rows.reduce((m, r) => Math.max(m, r.col), 0);
    if (!v.opts.wrap && v.left > Math.max(0, this.maxCols - 1)) {
      v.left = Math.max(0, this.maxCols - 1);
      ({ rows, g } = this.computeRows(v, x));
    }
    const rtlLines = new Map();
    for (const r of rows) bidiRow(r, L, v.left + g.width, rtlLines);
    this.rows = rows;
    this.sinceDrawn = [];
    const s = this.editor.settings();
    this.gutterEl.style.width = `${g.gutter * cw}px`;
    // A right-to-left page: the gutter on the right of the text and the
    // scrollbar on its left (style.css), so the text starts past the
    // scrollbar and ends at the gutter.
    const rtlPage = document.documentElement.dir === "rtl";
    const left = (rtlPage ? 0 : g.gutter * cw) + (g.margin - v.left) * cw + (rtlPage ? SCROLLBAR_PX : 0);
    this.textEl.style.left = this.caretsEl.style.left = this.rulersEl.style.left = `${left}px`;
    this.textEl.style.right = this.caretsEl.style.right = rtlPage ? `${g.gutter * cw}px` : "";
    // Gutter marks and the worst diagnostic, by line, over the lines drawn.
    const marks = new Map();
    const dline = new Map();
    const drawnLines = rows.flatMap((r) => (r.kind === "text" ? listOf(r.lineIdx) : []));
    // The lines drawn offered to its plugins (`lines_changed`).
    this.editor.offerLines(this, v, drawnLines);
    /** const drawnSpan: Range[] */
    // (Rows run down the screen, so their lines ascend.)
    const drawnSpan = drawnLines.length === 0 ? [] : [{ start: L.starts[drawnLines[0]], end: L.lineEnd(drawnLines[drawnLines.length - 1]) + 1 }];
    for (const r of drawnSpan) {
      for (const m of buf.decor.guttersIn(r.start, r.end)) {
        // Of a line's marks, the highest priority's (a later one on a tie).
        const i = L.indexOf(m.start), was = marks.get(i);
        if (i >= 0 && (was === undefined || m.priority >= was.priority)) marks.set(i, m);
      }
      for (const d of buf.decor.diagsIn(r.start, r.end)) {
        const i = L.indexOf(d.start), was = dline.get(i);
        if (i >= 0 && (was === undefined || d.severity < was)) dline.set(i, d.severity);
      }
    }
    const curLines = new Set(v.cursors.map((c) => L.indexOf(c.pos)));
    const folded = new Set(v.folds.map((f) => f.start));
    // (A buffer may say for itself: `setFoldIndicators`.)
    const foldMarks = buf.foldIndicators.at(0) ?? true;
    // Rows are drawn from HTML strings and kept by content (pool.js): a
    // keystroke rewrites the rows it changed, scrolling only the new ones,
    // and the children are swapped in with one replaceChildren.
    if (this.textEl.firstChild?.nodeType === 3) this.clearRows();
    const textPool = poolOf(this.rowsDrawn), gutPool = poolOf(this.gutterDrawn);
    const textEls = [], gutEls = [];
    let lastLine = -1;
    for (const r of rows) {
      // A text row's line (a virtual row has none).
      const line = r.kind === "text" ? listOf(r.lineIdx) : [];
      const current = (v.opts.currentLine.at(0) ?? s.flags.highlight_current_line) === true && line.some((li) => curLines.has(li)) && v.selection() === null;
      const cls = "row" + (r.kind === "virtual" ? " virtual" : "") + (current && !r.fill ? " current" : "");
      textEls.push(take(textPool, rowHtml(cls, r.fill, r.cells, r.col0, r.rtl)));
      // The gutter: line number and one mark (fold, diagnostic or plugin);
      // a virtual line's own mark (`gutterGlyph`) where a number would be.
      let ghtml = `<div class="row">\u200b</div>`;
      for (const gl of r.glyph) {
        const pad = g.nums ? " ".repeat(g.digits + 1) : "";
        ghtml = `<div class="row">${pad}<span class="mark" style="color:${color(gl.color) ?? themed("editor.line_number_fg")}">${escapeHtml(gl.text)}</span></div>`;
      }
      for (const li of line) {
        if (r.cont || li === lastLine) continue;
        lastLine = li;
        const m = marks.get(li);
        const sev = dline.get(li);
        const mark = folded.has(li) && foldMarks ? "▸" : sev !== undefined ? (sev === 1 ? "●" : "▲") : m !== undefined ? m.glyph : " ";
        /** const mcol: String | Null */
        const mcol = sev !== undefined ? themed(diagKey(sev)) : m !== undefined ? color(m.color) : null;
        const num = !g.nums ? "" : buf.diffGutter.length > 0 ? buf.diffGutter.flatMap((d) => listOf(L.firstLine).map((f) => (d.numbers[f + li] ?? "").padEnd(g.digits) + " ")).at(0) ?? "" : listOf(L.firstLine).map((f) => String(f + li + 1).padStart(g.digits) + " ").at(0) ?? "";
        const title = m !== undefined && sev === undefined && m.title !== "" ? ` title="${escapeHtml(m.title)}"` : "";
        ghtml = `<div class="row${current ? " current" : ""}" data-line="${li}"${title}>${num}<span class="mark"${mcol !== null ? ` style="color:${mcol}"` : ""}>${escapeHtml(mark)}</span></div>`;
      }
      gutEls.push(take(gutPool, ghtml));
    }
    if (!sameDrawn(textEls, this.rowsDrawn)) this.textEl.replaceChildren(...textEls.map((d) => d.el));
    if (!sameDrawn(gutEls, this.gutterDrawn)) this.gutterEl.replaceChildren(...gutEls.map((d) => d.el));
    this.rowsDrawn = textEls;
    this.gutterDrawn = gutEls;
    this.picture = { rows: textEls.map((d) => d.html), gutter: gutEls.map((d) => d.html), gutterW: g.gutter * cw, left, cw, terminal: [] };
    // Rulers, and indentation guides: a line at each indent level inside a
    // line's leading whitespace (a blank line takes the next line's).
    let guides = "";
    for (const col of s.rulers) guides += `<div class="ruler" style="left:${(col - 1) * cw}px"></div>`;
    // A plugin's column guides (`setLayoutHints`): a line down the middle of
    // each column over the rows drawn, dim in the line numbers' colour, not
    // scrolled sideways (as the terminal editor draws its "│").
    for (const col of v.opts.columnGuides) {
      guides += `<div class="column-guide" style="left:${(col + v.left) * cw + cw / 2}px;height:${rows.length * lh}px;background:${themed("editor.line_number_fg")}"></div>`;
    }
    // (A buffer may say for itself: `setIndentationGuide`.)
    if ((buf.indentGuides.at(0) ?? s.flags.show_indent_guides) === true) {
      const tab = this.editor.indentationOf(buf).tab_size;
      const indentOf = (li) => {
        const lead = /^[ \t]*/.exec(L.lines[li]);
        const m = lead ? lead[0] : "";
        if (m.length === L.lines[li].length) return -1;
        return widthFrom(m, 0, tab);
      };
      let next = -1;
      const ind = rows.map(() => 0);
      for (let r = rows.length - 1; r >= 0; r--) {
        const row = rows[r];
        if (row.kind !== "text") { ind[r] = next < 0 ? 0 : next; continue; }
        const w = listOf(row.lineIdx).map(indentOf).at(0) ?? -1;
        ind[r] = w < 0 ? Math.max(0, next) : w;
        if (w >= 0) next = w;
      }
      rows.forEach((row, r) => {
        for (let c = 0; c < ind[r]; c += tab) guides += `<div class="guide" style="left:${c * cw}px;top:${r * lh}px;height:${lh}px"></div>`;
      });
    }
    if (this.drawn.rulers !== guides) { this.rulersEl.innerHTML = guides; this.drawn.rulers = guides; }
    // Carets: absolutely placed, so moving one never touches the rows.
    let html = "";
    if (this.active && v.opts.cursors) {
      for (const c of v.cursors) {
        for (const at of this.caretXY(c.pos)) html += `<div class="caret" style="left:${at.x * cw}px;top:${at.r * lh}px;height:${lh}px"></div>`;
      }
    }
    if (this.drawn.carets !== html) { this.caretsEl.innerHTML = html; this.drawn.carets = html; }
    this.renderPictures(v, rows, left + v.left * cw, cw, lh);
    this.finishRender(v, g);
    this.indexLater(v);
  }

  // Index the long lines view `v` reached, a slice at a time between
  // frames.
  indexLater(v) {
    if (this.indexing.length > 0) return;
    this.indexing = [setTimeout(() => {
      this.indexing = [];
      if (!this.shown.includes(v) || v.buf.text === null) return;
      if (v.index.work(measuring(this.layoutFor(v)))) this.indexLater(v);
    }, 0)];
  }

  // A view drawn as a document (doc.js): the lines it drew are coloured,
  // as rows' are. A line the buffer's plugins have not had yet is not
  // drawn: the frame offers it to them (as rows' lines are offered) and
  // the frame after they had it draws it.
  renderDoc(v) {
    const g = this.geometry(v);
    const r = this.doc.render(v, (lines) => this.editor.pendingLines(v.buf, lines));
    if (r.wait.length > 0) this.editor.offerLines(this, v, r.wait);
    if (!r.drawn) return;
    const drawnLines = this.doc.lineY.map((t) => t.line);
    for (const first of drawnLines.slice(0, 1)) this.editor.wantColours(v.buf, first, drawnLines[drawnLines.length - 1] + 1);
    this.finishRender(v, g);
  }

  // Programs' pictures in view `v`'s buffer (`placeProgramImage`), as the
  // editor paints them (`buffer_images.rs`): each from its line's text
  // rows down over its blank virtual lines (from its line's own first row
  // when it covers the line, unless a cursor is on the line), at the left
  // of the text, `cols` × `rows` cells. One whose rows are not all drawn
  // here (a view that leaves out compose-only lines, its line out of view)
  // is not drawn, unless the view ends inside it.
  renderPictures(v, rows, left, cw, lh) {
    const L = v.buf.held;
    const composing = v.mode === "compose";
    let html = "";
    for (const shown of v.buf.decor.picturesShown()) {
      const p = shown.picture;
      const li = L.indexOf(shown.pos);
      if ((p.compose && !composing) || li < 0) continue;
      const ls = L.starts[li], next = li + 1 < L.count ? L.starts[li + 1] : Infinity;
      if (p.overLine && v.cursors.some((c) => c.pos >= ls && c.pos <= next)) continue;
      const first = rows.findIndex((r) => r.kind === "text" && r.lineIdx === li);
      if (first < 0) continue;
      let i = first + 1;
      while (i < rows.length && rows[i].kind === "text" && rows[i].lineIdx === li) i++;
      let blank = 0;
      while (i + blank < rows.length && rows[i + blank].kind === "virtual") blank++;
      if (blank < Math.max(1, p.rows - (p.overLine ? 1 : 0)) && i + blank < rows.length) continue;
      const top = p.overLine ? first : i;
      html += `<img class="picture" src="${p.url}" alt="" draggable="false" style="top:${top * lh}px;width:${p.cols * cw}px;height:${p.rows * lh}px">`;
    }
    this.picturesEl.style.left = `${left}px`;
    if (this.drawn.pictures !== html) { this.picturesEl.innerHTML = html; this.drawn.pictures = html; }
  }

  finishRender(v, g) {
    this.renderScrollbar(v, g);
    this.editor.syncScroll(this, v);
    this.editor.updateStatus();
  }

  renderScrollbar(v, g) {
    const L = v.buf.held;
    const buf = v.buf;
    // Where the view is: without wrapping, by lines (in a window, when the
    // file's are counted and the window's place among them is known),
    // else by bytes; with it, by bytes (rows.js).
    const counted = listOf(buf.totalLines).filter((n) => n > 0).flatMap((n) => listOf(L.firstLine).map((first) => ({ n, first })));
    const shown = this.rows.map((r) => r.end ?? v.top).reduce((m, e) => Math.max(m, e), v.top) - v.top;
    const wrapped = v.opts.wrap;
    // A document: where it is in the document laid out (doc.js).
    const laidOut = drawsDocument(v) ? this.doc.place : [];
    const whole = laidOut.length > 0 ? laidOut : buf.full ? [fractionOf(this.layoutFor(v), v.top, g.rows, shown)] : wrapped ? [{ at: v.top / Math.max(1, buf.len), size: Math.min(1, shown / Math.max(1, buf.len)) }] : [];
    const frac = whole.map((f) => f.at).at(0) ?? counted.map((c) => (c.first + L.indexOf(v.top)) / c.n).at(0) ?? v.top / Math.max(1, buf.len);
    const size = whole.map((f) => f.size).at(0) ?? counted.map((c) => Math.min(1, g.rows / c.n)).at(0) ?? 0.02;
    const h = this.size.sb;
    this.thumbEl.style.top = `${frac * h}px`;
    this.thumbEl.style.height = `${Math.max(16, size * h)}px`;
    // The whole of it in view: a thumb as long as the track says nothing.
    if (size >= 1 && frac <= 0) this.scrollbarEl.classList.add("fits");
    else this.scrollbarEl.classList.remove("fits");
    this.renderMarks(v, h);
  }

  // View `v`'s top for byte `p` of its held text: the cluster boundary at
  // or before it (trusted as where a row starts until the rows there are
  // known).
  topNear(v, p) {
    const L = v.buf.held;
    const li = L.indexOf(p);
    const i = L.idxBefore(li, p - L.starts[li]);
    const around = clustersAround(L.lines[li], i);
    return L.posAt(li, around.on ? i : around.prev);
  }

  // View `v`'s top for fraction `f` of a buffer held whole (the
  // scrollbar's place).
  topAtFraction(v, f) {
    return topAtFraction(measuring(this.layoutFor(v)), v.index, f);
  }

  // Marks on the scrollbar, by where their line is in the file: the
  // scrollbar marks and the gutter's marks in the left lane, search matches
  // in the middle, diagnostics in the right, the cursor's line across. One
  // mark a pixel row and lane, the most severe (the highest priority);
  // redrawn only when what they show changed. Only a buffer held whole has
  // them (a huge file's lines are not all known).
  renderMarks(v, h) {
    const b = v.buf;
    const d = b.decor;
    const sig = b.full ? `${b.id}:${d.gen}:${b.textGen}:${b.held.count}:${b.held.indexOf(v.primary.pos)}:${h}` : "";
    if (sig === this.marksSig) return;
    this.marksSig = sig;
    if (sig === "" || h === 0) { this.marksEl.replaceChildren(); return; }
    const L = b.held;
    const cursor = L.indexOf(v.primary.pos);
    const n = Math.max(1, L.count);
    const lanes = [noMarks(), noMarks(), noMarks()]; // y -> its mark
    // A mark in `lane` at the row of line `i` (one of a lower rank wins).
    /** const put: (Number, Number, Number, String | Null) => Undefined */
    const put = (lane, i, rank, col) => {
      if (i < 0 || col === null || col === "") return;
      const y = Math.min(h - 2, Math.floor((i / n) * h));
      const at = lanes[lane].get(y);
      if (at === undefined || at.rank > rank) lanes[lane].set(y, { rank, color: col });
    };
    // The whole text is held: its marks are those in [0, len].
    const marks = d.marksIn(0, b.len + 1);
    for (const m of marks.gutters) put(0, L.indexOf(m.start), -m.priority, color(m.color));
    for (const m of marks.scrolls) {
      // Its lines' rows, each pixel row once.
      const first = L.indexOf(m.start), last = L.indexOf(m.end);
      const step = Math.max(1, Math.floor(n / h));
      for (let i = first; i <= last; i += step) put(0, i, -m.priority, color(m.color));
      if (last > first) put(0, last, -m.priority, color(m.color));
    }
    for (const o of marks.overlays) { const bg = o.style.bg; if (bg !== null) put(1, L.indexOf(o.start), 1, color(bg)); }
    for (const g of marks.diags) put(2, L.indexOf(g.start), g.severity, themed(diagKey(g.severity)));
    const els = [];
    lanes.forEach((m, lane) => {
      m.forEach((mark, y) => {
        const e = document.createElement("div");
        e.className = `mark lane${lane}`;
        e.style.top = `${y}px`;
        e.style.background = mark.color;
        els.push(e);
      });
    });
    const c = document.createElement("div");
    c.className = "mark cursor";
    c.style.top = `${Math.min(h - 2, Math.floor((cursor / n) * h))}px`;
    els.push(c);
    this.marksEl.replaceChildren(...els);
  }

  // Where a caret at byte `p` is drawn, in client pixels: {x, y, h} (none
  // when it is not on screen).
  caretBox(p) {
    if (this.shown.some((v) => drawsDocument(v))) {
      return listOf(this.doc.caretRect(p)).map((r) => ({ x: r.left, y: r.top, h: r.height || this.metrics().lh }));
    }
    const { cw, lh } = this.metrics();
    const rect = this.textEl.getBoundingClientRect();
    return this.caretXY(p).map((at) => ({ x: rect.left + at.x * cw, y: rect.top + at.r * lh, h: lh }));
  }

  // The byte drawn at client point (x, y).
  posFromPoint(x, y) {
    for (const v of this.shown) if (drawsDocument(v)) return this.doc.posFromPoint(v, x, y);
    const { cw, lh } = this.metrics();
    const rect = this.textEl.getBoundingClientRect();
    return this.posAt(Math.floor((y - rect.top) / lh), Math.max(0, (x - rect.left) / cw));
  }

  // The fold hiding line `li`, with the last line it keeps: {fold, keep}
  // (none: the line shows).
  foldHiding(v, li) {
    if (drawsDocument(v)) return hiding(v, li);
    return v.folds.filter((f) => li > f.start && li <= f.end).slice(0, 1).map((f) => ({ fold: f, keep: f.start }));
  }

  // Where a caret can stand at or beyond `p` (in direction `dir`): not on
  // a line a fold hides, nor inside text a conceal hides (one a caret at
  // `p` makes inactive shows).
  settle(v, p, dir) {
    for (const L of listOf(v.buf.text)) {
      for (const h of this.foldHiding(v, L.indexOf(p))) p = dir < 0 || h.fold.end + 1 >= L.count ? L.lineEnd(h.keep) : L.starts[h.fold.end + 1];
    }
    for (let guard = 0; guard < 64; guard++) {
      const at = p;
      const hit = found(v.buf.decor.concealsIn(at, at + 1).find((c) => c.start < at && at < c.end && laysOut(v, c) && active(c.scope, c.ifCursorIn, [at])));
      if (hit.length === 0) return p;
      p = dir < 0 ? hit[0].start : hit[0].end;
    }
    return p;
  }

  // Where byte `p` is drawn: {r, x} in rows and columns (none when it is
  // not on screen).
  caretXY(p) {
    // The end of the last cell before `p` (at most one).
    let best = noXY();
    for (let r = 0; r < this.rows.length; r++) {
      const row = this.rows[r];
      if (row.kind !== "text") continue;
      let x = row.col0;
      for (let i = 0; i < row.cells.length; i++) {
        const c = row.cells[i];
        // (Before a cell drawn right to left is right of it.)
        if (c.src === p) return [{ r, x: (row.lv[i] ?? 0) % 2 === 1 ? x + c.w : x }];
        for (const src of listOf(c.src)) if (src < p) best = [{ r, x: x + c.w }];
        x += c.w;
      }
      if (row.eol === p) return [{ r, x: row.rtl ? row.col0 : row.col }];
      for (const eol of listOf(row.eol)) if (eol > p) for (const b of best) if (b.r === r) return [b];
    }
    return noXY();
  }

  // The byte under row `r`, column `x` of the rows drawn, as the text is
  // now (moved through the edits made since they were drawn).
  posAt(r0, x) {
    const from = Math.max(0, Math.min(this.rows.length - 1, r0));
    const r = this.rows.findIndex((row, k) => k >= from && row.kind === "text");
    if (r < 0) return noByte();
    const at = byteAtColumn(this.rows[r], x);
    return some(this.sinceDrawn.reduce((p, op) => shiftPos(p, op, true), at));
  }

  // The text row of view `v` (layout `x`) starting at byte `top` (without
  // wrapping: its line's row, drawn from near column `col`).
  /** method textRowAt(v: View, x: TextLayout, top: Number, col: Number) => Row */
  textRowAt(v, x, top, col) {
    const L = x.L;
    const li = blockOf(x, L.indexOf(top));
    const from = x.o.wrap ? { at: top, col: 0 } : columnStart(x, v.index, li, col);
    for (const r of blockRows(x, li, from.at, from.col, x.o.wrap ? Infinity : col + 2, ignoreMark)) if (r.kind === "text") return r;
    throw new Error(`no text row at byte ${top}`);
  }
  // The whole text row of view `v` (layout `x`) starting at byte `top` as
  // it is drawn, reordered: none when its line has no right-to-left text.
  /** method seenRowAt(v: View, x: TextLayout, top: Number) => Row[] */
  seenRowAt(v, x, top) {
    const L = x.L;
    const li = blockOf(x, L.indexOf(top));
    if (!hasRtl(L.lines[li] ?? "")) return [];
    const from = x.o.wrap ? { at: top, col: 0 } : columnStart(x, v.index, li, 0);
    for (const r of blockRows(x, li, from.at, from.col, Infinity, ignoreMark)) {
      if (r.kind !== "text") continue;
      bidiRow(r, L, v.left + this.geometry(v).width, new Map());
      return r.lv.length > 0 ? [r] : [];
    }
    return [];
  }
  // The start of the row holding byte `p` of view `v` (without wrapping,
  // its line's start).
  rowOf(v, x, p) {
    const L = x.L;
    return x.o.wrap ? rowStart(x, v.index, p) : L.starts[blockOf(x, L.indexOf(p))];
  }

  // Where Home (`dir` -1) or End (1) goes from byte `p` in a view drawn as
  // a document: its visual line's start or end, as drawn (a list of at
  // most one: none where `p` is not drawn).
  docRowEdge(v, p, dir) {
    this.renderNow();
    return listOf(this.doc.rowEdge(v, p, dir));
  }

  // The row of a wrapped line holding byte `p`, for Home (the editor's
  // smart home decides between them): its start, where End leaves the
  // caret on it, and the start of the row before it (a list of at most
  // one: none where `p` is not held).
  /** method rowSpan(v: View, p: Number) => RowSpan[] */
  rowSpan(v, p) {
    if (v.buf.held.indexOf(p) < 0) return noRow();
    const x = measuring(this.layoutFor(v));
    const row = this.textRowAt(v, x, this.rowOf(v, x, p), 0);
    const start = row.start ?? p;
    return [{ start, end: rowEndOf(row), prev: rowsUp(x, v.index, start, 0, 1, true).top }];
  }
  // Where End goes from byte `p` in a wrapped line, by rows: the end of the
  // row holding it (its line's end, or before the row's last cluster), or
  // from there the next row's.
  rowEnd(v, p) {
    if (v.buf.held.indexOf(p) < 0) return p;
    const x = measuring(this.layoutFor(v));
    const row = this.textRowAt(v, x, this.rowOf(v, x, p), 0);
    const end = rowEndOf(row);
    if (p !== end || row.eol !== null) return end;
    return rowEndOf(this.textRowAt(v, x, rowsDown(x, v.index, row.start ?? p, 0, 1, true).top, 0));
  }


  // ---------------------------------------------------------------- motion

  // Scroll `n` rows (a document: `n` line heights).
  scrollRows(n) {
    if (this.shown.length === 0) return;
    const v = this.shown[0];
    if (v.buf.text === null) return;
    if (drawsDocument(v)) { v.setDocTop(v.top, v.topPx + n * this.metrics().lh); this.scheduleRender(); return; }
    const L = v.buf.held;
    if (L.indexOf(v.top) < 0) return;
    const x = measuring(this.layoutFor(v));
    const to = n > 0 ? rowsDown(x, v.index, v.top, v.topSkip, n, false) : rowsUp(x, v.index, v.top, v.topSkip, -n, false);
    v.setRowTop(to.top, to.skip);
    // Past the start of a window: the text before it, then the rest.
    if (n < 0 && to.moved < -n && !L.bof) { this.scrollPast(v, L.start - 1, n + to.moved); return; }
    const li = L.indexOf(v.top);
    const near = (!L.eof && (L.count - li < 400 || L.heldEnd() - v.top < READY_BYTES * 4)) || (!L.bof && (li < 50 || v.top - L.start < READY_BYTES * 4));
    if (!v.buf.full && near) v.buf.ensure(v.top, 400);
    this.scheduleRender();
  }

  // Scroll `n` columns sideways (no wrap), as far as the widest row on
  // screen goes.
  scrollCols(n) {
    if (this.shown.length === 0) return;
    const v = this.shown[0];
    if (v.opts.wrap || drawsDocument(v)) return;
    const width = this.geometry(v).width;
    v.left = Math.max(0, Math.min(v.left + n, (this.maxCols || 0) - width + 4));
    this.scheduleRender();
  }

  // Keep the primary cursor on screen; `center` puts it mid-screen.
  // Sideways, the next draw keeps it in view (it measures the rows).
  reveal(center) {
    if (this.shown.length === 0) return;
    const v = this.shown[0];
    if (v.buf.text === null) return;
    this.wantX = true;
    // A document keeps the cursor in view as it draws (it measures there).
    if (drawsDocument(v)) { this.doc.want = center ? "center" : this.doc.want === "none" ? "keep" : this.doc.want; this.scheduleRender(); return; }
    if (v.buf.held.indexOf(v.primary.pos) < 0) return;
    const at = this.caretPlace(v);
    const rows = this.metrics().rows;
    const to = (n) => {
      const top = rowsUp(at.x, v.index, at.caret, at.skip, n, false);
      v.setRowTop(top.top, top.skip);
    };
    // Mid-screen, as asked or from a top no longer held (a jump far into a
    // huge file).
    if (center || at.where === "unheld") to(Math.floor(rows / 2));
    else if (at.where === "above") v.setTop(at.caret);
    else if (at.where === "below") to(rows - 1);
  }

  // Where the primary cursor of `v` (shown here, its text held there) is
  // against the screen: on it, above or below it, or "unheld" (the top is not
  // held: a jump far into a huge file).
  /** method caretPlace(v: View) => {
   *   x: TextLayout,
   *   caret: Number,
   *   skip: Number,
   *   where: "on" | "above" | "below" | "unheld",
   * } */
  caretPlace(v) {
    const x = measuring(this.layoutFor(v));
    const caret = this.rowOf(v, x, v.primary.pos);
    // (The caret's row's place: after the virtual rows above its block.)
    const skip = textPlace(x, caret);
    if (v.buf.held.indexOf(v.top) < 0) return { x, caret, skip, where: "unheld" };
    if (earlier(caret, skip, v.top, v.topSkip)) return { x, caret, skip, where: "above" };
    // On screen: at or before the last row drawn from the top.
    const end = rowsDown(x, v.index, v.top, v.topSkip, this.metrics().rows - 1, false);
    return { x, caret, skip, where: earlier(end.top, end.skip, caret, skip) ? "below" : "on" };
  }

  // Whether the primary cursor of `v`, shown here, is on screen.
  /** method caretInSight(v: View) => Boolean */
  caretInSight(v) {
    if (v.buf.text === null) return false;
    // A document keeps its cursor in view as it draws.
    if (drawsDocument(v)) return true;
    if (v.buf.held.indexOf(v.primary.pos) < 0) return false;
    return this.caretPlace(v).where === "on";
  }

  // Scroll so byte `p` is mid-screen; the cursor stays where it is (a
  // document keeps its cursor in view instead).
  centerOn(p) {
    if (this.shown.length === 0) return;
    const v = this.shown[0];
    if (v.buf.text === null || drawsDocument(v)) return;
    if (v.buf.held.indexOf(p) < 0) return;
    const x = measuring(this.layoutFor(v));
    const row = this.rowOf(v, x, p);
    const at = rowsUp(x, v.index, row, textPlace(x, row), Math.floor(this.metrics().rows / 2), false);
    v.setRowTop(at.top, at.skip);
    this.scheduleRender();
  }

  // Move the primary cursor by visual rows.
  moveRows(n, extend) {
    if (this.shown.length === 0) return;
    const v = this.shown[0];
    if (drawsDocument(v)) {
      const c = v.primary;
      this.renderNow();
      const goal = c.goalX ?? this.doc.caretX(c.pos);
      if (goal == null) return;
      let p = c.pos;
      for (let k = 0; k < Math.abs(n); k++) {
        const q = this.doc.lineFrom(v, p, Math.sign(n), goal);
        if (q == null) break;
        p = q;
      }
      this.editor.place(this, p, extend);
      c.goalX = goal;
      return;
    }
    const c = v.primary;
    if (v.buf.held.indexOf(c.pos) < 0) return;
    const x = measuring(this.layoutFor(v));
    const here = this.rowOf(v, x, c.pos);
    // Columns as drawn: a row with right-to-left text counts them on its
    // reordered cells.
    const seen = this.seenRowAt(v, x, here);
    const goal = c.goalX ?? (seen.length > 0 ? caretColumn(seen[0], c.pos) : v.opts.wrap ? columnIn(this.textRowAt(v, x, here, 0), c.pos) : columnOf(x, v.index, c.pos));
    const to = n > 0 ? rowsDown(x, v.index, here, 0, n, true) : rowsUp(x, v.index, here, 0, -n, true);
    if (to.moved === 0) return;
    const dest = this.seenRowAt(v, x, to.top);
    this.editor.place(this, byteAtColumn(dest.length > 0 ? dest[0] : this.textRowAt(v, x, to.top, goal), goal), extend);
    c.goalX = goal;
  }

  // A page up or down: the view scrolls a screen and the cursor keeps its
  // place on it.
  page(dir, extend) {
    if (this.shown.length === 0) return;
    const v = this.shown[0];
    if (!drawsDocument(v)) {
      const n = this.metrics().rows;
      this.scrollRows(dir * n);
      this.moveRows(dir * n, extend);
      return;
    }
    const c = v.primary;
    this.renderNow();
    const at = this.caretBox(c.pos);
    const sr = this.surfaceEl.getBoundingClientRect();
    const dist = dir * Math.max(this.metrics().lh, sr.height - 2 * this.metrics().lh);
    const goal = c.goalX ?? this.doc.caretX(c.pos) ?? 0;
    // The caret moves a page through the document; the view moved `shift`.
    const shift = this.doc.scrollBy(v, dist);
    this.finishRender(v, this.geometry(v));
    const y = (at.map((a) => a.y + a.h / 2).at(0) ?? sr.top + sr.height / 2) + dist - shift;
    const p = this.posFromPoint(this.doc.content.getBoundingClientRect().left + goal, y);
    if (p != null) { this.editor.place(this, p, extend); c.goalX = goal; }
  }

  // ---------------------------------------------------------------- mouse

  onMouseDown(e) {
    if (e.target === this.scrollbarEl || e.target === this.thumbEl || this.gutterEl.contains(e.target)) return;
    e.preventDefault();
    this.editor.focus(this);
    // A plugin panel's press is the panel's (widget_runtime.js).
    if (this.panelEl.contains(e.target)) return;
    if (this.shown.length === 0) return;
    const v = this.shown[0];
    const at = { x: e.clientX, y: e.clientY, button: e.button, shift: e.shiftKey };
    // A composite's press: told to the plugins (it has no line of its
    // own), and placed by the server, which lays it out.
    for (const c of this.compositeShown) {
      this.editor.mouseClick(this, v.buf, null, at);
      if (e.button !== 0) return;
      const r = this.compositeEl.getBoundingClientRect();
      const { cw, lh } = this.metrics();
      c.send(this.id, { kind: "click", x: Math.max(0, Math.floor((e.clientX - r.left) / cw)), row: Math.max(0, Math.floor((e.clientY - r.top) / lh)) }, false);
      return;
    }
    // A document's fold toggle.
    for (const fold of listOf(e.target.closest("[data-fold]"))) { this.editor.toggleFold(this, Number(fold.dataset.fold)); return; }
    // A link (an overlay's `url`) opens with Ctrl/Cmd+click, as a terminal
    // opens the editor's OSC 8 hyperlink.
    if (e.button === 0 && (e.ctrlKey || e.metaKey)) {
      for (const a of listOf(e.target.closest("[data-url]"))) for (const url of found(a.dataset.url)) { window.open(url, "_blank", "noopener"); return; }
    }
    const p = this.posFromPoint(e.clientX, e.clientY);
    this.editor.mouseClick(this, v.buf, p ?? null, at);
    if (p == null) return;
    // A right press moves the caret there unless it is in the selection
    // (the context menu acts on it); the menu opens on `contextmenu`.
    if (e.button === 2) {
      if (!v.selections().some((s) => p >= s.start && p <= s.end)) this.editor.place(this, p, false);
      return;
    }
    // Alt+drag or a middle-button drag selects a rectangle (a block); an
    // Alt+click without a drag adds a cursor.
    if (e.button === 1 || (e.button === 0 && e.altKey)) { this.blockDrag(v, e, p); return; }
    if (e.button !== 0) return;
    this.clicks = nextClicks(this.clicks, e.timeStamp, e.clientX, e.clientY);
    this.editor.place(this, p, e.shiftKey);
    if (e.ctrlKey) { this.editor.run("lsp.definition"); return; }
    if (this.clicks.n === 2) this.editor.selectWord(this);
    if (this.clicks.n === 3) this.editor.selectLine(this);
    const extend = (at) => { const q = this.posFromPoint(at.x, at.y); if (q != null) this.editor.place(this, q, true); };
    // Held past the top or bottom edge, the view scrolls each frame (faster
    // the farther out) and the selection follows to the edge.
    // Where the mouse was last, and the frame asked for (at most one).
    let last = { x: e.clientX, y: e.clientY };
    let frame = noFrame();
    const tick = (_t) => {
      frame = noFrame();
      const sr = this.surfaceEl.getBoundingClientRect();
      const d = last.y < sr.top ? last.y - sr.top : last.y > sr.bottom ? last.y - sr.bottom : 0;
      if (d === 0) return;
      this.scrollRows(Math.sign(d) * Math.min(10, 1 + Math.floor(Math.abs(d) / this.metrics().lh)));
      this.renderNow();
      extend(last);
      frame = [requestAnimationFrame(tick)];
    };
    const move = (ev) => { last = { x: ev.clientX, y: ev.clientY }; extend(last); if (frame.length === 0) frame = [requestAnimationFrame(tick)]; };
    const up = (_ev) => { for (const f of frame) cancelAnimationFrame(f); window.removeEventListener("mousemove", move); window.removeEventListener("mouseup", up); };
    window.addEventListener("mousemove", move);
    window.addEventListener("mouseup", up);
  }

  // The screen line and column at client point (x, y), for a block's
  // corner: {line, col} (the column may be past the line's end); none
  // off the text.
  // In a document, the corner is the byte drawn there (its line and
  // source column): a block of a document is between the bytes drawn
  // under its corners.
  /** method cornerFromPoint(v: View, x: Number, y: Number) => Corner[] */
  cornerFromPoint(v, x, y) {
    const L = v.buf.text;
    const p = this.posFromPoint(x, y);
    if (p == null || L === null) return noCorner();
    if (drawsDocument(v)) {
      const li = L.indexOf(p);
      return [{ line: li, col: widthFrom(L.lines[li].slice(0, L.idxOf(li, p)), 0, this.editor.indentationOf(v.buf).tab_size) }];
    }
    const rect = this.textEl.getBoundingClientRect();
    return [{ line: L.indexOf(p), col: Math.max(0, Math.round((x - rect.left) / this.metrics().cw)) }];
  }
  blockDrag(v, e, p) {
    const x0 = e.clientX, y0 = e.clientY;
    const anchor = this.cornerFromPoint(v, x0, y0);
    let dragged = false;
    const move = (ev) => {
      if (!dragged && Math.hypot(ev.clientX - x0, ev.clientY - y0) < 4) return;
      dragged = true;
      const head = this.cornerFromPoint(v, ev.clientX, ev.clientY);
      for (const a of anchor) for (const h of head) this.editor.setBlock(this, a, h);
    };
    const up = (_ev) => {
      window.removeEventListener("mousemove", move);
      window.removeEventListener("mouseup", up);
      if (!dragged && e.button === 0) { v.cursors.push(cursorAt(p)); v.normalize(); this.scheduleRender(); }
    };
    window.addEventListener("mousemove", move);
    window.addEventListener("mouseup", up);
  }

  onGutter(e) {
    e.preventDefault();
    this.editor.focus(this);
    for (const row of listOf(e.target.closest(".row"))) {
      for (const line of found(row.dataset.line)) this.editor.toggleFold(this, Number(line));
    }
  }

  onHover(e) {
    if (this.shown.length === 0 || this.panelEl.contains(e.target)) return;
    const v = this.shown[0];
    if (v.buf.text === null) return;
    this.editor.hover(this, this.posFromPoint(e.clientX, e.clientY), e.clientX, e.clientY);
  }

  onScrollbar(e) {
    e.preventDefault();
    this.editor.drive(this);
    const go = (ev) => {
      const r = this.scrollbarEl.getBoundingClientRect();
      this.editor.scrollTo(this, Math.max(0, Math.min(1, (ev.clientY - r.top) / r.height)));
    };
    go(e);
    const up = (_ev) => { window.removeEventListener("mousemove", go); window.removeEventListener("mouseup", up); };
    window.addEventListener("mousemove", go);
    window.addEventListener("mouseup", up);
  }
}
