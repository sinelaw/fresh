// Buffers as this client holds them.
//
// A file buffer is a replica of a server document: the whole text for an
// ordinary file, a window of lines (refetched as the view moves) for a huge
// one. Edits are applied here at once and sent to the server against the
// last log version seen; the server orders them, and every client applies
// the log in that order, transforming its own unconfirmed edits past
// whatever arrived first. Undo is this client's own: the inverse of its own
// edits, carried through everyone else's.
//
// A virtual buffer is local to this client (a plugin's panel): its text and
// per-entry properties live here and nowhere else.

import { rpcIn, attemptIn, failure } from "./rpc.js";
import { some, none, listOf } from "./maybe.js";
import { insOp, delOp, wireOp, loggedOp } from "./ot.js";
import { byteLen, charBytes, charUnits, pairAt, fromWire } from "./utf8.js";
import { baseName } from "./paths.js";
import { Decor } from "./decor.js";
import { Wasm, rebase } from "./wasm.js";

// A window: this many lines before and after the line asked for, and of
// a huge file at most WINDOW_BYTES on either side (a huge line is held as
// a part of it). A file shorter than that arrives whole in its first
// window; nothing else differs.
const WINDOW_BEFORE = 2000;
const WINDOW_AFTER = 6000;
const WINDOW_BYTES = 1024 * 1024;
// A window is fetched again once a position needed is this close to its
// cut edge, in bytes (or in lines, as asked).
const WINDOW_MARGIN = 256 * 1024;

let nextBufferId = 1;

export function nl(s) {
  let n = 0;
  for (let i = 0; i < s.length; i++) if (s.charCodeAt(i) === 10) n++;
  return n;
}

// The byte start of each line, for lines of byte lengths `lens` starting
// at byte `start`.
/** function lineStarts(start: Number, lens: Number[]) => Number[] */
function lineStarts(start, lens) {
  const starts = [];
  let b = start;
  for (const n of lens) {
    starts.push(b);
    b += n + 1;
  }
  return starts;
}

// A window of a document's text: it starts at byte `start`, at the
// document's start (`bof`) or end (`eof`) or not, at document line
// `firstLine` (null: the document has no line index). A window of a huge
// line starts or ends inside it: `headCut`, its first line's start is not
// held; `tailCut`, its last line's end is not.
/** type Window = {
 *   start: Number,
 *   text: String,
 *   bof: Boolean,
 *   eof: Boolean,
 *   firstLine: Number | Null,
 *   headCut: Boolean,
 *   tailCut: Boolean,
 * } */
/** function windowOf(w: Window) => Window */
function windowOf(w) { return w; }
// The whole of a text, as a window.
/** function wholeText(text: String) => Window */
export function wholeText(text) { return { start: 0, text, bof: true, eof: true, firstLine: 0, headCut: false, tailCut: false }; }
/** function asOp(o: Op) => Op */
function asOp(o) { return o; }
// No text there (outside the window).
/** const NO_TEXT: String | Null */
const NO_TEXT = null;

// A long line's offset checkpoints: UTF-16 indices and the byte offsets
// they are at, every OFFSET_STEP units or so (each on a code point
// boundary), so a conversion scans from the nearest one instead of from
// the line's start. A line shorter than OFFSET_LONG, or of ASCII alone
// (its bytes are its units), keeps none.
/** type Offsets = {idx: Number[], bytes: Number[]} */
const OFFSET_STEP = 512;
const OFFSET_LONG = 2048;
/** function noOffsets() => Offsets | Null */
function noOffsets() { return null; }
/** function offsetsOf(s: String) => Offsets */
function offsetsOf(s) {
  const idx = [0], bytes = [0];
  let b = 0, next = OFFSET_STEP;
  for (let i = 0; i < s.length;) {
    if (i >= next) { idx.push(i); bytes.push(b); next = i + OFFSET_STEP; }
    const w = charBytes(s, i);
    b += w;
    i += charUnits(w);
  }
  return { idx, bytes };
}
// The last checkpoint at or before `x` in sorted `xs`.
/** function floorIn(xs: Number[], x: Number) => Number */
function floorIn(xs, x) {
  let lo = 0, hi = xs.length - 1;
  while (lo < hi) {
    const mid = (lo + hi + 1) >> 1;
    if (xs[mid] <= x) lo = mid; else hi = mid - 1;
  }
  return lo;
}
// Checkpoints moved through an edit of their line that replaced UTF-16
// units [si, ei) (bytes [sb, eb)) with `du` units (`db` bytes) more or
// fewer: those before it kept, those inside it dropped, those after it
// moved.
/** function offsetsThrough(
 *   o: Offsets,
 *   si: Number,
 *   ei: Number,
 *   du: Number,
 *   db: Number,
 * ) => Offsets */
function offsetsThrough(o, si, ei, du, db) {
  const idx = [], bytes = [];
  o.idx.forEach((i, k) => {
    if (i <= si) { idx.push(i); bytes.push(o.bytes[k]); }
    else if (i >= ei) { idx.push(i + du); bytes.push(o.bytes[k] + db); }
  });
  return { idx, bytes };
}

// The text of a buffer as lines, with each line's byte length cached and
// its byte start kept. An edit re-measures only the text it inserts; the
// starts after it move by a sum, not a re-measure.
export class Lines {
  constructor(window) {
    const w = windowOf(window);
    this.start = w.start;
    this.bof = w.bof;
    this.eof = w.eof;
    this.firstLine = w.firstLine;
    this.headCut = w.headCut;
    this.tailCut = w.tailCut;
    const lines = w.text.split("\n");
    // A trailing empty piece after the last newline is a real (empty) line
    // only at the end of the document; otherwise the next line is unloaded.
    if (!w.eof && lines.length > 1 && lines[lines.length - 1] === "") lines.pop();
    this.lines = lines;
    this.lens = lines.map((t) => byteLen(t));
    this.starts = lineStarts(w.start, this.lens);
    /** this.offs: (Offsets | Null)[] */
    this.offs = lines.map(noOffsets);
  }
  recount(from) {
    const b = from === 0 ? this.start : this.starts[from - 1] + this.lens[from - 1] + 1;
    this.starts = [...this.starts.slice(0, from), ...lineStarts(b, this.lens.slice(from))];
  }
  // Every start moves by `d` (an edit before the window).
  move(d) {
    this.start += d;
    const { starts } = this;
    for (let i = 0; i < starts.length; i++) starts[i] += d;
  }
  get count() { return this.lines.length; }
  // End of the covered bytes, short of the document's end (past the last
  // held line's newline, when it is held).
  heldEnd() {
    const k = this.lines.length - 1;
    return this.lineEnd(k) + (this.hasNewline(k) ? 1 : 0);
  }
  // Index of the line holding byte `b`, or -1 outside.
  indexOf(b) {
    const { starts } = this;
    let hi = starts.length - 1;
    if (b < this.start || b > this.lineEnd(hi) + (this.hasNewline(hi) ? 1 : 0)) return -1;
    let lo = 0;
    while (lo < hi) {
      const mid = (lo + hi + 1) >> 1;
      if (starts[mid] <= b) lo = mid; else hi = mid - 1;
    }
    return lo;
  }
  lineEnd(i) { return this.starts[i] + this.lens[i]; }
  // Whether line `i` ends in a newline that is held (the last line of the
  // document, or of a window cut inside it, does not).
  hasNewline(i) { return i < this.lines.length - 1 || (!this.eof && !this.tailCut); }
  // Whether line `i` starts where it is held from: false for a window's
  // first line when the window starts inside it.
  startsLine(i) { return i > 0 || !this.headCut; }

  // ---- offsets within a line: UTF-16 indices of its text and the byte
  // offsets from its start. Positions are on code point boundaries; one
  // that is not is refused, never rounded.

  // Line `i`'s checkpoints (none for a short or ASCII one).
  /** method checkpoints(i: Number) => Offsets[] */
  checkpoints(i) {
    const s = this.lines[i];
    if (s.length < OFFSET_LONG || this.lens[i] === s.length) return [];
    const have = this.offs[i];
    if (have !== null) return [have];
    const made = offsetsOf(s);
    this.offs[i] = made;
    return [made];
  }
  // The byte offset of UTF-16 index `idx` of line `i`.
  byteAt(i, idx) {
    const s = this.lines[i];
    if (idx < 0 || idx > s.length) throw new Error(`index ${idx} is outside line ${i} (${s.length} units)`);
    if (this.lens[i] === s.length) return idx;
    let at = 0, b = 0;
    for (const o of this.checkpoints(i)) { const k = floorIn(o.idx, idx); at = o.idx[k]; b = o.bytes[k]; }
    while (at < idx) {
      const w = charBytes(s, at);
      b += w;
      at += charUnits(w);
    }
    if (at !== idx) throw new Error(`index ${idx} of line ${i} is inside a character`);
    return b;
  }
  // The UTF-16 index of byte offset `b` of line `i`.
  idxAt(i, b) {
    const s = this.lines[i];
    if (b < 0 || b > this.lens[i]) throw new Error(`byte ${b} is outside line ${i} (${this.lens[i]} bytes)`);
    if (this.lens[i] === s.length) return b;
    let at = 0, n = 0;
    for (const o of this.checkpoints(i)) { const k = floorIn(o.bytes, b); at = o.idx[k]; n = o.bytes[k]; }
    while (n < b) {
      const w = charBytes(s, at);
      n += w;
      at += charUnits(w);
    }
    if (n !== b) throw new Error(`byte ${b} of line ${i} is inside a character`);
    return at;
  }
  // The UTF-16 index of the last code point boundary at or before byte
  // offset `b` of line `i` (where a cut by bytes, such as the coloured
  // part's end, falls inside a character).
  /** method idxBefore(i: Number, b: Number) => Number */
  idxBefore(i, b) {
    const s = this.lines[i];
    const to = Math.max(0, Math.min(b, this.lens[i]));
    if (this.lens[i] === s.length) return to;
    let at = 0, n = 0;
    for (const o of this.checkpoints(i)) { const k = floorIn(o.bytes, to); at = o.idx[k]; n = o.bytes[k]; }
    while (at < s.length && n + charBytes(s, at) <= to) {
      const w = charBytes(s, at);
      n += w;
      at += charUnits(w);
    }
    return at;
  }
  // The document byte of the last code point boundary at or before
  // document byte `b` (a window cut by bytes, such as a word motion's,
  // whose end falls inside a character). `b` is held.
  /** method charStart(b: Number) => Number */
  charStart(b) {
    const i = this.indexOf(b);
    if (i < 0) throw new Error(`byte ${b} is not held`);
    if (b > this.lineEnd(i)) return b;
    return this.starts[i] + this.byteAt(i, this.idxBefore(i, b - this.starts[i]));
  }
  // The UTF-16 index `idx` of line `i` from outside (a language server's
  // column, a column typed): clamped to the line, and back to a code point
  // boundary from the second half of a surrogate pair.
  idxFrom(i, idx) {
    const s = this.lines[i];
    const at = Math.max(0, Math.min(idx, s.length));
    return at > 0 && at < s.length && pairAt(s, at - 1) ? at - 1 : at;
  }
  // The document byte of UTF-16 index `idx` of line `i`, and back.
  posAt(i, idx) { return this.starts[i] + this.byteAt(i, idx); }
  idxOf(i, p) { return this.idxAt(i, p - this.starts[i]); }

  text(s, e) {
    const a = this.indexOf(s), b = this.indexOf(e);
    if (a < 0 || b < 0) return NO_TEXT;
    const from = this.idxOf(a, s), to = this.idxOf(b, Math.min(e, this.lineEnd(b)));
    if (a === b) return some(this.lines[a].slice(from, to));
    return some([this.lines[a].slice(from), ...this.lines.slice(a + 1, b), this.lines[b].slice(0, to)].join("\n"));
  }
  // Splice a primitive that lies within the window.
  splice(o) {
    const op = asOp(o);
    const s = op.pos, e = op.t === "del" ? op.pos + op.len : op.pos;
    const a = this.indexOf(s), b = this.indexOf(e);
    const si = this.idxOf(a, s), ei = this.idxOf(b, Math.min(e, this.lineEnd(b)));
    const ins = (op.t === "ins" ? op.text : "").split("\n");
    const insLens = ins.map((t) => byteLen(t));
    const head = this.lines[a].slice(0, si), tail = this.lines[b].slice(ei);
    const headBytes = s - this.starts[a], tailBytes = this.lens[b] - (Math.min(e, this.lineEnd(b)) - this.starts[b]);
    const last = ins.length - 1;
    const out = ins.map((t, k) => (k === 0 ? head : "") + t + (k === last ? tail : ""));
    const outLens = insLens.map((n, k) => (k === 0 ? headBytes : 0) + n + (k === last ? tailBytes : 0));
    // An edit inside one line keeps its checkpoints, moved; any other
    // measures its lines again when they are next converted.
    const offs = a === b && last === 0
      ? [listOf(this.offs[a]).map((x) => offsetsThrough(x, si, ei, ins[0].length - (ei - si), insLens[0] - (e - s))).at(0) ?? null]
      : out.map(noOffsets);
    this.lines = [...this.lines.slice(0, a), ...out, ...this.lines.slice(b + 1)];
    this.lens = [...this.lens.slice(0, a), ...outLens, ...this.lens.slice(b + 1)];
    this.offs = [...this.offs.slice(0, a), ...offs, ...this.offs.slice(b + 1)];
    this.recount(a);
  }
}

// The newlines a deletion took: in its text when it was held, else as
// the server counted them (`counted`).
/** function linesGone(gone: String | Null, counted: Number) => Number */
function linesGone(gone, counted) { return gone === null ? counted : nl(gone); }

// What an op does: whether it inserts, the range it covers in the text
// before it, the bytes it adds (negative: removes) and the lines
// (`deleted`: a deletion's newlines, counted elsewhere).
/** type Reach = {ins: Boolean, pos: Number, end: Number, bytes: Number, lines: Number} */
/** function reachOf(op: Op, deleted: Number) => Reach */
function reachOf(op, deleted) {
  return op.t === "ins"
    ? { ins: true, pos: op.pos, end: op.pos, bytes: byteLen(op.text), lines: nl(op.text) }
    : { ins: false, pos: op.pos, end: op.pos + op.len, bytes: -op.len, lines: -deleted };
}
// A document log's entries as this client saw them sequenced.
/** function noLog() => LogEntry[] */
function noLog() { return []; }

// The range a deletion removes (a list of at most one), and the op that
// undoes `op` (`gone`: the text it deleted).
/** function deletedRanges(op: Op) => Range[] */
function deletedRanges(op) { return op.t === "del" ? [{ start: op.pos, end: op.pos + op.len }] : []; }
// (none: a deletion whose text was not held, which nothing can undo).
/** function inverseOf(op: Op, gone: String | Null) => Op[] */
function inverseOf(op, gone) {
  if (op.t === "ins") return [delOp(op.pos, byteLen(op.text))];
  return gone === null ? [] : [insOp(op.pos, gone)];
}
// The newlines a logged op deleted.
/** function deletedLines(o: LoggedOp) => Number */
function deletedLines(o) { return o.t === "del" ? o.nl : 0; }
// An op as such: a copy (the pending ops are moved through others' in
// place), and what is sent; a logged op without its newline count.
/** function copyOp(o: Op) => Op */
function copyOp(o) { return o.t === "ins" ? insOp(o.pos, o.text) : delOp(o.pos, o.len); }
/** function plainOp(o: LoggedOp) => Op */
function plainOp(o) { return o.t === "ins" ? insOp(o.pos, o.text) : delOp(o.pos, o.len); }
// What a buffer tells its listeners: its held text changed (fetched or
// replaced), an edit (here or another client's) and what it deleted
// where the text was held, a failure, or an edit the server refused (the
// document as the server has it, to start again from).
/** type BufferNews =
 *   | {kind: "text"}
 *   | {kind: "syntax"}
 *   | {kind: "edit", op: Op, gone: String | Null, local: Boolean}
 *   | {kind: "error", message: String}
 *   | {kind: "refused", message: String, info: DocInfo}
 */
/** const TEXT_NEWS: BufferNews */
const TEXT_NEWS = { kind: "text" };
/** const SYNTAX_NEWS: BufferNews */
const SYNTAX_NEWS = { kind: "syntax" };
/** function editNews(op: Op, gone: String | Null, local: Boolean) => BufferNews */
function editNews(op, gone, local) { return { kind: "edit", op, gone, local }; }
/** function errorNews(message: String) => BufferNews */
export function errorNews(message) { return { kind: "error", message }; }
/** function refusedNews(message: String, info: DocInfo) => BufferNews */
function refusedNews(message, info) { return { kind: "refused", message, info }; }

// A primitive applied to held lines `L` of a document `len` bytes long
// (before it; `deleted`: a deletion's newlines, for one before the
// window): what it deleted there (none: not held), or the window lost (the
// op straddles its edge).
/** type Spliced = {kind: "outside"} | {kind: "inside", gone: String | Null} | {kind: "lost"} */
/** const LOST: Spliced */
const LOST = { kind: "lost" };
/** const OUTSIDE: Spliced */
const OUTSIDE = { kind: "outside" };
/** function inside(gone: String | Null) => Spliced */
function inside(gone) { return { kind: "inside", gone }; }
function spliceHeld(L, op, deleted, len) {
  const r = reachOf(op, deleted);
  const ws = L.start, we = L.eof ? len : L.heldEnd();
  if (r.ins ? r.pos < ws : r.end <= ws) {
    // Wholly before the window.
    L.move(r.bytes);
    L.firstLine = movedBy(L.firstLine, r.lines);
    return OUTSIDE;
  }
  // Wholly after it (at the end of a window cut inside a line, text goes
  // on the held part).
  const open = L.eof || L.tailCut;
  if (r.pos > we || (r.pos === we && !open)) return OUTSIDE;
  if (r.pos >= ws && (r.end < we || (r.end <= we && open))) {
    const gone = r.ins ? NO_TEXT : L.text(r.pos, r.end);
    L.splice(op);
    return inside(gone);
  }
  return LOST;
}
// Log entries applied to held lines `L` of a document `len` bytes long at
// the version they follow (a list of at most one: none to apply when not
// kept): whether the lines still hold their window.
function replayOnto(L, len, since) {
  let n = len;
  for (const log of since) {
    for (const e of log) {
      for (const o of e.ops) {
        const op = plainOp(o);
        if (spliceHeld(L, op, o.nl, n).kind === "lost") return false;
        n += reachOf(op, o.nl).bytes;
      }
    }
    return true;
  }
  return false;
}

// A count, if known, moved by `d`.
/** function movedBy(n: Number | Null, d: Number) => Number | Null */
function movedBy(n, d) { return n === null ? null : n + d; }

// A change to a buffer's held text, as its change stream reports it: an
// edit inside it (byte offsets from the held text's start), or the held
// text replaced (none: no longer held). `version` is the buffer's
// `textGen` after it.
/** type TextChange =
 *   | {kind: "edit", version: Number, at: Number, removed: Number, text: String}
 *   | {kind: "held", version: Number, held: Lines | Null} */

// The held text as a list of at most one.

// A buffer of no file and no untitled document (a plugin's, a terminal).
/** const OTHER: Origin */
const OTHER = { kind: "other" };
// A document's origin as the server describes it.
/** function originOf(info: DocInfo) => Origin */
function originOf(info) {
  for (const path of listOf(info.path)) return { kind: "file", path };
  for (const n of listOf(info.untitled)) return { kind: "untitled", n };
  return OTHER;
}
// An origin's file path (a list of at most one: none for any other).
/** function filePath(o: Origin) => String[] */
export function filePath(o) { return o.kind === "file" ? [o.path] : []; }
// An untitled document's number (a list of at most one).
/** function untitledNumber(o: Origin) => Number[] */
export function untitledNumber(o) { return o.kind === "untitled" ? [o.n] : []; }
// A document's name: its file's, or Untitled-N.
/** function nameOf(o: Origin) => String */
function nameOf(o) {
  if (o.kind === "file") return baseName(o.path);
  if (o.kind === "untitled") return `Untitled-${o.n}`;
  return "";
}

// How much text past a position is fetched when nothing else says.
export const ENSURE_AFTER = 200;

/** function noFoldRanges() => LspFold[] */
function noFoldRanges() { return []; }

// What an edit is to a view's cursors: an edit, typed here or another
// client's, moves them along ("edit"); a read of the file on disk (the
// server's own edit) leaves them where they are, for the read's end to
// place them (`Reread`), as the editor's `CursorsBeforeReread` does.
/** type EditFrom = "edit" | "read" */
/** function noFollowers() => Set<(Op, EditFrom) => Undefined> */
function noFollowers() { return new Set(); }

// What a read of the file on disk made of the text, as the editor's
// `Reread`: "grown", all that was there (`from` bytes) still there at its
// start, text added after it, `len` bytes now (a file written to at its end,
// as a log is); "rewritten", anything else, `len` bytes now.
/** type Reread = {kind: "grown", from: Number, len: Number} | {kind: "rewritten", len: Number} */
/** function noRereaders() => Set<(Reread) => Undefined> */
function noRereaders() { return new Set(); }

// A buffer: its text (all of it, or a window of it), decorations, views,
// undo and listeners, whatever its kind. What differs by kind is its
// source (a Source, types/fresh.d.js): a server document's replica, a
// plugin's entries, or a terminal. Make one with `fileBuffer`,
// `virtualBuffer` or `terminalBuffer`.
// A diff stream's gutter, as the server numbers it (`diff.gutter`): each
// line's old and new numbers as one text, and the gutter's width.
/** type DiffGutterNumbers = {numbers: String[], width: Number} */

export class Buffer {
  // `source`: where its text comes from (a Source); `wasm`: the module its
  // decorations' marker list lives in (wasm.js); `window`: the window it
  // is of (its workspace's id), for good: what is asked about it names
  // that workspace, whichever window is shown.
  /** method constructor(source: Source, wasm: Wasm, window: WindowId) => Undefined */
  constructor(source, wasm, window) {
    this.source = source;
    /** this.window: WindowId */
    this.window = window;
    this.id = nextBufferId++;
    this.name = "";
    this.origin = OTHER; // a file's, an untitled document's, or neither
    // What the server says of a file (`setInfo`); a virtual buffer's
    // language is its creator's.
    this.language = none();
    this.syntax = none(); // the grammar its colours come from (hl.js)
    this.comment = none(); // what starts a line comment in its language
    this.encoding = none();
    this.lineEnding = none();
    this.large = false; // read from disk as it is viewed, a window at a time (fetchWindow)
    this.modified = false;
    this.readOnly = false;
    this.mode = none(); // the plugin mode whose keys apply (a virtual buffer's)
    // The mode a plugin switched it to (`setBufferMode`): it applies over
    // its group's, in a group's panel (a list of at most one).
    /** this.modeSet: String[] */
    this.modeSet = [];
    // Its rows numbered from a diff stream's hunk headers, as the server
    // numbers them (`setBufferDiffGutter`; a list of at most one).
    /** this.diffGutter: DiffGutterNumbers[] */
    this.diffGutter = [];
    this.text = none(); // the held text (none until fetched, and again)
    this.textGen = 0; // bumped on every change to the held text
    this.len = 0;
    this.totalLines = none(); // none while a huge file has no line index
    /** this.wasm: Wasm */
    this.wasm = wasm; // its edits are moved past others' there too (`rebase`)
    this.decor = new Decor(wasm);
    // The URI its language server names it by (its diagnostics' last:
    // none before any).
    /** this.lspUri: String | Null */
    this.lspUri = null;
    this.followers = noFollowers(); // what moves through its edits (views' cursors and scroll)
    this.rereaders = noRereaders(); // told the end of each read of its file (views' cursors)
    this.undo = [];
    this.redo = [];
    this.lastEdit = 0;
    this.listeners = new Set();
    // Told every change to the held text, in order (see TextChange).
    /** this.textFollowers: Set<(c: TextChange) => Undefined> */
    this.textFollowers = new Set();
    // Kept by the app and plugins.
    this.keep = false; // stays open while no view shows it
    this.hiddenFromTabs = false; // shown in no tab bar (a plugin's `hiddenFromTabs`)
    // Its version: one more at each edit or replacement of its text (the
    // editor's `buffer.version()`, a `lines_changed` epoch).
    /** this.version: Number */
    this.version = 0;
    /** this.indentation: Indentation[] */
    this.indentation = []; // as the editor resolves it (app.js learnIndentation); none yet
    // What the editor's Enter reads of its language (`config.new_line`,
    // app.js learnIndentation); none yet.
    /** this.newLine: {auto_indent: Boolean, indent: Json, edit_rules: Json[]}[] */
    this.newLine = [];
    this.discard = false; // closing gives up its unsaved changes
    this.keepMine = false; // the next save overwrites a change on disk
    this.foldRanges = noFoldRanges(); // a language server's, as line ranges (none known: empty)
    // Whether indentation guides are drawn in it, when it says
    // (`setIndentationGuide`; none: the setting's).
    /** this.indentGuides: Boolean[] */
    this.indentGuides = [];
    // Whether its views show line numbers unless their user chose, and
    // whether its gutter marks folds, when a plugin says
    // (`setLineNumbersDefault`, `setFoldIndicators`; none: as they would).
    /** this.lineNumbersDefault: Boolean[] */
    this.lineNumbersDefault = [];
    /** this.foldIndicators: Boolean[] */
    this.foldIndicators = [];
  }
  emit(news) { for (const f of this.listeners) f(news); }
  // Follow every change to its held text, in order: `fn(change)`. Returns
  // the unfollow.
  /** method followText(fn: (TextChange) => Undefined) => () => Undefined */
  followText(fn) {
    this.textFollowers.add(fn);
    return () => { this.textFollowers.delete(fn); };
  }
  // The held text replaced by `L` (none: not held). With `applyText`, the
  // only two ways the held text changes.
  setHeld(L) {
    this.text = L;
    this.textGen++;
    /** const c: TextChange */
    const c = { kind: "held", version: this.textGen, held: L };
    for (const f of this.textFollowers) f(c);
  }
  // Not a document: a plugin's text, or a terminal.
  get isVirtual() { return fileOf(this.source).length === 0; }
  // Its server document's replica (a list of at most one: a file's).
  get file() { return fileOf(this.source); }
  // The server document's id; null for a virtual buffer.
  get doc() { return docOf(this.source); }
  // The held text covers the whole document.
  get full() { return listOf(this.text).some((L) => L.bof && L.eof); }

  // The server's word on the document's file (after an open, a save, a
  // Save As, a rename or a delete): its path (none while untitled), name,
  // language, format and whether it is unsaved.
  setInfo(info) {
    this.origin = originOf(info);
    // An unsaved copy of a file that changed on disk is named as the
    // editor names it, after that file.
    this.name = listOf(info.copy_of).map((p) => `${baseName(p)} (unsaved copy)`).at(0) ?? nameOf(this.origin);
    this.language = info.language;
    this.comment = info.comment;
    this.setSyntax(info.syntax);
    this.modified = info.modified;
    this.encoding = some(info.encoding);
    this.lineEnding = some(info.line_ending);
  }

  // The grammar its colours come from (none: plain text).
  setSyntax(syntax) {
    if (syntax === this.syntax) return;
    this.syntax = syntax;
    this.emit(SYNTAX_NEWS);
  }

  // Move everything anchored in this buffer through `op`: text, decorations,
  // cursors in every view, and undo entries. `from`: what it is to them.
  /** method moveThrough(op: Op, from: EditFrom) => Undefined */
  moveThrough(op, from) {
    this.version++;
    this.decor.shift(op);
    for (const f of this.followers) f(op, from);
  }

  // Apply a primitive to the held text (`deleted`: the newlines it deleted,
  // for a deletion outside the window). Returns the deleted text when the
  // window held it.
  applyText(op, deleted) {
    const r = reachOf(op, deleted);
    let gone = NO_TEXT;
    for (const L of listOf(this.text)) {
      const at = r.pos - L.start;
      const s = spliceHeld(L, op, deleted, this.len);
      if (s.kind === "lost") this.setHeld(none()); // straddles the edge: fetch again
      else if (s.kind === "inside") {
        gone = s.gone;
        this.textGen++;
        /** const c: TextChange */
        const c = { kind: "edit", version: this.textGen, at, removed: op.t === "del" ? op.len : 0, text: op.t === "ins" ? op.text : "" };
        for (const f of this.textFollowers) f(c);
      } else this.textGen++;
    }
    this.len += r.bytes;
    this.totalLines = movedBy(this.totalLines, r.ins ? r.lines : -linesGone(gone, deleted));
    return gone;
  }

  // The held text, where the caller knows it is held (a view drawn, a
  // cursor moved in it): it throws when it is not.
  get held() {
    for (const L of listOf(this.text)) return L;
    throw new Error(`${this.name}: its text is not held`);
  }
  // The document's line index is built (`lines` long): the window is
  // fetched again, with its line numbers, at `top`.
  indexed(lines, top) {
    this.totalLines = some(lines);
    this.setHeld(none());
    return this.ensure(top, ENSURE_AFTER);
  }
  // Follow its edits: `shift(op, from)` for each primitive applied (a
  // view's cursors and scroll move through it), and `reread(read)` at the
  // end of each read of its file. Returns the unfollow.
  /** method follow(
   *   shift: (Op, EditFrom) => Undefined,
   *   reread: (Reread) => Undefined,
   * ) => () => Undefined */
  follow(shift, reread) {
    this.followers.add(shift);
    this.rereaders.add(reread);
    return () => { this.followers.delete(shift); this.rereaders.delete(reread); };
  }
  textRange(s, e) { return listOf(this.text).map((L) => L.text(s, Math.min(e, this.len))).at(0) ?? NO_TEXT; }
  // Text for a plugin's getBufferText: local when held, else the source's.
  async textAsync(s, e) {
    const t = this.textRange(s, e);
    if (t != null) return t;
    for (const f of fileOf(this.source)) return fromWire((await rpcIn(f.workspace, "doc.text", { doc: f.doc, start: s, end: e })).text);
    return "";
  }

  // Make sure the held text has the line at `pos` and `after` lines past
  // it (or, in a huge line, WINDOW_MARGIN bytes on either side). Resolves
  // when it does (immediately when it already does).
  ensure(pos, after) {
    for (const f of fileOf(this.source)) return this.fetchWindow(f, pos, after);
    return Promise.resolve(undefined); // held whole, or no text at all
  }

  // A local edit: applied now, and passed to the source (a file's goes to
  // the server). `undoable`: one undo step, as the editor's event log
  // makes each edit action one (`EventLog::undo` takes back one write
  // action): a keystroke, at every cursor, is one step, and typing over a
  // selection (its text removed, the typed text put in) is one.
  // Returns the ops that undo it: none when it deleted text not held here,
  // which cannot be undone (the undo history then ends before it).
  edit(ops, undoable) {
    /** const inverse: Op[] */
    const inverse = [];
    let invertible = true;
    if (this.doc) this.modified = true; // before the edit events, which redraw the tabs
    for (const op of ops) {
      const gone = deletedRanges(op).map((r) => this.textRange(r.start, r.end)).at(0) ?? NO_TEXT;
      this.applyText(op, linesGone(gone, 0));
      this.moveThrough(op, "edit");
      const inv = inverseOf(op, gone);
      if (inv.length === 0) invertible = false;
      inverse.unshift(...inv);
      this.emit(editNews(op, gone, true));
    }
    if (undoable) {
      if (invertible) this.undo = [...this.undo, inverse];
      else this.forgetUndo();
      this.redo = [];
    }
    this.lastEdit = Date.now();
    for (const f of fileOf(this.source)) { f.pending.push(...ops.map(copyOp)); this.flush(f); }
    return invertible ? [inverse] : [];
  }
  // The undo history ends here: an edit removed text not held here.
  forgetUndo() {
    this.undo = [];
    this.emit(errorNews(`${this.name}: an edit removed text not loaded here, so it cannot be undone (undo history cleared)`));
  }

  // Undo the last step (redo: from the redo stack): the ops it undid (none
  // when there was nothing to undo).
  doUndo() { return this.undoFrom(this.undo, this.redo); }
  doRedo() { return this.undoFrom(this.redo, this.undo); }
  // Undo the last edit on `stack`, its inverse going on `other`; the ops
  // undone (none: nothing to undo).
  undoFrom(stack, other) {
    for (const ops of stack.splice(-1)) {
      const inverse = this.edit(ops.map(copyOp), false);
      for (const inv of inverse) other.push(inv);
      if (inverse.length === 0) other.splice(0);
      return ops;
    }
    return [];
  }

  // The properties of the entries at `pos` (a virtual buffer's; a file
  // has none).
  propsAt(pos) {
    const len = this.len;
    return rangesOf(this.source).flatMap((ranges) => ranges.filter((r) => pos >= r.start && (pos < r.end || (pos === r.end && r.end === len))).map((r) => r.props));
  }

  // ---- a virtual buffer's

  // Replace the text with `entries` (laid out as the editor lays them:
  // `TextPropertyManager::from_entries`): an entry's props over its text,
  // its style over it, then its inline parts' (each clamped to the entry,
  // none when empty) over theirs.
  /** method setEntries(entries: Entry[]) => Undefined */
  setEntries(entries) {
    const s = this.source;
    if (rangesOf(s).length === 0) throw new Error(`${this.name} is not a plugin's buffer`);
    let text = "";
    const ranges = [];
    const styled = [];
    for (const e of entries) {
      const start = byteLen(text);
      text += e.text;
      const end = byteLen(text);
      const style = e.style;
      ranges.push(entryRange(start, end, e.props, style));
      if (style !== null) styled.push({ start, end, style });
      for (const part of e.inline) {
        const from = start + Math.min(part.start, end - start);
        const to = start + Math.min(part.end, end - start);
        if (from >= to) continue;
        styled.push({ start: from, end: to, style: part.style });
        if (Object.keys(part.props).length > 0) ranges.push(entryRange(from, to, part.props, null));
      }
    }
    this.source = virtualSource(ranges);
    this.version++;
    this.len = byteLen(text);
    const L = new Lines(wholeText(text));
    this.setHeld(some(L));
    this.totalLines = some(L.count);
    this.decor.clearNamespace("entry-style");
    for (const r of styled) {
      this.decor.addOverlay({ ns: "entry-style", start: r.start, end: r.end, style: r.style, when: "always", mark: false, above: false, fgOnCollision: false });
    }
    this.emit(TEXT_NEWS);
  }


  // ---- a file buffer's (its document's replica: `file`)

  // The window of text around `pos` (at least `after` bytes past it)
  // fetched, unless it is held. A window is the server's text: with edits
  // of ours not yet in it, it waits for them to be confirmed, then replays
  // what was applied here since the version it was read at.
  fetchWindow(f, pos, after) {
    for (const L of listOf(this.text)) {
      const i = L.indexOf(pos);
      const ahead = L.eof || L.count - i > after || L.heldEnd() - pos > WINDOW_MARGIN;
      const behind = L.bof || i > 50 || pos - L.start > WINDOW_MARGIN;
      if (i >= 0 && ahead && behind) return Promise.resolve(undefined);
    }
    // A fetch in flight is for some position: once it is in, this one is
    // looked at again.
    for (const p of f.fetching) return p.then(() => this.fetchWindow(f, pos, after));
    // A file read whole arrives whole (but for a line longer than the
    // server reads at once); a huge one a window at a time.
    const args = { doc: f.doc, around: pos, before: WINDOW_BEFORE, after: Math.max(WINDOW_AFTER, after * 2), bytes: this.large ? WINDOW_BYTES : null };
    const fetching = (async () => {
      for (;;) {
        await until(f, () => synced(f));
        /** const w: DocWindowReply */
        const w = await rpcIn(f.workspace, "doc.window", args);
        // The log entries after the window's version arrive (they may come
        // after the answer); edits made here meanwhile: ask again.
        await until(f, () => f.version >= w.version);
        if (!synced(f)) continue;
        const L2 = new Lines({ start: w.start, text: fromWire(w.text), bof: w.bof, eof: w.eof, firstLine: w.first_line, headCut: w.head_cut, tailCut: w.tail_cut });
        // Bring it to this replica's version: the entries sequenced since
        // it was read (none known that far back, or one crossing its edge:
        // ask again).
        if (!replayOnto(L2, w.len, logSince(f, w.version))) continue;
        this.setHeld(some(L2));
        break;
      }
      f.fetching = [];
      this.emit(TEXT_NEWS);
    })();
    f.fetching = [fetching];
    return fetching;
  }

  // Local edits are sent when nothing is in flight.
  flush(f) {
    if (f.inflight.length > 0 || f.pending.length === 0) return;
    const batch = f.pending;
    f.inflight = [batch];
    f.pending = [];
    rpcIn(f.workspace, "doc.edit", { doc: f.doc, base: f.version, ops: batch.map(wireOp) }).catch(async (e) => {
      // Refused: this replica has edits the document never will. It starts
      // again from the document as the server has it.
      const message = `${this.name}: the server refused an edit (${failure(e)}); reloaded`;
      try { this.emit(refusedNews(message, await rpcIn(f.workspace, "doc.info", { doc: f.doc }))); }
      catch (e2) { this.emit(errorNews(`${message}; and could not reload it: ${failure(e2)}`)); }
    });
  }

  // An event from the document's log, in order: our own edit sequenced
  // (the acknowledgement), or another's, moved through ours not yet
  // sequenced (theirs win ties) and applied.
  onOps(ev /*: DocOps */, me /*: Number */) {
    for (const f of fileOf(this.source)) {
      // An entry from before this replica's version (it started again
      // from a later one) is in it already.
      if (ev.version <= f.version) continue;
      // Its insertions' text as held here (utf8.js `fromWire`).
      const logged = ev.ops.map(loggedOp);
      if (ev.client === me) {
        f.version = ev.version;
        f.recent.push({ version: ev.version, ops: logged });
        f.inflight = [];
        this.modified = ev.modified;
        this.flush(f);
      } else {
        // Ours (sent, then not sent) and the undo history moved past theirs,
        // and theirs past ours, in one call to the editor's transform.
        const sent = f.inflight.length, undone = this.undo.length;
        const moved = rebase(this.wasm, [...f.inflight, f.pending], logged.map(plainOp), [...this.undo, ...this.redo]);
        f.inflight = moved.ours.slice(0, sent);
        f.pending = moved.ours[sent];
        this.undo = moved.steps.slice(0, undone);
        this.redo = moved.steps.slice(undone);
        const remote = moved.theirs;
        // The newlines each deleted, as the log says (moved through ours,
        // a deletion split by our insertion is counted from its text alone).
        const deleted = remote.length === logged.length ? logged.map(deletedLines) : remote.map(() => 0);
        // The server's own (client 0): a read of the file on disk, as the
        // editor takes it. Only insertions, each at the end, leave all that
        // was there at its start (`Reread`).
        const read = ev.client === 0;
        const from = this.len;
        let grown = true;
        remote.forEach((op, i) => {
          grown &&= op.t === "ins" && op.pos === this.len;
          const gone = this.applyText(op, deleted[i]);
          this.moveThrough(op, read ? "read" : "edit");
          this.emit(editNews(op, gone, false));
        });
        if (read) {
          /** const r: Reread */
          const r = grown ? { kind: "grown", from, len: this.len } : { kind: "rewritten", len: this.len };
          for (const f of this.rereaders) f(r);
        }
        f.version = ev.version;
        f.recent.push({ version: ev.version, ops: logged });
        this.modified = ev.modified;
      }
      // With nothing of ours unsequenced, the text is the log's at this
      // version: its line count is the server's (a deletion counted here
      // without its text is set right).
      if (synced(f)) this.totalLines = ev.lines;
      prune(f);
      wake(f);
    }
  }

  // Save the document, once every edit is sequenced: the server's refusal,
  // if it refused (a list of at most one). `force`: overwrite a file that
  // changed on disk since it was loaded.
  async save(force) {
    for (const f of fileOf(this.source)) {
      await whenSynced(f);
      const o = await attemptIn(f.workspace, "doc.save", { doc: f.doc, force });
      if (o.kind === "refused") return [o];
      this.modified = o.value.modified;
    }
    return [];
  }

  // The server replaced the document (a huge file reloaded from disk): a
  // new log from `info.version`. Edits not yet sequenced are dropped (the
  // server refuses them as based on the old log), undo starts over, and
  // the window is fetched again.
  reloaded(info) {
    this.setInfo(info);
    for (const f of fileOf(this.source)) restart(f, info.version);
    this.len = info.len;
    this.large = info.large;
    this.totalLines = info.lines;
    this.undo = [];
    this.redo = [];
    this.setHeld(none());
  }
}

// ---------------------------------------------------------------- file

// A buffer for a server document of workspace `workspace` (`doc.open`'s
// answer), its markers in module `wasm`.
/** function fileBuffer(info: DocInfo, wasm: Wasm, workspace: WindowId) => Buffer */
export function fileBuffer(info, wasm, workspace) {
  const b = new Buffer(fileSource(replicaAt(workspace, info.doc, info.version)), wasm, workspace);
  b.setInfo(info);
  b.len = info.len;
  b.large = info.large;
  b.totalLines = info.lines;
  b.readOnly = !!info.readonly || !!info.binary; // the server edits no binary file
  return b;
}

// A new replica of workspace `workspace`'s document `doc` at log version
// `version`.
/** function replicaAt(workspace: WindowId, doc: Number, version: Number) => Replica */
function replicaAt(workspace, doc, version) { return { workspace, doc, version, inflight: [], pending: [], from: version, recent: noLog(), fetching: [], waiting: noWaiting() }; }
/** function noWaiting() => (() => Boolean)[] */
function noWaiting() { return []; }
// Every local edit has been sequenced by the server.
/** function synced(f: Replica) => Boolean */
export function synced(f) { return f.inflight.length === 0 && f.pending.length === 0; }
// Resolves once `ready()` holds of replica `f` (checked again each time its
// log moves).
/** function until(f: Replica, ready: () => Boolean) => Promise<Undefined> */
function until(f, ready) {
  if (ready()) return Promise.resolve(undefined);
  return new Promise((resolve) => { f.waiting.push(() => { if (!ready()) return false; resolve(undefined); return true; }); });
}
// Resolves once every local edit is sequenced.
/** function whenSynced(f: Replica) => Promise<Undefined> */
export function whenSynced(f) { return until(f, () => synced(f)); }
// Resolves once replica `f` has the log up to `version` (a reply naming a
// version can come before the log's events do).
/** function whenAt(f: Replica, version: Number) => Promise<Undefined> */
export function whenAt(f, version) { return until(f, () => f.version >= version); }
// The replica's log moved: the waits it satisfies end.
/** function wake(f: Replica) => Undefined */
function wake(f) { f.waiting = f.waiting.filter((w) => !w()); }
// The log entries kept: those a window or diagnostics read at a version
// this client may still be sent could need (the last LOG_KEPT); `from` is
// the version the first kept one follows.
const LOG_KEPT = 2000;
/** function prune(f: Replica) => Undefined */
function prune(f) {
  for (const e of f.recent.slice(0, Math.max(0, f.recent.length - LOG_KEPT))) f.from = e.version;
  f.recent = f.recent.slice(-LOG_KEPT);
}
// The entries sequenced after log version `version` (a list of at most
// one: none when they are no longer kept).
/** function logSince(f: Replica, version: Number) => LogEntry[][] */
function logSince(f, version) { return version >= f.from ? [f.recent.filter((e) => e.version > version)] : []; }
// A new log from `version` (the document was reloaded): edits not yet
// sequenced are dropped (the server refuses them as based on the old log).
/** function restart(f: Replica, version: Number) => Undefined */
function restart(f, version) {
  f.version = version;
  f.from = version;
  f.inflight = [];
  f.pending = [];
  f.recent = noLog();
  wake(f);
}
// The edits applied here since log version `version`, in order: those
// sequenced after it, then this client's not yet sequenced (a list of at
// most one: none when the entries after it are no longer kept).
/** function opsSince(f: Replica, version: Number) => Op[][] */
export function opsSince(f, version) {
  return logSince(f, version).map((log) => [...log.flatMap((e) => e.ops.map(plainOp)), ...f.inflight.flatMap((b) => b), ...f.pending]);
}

// The three kinds of Source, and a source's parts by kind (each a list of
// at most one).
/** function fileSource(replica: Replica) => Source */
function fileSource(replica) { return { kind: "file", replica }; }
/** function virtualSource(ranges: EntryRange[]) => Source */
function virtualSource(ranges) { return { kind: "virtual", ranges }; }
/** function terminalSource(term: Number) => Source */
function terminalSource(term) { return { kind: "terminal", term }; }
/** function fileOf(s: Source) => Replica[] */
function fileOf(s) { return s.kind === "file" ? [s.replica] : []; }
/** function docOf(s: Source) => Number | Null */
function docOf(s) { return s.kind === "file" ? s.replica.doc : null; }
/** function rangesOf(s: Source) => EntryRange[][] */
function rangesOf(s) { return s.kind === "virtual" ? [s.ranges] : []; }
// The terminal a buffer is the tab of (its source): a list of at most one
// id.
/** function terminalOf(s: Source) => Number[] */
export function terminalOf(s) { return s.kind === "terminal" ? [s.term] : []; }
/** function entryRange(
 *   start: Number,
 *   end: Number,
 *   props: Dict<Json>,
 *   style: Style | Null,
 * ) => EntryRange */
function entryRange(start, end, props, style) { return { start, end, props, style }; }

// ---------------------------------------------------------------- terminal

// The tab of terminal `term` of window `window`, named `name`: it has no
// text, and its views draw the terminal instead.
/** function terminalBuffer(term: Number, name: String, wasm: Wasm, window: WindowId) => Buffer */
export function terminalBuffer(term, name, wasm, window) {
  const b = new Buffer(terminalSource(term), wasm, window);
  b.name = name;
  b.readOnly = true;
  const L = new Lines(wholeText(""));
  b.setHeld(some(L));
  b.totalLines = some(L.count);
  return b;
}

// ---------------------------------------------------------------- virtual

// A buffer local to this client, of a plugin's `entries` (Entry[]), held
// whole and nowhere else, of window `window`: `mode` is the plugin mode
// whose keys apply in it (or null).
/** function virtualBuffer(
 *   name: String,
 *   entries: Entry[],
 *   mode: String | Null,
 *   readOnly: Boolean,
 *   wasm: Wasm,
 *   window: WindowId,
 * ) => Buffer */
export function virtualBuffer(name, entries, mode, readOnly, wasm, window) {
  const b = new Buffer(virtualSource([]), wasm, window);
  b.name = name;
  b.mode = mode;
  b.readOnly = readOnly;
  b.setEntries(entries);
  return b;
}
