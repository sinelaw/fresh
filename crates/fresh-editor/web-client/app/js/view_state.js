// Fresh web: each document's view state — its cursors, scroll and folds —
// kept by the server where and as the editor keeps it (`view_state.get` and
// `view_state.set`, the editor's `SerializedFileState`): a file's in the
// editor's per-file `file_states` store, so a file opened again (the page
// reloaded, or the file closed and opened later, here or in the terminal
// editor) comes back as it was left; an untitled document's by its unsaved
// text's recovery entry, as the editor keeps an unnamed buffer's for hot
// exit, so it comes back with its text. The server resolves a kept fold
// against the document's text as the editor does (moved with its header
// line, or dropped).
//
// A view's state is written a moment after it changed, and at once when
// the page is hidden or goes; a file's kept state is read as its document opens and
// put on the first view made of it (`restore`), before anything moves it
// (a file opened at a line goes there after).

import { rpc, failure } from "./rpc.js";
import { View } from "./view.js";
import { Buffer, filePath, untitledNumber } from "./buffer.js";
import { listOf, found } from "./maybe.js";

// How long after a view's last change its state is written.
const WRITE_AFTER_MS = 500;

// A cursor, the scroll and a fold as the editor keeps them (bytes, and
// document lines for a fold: its header line, which stays shown, and the
// last line it hides).
/** type KeptCursor = {position: Number, anchor: Number | Null, sticky_column: Number} */
/** type KeptScroll = {top_byte: Number, top_view_line_offset: Number, left_column: Number} */
/** type KeptFold = {header_line: Number, end_line: Number} */
/** type KeptView = {
 *   cursor: KeptCursor,
 *   additional_cursors: KeptCursor[],
 *   scroll: KeptScroll,
 *   folds: KeptFold[] | Undefined,
 * } */

// Whether buffer `b` is a file's or an untitled document (the ones whose
// state is kept).
/** function keptFor(b: Buffer) => Boolean */
function keptFor(b) { return b.doc !== null && (filePath(b.origin).length > 0 || untitledNumber(b.origin).length > 0); }

// View `v`'s state as the editor keeps it. A fold is kept by its document
// lines: none while the text held has no line numbers (a huge file still
// being indexed).
/** function keptOf(v: View) => KeptView */
export function keptOf(v) {
  /** const cursor: (Cursor) => KeptCursor */
  const cursor = (c) => ({ position: c.pos, anchor: c.anchor, sticky_column: 0 });
  /** const folds: KeptFold[] */
  const folds = [];
  for (const L of listOf(v.buf.text)) {
    for (const first of listOf(L.firstLine)) for (const f of v.folds) folds.push({ header_line: first + f.start, end_line: first + f.end });
  }
  return {
    cursor: cursor(v.primary),
    additional_cursors: v.cursors.slice(1).map(cursor),
    scroll: { top_byte: v.top, top_view_line_offset: 0, left_column: v.left },
    folds,
  };
}

// Put state `s` on view `v`: its cursors, its scroll and the folds of the
// lines its buffer holds (none kept: the editor leaves `folds` out).
/** function putOn(v: View, s: KeptView) => Undefined */
export function putOn(v, s) {
  const len = v.buf.len;
  /** const cursor: (KeptCursor) => Cursor */
  const cursor = (c) => {
    const pos = Math.min(c.position, len);
    const kept = c.anchor;
    const anchor = kept === null ? null : Math.min(kept, len);
    return { pos, anchor: anchor === pos ? null : anchor, goalX: null };
  };
  v.cursors = [cursor(s.cursor), ...s.additional_cursors.map(cursor)];
  v.normalize();
  v.setTop(Math.min(s.scroll.top_byte, len));
  v.left = s.scroll.left_column;
  v.folds = [];
  for (const L of listOf(v.buf.text)) {
    for (const first of listOf(L.firstLine)) {
      for (const f of s.folds ?? []) {
        const start = f.header_line - first, end = f.end_line - first;
        if (start >= 0 && end < L.count && start < end) v.folds.push({ start, end });
      }
    }
  }
}

export class ViewStates {
  /** constructor(report: (String) => Undefined) */
  constructor(report) {
    /** this.report: (String) => Undefined */
    this.report = report;
    // Each document's kept state, read as it opened, until a view of it
    // is made: buffer id -> state.
    /** this.kept: Map<Number, KeptView> */
    this.kept = new Map();
    // What was last written for each buffer, as JSON, so an unchanged
    // view is not written again: buffer id -> its text.
    /** this.written: Map<Number, String> */
    this.written = new Map();
    // The views whose state is waiting to be written: buffer id -> the
    // view and its timer.
    /** this.pending: Map<Number, {view: View, timer: Number}> */
    this.pending = new Map();
  }

  // Read the state kept for buffer `b`'s document, for its first view.
  /** method load(b: Buffer) => Promise<Undefined> */
  async load(b) {
    if (!keptFor(b)) return;
    for (const doc of listOf(b.doc)) {
      try {
        /** const r: {state: KeptView | Null} */
        const r = await rpc("view_state.get", { doc });
        for (const s of listOf(r.state)) this.kept.set(b.id, s);
      } catch (e) {
        this.report(`${b.name}: its view state was not read: ${failure(e)}`);
      }
    }
  }

  // A view was made: the first of its buffer's takes the state kept.
  /** method restore(v: View) => Undefined */
  restore(v) {
    for (const s of found(this.kept.get(v.buf.id))) {
      this.kept.delete(v.buf.id);
      putOn(v, s);
    }
  }

  // View `v` was drawn: its state is written a moment later if it changed.
  /** method note(v: View) => Undefined */
  note(v) {
    if (!keptFor(v.buf) || this.kept.has(v.buf.id)) return;
    const id = v.buf.id;
    for (const p of found(this.pending.get(id))) {
      if (p.view === v) return;
      clearTimeout(p.timer);
    }
    const timer = setTimeout(() => { this.write(id); }, WRITE_AFTER_MS);
    this.pending.set(id, { view: v, timer });
  }

  // Write buffer `id`'s waiting state now.
  /** method write(id: Number) => Undefined */
  write(id) {
    for (const p of found(this.pending.get(id))) {
      clearTimeout(p.timer);
      this.pending.delete(id);
      const b = p.view.buf;
      const state = keptOf(p.view);
      const text = JSON.stringify(state);
      if (this.written.get(id) === text) return;
      this.written.set(id, text);
      for (const doc of listOf(b.doc)) rpc("view_state.set", { doc, state }).catch((e) => { this.report(`${b.name}: its view state was not kept: ${failure(e)}`); });
    }
  }

  // Write every waiting state now: the page is hidden, or going.
  /** method flush() => Undefined */
  flush() { for (const id of [...this.pending.keys()]) this.write(id); }

  // Buffer `b` is let go: its waiting state is written, and nothing of it
  // is kept here.
  /** method forget(b: Buffer) => Undefined */
  forget(b) {
    this.write(b.id);
    this.kept.delete(b.id);
    this.written.delete(b.id);
  }
}
