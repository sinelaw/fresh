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

import { rpc, rpcIn, attemptIn, failure } from "./rpc.js";
import { View } from "./view.js";
import { Buffer, filePath, untitledNumber } from "./buffer.js";
import { listOf, found } from "./maybe.js";

// How long after a view's last change its state is written.
const WRITE_AFTER_MS = 500;

// The state the page writes (`view_state.set`): of the editor's
// `SerializedFileState` (wire.d.js), its cursors, scroll and folds (by
// document lines: a fold's header line, which stays shown, and the last
// line it hides); the server fills in the rest as the editor does.
/** type KeptFold = {header_line: Number, end_line: Number} */
/** type KeptView = {
 *   cursor: SerializedCursor,
 *   additional_cursors: SerializedCursor[],
 *   scroll: SerializedScroll,
 *   folds: KeptFold[],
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
  /** const cursor: (Cursor) => SerializedCursor */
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
/** function putOn(v: View, s: SerializedFileState) => Undefined */
export function putOn(v, s) {
  const len = v.buf.len;
  /** const cursor: (SerializedCursor) => Cursor */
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
    /** this.kept: Map<Number, SerializedFileState> */
    this.kept = new Map();
    // What was last written for each buffer, as JSON, so an unchanged
    // view is not written again: buffer id -> its text.
    /** this.written: Map<Number, String> */
    this.written = new Map();
    // The views whose state is waiting to be written: buffer id -> the
    // view and its timer.
    /** this.pending: Map<Number, {view: View, timer: Number}> */
    this.pending = new Map();
    // The windows whose workspaces are closing or closed: their views'
    // states were written last before the close (`settle`), and nothing
    // more of them is (the server holds none of their documents).
    /** this.closed: Set<WindowId> */
    this.closed = new Set();
  }

  // Read the state kept for buffer `b`'s document, for its first view.
  /** method load(b: Buffer) => Promise<Undefined> */
  async load(b) {
    if (!keptFor(b)) return;
    for (const f of b.file) {
      try {
        /** const r: ViewState */
        const r = await rpcIn(f.workspace, "view_state.get", { doc: f.doc });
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
    if (!keptFor(v.buf) || this.kept.has(v.buf.id) || this.closed.has(v.buf.window)) return;
    const id = v.buf.id;
    for (const p of found(this.pending.get(id))) {
      if (p.view === v) return;
      clearTimeout(p.timer);
    }
    const timer = setTimeout(() => { this.write(id); }, WRITE_AFTER_MS);
    this.pending.set(id, { view: v, timer });
  }

  // Write buffer `id`'s waiting state now; settles once the server has it
  // (or refused it, said).
  /** method write(id: Number) => Promise<Undefined> */
  write(id) {
    /** let sent: Promise<Undefined>[] */
    let sent = [];
    for (const p of found(this.pending.get(id))) {
      clearTimeout(p.timer);
      this.pending.delete(id);
      const b = p.view.buf;
      if (this.closed.has(b.window)) break;
      const state = keptOf(p.view);
      const text = JSON.stringify(state);
      if (this.written.get(id) === text) break;
      this.written.set(id, text);
      sent = b.file.map((f) => attemptIn(f.workspace, "view_state.set", { doc: f.doc, state })
        .then((o) => (o.kind === "refused" ? this.refused(b, f.workspace, o.code, o.detail) : Promise.resolve(undefined)))
        .catch((e) => { this.report(`${b.name}: its view state was not kept: ${failure(e)}`); }));
    }
    return Promise.all(sent).then((_x) => undefined);
  }

  // A write of buffer `b`'s state refused by the server, which said why:
  // reported, unless its workspace is gone (another client closed it while
  // the write was on its way: then there is nothing to keep the state in,
  // and nothing went wrong). Whether it is gone, the server says.
  /** method refused(
   *   b: Buffer,
   *   workspace: WindowId,
   *   code: String,
   *   detail: String,
   * ) => Promise<Undefined> */
  async refused(b, workspace, code, detail) {
    if (this.closed.has(workspace)) return;
    if (code === "not_found") {
      /** const listed: {workspaces: {id: WindowId}[]} */
      const listed = await rpc("workspace.list", {});
      if (!listed.workspaces.some((w) => w.id === workspace)) return;
    }
    this.report(`${b.name}: its view state was not kept: ${detail}`);
  }

  // Window `id`'s workspace was closed elsewhere (another client): what
  // its views were left at is not written any more.
  /** method gone(id: WindowId) => Undefined */
  gone(id) { this.closed.add(id); }

  // Window `id`'s workspace is about to close: the waiting states of its
  // buffers `bs` are written, the last of them; settles once the server
  // has them.
  /** method settle(id: WindowId, bs: Buffer[]) => Promise<Undefined> */
  settle(id, bs) {
    const sent = Promise.all(bs.map((b) => this.write(b.id))).then((_x) => undefined);
    this.closed.add(id);
    return sent;
  }

  // Window `id`'s workspace did not close after all (refused): its views'
  // states are written again.
  /** method reopened(id: WindowId) => Undefined */
  reopened(id) { this.closed.delete(id); }

  // Write every waiting state now: the page is hidden, or going.
  /** method flush() => Undefined */
  flush() { for (const id of [...this.pending.keys()]) this.write(id); }

  // Buffer `b` is let go: its waiting state is written, and nothing of it
  // is kept here.
  /** method forget(b: Buffer) => Undefined */
  forget(b) {
    this.write(b.id);
    this.drop(b);
  }

  // Buffer `b` went with its workspace (closed: the server holds none of
  // its documents now): its waiting state goes unwritten, and nothing of
  // it is kept here.
  /** method drop(b: Buffer) => Undefined */
  drop(b) {
    for (const p of found(this.pending.get(b.id))) clearTimeout(p.timer);
    this.pending.delete(b.id);
    this.kept.delete(b.id);
    this.written.delete(b.id);
  }
}
