// The editor's own marks for a buffer's unsaved changes: a bar in the
// gutter on each line that differs from the saved file, and a mark on the
// scrollbar over each changed range, in one colour and below git's marks
// (view/ui/split_rendering: `UNSAVED_CHANGE_FG`, `UNSAVED_CHANGE_PRIORITY`).
// Where the text differs is the server's to say (`doc.unsaved`: the
// document's own diff against its saved text); the ranges are of the
// version it names, carried through every edit applied here since.

import { rpc, failure } from "./rpc.js";
import { found, listOf } from "./maybe.js";
import { opsSince, whenAt } from "./buffer.js";
import { shiftRange } from "./decor.js";

const NS = "unsaved";
/** const COLOR: Color */
const COLOR = [100, 149, 237];
const PRIORITY = 5;
// How long edits settle before the marks are asked for again.
const SETTLE_MS = 150;

// What the marks ask of the editor (main.js): whether it still has a
// buffer, and to draw a buffer's views again.
/** type UnsavedEditor = {has: (Number) => Boolean, renderBuffer: (Number) => Undefined} */

export class UnsavedMarks {
  constructor(editor) {
    /** this.editor: UnsavedEditor */
    this.editor = editor;
    // buffer id -> its last ranges, as they are now ([start, end)).
    /** this.ranges: Map<Number, Range[]> */
    this.ranges = new Map();
    /** this.timers: Map<Number, Number> */
    this.timers = new Map();
  }

  // Buffer `b`'s unsaved changes as byte ranges (none known: an empty list).
  /** method rangesOf(id: Number) => Range[] */
  rangesOf(id) { return this.ranges.get(id) ?? []; }

  // Mark buffer `b` again once its edits settle.
  schedule(b) {
    for (const t of found(this.timers.get(b.id))) clearTimeout(t);
    this.timers.set(b.id, setTimeout(() => {
      this.timers.delete(b.id);
      this.mark(b).catch((e) => { console.error(`unsaved changes: ${failure(e)}`); });
    }, SETTLE_MS));
  }

  // The buffer went away.
  forget(id) {
    for (const t of found(this.timers.get(id))) clearTimeout(t);
    this.timers.delete(id);
    this.ranges.delete(id);
  }

  async mark(b) {
    // (Of the document's own workspace: its window may not be shown.)
    const replica = b.file;
    if (replica.length === 0 || !this.editor.has(b.id)) return;
    const r = await rpc("doc.unsaved", { workspace: replica[0].workspace, doc: replica[0].doc });
    for (const f of replica) await whenAt(f, r.version);
    if (!this.editor.has(b.id)) return;
    // Carried to the text held now (none: older than the log kept here;
    // the next edit asks again).
    const since = b.file.flatMap((f) => opsSince(f, r.version));
    if (since.length === 0) return;
    /** const ranges: Range[] */
    const ranges = r.ranges.map(([start, end]) => ({ start, end }));
    for (const ops of since) for (const op of ops) for (const x of ranges) shiftRange(x, op);
    this.ranges.set(b.id, ranges);
    const d = b.decor;
    d.clearNamespace(NS);
    for (const L of listOf(b.text)) {
      for (const x of ranges) {
        if (x.start >= x.end) continue;
        d.addScroll({ ns: NS, start: x.start, end: x.end, color: COLOR, priority: PRIORITY });
        // The line `start` is on, and each line starting inside the range
        // (one starting at its end is not changed: whole lines inserted
        // end there).
        const first = L.indexOf(x.start);
        if (first < 0) continue;
        d.addGutter({ ns: NS, start: L.starts[first], end: L.starts[first], glyph: "│", color: COLOR, title: "unsaved change", priority: PRIORITY });
        for (let i = first + 1; i < L.count && L.starts[i] < x.end; i++) {
          d.addGutter({ ns: NS, start: L.starts[i], end: L.starts[i], glyph: "│", color: COLOR, title: "unsaved change", priority: PRIORITY });
        }
      }
    }
    this.editor.renderBuffer(b.id);
  }
}
