// A file's view state (view_state.js): its cursors, scroll and folds in the
// editor's own format (`SerializedFileState`), kept by the server
// (`view_state.get` / `view_state.set`), read as the file's document opens
// and put on its first view.
//
// Run (after building the WebAssembly module, see support.mjs):
//   node --test crates/fresh-editor/web-client/app/test/

import { test, before } from "node:test";
import assert from "node:assert/strict";
import { wasmModule } from "./support.mjs";
import { virtualBuffer, fileBuffer, Lines } from "../js/buffer.js";
import { View, cursorAt, selecting } from "../js/view.js";
import { keptOf, putOn, ViewStates } from "../js/view_state.js";

/** let w: Wasm */
let w;
before(async () => { w = await wasmModule(); });

// A buffer of `text`, whose held window starts at document line
// `firstLine` (byte `start`).
function bufferOf(text, firstLine = 0, start = 0) {
  const b = virtualBuffer("t", [], null, false, w, "ws-1");
  b.setHeld(new Lines({ start, text, bof: start === 0, eof: true, firstLine, headCut: false, tailCut: false }));
  b.len = start + Buffer.byteLength(text);
  return b;
}
// A view of `b` (in no split: only its state is looked at).
const viewOf = (b) => new View(/** @type {any} */ ({}), b);

test("a view's state is the editor's: cursors and selections in bytes, the scroll, folds by document line", () => {
  const b = bufferOf("zero\none\ntwo\nthree\nfour\n", 10, 1000);
  const v = viewOf(b);
  v.cursors = [selecting(1012, 1009), cursorAt(1005)];
  v.setTop(1005);
  v.left = 3;
  v.folds = [{ start: 1, end: 3 }];
  assert.deepEqual(keptOf(v), {
    cursor: { position: 1012, anchor: 1009, sticky_column: 0 },
    additional_cursors: [{ position: 1005, anchor: null, sticky_column: 0 }],
    scroll: { top_byte: 1005, top_view_line_offset: 0, left_column: 3 },
    folds: [{ header_line: 11, end_line: 13 }],
  });
  // Put back on a new view of the same text: as it was.
  const u = viewOf(b);
  putOn(u, keptOf(v));
  assert.deepEqual(u.cursors.map((c) => [c.pos, c.anchor]), [[1012, 1009], [1005, null]]);
  assert.equal(u.top, 1005);
  assert.equal(u.left, 3);
  assert.deepEqual(u.folds, [{ start: 1, end: 3 }]);
});

test("a kept state is put within the text: positions past its end come to the end, folds outside the lines held are left out", () => {
  const b = bufferOf("a\nb\nc\n");
  const v = viewOf(b);
  putOn(v, {
    cursor: { position: 99, anchor: 98, sticky_column: 0 },
    additional_cursors: [],
    scroll: { top_byte: 99, top_view_line_offset: 0, left_column: 0 },
    folds: [{ header_line: 0, end_line: 1 }, { header_line: 2, end_line: 40 }],
  });
  assert.deepEqual(v.cursors.map((c) => [c.pos, c.anchor]), [[6, null]]);
  assert.equal(v.top, 6);
  assert.deepEqual(v.folds, [{ start: 0, end: 1 }]);
});

test("a kept state with no folds, which the editor writes without `folds`, is put on a view with none", () => {
  const b = bufferOf("a\nb\nc\n");
  const v = viewOf(b);
  v.folds = [{ start: 0, end: 1 }];
  putOn(v, /** @type {any} */ ({
    cursor: { position: 2, anchor: null, sticky_column: 0 },
    additional_cursors: [],
    scroll: { top_byte: 0, top_view_line_offset: 0, left_column: 0 },
  }));
  assert.deepEqual(v.cursors.map((c) => [c.pos, c.anchor]), [[2, null]]);
  assert.deepEqual(v.folds, []);
});

test("a file's kept state is read as its document opens, put on its first view only, and written once it changes", async () => {
  const requests = [];
  const kept = { cursor: { position: 4, anchor: null, sticky_column: 0 }, additional_cursors: [], scroll: { top_byte: 2, top_view_line_offset: 0, left_column: 0 }, folds: [], view_mode: "Source" };
  globalThis.fetch = async (_url, init) => {
    const r = JSON.parse(init.body);
    requests.push(r);
    return { json: async () => ({ ok: r.op === "view_state.get" ? { state: kept } : {} }) };
  };
  const reports = [];
  const states = new ViewStates((t) => { reports.push(t); });
  // Document 7's buffer, of file /w/a.txt.
  const text = "ab\ncd\nef\n";
  const b = fileBuffer({ doc: 7, version: 0, path: "/w/a.txt", untitled: null, len: text.length, large: false, lines: 3, modified: false, language: null, comment: null, syntax: null, encoding: "UTF-8", line_ending: "LF", readonly: false, binary: false, copy_of: null }, w, "ws-1");
  b.setHeld(new Lines({ start: 0, text, bof: true, eof: true, firstLine: 0, headCut: false, tailCut: false }));
  await states.load(b);
  assert.deepEqual(requests.map((r) => [r.op, r.doc]), [["view_state.get", 7]]);
  const first = viewOf(b);
  states.restore(first);
  assert.equal(first.primary.pos, 4);
  assert.equal(first.top, 2);
  // A second view of it starts where a view starts.
  const second = viewOf(b);
  states.restore(second);
  assert.equal(second.primary.pos, 0);
  // Drawn after it moved: written (here at once, not a moment later).
  first.cursors = [cursorAt(7)];
  states.note(first);
  states.write(b.id);
  await new Promise((r) => { setTimeout(r, 0); });
  const set = requests.filter((r) => r.op === "view_state.set");
  assert.equal(set.length, 1);
  assert.equal(set[0].doc, 7);
  assert.equal(set[0].state.cursor.position, 7);
  // Drawn again unchanged: not written again.
  states.note(first);
  states.write(b.id);
  await new Promise((r) => { setTimeout(r, 0); });
  assert.equal(requests.filter((r) => r.op === "view_state.set").length, 1);
  // A buffer of no file keeps none.
  const plain = bufferOf("x\n");
  await states.load(plain);
  states.note(viewOf(plain));
  states.flush();
  assert.equal(requests.length, 2);
  assert.deepEqual(reports, []);
});

test("an untitled document's kept state is read as it opens and written as it changes, as a file's is", async () => {
  const requests = [];
  const kept = { cursor: { position: 5, anchor: 3, sticky_column: 0 }, additional_cursors: [], scroll: { top_byte: 3, top_view_line_offset: 0, left_column: 0 } };
  globalThis.fetch = async (_url, init) => {
    const r = JSON.parse(init.body);
    requests.push(r);
    return { json: async () => ({ ok: r.op === "view_state.get" ? { state: kept } : {} }) };
  };
  const reports = [];
  const states = new ViewStates((t) => { reports.push(t); });
  // Document 9's buffer, Untitled-2, brought back with its unsaved text
  // (the page reloaded, or the server started again).
  const text = "ab\ncd\nef\n";
  const b = fileBuffer({ doc: 9, version: 0, path: null, untitled: 2, len: text.length, large: false, lines: 3, modified: true, language: null, comment: null, syntax: null, encoding: "UTF-8", line_ending: "LF", readonly: false, binary: false, copy_of: null }, w, "ws-1");
  b.setHeld(new Lines({ start: 0, text, bof: true, eof: true, firstLine: 0, headCut: false, tailCut: false }));
  await states.load(b);
  assert.deepEqual(requests.map((r) => [r.op, r.doc]), [["view_state.get", 9]]);
  const v = viewOf(b);
  states.restore(v);
  assert.deepEqual(v.cursors.map((c) => [c.pos, c.anchor]), [[5, 3]]);
  assert.equal(v.top, 3);
  v.cursors = [cursorAt(8)];
  states.note(v);
  states.write(b.id);
  await new Promise((r) => { setTimeout(r, 0); });
  const set = requests.filter((r) => r.op === "view_state.set");
  assert.equal(set.length, 1);
  assert.equal(set[0].doc, 9);
  assert.equal(set[0].state.cursor.position, 8);
  assert.deepEqual(reports, []);
});

test("a window whose workspace closes has its views' states written first, and nothing of them after, unless the close is refused", async () => {
  const requests = [];
  globalThis.fetch = async (_url, init) => {
    const r = JSON.parse(init.body);
    requests.push(r);
    return { json: async () => ({ ok: r.op === "view_state.get" ? { state: null } : {} }) };
  };
  const reports = [];
  const states = new ViewStates((t) => { reports.push(t); });
  const text = "ab\ncd\n";
  const b = fileBuffer({ doc: 3, version: 0, path: "/w/b.txt", untitled: null, len: text.length, large: false, lines: 2, modified: false, language: null, comment: null, syntax: null, encoding: "UTF-8", line_ending: "LF", readonly: false, binary: false, copy_of: null }, w, "ws-2");
  b.setHeld(new Lines({ start: 0, text, bof: true, eof: true, firstLine: 0, headCut: false, tailCut: false }));
  await states.load(b);
  const v = viewOf(b);
  states.restore(v);
  const sets = () => requests.filter((r) => r.op === "view_state.set");
  // Moved, its write waiting: the close writes it, and settles once sent.
  v.cursors = [cursorAt(4)];
  states.note(v);
  await states.settle("ws-2", [b]);
  assert.deepEqual(sets().map((r) => [r.workspace, r.doc, r.state.cursor.position]), [["ws-2", 3, 4]]);
  // Drawn again after (the workspace gone): nothing is written.
  v.cursors = [cursorAt(1)];
  states.note(v);
  states.flush();
  await new Promise((r) => { setTimeout(r, 0); });
  assert.equal(sets().length, 1);
  // The close refused: its views are written again.
  states.reopened("ws-2");
  states.note(v);
  states.flush();
  await new Promise((r) => { setTimeout(r, 0); });
  assert.deepEqual(sets().map((r) => r.state.cursor.position), [4, 1]);
  assert.deepEqual(reports, []);
});
