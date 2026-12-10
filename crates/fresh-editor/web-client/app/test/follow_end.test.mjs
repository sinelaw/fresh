// A read of a file on disk places a view's cursors as the editor's
// `CursorsBeforeReread::after` does: a lone cursor at the end of a text that
// grew there follows the end, as `tail -f` does (a build log growing on
// disk); every other cursor stays where it was, clamped, its selection
// dropped. Another client's edit moves the cursors along instead
// (sinelaw/fresh#3963).
//
// Run (after building the WebAssembly module, see support.mjs):
//   node --test crates/fresh-editor/web-client/app/test/

import { test, before } from "node:test";
import assert from "node:assert/strict";
import { wasmModule } from "./support.mjs";
import { fileBuffer, Lines } from "../js/buffer.js";
import { View, cursorAt, selecting } from "../js/view.js";
import { toWire } from "../js/utf8.js";

/** let w: Wasm */
let w;
before(async () => { w = await wasmModule(); });

const ME = 5;
const DISK = 0;
const OTHER = 7;

// A file's replica holding `text`, and a view of it that follows its edits
// as a split's does. `followed()`: whether the last read made its cursor
// follow the end.
function viewOf(text) {
  const len = Buffer.byteLength(text);
  const b = fileBuffer({ doc: 1, version: 0, path: "/w/build.log", untitled: null, len, large: false, lines: text.split("\n").length, modified: false, language: null, comment: null, syntax: null, encoding: "UTF-8", line_ending: "LF", readonly: false, binary: false, copy_of: null }, w, "ws-1");
  b.setHeld(new Lines({ start: 0, text, bof: true, eof: true, firstLine: 0, headCut: false, tailCut: false }));
  const v = new View(/** @type {any} */ ({}), b);
  let last = false;
  b.follow((op, from) => v.shift(op, from), (read) => { last = v.reread(read); });
  return { b, v, followed: () => last };
}

let version = 0;
// The server's `doc.ops` event: `client`'s edits, in order.
function ops(b, client, ...edits) {
  const wire = edits.map((e) => (e.ins !== undefined
    ? { t: "ins", pos: e.at, text: toWire(e.ins), nl: (e.ins.match(/\n/g) ?? []).length }
    : { t: "del", pos: e.at, len: e.del, nl: 0 }));
  b.onOps({ ev: "doc.ops", doc: 1, version: ++version, client, ops: wire, len: 0, lines: null, modified: false }, ME);
}
const positions = (v) => v.cursors.map((c) => c.pos);

test("a lone cursor at the end follows text the file grew by", () => {
  const { b, v, followed } = viewOf("one\n");
  v.cursors = [cursorAt(4)];
  ops(b, DISK, { at: 4, ins: "two\n" });
  assert.equal(followed(), true);
  assert.deepEqual(positions(v), [8]);
  ops(b, DISK, { at: 8, ins: "three\n" }, { at: 14, ins: "four\n" });
  assert.equal(followed(), true);
  assert.deepEqual(positions(v), [19]);
});

test("a cursor elsewhere, a selection, or several cursors stay where they were", () => {
  const away = viewOf("one\n");
  away.v.cursors = [cursorAt(1)];
  ops(away.b, DISK, { at: 4, ins: "two\n" });
  assert.equal(away.followed(), false);
  assert.deepEqual(positions(away.v), [1]);

  // At the end, selecting: it stays, its selection dropped.
  const sel = viewOf("one\n");
  sel.v.cursors = [selecting(4, 0)];
  ops(sel.b, DISK, { at: 4, ins: "two\n" });
  assert.equal(sel.followed(), false);
  assert.deepEqual(sel.v.cursors.map((c) => [c.pos, c.anchor]), [[4, null]]);

  const two = viewOf("one\n");
  two.v.cursors = [cursorAt(4), cursorAt(0)];
  ops(two.b, DISK, { at: 4, ins: "two\n" });
  assert.equal(two.followed(), false);
  assert.deepEqual(positions(two.v).sort(), [0, 4]);
});

test("a file rewritten (not only grown) leaves the cursor where it was, clamped", () => {
  // As the server diffs `abc` to `EXTERNAL`: all of it deleted, the new
  // text put in.
  const { b, v, followed } = viewOf("abc");
  v.cursors = [cursorAt(3)];
  ops(b, DISK, { at: 0, del: 3 }, { at: 0, ins: "EXTERNAL" });
  assert.equal(followed(), false);
  assert.deepEqual(positions(v), [3]);

  const short = viewOf("abcdef");
  short.v.cursors = [cursorAt(5)];
  ops(short.b, DISK, { at: 2, del: 4 });
  assert.equal(short.followed(), false);
  assert.deepEqual(positions(short.v), [2]);
});

test("text read into an empty file leaves the cursor at the top", () => {
  // A diff streaming into a file shows from its first line.
  const { b, v, followed } = viewOf("");
  v.cursors = [cursorAt(0)];
  ops(b, DISK, { at: 0, ins: "commit 1\n" });
  assert.equal(followed(), false);
  assert.deepEqual(positions(v), [0]);
  ops(b, DISK, { at: 9, ins: "diff\n" });
  assert.equal(followed(), false);
  assert.deepEqual(positions(v), [0]);
});

test("another client's edit moves the cursors along, as typing does", () => {
  const { b, v } = viewOf("");
  v.cursors = [cursorAt(0)];
  ops(b, OTHER, { at: 0, ins: "hi" });
  assert.deepEqual(positions(v), [2]);

  const sel = viewOf("one\n");
  sel.v.cursors = [selecting(4, 1)];
  ops(sel.b, OTHER, { at: 0, ins: "zero\n" });
  assert.deepEqual(sel.v.cursors.map((c) => [c.pos, c.anchor]), [[9, 6]]);
});

test("moving off the end stops following; coming back resumes it", () => {
  const { b, v, followed } = viewOf("one\n");
  v.cursors = [cursorAt(4)];
  ops(b, DISK, { at: 4, ins: "two\n" });
  assert.deepEqual(positions(v), [8]);
  v.cursors = [cursorAt(4)];
  ops(b, DISK, { at: 8, ins: "three\n" });
  assert.equal(followed(), false);
  assert.deepEqual(positions(v), [4]);
  v.cursors = [cursorAt(14)];
  ops(b, DISK, { at: 14, ins: "four\n" });
  assert.equal(followed(), true);
  assert.deepEqual(positions(v), [19]);
});
