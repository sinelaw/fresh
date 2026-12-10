// A lone cursor at the end of a text that grows there follows the end, as
// `tail -f` does (a build log growing on disk), as the editor's
// `CursorsBeforeReread::after` has it: `View.shift` says so, for its split
// to keep the cursor in sight (sinelaw/fresh#3963).
//
// Run (after building the WebAssembly module, see support.mjs):
//   node --test crates/fresh-editor/web-client/app/test/

import { test, before } from "node:test";
import assert from "node:assert/strict";
import { wasmModule } from "./support.mjs";
import { virtualBuffer, Lines } from "../js/buffer.js";
import { View, cursorAt, selecting } from "../js/view.js";
import { insOp } from "../js/ot.js";

/** let w: Wasm */
let w;
before(async () => { w = await wasmModule(); });

function bufferOf(text) {
  const b = virtualBuffer("t", [], null, false, w, "ws-1");
  b.setHeld(new Lines({ start: 0, text, bof: true, eof: true, firstLine: 0, headCut: false, tailCut: false }));
  b.len = Buffer.byteLength(text);
  return b;
}
const viewOf = (b) => new View(/** @type {any} */ ({}), b);

// `op`, made `from` where it was (buffer.js `EditFrom`: by default
// appended to the file on disk), applied to the buffer, then moved through
// the view, as the buffer's followers are.
function apply(b, v, op, from = "appended") {
  b.applyText(op, 0);
  return v.shift(op, from);
}

test("a lone cursor at the end follows text added at the end", () => {
  const b = bufferOf("one\n");
  const v = viewOf(b);
  v.cursors = [cursorAt(4)];
  assert.equal(apply(b, v, insOp(4, "two\n")), true);
  assert.deepEqual(v.cursors.map((c) => c.pos), [8]);
});

test("a cursor elsewhere, a selection, or several cursors do not follow", () => {
  const b = bufferOf("one\n");
  const v = viewOf(b);
  v.cursors = [cursorAt(1)];
  assert.equal(apply(b, v, insOp(4, "two\n")), false);
  assert.deepEqual(v.cursors.map((c) => c.pos), [1]);

  const b2 = bufferOf("one\n");
  const v2 = viewOf(b2);
  v2.cursors = [selecting(4, 0)];
  assert.equal(apply(b2, v2, insOp(4, "two\n")), false);

  const b3 = bufferOf("one\n");
  const v3 = viewOf(b3);
  v3.cursors = [cursorAt(4), cursorAt(0)];
  assert.equal(apply(b3, v3, insOp(4, "two\n")), false);
});

test("text added before the end does not make a cursor there follow", () => {
  const b = bufferOf("one\n");
  const v = viewOf(b);
  v.cursors = [cursorAt(2)];
  assert.equal(apply(b, v, insOp(2, "xx")), false);
});

test("text put into an empty text leaves the cursor at the top, and what follows it does not scroll", () => {
  const b = bufferOf("");
  const v = viewOf(b);
  v.cursors = [cursorAt(0)];
  assert.equal(apply(b, v, insOp(0, "commit 1\n")), false);
  assert.deepEqual(v.cursors.map((c) => c.pos), [0]);
  assert.equal(apply(b, v, insOp(9, "diff\n")), false);
  assert.deepEqual(v.cursors.map((c) => c.pos), [0]);
});

test("typed into an empty text, the cursor moves past what it typed", () => {
  const b = bufferOf("");
  const v = viewOf(b);
  v.cursors = [cursorAt(0)];
  b.applyText(insOp(0, "o"), 0);
  v.shift(insOp(0, "o"), "here");
  assert.deepEqual(v.cursors.map((c) => c.pos), [1]);
});

test("text from elsewhere that is not only appended does not make a cursor at the end follow", () => {
  const b = bufferOf("one\n");
  const v = viewOf(b);
  v.cursors = [cursorAt(4)];
  assert.equal(apply(b, v, insOp(4, "two\n"), "elsewhere"), false);
});
