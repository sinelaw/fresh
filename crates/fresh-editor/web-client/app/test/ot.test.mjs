// A replica's edits moved past the server's by the editor's operational
// transform (js/wasm.js `rebase`: fresh-core `ot::rebase`): whichever order
// the two sides' edits are applied in, the text comes out the same, and an
// insertion keeps its own text (only lengths cross to the module).
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test, before } from "node:test";
import assert from "node:assert/strict";
import { wasmModule, random } from "./support.mjs";
import { rebase } from "../js/wasm.js";
import { insOp, delOp } from "../js/ot.js";

let w;
before(async () => { w = await wasmModule(); });

const enc = new TextEncoder();
const dec = new TextDecoder();

// `ops` applied to `text`, in bytes.
function apply(text, ops) {
  let b = enc.encode(text);
  for (const o of ops) {
    const head = b.subarray(0, o.pos);
    b = o.t === "ins"
      ? Uint8Array.from([...head, ...enc.encode(o.text), ...b.subarray(o.pos)])
      : Uint8Array.from([...head, ...b.subarray(o.pos + o.len)]);
  }
  return dec.decode(b);
}

// A random edit of `text` (ASCII, so any byte offset is a boundary).
function edit(next, text) {
  const ops = [];
  let len = text.length;
  for (let n = 1 + Math.floor(next() * 3); n > 0; n--) {
    const pos = Math.floor(next() * (len + 1));
    if (next() < 0.5 || pos === len) {
      const t = "xyz".slice(0, 1 + Math.floor(next() * 3));
      ops.push(insOp(pos, t));
      len += t.length;
    } else {
      const l = 1 + Math.floor(next() * Math.min(3, len - pos - 1));
      ops.push(delOp(pos, l));
      len -= l;
    }
  }
  return ops;
}

test("ours then theirs moved, and theirs then ours moved, give one text", () => {
  for (let seed = 1; seed <= 200; seed++) {
    const next = random(seed);
    const doc = "0123456789abcdef";
    // Ours: a batch sent, then one made after it and not sent.
    const sent = edit(next, doc);
    const pending = edit(next, apply(doc, sent));
    const theirs = edit(next, doc);
    const moved = rebase(w, [sent, pending], theirs, []);
    const mine = apply(apply(apply(doc, sent), pending), moved.theirs);
    const server = apply(apply(apply(doc, theirs), moved.ours[0]), moved.ours[1]);
    assert.equal(mine, server, `seed ${seed}`);
  }
});

test("an insertion keeps its text, and steps move past theirs", () => {
  const moved = rebase(w, [[insOp(2, "é!")]], [insOp(0, "ab")], [[delOp(3, 1)], []]);
  assert.deepEqual(moved.ours, [[insOp(4, "é!")]]);
  assert.deepEqual(moved.theirs, [insOp(0, "ab")]);
  assert.deepEqual(moved.steps, [[delOp(5, 1)], []]);
});
