// Edits over byte offsets. A primitive is {t:"ins", pos, text} or
// {t:"del", pos, len}; an edit is a sequence of them, each relative to the
// document after the ones before it. Moving one edit past another is the
// editor's operational transform (fresh-core `ot`), through the WebAssembly
// module (wasm.js `rebase`); here are the primitives, and positions moved
// through them.

import { byteLen, fromWire, toWire } from "./utf8.js";

// An insertion, a deletion.
/** function insOp(pos: Number, text: String) => Op */
export function insOp(pos, text) { return { t: "ins", pos, text }; }
/** function delOp(pos: Number, len: Number) => Op */
export function delOp(pos, len) { return { t: "del", pos, len }; }

// A primitive as the server takes it (an insertion's text as its bytes:
// utf8.js `toWire`), and a logged one as it comes from the server's log.
/** function wireOp(o: Op) => WireOp */
export function wireOp(o) { return o.t === "ins" ? { t: "ins", pos: o.pos, text: toWire(o.text) } : { t: "del", pos: o.pos, len: o.len }; }
/** function loggedOp(o: WireLoggedOp) => LoggedOp */
export function loggedOp(o) { return o.t === "ins" ? { t: "ins", pos: o.pos, text: fromWire(o.text), nl: o.nl } : { t: "del", pos: o.pos, len: o.len, nl: o.nl }; }

// The bytes it inserts or deletes.
/** function len(p: Op) => Number */
export function len(p) { return p.t === "ins" ? byteLen(p.text) : p.len; }

// Where position `p` goes through primitive `op`. `right` decides an insert
// exactly at `p`: true moves p past it.
/** function shiftPos(p: Number, op: Op, right: Boolean) => Number */
export function shiftPos(p, op, right) {
  if (op.t === "ins") {
    return p > op.pos || (p === op.pos && right) ? p + len(op) : p;
  }
  if (p >= op.pos + op.len) return p - op.len;
  if (p > op.pos) return op.pos;
  return p;
}

// Byte ranges ("start:end" keys) moved through primitive `op`, as the
// editor moves the lines its plugins have seen
// (`adjust_seen_byte_ranges_for_edit`): a range ending at or before the
// edit is kept, one wholly after it moves with the text, one it touches
// (or whose start it inserts at) is dropped. An edit changing the number
// of lines drops nothing more: the lines after it only moved.
/** function movedRanges(keys: Set<String>, op: Op) => Set<String> */
export function movedRanges(keys, op) {
  const end = op.t === "del" ? op.pos + op.len : op.pos;
  const d = op.t === "ins" ? len(op) : -op.len;
  /** const kept: Set<String> */
  const kept = new Set();
  for (const k of keys) {
    const [s, e] = k.split(":").map(Number);
    if (e <= op.pos) kept.add(k);
    else if (s >= end && s > op.pos) kept.add(`${s + d}:${e + d}`);
  }
  return kept;
}
