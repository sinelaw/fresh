// Operational transform over byte offsets: the same rules as the server's
// `src/ot.rs`. A primitive is {t:"ins", pos, text} or {t:"del", pos, len};
// an edit is a sequence of them, each relative to the document after the
// ones before it. Ties between inserts at one position go to the one
// sequenced first.

import { byteLen } from "./utf8.js";

// An insertion, a deletion.
/** function insOp(pos: Number, text: String) => Op */
export function insOp(pos, text) { return { t: "ins", pos, text }; }
/** function delOp(pos: Number, len: Number) => Op */
export function delOp(pos, len) { return { t: "del", pos, len }; }

/** function len(p: Op) => Number */
function len(p) { return p.t === "ins" ? byteLen(p.text) : p.len; }
/** const noop: (Op) => Boolean */
const noop = (p) => (p.t === "ins" ? p.text.length === 0 : p.len === 0);

// `a` made against the same document as `b`, moved to apply after `b`.
/** function transform(a: Op, b: Op, aFirst: Boolean) => Op[] */
export function transform(a, b, aFirst) {
  return moved(a, b, aFirst).filter((p) => !noop(p));
}

/** function moved(a: Op, b: Op, aFirst: Boolean) => Op[] */
function moved(a, b, aFirst) {
  if (a.t === "ins") {
    if (b.t === "ins") return a.pos < b.pos || (a.pos === b.pos && aFirst) ? [a] : [{ ...a, pos: a.pos + len(b) }];
    const p = a.pos <= b.pos ? a.pos : a.pos >= b.pos + b.len ? a.pos - b.len : b.pos;
    return [{ ...a, pos: p }];
  }
  if (b.t === "ins") {
    const bl = len(b);
    if (b.pos <= a.pos) return [{ ...a, pos: a.pos + bl }];
    if (b.pos >= a.pos + a.len) return [a];
    const before = b.pos - a.pos;
    return [delOp(a.pos, before), delOp(a.pos + bl, a.len - before)];
  }
  const a0 = a.pos, a1 = a.pos + a.len, b0 = b.pos, b1 = b.pos + b.len;
  if (a1 <= b0) return [a];
  if (a0 >= b1) return [{ ...a, pos: a0 - b.len }];
  const overlap = Math.min(a1, b1) - Math.max(a0, b0);
  return [delOp(Math.min(a0, b0), a.len - overlap)];
}

// Returns [a', b']: a' applies after b, b' after a.
/** function transformSeqs(a: Op[], b: Op[], aFirst: Boolean) => [Op[], Op[]] */
export function transformSeqs(a, b, aFirst) {
  if (a.length === 0 || b.length === 0) return [a, b];
  if (a.length === 1 && b.length === 1) return [transform(a[0], b[0], aFirst), transform(b[0], a[0], !aFirst)];
  if (a.length > 1) {
    const [a1, b1] = transformSeqs(a.slice(0, 1), b, aFirst);
    const [rest, b2] = transformSeqs(a.slice(1), b1, aFirst);
    return [a1.concat(rest), b2];
  }
  const [a1, b1] = transformSeqs(a, b.slice(0, 1), aFirst);
  const [a2, rest] = transformSeqs(a1, b.slice(1), aFirst);
  return [a2, b1.concat(rest)];
}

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
