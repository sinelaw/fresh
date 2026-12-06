// The editor's own text operations, run in the page's WebAssembly module
// (crates/fresh-highlight-wasm, from fresh-core): where a word motion
// goes. The page asks them with a window of the text it holds around the
// position, as the editor reads a window of its buffer; positions stay
// UTF-8 bytes.

import { Wasm, withText } from "./wasm.js";
import { byteLen } from "./utf8.js";
import { Buffer } from "./buffer.js";

// The module the operations run in (main.js sets it once, before anything
// is edited): a list of at most one.
/** let runner: Wasm[] */
let runner = [];
/** function useTextOps(wasm: Wasm) => Undefined */
export function useTextOps(wasm) { runner = [wasm]; }
/** function moduleOf() => Wasm */
function moduleOf() {
  for (const w of runner) return w;
  throw new Error("text is edited before the WebAssembly module is loaded");
}

// The editor's word motions (fresh-core `word_navigation`): `start_left`
// (Ctrl+Left), `start_right` (Ctrl+Right in the keymaps that bind
// `move_word_right`), `end_right` (`move_word_end`), `vi_end` (vi's `e`),
// and the word at a position (`word_start`, `word_end`: Select Word's).
/** type WordMotion =
 *   | "start_left"
 *   | "start_right"
 *   | "end_right"
 *   | "vi_end"
 *   | "word_start"
 *   | "word_end"
 */

// How far either side of a position the editor reads for a word motion.
const WINDOW = 1000;

// Where word motion `motion` goes from byte `p`, `before` and `after`
// being the text held on either side of it (each up to `WINDOW` bytes).
/** function wordMotion(motion: WordMotion, before: String, after: String, p: Number) => Number */
export function wordMotion(motion, before, after, p) {
  const w = moduleOf();
  const at = byteLen(before);
  /** const to: Number */
  const to = JSON.parse(withText(w, JSON.stringify({ motion, text: before + after, at }), (q, n) => w.str(w.x.word_motion(q, n))));
  return p - at + to;
}

// The held text of buffer `b` either side of byte `p` (up to the editor's
// window), for `wordMotion`.
/** function around(b: Buffer, p: Number) => {before: String, after: String} */
export function around(b, p) {
  const L = b.held;
  const before = b.textRange(Math.max(L.start, p - WINDOW), p);
  const after = b.textRange(p, Math.min(L.heldEnd(), p + WINDOW));
  return { before: before ?? "", after: after ?? "" };
}

// Word motion `motion` from byte `p` of buffer `b`, over the text it holds.
/** function wordMotionIn(b: Buffer, motion: WordMotion, p: Number) => Number */
export function wordMotionIn(b, motion, p) {
  const t = around(b, p);
  return wordMotion(motion, t.before, t.after, p);
}

// The word at byte `p` of buffer `b` as Select Word takes it (the editor's
// `find_word_start`, then `find_word_end` from there): none when there is
// no word there (nor after the non-word characters there).
/** function selectedWordAt(b: Buffer, p: Number) => Range | Null */
export function selectedWordAt(b, p) {
  const start = wordMotionIn(b, "word_start", p);
  const end = wordMotionIn(b, "word_end", start);
  return start < end ? { start, end } : null;
}

// The word under a cursor at byte `p` of buffer `b` as the editor's
// occurrence highlight takes it (fresh-core `word_around`): none when the
// cursor is on no word character.
/** function occurrenceWordAt(b: Buffer, p: Number) => Range | Null */
export function occurrenceWordAt(b, p) {
  const t = around(b, p);
  const w = moduleOf();
  const at = byteLen(t.before);
  /** const word: Number[] | Null */
  const word = JSON.parse(withText(w, JSON.stringify({ text: t.before + t.after, at }), (q, n) => w.str(w.x.word_at(q, n))));
  /** const range: Range | Null */
  const range = word === null ? null : { start: p - at + word[0], end: p - at + word[1] };
  return range;
}
