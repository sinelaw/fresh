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

// ---------------------------------------------------------------- line commands

// The editor's line commands' decisions (fresh-core `line_edit`,
// `smart_home`; the module's `line_edit`): `call`, as JSON, names one
// (`op`) with what it reads.
/** function lineEdit<T>(call: String) => T */
function lineEdit(call) {
  const w = moduleOf();
  return JSON.parse(withText(w, call, (q, n) => w.str(w.x.line_edit(q, n))));
}

// Where Home goes on a row whose text from its start is `row` (`rowLen`
// bytes of it on the row; the first row of its line when `first`), the
// caret `cursor` bytes into it: an offset into the row (`at`), or (`at`
// null) the start of the row before it.
/** function smartHome(
 *   row: String,
 *   rowLen: Number,
 *   first: Boolean,
 *   cursor: Number,
 * ) => Number | Null */
export function smartHome(row, rowLen, first, cursor) {
  /** const to: {at: Number | Null} */
  const to = lineEdit(JSON.stringify({ op: "smart_home", row, row_len: rowLen, first, cursor }));
  return to.at ?? null;
}

// One indentation level (`unit`) and an indentation `width` columns wide
// (`text`), in tabs when `useTabs`.
/** function indentation(
 *   useTabs: Boolean,
 *   tabSize: Number,
 *   width: Number,
 * ) => {unit: String, text: String} */
export function indentation(useTabs, tabSize, width) {
  return lineEdit(JSON.stringify({ op: "indentation", use_tabs: useTabs, tab_size: tabSize, width }));
}

// The bytes a dedent takes from a line starting with `head`.
/** function dedentLen(head: String, tabSize: Number) => Number */
export function dedentLen(head, tabSize) { return lineEdit(JSON.stringify({ op: "dedent", head, tab_size: tabSize })); }

// What Backspace does from a caret with `prefix` before it on its line,
// between characters `before` and `after` (null at an edge): `dedent`, the
// bytes of one indentation level it takes back (null: one character), and
// `pair`, whether the two are an auto-closed pair it takes both of.
/** function backspaceOf(
 *   prefix: String,
 *   tabSize: Number,
 *   before: String | Null,
 *   after: String | Null,
 * ) => {dedent: Number | Null, pair: Boolean} */
export function backspaceOf(prefix, tabSize, before, after) {
  return lineEdit(JSON.stringify({ op: "backspace", prefix, tab_size: tabSize, before, after }));
}

// An edit of line `line` of those a command was given: at byte `at` of
// it, `delete` bytes go and `insert` comes.
/** type LinePatch = {line: Number, at: Number, delete: Number, insert: String} */
// How much of each line's start Toggle Comment reads (fresh-core
// `COMMENT_HEAD`).
export const COMMENT_HEAD = 100;
// Toggle Comment over lines given by the text from each one's start (up to
// `COMMENT_HEAD` bytes), with the language's comment prefix `prefix`:
// whether it uncomments them, and each line's patch.
/** function toggleComment(prefix: String, heads: String[]) => {
 *   uncomment: Boolean,
 *   patches: LinePatch[],
 * } */
export function toggleComment(prefix, heads) { return lineEdit(JSON.stringify({ op: "toggle_comment", prefix, heads })); }

// Sort Lines over a selection's text: the sorted text (null: nothing to
// sort, or already sorted).
/** function sortLines(text: String, lineEnding: String) => String | Null */
export function sortLines(text, lineEnding) { return lineEdit(JSON.stringify({ op: "sort_lines", text, line_ending: lineEnding })); }
