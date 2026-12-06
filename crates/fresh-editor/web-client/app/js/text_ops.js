// The editor's own text operations, run in the page's WebAssembly module
// (crates/fresh-highlight-wasm, from fresh-core): where a word motion
// goes. The page asks them with a window of the text it holds around the
// position, as the editor reads a window of its buffer; positions stay
// UTF-8 bytes. A byte the page holds for none of a character crosses as
// one byte (utf8.js `forModule`), so the offsets that come back are the
// document's; no answer that is text is built from text holding one.

import { Wasm, withText } from "./wasm.js";
import { byteLen, holdsBytes, forModule } from "./utf8.js";
import { listOf } from "./maybe.js";
import { Buffer } from "./buffer.js";
import { LineSyntax } from "./hl.js";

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
  const to = JSON.parse(withText(w, JSON.stringify({ motion, text: forModule(before + after), at }), (q, n) => w.str(w.x.word_motion(q, n))));
  return p - at + to;
}

// The held text of buffer `b` either side of byte `p` (up to the editor's
// window), for `wordMotion`.
/** function around(b: Buffer, p: Number) => {before: String, after: String} */
export function around(b, p) {
  const L = b.held;
  // Cut on character boundaries: the window's byte bounds can fall
  // inside one.
  const before = b.textRange(L.charStart(Math.max(L.start, p - WINDOW)), p);
  const end = L.heldEnd();
  const after = b.textRange(p, p + WINDOW < end ? L.charStart(p + WINDOW) : end);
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
  const word = JSON.parse(withText(w, JSON.stringify({ text: forModule(t.before + t.after), at }), (q, n) => w.str(w.x.word_at(q, n))));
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
  const to = lineEdit(JSON.stringify({ op: "smart_home", row: forModule(row), row_len: rowLen, first, cursor }));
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
export function dedentLen(head, tabSize) { return lineEdit(JSON.stringify({ op: "dedent", head: forModule(head), tab_size: tabSize })); }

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
  return lineEdit(JSON.stringify({ op: "backspace", prefix: forModule(prefix), tab_size: tabSize, before: before === null ? null : forModule(before), after: after === null ? null : forModule(after) }));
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
export function toggleComment(prefix, heads) { return lineEdit(JSON.stringify({ op: "toggle_comment", prefix, heads: heads.map((h) => forModule(h)) })); }

// Sort Lines over a selection's text: the sorted text (null: nothing to
// sort, or already sorted). Its answer is text, so the text holds no byte
// held for none of a character (utf8.js `holdsBytes`: the caller refuses).
/** function sortLines(text: String, lineEnding: String) => String | Null */
export function sortLines(text, lineEnding) { return lineEdit(JSON.stringify({ op: "sort_lines", text, line_ending: lineEnding })); }

// ---------------------------------------------------------------- Enter

// What the editor's Enter reads of a buffer's language (`config.new_line`):
// whether it auto-indents, the language's own indentation patterns and its
// edit rules.
/** type NewLineConfig = {auto_indent: Boolean, indent: Json, edit_rules: Json[]} */

// How far back of the cursor the page hands Enter the text it holds (the
// editor's Enter reads the cursor's line up to this far, and the indenters
// the lines before it), and how far on.
const ENTER_BEFORE = 4096;
const ENTER_AFTER = 1000;

// What the editor's Enter does at byte `p` of buffer `b` (fresh-core
// `edit_rules`, `indent_heuristic`; the module's `new_line`): the bytes
// [`from`, `to`) it replaces with `text`, and where the caret goes. `alone`:
// the cursor has no selection and shares its line with no other, so the
// language's edit rules may rewrite the line; `syn`: the buffer's colours,
// whose strings and comments the indent rules do not read. The rules
// rewrite no line holding a byte that is part of no character: what they
// put back is text, and the byte would not come back as it was (the
// indenters put back only whitespace and line breaks).
/** function newLineIn(
 *   b: Buffer,
 *   p: Number,
 *   o: {
 *     alone: Boolean,
 *     config: NewLineConfig,
 *     syn: LineSyntax,
 *     tabSize: Number,
 *     useTabs: Boolean,
 *     autoClose: Boolean,
 *     lineEnding: String,
 *   },
 * ) => {from: Number, to: Number, text: String, caret: Number} */
export function newLineIn(b, p, o) {
  const L = b.held;
  const li = L.indexOf(p);
  const start = L.starts[L.indexOf(Math.max(L.start, p - ENTER_BEFORE))];
  const far = L.indexOf(Math.min(Math.max(L.start, L.heldEnd() - 1), p + ENTER_AFTER));
  const end = L.lineEnd(Math.max(li, far));
  // The strings' and comments' bytes, as ranges into the text.
  /** const literal: Number[][] */
  const literal = [];
  for (let q = start; q < end; q++) {
    const at = o.syn.categoryAt(q);
    if (!(at.kind === "category" && (at.key === "syntax.string" || at.key === "syntax.comment"))) continue;
    const last = literal.at(-1);
    if (last !== undefined && last[1] === q - start) last[1]++;
    else literal.push([q - start, q - start + 1]);
  }
  const call = {
    text: forModule(b.textRange(start, end) ?? ""),
    at: p - start,
    language: b.language,
    syntax: listOf(b.syntax).at(0) ?? null,
    alone: o.alone && !holdsBytes(L.lines[li]),
    edit_rules: o.config.edit_rules,
    auto_indent: o.config.auto_indent,
    indent: o.config.indent,
    literal,
    auto_close: o.autoClose,
    use_tabs: o.useTabs,
    tab_size: o.tabSize,
    line_ending: o.lineEnding,
  };
  const r = newLine(JSON.stringify(call));
  return { from: start + r.from, to: start + r.to, text: r.text, caret: start + r.caret };
}

// What the editor's Enter does in a text (the module's `new_line`): `call`,
// as JSON, gives the text and what `newLineIn` reads; the answer's offsets
// are into that text.
/** function newLine(call: String) => {from: Number, to: Number, text: String, caret: Number} */
export function newLine(call) {
  const w = moduleOf();
  return JSON.parse(withText(w, call, (q, n) => w.str(w.x.new_line(q, n))));
}

// ---------------------------------------------------------------- status bar

// A status-bar element's text as the editor words it (fresh-core
// `status_text`; the module's `status_text`): `call`, as JSON, names the
// element and gives the facts it shows.
/** function statusText(call: String) => String */
export function statusText(call) {
  const w = moduleOf();
  return JSON.parse(withText(w, call, (q, n) => w.str(w.x.status_text(q, n))));
}
