// The editor's own text operations, run by the page through its
// WebAssembly module (js/text_ops.js, from fresh-core): where they land is
// where the terminal editor's land for the same text.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test, before } from "node:test";
import assert from "node:assert/strict";
import { wasmModule } from "./support.mjs";
import { wordMotion, smartHome, dedentLen, backspaceOf, toggleComment, sortLines, newLine, statusText } from "../js/text_ops.js";
import { byteLen } from "../js/utf8.js";

before(async () => { await wasmModule(); });

// Word motion `motion` from the `|` in `marked`: the text with a `|` where
// it lands.
function moved(motion, marked) {
  const at = marked.indexOf("|");
  const before = marked.slice(0, at), after = marked.slice(at + 1);
  const to = wordMotion(motion, before, after, byteLen(before));
  const text = new TextEncoder().encode(before + after);
  const dec = new TextDecoder();
  return `${dec.decode(text.subarray(0, to))}|${dec.decode(text.subarray(to))}`;
}

test("Ctrl+Left and Ctrl+Right stop where the editor's do", () => {
  assert.equal(moved("start_left", "hello world|"), "hello |world");
  assert.equal(moved("start_left", "foo.bar|"), "foo.|bar");
  assert.equal(moved("start_left", "foo.|bar"), "foo|.bar");
  assert.equal(moved("start_right", "|hello world"), "hello |world");
  assert.equal(moved("start_right", "|  x"), "  |x");
  // Across a line break, as the editor's do.
  assert.equal(moved("start_left", "one\n|two"), "|one\ntwo");
});

test("word end is the editor's move_word_end, not the next word's start", () => {
  assert.equal(moved("end_right", "|hello world"), "hello| world");
  assert.equal(moved("end_right", "hello| world"), "hello world|");
  assert.equal(moved("end_right", "|...x"), "...|x");
});

test("word motions step over whole clusters", () => {
  assert.equal(moved("end_right", "foo| 👨‍👩‍👧 中文"), "foo 👨‍👩‍👧| 中文");
  assert.equal(moved("start_left", "foo 👨‍👩‍👧 中文|"), "foo 👨‍👩‍👧 |中文");
});

test("the word Select Word takes runs from its start to its end", () => {
  assert.equal(moved("word_start", "hello wo|rld"), "hello |world");
  assert.equal(moved("word_end", "hello |world"), "hello world|");
});

test("Home goes to the indentation, then the line's start, as the editor's smart home", () => {
  assert.equal(smartHome("    x = 1", 9, true, 7), 4);
  assert.equal(smartHome("    x = 1", 9, true, 4), 0);
  // A later row of a wrapped line: its start, then the row before's.
  assert.equal(smartHome("rest of it", 10, false, 3), 0);
  assert.equal(smartHome("rest of it", 10, false, 0), null);
});

test("dedent and Backspace in indentation take what the editor's take", () => {
  assert.equal(dedentLen("\t  x", 4), 1);
  assert.equal(dedentLen("      x", 4), 4);
  assert.deepEqual(backspaceOf("      ", 4, " ", "x"), { dedent: 4, pair: false });
  assert.deepEqual(backspaceOf("f(", 4, "(", ")"), { dedent: null, pair: true });
});

test("Toggle Comment comments every line unless all are, and uncomments them then", () => {
  const on = toggleComment("//", ["a\n", "  b\n"]);
  assert.equal(on.uncomment, false);
  assert.deepEqual(on.patches.map((p) => [p.line, p.at, p.delete, p.insert]), [[0, 0, 0, "// "], [1, 0, 0, "// "]]);
  const off = toggleComment("//", ["// a\n", "  //b\n"]);
  assert.equal(off.uncomment, true);
  assert.deepEqual(off.patches.map((p) => [p.line, p.at, p.delete]), [[0, 0, 3], [1, 2, 2]]);
});

test("Sort Lines sorts a selection's lines and keeps its final break", () => {
  assert.equal(sortLines("pear\napple\n", "\n"), "apple\npear\n");
  assert.equal(sortLines("apple\npear", "\n"), null);
});

// Enter at the `|` in `marked`, with the configuration given.
function entered(marked, more) {
  const at = marked.indexOf("|");
  const text = marked.slice(0, at) + marked.slice(at + 1);
  const call = { text, at: byteLen(marked.slice(0, at)), language: null, syntax: null, alone: true, edit_rules: [], auto_indent: true, indent: null, literal: [], auto_close: true, use_tabs: false, tab_size: 4, line_ending: "\n", ...more };
  return newLine(JSON.stringify(call));
}

test("Enter indents as the editor's tiers without a grammar do", () => {
  assert.deepEqual(entered("    if x {|", { language: "rust", syntax: "Rust" }), { from: 10, to: 10, text: "\n        ", caret: 19 });
  // A brace in a comment opens nothing.
  assert.equal(entered("x // {|", { language: "rust", syntax: "Rust", literal: [[2, 6]] }).text, "\n");
  // Without auto-indent, a bare break, in the file's own line ending.
  assert.equal(entered("  a|", { auto_indent: false, line_ending: "\r\n" }).text, "\r\n");
});

test("the status bar's elements read as the editor words them", () => {
  assert.equal(statusText(JSON.stringify({ element: "cursor", line: 2, before: "ab\u0301c", line_count: 9 })), "Ln 3, Col 4  ");
  assert.equal(statusText(JSON.stringify({ element: "cursor:compact", byte: 12 })), "12");
  assert.equal(statusText(JSON.stringify({ element: "diagnostics", errors: 1, warnings: 2, infos: 0 })), "E:1 W:2");
  assert.equal(statusText(JSON.stringify({ element: "clock", hour: 9, minute: 5 })), "09:05");
});
