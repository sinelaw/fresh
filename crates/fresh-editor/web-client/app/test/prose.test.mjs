// The page's markdown prose (js/prose.js): the blocks and runs a markdown
// text widget (code-tour's step) is drawn from.
import { test } from "node:test";
import assert from "node:assert/strict";
import { parseProse } from "../js/prose.js";

// Each run as its text, marked with how it is set.
const runs = (rs) => rs.map((r) => (r.br ? "<br>" : r.text) + (r.bold ? "{b}" : "") + (r.italic ? "{i}" : "") + (r.strike ? "{s}" : "") + (r.code ? "{c}" : "") + (r.href !== "" ? `{${r.href}}` : ""));

test("headings, and paragraphs whose lines join", () => {
  const [h, p] = parseProse("# Where it starts\n\nThe entry point\nbinds x and prints it.");
  assert.equal(h.kind, "heading");
  assert.equal(h.level, 1);
  assert.deepEqual(runs(h.runs), ["Where it starts"]);
  assert.equal(p.kind, "para");
  assert.deepEqual(runs(p.runs), ["The entry point ", "binds x and prints it."]);
});

test("bold, italic, struck, code and links, nested; escapes and code keep their characters", () => {
  const [p] = parseProse("**bold _both_** _it_ ~~gone~~ `a*b*` [docs](https://x.y) \\*not\\* snake_case_name");
  assert.deepEqual(runs(p.runs), ["bold {b}", "both{b}{i}", " ", "it{i}", " ", "gone{s}", " ", "a*b*{c}", " ", "docs{https://x.y}", " *not* snake_case_name"]);
  const [q] = parseProse("`\\*` stays");
  assert.deepEqual(runs(q.runs), ["\\*{c}", " stays"]);
});

test("a line ending in two spaces or a backslash breaks", () => {
  const [p] = parseProse("one  \ntwo\\\nthree");
  assert.deepEqual(runs(p.runs), ["one", "<br>", "two", "<br>", "three"]);
});

test("list items: their depth, number, check box, and text going on over the next lines", () => {
  const items = parseProse("- one\n  - two\n- [x] done\n- [ ] open\n3. third\ngoes on");
  assert.deepEqual(items.map((b) => [b.kind, b.depth, b.ordered, b.number, b.check, runs(b.runs).join("")]), [
    ["item", 0, false, 0, "", "one"],
    ["item", 1, false, 0, "", "two"],
    ["item", 0, false, 0, "done", "done"],
    ["item", 0, false, 0, "open", "open"],
    ["item", 0, true, 3, "", "third goes on"],
  ]);
});

test("quotes, fenced code, rules and tables", () => {
  const [quote, code, rule, table, after] = parseProse("> a\n> b\n\n```rust\nlet x = 1;\n\nlet y = 2;\n```\n---\n| a | b |\n|---|:-:|\n| `1` | 2 |\n\nafter");
  assert.equal(quote.kind, "quote");
  assert.deepEqual(runs(quote.runs), ["a ", "b"]);
  assert.equal(code.kind, "code");
  assert.equal(code.lang, "rust");
  assert.equal(code.code, "let x = 1;\n\nlet y = 2;");
  assert.equal(rule.kind, "rule");
  assert.equal(table.kind, "table");
  assert.deepEqual(table.rows.map((r) => r.map((c) => runs(c).join(""))), [["a", "b"], ["1{c}", "2"]]);
  assert.deepEqual(runs(after.runs), ["after"]);
});

test("a fence left open runs to the end; text with no markdown is one paragraph", () => {
  const [code] = parseProse("```\nunclosed\nstill code");
  assert.equal(code.code, "unclosed\nstill code");
  assert.deepEqual(parseProse("").length, 0);
  assert.deepEqual(parseProse("Plain words").map((b) => runs(b.runs)), [["Plain words"]]);
});
