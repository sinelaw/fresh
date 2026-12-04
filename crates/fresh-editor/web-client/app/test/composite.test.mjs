// Composite buffers in this client: the frame the server answers drawn
// as the editor's composite renderer draws it (composite.js), and a
// buffer group's panels laid out without those a plugin hides
// (`setBufferGroupPanelVisible`, splits.js).
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { frameHtml } from "../js/composite.js";
import { shownTree } from "../js/splits.js";

// A two-pane frame of a one-line change: "two" made "TWO" under an
// unchanged "one", the cursor at the start of the new line.
const frame = () => ({
  rows: 2,
  scroll_row: 0,
  cursor_row: 1,
  cursor_column: 0,
  focused_pane: 1,
  panes: [
    { label: "OLD", width: 8, left_column: 0 },
    { label: "NEW", width: 8, left_column: 0 },
  ],
  separator_width: 1,
  gutter_width: 3,
  visible: [
    { kind: "context", lines: [0, 0], texts: ["one", "one"], inline: [[], []], selection: null },
    { kind: "modification", lines: [1, 1], texts: ["two", "TWO"], inline: [[[0, 3]], [[1, 3]]], selection: null },
  ],
  cursor_lines: [1, 1],
  consumed: true,
  action: null,
  copied: null,
  no_hunk: false,
});
const drawing = (active) => ({ active, cw: 10, syntax: () => [] });

// Each row of drawn HTML as the text it shows.
const rowsOf = (html) => html.split("</div>").filter((r) => r !== "").map((r) => r.replace(/<[^>]*>/g, ""));

test("a frame is drawn as a header of labels, numbered rows with a separator, and ~ past its end", () => {
  const rows = rowsOf(frameHtml(frame(), 5, drawing(true)));
  assert.deepEqual(rows, [
    " OLD    │ NEW    ",
    " 1 one  │ 1 one  ",
    " 2 two  │ 2 TWO  ",
    "~       │~       ",
    "~       │~       ",
  ]);
});

test("each pane is as wide as the server laid it out", () => {
  const html = frameHtml(frame(), 2, drawing(true));
  assert.equal((html.match(/class="cpane" style="width:80px"/g) ?? []).length, 4);
});

test("the cursor's cell is reversed in the focused pane, and only where the split is active", () => {
  const cursor = '<span style="color:var(--bg);background:var(--fg);">T</span>';
  assert.ok(frameHtml(frame(), 3, drawing(true)).includes(cursor));
  assert.ok(!frameHtml(frame(), 3, drawing(false)).includes("background:var(--fg)"));
});

test("a changed row is on its diff colour with its changed characters marked in each pane", () => {
  const html = frameHtml(frame(), 3, drawing(false));
  const changed = html.split("</div>")[2];
  assert.ok(changed.includes('<span style="background:var(--diff-remove-highlight-bg);">two</span>'));
  assert.ok(changed.includes('<span style="background:var(--diff-add-highlight-bg);">WO</span>'));
  assert.ok(changed.includes("background:var(--diff-modify-bg)"));
  // The cursor's row in the focused pane is on the current line's colour.
  assert.ok(changed.includes('<span style="background:var(--current-line);">T</span>'));
});

test("the focused pane's label is drawn as the active tab", () => {
  const header = frameHtml(frame(), 1, drawing(true)).split("</div>")[0];
  assert.ok(header.includes('color:var(--tab-inactive-fg);background:var(--tab-inactive-bg);"> OLD'));
  assert.ok(header.includes('color:var(--tab-active-fg);background:var(--tab-active-bg);"> NEW'));
});

test("a padding row (no line in a pane) is blank in that pane", () => {
  const f = frame();
  f.visible = [{ kind: "addition", lines: [null, 0], texts: [null, "new"], inline: [[], []], selection: null }];
  f.cursor_row = 5;
  assert.deepEqual(rowsOf(frameHtml(f, 2, drawing(true))).slice(1), ["        │ 1 new  "]);
});

test("a line is drawn from its pane's first shown column", () => {
  const f = frame();
  f.panes[0].left_column = 1;
  f.cursor_row = 5;
  assert.equal(rowsOf(frameHtml(f, 2, drawing(true)))[1], " 1 ne   │ 1 one  ");
});

// Panels as splits.js lays them out: a tree of splits of panes.
const leaf = (name) => ({ kind: "pane", pane: name });
const split = (dir, size, a, b) => ({ kind: "split", fork: { dir, size, a, b } });

test("a group with no hidden panel is laid out as it is", () => {
  const tree = split("h", 0.3, leaf("files"), leaf("diff"));
  assert.equal(shownTree({ tree, hidden: [] }), tree);
});

test("a hidden panel's neighbour takes its place, the other splits kept", () => {
  const inner = split("v", 0.5, leaf("b"), leaf("c"));
  const tree = split("h", 0.3, leaf("a"), inner);
  assert.equal(shownTree({ tree, hidden: ["a"] }), inner);
  assert.deepEqual(shownTree({ tree, hidden: ["b"] }), split("h", 0.3, leaf("a"), leaf("c")));
  assert.deepEqual(shownTree({ tree, hidden: ["b", "c"] }), leaf("a"));
});

test("a group with every panel hidden is laid out whole", () => {
  const tree = split("h", 0.3, leaf("a"), leaf("b"));
  assert.equal(shownTree({ tree, hidden: ["a", "b"] }), tree);
});
