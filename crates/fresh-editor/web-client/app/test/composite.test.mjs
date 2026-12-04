// Composite buffers in this client: the frame the server answers (each
// pane's line laid out in cells by the editor's code) drawn as the
// editor's composite renderer draws it (composite.js), and a
// buffer group's panels laid out without those a plugin hides
// (`setBufferGroupPanelVisible`, splits.js).
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { frameHtml } from "../js/composite.js";
import { shownTree } from "../js/splits.js";

// A pane's line as the server lays it out: one cell per character (each
// one column, at its own UTF-16 index), `changed` the indices marked, the
// cursor on cell `cursor` (none: not on the line), padded to `room`.
const laid = (text, room, { changed = [], cursor = null } = {}) => ({
  cells: [...text].map((ch, i) => ({ text: ch, width: 1, at: i, changed: changed.includes(i), selected: false, cursor: i === cursor })),
  pad: room - text.length,
  pad_cursor: null,
});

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
    { kind: "context", lines: [0, 0], cells: [laid("one", 5), laid("one", 5)], selection: null },
    { kind: "modification", lines: [1, 1], cells: [laid("two", 5, { changed: [0, 1, 2] }), laid("TWO", 5, { changed: [1, 2], cursor: 0 })], selection: null },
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
  const html = frameHtml(frame(), 3, drawing(true));
  const changed = html.split("</div>")[2];
  assert.ok(changed.includes('<span style="background:var(--diff-remove-highlight-bg);">two</span>'));
  assert.ok(changed.includes('<span style="background:var(--diff-add-highlight-bg);">WO</span>'));
  assert.ok(changed.includes("background:var(--diff-modify-bg)"));
  // The cursor's row in the focused pane of the active split is on the
  // current line's colour.
  assert.ok(changed.includes('<span style="background:var(--current-line);">  </span>'));
});

test("the focused pane's label is drawn as the active tab", () => {
  const header = frameHtml(frame(), 1, drawing(true)).split("</div>")[0];
  assert.ok(header.includes('color:var(--tab-inactive-fg);background:var(--tab-inactive-bg);"> OLD'));
  assert.ok(header.includes('color:var(--tab-active-fg);background:var(--tab-active-bg);"> NEW'));
});

test("a padding row (no line in a pane) is blank in that pane", () => {
  const f = frame();
  f.visible = [{ kind: "addition", lines: [null, 0], cells: [null, laid("new", 5)], selection: null }];
  f.cursor_row = 5;
  assert.deepEqual(rowsOf(frameHtml(f, 2, drawing(true))).slice(1), ["        │ 1 new  "]);
});

test("a line its source no longer has is numbered and blank", () => {
  const f = frame();
  f.visible = [{ kind: "context", lines: [7, 7], cells: [null, laid("x", 5)], selection: null }];
  f.cursor_row = 5;
  assert.deepEqual(rowsOf(frameHtml(f, 2, drawing(true))).slice(1), [" 8      │ 8 x    "]);
});

test("a line's cells are drawn as the server laid them out: a tab's spaces, wide and combining characters in boxes of their columns", () => {
  const f = frame();
  f.panes = [{ label: "OLD", width: 13, left_column: 0 }, { label: "NEW", width: 13, left_column: 0 }];
  // "a\tb中é" (the é a combining accent), a tab four columns wide.
  const cell = (text, width, at) => ({ text, width, at, changed: false, selected: false, cursor: false });
  const line = {
    cells: [cell("a", 1, 0), cell(" ", 1, 1), cell(" ", 1, 1), cell(" ", 1, 1), cell("b", 1, 2), cell("中", 2, 3), cell("e\u0301", 1, 4)],
    pad: 2,
    pad_cursor: null,
  };
  f.visible = [{ kind: "context", lines: [0, 0], cells: [line, line], selection: null }];
  f.cursor_row = 5;
  const html = frameHtml(f, 2, drawing(true));
  const row = html.split("</div>")[1];
  assert.ok(row.includes('a   b<span class="cl w2">中</span><span class="cl w1">e\u0301</span>'));
  assert.equal(rowsOf(html)[1], " 1 a   b中e\u0301  │ 1 a   b中e\u0301  ");
});

test("a cell takes its syntax colour from the UTF-16 index of the character it shows", () => {
  const f = frame();
  const cell = (text, width, at) => ({ text, width, at, changed: false, selected: false, cursor: false });
  f.visible = [{ kind: "context", lines: [0, 0], cells: [{ cells: [cell("中", 2, 0), cell("x", 1, 1)], pad: 2, pad_cursor: null }, laid("y", 5)], selection: null }];
  f.cursor_row = 5;
  const d = { active: true, cw: 10, syntax: (pane) => (pane === 0 ? [{ s: 1, e: 2, style: { fg: "red", bg: null } }] : []) };
  assert.ok(frameHtml(f, 2, d).includes('<span style="color:red;">x</span>'));
});

test("the cursor past a line's end is drawn in the blank after it", () => {
  const f = frame();
  const line = laid("TWO", 5);
  line.pad_cursor = 1;
  f.visible[1].cells[1] = line;
  const row = frameHtml(f, 3, drawing(true)).split("</div>")[2];
  assert.ok(row.includes('<span style="background:var(--current-line);"> </span><span style="color:var(--bg);background:var(--fg);"> </span>'));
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
