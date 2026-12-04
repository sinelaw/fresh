// Two panes of one text scrolled together, lined up in visual rows: each
// pane's rows per line as the layout draws them (js/rows.js `lineRows`,
// `rowsInto`), and the partner's top from them by the editor's own code
// (js/wasm.js `syncRows`: fresh-core `scroll_sync::partner_top`). A top
// inside the filler rows a comparison draws (rows.js places, layout.js
// `rowsFrom`).
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test, before } from "node:test";
import assert from "node:assert/strict";
import { wasmModule, laidOut, options } from "./support.mjs";
import { measuring, layoutOf, rowsFrom } from "../js/layout.js";
import { RowIndex, rowsDown, rowsUp, lineRows, rowsInto, textPlace } from "../js/rows.js";
import { syncRows } from "../js/wasm.js";
import { Lines, wholeText } from "../js/buffer.js";
import { Decor } from "../js/decor.js";
import { plainStyle } from "../js/paint.js";

let w;
before(async () => { w = await wasmModule(); });

test("a line's rows are the rows the layout draws for it, and a top's rows into its line are counted", () => {
  const text = ["short", "a long line of words that wraps onto several rows at this width", "", "end"].join("\n");
  const x = measuring(laidOut(w, text, true, 12));
  const rows = lineRows(x);
  assert.equal(rows.length, 4);
  assert.ok(rows[1] > 1, `the long line wraps: ${rows}`);
  const idx = new RowIndex();
  // Every row, walked down to from the top: the line the counts put it in,
  // that many rows into it.
  let first = 0;
  rows.forEach((n, li) => {
    for (let k = 0; k < n; k++) {
      const at = rowsDown(x, idx, 0, 0, first + k, false);
      assert.equal(at.moved, first + k);
      assert.equal(x.L.indexOf(at.top), li, `row ${first + k}`);
      assert.equal(rowsInto(x, at.top) + at.skip, k, `row ${first + k}`);
    }
    first += n;
  });
});

test("the partner's top is the editor's: the middle row lined up in the body, the ends pinned, either pane leading", () => {
  // A source of 100 one-row lines beside a document where each line takes
  // two rows; both 21 rows tall.
  const source = (top) => ({ rows: new Array(100).fill(1), top, height: 21 });
  const doc = (top) => ({ rows: new Array(100).fill(2), top, height: 21 });
  assert.equal(syncRows(w, source(50), doc(0), true, []), 110);
  assert.equal(syncRows(w, source(0), doc(110), false, []), 50);
  assert.equal(syncRows(w, source(0), doc(0), true, []), 0);
  assert.equal(syncRows(w, source(79), doc(0), true, []), 179);
  // Scrolled down from where the last sync left the pair: the partner
  // does not go back up.
  assert.equal(syncRows(w, source(51), doc(0), true, [[50, 150]]), 150);
});

// An unwrapped pane of `lines`, with `fill` empty virtual lines at line
// `at` (below it, or above it), as compare_files draws its filler rows.
function filled(lines, at, fill, above) {
  const L = new Lines(wholeText(lines.join("\n")));
  const d = new Decor(w);
  for (let k = 0; k < fill; k++) {
    d.addLine({ ns: "vline:fill", pos: L.starts[at], above, text: "", parts: [], style: plainStyle(null, null), when: "always", order: k, glyph: [] });
  }
  return measuring(layoutOf(L, d, options(false, 80)));
}
// The rows drawn from place (`top`, `skip`), at most `n`: each a text
// row's text, or null for a virtual row.
function drawn(x, top, skip, n) {
  return rowsFrom(x, top, skip, n, (li) => ({ at: x.L.starts[li], col: 0 }), Infinity).map((r) => (r.kind === "text" ? r.cells.map((c) => c.ch).join("") : null));
}
// The left file, and the right one: the same with three lines inserted
// after its line 2, which the left draws filler rows for.
const LEFT = Array.from({ length: 10 }, (_x, k) => `a${k}`);
const RIGHT = [...LEFT.slice(0, 3), "n0", "n1", "n2", ...LEFT.slice(3)];

test("a top can sit inside the filler rows below a line: drawn from there, and scrolled through a row at a time either way", () => {
  const x = filled(LEFT, 2, 3, false);
  const L = x.L;
  const idx = new RowIndex();
  assert.deepEqual(lineRows(x), [1, 1, 4, 1, 1, 1, 1, 1, 1, 1]);
  // Down a row at a time from the top: the fillers are the rows of line 2
  // after its text, drawn from it.
  const places = [];
  for (let row = 0; row < 13; row++) {
    const at = rowsDown(x, idx, 0, 0, row, false);
    assert.equal(at.moved, row);
    places.push([at.top, at.skip]);
  }
  assert.deepEqual(places.slice(2, 7), [[L.starts[2], 0], [L.starts[2], 1], [L.starts[2], 2], [L.starts[2], 3], [L.starts[3], 0]]);
  // Each drawn as the top: a filler first, then the rest of them, then line 3.
  assert.deepEqual(drawn(x, L.starts[2], 2, 4), [null, null, "a3", "a4"]);
  assert.deepEqual(drawn(x, L.starts[2], 0, 2), ["a2", null]);
  // A row at a time down and back up: each place in turn.
  for (let row = 1; row < 13; row++) {
    const [top, skip] = places[row];
    const down = rowsDown(x, idx, places[row - 1][0], places[row - 1][1], 1, false);
    assert.deepEqual([down.top, down.skip], [top, skip], `down to row ${row}`);
    const up = rowsUp(x, idx, top, skip, 1, false);
    assert.deepEqual([up.top, up.skip, up.moved], [...places[row - 1], 1], `up from row ${row}`);
  }
  // Counting text rows only, the fillers are passed over.
  const text = rowsDown(x, idx, L.starts[2], 0, 1, true);
  assert.deepEqual([text.top, text.skip], [L.starts[3], 0]);
  // From inside the fillers, the next text row is line 3's.
  assert.equal(rowsDown(x, idx, L.starts[2], 2, 0, true).top, L.starts[3]);

  // Fillers above the first line: its text row is drawn after them.
  const y = filled(LEFT, 0, 2, true);
  assert.equal(textPlace(y, 0), 2);
  assert.deepEqual(drawn(y, 0, 1, 3), [null, "a0", "a1"]);
  const back = rowsUp(y, idx, y.L.starts[1], 0, 2, false);
  assert.deepEqual([back.top, back.skip], [0, 1]);
});
