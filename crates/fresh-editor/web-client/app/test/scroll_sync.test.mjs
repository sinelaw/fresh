// Two panes of one text scrolled together, lined up in visual rows: each
// pane's rows per line as the layout draws them (js/rows.js `lineRows`,
// `rowsInto`), and the partner's top from them by the editor's own code
// (js/wasm.js `syncRows`: fresh-core `scroll_sync::partner_top`).
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test, before } from "node:test";
import assert from "node:assert/strict";
import { wasmModule, laidOut } from "./support.mjs";
import { measuring } from "../js/layout.js";
import { RowIndex, rowsDown, lineRows, rowsInto } from "../js/rows.js";
import { syncRows } from "../js/wasm.js";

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
      const at = rowsDown(x, idx, 0, first + k, false);
      assert.equal(at.moved, first + k);
      assert.equal(x.L.indexOf(at.top), li, `row ${first + k}`);
      assert.equal(rowsInto(x, at.top), k, `row ${first + k}`);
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
