// The editor's plugin API as this client answers it, where the answer is
// the client's own (not the server's): a virtual buffer's entries laid out
// by the editor's code, and overlay styles drawn.
//
// Run (after building the WebAssembly module, see support.mjs):
//   node --test crates/fresh-editor/web-client/app/test/

import { test, before } from "node:test";
import assert from "node:assert/strict";
import { wasmModule, options } from "./support.mjs";
import { normalizeEntries } from "../js/wasm.js";
import { virtualBuffer, Lines, wholeText } from "../js/buffer.js";
import { Decor } from "../js/decor.js";
import { layoutOf, blockRows, ignoreMark } from "../js/layout.js";
import { cssOf, linkAttrs, restyler, drawnOf, plainStyle, EMPTY } from "../js/paint.js";

/** let w: Wasm */
let w;
before(async () => { w = await wasmModule(); });

test("entries are laid out as the editor lays them: segments joined, truncated, padded, overlays in bytes", () => {
  const out = normalizeEntries(w, [
    { text: "ignored", segments: [{ text: "é", style: { bold: true } }, { text: "b" }], padToChars: 4, properties: { k: 1 } },
    { text: "abcdefgh", truncateToChars: 6 },
    { text: "xyz", inlineOverlays: [{ start: 1, end: 2, style: { italic: true }, unit: "char", properties: { at: "y" } }] },
    // Not an entry (no text): left out, as the editor leaves it out.
    { properties: {} },
  ]);
  assert.deepEqual(out.map((e) => e.text), ["éb  ", "abc...", "xyz"]);
  assert.deepEqual(out[0].properties, { k: 1 });
  assert.deepEqual(out[0].inlineOverlays.map((o) => [o.start, o.end, o.style.bold]), [[0, 2, true]]);
  assert.deepEqual(out[2].inlineOverlays.map((o) => [o.start, o.end, o.properties]), [[1, 2, { at: "y" }]]);
});

test("a virtual buffer's inline parts style their bytes and add their props there", () => {
  const style = plainStyle("syntax.keyword", null);
  const b = virtualBuffer("*t*", [
    { text: "abc\n", props: { line: 1 }, style: null, inline: [{ start: 1, end: 2, style, props: { part: true } }, { start: 3, end: 9, style, props: {} }] },
    { text: "de\n", props: {}, style, inline: [] },
  ], null, true, w, "ws-1");
  assert.equal(b.textRange(0, b.len), "abc\nde\n");
  const ranges = b.decor.overlaysIn(0, b.len).map((o) => [o.start, o.end]);
  // The second part is clamped to its entry; the second entry's own style.
  assert.deepEqual(ranges.sort((x, y) => x[0] - y[0]), [[1, 2], [3, 4], [4, 7]]);
  assert.deepEqual(b.propsAt(1), [{ line: 1 }, { part: true }]);
  assert.deepEqual(b.propsAt(0), [{ line: 1 }]);
});

test("a reversed style swaps the colours, the page's own where it has none; a url makes a link", () => {
  const reversed = { ...plainStyle(null, null), reverse: true };
  assert.match(cssOf(drawnOf(reversed)), /color:var\(--bg\);.*background:var\(--fg\);/);
  const linked = restyler({ ...plainStyle(null, null), url: "https://example.invalid/a?b=\"c\"" })(EMPTY);
  assert.equal(linkAttrs(linked), ' data-url="https://example.invalid/a?b=&quot;c&quot;" title="https://example.invalid/a?b=&quot;c&quot;"');
  assert.equal(linkAttrs(EMPTY), "");
});

test("a virtual line's gutter glyph is on its row; a text row has none", () => {
  const L = new Lines(wholeText("one\ntwo\n"));
  const d = new Decor(w);
  d.addLine({ ns: "vline:t", pos: 4, above: true, text: "removed", parts: [], style: plainStyle(null, null), when: "always", order: 0, glyph: [{ text: "-", color: "diff.removed" }] });
  const x = layoutOf(L, d, options(false, 80));
  const rows = [...blockRows(x, 1, L.starts[1], 0, Infinity, ignoreMark)];
  assert.deepEqual(rows.map((r) => [r.kind, r.glyph]), [["virtual", [{ text: "-", color: "diff.removed" }]], ["text", []]]);
});
