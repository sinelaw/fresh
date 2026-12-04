// A document's images and drawings, and programs' pictures, as this client
// keeps them: an image line declared (`addDocumentLine`, checked as the
// editor checks a `DocumentLine`) keeps its file and text, a code block
// its program's drawing; a picture placed over a virtual line is shown at
// that line's place and goes with it.
//
// Run (after building the WebAssembly module, see support.mjs):
//   node --test crates/fresh-editor/web-client/app/test/

import { test, before } from "node:test";
import assert from "node:assert/strict";
import { wasmModule } from "./support.mjs";
import { docLineOf } from "../js/editor_plugins.js";
import { Decor } from "../js/decor.js";
import { plainStyle } from "../js/paint.js";
import { bytesOf, typeOf } from "../js/pictures.js";

/** let w: Wasm */
let w;
before(async () => { w = await wasmModule(); });

test("an image line keeps its file and text, its markup naming it", () => {
  const text = "![a cat](cat.png)";
  const line = docLineOf({ kind: "image", src: "/w/cat.png", alt: "a cat", markup: [{ start: 0, end: text.length, text: "Image: a cat — cat.png" }] });
  assert.equal(line.kind, "image");
  assert.equal(line.src, "/w/cat.png");
  assert.equal(line.alt, "a cat");
  assert.deepEqual(line.drawing, []);
  assert.deepEqual(line.markup, [{ start: 0, end: text.length, text: "Image: a cat — cat.png" }]);
  // Without a file (a URL): none, its line drawn as text.
  assert.equal(docLineOf({ kind: "image", alt: "remote" }).src, "");

  const d = new Decor(w);
  d.addDocLine("doc", 10, line);
  const [kept] = d.docLineAt(10);
  assert.equal(kept.kind, "image");
  assert.equal(kept.src, "/w/cat.png");
  assert.equal(kept.alt, "a cat");
  assert.deepEqual(kept.markup, [{ start: 0, end: text.length, text: "Image: a cat — cat.png" }]);
});

test("a code block's drawing keeps its title and rows, their overlays as parts", () => {
  const line = docLineOf({
    kind: "code",
    lang: "mermaid",
    drawing: { title: "mermaid · mmdc", rows: [{ text: "┌──┐", overlays: [{ start: 0, end: 3, fg: [255, 0, 0], bold: true }] }, { text: "└──┘" }] },
  });
  assert.equal(line.drawing.length, 1);
  const [drawing] = line.drawing;
  assert.equal(drawing.title, "mermaid · mmdc");
  assert.deepEqual(drawing.rows.map((r) => r.text), ["┌──┐", "└──┘"]);
  assert.ok(drawing.rows[0].parts.length > 0, "the overlay styles its row");
  assert.deepEqual(drawing.rows[1].parts, []);

  const d = new Decor(w);
  d.addDocLine("doc", 0, line);
  assert.deepEqual(d.docLineAt(0)[0].drawing, line.drawing);
});

test("a malformed image or drawing is refused, naming the call", () => {
  const refused = (v, what) => assert.throws(() => docLineOf(v), (e) => e instanceof Error && e.message.startsWith("addDocumentLine:") && e.message.includes(what));
  refused({ kind: "image", src: 7 }, "src");
  refused({ kind: "picture" }, "kind");
  refused({ kind: "code", drawing: { rows: [] } }, "title");
  refused({ kind: "code", drawing: { title: "t", rows: [{ text: "x", wide: true }] } }, "wide");
  refused({ kind: "code", drawing: { title: "t", rows: [{ text: "x", overlays: [{ start: 0, end: 1, fg: [1, 2] }] }] } }, "colour");
});

test("an image's type is by its extension, its bytes from base64", () => {
  assert.equal(typeOf("/w/a.PNG"), "image/png");
  assert.equal(typeOf("/w/b.jpeg"), "image/jpeg");
  assert.equal(typeOf("/w/c.svg"), "");
  assert.equal(typeOf("/w/noext"), "");
  assert.deepEqual([...bytesOf("iVBORw==")], [0x89, 0x50, 0x4e, 0x47]);
});

test("a picture is shown at its line's place, and goes when its line is cleared", () => {
  const d = new Decor(w);
  const blank = (row) => ({ ns: "vline:pic", pos: 4, above: false, text: "", parts: [], style: plainStyle(null, null), when: "always", order: -2147483648 + row, glyph: [] });
  const first = d.addLine(blank(0));
  d.addLine(blank(1));
  const picture = { url: "blob:x", cols: 4, rows: 2, overLine: false, compose: false };
  d.placePicture(first, picture);
  assert.deepEqual(d.picturesShown(), [{ pos: 4, picture }]);
  // On a line that is not there: not placed.
  d.placePicture(first + 1000, picture);
  assert.equal(d.picturesShown().length, 1);
  d.clearNamespace("vline:pic");
  assert.deepEqual(d.picturesShown(), []);
});
