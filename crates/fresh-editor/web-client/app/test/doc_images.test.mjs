// A document's images and drawings, and programs' pictures, as this client
// keeps them: an image line declared (`addDocumentLine`, checked as the
// editor checks a `DocumentLine`) keeps its file and text, a code block
// its program's drawing; a picture placed over a virtual line is shown at
// that line's place and goes with it; a picture whose file changed on
// disk is read again, the one read before shown meanwhile.
//
// Run (after building the WebAssembly module, see support.mjs):
//   node --test crates/fresh-editor/web-client/app/test/

import { test, before } from "node:test";
import assert from "node:assert/strict";
import { wasmModule } from "./support.mjs";
import { docLineOf } from "../js/editor_plugins.js";
import { Decor } from "../js/decor.js";
import { plainStyle } from "../js/paint.js";
import { bytesOf, typeOf, Pictures } from "../js/pictures.js";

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

// Pictures whose reads the test answers (`reads`, in order), in place of
// the server's.
class HeldPictures extends Pictures {
  constructor() {
    super("ws-1");
    /** The reads asked for: the file, and its answer. */
    this.reads = [];
  }
  read(path) { return new Promise((ok, fail) => { this.reads.push({ path, ok, fail }); }); }
}
const pic = (n) => ({ url: `blob:test-${n}`, width: n, height: n });
// Every answer given so far taken in.
const settled = () => new Promise((ok) => { setImmediate(ok); });

test("a picture whose file changed is read again as it is drawn, the one read before shown meanwhile", async () => {
  const p = new HeldPictures();
  let drawn = 0;
  const ready = () => { drawn++; };
  assert.deepEqual(p.of("/w/a.png", ready), []);
  p.reads[0].ok(pic(1));
  await settled();
  assert.equal(drawn, 1);
  assert.deepEqual(p.of("/w/a.png", ready), [pic(1)]);

  // Another file, or one never read: nothing changes.
  p.changed("/w/b.png");
  assert.deepEqual(p.of("/w/a.png", ready), [pic(1)]);
  assert.equal(p.reads.length, 1);

  // Changed: read when next drawn, not before, the old picture shown
  // until the new one is in.
  p.changed("/w/a.png");
  assert.equal(p.reads.length, 1);
  assert.deepEqual(p.of("/w/a.png", ready), [pic(1)]);
  assert.equal(p.reads.length, 2);
  assert.deepEqual(p.of("/w/a.png", ready), [pic(1)]);
  assert.equal(p.reads.length, 2, "asked again while it is read: read once");

  // Changed again while it was read: what that read found may be what
  // was there before, so it is read once more, that one shown meanwhile.
  p.changed("/w/a.png");
  p.reads[1].ok(pic(2));
  await settled();
  assert.equal(p.reads.length, 3);
  assert.equal(drawn, 1, "not drawn for a read already out of date");
  assert.deepEqual(p.of("/w/a.png", ready), [pic(2)]);
  p.reads[2].ok(pic(3));
  await settled();
  assert.equal(drawn, 2);
  assert.deepEqual(p.of("/w/a.png", ready), [pic(3)]);
});

test("a file that could not be read is tried again once it changes", async () => {
  const p = new HeldPictures();
  const ready = () => {};
  p.of("/w/gone.png", ready);
  p.reads[0].fail(new Error("no such file"));
  await settled();
  assert.deepEqual(p.of("/w/gone.png", ready), []);
  assert.match(p.why("/w/gone.png"), /no such file/);
  assert.equal(p.reads.length, 1);
  p.changed("/w/gone.png");
  assert.equal(p.why("/w/gone.png"), "");
  assert.deepEqual(p.of("/w/gone.png", ready), []);
  assert.equal(p.reads.length, 2);
  p.reads[1].ok(pic(4));
  await settled();
  assert.deepEqual(p.of("/w/gone.png", ready), [pic(4)]);
});
