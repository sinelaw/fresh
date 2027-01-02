// A workspace file handed to the browser (js/hand_over.js): a PDF or a
// picture is shown in a tab, anything else (a page above all, which would
// run as this page) is downloaded, under its own name.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { shownType, fileName } from "../js/hand_over.js";

test("a PDF or a picture is shown; a page, an SVG or anything else is downloaded", () => {
  assert.equal(shownType("/w/doc.pdf"), "application/pdf");
  assert.equal(shownType("/w/PIC.PNG"), "image/png");
  for (const p of ["/w/doc.html", "/w/doc.htm", "/w/a.svg", "/w/main.rs", "/w/noext", "/w.d/x"]) assert.equal(shownType(p), "", p);
});

test("a file is downloaded under its own name", () => {
  assert.equal(fileName("/home/u/proj/notes.txt.pdf"), "notes.txt.pdf");
  assert.equal(fileName("C:\\u\\doc.html"), "doc.html");
});
