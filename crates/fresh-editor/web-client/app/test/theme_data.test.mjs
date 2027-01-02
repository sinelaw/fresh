// A theme as the plugins read it (js/theme_data.js): the server's
// "#rrggbb" colours back as the editor's [r, g, b], and a syntax key's
// colour and attributes, as `getHighlights` gives them.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { themeDataOf, syntaxStyle } from "../js/theme_data.js";

const server = {
  name: "dark",
  editor: { bg: "#1e1e1e", fg: "#d4d4d4" },
  syntax: { keyword: "#569cd6", comment: { color: "#6a9955", modifier: ["italic"] }, type: { color: "#4EC9B0", modifier: ["Bold"] } },
};

test("a theme's colours are the editor's [r, g, b], its other values as they were", () => {
  const data = themeDataOf(JSON.stringify(server));
  assert.deepEqual(JSON.parse(JSON.stringify(data)), {
    name: "dark",
    editor: { bg: [30, 30, 30], fg: [212, 212, 212] },
    syntax: { keyword: [86, 156, 214], comment: { color: [106, 153, 85], modifier: ["italic"] }, type: { color: [78, 201, 176], modifier: ["Bold"] } },
  });
});

test("a syntax key is its colour and attributes; one the theme lacks, the fallback", () => {
  const data = themeDataOf(JSON.stringify(server));
  assert.deepEqual(syntaxStyle(data, "syntax.keyword", [0, 0, 0]), { color: [86, 156, 214], bold: false, italic: false });
  assert.deepEqual(syntaxStyle(data, "syntax.comment", [0, 0, 0]), { color: [106, 153, 85], bold: false, italic: true });
  assert.deepEqual(syntaxStyle(data, "syntax.type", [0, 0, 0]), { color: [78, 201, 176], bold: true, italic: false });
  assert.deepEqual(syntaxStyle(data, "editor.fg", [0, 0, 0]).color, [212, 212, 212]);
  assert.deepEqual(syntaxStyle(data, "syntax.string", [1, 2, 3]), { color: [1, 2, 3], bold: false, italic: false });
  assert.deepEqual(syntaxStyle(null, "syntax.keyword", [1, 2, 3]).color, [1, 2, 3]);
});
