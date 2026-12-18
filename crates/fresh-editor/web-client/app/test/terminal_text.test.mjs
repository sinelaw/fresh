// A terminal's text as the plugins read it (`getTerminalScreens`, from
// js/terminal.js): its rows' cells as lines, a wrapped row joined to the
// one before, each line also in its colours as SGR codes, the way a
// terminal's backing file holds them.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { cellSgr, screenText } from "../js/terminal.js";

// A cell as xterm.js reads one: `fg` a palette index, or 0xRRGGBB with `rgb`.
function cell({ fg = -1, rgb = false, bold = 0, italic = 0 } = {}) {
  return {
    getChars: () => "x", getWidth: () => 1,
    isFgRGB: () => rgb, isFgPalette: () => !rgb && fg >= 0, getFgColor: () => (fg < 0 ? 0 : fg),
    isBgRGB: () => false, isBgPalette: () => false, getBgColor: () => 0,
    isBold: () => bold, isDim: () => 0, isItalic: () => italic, isUnderline: () => 0, isInverse: () => 0,
  };
}

test("a cell's SGR: its attributes, then its colour as the terminal named it", () => {
  assert.equal(cellSgr(cell()), "0");
  assert.equal(cellSgr(cell({ fg: 1, bold: 1 })), "0;1;31");
  assert.equal(cellSgr(cell({ fg: 9 })), "0;91");
  assert.equal(cellSgr(cell({ fg: 208, italic: 1 })), "0;3;38;5;208");
  assert.equal(cellSgr(cell({ fg: 0x12ab34, rgb: true })), "0;38;2;18;171;52");
});

test("rows are lines, a wrapped one joined to the one before, blank ends left off; colours as SGR", () => {
  const c = (text, sgr = "0") => ({ text, sgr });
  const { lines, styled } = screenText([
    { wrapped: false, cells: [c("$"), c(" "), c("l"), c("s")] },
    { wrapped: false, cells: [c("a", "0;31"), c("b", "0;31"), c(" "), c("c")] },
    { wrapped: true, cells: [c("d"), c(" "), c(" ")] },
    { wrapped: false, cells: [c(" "), c(" ")] },
  ]);
  assert.deepEqual(lines, ["$ ls", "ab cd", ""]);
  assert.deepEqual(styled, ["$ ls", "\x1b[0;31mab\x1b[0m cd", ""]);
});
