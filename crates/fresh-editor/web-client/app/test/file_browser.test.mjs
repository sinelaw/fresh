// The file browser's prompt (js/file_browser.js): which keys, as the
// keymap names them (js/keyboard.js), go to the editor's browser on the
// server, and which the prompt's text field keeps for its own editing.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { browserKey } from "../js/file_browser.js";
import { keyNamed } from "../js/keyboard.js";

// The name of a key pressed: its key and code, and Shift, Ctrl and Alt.
const named = (key, code, shift = false, ctrl = false, alt = false) => keyNamed(key, code, shift, ctrl, alt);

test("the browser's keys go to the server: moving, paging, choosing, Tab, giving up, and the keys the field has no use for", () => {
  for (const [key, code] of [["ArrowUp", "ArrowUp"], ["ArrowDown", "ArrowDown"], ["PageUp", "PageUp"], ["PageDown", "PageDown"], ["Enter", "Enter"], ["Tab", "Tab"], ["Escape", "Escape"]]) {
    assert.equal(browserKey(named(key, code), "src"), true, key);
  }
  // With Alt or Ctrl, and not an editing key: the editor's keymap reads
  // it (a toggle bound there, hidden files, say).
  assert.equal(browserKey(named(".", "Period", false, false, true), ""), true);
  assert.equal(browserKey(named("h", "KeyH", false, true), ""), true);
});

test("a key that types is the text field's, and so are its editing keys", () => {
  assert.equal(browserKey(named("a", "KeyA"), ""), false);
  assert.equal(browserKey(named("A", "KeyA", true), ""), false);
  assert.equal(browserKey(named(" ", "Space"), "my"), false);
  assert.equal(browserKey(named("/", "Slash"), "src"), false);
  assert.equal(browserKey(named("1", "Digit1", true), ""), false);
  for (const [key, code, shift, ctrl] of [["ArrowLeft", "ArrowLeft", false, false], ["ArrowRight", "ArrowRight", true, false], ["Home", "Home", false, false], ["End", "End", true, false], ["Delete", "Delete", false, false], ["a", "KeyA", false, true], ["v", "KeyV", false, true], ["z", "KeyZ", false, true], ["Backspace", "Backspace", false, true]]) {
    assert.equal(browserKey(named(key, code, shift, ctrl), "src"), false, `${key} ${shift} ${ctrl}`);
  }
});

test("Backspace edits the text while there is some; with none, it goes up a folder", () => {
  assert.equal(browserKey(named("Backspace", "Backspace"), "sr"), false);
  assert.equal(browserKey(named("Backspace", "Backspace"), ""), true);
});

test("a capital letter is named as the shifted letter, with Shift held or not (Caps Lock)", () => {
  assert.equal(named("W", "KeyW", true), "S-w");
  assert.equal(named("W", "KeyW"), "S-w");
  assert.equal(named("w", "KeyW"), "w");
});
