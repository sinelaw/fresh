// The keymap: the editor's keys (as `keymap.get` sends them) read as this
// client's key names and run as its commands, the client's own keys only
// where the editor binds nothing, the user's over all; and the settings,
// the editor's and this browser's.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { webKey, webKeys, commandOf, bindingsOf, keyText, ACTIONS, actionOf } from "../js/keymap.js";
import { settingsOf, editorOf, localOf, changes, firstSkin, skinId, SHIPPED_THEME } from "../js/settings.js";

// A whole set of the editor's settings (its defaults).
const EDITOR_DEFAULTS = {
  keymap: "default", theme: "high-contrast", auto_close: true, auto_save: false, auto_save_seconds: 30,
  highlight_current_line: true, highlight_occurrences: true, highlight_brackets: true, rainbow_brackets: true,
  indentation_guide: "none", inlay_hints: true, rulers: [], page_width: 80, preview_tabs: true,
  explorer_hidden: false, explorer_ignored: false, skin: null,
};

// A binding as the server sends it.
const bound = (keys, action, args = {}) => ({ keys, action, args });

// Part of the editor's default keymap, in the server's order.
const DEFAULT = {
  keymap: "default",
  bindings: [
    bound("f1", "show_help"), bound("escape", "remove_secondary_cursors"), bound("left", "move_left"), bound("backtab", "dedent_selection"),
    bound("S-left", "select_left"), bound("C-space", "lsp_completion"), bound("C-'", "quick_open_files"), bound("C-/", "toggle_comment"),
    bound("C-c", "copy"), bound("C-o", "open"), bound("C-p", "quick_open"), bound("C-w", "select_word"), bound("C-x", "cut"),
    bound("M-f", "menu_open", { name: "File" }), bound("M-1", "jump_to_bookmark", { char: "1" }), bound("M-`", "open_terminal_in_dock"),
    bound("C-S-1", "set_bookmark", { char: "1" }), bound("C-S-left", "select_word_left"), bound("C-M-left", "search_replace_prev_match"),
    bound("C-M-n", "tour_next"), bound("M-f5", "compare_next_difference"),
  ],
};
// Part of Emacs: chords, and keys over the default's.
const EMACS = {
  keymap: "emacs",
  bindings: [
    bound("C-p", "move_up"), bound("C-w", "cut"), bound("C-y", "paste"), bound("M-x", "quick_open"), bound("M-S-<", "move_document_start"),
    bound("M-<", "move_document_start"), bound("C-x C-s", "save"), bound("C-x k", "close"), bound("M-g g", "goto_line"),
  ],
};

// No plugin actions registered, and two plugins' (handler -> command, as
// `registerCommand` registers them).
const NO_ACTIONS = new Map();
const PLUGIN_ACTIONS = new Map([["tour_next", "code-tour.tour_next"], ["compare_next_difference", "compare_files.compare_next_difference"]]);

test("the editor's keys are named as key presses are", () => {
  assert.deepEqual(webKey("C-S-left"), ["C-S-Left"]);
  assert.deepEqual(webKey("left"), ["Left"]);
  assert.deepEqual(webKey("f12"), ["F12"]);
  assert.deepEqual(webKey("S-f3"), ["S-F3"]);
  assert.deepEqual(webKey("escape"), ["Esc"]);
  assert.deepEqual(webKey("C-space"), ["C-Space"]);
  assert.deepEqual(webKey("backtab"), ["S-Tab"]);
  // A shifted character is named by the character; a shifted letter or
  // digit keeps Shift.
  assert.deepEqual(webKey("M-S-<"), ["M-<"]);
  assert.deepEqual(webKey("C-S-_"), ["C-_"]);
  assert.deepEqual(webKey("C-S-1"), ["C-S-1"]);
  assert.deepEqual(webKey("C-S-k"), ["C-S-k"]);
  assert.deepEqual(webKey("C--"), ["C--"]);
  assert.deepEqual(webKey("C-M-up"), ["C-M-Up"]);
  // Super is Ctrl's key in a browser: its bindings are left out, as are
  // keys a browser does not name.
  assert.deepEqual(webKey("Super-s"), []);
  assert.deepEqual(webKey("capslock"), []);
  assert.deepEqual(webKeys("C-x C-s"), ["C-x C-s"]);
  assert.deepEqual(webKeys("C-x Super-s"), []);
});

test("an action runs its command; one with no command runs nothing", () => {
  assert.deepEqual(commandOf(bound("save", "save"), NO_ACTIONS), ["file.save"]);
  assert.deepEqual(commandOf(bound("M-f", "menu_open", { name: "File" }), NO_ACTIONS), ["menu.file"]);
  assert.deepEqual(commandOf(bound("M-1", "jump_to_bookmark", { char: "1" }), NO_ACTIONS), ["bookmark.jump1"]);
  assert.deepEqual(commandOf(bound("f1", "show_help"), NO_ACTIONS), ["help.manual"]);
  assert.deepEqual(commandOf(bound("C-w", "select_word"), NO_ACTIONS), []);
  // A client command (`file.save`), by its part's name.
  for (const [action, command] of ACTIONS) assert.match(command, /^[a-z_-]+\.[a-zA-Z_]+$/, action);
});

test("an action that is not the editor's own runs the plugin command registered under that handler", () => {
  assert.deepEqual(commandOf(bound("C-M-n", "tour_next"), NO_ACTIONS), []);
  assert.deepEqual(commandOf(bound("C-M-n", "tour_next"), PLUGIN_ACTIONS), ["code-tour.tour_next"]);
  // The editor's own action wins over a handler of the same name.
  assert.deepEqual(commandOf(bound("C-s", "save"), new Map([["save", "p.save"]])), ["file.save"]);
  // Until the plugin registers it, its key runs nothing; then the
  // editor's keymap's key runs it, and it is the command's key.
  assert.equal(bindingsOf(DEFAULT, NO_ACTIONS, new Map()).byKey.get("C-M-n"), undefined);
  const b = bindingsOf(DEFAULT, PLUGIN_ACTIONS, new Map());
  assert.equal(b.byKey.get("C-M-n"), "code-tour.tour_next");
  assert.equal(b.byKey.get("M-F5"), "compare_files.compare_next_difference");
  assert.deepEqual(b.byCommand.get("code-tour.tour_next"), ["C-M-n"]);
  // A user binding in the editor's config is in its keymap the same way.
  const user = { keymap: "default", bindings: [bound("C-M-x", "compare_next_difference"), ...DEFAULT.bindings] };
  assert.equal(bindingsOf(user, PLUGIN_ACTIONS, new Map()).byKey.get("C-M-x"), "compare_files.compare_next_difference");
});

test("the default keymap's keys are the editor's", () => {
  const b = bindingsOf(DEFAULT, NO_ACTIONS, new Map());
  // Ctrl+W selects a word in the editor: nothing here, and not a tab's close.
  assert.equal(b.byKey.get("C-w"), undefined);
  assert.equal(b.byKey.get("C-p"), "palette.commands");
  assert.equal(b.byKey.get("C-o"), "palette.files");
  assert.equal(b.byKey.get("M-f"), "menu.file");
  assert.equal(b.byKey.get("S-Tab"), "edit.dedent");
  assert.equal(b.byKey.get("C-S-1"), "bookmark.set1");
  // The first key of a command is the one shown: Ctrl+' before Ctrl+O.
  assert.deepEqual(b.byCommand.get("palette.files"), ["C-'", "C-o"]);
  assert.deepEqual(keyText(b.byCommand.get("palette.files")?.[0] ?? ""), ["Ctrl+'"]);
  assert.deepEqual(keyText(b.byCommand.get("terminal.toggle")?.[0] ?? ""), ["Alt+`"]);
  // The clipboard's keys are left to the browser's events, and shown.
  assert.equal(b.byKey.get("C-c"), undefined);
  assert.deepEqual(b.byCommand.get("edit.copy"), ["C-c"]);
  // F1 is the editor's help: its manual, here as there.
  assert.equal(b.byKey.get("F1"), "help.manual");
  assert.equal(b.prefixes.size, 0);
});

test("the client's own keys are used where the editor binds nothing", () => {
  const plugins = new Map([["C-M-o", "orchestrator.switch"], ["F7", "compare_files.compare_next_difference"], ["C-S-m", "lsp.diagnostics"], ["C-M-Left", "select.shrink"], ["C-w", "view.closeTab"]]);
  const b = bindingsOf(DEFAULT, PLUGIN_ACTIONS, plugins);
  // A command of the client's own, on a free key.
  assert.equal(b.byKey.get("C-M-o"), "orchestrator.switch");
  assert.equal(b.byKey.get("C-S-m"), "lsp.diagnostics");
  assert.equal(b.byKey.get("C-M-t"), "skin.next");
  // A command the editor has an action for has the editor's keys only.
  assert.equal(b.byKey.get("F7"), undefined);
  assert.equal(b.byKey.get("C-w"), undefined);
  // A key the editor binds (to what this client has no command for) is not
  // the client's.
  assert.equal(b.byKey.get("C-M-Left"), undefined);
});

test("Emacs: its keys over the default's, and its chords", () => {
  const b = bindingsOf(EMACS, NO_ACTIONS, new Map());
  assert.equal(b.byKey.get("C-p"), "cursor.up");
  assert.equal(b.byKey.get("M-x"), "palette.commands");
  assert.equal(b.byKey.get("M-<"), "cursor.docStart");
  // Ctrl+W cuts and Ctrl+Y pastes there: through the commands, not the
  // browser's events.
  assert.equal(b.byKey.get("C-w"), "edit.cut");
  assert.equal(b.byKey.get("C-y"), "edit.paste");
  assert.equal(b.byKey.get("C-x C-s"), "file.save");
  assert.equal(b.byKey.get("M-g g"), "palette.line");
  assert.deepEqual([...b.prefixes].sort(), ["C-x", "M-g"]);
  assert.deepEqual(keyText("C-x C-s"), ["Ctrl+X Ctrl+S"]);
});

test("a key the page binds goes to the command's editor action, in the editor's configuration", () => {
  // Word end is the editor's move_word_end.
  assert.deepEqual(actionOf("cursor.wordEnd", NO_ACTIONS), ["move_word_end"]);
  // A plugin's command, its handler.
  for (const [handler, command] of PLUGIN_ACTIONS) assert.deepEqual(actionOf(command, PLUGIN_ACTIONS).length, 1, handler);
  // The page's own commands have none: nothing binds them.
  assert.deepEqual(actionOf("no.such.command", NO_ACTIONS), []);
});

test("settings: the editor's and this browser's", () => {
  const local = { show_whitespace: true, scroll_sync: false, zoom: 1.2 };
  const s = settingsOf({ ...EDITOR_DEFAULTS, keymap: "emacs", page_width: null }, local);
  assert.equal(s.keymap, "emacs");
  assert.equal(s.theme, "high-contrast");
  assert.equal(s.page_width, 0);
  assert.equal(s.flags.show_whitespace, true);
  assert.equal(s.flags.show_indent_guides, false);
  assert.equal(s.zoom, 1.2);
  // Nothing changed: nothing to write.
  const was = { ...EDITOR_DEFAULTS, keymap: "emacs", page_width: null };
  assert.deepEqual(changes(was, editorOf(s, was)), []);
  // A flag, the keymap and indentation guides changed: those are written,
  // each as the editor writes it.
  s.flags.auto_save = true;
  s.flags.show_indent_guides = true;
  s.keymap = "default";
  assert.deepEqual(changes(was, editorOf(s, was)), [
    { name: "keymap", json: "\"default\"" },
    { name: "auto_save", json: "true" },
    { name: "indentation_guide", json: "\"all\"" },
  ]);
  // The skin is the editor's configuration's (`web.skin`); the page never
  // writes the editor's theme, which stays the terminal's.
  assert.equal(s.skin, null);
  s.skin = "slate";
  s.theme = "skin/retro";
  assert.equal(editorOf(s, was).theme, "high-contrast");
  assert.deepEqual(changes(was, editorOf(s, was)).filter((c) => c.name === "skin"), [{ name: "skin", json: "\"slate\"" }]);
  assert.equal(settingsOf({ ...was, skin: "slate" }, localOf(s)).skin, "slate");
  // The editor's "active" guides stay so while guides are on.
  const active = { ...was, indentation_guide: "active" };
  assert.equal(editorOf(settingsOf(active, local), active).indentation_guide, "active");
});

test("an Alt+letter that typed a character is the letter only where the client binds that key (the switcher); Option's characters, dead keys and AltGr stay as typed", async () => {
  const { keyBound } = await import("../js/keyboard.js");
  const b = bindingsOf({ bindings: [
    { keys: "M-l", action: "to_lower_case", args: {}, when: "normal" },
    { keys: "M-e", action: "menu_open", args: { name: "Edit" }, when: "normal" },
    { keys: "C-M-n", action: "tour_next", args: {}, when: "normal" },
  ] }, new Map(), new Map());
  const bound = (k) => b.byKey.has(k) || b.prefixes.has(k);
  assert.equal(b.byKey.get("M-q"), "workspace.next");
  assert.equal(b.byKey.get("M-S-q"), "workspace.previous");
  // macOS's Option+Q types "œ": the switcher's key.
  assert.equal(keyBound("œ", "KeyQ", false, false, true, bound), "M-q");
  assert.equal(keyBound("Œ", "KeyQ", true, false, true, bound), "M-S-q");
  assert.equal(keyBound("q", "KeyQ", false, false, true, bound), "M-q");
  // A German Mac's Option+L types "@", not Alt+L's lower-casing.
  assert.equal(keyBound("@", "KeyL", false, false, true, bound), "M-@");
  // Option+E is a dead key (the accent of é), not the Edit menu.
  assert.equal(keyBound("Dead", "KeyE", false, false, true, bound), "M-Dead");
  // AltGr (Ctrl with Alt) on a Polish keyboard types "ń", not Ctrl+Alt+N.
  assert.equal(keyBound("ń", "KeyN", false, true, true, bound), "C-M-ń");
  // Without Alt a character typed is the character.
  assert.equal(keyBound("œ", "KeyQ", false, false, false, bound), "œ");
});

test("a configuration with no skin yet: the browser's old choice, or Classic for a theme of the user's own", () => {
  // Nothing chosen anywhere: nothing to keep (the default shows).
  assert.equal(firstSkin(null, SHIPPED_THEME), null);
  // A skin chosen in this browser moves to the configuration.
  assert.equal(firstSkin("slate", SHIPPED_THEME), "slate");
  assert.equal(firstSkin("bridge", "nord"), "bridge");
  // The plain look in a theme of the user's own is Classic now.
  assert.equal(firstSkin(null, "nord"), "classic");
  assert.equal(firstSkin("default", "gruvbox"), "classic");
  assert.equal(firstSkin("default", SHIPPED_THEME), "default");
  // Slate Light is Slate's light half.
  assert.equal(skinId("slate-light"), "slate");
  assert.equal(firstSkin("slate-light", SHIPPED_THEME), "slate");
  assert.equal(skinId("compact"), "compact");
});
