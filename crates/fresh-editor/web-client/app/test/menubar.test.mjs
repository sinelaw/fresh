// A plugin's row in the menu bar (`editor.addMenuItem`), as the editor
// adds one: placed after or before the row its `after` or `before` names
// (by the editor's action or the row's label), else at the end; checked
// and enabled by the editor's menu context keys its `checkbox` and `when`
// name, and refused when one names a key this client has no value for.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { MenuBar } from "../js/menubar.js";
import { menuItemOf } from "../js/editor_plugins.js";

// A menu bar over an editor whose every command is there (titled by its
// id), with the menu context `context` (a key it lacks: no value).
function menuBar(context) {
  const editor = {
    title: (id) => id,
    keyLabel: (_id) => [],
    run: (_id) => {},
    isOn: (_kind, _name) => false,
    menuContext: (k) => (Object.hasOwn(context, k) ? [context[k]] : []),
  };
  return new MenuBar(editor, { show: () => {}, close: () => {} }, { mark: () => {} });
}
// Menu `label`'s rows as the bar shows them.
const rowsOf = (bar, label) => bar.resolve(bar.menus.find((m) => m.label === label).items);
const labels = (bar, label) => rowsOf(bar, label).filter((r) => r.kind === "action").map((r) => r.label);
const rowNamed = (bar, menu, label) => rowsOf(bar, menu).find((r) => r.label === label);

// Plugin `p`'s handler `dock_toggle`, registered as its command.
const ACTIONS = new Map([["dock_toggle", "p.dock_toggle"]]);
// `addMenuItem` as editor_plugins.js answers it, on `bar`.
function addMenuItem(bar, opts) {
  for (const item of menuItemOf(opts, ACTIONS, (k) => bar.editor.menuContext(k))) {
    bar.insert(item.menu, item.submenu, item.row, item.next);
    return true;
  }
  return false;
}

test("a row goes after the row its `after` names, by the editor's action or by its label", () => {
  const bar = menuBar({});
  // The editor's action of the File Explorer row.
  addMenuItem(bar, { menu: "View", label: "Dock", action: "dock_toggle", after: "toggle_file_explorer" });
  let rows = labels(bar, "View");
  assert.equal(rows[rows.indexOf("File Explorer") + 1], "Dock");
  // A row's label.
  addMenuItem(bar, { menu: "View", label: "Dock 2", action: "dock_toggle", after: "Line Wrap" });
  rows = labels(bar, "View");
  assert.equal(rows[rows.indexOf("Line Wrap") + 1], "Dock 2");
});

test("a row goes before the row its `before` names; `after` wins over it; a name that matches none puts it at the end", () => {
  const bar = menuBar({});
  addMenuItem(bar, { menu: "View", label: "Before", action: "dock_toggle", before: "toggle_file_explorer" });
  let rows = labels(bar, "View");
  assert.equal(rows[rows.indexOf("File Explorer") - 1], "Before");
  // Both: `after` places it, as the editor's `into_parts` reads them.
  addMenuItem(bar, { menu: "View", label: "Both", action: "dock_toggle", after: "Line Wrap", before: "toggle_file_explorer" });
  rows = labels(bar, "View");
  assert.equal(rows[rows.indexOf("Line Wrap") + 1], "Both");
  // An `after` that names nothing: the end, even with a `before` that does.
  addMenuItem(bar, { menu: "View", label: "Last", action: "dock_toggle", after: "no_such_row", before: "Line Wrap" });
  rows = labels(bar, "View");
  assert.equal(rows.at(-1), "Last");
  // A submenu is named by its label.
  addMenuItem(bar, { menu: "View", label: "Ruled", action: "dock_toggle", before: "Rulers" });
  const all = rowsOf(bar, "View");
  assert.equal(all[all.findIndex((r) => r.kind === "submenu" && r.label === "Rulers") - 1].label, "Ruled");
});

test("rows that name the same `submenu` share it, made where the first asks to be", () => {
  const bar = menuBar({});
  const add = (label, place) => addMenuItem(bar, { menu: "View", submenu: "Markdown", label, action: "dock_toggle", ...place });
  add("Source", { after: "Line Wrap" });
  add("Contents", { after: "no_such_row" });
  add("Rendered", { after: "Source" });
  const rows = rowsOf(bar, "View");
  const at = rows.findIndex((r) => r.label === "Line Wrap") + 1;
  assert.equal(rows[at].kind, "submenu");
  assert.equal(rows[at].label, "Markdown");
  assert.deepEqual(rows[at].items.map((r) => r.label), ["Source", "Rendered", "Contents"]);
  // A row next to one in a submenu goes next to the submenu.
  addMenuItem(bar, { menu: "View", label: "Beside", action: "dock_toggle", after: "Rendered" });
  assert.equal(rowsOf(bar, "View")[at + 1].label, "Beside");
  // One submenu, and none of its rows in the menu itself.
  assert.equal(rows.filter((r) => r.label === "Markdown").length, 1);
  assert.equal(labels(bar, "View").includes("Source"), false);
});

test("a row's `checkbox` and `when` are the editor's menu context keys, read as the menu opens", () => {
  const context = { dock: false, has_selection: false };
  const bar = menuBar(context);
  addMenuItem(bar, { menu: "View", label: "Dock", action: "dock_toggle", checkbox: "dock", when: "has_selection" });
  let row = rowNamed(bar, "View", "Dock");
  assert.equal(row.checked, false);
  assert.equal(row.disabled, true);
  context.dock = true;
  context.has_selection = true;
  row = rowNamed(bar, "View", "Dock");
  assert.equal(row.checked, true);
  assert.equal(row.disabled, false);
  // A plain row: no check, always enabled.
  addMenuItem(bar, { menu: "View", label: "Plain", action: "dock_toggle" });
  row = rowNamed(bar, "View", "Plain");
  assert.equal(row.checked, null);
  assert.equal(row.disabled, false);
});

test("a key this client has no value for is refused, naming it", () => {
  const bar = menuBar({ dock: true });
  assert.throws(() => addMenuItem(bar, { menu: "View", label: "X", action: "dock_toggle", checkbox: "session_mode" }), /`checkbox`.*"session_mode"/);
  assert.throws(() => addMenuItem(bar, { menu: "View", label: "X", action: "dock_toggle", when: "lsp_available" }), /`when`.*"lsp_available"/);
  assert.throws(() => addMenuItem(bar, { menu: "View", label: "X", action: "dock_toggle", after: 3 }), /`after` is a string/);
  // Nothing was added.
  assert.equal(labels(bar, "View").includes("X"), false);
});

test("an action this client has no command for adds no row", () => {
  const bar = menuBar({});
  assert.equal(addMenuItem(bar, { menu: "View", label: "Nothing", action: "no_such_action" }), false);
  assert.equal(labels(bar, "View").includes("Nothing"), false);
});
