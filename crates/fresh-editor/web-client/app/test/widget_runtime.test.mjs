// The page's widget runtime (js/widget_runtime.js) drawn on the tree
// library's memory backend: a plugin's spec drawn as controls, the keys
// routed as the editor routes a panel's (its mode's shortcuts, the focused
// control, the panel's own, its mode's other keys, then the editor), the
// events its plugin hears, and its mutations and commands; a board's
// columns of cards and its keys.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { WidgetRuntime } from "../js/widget_runtime.js";
import { Chrome } from "../js/chrome.js";
import { memoryBackend, blankEvent } from "../tree/memory.js";

// A runtime whose plugin events, editor keys and mode keys are kept: an
// entry is a string or `{text, inline?}`, a key named by its `key`.
function rig(modes = new Map()) {
  const heard = [];
  const editorKeys = [];
  const runtime = new WidgetRuntime({
    window: () => "ws-test",
    hear: (_plugin, e) => { heard.push([e.widget_key, e.event_type, e.payload]); },
    entries: (vs) => vs.map((v) => ({ text: typeof v === "string" ? v : String(v.text ?? ""), props: {}, style: null, inline: typeof v === "string" ? [] : v.inline ?? [] })),
    modeKeys: (mode) => modes.get(mode) ?? [],
    keyName: (e) => e.key,
    typed: (e) => (e.key.length === 1 && !e.ctrlKey ? e.key : ""),
    editorKey: (k) => { editorKeys.push(k); },
    textWidth: (t) => t.length * 0.6,
    picture: (h) => (h === 7 ? "blob:seven" : ""),
  });
  return { runtime, heard, editorKeys };
}

// `spec` mounted as a pane's panel in mode "m", drawn on a memory backend
// (drawn again at once whenever it is marked).
function pane(r, spec, extra = {}) {
  const p = r.runtime.mount("plug", 1, {
    bufferId: 1, autoFocusFirst: true, page: false, place: () => "pane", mode: () => "m",
    blurred: () => {}, cancelled: () => {}, ...extra,
  }, spec);
  const mem = memoryBackend();
  const c = new Chrome();
  c.attach(mem.backend, (b) => { p.view(b, c); });
  p.marks = [() => { c.flush(); }];
  c.flush();
  return { p, mem };
}

// The live nodes whose class has `cls`.
const live = (mem, cls) => mem.nodes().filter((n) => n.alive && n.parent >= 0 && n.cls.split(" ").includes(cls));
// A key pressed in the panel.
const press = (mem, key, extra = {}) => { assert.ok(mem.fire("wpanel", "keydown", { ...blankEvent(), key, ...extra })); };
// A node's property, as last set.
const prop = (n, k) => n.props.find((x) => x.key === k)?.value;

const form = {
  kind: "col",
  children: [
    { kind: "label", text: "Name" },
    { kind: "text", key: "name", value: "ab", label: "Name:" },
    { kind: "row", children: [{ kind: "button", key: "ok", label: "OK", intent: "primary" }, { kind: "button", key: "cancel", label: "Cancel" }] },
  ],
};

test("a spec is drawn as its controls, its focus on the first that takes it", () => {
  const { p, mem } = pane(rig(), form);
  assert.equal(p.focus, "name");
  assert.deepEqual(live(mem, "wlabel").map((n) => n.text), ["Name"]);
  assert.deepEqual(live(mem, "wbutton").map((n) => [n.text, n.cls]), [["OK", "wbutton primary"], ["Cancel", "wbutton normal"]]);
  assert.equal(prop(live(mem, "wfield")[0], "value"), "ab");
  assert.equal(live(mem, "wcaption")[0].text, "Name:");
});

test("a kind this client does not draw is refused, with what it was", () => {
  const r = rig();
  assert.throws(() => r.runtime.spec({ kind: "dualList" }), /"dualList" widget is not drawn/);
  assert.throws(() => r.runtime.spec({ kind: "button", label: 3 }), /label is not a string/);
});

test("a number cell steps with the arrows; a draft typed is committed by Enter or Tab, clamped, and given up by Esc or a blur", () => {
  const r = rig();
  const { p, mem } = pane(r, { kind: "col", children: [{ kind: "number", key: "size", value: 47, min: 6, max: 48, integer: true, label: "Size" }, { kind: "button", key: "ok", label: "OK" }] });
  assert.equal(p.focus, "size");
  const field = () => live(mem, "wfield")[0];
  const type = (value) => { assert.ok(mem.fire("wfield", "input", { ...blankEvent(), value })); };
  assert.equal(prop(field(), "value"), "47");
  press(mem, "Up");
  press(mem, "Right");
  assert.equal(prop(field(), "value"), "48");
  assert.deepEqual(r.heard, [["size", "change", { value: 48 }]], "a step past the bound changes nothing");
  press(mem, "Left");
  assert.deepEqual(r.heard.slice(1), [["size", "change", { value: 47 }]]);
  // Focused, its value is selected, so a digit typed (the field's to
  // type) replaces it; a letter is not the cell's.
  assert.ok(mem.fire("wfield", "focusin", blankEvent()));
  assert.equal(prop(field(), "select"), "true");
  let prevented = false;
  press(mem, "1", { preventDefault: () => { prevented = true; } });
  assert.equal(prevented, false, "the field types the digit");
  type("1");
  press(mem, "x", { preventDefault: () => { prevented = true; } });
  assert.ok(prevented, "a letter isn't typed into a draft");
  assert.equal(p.drafts.get("size"), "1");
  // A draft: the vertical keys are swallowed, Enter commits it, rounded.
  type("12.4");
  press(mem, "Up");
  press(mem, "Enter");
  assert.deepEqual(r.heard.slice(2), [["size", "change", { value: 12 }]]);
  assert.equal(prop(field(), "value"), "12");
  // Clamped; Tab commits and moves on.
  type("2");
  press(mem, "Tab");
  assert.deepEqual(r.heard.slice(3, 4), [["size", "change", { value: 6 }]]);
  assert.equal(p.focus, "ok");
  // Text that is no number, an empty field, Esc, or a blur: the value stays.
  p.focusOn("size", true);
  const before = r.heard.length;
  for (const end of [() => press(mem, "Enter"), () => press(mem, "Esc"), () => mem.fire("wfield", "blur", blankEvent())]) {
    type("");
    end();
    type("abc");
    end();
  }
  assert.deepEqual(r.heard.slice(before).filter(([k, t]) => k === "size" && t === "change"), []);
  assert.equal(prop(field(), "value"), "6");
  // The plugin's setNumber: clamped, any draft closed, unheard.
  type("30");
  r.runtime.mutate(p, { kind: "setNumber", widgetKey: "size", value: 99 });
  assert.equal(prop(field(), "value"), "48");
  assert.deepEqual(r.heard.slice(before).filter(([k, t]) => k === "size" && t === "change"), []);
});

test("an image is its picture, as wide as its column; without one, its rows blank; a focusable one takes the focus", () => {
  const r = rig();
  const { p, mem } = pane(r, { kind: "col", children: [{ kind: "image", key: "page", handle: 7, rows: 20, focusable: true }, { kind: "image", handle: 0, rows: 3 }] });
  assert.equal(p.focus, "page");
  const [shown, blank] = live(mem, "wimage");
  const img = shown.children.map((h) => mem.nodes()[h]).find((n) => n.type === "img");
  assert.equal(img?.attrs.find((a) => a.key === "src")?.value, "blob:seven");
  assert.equal(blank.styles.find((x) => x.key === "height")?.value, "calc(3 * var(--w-lh))");
});

test("Tab rounds the controls, the plugin hearing each move; Enter on a button activates it", () => {
  const r = rig();
  const { p, mem } = pane(r, form);
  press(mem, "Tab");
  assert.equal(p.focus, "ok");
  press(mem, "Enter");
  press(mem, "Tab");
  press(mem, "Tab");
  assert.equal(p.focus, "name", "Tab wraps");
  press(mem, "S-Tab");
  assert.deepEqual(r.heard, [
    ["ok", "focus", { previous: "name" }],
    ["ok", "activate", {}],
    ["cancel", "focus", { previous: "ok" }],
    ["name", "focus", { previous: "cancel" }],
    ["cancel", "focus", { previous: "name" }],
  ]);
});

test("a click on a button activates it, said to be a click", () => {
  const r = rig();
  const { mem } = pane(r, form);
  assert.ok(mem.fire("wbutton", "click", blankEvent()));
  assert.deepEqual(r.heard, [["ok", "activate", { via: "click" }]]);
});

test("a field's own keys are the browser's; its text and caret are heard as they change", () => {
  const r = rig();
  const { p, mem } = pane(r, form);
  let prevented = false;
  press(mem, "x", { preventDefault: () => { prevented = true; } });
  assert.equal(prevented, false, "typing is the field's");
  assert.ok(mem.fire("wfield", "input", { ...blankEvent(), value: "abé", caret: 3 }));
  assert.deepEqual(r.heard, [["name", "change", { value: "abé", cursorByte: 4 }]]);
  assert.deepEqual(p.fields.get("name"), { value: "abé", cursor: 4 });
});

test("a mode's shortcut comes before the focused control, its other keys after it, and a key none takes is the editor's", () => {
  const ran = [];
  const modes = new Map([["m", [
    { key: "Enter", run: () => { ran.push("shortcut"); }, shortcut: true, on: [] },
    { key: "C-k", run: () => { ran.push("C-k on ok"); }, shortcut: false, on: ["ok"] },
  ]]]);
  const r = rig(modes);
  const { mem } = pane(r, form);
  press(mem, "Enter");
  assert.deepEqual(ran, ["shortcut"]);
  press(mem, "C-k");
  assert.deepEqual(ran, ["shortcut"], "bound on another control");
  assert.deepEqual(r.editorKeys, ["C-k"]);
  press(mem, "Tab");
  press(mem, "C-k");
  assert.deepEqual(ran, ["shortcut", "C-k on ok"]);
});

const tree = {
  kind: "tree",
  key: "t",
  itemKeys: ["a", "a1", "b"],
  nodes: [{ text: "a", hasChildren: true }, { text: "a1", depth: 1 }, { text: "b" }],
};

test("a tree's keys move its selection among the rows shown, and unfold a parent", () => {
  const r = rig();
  const { p, mem } = pane(r, tree);
  assert.deepEqual(live(mem, "wtree-row").length, 2, "a1 is under a folded parent");
  press(mem, "Down");
  press(mem, "Right");
  assert.equal(live(mem, "wtree-row").length, 3);
  press(mem, "Down");
  press(mem, "Left");
  press(mem, "Enter");
  assert.equal(p.sel.get("t"), 0);
  assert.deepEqual(r.heard, [
    ["t", "select", { index: 0, key: "a" }],
    ["t", "expand", { index: 0, key: "a", expanded: true }],
    ["t", "select", { index: 1, key: "a1" }],
    ["t", "select", { index: 0, key: "a" }],
    ["t", "activate", { index: 0, key: "a" }],
  ]);
});

test("a mutation sets a widget's state unheard; a command types into the focused field", () => {
  const r = rig();
  const { p, mem } = pane(r, form);
  r.runtime.mutate(p, { kind: "setValue", widgetKey: "name", value: "hello" });
  assert.equal(prop(live(mem, "wfield")[0], "value"), "hello");
  assert.deepEqual(r.heard, []);
  r.runtime.command(p, { kind: "textInputChar", text: "!" });
  assert.deepEqual(r.heard, [["name", "change", { value: "hello!", cursorByte: 6 }]]);
  r.runtime.mutate(p, { kind: "setFocusKey", widgetKey: "cancel" });
  assert.equal(p.focus, "cancel");
  assert.equal(r.heard.length, 1, "the focus set by the plugin is not heard");
  assert.throws(() => r.runtime.mutate(p, { kind: "scrollBy", widgetKey: "name" }), /"scrollBy" is not a mutation/);
});

test("an update keeps the state of the widgets still there and the spec's values until touched", () => {
  const r = rig();
  const { p, mem } = pane(r, form);
  assert.ok(mem.fire("wfield", "input", { ...blankEvent(), value: "typed", caret: 5 }));
  p.update(r.runtime.spec({ kind: "col", children: [{ kind: "text", key: "name", value: "spec" }, { kind: "text", key: "other", value: "fresh" }] }));
  assert.deepEqual(live(mem, "wfield").map((n) => prop(n, "value")), ["typed", "fresh"]);
  p.update(r.runtime.spec({ kind: "col", children: [{ kind: "text", key: "other", value: "fresh2" }] }));
  assert.deepEqual(live(mem, "wfield").map((n) => prop(n, "value")), ["fresh2"]);
  assert.equal(p.fields.has("name"), false);
});

test("a page leaves the scrolling keys no control takes to the browser, which scrolls it", () => {
  const r = rig();
  const { p, mem } = pane(r, { kind: "col", children: [{ kind: "label", text: "Welcome" }] }, { page: true, autoFocusFirst: false });
  /** @type {String[]} */
  const prevented = [];
  for (const key of ["PageDown", "Up", "C-End", "a", "C-p"]) press(mem, key, { preventDefault: () => { prevented.push(key); } });
  assert.deepEqual(prevented, ["a", "C-p"]);
  assert.equal(prop(live(mem, "wpanel")[0], "scrollTop"), undefined, "the page sets no scroll of its own");
  // A character is the pane's; another key is the editor's.
  assert.deepEqual(r.editorKeys, ["C-p"]);
  assert.equal(p.focus, "");
});

test("a chord of the panel's mode is held key by key, and its command runs; a key that ends none goes on as any other", () => {
  const ran = [];
  const modes = new Map([["m", [
    { key: "z a", run: () => { ran.push("collapse_all"); }, shortcut: false, on: [] },
    { key: "q", run: () => { ran.push("quit"); }, shortcut: false, on: [] },
  ]]]);
  const r = rig(modes);
  const { p, mem } = pane(r, { kind: "row", children: [{ kind: "button", key: "save", label: "Save" }] });
  press(mem, "z");
  assert.equal(p.chord, "z");
  press(mem, "a");
  assert.deepEqual(ran, ["collapse_all"]);
  press(mem, "z");
  press(mem, "C-x");
  assert.equal(p.chord, "");
  assert.deepEqual(r.editorKeys, ["C-x"]);
  press(mem, "z");
  press(mem, "q");
  assert.deepEqual(ran, ["collapse_all", "quit"]);
});

// A board: "todo" [a, b, c], "empty" [] and "done" [d], the cards
// draggable unless `fixed`.
function boardSpec(fixed = false, cols = [["todo", ["a", "b", "c"]], ["empty", []], ["done", ["d"]]]) {
  return {
    kind: "board", key: "board",
    columns: cols.map(([key, cards]) => ({
      key, heading: { text: key.toUpperCase() }, ...(key === "empty" ? { emptyText: "Nothing yet" } : {}),
      cards: cards.map((c) => ({ key: c, lines: [{ text: `card ${c}` }, { text: "2 days" }], draggable: !fixed })),
    })),
  };
}
// The text under node `n`.
const textOf = (mem, n) => n.text + n.children.map((i) => textOf(mem, mem.nodes()[i])).join("");
// Each column's heading and what it draws.
const columns = (mem) => live(mem, "wboard-col").map((col) => {
  const under = (cls) => live(mem, cls).filter((n) => { for (let p = n.parent; p >= 0; p = mem.nodes()[p].parent) if (mem.nodes()[p] === col) return true; return false; });
  return [textOf(mem, under("wboard-head")[0]), [...under("wboard-card").map((n) => textOf(mem, n).split("2 days")[0] + (n.cls.includes("sel") ? "*" : "")), ...under("wboard-empty").map((n) => `(${n.text})`)]];
});

test("a board draws its columns side by side, each a heading and its cards; an empty one says so; the first card is the selection", () => {
  const { p, mem } = pane(rig(), boardSpec());
  assert.equal(p.focus, "board");
  assert.deepEqual(columns(mem), [["TODO", ["card a*", "card b", "card c"]], ["EMPTY", ["(Nothing yet)"]], ["DONE", ["card d"]]]);
});

test("a board's keys: ↑/↓, Home/End in a column, ←/→ to the next that has cards and back to the card left, Enter opens", () => {
  const r = rig();
  const { mem } = pane(r, boardSpec());
  for (const k of ["Down", "Right", "Left", "End", "Home", "Up", "Enter"]) press(mem, k);
  assert.deepEqual(r.heard, [
    ["board", "select", { key: "b", column: "todo" }],
    ["board", "select", { key: "d", column: "done" }],
    ["board", "select", { key: "b", column: "todo" }],
    ["board", "select", { key: "c", column: "todo" }],
    ["board", "select", { key: "a", column: "todo" }],
    ["board", "activate", { key: "a", column: "todo" }],
  ]);
  press(mem, "Left");
  assert.deepEqual(r.editorKeys, [], "a wall: the key goes on to the panel, which has nowhere else to go");
  assert.deepEqual(columns(mem)[0][1], ["card a*", "card b", "card c"]);
});

test("Shift+arrows ask the plugin to move a draggable card; the selection stays on the card where the plugin puts it", () => {
  const r = rig();
  const { p, mem } = pane(r, boardSpec());
  press(mem, "Down");
  press(mem, "S-Right");
  press(mem, "S-Up");
  press(mem, "S-Left");
  assert.deepEqual(r.heard.slice(1), [
    ["board", "move", { key: "b", from: "todo", to: "empty", index: 0 }],
    ["board", "move", { key: "b", from: "todo", to: "todo", index: 0 }],
  ], "into the empty column; no column left of the first");
  // The plugin makes the move and sends the board again.
  p.update(r.runtime.spec(boardSpec(false, [["todo", ["a", "c"]], ["empty", ["b"]], ["done", ["d"]]])));
  assert.deepEqual(columns(mem).map((c) => c[1]), [["card a", "card c"], ["card b*"], ["card d"]]);
  press(mem, "Right");
  assert.deepEqual(r.heard.at(-1), ["board", "select", { key: "d", column: "done" }]);
  // A card that cannot be dragged is not moved: the key goes on.
  const fr = rig();
  const f = pane(fr, boardSpec(true));
  press(f.mem, "S-Down");
  assert.deepEqual([fr.heard, fr.editorKeys], [[], ["S-Down"]]);
});

test("a click selects a card, which the plugin hears; a double click opens it; the plugin's setSelectedKey selects one unheard", () => {
  const r = rig();
  const { p, mem } = pane(r, boardSpec(true));
  press(mem, "End");
  assert.ok(mem.fire("wboard-card", "mousedown", blankEvent()));
  assert.ok(mem.fire("wboard-card", "dblclick", blankEvent()));
  assert.deepEqual(r.heard.slice(1), [["board", "select", { key: "a", column: "todo" }], ["board", "activate", { key: "a", column: "todo" }]]);
  r.runtime.mutate(p, { kind: "setSelectedKey", widgetKey: "board", key: "d" });
  assert.equal(r.heard.length, 3);
  assert.deepEqual(columns(mem)[2][1], ["card d*"]);
  press(mem, "Left");
  assert.deepEqual(r.heard.at(-1), ["board", "select", { key: "a", column: "todo" }]);
});

test("a board with no cards keeps the keys it would move with", () => {
  const r = rig();
  const { mem } = pane(r, boardSpec(false, [["todo", []], ["done", []]]));
  for (const k of ["Down", "Right", "S-Left", "End"]) press(mem, k);
  press(mem, "C-k");
  assert.deepEqual(r.editorKeys, ["C-k"]);
  assert.deepEqual(r.heard, []);
});

test("an entry's plain text around a styled part is all drawn, each piece its own span", () => {
  const bold = { fg: null, bg: null, bold: true, italic: false, underline: false, strike: false, mono: false, extendToLineEnd: false, reverse: false, url: null };
  const { mem } = pane(rig(), { kind: "raw", entries: [{ text: "one two three", inline: [{ start: 4, end: 7, style: bold }] }] });
  const [line] = live(mem, "wline");
  assert.equal(textOf(mem, line), "one two three");
  assert.deepEqual(line.children.map((i) => [mem.nodes()[i].text, mem.nodes()[i].attrs.find((a) => a.key === "style")?.value ?? ""]), [["one ", ""], ["two", "font-weight:bold;"], [" three", ""]]);
});

test("setChecked, setCheckedKeys and setRawEntries write into the spec, unheard, as the editor's do", () => {
  const r = rig();
  const { mem, p } = pane(r, {
    kind: "col",
    children: [
      { kind: "toggle", key: "case", label: "Case", checked: false },
      { kind: "tree", key: "t", itemKeys: ["a", "b"], nodes: [{ text: "a", checked: true }, { text: "b", checked: true }], checkable: true },
      { kind: "raw", key: "status", entries: ["old"] },
    ],
  });
  r.runtime.mutate(p, { kind: "setChecked", widgetKey: "case", checked: true });
  r.runtime.mutate(p, { kind: "setCheckedKeys", widgetKey: "t", checked: false, keys: ["b"] });
  r.runtime.mutate(p, { kind: "setRawEntries", widgetKey: "status", entries: ["2 matches", "1 file"] });
  assert.equal(prop(live(mem, "wtoggle").flatMap((n) => n.children.map((i) => mem.nodes()[i])).find((n) => n.type === "input"), "checked"), "true");
  assert.deepEqual(live(mem, "wtree-check").map((n) => prop(n, "checked")), ["true", "false"]);
  assert.deepEqual(live(mem, "wline").filter((n) => mem.nodes()[n.parent].cls === "wraw").map((n) => n.text), ["2 matches", "1 file"]);
  assert.deepEqual(r.heard, []);
});

test("a character typed before the page's focus has followed the panel's goes to the panel's field", () => {
  const r = rig();
  const { p, mem } = pane(r, { kind: "row", children: [{ kind: "text", key: "a", value: "" }, { kind: "text", key: "b", value: "" }] });
  r.runtime.mutate(p, { kind: "setFocusKey", widgetKey: "b" });
  // Its draw not yet made (it is in a browser until the next frame).
  p.focusNext = true;
  let prevented = false;
  press(mem, "w", { preventDefault: () => { prevented = true; } });
  assert.equal(prevented, true);
  assert.deepEqual(p.fields.get("b"), { value: "w", cursor: 1 });
});

test("a press that opens a popup leaves the page's focus to it; any other press moves it as the browser does", () => {
  const r = rig();
  const { mem } = pane(r, form);
  /** @type {String[]} */
  const prevented = [];
  const down = (label) => { assert.ok(mem.fire("wpanel", "mousedown", { ...blankEvent(), preventDefault: () => { prevented.push(label); } })); };
  down("plain press");
  // The plugin, hearing the press, mounts its menu as a popup, which takes the keyboard.
  const menu = r.runtime.mount("plug", 2, {
    bufferId: null, autoFocusFirst: true, page: false, place: () => "popup", mode: () => "",
    blurred: () => {}, cancelled: () => {},
  }, { kind: "col", children: [{ kind: "button", key: "visit", label: "Visit" }] });
  menu.takeKeyboard();
  down("press that opened the menu");
  assert.deepEqual(prevented, ["press that opened the menu"]);
  assert.deepEqual(r.runtime.keyboardOwner(), [menu]);
});
