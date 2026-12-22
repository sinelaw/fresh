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
    picture: (h) => (h === 7 ? [{ url: "blob:seven", cols: 10, rows: 4, placed: false }] : []),
    words: (k) => ({ "settings.dual_list_available": "Available", "settings.dual_list_included": "Included" })[k] ?? k,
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

test("a field elided at its head shows its value's end until it is focused, and again at each new width", () => {
  const r = rig();
  const spec = { kind: "col", children: [
    { kind: "button", key: "ok", label: "OK" },
    { kind: "text", key: "path", value: "/a/long/way/down/to/the/file.html", elide: "head" },
    { kind: "text", key: "plain", value: "/also/long/but/not/elided.txt" },
  ] };
  const { p, mem } = pane(r, spec);
  assert.equal(p.focus, "ok");
  const [path, plain] = live(mem, "wfield");
  const at = () => Number(prop(path, "scrollLeft"));
  assert.ok(at() >= 2 ** 30, "scrolled to its end");
  assert.equal(prop(plain, "scrollLeft"), undefined, "a field not elided keeps its start");
  // Laid out at another width: scrolled to its end again (a new value, so
  // it is set again).
  const before = prop(path, "scrollLeft");
  assert.ok(mem.fire("wfield", "resize", blankEvent()));
  assert.notEqual(prop(path, "scrollLeft"), before);
  // A new value (the plugin's) is scrolled to its end too: setting it undid
  // the scroll.
  const was = prop(path, "scrollLeft");
  r.runtime.mutate(p, { kind: "setValue", widgetKey: "path", value: "/a/long/way/down/to/the/file.pdf" });
  assert.notEqual(prop(live(mem, "wfield")[0], "scrollLeft"), was);
  // Left (the browser scrolls a field back to its start then): to its end
  // again.
  const left = prop(live(mem, "wfield")[0], "scrollLeft");
  assert.ok(mem.fire("wfield", "blur", blankEvent()));
  assert.notEqual(prop(live(mem, "wfield")[0], "scrollLeft"), left);
  // Focused, it is the user's to scroll: a new width moves it no more.
  p.focusOn("path", true);
  const focused = prop(live(mem, "wfield")[0], "scrollLeft");
  mem.fire("wfield", "resize", blankEvent());
  assert.equal(prop(live(mem, "wfield")[0], "scrollLeft"), focused);
});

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
  assert.throws(() => r.runtime.spec({ kind: "windowEmbed" }), /"windowEmbed" widget is not drawn/);
  assert.throws(() => r.runtime.spec({ kind: "button", label: 3 }), /label is not a string/);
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

// A number, as Export's font size: between a − and a +, stepped by them
// and the arrows, edited in place in the browser's own field.
const sizeForm = {
  kind: "col",
  children: [
    { kind: "number", key: "size", value: 47, min: 6, max: 48, step: 1, integer: true, label: "Size" },
    { kind: "button", key: "ok", label: "OK" },
  ],
};

test("a number is drawn as its value between steppers, both on within its bounds", () => {
  const { mem } = pane(rig(), sizeForm);
  const field = live(mem, "wnumber")[0];
  assert.equal(field.cls, "wnumber focused");
  assert.deepEqual(live(mem, "wstep").map((n) => n.text), ["−", "+"]);
  assert.equal(prop(live(mem, "wfield")[0], "value"), "47");
  assert.equal(prop(live(mem, "wfield")[0], "readOnly"), "true");
  assert.deepEqual(live(mem, "wstep").map((n) => prop(n, "disabled")), ["false", "false"]);
});

test("the arrows and the steppers step a number, each move heard, none past its bound", () => {
  const r = rig();
  const { mem } = pane(r, sizeForm);
  press(mem, "Up");
  press(mem, "Up");
  assert.equal(prop(live(mem, "wfield")[0], "value"), "48");
  assert.equal(prop(live(mem, "wstep")[1], "disabled"), "true");
  assert.ok(mem.fire("wstep", "click", blankEvent()));
  assert.deepEqual(r.heard, [["size", "change", { value: 48 }], ["size", "change", { value: 47 }]]);
});

test("a click on a number opens an edit, selected; what the user types is committed by Enter", () => {
  const r = rig();
  const { mem } = pane(r, sizeForm);
  assert.ok(mem.fire("wfield", "click", blankEvent()));
  const f = live(mem, "wfield")[0];
  assert.equal(prop(f, "readOnly"), "false");
  assert.equal(prop(f, "select"), "true");
  assert.equal(live(mem, "wnumber")[0].cls, "wnumber focused editing");
  assert.ok(mem.fire("wfield", "input", { ...blankEvent(), value: "12", caret: 2 }));
  press(mem, "Enter");
  assert.deepEqual(r.heard, [["size", "change", { value: 12 }]]);
  assert.equal(prop(live(mem, "wfield")[0], "value"), "12");
  assert.equal(prop(live(mem, "wfield")[0], "readOnly"), "true");
});

test("a digit typed at a number opens an edit on it; Esc abandons it; a letter is not typed", () => {
  const r = rig();
  const { mem } = pane(r, sizeForm);
  press(mem, "3");
  assert.equal(prop(live(mem, "wfield")[0], "value"), "3");
  press(mem, "x");
  press(mem, "Esc");
  assert.equal(prop(live(mem, "wfield")[0], "value"), "47");
  assert.deepEqual(r.heard, []);
});

// A dual list: what is left to choose beside what is chosen, the buttons
// between them, a press on a row its cursor, a double press moving it.
const fields = {
  kind: "col",
  children: [
    { kind: "dualList", key: "d", label: "Status bar", hint: "↑↓ move", options: [{ value: "a", label: "Alpha" }, { value: "b", label: "Beta" }, { value: "c", label: "Gamma" }], included: ["b"] },
    { kind: "button", key: "ok", label: "OK" },
  ],
};

test("a dual list is drawn as its two columns, headed in the editor's words, the chosen in order", () => {
  const { mem } = pane(rig(), fields);
  assert.deepEqual(live(mem, "wdual-head").map((n) => n.text), ["Available", "Included"]);
  assert.deepEqual(live(mem, "wdual-row").map((n) => n.text), ["Alpha", "Gamma", "Beta"]);
  assert.equal(live(mem, "wdual-label")[0].text, "Status bar");
  assert.equal(live(mem, "wdual-hint")[0].text, "↑↓ move");
  assert.deepEqual(live(mem, "wdual-col").map((n) => n.cls), ["wdual-col active", "wdual-col included"]);
});

test("a dual list's buttons and a double press move items across and reorder them, each change heard", () => {
  const r = rig();
  const { mem } = pane(r, fields);
  const button = (name) => (n) => n.cls === "wdual-move" && n.attrs.some((a) => a.key === "aria-label" && a.value === name);
  assert.ok(mem.fireWhere(button("Add"), "click", blankEvent()));
  assert.ok(mem.fireWhere(button("Move up"), "click", blankEvent()));
  assert.ok(mem.fireWhere((n) => n.cls.startsWith("wdual-row") && n.text === "Gamma", "dblclick", blankEvent()));
  assert.deepEqual(r.heard, [
    ["d", "change", { included: ["b", "a"] }],
    ["d", "change", { included: ["a", "b"] }],
    ["d", "change", { included: ["a", "b", "c"] }],
  ]);
});

test("a picture is drawn by its handle; with none, the rows it holds are blank", () => {
  const { mem } = pane(rig(), { kind: "col", children: [{ kind: "image", key: "i", handle: 7, rows: 4, focusable: true }, { kind: "image", handle: 0, rows: 3 }] });
  const [shown, blank] = live(mem, "wimage");
  assert.deepEqual(shown.children.map((h) => mem.nodes()[h]).filter((n) => n.type === "img").map((n) => n.attrs.find((a) => a.key === "src")?.value), ["blob:seven"]);
  assert.equal(blank.cls, "wimage blank");
  assert.equal(blank.styles.find((x) => x.key === "height")?.value, "calc(3 * var(--w-lh))");
});

test("at a bound the stepper that would move nothing is off; one past it still steps back in", () => {
  const r = rig();
  const { mem } = pane(r, { kind: "col", children: [{ kind: "number", key: "n", value: 500, max: 100 }] });
  assert.deepEqual(live(mem, "wstep").map((n) => prop(n, "disabled")), ["false", "false"]);
  press(mem, "Up");
  assert.deepEqual(r.heard, [["n", "change", { value: 100 }]]);
  assert.deepEqual(live(mem, "wstep").map((n) => prop(n, "disabled")), ["false", "true"]);
});

test("a number with no key takes no focus and holds no value to step", () => {
  const { mem } = pane(rig(), { kind: "col", children: [{ kind: "text", key: "name", value: "" }, { kind: "number", value: 3 }] });
  const field = live(mem, "wfield").at(1);
  assert.equal(prop(field, "select"), undefined);
  assert.deepEqual(live(mem, "wstep").map((n) => prop(n, "disabled")), ["true", "true"]);
});

test("what is pasted into a number's edit keeps only a number's characters", () => {
  const r = rig();
  const { mem } = pane(r, sizeForm);
  press(mem, "Enter");
  assert.ok(mem.fire("wfield", "input", { ...blankEvent(), value: "$1,5", caret: 4 }));
  assert.equal(prop(live(mem, "wfield")[0], "value"), "15");
  press(mem, "Enter");
  assert.deepEqual(r.heard, [["size", "change", { value: 15 }]]);
});

test("a dual list's Add and Remove act on their own column, whichever the keys drive", () => {
  const r = rig();
  const { mem } = pane(r, fields);
  const button = (name) => (n) => n.cls === "wdual-move" && n.attrs.some((a) => a.key === "aria-label" && a.value === name);
  assert.ok(mem.fireWhere(button("Add"), "click", blankEvent()));
  assert.ok(mem.fireWhere(button("Add"), "click", blankEvent()));
  assert.ok(mem.fireWhere(button("Remove"), "click", blankEvent()));
  assert.ok(mem.fireWhere(button("Remove"), "click", blankEvent()));
  assert.deepEqual(r.heard.map((h) => h[2]), [{ included: ["b", "a"] }, { included: ["b", "a", "c"] }, { included: ["b", "a"] }, { included: ["b"] }]);
});

test("a dual list's cursor is drawn where a key would act, held to its column", () => {
  const r = rig();
  const { p, mem } = pane(r, { ...fields, children: [{ ...fields.children[0], included: ["a", "b", "c"] }, fields.children[1]] });
  press(mem, "Right");
  press(mem, "Down");
  press(mem, "Down");
  r.runtime.mutate(p, { kind: "setDualIncluded", widgetKey: "d", included: ["a"] });
  const marked = live(mem, "wdual-row").filter((n) => n.cls.includes("cursor")).map((n) => n.text);
  assert.ok(marked.includes("Alpha"), JSON.stringify(marked));
  press(mem, "Space");
  assert.deepEqual(r.heard.at(-1), ["d", "change", { included: [] }]);
});
