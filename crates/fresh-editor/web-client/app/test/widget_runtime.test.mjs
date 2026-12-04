// The page's widget runtime (js/widget_runtime.js) drawn on the tree
// library's memory backend: a plugin's spec drawn as controls, the keys
// routed as the editor routes a panel's (its mode's shortcuts, the focused
// control, the panel's own, its mode's other keys, then the editor), the
// events its plugin hears, and its mutations and commands.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { WidgetRuntime } from "../js/widget_runtime.js";
import { Chrome } from "../js/chrome.js";
import { memoryBackend, blankEvent } from "../tree/memory.js";

// A runtime whose plugin events, editor keys and mode keys are kept: an
// entry is a string or `{text}`, a key named by its `key`.
function rig(modes = new Map()) {
  const heard = [];
  const editorKeys = [];
  const runtime = new WidgetRuntime({
    hear: (_plugin, e) => { heard.push([e.widget_key, e.event_type, e.payload]); },
    entries: (vs) => vs.map((v) => ({ text: typeof v === "string" ? v : String(v.text ?? ""), props: {}, style: null, inline: [] })),
    modeKeys: (mode) => modes.get(mode) ?? [],
    keyName: (e) => e.key,
    typed: (e) => (e.key.length === 1 && !e.ctrlKey ? e.key : ""),
    editorKey: (k) => { editorKeys.push(k); },
    metrics: () => ({ cw: 10, lh: 20 }),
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
  assert.throws(() => r.runtime.spec({ kind: "board" }), /"board" widget is not drawn/);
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

test("a page scrolls with the keys no control takes", () => {
  const r = rig();
  const { p, mem } = pane(r, { kind: "col", children: [{ kind: "label", text: "Welcome" }] }, { page: true, autoFocusFirst: false });
  press(mem, "PageDown");
  assert.equal(prop(live(mem, "wpanel")[0], "scrollTop"), String(20 * 20));
  assert.ok(mem.fire("wpanel", "scroll", { ...blankEvent(), scrollTop: 400 }));
  press(mem, "Up");
  assert.equal(prop(live(mem, "wpanel")[0], "scrollTop"), "380");
  // A character is the pane's; another key is the editor's.
  press(mem, "a");
  press(mem, "C-p");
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
