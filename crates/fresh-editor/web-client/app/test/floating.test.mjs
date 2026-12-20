// The plugins' floating panels (js/floating.js), drawn by the page's widget
// runtime (js/widget_runtime.js) on the tree library's memory backend: a
// dialog centred over the page and dimmed behind, its frame and `[×]`; a
// popup hanging from what opened it; the dock in the left column; one
// centred panel at a time; and what Esc and a key a panel leaves do in
// each place, as the editor has them.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { Floats } from "../js/floating.js";
import { WidgetRuntime } from "../js/widget_runtime.js";
import { Chrome } from "../js/chrome.js";
import { memoryBackend, blankEvent } from "../tree/memory.js";

// Floating panels drawn on a memory backend (`draw()` draws them now),
// with what the page was asked for: the editor's focus, the left column's
// widths, the events the plugins heard and the keys left to the editor.
function floats() {
  const asked = { focusEditor: 0, heard: [], editorKeys: [], dockOpened: [] };
  const runtime = new WidgetRuntime({
    window: () => "ws-test",
    hear: (plugin, e) => { asked.heard.push([plugin, e.widget_key, e.event_type, e.payload]); },
    entries: (vs) => vs.map((v) => ({ text: String(v), props: {}, style: null, inline: [] })),
    modeKeys: () => [],
    keyName: (e) => e.key,
    typed: (e) => (e.key.length === 1 ? e.key : ""),
    editorKey: (k) => { asked.editorKeys.push(k); },
    textWidth: (t) => t.length * 0.6,
    picture: (h) => (h === 7 ? [{ url: "blob:seven", cols: 10, rows: 4, placed: false }] : []),
    words: (k) => ({ "settings.dual_list_available": "Available", "settings.dual_list_included": "Included" })[k] ?? k,
  });
  const mem = memoryBackend();
  const chrome = new Chrome();
  const sections = { get: () => [], unmount: () => {} };
  const fl = new Floats({
    chrome, runtime, sections,
    focusEditor: () => { asked.focusEditor += 1; },
    dockWidth: () => 300,
    dockOpened: (open) => { asked.dockOpened.push(open); },
  });
  chrome.attach(mem.backend, (b) => { fl.view(b); fl.dockView(b); });
  const draw = () => { chrome.flush(); };
  draw();
  return { fl, runtime, mem, asked, draw };
}

// `mountFloatingWidget`'s arguments, as editor_plugins.js reads them.
function args(extra = {}) {
  return { width_pct: 50, height_pct: 40, dock: false, focus_marker: false, title: "Board", closable: true, start_blurred: false, mode: "", label_align: null, ...extra };
}

const okSpec = { kind: "row", children: [{ kind: "button", key: "ok", label: "OK" }] };

// The live nodes whose class has `cls`.
const live = (mem, cls) => mem.nodes().filter((n) => n.alive && n.parent >= 0 && n.cls.split(" ").includes(cls));
const style = (n, k) => n.styles.find((x) => x.key === k)?.value;
// A key pressed in the (first) panel.
const press = (mem, key, extra = {}) => { assert.ok(mem.fire("wpanel", "keydown", { ...blankEvent(), key, ...extra })); };
// The page's focus came into the (first) panel.
const enter = (mem) => { assert.ok(mem.fire("wpanel", "focusin", { ...blankEvent(), inside: false })); };

test("a dialog is centred over the dimmed page, as wide as asked, its title and [×] its frame's", () => {
  const { fl, mem, draw } = floats();
  fl.mount("plug", 1, okSpec, args());
  draw();
  const [layer] = live(mem, "float-layer");
  assert.equal(layer.cls, "float-layer scrim");
  const [box] = live(mem, "float-box");
  assert.equal(box.cls, "float-box modal");
  assert.equal(style(box, "width"), "50%");
  assert.equal(style(box, "max-height"), "40%");
  assert.equal(live(mem, "float-title")[0].text, "Board");
  assert.equal(live(mem, "float-close").length, 1);
  assert.equal(live(mem, "wbutton")[0].text, "OK");
});

test("a dialog beside the dock is centred beside it, unless fullscreen", () => {
  const { fl, mem, draw } = floats();
  fl.mount("plug", 9, okSpec, args({ dock: true }));
  const f = fl.mount("plug", 1, okSpec, args());
  draw();
  assert.equal(style(live(mem, "float-layer")[0], "left"), "300px");
  fl.control(f, "fullscreen", 1);
  draw();
  assert.equal(style(live(mem, "float-layer")[0], "left"), undefined);
});

test("a second centred panel takes the first one down; a dock stays beside it", () => {
  const { fl, draw } = floats();
  fl.mount("plug", 9, okSpec, args({ dock: true }));
  fl.mount("plug", 1, okSpec, args());
  fl.mount("other", 2, okSpec, args());
  draw();
  assert.deepEqual(fl.list.map((f) => [f.plugin, f.id, f.place]), [["plug", 9, "dock"], ["other", 2, "modal"]]);
  assert.ok(fl.docked());
});

test("anchored, a panel is a popup under what opened it, whatever cell it names; a press outside it cancels it", () => {
  const { fl, runtime, mem, asked, draw } = floats();
  const f = fl.mount("plug", 1, okSpec, args());
  runtime.openedFrom("dock\u00001", { x: 42, y: 77 });
  fl.control(f, "anchor", (3 << 16) | 5);
  draw();
  const [box] = live(mem, "float-box");
  assert.equal(box.cls, "float-box popup");
  assert.deepEqual([style(box, "--at-x"), style(box, "--at-y")], ["42px", "77px"]);
  // Anchored again by a control in it (its confirm stage's Cancel), it
  // stays where it hung.
  runtime.openedFrom("plug\u00001", { x: 300, y: 400 });
  fl.control(f, "anchor", 0);
  draw();
  assert.deepEqual([style(box, "--at-x"), style(box, "--at-y")], ["42px", "77px"]);
  assert.equal(live(mem, "float-head").length, 0, "a popup has no frame");
  assert.ok(mem.fire("float-layer", "mousedown", { ...blankEvent(), inside: false }));
  assert.deepEqual(asked.heard, [["plug", "ok", "cancel", {}]]);
  assert.deepEqual(fl.list, []);
});

test("Esc in a dialog cancels it: the plugin hears it on the focused control, and the editor has the keyboard again", () => {
  const { fl, mem, asked, draw } = floats();
  fl.mount("plug", 1, okSpec, args());
  draw();
  enter(mem);
  press(mem, "x");
  assert.deepEqual(asked.editorKeys, [], "a dialog keeps a key it leaves");
  press(mem, "Esc");
  assert.deepEqual(asked.heard, [["plug", "ok", "cancel", {}]]);
  assert.deepEqual(fl.list, []);
  assert.equal(asked.focusEditor, 1);
});

test("its [×] cancels it", () => {
  const { fl, mem, asked, draw } = floats();
  fl.mount("plug", 1, okSpec, args());
  draw();
  assert.ok(mem.fire("float-close", "click", blankEvent()));
  assert.deepEqual(asked.heard, [["plug", "ok", "cancel", {}]]);
  assert.deepEqual(fl.list, []);
});

test("the dock gives up the keyboard with Esc, and with a chord, which goes on to the editor", () => {
  const { fl, mem, asked, draw } = floats();
  fl.mount("plug", 9, okSpec, args({ dock: true }));
  draw();
  assert.equal(live(mem, "float-dock").length, 1);
  enter(mem);
  press(mem, "Esc");
  assert.deepEqual(asked.heard, [["plug", "ok", "blur", {}]]);
  enter(mem);
  press(mem, "C-p");
  assert.deepEqual(asked.heard.slice(1), [["plug", "ok", "focus", { previous: "(re-focus)" }], ["plug", "ok", "blur", { passed_on: true }]]);
  assert.deepEqual(asked.editorKeys, ["C-p"]);
  assert.equal(asked.focusEditor, 2);
  assert.equal(fl.list.length, 1, "blurred, the dock stays");
});

test("floatingPanelControl: a width in cells is the terminal's, the column's the page's; the sidebar is refused", () => {
  const { fl, mem, draw } = floats();
  const f = fl.mount("plug", 1, okSpec, args());
  fl.control(f, "dock", 0);
  assert.equal(f.place, "dock");
  draw();
  const before = JSON.stringify(live(mem, "float-dock"));
  fl.control(f, "dock_width", 30.7);
  draw();
  assert.equal(JSON.stringify(live(mem, "float-dock")), before, "the dock is drawn as it was");
  assert.throws(() => { fl.control(f, "sidebar", 5); }, /floatingPanelControl\(1, "sidebar"\)/);
});
