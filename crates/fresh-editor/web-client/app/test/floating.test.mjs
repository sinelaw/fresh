// The plugins' floating panels (js/floating.js) over widget panels the
// server hosts (js/widgets.js), their requests answered by a stand-in for
// the server (`fetch`): a panel is mounted at the page's size with its
// floating arguments, its cells drawn at the corner the server placed its
// box at, the pointer sent at the page's cells, one centred panel at a
// time, `floatingPanelControl`'s ops, and a closed panel gone.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { WidgetPanels } from "../js/widgets.js";
import { Floats } from "../js/floating.js";
import { memoryBackend } from "../tree/memory.js";

// A frame of `rows` (one run of plain text each), its box at `at` of the
// page, with `extra` over it.
function frame(plugin, panel, rows, at, extra = {}) {
  return {
    plugin, panel, rows: rows.map((t) => [{ text: t, fg: null, bg: null }]), cursor: null, focus_key: "",
    events: [], clipboard: null, paste: false, consumed: false, action: null, chord: "",
    pressed: null, keyboard: null, closed: false, wake: null, at, scrim: true, mirror: null, reader: null, ...extra,
  };
}

// The server: each request's op and arguments, in the order it saw them;
// `answer(op, args)` is its answer.
function server(answer = (_op, args) => frame(args.plugin, args.panel, ["Workboard"], [20, 5])) {
  const seen = [];
  globalThis.fetch = (_url, init) => {
    const args = JSON.parse(init.body);
    seen.push({ op: args.op, args });
    return Promise.resolve({ json: async () => ({ ok: answer(args.op, args) }) });
  };
  return { seen };
}

// An element a panel draws into: its id, the style properties and classes
// set on it, and its listeners.
function element(id) {
  const props = new Map();
  const classes = new Set();
  return {
    id, props, classes, listeners: new Map(),
    style: { setProperty: (k, v) => { props.set(k, v); } },
    classList: { add: (c) => { classes.add(c); }, remove: (c) => { classes.delete(c); } },
    addEventListener(type, fn) { this.listeners.set(type, fn); },
    getBoundingClientRect: () => ({ left: 0, top: 0, right: 0, bottom: 0 }),
  };
}

// Floating panels over panels drawing on memory backends, with what the
// page was asked for: marks, the editor's focus, dock widths, mode
// commands run.
function floats() {
  const panels = new WidgetPanels(() => {}, () => "dark", (text) => { throw new Error(text); });
  panels.backendOf = (_el) => memoryBackend().backend;
  const asked = { focusEditor: 0, dockWidth: [], ran: [] };
  const dropped = [];
  const sections = { get: () => [], unmount: (s) => { dropped.push(s); } };
  const chrome = { mark: () => {}, once: () => {} };
  const fl = new Floats({
    chrome, panels, sections,
    surface: (id) => element(id),
    metrics: () => ({ cw: 10, lh: 10 }),
    focusEditor: () => { asked.focusEditor += 1; },
    key: () => {},
    run: (mode, action) => { asked.ran.push([mode, action]); },
    setDockWidth: (cols) => { asked.dockWidth.push(cols); },
  });
  return { fl, asked };
}

// `mountFloatingWidget`'s arguments, as editor_plugins.js reads them.
function args(extra = {}) {
  return { width_pct: 50, height_pct: 50, dock: false, focus_marker: false, title: "Board", closable: true, start_blurred: false, mode: "board", label_align: null, ...extra };
}

// The page laid out: the layer over it is 80 × 24 cells.
const pageResize = { targetWidth: 800, targetHeight: 240 };

const settled = () => new Promise((ok) => { setTimeout(ok, 0); });

test("a floating panel is mounted at the page's size, with its arguments", async () => {
  const s = server();
  const { fl } = floats();
  const f = fl.mount("plug", 1, { kind: "button" }, args());
  fl.sized(f, pageResize);
  await settled();
  const mount = s.seen.find((x) => x.op === "widget.mount");
  assert.equal(mount.args.place, "floating");
  assert.equal(mount.args.width, 80);
  assert.equal(mount.args.height, 24);
  assert.deepEqual(mount.args.floating, args());
});

test("its cells are drawn at the corner of the page its box is at, the page dimmed", async () => {
  server();
  const { fl } = floats();
  const f = fl.mount("plug", 1, { kind: "button" }, args());
  fl.sized(f, pageResize);
  await settled();
  assert.equal(f.el.props.get("--fx"), "20");
  assert.equal(f.el.props.get("--fy"), "5");
  assert.ok(f.el.classes.has("scrim"));
});

test("a press in its box is sent at the page's cell", async () => {
  const s = server();
  const { fl } = floats();
  const f = fl.mount("plug", 1, { kind: "button" }, args());
  fl.sized(f, pageResize);
  await settled();
  await f.panel.send({ op: "widget.pointer", args: { input: { kind: "press", x: 1, y: 2, button: "left", clicks: 1, delta: 0, axis: "", ctrl: false, alt: false, shift: false } } });
  const press = s.seen.find((x) => x.op === "widget.pointer");
  assert.deepEqual([press.args.input.x, press.args.input.y], [21, 7]);
});

test("a second centred panel takes the first one down; a dock stays beside it", async () => {
  const s = server();
  const { fl } = floats();
  const dock = fl.mount("plug", 9, { kind: "button" }, args({ dock: true }));
  const first = fl.mount("plug", 1, { kind: "button" }, args());
  fl.sized(dock, pageResize);
  fl.sized(first, pageResize);
  await settled();
  fl.mount("other", 2, { kind: "button" }, args());
  await settled();
  assert.deepEqual(fl.list.map((f) => [f.plugin, f.id]), [["plug", 9], ["other", 2]]);
  assert.ok(s.seen.some((x) => x.op === "widget.unmount" && x.args.panel === 1));
  assert.ok(fl.docked());
});

test("floatingPanelControl: the server's ops go to it, the column's width and the sidebar are the client's", async () => {
  const s = server();
  const { fl, asked } = floats();
  const f = fl.mount("plug", 1, { kind: "button" }, args());
  fl.sized(f, pageResize);
  await settled();
  fl.control(f, "fullscreen", 1);
  fl.control(f, "dock", 0);
  await settled();
  const ops = s.seen.filter((x) => x.op === "widget.floating").map((x) => [x.args.control, x.args.arg]);
  assert.deepEqual(ops, [["fullscreen", 1], ["dock", 0]]);
  assert.ok(f.docked, "docked, it is drawn in the left column");
  fl.control(f, "dock_width", 30.7);
  assert.deepEqual(asked.dockWidth, [30]);
  assert.throws(() => { fl.control(f, "sidebar", 5); }, /floatingPanelControl\(1, "sidebar"\)/);
});

test("a closed panel goes, and the editor has the keyboard again", async () => {
  server((op, a) => frame(a.plugin, a.panel, ["x"], [0, 0], { closed: op === "widget.key" }));
  const { fl, asked } = floats();
  const f = fl.mount("plug", 1, { kind: "button" }, args());
  fl.sized(f, pageResize);
  await settled();
  await f.panel.key("Escape", "");
  await settled();
  assert.deepEqual(fl.list, []);
  assert.equal(asked.focusEditor, 1);
});

test("a command of its mode runs here, in its mode", async () => {
  server((op, a) => frame(a.plugin, a.panel, ["x"], [0, 0], op === "widget.key" ? { consumed: true, action: "board_move" } : {}));
  const { fl, asked } = floats();
  const f = fl.mount("plug", 1, { kind: "button" }, args());
  fl.sized(f, pageResize);
  await settled();
  await f.panel.key("m", "m");
  assert.deepEqual(asked.ran, [["board", "board_move"]]);
});
