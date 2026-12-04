// The widget panels the server hosts (js/widgets.js), drawn on the tree
// library's memory backend, their requests answered by a stand-in for the
// server (`fetch`): a frame's rows drawn, the order a remount's requests go
// in, and what a frame says done here (a command of the panel's mode run).
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { WidgetPanels } from "../js/widgets.js";
import { memoryBackend } from "../tree/memory.js";

// A frame of `rows` (one run of plain text each), with `extra` over it.
function frame(plugin, panel, rows, extra = {}) {
  return {
    plugin, panel, rows: rows.map((t) => [{ text: t, fg: null, bg: null }]), cursor: null, focus_key: "",
    events: [], clipboard: null, paste: false, consumed: false, action: null, chord: "",
    pressed: null, keyboard: null, closed: false, wake: null, ...extra,
  };
}

// The server: each request's op and arguments, in the order it saw them;
// `answer(op, args)` is its answer (a frame, by default), and `hold(op)`
// keeps the answers to an op back until `release()`.
function server(answer = (_op, args) => frame(args.plugin, args.panel, ["drawn"])) {
  const seen = [];
  const held = [];
  let holding = "";
  globalThis.fetch = (_url, init) => {
    const args = JSON.parse(init.body);
    seen.push({ op: args.op, args });
    const reply = () => ({ json: async () => ({ ok: answer(args.op, args) }) });
    if (args.op !== holding) return Promise.resolve(reply());
    return new Promise((ok) => { held.push(() => ok(reply())); });
  };
  return {
    seen,
    hold: (op) => { holding = op; },
    release: () => { holding = ""; for (const go of held.splice(0)) go(); },
  };
}

// An element the panels draw into: its id, its style, and its listeners.
function element(id) {
  return {
    id, listeners: new Map(),
    style: { setProperty: () => {} },
    addEventListener(type, fn) { this.listeners.set(type, fn); },
    getBoundingClientRect: () => ({ left: 0, top: 0 }),
  };
}

// A holder of a section's panel, keeping the mode commands it was told
// to run, in order.
function holder(mode = "") {
  const ran = [];
  return { ran, focus: () => {}, keyboard: () => {}, closed: () => {}, mode: () => mode, run: (a) => { ran.push(a); } };
}

// Panels drawing on memory backends: the panels, and each element's
// backend, by its id.
function panels() {
  const heard = [];
  const p = new WidgetPanels((plugin, ev) => { heard.push([plugin, ev]); }, () => "dark", (text) => { throw new Error(text); });
  const mems = new Map();
  p.backendOf = (el) => { const m = memoryBackend(); mems.set(el.id, m); return m.backend; };
  return { p, mems, heard };
}

// Every pending answer applied.
const settled = () => new Promise((ok) => { setTimeout(ok, 0); });

test("a panel's frame is drawn as its rows of runs", async () => {
  server((_op, args) => frame(args.plugin, args.panel, ["Save", "row 0"]));
  const { p, mems } = panels();
  const w = p.mount("plug", 7, holder(), { kind: "button" }, {}, "section");
  w.show(element("area"), 20, 2, 8);
  await settled();
  const dump = mems.get("area").dump();
  assert.match(dump, /Save/);
  assert.match(dump, /row 0/);
});

test("a remount's unmount reaches the server before the new mount", async () => {
  const s = server();
  const { p } = panels();
  const first = p.mount("plug", 1, holder(), { kind: "button" }, {}, "section");
  first.show(element("a"), 10, 2, 8);
  await settled();
  // The old panel's unmount is slow to be answered: the new mount still
  // waits for it.
  s.hold("widget.unmount");
  const second = p.mount("plug", 1, holder(), { kind: "button" }, {}, "section");
  second.show(element("b"), 10, 2, 8);
  await settled();
  assert.deepEqual(s.seen.map((x) => x.op), ["widget.mount", "widget.unmount"]);
  s.release();
  await settled();
  await settled();
  assert.deepEqual(s.seen.map((x) => x.op), ["widget.mount", "widget.unmount", "widget.mount"]);
  assert.equal(p.get("plug", 1)[0], second);
});

test("a key goes with the holder's mode, and the mode's command runs here", async () => {
  const s = server((op, args) => frame(args.plugin, args.panel, ["x"], op === "widget.key" ? { consumed: true, action: args.key === "a" ? "collapse_all" : null, chord: args.key === "z" ? "z" : "" } : {}));
  const { p } = panels();
  const h = holder("review");
  const w = p.mount("plug", 3, h, { kind: "button" }, {}, "section");
  w.show(element("c"), 10, 2, 8);
  await settled();
  const z = await w.key("z", "z");
  assert.equal(z?.chord, "z");
  assert.deepEqual(h.ran, []);
  await w.key("a", "a");
  assert.deepEqual(h.ran, ["collapse_all"]);
  const keys = s.seen.filter((x) => x.op === "widget.key").map((x) => [x.args.key, x.args.mode]);
  assert.deepEqual(keys, [["z", "review"], ["a", "review"]]);
});

test("a frame that owes another asks for it when it is due, once", async () => {
  // The mount's frame is moving (`wake`); the first tick's is still; the
  // second tick's is done.
  let ticks = 0;
  const s = server((op, args) => {
    if (op === "widget.tick") ticks += 1;
    return frame(args.plugin, args.panel, ["x"], { wake: op === "widget.mount" || ticks === 1 ? 5 : null });
  });
  const { p } = panels();
  const w = p.mount("plug", 4, holder(), { kind: "button" }, {}, "section");
  w.show(element("d"), 10, 2, 8);
  await settled();
  // A second frame owing one before the first is asked for asks no more.
  w.wakeIn(5);
  await new Promise((ok) => { setTimeout(ok, 50); });
  assert.deepEqual(s.seen.map((x) => x.op), ["widget.mount", "widget.tick", "widget.tick"]);
});

test("a press holds the pointer: its moves off the panel and its release are sent", async () => {
  const s = server();
  const { p } = panels();
  const w = p.mount("plug", 5, holder(), { kind: "button" }, {}, "section");
  const el = element("e");
  el.contains = () => false;
  w.show(el, 10, 2, 8);
  await settled();
  const on = new Map();
  globalThis.window = {
    addEventListener: (type, fn) => { on.set(type, fn); },
    removeEventListener: (type) => { on.delete(type); },
  };
  globalThis.getComputedStyle = () => ({ lineHeight: "10px" });
  const ev = (x, y, extra = {}) => ({ clientX: x, clientY: y, button: 0, detail: 1, ctrlKey: false, metaKey: false, altKey: false, shiftKey: false, target: {}, preventDefault: () => {}, ...extra });
  el.listeners.get("mousedown")(ev(4, 4));
  on.get("mousemove")(ev(-20, 35));
  on.get("mouseup")(ev(-20, 35));
  await settled();
  const inputs = s.seen.filter((x) => x.op === "widget.pointer").map((x) => [x.args.input.kind, x.args.input.x, x.args.input.y]);
  assert.deepEqual(inputs, [["press", 0, 0], ["move", -3, 3], ["release", -3, 3]]);
  assert.equal(on.size, 0, "the release lets the pointer go");
});
