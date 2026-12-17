// A window let go of with its workspace (App `forgetWindow`): its buffers go
// with it, and the plugins hear of them as the editor tells of a closed
// window's — each buffer closed (`buffer_closed`, with the window's id),
// then the window (`window_closed`) — and what they kept of the buffers
// goes; the window's diff baselines are forgotten, not released (they went
// with the workspace on the server).
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { App } from "../js/app.js";
import { EditorPlugins } from "../js/editor_plugins.js";

// The plugin host with only what letting a window go uses; the hooks it
// fires and the sections closed are kept, in order.
function pluginsOnly() {
  const plugins = Object.create(EditorPlugins.prototype);
  const fired = [];
  const sections = [];
  plugins.fire = (e) => { fired.push(e); };
  plugins.editor = {
    runtime: { ofBuffer: (_id) => [], unmount: (_p) => {} },
    composites: { ofBuffer: (_id) => [], remove: (_id) => {} },
    sections: { bufferClosed: (id) => { sections.push(id); } },
  };
  plugins.baselines = new Map([
    [1, { id: 1, workspace: "ws-b", buffer: 7 }],
    [2, { id: 1, workspace: "ws-a", buffer: 3 }],
  ]);
  plugins.windowState = new Map([["ws-a", new Map()], ["ws-b", new Map()]]);
  plugins.coloursAsked = new Map();
  plugins.cursorLines = new Map([[7, []]]);
  plugins.diffGutters = new Set([7]);
  plugins.viewState = new Map([[7, new Map()], [3, new Map()]]);
  plugins.seen = new Map([[7, []]]);
  plugins.offering = new Map([[7, []]]);
  // A background process started in each window; the ones killed, kept.
  const killed = [];
  const process = (pid, window) => [pid, { window, started: Promise.resolve({ kill: async () => { killed.push(pid); return true; } }), writes: Promise.resolve(undefined) }];
  plugins.processes = new Map([process(1, "ws-b"), process(2, "ws-a")]);
  return { plugins, fired, sections, killed };
}

const file = (id, path) => ({ id, origin: { kind: "file", path } });
const scratch = (id) => ({ id, origin: { kind: "virtual", name: "*x*" } });

test("a window let go of: each of its buffers closed for the plugins, then the window", async () => {
  const { plugins, fired, sections, killed } = pluginsOnly();
  // Nothing is asked of the server: the workspace is gone.
  globalThis.fetch = async () => { throw new Error("no request expected"); };
  plugins.windowDropped("ws-b", [file(7, "/b/c.txt"), scratch(8)]);
  assert.deepEqual(fired, [
    { hook: "buffer_closed", args: { buffer_id: 7, path: "/b/c.txt", window_id: "ws-b" } },
    { hook: "buffer_closed", args: { buffer_id: 8, path: "", window_id: "ws-b" } },
    { hook: "window_closed", args: { id: "ws-b" } },
  ]);
  assert.deepEqual(sections, [7, 8]);
  // Its baselines forgotten; another window's kept.
  assert.deepEqual([...plugins.baselines.keys()], [2]);
  assert.deepEqual([...plugins.windowState.keys()], ["ws-a"]);
  // What the plugins kept of its buffers gone; another's kept.
  assert.equal(plugins.cursorLines.has(7), false);
  assert.equal(plugins.diffGutters.has(7), false);
  assert.deepEqual([...plugins.viewState.keys()], [3]);
  assert.equal(plugins.seen.has(7), false);
  assert.equal(plugins.offering.has(7), false);
  // Its background processes stopped; another window's left running.
  await new Promise((ok) => { setTimeout(ok, 0); });
  assert.deepEqual(killed, [1]);
  assert.deepEqual([...plugins.processes.keys()], [2]);
});

test("a workspace the page never showed: only its window is closed", () => {
  const { plugins, fired } = pluginsOnly();
  plugins.windowDropped("ws-c", []);
  assert.deepEqual(fired, [{ hook: "window_closed", args: { id: "ws-c" } }]);
});

// An App with two windows, `ws-a` shown, and what letting one go uses.
function appOf() {
  const app = Object.create(App.prototype);
  const window = (id, buffers) => ({
    id,
    buffers: new Map(buffers.map((b) => [b.id, b])),
    memory: { remember: () => {} },
    session: { flush: () => {} },
    terminals: { dispose: () => {} },
  });
  app.win = window("ws-a", [file(3, "/a/x.txt")]);
  const other = window("ws-b", [file(7, "/b/c.txt"), scratch(8)]);
  app.windows = new Map([["ws-a", app.win], ["ws-b", other]]);
  app.unsaved = { forget: (_id) => {} };
  app.viewStates = { forget: (_b) => {}, drop: (_b) => {} };
  app.hl = [];
  const dropped = [];
  app.editorPlugins = { windowDropped: (id, buffers) => { dropped.push({ id, buffers: buffers.map((b) => b.id) }); } };
  return { app, dropped };
}

test("App lets a window not shown go with its buffers; the one shown stays", () => {
  const { app, dropped } = appOf();
  app.forgetWindow("ws-a");
  assert.deepEqual(dropped, []);
  assert.equal(app.windows.has("ws-a"), true);
  app.forgetWindow("ws-b");
  assert.deepEqual(dropped, [{ id: "ws-b", buffers: [7, 8] }]);
  assert.equal(app.windows.has("ws-b"), false);
  app.forgetWindow("ws-c");
  assert.deepEqual(dropped.at(-1), { id: "ws-c", buffers: [] });
});
