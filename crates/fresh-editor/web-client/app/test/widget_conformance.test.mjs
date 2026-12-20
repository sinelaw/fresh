// The widget conformance suite, run against this client's widget runtime
// (js/widget_runtime.js, on the tree library's memory backend).
//
// Each fixture (crates/fresh-editor/tests/widget_conformance/*.json) is a
// widget spec, a series of steps as a plugin sends them (`widgetMutate`,
// `widgetCommand`), and the `widget_event`s the plugin must hear as a
// result. The terminal editor is the reference: its own run
// (tests/e2e/plugins/widget_conformance.rs) records them. This client
// draws and takes input its own way, but must answer a plugin the same.
//
// A fixture this client does not yet answer the same is in `DIVERGES`,
// with why; the test fails if one listed there starts to agree, so the
// list only shrinks.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { readFileSync, readdirSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { dirname, join } from "node:path";
import { WidgetRuntime } from "../js/widget_runtime.js";
import { Chrome } from "../js/chrome.js";
import { memoryBackend } from "../tree/memory.js";
import { refusedSpec } from "../js/editor_plugins.js";

const here = dirname(fileURLToPath(import.meta.url));
const dir = join(here, "../../../tests/widget_conformance");

// The fixtures this client does not answer as the terminal does yet, and why.
// Editing keys a plugin sends that this client's field does not make yet
// (widget_runtime.js `keyEdit`: the user's own keys are the browser field's).
const NOT_YET = "a plugin-sent editing key this client's field does not make yet (`keyEdit`): it needs a selection and an undo history of its own";
const DIVERGES = {
  text_selection_keys: NOT_YET,
  text_word_delete: NOT_YET,
  text_undo: NOT_YET,
};

function fixtures() {
  return readdirSync(dir).filter((f) => f.endsWith(".json")).sort()
    .map((f) => JSON.parse(readFileSync(join(dir, f), "utf8")));
}

// A runtime whose plugin events are kept, as widget_runtime.test.mjs's rig.
function rig() {
  const heard = [];
  const runtime = new WidgetRuntime({
    window: () => "ws-test",
    hear: (_plugin, e) => { heard.push([e.widget_key, e.event_type, e.payload]); },
    entries: (vs) => vs.map((v) => ({ text: typeof v === "string" ? v : String(v.text ?? ""), props: {}, style: null, inline: [] })),
    modeKeys: () => [],
    keyName: (e) => e.key,
    typed: (e) => (e.key.length === 1 && !e.ctrlKey ? e.key : ""),
    editorKey: () => {},
    textWidth: (t) => t.length * 0.6,
    picture: (h) => (h === 7 ? [{ url: "blob:seven", cols: 10, rows: 4, placed: false }] : []),
    words: (k) => ({ "settings.dual_list_available": "Available", "settings.dual_list_included": "Included" })[k] ?? k,
  });
  return { runtime, heard };
}

// What this client's plugin hears for fixture `f`'s steps (none of what
// mounting it caused).
function run(f) {
  const { runtime, heard } = rig();
  let p;
  try {
    p = runtime.mount("conformance", 1, {
      bufferId: 1, autoFocusFirst: true, page: false, place: () => "float", mode: () => "",
      blurred: () => {}, cancelled: () => {},
    }, f.spec);
  } catch (e) {
    // Refused, as the client's mount calls refuse an invalid spec
    // (editor_plugins.js `refusedSpec`): that is the fixture's outcome.
    const why = String(e.message ?? e);
    if (why.startsWith("widget spec:") && !why.includes("is not drawn by this client")) return [["", "refused", {}]];
    throw e;
  }
  const mem = memoryBackend();
  const c = new Chrome();
  c.attach(mem.backend, (b) => { p.view(b, c); });
  p.marks = [() => { c.flush(); }];
  c.flush();
  heard.length = 0;
  for (const step of f.steps) {
    if (step.mutate !== undefined) runtime.mutate(p, step.mutate);
    if (step.command !== undefined) runtime.command(p, step.command);
  }
  // As JSON, as the terminal's run writes them.
  return JSON.parse(JSON.stringify(heard));
}

for (const f of fixtures()) {
  test(`conformance: ${f.name} — ${f.about}`, () => {
    assert.ok(Array.isArray(f.events), `${f.name} has no recorded events (FRESH_CONFORMANCE_RECORD=1)`);
    let got;
    try { got = run(f); } catch (e) { got = { threw: String(e.message ?? e) }; }
    if (f.name in DIVERGES) {
      // Known to differ, but still runs: a throw would hide anything.
      assert.ok(!("threw" in got), `${f.name} threw: ${got.threw}`);
      assert.notDeepEqual(got, f.events, `${f.name} now agrees with the terminal: take it out of DIVERGES`);
      return;
    }
    assert.deepEqual(got, f.events);
  });
}

// The mount and update calls answer an invalid spec as the editor does:
// `false`, the reason in the log. Any other failure is still thrown.
test("an invalid spec is refused with false; a kind not drawn, and other errors, thrown", () => {
  const logged = [];
  const was = console.error;
  console.error = (m) => { logged.push(m); };
  try {
    assert.equal(refusedSpec("p", "mountWidgetPanel", () => { throw new Error("widget spec: a toggle has no label"); }), false);
    assert.deepEqual(logged, ["[p] mountWidgetPanel: invalid spec: widget spec: a toggle has no label"]);
    assert.equal(refusedSpec("p", "mountWidgetPanel", () => true), true);
    assert.throws(() => refusedSpec("p", "mountWidgetPanel", () => { throw new Error("boom"); }), /boom/);
    assert.throws(() => refusedSpec("p", "mountWidgetPanel", () => { throw new Error('widget spec: a "number" widget is not drawn by this client'); }), /not drawn/);
  } finally {
    console.error = was;
  }
});
