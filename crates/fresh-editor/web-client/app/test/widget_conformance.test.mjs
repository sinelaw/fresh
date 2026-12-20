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

const here = dirname(fileURLToPath(import.meta.url));
const dir = join(here, "../../../tests/widget_conformance");

// The fixtures this client does not answer as the terminal does yet, and why.
const DISABLED = "a disabled control: the editor moves focus past it to the next control, which then takes the activation; this client keeps focus where the plugin put it and ignores the activation. Which a plugin should get is a question for the API (docs/internal/shared-plugin-code-design.md §11)";
// Editing keys a plugin sends that this client's field does not make yet
// (widget_runtime.js `keyEdit`: the user's own keys are the browser field's).
const NOT_YET = "a plugin-sent editing key this client's field does not make yet (`keyEdit`): it needs a selection and an undo history of its own";
const DIVERGES = {
  button_disabled: DISABLED,
  toggle_disabled: DISABLED,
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
  });
  return { runtime, heard };
}

// What this client's plugin hears for fixture `f`'s steps (none of what
// mounting it caused).
function run(f) {
  const { runtime, heard } = rig();
  const p = runtime.mount("conformance", 1, {
    bufferId: 1, autoFocusFirst: true, page: false, place: () => "float", mode: () => "",
    blurred: () => {}, cancelled: () => {},
  }, f.spec);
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
