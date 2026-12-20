/// <reference path="../../plugins/lib/fresh.d.ts" />
const editor = getEditor();

/**
 * The terminal's side of the widget conformance suite
 * (tests/widget_conformance/*.json; tests/e2e/plugins/widget_conformance.rs
 * runs it, web-client/app/test/widget_conformance.test.mjs is the web's
 * side).
 *
 * For each fixture: mount its spec as a floating panel, apply its steps
 * through the plugin API (`widgetMutate`, `widgetCommand`) as any plugin
 * would, and record every `widget_event` the panel sends, as
 * `[widget_key, event_type, payload]`. The results go to
 * `conformance_results.json` beside the fixtures, and the status says
 * when they are written.
 *
 * After each step the plugin waits for a round trip to the editor, which
 * takes its commands in order, so the step's events have arrived before
 * the next step is applied.
 */

interface Fixture {
  name: string;
  spec: unknown;
  steps: Array<{ mutate?: unknown; command?: unknown }>;
}
type Heard = [string, string, unknown];

const FIRST_PANEL = 771100;
let current = -1;
let heard: Heard[] = [];

editor.on("widget_event", (e) => {
  if (e.panel_id !== current) return;
  heard.push([e.widget_key, e.event_type, e.payload ?? {}]);
});

// A round trip to the editor: what it sent before answering has arrived.
async function settle(): Promise<void> {
  for (let i = 0; i < 3; i++) await editor.getLineStartPosition(0);
}

async function conformance_run(): Promise<void> {
  const dir = editor.getCwd();
  const text = await editor.readFileAsync(editor.pathJoin(dir, "conformance_fixtures.json"));
  if (text === null) {
    editor.setStatus("CONFORMANCE: no fixtures");
    return;
  }
  const fixtures = JSON.parse(text) as Fixture[];
  const results: Record<string, Heard[]> = {};
  let id = FIRST_PANEL;
  for (const f of fixtures) {
    id += 1;
    current = id;
    heard = [];
    try {
      // A spec the editor refuses answers `false` (its reason in the log).
      if (!editor.mountFloatingWidget(id, f.spec, 60, 40)) {
        // Refused, as an invalid spec is: that is the fixture's outcome.
        results[f.name] = [["", "refused", {}]];
        current = -1;
        continue;
      }
      await settle();
      // Only what the steps cause is compared.
      heard = [];
      for (const step of f.steps) {
        if (step.mutate !== undefined) editor.widgetMutate(id, step.mutate);
        if (step.command !== undefined) editor.widgetCommand(id, step.command);
        await settle();
      }
      results[f.name] = heard;
    } catch (e) {
      // Named, so a failure says which fixture broke.
      results[f.name] = { threw: String(e) } as unknown as Heard[];
    }
    current = -1;
    editor.unmountFloatingWidget(id);
    await settle();
  }
  await editor.writeFileAsync(
    editor.pathJoin(dir, "conformance_results.json"),
    JSON.stringify(results, null, 2),
  );
  editor.setStatus(`CONFORMANCE DONE ${fixtures.length}`);
}
registerHandler("conformance_run", conformance_run);

editor.registerCommand(
  "TestConf: Run",
  "Run the widget conformance fixtures",
  "conformance_run",
  null,
);
