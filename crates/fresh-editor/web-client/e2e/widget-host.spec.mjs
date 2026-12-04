// A plugin's panel as the page's widget runtime draws it (app/js/
// widget_runtime.js), driven with the real pointer and keyboard: a tree
// row dragged onto another, and a chord of the panel's mode typed key by
// key. The runtime's host here keeps what the plugin hears
// (`window.heard`), the mode's commands run (`window.ran`) and the keys
// left to the editor (`window.passed`).
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const server = useServer({});

// A panel of `spec` mounted in a box at the page's corner, its mode's
// keys `bindings` ([keys, command] pairs, as the page names keys), given
// the keyboard.
async function mountPanel(page, spec, bindings) {
  await page.evaluate(async ({ spec, bindings }) => {
    const { WidgetRuntime } = await import(new URL("js/widget_runtime.js", document.baseURI).href);
    const { keyNamed, typedBy } = await import(new URL("js/keyboard.js", document.baseURI).href);
    const el = document.createElement("div");
    el.id = "e2e-widget-host";
    el.style.cssText = "position:fixed;left:0;top:0;z-index:9999;width:300px;height:200px;display:flex;background:#111;color:#eee";
    document.body.append(el);
    window.heard = [];
    window.ran = [];
    window.passed = [];
    const runtime = new WidgetRuntime({
      hear: (_plugin, ev) => { window.heard.push(ev); },
      entries: (vs) => vs.map((v) => ({ text: String(v.text ?? v), props: {}, style: null, inline: [] })),
      modeKeys: () => bindings.map(([key, command]) => ({ key, run: () => { window.ran.push(command); }, shortcut: false, on: [] })),
      keyName: (e) => keyNamed(e.key, e.code, e.shiftKey, e.ctrlKey || e.metaKey, e.altKey),
      typed: (e) => typedBy(e.key, e.ctrlKey || e.metaKey, e.altKey),
      editorKey: (k) => { window.passed.push(k); },
      metrics: () => ({ cw: 8, lh: 18 }),
    });
    const panel = runtime.mount("e2e", 1, {
      bufferId: 1, autoFocusFirst: true, page: false, place: () => "pane", mode: () => "e2e",
      blurred: () => {}, cancelled: () => {},
    }, spec);
    panel.show(el);
    panel.takeKeyboard();
  }, { spec, bindings });
  await expect(page.locator("#e2e-widget-host .wpanel")).toBeVisible();
}

const heard = (page) => page.evaluate(() => window.heard.map((e) => ({ type: e.event_type, payload: e.payload })));

test("a tree row dragged onto another with the pointer is dropped there", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  const titles = [["a", "alpha"], ["b", "beta"], ["c", "gamma"]];
  await mountPanel(page, {
    kind: "tree", key: "rows",
    nodes: titles.map(([, t]) => ({ text: { text: t }, draggable: true })),
    itemKeys: titles.map(([k]) => k), selectedIndex: 0,
  }, []);
  const row = (t) => page.locator("#e2e-widget-host .wtree-row", { hasText: t });
  const alpha = await row("alpha").boundingBox();
  const gamma = await row("gamma").boundingBox();
  await page.mouse.move(alpha.x + 10, alpha.y + alpha.height / 2);
  await page.mouse.down();
  await page.mouse.move(gamma.x + 10, gamma.y + gamma.height / 2, { steps: 6 });
  // The plugin hears where the drag is while it is held.
  await expect.poll(async () => (await heard(page)).some((e) => e.type === "drag" && e.payload.target === "c")).toBe(true);
  await expect(row("alpha")).toHaveClass(/lifted/);
  await page.mouse.up();
  await expect.poll(async () => (await heard(page)).find((e) => e.type === "drop")?.payload ?? null).toMatchObject({ key: "a", target: "c" });
  await expect.poll(async () => (await heard(page)).some((e) => e.type === "dragend")).toBe(true);
  expect(ed.consoleErrors).toEqual([]);
});

test("a chord of the panel's mode is held key by key, and its command runs", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  await mountPanel(page, { kind: "button", key: "save", label: "Save" }, [["z a", "collapse_all"], ["q", "quit_panel"]]);
  await expect(page.locator("#e2e-widget-host .wbutton")).toBeFocused();
  for (const k of ["z", "a", "z", "x", "z", "Control+x", "q"]) await page.keyboard.press(k);
  // A key that ends no chord drops it and goes on as any other: a
  // character is the pane's, a modified key nothing binds the editor's.
  expect(await page.evaluate(() => window.ran)).toEqual(["collapse_all", "quit_panel"]);
  expect(await page.evaluate(() => window.passed)).toEqual(["C-x"]);
  await page.keyboard.press("Enter");
  expect(await heard(page)).toEqual([{ type: "activate", payload: {} }]);
  expect(ed.consoleErrors).toEqual([]);
});
