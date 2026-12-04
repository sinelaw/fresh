// Widget panels as the server hosts them (src/workspace_server/host/
// widgets.rs), driven from the page's own modules (app/js/widgets.js, with
// the page's client id): a row dragged with the real pointer, and a chord
// of a plugin's mode typed key by key. Nothing here decides what a drag or
// a chord means: the server does, with the editor's code; the page only
// forwards the pointer and the keys.
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const server = useServer({});

// Line height and cell width of the test panel, in px.
const LH = 20;
const CW = 10;

// A panel of `spec` mounted in a box of the page (cols by rows cells) by
// the page's own widget panels; what its plugin hears is kept in
// `window.heard`, and the mode commands it runs in `window.ran`.
async function mountPanel(page, spec, mode, cols, rows) {
  await page.evaluate(async ({ spec, mode, cols, rows, LH, CW }) => {
    const { WidgetPanels } = await import(new URL("js/widgets.js", document.baseURI).href);
    const el = document.createElement("div");
    el.id = "e2e-widget-host";
    el.style.cssText = `position:fixed;left:0;top:0;z-index:9999;font:14px monospace;line-height:${LH}px;width:${cols * CW}px;height:${rows * LH}px;background:#111;color:#eee`;
    document.body.append(el);
    window.heard = [];
    window.ran = [];
    window.failures = [];
    const panels = new WidgetPanels((_plugin, ev) => { window.heard.push(ev); }, () => "dark", (text) => { window.failures.push(text); });
    const holder = { bufferId: null, focus: () => {}, keyboard: () => {}, closed: () => {}, mode: () => mode, run: (a) => { window.ran.push(a); } };
    window.panel = panels.mount("e2e", 1, holder, spec, {}, "pane");
    window.panel.show(el, cols, rows, CW);
  }, { spec, mode, cols, rows, LH, CW });
  // Drawn: the server answered the mount.
  await expect(page.locator("#e2e-widget-host .row").first()).toBeVisible();
}

// The middle of the cell where `needle` is drawn, in page px.
async function cellOf(page, needle) {
  const at = await page.evaluate((needle) => {
    const rows = window.panel.frame.rows.map((r) => r.map((run) => run.text).join(""));
    const y = rows.findIndex((r) => r.includes(needle));
    return y < 0 ? null : [rows[y].indexOf(needle), y];
  }, needle);
  if (at === null) throw new Error(`${needle} is not drawn`);
  return { x: (at[0] + 0.5) * CW, y: (at[1] + 0.5) * LH };
}

const heard = (page) => page.evaluate(() => window.heard.map((e) => ({ type: e.event_type, payload: e.payload })));

test("a tree row dragged onto another with the pointer is dropped there", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  const titles = [["a", "alpha"], ["b", "beta"], ["c", "gamma"]];
  await mountPanel(page, {
    kind: "tree", key: "rows",
    nodes: titles.map(([, t]) => ({ text: { text: t }, depth: 0, hasChildren: false, draggable: true })),
    itemKeys: titles.map(([k]) => k), selectedIndex: 0, expandedKeys: [], checkable: false,
    itemHeight: 1, cardBorders: false, toggleOnClick: false, indentCols: 1,
  }, "", 30, 8);
  const alpha = await cellOf(page, "alpha");
  const gamma = await cellOf(page, "gamma");
  await page.mouse.move(alpha.x, alpha.y);
  await page.mouse.down();
  await page.mouse.move(gamma.x, gamma.y, { steps: 4 });
  // The plugin hears where the drag is while it is held.
  await expect.poll(async () => (await heard(page)).some((e) => e.type === "drag" && e.payload.target === "c")).toBe(true);
  await page.mouse.up();
  await expect.poll(async () => (await heard(page)).find((e) => e.type === "drop")?.payload ?? null).toMatchObject({ key: "a", target: "c" });
  await expect.poll(async () => (await heard(page)).some((e) => e.type === "dragend")).toBe(true);
  expect(await page.evaluate(() => window.failures)).toEqual([]);
});

test("a board card dragged to another column is moved there", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  const card = (k) => ({ key: k, lines: [{ text: `card ${k}` }], draggable: true });
  await mountPanel(page, {
    kind: "board", key: "board",
    columns: [
      { key: "todo", heading: { text: "Todo" }, cards: [card("a"), card("b")] },
      { key: "done", heading: { text: "Done" }, cards: [card("c")] },
    ],
  }, "", 60, 16);
  const a = await cellOf(page, "card a");
  const c = await cellOf(page, "card c");
  await page.mouse.move(a.x, a.y);
  await page.mouse.down();
  await page.mouse.move(c.x, c.y, { steps: 4 });
  await page.mouse.up();
  await expect.poll(async () => (await heard(page)).find((e) => e.type === "move")?.payload ?? null)
    .toMatchObject({ key: "a", from: "todo", to: "done" });
  expect(await page.evaluate(() => window.failures)).toEqual([]);
});

test("a chord of the panel's mode is held by the server key by key, and its command runs", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  await page.evaluate(async () => {
    const { rpc } = await import(new URL("js/rpc.js", document.baseURI).href);
    await rpc("widget.mode", {
      name: "e2e-review", bindings: [["z a", "collapse_all"], ["q", "quit_panel"]],
      shortcuts: [], scoped: [], inherit_normal_bindings: false,
    });
  });
  await mountPanel(page, { kind: "button", key: "save", label: "Save" }, "e2e-review", 20, 2);
  const answers = await page.evaluate(async () => {
    const said = [];
    for (const k of ["z", "a", "z", "x", "z", "C-x", "q"]) {
      const f = await window.panel.key(k);
      said.push({ key: k, consumed: f?.consumed ?? null, chord: f?.chord ?? null, action: f?.action ?? null });
    }
    return said;
  });
  expect(answers).toEqual([
    // The chord's first key: held, nothing run yet; the chord as the
    // editor shows a key.
    { key: "z", consumed: true, chord: "Z", action: null },
    { key: "a", consumed: true, chord: "", action: "collapse_all" },
    // A key that ends no chord abandons it and is routed as any other, as
    // the editor routes a pane's panel's key: a printable one is the
    // panel's, a modified one nothing binds is the client's.
    { key: "z", consumed: true, chord: "Z", action: null },
    { key: "x", consumed: true, chord: "", action: null },
    { key: "z", consumed: true, chord: "Z", action: null },
    { key: "C-x", consumed: false, chord: "", action: null },
    { key: "q", consumed: true, chord: "", action: "quit_panel" },
  ]);
  // Each command the server resolved ran here, once.
  expect(await page.evaluate(() => window.ran)).toEqual(["collapse_all", "quit_panel"]);
  expect(await page.evaluate(() => window.failures)).toEqual([]);
});
