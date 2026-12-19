// The skin reference: static pages of the web client in each of its
// states — the start, the buffer, menus, prompts, popups, dialogs, panels,
// docks, the plugins' panels — for writing a skin without driving the
// whole client by hand.
//
// Each scene starts the real client (`fresh --web`, on a throwaway
// project, as the suite does: fixtures.mjs), drives it to a state and
// keeps the page as it is then: its DOM, with no script, beside the
// client's own stylesheets and every skin's folder. A bar on each page
// (skinref.js) puts any skin on it as the client does — the same classes,
// stylesheets, density and furniture, recorded from the client itself —
// and names the part under the pointer. The index lists the scenes, which
// scenes show each part a stylesheet styles, and the parts no scene shows.
//
// Run (from this folder, after `cargo build -p fresh-editor --features web`):
//   npm run skin-reference
// Options (environment):
//   SKIN_REF_OUT     where the pages go (default: ./skin-reference-out)
//   SKIN_REF_SKINS   your own skin folders, `:`-separated: installed as the
//                    user's skins (the folder's name is the skin's id), and
//                    linked into the pages, so an edit to their CSS shows
//                    on a reload of the page (the bar's "Reload CSS")
//   SKIN_REF_SHOTS   `1`: also a screenshot of each scene in each skin
//                    (shots/<skin>/<scene>.png), shown on the index
//   SKIN_REF_ONLY    a scene id (or a comma-separated list): only those
//   SKIN_REF_LIVE    skin ids (`,`-separated; `slate:light` for one of a
//                    pair, a bare id for each of its looks): also each scene in the
//                    running client with that skin picked, a picture at
//                    twice the pixels (live/<skin>/<viewport>/<scene>.png):
//                    what the static pages cannot show, the skin's own
//                    measures (menus and pop-ups placed, lists' rows, a
//                    terminal's size)
//   SKIN_REF_LIVE_VIEWPORTS  their sizes, `,`-separated WIDTHxHEIGHT
//                    (default: 1280x800,390x844, a desktop and a phone)
//
// Not kept: what only the running page has — hover and focus styles (the
// focused element is marked `data-ref-focus`), animations, scroll
// positions (restored by the bar), and what the page measured in the skin
// it was taken in, the default: the editor's text is laid out in its font,
// and menus, pop-ups, scrollbar thumbs and a terminal's screen are placed
// and sized by its metrics.
import { cpSync, existsSync, mkdirSync, readdirSync, readFileSync, rmSync, symlinkSync, writeFileSync } from "node:fs";
import { basename, dirname, join, resolve } from "node:path";
import { createServer } from "node:http";
import { extname } from "node:path";
import { fileURLToPath } from "node:url";
import { test, expect, startServer, Editor } from "./fixtures.mjs";

const HERE = dirname(fileURLToPath(import.meta.url));
const APP = resolve(HERE, "../app");
const OUT = resolve(process.env.SKIN_REF_OUT ?? join(HERE, "skin-reference-out"));
const AUTHOR_SKINS = (process.env.SKIN_REF_SKINS ?? "").split(":").filter((p) => p !== "").map((p) => resolve(p));
const SHOTS = process.env.SKIN_REF_SHOTS === "1";
const ONLY = (process.env.SKIN_REF_ONLY ?? "").split(",").filter((s) => s !== "");
const VIEWPORT = { width: 1280, height: 800 };
const LIVE = (process.env.SKIN_REF_LIVE ?? "").split(",").filter((s) => s !== "");
const LIVE_VIEWPORTS = (process.env.SKIN_REF_LIVE_VIEWPORTS ?? "1280x800,390x844").split(",").map((v) => {
  const [width, height] = v.split("x").map(Number);
  return { name: v, width, height };
});

// ── The scenes ───────────────────────────────────────────────────────────

// More of a project than the suite's own: a Python file for the language
// server's popups, a long file, a Markdown document with a table.
const FILES = {
  "complete.py": "import os\n\ndef greet(name):\n    return f\"hello {name}\"\n\nx = 1\n",
  "panel.py": "x = bad\ny = 2\n",
  "long.txt": Array.from({ length: 200 }, (_, i) => `line ${i + 1}: the quick brown fox jumps over the lazy dog`).join("\n") + "\n",
  "guide.md": "# A guide\n\nSome *emphasis*, some **strong** text and `code`.\n\n## A table\n\n| Name | Value |\n|------|-------|\n| one  | 1     |\n| two  | 2     |\n\n- a list item\n- another\n\n> a quote\n",
  "src/lib.rs": "pub fn add(a: i32, b: i32) -> i32 {\n    a + b\n}\n",
};

const menu = (label) => async (ed) => { await ed.openMenu(label); };
const rightClick = async (locator) => { await locator.click({ button: "right" }); };

/** @type {{id: string, group: string, title: string, about: string, open?: string, lsp?: boolean, run?: (ed: Editor, page: import("@playwright/test").Page) => Promise<void>}[]} */
const SCENES = [
  { id: "start", group: "Workbench", title: "The start", about: "The page as it opens on no file: top bar, menu bar, explorer, the Welcome screen in a tab, the status bar." },
  { id: "buffer", group: "Workbench", title: "A file in the buffer", about: "A Rust file: tabs, gutter, line numbers, syntax colours, the caret.", open: "main.rs" },
  { id: "selection", group: "Workbench", title: "Selections and carets", about: "A selection over lines, and several carets on every occurrence of a word.", open: "main.rs",
    run: async (ed) => { await ed.press("ArrowDown", "End", "Shift+ArrowUp", "Shift+ArrowUp"); } },
  { id: "carets", group: "Workbench", title: "Several carets", about: "Select All Occurrences: a caret and selection on each.", open: "main.rs",
    run: async (ed) => { await ed.press("ArrowDown", "End", "ArrowLeft", "ArrowLeft"); await ed.command("Select All Occurrences"); } },
  { id: "split", group: "Workbench", title: "Two panes", about: "The buffer split right: the active and the inactive pane, their tabs, the sash.", open: "main.rs",
    run: async (ed) => { await ed.command("View: Split Right"); } },
  { id: "long-file", group: "Workbench", title: "A long file", about: "A file longer than the screen: scrollbar, current line.", open: "long.txt",
    run: async (ed) => { await ed.press("Control+End"); await ed.command("View: Toggle Current Line Highlight"); } },
  { id: "modified-tabs", group: "Workbench", title: "Modified tabs", about: "Several tabs, one with unsaved changes.", open: "main.rs",
    run: async (ed, page) => {
      await ed.type("// edited\n");
      for (const f of ["notes.md", "utf8.txt"]) await page.locator("#sidebar .ui-list-row", { hasText: new RegExp(`^\\s*${f.replace(".", "\\.")}$`) }).dblclick();
    } },
  { id: "terminal", group: "Workbench", title: "A terminal", about: "The integrated terminal in a tab.", open: "main.rs",
    run: async (ed, page) => { await ed.press("Alt+`"); await expect(page.locator(".xterm-host, .terminal").first()).toBeVisible(); await page.waitForTimeout(800); } },

  { id: "menu-file", group: "Menus", title: "The File menu", about: "A menu bar menu: entries, keys, separators.", open: "main.rs", run: menu("File") },
  { id: "menu-edit-sub", group: "Menus", title: "A submenu", about: "The Edit menu's Settings submenu, with its checks.", open: "main.rs",
    run: async (ed, page) => { const m = await ed.openMenu("Edit"); await m.locator(".menu-item", { hasText: /^Settings/ }).hover(); await page.waitForTimeout(400); } },
  { id: "menu-view", group: "Menus", title: "Checks in a menu", about: "The View menu: checked and unchecked entries.", open: "main.rs", run: menu("View") },
  { id: "menu-editor", group: "Menus", title: "The buffer's context menu", about: "Right click in the text.", open: "main.rs",
    run: async (ed, page) => { await rightClick(page.locator(".pane.active .surface")); } },
  { id: "menu-tab", group: "Menus", title: "A tab's context menu", about: "Right click on a tab.", open: "main.rs",
    run: async (ed) => { await rightClick(ed.activeTab); } },
  { id: "menu-explorer", group: "Menus", title: "The explorer's context menu", about: "Right click on a file in the explorer.", open: "main.rs",
    run: async (ed, page) => { await rightClick(page.locator("#sidebar .ui-list-row", { hasText: /^\s*notes\.md$/ })); } },
  { id: "skin-picker", group: "Menus", title: "The skin picker", about: "The top bar's skin button, open.", open: "main.rs",
    run: async (ed, page) => { await page.locator("#skin-btn").click(); await page.waitForTimeout(300); } },

  { id: "palette-commands", group: "Prompts", title: "The command palette", about: "The prompt with its list: the selected entry, keys, matches.", open: "main.rs",
    run: async (ed) => { await ed.press("Control+p"); await expect(ed.prompt).toBeVisible(); await ed.type("tog"); } },
  { id: "palette-files", group: "Prompts", title: "Open File", about: "The file finder.", open: "main.rs",
    run: async (ed) => { await ed.press("Control+'"); await expect(ed.prompt).toBeVisible(); } },
  { id: "goto-line", group: "Prompts", title: "Go to Line", about: "A prompt without a list.", open: "main.rs",
    run: async (ed) => { const m = await ed.openMenu("Go"); await ed.menuItem(m, "Go to Line…").click(); await expect(ed.prompt).toBeVisible(); } },
  { id: "find", group: "Prompts", title: "Find", about: "The find bar over the buffer, with the matches marked.", open: "long.txt",
    run: async (ed, page) => { const m = await ed.openMenu("Edit"); await ed.menuItem(m, "Find…").click(); await expect(page.locator(":is(input, textarea, [contenteditable]):focus")).toBeVisible(); await ed.type("fox"); } },
  { id: "search-replace", group: "Prompts", title: "Search and Replace in Project", about: "The plugin's prompt over the project.", open: "main.rs",
    run: async (ed) => { await ed.command("Search and Replace in Project"); await ed.type("line"); } },

  { id: "completion", group: "Language server", title: "Completion", about: "The completion list and its documentation popup.", open: "complete.py", lsp: true,
    run: async (ed, page) => { await expect(ed.facts).toContainText("LSP python"); await ed.press("Control+End"); await ed.press("Control+Space"); await expect(page.locator("#popup")).toBeVisible(); } },
  { id: "diagnostics", group: "Language server", title: "Diagnostics", about: "A warning marked in the buffer and counted in the status bar.", open: "panel.py", lsp: true,
    run: async (ed) => { await expect(ed.facts).toContainText("W:1"); } },
  { id: "diagnostics-panel", group: "Language server", title: "The diagnostics panel", about: "The plugin's panel in the utility dock.", open: "panel.py", lsp: true,
    run: async (ed) => { await expect(ed.facts).toContainText("W:1"); await ed.command("Show Diagnostics Panel"); } },

  { id: "settings", group: "Dialogs", title: "Settings", about: "All Settings: pages, sections, entries, controls.", open: "main.rs",
    run: async (ed, page) => {
      const m = await ed.openMenu("Edit");
      await m.locator(".menu-item", { hasText: /^Settings/ }).hover();
      await page.locator(".menu-item", { hasText: /^All Settings…/ }).click();
      await expect(page.locator(".settings, .settings-modal").first()).toBeVisible();
    } },
  { id: "unsaved-close", group: "Dialogs", title: "Closing an unsaved file", about: "The question a modified tab's close asks.", open: "main.rs",
    run: async (ed, page) => { await ed.type("// edited\n"); await ed.activeTab.locator(".x, .close").first().click(); await page.waitForTimeout(500); } },

  { id: "markdown-compose", group: "Plugins", title: "Markdown compose", about: "A Markdown file drawn as a document: headings, emphasis, a table, a list.", open: "guide.md",
    run: async (ed) => { await ed.command("Markdown: Toggle Compose/Preview"); } },
  { id: "markdown-toc", group: "Plugins", title: "Markdown contents", about: "The headings in a sidebar section.", open: "guide.md",
    run: async (ed) => { await ed.command("Markdown: Toggle Table of Contents"); } },
  { id: "git-log", group: "Plugins", title: "Git log", about: "The commits beside the selected one's diff: a buffer group.", open: "main.rs",
    run: async (ed) => { await ed.command("Git Log"); } },
  { id: "git-blame", group: "Plugins", title: "Git blame", about: "The file with a header over each block.", open: "main.rs",
    run: async (ed) => { await ed.command("Git Blame"); } },
  { id: "live-diff", group: "Plugins", title: "Live diff", about: "A buffer's changes against HEAD, the old line above the new.", open: "main.rs",
    run: async (ed) => { await ed.command("Live Diff: Toggle (Buffer)"); await ed.press("ArrowDown", "End"); await ed.type(" // changed"); } },
  { id: "orchestrator", group: "Plugins", title: "The Orchestrator dock", about: "Workspaces in the dock: rows, groups, actions.", open: "main.rs",
    run: async (ed, page) => { await ed.command("Orchestrator: Open"); await expect(page.locator(".wtree-row").first()).toBeVisible(); } },
  { id: "workboard", group: "Plugins", title: "The Workboard", about: "The board over the whole page: lens tabs, a tree with columns, hints.", open: "main.rs",
    run: async (ed, page) => { await ed.command("Workboard: Open"); await expect(page.locator(".float-layer .wpanel")).toBeVisible(); await page.waitForTimeout(600); } },
  { id: "workboard-board", group: "Plugins", title: "The Workboard's board", about: "The Board lens: columns of cards.", open: "main.rs",
    run: async (ed, page) => { await ed.command("Workboard: Open"); await expect(page.locator(".float-layer .wpanel")).toBeVisible(); await page.waitForTimeout(600); await ed.press("Alt+4"); await page.waitForTimeout(600); } },
  { id: "workboard-page", group: "Plugins", title: "A Workboard form", about: "A card's page: fields, a dropdown, buttons.", open: "main.rs",
    run: async (ed, page) => { await ed.command("Workboard: Open"); await expect(page.locator(".float-layer .wpanel")).toBeVisible(); await page.waitForTimeout(600); await ed.press("Alt+a"); await page.waitForTimeout(600); } },
];

// ── Taking a page ────────────────────────────────────────────────────────

// The page as it is, without its scripts, in no skin: its own state
// written into the DOM (fields' values, checks, scroll offsets, the focus),
// pictures made plain images, and what a skin adds taken off.
async function snapshot(page) {
  return page.evaluate(async () => {
    for (const el of document.querySelectorAll("input, textarea, select")) {
      if (el instanceof HTMLInputElement) {
        if (el.type === "checkbox" || el.type === "radio") el.toggleAttribute("checked", el.checked);
        else el.setAttribute("value", el.value);
      } else if (el instanceof HTMLTextAreaElement) el.textContent = el.value;
      else if (el instanceof HTMLSelectElement) for (const o of el.options) o.toggleAttribute("selected", o.selected);
    }
    for (const el of document.querySelectorAll("[data-ref-scroll], [data-ref-focus]")) { el.removeAttribute("data-ref-scroll"); el.removeAttribute("data-ref-focus"); }
    for (const el of document.querySelectorAll("*")) if (el.scrollTop !== 0 || el.scrollLeft !== 0) el.setAttribute("data-ref-scroll", `${el.scrollLeft},${el.scrollTop}`);
    document.activeElement?.setAttribute("data-ref-focus", "");
    // A picture's bytes, wherever they came from.
    const dataUrl = async (src) => {
      const blob = await (await fetch(src)).blob();
      return await new Promise((ok) => { const r = new FileReader(); r.onload = () => ok(String(r.result)); r.onerror = () => ok(src); r.readAsDataURL(blob); });
    };
    for (const img of document.querySelectorAll("img")) {
      const src = img.getAttribute("src") ?? "";
      if (src !== "" && !src.startsWith("data:")) { try { img.setAttribute("src", await dataUrl(img.src)); } catch { /* left as it was */ } }
    }
    const canvases = [...document.querySelectorAll("canvas")].map((c) => { try { return c.toDataURL(); } catch { return ""; } });
    const clone = /** @type {HTMLElement} */ (document.documentElement.cloneNode(true));
    clone.querySelectorAll("canvas").forEach((c, i) => {
      const img = document.createElement("img");
      img.setAttribute("src", canvases[i] ?? "");
      for (const a of ["class", "style", "width", "height"]) { const v = c.getAttribute(a); if (v !== null) img.setAttribute(a, v); }
      c.replaceWith(img);
    });
    clone.querySelectorAll("script, link[data-skin], link[rel=modulepreload]").forEach((e) => { e.remove(); });
    const device = clone.querySelector("#device");
    if (device !== null) device.textContent = "";
    for (const c of [...clone.classList]) if (c.startsWith("skin-") || c.startsWith("frame-") || c.startsWith("ground-")) clone.classList.remove(c);
    clone.style.removeProperty("--ui-scale");
    // The parts on show: each element's id and classes.
    const parts = new Set();
    for (const el of document.body.querySelectorAll("*")) {
      if (el.closest("#device") !== null) continue;
      if (el.id !== "") parts.add(`#${el.id}`);
      for (const c of el.classList) parts.add(`.${c}`);
    }
    return { html: `<!doctype html>\n${clone.outerHTML}`, parts: [...parts].sort() };
  });
}

// Pick skin `skin` on a page of `server` (open on main.rs) as a user does,
// from the palette's Select Skin…: with its editor theme.
async function pickSkin(page, server, skin) {
  const ed = new Editor(page, server);
  // The file the address opens has the keyboard first (it would close a
  // picker opened before it).
  await expect(ed.activeTab).toContainText("main.rs");
  await expect(page.locator("textarea:focus")).toHaveCount(1);
  // The palette's Select Skin… (its prompt is the picker's next).
  await ed.menuItem(await ed.openMenu("View"), "Command Palette…").click();
  await expect(ed.prompt.locator("input")).toHaveValue(">");
  await page.keyboard.type("Select Skin…");
  await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText("Select Skin…");
  await page.keyboard.press("Enter");
  await expect(ed.prompt.locator(".label")).toHaveText("Skin");
  await expect(ed.prompt.locator("input")).toBeFocused();
  await page.keyboard.type(skin.name);
  await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText(skin.name);
  await page.keyboard.press("Enter");
  await expect(page.locator("#status-left")).toContainText(`Skin: ${skin.name}`);
}

// What the client puts on the page for skin `id` in look `look` (its
// light or dark half, as the system prefers; for a skin with no theme of its
// own, the config's theme it paints in): read off the page it draws, so the
// pages put it on exactly as the client does.
async function skinAsApplied(page, server, skin, look) {
  await useLook(page, server, look);
  await page.goto(server.entry(`?skin=${encodeURIComponent(skin.id)}&open=main.rs`), { waitUntil: "domcontentloaded" });
  await expect(page.locator("#skin-btn")).toHaveText(skin.name);
  await expect.poll(() => page.locator("link[data-skin]").count()).toBeGreaterThan(0);
  await page.evaluate(() => document.fonts.ready);
  // Every skin paints its theme as it goes on (the theme plugin, once the
  // client is up).
  await expect.poll(() => page.evaluate(() => document.documentElement.classList.contains("ground-light") || document.documentElement.classList.contains("ground-dark"))).toBe(true);
  await page.waitForTimeout(200);
  const themed = true;
  return page.evaluate(async (themed) => {
    const html = document.documentElement;
    // A user's skin is served through its workspace; the pages keep every
    // skin in skins/<id>/.
    const local = (href) => href.replace(/^.*?(skins\/[^/]+\/)/, "$1");
    // Each skin's files as the server serves them: its stylesheet and what
    // that loads (fonts, pictures), base64, by their path in its folder.
    const files = {};
    const base64 = (buf) => { let s = ""; const b = new Uint8Array(buf); for (let i = 0; i < b.length; i += 0x8000) s += String.fromCharCode(...b.subarray(i, i + 0x8000)); return btoa(s); };
    for (const link of document.querySelectorAll("link[data-skin]")) {
      const id = link.dataset.skin;
      const sheet = link.href;
      const root = sheet.slice(0, sheet.lastIndexOf("/") + 1);
      const mine = (files[id] = {});
      const queue = [sheet];
      while (queue.length > 0) {
        const url = queue.shift();
        const rel = url.slice(root.length).split(/[?#]/)[0];
        if (rel in mine) continue;
        const r = await fetch(url);
        if (!r.ok) continue;
        const buf = await r.arrayBuffer();
        mine[rel] = base64(buf);
        if (!rel.endsWith(".css")) continue;
        const css = new TextDecoder().decode(buf);
        for (const m of css.matchAll(/url\(\s*(['"]?)([^'")]+)\1\s*\)/g)) {
          if (/^(data:|#)/.test(m[2])) continue;
          const next = new URL(m[2], url).href;
          if (next.startsWith(root)) queue.push(next);
        }
      }
    }
    return {
      classes: [...html.classList].filter((c) => c.startsWith("skin-") || c.startsWith("frame-") || c.startsWith("ground-")),
      scale: html.style.getPropertyValue("--ui-scale"),
      stylesheets: [...document.querySelectorAll("link[data-skin]")].map((l) => local(l.getAttribute("href") ?? "")),
      furniture: document.querySelector("#device")?.innerHTML ?? "",
      // The editor theme's colours, as the client set them on <html>.
      themeVars: themed ? Object.fromEntries([...html.style].filter((k) => k.startsWith("--") && !["--ui-scale", "--lh", "--editor-zoom"].includes(k)).map((k) => [k, html.style.getPropertyValue(k)])) : null,
      files,
    };
  }, themed);
}

const kept = (b64) => Buffer.from(b64 ?? "", "base64");

// The looks a skin is recorded in: a skin with a light and a dark theme in
// each (the system's preference picks one in the client); one with a single
// theme in it alone; one with none (Classic) in the config's theme, a dark
// and a light one, as the client paints it. Each is an entry of the
// reference's skins: `id` the skin's, `:light` / `:dark` after it for one
// of two.
/** A look: the system's colour scheme, and the config's theme. */
function looksOf(s) {
  const pair = s.themes ?? null;
  if (pair !== null && pair.light !== pair.dark) return [{ suffix: "", said: "", scheme: "dark", theme: null }, { suffix: ":light", said: " (light)", scheme: "light", theme: null }];
  if (pair !== null || (s.theme !== null && s.theme !== undefined)) return [{ suffix: "", said: "", scheme: "dark", theme: null }];
  return [{ suffix: "", said: " (high-contrast)", scheme: "dark", theme: "high-contrast" }, { suffix: ":light", said: " (light theme)", scheme: "light", theme: "light" }];
}
// Put look `look` on: the system's scheme, and the config's theme for a
// skin that paints in it.
async function useLook(page, server, look) {
  await page.emulateMedia({ colorScheme: look.scheme });
  await server.api("config.save", { path: "theme", value: look.theme ?? "high-contrast" });
}

// ── The pages around them ────────────────────────────────────────────────

const esc = (s) => String(s).replace(/[&<>"]/g, (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" })[c]);

// Every id and class a stylesheet styles, by the files that style it.
function styledParts(files) {
  const styled = new Map();
  for (const [name, file] of files) {
    const css = readFileSync(file, "utf8").replace(/\/\*[\s\S]*?\*\//g, "");
    // Selectors only: what comes before each block.
    for (const block of css.split("{").slice(0, -1)) {
      const selector = block.split(/[;}]/).at(-1) ?? "";
      for (const m of selector.matchAll(/(?<![\w-])([#.][a-zA-Z][\w-]*)/g)) {
        if (/^#[0-9a-fA-F]{3,8}$/.test(m[1])) continue;
        if (!styled.has(m[1])) styled.set(m[1], new Set());
        styled.get(m[1]).add(name);
      }
    }
  }
  return styled;
}

function indexPage(scenes, skins, styled) {
  const groups = [...new Set(scenes.map((s) => s.group))];
  const shown = new Map();
  for (const s of scenes) for (const p of s.parts ?? []) { if (!shown.has(p)) shown.set(p, []); shown.get(p).push(s.id); }
  const card = (s) => `<a class="card${s.error ? " failed" : ""}" href="${s.error ? "#" : `${s.id}.html`}" data-scene="${s.id}">
      ${SHOTS && !s.error ? `<img loading="lazy" data-shot="${s.id}" alt="">` : ""}
      <b>${esc(s.title)}</b><span>${esc(s.about)}</span>${s.error ? `<em>Not taken: ${esc(s.error)}</em>` : ""}</a>`;
  const partRow = (p) => `<tr><td><code>${esc(p)}</code></td><td>${[...(styled.get(p) ?? [])].map(esc).join(", ")}</td><td>${(shown.get(p) ?? []).map((id) => `<a href="${id}.html">${id}</a>`).join(" ")}</td></tr>`;
  const parts = [...new Set([...styled.keys(), ...shown.keys()])].sort();
  const unseen = [...styled.keys()].filter((p) => !shown.has(p)).sort();
  return `<!doctype html>
<html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1">
<title>Skin reference</title>
<style>
  :root { color-scheme: light dark; --bg: #fff; --fg: #1d1d1f; --muted: #6e6e73; --line: #e3e3e6; --card: #f6f6f8; --accent: #5e6ad2; --bad: #c0392b; }
  @media (prefers-color-scheme: dark) { :root { --bg: #111113; --fg: #ececef; --muted: #9b9ba3; --line: #2a2a2f; --card: #1a1a1e; } }
  body { margin: 0; background: var(--bg); color: var(--fg); font: 14px/1.5 system-ui, sans-serif; }
  main { max-width: 1200px; margin: 0 auto; padding: 24px 16px 64px; }
  h1 { font-size: 24px; margin: 0 0 4px; } h2 { font-size: 17px; margin: 32px 0 12px; }
  p { color: var(--muted); max-width: 760px; }
  code { font: 12.5px ui-monospace, monospace; }
  .bar { display: flex; flex-wrap: wrap; gap: 8px; align-items: center; margin: 16px 0; }
  select { font: inherit; padding: 4px 8px; }
  .grid { display: grid; grid-template-columns: repeat(auto-fill, minmax(260px, 1fr)); gap: 12px; }
  .card { display: flex; flex-direction: column; gap: 4px; padding: 12px; border: 1px solid var(--line); border-radius: 8px; background: var(--card); color: inherit; text-decoration: none; }
  .card:hover { border-color: var(--accent); }
  .card img { width: 100%; aspect-ratio: 16 / 10; object-fit: cover; object-position: top left; border-radius: 4px; border: 1px solid var(--line); background: var(--bg); }
  .card span { color: var(--muted); font-size: 13px; }
  .card.failed { opacity: .6; cursor: default; } .card em { color: var(--bad); font-size: 12px; font-style: normal; }
  table { border-collapse: collapse; width: 100%; font-size: 13px; } td, th { text-align: left; padding: 4px 8px; border-bottom: 1px solid var(--line); vertical-align: top; }
  td a { margin-right: 6px; color: var(--accent); }
  .unseen { columns: 4 180px; font-size: 13px; }
  input[type=search] { font: inherit; padding: 4px 8px; width: 260px; }
</style></head>
<body><main>
<h1>Skin reference</h1>
<p>The web client in each of its states, kept as static pages: open one and put any skin on it from the bar at its foot.
A skin is a folder with a <code>skin.css</code> (and optionally a <code>furniture.html</code> and a <code>theme.json</code>), styling the parts listed below.
Your own skin, from <code>SKIN_REF_SKINS</code>, is linked here: edit its CSS and press the bar's <b>Reload CSS</b>.
The bar also names the part under the pointer; <b>H</b> hides it. Not kept: hover and focus styles, animations, and what the page measured in the skin it was taken in (Default): where menus and pop-ups open, scrollbar thumbs, a terminal's size. The pictures below are of these pages.</p>
<div class="bar"><label>Skin: <select id="skin">${skins.map((s) => `<option value="${esc(s.id)}">${esc(s.name)}</option>`).join("")}</select></label></div>
${groups.map((g) => `<h2>${esc(g)}</h2><div class="grid">${scenes.filter((s) => s.group === g).map(card).join("")}</div>`).join("\n")}
<h2>Parts</h2>
<p>Each id and class a stylesheet styles or a scene shows: which stylesheets style it, and the scenes that show it.</p>
<div class="bar"><input type="search" id="filter" placeholder="Filter parts…"></div>
<table id="parts"><thead><tr><th>Part</th><th>Styled by</th><th>Shown in</th></tr></thead><tbody>${parts.map(partRow).join("")}</tbody></table>
<h2>Styled, but in no scene</h2>
<p>Parts a stylesheet styles that none of these scenes shows: states the generator does not reach yet, or rules that style nothing any more.</p>
<div class="unseen">${unseen.map((p) => `<div><code>${esc(p)}</code></div>`).join("")}</div>
</main>
<script>
  const KEY = "skinref.skin";
  const sel = document.getElementById("skin");
  try { const k = localStorage.getItem(KEY); if (k && [...sel.options].some((o) => o.value === k)) sel.value = k; } catch {}
  const shots = () => { for (const img of document.querySelectorAll("img[data-shot]")) img.src = "shots/" + sel.value.replace(":", "-") + "/" + img.dataset.shot + ".png"; };
  sel.addEventListener("change", () => { try { localStorage.setItem(KEY, sel.value); } catch {} shots(); });
  shots();
  document.getElementById("filter").addEventListener("input", (e) => {
    const q = e.target.value.toLowerCase();
    for (const tr of document.querySelectorAll("#parts tbody tr")) tr.hidden = q !== "" && !tr.textContent.toLowerCase().includes(q);
  });
</script>
</body></html>
`;
}

// The folder `dir` over HTTP on a free local port.
const TYPES = { ".html": "text/html", ".js": "text/javascript", ".css": "text/css", ".png": "image/png", ".svg": "image/svg+xml", ".woff2": "font/woff2", ".woff": "font/woff", ".ttf": "font/ttf", ".json": "application/json", ".gif": "image/gif", ".jpg": "image/jpeg" };
async function serve(dir) {
  const server = createServer((req, res) => {
    const path = join(dir, decodeURIComponent(new URL(req.url ?? "/", "http://x").pathname));
    if (!path.startsWith(dir) || !existsSync(path)) { res.writeHead(404); res.end(); return; }
    res.writeHead(200, { "content-type": TYPES[extname(path)] ?? "application/octet-stream" });
    res.end(readFileSync(path));
  });
  await new Promise((ok) => server.listen(0, "127.0.0.1", ok));
  const { port } = /** @type {import("node:net").AddressInfo} */ (server.address());
  return { url: `http://127.0.0.1:${port}/`, close: () => new Promise((ok) => server.close(ok)) };
}

// ── The run ──────────────────────────────────────────────────────────────

test("skin reference", async ({ browser }) => {
  test.setTimeout(0);
  const scenes = SCENES.filter((s) => ONLY.length === 0 || ONLY.includes(s.id));

  rmSync(OUT, { recursive: true, force: true });
  mkdirSync(OUT, { recursive: true });
  // The client's own stylesheets and what they load, and the built-in skins.
  for (const name of readdirSync(APP)) {
    if (["js", "tree", "plugins", "test", "skins", "index.html"].includes(name)) continue;
    cpSync(join(APP, name), join(OUT, name), { recursive: true });
  }
  cpSync(join(HERE, "skin-reference", "skinref.js"), join(OUT, "skinref.js"));

  const start = async (scene) => {
    const server = await startServer(FILES, scene?.lsp ? {} : null);
    for (const dir of AUTHOR_SKINS) {
      const target = join(server.home, ".config/fresh/web-skins", basename(dir));
      mkdirSync(dirname(target), { recursive: true });
      symlinkSync(dir, target, "dir");
    }
    return server;
  };
  const newPage = async () => (await browser.newContext({ viewport: VIEWPORT })).newPage();

  // The skins, as the server lists them and the client puts them on.
  const skins = [];
  {
    const server = await start(null);
    const page = await newPage();
    try {
      const listed = (await server.api("skin.list", { workspace: server.hello.workspaces[0].id })).skins;
      for (const s of listed) for (const look of looksOf(s)) {
        const { files, ...applied } = await skinAsApplied(page, server, s, look);
        skins.push({ id: `${s.id}${look.suffix}`, skin: s.id, name: `${s.name}${look.said}`, label: s.name, look, description: s.description, ...applied });
        for (const [id, kept] of Object.entries(files)) {
          for (const [rel, b64] of Object.entries(kept)) {
            const file = join(OUT, "skins", id, rel);
            if (existsSync(file)) continue;
            mkdirSync(dirname(file), { recursive: true });
            writeFileSync(file, Buffer.from(b64, "base64"));
          }
        }
        // An author's skin is their folder itself, linked: an edit shows on
        // a reload of the page. (Theirs is the one the server read from it.)
        const css = kept(files[s.id]?.["skin.css"]);
        const dir = AUTHOR_SKINS.find((d) => s.source === "user" && existsSync(join(d, "skin.css")) && readFileSync(join(d, "skin.css")).equals(css));
        if (dir !== undefined) {
          rmSync(join(OUT, "skins", s.id), { recursive: true, force: true });
          symlinkSync(dir, join(OUT, "skins", s.id), "dir");
        }
      }
    } finally {
      await server.api("config.save", { path: "theme", value: "high-contrast" });
      await page.context().close();
      await server.stop();
    }
  }

  const taken = [];
  for (const scene of scenes) {
    const server = await start(scene);
    const page = await newPage();
    const ed = new Editor(page, server);
    const said = [];
    page.on("console", (m) => { if (m.type() === "error" || m.type() === "warning") said.push(`${m.type()}: ${m.text()}`); });
    page.on("pageerror", (e) => { said.push(`pageerror: ${e.message}`); });
    try {
      if (scene.open) await ed.open(scene.open);
      else await ed.goto();
      await scene.run?.(ed, page);
      // What the step started settles: a server's answer, a font, a frame.
      await page.waitForTimeout(400);
      await page.evaluate(() => document.fonts.ready);
      const { html, parts } = await snapshot(page);
      const scripts = `<script src="skinref-data.js"></script>\n<script src="skinref.js"></script>\n`;
      writeFileSync(join(OUT, `${scene.id}.html`), html.replace(/<\/body>(?![\s\S]*<\/body>)/, `${scripts}</body>`));
      taken.push({ ...scene, parts });
      console.log(`took ${scene.id}`);
    } catch (e) {
      const error = String(e?.message ?? e).split("\n")[0];
      taken.push({ ...scene, error });
      // How far it got.
      mkdirSync(join(OUT, "failed"), { recursive: true });
      await page.screenshot({ path: join(OUT, "failed", `${scene.id}.png`) }).catch(() => {});
      console.log(`did not take ${scene.id}: ${error}`);
      for (const line of said) console.log(`  ${line}`);
    } finally {
      await page.context().close();
      await server.stop();
    }
  }

  const data = {
    skins,
    scenes: taken.filter((s) => !s.error).map(({ id, group, title, about }) => ({ id, group, title, about })),
  };
  writeFileSync(join(OUT, "skinref-data.js"), `window.SKINREF = ${JSON.stringify(data, null, 1)};\n`);
  const sheets = [["style.css", join(APP, "style.css")], ["frame.css", join(APP, "frame.css")]];
  for (const s of skins) for (const href of s.stylesheets) {
    const file = join(OUT, href);
    if (existsSync(file) && !sheets.some(([n]) => n === href)) sheets.push([href, file]);
  }
  writeFileSync(join(OUT, "index.html"), indexPage(taken, skins, styledParts(sheets)));

  if (SHOTS) {
    // Served, not opened as files: a skin's fonts load only from an origin.
    const site = await serve(OUT);
    const page = await newPage();
    for (const skin of skins) {
      const shotDir = skin.id.replace(":", "-");
      mkdirSync(join(OUT, "shots", shotDir), { recursive: true });
      for (const scene of data.scenes) {
        // (A query per skin: a change of hash alone loads nothing.)
        await page.goto(`${site.url}${scene.id}.html?skin=${encodeURIComponent(skin.id)}#skin=${encodeURIComponent(skin.id)}&bar=hidden`);
        await page.waitForFunction(() => document.documentElement.dataset.skinrefReady === "1");
        await page.screenshot({ path: join(OUT, "shots", shotDir, `${scene.id}.png`) });
      }
    }
    await page.context().close();
    await site.close();
  }

  // Each scene again in the running client, in each skin asked for: the
  // skin picked, then the scene's steps, at each viewport.
  for (const asked of LIVE) {
    // A bare id: each of the skin's looks.
    const looks = skins.filter((s) => s.id === asked || (!asked.includes(":") && s.skin === asked));
    if (looks.length === 0) { console.log(`no skin ${asked}: not taken live`); continue; }
    for (const skin of looks) for (const vp of LIVE_VIEWPORTS) {
      const id = skin.id.replace(":", "-");
      const dir = join(OUT, "live", id, vp.name);
      mkdirSync(dir, { recursive: true });
      for (const scene of scenes) {
        const server = await start(scene);
        const context = await browser.newContext({ viewport: { width: vp.width, height: vp.height }, deviceScaleFactor: 2 });
        const page = await context.newPage();
        const ed = new Editor(page, server);
        try {
          await useLook(page, server, skin.look);
          await page.goto(server.entry(`?skin=${encodeURIComponent(skin.skin)}&open=main.rs`), { waitUntil: "domcontentloaded" });
          await expect(page.locator("#skin-btn")).toHaveText(skin.label);
          await pickSkin(page, server, { name: skin.label });
          // The choice is kept (the config's): the scene's own address keeps the skin.
          if (scene.open) await ed.open(scene.open);
          else await ed.goto();
          await scene.run?.(ed, page);
          await page.waitForTimeout(400);
          await page.evaluate(() => document.fonts.ready);
          await page.screenshot({ path: join(dir, `${scene.id}.png`) });
          console.log(`took ${scene.id} live in ${skin.id} at ${vp.name}`);
        } catch (e) {
          await page.screenshot({ path: join(dir, `${scene.id}.failed.png`) }).catch(() => {});
          console.log(`did not take ${scene.id} live in ${skin.id} at ${vp.name}: ${String(e?.message ?? e).split("\n")[0]}`);
        } finally {
          await context.close();
          await server.stop();
        }
      }
    }
  }

  const failed = taken.filter((s) => s.error);
  console.log(`\n${taken.length - failed.length} of ${taken.length} scenes taken in ${OUT}`);
  console.log(`Serve the folder to view it (a skin's fonts load only over HTTP), e.g.: python3 -m http.server -d ${OUT}`);
  for (const s of failed) console.log(`  not taken: ${s.id}: ${s.error}`);
});
