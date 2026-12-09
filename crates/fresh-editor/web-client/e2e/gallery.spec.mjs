// The workspace gallery: opened from the Orchestrator's dock (or the
// palette), a card per workspace, each a miniature of what its editor
// shows (a workspace shown before and left keeps the rows it was drawn
// at); a click on a card, or the arrows and Enter, switch to that
// workspace in place.
import { mkdtempSync, mkdirSync, writeFileSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const server = useServer({ "gallery.txt": "alpha\nbeta\ngamma\n" });

// Operation `op` of a client of the server's own (not the page's).
async function api(srv, op, args) {
  const call = async (body) => {
    const headers = { "Content-Type": "application/json", Authorization: `Bearer ${srv.token()}` };
    const r = await fetch(`${srv.url}api`, { method: "POST", headers, body: JSON.stringify(body) });
    const j = await r.json();
    if (j.error) throw new Error(`${body.op}: ${j.error.message}`);
    return j.ok;
  };
  const { client } = await call({ op: "hello" });
  return call({ ...args, op, client });
}

test("the gallery shows each workspace's miniature and switches on a click and on Enter", async ({ page }) => {
  const outside = mkdtempSync(join(tmpdir(), "fresh-web-e2e-gallery-"));
  const folder = join(outside, "hive");
  mkdirSync(folder);
  writeFileSync(join(folder, "b.txt"), "bee\nbuzz\nhoney\n");
  try {
    const ed = new Editor(page, server());
    await ed.open("gallery.txt");
    const hiveId = (await api(server(), "workspace.open", { root: folder, trusted: true, name: "hive", workspace: null })).workspace.id;

    // Into the second workspace through the dock, a file opened there,
    // then back: the page has drawn both.
    await ed.command("Orchestrator: Open");
    const row = (name) => page.locator(".wtree-row", { hasText: new RegExp(`^\\s*${name}\\b`) }).first();
    await row("hive").click();
    await expect(page.locator("#ws-name")).toContainText("hive");
    await page.locator("#sidebar .ui-list-row").filter({ hasText: /^\s*b\.txt$/ }).dblclick();
    await expect(ed.activeTab).toHaveText("b.txt×");
    await ed.expectLine(2, "honey");
    await row("project").click();
    await expect(page.locator("#ws-name")).toContainText("project");
    await ed.expectLine(2, "gamma");

    // The dock's Gallery: a card per workspace, named, each its editor in
    // miniature: the one shown, and the one left with all its rows.
    await page.locator(".wbutton", { hasText: /^Gallery$/ }).click();
    const cards = page.locator(".gallery-card");
    await expect(cards).toHaveCount(2);
    await expect(cards.locator(".gallery-name")).toHaveText(["project", "hive"]);
    const project = cards.filter({ has: page.locator(".gallery-name", { hasText: /^project$/ }) });
    const hive = cards.filter({ has: page.locator(".gallery-name", { hasText: /^hive$/ }) });
    await expect(project.locator(".gallery-pane .text .row").nth(2)).toHaveText("gamma");
    await expect(hive.locator(".gallery-pane .text .row").nth(2)).toHaveText("honey");
    await expect(project).toHaveClass(/\bsel\b/);
    await expect(project).toBeFocused();

    // A click on a card switches to its workspace.
    await hive.click();
    await expect(page.locator(".gallery")).toHaveCount(0);
    await expect(page.locator("#ws-name")).toContainText("hive");
    await expect(ed.activeTab).toHaveText("b.txt×");

    // From the palette; the arrows move the selection (and the keyboard),
    // Enter switches.
    await ed.command("Workspaces: Gallery");
    await expect(hive).toBeFocused();
    await page.keyboard.press("ArrowLeft");
    await expect(project).toBeFocused();
    await expect(project).toHaveClass(/\bsel\b/);
    await expect(hive).not.toHaveClass(/\bsel\b/);
    await page.keyboard.press("Enter");
    await expect(page.locator(".gallery")).toHaveCount(0);
    await expect(page.locator("#ws-name")).toContainText("project");
    await ed.expectLine(0, "alpha");

    // Escape closes it where it is.
    await ed.command("Workspaces: Gallery");
    await expect(project).toBeFocused();
    await page.keyboard.press("Escape");
    await expect(page.locator(".gallery")).toHaveCount(0);
    await expect(page.locator("#ws-name")).toContainText("project");
    expect(ed.consoleErrors).toEqual([]);
    await api(server(), "workspace.close", { workspace: hiveId });
  } finally {
    rmSync(outside, { recursive: true, force: true });
  }
});

test("Alt+Q held steps through the workspaces in the gallery; letting Alt go switches to the one selected", async ({ page }) => {
  const outside = mkdtempSync(join(tmpdir(), "fresh-web-e2e-switch-"));
  const names = ["north", "south"];
  for (const n of names) {
    mkdirSync(join(outside, n));
    writeFileSync(join(outside, n, `${n}.txt`), `${n}\n`);
  }
  try {
    const ed = new Editor(page, server());
    await ed.open("gallery.txt");
    const opened = [];
    for (const n of names) opened.push((await api(server(), "workspace.open", { root: join(outside, n), trusted: true, name: n, workspace: null })).workspace.id);
    // The page knows all three (the dock lists them).
    await ed.command("Orchestrator: Open");
    for (const n of names) await expect(page.locator(".wtree-row", { hasText: new RegExp(`^\\s*${n}\\b`) }).first()).toBeVisible();
    await page.locator("#input").focus();
    const sel = page.locator(".gallery-card.sel .gallery-name");

    // Alt held: the first Q opens the switcher on the next workspace, the
    // second moves on; letting Alt go switches there.
    await page.keyboard.down("Alt");
    await page.keyboard.press("q");
    await expect(page.locator(".gallery.held")).toBeVisible();
    await expect(sel).toHaveText("north");
    await page.keyboard.press("q");
    await expect(sel).toHaveText("south");
    await page.keyboard.up("Alt");
    await expect(page.locator(".gallery")).toHaveCount(0);
    await expect(page.locator("#ws-name")).toContainText("south");

    // Alt+Shift+Q steps back, round the list.
    await page.keyboard.down("Alt");
    await page.keyboard.press("Shift+q");
    await expect(sel).toHaveText("north");
    await page.keyboard.up("Alt");
    await expect(page.locator("#ws-name")).toContainText("north");
    expect(ed.consoleErrors).toEqual([]);
    for (const id of opened) await api(server(), "workspace.close", { workspace: id });
  } finally {
    rmSync(outside, { recursive: true, force: true });
  }
});

test("from a terminal, Alt+Q opens the switcher; a terminal's miniature follows what it is written while the gallery is open", async ({ page }) => {
  const outside = mkdtempSync(join(tmpdir(), "fresh-web-e2e-term-"));
  mkdirSync(join(outside, "west"));
  writeFileSync(join(outside, "west", "w.txt"), "west\n");
  try {
    const ed = new Editor(page, server());
    await ed.open("gallery.txt");
    const ws = new URL(page.url()).searchParams.get("ws");
    const west = (await api(server(), "workspace.open", { root: join(outside, "west"), trusted: true, name: "west", workspace: null })).workspace.id;
    await ed.command("Orchestrator: Open");
    await expect(page.locator(".wtree-row", { hasText: /^\s*west\b/ }).first()).toBeVisible();

    // A terminal, holding the keyboard.
    await page.locator("#input").focus();
    await page.keyboard.press("Alt+`");
    await expect(page.locator(".pane.active.terminal")).toBeVisible();
    await expect(page.locator(".pane.active .xterm-helper-textarea")).toBeFocused();
    // Alt+Q there is the switcher's, not the shell's.
    await page.keyboard.down("Alt");
    await page.keyboard.press("q");
    await expect(page.locator(".gallery.held")).toBeVisible();
    await expect(page.locator(".gallery-card.sel .gallery-name")).toHaveText("west");
    await page.keyboard.press("Escape");
    await page.keyboard.up("Alt");
    await expect(page.locator(".gallery")).toHaveCount(0);
    await expect(page.locator("#ws-name")).toContainText("project");

    // The gallery open, another client types into the terminal: its
    // miniature shows what the shell printed.
    await ed.command("Workspaces: Gallery");
    const mini = page.locator(".gallery-card", { has: page.locator(".gallery-name", { hasText: /^project$/ }) }).locator(".gallery-term");
    await expect(mini).toBeVisible();
    const { terminals } = await api(server(), "workspace.hello", { workspace: ws });
    await api(server(), "term.input", { workspace: ws, term: terminals[0].id, data: "echo gallery-live-$((6*7))\r" });
    await expect(mini).toContainText("gallery-live-42");
    await page.keyboard.press("Escape");
    expect(ed.consoleErrors).toEqual([]);
    await api(server(), "workspace.close", { workspace: west });
  } finally {
    rmSync(outside, { recursive: true, force: true });
  }
});
