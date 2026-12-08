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
    await api(server(), "workspace.open", { root: folder, trusted: true, name: "hive", workspace: null });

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
  } finally {
    rmSync(outside, { recursive: true, force: true });
  }
});
