// Switching workspaces in the page: the window shown changes in place (the
// page is not loaded again), each workspace keeps its own tabs and unsaved
// edits, the address follows the one shown, and closing the one shown
// shows another, still in place.
import { mkdtempSync, mkdirSync, writeFileSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { test, expect, useServer, Editor, PROJECT } from "./fixtures.mjs";

const server = useServer({ "switch.txt": "one\ntwo\n" });

// Operation `op` of a client of the server's own (not the page's), as
// `args` name it.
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

test("a workspace is switched to in place: its own tabs, the other's unsaved edit kept, the address following; closing the one shown shows the other", async ({ page }) => {
  // A second workspace, a folder of its own outside the project (so the
  // dock lists it on its own), opened by another client.
  const outside = mkdtempSync(join(tmpdir(), "fresh-web-e2e-ws-"));
  const folder = join(outside, "second");
  mkdirSync(folder);
  writeFileSync(join(folder, "b.txt"), "bee\n");
  try {
    const ed = new Editor(page, server());
    await ed.open("switch.txt");
    const first = new URL(page.url()).searchParams.get("ws");
    expect(first).toMatch(/^ws-/);
    const second = (await api(server(), "workspace.open", { root: folder, trusted: true, name: "second", workspace: null })).workspace.id;
    expect(second).not.toBe(first);
    // Set on this page: it is there as long as the page is not loaded again.
    await page.evaluate(() => { /** @type {any} */ (window).__marker = "kept"; });
    const marker = () => page.evaluate(() => /** @type {any} */ (window).__marker);
    // An unsaved edit in the first workspace.
    await ed.type("X");
    await ed.expectLine(0, "Xone");
    await expect(ed.activeTab).toHaveText("● switch.txt×");

    // The dock lists both workspaces; a click on one's row switches to it.
    await ed.command("Orchestrator: Open");
    const row = (name) => page.locator(".wtree-row", { hasText: new RegExp(`^\\s*${name}\\b`) }).first();
    const explorer = page.locator("#sidebar .ui-list-row");

    await row("second").click();
    await expect(page.locator("#ws-name")).toContainText("second");
    await expect.poll(() => new URL(page.url()).searchParams.get("ws")).toBe(second);
    expect(await marker()).toBe("kept");
    // The second workspace's own files and tabs: none of the first's.
    await expect(explorer).toHaveText([/b\.txt/]);
    await expect(page.locator(".tab", { hasText: "switch.txt" })).toHaveCount(0);
    await explorer.filter({ hasText: /^\s*b\.txt$/ }).dblclick();
    await expect(ed.activeTab).toHaveText("b.txt×");
    await ed.expectLine(0, "bee");

    // Back: the first workspace as it was left, its edit unsaved.
    await row("project").click();
    await expect(page.locator("#ws-name")).toContainText("project");
    await expect.poll(() => new URL(page.url()).searchParams.get("ws")).toBe(first);
    expect(await marker()).toBe("kept");
    await expect(explorer).toHaveCount(Object.keys(PROJECT).length + 1);
    await expect(ed.activeTab).toHaveText("● switch.txt×");
    await ed.expectLine(0, "Xone");
    await expect(page.locator(".tab", { hasText: "b.txt" })).toHaveCount(0);
    expect(ed.server.read("switch.txt")).toBe("one\ntwo\n");

    // And again: the second's tab is still there.
    await row("second").click();
    await expect(page.locator("#ws-name")).toContainText("second");
    await expect(ed.activeTab).toHaveText("b.txt×");

    // The workspace shown closed (by another client): the page shows the
    // one left, in place.
    await api(server(), "workspace.close", { workspace: second });
    await expect(page.locator("#ws-name")).toContainText("project");
    await expect.poll(() => new URL(page.url()).searchParams.get("ws")).toBe(first);
    expect(await marker()).toBe("kept");
    await expect(ed.activeTab).toHaveText("● switch.txt×");
    await ed.expectLine(0, "Xone");
    expect(ed.consoleErrors).toEqual([]);
  } finally {
    rmSync(outside, { recursive: true, force: true });
  }
});
