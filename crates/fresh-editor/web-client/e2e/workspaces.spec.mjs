// Switching workspaces in the page: the window shown changes in place (the
// page is not loaded again), each workspace keeps its own tabs and unsaved
// edits, the address follows the one shown, and closing the one shown
// shows another, still in place.
import { mkdtempSync, mkdirSync, writeFileSync, readFileSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { test, expect, useServer, Editor, PROJECT } from "./fixtures.mjs";

const server = useServer({ "switch.txt": "one\ntwo\n", "slow.txt": "slow\n" });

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
    await expect(explorer).toHaveCount(Object.keys(PROJECT).length + 2);
    await expect(ed.activeTab).toHaveText("● switch.txt×");
    await ed.expectLine(0, "Xone");
    await expect(page.locator(".tab", { hasText: "b.txt" })).toHaveCount(0);
    expect(ed.server.read("switch.txt")).toBe("one\ntwo\n");

    // And again: the second's tab is still there.
    await row("second").click();
    await expect(page.locator("#ws-name")).toContainText("second");
    await expect(ed.activeTab).toHaveText("b.txt×");

    // The workspace shown closed (by another client) while the page is
    // writing where its view was left (a caret moved; the write held on
    // its way): the page shows the one left, in place, and the write that
    // lost the race to the close is no error.
    /** @type {import("@playwright/test").Route[]} */
    const held = [];
    await page.route("**/api", async (route) => {
      const body = route.request().postDataJSON();
      if (body.op === "view_state.set" && body.workspace === second) held.push(route);
      else await route.continue();
    });
    await ed.press("End");
    await expect.poll(() => held.length).toBeGreaterThan(0);
    await api(server(), "workspace.close", { workspace: second });
    await expect(page.locator("#ws-name")).toContainText("project");
    await expect.poll(() => new URL(page.url()).searchParams.get("ws")).toBe(first);
    for (const route of held.splice(0)) {
      const answered = page.waitForResponse((r) => r.request() === route.request());
      await route.continue();
      await answered;
    }
    await page.unroute("**/api");
    expect(await marker()).toBe("kept");
    await expect(ed.activeTab).toHaveText("● switch.txt×");
    await ed.expectLine(0, "Xone");
    // (A menu opened and closed: what the page did with the answer is done.)
    await expect(await ed.openMenu("Help")).toBeVisible();
    await ed.press("Escape");
    expect(ed.consoleErrors).toEqual([]);
  } finally {
    rmSync(outside, { recursive: true, force: true });
  }
});

test("a request of one workspace's, sent once another is shown, names its own: the other's documents are untouched", async ({ page }) => {
  // A second workspace with a file of its own, opened by another client.
  const outside = mkdtempSync(join(tmpdir(), "fresh-web-e2e-ws-"));
  const folder = join(outside, "other");
  mkdirSync(folder);
  writeFileSync(join(folder, "c.txt"), "sea\n");
  try {
    const ed = new Editor(page, server());
    await ed.open("slow.txt");
    const first = new URL(page.url()).searchParams.get("ws");
    const other = (await api(server(), "workspace.open", { root: folder, trusted: true, name: "other", workspace: null })).workspace.id;
    await ed.command("Orchestrator: Open");
    const row = (name) => page.locator(".wtree-row", { hasText: new RegExp(`^\\s*${name}\\b`) }).first();
    const explorer = page.locator("#sidebar .ui-list-row");
    // The other's file open in a tab there; then back to the first.
    await row("other").click();
    await expect(page.locator("#ws-name")).toContainText("other");
    await explorer.filter({ hasText: /^\s*c\.txt$/ }).dblclick();
    await expect(ed.activeTab).toHaveText("c.txt×");
    await row("project").click();
    await expect(page.locator("#ws-name")).toContainText("project");
    await expect(ed.activeTab).toHaveText("slow.txt×");

    // The first's edit held on its way to the server (a slow server): its
    // save, sent in order after it, goes once it is answered.
    /** @type {{op: string, workspace?: string | null}[]} */
    const sent = [];
    /** @type {import("@playwright/test").Route[]} */
    const held = [];
    await page.route("**/api", async (route) => {
      const body = route.request().postDataJSON();
      sent.push(body);
      if (body.op === "doc.edit" && held.length === 0) held.push(route);
      else await route.continue();
    });
    await ed.type("Y");
    await ed.expectLine(0, "Yslow");
    await expect.poll(() => held.length).toBe(1);
    await ed.press("Control+s");

    // The other workspace shown before the edit is answered and the save
    // is sent.
    await row("other").click();
    await expect(page.locator("#ws-name")).toContainText("other");
    await expect(ed.activeTab).toHaveText("c.txt×");
    await held[0].continue();

    // The edit and the save named the first workspace, whose file the save
    // wrote; the other's file and tab are as they were.
    await expect.poll(() => sent.filter((b) => b.op === "doc.save").length).toBe(1);
    const docOps = sent.filter((b) => b.op === "doc.edit" || b.op === "doc.save");
    expect(docOps.map((b) => b.workspace)).toEqual(docOps.map(() => first));
    await expect.poll(() => ed.server.read("slow.txt")).toBe("Yslow\n");
    expect(readFileSync(join(folder, "c.txt"), "utf8")).toBe("sea\n");
    await expect(ed.activeTab).toHaveText("c.txt×");
    await ed.expectLine(0, "sea");
    await page.unroute("**/api");

    // Back in the first: its tab saved.
    await row("project").click();
    await expect(page.locator("#ws-name")).toContainText("project");
    await expect(ed.activeTab).toHaveText("slow.txt×");
    await ed.expectLine(0, "Yslow");
    expect(ed.consoleErrors).toEqual([]);
    await api(server(), "workspace.close", { workspace: other });
  } finally {
    rmSync(outside, { recursive: true, force: true });
  }
});

test("each window's sidebar and explorer are its own, as it was left there, and remembered so", async ({ page }) => {
  const outside = mkdtempSync(join(tmpdir(), "fresh-web-e2e-ws-"));
  const folder = join(outside, "third");
  mkdirSync(folder);
  writeFileSync(join(folder, "d.txt"), "dee\n");
  try {
    const ed = new Editor(page, server());
    await ed.open("slow.txt");
    const third = (await api(server(), "workspace.open", { root: folder, trusted: true, name: "third", workspace: null })).workspace.id;
    await ed.command("Orchestrator: Open");
    const row = (name) => page.locator(".wtree-row", { hasText: new RegExp(`^\\s*${name}\\b`) }).first();
    const sidebar = page.locator("#sidebar");
    const explorer = page.locator("#sidebar .panel", { has: page.locator(".panel-head .t", { hasText: /^Explorer$/ }) });
    const show = async (name) => {
      await row(name).click();
      await expect(page.locator("#ws-name")).toContainText(name);
    };

    // The project's sidebar hidden.
    await expect(sidebar).toBeVisible();
    await ed.command("View: Toggle Sidebar");
    await expect(sidebar).toBeHidden();
    // The third's is its own: shown, its explorer listing its file; then
    // its explorer closed there.
    await show("third");
    await expect(sidebar).toBeVisible();
    await expect(page.locator("#sidebar .ui-list-row")).toHaveText([/d\.txt/]);
    await ed.command("View: Toggle File Explorer");
    await expect(explorer).toHaveCount(0);

    // Back: the project's sidebar hidden as it was left, its explorer
    // open in it.
    await show("project");
    await expect(sidebar).toBeHidden();
    await ed.command("View: Toggle Sidebar");
    await expect(explorer).toBeVisible();
    await ed.command("View: Toggle Sidebar");
    await expect(sidebar).toBeHidden();
    // The third's explorer closed as it was left.
    await show("third");
    await expect(explorer).toHaveCount(0);

    // What the project's window remembers is its own sidebar: hidden when
    // the page shows it again after a reload.
    await show("project");
    await ed.reload();
    await expect(page.locator("#ws-name")).toContainText("project");
    await expect(sidebar).toBeHidden();
    expect(ed.consoleErrors).toEqual([]);
    await api(server(), "workspace.close", { workspace: third });
  } finally {
    rmSync(outside, { recursive: true, force: true });
  }
});
