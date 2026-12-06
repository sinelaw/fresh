// Unsaved text kept by the server across a restart: the documents it
// brings back, which no tab of this browser remembers, open as modified
// tabs when the page starts, as the editor opens them at startup.
import { utimesSync } from "node:fs";
import { join } from "node:path";
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const server = useServer({ "draft.txt": "draft\n", "copy.txt": "copy\n" });

// Operation `op` of a client of the server's own (not the page's), about
// the server's one workspace, the project.
async function api(server, op, args) {
  const call = async (body) => {
    const headers = { "Content-Type": "application/json", Authorization: `Bearer ${server.token()}` };
    const r = await fetch(`${server.url}api`, { method: "POST", headers, body: JSON.stringify(body) });
    const j = await r.json();
    if (j.error) throw new Error(`${body.op}: ${j.error.message}`);
    return j.ok;
  };
  const { client, workspaces } = await call({ op: "hello" });
  return call({ ...args, op, client, workspace: workspaces[0].id });
}

// Type `text` at the start of project file `name`, and wait until the
// server holds it.
async function editUnsaved(ed, name, text) {
  await ed.open(name);
  await ed.type(text);
  await expect(ed.activeTab).toHaveText(`● ${name}×`);
  await expect.poll(async () => (await api(ed.server, "doc.open", { path: name })).len).toBe(ed.server.read(name).length + text.length);
}

test("a file's unsaved text and an unsaved copy come back as modified tabs after the server restarts", async ({ page, browser }) => {
  const s = server();
  const ed = new Editor(page, s);
  await editUnsaved(ed, "draft.txt", "UNSAVED ");
  await editUnsaved(ed, "copy.txt", "MINE ");
  await page.close();
  // copy.txt changes on disk while the server is down: its unsaved text
  // comes back beside it, as a copy. (Dated a while on: the store tells a
  // change by the modification time, in whole seconds.)
  await s.restart(() => {
    s.write("copy.txt", "theirs, longer\n");
    const later = new Date(Date.now() + 5000);
    utimesSync(join(s.project, "copy.txt"), later, later);
  });

  // A browser that remembers no tabs.
  const fresh = await (await browser.newContext()).newPage();
  const ed2 = new Editor(fresh, s);
  await ed2.goto();
  const tabs = fresh.locator(".pane .tab");
  await expect(tabs.filter({ hasText: /^● draft\.txt×$/ })).toHaveCount(1);
  const copy = tabs.filter({ hasText: /^● copy\.txt \(unsaved copy\)×$/ });
  await expect(copy).toHaveCount(1);
  await expect(ed2.status).toContainText("copy.txt changed on disk; its unsaved changes are in a copy beside it");

  await tabs.filter({ hasText: /draft\.txt/ }).click();
  await ed2.expectLines(["UNSAVED draft"]);
  await copy.click();
  await ed2.expectLines(["MINE copy"]);
  // The files on disk are as they were left.
  expect(s.read("draft.txt")).toBe("draft\n");
  expect(s.read("copy.txt")).toBe("theirs, longer\n");
  expect(ed2.consoleErrors).toEqual([]);
});
