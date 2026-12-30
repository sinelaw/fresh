// Unsaved text kept by the server across a restart: the documents it
// brings back, which no tab of this browser remembers, open as modified
// tabs when the page starts, as the editor opens them at startup.
import { mkdirSync, realpathSync, writeFileSync } from "node:fs";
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
  // comes back beside it, as a copy.
  await s.restart(() => {
    s.write("copy.txt", "theirs, longer\n");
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

// Keep `text` in the recovery store as an editor in folder /gone/folder left
// it: the unsaved text of file `path` read as it was in 2001, or (null) of an
// unnamed buffer.
function leaveUnsaved(server, id, text, path) {
  const dir = join(server.home, ".local/share/fresh/recovery/entries", id);
  mkdirSync(dir, { recursive: true });
  const size = text.length;
  writeFileSync(join(dir, `${id}.chunk.0`), text);
  writeFileSync(join(dir, `${id}.meta.json`), JSON.stringify({
    chunked_index: { original_size: 0, final_size: size, chunks: [{ offset: 0, original_len: 0, size }], packed: true },
    original_path: path, buffer_name: null, created_at: 1, updated_at: 1, content_size: size, line_count: 1,
    original_mtime: path === null ? null : 1_000_000_000, format_version: 2, chunk_count: 1, original_file_size: 0,
    workspace_id: "ws-elsewhere", root: "/gone/folder", machine: "ThisComputer",
  }));
}

test("a file that changed on disk opens with its unsaved copy beside it", async ({ page }) => {
  const s = server();
  s.write("other.txt", "newer\n");
  leaveUnsaved(s, "left_of_a_file", "MINE older", join(realpathSync(s.project), "other.txt"));
  const ed = new Editor(page, s);
  await ed.goto();
  await ed.open("other.txt");
  await ed.expectLines(["newer"]);
  const copy = page.locator(".pane .tab").filter({ hasText: /^● other\.txt \(unsaved copy\)×$/ });
  await expect(copy).toHaveCount(1);
  await copy.click();
  await ed.expectLines(["MINE older"]);
  expect(ed.consoleErrors).toEqual([]);
});

test("Recover Unsaved Buffer brings back a note left in another folder", async ({ page }) => {
  const s = server();
  leaveUnsaved(s, "left_note", "A NOTE FROM ELSEWHERE", null);
  const ed = new Editor(page, s);
  await ed.goto();
  await ed.commandThatAsks("Recover Unsaved Buffer…");
  const row = ed.prompt.locator(".list .item").first();
  await expect(row.locator(".t")).toHaveText("A NOTE FROM ELSEWHERE");
  await expect(row.locator(".d")).toHaveText("/gone/folder");
  await page.keyboard.press("Enter");
  await ed.expectLines(["A NOTE FROM ELSEWHERE"]);
  await expect(ed.activeTab).toHaveText(/^● Untitled-\d+×$/);
  // It is this workspace's now: there is nothing left to pick.
  await ed.command("Recover Unsaved Buffer…");
  await expect(ed.status).toContainText("No unsaved buffers to recover");
  expect(ed.consoleErrors).toEqual([]);
});
