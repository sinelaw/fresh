// The editor's own plugins (crates/fresh-editor/plugins), run in the
// browser on the editor's plugin API (app/js/editor_plugins.js).
import { spawnSync } from "node:child_process";
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const server = useServer();

/** git in the server's project. */
function git(...args) {
  const r = spawnSync("git", ["-c", "user.name=e2e", "-c", "user.email=e2e@example.invalid", ...args], { cwd: server().project, encoding: "utf8" });
  if (r.status !== 0) throw new Error(`git ${args.join(" ")}: ${r.stderr}`);
  return r.stdout.trim();
}

test("git_statusbar shows the branch and follows a checkout", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("main.rs");
  const branch = git("rev-parse", "--abbrev-ref", "HEAD");
  await expect(ed.facts).toContainText(branch);
  // HEAD changes on disk: the plugin's watch of it says so.
  git("checkout", "-q", "-b", "from-the-plugin");
  await expect(ed.facts).toContainText("from-the-plugin");
  git("checkout", "-q", branch);
  await expect(ed.facts).toContainText(branch);
  expect(ed.consoleErrors).toEqual([]);
});

test("goto_with_selection's command sets the mark, then asks for the line", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("ascii.txt");
  // From the palette (not `ed.command`, which waits for the palette to
  // close: this command opens it again).
  const menu = await ed.openMenu("View");
  await ed.menuItem(menu, "Command Palette…").click();
  await ed.type("Go to Line with Selection");
  await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText("Go to Line with Selection");
  await ed.press("Enter");
  // Its two actions, in order: the mark (the status says so), then Go to
  // Line's prompt.
  await expect(ed.prompt.locator("input")).toHaveValue(":");
  await expect(ed.status).toHaveText("Mark set");
  await ed.press("Escape");
  expect(ed.consoleErrors).toEqual([]);
});
