// The page as it starts, the explorer, syntax highlighting and the View
// menu's checks.
import { test, expect, useServer, Editor, PROJECT } from "./fixtures.mjs";

const server = useServer();

test("starts without console errors or page errors", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  // Started for good: the workspace is named, the explorer lists the
  // project, the top bar says the keys.
  await expect(page.locator("#ws-name")).toContainText("project");
  const explorer = page.locator("#sidebar .ui-list-row");
  await expect(explorer).toHaveCount(Object.keys(PROJECT).length);
  await expect(ed.hint).toHaveText("Ctrl+P commands · Ctrl+O files · Ctrl+` terminal");
  await expect(ed.facts).toContainText("local");
  expect(ed.consoleErrors).toEqual([]);
});

test("a file opens from the explorer, syntax highlighted", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  await page.locator("#sidebar .ui-list-row", { hasText: /^\s*main\.rs$/ }).dblclick();
  await expect(ed.activeTab).toHaveText("main.rs×");
  await ed.expectLines(["fn main() {", "    let x = 1;"]);
  await expect(ed.facts).toContainText("rust");
  // The keyword is drawn in a colour of its own, not the text's.
  const keyword = ed.rows.first().locator("span", { hasText: /^fn$/ });
  await expect(keyword).toBeVisible();
  const colour = await keyword.evaluate((el) => getComputedStyle(el).color);
  const plain = await ed.rows.first().evaluate((el) => getComputedStyle(el).color);
  expect(colour).toMatch(/^rgba?\(/);
  expect(colour).not.toBe(plain);
  expect(ed.consoleErrors).toEqual([]);
});

test("a Markdown file opens, with its Contents", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("notes.md");
  await expect(ed.facts).toContainText("markdown");
  await ed.command("Markdown: Contents");
  const contents = page.locator("#sidebar .panel", { has: page.locator(".panel-head .t", { hasText: /^Contents$/ }) });
  await expect(contents.locator(".ui-list-row")).toHaveText(["Title", "Second"]);
});

test("the File Explorer menu check is off while only Markdown Contents shows", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("notes.md");
  const panel = (title) => page.locator("#sidebar .panel", { has: page.locator(".panel-head .t", { hasText: new RegExp(`^${title}$`) }) });

  let menu = await ed.openMenu("View");
  await expect(ed.menuItem(menu, "File Explorer")).toHaveAttribute("aria-checked", "true");
  await page.keyboard.press("Escape");
  await expect(menu).toBeHidden();

  await ed.command("Markdown: Contents");
  await expect(panel("Contents")).toBeVisible();
  // Close the explorer's panel: the sidebar shows the Contents alone.
  await panel("Explorer").locator(".panel-head .x").click();
  await expect(panel("Explorer")).toHaveCount(0);
  await expect(panel("Contents")).toBeVisible();

  menu = await ed.openMenu("View");
  await expect(ed.menuItem(menu, "File Explorer")).toHaveAttribute("aria-checked", "false");
});

// Known bug: "File Explorer", unchecked while only the Contents panel
// shows, runs View: Toggle Sidebar (plugins/explorer.js, explorer.toggle):
// it hides the sidebar, Contents and all, instead of showing the explorer.
// Marked as failing so the suite passes until it is fixed, and says so then.
test.fail("File Explorer shows the explorer when its check is off", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("notes.md");
  const panel = (title) => page.locator("#sidebar .panel", { has: page.locator(".panel-head .t", { hasText: new RegExp(`^${title}$`) }) });
  await ed.command("Markdown: Contents");
  await expect(panel("Contents")).toBeVisible();
  await panel("Explorer").locator(".panel-head .x").click();
  await expect(panel("Explorer")).toHaveCount(0);

  const menu = await ed.openMenu("View");
  await ed.menuItem(menu, "File Explorer").click();
  await expect(panel("Explorer")).toBeVisible({ timeout: 3_000 });
  const again = await ed.openMenu("View");
  await expect(ed.menuItem(again, "File Explorer")).toHaveAttribute("aria-checked", "true", { timeout: 3_000 });
});
