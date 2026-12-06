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
  // The editor's default keymap's keys.
  await expect(ed.hint).toHaveText("Ctrl+P commands · Ctrl+' files · Alt+` terminal");
  await expect(ed.facts).toContainText("local");
  expect(ed.consoleErrors).toEqual([]);
});

test("the address names the workspace shown by its id; one the server does not have shows its first", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  // The server's one workspace, the project, by its durable id.
  const shown = new URL(page.url()).searchParams.get("ws");
  expect(shown).toMatch(/^ws-[0-9a-f]+-[0-9a-f]+$/);
  await expect(page.locator("#ws-name")).toContainText("project");
  // An id the server has none for: the page shows its first, and says so.
  await ed.goto("?ws=ws-0-0");
  await expect(page.locator("#ws-name")).toContainText("project");
  expect(new URL(page.url()).searchParams.get("ws")).toBe(shown);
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
  // The editor's markdown_toc opens its Contents section with the file.
  const contents = page.locator("#sidebar .panel-section", { has: page.locator(".panel-head .t", { hasText: /^Contents$/ }) });
  await expect(contents.locator(".section-surface .wtree-row").filter({ hasText: /\S/ })).toHaveText([/Title/, /Second/]);
  expect(ed.consoleErrors).toEqual([]);
});

test("the File Explorer menu check is off while only the Contents section shows", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("notes.md");
  const panel = (title) => page.locator("#sidebar .panel", { has: page.locator(".panel-head .t", { hasText: new RegExp(`^${title}$`) }) });

  let menu = await ed.openMenu("View");
  await expect(ed.menuItem(menu, "File Explorer")).toHaveAttribute("aria-checked", "true");
  await page.keyboard.press("Escape");
  await expect(menu).toBeHidden();

  await expect(panel("Contents")).toBeVisible();
  // Close the explorer's panel: the sidebar shows the Contents alone.
  await panel("Explorer").locator(".panel-head .x").click();
  await expect(panel("Explorer")).toHaveCount(0);
  await expect(panel("Contents")).toBeVisible();

  menu = await ed.openMenu("View");
  await expect(ed.menuItem(menu, "File Explorer")).toHaveAttribute("aria-checked", "false");
});

// "File Explorer", unchecked while only the Contents section shows, brings
// the explorer back (it once toggled the whole sidebar, Contents and all).
test("File Explorer shows the explorer when its check is off", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("notes.md");
  const panel = (title) => page.locator("#sidebar .panel", { has: page.locator(".panel-head .t", { hasText: new RegExp(`^${title}$`) }) });
  await expect(panel("Contents")).toBeVisible();
  await panel("Explorer").locator(".panel-head .x").click();
  await expect(panel("Explorer")).toHaveCount(0);

  const menu = await ed.openMenu("View");
  await ed.menuItem(menu, "File Explorer").click();
  await expect(panel("Explorer")).toBeVisible({ timeout: 3_000 });
  const again = await ed.openMenu("View");
  await expect(ed.menuItem(again, "File Explorer")).toHaveAttribute("aria-checked", "true", { timeout: 3_000 });
});
