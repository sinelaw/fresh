// The explorer's tree, longer than the sidebar: a click on a row scrolled
// to opens that file, and the tree stays where it was scrolled to.
import { test, expect, useServer, Editor } from "./fixtures.mjs";

// More files than the sidebar shows (named so they sort in order).
const MANY = Object.fromEntries(Array.from({ length: 200 }, (_, i) => [`f${String(i).padStart(3, "0")}.txt`, `file ${i}\n`]));
const server = useServer(MANY);

test("a click on a file scrolled down to opens it, the tree kept where it was scrolled", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  const tree = page.locator("#sidebar .ui-list").first();
  const row = (name) => page.locator("#sidebar .ui-list-row", { hasText: new RegExp(`^\\s*${name}$`) });
  await expect(row("f000.txt")).toBeVisible();
  // A file selected near the top, then the tree scrolled well past it.
  await row("f002.txt").click();
  await expect(ed.activeTab).toHaveText(/f002\.txt×$/);
  await tree.evaluate((el) => { el.scrollTop = 150 * 22; });
  await expect(row("f155.txt")).toBeVisible();
  const scrolled = await tree.evaluate((el) => el.scrollTop);
  await row("f155.txt").click();
  await expect(ed.activeTab).toHaveText(/f155\.txt×$/);
  await ed.expectLines(["file 155"]);
  expect(await tree.evaluate((el) => el.scrollTop)).toBe(scrolled);
  await expect(page.locator("#sidebar .ui-list-row.sel")).toHaveText(/f155\.txt/);
  // The keys move on from the row clicked.
  await ed.press("ArrowDown", "ArrowDown");
  await expect(page.locator("#sidebar .ui-list-row.sel")).toHaveText(/f157\.txt/);
  expect(ed.consoleErrors).toEqual([]);
});
