// A file of one very long line opens, moves and scrolls without the page
// hanging.
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const LONG = "START " + "lorem ipsum dolor sit amet, ".repeat(7200) + "END_OF_LONG_LINE";
const server = useServer({ "long.txt": `${LONG}\nsecond line\n` });

test("a 200 KB line opens and scrolls", async ({ page }) => {
  expect(LONG.length).toBeGreaterThan(200_000);
  const ed = new Editor(page, server());
  await ed.open("long.txt");
  await expect(ed.rows.first()).toContainText("START lorem ipsum");

  // Each step must finish well inside its timeout: a hung page fails it.
  const quick = { timeout: 5_000 };
  await ed.press("End");
  await expect(page.locator(".pane.active .surface .text")).toContainText("END_OF_LONG_LINE", quick);
  await expect(ed.facts).toContainText(`Ln 1, Col ${LONG.length + 1}`, quick);
  await ed.press("Home");
  await expect(page.locator(".pane.active .surface .text")).toContainText("START lorem", quick);

  // Typing at its end.
  await ed.press("End");
  await ed.type("!");
  await expect(page.locator(".pane.active .surface .text")).toContainText("END_OF_LONG_LINE!", quick);

  // Wrapped, it is many rows; paging and the wheel move through them.
  await ed.press("Control+Home");
  await ed.command("View: Toggle Line Wrap (Current Buffer)");
  await expect.poll(() => ed.rows.count(), quick).toBeGreaterThan(10);
  for (let i = 0; i < 5; i++) await ed.press("PageDown");
  await page.mouse.move(600, 400);
  await page.mouse.wheel(0, 4000);
  await expect.poll(async () => {
    const t = Date.now();
    await page.evaluate(() => new Promise((ok) => requestAnimationFrame(() => ok(undefined))));
    return Date.now() - t;
  }, quick).toBeLessThan(1_000);
  await ed.press("Control+End");
  await expect(page.locator(".pane.active .surface .text")).toContainText("second line", quick);
  expect(ed.consoleErrors).toEqual([]);
});
