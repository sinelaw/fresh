// The editor's Workboard plugin, run by the page: it opens as a floating
// panel the server lays out with the editor's floating-panel code (full
// screen, filling it, without its ring, as the plugin asks), and a card
// made on its Board moves to the next column with the board's own key.
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const server = useServer({ "a.txt": "alpha\n" });

// Where `text` is drawn in the open board, as [column, row] of its cells
// (null: it is not drawn).
const drawnAt = (page, text) => page.evaluate((text) => {
  const rows = [...document.querySelectorAll(".float-layer .float-surface .row")].map((r) => r.textContent ?? "");
  const y = rows.findIndex((r) => r.includes(text));
  return y < 0 ? null : [rows[y].indexOf(text), y];
}, text);

test("the Workboard opens as a floating panel, and a card made on it moves to the next column", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  await ed.command("Workboard: Open");
  const layer = page.locator(".float-layer");
  await expect(layer.locator(".float-surface .row").first()).toBeVisible();
  // Full screen and filling it (the plugin asks once it is open): its box
  // is the page, from its corner.
  const corner = async () => { const box = await layer.locator(".float-surface").boundingBox(); return box === null ? Infinity : Math.max(Math.abs(box.x), Math.abs(box.y)); };
  await expect.poll(corner).toBeLessThan(2);
  // A new card (the board's Alt+A), its title typed into the page it
  // opens and saved (Ctrl+S).
  await layer.locator(".float-surface").click({ position: { x: 4, y: 4 } });
  await ed.press("Alt+a");
  await expect.poll(() => drawnAt(page, "New card")).not.toBeNull();
  await ed.type("Write the tests");
  await ed.press("Control+s");
  await expect.poll(() => drawnAt(page, "Write the tests")).not.toBeNull();
  const before = await drawnAt(page, "Write the tests");
  // Shift+Right moves the focused card a column right: the board widget's
  // own move, which the plugin hears and keeps.
  await ed.press("Shift+ArrowRight");
  await expect.poll(async () => (await drawnAt(page, "Write the tests"))?.[0] ?? -1).toBeGreaterThan(before?.[0] ?? 0);
  // Escape closes the board, and the page is the editor's again.
  await ed.press("Escape");
  await expect(layer).toHaveCount(0);
  expect(ed.consoleErrors).toEqual([]);
});
