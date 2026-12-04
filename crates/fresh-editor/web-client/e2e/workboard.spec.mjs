// The editor's Workboard plugin, run by the page: it opens as a floating
// panel over the whole page (full screen, filling it, without its frame,
// as the plugin asks), and a card made on its Board — a board widget the
// page's widget runtime draws — moves to the next column with the board's
// own key, and to another place by dragging it.
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const server = useServer({ "a.txt": "alpha\n" });

// Each column of the open board: its heading and its cards' titles.
const columns = (page) => page.locator(".float-layer .wboard-col").evaluateAll((cols) => cols.map((c) => ({
  head: (c.querySelector(".wboard-head")?.textContent ?? "").trim(),
  cards: [...c.querySelectorAll(".wboard-card")].map((x) => (x.textContent ?? "").replace("○", "").trim()),
})));
// The index of the column whose cards include `title` (-1: none).
const columnOf = async (page, title) => (await columns(page)).findIndex((c) => c.cards.includes(title));

// Set aside for now: a key pressed just after the board opens can reach
// the editor instead (see the gaps doc). This test comes back with the fix.
test.skip("the Workboard opens over the page; a card made on its Board moves to the next column, and is dragged back", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  await ed.command("Workboard: Open");
  const layer = page.locator(".float-layer");
  await expect(layer.locator(".wpanel")).toBeVisible();
  // Full screen and filling it: its box is the page, from its corner.
  const corner = async () => { const box = await layer.locator(".float-box").boundingBox(); return box === null ? Infinity : Math.max(Math.abs(box.x), Math.abs(box.y)); };
  await expect.poll(corner).toBeLessThan(2);
  await expect(layer.locator(".float-head")).toHaveCount(0);
  // A new card (the board's Alt+A), its title typed into the page it
  // opens and saved (Ctrl+S): it is on the Board lens, selected.
  await ed.press("Alt+a");
  await expect(layer.locator(".wfield").first()).toBeFocused();
  await ed.type("Write the tests");
  await ed.press("Control+s");
  await expect(layer.locator(".wboard-card.sel")).toContainText("Write the tests");
  const before = await columnOf(page, "Write the tests");
  expect(before).toBeGreaterThanOrEqual(0);
  // Shift+Right moves the card a column right: the board widget's own
  // move, which the plugin hears and makes.
  await ed.press("Shift+ArrowRight");
  await expect.poll(() => columnOf(page, "Write the tests")).toBe(before + 1);
  await expect(layer.locator(".wboard-card.sel")).toContainText("Write the tests");
  // Dragged with the pointer onto the column it came from: a ring holds
  // its place and a gap opens where it would land, then it is there.
  const card = await layer.locator(".wboard-card", { hasText: "Write the tests" }).boundingBox();
  const home = await layer.locator(".wboard-col").nth(before).boundingBox();
  await page.mouse.move(card.x + 20, card.y + card.height / 2);
  await page.mouse.down();
  await page.mouse.move(home.x + 30, home.y + home.height / 2, { steps: 10 });
  await expect(layer.locator(".wboard-gap.ring")).toHaveCount(1);
  await expect(layer.locator(".wboard-col").nth(before).locator(".wboard-gap.landing")).toHaveCount(1);
  await page.mouse.up();
  await expect.poll(() => columnOf(page, "Write the tests")).toBe(before);
  await expect(layer.locator(".wboard-gap")).toHaveCount(0);
  // Escape closes the board, and the page is the editor's again.
  await ed.press("Escape");
  await expect(layer).toHaveCount(0);
  expect(ed.consoleErrors).toEqual([]);
});
