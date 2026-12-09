// The editor's Welcome screen plugin (welcome_screen), run by the page: it
// opens on a start that names no file, as a page the page's widget
// runtime draws (scrolled by the keys none of its controls takes), and its
// entries run what they name.
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const server = useServer({ "a.txt": "alpha\n" });

// The Welcome page's tab, its panel, and an entry of it by its label.
const tab = (page) => page.locator(".pane.active .tab", { hasText: /^Welcome/ });
const panel = (page) => page.locator(".pane.active .widget-panel");
const entry = (page, label) => panel(page).locator(".wbutton, .wtoggle .wcaption", { hasText: label });

// The Welcome page in front, `label` drawn on it.
async function showEntry(page, _ed, label) {
  await tab(page).click();
  await expect(panel(page)).toContainText(/\S/);
  await expect(entry(page, label)).toBeVisible();
}

test("the Welcome screen opens on a start that names no file", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  await expect(tab(page)).toHaveCount(1);
  await showEntry(page, ed, "Command palette");
  expect(ed.consoleErrors).toEqual([]);
});

test("a start that names a file opens no Welcome screen", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("a.txt");
  await expect(page.locator(".pane .tab", { hasText: /^Welcome/ })).toHaveCount(0);
  expect(ed.consoleErrors).toEqual([]);
});

test("its entries run what they name", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  // The command palette.
  await showEntry(page, ed, "Command palette");
  await entry(page, "Command palette").click();
  await expect(ed.prompt).toBeVisible();
  await ed.press("Escape");
  await expect(ed.prompt).toBeHidden();
  // A new file: a tab more.
  await showEntry(page, ed, "New file");
  const tabs = page.locator(".pane.active .tab");
  const before = await tabs.count();
  await entry(page, "New file").click();
  await expect(tabs).toHaveCount(before + 1);
  expect(ed.consoleErrors).toEqual([]);
});

// The editor's manual (its `show_help`): the server's, read-only, in the
// buffer the editor shows it in, its escape codes drawn as styles; `q`
// closes it, and a second Help shows the one open.
test("its Help entry opens the editor's manual, which q closes", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  // (Its label's run alone: other words on the page may say "help".)
  await showEntry(page, ed, /^Help$/);
  await entry(page, /^Help$/).click();
  const manual = page.locator(".pane.active .tab", { hasText: /^\*Fresh Manual\*/ });
  await expect(manual).toHaveCount(1);
  await expect.poll(async () => (await ed.lines()).join("\n")).toContain("The Terminal Text Editor");
  await expect.poll(async () => (await ed.lines()).join("\n")).not.toContain("\u001b");
  // Its escape codes' colours: a styled span on its banner.
  await expect(page.locator(".pane.active .surface .text .row span[style*='color']").first()).toBeVisible();
  // Read-only: a key typed edits nothing.
  const before = await ed.lines();
  await ed.press("x");
  expect(await ed.lines()).toEqual(before);
  // Help from the menu bar, with it open: the same tab. The server is slow
  // to answer for the manual from here on: a key pressed after Help acts
  // on the manual it showed, and no late answer opens it again.
  /** @type {import("@playwright/test").Route[]} */
  const held = [];
  await page.route("**/api", async (route) => {
    if (route.request().postDataJSON().op === "help.manual") held.push(route);
    else await route.continue();
  });
  const menu = await ed.openMenu("Help");
  await ed.menuItem(menu, "Show Fresh Manual").click();
  await expect(manual).toHaveCount(1);
  // The menu gives the keyboard back to the buffer once it has closed.
  await expect(page.locator("#input")).toBeFocused();
  await ed.press("q");
  await expect(manual).toHaveCount(0);
  // Any answer held is given now, and has arrived (and the page has drawn
  // what it did with it) before the menu bar opens again.
  for (const route of held.splice(0)) {
    const answered = page.waitForResponse((r) => r.request() === route.request());
    await route.continue();
    await answered;
  }
  await page.unroute("**/api");
  const again = await ed.openMenu("Help");
  await expect(again).toBeVisible();
  await ed.press("Escape");
  await expect(manual).toHaveCount(0);
  expect(ed.consoleErrors).toEqual([]);
});

// Last: it saves the setting to the server's config, which the tests after
// it would read.
test("the page's end is a key away, and its startup toggle is saved", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  await tab(page).click();
  await expect(panel(page)).toContainText(/\S/);
  // Ctrl+End scrolls the page to its end, where the toggle is in sight.
  await ed.press("Control+End");
  await expect(entry(page, "Show this screen on startup")).toBeInViewport();
  await entry(page, "Show this screen on startup").click();
  await expect(ed.status).toContainText("Welcome: hidden");
  expect(ed.consoleErrors).toEqual([]);
});
