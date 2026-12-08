// A narrow window (a phone's) and the drawer: the side columns over the
// editor rather than beside it, one split at a time; and the drawer on a
// desktop, for the sidebar while it is off.
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const server = useServer();
const PHONE = { width: 390, height: 844 };

// The width of an element on the page.
const widthOf = async (locator) => (await locator.boundingBox())?.width ?? 0;

test.describe("in a phone's window", () => {
  test.use({ viewport: PHONE });

  test("the editor takes the window's width; the explorer is a drawer the ☰ opens, and a file chosen in it shuts it", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.open("main.rs");
    // The sidebar is not beside the editor: the editor has the window.
    await expect(page.locator("#sidebar")).toHaveClass(/\bhidden\b/);
    expect(await widthOf(page.locator("#work"))).toBeGreaterThan(PHONE.width - 20);
    // The ☰ opens it over the editor, a scrim behind it.
    await page.locator("#drawer-btn").click();
    await expect(page.locator("#sidebar")).toHaveClass(/\bdrawer\b/);
    await expect(page.locator(".drawer-scrim")).toBeVisible();
    expect(await widthOf(page.locator("#work"))).toBeGreaterThan(PHONE.width - 20);
    // A file chosen in it is opened, and the drawer shuts.
    await page.locator("#sidebar .ui-list-row", { hasText: /^\s*notes\.md$/ }).click();
    await expect(ed.activeTab).toContainText("notes.md");
    await expect(page.locator("#sidebar")).toHaveClass(/\bhidden\b/);
    await expect(page.locator(".drawer-scrim")).toHaveCount(0);
    expect(ed.consoleErrors).toEqual([]);
  });

  test("the scrim and Escape shut the drawer", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.open("main.rs");
    await page.locator("#drawer-btn").click();
    await expect(page.locator(".drawer-scrim")).toBeVisible();
    await page.locator(".drawer-scrim").click({ position: { x: PHONE.width - 10, y: 200 } });
    await expect(page.locator("#sidebar")).toHaveClass(/\bhidden\b/);
    await page.locator("#drawer-btn").click();
    await page.locator("#sidebar .ui-list").focus();
    await page.keyboard.press("Escape");
    await expect(page.locator("#sidebar")).toHaveClass(/\bhidden\b/);
  });

  test("one split at a time: the active one, and its place among them steps to the next", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.open("main.rs");
    await ed.command("View: Split Right");
    // Two splits, one shown, the window's width.
    await expect(page.locator(".pane")).toHaveCount(2);
    await expect(page.locator(".pane:visible")).toHaveCount(1);
    expect(await widthOf(page.locator(".pane:visible"))).toBeGreaterThan(PHONE.width - 20);
    const step = page.locator(".pane-switch");
    await expect(step).toHaveText("2/2 ›");
    await step.click();
    await expect(page.locator(".pane-switch")).toHaveText("1/2 ›");
    await expect(page.locator(".pane:visible")).toHaveCount(1);
  });
});

test("on a desktop the sidebar turned off is a drawer: the ☰ shows it over the editor, and the sidebar stays off", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("main.rs");
  // Pinned beside the editor: no ☰.
  await expect(page.locator("#sidebar")).not.toHaveClass(/\b(hidden|drawer)\b/);
  await expect(page.locator("#drawer-btn")).toHaveCount(0);
  await ed.command("View: Toggle Sidebar");
  await expect(page.locator("#sidebar")).toHaveClass(/\bhidden\b/);
  await page.locator("#drawer-btn").click();
  await expect(page.locator("#sidebar")).toHaveClass(/\bdrawer\b/);
  await page.locator(".drawer-scrim").click({ position: { x: 900, y: 300 } });
  await expect(page.locator("#sidebar")).toHaveClass(/\bhidden\b/);
  // Still off: the ☰ is still there to show it.
  await expect(page.locator("#drawer-btn")).toBeVisible();
  expect(ed.consoleErrors).toEqual([]);
});
