// A narrow window (a phone's) and the drawer: the side columns over the
// editor rather than beside it, one split at a time; and the drawer on a
// desktop, for the sidebar while it is off.
import { test, expect, useServer, Editor } from "./fixtures.mjs";

// A folder, for a press in the explorer that opens no file.
const server = useServer({ "src/lib.rs": "pub fn f() {}\n" });
const PHONE = { width: 390, height: 844 };

// The width of an element on the page.
const widthOf = async (locator) => (await locator.boundingBox())?.width ?? 0;
// The editor has the window's width: nothing is beside it.
const editorFillsWindow = async (page, width) => {
  expect(await widthOf(page.locator("#work"))).toBeGreaterThan(width - 20);
};

test.describe("in a phone's window", () => {
  test.use({ viewport: PHONE });

  test("the editor takes the window's width; the explorer is a drawer the ☰ opens, and a file chosen in it shuts it", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.open("main.rs");
    // The explorer is not on screen: the editor has the window.
    await expect(page.locator("#sidebar")).toBeHidden();
    await editorFillsWindow(page, PHONE.width);
    // The ☰ shows it over the editor (which keeps the window), a scrim behind it.
    await page.locator("#drawer-btn").click();
    await expect(page.locator("#sidebar")).toBeVisible();
    await expect(page.locator(".drawer-scrim")).toBeVisible();
    await editorFillsWindow(page, PHONE.width);
    // A file chosen in it is opened, and the drawer shuts.
    await page.locator("#sidebar .ui-list-row", { hasText: /^\s*notes\.md$/ }).click();
    await expect(ed.activeTab).toContainText("notes.md");
    await expect(page.locator("#sidebar")).toBeHidden();
    await expect(page.locator(".drawer-scrim")).toBeHidden();
    expect(ed.consoleErrors).toEqual([]);
  });

  test("the scrim and Escape shut the drawer", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.open("main.rs");
    await page.locator("#drawer-btn").click();
    await expect(page.locator(".drawer-scrim")).toBeVisible();
    await page.locator(".drawer-scrim").click({ position: { x: PHONE.width - 10, y: 200 } });
    await expect(page.locator("#sidebar")).toBeHidden();
    // Opened again, a press in the explorer (a folder, opened in place),
    // then Escape there: the editor has the keys again, and the drawer shuts.
    await page.locator("#drawer-btn").click();
    const folder = page.locator("#sidebar .ui-list-row", { hasText: /\bsrc$/ });
    await folder.click();
    await expect(page.locator("#sidebar .ui-list-row", { hasText: /^\s*lib\.rs$/ })).toBeVisible();
    await page.keyboard.press("Escape");
    await expect(page.locator("#sidebar")).toBeHidden();
    await expect(page.locator(".drawer-scrim")).toBeHidden();
    expect(ed.consoleErrors).toEqual([]);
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
  const width = page.viewportSize()?.width ?? 0;
  // Pinned beside the editor (which is narrower than the window): no ☰.
  await expect(page.locator("#sidebar")).toBeVisible();
  expect(await widthOf(page.locator("#work"))).toBeLessThan(width - 100);
  await expect(page.locator("#drawer-btn")).toBeHidden();
  await ed.command("View: Toggle Sidebar");
  await expect(page.locator("#sidebar")).toBeHidden();
  // The ☰ shows it over the editor, which keeps the window.
  await page.locator("#drawer-btn").click();
  await expect(page.locator("#sidebar")).toBeVisible();
  await expect(page.locator(".drawer-scrim")).toBeVisible();
  await editorFillsWindow(page, width);
  await page.locator(".drawer-scrim").click({ position: { x: 900, y: 300 } });
  await expect(page.locator("#sidebar")).toBeHidden();
  // Still off: the ☰ is still there to show it.
  await expect(page.locator("#drawer-btn")).toBeVisible();
  expect(ed.consoleErrors).toEqual([]);
});
