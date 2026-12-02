// Keymaps, settings and skins: the keys the page names follow the keymap,
// and what this browser chose comes back after a reload.
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const server = useServer({ "keys.txt": "one\ntwo\nthree\n" });

const SETTINGS_KEY = "fresh-web:settings2";

test("key labels follow the Default keymap", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  await expect(ed.hint).toHaveText("Ctrl+P commands · Ctrl+O files · Ctrl+` terminal");
  await expect(ed.menuTitle("File")).toHaveAttribute("title", "File (Alt+F)");
  await expect(ed.menuTitle("Go")).toHaveAttribute("title", "Go (Alt+G)");
  const menu = await ed.openMenu("View");
  await expect(ed.menuItem(menu, "Command Palette…").locator(".keys")).toHaveText("Ctrl+P");
  await page.keyboard.press("Escape");
  // Ctrl+P opens the command palette.
  await ed.press("Control+p");
  await expect(ed.prompt).toBeVisible();
  await expect(ed.prompt.locator("input")).toHaveValue(">");
});

test("key labels follow the Emacs keymap once chosen", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("keys.txt");
  await ed.command("Keymap: Emacs");
  // Ctrl+P moves up a line there: the hint names another key for commands.
  await expect(ed.hint).toHaveText("Ctrl+Shift+P commands · Ctrl+O files · Ctrl+` terminal");
  await expect(ed.hint).not.toContainText("Ctrl+P commands");
  // Alt+F is a word right, Alt+G goes to a line: those menus have no key;
  // Alt+E still opens Edit.
  await expect(ed.menuTitle("File")).toHaveAttribute("title", "File");
  await expect(ed.menuTitle("Go")).toHaveAttribute("title", "Go");
  await expect(ed.menuTitle("Edit")).toHaveAttribute("title", "Edit (Alt+E)");
  const menu = await ed.openMenu("View");
  await expect(ed.menuItem(menu, "Command Palette…").locator(".keys")).toHaveText("Ctrl+Shift+P");
  await page.keyboard.press("Escape");
  await expect(menu).toBeHidden();
  await expect(page.locator("#input")).toBeFocused();

  // And the keys do what they say: Ctrl+N down, Ctrl+P up, no palette.
  await ed.press("Control+n");
  await expect(ed.facts).toContainText("Ln 2, Col 1");
  await ed.press("Control+p");
  await expect(ed.facts).toContainText("Ln 1, Col 1");
  await expect(ed.prompt).toBeHidden();

  // Back to Default, back to its labels.
  await ed.command("Keymap: Default");
  await expect(ed.hint).toHaveText("Ctrl+P commands · Ctrl+O files · Ctrl+` terminal");
  await expect(ed.menuTitle("File")).toHaveAttribute("title", "File (Alt+F)");
});

test("settings and the skin persist across a reload", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  const skinBtn = page.locator("#skin-btn");
  await expect(skinBtn).toHaveText("Default");

  await ed.command("Keymap: Emacs");
  await ed.command("View: Toggle Whitespace Indicators");
  await expect(ed.status).toHaveText("show whitespace: on");
  // The next skin (Ctrl+Alt+T), whichever it is.
  await ed.press("Control+Alt+t");
  await expect(skinBtn).not.toHaveText("Default");
  const skin = await skinBtn.innerText();

  await ed.reload();
  await expect(skinBtn).toHaveText(skin);
  await expect(ed.hint).toHaveText("Ctrl+Shift+P commands · Ctrl+O files · Ctrl+` terminal");
  const menu = await ed.openMenu("View");
  await expect(ed.menuItem(menu, "Whitespace")).toHaveAttribute("aria-checked", "true");
  await expect(ed.menuItem(menu, "Current Line")).toHaveAttribute("aria-checked", "true");
  expect(ed.consoleErrors).toEqual([]);
});

test("settings stored without flags still load", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  // Settings as an older client kept them: a keymap, no `flags`.
  await page.evaluate((key) => { localStorage.setItem(key, JSON.stringify({ keymap: "emacs", zoom: 1 })); }, SETTINGS_KEY);
  await ed.reload();
  await expect(ed.hint).toHaveText("Ctrl+Shift+P commands · Ctrl+O files · Ctrl+` terminal");
  // The flags are their defaults.
  const menu = await ed.openMenu("View");
  await expect(ed.menuItem(menu, "Current Line")).toHaveAttribute("aria-checked", "true");
  await expect(ed.menuItem(menu, "Whitespace")).toHaveAttribute("aria-checked", "false");
  await page.keyboard.press("Escape");
  // And they still toggle.
  await ed.command("View: Toggle Whitespace Indicators");
  await expect(ed.status).toHaveText("show whitespace: on");
  expect(ed.consoleErrors).toEqual([]);
});
