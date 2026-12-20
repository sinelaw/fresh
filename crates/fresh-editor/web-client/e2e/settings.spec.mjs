// Keymaps, settings and skins: the keys are the editor's (its keymap, as
// the server resolves it), the keys the page names follow them, the
// editor's settings are kept in its config file (shared with the terminal
// editor and every browser) and what only this browser has comes back
// after a reload.
import { readFileSync, writeFileSync, existsSync } from "node:fs";
import { dirname, join } from "node:path";
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const server = useServer({ "keys.txt": "one\ntwo\nthree\n", "chord.txt": "abc\n" });

// The editor's config file of the spec's server (its HOME is its own).
const configFile = () => join(dirname(server().project), "home/.config/fresh/config.json");
// What it holds ({}: no file yet, before the server first writes it).
const kept = () => (existsSync(configFile()) ? JSON.parse(readFileSync(configFile(), "utf8")) : {});

// The tests share the server, so its config: each starts on the Default
// keymap.
test.beforeEach(async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  await ed.command("Keymap: Default");
  await expect(ed.hint).toHaveText("Ctrl+P commands · Ctrl+' files · Alt+` terminal");
});

test("key labels follow the Default keymap", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  await expect(ed.hint).toHaveText("Ctrl+P commands · Ctrl+' files · Alt+` terminal");
  await expect(ed.menuTitle("File")).toHaveAttribute("title", "File (Alt+F)");
  await expect(ed.menuTitle("Go")).toHaveAttribute("title", "Go (Alt+G)");
  const menu = await ed.openMenu("View");
  await expect(ed.menuItem(menu, "Command Palette…").locator(".keys")).toHaveText("Ctrl+P");
  await page.keyboard.press("Escape");
  // Ctrl+P opens the command palette.
  await ed.press("Control+p");
  await expect(ed.prompt).toBeVisible();
  await expect(ed.prompt.locator("input")).toHaveValue(">");
  await page.keyboard.press("Escape");
  await expect(ed.prompt).toBeHidden();
});

test("the status bar's palette chip names the key that opens the palette in the keymap", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("keys.txt");
  const chip = page.locator("#status-right > span", { hasText: /^Palette: / });
  await expect(chip).toHaveText("Palette: Ctrl+P");
  await ed.command("Keymap: Emacs");
  await expect(chip).toHaveText("Palette: Alt+X");
});

test("Ctrl+W is the editor's (select a word), not closing the tab", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("keys.txt");
  const tabs = page.locator(".pane.active .tab");
  const count = await tabs.count();
  await ed.press("Control+w");
  await expect(tabs).toHaveCount(count);
  await expect(ed.activeTab).toHaveText(/keys\.txt/);
});

test("key labels follow the Emacs keymap once chosen", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("keys.txt");
  await ed.command("Keymap: Emacs");
  // Ctrl+P moves up a line there, Alt+X opens the commands.
  await expect(ed.hint).toHaveText("Alt+X commands · Ctrl+' files · Alt+` terminal");
  // Alt+F is a word right, Alt+G begins goto-line's chords: those menus
  // have no key; Alt+E still opens Edit.
  await expect(ed.menuTitle("File")).toHaveAttribute("title", "File");
  await expect(ed.menuTitle("Go")).toHaveAttribute("title", "Go");
  await expect(ed.menuTitle("Edit")).toHaveAttribute("title", "Edit (Alt+E)");
  const menu = await ed.openMenu("View");
  await expect(ed.menuItem(menu, "Command Palette…").locator(".keys")).toHaveText("Alt+X");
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
  await expect(ed.hint).toHaveText("Ctrl+P commands · Ctrl+' files · Alt+` terminal");
  await expect(ed.menuTitle("File")).toHaveAttribute("title", "File (Alt+F)");
});

test("Emacs chords: Ctrl+X Ctrl+S saves", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("chord.txt");
  await ed.command("Keymap: Emacs");
  await expect(ed.hint).toHaveText("Alt+X commands · Ctrl+' files · Alt+` terminal");
  await ed.type("x");
  await expect(ed.activeTab).toHaveText(/^● /);
  // Ctrl+X waits for the chord's next key (it is not a cut: the text is
  // all there when it is saved).
  await ed.press("Control+x");
  await ed.press("Control+s");
  await expect(ed.activeTab).not.toHaveText(/^● /);
  await expect.poll(() => server().read("chord.txt")).toBe("xabc\n");
});

test("the editor's settings are its config's, the rest this browser's", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  const skinBtn = page.locator("#skin-btn");
  await expect(skinBtn).toHaveText("Default");

  await ed.command("Keymap: Emacs");
  await expect(ed.hint).toHaveText("Alt+X commands · Ctrl+' files · Alt+` terminal");
  await ed.command("View: Toggle Whitespace Indicators");
  await expect(ed.status).toHaveText("show whitespace: on");
  // The next skin (Ctrl+Alt+T, the client's own key), whichever it is.
  await ed.press("Control+Alt+t");
  await expect(skinBtn).not.toHaveText("Default");
  const skin = await skinBtn.innerText();
  // The keymap is in the editor's config file, where the terminal editor
  // reads it; the skin too (`web.skin`), for every browser.
  await expect.poll(() => kept().active_keybinding_map).toBe("emacs");
  await expect.poll(() => kept().web?.skin).toBeTruthy();

  await ed.reload();
  await expect(skinBtn).toHaveText(skin);
  await expect(ed.hint).toHaveText("Alt+X commands · Ctrl+' files · Alt+` terminal");
  let menu = await ed.openMenu("View");
  await expect(ed.menuItem(menu, "Whitespace")).toHaveAttribute("aria-checked", "true");
  await expect(ed.menuItem(menu, "Current Line")).toHaveAttribute("aria-checked", "true");
  await page.keyboard.press("Escape");

  // Another browser (nothing kept in this one): the editor's keymap and
  // skin still, this browser's whitespace markers gone.
  await page.evaluate(() => { localStorage.clear(); });
  await ed.reload();
  await expect(ed.hint).toHaveText("Alt+X commands · Ctrl+' files · Alt+` terminal");
  await expect(skinBtn).toHaveText(skin);
  menu = await ed.openMenu("View");
  await expect(ed.menuItem(menu, "Whitespace")).toHaveAttribute("aria-checked", "false");
  await page.keyboard.press("Escape");
  // (The next tests start on Default again: the config is shared. Written
  // to the file, as the fixture's own client may be forgotten by now.)
  writeFileSync(configFile(), JSON.stringify({ ...kept(), web: { skin: "default" } }));
  expect(ed.consoleErrors).toEqual([]);
});

test("a setting changed in the config file is the page's after a reload", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  let menu = await ed.openMenu("View");
  await expect(ed.menuItem(menu, "Current Line")).toHaveAttribute("aria-checked", "true");
  await page.keyboard.press("Escape");
  await ed.command("View: Toggle Current Line Highlight");
  await expect.poll(() => kept().editor?.highlight_current_line).toBe(false);
  await ed.reload();
  menu = await ed.openMenu("View");
  await expect(ed.menuItem(menu, "Current Line")).toHaveAttribute("aria-checked", "false");
  await page.keyboard.press("Escape");
  // Back as it was: written as the editor's own toggle writes it, the value
  // kept in the file.
  await ed.command("View: Toggle Current Line Highlight");
  await expect.poll(() => kept().editor?.highlight_current_line).toBe(true);
});
