// The skin is the web client's one choice of look: kept in the editor's
// configuration (`web.skin`), it brings its own editor theme — the
// Default skin a light and a dark one, as the system prefers — and the
// editor's `theme` stays the terminal's, which only Classic paints in.
import { readFileSync, writeFileSync, existsSync } from "node:fs";
import { dirname, join } from "node:path";
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const server = useServer({}, null, { theme: "nord" });

const configFile = () => join(dirname(server().project), "home/.config/fresh/config.json");
const kept = () => (existsSync(configFile()) ? JSON.parse(readFileSync(configFile(), "utf8")) : {});
// The page's ground colour (the theme's editor.bg).
const ground = (page) => page.evaluate(() => getComputedStyle(document.documentElement).getPropertyValue("--bg").trim());

test.beforeEach(async () => { await server().api("config.save", { path: "web.skin", value: "default" }); });

// Pick skin `name` with Select Skin….
async function pick(ed, name) {
  await ed.page.locator("#skin-btn").click();
  await expect(ed.prompt.locator("input")).toBeFocused();
  await ed.page.keyboard.press("Control+a");
  await ed.page.keyboard.type(name);
  await expect(ed.prompt.locator(".list .item.sel")).toContainText(name);
  await ed.page.keyboard.press("Enter");
  await expect(ed.prompt).toBeHidden();
}

test.describe("dark system", () => {
  test.use({ colorScheme: "dark" });
  test("Default paints its own dark theme, whatever the config's theme", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.goto();
    await expect(page.locator("html")).toHaveClass(/\bskin-default\b/);
    await expect.poll(() => ground(page)).toBe("#181a1f");
    await expect(page.locator("html")).toHaveClass(/\bground-dark\b/);
    // No theme to pick apart from the skin.
    const menu = await ed.openMenu("View");
    await expect(ed.menuItem(menu, "Select Theme…")).toHaveCount(0);
    await expect(ed.menuItem(menu, "Select Skin…")).toHaveCount(1);
    await page.keyboard.press("Escape");
  });

  test("a skin picked is the config's; the terminal's theme is left alone; Classic paints in it", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.goto();
    await pick(ed, "Slate");
    await expect.poll(() => kept().web?.skin).toBe("slate");
    expect(kept().theme).toBe("nord");
    await pick(ed, "Classic");
    await expect.poll(() => kept().web?.skin).toBe("classic");
    // Nord's ground.
    await expect.poll(() => ground(page)).toBe("#2e3440");
    expect(kept().theme).toBe("nord");
    // Another browser: the same skin.
    await page.evaluate(() => { localStorage.clear(); });
    await ed.reload();
    await expect(page.locator("#skin-btn")).toHaveText("Classic");
    // The address's skin wins for the page, and is not kept.
    await ed.goto("?skin=slate");
    await expect(page.locator("#skin-btn")).toHaveText("Slate");
    expect(kept().web?.skin).toBe("classic");
  });

  test("a skin an older client kept in this browser moves to the config", async ({ page }) => {
    // A config that names none, as an older client left it.
    const ed = new Editor(page, server());
    await ed.goto();
    await page.evaluate(() => { localStorage.setItem("fresh-web:skin2", JSON.stringify("slate")); });
    const c = kept();
    delete c.web;
    writeFileSync(configFile(), JSON.stringify(c));
    await ed.reload();
    await expect(page.locator("#skin-btn")).toHaveText("Slate");
    await expect.poll(() => kept().web?.skin).toBe("slate");
  });
});

test.describe("light system", () => {
  test.use({ colorScheme: "light" });
  test("Default paints its own light theme", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.goto();
    await expect.poll(() => ground(page)).toBe("#ffffff");
    await expect(page.locator("html")).toHaveClass(/\bground-light\b/);
    // The system turning dark repaints it.
    await page.emulateMedia({ colorScheme: "dark" });
    await expect.poll(() => ground(page)).toBe("#181a1f");
  });
});
