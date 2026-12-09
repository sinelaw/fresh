// The System Manual skin is 1-bit art: every pixel is ink, paper or one of
// its few flat colours, never a grey between them (dimmed text is ink on a
// checkerboard, not grey). A grey pixel is a soft edge: text or a box on a
// fraction of a pixel, a smoothed or synthesised glyph, a blur, a
// translucency. Each scene is taken with the skin picked
// (its editor theme with it), on a desktop at one device pixel to a CSS
// pixel and on a phone at two, and must have none.
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const server = useServer();

// The greys in a screenshot (r = g = b, neither black nor white): how many,
// and the box round them. Decoded on a blank page's canvas.
async function greys(page) {
  // (A face loads when first used, the dimmed one by a placeholder.)
  await page.evaluate(() => document.fonts.ready);
  const png = await page.screenshot({ animations: "disabled", caret: "hide" });
  const blank = await page.context().newPage();
  try {
    return await blank.evaluate(async (b64) => {
      const img = new Image();
      img.src = `data:image/png;base64,${b64}`;
      await img.decode();
      const c = new OffscreenCanvas(img.width, img.height);
      const g = c.getContext("2d");
      g.drawImage(img, 0, 0);
      const d = g.getImageData(0, 0, img.width, img.height).data;
      let n = 0, x0 = Infinity, y0 = Infinity, x1 = -1, y1 = -1;
      for (let i = 0; i < d.length; i += 4) {
        const r = d[i];
        if (r !== d[i + 1] || r !== d[i + 2] || r === 0 || r === 255) continue;
        const x = (i / 4) % img.width, y = Math.floor(i / 4 / img.width);
        n++; x0 = Math.min(x0, x); y0 = Math.min(y0, y); x1 = Math.max(x1, x); y1 = Math.max(y1, y);
      }
      return n === 0 ? { n } : { n, box: [x0, y0, x1, y1] };
    }, png.toString("base64"));
  } finally {
    await blank.close();
  }
}

// The page as it is now has no grey pixel.
async function expectCrisp(page, scene) {
  expect(await greys(page), `grey pixels in "${scene}"`).toEqual({ n: 0 });
}

// The skin picked as a user picks it (Select Skin…), so its editor theme
// comes with it; drawn once its theme and its font are in.
async function pickManual(ed) {
  const page = ed.page;
  await page.locator("#skin-btn").click();
  const input = ed.prompt.locator("input");
  await expect(input).toBeFocused();
  await page.keyboard.press("Control+a");
  await page.keyboard.type("System Manual");
  await expect(ed.prompt.locator(".list .item.sel")).toContainText("System Manual");
  await page.keyboard.press("Enter");
  await expect(page.locator("html")).toHaveClass(/\bskin-manual\b/);
  await expect.poll(() => page.evaluate(() => getComputedStyle(document.documentElement).getPropertyValue("--bg").trim())).toBe("#ffffff");
  await expect.poll(() => page.evaluate(async () => { await document.fonts.ready; return document.fonts.check('16px "Unifont Skin"') && document.fonts.check('bold 16px "Unifont Skin"'); })).toBe(true);
}

// The palette, opened as the fixtures' `command` opens it, and shut.
async function palette(ed) {
  const menu = await ed.openMenu("View");
  await ed.menuItem(menu, "Command Palette…").click();
  await expect(ed.prompt.locator("input")).toHaveValue(">");
}

for (const [name, viewport, deviceScaleFactor] of [["desktop", { width: 1440, height: 900 }, 1], ["phone", { width: 390, height: 844 }, 2]]) {
  test.describe(name, () => {
    test.use({ viewport, deviceScaleFactor });

    test(`System Manual has no soft pixels on a ${name}`, async ({ page }) => {
      const ed = new Editor(page, server());
      await ed.open("main.rs");
      await pickManual(ed);

      // A file with a selection: inverse video, the gutter, the tabs.
      await ed.press("Shift+ArrowDown");
      await ed.press("Shift+ArrowDown");
      await expectCrisp(page, "editor");

      const menu = await ed.openMenu("File");
      await expectCrisp(page, "File menu");
      await ed.press("Escape");
      await expect(menu).toBeHidden();

      await palette(ed);
      await expectCrisp(page, "command palette");
      await ed.press("Escape");
      await expect(ed.prompt).toBeHidden();

      await ed.command("Settings: Open");
      const settings = page.locator(".panel-dialog .settings");
      await expect(settings).toBeVisible();
      await expectCrisp(page, "Settings");
      await ed.press("Escape");
      await expect(settings).toBeHidden();

      await ed.command("Orchestrator: Open");
      const dock = page.locator("#left-dock");
      await expect(dock).toContainText("Orchestrator");
      await expectCrisp(page, "Orchestrator");
      await dock.locator(".wbutton", { hasText: "Menu" }).click();
      const popup = page.locator(".float-box.popup");
      await expect(popup).toBeVisible();
      await expectCrisp(page, "Orchestrator's menu");
      await ed.press("Escape");
      await expect(popup).toBeHidden();

      if (name === "phone") {
        await page.locator("#drawer-btn").click();
        await expect(page.locator(".drawer").first()).toBeVisible();
        await expectCrisp(page, "drawer");
      }
    });
  });
}
