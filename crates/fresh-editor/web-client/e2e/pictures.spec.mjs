// Pictures: a Markdown document's image drawn from its file (read through
// the server), and image_viewer's picture of an image file (drawn by a
// program on the server, as the editor captures it). Display math, on one
// line or several, drawn by its program.
import { test, expect, useServer, Editor } from "./fixtures.mjs";

// A 30 × 20 PNG, all one red.
const PNG = Buffer.from("iVBORw0KGgoAAAANSUhEUgAAAB4AAAAUCAIAAAAVyRqTAAAAH0lEQVR4nGM4ISdHI8QwavSo0aNGjxo9avSo0UPRaAA31GF/fN+N0AAAAABJRU5ErkJggg==", "base64");

// The red at the middle of image `img` (drawn on a canvas): [r, g, b, a].
const middle = (img) => img.evaluate((el) => {
  const c = document.createElement("canvas");
  c.width = el.naturalWidth;
  c.height = el.naturalHeight;
  const g = c.getContext("2d");
  g.drawImage(el, 0, 0);
  return [...g.getImageData(c.width >> 1, c.height >> 1, 1, 1).data];
});

test.describe("a Markdown document's images", () => {
  const server = useServer({
    "images/dot.png": PNG,
    "pictured.md": "# Pictured\n\n![a red dot](images/dot.png)\n\n![far away](https://example.invalid/far.png)\n\nAfter.\n",
  });

  test("markdown_compose draws a local image at its size, read through the server; a URL is named, not fetched", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.open("pictured.md");
    await ed.press("Control+End");
    await ed.command("Markdown: Toggle Compose/Preview");
    const doc = page.locator(".pane.active .surface.document .doc > .doc-content > .doc-body");
    const img = doc.locator(".doc-img img");
    await expect(img).toHaveCount(1);
    await expect(img).toHaveAttribute("alt", "a red dot");
    await expect.poll(() => img.evaluate((el) => el.complete && [el.naturalWidth, el.naturalHeight])).toEqual([30, 20]);
    expect(await middle(img)).toEqual([200, 30, 30, 255]);
    // The URL's line names it, as the terminal editor's does.
    await expect(doc).toContainText("Image: far away — https://example.invalid/far.png");
    await expect(doc).toContainText("After.");
    expect(ed.consoleErrors).toEqual([]);
  });
});

test.describe("image_viewer", () => {
  // The program: one that places a 2 × 2 red picture over 4 × 2 cells with
  // the kitty graphics protocol, whatever the file.
  const draw = "printf '\\033_Ga=T,f=24,s=2,v=2,c=4,r=2,q=2;/wAA/wAA/wAA/wAA\\033\\\\'";
  const server = useServer({ "photo.png": PNG }, null, null, {
    editor: { external_image_programs: true },
    plugins: { image_viewer: { settings: { command: "sh", args: ["-c", draw, "sh", "{file}"] } } },
  });

  test("an image file opens as the picture its program draws, over the cells it took, in place of the file", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.goto(`?open=${encodeURIComponent("photo.png")}`);
    const picture = page.locator(".pane.active .surface .pictures img.picture");
    await expect(picture).toHaveCount(1);
    await expect.poll(() => picture.evaluate((el) => el.complete && el.naturalWidth > 0)).toBe(true);
    // Four cells across and two down, at this page's cell size.
    const [w, h, cssW, cssH] = await picture.evaluate((el) => [el.naturalWidth, el.naturalHeight, el.getBoundingClientRect().width, el.getBoundingClientRect().height]);
    expect(w % 4).toBe(0);
    expect(h % 2).toBe(0);
    expect(cssW / cssH).toBeCloseTo(w / h, 1);
    expect(await middle(picture)).toEqual([255, 0, 0, 255]);
    // The file's place is the picture's buffer: its name over the picture.
    await expect(ed.activeTab).toHaveText(/^photo\.png×$/);
    await expect.poll(async () => (await ed.lines())[0]).toBe("photo.png");
    expect(ed.consoleErrors).toEqual([]);
  });
});

test.describe("display math", () => {
  // The math program: one that prints the formula it is given, marked.
  const server = useServer({
    "math.md": "# Math\n\n$$ x^2 $$\n\nBetween.\n\n$$\ny^2\n$$\n\nAfter.\n",
  }, null, null, {
    plugins: { markdown_compose: { settings: { renderers: { math: { command: "sh", args: ["-c", "printf 'DRAWN %s\\n' \"$1\"", "sh", "{source}"] } } } } },
  });

  test("display math on one line is drawn by its program, as math over several lines is", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.open("math.md");
    await ed.press("Control+End");
    await ed.command("Markdown: Toggle Compose/Preview");
    const doc = page.locator(".pane.active .surface.document .doc > .doc-content > .doc-body");
    const drawings = doc.locator(".doc-drawing");
    await expect(drawings).toHaveCount(2);
    await expect(drawings.nth(0)).toContainText("DRAWN x^2");
    await expect(drawings.nth(1)).toContainText("DRAWN y^2");
    // Titled as the terminal editor's frame is: the drawing and its program.
    await expect(drawings.nth(0)).toHaveAttribute("data-lang", "math · sh");
    await expect(drawings.nth(1)).toHaveAttribute("data-lang", "math · sh");
    // The delimiters are not drawn in their place.
    await expect(doc).not.toContainText("$$");
    await expect(doc).toContainText("Between.");
    expect(ed.consoleErrors).toEqual([]);
  });
});
