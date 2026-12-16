// Pictures: a Markdown document's image drawn from its file (read through
// the server), and image_viewer's picture of an image file (read by the
// editor, or drawn by a program on the server, as the editor captures it);
// each drawn again when its file changes on disk (the server's watch says
// so). Display math, on one line or several, drawn by its program.
import { test, expect, useServer, Editor } from "./fixtures.mjs";

// A 30 × 20 PNG, all one red.
const PNG = Buffer.from("iVBORw0KGgoAAAANSUhEUgAAAB4AAAAUCAIAAAAVyRqTAAAAH0lEQVR4nGM4ISdHI8QwavSo0aNGjxo9avSo0UPRaAA31GF/fN+N0AAAAABJRU5ErkJggg==", "base64");

// A 12 × 8 PNG, all one blue.
const BLUE_PNG = Buffer.from("iVBORw0KGgoAAAANSUhEUgAAAAwAAAAICAIAAABChommAAAAEUlEQVR42mMQ0bhDEDGMKgIAbaxpAQmrIfQAAAAASUVORK5CYII=", "base64");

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
    "images/changing.png": PNG,
    "changing.md": "# Changing\n\n![a picture](images/changing.png)\n\nAfter.\n",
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

  test("an image whose file changes on disk is read again and drawn as it is now", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.open("changing.md");
    await ed.press("Control+End");
    await ed.command("Markdown: Toggle Compose/Preview");
    const img = page.locator(".pane.active .surface.document .doc > .doc-content > .doc-body .doc-img img");
    await expect.poll(() => img.evaluate((el) => el.complete && [el.naturalWidth, el.naturalHeight])).toEqual([30, 20]);
    expect(await middle(img)).toEqual([200, 30, 30, 255]);
    // Another program writes the file: the picture follows it.
    server().write("images/changing.png", BLUE_PNG);
    await expect.poll(() => img.evaluate((el) => el.complete && [el.naturalWidth, el.naturalHeight])).toEqual([12, 8]);
    expect(await middle(img)).toEqual([20, 40, 220, 255]);
    expect(ed.consoleErrors).toEqual([]);
  });
});

test.describe("image_viewer, a file the editor reads", () => {
  const server = useServer({ "photo.png": PNG });

  test("a PNG opens as its picture, read by the editor with no program, in place of the file", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.goto(`?open=${encodeURIComponent("photo.png")}`);
    const picture = page.locator(".pane.active .surface .pictures img.picture");
    await expect(picture).toHaveCount(1);
    await expect.poll(() => picture.evaluate((el) => el.complete && el.naturalWidth > 0)).toBe(true);
    // The file's own red, not a program's.
    expect(await middle(picture)).toEqual([200, 30, 30, 255]);
    await expect(ed.activeTab).toHaveText(/^photo\.png×$/);
    await expect.poll(async () => (await ed.lines())[0]).toBe("photo.png");
    expect(ed.consoleErrors).toEqual([]);
  });
});

test.describe("image_viewer", () => {
  // The program: one that places a 2 × 2 red picture over 4 × 2 cells with
  // the kitty graphics protocol, whatever the file. It draws formats the
  // editor doesn't read itself, such as TIFF.
  const draw = "printf '\\033_Ga=T,f=24,s=2,v=2,c=4,r=2,q=2;/wAA/wAA/wAA/wAA\\033\\\\'";
  const server = useServer({ "photo.tif": PNG }, null, {
    editor: { external_image_programs: true },
    plugins: { image_viewer: { settings: { command: "sh", args: ["-c", draw, "sh", "{file}"] } } },
  });

  test("an image file opens as the picture its program draws, over the cells it took, in place of the file", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.goto(`?open=${encodeURIComponent("photo.tif")}`);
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
    await expect(ed.activeTab).toHaveText(/^photo\.tif×$/);
    await expect.poll(async () => (await ed.lines())[0]).toBe("photo.tif");
    expect(ed.consoleErrors).toEqual([]);
  });
});

test.describe("image_viewer, a file changing", () => {
  // The program: one that places a 2 × 2 picture over 4 × 2 cells, its
  // pixels the file's text (base64 RGB).
  const draw = "printf '\\033_Ga=T,f=24,s=2,v=2,c=4,r=2,q=2;%s\\033\\\\' \"$(cat \"$1\")\"";
  const server = useServer({ "pixels.png": "/wAA/wAA/wAA/wAA" }, null, {
    editor: { external_image_programs: true },
    plugins: { image_viewer: { settings: { command: "sh", args: ["-c", draw, "sh", "{file}"] } } },
  });

  test("an image file's picture is drawn again by its program when the file changes on disk", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.goto(`?open=${encodeURIComponent("pixels.png")}`);
    const picture = page.locator(".pane.active .surface .pictures img.picture");
    await expect(picture).toHaveCount(1);
    await expect.poll(() => picture.evaluate((el) => el.complete && el.naturalWidth > 0)).toBe(true);
    expect(await middle(picture)).toEqual([255, 0, 0, 255]);
    // Blue now (and a byte longer, so its size says it changed too).
    server().write("pixels.png", "AAD/AAD/AAD/AAD/\n");
    await expect.poll(async () => {
      const shown = picture.first();
      return (await shown.evaluate((el) => el.complete && el.naturalWidth > 0)) ? middle(shown) : null;
    }).toEqual([0, 0, 255, 255]);
    await expect(picture).toHaveCount(1);
    await expect(ed.activeTab).toHaveText(/^pixels\.png×$/);
    expect(ed.consoleErrors).toEqual([]);
  });
});

test.describe("display math", () => {
  // The math program: one that prints the formula it is given, marked.
  const server = useServer({
    "math.md": "# Math\n\n$$ x^2 $$\n\nBetween.\n\n$$\ny^2\n$$\n\nAfter.\n",
  }, null, {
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

test.describe("a picture that follows the cursors", () => {
  // A picture tool whose template takes `{selection}` (as LilyPond's and
  // ABC's do) is given what the cursors are on (`getAllCursors`). Its
  // picture isn't drawn here (the block shows as code), and the document's
  // other blocks still are.
  const server = useServer({
    "follows.md": "# Follows\n\n```marked\nnotes\n```\n\n$$ x^2 $$\n\nAfter.\n",
  }, null, {
    plugins: {
      markdown_compose: {
        settings: {
          renderers: { math: { command: "sh", args: ["-c", "printf 'DRAWN %s\\n' \"$1\"", "sh", "{source}"] } },
          renderer_tools: { marker: { command: "sh", args: ["-c", "exit 1"], output: "png", template: ["{selection}", "{source}"] } },
          renderer_languages: { marked: { tools: ["marker"] } },
        },
      },
    },
  });

  test("a document with such a block still draws its other blocks", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.open("follows.md");
    await ed.press("Control+End");
    await ed.command("Markdown: Toggle Compose/Preview");
    const doc = page.locator(".pane.active .surface.document .doc > .doc-content > .doc-body");
    const drawings = doc.locator(".doc-drawing");
    await expect(drawings).toHaveCount(1);
    await expect(drawings.nth(0)).toContainText("DRAWN x^2");
    await expect(doc).toContainText("notes");
    expect(ed.consoleErrors).toEqual([]);
  });
});
