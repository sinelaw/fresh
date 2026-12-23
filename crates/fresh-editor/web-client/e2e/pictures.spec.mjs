// Pictures: a Markdown document's image drawn from its file (read through
// the server), and image_viewer's picture of an image file (read by the
// editor, or drawn by a program on the server, as the editor captures it);
// each drawn again when its file changes on disk (the server's watch says
// so). Display math, on one line or several, drawn by its program.
import { test, expect, useServer, Editor } from "./fixtures.mjs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";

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
    await ed.command("Markdown: Rendered View");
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
    await ed.command("Markdown: Rendered View");
    const img = page.locator(".pane.active .surface.document .doc > .doc-content > .doc-body .doc-img img");
    await expect.poll(() => img.evaluate((el) => el.complete && [el.naturalWidth, el.naturalHeight])).toEqual([30, 20]);
    expect(await middle(img)).toEqual([200, 30, 30, 255]);
    // Another program writes the file: the picture follows it.
    server().write("images/changing.png", BLUE_PNG);
    await expect.poll(() => img.evaluate((el) => el.complete && [el.naturalWidth, el.naturalHeight])).toEqual([12, 8]);
    expect(await middle(img)).toEqual([20, 40, 220, 255]);
  });

  test("Markdown: Toggle Pictures names the image in its place, and draws it again", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.open("pictured.md");
    await ed.press("Control+End");
    await ed.command("Markdown: Rendered View");
    const doc = page.locator(".pane.active .surface.document .doc > .doc-content > .doc-body");
    const img = doc.locator(".doc-img img");
    await expect(img).toHaveCount(1);
    await ed.command("Markdown: Toggle Pictures");
    await expect(img).toHaveCount(0);
    await expect(doc).toContainText("Image: a red dot — images/dot.png");
    await ed.command("Markdown: Toggle Pictures");
    await expect(img).toHaveCount(1);
    await expect(doc).not.toContainText("Image: a red dot");
    expect(ed.consoleErrors).toEqual([]);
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
    // Four cells across and two down, at this page's cell size. The page may
    // draw the picture again, in a new element, between finding one and
    // measuring it: one no longer on the page has no size, so it is looked
    // for again.
    let drawn = null, sizes = null;
    await expect.poll(async () => {
      drawn = await picture.elementHandle();
      sizes = await drawn.evaluate((el) => {
        if (!el.isConnected || !el.complete || el.naturalWidth === 0) return null;
        const r = el.getBoundingClientRect();
        return [el.naturalWidth, el.naturalHeight, r.width, r.height];
      });
      return sizes !== null;
    }).toBe(true);
    const [w, h, cssW, cssH] = sizes;
    expect(w % 4).toBe(0);
    expect(h % 2).toBe(0);
    expect(cssW / cssH).toBeCloseTo(w / h, 1);
    expect(await middle(drawn)).toEqual([255, 0, 0, 255]);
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
    await ed.command("Markdown: Rendered View");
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
    await ed.command("Markdown: Rendered View");
    const doc = page.locator(".pane.active .surface.document .doc > .doc-content > .doc-body");
    const drawings = doc.locator(".doc-drawing");
    await expect(drawings).toHaveCount(1);
    await expect(drawings.nth(0)).toContainText("DRAWN x^2");
    await expect(doc).toContainText("notes");
    expect(ed.consoleErrors).toEqual([]);
  });
});

test.describe("the renderers' notice, a program not installed", () => {
  // Mermaid's program is one that isn't there.
  const server = useServer({
    "missing.md": "# Missing\n\n```mermaid\ngraph LR\n  A --> B\n```\n\nAfter.\n",
  }, null, {
    plugins: { markdown_compose: { settings: { renderer_tools: { termaid: { command: "/nonexistent/termaid", args: ["{file}"] } } } } },
  });

  test("says so in the bottom right without the keyboard; Esc puts it away; Install Help names the program", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.open("missing.md");
    await ed.command("Markdown: Rendered View");
    const notice = page.locator("#notices .notice");
    await expect(notice).toHaveCount(1);
    await expect(notice).toContainText("termaid");
    await expect(notice).toContainText("Not installed, so these blocks aren't drawn: mermaid.");
    await expect(notice.getByRole("button")).toHaveText(["Install help…", "Don't show again", "Dismiss"]);
    // In the bottom right of the page.
    const box = await notice.boundingBox();
    const size = page.viewportSize();
    expect(box.x + box.width).toBeGreaterThan(size.width - 40);
    expect(box.y + box.height).toBeGreaterThan(size.height - 80);
    // The keyboard stays with the document.
    await expect(page.locator("#input")).toBeFocused();
    // Esc puts it away.
    await ed.press("Escape");
    await expect(notice).toHaveCount(0);
    // The palette's command lists the program's site, in the prompt it
    // opens in place of the palette (so not `ed.command`, which waits for
    // the prompt to close).
    await ed.press("Control+p");
    await expect(ed.prompt.locator("input")).toBeFocused();
    await ed.type("Markdown: Install Help for Renderers");
    await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText("Markdown: Install Help for Renderers");
    await ed.press("Enter");
    await expect(ed.prompt.locator(".list .item").first()).toContainText("termaid - Copy URL: https://github.com/fasouto/termaid");
    await ed.press("Escape");
    expect(ed.consoleErrors).toEqual([]);
  });
});

test.describe("the renderers' notice, a folder not trusted", () => {
  const server = useServer({
    "untrusted.md": "# Untrusted\n\n```math\nx^2\n```\n\nAfter.\n",
  }, null, {
    plugins: { markdown_compose: { settings: { renderer_tools: { utftex: { command: "sh", args: ["-c", "printf 'DRAWN %s\\n' \"$1\"", "sh", "{source}"] } } } } },
  }, { trusted: false });

  test("waits for trust, and the notice's Workspace Trust… trusts the folder, which draws the blocks", async ({ page }) => {
    // The question git in the repository would ask, put off (as Esc on it
    // does): the notice is what this is about.
    await server().api("workspace.trust_later", { workspace: server().hello.workspaces[0].id });
    const ed = new Editor(page, server());
    await ed.open("untrusted.md");
    await ed.command("Markdown: Rendered View");
    const notice = page.locator("#notices .notice");
    await expect(notice).toContainText("Not run until you trust this folder.");
    const doc = page.locator(".pane.active .surface.document .doc > .doc-content > .doc-body");
    await expect(doc.locator(".doc-drawing")).toHaveCount(0);
    await notice.getByRole("button", { name: "Workspace Trust…" }).click();
    await expect(ed.prompt.locator(".list .item.sel")).toContainText("Trust");
    await ed.press("Enter");
    await expect(doc.locator(".doc-drawing")).toContainText("DRAWN x^2");
    await expect(notice).toHaveCount(0);
    expect(ed.consoleErrors).toEqual([]);
  });
});

test.describe("stepping into a drawn block", () => {
  // A text tool that draws the block marked, so its drawing and its
  // source read apart.
  const server = useServer({
    "stepping.md": "# Stepping\n\n```marked\nnotes\n```\n\nAfter.\n",
  }, null, {
    plugins: {
      markdown_compose: {
        settings: {
          renderer_tools: { marker: { command: "sh", args: ["-c", "printf 'DRAWN '; cat \"$1\"", "sh", "{file}"] } },
          renderer_languages: { marked: { tools: ["marker"] } },
        },
      },
    },
  });

  test("Down from the line above steps onto its fence and shows its source; Up from below steps onto its last line", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.open("stepping.md");
    await ed.command("Markdown: Rendered View");
    const doc = page.locator(".pane.active .surface.document .doc > .doc-content > .doc-body");
    const drawing = doc.locator(".doc-drawing");
    await expect(drawing).toContainText("DRAWN notes");
    // Line 2, the blank line above the block; then onto its fence.
    await ed.press("ArrowDown");
    await expect(ed.facts).toContainText("Ln 2, Col 1");
    await ed.press("ArrowDown");
    await expect(ed.facts).toContainText("Ln 3, Col 1");
    await expect(drawing).toHaveCount(0);
    await expect(doc).toContainText("```marked");
    await ed.press("ArrowDown");
    await expect(ed.facts).toContainText("Ln 4, Col 1");
    // Out below it, the drawing back; then Up steps in from below.
    await ed.press("Control+End");
    await expect(drawing).toContainText("DRAWN notes");
    // From the last line (8): After. (7), the blank line (6), the fence.
    await ed.press("ArrowUp");
    await ed.press("ArrowUp");
    await expect(ed.facts).toContainText("Ln 6, Col 1");
    await expect(drawing).toContainText("DRAWN notes");
    await ed.press("ArrowUp");
    await expect(ed.facts).toContainText("Ln 5, Col 1");
    await expect(drawing).toHaveCount(0);
    expect(ed.consoleErrors).toEqual([]);
  });
});

test.describe("a block a program checks", () => {
  // A check tool: prints what it was given, and fails on a block that says
  // "bad".
  const check = "printf 'SAW %s\\n' \"$(cat \"$1\")\"; ! grep -q bad \"$1\"";
  const server = useServer({
    "checked.md": "# Checked\n\n```checked\ngood\n```\n\n```checked\nbad\n```\n\nAfter.\n",
  }, null, {
    plugins: {
      markdown_compose: {
        settings: {
          renderer_tools: { checker: { command: "sh", args: ["-c", check, "sh", "{file}"], output: "check" } },
          renderer_languages: { checked: { tools: ["checker"] } },
        },
      },
    },
  });

  test("shows the program's report and verdict under the block, which stays code", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.open("checked.md");
    await ed.command("Markdown: Rendered View");
    const doc = page.locator(".pane.active .surface.document .doc > .doc-content > .doc-body");
    const reports = doc.locator(".doc-code .doc-report");
    await expect(reports).toHaveCount(2);
    await expect(reports.nth(0)).toContainText("SAW good");
    await expect(reports.nth(0)).toContainText("✓ sh: no problems");
    await expect(reports.nth(1)).toContainText("SAW bad");
    await expect(reports.nth(1)).toContainText("✗ sh found problems");
    // The blocks stay code.
    await expect(doc.locator(".doc-drawing")).toHaveCount(0);
    await expect(doc.locator(".doc-code").nth(0)).toContainText("good");
    expect(ed.consoleErrors).toEqual([]);
  });
});

test.describe("a block a language server checks", () => {
  // The suite's language server as a check tool's server (`server: "lsp"`):
  // kept running beside the editor (`spawnBackgroundProcess`), each block a
  // document it is sent over its standard input. It warns on a line that
  // says "bad".
  const fakeLsp = resolve(dirname(fileURLToPath(import.meta.url)), "../testdata/fake-lsp.py");
  const server = useServer({
    "served.md": "# Served\n\n```served\nall bad here\n```\n\nAfter.\n",
  }, null, {
    plugins: {
      markdown_compose: {
        settings: {
          renderer_tools: { served: { command: "python3", args: [fakeLsp], output: "check", server: "lsp" } },
          renderer_languages: { served: { tools: ["served"] } },
        },
      },
    },
  });

  test("runs the server in the background and shows what it reports under the block", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.open("served.md");
    await ed.command("Markdown: Rendered View");
    const report = page.locator(".pane.active .surface.document .doc-code .doc-report");
    await expect(report).toContainText("bad on line 1");
    await expect(report).toContainText("passed, with warnings");
    // Nothing says the program isn't installed.
    await expect(page.locator("#notices .notice")).toHaveCount(0);
    expect(ed.consoleErrors).toEqual([]);
  });
});

test.describe("a block a program draws as a picture", () => {
  // A picture tool that writes the red PNG above, whatever the block says.
  const server = useServer({
    "pictured-block.md": "# Pictured\n\n```painted\nanything\n```\n\nAfter.\n",
  }, null, {
    plugins: {
      markdown_compose: {
        settings: {
          renderer_tools: { painter: { command: "sh", args: ["-c", `printf '%s' '${PNG.toString("base64")}' | base64 -d > "$1"`, "sh", "{out}"], output: "png" } },
          renderer_languages: { painted: { tools: ["painter"] } },
        },
      },
    },
  });

  test("draws the picture in the block's place; with the cursor in the block, its source over the picture", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.open("pictured-block.md");
    await ed.command("Markdown: Rendered View");
    const doc = page.locator(".pane.active .surface.document .doc > .doc-content > .doc-body");
    const img = doc.locator(".doc-picture img.doc-picture-img");
    await expect(img).toHaveCount(1);
    // (Read as the editor reads it, fitted to whole cells.)
    await expect.poll(() => img.evaluate((el) => el.complete && el.naturalWidth > 0)).toBe(true);
    expect(await middle(img)).toEqual([200, 30, 30, 255]);
    await expect(doc).not.toContainText("anything");
    // Down twice: onto the block's fence; its source shows, the picture
    // under it.
    await ed.press("ArrowDown", "ArrowDown");
    await expect(ed.facts).toContainText("Ln 3, Col 1");
    await expect(doc.locator(".doc-picture")).toHaveCount(0);
    await expect(doc.locator(".doc-code")).toContainText("anything");
    await expect(doc.locator(".doc-code img.doc-picture-img")).toHaveCount(1);
    expect(ed.consoleErrors).toEqual([]);
  });
});
