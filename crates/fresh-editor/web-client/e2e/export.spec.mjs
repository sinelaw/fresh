// Export… in the browser: markdown_compose's dialog drawn on the page's
// widget runtime (its number cell and its preview picture among its
// controls), the page typeset on the server, and the export written into
// the workspace; "Open the file when done" hands the file to the browser.
import { test, expect, useServer, Editor } from "./fixtures.mjs";

test.describe("Export…", () => {
  const server = useServer({
    "doc.md": "# A Sample Document\n\nSome *emphasis* and **strong** text.\n\n- one\n- two\n\n```rust\nfn main() {}\n```\n",
    "prog.rs": "fn main() {\n    let x = 1;\n    println!(\"{}\", x);\n}\n",
  });

  /** The dialog, opened on the active file, once its preview is drawn. */
  async function openDialog(ed) {
    await ed.command("Export…");
    const dialog = ed.page.locator(".float-box", { has: ed.page.locator(".float-title", { hasText: /^Export / }) });
    await expect(dialog).toBeVisible();
    await expect(dialog.locator(".wimage img")).toBeVisible({ timeout: 30_000 });
    return dialog;
  }
  const choose = (dialog, option) => dialog.locator(".wradio-option", { hasText: new RegExp(`^${option}$`) }).click();

  test("the dialog shows every choice and a picture of the page; a Markdown file exports to HTML and PDF", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.open("doc.md");
    const dialog = await openDialog(ed);
    // Each choice is there (the styles in a row or a list, as the room has
    // them), and the page's picture beside them.
    for (const caption of ["Format", "Save to", "Style", "Text font", "Code font", "Size (px)", "Colors"]) {
      await expect(dialog.locator(".wcaption", { hasText: new RegExp(`^${caption.replace(/[()]/g, "\\$&")}$`) })).toBeVisible();
    }
    // The size is a number cell: the arrows step it within its bounds.
    const size = dialog.locator(".wnumber input");
    await size.click();
    const was = Number(await size.inputValue());
    await ed.press("ArrowUp");
    await expect(size).toHaveValue(String(Math.min(48, was + 1)));
    await ed.press("ArrowDown");
    await expect(size).toHaveValue(String(was));
    // Clicked and typed into, the value typed replaces it (a letter is not
    // a number's), committed by Enter.
    await dialog.locator(".float-title").click();
    await size.click();
    // (Once its value shows selected, as a person sees it before typing.)
    await expect.poll(() => size.evaluate((el) => el.selectionEnd - el.selectionStart)).toBe(2);
    await page.keyboard.type("2x0");
    await ed.press("Enter");
    await expect(size).toHaveValue("20");
    // The buttons stay in the dialog, under the form and the preview.
    await expect(dialog.locator("button.wbutton.primary")).toBeInViewport();

    await choose(dialog, "HTML");
    await dialog.locator("button.wbutton.primary").click();
    await expect(dialog).toBeHidden();
    await expect(ed.status).toContainText("doc.html");
    expect(server().read("doc.html")).toContain("<title>A Sample Document</title>");

    const again = await openDialog(ed);
    await choose(again, "PDF");
    await again.locator("button.wbutton.primary").click();
    await expect(ed.status).toContainText("doc.pdf", { timeout: 30_000 });
    expect(server().readBytes("doc.pdf").subarray(0, 5).toString()).toBe("%PDF-");
    expect(ed.consoleErrors).toEqual([]);
  });

  test("a program's source exports as a listing in its colours; Open when done downloads a page", async ({ page }) => {
    const ed = new Editor(page, server());
    await ed.open("prog.rs");
    const dialog = await openDialog(ed);
    await choose(dialog, "HTML");
    const open = dialog.locator(".wtoggle", { hasText: "Open the file" }).locator("input");
    if (!(await open.isChecked())) await open.click();
    await expect(open).toBeChecked();
    const download = page.waitForEvent("download");
    await dialog.locator("button.wbutton.primary").click();
    expect((await download).suggestedFilename()).toBe("prog.rs.html");
    const html = server().read("prog.rs.html");
    expect(html).toContain("println!");
    // Its syntax's colours (`getHighlights`): the keyword in a colour of its own.
    expect(html).toMatch(/<span[^>]*style="[^"]*color:[^"]*"[^>]*>fn<\/span>/);
    expect(ed.consoleErrors).toEqual([]);
  });
});
