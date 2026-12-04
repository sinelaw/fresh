// Language-server features against testdata/fake-lsp.py, the host's
// python language server here: it answers from the documents it is sent,
// the same way every time. Each test edits a file of its own.
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const server = useServer({
  "command.py": "x = 1\n",
  "other.py": "y = 2\n",
  "resolve.py": "x = 1\n",
  "complete.py": "x = 1\n",
  "goto.py": "a = 1\nb = a\nc = a\nd = a\n",
  "refs.py": "a = 1\nb = a\nc = a\nd = a\n",
  "format.py": "abc\ndef\nghi\n",
  "highlight.py": "foo = 1\n# foo\nbar = foo\n",
  "rename.py": "fixed = 1\nvalue = fixed\n",
  "hints.py": "x = 1\n",
  "pull.py": "x = bad\n",
  "panel.py": "x = bad\n",
  "joined.py": "x = bad\n",
  "tokens.py": "thing = 1\nother = thing\n",
  "lens.py": "def go():\n    pass\n",
}, null, {});

/** Open `name` and wait for its language server. */
async function openPython(ed, name) {
  await ed.open(name);
  await expect(ed.facts).toContainText("LSP python");
}

/** Pick `label` in the open picker. */
async function pick(ed, label) {
  const input = ed.prompt.locator("input");
  await expect(input).toBeFocused();
  await ed.type(label);
  await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText(label);
  await ed.press("Enter");
  await expect(ed.prompt).toBeHidden();
}

test("a code action's command edits through the language server, opening the files it edits", async ({ page }) => {
  const ed = new Editor(page, server());
  await openPython(ed, "command.py");
  await ed.press("Alt+.");
  await pick(ed, "Run the header command");
  await ed.expectLines(["# command", "x = 1"]);
  await expect(ed.status).toHaveText("Applied: Header (2 change(s))");
  // The other file it edited is open behind, unsaved; the shown one stays.
  await expect(ed.activeTab).toHaveText("● command.py×");
  await expect(page.locator(".pane.active .tab", { hasText: "other.py" })).toHaveText("● other.py×");
  await page.locator(".pane.active .tab", { hasText: "other.py" }).click();
  await ed.expectLines(["# from a command", "y = 2"]);
  expect(server().read("other.py")).toBe("y = 2\n");
});

test("a lazy code action is resolved before it is applied", async ({ page }) => {
  const ed = new Editor(page, server());
  await openPython(ed, "resolve.py");
  await ed.press("Alt+.");
  await pick(ed, "Add a header");
  await ed.expectLines(["# header", "x = 1"]);
  await expect(ed.status).toHaveText("Applied: Add a header (1 change(s))");
});

test("a completion shows its resolved documentation and makes its import", async ({ page }) => {
  const ed = new Editor(page, server());
  await openPython(ed, "complete.py");
  await ed.press("Control+End");
  await ed.press("Control+Space");
  await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText("alpha");
  await expect(page.locator("#popup")).toHaveText("The alpha item.");
  await ed.press("ArrowDown");
  await expect(page.locator("#popup")).toHaveText("The beta item.");
  await ed.press("ArrowUp", "Enter");
  await expect(ed.prompt).toBeHidden();
  await ed.expectLines(["import alpha", "x = 1", "alpha"]);
  await expect(page.locator("#popup")).toBeHidden();
});

test("go to declaration, type definition and implementation", async ({ page }) => {
  const ed = new Editor(page, server());
  await openPython(ed, "goto.py");
  // The fake server: a's declaration is its second occurrence, its type
  // definition its third, its implementation its last.
  await ed.command("LSP: Go to Declaration");
  await expect(ed.facts).toContainText("Ln 2, Col 5");
  const menu = await ed.openMenu("Go");
  await ed.menuItem(menu, "Go to Type Definition").click();
  await expect(ed.facts).toContainText("Ln 3, Col 5");
  // Implementations are listed as the editor lists them (its own
  // find_references plugin), even one.
  await ed.press("Control+F12");
  await expect(ed.prompt.locator(".label")).toHaveText("Implementations of 'a' (1)");
  await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText("goto.py:4");
  await ed.press("Enter");
  await expect(ed.facts).toContainText("Ln 4, Col 5");
});

test("references are listed by the editor's find_references, and the one chosen is opened", async ({ page }) => {
  const ed = new Editor(page, server());
  await openPython(ed, "refs.py");
  await ed.press("Shift+F12");
  await expect(ed.prompt.locator(".label")).toHaveText("References to 'a' (4)");
  await expect(ed.prompt.locator(".list .item")).toHaveCount(4);
  await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText("refs.py:1");
  await ed.press("ArrowDown", "ArrowDown");
  await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText("refs.py:3");
  await ed.press("Enter");
  await expect(ed.prompt).toBeHidden();
  await expect(ed.facts).toContainText("Ln 3, Col 5");
});

test("formatting formats the selection when there is one", async ({ page }) => {
  const ed = new Editor(page, server());
  await openPython(ed, "format.py");
  await ed.press("ArrowDown", "Shift+End");
  await ed.command("LSP: Format Document");
  await ed.expectLines(["abc", "DEF", "ghi"]);
  await expect(ed.status).toHaveText("Formatted the selection: 1 edit(s)");
  await ed.press("Escape");
  await ed.command("LSP: Format Selection");
  await expect(ed.status).toHaveText("No selection to format");
  await ed.command("LSP: Format Document");
  await ed.expectLines(["ABC", "DEF", "GHI"]);
  await expect(ed.status).toHaveText("Formatted: 1 edit(s)");
});

test("the symbol at the cursor is highlighted where the server says it occurs", async ({ page }) => {
  const ed = new Editor(page, server());
  await openPython(ed, "highlight.py");
  const marked = page.locator(".pane.active .surface .text .row span[style*=\"occurrence\"]");
  // The fake server leaves out comment lines; the textual highlight would
  // mark three.
  await ed.press("ArrowRight");
  await expect(marked).toHaveCount(2);
  await expect(marked).toHaveText(["foo", "foo"]);
  await ed.press("ArrowDown", "Home");
  await expect(marked).toHaveCount(0);
});

test("rename asks the server whether the place can be renamed, and what it is", async ({ page }) => {
  const ed = new Editor(page, server());
  await openPython(ed, "rename.py");
  await ed.press("F2");
  await expect(ed.status).toHaveText("Cannot rename at this position");
  await ed.press("ArrowDown");
  await ed.press("F2");
  const input = ed.prompt.locator("input");
  await expect(input).toHaveValue("value");
  await ed.type("total");
  await ed.press("Enter");
  await ed.expectLines(["fixed = 1", "total = fixed"]);
});

test("inlay hints are asked again when the server refreshes them", async ({ page }) => {
  const ed = new Editor(page, server());
  // The fake server hints in files named hints*; hints are on by default.
  await openPython(ed, "hints.py");
  await expect.poll(async () => (await ed.lines())[0]).toMatch(/^x = 1 hint \d+$/);
  const before = (await ed.lines())[0];
  await ed.press("Alt+.");
  await pick(ed, "Refresh inlay hints");
  await expect.poll(async () => (await ed.lines())[0]).not.toBe(before);
  await expect.poll(async () => (await ed.lines())[0]).toMatch(/^x = 1 hint \d+$/);
});

test("diagnostics are pulled from a server that is asked for them", async ({ page }) => {
  const ed = new Editor(page, server());
  await openPython(ed, "pull.py");
  await expect(ed.facts).toContainText("▲ 1");
  await ed.press("Control+End");
  await ed.type("bad");
  await expect(ed.facts).toContainText("▲ 2");
});

test("a page that opens a document another page holds is given its diagnostics", async ({ page }) => {
  const first = new Editor(page, server());
  await openPython(first, "joined.py");
  await expect(first.facts).toContainText("▲ 1");
  // The document is open already: no language server is asked again, and
  // the report the first page has is the second's too.
  const other = await page.context().newPage();
  const second = new Editor(other, server());
  await openPython(second, "joined.py");
  await expect(second.facts).toContainText("▲ 1");
  expect(second.consoleErrors).toEqual([]);
  await other.close();
});

test("the editor's diagnostics panel lists them in the utility dock, and the one chosen is opened", async ({ page }) => {
  const ed = new Editor(page, server());
  await openPython(ed, "panel.py");
  await expect(ed.facts).toContainText("▲ 1");
  await ed.command("Show Diagnostics Panel");
  // The plugin's panel: a split of its own (the dock), with the keys.
  await expect(page.locator(".pane")).toHaveCount(2);
  await expect(ed.activeTab).toHaveText("*Diagnostics*×");
  await ed.expectLines(["Diagnostics (Current File):", "", "panel.py:", "[W] 1:5 bad on line 1", "", "Enter:select | Esc:close"]);
  // Down to the diagnostic (the cursor_moved hook follows it), and Enter
  // closes the panel and opens it.
  await ed.press("ArrowDown", "ArrowDown", "ArrowDown");
  await ed.press("Enter");
  await expect(page.locator(".pane")).toHaveCount(1);
  await expect(ed.activeTab).toHaveText("panel.py×");
  await expect(ed.facts).toContainText("Ln 1, Col 5");
  expect(ed.consoleErrors).toEqual([]);
});

test("semantic tokens colour what the server knows of the code", async ({ page }) => {
  const ed = new Editor(page, server());
  // The fake server makes every "thing" in a file named tokens* a type.
  await openPython(ed, "tokens.py");
  const typed = page.locator(".pane.active .surface .text .row span[style*=\"syntax-type\"]");
  await expect(typed).toHaveText(["thing", "thing"]);
  // Asked again after an edit: the new one is coloured too.
  await ed.press("Control+End");
  await ed.type("thing");
  await expect(typed).toHaveText(["thing", "thing", "thing"]);
});

test("code lenses show above their lines, resolved, and run", async ({ page }) => {
  const ed = new Editor(page, server());
  // The fake server's lenses: above each `def` in a file named lens*.
  await ed.open("lens.py");
  await ed.expectLines(["Run go | go: 1 reference", "def go():", "    pass"]);
  const menu = await ed.openMenu("LSP");
  await ed.menuItem(menu, "Run Code Lens…").click();
  await pick(ed, "Run go");
  await ed.expectLines(["# ran go", "Run go | go: 1 reference", "def go():"]);
});
