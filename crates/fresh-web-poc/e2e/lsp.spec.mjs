// Language-server features against testdata/fake-lsp.py, the host's
// python language server here: it answers from the documents it is sent,
// the same way every time. Each test edits a file of its own.
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const server = useServer({
  "command.py": "x = 1\n",
  "other.py": "y = 2\n",
  "resolve.py": "x = 1\n",
  "complete.py": "x = 1\n",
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
  await ed.press("Control+.");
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
  await ed.press("Control+.");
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
