// What a language server does not offer is not asked of it: the fake
// server below leaves inlay hints out of its capabilities (it would answer
// them all the same, as a server that does not check), so none show.
// (lsp.spec.mjs shows them where the server offers them.)
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const server = useServer({ "hints.py": "x = 1\n" }, { inlayHintProvider: null });

test("inlay hints are not asked of a server that does not offer them", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("hints.py");
  await expect(ed.facts).toContainText("LSP python");
  // Edits ask for hints again (after a pause), where they are offered.
  await ed.press("Control+End");
  await ed.type("y = 2\n");
  await page.waitForTimeout(1500);
  await ed.expectLines(["x = 1", "y = 2"]);
  expect(server().log()).not.toContain("textDocument/inlayHint");
  expect(ed.consoleErrors).toEqual([]);
});
