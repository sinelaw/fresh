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
  // Edits ask for hints again (after a pause), where they are offered; the
  // code lenses, which this server does offer, are asked for after the same
  // pause, just after the hints: once they are answered, the hints' turn
  // has passed.
  await ed.press("Control+End");
  /** @type {string[]} */
  const asked = [];
  page.on("request", (r) => {
    const body = r.postDataJSON();
    if (body?.op === "lsp.call") asked.push(body.method);
  });
  const lenses = page.waitForResponse((r) => r.request().postDataJSON()?.method === "textDocument/codeLens");
  await ed.type("y = 2\n");
  await lenses;
  await ed.expectLines(["x = 1", "y = 2"]);
  expect(asked).not.toContain("textDocument/inlayHint");
  expect(ed.consoleErrors).toEqual([]);
});
