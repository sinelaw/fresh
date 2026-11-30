// The machines New Workspace offers: a declared one is removed there, and
// the dialog asks for them as it opens, so a change another client made is
// seen without a reload.
import { test, expect, useServer, Editor } from "./fixtures.mjs";

/** A machine declared, reached over ssh (never: the hosts do not exist). */
const declared = (name) => ({ name, host: { kind: "ssh", target: `${name}.invalid`, identity: null, options: [] } });

const server = useServer({}, { machines: [declared("build"), declared("gpu"), declared("spare")] });

/** Open New Workspace from the palette: the dialog, and its Machine choice. */
async function newWorkspace(ed) {
  await ed.command("Orchestrator: New Workspace…");
  const dialog = ed.page.locator(".panel-dialog", { has: ed.page.locator(".panel-head .t", { hasText: /^New Workspace$/ }) });
  await expect(dialog).toBeVisible();
  return { dialog, machine: dialog.locator('select[data-key="machine"]') };
}

/** The Machine choice's labels. */
const labels = (machine) => machine.locator("option");

/** Choose the machine whose label starts with `name`. */
async function chooseMachine(machine, name) {
  const value = await machine.locator("option", { hasText: new RegExp(`^${name} `) }).getAttribute("value");
  if (value === null) throw new Error(`no machine ${name}`);
  await machine.selectOption(value);
}

test("a declared machine is removed from New Workspace, once confirmed", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  const { dialog, machine } = await newWorkspace(ed);
  const remove = dialog.getByRole("button", { name: "Remove…" });
  // This machine is not declared: nothing to remove.
  await expect(remove).toHaveCount(0);
  await chooseMachine(machine, "build");
  await expect(remove).toBeVisible();

  // Cancelled: it stays.
  await remove.click();
  await expect(ed.prompt).toBeVisible();
  await expect(ed.prompt).toContainText("Remove machine build?");
  await page.keyboard.press("Escape");
  await expect(ed.prompt).toBeHidden();
  await expect(labels(machine)).toContainText(["build (build.invalid)"]);

  // Confirmed: it is gone, and the choice is this machine.
  await remove.click();
  await expect(ed.prompt.locator(".list .item.sel")).toContainText("Remove Machine");
  await page.keyboard.press("Enter");
  await expect(ed.prompt).toBeHidden();
  await expect(labels(machine)).not.toContainText(["build (build.invalid)"]);
  await expect(machine.locator("option:checked")).toHaveText("This machine");
  await expect(remove).toHaveCount(0);
  // And for the next page, too.
  await ed.reload();
  const again = await newWorkspace(ed);
  await expect(labels(again.machine)).not.toContainText(["build (build.invalid)"]);
  await expect(labels(again.machine)).toContainText(["gpu (gpu.invalid)"]);
});

test("New Workspace shows the machines as they are when it opens", async ({ page, browser }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  // Another client removes one after this page was told the machines.
  const other = await browser.newContext();
  const ed2 = new Editor(await other.newPage(), server());
  await ed2.goto();
  const theirs = await newWorkspace(ed2);
  await chooseMachine(theirs.machine, "spare");
  await theirs.dialog.getByRole("button", { name: "Remove…" }).click();
  await ed2.page.keyboard.press("Enter");
  await expect(labels(theirs.machine)).not.toContainText(["spare (spare.invalid)"]);
  await other.close();

  const { machine } = await newWorkspace(ed);
  await expect(labels(machine)).not.toContainText(["spare (spare.invalid)"]);
  await expect(labels(machine)).toContainText(["gpu (gpu.invalid)"]);
});
