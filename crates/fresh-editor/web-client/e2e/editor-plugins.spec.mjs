// The editor's own plugins (crates/fresh-editor/plugins), run in the
// browser on the editor's plugin API (app/js/editor_plugins.js).
import { spawnSync } from "node:child_process";
import { readFileSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const server = useServer({
  "gutter.txt": "one\ntwo\nthree\nfour\n", "grep.txt": "a Needle here\na needle there\n",
  "compare-left.txt": "alpha\nbeta\ngamma\ndelta\n", "compare-right.txt": "alpha\nBETA\ngamma\ndelta\nepsilon\n",
  // Two files compared, the right one with five lines inserted after the
  // left's tenth: the left draws five filler rows there.
  "insert-left.txt": Array.from({ length: 40 }, (_x, i) => `row ${i + 1}\n`).join(""),
  "insert-right.txt": [...Array.from({ length: 10 }, (_x, i) => `row ${i + 1}\n`), ...Array.from({ length: 5 }, (_x, i) => `new ${i + 1}\n`), ...Array.from({ length: 30 }, (_x, i) => `row ${i + 11}\n`)].join(""),
  // A file in a folder of its own, picked by browsing into it.
  "pick-dir/chosen.txt": "alpha\nbeta\n",
  // audit_mode's review and side-by-side diff, and live_diff, each on a
  // file of its own (changed on disk, or in its buffer, by its test).
  "a-review.txt": Array.from({ length: 12 }, (_x, i) => `line ${i + 1}\n`).join(""),
  "cmp.txt": Array.from({ length: 10 }, (_x, i) => `c${i + 1}\n`).join(""),
  // A composite's line with a tab and a wide character, and a composite
  // shown in two splits.
  "cmp-wide.txt": "t\tb中\nx\n",
  "cmp-split.txt": "s1\ns2\ns3\n",
  "live.txt": "alpha\nbeta\ngamma\n",
  // git_explorer's badges: a file changed on disk by its test, in a folder.
  "badges/changed.txt": "one\n",
  // search_replace's regex Replace All.
  "replace-me.txt": "alpha zebrafish one\nbeta zebrafish two\n",
  "composed.md": "# Title\n\nSome *text*.\n\n| Name | Qty |\n| :--- | ---: |\n| apple | 3 |\n\nThe end.\n",
  // Setext headings, a nested list and a paragraph long enough to wrap.
  "structure.md": `Title\n=====\n\nSub\n---\n\n- one\n  - two\n    - three\n- four\n\n${"wrapping words ".repeat(60).trim()}\n\nEnd.\n`,
  // More than one offer's bytes (64 KB): its first pass is offered a
  // screenful at a time.
  "long.md": Array.from({ length: 2500 }, (_x, i) => `Paragraph ${i + 1} of the long document.\n`).join("\n"),
  // Headings to list and jump to (markdown_toc).
  "toc.md": "# Title\n\nIntro.\n\n## Second\n\nMore.\n\n## Third\n\nEnd.\n",
  // Sections enough to scroll.
  "dual.md": Array.from({ length: 60 }, (_x, i) => `## Section ${i + 1}\n\nParagraph ${i + 1}.\n`).join("\n"),
  // Sections of a paragraph long enough to wrap, its words naming it.
  "rows.md": Array.from({ length: 40 }, (_x, i) => `## Part ${i + 1}\n\n${Array.from({ length: 30 }, (_y, k) => `p${i + 1}w${k + 1}`).join(" ")}\n`).join("\n"),
  // A tour of two steps on the project's files (code-tour's own format).
  ".fresh-tour.json": JSON.stringify({
    title: "Fixture tour", description: "Two stops", schema_version: "1.0",
    steps: [
      { step_id: 1, title: "The entry point", file_path: "main.rs", lines: [2, 3], explanation: "# Where it starts\n\nThe `main` function binds **x** and prints it." },
      { step_id: 2, title: "Some ASCII", file_path: "ascii.txt", lines: [2, 2], explanation: "# Plain words\n\nThree foos on one line." },
    ],
  }),
}, null, {
  // git_statusbar's branch, an element the status bar shows only when its
  // configuration names it (as in the terminal editor).
  editor: { status_bar: { right: ["{read_only}", "{line_ending}", "{encoding}", "{language}", "{lsp}", "{git_statusbar:branch}", "{palette}"] } },
});

/** git in the server's project. */
function git(...args) {
  const r = spawnSync("git", ["-c", "user.name=e2e", "-c", "user.email=e2e@example.invalid", ...args], { cwd: server().project, encoding: "utf8" });
  if (r.status !== 0) throw new Error(`git ${args.join(" ")}: ${r.stderr}`);
  return r.stdout.trim();
}

test("git_statusbar shows the branch and follows a checkout", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("main.rs");
  const branch = git("rev-parse", "--abbrev-ref", "HEAD");
  await expect(ed.facts).toContainText(branch);
  // HEAD changes on disk: the plugin's watch of it says so.
  git("checkout", "-q", "-b", "from-the-plugin");
  await expect(ed.facts).toContainText("from-the-plugin");
  git("checkout", "-q", branch);
  await expect(ed.facts).toContainText(branch);
  expect(ed.consoleErrors).toEqual([]);
});

test("git_explorer marks the explorer's rows from git's status, resolved by the server: a changed file M, a new one U, their folder a dot", async ({ page }) => {
  writeFileSync(join(server().project, "badges/changed.txt"), "one\ntwo\n");
  writeFileSync(join(server().project, "badges/new.txt"), "new\n");
  try {
    const ed = new Editor(page, server());
    await ed.open("main.rs");
    const row = (name) => page.locator("#sidebar .ui-list-row", { hasText: new RegExp(`^\\s*[▸▾]?\\s*${name.replace(".", "\\.")}`) });
    // A click opens the folder.
    await row("badges").click();
    await expect(row("changed.txt")).toContainText(/changed\.txt\s*M$/);
    await expect(row("new.txt")).toContainText(/new\.txt\s*U$/);
    await expect(row("badges")).toContainText(/badges\s*●$/);
    // The badge is at the row's right end, as the terminal draws it.
    const rowBox = await row("changed.txt").boundingBox();
    const badgeBox = await row("changed.txt").locator(":scope > .ui-row > *").last().boundingBox();
    expect(rowBox.x + rowBox.width - (badgeBox.x + badgeBox.width)).toBeLessThan(12);
    expect(ed.consoleErrors).toEqual([]);
  } finally {
    git("checkout", "--", "badges/changed.txt");
    git("clean", "-fq", "badges");
  }
});

test("merge_conflict resolves a conflicted file in three even splits: OURS, RESULT, THEIRS; Use Both writes both sides into RESULT", async ({ page }) => {
  // A file git has unmerged: its three stages in the index, the markers in
  // the working tree.
  const name = "conflicted.rs";
  const stage = (text) => {
    const r = spawnSync("git", ["hash-object", "-w", "--stdin"], { cwd: server().project, input: text, encoding: "utf8" });
    return r.stdout.trim();
  };
  const base = stage("fn f() {\n    one();\n}\n"), ours = stage("fn f() {\n    ours();\n}\n"), theirs = stage("fn f() {\n    theirs();\n}\n");
  writeFileSync(join(server().project, name), "fn f() {\n<<<<<<< HEAD\n    ours();\n=======\n    theirs();\n>>>>>>> other\n}\n");
  const index = spawnSync("git", ["update-index", "--index-info"], { cwd: server().project, encoding: "utf8", input: [[base, 1], [ours, 2], [theirs, 3]].map(([h, n]) => `100644 ${h} ${n}\t${name}\n`).join("") });
  if (index.status !== 0) throw new Error(index.stderr);
  try {
    const ed = new Editor(page, server());
    await ed.open(name);
    await ed.command("Merge: Start Resolution");
    const tabs = page.locator(".tab");
    for (const t of ["*OURS*.rs", "*RESULT*.rs", "*THEIRS*.rs"]) await expect(tabs.filter({ hasText: t })).toHaveCount(1);
    await expect(ed.activeTab).toHaveText("*RESULT*.rs×");
    await expect(ed.status).toContainText("1 conflicts to resolve");
    // The three splits share the width evenly (distributeSplitsEvenly).
    const widths = await page.locator(".pane").evaluateAll((ps) => ps.map((p) => p.getBoundingClientRect().width));
    expect(widths).toHaveLength(3);
    expect(Math.max(...widths) - Math.min(...widths)).toBeLessThan(4);
    // RESULT is editable: its keys are Ctrl+ ones. Use Both replaces the
    // conflict with both sides (deleteRange, insertText).
    await ed.press("Control+b");
    await expect(ed.status).toContainText("All 1 conflicts resolved");
    await ed.expectLines(["fn f() {", "    ours();", "    theirs();", "}"]);
    expect(ed.consoleErrors).toEqual([]);
  } finally {
    spawnSync("git", ["update-index", "--force-remove", name], { cwd: server().project });
    spawnSync("rm", ["-f", join(server().project, name)]);
  }
});

test("search_replace finds the project's matches with the server's search, and Replace All expands a regex template and saves the file", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("replace-me.txt");
  await ed.command("Search and Replace in Project");
  await ed.press("Alt+r");
  await ed.type("(\\w+) zebrafish");
  await expect(page.locator(".pane").filter({ hasText: "*Search/Replace*" })).toContainText("(2 matches / 1 files)");
  // Replace All waits for the search to finish.
  await expect(ed.status).toHaveText("Found 2 matches");
  await ed.press("Tab");
  await ed.type("$1 pin");
  await ed.press("Alt+Enter");
  // Its confirmation, then the replace.
  await expect(page.locator("body")).toContainText("Replace 2 match(es) in 1 file(s)?");
  await ed.press("Enter");
  await expect(ed.status).toHaveText("Replaced 2 occurrences in 1 files");
  await expect.poll(() => readFileSync(join(server().project, "replace-me.txt"), "utf8")).toBe("alpha pin one\nbeta pin two\n");
  expect(ed.consoleErrors).toEqual([]);
});

test("goto_with_selection's command sets the mark, then asks for the line", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("ascii.txt");
  // From the palette (not `ed.command`, which waits for the palette to
  // close: this command opens it again).
  const menu = await ed.openMenu("View");
  await ed.menuItem(menu, "Command Palette…").click();
  await ed.type("Go to Line with Selection");
  await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText("Go to Line with Selection");
  await ed.press("Enter");
  // Its two actions, in order: the mark (the status says so), then Go to
  // Line's prompt.
  await expect(ed.prompt.locator("input")).toHaveValue(":");
  await expect(ed.status).toHaveText("Mark set");
  await ed.press("Escape");
  expect(ed.consoleErrors).toEqual([]);
});

test("git_gutter marks the lines changed since HEAD; diff_nav steps through them and unsaved edits", async ({ page }) => {
  const ed = new Editor(page, server());
  // Changed on disk since the commit: line 2 modified, line 5 added.
  writeFileSync(join(server().project, "gutter.txt"), "one\nTWO\nthree\nfour\nfive\n");
  await ed.open("gutter.txt");
  const mark = (line) => page.locator(`.pane.active .surface .gutter .row[data-line="${line}"] .mark`);
  await expect(mark(1)).toHaveText("│");
  await expect(mark(1)).toHaveCSS("color", "rgb(255, 184, 108)");
  await expect(mark(4)).toHaveCSS("color", "rgb(80, 250, 123)");
  await expect(mark(0)).toHaveText(" ");
  // Its marks are on the scrollbar too.
  await expect(page.locator(".pane.active .mark.lane0").first()).toBeAttached();

  await ed.command("Next Change");
  await expect(ed.status).toHaveText("Change 1/2");
  await expect(ed.facts).toContainText("Ln 2,");
  // An unsaved edit on line 3: the editor's own bar, in its own colour.
  await ed.press("ArrowDown", "End");
  await ed.type("!");
  await expect(mark(2)).toHaveText("│");
  await expect(mark(2)).toHaveCSS("color", "rgb(100, 149, 237)");
  // diff_nav counts it among the changes.
  await ed.command("Next Change");
  await expect(ed.status).toHaveText("Change 3/3");
  await expect(ed.facts).toContainText("Ln 5,");
  expect(ed.consoleErrors).toEqual([]);
});

test("git_find_file's prompt lists the tracked files as typed, and opens the one chosen", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("main.rs");
  // From the palette (its command opens a prompt of its own).
  const menu = await ed.openMenu("View");
  await ed.menuItem(menu, "Command Palette…").click();
  await ed.type("Git Find File");
  await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText("Git Find File");
  await ed.press("Enter");
  await expect(ed.prompt.locator(".label")).toHaveText(/^Find file:/);
  await ed.type("ascii");
  await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText("ascii.txt");
  await ed.press("Enter");
  await expect(ed.activeTab).toHaveText(/ascii\.txt×$/);
  expect(ed.consoleErrors).toEqual([]);
});

test("git_blame shows the file in a blame buffer with a header over each block, and q closes it", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("main.rs");
  await ed.command("Git Blame");
  await expect(ed.activeTab).toHaveText(/\*blame:main\.rs\*/);
  await expect(ed.status).toHaveText(/^Git blame: \d+ blocks \| b: blame at parent \| q: close$/);
  // Each block's header is a virtual line above it, naming the commit.
  const header = page.locator(".pane.active .surface .row.virtual").first();
  await expect(header).toContainText(/── [0-9a-f]{7,} \(e2e, .*\) "fixture"/);
  // The mode's key: back to the file.
  await ed.press("q");
  await expect(ed.status).toHaveText("Git blame closed");
  await expect(ed.activeTab).toHaveText(/main\.rs×$/);
  expect(ed.consoleErrors).toEqual([]);
});

test("git_grep's prompt lists git's matches; its toolbar's Case toggle, drawn by the server, narrows them", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("main.rs");
  const menu = await ed.openMenu("View");
  await ed.menuItem(menu, "Command Palette…").click();
  await ed.type("Git Grep");
  await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText("Git Grep");
  await ed.press("Enter");
  await expect(ed.prompt.locator(".label")).toHaveText(/^Git grep:/);
  // The plugin's toolbar under the input: its Case toggle, unchecked.
  const toolbar = ed.prompt.locator(".toolbar");
  const caseBox = toolbar.locator(".wtoggle", { hasText: "Case" }).locator("input");
  await expect(caseBox).not.toBeChecked();
  // Case-insensitive, as configured: both lines.
  await ed.type("Needle");
  const items = ed.prompt.locator(".list .item .t");
  await expect(items).toHaveText(["grep.txt:1", "grep.txt:2"]);
  // A press on the toggle: the server's widget flips it, the plugin hears
  // `toggle` and searches again, matching case.
  await toolbar.getByText("Case").first().click();
  await expect(caseBox).toBeChecked();
  await expect(items).toHaveText(["grep.txt:1"]);
  await ed.press("Enter");
  await expect(ed.activeTab).toHaveText(/grep\.txt×$/);
  await expect(ed.facts).toContainText("Ln 1,");
  expect(ed.consoleErrors).toEqual([]);
});

test("git_log shows the commits beside the selected one's diff, as one tab; a file's own log; q closes it", async ({ page }) => {
  const ed = new Editor(page, server());
  writeFileSync(join(server().project, "log.txt"), "first line of the log file\n");
  git("add", "log.txt");
  git("-c", "commit.gpgsign=false", "commit", "-q", "-m", "second change");
  await ed.open("main.rs");
  await ed.command("Git Log");
  // The group: one tab of the split, over its three panels (the toolbar,
  // the log and the detail), which have none of their own.
  const group = page.locator(".group-host");
  await expect(group.locator(":scope > .tabs .tab.active")).toHaveText("*Git Log*×");
  const panels = group.locator(".pane.panel");
  await expect(panels).toHaveCount(3);
  // The toolbar: the mode's actions, each with the key bound to it.
  const switchPane = panels.nth(0).locator(".wbutton", { hasText: "Switch pane" });
  await expect(switchPane.locator("kbd")).toHaveText("Tab");
  // The log, drawn by the server's List, has the keys; the newest commit
  // is selected and its diff (git show, streamed into a file) beside it.
  const log = panels.nth(1);
  await expect(log).toHaveClass(/active/);
  await expect(log.locator(".widget-panel")).toContainText("second change");
  await expect(log.locator(".widget-panel")).toContainText("fixture");
  const detail = panels.nth(2).locator(".surface .text");
  await expect(detail).toContainText("+first line of the log file");
  // The List's own key selects the next commit: its diff replaces it.
  await ed.press("ArrowDown");
  await expect(ed.status).toHaveText("Commit 2/2");
  await expect(detail).toContainText("fixture");
  await expect(detail).not.toContainText("+first line of the log file");
  // q, the mode's key, closes the group: the split shows its file again.
  await ed.press("q");
  await expect(ed.status).toHaveText("Git log closed");
  await expect(group).toHaveCount(0);
  await expect(ed.activeTab).toHaveText(/main\.rs×$/);

  // The current file's log: only the commit that touched it.
  await ed.command("Git Log: Current File");
  await expect(group.locator(":scope > .tabs .tab.active")).toHaveText("*Git Log: main.rs*×");
  await expect(panels.nth(1).locator(".widget-panel")).toContainText("fixture");
  await expect(panels.nth(1).locator(".widget-panel")).not.toContainText("second change");
  await expect(ed.status).toHaveText(/^Git log: 1 commits/);
  await ed.press("q");
  await expect(group).toHaveCount(0);
  await expect(ed.activeTab).toHaveText(/main\.rs×$/);
  expect(ed.consoleErrors).toEqual([]);
});

test("git_log opens a file as it was at a commit, coloured as the file's language", async ({ page }) => {
  const ed = new Editor(page, server());
  writeFileSync(join(server().project, "hist.rs"), "fn old() {\n    let n = 1;\n}\n");
  git("add", "hist.rs");
  git("-c", "commit.gpgsign=false", "commit", "-q", "-m", "a rust file");
  await ed.open("main.rs");
  await ed.command("Git Log");
  const group = page.locator(".group-host");
  const panels = group.locator(".pane.panel");
  await expect(panels.nth(1).locator(".widget-panel")).toContainText("a rust file");
  const detail = panels.nth(2).locator(".surface .text");
  await expect(detail).toContainText("+fn old() {");
  // Enter on the log goes into the commit's diff; Enter on a line of the
  // file's hunk opens the file as it was at the commit.
  await ed.press("Enter");
  await expect(panels.nth(2)).toHaveClass(/active/);
  await ed.press("Control+End");
  await ed.press("Enter");
  await expect(ed.status).toContainText("hist.rs @");
  // Named `*<hash>:hist.rs*`, which the editor reads as a Rust file: its
  // text coloured by the Rust grammar.
  const view = page.locator(".pane", { has: page.locator(".tab.active", { hasText: /:hist\.rs\*/ }) });
  await expect(view.locator(".surface .text")).toContainText("fn old() {");
  await expect(view.locator('.surface .text .row span[style*="syntax-"]').first()).toBeVisible();
  expect(ed.consoleErrors).toEqual([]);
});

test("compare_files shows two files side by side, diffed by the server; steps through the changes and copies one across", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("main.rs");
  // From the palette (its command opens prompts of its own): the two
  // files, each picked with the page's file picker, by its name typed.
  const menu = await ed.openMenu("View");
  await ed.menuItem(menu, "Command Palette…").click();
  await ed.type("Compare Files...");
  await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText("Compare Files...");
  await ed.press("Enter");
  for (const [label, file] of [[/^Compare \(left file\)/, "compare-left.txt"], [/^Compare with \(right file\)/, "compare-right.txt"]]) {
    await expect(ed.prompt.locator(".label")).toHaveText(label);
    await expect(ed.prompt.locator(".list")).toContainText(file);
    await ed.type(file);
    await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText(file);
    await ed.press("Enter");
  }
  // One tab over two panels, each the file's own buffer.
  const group = page.locator(".group-host");
  await expect(group.locator(":scope > .tabs .tab.active")).toHaveText("compare-left.txt ↔ compare-right.txt×");
  const panels = group.locator(".pane.panel");
  await expect(panels).toHaveCount(2);
  const [left, right] = [panels.nth(0), panels.nth(1)];
  await expect(ed.status).toHaveText("Compare: 2 difference(s)");
  await expect(right.locator(".surface .text")).toContainText("epsilon");
  // The changed line marked on both sides, the added one on the right, and
  // a filler row on the left where the right has a line it lacks.
  const mark = (panel, line) => panel.locator(`.gutter .row[data-line="${line}"] .mark`);
  await expect(mark(left, 1)).toHaveText("~");
  await expect(mark(right, 1)).toHaveText("~");
  await expect(mark(right, 4)).toHaveText("+");
  await expect(left.locator(".surface .text .row.virtual")).toHaveCount(1);
  // The left panel has the keys, the cursor at the first change: its
  // keymap keys step on, and around.
  await expect(left).toHaveClass(/active/);
  await ed.press("Alt+F5");
  await expect(ed.status).toHaveText("Difference 2/2");
  await ed.press("Alt+F5");
  await expect(ed.status).toHaveText("Difference 1/2 [wrapped]");
  // The left side's line copied over the right's: one edit, conditional on
  // the version the server diffed; the right file is then unsaved.
  await ed.command("Compare: Copy Change to Other Side");
  await expect(ed.status).toHaveText("Compare: 1 difference(s)");
  await expect(right.locator(".surface .text")).toContainText("beta");
  await expect(right.locator(".surface .text")).not.toContainText("BETA");
  await expect(group.locator(":scope > .tabs .tab.active")).toHaveText("compare-left.txt ↔ compare-right.txt*×");
  await expect(mark(right, 1)).not.toHaveText("~");
  // Closed, the split shows its file again.
  await ed.command("Compare: Close");
  await expect(group).toHaveCount(0);
  await expect(ed.activeTab).toHaveText(/main\.rs×$/);
  expect(ed.consoleErrors).toEqual([]);
});

test("compare_files scrolls its two sides row for row through the filler rows beside an insertion, either pane's top inside them", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("main.rs");
  const menu = await ed.openMenu("View");
  await ed.menuItem(menu, "Command Palette…").click();
  await ed.type("Compare Files...");
  await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText("Compare Files...");
  await ed.press("Enter");
  // (Typed, the best match comes first.)
  for (const [label, file] of [[/^Compare \(left file\)/, "insert-left.txt"], [/^Compare with \(right file\)/, "insert-right.txt"]]) {
    await expect(ed.prompt.locator(".label")).toHaveText(label);
    await expect(ed.prompt.locator(".list")).toContainText("../");
    await ed.type(file);
    await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText(file);
    await ed.press("Enter");
  }
  const group = page.locator(".group-host");
  const panels = group.locator(".pane.panel");
  await expect(panels).toHaveCount(2);
  const [left, right] = [panels.nth(0), panels.nth(1)];
  await expect(ed.status).toHaveText("Compare: 1 difference(s)");
  await expect(left.locator(".surface .text .row.virtual")).toHaveCount(5);
  await expect(left).toHaveClass(/active/);
  // The rows a pane draws, top first: a text row's text, null for a
  // virtual one (a filler).
  const drawn = (panel) => panel.locator(".surface .text .row").evaluateAll((els) => els.map((e) => (e.classList.contains("virtual") ? null : (e.textContent ?? "").replace(/\u200b/g, "").trim())));
  // Whether the two sides are level: every right row beside the left's,
  // an inserted line beside a filler, else the same line ("" when level,
  // else the first row out of step).
  const level = async () => {
    const [a, b] = [await drawn(left), await drawn(right)];
    const n = Math.min(a.length, b.length);
    if (n === 0) return "nothing drawn";
    for (let k = 0; k < n; k++) {
      const want = b[k] !== null && b[k].startsWith("new ") ? null : b[k];
      if (a[k] !== want) return `row ${k}: left ${a[k]} beside right ${b[k]}`;
    }
    return "";
  };
  // Each side's row `r` (filler rows counted): the left's fillers and the
  // right's inserted lines are rows 10 to 14.
  const leftRow = (r) => (r < 10 ? `row ${r + 1}` : r < 15 ? null : `row ${r - 4}`);
  const rightRow = (r) => (r < 10 ? `row ${r + 1}` : r < 15 ? `new ${r - 9}` : `row ${r - 4}`);
  const tops = async () => [(await drawn(left))[0], (await drawn(right))[0]];
  // From the top, the left scrolled a row at a time (its keys): the right
  // follows row for row, the left's top inside its fillers beside the
  // inserted lines.
  await ed.press("Control+Home");
  await expect.poll(tops).toEqual([leftRow(0), rightRow(0)]);
  for (let r = 1; r <= 16; r++) {
    await ed.press("Control+ArrowDown");
    await expect.poll(tops, { message: `the left scrolled to row ${r}` }).toEqual([leftRow(r), rightRow(r)]);
    await expect.poll(level, { message: `the left scrolled to row ${r}` }).toBe("");
  }
  // The right focused and scrolled back a row at a time: the left follows,
  // its top inside the fillers again on the way.
  await right.locator(".surface .text .row", { hasText: "row 20" }).click();
  await expect(right).toHaveClass(/active/);
  await expect.poll(tops).toEqual([leftRow(16), rightRow(16)]);
  for (let r = 15; r >= 11; r--) {
    await ed.press("Control+ArrowUp");
    await expect.poll(tops, { message: `the right scrolled to row ${r}` }).toEqual([leftRow(r), rightRow(r)]);
    await expect.poll(level, { message: `the right scrolled to row ${r}` }).toBe("");
  }
  // The left's top a filler: a click on a line below the fillers puts the
  // caret on that line, drawn on its row, and moves neither pane.
  const row12 = left.locator(".surface .text .row", { hasText: "row 12" });
  await row12.click();
  await expect(left).toHaveClass(/active/);
  await expect(ed.facts).toContainText("Ln 12,");
  await expect.poll(async () => {
    const [caret, row] = [await left.locator(".surface .caret").boundingBox(), await row12.boundingBox()];
    return caret !== null && row !== null && Math.abs(caret.y - row.y) < 2;
  }).toBe(true);
  await expect.poll(tops).toEqual([leftRow(11), rightRow(11)]);
  // The left leads back up from inside its fillers: the right follows.
  for (let r = 10; r >= 0; r--) {
    await ed.press("Control+ArrowUp");
    await expect.poll(tops, { message: `the left scrolled to row ${r}` }).toEqual([leftRow(r), rightRow(r)]);
    await expect.poll(level, { message: `the left scrolled to row ${r}` }).toBe("");
  }
  await ed.command("Compare: Close");
  await expect(group).toHaveCount(0);
  expect(ed.consoleErrors).toEqual([]);
});

test("pickFile browses folder by folder in the page's picker: into a folder, up again, a typed folder, a file chosen", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("main.rs");
  const menu = await ed.openMenu("View");
  await ed.menuItem(menu, "Command Palette…").click();
  await ed.type("Compare Files...");
  await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText("Compare Files...");
  await ed.press("Enter");
  // The active file's folder, its folders first, in the prompt's rows; the
  // folder shown in its hint.
  await expect(ed.prompt.locator(".label")).toHaveText(/^Compare \(left file\)/);
  const rows = ed.prompt.locator(".list .item .t");
  await expect(rows.first()).toHaveText("../");
  await expect(ed.prompt.locator(".list")).toContainText("compare-left.txt");
  // A folder's row clicked: its files, the prompt still open.
  await ed.prompt.locator(".list .item", { hasText: "pick-dir/" }).click();
  await expect(ed.prompt.locator(".list")).toContainText("chosen.txt");
  await expect(ed.prompt.locator(".list")).not.toContainText("compare-left.txt");
  await expect(ed.prompt.locator(".hint")).toHaveText("pick-dir");
  // Backspace with no text: the folder above again.
  await ed.press("Backspace");
  await expect(ed.prompt.locator(".list")).toContainText("compare-left.txt");
  // A folder typed, ending in "/": that folder; its file filtered to by
  // name, and chosen.
  await ed.type("pick-dir/");
  await expect(ed.prompt.locator(".list")).toContainText("chosen.txt");
  await expect(ed.prompt.locator("input")).toHaveValue("");
  await ed.type("chos");
  await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText("chosen.txt");
  await ed.press("Enter");
  // The second pick starts from the active file's folder again (a file no
  // other test leaves unsaved).
  await expect(ed.prompt.locator(".label")).toHaveText(/^Compare with \(right file\)/);
  await expect(ed.prompt.locator(".list")).toContainText("compare-left.txt");
  await ed.type("compare-left.txt");
  await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText("compare-left.txt");
  await ed.press("Enter");
  const group = page.locator(".group-host");
  await expect(group.locator(":scope > .tabs .tab.active")).toHaveText("chosen.txt ↔ compare-left.txt×");
  await ed.command("Compare: Close");
  await expect(group).toHaveCount(0);
  expect(ed.consoleErrors).toEqual([]);
});

// code-tour is off in the browser for now (not in RUNS, editor_plugins.js);
// this test comes back with it.
test.skip("code-tour opens a tour in the dock: its steps, the step's prose as markdown, its file at its lines; steps on and closes", async ({ page }) => {
  // Wide enough for the steps rail beside the prose (the plugin shows it
  // from 110 columns).
  await page.setViewportSize({ width: 1600, height: 900 });
  const ed = new Editor(page, server());
  await ed.open("main.rs");
  // From the palette (its command opens a prompt of its own): the tour
  // file, a dotfile (the plugin shows hidden files), picked with the
  // page's file picker.
  const menu = await ed.openMenu("View");
  await ed.menuItem(menu, "Command Palette…").click();
  await ed.type("Tour: Load Definition...");
  await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText("Tour: Load Definition...");
  await ed.press("Enter");
  await expect(ed.prompt.locator(".label")).toHaveText(/^Enter tour file path:/);
  await expect(ed.prompt.locator(".list")).toContainText(".fresh-tour.json");
  await ed.type(".fresh-tour.json");
  await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText(".fresh-tour.json");
  await ed.press("Enter");
  // The dock: the server's panel, with the steps rail and the first
  // step's prose, its markdown rendered (the heading without its #, the
  // bold without its stars).
  const dock = page.locator(".pane", { has: page.locator(".surface.panel") });
  await expect(dock).toHaveCount(1);
  const panel = dock.locator(".widget-panel");
  await expect(panel).toContainText("Steps");
  await expect(panel).toContainText("The entry point");
  await expect(panel).toContainText("Some ASCII");
  await expect(panel).toContainText("1/2 · The entry point");
  await expect(panel).toContainText("Where it starts");
  await expect(panel).not.toContainText("# Where it starts");
  await expect(panel).toContainText("binds x and prints it");
  // The step's file in the pane the tour was started from, its lines
  // marked; the dock keeps the keys.
  const code = page.locator(".pane", { has: page.locator(".tab.active", { hasText: /^main\.rs×$/ }) });
  await expect(code).toHaveCount(1);
  const marked = code.locator('.surface .text .row[style*="tour-step-bg"]');
  await expect(marked).toHaveCount(2);
  await expect(marked.first()).toHaveText("    let x = 1;");
  // Its first line pointed at in the gutter (the plugin's line indicator,
  // as the terminal editor draws it).
  const mark = (pane, line) => pane.locator(`.surface .gutter .row[data-line="${line}"] .mark`);
  await expect(mark(code, 1)).toHaveText("▶");
  await expect(mark(code, 1)).toHaveCSS("color", "rgb(97, 175, 239)");
  await expect(mark(code, 2)).toHaveText(" ");
  await expect(dock).toHaveClass(/active/);
  // The next step: its prose, and its file in the same pane at its line.
  await ed.command("Tour: Next Step");
  await expect(panel).toContainText("2/2 · Some ASCII");
  await expect(panel).toContainText("Plain words");
  const ascii = page.locator(".pane", { has: page.locator(".tab.active", { hasText: /^ascii\.txt×$/ }) });
  await expect(ascii.locator('.surface .text .row[style*="tour-step-bg"]')).toHaveText(["foo bar foo baz foo"]);
  await expect(mark(ascii, 1)).toHaveText("▶");
  // The editor's keymap binds the plugin's actions (Ctrl+Alt+P: tour_prev,
  // Ctrl+Alt+N: tour_next), as the terminal editor binds them: from the
  // editor split, their keys step through the tour.
  await ascii.locator(".surface .text").click();
  await ed.press("Control+Alt+p");
  await expect(panel).toContainText("1/2 · The entry point");
  await ed.press("Control+Alt+n");
  await expect(panel).toContainText("2/2 · Some ASCII");
  // Closed: the dock goes with it.
  await ed.command("Tour: Exit");
  await expect(ed.status).toHaveText("Tour ended: Fixture tour");
  await expect(dock).toHaveCount(0);
  // Its marks go with it.
  await expect(mark(ascii, 1)).toHaveText(" ");
  expect(ed.consoleErrors).toEqual([]);
});

test("markdown_toc lists a Markdown file's headings in a sidebar section; toggled by its command; a click jumps to a heading, and the keys browse and jump", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("toc.md");
  const contents = page.locator("#sidebar .panel-section", { has: page.locator(".panel-head .t", { hasText: /^Contents$/ }) });
  const rows = contents.locator(".section-surface .wtree-row");
  // Opened with the file (its `auto_open`), the keyboard left in the editor.
  await expect(rows.filter({ hasText: "Title" })).toHaveCount(1);
  await expect(rows.filter({ hasText: "Second" })).toHaveCount(1);
  await expect(rows.filter({ hasText: "Third" })).toHaveCount(1);
  await expect(page.locator("#input")).toBeFocused();
  // Its command closes it, and opens it again.
  await ed.command("Markdown: Contents");
  await expect(contents).toHaveCount(0);
  await expect(ed.status).toHaveText("Markdown Contents: OFF");
  await ed.command("Markdown: Contents");
  await expect(rows.filter({ hasText: "Third" })).toHaveCount(1);
  // A click on a heading: the cursor goes to it, and the section keeps
  // the keyboard.
  await rows.filter({ hasText: "Third" }).click();
  await expect(ed.facts).toContainText("Ln 9,");
  await expect(contents).toHaveClass(/focused/);
  await expect(contents.locator(":focus")).toHaveCount(1);
  // Up browses the outline without moving the cursor; Enter jumps, and
  // the keyboard goes back to the editor.
  await ed.press("ArrowUp");
  await expect(ed.facts).toContainText("Ln 9,");
  await ed.press("Enter");
  await expect(ed.facts).toContainText("Ln 5,");
  await expect(page.locator("#input")).toBeFocused();
  await expect(contents).not.toHaveClass(/focused/);
  expect(ed.consoleErrors).toEqual([]);
});

test("markdown_compose draws a Markdown file as a document: a sized heading, emphasis without its markers, a table; toggled back, the source", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("composed.md");
  // The cursor off the heading, the emphasis and the table (a cursor's
  // line shows its markup).
  await ed.press("Control+End");
  await ed.command("Markdown: Rendered View");
  // The plugin's document lines drawn as a web document (doc.js).
  const doc = page.locator(".pane.active .surface.document .doc > .doc-content > .doc-body");
  await expect(doc.locator("h1")).toHaveText(/Title$/);
  const para = doc.locator("p", { hasText: "Some text." });
  await expect(para).toHaveCount(1);
  const size = (loc) => loc.evaluate((el) => parseFloat(getComputedStyle(el).fontSize));
  expect(await size(doc.locator("h1"))).toBeGreaterThan(await size(para));
  await expect(doc).not.toContainText("#");
  await expect(doc).not.toContainText("*");
  // The table: its header and body rows as cells, its pipes and its
  // delimiter row hidden, its columns aligned as the delimiter row says.
  const table = doc.locator("table.doc-table");
  await expect(table.locator("tr")).toHaveCount(2);
  await expect(table.locator("th")).toHaveCount(2);
  await expect(table.locator("th").nth(0)).toHaveText(/Name$/);
  await expect(table.locator("th").nth(1)).toHaveText("Qty");
  await expect(table.locator("td")).toHaveText(["apple", "3"]);
  await expect(table.locator("td").nth(1)).toHaveAttribute("style", /text-align:right/);
  await expect(table).not.toContainText("|");
  await expect(doc).toContainText("The end.");
  await expect(page.locator(".pane.active .doc-carets .caret")).toHaveCount(1);
  await ed.command("Markdown: Rendered View");
  await ed.expectLines(["# Title", "", "Some *text*.", "", "| Name | Qty |", "| :--- | ---: |", "| apple | 3 |", "", "The end."]);
  expect(ed.consoleErrors).toEqual([]);
});

test("markdown_compose's Export dialog opens in the page: its font size a number field the steppers and keys change, Esc closing it", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("composed.md");
  await ed.command("Export…");
  const box = page.locator(".float-layer .float-box");
  await expect(box).toHaveCount(1);
  // Its buttons in view, under the form and the preview, however many
  // of the editor's rows the plugin gave them.
  const run = box.locator("button.wbutton", { hasText: "Export" });
  await expect(run).toBeInViewport({ ratio: 1 });
  const boxBottom = await box.evaluate((el) => el.getBoundingClientRect().bottom);
  expect(await run.evaluate((el) => el.getBoundingClientRect().bottom)).toBeLessThanOrEqual(boxBottom);
  const size = box.locator(".wnumber");
  await expect(size).toHaveCount(1);
  const field = size.locator("input.wfield");
  const before = Number(await field.inputValue());
  await size.locator("button[aria-label=Increase]").click();
  await expect(field).toHaveValue(String(before + 1));
  await expect(size).toHaveClass(/focused/);
  await page.keyboard.press("ArrowDown");
  await page.keyboard.press("ArrowDown");
  await expect(field).toHaveValue(String(before - 1));
  // Typed in place: the value replaced, committed by Enter.
  await page.keyboard.press("Enter");
  await expect(size).toHaveClass(/editing/);
  await page.keyboard.type("14");
  await page.keyboard.press("Enter");
  await expect(field).toHaveValue("14");
  await expect(size).not.toHaveClass(/editing/);
  await page.keyboard.press("Escape");
  await expect(box).toHaveCount(0);
  expect(ed.consoleErrors).toEqual([]);
});

test("markdown_compose lays out a document longer than one offer: its lines go to the plugin a screenful at a time, and all of them are drawn", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("long.md");
  await ed.command("Markdown: Rendered View");
  const doc = page.locator(".pane.active .surface.document .doc > .doc-content > .doc-body");
  await expect(doc).toContainText("Paragraph 1 of the long document.");
  // The end, reached once every line was offered and laid out.
  await ed.press("Control+End");
  await expect(doc).toContainText("Paragraph 2500 of the long document.");
  await ed.press("Control+Home");
  await expect(doc).toContainText("Paragraph 1 of the long document.");
  expect(ed.consoleErrors).toEqual([]);
});

test("markdown_compose's document: setext headings, list items where the source puts them; Home and End go along the drawn line", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("structure.md");
  await ed.press("Control+End");
  await ed.command("Markdown: Rendered View");
  const doc = page.locator(".pane.active .surface.document .doc > .doc-content > .doc-body");
  // An underlined paragraph is a heading of the underline's level, the
  // underline hidden.
  await expect(doc.locator("h1")).toHaveText(/Title$/);
  await expect(doc.locator("h2")).toHaveText(/Sub$/);
  await expect(doc).not.toContainText("=");
  await expect(doc).not.toContainText("---");
  // Each item at its text's column in the source: a nested one under its
  // parent's text.
  const items = doc.locator(".doc-li");
  await expect(items).toHaveCount(4);
  const indents = await items.evaluateAll((els) => els.map((el) => parseFloat(getComputedStyle(el).paddingLeft)));
  expect(indents[1]).toBeGreaterThan(indents[0]);
  expect(indents[2]).toBeGreaterThan(indents[1]);
  expect(indents[3]).toBe(indents[0]);
  // The long paragraph wraps: End from its start stops at the end of its
  // first drawn line, Home goes back to its start; neither leaves the line.
  const para = doc.locator("p", { hasText: "wrapping words" });
  const box = await para.boundingBox();
  expect(box.height).toBeGreaterThan(60);
  const caret = page.locator(".pane.active .doc-carets .caret");
  const at = async () => caret.evaluate((el) => ({ x: parseFloat(el.style.left), y: parseFloat(el.style.top) }));
  // The caret is at the document's end (Ctrl+End) until the click lands.
  const before = await at();
  await page.mouse.click(box.x + 2, box.y + 8);
  await expect.poll(async () => (await at()).y).not.toBe(before.y);
  const start = await at();
  await ed.press("End");
  await expect.poll(async () => (await at()).x).toBeGreaterThan(start.x + 100);
  expect((await at()).y).toBe(start.y);
  await ed.press("Home");
  await expect.poll(async () => (await at()).x).toBe(start.x);
  expect((await at()).y).toBe(start.y);
  expect(ed.consoleErrors).toEqual([]);
});

test("markdown_compose's dual mode shows the source beside its document in the file's own tab: an edit shows in both, each follows the other's scrolling, and toggled off the tab shows the file", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("dual.md");
  await ed.command("Markdown: Source and Rendered Side by Side");
  await expect(ed.status).toHaveText("Markdown: Source and Rendered Side by Side");
  // The file's own tab (its only one; the group has none of its own)
  // shows the two panels: the source on the left (it has the keys), the
  // document on the right.
  const group = page.locator(".group-host");
  await expect(page.locator(".tab", { hasText: /dual\.md×$/ })).toHaveCount(1);
  await expect(page.locator(".tab", { hasText: "(Side by Side)" })).toHaveCount(0);
  await expect(group.locator(":scope > .tabs .tab.active")).toHaveText(/dual\.md×$/);
  const panels = group.locator(".pane.panel");
  await expect(panels).toHaveCount(2);
  const [source, preview] = [panels.nth(0), panels.nth(1)];
  await expect(source).toHaveClass(/active/);
  const rows = source.locator(".surface .text .row");
  await expect(rows.first()).toHaveText("## Section 1");
  const doc = preview.locator(".surface.document .doc > .doc-content > .doc-body");
  // (The document's own cursor is on its first line, whose markup shows
  // there, as the terminal editor's compose panel shows it; the other
  // headings' is hidden.)
  await expect(doc.locator("h2").first()).toHaveText(/Section 1$/);
  await expect(doc.locator("h2", { hasText: /Section 2$/ })).toHaveText(/^▾?Section 2$/);
  // Typed in the source: the document draws it.
  await ed.press("Control+Home");
  await ed.type("Intro words.\n\n");
  await expect(rows.first()).toHaveText("Intro words.");
  await expect(doc.locator("p").first()).toHaveText(/Intro words\.$/);
  // The source scrolled to its end: the document follows.
  await ed.press("Control+End");
  await expect(doc.locator("h2", { hasText: /Section 1$/ })).toHaveCount(0);
  // The document (given the keys) scrolled to its end: its last section
  // shown, its scrollbar's thumb at the scrollbar's end.
  await doc.locator("h2").first().click();
  await expect(preview).toHaveClass(/active/);
  await ed.press("Control+End");
  await expect(doc.locator("h2", { hasText: /Section 60$/ })).toBeVisible();
  const thumbEnd = () => preview.locator(".scrollbar").evaluate((sb) => {
    const t = sb.querySelector(".thumb");
    return Math.abs(sb.getBoundingClientRect().bottom - t.getBoundingClientRect().bottom);
  });
  await expect.poll(thumbEnd).toBeLessThan(3);
  // And to its start: the source follows.
  await ed.press("Control+Home");
  await expect(doc.locator("p").first()).toHaveText(/Intro words\.$/);
  await expect(rows.first()).toHaveText("Intro words.");
  // Toggled off: the tab shows the file alone, as source.
  await ed.command("Markdown: Source and Rendered Side by Side");
  await expect(group).toHaveCount(0);
  await expect(ed.activeTab).toHaveText(/dual\.md×$/);
  await expect(ed.rows.first()).toHaveText("Intro words.");
  expect(ed.consoleErrors).toEqual([]);
});

test("markdown_compose's dual mode lines the wrapped source and its document up by visual rows: what the middle of one shows, the middle of the other does, whichever is scrolled", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("rows.md");
  await ed.command("Markdown: Source and Rendered Side by Side");
  await expect(ed.status).toHaveText("Markdown: Source and Rendered Side by Side");
  const panels = page.locator(".group-host .pane.panel");
  await expect(panels).toHaveCount(2);
  const [source, preview] = [panels.nth(0), panels.nth(1)];
  await expect(source).toHaveClass(/active/);
  // The source wraps: its paragraphs take rows of their own.
  await ed.command("View: Toggle Line Wrap (Current Buffer)");
  const doc = preview.locator(".surface.document .doc > .doc-content > .doc-body");
  await expect(doc.locator("h2").first()).toHaveText(/Part 1$/);
  // The part shown at the middle of a pane: its paragraph's words, or its
  // heading, name it.
  const middlePart = (pane) => pane.evaluate((el) => {
    const surface = el.querySelector(".surface");
    const r = surface.getBoundingClientRect();
    for (let dy = 0; dy < r.height / 2; dy += 4) {
      for (const y of [r.top + r.height / 2 + dy, r.top + r.height / 2 - dy]) {
        const hit = document.elementFromPoint(r.left + r.width / 2, y);
        // (One block or row: not a container of many.)
        const text = hit?.textContent ?? "";
        const m = /(?:p(\d+)w\d+|Part (\d+))/.exec(text);
        if (m !== null && text.length < 400 && surface.contains(hit)) return Number(m[1] ?? m[2]);
      }
    }
    return -1;
  });
  // The wheel turned `times` over a pane (each turn three rows, as in the
  // terminal).
  const wheel = async (pane, times) => {
    await pane.locator(".surface").hover();
    for (let i = 0; i < times; i++) await page.mouse.wheel(0, 100);
  };
  const together = async () => {
    const [a, b] = [await middlePart(source), await middlePart(preview)];
    return a === b ? a : -1;
  };
  // The source scrolled past half a window (where the rows lined up move
  // from its top to its middle): the document follows, the same part at
  // the middle of both.
  await wheel(source, 12);
  await expect.poll(together).toBeGreaterThan(3);
  const first = await together();
  // The document scrolled in turn: the source follows it, further on.
  await wheel(preview, 12);
  await expect.poll(together).toBeGreaterThan(first);
  expect(ed.consoleErrors).toEqual([]);
});

test("a plugin's prompt with its input synced to the suggestions (markdown_compose's width) fills the input as the arrows move", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("composed.md");
  // From the palette (not `ed.command`, which waits for the palette to
  // close: this command opens a prompt of its own).
  const menu = await ed.openMenu("View");
  await ed.menuItem(menu, "Command Palette…").click();
  await ed.type("Markdown: Set Compose Width");
  await expect(ed.prompt.locator(".list .item.sel .t")).toHaveText("Markdown: Set Compose Width");
  await ed.press("Enter");
  const input = ed.prompt.locator("input");
  // The input starts at the width in effect (the default page width); as in
  // the terminal editor, only moving the selection writes a suggestion in.
  await expect(input).toHaveValue("80");
  await expect(ed.prompt.locator(".list .item")).toHaveCount(2);
  await ed.press("ArrowDown");
  await expect(input).toHaveValue("120");
  await ed.press("ArrowUp");
  await expect(input).toHaveValue("None");
  await ed.press("Escape");
  await expect(ed.prompt).toBeHidden();
  expect(ed.consoleErrors).toEqual([]);
});

test("audit_mode's Review Diff shows a changed file's hunk, numbered by the server from its hunk header", async ({ page }) => {
  const ed = new Editor(page, server());
  // Changed on disk since the commit: line 11.
  writeFileSync(join(server().project, "a-review.txt"), Array.from({ length: 12 }, (_x, i) => (i === 10 ? "LINE 11\n" : `line ${i + 1}\n`)).join(""));
  await ed.open("main.rs");
  await ed.command("Review Diff");
  const group = page.locator(".group-host");
  await expect(group).toHaveCount(1);
  await expect(ed.status).toHaveText(/^Review Diff/);
  // The diff stream: the panel of the most text rows (the others are the
  // sticky header's one and widget panels). Every changed file is in it,
  // in the review's order, so the file's changed line is scrolled to.
  const panels = group.locator(".pane.panel");
  const rowCounts = () => panels.evaluateAll((els) => els.map((el) => el.querySelectorAll(".surface .text .row").length));
  await expect.poll(async () => Math.max(0, ...(await rowCounts()))).toBeGreaterThan(3);
  const counts = await rowCounts();
  const diff = panels.nth(counts.indexOf(Math.max(...counts)));
  const added = diff.locator(".surface .text .row", { hasText: /LINE 11\s*$/ });
  await scrolledTo(page, diff, added);
  // Its gutter numbers each row by the old and new files' lines: the
  // removed line by the old file's only, the added one by the new file's.
  const numbers = () => diff.evaluate((el) => {
    const nums = [...el.querySelectorAll(".surface .gutter .row")].map((r) => (r.firstChild !== null && r.firstChild.nodeType === 3 ? r.firstChild.textContent ?? "" : ""));
    const texts = [...el.querySelectorAll(".surface .text .row")].map((r) => (r.textContent ?? "").replace(/\u200b/g, "").replace(/\u00a0/g, " ").trimEnd());
    const at = (re) => nums[texts.findIndex((t) => re.test(t))] ?? null;
    return { removed: at(/line 11$/), added: at(/LINE 11$/), context: at(/line 10$/) };
  });
  await expect.poll(async () => (await numbers()).removed?.trimEnd()).toBe("11");
  const n = await numbers();
  expect(n.added).toMatch(/^ +11 *$/);
  expect(n.context).toMatch(/^10 +10 *$/);
  expect(ed.consoleErrors).toEqual([]);
});

test("live_diff marks a buffer's changes against HEAD as they are typed: the old line shown above the changed one", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("live.txt");
  await ed.command("Live Diff: Toggle (Buffer)");
  await expect(ed.status).toHaveText("Live Diff: enabled for this buffer");
  const old = page.locator(".pane.active .surface .text .row.virtual", { hasText: "beta" });
  await expect(old).toHaveCount(0);
  // An unsaved edit of line 2: the committed text above it.
  await ed.press("ArrowDown", "End");
  await ed.type("!");
  await expect(old).toHaveCount(1);
  await expect(old).not.toContainText("!");
  await expect(ed.rows.filter({ hasText: "beta!" })).toHaveCount(1);
  // Undone, the buffer matches HEAD again: nothing is marked.
  await ed.press("Control+z");
  await expect(old).toHaveCount(0);
  expect(ed.consoleErrors).toEqual([]);
});

// Compare with Last Commit (View > Git) on file `name`: its composite in
// the active split.
async function compareWithLastCommit(page, ed, name) {
  await ed.open(name);
  const menu = await ed.openMenu("View");
  await ed.menuItem(menu, "Git").click();
  await ed.menuItem(page.locator(".ctxmenu").last(), "Compare with Last Commit").click();
  const rows = page.locator(".pane.active .composite-view .crow");
  await expect(rows.first()).toContainText("OLD (HEAD)");
  await expect(rows.first()).toContainText("NEW (Working)");
  return rows;
}

// Scroll pane `pane` down with the wheel until `row` is on screen.
async function scrolledTo(page, pane, row) {
  await expect.poll(async () => {
    if ((await row.count()) > 0) return true;
    await pane.locator(".surface").hover();
    await page.mouse.wheel(0, 120);
    return false;
  }, { timeout: 20000 }).toBe(true);
}

test("Compare with Last Commit shows the file beside its committed version, aligned by the server; n goes to the hunk and q closes it", async ({ page }) => {
  const ed = new Editor(page, server());
  writeFileSync(join(server().project, "cmp.txt"), Array.from({ length: 10 }, (_x, i) => (i === 7 ? "C8\n" : `c${i + 1}\n`)).join(""));
  const rows = await compareWithLastCommit(page, ed, "cmp.txt");
  await expect(ed.status).toHaveText("Side-by-side diff: +1 -1 ~1 | 'q' to return");
  // The composite: a header of the two panes' labels, then the rows.
  const view = page.locator(".pane.active .composite-view");
  await expect(view).toContainText("c8");
  await expect(view).toContainText("C8");
  // n puts the cursor on the hunk's header (a blank row), the hunk after
  // it: its three lines of context, then the change (the old line, then
  // the new), wherever the composite frames it.
  const cursorRow = rows.filter({ has: page.locator('span[style*="background:var(--fg)"]') });
  await expect(cursorRow).toHaveCount(1);
  await ed.press("n");
  await expect(cursorRow).toHaveCount(1);
  await expect(cursorRow).toHaveText(/^[ │]*$/);
  const hunk = cursorRow.locator("xpath=following-sibling::div[position() <= 5]");
  await expect(hunk.filter({ hasText: /\bc8\b/ })).toHaveCount(1);
  await expect(hunk.filter({ hasText: /\bC8\b/ })).toHaveCount(1);
  // q, the keymap's close in a composite: the file's tab again.
  await ed.press("q");
  await expect(page.locator(".pane.active .surface.composite")).toHaveCount(0);
  await expect(ed.activeTab).toHaveText(/cmp\.txt×$/);
  expect(ed.consoleErrors).toEqual([]);
});

test("a composite's lines are laid out by the editor: a tab to its stop, a wide character two cells", async ({ page }) => {
  const ed = new Editor(page, server());
  writeFileSync(join(server().project, "cmp-wide.txt"), "t\tb中\nX\n");
  await compareWithLastCommit(page, ed, "cmp-wide.txt");
  const view = page.locator(".pane.active .composite-view");
  await expect(view).toContainText("X");
  // The tab after `t` runs to column 4 in both panes (whitespace as drawn,
  // not as a locator normalises it).
  const text = () => view.evaluate((el) => el.textContent ?? "");
  await expect.poll(async () => (await text()).split("t   b中").length - 1).toBe(2);
  // The wide character is drawn in a box two cells wide.
  const wide = view.locator(".cl.w2", { hasText: "中" });
  await expect(wide).toHaveCount(2);
  const cw = await view.evaluate((el) => Number.parseFloat(getComputedStyle(el).getPropertyValue("--cw")));
  const box = await wide.first().boundingBox();
  expect(box?.width ?? 0).toBeCloseTo(2 * cw, 0);
  expect(ed.consoleErrors).toEqual([]);
});

test("a composite shown in two splits has a view in each: Tab moves one split's focus to the other pane, not the other split's", async ({ page }) => {
  const ed = new Editor(page, server());
  writeFileSync(join(server().project, "cmp-split.txt"), "s1\nS2\ns3\n");
  await compareWithLastCommit(page, ed, "cmp-split.txt");
  await ed.command("View: Split Right");
  const shown = page.locator(".surface.composite .composite-view");
  await expect(shown).toHaveCount(2);
  // Each split's header marks its focused pane's label as the active tab.
  const focused = () => shown.evaluateAll((els) => els.map((el) => {
    const label = el.querySelector('.crow span[style*="var(--tab-active-bg)"]');
    return (label?.textContent ?? "").trim().split(/\s+/)[0];
  }));
  await expect.poll(focused).toEqual(["OLD", "OLD"]);
  await ed.press("Tab");
  await expect.poll(async () => (await focused()).sort()).toEqual(["NEW", "OLD"]);
  expect(ed.consoleErrors).toEqual([]);
});
