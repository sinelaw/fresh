// Editing as a user sees it: typing, undo and redo, saving, selecting
// words and their occurrences, and text that is more than ASCII. Each test
// edits a file of its own (the server keeps unsaved edits between pages).
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const OCCURRENCES = "hello world\nfoo bar foo baz foo\n";
// UTF-8 for longer than the 8 KB a file's encoding is told from, so a
// stray byte after it stays in a UTF-8 file, as the editor loads it.
const STRAY_HEAD = Buffer.from("valid line\n".repeat(900));
const server = useServer({
  "type.txt": "hello world\n",
  "word.txt": OCCURRENCES,
  "next.txt": OCCURRENCES,
  "next-sel.txt": OCCURRENCES,
  "all.txt": OCCURRENCES,
  "transpose.txt": "a👍🏽\nx👨‍👩‍👧\n",
  "caret.txt": "👨‍👩‍👧x中y\na👍🏽b\n",
  // No final newline: word motion stays on the line at its end.
  "words-right.txt": "foo 👨‍👩‍👧 中文 bar",
  "words-left.txt": "foo 👨‍👩‍👧 中文 bar",
  "trim.txt": "keep  \nclean\ntabs\t\t\nnone\n   \n",
  "view.txt": "top\n  a\n  b\nnext\nlast line\n",
  "over.txt": "first line\nsecond line\n",
  "stray.txt": Buffer.concat([STRAY_HEAD, Buffer.from([0x61, 0x62, 0xff, 0x63, 0x64, 0x0a])]),
});

test("typing, undo, redo and save", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("type.txt");
  await ed.type("Hi ");
  await ed.expectLines(["Hi hello world"]);
  await expect(ed.activeTab).toHaveText("● type.txt×");

  // One undo step a keystroke, as the editor's event log keeps them.
  await ed.press("Control+z");
  await ed.expectLines(["Hihello world"]);
  await ed.press("Control+z", "Control+z");
  await ed.expectLines(["hello world"]);
  await ed.press("Control+y", "Control+y", "Control+y");
  await ed.expectLines(["Hi hello world"]);
  expect(server().read("type.txt")).toBe("hello world\n");

  await ed.press("Control+s");
  await expect(ed.status).toHaveText("Saved type.txt");
  await expect(ed.activeTab).toHaveText("type.txt×");
  await expect.poll(() => server().read("type.txt")).toBe("Hi hello world\n");
});

test("a line typed over is one undo step: one Ctrl+Z puts the line back, and only it", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("over.txt");
  // Typed at the line's end, then the line selected back from there (the
  // caret where the typing left it): the typing over it is a step of its
  // own, not part of the "!" before it.
  await ed.press("End");
  await ed.type("!");
  await ed.press("Home", "Shift+End");
  await ed.type("x");
  await ed.expectLines(["x", "second line"]);
  await ed.press("Control+z");
  await ed.expectLines(["first line!", "second line"]);
  await ed.press("Control+z");
  await ed.expectLines(["first line", "second line"]);
  await ed.press("Control+y", "Control+y");
  await ed.expectLines(["x", "second line"]);
});

test("Select Next Occurrence without a selection selects the word", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("word.txt");
  await ed.press("ArrowDown", "ArrowRight");
  await ed.press("Control+d");
  await expect(ed.carets).toHaveCount(1);
  // Typing replaces the word the caret was in, and only it.
  await ed.type("X");
  await ed.expectLines(["hello world", "X bar foo baz foo"]);
});

test("Select Next Occurrence adds the next occurrence, then says all are selected", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("next.txt");
  await ed.press("ArrowDown");
  await ed.command("Select Next Occurrence");
  await expect(ed.carets).toHaveCount(1);
  await ed.press("Control+d");
  await expect(ed.carets).toHaveCount(2);
  await expect(ed.facts).toContainText("2 cursors");
  await ed.press("Control+d");
  await expect(ed.carets).toHaveCount(3);
  await ed.press("Control+d");
  await expect(ed.status).toHaveText("All occurrences selected");
  await expect(ed.carets).toHaveCount(3);
  await ed.type("Q");
  await ed.expectLines(["hello world", "Q bar Q baz Q"]);
});

test("Select Next Occurrence with a selection finds the selected text", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("next-sel.txt");
  // "ba" of "bar" selected; the next "ba" is in "baz".
  await ed.press("ArrowDown", "ArrowRight", "ArrowRight", "ArrowRight", "ArrowRight", "Shift+ArrowRight", "Shift+ArrowRight");
  await ed.press("Control+d");
  await expect(ed.carets).toHaveCount(2);
  await ed.type("X");
  await ed.expectLines(["hello world", "foo Xr foo Xz foo"]);
});

test("Select All Occurrences selects every occurrence of the word", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("all.txt");
  await ed.press("ArrowDown");
  await ed.command("Select All Occurrences");
  await expect(ed.status).toHaveText("3 occurrences selected");
  await expect(ed.carets).toHaveCount(3);
  await expect(ed.facts).toContainText("3 cursors");
  await ed.type("Z");
  await ed.expectLines(["hello world", "Z bar Z baz Z"]);
  // One undo takes the whole edit back.
  await ed.press("Control+z");
  await ed.expectLines(["hello world", "foo bar foo baz foo"]);
});

test("Transpose Characters swaps grapheme clusters", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("transpose.txt");
  // At a line's end it swaps the last two characters.
  await ed.press("End");
  await ed.command("Transpose Characters");
  await ed.expectLines(["👍🏽a", "x👨‍👩‍👧"]);
  await ed.press("ArrowDown", "End", "Control+t");
  await ed.expectLines(["👍🏽a", "👨‍👩‍👧x"]);
});

test("the caret moves and deletes one character at a time over emoji and CJK", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("caret.txt");
  // Right over a ZWJ family, then over "x" and a CJK character.
  await ed.press("ArrowRight");
  await ed.type("|");
  await ed.press("ArrowRight", "ArrowRight");
  await ed.type("|");
  await ed.expectLine(0, "👨‍👩‍👧|x中|y");
  // Backspace takes the CJK character, Delete the emoji's whole cluster.
  await ed.press("ArrowLeft", "Backspace");
  await ed.expectLine(0, "👨‍👩‍👧|x|y");
  await ed.press("Home", "Delete");
  await ed.expectLine(0, "|x|y");
  // A selection one character wide covers a skin-toned emoji whole.
  await ed.press("ArrowDown", "Home", "ArrowRight", "Shift+ArrowRight");
  await ed.type("X");
  await ed.expectLine(1, "aXb");
});

test("a stray byte is drawn <XX>, stepped over as one byte, and saved as it was", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("stray.txt");
  const shown = (line) => expect.poll(async () => (await ed.lines()).includes(line)).toBe(true);
  // The last line, "ab", 0xFF, "cd": the byte drawn as the editor draws it.
  await ed.press("Control+End", "ArrowUp", "Home");
  await shown("ab<FF>cd");
  // Typed after it: one step over each of a, b and the byte.
  await ed.press("ArrowRight", "ArrowRight", "ArrowRight");
  await ed.type("Z");
  await shown("ab<FF>Zcd");
  await ed.press("Control+s");
  await expect(ed.status).toHaveText("Saved stray.txt");
  await expect.poll(() => server().readBytes("stray.txt")).toEqual(Buffer.concat([STRAY_HEAD, Buffer.from([0x61, 0x62, 0xff, 0x5a, 0x63, 0x64, 0x0a])]));
  // Taken out and put back by an undo: the byte itself, not U+FFFD.
  await ed.press("Backspace", "Backspace");
  await shown("abcd");
  await ed.press("Control+z");
  await shown("ab<FF>cd");
  await ed.press("Control+s");
  await expect.poll(() => server().readBytes("stray.txt")).toEqual(Buffer.concat([STRAY_HEAD, Buffer.from([0x61, 0x62, 0xff, 0x63, 0x64, 0x0a])]));
  expect(ed.consoleErrors).toEqual([]);
});

// Where word motion stops is the editor's choice; it must never be inside
// a character: marks typed at its stops leave every cluster whole.
const WORDS = "foo 👨‍👩‍👧 中文 bar";
const WHOLE = ["👨‍👩‍👧", "中", "文"];

test("Ctrl+Right never stops inside an emoji or a CJK character", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("words-right.txt");
  for (let i = 0; i < 5; i++) {
    await ed.press("Control+ArrowRight");
    await ed.type("|");
  }
  await expect.poll(async () => (await ed.lines())[0].replace(/\|/g, "")).toBe(WORDS);
  const marked = (await ed.lines())[0];
  for (const c of WHOLE) expect(marked).toContain(c);
  expect(marked).toMatch(/^foo\|/);
  expect(marked).toMatch(/bar\|+$/);
});

test("Ctrl+Left never stops inside an emoji or a CJK character", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("words-left.txt");
  await ed.press("End");
  for (let i = 0; i < 5; i++) {
    await ed.press("Control+ArrowLeft");
    await ed.type("^");
    await ed.press("ArrowLeft");
  }
  await expect.poll(async () => (await ed.lines())[0].replace(/\^/g, "")).toBe(WORDS);
  const marked = (await ed.lines())[0];
  for (const c of WHOLE) expect(marked).toContain(c);
  expect(marked).toMatch(/^\^+foo/);
  expect(marked).toMatch(/\^bar$/);
});

test("Trim Trailing Whitespace says how many lines it trimmed", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("trim.txt");
  await ed.command("Trim Trailing Whitespace");
  await expect(ed.status).toHaveText("Trimmed 3 lines");
  await ed.expectLines(["keep", "clean", "tabs", "none", ""]);
  await ed.command("Trim Trailing Whitespace");
  await expect(ed.status).toHaveText("No trailing whitespace");
});

test("a file's cursor and folds come back after a reload, kept by the server where the terminal editor keeps them", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.open("view.txt");
  // The indented lines under the first folded (its header marked ⋯), and
  // the cursor on the line after them, two columns in.
  await ed.command("Toggle Fold");
  await ed.expectLines(["top ⋯", "next", "last line"]);
  await ed.press("ArrowDown", "ArrowRight", "ArrowRight");
  await expect(ed.facts).toContainText("Ln 4, Col 3");
  // In the editor's own per-file store, in its format: the cursor's byte,
  // and the fold by its lines and its header's text (no folds: none kept).
  await expect.poll(() => {
    const kept = server().viewState("view.txt");
    return kept === null ? null : [kept.state.cursor.position, (kept.state.folds ?? []).map((f) => [f.header_line, f.end_line, f.header_text])];
  }).toEqual([14, [[0, 2, "top"]]]);
  await ed.reload();
  await ed.expectLines(["top ⋯", "next", "last line"]);
  await expect(ed.facts).toContainText("Ln 4, Col 3");
  expect(ed.consoleErrors).toEqual([]);
});

// Operation `op` of a client of the server's own (not the page's), about
// the server's one workspace, the project.
async function api(server, op, args) {
  const call = async (body) => {
    const headers = { "Content-Type": "application/json", Authorization: `Bearer ${server.token()}` };
    const r = await fetch(`${server.url}api`, { method: "POST", headers, body: JSON.stringify(body) });
    const j = await r.json();
    if (j.error) throw new Error(`${body.op}: ${j.error.message}`);
    return j.ok;
  };
  const { client, workspaces } = await call({ op: "hello" });
  return call({ ...args, op, client, workspace: workspaces[0].id });
}

test("an untitled document's cursor comes back after a reload, kept by the server as the editor keeps an unnamed buffer's", async ({ page }) => {
  const ed = new Editor(page, server());
  await ed.goto();
  await ed.command("File: New File");
  await expect(ed.activeTab).toHaveText(/^Untitled-\d+×$/);
  const name = (await ed.activeTab.innerText()).replace("×", "").trim();
  const n = Number(name.replace("Untitled-", ""));
  await ed.type("one");
  await ed.press("Enter");
  await ed.type("two");
  await ed.press("Enter");
  await ed.type("three");
  await ed.press("ArrowUp", "Home", "ArrowRight");
  await expect(ed.facts).toContainText("Ln 2, Col 2");
  // Held by the server: the cursor's byte, one into the second line.
  await expect.poll(async () => {
    const doc = (await api(ed.server, "doc.open", { untitled: n })).doc;
    const kept = (await api(ed.server, "view_state.get", { doc })).state;
    return kept === null ? null : kept.cursor.position;
  }).toBe("one\nt".length);
  await ed.reload();
  await expect(ed.activeTab).toHaveText(new RegExp(`^(● )?${name}×$`));
  await ed.expectLines(["one", "two", "three"]);
  await expect(ed.facts).toContainText("Ln 2, Col 2");
  expect(ed.consoleErrors).toEqual([]);
});
