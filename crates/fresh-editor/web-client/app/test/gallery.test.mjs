// The workspace gallery (js/gallery.js) drawn on the tree library's memory
// backend: a card per workspace, each a miniature of its window's splits
// as they last drew (their rows' HTML, a terminal's screen), placed and
// written only when it changed; a card for a workspace the page has not
// shown says so; the arrows move between cards by where they are laid out,
// and a click or Enter switches to the workspace.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { mount } from "../tree/tree.js";
import { memoryBackend, blankEvent } from "../tree/memory.js";
import { Gallery, paneHtml, miniLayout, windowPreview, cardAcross, agentState } from "../js/gallery.js";
import { cellCss, screenRow } from "../js/terminal.js";
import { noPicture } from "../js/view.js";
import { leaf, fork } from "../js/splits.js";

// A workspace as the server lists it, its agent in `state` ("" none).
function entry(id, name, state) {
  const status = state === "" ? null : { trusted: true, docs: 0, modified: 0, terminals: [], agent: { state, terminal: 1 }, procs: 0, errors: 0, warnings: 0, branch: "main", viewers: 1, worked: 0, attention: null };
  return { id, name, label: null, root: `/w/${name}`, host: { kind: "local" }, remote: null, folder: "", pinned: false, created: 0, worktree: null, status, error: null };
}

// A split that drew `rows` (text rows' HTML), or showed terminal `term`.
// A box as the page laid a split out (its left, top, width, height).
function box(left, top, width, height) { return { left, top, width, height, right: left + width, bottom: top + height, x: left, y: top }; }

function pane(id, rows, term = null, at = box(0, 0, 1200, 800)) {
  const picture = term === null
    ? { rows, gutter: rows.map((_r, i) => `<div class="row">${i + 1}</div>`), gutterW: 24, left: 32, cw: 8, terminal: [] }
    : { ...noPicture(), terminal: [term] };
  return { id, picture, groupShown: [], box: at };
}

// A page drawing the gallery: the workspaces, the windows it has (by id:
// a layout and its active split), the elements it made and what each was
// written, what was picked, and whether the editor got the keyboard back.
function page(list, windows) {
  const mem = memoryBackend();
  const made = [];
  const picked = [];
  const back = { n: 0 };
  const screens = new Map([[7, { rows: ['<div class="row"><span style="color:rgb(13, 188, 121)">$ cargo test</span></div>'], background: "rgb(0, 0, 0)", foreground: "rgb(229, 229, 229)" }]]);
  const editor = {
    workspaces: () => list,
    current: () => list[0].id,
    preview: (id) => (windows.has(id) ? [windowPreview({ id, maximized: [], ...windows.get(id), screen: (t) => (screens.has(t) ? [screens.get(t)] : []) })] : []),
    surface: () => { const el = { html: "", writes: 0 }; made.push(el); return el; },
    fill: (el, html) => { el.html = html; el.writes += 1; },
    pick: (id) => { picked.push(id); },
    focusEditor: () => { back.n += 1; },
    mark: () => { ui.flush(); },
    once: () => {},
  };
  const gallery = new Gallery(editor);
  const ui = mount(mem.backend, (b) => { gallery.view(b); });
  return { mem, gallery, made, picked, back, ui };
}

test("a card per workspace: its miniature's splits placed, its name, state and details; one the page has not shown says so", () => {
  const code = pane(1, ['<div class="row"><span style="color:var(--syntax-keyword)">fn</span> main() {}</div>'], null, box(0, 0, 1200, 520));
  const term = pane(2, [], 7, box(0, 520, 1200, 280));
  const windows = new Map([["ws-1", { layoutTree: fork("v", 0.65, leaf(code), leaf(term)), activePane: code }]]);
  const { mem, gallery, made } = page([entry("ws-1", "api", "working"), entry("ws-2", "docs", "")], windows);
  gallery.show();
  const dump = mem.dump();
  assert.match(dump, /section\.float-box\.gallery \[role=dialog\]/);
  // Its head is a dialog's: the title (with the count) and the close.
  assert.match(dump, /div\.float-head\n\s+span\.float-title "Workspaces \(2\)"\n\s+button\.float-close "×"/);
  assert.equal((dump.match(/div\.wboard-card\.gallery-card/g) ?? []).length, 2);
  // The first card: the split stacked as the editor area stacks it, each
  // side its own placed miniature; its state and name under it.
  assert.match(dump, /div\.gallery-split\.v\n\s+div\.gallery-pane\.active\n\s+placed:shot\n\s+div\.gallery-pane\n\s+placed:shot/);
  assert.match(dump, /div\.gallery-line\.gallery-title\n\s+span\.gallery-name "api"\n\s+span\.gallery-state\.state-working "working"\n\s+div\.gallery-line\.gallery-sub\n\s+span\.gallery-detail "local · main"\n\s+span\.gallery-here "shown"/);
  // The split's rows as its pane drew them, in its gutter's and text's
  // places; the terminal's screen as its emulator holds it.
  assert.equal(made.length, 2);
  assert.match(made[0].html, /^<div class="surface" style="--cw:8px"><div class="gutter" style="width:24px">.*<div class="text" style="left:32px"><div class="row"><span style="color:var\(--syntax-keyword\)">fn<\/span> main\(\) \{\}<\/div><\/div><\/div>$/);
  assert.equal(made[1].html, '<div class="gallery-term" style="background:rgb(0, 0, 0);color:rgb(229, 229, 229)"><div class="row"><span style="color:rgb(13, 188, 121)">$ cargo test</span></div></div>');
  // A workspace with no window here: no miniature, and the card says why.
  assert.match(dump, /div\.gallery-unseen "Not opened in this tab yet"\n\s+div\.gallery-meta\n\s+div\.gallery-line\.gallery-title\n\s+span\.gallery-name "docs"/);
});

test("a miniature is written again only when what its split drew changed", () => {
  const code = pane(1, ['<div class="row">one</div>']);
  const windows = new Map([["ws-1", { layoutTree: leaf(code), activePane: code }]]);
  const { gallery, made, ui } = page([entry("ws-1", "api", "")], windows);
  gallery.show();
  assert.equal(made.length, 1);
  assert.equal(made[0].writes, 1);
  // Drawn again with nothing new: the element is kept, not written.
  gallery.changed();
  ui.flush();
  assert.equal(made.length, 1);
  assert.equal(made[0].writes, 1);
  // The split drew another row: the same element, written once more.
  code.picture = { ...code.picture, rows: ['<div class="row">two</div>'] };
  gallery.changed();
  assert.equal(made.length, 1);
  assert.equal(made[0].writes, 2);
  assert.match(made[0].html, /two/);
});

test("the miniature is the editor area's size, scaled to its card as laid out", () => {
  const code = pane(1, ['<div class="row">x</div>']);
  const { mem, gallery } = page([entry("ws-1", "api", "")], new Map([["ws-1", { layoutTree: leaf(code), activePane: code }]]));
  gallery.show();
  assert.ok(mem.fire("gallery-shot", "resize", { ...blankEvent(), targetWidth: 300, targetHeight: 200 }));
  const screen = mem.nodes().find((n) => n.alive && n.cls === "gallery-screen");
  const style = Object.fromEntries(screen.styles.map((s) => [s.key, s.value]));
  assert.equal(style.width, "1200px");
  assert.equal(style.height, "800px");
  assert.equal(style["--gallery-scale"], "0.25");
});

test("Enter on a card, or a click, switches to its workspace and closes the gallery; Escape closes it, the keyboard back to the editor", () => {
  const list = [entry("ws-1", "a", ""), entry("ws-2", "b", ""), entry("ws-3", "c", "")];
  const { mem, gallery, picked, back } = page(list, new Map());
  gallery.show();
  // Opened on the workspace shown, its card holding the keyboard.
  const sel = () => mem.nodes().find((n) => n.alive && n.cls.split(" ").includes("sel"));
  assert.ok(sel().attrs.some((a) => a.key === "data-workspace" && a.value === "ws-1"));
  assert.ok(sel().props.some((p) => p.key === "focus"));
  assert.ok(mem.fire("gallery-grid", "keydown", { ...blankEvent(), key: "ArrowRight" }));
  assert.ok(sel().attrs.some((a) => a.key === "data-workspace" && a.value === "ws-2"));
  assert.ok(mem.fire("gallery-grid", "keydown", { ...blankEvent(), key: "Enter" }));
  assert.deepEqual(picked, ["ws-2"]);
  assert.equal(gallery.open, false);
  assert.doesNotMatch(mem.dump(), /gallery/);
  gallery.show();
  assert.ok(mem.fire("gallery-card", "click", blankEvent()));
  assert.deepEqual(picked, ["ws-2", "ws-1"]);
  gallery.show();
  const before = back.n;
  assert.ok(mem.fire("gallery-grid", "keydown", { ...blankEvent(), key: "Escape" }));
  assert.equal(gallery.open, false);
  assert.equal(back.n, before + 1);
  assert.deepEqual(picked, ["ws-2", "ws-1"]);
});

test("up and down go to the card nearest across in the row above or below, as the grid laid them out", () => {
  // Three columns: 0 1 2 / 3 4.
  const boxes = new Map([
    [0, { left: 0, top: 0, width: 100 }], [1, { left: 110, top: 0, width: 100 }], [2, { left: 220, top: 0, width: 100 }],
    [3, { left: 0, top: 90, width: 100 }], [4, { left: 110, top: 90, width: 100 }],
  ]);
  assert.deepEqual(cardAcross(boxes, 1, 1), [4]);
  assert.deepEqual(cardAcross(boxes, 2, 1), [4]);
  assert.deepEqual(cardAcross(boxes, 4, -1), [1]);
  assert.deepEqual(cardAcross(boxes, 0, -1), []);
  assert.deepEqual(cardAcross(boxes, 3, 1), []);
});

test("a split that drew no rows is its ground; a split showing a buffer group is the group's panels", () => {
  assert.equal(paneHtml(noPicture(), (_t) => []), '<div class="surface"></div>');
  const a = pane(1, ['<div class="row">a</div>']), b = pane(2, ['<div class="row">b</div>']);
  const host = { id: 3, picture: noPicture(), groupShown: [{ tree: fork("h", 0.5, leaf(a), leaf(b)), hidden: [] }] };
  const mini = miniLayout({ id: "ws-1", layoutTree: leaf(host), activePane: a, maximized: [], screen: (_t) => [] }, leaf(host));
  assert.equal(mini.kind, "split");
  assert.deepEqual([mini.a.key, mini.a.active, mini.b.key, mini.b.active], ["ws-1:1", true, "ws-1:2", false]);
  assert.equal(mini.flexA, "500 1 0");
});

test("a group's fixed side is as big in its miniature as it was drawn, not its terminal lines", () => {
  const bar = pane(1, [], null, box(0, 0, 1200, 31)), rest = pane(2, ['<div class="row">b</div>'], null, box(0, 31, 1200, 800));
  const tree = { kind: "split", fork: { dir: "v", size: { ratio: 0.5, fixed: [{ side: "a", cells: 1 }] }, a: leaf(bar), b: leaf(rest) } };
  const host = { id: 3, picture: noPicture(), groupShown: [{ tree, hidden: [] }] };
  const mini = miniLayout({ id: "ws-1", layoutTree: leaf(host), activePane: rest, maximized: [], screen: (_t) => [] }, leaf(host));
  assert.deepEqual([mini.flexA, mini.flexB], ["0 0 31px", "1 1 0"]);
});

test("a workspace's state is its agent's, as the server says it", () => {
  assert.equal(agentState(entry("w", "a", "waiting")), "waiting");
  assert.equal(agentState(entry("w", "a", "")), "");
});

test("Alt+Q steps through the workspaces as a window switcher: each press the next, round the list; letting Alt go switches to the one selected", () => {
  const list = [entry("ws-1", "a", ""), entry("ws-2", "b", ""), entry("ws-3", "c", "")];
  const { mem, gallery, picked } = page(list, new Map());
  const sel = () => mem.nodes().find((n) => n.alive && n.cls.split(" ").includes("sel")).attrs.find((a) => a.key === "data-workspace").value;
  // The first press opens it on the one after the workspace shown.
  gallery.cycle(1, true);
  assert.equal(gallery.open, true);
  assert.equal(sel(), "ws-2");
  assert.match(mem.dump(), /section\.float-box\.gallery\.held/);
  assert.match(mem.dump(), /div\.gallery-hint "Release Alt to switch · Esc cancels"/);
  gallery.cycle(1, true);
  assert.equal(sel(), "ws-3");
  gallery.cycle(1, true);
  assert.equal(sel(), "ws-1");
  // Shift steps back, round the list.
  gallery.cycle(-1, true);
  assert.equal(sel(), "ws-3");
  assert.equal(gallery.released(), true);
  assert.deepEqual(picked, ["ws-3"]);
  assert.equal(gallery.open, false);
  // Alt let go with no switcher open is not the gallery's.
  assert.equal(gallery.released(), false);
});

test("opened without Alt held, or with the page's keyboard lost, letting Alt go switches to nothing and the gallery stays", () => {
  const list = [entry("ws-1", "a", ""), entry("ws-2", "b", "")];
  const { mem, gallery, picked } = page(list, new Map());
  gallery.cycle(1, false);
  assert.equal(gallery.released(), false);
  assert.equal(gallery.open, true);
  gallery.close();
  gallery.cycle(1, true);
  gallery.holdLost();
  assert.doesNotMatch(mem.dump(), /gallery\.held/);
  assert.equal(gallery.released(), false);
  assert.equal(gallery.open, true);
  assert.deepEqual(picked, []);
});

test("a window showing one split alone (maximized, or a narrow window's one at a time) is that split alone, at the size it was laid out at", () => {
  const a = pane(1, ['<div class="row">a</div>'], null, box(10, 40, 600, 700)), b = pane(2, ['<div class="row">b</div>'], null, box(0, 0, 0, 0));
  const w = { id: "ws-1", layoutTree: fork("h", 0.5, leaf(a), leaf(b)), activePane: a, screen: (_t) => [] };
  const alone = windowPreview({ ...w, maximized: [a] });
  assert.equal(alone.layout.kind, "pane");
  assert.equal(alone.layout.key, "ws-1:1");
  assert.deepEqual([alone.width, alone.height], [600, 700]);
  // Both shown: laid out side by side, over the boxes they were drawn in
  // (one hidden, of no size, counts for none).
  b.box = box(610, 40, 590, 700);
  const both = windowPreview({ ...w, maximized: [] });
  assert.equal(both.layout.kind, "split");
  assert.deepEqual([both.width, both.height], [1190, 700]);
});

test("the selection stays on its workspace as the list changes; when it closes, the card in its place is selected and takes the keyboard", () => {
  const list = [entry("ws-1", "a", ""), entry("ws-2", "b", ""), entry("ws-3", "c", "")];
  const { mem, gallery, ui } = page(list, new Map());
  const sel = () => mem.nodes().find((n) => n.alive && n.cls.split(" ").includes("sel"));
  const focusAsked = () => sel().props.some((p) => p.key === "focus");
  gallery.show();
  gallery.select(1);
  // Another workspace added before it: the selection stays on "b".
  list.unshift(entry("ws-0", "z", ""));
  ui.flush();
  assert.ok(sel().attrs.some((a) => a.key === "data-workspace" && a.value === "ws-2"));
  // "b" closes: the card now in its place is selected and asks for the keyboard.
  list.splice(2, 1);
  ui.flush();
  assert.ok(sel().attrs.some((a) => a.key === "data-workspace" && a.value === "ws-3"));
  assert.ok(focusAsked());
});

// A terminal's cell as xterm.js's buffer gives it: its colour modes and
// values, and its attributes.
function cell(o) {
  const c = { fgRGB: false, fgPal: false, fg: 0, bgRGB: false, bgPal: false, bg: 0, bold: 0, dim: 0, italic: 0, underline: 0, inverse: 0, ...o };
  return {
    getChars: () => "x", getWidth: () => 1,
    isFgRGB: () => c.fgRGB, isFgPalette: () => c.fgPal, getFgColor: () => c.fg,
    isBgRGB: () => c.bgRGB, isBgPalette: () => c.bgPal, getBgColor: () => c.bg,
    isBold: () => c.bold, isDim: () => c.dim, isItalic: () => c.italic, isUnderline: () => c.underline, isInverse: () => c.inverse,
  };
}

test("a terminal's cells are drawn in their colours (its palette's, or true colour), inverse swapping them, with their attributes", () => {
  const colors = { foreground: [229, 229, 229], background: [0, 0, 0], palette: [[0, 0, 0], [205, 49, 49], [13, 188, 121]] };
  // The terminal's own colours, no attributes: no style.
  assert.equal(cellCss(cell({}), colors), "");
  assert.equal(cellCss(cell({ fgPal: true, fg: 2, bold: 1 }), colors), "color:rgb(13, 188, 121);font-weight:bold");
  assert.equal(cellCss(cell({ fgRGB: true, fg: 0x112233, bgPal: true, bg: 1 }), colors), "color:rgb(17, 34, 51);background:rgb(205, 49, 49)");
  // Inverse of the defaults: the terminal's ground on its ink.
  assert.equal(cellCss(cell({ inverse: 1 }), colors), "color:rgb(0, 0, 0);background:rgb(229, 229, 229)");
  assert.equal(cellCss(cell({ dim: 1, italic: 1, underline: 1 }), colors), "opacity:.6;font-style:italic;text-decoration:underline");
  // A row: runs of one style, the blank end left off; an empty row keeps its height.
  assert.equal(screenRow([{ html: "$", css: "" }, { html: " ", css: "" }, { html: "o", css: "color:red" }, { html: "k", css: "color:red" }, { html: " ", css: "" }, { html: " ", css: "" }]), '<div class="row">$ <span style="color:red">ok</span></div>');
  assert.equal(screenRow([{ html: " ", css: "" }]), '<div class="row">\u200b</div>');
});
