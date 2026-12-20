// The panel UI kit (js/ui.js) drawn on the tree library's memory backend:
// what a panel's elements become, that a render changing nothing changes
// nothing, a list drawing only the rows in sight, and the handlers.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { PanelView, BOX, TEXT, BUTTON, INPUT, col, row, text, button, input, select, list, listProps } from "../js/ui.js";
import { memoryBackend, blankEvent } from "../tree/memory.js";

// A panel's view on a memory backend; `drops` collects the menus it asks
// its panel to drop, with what closes them.
function panelView() {
  const drops = [];
  // (A list's row as style.css sets it, `--ui-row-h`.)
  const view = new PanelView({ drop: (items, d, closed) => { drops.push({ items, d, closed }); }, closeMenu: () => {}, rowHeight: () => 22 });
  const mem = memoryBackend();
  view.attach(mem.backend);
  return { view, mem, drops };
}

// The live nodes whose class has `cls`.
const live = (mem, cls) => mem.nodes().filter((n) => n.alive && n.parent >= 0 && n.cls.split(" ").includes(cls));

test("a panel's elements are drawn as their kinds say", () => {
  const { view, mem } = panelView();
  view.render(col(BOX, [
    text(TEXT, "Hello"),
    row({ class: "bar" }, [button({ ...BUTTON, onClick: (_e) => {} }, "Go"), input({ ...INPUT, key: "q", value: "abc" })]),
  ]));
  assert.equal(mem.dump(), [
    "div.ui-col",
    '  span.ui-text "Hello"',
    "  div.ui-row.bar",
    '    button.ui-button "Go"',
    "    input.ui-input [data-key=q] [spellcheck=false]",
    "",
  ].join("\n"));
});

test("rendering the same elements again changes nothing", () => {
  const { view, mem } = panelView();
  const tree = () => col(BOX, [text(TEXT, "Hello"), input({ ...INPUT, key: "q", value: "abc" })]);
  view.render(tree());
  const ops = mem.ops();
  view.render(tree());
  assert.equal(mem.ops(), ops);
});

test("a button's press and Enter in a box reach their handlers", () => {
  const { view, mem } = panelView();
  let pressed = 0;
  const entered = [];
  view.render(col(BOX, [
    button({ ...BUTTON, onClick: (_e) => { pressed++; } }, "Go"),
    input({ ...INPUT, key: "q", value: "", onEnter: (v, _e) => { entered.push(v); } }),
  ]));
  assert.ok(mem.fire("ui-button", "click", blankEvent()));
  assert.equal(pressed, 1);
  assert.ok(mem.fire("ui-input", "keydown", { ...blankEvent(), key: "Enter", value: "typed" }));
  assert.deepEqual(entered, ["typed"]);
});

test("a select holds its value and its change, not its last option", () => {
  const { view, mem } = panelView();
  const chosen = [];
  view.render(col(BOX, [select({ key: "m", options: [{ value: "a", label: "A" }, { value: "b", label: "B" }], selected: 1, onChange: (v) => { chosen.push(v); } })]));
  const [sel] = live(mem, "ui-select");
  assert.deepEqual(sel.props, [{ key: "value", value: "1" }]);
  for (const o of sel.children) assert.deepEqual(mem.nodes()[o].props, []);
  assert.ok(mem.fire("ui-select", "change", { ...blankEvent(), value: "0" }));
  assert.deepEqual(chosen, ["a"]);
});

test("a list draws only the rows in sight, and the keys move its selection", () => {
  const { view, mem } = panelView();
  const items = Array.from({ length: 1000 }, (_, i) => `item ${i}`);
  const selected = [];
  const draw = () => view.render(list({ ...listProps("l", items, (it, _i) => text(TEXT, it)), onSelect: (it, _i, how, _e) => { selected.push([it, how]); } }));
  draw();
  // Before the list says its height: a screenful guessed, and some more.
  const guessed = live(mem, "ui-list-row").length;
  assert.ok(guessed > 0 && guessed < 40, `${guessed} rows`);
  // 110 px: five rows, and the margin past them.
  mem.fire("ui-list", "resize", { ...blankEvent(), targetHeight: 110 });
  view.flush();
  assert.equal(live(mem, "ui-list-row").length, 15);
  assert.ok(mem.fire("ui-list", "keydown", { ...blankEvent(), key: "ArrowDown" }));
  assert.deepEqual(selected, [["item 1", "key"]]);
  const sel = live(mem, "sel");
  assert.equal(sel.length, 1);
  assert.equal(mem.nodes()[sel[0].children[0]].text, "item 1");
});

test("a button's menu drops from its joined group, drawn open until it closes", () => {
  const { view, mem, drops } = panelView();
  view.render(row({ class: "ui-joined" }, [
    input({ ...INPUT, key: "root", value: "" }),
    button({ ...BUTTON, field: true, onClick: (_e) => {}, menu: [() => [{ kind: "separator" }]] }, "▾"),
  ]));
  // The press reaches the group first (as it bubbles), then the click the button.
  mem.fire("ui-joined", "mousedown", { ...blankEvent(), targetLeft: 10, targetTop: 20, targetWidth: 200, targetHeight: 24 });
  mem.fire("ui-field-button", "click", { ...blankEvent(), targetLeft: 190, targetTop: 20, targetWidth: 20, targetHeight: 24 });
  assert.equal(drops.length, 1);
  assert.deepEqual([drops[0].d.box.left, drops[0].d.box.width, drops[0].d.field], [10, 200, true]);
  assert.equal(live(mem, "open").length, 1);
  drops[0].closed();
  assert.equal(live(mem, "open").length, 0);
});

test("a press on a row scrolled to keeps the scroll and selects it, though the list's owner has not drawn it again", () => {
  const { view, mem } = panelView();
  const items = Array.from({ length: 1000 }, (_, i) => `item ${i}`);
  const selected = [];
  // As the explorer: it says which row is selected, and draws again only
  // once a row is opened (not on the press that selects it).
  view.render(list({ ...listProps("l", items, (it, _i) => text(TEXT, it)), selected: [0], onSelect: (_it, i, how, _e) => { selected.push([i, how]); } }));
  mem.fire("ui-list", "resize", { ...blankEvent(), targetHeight: 110 });
  view.flush();
  // Scrolled down to row 100.
  mem.fire("ui-list", "scroll", { ...blankEvent(), scrollTop: 2200 });
  view.flush();
  const shown = () => live(mem, "ui-list-row").map((r) => mem.nodes()[r.children[0]].text);
  assert.ok(mem.fire("ui-list-row", "mousedown", { ...blankEvent(), button: 0 }));
  view.flush();
  const [[i, how]] = selected;
  assert.equal(how, "mouse");
  assert.ok(i >= 95 && i < 120, `row ${i} pressed`);
  // Not scrolled back to the row selected before.
  assert.ok(shown().includes("item 100") && !shown().includes("item 0"), shown().join(", "));
  const sel = live(mem, "sel");
  assert.equal(sel.length, 1);
  assert.equal(mem.nodes()[sel[0].children[0]].text, `item ${i}`);
});
