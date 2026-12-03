// The page (js/chrome.js) and its panels (js/ui.js) drawn on the tree
// library's memory backend: the page's skeleton, with the ids and classes
// the stylesheet and the browser tests select by; panels in their places;
// the bottom dock's tabs; a dialog over its backdrop; elements their owners
// make, placed and left alone.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { Chrome, pageView } from "../js/chrome.js";
import { UIKit, col, text, BOX, TEXT } from "../js/ui.js";
import { MenuLayer, action, actionOf, submenu, SEPARATOR } from "../js/menu.js";
import { Palette, givenPrompt, givenItem } from "../js/palette.js";
import { memoryBackend, blankEvent } from "../tree/memory.js";

// A page on a memory backend: the panel kit, its chrome, and what the
// parts that are not the kit's say (`said`), which a test changes.
function page() {
  const mem = memoryBackend();
  const chrome = new Chrome();
  const redraws = { n: 0 };
  // The window's events the menus hear, by type.
  const heard = new Map();
  const focused = { n: 0 };
  const layer = new MenuLayer(chrome, () => { focused.n += 1; }, (type, fn) => { heard.set(type, fn); });
  const kit = new UIKit({ focus: () => {}, redraw: () => { redraws.n += 1; } }, chrome, layer);
  const said = { title: "project · local", hint: "^P files", status: "Ready", sizes: {} };
  const owned = { area: { owner: "editor" }, input: { owner: "keyboard" } };
  const backTo = { n: 0 };
  const palette = new Palette({ focus: () => { backTo.n += 1; } }, chrome, { owner: "widgets" });
  const parts = {
    menubar: (b) => { b.leaf("nav", "menubar", "", ""); },
    title: () => ({ text: said.title, title: "Workspaces", open: () => {} }),
    hint: () => said.hint,
    skin: () => ({ label: "Default", title: "Select Skin…", pick: () => {} }),
    docked: (place) => kit.docked(place),
    dock: (b, place) => { kit.dock(b, place); },
    sidebarShown: () => kit.sidebarShown,
    editorArea: (b) => { b.place("editor-area", owned.area); },
    status: (b) => { b.leaf("span", "status-left", "", said.status); b.attr("id", "status-left"); },
    overlays: (b) => { palette.view(b); kit.dialogs(b); layer.view(b); },
    input: owned.input,
    sizes: () => said.sizes,
    setSize: (name, px) => { said.sizes = Object.fromEntries([...Object.entries(said.sizes).filter(([k]) => k !== name), ...px.map((x) => [name, x])]); chrome.mark(); },
  };
  chrome.attach(mem.backend, (b) => { pageView(b, parts); });
  chrome.flush();
  return { mem, chrome, kit, layer, palette, said, redraws, heard, focused, backTo };
}

// The live nodes whose id is `id`, or whose class has `cls`; a node's
// attribute or style `key` (none: undefined).
const live = (mem) => mem.nodes().filter((n) => n.alive && n.parent >= 0);
const attr = (n, key) => n.attrs.find((a) => a.key === key)?.value;
const style = (n, key) => n.styles.find((a) => a.key === key)?.value;
const byId = (mem, id) => live(mem).filter((n) => attr(n, "id") === id);
const byClass = (mem, cls) => live(mem).filter((n) => n.cls.split(" ").includes(cls));

test("the page is drawn with the ids and classes the stylesheet selects by", () => {
  const { mem } = page();
  const dump = mem.dump();
  for (const id of ["topbar", "ws-name", "skin-btn", "main", "left-dock", "sidebar", "side-panels", "work", "bar", "center", "right-dock", "dock", "status", "status-left"]) {
    assert.equal(byId(mem, id).length, 1, `#${id}`);
  }
  // Nothing docked: the docks are hidden, and so is the sidebar, empty.
  for (const id of ["left-dock", "right-dock", "bar", "dock", "sidebar"]) assert.ok(byId(mem, id)[0].cls.split(" ").includes("hidden"), `#${id} hidden`);
  // The parts' own elements are placed: the editor area in the centre, a
  // prompt's toolbar in the prompt, the input last.
  assert.ok(dump.indexOf("placed:editor-area") < dump.indexOf("placed:toolbar"));
  assert.ok(dump.indexOf("placed:toolbar") < dump.indexOf("placed:input"));
  assert.ok(byId(mem, "prompt")[0].cls.includes("hidden"));
  // A sash beside each resizable part, named for the stylesheet.
  assert.deepEqual(byClass(mem, "sash").map((n) => attr(n, "data-sash")), ["left", "sidebar", "right", "dock"]);
});

test("a frame that changed nothing changes nothing", () => {
  const { mem, chrome } = page();
  const before = mem.ops();
  chrome.flush();
  assert.equal(mem.ops(), before);
});

test("the top bar and status bar say what their parts say", () => {
  const { mem, chrome, said } = page();
  said.title = "other · ssh";
  said.status = "Saved";
  chrome.flush();
  assert.equal(byId(mem, "ws-name")[0].text, "other · ssh");
  assert.equal(byId(mem, "status-left")[0].text, "Saved");
});

test("a sidebar panel is drawn in the sidebar, with its head", () => {
  const { mem, chrome, kit } = page();
  const p = kit.panel({ id: "explorer", title: "Explorer", place: "sidebar", onClose: null });
  p.render(col(BOX, [text(TEXT, "a.rs")]));
  chrome.flush();
  const panel = byClass(mem, "panel");
  assert.equal(panel.length, 1);
  assert.ok(panel[0].cls.includes("panel-sidebar"));
  assert.equal(attr(mem.nodes()[panel[0].parent], "id"), "side-panels");
  assert.equal(byClass(mem, "t")[0].text, "Explorer");
  assert.ok(!byId(mem, "sidebar")[0].cls.includes("hidden"));
  // Hiding the sidebar keeps its panels; the panel is open, not visible.
  kit.showSidebar(false);
  chrome.flush();
  assert.ok(byId(mem, "sidebar")[0].cls.includes("hidden"));
  assert.ok(p.open && !p.visible);
  // Its close button closes it.
  kit.showSidebar(true);
  chrome.flush();
  assert.ok(mem.fire("x", "mousedown", blankEvent()));
  chrome.flush();
  assert.equal(byClass(mem, "panel").length, 0);
  assert.ok(!p.open);
  // Its last panel closed, the sidebar gives the editor its room.
  assert.ok(byId(mem, "sidebar")[0].cls.includes("hidden"));
});

test("the bottom dock shows its panels' tabs and one panel at a time", () => {
  const { mem, chrome, kit } = page();
  const a = kit.panel({ id: "problems", title: "Problems", place: "bottom", onClose: null });
  const b = kit.panel({ id: "output", title: "Output", place: "bottom", onClose: null });
  chrome.flush();
  assert.ok(!byId(mem, "dock")[0].cls.includes("hidden"));
  const tabs = byClass(mem, "tab");
  assert.deepEqual(tabs.map((t) => t.text), ["Problems", "Output"]);
  // The last shown is the active one; the other is kept, hidden.
  assert.deepEqual(tabs.map((t) => t.cls.includes("active")), [false, true]);
  const shown = () => byClass(mem, "panel").map((n) => style(n, "display"));
  assert.deepEqual(shown(), ["none", "flex"]);
  // A press on a tab shows its panel (the first tab's: Problems).
  assert.ok(mem.fire("tab", "mousedown", blankEvent()));
  chrome.flush();
  assert.deepEqual(shown(), ["flex", "none"]);
  // Closing the one shown shows the first left.
  a.close();
  chrome.flush();
  assert.deepEqual(byClass(mem, "tab").map((t) => t.text), ["Output"]);
  assert.deepEqual(shown(), ["flex"]);
  b.close();
  chrome.flush();
  assert.ok(byId(mem, "dock")[0].cls.includes("hidden"));
});

test("a dialog sits over a backdrop that closes it, but not from a press in it", () => {
  const { mem, chrome, kit } = page();
  const d = kit.panel({ id: "ask", title: "Ask", place: "dialog", onClose: null });
  chrome.flush();
  const backdrop = byClass(mem, "backdrop");
  assert.equal(backdrop.length, 1);
  assert.equal(mem.nodes()[byClass(mem, "panel-dialog")[0].parent], backdrop[0]);
  // A press in the panel bubbles to the backdrop: the same event.
  const press = { ...blankEvent(), timeStamp: 42 };
  assert.ok(mem.fire("panel-dialog", "mousedown", press));
  assert.ok(mem.fire("backdrop", "mousedown", press));
  assert.ok(d.open);
  assert.ok(mem.fire("backdrop", "mousedown", { ...blankEvent(), timeStamp: 43 }));
  chrome.flush();
  assert.ok(!d.open);
  assert.equal(byClass(mem, "backdrop").length, 0);
});

test("a part's remembered size is drawn, and a double click on its sash forgets it", () => {
  const { mem, chrome, said } = page();
  assert.equal(style(byId(mem, "left-dock")[0], "width"), undefined);
  said.sizes = { left: 260, dock: 180 };
  chrome.flush();
  assert.equal(style(byId(mem, "left-dock")[0], "width"), "260px");
  assert.equal(style(byId(mem, "dock")[0], "height"), "180px");
  // The first sash is the left column's.
  assert.ok(mem.fire("sash", "dblclick", blankEvent()));
  assert.deepEqual(said.sizes, { dock: 180 });
  chrome.flush();
  assert.equal(style(byId(mem, "left-dock")[0], "width"), undefined);
});

// The window, as the menus place themselves in it (and its style: no skin
// says a box's text inset).
globalThis.innerWidth = 1000;
globalThis.innerHeight = 600;
globalThis.document = { documentElement: {} };
globalThis.getComputedStyle = (_el) => ({ getPropertyValue: (_name) => "" });

test("a context menu is drawn hidden where it was asked for, then placed in the window by its size", () => {
  const { mem, chrome, kit } = page();
  const ran = [];
  kit.menu([action("Copy", "^C", () => { ran.push("copy"); }), SEPARATOR, actionOf("Wrap", null, true, false, () => {}), actionOf("Cut", null, null, true, () => { ran.push("cut"); })], { x: 950, y: 100 });
  chrome.flush();
  const menu = byClass(mem, "ctxmenu");
  assert.equal(menu.length, 1);
  assert.ok(menu[0].cls.includes("checks"));
  assert.equal(style(menu[0], "visibility"), "hidden");
  // Hidden, it takes no focus: the keyboard goes to it once it is placed.
  assert.equal(menu[0].props.find((x) => x.key === "focus"), undefined);
  assert.deepEqual(byClass(mem, "menu-item").map((n) => n.cls), ["menu-item", "menu-item", "menu-item disabled"]);
  assert.equal(attr(byClass(mem, "menu-item")[1], "aria-checked"), "true");
  assert.equal(mem.dump().split("\n").filter((l) => l.trim() === "hr").length, 1);
  // Laid out 200 wide: it would cross the right edge, so it goes left.
  assert.ok(mem.fire("ctxmenu", "resize", { ...blankEvent(), targetLeft: 950, targetTop: 100, targetWidth: 200, targetHeight: 80 }));
  chrome.flush();
  const placed = byClass(mem, "ctxmenu")[0];
  assert.equal(style(placed, "visibility"), undefined);
  assert.equal(style(placed, "left"), "796px");
  assert.equal(style(placed, "top"), "100px");
  assert.equal(placed.props.find((x) => x.key === "focus")?.value, "true");
  // A disabled row does nothing; a row runs and closes the menu.
  const rows = byClass(mem, "menu-item");
  mem.fire("disabled", "click", blankEvent());
  assert.deepEqual(ran, []);
  assert.ok(mem.fire("menu-item", "click", blankEvent()));
  chrome.flush();
  assert.deepEqual(ran, ["copy"]);
  assert.equal(byClass(mem, "ctxmenu").length, 0);
  assert.ok(rows.length === 3);
});

test("a menu's keys move its highlight, open a submenu and close it", () => {
  const { mem, chrome, kit, layer, focused } = page();
  kit.menu([action("One", null, () => {}), submenu("More", [action("Deep", null, () => {})])], { x: 10, y: 10 });
  chrome.flush();
  mem.fire("ctxmenu", "resize", { ...blankEvent(), targetLeft: 10, targetTop: 10, targetWidth: 100, targetHeight: 50 });
  mem.fire("menu-item", "resize", { ...blankEvent(), targetLeft: 11, targetTop: 14, targetWidth: 98, targetHeight: 20 });
  // The keyboard is in it as it is drawn.
  chrome.flush();
  mem.fire("ctxmenu", "focusin", blankEvent());
  const key = (k) => { mem.fire("ctxmenu", "keydown", { ...blankEvent(), key: k }); chrome.flush(); };
  key("ArrowDown");
  assert.deepEqual(byClass(mem, "menu-item").map((n) => n.cls.includes("hi")), [true, false]);
  key("ArrowUp");
  assert.deepEqual(byClass(mem, "menu-item").map((n) => n.cls.includes("hi")), [false, true]);
  // Its second row's box, as laid out: Right opens its submenu beside it.
  const rows = byClass(mem, "menu-item");
  assert.equal(rows.length, 2);
  layer.open[0].rowBoxes.set(1, { left: 11, top: 34, width: 98, height: 20, right: 109, bottom: 54, x: 11, y: 34 });
  key("ArrowRight");
  const menus = byClass(mem, "ctxmenu");
  assert.equal(menus.length, 2);
  assert.equal(style(menus[1], "left"), "109px");
  assert.equal(style(menus[1], "top"), "30px");
  // Escape in the submenu (which has the keyboard) closes it, then in the
  // menu closes the menu; the keyboard goes back.
  const [top] = layer.open;
  assert.ok(layer.key(top.sub[0], [top], { ...blankEvent(), key: "Escape" }));
  chrome.flush();
  assert.equal(byClass(mem, "ctxmenu").length, 1);
  key("Escape");
  assert.equal(byClass(mem, "ctxmenu").length, 0);
  assert.equal(focused.n, 1);
});

test("a press elsewhere closes the menu; a press in it does not", () => {
  const { mem, chrome, kit, heard } = page();
  let closed = 0;
  kit.drop([action("A", null, () => {})], { box: { left: 0, top: 0, width: 50, height: 20, right: 50, bottom: 20, x: 0, y: 0 }, field: false }, () => { closed += 1; });
  chrome.flush();
  const press = { ...blankEvent(), timeStamp: 7, clientX: 500, clientY: 500 };
  mem.fire("ctxmenu", "pointerdown", press);
  heard.get("pointerdown")(press);
  assert.equal(closed, 0);
  // A press on the control it drops from is the control's.
  heard.get("pointerdown")({ ...blankEvent(), timeStamp: 8, clientX: 10, clientY: 10 });
  assert.equal(closed, 0);
  heard.get("pointerdown")({ ...blankEvent(), timeStamp: 9, clientX: 500, clientY: 500 });
  chrome.flush();
  assert.equal(closed, 1);
  assert.equal(byClass(mem, "ctxmenu").length, 0);
});

// A frame for the palette's answers, which come back as a promise does.
const settled = () => new Promise((resolve) => { setTimeout(resolve, 0); });

test("the prompt shows its rows, moves its selection and accepts one", async () => {
  const { mem, chrome, palette, backTo } = page();
  const chosen = [];
  palette.show(givenPrompt("Pick", "a", () => [givenItem("alpha", "first"), givenItem("beta", null)], (_q) => {}, (_it) => {}, (it, q) => { chosen.push([it.label, q]); }, () => { chosen.push("cancelled"); }));
  await settled();
  chrome.flush();
  const prompt = byId(mem, "prompt")[0];
  assert.ok(!prompt.cls.includes("hidden"));
  assert.equal(byClass(mem, "label")[0].text, "Pick");
  assert.deepEqual(byClass(mem, "t").map((n) => n.text), ["alpha", "beta"]);
  assert.deepEqual(byClass(mem, "item").map((n) => n.cls.includes("sel")), [true, false]);
  const input = live(mem).find((n) => n.type === "input");
  assert.equal(input.props.find((p) => p.key === "value").value, "a");
  // Typing asks for rows again; Down moves the selection; Enter accepts.
  palette.query = "ab";
  palette.key({ ...blankEvent(), key: "ArrowDown" });
  chrome.flush();
  assert.deepEqual(byClass(mem, "item").map((n) => n.cls.includes("sel")), [false, true]);
  palette.key({ ...blankEvent(), key: "Enter" });
  chrome.flush();
  assert.deepEqual(chosen, [["beta", "ab"]]);
  assert.ok(byId(mem, "prompt")[0].cls.includes("hidden"));
  assert.equal(backTo.n, 1);
});

test("focus leaving the prompt for elsewhere in the page cancels it; moving inside it does not", async () => {
  const { mem, chrome, palette } = page();
  globalThis.document = { documentElement: {}, hasFocus: () => true };
  const said = [];
  palette.show(givenPrompt("Pick", "", () => [givenItem("alpha", null)], (_q) => {}, (_it) => {}, (_it, _q) => {}, () => { said.push("cancelled"); }));
  await settled();
  chrome.flush();
  mem.fire("", "focusout", { ...blankEvent(), inside: true });
  assert.ok(palette.isOpen);
  assert.ok(mem.fire("", "focusout", blankEvent()));
  assert.deepEqual(said, ["cancelled"]);
});
