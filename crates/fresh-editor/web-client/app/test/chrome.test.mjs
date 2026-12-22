// The page (js/chrome.js) and its panels (js/ui.js) drawn on the tree
// library's memory backend: the page's skeleton, with the ids and classes
// the stylesheet and the browser tests select by; panels in their places;
// the bottom dock's tabs; a dialog over its backdrop; elements their owners
// make, placed and left alone; the editor's plugins' sidebar sections.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { Chrome, pageView } from "../js/chrome.js";
import { UIKit, col, text, BOX, TEXT } from "../js/ui.js";
import { MenuLayer, action, actionOf, submenu, SEPARATOR } from "../js/menu.js";
import { Palette, givenPrompt, givenItem } from "../js/palette.js";
import { Sections } from "../js/sections.js";
import { memoryBackend, blankEvent } from "../tree/memory.js";

// The page's widget runtime as the sections use it (js/widget_runtime.js):
// each mount a panel that keeps where it is shown, what its plugin heard
// from it, and whether it holds the keyboard.
function widgetRuntime() {
  const mounted = [];
  return {
    mounted,
    mount: (plugin, id, holder, spec) => {
      const p = { plugin, id, holder, spec, focus: "", active: false, marks: [], shown: [], heard: [], gone: false };
      p.show = (el) => { p.shown.push(el); };
      p.hide = (el) => { p.shown = p.shown.filter((x) => x !== el); };
      p.emit = (key, type, payload) => { p.heard.push([key, type, payload]); };
      p.keyboard = (on, why) => {
        if (p.active === on) return;
        p.active = on;
        if (!on) p.heard.push([p.focus, "blur", why]);
        for (const m of p.marks) m();
      };
      p.takeKeyboard = () => { p.keyboard(true, {}); };
      mounted.push(p);
      return p;
    },
    unmount: (p) => { p.gone = true; },
  };
}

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
  const kit = new UIKit({ focus: () => {}, redraw: () => { redraws.n += 1; }, placeShown: (_place) => {} }, chrome, layer);
  const said = { title: "project · local", hint: "^P files", status: "Ready", sizes: {}, narrow: false, drawer: false };
  const owned = { area: { owner: "editor" }, input: { owner: "keyboard" } };
  const backTo = { n: 0 };
  const palette = new Palette({ focus: () => { backTo.n += 1; } }, chrome, { owner: "widgets" });
  // The editor's plugins' sections: the buffer active, and what they did
  // to the page (the sidebar revealed, the editor given the keyboard, keys
  // pressed in them).
  const runtime = widgetRuntime();
  const host = { active: 1, revealed: 0, toEditor: 0 };
  const sections = new Sections({
    chrome,
    runtime,
    surface: (id) => ({ owner: id }),
    activeBufferId: () => host.active,
    windowId: () => "ws-1",
    sidebarShown: () => kit.sidebarShown,
    revealSidebar: () => { host.revealed += 1; kit.showSidebar(true); },
    focusEditor: () => { host.toEditor += 1; },
  });
  const parts = {
    menubar: (b) => { b.leaf("nav", "menubar", "", ""); },
    title: () => ({ text: said.title, title: "Workspaces", open: () => {} }),
    hint: () => said.hint,
    skin: () => ({ label: "Default", title: "Select Skin…", pick: () => {} }),
    docked: (place) => kit.docked(place),
    dock: (b, place) => { kit.dock(b, place); },
    sidebarPinned: () => kit.sidebarShown,
    narrow: () => said.narrow,
    drawerOpen: () => said.drawer,
    setDrawer: (on) => { said.drawer = on; chrome.mark(); },
    sections: (b) => { sections.view(b); },
    sectionsShown: () => sections.shown().length > 0,
    editorArea: (b) => { b.place("editor-area", owned.area); },
    status: (b) => { b.leaf("span", "status-left", "", said.status); b.attr("id", "status-left"); },
    notices: (_b) => {},
    overlays: (b) => { palette.view(b); kit.dialogs(b); layer.view(b); },
    input: owned.input,
    sizes: () => said.sizes,
    setSize: (name, px) => { said.sizes = Object.fromEntries([...Object.entries(said.sizes).filter(([k]) => k !== name), ...px.map((x) => [name, x])]); chrome.mark(); },
  };
  chrome.attach(mem.backend, (b) => { pageView(b, parts); });
  chrome.flush();
  return { mem, chrome, kit, layer, palette, said, redraws, heard, focused, backTo, sections, runtime, host };
}

// The live nodes whose id is `id`, or whose class has `cls`; a node's
// attribute or style `key` (none: undefined).
const live = (mem) => mem.nodes().filter((n) => n.alive && n.parent >= 0);
const attr = (n, key) => n.attrs.find((a) => a.key === key)?.value;
const style = (n, key) => n.styles.find((a) => a.key === key)?.value;
const byId = (mem, id) => live(mem).filter((n) => attr(n, "id") === id);
const byClass = (mem, cls) => live(mem).filter((n) => n.cls.split(" ").includes(cls));
// The nodes under node `n`, at any depth.
const under = (mem, n) => n.children.flatMap((i) => [mem.nodes()[i], ...under(mem, mem.nodes()[i])]);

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

test("a plugin's section is drawn in the sidebar after its panels, its body its panel's own element", () => {
  const { mem, chrome, kit, sections, runtime } = page();
  kit.panel({ id: "explorer", title: "Explorer", place: "sidebar", onClose: null });
  const s = sections.mount("markdown_toc", 1, { kind: "tree" }, "Contents", 10, true, { buffer: null, window: null });
  chrome.flush();
  // Its panel is the runtime's, held as a section's, with no mode.
  const [p] = runtime.mounted;
  assert.equal(p.holder.place(), "section");
  assert.equal(p.holder.mode(), "");
  assert.equal(p.holder.bufferId, null);
  assert.deepEqual(byClass(mem, "t").map((n) => n.text), ["Explorer", "Contents"]);
  const sec = byClass(mem, "panel-section");
  assert.equal(sec.length, 1);
  assert.ok(sec[0].cls.includes("panel-sidebar") && sec[0].cls.includes("sized"));
  assert.equal(attr(mem.nodes()[sec[0].parent], "id"), "side-panels");
  assert.equal(attr(sec[0], "data-section-plugin"), "markdown_toc");
  assert.equal(attr(sec[0], "data-section-panel"), "1");
  // As tall as what it shows (the stylesheet's), not the rows it asks
  // for in the terminal's lines; its panel drawn in its own element,
  // placed in it.
  assert.equal(style(byClass(mem, "section-body")[0], "height"), undefined);
  assert.ok(mem.dump().includes("placed:surface"));
  assert.deepEqual(p.shown, [s.el]);
  // The rows it asks for again (`sidebar_rows`): still sized by what it
  // shows.
  sections.setRows(s, 4);
  chrome.flush();
  assert.ok(byClass(mem, "panel-section")[0].cls.includes("sized"));
  assert.equal(style(byClass(mem, "section-body")[0], "height"), undefined);
  // A remount keeps its place and its element: a new panel drawn there,
  // under the new title; the old one goes.
  const again = sections.mount("markdown_toc", 1, { kind: "tree" }, "Contents (stale)", 4, true, { buffer: null, window: null });
  chrome.flush();
  assert.equal(again, s);
  assert.equal(runtime.mounted.length, 2);
  assert.ok(p.gone);
  assert.deepEqual(p.shown, []);
  assert.deepEqual(runtime.mounted[1].shown, [s.el]);
  assert.equal(s.panel, runtime.mounted[1]);
  assert.deepEqual(byClass(mem, "t").map((n) => n.text), ["Explorer", "Contents (stale)"]);
  // Rows 0: what the column has left.
  sections.setRows(s, 0);
  chrome.flush();
  assert.ok(!byClass(mem, "panel-section")[0].cls.includes("sized"));
  assert.equal(style(byClass(mem, "section-body")[0], "height"), undefined);
  // Taken out, its panel goes with it.
  sections.unmount(s);
  chrome.flush();
  assert.equal(byClass(mem, "panel-section").length, 0);
  assert.ok(runtime.mounted[1].gone);
  assert.deepEqual(runtime.mounted[1].shown, []);
});

test("a section shows the sidebar on its own, and one about another buffer is parked", () => {
  const { mem, chrome, sections, runtime, host } = page();
  host.active = 1;
  sections.mount("markdown_toc", 1, { kind: "tree" }, "Contents", 10, true, { buffer: 2, window: null });
  chrome.flush();
  assert.ok(byId(mem, "sidebar")[0].cls.includes("hidden"));
  assert.equal(byClass(mem, "panel-section").length, 0);
  // Its buffer active, it is drawn, and the sidebar with it.
  host.active = 2;
  sections.activated();
  chrome.flush();
  assert.ok(!byId(mem, "sidebar")[0].cls.includes("hidden"));
  assert.equal(byClass(mem, "panel-section").length, 1);
  // Holding the keyboard when its buffer stops being the active one, it
  // gives it up first, as the editor parks it.
  const [s] = sections.get("markdown_toc", 1);
  const [p] = runtime.mounted;
  sections.focus(s);
  assert.ok(p.active);
  host.active = 1;
  sections.activated();
  chrome.flush();
  assert.ok(!p.active);
  assert.deepEqual(p.heard, [["", "blur", {}]]);
  assert.equal(byClass(mem, "panel-section").length, 0);
  // A focus asked for a parked section does nothing.
  const revealed = host.revealed;
  sections.focus(s);
  assert.equal(host.revealed, revealed);
  assert.ok(!p.active);
});

test("a section's close tells its plugin and takes it out; so does its buffer closing", () => {
  const { mem, chrome, sections, runtime } = page();
  sections.mount("markdown_toc", 1, { kind: "tree" }, "Contents", 10, true, { buffer: null, window: null });
  chrome.flush();
  const [p] = runtime.mounted;
  assert.ok(mem.fire("x", "mousedown", blankEvent()));
  chrome.flush();
  // Its plugin hears `cancel` on the focused control, and it goes.
  assert.deepEqual(p.heard, [["", "cancel", {}]]);
  assert.ok(p.gone);
  assert.equal(byClass(mem, "panel-section").length, 0);
  assert.deepEqual(sections.get("markdown_toc", 1), []);
  // Esc in a section its plugin cancels (the runtime's `cancelled`) drops
  // it, too.
  sections.mount("markdown_toc", 1, { kind: "tree" }, "Contents", 10, true, { buffer: null, window: null });
  chrome.flush();
  runtime.mounted[1].holder.cancelled();
  chrome.flush();
  assert.equal(byClass(mem, "panel-section").length, 0);
  // Its buffer closed closes it as its × does; one not closable has none.
  sections.mount("other", 2, { kind: "tree" }, "Other", 0, false, { buffer: 1, window: null });
  chrome.flush();
  const [other] = byClass(mem, "panel-section");
  assert.deepEqual(under(mem, other).filter((n) => n.cls.split(" ").includes("x")), []);
  sections.bufferClosed(1);
  chrome.flush();
  assert.deepEqual(runtime.mounted[2].heard, [["", "cancel", {}]]);
  assert.ok(runtime.mounted[2].gone);
  assert.equal(byClass(mem, "panel-section").length, 0);
});

test("the keyboard follows a section: asked for, given up by its keys, and given back", () => {
  const { mem, chrome, sections, runtime, host } = page();
  const s = sections.mount("markdown_toc", 1, { kind: "tree" }, "Contents", 10, true, { buffer: null, window: null });
  chrome.flush();
  const [p] = runtime.mounted;
  // `focus`: the sidebar shown, the panel holding the keyboard, drawn as
  // focused.
  sections.focus(s);
  chrome.flush();
  assert.ok(p.active);
  assert.equal(host.revealed, 1);
  assert.ok(byClass(mem, "panel-section")[0].cls.includes("focused"));
  // Its keys giving it up (Esc; a key it leaves): the runtime says so,
  // and the editor has the keyboard back.
  p.keyboard(false, {});
  p.holder.blurred();
  chrome.flush();
  assert.ok(!byClass(mem, "panel-section")[0].cls.includes("focused"));
  assert.equal(host.toEditor, 1);
  // `blur` gives it up to the editor; once given up, `blur` does nothing.
  sections.focus(s);
  sections.blur(s);
  assert.ok(!p.active);
  assert.equal(host.toEditor, 2);
  sections.blur(s);
  assert.equal(host.toEditor, 2);
  // Taken out holding the keyboard, it gives it to the editor.
  sections.focus(s);
  sections.unmount(s);
  assert.equal(host.toEditor, 3);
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

test("a menu's arrows step onto a disabled row and over a separator", () => {
  const { mem, chrome, kit } = page();
  const ran = [];
  kit.menu([action("One", null, () => {}), SEPARATOR, actionOf("Off", null, null, true, () => { ran.push("off"); }), action("Two", null, () => {})], { x: 10, y: 10 });
  chrome.flush();
  mem.fire("ctxmenu", "resize", { ...blankEvent(), targetLeft: 10, targetTop: 10, targetWidth: 100, targetHeight: 70 });
  chrome.flush();
  mem.fire("ctxmenu", "focusin", blankEvent());
  const key = (k) => { mem.fire("ctxmenu", "keydown", { ...blankEvent(), key: k }); chrome.flush(); };
  key("ArrowDown");
  key("ArrowDown");
  // The disabled row holds the highlight, and still reads as disabled.
  assert.deepEqual(byClass(mem, "menu-item").map((n) => n.cls), ["menu-item", "menu-item disabled hi", "menu-item"]);
  // Choosing it does nothing, and leaves the menu open.
  key("Enter");
  assert.deepEqual(ran, []);
  assert.equal(byClass(mem, "ctxmenu").length, 1);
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
