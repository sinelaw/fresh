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
import { memoryBackend, blankEvent } from "../tree/memory.js";

// A page on a memory backend: the panel kit, its chrome, and what the
// parts that are not the kit's say (`said`), which a test changes.
function page() {
  const mem = memoryBackend();
  const chrome = new Chrome();
  const redraws = { n: 0 };
  const kit = new UIKit({ focus: () => {}, redraw: () => { redraws.n += 1; } }, chrome);
  const said = { title: "project · local", hint: "^P files", status: "Ready", sizes: {} };
  const owned = { menubar: { owner: "menubar" }, area: { owner: "editor" }, prompt: { owner: "palette" }, input: { owner: "keyboard" } };
  const parts = {
    menubar: (b) => { b.place("menubar", owned.menubar); },
    title: () => ({ text: said.title, title: "Workspaces", open: () => {} }),
    hint: () => said.hint,
    skin: () => ({ label: "Default", title: "Select Skin…", pick: () => {} }),
    docked: (place) => kit.docked(place),
    dock: (b, place) => { kit.dock(b, place); },
    sidebarShown: () => kit.sidebarShown,
    editorArea: (b) => { b.place("editor-area", owned.area); },
    status: (b) => { b.leaf("span", "status-left", "", said.status); b.attr("id", "status-left"); },
    overlays: (b) => { b.place("prompt", owned.prompt); kit.dialogs(b); },
    input: owned.input,
    sizes: () => said.sizes,
    setSize: (name, px) => { said.sizes = Object.fromEntries([...Object.entries(said.sizes).filter(([k]) => k !== name), ...px.map((x) => [name, x])]); chrome.mark(); },
  };
  chrome.attach(mem.backend, (b) => { pageView(b, parts); });
  chrome.flush();
  return { mem, chrome, kit, said, redraws };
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
  // Nothing docked: the docks are hidden; the sidebar shows.
  for (const id of ["left-dock", "right-dock", "bar", "dock"]) assert.ok(byId(mem, id)[0].cls.split(" ").includes("hidden"), `#${id} hidden`);
  assert.ok(!byId(mem, "sidebar")[0].cls.includes("hidden"));
  // The parts' own elements are placed, in order: the menu bar in the top
  // bar, the editor area in the centre, the prompt and the input last.
  assert.ok(dump.indexOf("placed:menubar") < dump.indexOf("placed:editor-area"));
  assert.ok(dump.indexOf("placed:editor-area") < dump.indexOf("placed:prompt"));
  assert.ok(dump.indexOf("placed:prompt") < dump.indexOf("placed:input"));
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
