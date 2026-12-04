// Tests for the tree UI library (../tree), on its memory backend: the
// library's own, copied with it.
//
// Run: node --test crates/fresh-editor/web-client/app/test/
import { mount, increasingRun } from "../tree/tree.js";
import { handleIndex } from "#tree-ids";
import { memoryBackend, blankEvent } from "../tree/memory.js";

let failures = 0;
/** function check(name: String, ok: Boolean) => Undefined */
function check(name, ok) {
  if (!ok) failures = failures + 1;
  console.log(`${ok ? "ok  " : "FAIL"} ${name}`);
}

const state = { items /*: String[] */: ["a", "b", "c"], clicks: 0, title: "Hello" };
const mem = memoryBackend();
const ui = mount(mem.backend, (b) => {
  b.open("div", "app", "app");
  b.leaf("h1", "", "title", state.title);
  b.open("ul", "", "list");
  for (const it of state.items) {
    b.leaf("li", it, "item", it);
    b.on("click", (e) => {
      state.clicks = state.clicks + 1;
    });
  }
  b.close();
  b.close();
});

ui.flush();
check("renders the description", mem.dump() === 'div.app\n  h1.title "Hello"\n  ul.list\n    li.item "a"\n    li.item "b"\n    li.item "c"\n');
const created = ui.stats().created;

state.title = "World";
ui.flush();
check("updates text in place", mem.dump().includes('h1.title "World"') && ui.stats().created === created);

state.items = ["c", "a", "b"];
ui.flush();
check("keyed children are reordered, not recreated", mem.dump().includes('li.item "c"\n    li.item "a"\n    li.item "b"') && ui.stats().created === created);

state.items = ["a", "d"];
ui.flush();
check(
  "removed keys are disposed and new keys created",
  mem.dump().includes('li.item "a"\n    li.item "d"\n') && !mem.dump().includes('"b"') && ui.stats().created === created + 1
);

check("handlers dispatch to the latest description", mem.fire("item", "click", blankEvent()) && state.clicks === 1);

const before = mem.ops();
ui.flush();
check("an unchanged rebuild performs no backend operations", mem.ops() === before);

// Children that keep their order are not moved when others come and go about them
// (a browser paints a moved node again, and a scrolled one loses its place).
/** const moved: Number[] */
const moved = [];
const mem2 = memoryBackend();
const watched = {
  ...mem2.backend,
  append: (p, c) => {
    moved.push(handleIndex(c));
    mem2.backend.append(p, c);
  },
  insert: (p, c, before) => {
    moved.push(handleIndex(c));
    mem2.backend.insert(p, c, before);
  },
};
const rows = { keys /*: String[] */: ["p", "a", "b", "c", "q"] };
const ui2 = mount(watched, (b) => {
  b.open("div", "", "list");
  for (const k of rows.keys) b.leaf("i", k, "", k);
  b.close();
});
ui2.flush();
/** function shown() => String */
function shown() {
  return mem2.dump().split("\n").slice(1).join("").replaceAll(" ", "").replaceAll("i", "").replaceAll('"', "");
}
/** Show `keys`; say how many nodes were moved or attached, and whether they show in that order. */
/** function step(keys: String[]) => Number */
function step(keys) {
  rows.keys = keys;
  moved.length = 0;
  ui2.flush();
  return shown() === keys.join("") ? moved.length : -1;
}
check("a child put first is the only one attached", step(["n", "p", "a", "b", "c", "q"]) === 1);
check("a child taken out moves no other", step(["n", "p", "b", "c", "q"]) === 0);
check("children swapped about the rest move one", step(["n", "p", "c", "b", "q"]) === 1);
check("the order reversed moves all but one", step(["q", "b", "c", "p", "n"]) === 4);
check("children come and go at both ends", step(["c", "p", "n", "x", "y"]) === 2);
check("the longest run in order stays", JSON.stringify(increasingRun([3, -1, 0, 1, 4, 2])) === "[false,false,true,true,false,true]");

// Siblings with the same key are kept apart by their occurrence: no element is
// lost to the reconciler (and left in the backend's tree, one more each flush).
const twins = { second: "second", clicked: "" };
const mem3 = memoryBackend();
const ui3 = mount(mem3.backend, (b) => {
  b.open("div", "app", "");
  b.leaf("span", "x", "one", "first");
  b.on("click", (e) => {
    twins.clicked = "first";
  });
  b.leaf("span", "x", "two", twins.second);
  b.on("click", (e) => {
    twins.clicked = "second";
  });
  b.close();
});
/** function liveSpans() => Number */
function liveSpans() {
  return mem3.nodes().filter((n) => n.alive && n.type === "span").length;
}
ui3.flush();
const twinsCreated = ui3.stats().created;
for (let i = 0; i < 5; i++) ui3.flush();
check("repeated keys show every child, in order", mem3.dump() === 'div\n  span.one "first"\n  span.two "second"\n');
check("repeated keys leave no orphans behind", liveSpans() === 2 && ui3.stats().elements === 3);
check("repeated keys are not recreated on each flush", ui3.stats().created === twinsCreated);
twins.second = "changed";
ui3.flush();
check("each repeated key keeps its own element", mem3.dump().includes('span.one "first"\n  span.two "changed"') && ui3.stats().created === twinsCreated);
check("each repeated key keeps its own handler", mem3.fire("two", "click", blankEvent()) && twins.clicked === "second");

// A picker whose value the description keeps (an "Add…" select): after the user picks, the next
// flush sets the value back, though the description's value did not change.
const picker = { picked: "" };
const mem4 = memoryBackend();
const ui4 = mount(mem4.backend, (b) => {
  b.open("select", "add", "picker");
  b.prop("value", "");
  b.on("change", (e) => {
    picker.picked = e.value;
  });
  b.close();
});
ui4.flush();
/** function pickerValue() => String */
function pickerValue() {
  const n = mem4.nodes().find((m) => m.alive && m.type === "select");
  const p = n ? n.props.find((q) => q.key === "value") : undefined;
  return p ? p.value : "?";
}
const sel = mem4.nodes().find((m) => m.alive && m.type === "select");
if (sel) sel.props = [{ key: "value", value: "reverb" }];
mem4.fire("picker", "change", { ...blankEvent(), value: "reverb" });
ui4.flush();
check("a change puts back the value the description holds", picker.picked === "reverb" && pickerValue() === "");

// A box whose description follows what is typed, emptied on Enter: typed and sent before a flush
// saw the text, the description says "" as it did last time, and the box must still empty.
const box = { draft: "", sent: "" };
const mem5 = memoryBackend();
const ui5 = mount(mem5.backend, (b) => {
  b.leaf("textarea", "in", "box", "");
  b.prop("value", box.draft);
  b.on("input", (e) => {
    box.draft = e.value;
  });
  b.on("keydown", (e) => {
    box.sent = box.draft;
    box.draft = "";
  });
});
ui5.flush();
/** function boxValue() => String */
function boxValue() {
  const n = mem5.nodes().find((m) => m.alive && m.type === "textarea");
  const p = n ? n.props.find((q) => q.key === "value") : undefined;
  return p ? p.value : "?";
}
const ta = mem5.nodes().find((m) => m.alive && m.type === "textarea");
if (ta) ta.props = [{ key: "value", value: "Make it slower." }];
mem5.fire("box", "input", { ...blankEvent(), value: "Make it slower." });
mem5.fire("box", "keydown", { ...blankEvent(), key: "Enter" });
ui5.flush();
check("a box sent before a flush saw the text still empties", box.sent === "Make it slower." && boxValue() === "");


// Elements their owners make (an editor's rows, a terminal) placed in the tree: the tree puts
// them where the view says and never reconciles inside them; one that moves to another parent
// moves, and is not taken out; one no longer described is.
const ownA = { name: "a" };
const ownB = { name: "b" };
const placing = { where: "left", shown: true, swap: false };
const mem6 = memoryBackend();
const ui6 = mount(mem6.backend, (b) => {
  for (const side of ["left", "right"]) {
    b.open("div", side, side);
    if (placing.where === side && placing.shown) b.place("surface", placing.swap ? ownB : ownA);
    b.close();
  }
});
ui6.flush();
check("a placed element is where its view puts it", mem6.dump() === "div.left\n  placed:surface\ndiv.right\n");
const placedOps = mem6.ops();
ui6.flush();
check("an unchanged view leaves a placed element alone", mem6.ops() === placedOps);
placing.where = "right";
ui6.flush();
const movedNode = mem6.nodes().filter((m) => m.type === "placed:surface");
check("a placed element that moves keeps its node, and is not taken out", mem6.dump() === "div.left\ndiv.right\n  placed:surface\n" && movedNode.length === 1 && movedNode[0].alive);
placing.swap = true;
ui6.flush();
check("another element in its place puts the old one out", mem6.nodes().filter((m) => m.type === "placed:surface" && m.alive).length === 1 && mem6.nodes().filter((m) => m.type === "placed:surface").length === 2);
check("another element in its place is put in", mem6.dump() === "div.left\ndiv.right\n  placed:surface\n");
placing.shown = false;
ui6.flush();
check("a placed element no longer described is taken out", mem6.nodes().every((m) => m.type !== "placed:surface" || !m.alive));

if (failures > 0) throw new Error(`${failures} test(s) failed`);
console.log("all UI tree tests passed");
