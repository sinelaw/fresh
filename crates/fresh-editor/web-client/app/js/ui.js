// The panel UI kit for plugins (and the client's own features).
//
// A plugin asks for a panel in a place — the sidebar, the bottom dock, a
// column beside the editor, a bar above it, or a dialog — and renders a
// tree of elements into it, each made by its kind's function:
//
//   panel.render(col(BOX, [
//     input({ ...INPUT, key: "q", value: q, placeholder: "Search", onInput: (v) => ... }),
//     list({ ...listProps("hits", items, (it, _i) => text(TEXT, it.text)), onActivate: (it, _i, _how, _e) => ... }),
//   ]));
//
// Controls are real DOM controls, so focus, text editing, IME and
// accessibility are the browser's. A render describes the panel and the
// tree library (../tree) applies only what changed, so a control keeps its
// focus and caret from render to render by its key. Lists are virtualised
// (any number of items) and keyboard-navigable.

import { listOf, found, some, none } from "./maybe.js";
import { color } from "./highlight.js";
import { MenuLayer, menuSpec, anchorAt, anchorBelow, boxOf, PLAIN } from "./menu.js";
import { drag } from "../tree/dom.js";
import { Chrome } from "./chrome.js";
import { proseView } from "./prose.js";

// ---------------------------------------------------------------- elements
//
// A panel's elements (types/fresh.d.js `UINode`), each made from its
// kind's props. The defaults are each kind's props when nothing is said;
// an element says what differs: `button({ ...BUTTON, onClick }, "Save")`.
// A part shown only sometimes is spread in: `...(error ? [text(TEXT, error)] : [])`.

/** const BOX: BoxProps */
export const BOX = { class: "", key: "" };
/** const TEXT: TextProps */
export const TEXT = { class: "", dim: false, mono: false, bold: false, color: [], title: "" };
/** const BUTTON: {
 *   primary: Boolean,
 *   field: Boolean,
 *   disabled: Boolean,
 *   title: String,
 *   menu: (() => MenuItem[])[],
 * } */
export const BUTTON = { primary: false, field: false, disabled: false, title: "", menu: [] };
/** const TOGGLE: {title: String} */
export const TOGGLE = { title: "" };
/** const INPUT: {
 *   placeholder: String,
 *   grow: Boolean,
 *   list: String[],
 *   onInput: (String) => Undefined,
 *   onEnter: (String, Ev) => Undefined,
 *   onKey: (Ev) => Boolean,
 * } */
export const INPUT = { placeholder: "", grow: false, list: [], onInput: (_v) => {}, onEnter: (_v, _e) => {}, onKey: (_e) => false };
/** const TEXTAREA: {rows: Number, placeholder: String, onKey: (Ev) => Boolean} */
export const TEXTAREA = { rows: 4, placeholder: "", onKey: (_e) => false };
/** const CHECKBOX: {disabled: Boolean, title: String} */
export const CHECKBOX = { disabled: false, title: "" };

/** function row(p: BoxProps, children: UINode[]) => UINode */
export function row(p, children) { return { kind: "row", props: p, children }; }
/** function col(p: BoxProps, children: UINode[]) => UINode */
export function col(p, children) { return { kind: "col", props: p, children }; }
// Room between: it takes what the row has left.
/** function spacer() => UINode */
export function spacer() { return { kind: "spacer" }; }
/** function text(p: TextProps, s: String) => UINode */
export function text(p, s) { return { kind: "text", props: p, text: s }; }
// A tree row's lead: indented for its `depth`, with its folder's arrow
// ("open", "closed"; a "leaf" has none, its room kept).
/** function twisty(depth: Number, state: String) => UINode */
export function twisty(depth, state) { return { kind: "twisty", depth, state }; }
// Markdown, drawn as the page draws prose (prose.js).
/** function prose(p: BoxProps, md: String) => UINode */
export function prose(p, md) { return { kind: "prose", props: p, md }; }
/** function button(p: ButtonProps, label: String) => UINode */
export function button(p, label) { return { kind: "button", props: p, label }; }
/** function toggle(p: ToggleProps, label: String) => UINode */
export function toggle(p, label) { return { kind: "toggle", props: p, label }; }
/** function checkbox(p: CheckboxProps, label: String) => UINode */
export function checkbox(p, label) { return { kind: "checkbox", props: p, label }; }
/** function input(p: InputProps) => UINode */
export function input(p) { return { kind: "input", props: p }; }
/** function textarea(p: TextareaProps) => UINode */
export function textarea(p) { return { kind: "textarea", props: p }; }
/** function select<T>(p: SelectProps<T>) => UINode */
export function select(p) {
  return {
    kind: "select",
    props: { key: p.key, labels: p.options.map((o) => o.label), selected: p.selected, choose: (i) => { for (const o of p.options.slice(i, i + 1)) p.onChange(o.value); } },
  };
}

// A list's props when nothing more is said: nothing selected, no rows
// headers or marked, a row doing nothing when pressed.
/** function listProps<T>(key: String, items: T[], render: (T, Number) => UINode) => ListProps<T> */
export function listProps(key, items, render) {
  return {
    key, class: "", items, render, selected: [], activateOnClick: false, depth: [],
    header: (_it) => false, marked: (_it) => false,
    onSelect: (_it, _i, _how, _e) => {}, onActivate: (_it, _i, _how, _e) => {},
    onContext: (_it, _i, _at) => {}, onKey: (_e, _it, _i, _at) => {}, drop: [],
  };
}
// A list's rows by index: what each does with its item.
/** function rowsOf<T>(p: ListProps<T>) => Rows */
function rowsOf(p) {
  const items = p.items;
  return {
    key: p.key, class: p.class, count: items.length,
    row: (i) => p.render(items[i], i),
    selected: p.selected, activateOnClick: p.activateOnClick,
    depth: p.depth.map((depth) => (i) => depth(items[i])),
    header: (i) => p.header(items[i]),
    marked: (i) => p.marked(items[i]),
    onSelect: (i, how, e) => { p.onSelect(items[i], i, how, e); },
    onActivate: (i, how, e) => { p.onActivate(items[i], i, how, e); },
    onContext: (i, at) => { p.onContext(items[i], i, at); },
    onKey: (e, i, at) => { p.onKey(e, items.slice(i, i + 1), i, at); },
    drop: p.drop.map((d) => ({
      canDrop: (i, onto) => d.canDrop(items[i], onto.map((j) => items[j])),
      onDrop: (i, onto) => { d.onDrop(items[i], onto.map((j) => items[j])); },
    })),
  };
}
/** function list<T>(p: ListProps<T>) => UINode */
export function list(p) { return { kind: "list", rows: rowsOf(p) }; }

// A tree's props when nothing more is said: its nodes doing nothing.
/** function treeProps<D>(key: String, nodes: TreeNode<D>[]) => TreeProps<D> */
export function treeProps(key, nodes) {
  return { key, nodes, onActivate: (_d, _nd) => {}, onSelect: (_d, _nd) => {}, onContext: (_d, _nd, _at) => {}, onKey: (_e, _d, _at) => {} };
}
// A tree's node with what it does.
/** function branchOf<D>(p: TreeProps<D>, nd: TreeNode<D>) => Branch */
function branchOf(p, nd) {
  return {
    id: nd.id, label: nd.label, children: nd.children.map((c) => branchOf(p, c)), open: nd.open, leaf: nd.leaf,
    activate: () => { p.onActivate(nd.data, nd); },
    select: () => { p.onSelect(nd.data, nd); },
    context: (at) => { p.onContext(nd.data, nd, at); },
    key: (e, at) => { p.onKey(e, [nd.data], at); },
  };
}
/** function tree<D>(p: TreeProps<D>) => UINode */
export function tree(p) {
  return { kind: "tree", key: p.key, nodes: p.nodes.map((nd) => branchOf(p, nd)), none: (e, at) => { p.onKey(e, [], at); } };
}

// The text in a box (`.ui-input`): its border and padding, in px (style.css;
// a skin with a wider frame says its own in `--field-inset`).
const FIELD_INSET = 7;

// A place panels go (`PanelOptions.place`).
/** type Place = String */

export class UIKit {
  // `editor` (main.js): focus back to the editor, and redraw its panes
  // (the dock took or gave room); `chrome`: the page, which draws the
  // panels (its `dock` part is `UIKit.dock`); `layer`: the menus open on
  // the page.
  /** method constructor(editor: UIKitEditor, chrome: Chrome, layer: MenuLayer) => Undefined */
  constructor(editor, chrome, layer) {
    this.editor = editor;
    this.chrome = chrome;
    this.layer = layer;
    /** this.panels: Map<String, Panel> */
    this.panels = new Map();
    this.activeDock = []; // the dock's panel shown: a list of at most one
    // Whether the sidebar is shown (the user hides it; its panels stay).
    this.sidebarShown = true;
    // When the last press in a panel was (its event's time), so the
    // backdrop it bubbles on to knows it was not its own.
    this.pressedIn = -1;
  }

  // A PanelOptions (types/fresh.d.js): place "bottom" | "sidebar" | "left"
  // (a column before the sidebar) | "right" | "bar" | "dialog".
  /** method panel(o: PanelOptions) => Panel */
  panel(o) {
    const { id, title, place, onClose } = o;
    const had = this.panels.get(id);
    if (had !== undefined) { had.show(); return had; }
    const p = new Panel(this, id, title, place, onClose);
    this.panels.set(id, p);
    p.show();
    return p;
  }

  // The panel `id` if it is on screen (none: it is not; this never makes
  // one).
  shown(id) {
    const p = this.panels.get(id);
    return p === undefined ? none() : some(p);
  }

  // The panels in `place`, in the order they were made.
  /** method placed(place: Place) => Panel[] */
  placed(place) { return [...this.panels.values()].filter((p) => p.place === place); }

  // Whether `place` holds a panel (an empty place is hidden).
  /** method docked(place: Place) => Boolean */
  docked(place) { return this.placed(place).length > 0; }

  // Show the sidebar or hide it.
  /** method showSidebar(on: Boolean) => Undefined */
  showSidebar(on) {
    this.sidebarShown = on;
    this.chrome.mark();
    this.editor.redraw();
  }

  // A context menu of MenuItems (menu.js) at {x, y}; it has the keyboard
  // until it closes. One menu is open at a time.
  menu(items, at) {
    this.layer.show(items, anchorAt(at.x, at.y), PLAIN, menuSpec((_e) => false, null, null), false);
  }

  // The menu open, closed.
  closeMenu() { this.layer.close(); }

  // A list's row: its height and the step between rows, as the skin sets it
  // (`--ui-row-h` on <html>, style.css).
  /** method rowHeight() => Number */
  rowHeight() { return parseFloat(getComputedStyle(document.documentElement).getPropertyValue("--ui-row-h")); }

  // A menu dropping from `d.box` (a button, or the joined group it is in):
  // under it, at least as wide, and drawn as one shape with it (the
  // panel draws the group open until `closed()`). Under a box (`d.field`),
  // the menu is that box's list of values, drawn as the box is: each value
  // starting where the box's text does. A press on the group itself is
  // its own (it closes the menu, as the panel sees it), not a press
  // outside the menu.
  /** method drop(items: MenuItem[], d: DropFrom, closed: () => Undefined) => Undefined */
  drop(items, d, closed) {
    const r = d.box;
    // Where a box's text starts: its edge, then its border and padding (a
    // skin with a wider frame says its own in `--field-inset`).
    const inset = parseFloat(getComputedStyle(document.documentElement).getPropertyValue("--field-inset")) || FIELD_INSET;
    const look = { cls: d.field ? "attached of-field" : "attached", minWidth: r.width, joint: [r], fieldText: d.field ? [r.left + inset] : [] };
    // A group in the window's right half drops its menu ending at its right edge.
    this.layer.show(items, anchorBelow(r, r.left + r.width / 2 > innerWidth / 2), look, menuSpec((e) => inBox(r, e.clientX, e.clientY), null, closed), false);
  }

  // Show `shown` in the dock (a list of at most one panel; none: none).
  /** method dockShow(shown: Panel[]) => Undefined */
  dockShow(shown) {
    this.activeDock = shown;
    this.chrome.mark();
    this.editor.redraw();
  }

  // The panels in `place`, drawn into it by the page. The bottom dock has
  // its panels' tabs over the one shown (the others are kept, hidden, as
  // they were).
  /** method dock(b: Builder, place: Place) => Undefined */
  dock(b, place) {
    if (place !== "bottom") {
      for (const p of this.placed(place)) p.view(b, true);
      return;
    }
    b.open("div", "dock-tabs", "dock-tabs");
    for (const p of this.placed("bottom")) {
      b.open("div", p.id, "tab" + (this.activeDock.includes(p) ? " active" : ""));
      b.text(p.title);
      b.on("mousedown", (e) => { e.preventDefault(); this.dockShow([p]); p.focusFirst(); });
      b.leaf("span", "x", "x", "×");
      b.on("mousedown", (e) => { e.preventDefault(); e.stopPropagation(); p.close(); });
      b.close();
    }
    b.close();
    b.open("div", "dock-body", "dock-body");
    for (const p of this.placed("bottom")) p.view(b, this.activeDock.includes(p));
    b.close();
  }

  // The dialogs, each over a backdrop that closes it when pressed.
  /** method dialogs(b: Builder) => Undefined */
  dialogs(b) {
    for (const p of this.placed("dialog")) {
      b.open("div", `dialog-${p.id}`, "backdrop");
      // A press on the backdrop, not one that reached it from the panel.
      b.on("mousedown", (e) => { if (e.timeStamp !== this.pressedIn) p.close(); });
      p.view(b, true);
      b.close();
    }
  }
}

// Whether (x, y) is in `r`.
/** function inBox(r: DOMRect, x: Number, y: Number) => Boolean */
function inBox(r, x, y) { return x >= r.left && x < r.right && y >= r.top && y < r.bottom; }

// The box of the element listening for `e` (its `target…` facts).
// A list's state, by key: its selection, its scroll and height (as the
// list last said), where a dragged row would drop (a list of at most
// one: none, no drag), and the drawing its selection was taken from.
/** type ListState = {
 *   sel: Number,
 *   scroll: Number,
 *   height: Number,
 *   drop: DropTarget[],
 *   dragging: Boolean,
 *   from: Rows | Null,
 * } */
/** function noLists() => Map<String, ListState> */
function noLists() { return new Map(); }
/** function noExpanded() => Map<String, Map<String, Boolean>> */
function noExpanded() { return new Map(); }
/** function noMovers() => Map<String, (Number, Ev) => Undefined> */
function noMovers() { return new Map(); }
/** function noTree() => UINode[] */
function noTree() { return []; }
// A tree's folders opened or closed by hand (true: open), by id.
/** function noToggled() => Map<String, Boolean> */
function noToggled() { return new Map(); }
// The joined groups' boxes as last pressed, by the group's path.
/** function noGroups() => Map<String, DOMRect> */
function noGroups() { return new Map(); }

// What a panel's view asks of its panel: a menu dropping from a box
// (`closed` when it closes), and that menu closed.
/** type ViewHost = {
 *   drop: (MenuItem[], DropFrom, () => Undefined) => Undefined,
 *   closeMenu: () => Undefined,
 *   rowHeight: () => Number,
 * } */
// A menu's box to drop from, and whether it is a box's list of values.
/** type DropFrom = {box: DOMRect, field: Boolean} */
// A joined group a control is in (a list of at most one): its path, and
// whether it holds a box.
/** type Joined = {path: String, field: Boolean} */

// A button in a panel's head, before its close.
/** type PanelAction = {icon: String, title: String, run: () => Undefined} */

class Panel {
  /** method constructor(
   *   kit: UIKit,
   *   id: String,
   *   title: String,
   *   place: Place,
   *   onClose: (() => Undefined) | Null,
   * ) => Undefined */
  constructor(kit, id, title, place, onClose) {
    this.kit = kit;
    this.id = id;
    this.title = title;
    this.place = place;
    this.onClose = onClose;
    // Its head's buttons, its own keys (a part's, before Escape's: one
    // that answers true has taken the key), and a
    // focus asked for the panel itself (it has no control to take it).
    /** this.headActions: PanelAction[] */
    this.headActions = [];
    /** this.keys: ((Ev) => Boolean)[] */
    this.keys = [];
    this.focusSelf = false;
    // Whether the keyboard is in the panel.
    this.holdsFocus = false;
    // Its contents, drawn by the page.
    this.contents = new PanelView({ drop: (items, d, closed) => { kit.drop(items, d, closed); }, closeMenu: () => { kit.closeMenu(); }, rowHeight: () => kit.rowHeight() });
    this.contents.drawnBy(kit.chrome);
  }

  // The panel, `shown` or kept hidden as it is (a dock's panel behind
  // another's tab).
  /** method view(b: Builder, shown: Boolean) => Undefined */
  view(b, shown) {
    const place = this.place;
    b.open("div", this.id, `panel panel-${place}`);
    b.attr("tabindex", "-1");
    if (place === "bottom") b.style("display", shown ? "flex" : "none");
    if (this.focusSelf) {
      this.focusSelf = false;
      b.prop("focus", "true");
      this.kit.chrome.once();
    }
    // Escape closes a dialog or a bar; from a docked panel it goes back to
    // the editor, leaving the panel where it is.
    b.on("mousedown", (e) => { this.kit.pressedIn = e.timeStamp; });
    b.on("focusin", (_e) => { this.holdsFocus = true; });
    b.on("focusout", (_e) => { this.holdsFocus = false; });
    b.on("keydown", (e) => {
      if (this.keys.some((k) => k(e))) return;
      if (e.key !== "Escape") return;
      e.preventDefault();
      e.stopPropagation();
      if (place === "dialog" || place === "bar") this.close();
      else this.kit.editor.focus();
    });
    if (place === "sidebar" || place === "left" || place === "right" || place === "dialog") {
      b.open("div", "head", "panel-head");
      b.leaf("span", "t", "t", this.title);
      if (this.headActions.length > 0) {
        b.open("span", "actions", "panel-actions");
        for (const a of this.headActions) {
          b.leaf("button", a.title, "panel-action", a.icon);
          b.attr("title", a.title);
          b.attr("tabindex", "-1");
          b.on("mousedown", (e) => { e.preventDefault(); });
          b.on("click", (_e) => { a.run(); });
        }
        b.close();
      }
      b.leaf("span", "x", "x", "×");
      b.attr("title", "Close");
      b.on("mousedown", (e) => { e.preventDefault(); this.close(); });
      b.close();
    }
    b.open("div", "body", "panel-body");
    this.contents.view(b);
    b.close();
    b.close();
  }

  show() {
    if (this.place === "bottom") this.kit.dockShow([this]);
    this.kit.editor.placeShown(this.place);
    this.kit.chrome.mark();
    this.kit.editor.redraw();
  }

  close() {
    this.kit.panels.delete(this.id);
    if (this.place === "bottom") {
      this.kit.dockShow(this.kit.placed("bottom").slice(0, 1));
    }
    for (const f of listOf(this.onClose)) f();
    this.kit.chrome.mark();
    this.kit.editor.focus();
    this.kit.editor.redraw();
  }

  get open() { return this.kit.panels.get(this.id) === this; }
  // Open, and in no hidden part of the page (a hidden sidebar).
  get visible() { return this.open && (this.place !== "sidebar" || this.kit.sidebarShown); }

  // Buttons in the panel's head, before its close: [{icon, title, run}].
  /** method actions(list: PanelAction[]) => Undefined */
  actions(list) {
    this.headActions = list;
    this.kit.chrome.mark();
  }

  // A part's own keys pressed in the panel (before Escape's): `f` answers
  // whether it took the key.
  /** method onKey(f: (Ev) => Boolean) => Undefined */
  onKey(f) { this.keys.push(f); }

  // The keyboard to the control keyed `key`, or to the first control (the
  // panel itself when it has none).
  focus(key) { this.contents.focus(key); }
  focusFirst() {
    const first = firstControl(this.contents.shownTree);
    if (first.length === 0) {
      this.focusSelf = true;
      this.kit.chrome.flush();
    }
    for (const key of first) this.contents.focus(key);
  }

  render(tree) { this.contents.render(tree); }
}

// A panel's contents: the tree of elements it was last given, drawn by the
// tree library (../tree) onto a backend, and the state of its controls by
// key: lists' selection and scroll, trees' expanded nodes, the menu open
// from a button.
export class PanelView {
  /** method constructor(host: ViewHost) => Undefined */
  constructor(host) {
    this.host = host;
    this.lists = noLists();
    this.movers = noMovers();
    this.expanded = noExpanded();
    this.groups = noGroups();
    this.shownTree = noTree(); // the tree shown: a list of at most one
    // The keyed control to focus on the next flush (a list of at most
    // one), and the group (or button) whose menu is open.
    /** this.focusOn: String[] */
    this.focusOn = [];
    /** this.dropped: String[] */
    this.dropped = [];
    // Lists whose selection is to be scrolled into view on the next flush.
    /** this.reveal: String[] */
    this.reveal = [];
    // What draws it: a tree of its own (`attach`), or the page's, which
    // draws it in its panel (`drawnBy`); a list of at most one.
    /** this.drawn: Chrome[] */
    this.drawn = [];
  }

  // Draw it on `backend` from now on, a tree of its own.
  /** method attach(backend: Backend) => Undefined */
  attach(backend) {
    const c = new Chrome();
    c.attach(backend, (b) => { this.view(b); });
    this.drawn = [c];
  }

  // Drawn by `chrome` (which calls `view`) from now on.
  /** method drawnBy(chrome: Chrome) => Undefined */
  drawnBy(chrome) { this.drawn = [chrome]; }

  render(tree) {
    this.shownTree = [tree];
    this.flush();
  }

  // Draw now. (A one-time property, `focus` or `scrollTop`, acts when it
  // changes, so a frame that described one is drawn again without it: see
  // Chrome.once.)
  flush() {
    for (const c of this.drawn) c.flush();
  }

  // Draw on the next frame.
  mark() {
    for (const c of this.drawn) c.mark();
  }

  // The frame being drawn described a one-time property.
  once() {
    for (const c of this.drawn) c.once();
  }

  // The keyboard to the control keyed `key`.
  focus(key) {
    this.focusOn = [key];
    this.flush();
  }

  /** method view(b: Builder) => Undefined */
  view(b) {
    for (const n of this.shownTree) this.build(b, n, []);
    // A focus asked for a key no longer drawn is dropped.
    this.focusOn = [];
    this.reveal = [];
  }

  // `key`'s focus, if it was asked for.
  /** method focusing(b: Builder, key: String) => Undefined */
  focusing(b, key) {
    if (!this.focusOn.includes(key)) return;
    b.prop("focus", "true");
    this.once();
  }

  /** method build(b: Builder, n: UINode, group: Joined[]) => Undefined */
  build(b, n, group) {
    if (n.kind === "row" || n.kind === "col") {
      const cls = (n.kind === "row" ? "ui-row" : "ui-col") + classes(n.props.class);
      // A joined group (`ui-joined`): its controls drawn as one shape, a
      // menu from one of them dropping from all of it.
      const joined = n.kind === "row" && n.props.class.split(" ").includes("ui-joined");
      const g = groupKey(n);
      b.open("div", n.props.key, cls + (joined && this.dropped.includes(g) ? " open" : ""));
      if (joined) {
        // Its box, as it is pressed (before the press's click on a control
        // in it opens a menu).
        b.on("mousedown", (e) => { this.groups.set(g, boxOf(e)); });
        const field = n.children.some((c) => c.kind === "input");
        for (const c of n.children) this.build(b, c, [{ path: g, field }]);
      } else for (const c of n.children) this.build(b, c, group);
      b.close();
      return;
    }
    if (n.kind === "spacer") { b.leaf("div", "", "ui-spacer", ""); return; }
    if (n.kind === "text") { textNode(b, n.props, n.text); return; }
    if (n.kind === "twisty") {
      b.leaf("span", "", `ui-twisty ${n.state}`, n.state === "open" ? "▾" : n.state === "closed" ? "▸" : "");
      b.style("--depth", String(n.depth));
      return;
    }
    if (n.kind === "prose") {
      b.open("div", "", `ui-prose md${n.props.class === "" ? "" : ` ${n.props.class}`}`);
      proseView(b, n.md);
      b.close();
      return;
    }
    if (n.kind === "button") { this.button(b, n.props, n.label, group); return; }
    if (n.kind === "toggle") {
      const p = n.props;
      b.leaf("button", p.key, "ui-toggle" + (p.on ? " on" : ""), n.label);
      b.attr("data-key", p.key);
      titled(b, p.title);
      b.on("click", (_e) => { p.onChange(!p.on); });
      this.focusing(b, p.key);
      return;
    }
    if (n.kind === "checkbox") {
      const p = n.props;
      b.open("label", p.key, "ui-check" + (p.disabled ? " disabled" : ""));
      titled(b, p.title);
      b.leaf("input", "box", "", "");
      b.attr("type", "checkbox");
      b.attr("data-key", p.key);
      b.prop("checked", String(p.checked));
      b.prop("disabled", String(p.disabled));
      b.on("change", (e) => { p.onChange(e.checked); });
      this.focusing(b, p.key);
      b.leaf("span", "label", "", n.label);
      b.close();
      return;
    }
    if (n.kind === "input") { this.input(b, n.props); return; }
    if (n.kind === "textarea") {
      const p = n.props;
      b.leaf("textarea", p.key, "ui-textarea", "");
      b.attr("data-key", p.key);
      b.attr("rows", String(p.rows));
      if (p.placeholder !== "") b.attr("placeholder", p.placeholder);
      b.prop("value", p.value);
      b.on("input", (e) => { p.onInput(e.value); });
      b.on("keydown", (e) => { if (p.onKey(e)) e.preventDefault(); });
      this.focusing(b, p.key);
      return;
    }
    if (n.kind === "select") {
      const p = n.props;
      b.open("select", p.key, "ui-select");
      b.attr("data-key", p.key);
      p.labels.forEach((label, i) => {
        b.leaf("option", String(i), "", label);
        b.attr("value", String(i));
      });
      // The select's own, after its options (so they apply to it, and its
      // value finds its option).
      b.close();
      b.prop("value", String(p.selected));
      b.on("change", (e) => { p.choose(Number(e.value)); });
      this.focusing(b, p.key);
      return;
    }
    if (n.kind === "list") { this.list(b, n.rows); return; }
    this.treeView(b, n.key, n.nodes, n.none);
  }

  /** method button(b: Builder, p: ButtonProps, label: String, group: Joined[]) => Undefined */
  button(b, p, label, group) {
    // A `field` button is part of a box beside it (a ▾ for its values):
    // drawn as the box is, not as a button.
    b.leaf("button", "", p.field ? "ui-field-button" : "ui-button" + (p.primary ? " primary" : ""), label);
    b.prop("disabled", String(p.disabled));
    titled(b, p.title);
    b.on("click", (e) => {
      p.onClick(e);
      for (const items of p.menu) this.dropFrom(items(), e, `button:${label}`, group);
    });
  }

  // A button's menu (pressed by `e`; `own`: the button's key), dropping
  // from its group (or from it, in none); a second press on it closes the
  // menu instead.
  /** method dropFrom(items: MenuItem[], e: Ev, own: String, group: Joined[]) => Undefined */
  dropFrom(items, e, own, group) {
    const key = group.map((g) => g.path).at(0) ?? own;
    if (this.dropped.includes(key)) { this.host.closeMenu(); return; }
    const box = group.flatMap((g) => found(this.groups.get(g.path))).at(0) ?? boxOf(e);
    this.dropped = [key];
    this.flush();
    this.host.drop(items, { box, field: group.some((g) => g.field) }, () => {
      this.dropped = this.dropped.filter((d) => d !== key);
      this.flush();
    });
  }

  /** method input(b: Builder, p: InputProps) => Undefined */
  input(b, p) {
    b.leaf("input", p.key, "ui-input", "");
    b.attr("data-key", p.key);
    if (p.placeholder !== "") b.attr("placeholder", p.placeholder);
    b.attr("spellcheck", "false");
    if (p.grow) b.style("flex", "1 1 0");
    b.prop("value", p.value);
    b.on("input", (e) => { p.onInput(e.value); });
    b.on("keydown", (e) => {
      if (p.onKey(e)) { e.preventDefault(); return; }
      if (e.key === "Enter") { e.preventDefault(); p.onEnter(e.value, e); }
      if (e.key === "ArrowDown" || e.key === "ArrowUp") {
        for (const key of p.list) { e.preventDefault(); this.listMove(key, e.key === "ArrowDown" ? 1 : -1, e); }
      }
    });
    this.focusing(b, p.key);
  }

  // A virtualised list: only the rows in sight are drawn. Its selection and
  // scroll are kept by key.
  /** method list(b: Builder, r: Rows) => Undefined */
  list(b, r) {
    const rowH = this.host.rowHeight();
    const key = r.key;
    const n = r.count;
    /** const fresh: ListState */
    const fresh = { sel: 0, scroll: 0, height: 0, drop: [], dragging: false, from: null };
    const st = this.lists.get(key) ?? fresh;
    this.lists.set(key, st);
    // A selection the plugin moves (the explorer following the active file)
    // is taken, and scrolled into view, as the plugin draws the list. A
    // frame drawn again from the same drawing (a press on a row, a key, a
    // scroll), before the plugin has drawn the row pressed as selected,
    // keeps the row pressed and the scroll: else the list would jump back
    // to the row selected before, and the press's click be lost.
    if (st.from !== r) {
      st.from = r;
      if (r.selected.some((s) => s !== st.sel)) this.reveal.push(key);
      for (const s of r.selected) st.sel = s;
    }
    st.sel = Math.max(0, Math.min(n - 1, st.sel));
    // A header is not selected: the first row past it is.
    while (st.sel < n - 1 && r.header(st.sel)) st.sel++;
    // The rows that fit (before the list has said its height: a guess).
    const height = st.height > 0 ? st.height : 300;
    const page = Math.max(1, Math.floor(height / rowH));
    // In a tree, as many rows as the selected row has ancestors may be
    // pinned over the top: the selection is shown under them.
    if (this.reveal.includes(key)) {
      const top = st.sel * rowH;
      const pin = r.depth.filter((_d) => st.sel < n).map((depth) => depth(st.sel) * rowH).reduce((a, x) => a + x, 0);
      if (top - pin < st.scroll) st.scroll = Math.max(0, top - pin);
      else if (top + rowH > st.scroll + height) st.scroll = top + rowH - height;
    }
    b.open("div", key, "ui-list" + classes(r.class) + (st.dragging ? " dragging" : "") + (st.drop.some((t) => t.onto.length === 0) ? " drop-target" : ""));
    b.attr("tabindex", "0");
    b.attr("data-key", key);
    if (this.reveal.includes(key)) { b.prop("scrollTop", String(st.scroll)); this.once(); }
    this.focusing(b, key);
    b.on("resize", (e) => { st.height = e.targetHeight; this.mark(); });
    b.on("scroll", (e) => { st.scroll = e.scrollTop; this.mark(); });
    // The point under the selected row, for a menu the keys open.
    const below = (e) => ({ x: e.targetLeft + 12, y: e.targetTop + (st.sel + 1) * rowH - st.scroll });
    b.on("keydown", (e) => {
      if (e.key === "ArrowDown" || e.key === "ArrowUp") { e.preventDefault(); this.listMove(key, e.key === "ArrowDown" ? 1 : -1, e); }
      else if (e.key === "PageDown" || e.key === "PageUp") { e.preventDefault(); this.listMove(key, (e.key === "PageDown" ? 1 : -1) * page, e); }
      else if (e.key === "Enter") { e.preventDefault(); if (n > 0) r.onActivate(st.sel, "key", e); }
      else r.onKey(e, st.sel, below(e));
    });
    this.movers.set(key, (d, e) => {
      // Past header rows, the way it moves; none but headers that way: it
      // stays.
      let i = Math.max(0, Math.min(n - 1, st.sel + d));
      while (i >= 0 && i < n && r.header(i)) i += Math.sign(d);
      if (i >= 0 && i < n) st.sel = i;
      this.reveal.push(key);
      this.flush();
      if (n > 0) r.onSelect(st.sel, "key", e);
    });
    b.open("div", "inner", "ui-list-inner");
    b.style("height", `${n * rowH}px`);
    const first = Math.max(0, Math.floor(st.scroll / rowH) - 5);
    const last = Math.min(n, first + page + 10);
    for (let i = first; i < last; i++) this.listRow(b, r, st, i, `r${i}`, i * rowH, "", () => {});
    // Pinned rows go over the rows they cover. A press on one scrolls
    // its folder back to where it is (under the rows pinned above it).
    const chain = r.depth.flatMap((depth) => pinnedAt(depth, n, Math.floor(st.scroll / rowH)));
    chain.forEach((i, k) => {
      this.listRow(b, r, st, i, `pin${k}`, st.scroll + k * rowH, " sticky" + (k === chain.length - 1 ? " last" : ""), () => {
        st.scroll = (i - k) * rowH;
        this.reveal.push(key);
      });
    });
    b.close();
    b.close();
  }

  // Row `i` of a list, keyed `rowKey`, at `at` px; `jump` runs first when
  // it is pressed.
  /** method listRow(
   *   b: Builder,
   *   r: Rows,
   *   st: ListState,
   *   i: Number,
   *   rowKey: String,
   *   at: Number,
   *   cls: String,
   *   jump: () => Undefined,
   * ) => Undefined */
  listRow(b, r, st, i, rowKey, at, cls, jump) {
    const onto = st.drop.some((t) => t.onto.includes(i));
    b.open("div", rowKey, "ui-list-row" + (i === st.sel ? " sel" : "") + (r.marked(i) ? " marked" : "") + (r.header(i) ? " header" : "") + (onto ? " drop-target" : "") + cls);
    b.style("top", `${at}px`);
    b.on("mousedown", (e) => {
      jump();
      e.preventDefault();
      st.sel = i;
      this.focusOn = [r.key];
      this.flush();
      r.onSelect(i, "mouse", e);
      if (e.button === 0) for (const d of r.drop) this.dragFrom(r, st, e, i, at, d);
    });
    b.on("dblclick", (e) => { r.onActivate(i, "double", e); });
    b.on("contextmenu", (e) => {
      e.preventDefault();
      st.sel = i;
      this.flush();
      r.onContext(i, { x: e.clientX, y: e.clientY });
    });
    if (r.activateOnClick) b.on("click", (e) => { if (e.detail <= 1) r.onActivate(i, "click", e); });
    this.build(b, r.row(i), []);
    b.close();
  }

  // Dragging row `i` (pressed by `e`, its row drawn `at` px down the
  // list): past a few pixels it drags; the row under the pointer that
  // `canDrop` accepts (or the empty space below the rows: the list itself,
  // onto none) is marked `.drop-target`; letting go there drops. Where the
  // pointer is, is found from the list's own layout: the row pressed says
  // where the list's rows start.
  /** method dragFrom(
   *   r: Rows,
   *   st: ListState,
   *   e: Ev,
   *   i: Number,
   *   at: Number,
   *   d: RowDrop,
   * ) => Undefined */
  dragFrom(r, st, e, i, at, d) {
    const rowH = this.host.rowHeight();
    const x0 = e.clientX, y0 = e.clientY;
    const left = e.targetLeft, right = e.targetLeft + e.targetWidth;
    // The list's top on screen: the row's, less how far down the list it is.
    const top = e.targetTop - (at - st.scroll);
    const height = st.height;
    let dragging = false;
    const under = (x, y) => {
      if (x < left || x >= right || y < top || y >= top + height) return [];
      const n = r.count;
      const chain = r.depth.flatMap((depth) => pinnedAt(depth, n, Math.floor(st.scroll / rowH)));
      const k = Math.floor((y - top) / rowH);
      const row = k < chain.length ? chain.slice(k, k + 1) : [Math.floor((y - top + st.scroll) / rowH)].filter((j) => j < n);
      return [{ onto: row }];
    };
    drag(e, (m) => {
      if (!dragging && Math.hypot(m.clientX - x0, m.clientY - y0) < 5) return;
      dragging = true;
      st.dragging = true;
      st.drop = under(m.clientX, m.clientY).filter((t) => d.canDrop(i, t.onto));
      this.flush();
    }, (_u) => {
      const dropped = dragging ? st.drop : [];
      st.dragging = false;
      st.drop = [];
      this.flush();
      for (const t of dropped) d.onDrop(i, t.onto);
    });
  }

  // Move a list's selection `d` rows (the key `e` that moved it).
  /** method listMove(key: String, d: Number, e: Ev) => Undefined */
  listMove(key, d, e) {
    for (const move of found(this.movers.get(key))) move(d, e);
  }

  // A tree: its open folders' children shown under them; which are open is
  // kept by id: a folder opened or closed by hand stays so, else it is as
  // its node says (`open`).
  /** method treeView(
   *   b: Builder,
   *   key: String,
   *   nodes: Branch[],
   *   none: (Ev, Point) => Undefined,
   * ) => Undefined */
  treeView(b, key, nodes, none) {
    const toggled = this.expanded.get(key) ?? noToggled();
    this.expanded.set(key, toggled);
    const shown = treeRows(nodes, toggled, 0);
    this.list(b, rowsOf({
      ...listProps(key, shown, (t, _i) => row({ ...BOX, class: "ui-tree-row" }, [
        twisty(t.depth, t.b.leaf ? "leaf" : t.isOpen ? "open" : "closed"),
        t.b.label,
      ])),
      depth: [(t) => t.depth],
      activateOnClick: true,
      onActivate: (t, _i, how, _e) => {
        if (t.b.leaf) { t.b.activate(); return; }
        // A folder opens or closes on its first click.
        if (how === "double") return;
        toggled.set(t.b.id, !t.isOpen);
        this.focus(key);
      },
      onSelect: (t, _i, _how, _e) => { t.b.select(); },
      onKey: (e, sel, _i, at) => { if (sel.length === 0) none(e, at); for (const t of sel) t.b.key(e, at); },
      onContext: (t, _i, at) => { t.b.context(at); },
    }));
  }
}

// A joined group's key: its controls' keys (or kinds), so that the group
// is the same one from render to render.
/** function groupKey(n: UINode) => String */
function groupKey(n) {
  if (n.kind !== "row") return "";
  return n.children.map((c) => (c.kind === "input" || c.kind === "textarea" || c.kind === "toggle" || c.kind === "checkbox" ? c.props.key : c.kind === "button" ? c.label : c.kind)).join("|");
}

// The key of the first control in `nodes` (a list of at most one).
/** function firstControl(nodes: UINode[]) => String[] */
function firstControl(nodes) {
  for (const n of nodes) {
    const keys = n.kind === "row" || n.kind === "col" ? firstControl(n.children)
      : n.kind === "input" || n.kind === "textarea" || n.kind === "toggle" || n.kind === "checkbox" || n.kind === "select" ? [n.props.key]
      : n.kind === "list" ? [n.rows.key]
      : n.kind === "tree" ? [n.key] : [];
    if (keys.length > 0) return keys;
  }
  return [];
}

// Where a dragged row would drop: onto a row, or (none) below the rows.
/** type DropTarget = {onto: Number[]} */
// A tree's row: its node, how deep, and whether it is open.
/** type TreeRow = {b: Branch, depth: Number, isOpen: Boolean} */

// The rows of `nodes` at `depth`, each open folder's children under it.
// (`toggled`: the folders opened or closed by hand.)
/** function treeRows(nodes: Branch[], toggled: Map<String, Boolean>, depth: Number) => TreeRow[] */
function treeRows(nodes, toggled, depth) {
  return nodes.flatMap((b) => {
    const isOpen = !b.leaf && (toggled.get(b.id) ?? b.open);
    return [{ b, depth, isOpen }, ...(isOpen ? treeRows(b.children, toggled, depth + 1) : [])];
  });
}

// The rows pinned over a tree list scrolled to row `top` (of `n`, each
// `depth(i)` deep): the folders holding the row just under the pinned
// ones, outermost first.
/** function pinnedAt(depth: (Number) => Number, n: Number, top: Number) => Number[] */
function pinnedAt(depth, n, top) {
  /** let chain: Number[] */
  let chain = [];
  for (let guard = 0; guard < 64; guard++) {
    const i = top + chain.length;
    if (i >= n) break;
    const a = ancestorsOf(depth, i);
    if (a.length <= chain.length) break;
    chain = a.slice(0, chain.length + 1);
  }
  return chain;
}
// The rows of the folders holding row `i`, outermost first.
/** function ancestorsOf(depth: (Number) => Number, i: Number) => Number[] */
function ancestorsOf(depth, i) {
  /** const out: Number[] */
  const out = [];
  let d = depth(i);
  for (let k = i - 1; k >= 0 && d > 0; k--) {
    const dk = depth(k);
    if (dk < d) { out.unshift(k); d = dk; }
  }
  return out;
}

// The classes `cls` (space-separated) to add to a node's own.
/** function classes(cls: String) => String */
function classes(cls) {
  return cls.split(" ").filter((c) => c !== "").map((c) => ` ${c}`).join("");
}

// A title (none when empty).
/** function titled(b: Builder, title: String) => Undefined */
function titled(b, title) { if (title !== "") b.attr("title", title); }

/** function textNode(b: Builder, p: TextProps, s: String) => Undefined */
function textNode(b, p, s) {
  b.leaf("span", "", "ui-text" + (p.dim ? " dim" : "") + (p.mono ? " mono" : "") + (p.bold ? " bold" : "") + classes(p.class), s);
  // A theme key ("syntax.type") or a CSS colour.
  for (const c of p.color) b.style("color", color(c) ?? c);
  titled(b, p.title);
}
