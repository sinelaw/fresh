// The page's chrome: one tree (../tree) mounted on #app draws it from its
// parts' state — the top bar and its menus, the docks and the sidebar round
// the editor, the editor's splits and their tabs, the status bar, the prompt
// and what floats over them (menus, dialogs, the popup).
//
// Text rows are not the tree's: an editor's rows, a compose document and a
// terminal's screen are HTML their owners write, in elements they make and
// the page places (`b.place`). Everything else is described here, from state,
// on every frame something changed.
//
// A part that changed what it shows calls `mark()` (once a frame at most, as
// many calls as it likes); `flush()` draws now. A view that described a
// one-time property (a focus, a scroll) calls `once()`, and the frame is
// drawn again at once without it, so the next request is a change again.

import { mount } from "../tree/tree.js";
import { sashView, clamp } from "./sash.js";
import { found } from "./maybe.js";

export class Chrome {
  constructor() {
    // The tree, and its backend's frame (lists of at most one: none before
    // `attach`).
    /** this.ui: Ui[] */
    this.ui = [];
    /** this.frames: ((() => Undefined) => Undefined)[] */
    this.frames = [];
    this.queued = false;
    this.again = false;
  }

  // Draw `view` on `backend` from now on.
  /** method attach(backend: Backend, view: (Builder) => Undefined) => Undefined */
  attach(backend, view) {
    this.ui = [mount(backend, view)];
    this.frames = [backend.frame];
  }

  // Draw on the next frame.
  mark() {
    if (this.queued) return;
    for (const frame of this.frames) {
      this.queued = true;
      frame(() => { this.flush(); });
    }
  }

  // Draw now.
  flush() {
    this.queued = false;
    for (const ui of this.ui) {
      ui.flush();
      if (this.again) {
        this.again = false;
        ui.flush();
      }
    }
  }

  // The frame being drawn described a one-time property.
  once() { this.again = true; }
}

// The top bar's workspace name: its text and tooltip, and what a click on
// it does.
/** type TopTitle = {text: String, title: String, open: () => Undefined} */
// The skin button: the skin's name, its tooltip, and picking another.
/** type SkinButton = {label: String, title: String, pick: () => Undefined} */
// What the page is drawn from: each part's view of its own, and the facts
// the page itself lays out by (the parts' sizes, remembered).
/** type PageParts = {
 *   menubar: (Builder) => Undefined,
 *   title: () => TopTitle,
 *   hint: () => String,
 *   skin: () => SkinButton,
 *   docked: (String) => Boolean,
 *   dock: (Builder, String) => Undefined,
 *   sidebarPinned: () => Boolean,
 *   narrow: () => Boolean,
 *   drawerOpen: () => Boolean,
 *   setDrawer: (Boolean) => Undefined,
 *   sections: (Builder) => Undefined,
 *   sectionsShown: () => Boolean,
 *   editorArea: (Builder) => Undefined,
 *   status: (Builder) => Undefined,
 *   notices: (Builder) => Undefined,
 *   overlays: (Builder) => Undefined,
 *   input: DomNode,
 *   sizes: () => Dict<Number>,
 *   setSize: (String, Number[]) => Undefined,
 * } */

// The resizable parts beside the editor: the column before the sidebar, the
// sidebar, the right dock and the bottom dock; which way each one's sash
// moves, the way that grows it, its least size, the box it sits in and the
// most of that box it takes.
/** type Resizable = {
 *   name: String,
 *   axis: String,
 *   dir: Number,
 *   min: Number,
 *   box: String,
 *   most: Number,
 * } */
/** const LEFT: Resizable */
const LEFT = { name: "left", axis: "x", dir: 1, min: 160, box: "main", most: 0.4 };
/** const SIDEBAR: Resizable */
const SIDEBAR = { name: "sidebar", axis: "x", dir: 1, min: 120, box: "main", most: 0.5 };
/** const RIGHT: Resizable */
const RIGHT = { name: "right", axis: "x", dir: -1, min: 160, box: "center", most: 0.6 };
/** const DOCK: Resizable */
const DOCK = { name: "dock", axis: "y", dir: -1, min: 80, box: "work", most: 0.8 };

// The sizes the page's parts were last laid out at, in px (by the part's
// name; "main", "center" and "work": the boxes they sit in), from their resizes: what
// a sash's drag starts from.
/** const measured: Map<String, Number> */
const measured = new Map();

// The size a resize says, along `axis`.
/** function along(e: Ev, axis: String) => Number */
function along(e, axis) { return axis === "x" ? e.targetWidth : e.targetHeight; }

// The columns beside the editor (the left dock, the sidebar, the right
// dock): each pinned in the page's row, beside the editor, or held in the
// drawer, over it; or neither, with nothing in it. A column with something
// in it is pinned when the window has room for it (narrow.js) and, the
// sidebar, while it is on (the explorer's toggle); else it is the drawer's,
// which the top bar's ☰ opens. So on a phone every column is a drawer, and
// on a desktop the sidebar is one while it is off.
/** type Columns = {left: String, sidebar: String, right: String} */
/** function columnsOf(p: PageParts) => Columns */
function columnsOf(p) {
  const wide = !p.narrow();
  const at = (has, pinned) => (!has ? "hidden" : pinned ? "" : "drawer");
  return {
    left: at(p.docked("left"), wide),
    // It holds a panel or a plugin's section: closing its last one (the
    // explorer's toggle) leaves nothing to show, as the docks do.
    sidebar: at(p.docked("sidebar") || p.sectionsShown(), wide && p.sidebarPinned()),
    right: at(p.docked("right"), wide),
  };
}

// Whether the drawer has anything in it (the ☰ shows while it has).
/** function drawerHolds(c: Columns) => Boolean */
function drawerHolds(c) { return [c.left, c.sidebar, c.right].includes("drawer"); }

// A column's class: pinned (none), hidden, or the drawer's — shown over the
// editor while the drawer is open (`open`), hidden while it is shut.
/** function columnClass(at: String, open: Boolean) => String */
function columnClass(at, open) { return at !== "drawer" ? at : open ? "drawer" : "hidden"; }

// The page.
/** function pageView(b: Builder, p: PageParts) => Undefined */
export function pageView(b, p) {
  const c = columnsOf(p);
  const open = p.drawerOpen() && drawerHolds(c);
  topbar(b, p, drawerHolds(c));
  b.open("div", "main", open ? "drawer-open" : "");
  b.attr("id", "main");
  b.on("resize", (e) => { measured.set("main", e.targetWidth); });
  // Escape in the drawer shuts it.
  if (open) b.on("keydown", (e) => { if (e.key === "Escape") p.setDrawer(false); });
  dockColumn(b, p, LEFT, "left-dock", columnClass(c.left, open), "left");
  dockSash(b, p, LEFT);
  b.open("aside", "sidebar", columnClass(c.sidebar, open));
  b.attr("id", "sidebar");
  sized(b, p, SIDEBAR);
  b.open("div", "side-panels", "");
  b.attr("id", "side-panels");
  p.dock(b, "sidebar");
  p.sections(b);
  b.close();
  b.close();
  dockSash(b, p, SIDEBAR);
  // Behind the open drawer, over the editor: a press on it shuts the drawer.
  if (open) {
    b.leaf("div", "drawer-scrim", "drawer-scrim", "");
    b.on("mousedown", (e) => { e.preventDefault(); p.setDrawer(false); });
  }
  b.open("section", "work", "");
  b.attr("id", "work");
  b.on("resize", (e) => { measured.set("work", e.targetHeight); });
  b.open("div", "bar", p.docked("bar") ? "" : "hidden");
  b.attr("id", "bar");
  p.dock(b, "bar");
  b.close();
  b.open("div", "center", "");
  b.attr("id", "center");
  b.on("resize", (e) => { measured.set("center", e.targetWidth); });
  p.editorArea(b);
  dockSash(b, p, RIGHT);
  dockColumn(b, p, RIGHT, "right-dock", columnClass(c.right, open), "right");
  b.close();
  dockSash(b, p, DOCK);
  b.open("div", "dock", p.docked("bottom") ? "" : "hidden");
  b.attr("id", "dock");
  sized(b, p, DOCK);
  p.dock(b, "bottom");
  b.close();
  // The plugins' notices, over the work area's bottom (so over the status
  // bar, as tall as the skin draws it).
  p.notices(b);
  b.close();
  b.close();
  b.open("footer", "status", "");
  b.attr("id", "status");
  p.status(b);
  b.close();
  p.overlays(b);
  b.place("input", p.input);
}

// The top bar: the drawer's ☰ (while it has something in it), the name, the
// menu bar, the workspace's name, what the keys are, and the skin button.
/** function topbar(b: Builder, p: PageParts, drawer: Boolean) => Undefined */
function topbar(b, p, drawer) {
  b.open("header", "topbar", "");
  b.attr("id", "topbar");
  if (drawer) {
    b.leaf("button", "drawer-btn", "", "☰");
    b.attr("id", "drawer-btn");
    b.attr("title", "Explorer and side panels");
    b.attr("aria-label", "Explorer and side panels");
    b.on("mousedown", (e) => { e.preventDefault(); p.setDrawer(!p.drawerOpen()); });
  }
  b.leaf("span", "brand", "brand", "Fresh");
  p.menubar(b);
  const t = p.title();
  b.leaf("span", "ws-name", "", t.text);
  b.attr("id", "ws-name");
  if (t.title !== "") b.attr("title", t.title);
  b.on("click", (_e) => { t.open(); });
  b.leaf("span", "hint", "hint", p.hint());
  const s = p.skin();
  b.leaf("button", "skin-btn", "", s.label);
  b.attr("id", "skin-btn");
  b.attr("title", s.title);
  b.on("click", (_e) => { s.pick(); });
  b.close();
}

// A column of panels beside the editor (`place`'s), hidden while it has none.
/** function dockColumn(
 *   b: Builder,
 *   p: PageParts,
 *   r: Resizable,
 *   id: String,
 *   cls: String,
 *   place: String,
 * ) => Undefined */
function dockColumn(b, p, r, id, cls, place) {
  b.open("aside", id, cls);
  b.attr("id", id);
  sized(b, p, r);
  p.dock(b, place);
  b.close();
}

// A resizable part's remembered size (none, or a narrow window: its
// stylesheet's), and its size as laid out.
/** function sized(b: Builder, p: PageParts, r: Resizable) => Undefined */
function sized(b, p, r) {
  for (const px of found(p.sizes()[r.name])) if (!p.narrow()) b.style(r.axis === "x" ? "width" : "height", `${px}px`);
  b.on("resize", (e) => { measured.set(r.name, along(e, r.axis)); });
}

// The sash after (or before) a resizable part: dragging it sizes the part
// (no smaller than its least, no more than its share of its container),
// remembered for the workspace; a double click puts its stylesheet's size
// back.
/** function dockSash(b: Builder, p: PageParts, r: Resizable) => Undefined */
function dockSash(b, p, r) {
  sashView(b, {
    key: `sash-${r.name}`,
    name: r.name,
    axis: r.axis,
    begin: () => ({ at: measured.get(r.name) ?? 0, max: (measured.get(r.box) ?? 0) * r.most }),
    drag: (c, d) => { p.setSize(r.name, [Math.round(clamp(c.at + r.dir * d, r.min, Math.max(r.min, c.max)))]); },
    end: () => {},
    reset: () => { p.setSize(r.name, []); },
  });
}
