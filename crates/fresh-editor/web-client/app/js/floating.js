// The editor's plugins' floating panels (`mountFloatingWidget`): a panel
// centred over the page, anchored at a cell of it (a context menu), or
// docked as the column at the page's left. The server lays each one out
// with the editor's own floating-panel code (`widget.mount` with `place:
// "floating"`, src/workspace_server/host/widgets.rs): where its box goes in
// the page, its frame, title and `[×]`, its keys and what Esc or a press
// outside it does. What is here is where its cells go: over the page at the
// corner the server gives (`at`, drawn by widgets.js), or in the left
// column; and the page's keyboard moved to it and away as the server says.
//
// As in the editor, a plugin has one centred (or anchored) panel and one
// dock at a time: mounting another in the same place takes the first one
// down, and a panel mounted under an id that is a sidebar section moves
// out of the sidebar.

import { WidgetPanel, WidgetPanels } from "./widgets.js";
import { Chrome } from "./chrome.js";
import { Sections } from "./sections.js";

// One floating panel: its plugin and id, its panel and the element it is
// drawn in, whether it is the dock (its slot; as the editor keeps a dock
// apart from a centred panel) and whether it sits in the left column now
// (`dock`/`center` move it, in its slot); its box in cells as last laid
// out; whether it holds the keyboard (as the server last said), and a
// focus asked for it, for its next frame.
/** type Float = {
 *   plugin: String,
 *   id: Number,
 *   panel: WidgetPanel,
 *   el: El,
 *   slotDock: Boolean,
 *   docked: Boolean,
 *   size: Number[],
 *   focused: Boolean,
 *   focusNext: Boolean,
 * } */

// What the floating panels ask of the page: the page itself, the widget
// panels, the sidebar's sections (an id moved out of it), a new element
// for a panel to be drawn in (by its id), the cell size, the editor given
// the keyboard, a key pressed in a panel that holds it (the keyboard's:
// the panel's first, then the editor's), a command of a plugin mode run,
// and the left column's width set, in cells (`dock_width`).
/** type FloatsHost = {
 *   chrome: Chrome,
 *   panels: WidgetPanels,
 *   sections: Sections,
 *   surface: (String) => El,
 *   metrics: () => {cw: Number, lh: Number},
 *   focusEditor: () => Undefined,
 *   key: (Ev, WidgetPanel) => Undefined,
 *   run: (String, String) => Undefined,
 *   setDockWidth: (Number) => Undefined,
 * } */

// A panel's element's id: the tree library draws the panel in it by its id.
let surfaces = 0;

export class Floats {
  /** method constructor(host: FloatsHost) => Undefined */
  constructor(host) {
    /** this.host: FloatsHost */
    this.host = host;
    /** this.list: Float[] */
    this.list = [];
  }

  // Plugin `plugin`'s floating panel `id` (a list of at most one).
  /** method get(plugin: String, id: Number) => Float[] */
  get(plugin, id) { return this.list.filter((f) => f.plugin === plugin && f.id === id); }

  // Whether a panel sits in the left column.
  /** method docked() => Boolean */
  docked() { return this.list.some((f) => f.docked); }

  // Mount `spec` as plugin `plugin`'s floating panel `id`, as `args` say:
  // the panel in the same slot goes first (the server drops it unheard, as
  // the editor does), and a section of that id leaves the sidebar.
  /** method mount(plugin: String, id: Number, spec: Json, args: FloatArgs) => Float */
  mount(plugin, id, spec, args) {
    for (const s of this.host.sections.get(plugin, id)) this.host.sections.unmount(s);
    for (const old of this.list.filter((f) => f.slotDock === args.dock || (f.plugin === plugin && f.id === id))) this.unmount(old);
    const mode = args.mode ?? "";
    /** const holder: WidgetHolder */
    const holder = {
      bufferId: null,
      // A press no widget took is the panel's own: the server takes the
      // keyboard for it (its `pressed` is never set for a floating panel).
      focus: () => {},
      keyboard: (on) => { for (const f of this.get(plugin, id)) this.keyboardMoved(f, on); },
      closed: () => { for (const f of this.get(plugin, id)) this.drop(f); },
      // Its keys are read against its own mode, on the server; a command of
      // it runs here.
      mode: () => mode,
      run: (action) => { this.host.run(mode, action); },
      // The server makes only a pane's panel a page.
      mirrored: (_rows) => { throw new Error(`floating panel ${plugin}:${id} is not a page`); },
      seat: (_at, _extend) => { throw new Error(`floating panel ${plugin}:${id} is not a page`); },
    };
    /** const options: Dict<Json> */
    const options = {};
    const panel = this.host.panels.mount(plugin, id, holder, spec, options, "floating");
    panel.floating = args;
    surfaces += 1;
    const el = this.host.surface(`float-surface-${surfaces}`);
    const focused = !args.start_blurred;
    /** const f: Float */
    const f = { plugin, id, panel, el, slotDock: args.dock, docked: args.dock, size: [0, 0], focused, focusNext: focused };
    this.list.push(f);
    this.host.chrome.mark();
    return f;
  }

  // Panel `f` taken down (`unmountFloatingWidget`, or another mounted in
  // its slot).
  /** method unmount(f: Float) => Undefined */
  unmount(f) {
    this.host.panels.unmount(f.panel);
    this.drop(f);
  }

  // `floatingPanelControl` op `op` on `f`: the server applies it with the
  // editor's code and lays the panel out again; moving it between the
  // page and the left column, or setting the column's width, is where its
  // cells go, so here. ("sidebar" moves it into the sidebar's sections,
  // which this client keeps apart: refused, as is an op the server does
  // not take.)
  /** method control(f: Float, op: String, arg: Number) => Undefined */
  control(f, op, arg) {
    if (op === "dock_width") { this.host.setDockWidth(Math.max(1, Math.floor(arg))); return; }
    if (op === "sidebar") throw new Error(`floatingPanelControl(${f.id}, "sidebar"): a floating panel moved into the sidebar is not supported by this client`);
    if (op === "sidebar_rows" || op === "reveal") return;
    f.panel.send({ op: "widget.floating", args: { control: op, arg } });
    if (op === "dock" || op === "center" || op === "anchor") {
      f.docked = op === "dock";
      // Its box is the new place's: the panel is resized to it when it
      // is laid out there.
      f.size = [0, 0];
      this.host.chrome.mark();
    }
  }

  // The server's say that `f` holds the keyboard or not: the page's focus
  // follows.
  /** method keyboardMoved(f: Float, on: Boolean) => Undefined */
  keyboardMoved(f, on) {
    if (f.focused === on) return;
    f.focused = on;
    if (on) f.focusNext = true;
    else this.host.focusEditor();
    this.host.chrome.mark();
  }

  // Tell the server the dock holds the keyboard or not, when that changes
  // (the page's focus went into it or left it).
  /** method giveKeyboard(f: Float, on: Boolean) => Undefined */
  giveKeyboard(f, on) {
    if (f.focused === on) return;
    f.focused = on;
    f.panel.send({ op: "widget.focus", args: { focused: on } });
  }

  /** method drop(f: Float) => Undefined */
  drop(f) {
    const had = f.focused && this.list.includes(f);
    this.list = this.list.filter((x) => x !== f);
    if (had) this.host.focusEditor();
    this.host.chrome.mark();
  }

  // The panel's element, given the page's focus when asked, its keys the
  // panel's while it holds the keyboard.
  /** method focusable(b: Builder, f: Float) => Undefined */
  focusable(b, f) {
    b.attr("tabindex", "-1");
    if (f.focusNext) {
      f.focusNext = false;
      b.prop("focus", "true");
      this.host.chrome.once();
    }
    b.on("keydown", (e) => {
      if (!f.focused || ["Control", "Shift", "Alt", "Meta"].includes(e.key)) return;
      e.stopPropagation();
      this.host.key(e, f.panel);
    });
  }

  // Its box, `e` its resize: the panel is mounted at that size in cells,
  // or resized to it.
  /** method sized(f: Float, e: Ev) => Undefined */
  sized(f, e) {
    const { cw, lh } = this.host.metrics();
    f.size = [Math.floor(e.targetWidth / cw), Math.floor(e.targetHeight / lh)];
    f.panel.show(f.el, f.size[0], f.size[1], cw);
  }

  // The panels over the page: each a layer over all of it, its box the
  // page in cells (the server places the panel in it as the editor places
  // one in its frame, and widgets.js draws the cells at the corner it
  // gives). A press on the layer outside the panel is the panel's, at its
  // cell of the page: the server dismisses an anchored popup for it.
  /** method view(b: Builder) => Undefined */
  view(b) {
    for (const f of this.list.filter((x) => !x.docked)) {
      b.open("div", `float-${f.plugin}-${f.id}`, "float-layer");
      this.focusable(b, f);
      b.on("resize", (e) => { this.sized(f, e); });
      b.on("mousedown", (e) => {
        const r = f.el.getBoundingClientRect();
        const inside = e.clientX >= r.left && e.clientX < r.right && e.clientY >= r.top && e.clientY < r.bottom;
        // A press in the panel is its own (widgets.js sends it); the page's
        // focus comes back to the panel that holds the keyboard.
        if (inside) {
          if (f.focused) { f.focusNext = true; this.host.chrome.mark(); }
          return;
        }
        e.preventDefault();
        const { cw, lh } = this.host.metrics();
        const x = Math.floor((e.clientX - r.left) / cw), y = Math.floor((e.clientY - r.top) / lh);
        /** const at: (String) => PointerInput */
        const at = (kind) => ({ kind, x, y, button: e.button === 2 ? "right" : "left", clicks: 1, delta: 0, axis: "", ctrl: e.ctrlKey || e.metaKey, alt: e.altKey, shift: e.shiftKey });
        f.panel.send({ op: "widget.pointer", args: { input: at("press") } });
        f.panel.send({ op: "widget.pointer", args: { input: at("release") } });
      });
      b.place("surface", f.el);
      b.close();
    }
  }

  // The docked panels, in the left column: each as tall and wide as the
  // column (its width the page's, `dock_width` setting it). The page's
  // focus in one is the keyboard in it; leaving it gives it up.
  /** method dockView(b: Builder) => Undefined */
  dockView(b) {
    for (const f of this.list.filter((x) => x.docked)) {
      b.open("div", `float-dock-${f.plugin}-${f.id}`, `panel float-dock${f.focused ? " focused" : ""}`);
      this.focusable(b, f);
      b.on("focusin", (_e) => { this.giveKeyboard(f, true); });
      b.on("focusout", (e) => { if (!e.inside) this.giveKeyboard(f, false); });
      b.on("resize", (e) => { this.sized(f, e); });
      b.place("surface", f.el);
      b.close();
    }
  }
}
