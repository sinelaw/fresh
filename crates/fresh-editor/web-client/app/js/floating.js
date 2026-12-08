// The editor's plugins' floating panels (`mountFloatingWidget`), drawn by
// the page's widget runtime (widget_runtime.js): a dialog centred over the
// page, a popup hanging from what opened it (a context menu), or a panel
// docked as the column at the page's left. Placed as the editor places
// them (src/app/plugin_dispatch.rs `FloatingPanelControl`): a dialog is
// `width_pct` of the page wide and as tall as its rows, up to `height_pct`
// (that tall with "fill"), beside the dock unless "fullscreen"; its title
// and `[×]` are its frame's ("frameless": none). A press outside a dialog
// is swallowed; outside a popup it cancels it, as its `[×]` and Esc do
// (the plugin hears `cancel` on the focused control, and the panel goes).
//
// As in the editor, a plugin has one centred (or anchored) panel and one
// dock at a time: mounting another in the same place takes the first one
// down, and a panel mounted under an id that is a sidebar section moves
// out of the sidebar.

import { Chrome } from "./chrome.js";
import { Sections } from "./sections.js";
import { PluginPanel, WidgetRuntime } from "./widget_runtime.js";

// One floating panel: its plugin and id, its panel, its mount's arguments,
// whether it is the dock (its slot; as the editor keeps a dock apart from
// a centred panel), where it is now ("modal", "popup" or "dock"), the
// place on the page a popup hangs from, and a dialog's "fullscreen", "fill" and
// "frameless".
/** type Float = {
 *   plugin: String,
 *   id: Number,
 *   panel: PluginPanel,
 *   args: FloatArgs,
 *   slotDock: Boolean,
 *   place: String,
 *   at: Point,
 *   fullscreen: Boolean,
 *   fill: Boolean,
 *   frameless: Boolean,
 * } */

// What the floating panels ask of the page: the page itself (which draws
// them), the widget runtime, the sidebar's sections (an id moved out of
// it), the editor given the keyboard, the left column's
// width as it is, in px, and that the
// dock opened or closed (the editor remembers it for its next start).
/** type FloatsHost = {
 *   chrome: Chrome,
 *   runtime: WidgetRuntime,
 *   sections: Sections,
 *   focusEditor: () => Undefined,
 *   dockWidth: () => Number,
 *   dockOpened: (Boolean) => Undefined,
 * } */

export class Floats {
  /** method constructor(host: FloatsHost) => Undefined */
  constructor(host) {
    /** this.host: FloatsHost */
    this.host = host;
    /** this.list: Float[] */
    this.list = [];
    // Where each plugin panel ("plugin\0id") last hung as a popup: kept
    // while the plugin mounts it again (a menu's confirm stage, then the
    // menu back), dropped when it is taken down.
    /** this.anchors: Map<String, Point> */
    this.anchors = new Map();
  }

  // Plugin `plugin`'s floating panel `id` (a list of at most one).
  /** method get(plugin: String, id: Number) => Float[] */
  get(plugin, id) { return this.list.filter((f) => f.plugin === plugin && f.id === id); }

  // Whether a panel sits in the left column.
  /** method docked() => Boolean */
  docked() { return this.list.some((f) => f.place === "dock"); }

  // Mount `spec` as plugin `plugin`'s floating panel `id`, as `args` say:
  // the panel in the same slot goes first (unheard, as the editor drops
  // it), and a section of that id leaves the sidebar. It takes the
  // keyboard unless it starts blurred.
  /** method mount(plugin: String, id: Number, spec: PluginValue, args: FloatArgs) => Float */
  mount(plugin, id, spec, args) {
    const docked = this.docked();
    for (const s of this.host.sections.get(plugin, id)) this.host.sections.unmount(s);
    for (const old of this.list.filter((f) => f.slotDock === args.dock || (f.plugin === plugin && f.id === id))) this.drop(old);
    /** const f: Float[] */
    const f = [];
    const mode = args.mode ?? "";
    const panel = this.host.runtime.mount(plugin, id, {
      bufferId: null, autoFocusFirst: true, page: false,
      place: () => f.map((x) => x.place).at(0) ?? "modal",
      mode: () => mode,
      blurred: () => { this.host.focusEditor(); },
      cancelled: () => { for (const x of f) this.unmount(x); },
    }, spec);
    panel.marks = [() => { this.host.chrome.mark(); }];
    /** const made: Float */
    const made = { plugin, id, panel, args, slotDock: args.dock, place: args.dock ? "dock" : "modal", at: { x: 0, y: 0 }, fullscreen: false, fill: false, frameless: false };
    f.push(made);
    this.list.push(made);
    if (args.start_blurred) panel.mountedBlurred();
    else panel.takeKeyboard();
    this.host.chrome.mark();
    this.dockSaid(docked);
    return made;
  }

  // Panel `f` taken down (`unmountFloatingWidget`, or cancelled).
  /** method unmount(f: Float) => Undefined */
  unmount(f) {
    const docked = this.docked();
    this.anchors.delete(`${f.plugin}\0${f.id}`);
    this.drop(f);
    this.dockSaid(docked);
  }
  // The dock opened or closed since it was `was` (open or not): said.
  /** method dockSaid(was: Boolean) => Undefined */
  dockSaid(was) { if (this.docked() !== was) this.host.dockOpened(!was); }

  // Panel `f` taken down (unmounted, or another mounted in its slot): the
  // keyboard it held goes back to the editor.
  /** method drop(f: Float) => Undefined */
  drop(f) {
    if (!this.list.includes(f)) return;
    const had = f.panel.active;
    this.host.runtime.unmount(f.panel);
    this.list = this.list.filter((x) => x !== f);
    if (had) this.host.focusEditor();
    this.host.chrome.mark();
  }

  // The keyboard to the docked panel, or from it back to the editor, as
  // the editor's `toggle_dock_focus` bounces it: false when none is docked.
  /** method toggleDockFocus() => Boolean */
  toggleDockFocus() {
    for (const f of this.list.filter((x) => x.place === "dock").slice(0, 1)) {
      this.control(f, f.panel.active ? "blur" : "focus", 0);
      return true;
    }
    return false;
  }

  // `floatingPanelControl` op `op` on `f`, as the editor takes it.
  // ("sidebar" moves it into the sidebar's sections, which this client
  // keeps apart: refused.)
  /** method control(f: Float, op: String, arg: Number) => Undefined */
  control(f, op, arg) {
    const docked = this.docked();
    if (op === "sidebar") throw new Error(`floatingPanelControl(${f.id}, "sidebar"): a floating panel moved into the sidebar is not supported by this client`);
    // A width or height in cells (`dock_width`, `sidebar_rows`) is the
    // terminal's layout: the page sizes its columns itself (the dock's
    // sash sets it, and the page remembers it).
    if (op === "dock_width" || op === "sidebar_rows" || op === "reveal") return;
    if (op === "focus") f.panel.takeKeyboard();
    else if (op === "blur") {
      if (f.panel.active) { f.panel.keyboard(false, {}); this.host.focusEditor(); }
    } else if (op === "dock" || op === "center") {
      f.place = op === "dock" ? "dock" : "modal";
      f.panel.takeKeyboard();
    } else if (op === "anchor") {
      // Under what the user acted on (the control or row pressed, or the
      // keyboard is on; the pointer of a context click), not at the cell
      // the plugin names: the page lays out its own controls. Anchored
      // again by something in it (Cancel in its confirm stage), it stays.
      const self = `${f.plugin}\0${f.id}`;
      const { panel, at } = this.host.runtime.opener;
      f.place = "popup";
      f.at = panel === self ? (this.anchors.get(self) ?? at) : at;
      this.anchors.set(self, f.at);
      f.fullscreen = false;
      f.fill = false;
      f.panel.takeKeyboard();
    } else if (op === "fullscreen") f.fullscreen = arg !== 0;
    else if (op === "fill") f.fill = arg !== 0;
    else if (op === "frameless") f.frameless = arg !== 0;
    this.host.chrome.mark();
    this.dockSaid(docked);
  }

  // Dialog or popup `f` cancelled (its `[×]`, a press outside a popup):
  // the plugin hears it on its focused control, and it goes.
  /** method cancel(f: Float) => Undefined */
  cancel(f) {
    f.panel.emit(f.panel.focus, "cancel", {});
    this.unmount(f);
  }

  // The dialogs and popups over the page: each a layer over all of it
  // (dimmed behind a dialog), its box in it.
  /** method view(b: Builder) => Undefined */
  view(b) {
    for (const f of this.list.filter((x) => x.place !== "dock")) {
      const modal = f.place === "modal";
      b.open("div", `float-${f.plugin}-${f.id}`, "float-layer" + (modal ? " scrim" : ""));
      if (modal && !f.fullscreen && this.docked()) b.style("left", `${this.host.dockWidth()}px`);
      b.on("mousedown", (e) => {
        if (e.inside) return;
        e.preventDefault();
        if (!modal) this.cancel(f);
      });
      b.open("div", "box", "float-box " + f.place + (f.frameless ? " frameless" : "") + (f.fill ? " fill" : ""));
      b.on("mousedown", (e) => { e.stopPropagation(); });
      if (modal) {
        b.style("width", `${f.args.width_pct}%`);
        b.style(f.fill ? "height" : "max-height", `${f.args.height_pct}%`);
      } else {
        b.style("--at-x", `${f.at.x}px`);
        b.style("--at-y", `${f.at.y}px`);
      }
      const title = f.args.title;
      if (modal && !f.frameless && (title !== null || f.args.closable)) {
        b.open("div", "head", "float-head");
        b.leaf("span", "title", "float-title", title ?? "");
        if (f.args.closable) {
          b.leaf("button", "close", "float-close", "×");
          b.attr("title", "Close");
          b.attr("tabindex", "-1");
          b.on("click", (_e) => { this.cancel(f); });
        }
        b.close();
      }
      b.open("div", "body", "float-body" + (f.args.label_align === "right" ? " labels-right" : ""));
      f.panel.view(b, this.host.chrome);
      b.close();
      b.close();
      b.close();
    }
  }

  // The docked panels, in the left column: each as tall and wide as the
  // column (its width the page's, `dock_width` setting it).
  /** method dockView(b: Builder) => Undefined */
  dockView(b) {
    for (const f of this.list.filter((x) => x.place === "dock")) {
      b.open("div", `float-dock-${f.plugin}-${f.id}`, `panel float-dock${f.panel.active ? " focused" : ""}`);
      f.panel.view(b, this.host.chrome);
      b.close();
    }
  }
}
