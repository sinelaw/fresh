// The sidebar's sections the editor's plugins mount (`mountSidebarSection`):
// a titled panel under the explorer, its body a widget panel the server lays
// out as the editor lays out a section's body (`widget.mount` with `place:
// "section"`, src/workspace_server/host/widgets.rs) and widgets.js draws.
//
// What a section is — its rows, its selection, its keys, the `focus`, `blur`
// and `cancel` its plugin hears — is the server's, by the editor's own code.
// What is here is where it goes: in the sidebar, after the client's own
// panels, as tall as the rows its plugin asks for, shown while what it is
// about is (its scope: the active buffer, or always), and the keyboard moved
// to it and away from it as the server says.

import { WidgetPanel, WidgetPanels } from "./widgets.js";
import { Chrome } from "./chrome.js";
import { listOf } from "./maybe.js";

// What a section is about, and so when it is on screen (the editor's
// `SectionScope`): every buffer, or one buffer while it is the active one.
// (This client is one window, so a scope naming this window is every
// buffer's.)
/** type SectionScope = {buffer: Number | Null} */

// One section: its plugin and id, its header's title and close, the rows
// its plugin asks for (0: what the column has left), its scope, the panel
// drawn in its body and the element it is drawn in, and its body's size in
// cells as last laid out ([0, 0]: not yet); whether it holds the keyboard
// (as the server last said), and a focus asked for it, for its next frame.
/** type Section = {
 *   plugin: String,
 *   id: Number,
 *   title: String,
 *   closable: Boolean,
 *   rows: Number,
 *   scope: SectionScope,
 *   panel: WidgetPanel,
 *   el: El,
 *   size: Number[],
 *   focused: Boolean,
 *   focusNext: Boolean,
 * } */

// What the sections ask of the page: the page itself, the widget panels,
// a new element for a section's panel to be drawn in (by its id), the
// buffer that is active, the cell size, the sidebar shown, the editor
// given the keyboard, and a key pressed in a section that holds it (the
// keyboard's, which sends it to the section and gives the editor what the
// section leaves).
/** type SectionsHost = {
 *   chrome: Chrome,
 *   panels: WidgetPanels,
 *   surface: (String) => El,
 *   activeBufferId: () => Number,
 *   metrics: () => {cw: Number, lh: Number},
 *   revealSidebar: () => Undefined,
 *   focusEditor: () => Undefined,
 *   key: (Ev, WidgetPanel) => Undefined,
 * } */

// The body's element's id: the tree library draws the panel in it by its id.
let surfaces = 0;

export class Sections {
  /** method constructor(host: SectionsHost) => Undefined */
  constructor(host) {
    /** this.host: SectionsHost */
    this.host = host;
    // In the order they were first mounted.
    /** this.list: Section[] */
    this.list = [];
  }

  // Plugin `plugin`'s section `id` (a list of at most one).
  /** method get(plugin: String, id: Number) => Section[] */
  get(plugin, id) { return this.list.filter((s) => s.plugin === plugin && s.id === id); }

  // Whether `s` is on screen: its scope is what is active.
  /** method shows(s: Section) => Boolean */
  shows(s) {
    for (const b of listOf(s.scope.buffer)) return b === this.host.activeBufferId();
    return true;
  }

  // The sections on screen, in order.
  /** method shown() => Section[] */
  shown() { return this.list.filter((s) => this.shows(s)); }

  // Mount `spec` as plugin `plugin`'s section `id`: a new section after the
  // others, or, for one already there, a new panel in its place (its place
  // in the column kept, its title, rows and scope the new ones).
  /** method mount(
   *   plugin: String,
   *   id: Number,
   *   spec: Json,
   *   title: String,
   *   rows: Number,
   *   closable: Boolean,
   *   scope: SectionScope,
   * ) => Section */
  mount(plugin, id, spec, title, rows, closable, scope) {
    /** const holder: WidgetHolder */
    const holder = {
      bufferId: null,
      // A press no widget took is the section's own: the server takes the
      // keyboard for it (its `pressed` is never set for a section).
      focus: () => {},
      keyboard: (on) => { for (const s of this.get(plugin, id)) this.keyboardMoved(s, on); },
      closed: () => { for (const s of this.get(plugin, id)) this.drop(s); },
      // A section reads its keys against no mode, as in the editor: the
      // server runs none of a mode's commands for it.
      mode: () => "",
      run: (action) => { throw new Error(`sidebar section ${plugin}:${id} has no mode to run ${action} in`); },
      // The server makes only a pane's panel a page.
      mirrored: (_rows) => { throw new Error(`sidebar section ${plugin}:${id} is not a page`); },
      seat: (_at, _extend) => { throw new Error(`sidebar section ${plugin}:${id} is not a page`); },
    };
    /** const options: Dict<Json> */
    const options = {};
    const panel = this.host.panels.mount(plugin, id, holder, spec, options, "section");
    for (const s of this.get(plugin, id)) {
      if (s.focused) this.host.focusEditor();
      s.title = title;
      s.rows = rows;
      s.closable = closable;
      s.scope = scope;
      s.panel = panel;
      s.focused = false;
      s.focusNext = false;
      // Its body keeps its size, so no resize says it again: the new panel
      // is shown at the size the old one had.
      if (s.size[0] > 0) panel.show(s.el, s.size[0], s.size[1], this.host.metrics().cw);
      this.host.chrome.mark();
      return s;
    }
    surfaces += 1;
    const el = this.host.surface(`section-surface-${surfaces}`);
    /** const s: Section */
    const s = { plugin, id, title, closable, rows, scope, panel, el, size: [0, 0], focused: false, focusNext: false };
    this.list.push(s);
    this.host.chrome.mark();
    return s;
  }

  // Section `s` taken out (`unmountFloatingWidget`), and its panel with it.
  /** method unmount(s: Section) => Undefined */
  unmount(s) {
    this.host.panels.unmount(s.panel);
    this.drop(s);
  }

  // Section `s` closed by its user (its ×): the server tells its plugin
  // (`cancel`) and drops it, and the answer drops it here.
  /** method close(s: Section) => Undefined */
  close(s) { s.panel.send({ op: "widget.close", args: {} }); }

  // Buffer `id` closed: the sections about it close with it, their plugins
  // told as for the ×.
  /** method bufferClosed(id: Number) => Undefined */
  bufferClosed(id) {
    for (const s of this.list.filter((x) => x.scope.buffer === id)) this.close(s);
  }

  // The active buffer changed: a section that leaves the screen gives up
  // the keyboard first, as the editor parks it.
  /** method activated() => Undefined */
  activated() {
    for (const s of this.list) if (s.focused && !this.shows(s)) this.giveKeyboard(s, false);
    this.host.chrome.mark();
  }

  // `focus`: section `s` takes the keyboard (shown, it is drawn focused on
  // its next frame and the page's focus goes there).
  /** method focus(s: Section) => Undefined */
  focus(s) {
    if (!this.shows(s)) return;
    this.host.revealSidebar();
    s.focusNext = true;
    this.giveKeyboard(s, true);
    this.host.chrome.mark();
  }

  // `blur`: section `s` gives the keyboard up, to the editor.
  /** method blur(s: Section) => Undefined */
  blur(s) {
    if (!this.shows(s) || !s.focused) return;
    this.giveKeyboard(s, false);
    this.host.focusEditor();
  }

  // `reveal`: the sidebar shown, with `s` in it.
  /** method reveal(s: Section) => Undefined */
  reveal(s) {
    if (!this.shows(s)) return;
    this.host.revealSidebar();
  }

  // `sidebar_rows`: the rows `s` asks for.
  /** method setRows(s: Section, rows: Number) => Undefined */
  setRows(s, rows) {
    s.rows = Math.max(0, Math.floor(rows));
    this.host.chrome.mark();
  }

  // The server's say that `s` holds the keyboard or not: the page's focus
  // follows (a press on its dead space took it; its Esc gave it up).
  /** method keyboardMoved(s: Section, on: Boolean) => Undefined */
  keyboardMoved(s, on) {
    if (s.focused === on) return;
    s.focused = on;
    if (on) s.focusNext = true;
    else this.host.focusEditor();
    this.host.chrome.mark();
  }

  // Tell the server `s` holds the keyboard, or not, when that changes.
  /** method giveKeyboard(s: Section, on: Boolean) => Undefined */
  giveKeyboard(s, on) {
    if (s.focused === on) return;
    s.focused = on;
    s.panel.send({ op: "widget.focus", args: { focused: on } });
  }

  /** method drop(s: Section) => Undefined */
  drop(s) {
    const had = s.focused;
    this.list = this.list.filter((x) => x !== s);
    if (had) this.host.focusEditor();
    this.host.chrome.mark();
  }

  // The sections on screen, drawn into the sidebar: each a panel (its head:
  // its title and close; its body: its widget panel's element, as tall as
  // its rows, or what the column has left).
  /** method view(b: Builder) => Undefined */
  view(b) {
    for (const s of this.shown()) {
      b.open("div", `section-${s.plugin}-${s.id}`, `panel panel-sidebar panel-section${s.rows > 0 ? " sized" : ""}${s.focused ? " focused" : ""}`);
      b.attr("tabindex", "-1");
      b.attr("data-section-plugin", s.plugin);
      b.attr("data-section-panel", String(s.id));
      if (s.focusNext) {
        s.focusNext = false;
        b.prop("focus", "true");
        this.host.chrome.once();
      }
      // The page's focus in it is the keyboard in it; leaving it (for the
      // editor, the explorer, anywhere) gives it up.
      b.on("focusin", (_e) => { this.giveKeyboard(s, true); });
      b.on("focusout", (e) => { if (!e.inside) this.giveKeyboard(s, false); });
      b.on("keydown", (e) => {
        if (!s.focused || ["Control", "Shift", "Alt", "Meta"].includes(e.key)) return;
        e.stopPropagation();
        this.host.key(e, s.panel);
      });
      b.open("div", "head", "panel-head");
      b.leaf("span", "t", "t", s.title);
      if (s.closable) {
        b.leaf("span", "x", "x", "×");
        b.attr("title", "Close");
        b.on("mousedown", (e) => { e.preventDefault(); this.close(s); });
      }
      b.close();
      b.open("div", "body", "panel-body section-body");
      if (s.rows > 0) b.style("height", `calc(${s.rows} * var(--lh))`);
      // Its box in cells, as laid out: the panel mounted at that size, or
      // resized to it.
      b.on("resize", (e) => {
        const { cw, lh } = this.host.metrics();
        s.size = [Math.floor(e.targetWidth / cw), Math.floor(e.targetHeight / lh)];
        s.panel.show(s.el, s.size[0], s.size[1], cw);
      });
      b.place("surface", s.el);
      b.close();
      b.close();
    }
  }
}
