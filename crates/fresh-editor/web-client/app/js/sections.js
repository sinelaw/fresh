// The sidebar's sections the editor's plugins mount (`mountSidebarSection`):
// a titled panel under the explorer, its body a plugin panel drawn by the
// page's widget runtime (widget_runtime.js), as a pane's or a floating
// panel is.
//
// What is here is where it goes: in the sidebar, after the client's own
// panels, as tall as the rows its plugin asks for, shown while what it is
// about is (its scope: the active buffer, or always), and the keyboard
// moved to it and away from it. Its keys are the runtime's: a section
// gives up the keyboard with Esc, and with a chord or a named key it does
// not take, which goes to the editor.

import { Chrome } from "./chrome.js";
import { PluginPanel, WidgetRuntime } from "./widget_runtime.js";
import { listOf } from "./maybe.js";

// What a section is about, and so when it is on screen (the editor's
// `SectionScope`): every buffer, one buffer while it is the active one, or
// one window (a workspace's) while it is the one shown.
/** type SectionScope = {buffer: Number | Null, window: WindowId | Null} */

// One section: its plugin and id, its header's title and close, the rows
// its plugin asks for (0: what the column has left), its scope, and its
// panel with the element the panel is drawn in.
/** type Section = {
 *   plugin: String,
 *   id: Number,
 *   title: String,
 *   closable: Boolean,
 *   rows: Number,
 *   scope: SectionScope,
 *   panel: PluginPanel,
 *   el: El,
 * } */

// What the sections ask of the page: the page itself, the widget runtime,
// a new element for a section's panel to be drawn in (by its id), the
// buffer that is active, the window shown, whether the sidebar is on
// screen, the sidebar shown, and the editor given the keyboard.
/** type SectionsHost = {
 *   chrome: Chrome,
 *   runtime: WidgetRuntime,
 *   surface: (String) => El,
 *   activeBufferId: () => Number,
 *   windowId: () => WindowId,
 *   sidebarShown: () => Boolean,
 *   revealSidebar: () => Undefined,
 *   focusEditor: () => Undefined,
 * } */

// The body's element's id: the panel is drawn in it.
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
    if (listOf(s.scope.window).some((w) => w !== this.host.windowId())) return false;
    for (const b of listOf(s.scope.buffer)) return b === this.host.activeBufferId();
    return true;
  }

  // The sections on screen, in order.
  /** method shown() => Section[] */
  shown() { return this.list.filter((s) => this.shows(s)); }

  // Whether `s` can be seen: in scope, with the sidebar on screen
  // (`isSidebarSectionShown`). A section here is never collapsed.
  /** method seen(s: Section) => Boolean */
  seen(s) { return this.shows(s) && this.host.sidebarShown(); }

  // Mount `spec` as plugin `plugin`'s section `id`: a new section after the
  // others, or, for one already there, a new panel in its place (its place
  // in the column kept, its title, rows and scope the new ones).
  /** method mount(
   *   plugin: String,
   *   id: Number,
   *   spec: PluginValue,
   *   title: String,
   *   rows: Number,
   *   closable: Boolean,
   *   scope: SectionScope,
   * ) => Section */
  mount(plugin, id, spec, title, rows, closable, scope) {
    for (const s of this.get(plugin, id)) {
      if (s.panel.active) this.host.focusEditor();
      s.panel.hide(s.el);
      this.host.runtime.unmount(s.panel);
    }
    const panel = this.host.runtime.mount(plugin, id, {
      bufferId: null, autoFocusFirst: true, page: false,
      place: () => "section",
      // A section reads its keys against no mode, as in the editor.
      mode: () => "",
      blurred: () => { this.host.focusEditor(); },
      cancelled: () => { for (const s of this.get(plugin, id)) this.drop(s); },
    }, spec);
    panel.marks = [() => { this.host.chrome.mark(); }];
    for (const s of this.get(plugin, id)) {
      s.title = title;
      s.rows = rows;
      s.closable = closable;
      s.scope = scope;
      s.panel = panel;
      panel.show(s.el);
      this.host.chrome.mark();
      return s;
    }
    surfaces += 1;
    const el = this.host.surface(`section-surface-${surfaces}`);
    /** const s: Section */
    const s = { plugin, id, title, closable, rows, scope, panel, el };
    panel.show(el);
    this.list.push(s);
    this.host.chrome.mark();
    return s;
  }

  // Section `s` taken out (`unmountFloatingWidget`), and its panel with it.
  /** method unmount(s: Section) => Undefined */
  unmount(s) {
    s.panel.hide(s.el);
    this.host.runtime.unmount(s.panel);
    this.drop(s);
  }

  // Section `s` closed by its user (its ×): its plugin hears `cancel` on
  // the focused control, and it goes.
  /** method close(s: Section) => Undefined */
  close(s) {
    s.panel.emit(s.panel.focus, "cancel", {});
    this.unmount(s);
  }

  // Buffer `id` closed: the sections about it close with it, their plugins
  // told as for the ×.
  /** method bufferClosed(id: Number) => Undefined */
  bufferClosed(id) {
    for (const s of this.list.filter((x) => x.scope.buffer === id)) this.close(s);
  }

  // The active buffer changed, or the window shown: a section that leaves
  // the screen gives up the keyboard first, as the editor parks it.
  /** method activated() => Undefined */
  activated() {
    for (const s of this.list) if (s.panel.active && !this.shows(s)) s.panel.keyboard(false, {});
    this.host.chrome.mark();
  }

  // `focus`: section `s` takes the keyboard (shown).
  /** method focus(s: Section) => Undefined */
  focus(s) {
    if (!this.shows(s)) return;
    this.host.revealSidebar();
    s.panel.takeKeyboard();
    this.host.chrome.mark();
  }

  // `blur`: section `s` gives the keyboard up, to the editor.
  /** method blur(s: Section) => Undefined */
  blur(s) {
    if (!this.shows(s) || !s.panel.active) return;
    s.panel.keyboard(false, {});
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

  /** method drop(s: Section) => Undefined */
  drop(s) {
    const had = s.panel.active;
    this.list = this.list.filter((x) => x !== s);
    if (had) this.host.focusEditor();
    this.host.chrome.mark();
  }

  // The sections on screen, drawn into the sidebar: each a panel (its head:
  // its title and close; its body: the element its plugin panel is drawn
  // in, as tall as its rows, or what the column has left).
  /** method view(b: Builder) => Undefined */
  view(b) {
    for (const s of this.shown()) {
      b.open("div", `section-${s.plugin}-${s.id}`, `panel panel-sidebar panel-section${s.rows > 0 ? " sized" : ""}${s.panel.active ? " focused" : ""}`);
      b.attr("data-section-plugin", s.plugin);
      b.attr("data-section-panel", String(s.id));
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
      b.place("surface", s.el);
      b.close();
      b.close();
    }
  }
}
