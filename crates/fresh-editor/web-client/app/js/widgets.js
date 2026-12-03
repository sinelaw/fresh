// The editor's plugins' widget panels (`mountWidgetPanel`,
// `setPromptToolbar`), as the server hosts them for this client
// (`widget.*`, src/workspace_server/host/widgets.rs): laid out by the
// editor's own panel code, answered by its own widget behaviour, and sent
// back folded into cells. This client draws the cells and sends the
// pointer, the keys and typed text back; it decides nothing about a widget.

import { rpc, failure } from "./rpc.js";
import { clustersOf, unitsOf, widthOf } from "./clusters.js";

/** type WidgetRun = {
 *   text: String, fg: String | Null, bg: String | Null,
 *   bold: Boolean | Undefined, dim: Boolean | Undefined, italic: Boolean | Undefined,
 *   underline: Boolean | Undefined, reversed: Boolean | Undefined, strike: Boolean | Undefined,
 * } */
/** type WidgetEventOut = {
 *   widget_key: String,
 *   event_type: String,
 *   payload: Object,
 *   focus_key: String,
 * } */
/** type WidgetFrame = {
 *   plugin: String, panel: Number, rows: WidgetRun[][], cursor: Number[] | Null,
 *   focus_key: String, events: WidgetEventOut[], clipboard: String | Null,
 *   paste: Boolean, consumed: Boolean, mode: Boolean, pressed: Number[] | Null,
 * } */
/** type WidgetHolder = {bufferId: Number | Null, focus: () => Undefined} */

// A run's style as CSS: its colours (none: the ground's), reversed, and
// its attributes.
/** function runStyle(r: WidgetRun) => String */
function runStyle(r) {
  const fg = r.reversed === true ? r.bg : r.fg;
  const bg = r.reversed === true ? r.fg : r.bg;
  const css = [];
  if (fg !== null) css.push(`color:${fg}`);
  else if (r.reversed === true) css.push("color:var(--bg)");
  if (bg !== null) css.push(`background:${bg}`);
  else if (r.reversed === true) css.push("background:var(--fg)");
  if (r.bold === true) css.push("font-weight:bold");
  if (r.italic === true) css.push("font-style:italic");
  if (r.dim === true) css.push("opacity:.6");
  const lines = [r.underline === true ? "underline" : "", r.strike === true ? "line-through" : ""].filter((x) => x !== "");
  if (lines.length > 0) css.push(`text-decoration:${lines.join(" ")}`);
  return css.join(";");
}

// A run's text into `span`: printable ASCII as it is, any other cluster in
// a box exactly its columns wide (the cells the server folded it into).
/** function fillRun(span: El, text: String) => Undefined */
function fillRun(span, text) {
  const c = clustersOf(text);
  if (c.ascii) { span.textContent = text; return; }
  let plain = "";
  let at = 0;
  for (let k = 0; k < c.n; k++) {
    const units = unitsOf(c, k);
    const s = text.slice(at, at + units);
    at += units;
    if (units === 1 && widthOf(c, k) === 1 && s >= " " && s <= "~") { plain += s; continue; }
    if (plain !== "") { span.append(plain); plain = ""; }
    const cl = document.createElement("span");
    cl.className = `cl w${Math.min(2, widthOf(c, k))}`;
    cl.textContent = s;
    span.append(cl);
  }
  if (plain !== "") span.append(plain);
}

// Frame `f` drawn into `el` (a cell `cw` px wide).
/** function drawFrame(el: El, f: WidgetFrame, cw: Number) => Undefined */
function drawFrame(el, f, cw) {
  el.style.setProperty("--cw", `${cw}px`);
  const rows = f.rows.map((runs) => {
    const row = document.createElement("div");
    row.className = "row";
    for (const r of runs) {
      const span = document.createElement("span");
      const css = runStyle(r);
      if (css !== "") span.setAttribute("style", css);
      fillRun(span, r.text);
      row.append(span);
    }
    return row;
  });
  for (const [x, y] of f.cursor === null ? [] : [f.cursor]) {
    const caret = document.createElement("div");
    caret.className = "caret";
    caret.style.left = `${x * cw}px`;
    caret.style.top = `calc(${y} * var(--lh))`;
    caret.style.height = "var(--lh)";
    rows.push(caret);
  }
  el.replaceChildren(...rows);
}

// The pointer's button as the server names it.
/** function buttonOf(e: DomEvent<El>) => String */
function buttonOf(e) { return e.button === 2 ? "right" : e.button === 1 ? "middle" : "left"; }

// One of a plugin's panels: what the server last drew of it, and the
// operations on it, sent in order.
export class WidgetPanel {
  /** method constructor(
   *   panels: WidgetPanels,
   *   plugin: String,
   *   id: Number,
   *   holder: WidgetHolder,
   *   spec: Object,
   *   options: Object,
   * ) => Undefined */
  constructor(panels, plugin, id, holder, spec, options) {
    this.panels = panels;
    this.plugin = plugin;
    this.id = id;
    // What a press on the panel's own surface focuses, and the buffer it
    // is mounted into (none: the prompt's toolbar).
    this.holder = holder;
    // The spec and options to mount with, until it is mounted (it is
    // mounted once it has a box: shown somewhere).
    this.spec = spec;
    this.options = options;
    this.mounted = false;
    this.gone = false;
    // Operations asked for before it was mounted, run in order after.
    /** this.pending: {op: String, args: Object}[] */
    this.pending = [];
    /** this.frame: WidgetFrame | Null */
    this.frame = null;
    // The box it was mounted or last resized to, in cells.
    this.size = [0, 0];
    // The elements drawing it.
    /** this.shownIn: Set<El> */
    this.shownIn = new Set();
    this.queue = Promise.resolve(undefined);
  }

  get focusKey() { return this.frame === null ? "" : this.frame.focus_key; }

  // Operation `op` with `args` on this panel, after the ones before it:
  // resolves with its frame, applied (none: the panel is not mounted, has
  // gone, or the operation failed, which is reported).
  /** method send(op: String, args: Object) => Promise<WidgetFrame | Null> */
  send(op, args) {
    if (!this.mounted && op !== "widget.mount") {
      if (op === "widget.update") { this.spec = args.spec; return Promise.resolve(null); }
      this.pending.push({ op, args });
      return Promise.resolve(null);
    }
    const run = this.queue.then(async () => {
      if (this.gone) return null;
      const f = await rpc(op, { plugin: this.plugin, panel: this.id, ...args });
      if (op === "widget.mount") this.mounted = true;
      await this.panels.apply(this, f);
      return f;
    });
    this.queue = run.then(() => undefined, (e) => { this.panels.report(this, op, e); });
    return run.then((f) => f, (_e) => null);
  }

  // Shown in `el`, `cols` by `rows` cells of `cw` px: mounted at that size
  // the first time, resized when it changed, drawn as last answered.
  /** method show(el: El, cols: Number, rows: Number, cw: Number) => Undefined */
  show(el, cols, rows, cw) {
    this.panels.bind(el, this, cw);
    this.shownIn.add(el);
    if (cols <= 0 || rows <= 0) return;
    if (!this.mounted && this.size[0] === 0) {
      this.size = [cols, rows];
      this.send("widget.mount", { spec: this.spec, options: this.options, width: cols, height: rows, theme: this.panels.theme() })
        .then((f) => {
          if (f === null) return;
          const later = this.pending;
          this.pending = [];
          for (const p of later) this.send(p.op, p.args);
        });
    } else if (this.mounted && (this.size[0] !== cols || this.size[1] !== rows)) {
      this.size = [cols, rows];
      this.send("widget.resize", { width: cols, height: rows });
    }
    for (const f of this.frame === null ? [] : [this.frame]) drawFrame(el, f, cw);
  }

  // No longer drawn in `el`.
  /** method hide(el: El) => Undefined */
  hide(el) { this.shownIn.delete(el); }

  // Key `key` (the keymap's name for it) to the panel; `modeBound`: the
  // buffer's mode binds it. Resolves with the answer: whether the panel
  // took it, or it is the mode's to run.
  /** method key(key: String, modeBound: Boolean) => Promise<WidgetFrame | Null> */
  key(key, modeBound) { return this.send("widget.key", { key, mode_bound: modeBound }); }

  /** method unmount() => Undefined */
  unmount() {
    const was = this.mounted;
    this.gone = true;
    this.pending = [];
    for (const el of this.shownIn) el.replaceChildren();
    this.shownIn.clear();
    if (was) this.queue = this.queue.then(() => rpc("widget.unmount", { plugin: this.plugin, panel: this.id })).then(() => undefined, (e) => { this.panels.report(this, "widget.unmount", e); });
  }
}

// Every widget panel of this client's plugins.
export class WidgetPanels {
  // `hear(plugin, args)`: the plugin's `widget_event` hook, with `args`.
  // `themeKey()`: the theme the page shows. `report(text)`: a failure.
  /** method constructor(
   *   hear: (String, Object) => Undefined,
   *   themeKey: () => String,
   *   report: (String) => Undefined,
   * ) => Undefined */
  constructor(hear, themeKey, report) {
    this.hear = hear;
    this.themeKey = themeKey;
    this.reporter = report;
    // "plugin\0id" -> its panel.
    /** this.panels: Map<String, WidgetPanel> */
    this.panels = new Map();
    // Each element drawing a panel: the panel and its cell width.
    /** this.drawing: Map<El, {panel: WidgetPanel, cw: Number}> */
    this.drawing = new Map();
    // The cell the pointer was last reported over (a move into another
    // cell is reported).
    /** this.hovered: String */
    this.hovered = "";
  }

  theme() { return this.themeKey(); }

  /** method report(p: WidgetPanel, op: String, e: Error) => Undefined */
  report(p, op, e) { this.reporter(`plugin ${p.plugin}: ${op} (panel ${p.id}): ${failure(e)}`); }

  /** method get(plugin: String, id: Number) => WidgetPanel[] */
  get(plugin, id) { const p = this.panels.get(`${plugin}\0${id}`); return p === undefined ? [] : [p]; }

  // The panel mounted into buffer `id` (a list of at most one).
  /** method ofBuffer(id: Number) => WidgetPanel[] */
  ofBuffer(id) { return [...this.panels.values()].filter((p) => p.holder.bufferId === id).slice(0, 1); }

  // A new panel (one of the same name goes first).
  /** method mount(
   *   plugin: String,
   *   id: Number,
   *   holder: WidgetHolder,
   *   spec: Object,
   *   options: Object,
   * ) => WidgetPanel */
  mount(plugin, id, holder, spec, options) {
    for (const old of this.get(plugin, id)) this.unmount(old);
    const p = new WidgetPanel(this, plugin, id, holder, spec, options);
    this.panels.set(`${plugin}\0${id}`, p);
    return p;
  }

  /** method unmount(p: WidgetPanel) => Undefined */
  unmount(p) {
    if (this.panels.get(`${p.plugin}\0${p.id}`) === p) this.panels.delete(`${p.plugin}\0${p.id}`);
    for (const el of p.shownIn) this.drawing.delete(el);
    p.unmount();
  }

  // Frame `f`, the server's answer for panel `p`: drawn, and what it did
  // done here (the plugin hears its events; a copy goes to the clipboard;
  // a paste is asked for; a press on the panel's own surface focuses what
  // holds it).
  /** method apply(p: WidgetPanel, f: WidgetFrame) => Promise<Undefined> */
  async apply(p, f) {
    p.frame = f;
    for (const el of p.shownIn) {
      const d = this.drawing.get(el);
      if (d !== undefined && d.panel === p) drawFrame(el, f, d.cw);
    }
    if (f.clipboard !== null) await navigator.clipboard.writeText(f.clipboard);
    if (f.pressed !== null) p.holder.focus();
    for (const ev of f.events) {
      this.hear(p.plugin, { window_id: 0, panel_id: p.id, widget_key: ev.widget_key, event_type: ev.event_type, payload: ev.payload, focus_key: ev.focus_key });
    }
    if (f.paste) {
      const text = await navigator.clipboard.readText();
      if (text !== "") p.send("widget.text", { text });
    }
  }

  // Every panel in theme `key` from now on.
  /** method retheme(key: String) => Undefined */
  retheme(key) {
    if (![...this.panels.values()].some((p) => p.mounted)) return;
    rpc("widget.theme", { theme: key }).then(async ({ frames }) => {
      for (const f of frames) for (const p of this.get(f.plugin, f.panel)) await this.apply(p, f);
    }, (e) => { this.reporter(`widget panels: theme ${key}: ${failure(e)}`); });
  }

  // `el` draws panel `p` (cells `cw` px wide); its pointer events go to it.
  /** method bind(el: El, p: WidgetPanel, cw: Number) => Undefined */
  bind(el, p, cw) {
    const had = this.drawing.has(el);
    for (const d of [this.drawing.get(el)]) if (d !== undefined && d.panel !== p) d.panel.hide(el);
    this.drawing.set(el, { panel: p, cw });
    if (had) return;
    // The cell under the pointer, in the panel's box.
    const cell = (e) => {
      const d = this.drawing.get(el);
      const r = el.getBoundingClientRect();
      const lh = parseFloat(getComputedStyle(el).lineHeight) || 1;
      return { d, x: Math.max(0, Math.floor((e.clientX - r.left) / (d === undefined ? 1 : d.cw))), y: Math.max(0, Math.floor((e.clientY - r.top) / lh)) };
    };
    const pointer = (e, kind, extra) => {
      const { d, x, y } = cell(e);
      if (d === undefined || !d.panel.mounted) return;
      d.panel.send("widget.pointer", { input: { kind, x, y, ctrl: e.ctrlKey || e.metaKey, alt: e.altKey, shift: e.shiftKey, ...extra } });
    };
    el.addEventListener("mousedown", (e) => {
      e.preventDefault();
      pointer(e, "press", { button: buttonOf(e), clicks: Math.max(1, e.detail) });
    });
    el.addEventListener("mouseup", (e) => { pointer(e, "release", { button: buttonOf(e) }); });
    el.addEventListener("mousemove", (e) => {
      const { d, x, y } = cell(e);
      const at = `${x},${y}`;
      if (d === undefined || at === this.hovered) return;
      this.hovered = at;
      pointer(e, "move", {});
    });
    el.addEventListener("mouseleave", () => { this.hovered = ""; });
    el.addEventListener("wheel", (e) => {
      e.preventDefault();
      e.stopPropagation();
      const horizontal = e.shiftKey || Math.abs(e.deltaX) > Math.abs(e.deltaY);
      const amount = horizontal ? (e.deltaX || e.deltaY) : e.deltaY;
      pointer(e, "wheel", { delta: Math.sign(amount) * 3, axis: horizontal ? "horizontal" : "vertical" });
    }, { passive: false });
    el.addEventListener("contextmenu", (e) => { e.preventDefault(); e.stopPropagation(); });
  }
}
