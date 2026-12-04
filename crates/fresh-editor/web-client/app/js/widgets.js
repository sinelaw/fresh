// The editor's plugins' widget panels (`mountWidgetPanel`,
// `setPromptToolbar`), as the server hosts them for this client
// (`widget.*`, src/workspace_server/host/widgets.rs): laid out by the
// editor's own panel code, answered by its own widget behaviour, and sent
// back folded into cells. This client draws the cells (on the tree
// library, ../tree: only what changed from one frame to the next reaches
// the page) and sends the pointer, the keys and typed text back; it
// decides nothing about a widget.

import { rpc, failure } from "./rpc.js";
import { clustersOf, unitsOf, widthOf } from "./clusters.js";
import { mount } from "../tree/tree.js";
import { elementBackend } from "../tree/dom.js";
import { found, listOf, none, some } from "./maybe.js";

/** type WidgetRun = {
 *   text: String, fg: String | Null, bg: String | Null,
 *   bold: Boolean | Undefined, dim: Boolean | Undefined, italic: Boolean | Undefined,
 *   underline: Boolean | Undefined, reversed: Boolean | Undefined, strike: Boolean | Undefined,
 * } */
/** type WidgetEventOut = {
 *   widget_key: String,
 *   event_type: String,
 *   payload: Json,
 *   focus_key: String,
 * } */
/** type WidgetFrame = {
 *   plugin: String, panel: Number, rows: WidgetRun[][], cursor: Number[] | Null,
 *   focus_key: String, events: WidgetEventOut[], clipboard: String | Null,
 *   paste: Boolean, consumed: Boolean, action: String | Null, chord: String,
 *   pressed: Number[] | Null,
 *   keyboard: Boolean | Null, closed: Boolean, wake: Number | Null,
 *   at: Number[] | Null, scrim: Boolean,
 *   mirror: String[] | Null, reader: WidgetReader | Null,
 * } */
// Where a page's reader moved: `[row, byte in the row]` of its rows, the
// selection extended there when `extend`.
/** type WidgetReader = {at: Number[], extend: Boolean} */
// What holds a panel: the buffer it is mounted into (none: the prompt's
// toolbar, a sidebar section); what a press on its own surface focuses;
// for a section, the keyboard it took or gave up and its closing; and the
// plugin mode its keys are read against ("" for none: the buffer's mode,
// as the editor gives a pane's panel) with what runs a command of it;
// for a page, its rows kept as its buffer's text and its buffer's caret
// seated where its reader moved (`[row, byte]`, extending the selection).
/** type WidgetHolder = {
 *   bufferId: Number | Null,
 *   focus: () => Undefined,
 *   keyboard: (Boolean) => Undefined,
 *   closed: () => Undefined,
 *   mode: () => String,
 *   run: (String) => Undefined,
 *   mirrored: (String[]) => Undefined,
 *   seat: (Number[], Boolean) => Undefined,
 * } */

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

// A run's text, in the span open in `b`: printable ASCII as it is, any
// other cluster in a box exactly its columns wide (the cells the server
// folded it into), the ASCII between in spans of its own.
/** function runText(b: Builder, text: String) => Undefined */
function runText(b, text) {
  const c = clustersOf(text);
  if (c.ascii) { b.text(text); return; }
  let plain = "";
  let at = 0;
  for (let k = 0; k < c.n; k++) {
    const units = unitsOf(c, k);
    const s = text.slice(at, at + units);
    at += units;
    if (units === 1 && widthOf(c, k) === 1 && s >= " " && s <= "~") { plain += s; continue; }
    if (plain !== "") { b.leaf("span", "", "", plain); plain = ""; }
    b.leaf("span", "", `cl w${Math.min(2, widthOf(c, k))}`, s);
  }
  if (plain !== "") b.leaf("span", "", "", plain);
}

// A frame's rows of runs and its caret (none: it shows none), cells `cw`
// px wide: a widget panel's, or the file browser's (file_browser.js).
/** function frameView(
 *   b: Builder,
 *   rows: WidgetRun[][],
 *   cursor: Number[] | Null,
 *   cw: Number,
 * ) => Undefined */
export function frameView(b, rows, cursor, cw) {
  rows.forEach((runs, i) => {
    b.open("div", `r${i}`, "row");
    runs.forEach((r, k) => {
      b.open("span", `s${k}`, "");
      const css = runStyle(r);
      if (css !== "") b.attr("style", css);
      runText(b, r.text);
      b.close();
    });
    b.close();
  });
  for (const [x, y] of listOf(cursor)) {
    b.leaf("div", "caret", "caret", "");
    b.style("left", `${x * cw}px`);
    b.style("top", `calc(${y} * var(--lh))`);
    b.style("height", "var(--lh)");
  }
}

// An element drawing a panel (none: it draws nothing now), its cells `cw`
// px wide, and the tree drawing into it.
/** type Drawing = {panel: WidgetPanel[], cw: Number, ui: Ui} */

// The pointer's button as the server names it.
/** function buttonOf(e: DomEvent<El>) => String */
function buttonOf(e) { return e.button === 2 ? "right" : e.button === 1 ? "middle" : "left"; }

// The server's answer to operation `o` on `plugin`'s panel `panel`.
/** function widgetRequest(plugin: String, panel: Number, o: WidgetOp) => Promise<WidgetFrame> */
function widgetRequest(plugin, panel, o) {
  // (Each operation's request is of its own type: its arguments are
  // spread in where the operation is known.)
  switch (o.op) {
    case "widget.mount": return rpc(o.op, { plugin, panel, ...o.args });
    case "widget.resize": return rpc(o.op, { plugin, panel, ...o.args });
    case "widget.update": return rpc(o.op, { plugin, panel, ...o.args });
    case "widget.mutate": return rpc(o.op, { plugin, panel, ...o.args });
    case "widget.command": return rpc(o.op, { plugin, panel, ...o.args });
    case "widget.key": return rpc(o.op, { plugin, panel, ...o.args });
    case "widget.text": return rpc(o.op, { plugin, panel, ...o.args });
    case "widget.toggle": return rpc(o.op, { plugin, panel, ...o.args });
    case "widget.pointer": return rpc(o.op, { plugin, panel, ...o.args });
    case "widget.focus": return rpc(o.op, { plugin, panel, ...o.args });
    case "widget.close": return rpc(o.op, { plugin, panel, ...o.args });
    case "widget.floating": return rpc(o.op, { plugin, panel, ...o.args });
    case "widget.tick": return rpc(o.op, { plugin, panel, ...o.args });
    case "widget.read": return rpc(o.op, { plugin, panel, ...o.args });
  }
}

// The pointer over `el`, which draws a frame of cells `cw()` px wide, sent
// as the server takes it (`send`): a press, a move into another cell, the
// release, the wheel; the context menu is the frame's, not the page's.
/** function listenPointer(
 *   el: El,
 *   cw: () => Number,
 *   send: (PointerInput) => Undefined,
 * ) => Undefined */
export function listenPointer(el, cw, send) {
  // The cell under the pointer, in the box (outside it, a cell off its
  // edge: a drag let go there is let go off every row).
  const cell = (e) => {
    const r = el.getBoundingClientRect();
    const lh = parseFloat(getComputedStyle(el).lineHeight) || 1;
    return { x: Math.floor((e.clientX - r.left) / cw()), y: Math.floor((e.clientY - r.top) / lh) };
  };
  // (`button` and `clicks` for a press or release, `delta` and `axis` for
  // a wheel: "" and 0 for the others, as the server takes them.)
  /** const pointer: (DomEvent<El>, String, String, Number, Number, String) => Undefined */
  const pointer = (e, kind, button, clicks, delta, axis) => {
    const { x, y } = cell(e);
    send({ kind, x, y, button, clicks, delta, axis, ctrl: e.ctrlKey || e.metaKey, alt: e.altKey, shift: e.shiftKey });
  };
  // The cell the pointer was last reported over: a move into another cell
  // is reported.
  let hovered = "";
  /** const moved: (DomEvent<El>) => Undefined */
  const moved = (e) => {
    const { x, y } = cell(e);
    const at = `${x},${y}`;
    if (at === hovered) return;
    hovered = at;
    pointer(e, "move", "", 0, 0, "");
  };
  // A press holds the pointer until it is let go, wherever it goes (a row
  // or a card dragged, a text selection): its moves and its release are
  // the frame's, as the tree's capture has them.
  el.addEventListener("mousedown", (e) => {
    e.preventDefault();
    pointer(e, "press", buttonOf(e), Math.max(1, e.detail), 0, "");
    /** const away: (DomEvent<El>) => Undefined */
    const away = (m) => { if (m.target === null || !el.contains(m.target)) moved(m); };
    /** const up: (DomEvent<El>) => Undefined */
    const up = (u) => {
      window.removeEventListener("mousemove", away);
      window.removeEventListener("mouseup", up);
      pointer(u, "release", buttonOf(u), 0, 0, "");
    };
    window.addEventListener("mousemove", away);
    window.addEventListener("mouseup", up);
  });
  el.addEventListener("mousemove", moved);
  el.addEventListener("mouseleave", () => { hovered = ""; });
  el.addEventListener("wheel", (e) => {
    e.preventDefault();
    e.stopPropagation();
    const horizontal = e.shiftKey || Math.abs(e.deltaX) > Math.abs(e.deltaY);
    const amount = horizontal ? (e.deltaX || e.deltaY) : e.deltaY;
    pointer(e, "wheel", "", 0, Math.sign(amount) * 3, horizontal ? "horizontal" : "vertical");
  }, { passive: false });
  el.addEventListener("contextmenu", (e) => { e.preventDefault(); e.stopPropagation(); });
}

// Operation `o` as the server takes it, `frame` the panel's last: a
// pointer at a cell of a floating panel's box is at that cell of the
// page, which is the panel's box on the server (a press outside it is a
// press away from it).
/** function placed(o: WidgetOp, frame: WidgetFrame | Null) => WidgetOp */
function placed(o, frame) {
  if (o.op !== "widget.pointer") return o;
  for (const f of listOf(frame)) for (const [x, y] of listOf(f.at)) return { op: "widget.pointer", args: { input: { ...o.args.input, x: o.args.input.x + x, y: o.args.input.y + y } } };
  return o;
}

// One of a plugin's panels: what the server last drew of it, and the
// operations on it, sent in order.
export class WidgetPanel {
  /** method constructor(
   *   panels: WidgetPanels,
   *   plugin: String,
   *   id: Number,
   *   holder: WidgetHolder,
   *   spec: Json,
   *   options: Json,
   *   place: String,
   * ) => Undefined */
  constructor(panels, plugin, id, holder, spec, options, place) {
    /** this.panels: WidgetPanels */
    this.panels = panels;
    /** this.plugin: String */
    this.plugin = plugin;
    /** this.id: Number */
    this.id = id;
    // What a press on the panel's own surface focuses, and the buffer it
    // is mounted into (none: the prompt's toolbar).
    /** this.holder: WidgetHolder */
    this.holder = holder;
    // The spec and options to mount with, until it is mounted (it is
    // mounted once it has a box: shown somewhere).
    /** this.spec: Json */
    this.spec = spec;
    /** this.options: Json */
    this.options = options;
    // What it is, as the server describes it: "pane" (a buffer's),
    // "section" (a sidebar section's body), "toolbar" (a prompt's, as
    // tall as its controls: its frame has the rows it took) or "floating"
    // (floating.js: its box is the page, the frame's cells the panel's
    // box in it, at the frame's `at`).
    /** this.place: String */
    this.place = place;
    // A floating panel's mount arguments (none: not one).
    /** this.floating: FloatArgs | Null */
    this.floating = null;
    // A pane's panel's compose column (`setLayoutHints`' `composeWidth`;
    // none: the pane's width).
    /** this.compose: Number | Null */
    this.compose = null;
    // The compose column it was mounted or last resized with.
    /** this.composed: Number | Null */
    this.composed = null;
    // Whether it is a page (`options.page`: its frames carry its rows), its
    // buffer's caret its reader.
    this.page = false;
    this.mounted = false;
    this.gone = false;
    // Its close sent (`widget.close`): the server drops it, so it is not
    // unmounted again.
    this.closing = false;
    // Operations asked for before it was mounted, run in order after.
    /** this.pending: WidgetOp[] */
    this.pending = [];
    /** this.frame: WidgetFrame | Null */
    this.frame = null;
    // The box it was mounted or last resized to, in cells.
    this.size = [0, 0];
    // The elements drawing it.
    /** this.shownIn: Set<El> */
    this.shownIn = new Set();
    this.queue = Promise.resolve(undefined);
    // A frame it owes (`wake`: something in it is moving) is asked for.
    this.ticking = false;
  }

  get focusKey() { return listOf(this.frame).map((f) => f.focus_key).at(0) ?? ""; }

  // Operation `o` on this panel, after the ones before it: resolves with
  // its frame, applied (none: the panel is not mounted, has gone, or the
  // operation failed, which is reported).
  /** method send(o: WidgetOp) => Promise<WidgetFrame | Null> */
  send(o) {
    if (!this.mounted && o.op !== "widget.mount") {
      if (o.op === "widget.update") { for (const spec of found(o.args.spec)) this.spec = spec; return Promise.resolve(none()); }
      this.pending.push(o);
      return Promise.resolve(none());
    }
    // A close is sent even after the panel went here: the server drops it
    // and tells its plugin.
    if (o.op === "widget.close") this.closing = true;
    const run = this.queue.then(async () => {
      if (this.gone && o.op !== "widget.close") return none();
      const f = await widgetRequest(this.plugin, this.id, placed(o, this.frame));
      if (o.op === "widget.mount") this.mounted = true;
      await this.panels.apply(this, f);
      return some(f);
    });
    this.queue = run.then(() => undefined).catch((e) => { this.panels.report(this, o.op, e); });
    return run.catch((_e) => none());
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
      this.composed = this.compose;
      this.send({ op: "widget.mount", args: { spec: this.spec, options: this.options, width: cols, height: rows, theme: this.panels.theme(), place: this.place, floating: this.floating, compose: this.compose } })
        .then((f) => {
          if (f === null) return;
          const later = this.pending;
          this.pending = [];
          for (const o of later) this.send(o);
        });
    } else if (this.mounted && (this.size[0] !== cols || this.size[1] !== rows || this.composed !== this.compose)) {
      this.size = [cols, rows];
      this.composed = this.compose;
      this.send({ op: "widget.resize", args: { width: cols, height: rows, compose: this.compose } });
    }
    this.panels.draw(el);
  }

  // Its buffer composed into a column `cols` wide (none: the pane's
  // width), as the editor lays a pane's panel out in it: laid out again
  // there, when that changed, as it is next shown.
  /** method composeAt(cols: Number | Null) => Undefined */
  composeAt(cols) { this.compose = cols; }

  // The caret of a page's buffer at `[row, byte]`, selecting from
  // `anchor` (none: no selection), moved by this client's motions: the
  // page's reader follows it (`widget.read`).
  /** method read(at: Number[], anchor: Number[] | Null) => Undefined */
  read(at, anchor) { this.send({ op: "widget.read", args: { at, anchor } }); }

  // No longer drawn in `el`.
  /** method hide(el: El) => Undefined */
  hide(el) { this.shownIn.delete(el); }

  // Key `key` (the keymap's name for it, one key) to the panel, read
  // against its holder's mode: the server holds a chord's keys as they
  // come, and a command of the mode it runs is run here (`apply`).
  // Resolves with the answer: whether the panel took it, and the chord
  // typed so far. `text` is the character it typed, if any (`typedBy`).
  /** method key(key: String, text: String) => Promise<WidgetFrame | Null> */
  key(key, text) { return this.send({ op: "widget.key", args: { key, text, mode: this.holder.mode() } }); }

  // Asked again in `ms` ms (`widget.tick`): a move preview typing, a
  // board card's gaps, step on the server's clock; one ask at a time.
  /** method wakeIn(ms: Number) => Undefined */
  wakeIn(ms) {
    if (this.ticking) return;
    this.ticking = true;
    setTimeout(() => {
      this.ticking = false;
      if (!this.gone) this.send({ op: "widget.tick", args: {} });
    }, ms);
  }

  /** method unmount() => Undefined */
  unmount() {
    const was = this.mounted;
    this.gone = true;
    this.pending = [];
    this.shownIn.clear();
    if (was && !this.closing) this.queue = this.queue.then(() => rpc("widget.unmount", { plugin: this.plugin, panel: this.id })).then(() => undefined).catch((e) => { this.panels.report(this, "widget.unmount", e); });
  }
}

// Every widget panel of this client's plugins.
export class WidgetPanels {
  // `hear(plugin, args)`: the plugin's `widget_event` hook, with `args`.
  // `themeKey()`: the theme the page shows. `report(text)`: a failure.
  /** method constructor(
   *   hear: (String, WidgetEvent) => Undefined,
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
    // Each element drawing a panel (an element of the page with an id):
    // the panel and its cell width, and the tree drawing it.
    /** this.drawing: Map<El, Drawing> */
    this.drawing = new Map();
    // The tree backend an element draws through: the page's (the tests
    // draw on the memory backend).
    /** this.backendOf: (El) => Backend */
    this.backendOf = (el) => elementBackend(el);
  }

  theme() { return this.themeKey(); }

  /** method report(p: WidgetPanel, op: String, e: Error) => Undefined */
  report(p, op, e) { this.reporter(`plugin ${p.plugin}: ${op} (panel ${p.id}): ${failure(e)}`); }

  /** method get(plugin: String, id: Number) => WidgetPanel[] */
  get(plugin, id) { const p = this.panels.get(`${plugin}\0${id}`); return p === undefined ? [] : [p]; }

  // The panel mounted into buffer `id` (a list of at most one).
  /** method ofBuffer(id: Number) => WidgetPanel[] */
  ofBuffer(id) { return [...this.panels.values()].filter((p) => p.holder.bufferId === id).slice(0, 1); }

  // A new panel, `place` as the server describes it (one of the same name
  // goes first).
  /** method mount(
   *   plugin: String,
   *   id: Number,
   *   holder: WidgetHolder,
   *   spec: Json,
   *   options: Json,
   *   place: String,
   * ) => WidgetPanel */
  mount(plugin, id, holder, spec, options, place) {
    const p = new WidgetPanel(this, plugin, id, holder, spec, options, place);
    // One queue per panel id: the new panel's operations go after the old
    // one's, its unmount last, so the server never sees the new panel's
    // mount ahead of the old one's unmount (which would drop the new one).
    for (const old of this.get(plugin, id)) {
      this.unmount(old);
      p.queue = old.queue;
    }
    this.panels.set(`${plugin}\0${id}`, p);
    return p;
  }

  /** method unmount(p: WidgetPanel) => Undefined */
  unmount(p) {
    if (this.panels.get(`${p.plugin}\0${p.id}`) === p) this.panels.delete(`${p.plugin}\0${p.id}`);
    // Its elements draw nothing (until another panel is shown in them).
    for (const el of p.shownIn) for (const d of found(this.drawing.get(el))) if (d.panel.includes(p)) { d.panel = []; d.ui.flush(); }
    p.unmount();
  }

  // Frame `f`, the server's answer for panel `p`: drawn, and what it did
  // done here (the plugin hears its events; a copy goes to the clipboard;
  // a paste is asked for; a press on the panel's own surface focuses what
  // holds it; a section's keyboard moves; a command of the panel's mode
  // runs; a closed section goes, the server having dropped it).
  /** method apply(p: WidgetPanel, f: WidgetFrame) => Promise<Undefined> */
  async apply(p, f) {
    p.frame = f;
    for (const el of p.shownIn) this.draw(el);
    for (const text of listOf(f.clipboard)) await navigator.clipboard.writeText(text);
    if (f.pressed !== null) p.holder.focus();
    for (const on of listOf(f.keyboard)) p.holder.keyboard(on);
    for (const action of listOf(f.action)) p.holder.run(action);
    for (const ms of listOf(f.wake)) p.wakeIn(ms);
    // A page's rows first, then its reader in them.
    for (const rows of listOf(f.mirror)) { p.page = true; p.holder.mirrored(rows); }
    for (const r of listOf(f.reader)) p.holder.seat(r.at, r.extend);
    for (const ev of f.events) {
      this.hear(p.plugin, { window_id: 0, panel_id: p.id, widget_key: ev.widget_key, event_type: ev.event_type, payload: ev.payload, focus_key: ev.focus_key });
    }
    if (f.closed) {
      p.mounted = false;
      this.unmount(p);
      p.holder.closed();
      return;
    }
    if (f.paste) {
      const text = await navigator.clipboard.readText();
      if (text !== "") p.send({ op: "widget.text", args: { text } });
    }
  }

  // Every panel in theme `key` from now on.
  /** method retheme(key: String) => Undefined */
  retheme(key) {
    if (![...this.panels.values()].some((p) => p.mounted)) return;
    rpc("widget.theme", { theme: key }).then(async ({ frames }) => {
      for (const f of frames) for (const p of this.get(f.plugin, f.panel)) await this.apply(p, f);
    }).catch((e) => { this.reporter(`widget panels: theme ${key}: ${failure(e)}`); });
  }

  // What `el` draws, drawn as its panel last answered: a floating panel's
  // cells at the corner of the page its box is at (style.css), the page
  // dimmed behind a centred one.
  /** method draw(el: El) => Undefined */
  draw(el) {
    for (const d of found(this.drawing.get(el))) {
      el.style.setProperty("--cw", `${d.cw}px`);
      for (const p of d.panel) {
        for (const f of listOf(p.frame)) {
          for (const [x, y] of listOf(f.at)) {
            el.style.setProperty("--fx", String(x));
            el.style.setProperty("--fy", String(y));
            if (f.scrim) el.classList.add("scrim");
            else el.classList.remove("scrim");
          }
        }
      }
      d.ui.flush();
    }
  }

  // `el` draws panel `p` (cells `cw` px wide); its pointer events go to it.
  /** method bind(el: El, p: WidgetPanel, cw: Number) => Undefined */
  bind(el, p, cw) {
    const had = this.drawing.get(el);
    for (const d of found(had)) {
      for (const q of d.panel) if (q !== p) q.hide(el);
      d.panel = [p];
      d.cw = cw;
    }
    if (had !== undefined) return;
    /** const d: Drawing */
    const d = { panel: [p], cw, ui: mount(this.backendOf(el), (b) => { for (const q of d.panel) for (const f of listOf(q.frame)) frameView(b, f.rows, f.cursor, d.cw); }) };
    this.drawing.set(el, d);
    listenPointer(el, () => d.cw, (input) => { for (const q of d.panel) if (q.mounted) q.send({ op: "widget.pointer", args: { input } }); });
  }
}
