// Composite buffers (a plugin's side-by-side diff: the editor's
// `createCompositeBuffer`), laid out by the server with the editor's own
// composite code (`composite.*`): its alignment of the sources' lines,
// each split's cursor and every move of it (keys, hunk jumps, clicks,
// scrolling, copying), and the rows on screen, each pane's line laid out
// in cells by the editor's composite renderer (tabs expanded, each
// character its display width). This client draws the frame it answers,
// as the editor's composite renderer draws one: a header of the panes'
// labels, then each row's panes (a line number and the line's cells,
// coloured by its source buffer's syntax, on the row's diff colour, its
// changed characters and the selection marked) with a separator between
// them, and `~` past the last row. Each split showing a composite has a
// view of its own on the server, as the editor keeps one per split.

import { rpc, failure } from "./rpc.js";
import { escapeHtml } from "./dom.js";
import { themed } from "./highlight.js";
import { synAt } from "./paint.js";
import { isPrintable } from "./clusters.js";
import { listOf, found, some, none } from "./maybe.js";

// A pane of a frame: its label, its width (its gutter's included) and
// the first column shown.
/** type CompositePane = {label: String, width: Number, left_column: Number} */
// A cell of a pane's line, as the editor lays it out: its text (a
// character, with any zero-width ones after it), its columns, the UTF-16
// index in the line of the character it shows (none: no source
// character), and whether it is changed, selected or the cursor's.
/** type CompositeCell = {
 *   text: String,
 *   width: Number,
 *   at: Number | Null,
 *   changed: Boolean,
 *   selected: Boolean,
 *   cursor: Boolean,
 * } */
// A pane's line on a row: its cells from the pane's first column shown,
// then `pad` blank columns, the cursor `pad_cursor` columns into them.
/** type CompositeLine = {cells: CompositeCell[], pad: Number, pad_cursor: Number | Null} */
// A row on screen: its kind, each pane's line number (none: a padding
// row there) and line as laid out (none: a padding row, or a line its
// source no longer has), and the focused pane's selected columns (`end`
// none: to the line's end).
/** type CompositeRow = {
 *   kind: String,
 *   lines: (Number | Null)[],
 *   cells: (CompositeLine | Null)[],
 *   selection: [Number, Number | Null] | Null,
 * } */
// The server's answer: the composite as a split shows it, and what the
// act did.
/** type CompositeFrame = {
 *   rows: Number,
 *   scroll_row: Number,
 *   cursor_row: Number,
 *   cursor_column: Number,
 *   focused_pane: Number,
 *   panes: CompositePane[],
 *   separator_width: Number,
 *   gutter_width: Number,
 *   visible: CompositeRow[],
 *   cursor_lines: (Number | Null)[],
 *   consumed: Boolean,
 *   action: EditorBinding | Null,
 *   copied: String | Null,
 *   no_hunk: Boolean,
 * } */
// What is done to a composite before its frame is made.
/** type CompositeAct =
 *   | {kind: "key", key: String}
 *   | {kind: "action", action: String}
 *   | {kind: "click", x: Number, row: Number}
 *   | {kind: "scroll", delta: Number}
 *   | {kind: "line", pane: Number, line: Number} */
// Where a composite is drawn: whether its split is the active one (the
// cursor is drawn only there), its cells' width, and each pane's line's
// syntax spans (UTF-16 indices).
/** type CompositeDrawing = {active: Boolean, cw: Number, syntax: (Number, Number) => Span[]} */
// A split showing a composite: the element it is drawn in, how, the size
// it was last shown at in cells (its header row included), and the frame
// last answered for it.
/** type CompositeShown = {
 *   el: El,
 *   d: CompositeDrawing,
 *   size: Number[],
 *   frame: CompositeFrame | Null,
 * } */

// The diff colour of each kind of row.
/** const ROW_BG: Map<String, String> */
const ROW_BG = new Map([["addition", "editor.diff_add_bg"], ["deletion", "editor.diff_remove_bg"], ["modification", "editor.diff_modify_bg"], ["hunk_header", "editor.current_line_bg"]]);

// The colour of a changed character on a row of `kind` in pane `pane`.
/** function highlightOf(kind: String, pane: Number) => String | Null */
function highlightOf(kind, pane) {
  if (kind === "deletion" || (kind === "modification" && pane === 0)) return themed("editor.diff_remove_highlight_bg");
  if (kind === "addition" || kind === "modification") return themed("editor.diff_add_highlight_bg");
  return null;
}

// A run of cells as HTML: `html` in colours `fg` and `bg` (none: the
// editor's).
/** function runHtml(html: String, fg: String | Null, bg: String | Null) => String */
function runHtml(html, fg, bg) {
  if (html === "") return "";
  const css = (fg === null ? "" : `color:${fg};`) + (bg === null ? "" : `background:${bg};`);
  return css === "" ? html : `<span style="${css}">${html}</span>`;
}
/** function run(text: String, fg: String | Null, bg: String | Null) => String */
function run(text, fg, bg) { return runHtml(escapeHtml(text), fg, bg); }

// A cell's text as HTML: a printable ASCII character as it is, any other
// in a box exactly its columns wide (as a row draws a cluster).
/** function cellHtml(c: CompositeCell) => String */
function cellHtml(c) {
  return isPrintable(c.text) ? escapeHtml(c.text) : `<span class="cl w${Math.min(c.width, 2)}">${escapeHtml(c.text)}</span>`;
}

// Pane `pane` of row `r` as HTML: its line number in the gutter, then its
// cells, each in its syntax colour on the row's (or the cursor row's)
// ground, a changed or selected cell marked, the cursor's cell reversed
// (`cursorHere`: the row holds the cursor in this pane, in the active
// split), then the pane's blank rest.
/** function paneCells(
 *   f: CompositeFrame,
 *   r: CompositeRow,
 *   pane: Number,
 *   cursorHere: Boolean,
 *   ground: String | Null,
 *   spans: Span[],
 * ) => String */
function paneCells(f, r, pane, cursorHere, ground, spans) {
  const p = f.panes[pane];
  const gutter = f.gutter_width;
  const room = Math.max(0, p.width - gutter);
  const lineFg = themed("editor.line_number_fg");
  const sel = pane === f.focused_pane ? listOf(r.selection) : [];
  const selBg = themed("editor.selection_bg");
  const line = r.lines[pane] ?? null;
  if (line === null) {
    // A padding row: blank, selected whole when the selection spans it.
    const bg = sel.some(([s, e]) => s === 0 && e === null) ? selBg : ground;
    if (cursorHere && f.cursor_column === 0) return run(" ".repeat(gutter), lineFg, bg) + run(" ", "var(--bg)", "var(--fg)") + run(" ".repeat(Math.max(0, room - 1)), null, bg);
    return run(" ".repeat(p.width), null, bg);
  }
  const number = run(`${String(line + 1).padStart(gutter - 1)} `, lineFg, ground);
  const laid = r.cells[pane] ?? null;
  // A line its source no longer has: its number, and blank.
  if (laid === null) return number + run(" ".repeat(room), null, ground);
  let html = number;
  const hl = highlightOf(r.kind, pane);
  // Cells of one style are drawn as one run.
  let pending = "";
  /** let pfg: String | Null */
  let pfg = null;
  /** let pbg: String | Null */
  let pbg = null;
  const flush = () => { html += runHtml(pending, pfg, pbg); pending = ""; };
  for (const c of laid.cells) {
    const syn = synAt(spans, c.at ?? -1);
    const cursor = cursorHere && c.cursor;
    const fg = cursor ? "var(--bg)" : syn.fg;
    const bg = cursor ? "var(--fg)" : c.selected ? selBg : c.changed && hl !== null ? hl : syn.bg ?? ground;
    if (fg !== pfg || bg !== pbg) { flush(); pfg = fg; pbg = bg; }
    pending += cellHtml(c);
  }
  flush();
  // The blank rest of the pane, the cursor in it when it is past the text.
  for (const at of cursorHere ? listOf(laid.pad_cursor) : []) {
    return html + run(" ".repeat(at), null, ground) + run(" ", "var(--bg)", "var(--fg)") + run(" ".repeat(Math.max(0, laid.pad - at - 1)), null, ground);
  }
  return html + run(" ".repeat(laid.pad), null, ground);
}

// Frame `f` drawn `rows` rows high (its header's included) as HTML.
/** function frameHtml(f: CompositeFrame, rows: Number, d: CompositeDrawing) => String */
export function frameHtml(f, rows, d) {
  const sepFg = themed("ui.split_separator_fg");
  const sep = run("│".repeat(f.separator_width), sepFg, null);
  /** const cell: (Number, String) => String */
  const cell = (w, html) => `<span class="cpane" style="width:${w * d.cw}px">${html}</span>`;
  /** const joined: (String[]) => String */
  const joined = (parts) => parts.map((h, i) => cell(f.panes[i].width, h)).join(sep);
  // The header: the panes' labels, the focused one's as the active tab.
  const header = f.panes.map((p, i) => {
    const on = i === f.focused_pane;
    const label = ` ${p.label}`.padEnd(p.width).slice(0, p.width);
    return run(label, themed(on ? "ui.tab_active_fg" : "ui.tab_inactive_fg"), themed(on ? "ui.tab_active_bg" : "ui.tab_inactive_bg"));
  });
  let html = `<div class="crow">${joined(header)}</div>`;
  const eofFg = themed("editor.line_number_fg");
  for (let y = 0; y < rows - 1; y++) {
    const at = f.scroll_row + y;
    const r = f.visible[y];
    if (r === undefined) {
      html += `<div class="crow">${joined(f.panes.map((p) => run("~".padEnd(p.width), eofFg, null)))}</div>`;
      continue;
    }
    const isCursorRow = at === f.cursor_row;
    const rowBg = ROW_BG.get(r.kind);
    const parts = f.panes.map((_p, i) => {
      const focused = i === f.focused_pane;
      const ground = isCursorRow && focused && d.active ? themed("editor.current_line_bg") : rowBg === undefined ? null : themed(rowBg);
      const line = r.lines[i] ?? null;
      const spans = line === null ? [] : d.syntax(i, line);
      return paneCells(f, r, i, isCursorRow && focused && d.active, ground, spans);
    });
    html += `<div class="crow">${joined(parts)}</div>`;
  }
  return html;
}

// One composite buffer: the server's composite, the buffer of this
// client's that shows it, its sources' buffers, and each split showing
// it (by the split's id), drawn with the frame last answered for it.
export class CompositeView {
  /** method constructor(
   *   id: Number,
   *   bufferId: Number,
   *   sources: Number[],
   *   report: (String) => Undefined,
   * ) => Undefined */
  constructor(id, bufferId, sources, report) {
    /** this.id: Number */
    this.id = id;
    /** this.bufferId: Number */
    this.bufferId = bufferId;
    /** this.sources: Number[] */
    this.sources = sources;
    /** this.report: (String) => Undefined */
    this.report = report;
    /** this.shown: Map<Number, CompositeShown> */
    this.shown = new Map();
    /** this.queue: Promise<Undefined> */
    this.queue = Promise.resolve(undefined);
    this.gone = false;
  }

  // Run `f` after what was asked before (none when it has gone): a
  // refusal is reported.
  /** method after(what: String, f: () => Promise<Undefined>) => Undefined */
  after(what, f) {
    this.queue = this.queue.then(async () => { if (!this.gone) await f(); }).catch((e) => { this.report(`composite ${this.id}: ${what}: ${failure(e)}`); });
  }

  // Act `act` on split `split`'s view of it (none: its frame as it is),
  // after the acts before it, at the size that split last showed it:
  // resolves with the frame, drawn (none: it has gone, or the act was
  // refused, which is reported unless the caller wants the refusal:
  // `throws`).
  /** method send(
   *   split: Number,
   *   act: CompositeAct | Null,
   *   throws: Boolean,
   * ) => Promise<CompositeFrame | Null> */
  send(split, act, throws) {
    const run = this.queue.then(async () => {
      if (this.gone) return none();
      const s = this.shown.get(split);
      const [w, h] = s === undefined ? [0, 0] : s.size;
      /** const f: CompositeFrame */
      const f = await rpc("composite.view", { composite: this.id, split, width: w > 0 ? w : null, height: h > 0 ? h : null, act });
      for (const now of found(this.shown.get(split))) { now.frame = f; this.draw(split); }
      return some(f);
    });
    this.queue = run.then(() => undefined).catch((e) => { if (!throws) this.report(`composite ${this.id}: ${failure(e)}`); });
    return throws ? run : run.catch((_e) => none());
  }

  // Shown in split `split`'s element `el`, `cols` by `rows` cells: asked
  // again at that size when it changed, drawn as last answered.
  /** method show(
   *   split: Number,
   *   el: El,
   *   cols: Number,
   *   rows: Number,
   *   d: CompositeDrawing,
   * ) => Undefined */
  show(split, el, cols, rows, d) {
    const s = this.shown.get(split) ?? { el, d, size: [0, 0], frame: none() };
    s.el = el;
    s.d = d;
    this.shown.set(split, s);
    // (Asked once for its first frame, and again at a new size.)
    if (cols > 0 && rows > 0 && (s.size[0] !== cols || s.size[1] !== rows)) {
      s.size = [cols, rows];
      this.send(split, null, false);
    }
    this.draw(split);
  }

  // No longer shown in split `split` (what it drew there goes with it; the
  // server keeps the split's view, as the editor does).
  /** method hide(split: Number) => Undefined */
  hide(split) {
    for (const s of found(this.shown.get(split))) s.el.textContent = "";
    this.shown.delete(split);
  }

  /** method draw(split: Number) => Undefined */
  draw(split) {
    for (const s of found(this.shown.get(split))) {
      // (A wide cell's box is two of its cells wide.)
      s.el.style.setProperty("--cw", `${s.d.cw}px`);
      for (const f of listOf(s.frame)) { s.el.innerHTML = frameHtml(f, Math.max(1, s.size[1]), s.d); return; }
      s.el.textContent = "";
    }
  }

  // Every split's frame asked for again: its sources changed.
  /** method refresh() => Undefined */
  refresh() { for (const split of this.shown.keys()) this.send(split, null, false); }

  // Split `split`'s frame as it is once the acts sent before are done
  // (asked for, if it has none yet).
  /** method current(split: Number) => Promise<CompositeFrame | Null> */
  async current(split) {
    await this.queue;
    for (const s of found(this.shown.get(split))) for (const f of listOf(s.frame)) return some(f);
    return await this.send(split, null, false);
  }

  // Pane `pane`'s source, a buffer of this client's, changed: its text
  // (when it comes) sent, and the splits drawn again.
  /** method sourceText(pane: Number, text: Promise<String>) => Undefined */
  sourceText(pane, text) {
    this.after("source", async () => { await rpc("composite.source", { composite: this.id, pane, text: await text }); });
    this.refresh();
  }

  // A document a pane reads changed: the splits drawn again once
  // `sequenced` (this client's edits to it are on the server).
  /** method sourceDoc(sequenced: Promise<Undefined>) => Undefined */
  sourceDoc(sequenced) {
    this.after("source", () => sequenced);
    this.refresh();
  }

  // Aligned again by `hunks` (`updateCompositeAlignment`), over the
  // sources as they are then; the splits drawn again.
  /** method align(hunks: PluginValue) => Undefined */
  align(hunks) {
    this.after("align", async () => { await rpc("composite.align", { composite: this.id, hunks }); });
    this.refresh();
  }

  // The server lets it go.
  /** method close() => Undefined */
  close() {
    this.gone = true;
    this.shown.clear();
    this.queue = this.queue.then(() => rpc("composite.close", { composite: this.id })).then(() => undefined).catch((e) => { this.report(`composite ${this.id}: ${failure(e)}`); });
  }
}

// A composite as the active split shows it: what a key pressed there is
// sent to.
export class CompositeIn {
  /** method constructor(view: CompositeView, split: Number) => Undefined */
  constructor(view, split) {
    /** this.view: CompositeView */
    this.view = view;
    /** this.split: Number */
    this.split = split;
  }
  /** method send(act: CompositeAct | Null, throws: Boolean) => Promise<CompositeFrame | Null> */
  send(act, throws) { return this.view.send(this.split, act, throws); }
  /** method current() => Promise<CompositeFrame | Null> */
  current() { return this.view.current(this.split); }
}

// Every composite of this client, by the buffer showing it.
export class Composites {
  constructor() {
    /** this.byBuffer: Map<Number, CompositeView> */
    this.byBuffer = new Map();
  }
  /** method add(c: CompositeView) => Undefined */
  add(c) { this.byBuffer.set(c.bufferId, c); }
  // The composite buffer `id` shows (a list of at most one).
  /** method ofBuffer(id: Number) => CompositeView[] */
  ofBuffer(id) { return listOf(this.byBuffer.get(id) ?? null); }
  // Buffer `id`'s composite let go (none: it shows none).
  /** method remove(id: Number) => Boolean */
  remove(id) {
    const c = this.byBuffer.get(id);
    if (c === undefined) return false;
    this.byBuffer.delete(id);
    c.close();
    return true;
  }
  // Whether buffer `id` is the composite buffer `shown` or one of its
  // sources (it is drawn again when the source's colours come).
  /** method shows(shown: Number, id: Number) => Boolean */
  shows(shown, id) { return this.ofBuffer(shown).some((c) => c.sources.includes(id)); }
  // The composites buffer `id` is a source of.
  /** method ofSource(id: Number) => CompositeView[] */
  ofSource(id) { return [...this.byBuffer.values()].filter((c) => c.sources.includes(id)); }
}
