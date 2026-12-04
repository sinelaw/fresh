// Composite buffers (a plugin's side-by-side diff: the editor's
// `createCompositeBuffer`), laid out by the server with the editor's own
// composite code (`composite.*`): its alignment of the sources' lines,
// its cursor and every move of it (keys, hunk jumps, clicks, scrolling,
// copying), and the rows on screen. This client draws the frame it
// answers, as the editor's composite renderer draws one: a header of the
// panes' labels, then each row's panes (a line number and the line's
// text, coloured by its source buffer's syntax, on the row's diff
// colour, its changed characters and the selection marked) with a
// separator between them, and `~` past the last row.

import { rpc, failure } from "./rpc.js";
import { escapeHtml } from "./dom.js";
import { themed } from "./highlight.js";
import { synAt } from "./paint.js";
import { listOf, some, none } from "./maybe.js";

// A pane of a frame: its label, its width (its gutter's included) and
// the first column shown.
/** type CompositePane = {label: String, width: Number, left_column: Number} */
// A row on screen: its kind, each pane's line and its text (none: a
// padding row there), each pane's changed characters, and the focused
// pane's selected columns (`end` none: to the line's end).
/** type CompositeRow = {
 *   kind: String,
 *   lines: (Number | Null)[],
 *   texts: (String | Null)[],
 *   inline: [Number, Number][][],
 *   selection: [Number, Number | Null] | Null,
 * } */
// The server's answer: the composite as drawn, and what the act did.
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

// A run of cells as HTML: `text` in colours `fg` and `bg` (none: the
// editor's).
/** function run(text: String, fg: String | Null, bg: String | Null) => String */
function run(text, fg, bg) {
  if (text === "") return "";
  const css = (fg === null ? "" : `color:${fg};`) + (bg === null ? "" : `background:${bg};`);
  return css === "" ? escapeHtml(text) : `<span style="${css}">${escapeHtml(text)}</span>`;
}

// Pane `pane` of row `r` as HTML, `width` cells: its line number in the
// gutter, then its text from column `left` (a tab one cell), each cell in
// its syntax colour on the row's (or the cursor row's) ground, a changed
// or selected cell marked, the cursor's cell reversed.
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
  const text = r.texts[pane] ?? null;
  if (line === null || text === null) {
    // A padding row: blank, selected whole when the selection spans it.
    const bg = sel.some(([s, e]) => s === 0 && e === null) ? selBg : ground;
    if (cursorHere && f.cursor_column === 0) return run(" ".repeat(gutter), lineFg, bg) + run(" ", "var(--bg)", "var(--fg)") + run(" ".repeat(Math.max(0, room - 1)), null, bg);
    return run(" ".repeat(p.width), null, bg);
  }
  let html = run(`${String(line + 1).padStart(gutter - 1)} `, lineFg, ground);
  const changed = r.inline[pane] ?? [];
  const hl = highlightOf(r.kind, pane);
  const chars = Array.from(text);
  let u16 = 0;
  for (const c of chars.slice(0, p.left_column)) u16 += c.length;
  // Cells of one style are drawn as one run.
  let pending = "";
  /** let pfg: String | Null */
  let pfg = null;
  /** let pbg: String | Null */
  let pbg = null;
  const flush = () => { html += run(pending, pfg, pbg); pending = ""; };
  let drawn = 0;
  for (let i = p.left_column; i < chars.length && drawn < room; i++) {
    const c = chars[i];
    const syn = synAt(spans, u16);
    u16 += c.length;
    const selected = sel.some(([s, e]) => i >= s && (e === null || i < e));
    const marked = changed.some(([s, e]) => i >= s && i < e);
    const cursor = cursorHere && i === f.cursor_column;
    const fg = cursor ? "var(--bg)" : syn.fg;
    const bg = cursor ? "var(--fg)" : selected ? selBg : marked && hl !== null ? hl : syn.bg ?? ground;
    if (fg !== pfg || bg !== pbg) { flush(); pfg = fg; pbg = bg; }
    pending += c === "\t" ? " " : c;
    drawn += 1;
  }
  flush();
  // The cursor past the line's end, then the rest of the pane.
  if (cursorHere && f.cursor_column >= chars.length && drawn < room && f.cursor_column - p.left_column === drawn) {
    html += run(" ", "var(--bg)", "var(--fg)");
    drawn += 1;
  }
  const selToEnd = sel.some(([s, e]) => e === null && s <= Math.max(chars.length, p.left_column + drawn));
  return html + run(" ".repeat(Math.max(0, room - drawn)), null, selToEnd ? selBg : ground);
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
      const ground = isCursorRow && focused ? themed("editor.current_line_bg") : rowBg === undefined ? null : themed(rowBg);
      const line = r.lines[i] ?? null;
      const spans = line === null ? [] : d.syntax(i, line);
      return paneCells(f, r, i, isCursorRow && focused && d.active, ground, spans);
    });
    html += `<div class="crow">${joined(parts)}</div>`;
  }
  return html;
}

// One composite buffer: the server's composite, the buffer of this
// client's that shows it, its sources' buffers, and the frame last
// answered, drawn wherever it is shown.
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
    /** this.frame: CompositeFrame | Null */
    this.frame = null;
    // The size it was last shown at, in cells (its header row included).
    /** this.size: Number[] */
    this.size = [0, 0];
    /** this.shownIn: Map<El, CompositeDrawing> */
    this.shownIn = new Map();
    /** this.queue: Promise<Undefined> */
    this.queue = Promise.resolve(undefined);
    this.gone = false;
  }

  // Act `act` on it (none: its frame as it is), after the acts before it,
  // at the size it was last shown: resolves with the frame, drawn (none:
  // it has gone, or the act was refused, which is reported unless the
  // caller wants the refusal: `throws`).
  /** method send(act: CompositeAct | Null, throws: Boolean) => Promise<CompositeFrame | Null> */
  send(act, throws) {
    const run = this.queue.then(async () => {
      if (this.gone) return none();
      const [w, h] = this.size;
      /** const f: CompositeFrame */
      const f = await rpc("composite.view", { composite: this.id, width: w > 0 ? w : null, height: h > 0 ? h : null, act });
      this.frame = f;
      for (const el of this.shownIn.keys()) this.draw(el);
      return some(f);
    });
    this.queue = run.then(() => undefined).catch((e) => { if (!throws) this.report(`composite ${this.id}: ${failure(e)}`); });
    return throws ? run : run.catch((_e) => none());
  }

  // Shown in `el`, `cols` by `rows` cells: asked again at that size when it
  // changed, drawn as last answered.
  /** method show(el: El, cols: Number, rows: Number, d: CompositeDrawing) => Undefined */
  show(el, cols, rows, d) {
    this.shownIn.set(el, d);
    // (Asked once for its first frame, and again at a new size.)
    if (cols > 0 && rows > 0 && (this.size[0] !== cols || this.size[1] !== rows)) {
      this.size = [cols, rows];
      this.send(null, false);
    }
    this.draw(el);
  }

  // (What it drew there goes with it.)
  /** method hide(el: El) => Undefined */
  hide(el) {
    this.shownIn.delete(el);
    el.textContent = "";
  }

  /** method draw(el: El) => Undefined */
  draw(el) {
    const d = this.shownIn.get(el);
    if (d === undefined) return;
    for (const f of listOf(this.frame)) { el.innerHTML = frameHtml(f, Math.max(1, this.size[1]), d); return; }
    el.textContent = "";
  }

  // Its frame as it is once the acts sent before are done (asked for, if
  // it has none yet).
  /** method current() => Promise<CompositeFrame | Null> */
  async current() {
    await this.queue;
    for (const f of listOf(this.frame)) return some(f);
    return await this.send(null, false);
  }

  // The server lets it go.
  /** method close() => Undefined */
  close() {
    this.gone = true;
    this.shownIn.clear();
    this.queue = this.queue.then(() => rpc("composite.close", { composite: this.id })).then(() => undefined).catch((e) => { this.report(`composite ${this.id}: ${failure(e)}`); });
  }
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
}
