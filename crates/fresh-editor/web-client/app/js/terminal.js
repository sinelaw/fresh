// Terminals, drawn by xterm.js in this client from the byte stream the
// server's PTY produces. The server owns the process (on whatever host the
// workspace's authority is) and a replay buffer; every client runs its own
// emulator to draw it. The server answers what the program asks of its
// terminal (where the cursor is, what terminal it is, its colours), so
// xterm.js answers nothing, or the program would read each answer twice.
// Each terminal is drawn in the colours the server says it is (its program
// is told those): the workspace's, which are the theme's of the client in
// use, with any its program set itself over them. This client says its
// theme's, and that it is in use when its page takes the focus.
//
// Output chunks carry their offset in the stream. A terminal attached late
// replays the server's buffer, which ends at a known offset, and then takes
// only the bytes after it, so nothing is lost or written twice.

import { rpcIn } from "./rpc.js";
import { found } from "./maybe.js";
import { cellHtml } from "./clusters.js";
import { tabTitle } from "./term_title.js";
import { ANSI_NAMES, ansiVar } from "./highlight.js";

/** function cssRgb(c: [Number, Number, Number]) => String */
const cssRgb = (c) => `rgb(${c[0]}, ${c[1]}, ${c[2]})`;

// The terminal's colours (xterm draws on a canvas, so it takes values, not
// variables): the server's, which its program is told, its 256 indexed
// colours among them; the selection is the theme's. Its ANSI colours are
// kept readable on any background by xterm's contrast floor.
/** function xtermTheme(c: TermPaneColors) => XtermTheme */
const xtermTheme = (c) => {
  const css = getComputedStyle(document.documentElement);
  const ansi = c.palette.map(cssRgb);
  return {
    background: cssRgb(c.background),
    foreground: cssRgb(c.foreground),
    // A program that asks the cursor's colour is told the foreground.
    cursor: cssRgb(c.foreground),
    cursorAccent: cssRgb(c.background),
    selectionBackground: css.getPropertyValue("--selection").trim(),
    black: ansi[0], red: ansi[1], green: ansi[2], yellow: ansi[3],
    blue: ansi[4], magenta: ansi[5], cyan: ansi[6], white: ansi[7],
    brightBlack: ansi[8], brightRed: ansi[9], brightGreen: ansi[10], brightYellow: ansi[11],
    brightBlue: ansi[12], brightMagenta: ansi[13], brightCyan: ansi[14], brightWhite: ansi[15],
    extendedAnsi: ansi.slice(16),
  };
};

// A CSS colour (a theme's variable: any form CSS takes) as [r, g, b], read
// back from a canvas it is painted on.
/** function rgbOf(value: String) => Number[] */
function rgbOf(value) {
  const canvas = document.createElement("canvas");
  canvas.width = 1;
  canvas.height = 1;
  const ctx = canvas.getContext("2d");
  if (ctx === null) throw new Error("no 2d canvas to read a colour with");
  ctx.fillStyle = value;
  ctx.fillRect(0, 0, 1, 1);
  const d = ctx.getImageData(0, 0, 1, 1).data;
  return [d[0], d[1], d[2]];
}

// The sequences a program asks its terminal with that xterm.js would
// answer: the server answers them. Device status (cursor position), device
// attributes, mode reports, setting reports; and the colour sequences,
// which the server answers and the panes are drawn from (a program's own
// colour changes are not taken, as no client takes them).
/** const QUERIES: XtermSequence[] */
const QUERIES = [
  { final: "n", prefix: "", intermediates: "" },
  { final: "n", prefix: "?", intermediates: "" },
  { final: "c", prefix: "", intermediates: "" },
  { final: "c", prefix: ">", intermediates: "" },
  { final: "p", prefix: "", intermediates: "$" },
  { final: "p", prefix: "?", intermediates: "$" },
];
/** const COLOUR_OSCS: Number[] */
const COLOUR_OSCS = [4, 10, 11, 12, 104, 110, 111, 112];

// The terminal's font: the editor's (the skin sets its size).
const termFont = () => {
  const css = getComputedStyle(document.body);
  // The size as the editor's text has it (the skin's density, the zoom).
  const surface = document.querySelector(".surface");
  return { fontFamily: css.getPropertyValue("--mono"), fontSize: parseFloat(getComputedStyle(surface || document.body).fontSize) || 13 };
};

// A terminal's state's mark (the server reads the state from the
// terminal's stream: `src/terminal.rs`): an agent session's tab and the
// orchestrator's dock show it.
export const TERM_MARKS = new Map([["working", "*"], ["waiting", "●"], ["done", "✓"], ["idle", "·"], ["unknown", "?"], ["exited", "✕"]]);

// Base64 as bytes.
/** function decode(b64: String) => Uint8Array */
function decode(b64) {
  const text = atob(b64);
  const out = new Uint8Array(text.length);
  for (let i = 0; i < text.length; i++) out[i] = text.charCodeAt(i);
  return out;
}

// What a chunk of a terminal's stream (`bytes` from offset `at`) does,
// given the offset written so far (`end`; null before the replay came):
// wait in the queue, nothing (it is in the replay already), or write
// its new part and move the offset on.
/** type Arrival =
 *   | {kind: "queue"}
 *   | {kind: "skip"}
 *   | {kind: "write", bytes: Uint8Array, end: Number}
 */
/** function arrival(end: Number | Null, at: Number, bytes: Uint8Array) => Arrival */
function arrival(end, at, bytes) {
  if (end === null) return { kind: "queue" };
  if (at + bytes.length <= end) return { kind: "skip" };
  return { kind: "write", bytes: at < end ? bytes.subarray(end - at) : bytes, end: at + bytes.length };
}
// A terminal's stream written up to `end`.
/** function streamAt(end: Number | Null) => {end: Number | Null} */
function streamAt(end) { return { end }; }
// Nothing written yet (a terminal's stream before its replay).
/** const NOT_ATTACHED: Number | Null */
const NOT_ATTACHED = null;

// A cell of a terminal's screen as CSS ("": the terminal's own colours
// and no attribute): its colours (a palette entry of `colors`, or true
// colour), swapped when it is inverse, and bold, dim, italic, underline.
/** function cellCss(cell: XtermCell, colors: TermPaneColors) => String */
export function cellCss(cell, colors) {
  const fg = cellColour(cell.isFgRGB(), cell.isFgPalette(), cell.getFgColor(), colors);
  const bg = cellColour(cell.isBgRGB(), cell.isBgPalette(), cell.getBgColor(), colors);
  const inverse = cell.isInverse() !== 0;
  const ink = inverse ? [bg.at(0) ?? cssRgb(colors.background)] : fg;
  const ground = inverse ? [fg.at(0) ?? cssRgb(colors.foreground)] : bg;
  return [
    ...ink.map((c) => `color:${c}`),
    ...ground.map((c) => `background:${c}`),
    ...(cell.isBold() !== 0 ? ["font-weight:bold"] : []),
    ...(cell.isDim() !== 0 ? ["opacity:.6"] : []),
    ...(cell.isItalic() !== 0 ? ["font-style:italic"] : []),
    ...(cell.isUnderline() !== 0 ? ["text-decoration:underline"] : []),
  ].join(";");
}

// A cell's colour from its mode (true colour, or an entry of `colors`'
// palette) and value, as CSS (a list of at most one: none, the default).
/** function cellColour(
 *   rgb: Boolean,
 *   palette: Boolean,
 *   value: Number,
 *   colors: TermPaneColors,
 * ) => String[] */
function cellColour(rgb, palette, value, colors) {
  if (rgb) return [`rgb(${(value >> 16) & 255}, ${(value >> 8) & 255}, ${value & 255})`];
  if (palette) return found(colors.palette[value]).map(cssRgb);
  return [];
}

// A screen's row from its cells (each its HTML and CSS): runs of one CSS,
// each a span (the terminal's own colours, plain), the blank end left off.
/** function screenRow(cells: {html: String, css: String}[]) => String */
export function screenRow(cells) {
  /** const runs: {css: String, html: String}[] */
  const runs = [];
  for (const c of cells) {
    const last = runs.at(-1);
    if (last !== undefined && last.css === c.css) last.html += c.html;
    else runs.push({ css: c.css, html: c.html });
  }
  while (runs.length > 0 && runs[runs.length - 1].css === "" && runs[runs.length - 1].html.trim() === "") runs.pop();
  const spans = runs.map((r) => (r.css === "" ? r.html : `<span style="${r.css}">${r.html}</span>`)).join("");
  return `<div class="row">${spans === "" ? "\u200b" : spans}</div>`;
}

// The SGR codes a cell's text is written in, as a terminal's backing file
// holds its lines (and the editor's `getTerminalScreens` gives them): its
// colour (a palette entry, or true colour; none: the terminal's own),
// bold, dim, italic, underline. "0" for a plain cell.
/** function cellSgr(cell: XtermCell) => String */
export function cellSgr(cell) {
  const v = cell.getFgColor();
  /** const codes: String[] */
  const codes = ["0"];
  if (cell.isBold() !== 0) codes.push("1");
  if (cell.isDim() !== 0) codes.push("2");
  if (cell.isItalic() !== 0) codes.push("3");
  if (cell.isUnderline() !== 0) codes.push("4");
  if (cell.isFgRGB()) codes.push(`38;2;${(v >> 16) & 255};${(v >> 8) & 255};${v & 255}`);
  else if (cell.isFgPalette()) codes.push(v < 8 ? String(30 + v) : v < 16 ? String(82 + v) : `38;5;${v}`);
  return codes.join(";");
}

// Rows of cells as lines of text, plain and in their colours: a row a wrap
// continues joined to the one before, the blank end of each line left off.
/** function screenText(
 *   rows: {wrapped: Boolean, cells: {text: String, sgr: String}[]}[],
 * ) => {lines: String[], styled: String[]} */
export function screenText(rows) {
  /** const lines: {text: String, sgr: String}[][] */
  const lines = [];
  for (const r of rows) {
    const last = lines.at(-1);
    if (r.wrapped && last !== undefined) last.push(...r.cells);
    else lines.push([...r.cells]);
  }
  /** const plain: String[] */
  const plain = [];
  /** const styled: String[] */
  const styled = [];
  for (const cells of lines) {
    while (cells.length > 0 && cells[cells.length - 1].text.trim() === "" && cells[cells.length - 1].sgr === "0") cells.pop();
    plain.push(cells.map((c) => c.text).join(""));
    let out = "", sgr = "0";
    for (const c of cells) {
      if (c.sgr !== sgr) { out += `\x1b[${c.sgr}m`; sgr = c.sgr; }
      out += c.text;
    }
    styled.push(sgr === "0" ? out : `${out}\x1b[0m`);
  }
  return { lines: plain, styled };
}

class Term {
  // Workspace `workspace`'s terminal `id` (each request about it names the
  // workspace: its window may not be the one shown), drawn in `colors`;
  // `changed()`: its label changed (its title, its agent's state, or it
  // exited); `wrote()`: its screen changed.
  /** method constructor(
   *   workspace: WindowId,
   *   id: Number,
   *   colors: TermPaneColors,
   *   changed: () => Undefined,
   *   wrote: () => Undefined,
   * ) => Undefined */
  constructor(workspace, id, colors, changed, wrote) {
    this.changed = changed;
    this.wrote = wrote;
    // Its screen's rows as last read (`screenRows`), and whether it was
    // written or repainted since.
    /** this.rowsKept: String[] */
    this.rowsKept = [];
    this.stale = true;
    /** this.workspace: WindowId */
    this.workspace = workspace;
    this.id = id;
    this.stream = streamAt(NOT_ATTACHED); // the stream offset written so far
    this.queue = []; // chunks that arrived before the replay
    // What it is (the server says when it is attached): its name, whether
    // it runs an agent's command, the agent's state, where its shell runs
    // when its program is a client reaching it; the title its program set;
    // whether it has exited.
    this.name = "";
    this.agent = false;
    /** this.relay: TermRelay | Null */
    this.relay = null;
    this.state = "";
    this.title = "";
    this.done = false;
    // The colours it is drawn in, as the server says them.
    /** this.colors: TermPaneColors */
    this.colors = colors;
    // The size it last said, so it says it again only when it changes.
    /** this.sizeSaid: String */
    this.sizeSaid = "";
    // Settles once what was typed before is answered: input goes one
    // request at a time, in the order typed.
    this.typing = Promise.resolve(undefined);
    // Its screen, put in a tab's box (`mount`); it fits itself to it.
    this.el = document.createElement("div");
    this.el.className = "xterm-host";
    this.xt = new Terminal({
      ...termFont(),
      cursorBlink: true,
      allowProposedApi: true,
      scrollback: 5000,
      theme: xtermTheme(colors),
      minimumContrastRatio: 4.5,
    });
    this.el.style.background = cssRgb(colors.background);
    for (const q of QUERIES) this.xt.parser.registerCsiHandler(q, (_p) => true);
    this.xt.parser.registerDcsHandler({ final: "q", prefix: "", intermediates: "$" }, (_d) => true);
    for (const osc of COLOUR_OSCS) this.xt.parser.registerOscHandler(osc, (_d) => true);
    this.fit = new FitAddon.FitAddon();
    this.xt.loadAddon(this.fit);
    this.xt.open(this.el);
  }

  // Wire the terminal to the server (once, after `new`): `editorKey(e)`
  // gives the editor its own keys (true: it took the key); `typed()`, that
  // the user typed into it.
  listen(editorKey, typed) {
    this.xt.onData((data) => { typed(); this.input(data, ""); });
    // Bytes, one per character (xterm's binary input): sent as bytes.
    this.xt.onBinary((data) => { this.input("", btoa(data)); });
    // The keys the editor keeps while a terminal has the keyboard.
    this.xt.attachCustomKeyEventHandler((e) => !editorKey(e));
    this.xt.onTitleChange((t) => { this.title = t; this.changed(); });
    this.xt.onWriteParsed(() => { this.stale = true; this.wrote(); });
    new ResizeObserver(() => { this.refit(); }).observe(this.el);
  }

  // Send input after what was typed before: `data` as text, or `data64`
  // (not "") as base64 bytes. Settles once it is answered; a refusal (the
  // terminal is gone) is said in the console.
  input(data, data64) {
    const p = this.typing
      .then(() => rpcIn(this.workspace, "term.input", { term: this.id, data, data64: data64 === "" ? null : data64 }))
      .then((_x) => undefined)
      .catch((e) => { console.warn(`terminal ${this.id}: input not sent: ${String(e)}`); });
    this.typing = p;
    return p;
  }

  // Its state as the server attached it (`term.attach`'s answer).
  /** method attach(r: TermAttached) => Undefined */
  attach(r) {
    // What it is: its name, and whether it runs an agent's command.
    this.name = r.name;
    this.agent = r.agent;
    this.relay = r.relay;
    this.state = r.state;
    this.xt.write(decode(r.data));
    this.stream = streamAt(r.end);
    for (const ev of this.queue) this.data(ev);
    this.queue = [];
    if (r.exited) this.exited();
  }

  data(ev) {
    const a = arrival(this.stream.end, ev.at, decode(ev.data));
    if (a.kind === "queue") this.queue.push(ev);
    if (a.kind !== "write") return;
    this.xt.write(a.bytes);
    this.stream = streamAt(a.end);
  }

  // Draw it in `colors`.
  /** method paint(colors: TermPaneColors) => Undefined */
  paint(colors) {
    this.colors = colors;
    this.stale = true;
    this.xt.options.theme = xtermTheme(colors);
    this.el.style.background = cssRgb(colors.background);
    const box = this.el.parentElement;
    if (box !== null) box.style.background = cssRgb(colors.background);
  }

  exited() {
    this.done = true;
    this.xt.write("\r\n\x1b[2m[process exited]\x1b[0m\r\n");
    this.changed();
  }

  // Its screen as rows of HTML, as its buffer holds it (whether or not it
  // is on screen): each row a `.row` of runs in their colours, a wide
  // character in a box its columns wide (as an editor row draws one). For
  // a miniature of it (gallery.js). Read again only once it was written
  // or repainted since.
  /** method screenRows() => String[] */
  screenRows() {
    if (!this.stale) return this.rowsKept;
    const buf = this.xt.buffer.active;
    /** const rows: String[] */
    const rows = [];
    /** let cell: XtermCell | Undefined */
    let cell = undefined;
    for (let y = buf.viewportY; y < buf.viewportY + this.xt.rows; y++) {
      const line = buf.getLine(y);
      if (line === undefined) break;
      /** const cells: {html: String, css: String}[] */
      const cells = [];
      for (let x = 0; x < line.length; x++) {
        // (One cell object, read into again for each.)
        const at = line.getCell(x, cell);
        if (at === undefined) break;
        cell = at;
        if (at.getWidth() === 0) continue;
        cells.push({ html: cellHtml(at.getChars() || " ", at.getWidth()), css: cellCss(at, this.colors) });
      }
      rows.push(screenRow(cells));
    }
    this.rowsKept = rows;
    this.stale = false;
    return rows;
  }

  // Its text: the scrollback's lines, then the screen's, plain and in
  // their colours (`screenText`); and what the 16 ANSI colours are in it.
  /** method text() => {lines: String[], styled: String[], palette: [Number, Number, Number][]} */
  text() {
    const buf = this.xt.buffer.active;
    /** const rows: {wrapped: Boolean, cells: {text: String, sgr: String}[]}[] */
    const rows = [];
    /** let cell: XtermCell | Undefined */
    let cell = undefined;
    for (let y = 0; y < buf.length; y++) {
      const line = buf.getLine(y);
      if (line === undefined) break;
      /** const cells: {text: String, sgr: String}[] */
      const cells = [];
      for (let x = 0; x < line.length; x++) {
        const at = line.getCell(x, cell);
        if (at === undefined) break;
        cell = at;
        if (at.getWidth() === 0) continue;
        cells.push({ text: at.getChars() || " ", sgr: cellSgr(at) });
      }
      rows.push({ wrapped: line.isWrapped, cells });
    }
    const { lines, styled } = screenText(rows);
    return { lines, styled, palette: this.colors.palette.slice(0, 16) };
  }

  // What its tab says: the agent's state or that it exited, then the
  // title its program set, after the place its shell runs when that is
  // elsewhere (`tabTitle`; else its name).
  get label() {
    const state = this.done ? ["exited"] : this.agent ? [this.state] : [];
    const mark = state.flatMap((x) => found(TERM_MARKS.get(x))).map((m) => `${m} `).join("");
    return `${mark}${tabTitle(this.relay, this.title) || (this.agent ? this.name : `Terminal ${this.id}`)}`;
  }

  // Fit it to its box, while it is on screen.
  refit() {
    if (this.el.offsetParent === null) return;
    try { this.fit.fit(); } catch {}
    this.sized();
  }

  // Say its size: in cells, and in device pixels, which a program that
  // lays out images asks (the server answers it).
  sized() {
    const screen = this.el.querySelector(".xterm-screen");
    if (screen === null) return;
    const r = screen.getBoundingClientRect();
    const k = window.devicePixelRatio;
    const size = { term: this.id, cols: this.xt.cols, rows: this.xt.rows, px_width: Math.round(r.width * k), px_height: Math.round(r.height * k) };
    const key = JSON.stringify(size);
    if (key === this.sizeSaid) return;
    this.sizeSaid = key;
    rpcIn(this.workspace, "term.resize", size).catch((e) => { console.warn(`terminal ${this.id}: its size was not said: ${String(e)}`); });
  }
}

// A workspace's terminals (its window's). Each is shown as a tab (a
// terminal buffer, buffer.js): `mount` puts its screen in the box of the
// split showing it.
// What a split showing a terminal whose screen is in another says.
/** function elsewhere() => El */
function elsewhere() {
  const el = document.createElement("div");
  el.className = "term-elsewhere";
  el.textContent = "Shown in another split. Click here to show it in this one.";
  return el;
}

export class Terminals {
  // `editor`: what terminals ask of the editor (js/main.js); `workspace`:
  // the workspace they are in.
  /** method constructor(editor: TerminalsEditor, workspace: WindowId) => Undefined */
  constructor(editor, workspace) {
    this.editor = editor;
    /** this.workspace: WindowId */
    this.workspace = workspace;
    this.terms = new Map(); // by id
    this.closed = new Set(); // ids closed here: their last output is not a new terminal
    this.wanted = []; // the one to take the keyboard once on screen: a list of at most one id
    // The tabs' boxes showing a terminal, each with the terminal's id and
    // whether its split is the active one. A terminal has one screen: two
    // splits showing it (a split of it, its tab in another) have it in one,
    // the active split's, else the one it is in; the others say where it is.
    /** this.boxes: Map<El, {id: Number, active: Boolean}> */
    this.boxes = new Map();
    // The colours this client last said it draws terminals in (its
    // theme's), so it says them again only when its theme changes them.
    /** this.said: String */
    this.said = "";
  }

  // Say the colours this client's theme draws terminals in: the
  // workspace's while this client is the one in use.
  say() {
    const css = getComputedStyle(document.documentElement);
    const colour = (name) => rgbOf(css.getPropertyValue(name).trim());
    const said = { foreground: colour("--terminal-fg"), background: colour("--terminal-bg"), ansi: ANSI_NAMES.map((n) => colour(ansiVar(n))) };
    const key = JSON.stringify(said);
    if (key === this.said) return;
    this.said = key;
    rpcIn(this.workspace, "term.colors", said)
      .catch((e) => { console.warn(`terminals: their colours were not said: ${String(e)}`); });
  }

  // This client is the one in use (its page took the focus): the
  // workspace's terminals are drawn in its colours.
  inUse() {
    rpcIn(this.workspace, "term.focus", {})
      .catch((e) => { console.warn(`terminals: this client was not made the one in use: ${String(e)}`); });
  }

  // Element `el` took the page's focus: a terminal still to take the
  // keyboard does not, unless `el` is in it. (Another part of the page
  // took it after a terminal asked for it, before the terminal was on
  // screen: a menu's refocus waits for the next frame, and the palette it
  // opened takes the focus now. That part keeps it.)
  /** method focused(el: El) => Undefined */
  focused(el) {
    this.wanted = this.wanted.filter((id) => found(this.terms.get(id)).some((t) => t.el.contains(el)));
  }

  // Terminals the server already runs (from another client, or before a
  // reload) are attached as they are.
  /** method adopt(terms: TermInfo[]) => Promise<Undefined> */
  async adopt(terms) {
    for (const t of terms) await this.add(t.id);
  }

  ids() { return [...this.terms.keys()]; }
  // The ids of those running an agent's command.
  agents() { return [...this.terms.values()].filter((t) => t.agent).map((t) => t.id); }
  has(id) { return this.terms.has(id); }
  // Terminal `id`'s screen as rows of HTML (none: it is not one of these),
  // and the colours it is drawn in.
  /** method screen(id: Number) => TermScreen[] */
  screen(id) { return found(this.terms.get(id)).map((t) => ({ rows: t.screenRows(), background: cssRgb(t.colors.background), foreground: cssRgb(t.colors.foreground) })); }
  label(id) { return found(this.terms.get(id)).map((t) => t.label).at(0) ?? `Terminal ${id}`; }
  // Terminal `id`'s text, plain and in its colours (none: it is not one
  // of these).
  /** method text(id: Number) => {
   *   lines: String[],
   *   styled: String[],
   *   palette: [Number, Number, Number][],
   * }[] */
  text(id) { return found(this.terms.get(id)).map((t) => t.text()); }

  // The terminals' states from the workspace's status: an agent session's
  // tab shows its own.
  states(terms) {
    const ed /*: TerminalsEditor */ = this.editor;
    for (const s of terms) {
      for (const t of found(this.terms.get(s.id))) if (t.state !== s.state) { t.state = s.state; ed.changed(t.id); }
    }
  }

  async add(id) {
    for (const had of found(this.terms.get(id))) return had;
    const ed /*: TerminalsEditor */ = this.editor;
    // This client shows the workspace's terminals from now on: it says
    // the colours it draws them in, if it has not.
    this.say();
    // What it is, its screen so far, and the colours it is drawn in.
    const r = await rpcIn(this.workspace, "term.attach", { term: id });
    for (const had of found(this.terms.get(id))) return had;
    const t = new Term(this.workspace, id, r.colors, () => { ed.changed(id); }, () => { ed.wrote(id); });
    t.listen((e) => ed.key(e), () => { ed.typed(); });
    this.terms.set(id, t);
    t.attach(r);
    return t;
  }

  // A new terminal: the shell, or `command` in it (an agent session;
  // `resume` takes it up again later), named `name` (null: its own).
  /** method create(
   *   name: String | Null,
   *   command: String | Null,
   *   resume: String | Null,
   * ) => Promise<Number> */
  async create(name, command, resume) {
    this.say();
    const opened = await rpcIn(this.workspace, "term.open", { cols: 100, rows: 24, name, command, resume });
    await this.add(opened.term);
    return opened.term;
  }

  // Box `box` (a tab's, in the active split when `active`) shows terminal
  // `id`: its screen goes there unless another split showing it is the
  // active one; it takes the keyboard if it was asked to.
  mount(id, box, active) {
    if (active) for (const v of this.boxes.values()) v.active = false;
    this.boxes.set(box, { id, active });
    this.place(id, box);
  }
  // Box `box` shows no terminal now: a terminal it showed goes to another
  // split still showing it, else its screen stays there, hidden with the
  // box (taken out of the page, it would lose its scroll); a note it had
  // goes.
  unmount(box) {
    for (const had of found(this.boxes.get(box))) {
      this.boxes.delete(box);
      if (box.querySelector(".xterm-host") === null) box.replaceChildren();
      this.place(had.id, box);
    }
  }
  // Terminal `id`'s screen into one box showing it (a box gone from the
  // page shows nothing; `kept`, the one just mounted or unmounted, may not
  // be on it yet); the others say it is in another split.
  place(id, kept) {
    for (const b of [...this.boxes.keys()]) if (b !== kept && !b.isConnected) this.boxes.delete(b);
    const showing = [...this.boxes].filter(([, v]) => v.id === id).map(([b, v]) => ({ b, active: v.active }));
    for (const t of found(this.terms.get(id))) {
      for (const { b: box } of [...showing.filter((x) => x.active), ...showing.filter((x) => x.b === t.el.parentElement), ...showing].slice(0, 1)) {
        for (const { b } of showing.filter((x) => x.b !== box)) b.replaceChildren(elsewhere());
        if (t.el.parentElement !== box) box.replaceChildren(t.el);
        for (const { b } of showing) b.style.background = t.el.style.background;
        requestAnimationFrame(() => {
          t.refit();
          if (this.wanted.includes(id)) { this.wanted = []; t.xt.focus(); }
        });
      }
    }
  }
  // Give terminal `id` the keyboard: now if it is on screen, else when it
  // is mounted.
  focus(id) {
    this.wanted = [id];
    for (const t of found(this.terms.get(id))) {
      if (t.el.offsetParent !== null) requestAnimationFrame(() => { if (this.wanted.includes(id)) { this.wanted = []; t.refit(); t.xt.focus(); } });
    }
  }
  // None is to take the keyboard (the editor has it).
  unfocus() { this.wanted = []; }
  // Type `data` into it, as if pasted.
  send(id, data) {
    const t = found(this.terms.get(id)).at(0);
    if (t === undefined) return Promise.reject(new Error(`no terminal ${id} here`));
    return t.input(data, "");
  }

  close(id) {
    for (const t of found(this.terms.get(id))) {
      this.closed.add(id);
      rpcIn(this.workspace, "term.close", { term: id }).catch((_e) => {});
      t.xt.dispose();
      t.el.remove();
      this.terms.delete(id);
    }
  }

  // Their workspace was closed (the server closed them): their screens
  // go.
  /** method dispose() => Undefined */
  dispose() {
    for (const [id, t] of this.terms) {
      this.closed.add(id);
      t.xt.dispose();
      t.el.remove();
    }
    this.terms.clear();
  }

  // The theme changed: its terminal colours are said (the server says
  // each terminal's back, which are another client's while that one is in
  // use), and the selection is drawn in its colour.
  applyTheme() {
    this.say();
    for (const t of this.terms.values()) t.paint(t.colors);
  }

  applyFont() {
    const f = termFont();
    for (const t of this.terms.values()) { Object.assign(t.xt.options, f); t.refit(); }
  }

  /** method onEvent(ev: TermEvent) => Undefined */
  onEvent(ev) {
    const ed /*: TerminalsEditor */ = this.editor;
    if (ev.ev === "term.data") {
      const t = found(this.terms.get(ev.term));
      for (const x of t) x.data(ev);
      // Another client opened it: it shows here too.
      if (t.length === 0 && !this.closed.has(ev.term)) this.add(ev.term).then((_t) => { ed.appeared(ev.term); });
    } else if (ev.ev === "term.exit") {
      for (const x of found(this.terms.get(ev.term))) x.exited();
    } else if (ev.ev === "term.colors") {
      for (const t of found(this.terms.get(ev.term))) t.paint(ev.colors);
    }
  }
}
