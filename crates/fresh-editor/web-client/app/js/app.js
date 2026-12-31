// The client application shell: panes and tabs, the palette, the status
// bar, the keymap and command registry, terminals, and the glue between the
// server's events, the buffers and the plugins. Features with UI of their
// own (explorer, search, git, language-server panels, markdown,
// keybindings, themes) are plugins in `web/plugins/`; the editor's own
// plugins run here too (`editor_plugins.js`).

import { rpc, rpcIn, clientId, connectEvents, failure, onFailure } from "./rpc.js";
import { shiftRange } from "./decor.js";
import { plainStyle } from "./paint.js";
import { byteLen, forModule } from "./utf8.js";
import { statusText } from "./text_ops.js";
import { shownFrom, baseName } from "./paths.js";
import { plural, interpolate } from "./words.js";
import { fileBuffer, virtualBuffer, terminalOf, ENSURE_AFTER, synced, whenSynced, opsSince, filePath, untitledNumber } from "./buffer.js";
import { Pane, View, copyTab, selecting, sel, showsLineNumbers } from "./view.js";
import { drawsDocument } from "./doc.js";
import { picturesOf, forgetPictures, bytesOf, base64Of } from "./pictures.js";
import { Editing, put, KEEP, heldTexts, lineAt, addCursorVertical, shrinkSelection, unfoldAll, selectLine, foldAll, blockSelect, toggleFold } from "./editing.js";
import { THEME } from "./highlight.js";
import { sashView, clamp } from "./sash.js";
import { drag } from "../tree/dom.js";
import { boxOf } from "./menu.js";


import { asCommand, asArgCommand } from "./commands.js";
import { listOf, found, some, none } from "./maybe.js";
import { syncRows, syncMap, syncFlatRows } from "./wasm.js";
import { bufferHandle } from "./host.js";
import { action, actionOf, SEPARATOR } from "./menu.js";
import { cmd as menuRow, SEP } from "./menubar.js";
import { Highlighting, LineSyntax, loadHighlighting } from "./hl.js";
import { EditorWindow } from "./editor_window.js";
import { Grammars } from "./grammars.js";
import { settingsOf, editorOf, localOf, saveLocal, changes } from "./settings.js";
import { EditorPlugins, toPlugins } from "./editor_plugins.js";
import { Workspaces } from "./workspaces.js";
import { Keyboard } from "./keyboard.js";
import { proseView } from "./prose.js";
import { CopyPaste, copyText, UNHELD_COPY } from "./clipboard.js";
import { DocFormat } from "./doc_format.js";
import { FileOpening } from "./file_opening.js";
import { pickAmong } from "./palette.js";
import { windowPreview } from "./gallery.js";
import { leaf, fork, paneAt, forkAt, panesOf, leavesOf, everyPaneOf, withSplitBy, without, shownTree, sidesFlex } from "./splits.js";
import { UnsavedMarks } from "./unsaved.js";
import { ViewStates } from "./view_state.js";
import { Chrome } from "./chrome.js";
import { narrowWindow } from "./narrow.js";
import { WidgetRuntime } from "./widget_runtime.js";
import { Composites } from "./composite.js";
import { paragraphRtl } from "./bidi.js";



// A language server's (line, character) as a byte offset in held lines
// `L`, and back: byte `pos` on held line `i`. None where the lines are not
// held, or their place in the file is not known yet.
/** function offsetIn(L: Lines, line: Number, character: Number) => Number | Null */
function offsetIn(L, line, character) {
  const first = L.firstLine;
  const i = first === null ? -1 : line - first;
  return i < 0 || i >= L.lines.length ? none() : some(L.posAt(i, L.idxFrom(i, character)));
}
/** function positionIn(L: Lines, i: Number, pos: Number) => LspPos | Null */
function positionIn(L, i, pos) {
  const first = L.firstLine;
  return i < 0 || first === null ? none() : some({ line: first + i, character: L.idxOf(i, pos) });
}

// A line of the log as a virtual buffer's entry.
/** function logEntry(line: String) => Entry */
function logEntry(line) { return { text: line + "\n", props: {}, style: null, inline: [] }; }
// A styled range of a text the server laid out (the editor's manual) as a
// part of its entry.
/** function styledPart(r: StyledRange) => EntryPart */
function styledPart(r) {
  const style = { ...plainStyle(r.fg, r.bg), bold: r.bold, italic: r.italic, underline: r.underline, reverse: r.reverse, strike: r.strike };
  return { start: r.start, end: r.end, style, props: {} };
}

// A process's exit (types/fresh.d.js ProcResult).
/** function procResult(code: Number | Null, stdout: String, stderr: String) => ProcResult */
function procResult(code, stdout, stderr) { return { code, stdout, stderr }; }
// A part's item in the status bar.
/** type StatusFact = {text: String, title: String, onClick: (() => Undefined) | Null} */
// A fact in the status bar, and the configuration's element it shows
// (`messages`, `cursor`, a plugin's: its token's name).
/** type StatusPart = {element: String, fact: StatusFact} */
// The status bar's facts, its two sides', as the configuration lays them.
/** type StatusBar = {left: StatusPart[], right: StatusPart[], separator: String} */
/** function statusFact() => StatusFact */
function statusFact() { return { text: "", title: "", onClick: null }; }
/** function statusFactOf(
 *   text: String,
 *   title: String,
 *   onClick: (() => Undefined) | Null,
 * ) => StatusFact */
function statusFactOf(text, title, onClick) { return { text, title, onClick }; }
/** function noFacts() => Map<String, StatusFact> */
function noFacts() { return new Map(); }
/** function noBytes() => Number[] */
function noBytes() { return []; }
/** function noCommands() => Map<String, Command> */
function noCommands() { return new Map(); }
/** function failedServer(why: String) => LspState */
function failedServer(why) { return { kind: "failed", why }; }
// Whether the keyboard is in a panel or the palette.
/** function keyboardInPanel() => Boolean */
function keyboardInPanel() { return listOf(document.activeElement).some((a) => a.closest(".panel, .float-box, #prompt") !== null); }
// Whether a language's server may be asked (not stopped, nor failed).
/** function serverUp(s: LspState | Undefined) => Boolean */
function serverUp(s) { return s === undefined || s.kind === "running"; }

// The buffer modes' keys, typed; the key `k` of mode `mode` (none: a
// buffer of no mode, or a key it leaves alone).
/** function noModes() => Map<String, ModeKey[]> */
function noModes() { return new Map(); }
// The editor's mode of its help buffers (`HELP_PANEL_MODE`).
/** const HELP_MODE: String */
const HELP_MODE = "special";

// A promise settled later, as what `settle` is given settles.
/** type Deferred<T> = {promise: Promise<T>, settle: (Promise<T>) => Undefined} */
/** function deferred<T>() => Deferred<T> */
function deferred() {
  let settle = (_p) => {};
  const promise = new Promise((resolve, reject) => { settle = (p) => { p.then(resolve).catch(reject); }; });
  return { promise, settle };
}


// What the log says of a declared region the engine did not colour.
/** const REGION_NOTES: Dict<String> */
const REGION_NOTES = {
  "kept": "is coloured",
  "unknown-language": "is left as styled: no grammar claims its language",
  "overlaps": "is dropped: it overlaps the region before it",
  "empty": "is dropped: it is empty",
};
/** function modeKey(
 *   modes: Map<String, ModeKey[]>,
 *   mode: String | Null,
 *   k: String,
 * ) => ModeKey | Undefined */
function modeKey(modes, mode, k) { return mode === null ? undefined : (modes.get(mode) ?? []).find((b) => b.key === k); }

/** function spot(remember: () => Undefined, restore: () => Undefined) => Spot */
function spot(remember, restore) { return { remember, restore }; }
// Link `k`'s anchors from split `pane`'s side: each [pane's line, the
// other split's].
/** function anchorsFrom(k: ScrollLink, pane: Pane) => Number[][] */
function anchorsFrom(k, pane) {
  const anchors = k.anchors();
  return k.a === pane ? anchors : anchors.map((a) => [a[1], a[0]]);
}


export async function scrollToFraction(pane, f) {
  if (pane.shown.length === 0) return;
  const v = pane.shown[0];
  const b = v.buf;
  // The document's line count, when its line index is built.
  const lines = b.doc === null ? [] : listOf(b.totalLines).filter((n) => n > 0);
  // A document: the place in it laid out (doc.js).
  for (const t of drawsDocument(v) ? pane.doc.topAt(v, f) : []) { v.setDocTop(b.held.starts[t.line], t.px); pane.scheduleRender(); return; }
  if (b.full) {
    if (b.text !== null) v.setTop(pane.topAtFraction(v, f));
  } else if (v.opts.wrap && v.mode === "source") {
    // Wrapped, by bytes (rows.js): the row at that byte of the file.
    const p = Math.floor(f * b.len);
    await b.ensure(p, ENSURE_AFTER);
    if (b.text !== null && b.held.indexOf(p) >= 0) v.setTop(pane.topNear(v, p));
  } else if (lines.length > 0) {
    for (const file of b.file) {
      const r = await rpcIn(file.workspace, "doc.line_start", { doc: file.doc, line: Math.floor(f * lines[0]) });
      if (r.pos !== null) { await b.ensure(r.pos, ENSURE_AFTER); v.setTop(r.pos); }
    }
  } else {
    const p = Math.floor(f * b.len);
    await b.ensure(p, ENSURE_AFTER);
    for (const L of listOf(b.text)) v.setTop(L.starts[Math.max(0, L.indexOf(p))]);
  }
  pane.scheduleRender();
}

// A language server's (line, UTF-16 column) as a byte offset in a held buffer.
/** function lspOffset(b: Buffer, line: Number, character: Number) => Number | Null */
export function lspOffset(b, line, character) {
  const L = b.text;
  return L === null ? null : offsetIn(L, line, character);
}

// Byte `pos` as a language server's (line, UTF-16 column), when held.
/** function lspPosition(b: Buffer, pos: Number) => LspPos | Null */
export function lspPosition(b, pos) {
  const L = b.text;
  return L === null ? null : positionIn(L, L.indexOf(pos), pos);
}

// What a buffer's indentation is resolved by: its file and language.
/** function indentationKey(b: Buffer) => String */
function indentationKey(b) { return JSON.stringify([filePath(b.origin).at(0) ?? null, b.language]); }

// The popup shown: its markdown and where (`left`, `top`, in px).
/** type PopupShown = {md: String, left: Number, top: Number} */
// A pane a plugin fixed the size of, over, under or beside the rest of its
// buffer group: the split's axis ("v": its lines; "h": its columns) and
// how many.
/** type Fixed = {axis: String, cells: Number} */
/** function noPopup() => PopupShown[] */
function noPopup() { return []; }

/** function noNotices() => Notice[] */
function noNotices() { return []; }

// The application: built by main.js from its parts (each made before it,
// holding a getter for it), with the window of the workspace the page
// shows first. The editor's own state is here, once; each workspace's is
// its window's (editor_window.js), made the first time it is shown and
// kept while another is. Its constructor only sets fields; start() wires
// it up.
export class App {
  constructor(c) {
    // The windows made so far, by id, and the one shown: the one every
    // command, key and drawing is about.
    /** this.win: EditorWindow */
    this.win = c.window;
    // Whether the drawer (chrome.js: the columns not pinned beside the
    // editor, over it) is open. The page's, not the window's: it is not
    // remembered, and a window shown or a width crossed shuts it.
    this.drawer = false;
    /** this.windows: Map<WindowId, EditorWindow> */
    this.windows = new Map([[c.window.id, c.window]]);
    // A window of a workspace, made as main.js makes one (its parts bound
    // to it) from what the server says of the workspace.
    /** this.makeWindow: (WorkspaceHello) => EditorWindow */
    this.makeWindow = c.makeWindow;
    this.commands = noCommands(); // by id
    this.navSeq = 0; // the latest navigation (gotoLine)
    this.hoverTimer = 0; // the hover asked for, after a pause
    this.modes = noModes(); // buffer mode -> its keys
    // The modes that edit nothing (a plugin's `defineMode`, read-only).
    /** this.readOnlyModes: Set<String> */
    this.readOnlyModes = new Set();
    // The plugins' buffer groups made so far (the next one's id).
    this.groupCount = 0;
    this.statusItems = noFacts();
    // The editor's own plugins run here (editor_plugins.js).
    /** this.editorPlugins: EditorPlugins */
    this.editorPlugins = c.editorPlugins;
    // The marks of each buffer's unsaved changes (unsaved.js).
    /** this.unsaved: UnsavedMarks */
    this.unsaved = c.unsaved;
    // Each file's cursors, scroll and folds, kept by the server
    // (view_state.js).
    /** this.viewStates: ViewStates */
    this.viewStates = c.viewStates;
    this.hoverProviders = [];
    this.killRing = [];
    this.metrics = { cw: 8, lh: 18 };
    this.status = "";
    // A tab being dragged: its view, whether it moved far enough to be a
// drag, where it would drop (a list of at most one), and the move that said
// so (its time).
/** type TabDrag = {view: View, dragging: Boolean, over: TabDrop[], claimed: Number} */

// The status bar's facts, and what they say (to redraw only when that
    // changes).
    /** this.statusFacts: StatusBar */
    this.statusFacts = { left: [], right: [], separator: "" };
    this.statusSig = "";
    // The popup shown (a list of at most one).
    this.popupShown = noPopup();
    // The plugins' notices, the latest last.
    this.notices = noNotices();
    // What the top bar says of the keys: its hint, and the tooltips of the
    // workspace's name and the skin button.
    this.keysSaid = { hint: "", workspace: "", skin: "Select Skin…" };
    /** this.hl: Highlighting[] */
    this.hl = []; // the syntax engine, once loaded (a list of at most one)
    // The syntax engine as `start` loads it (what waits on it before then
    // waits for it).
    /** this.engineLoad: Deferred<Highlighting> */
    this.engineLoad = deferred();
    this.highlighting = this.engineLoad.promise;
    this.grammars = new Grammars(this.highlighting); // the plugins' (registerGrammar)
    /** this.colourNews: Set<Buffer> */
    this.colourNews = new Set(); // buffers whose new colours plugins are yet to hear of
    this.composing = false; // an input method is composing text
    this.log = [];
    // The editor's settings and keymap as the server last gave them, and
    // the keymaps it has.
    /** this.editorSettings: EditorSettings */
    this.editorSettings = c.editorSettings;
    /** this.keymaps: String[] */
    this.keymaps = c.keymaps;
    // Where each is in the editor's configuration: the dot path it is
    // saved by (`config.save`, as the editor's `saveSetting` writes one).
    /** this.settingPaths: Dict<String> */
    this.settingPaths = c.settingPaths;
    // The name the server gives the editor's manual (`help.manual`), once
    // it was asked for: a manual open already is shown again by it, at once.
    /** this.manualName: String | Null */
    this.manualName = none();
    // The keymap and the keys pressed (keyboard.js).
    /** this.keyboard: Keyboard */
    this.keyboard = c.keyboard;
    // Copy, cut and paste in the active view (clipboard.js).
    /** this.clipboard: CopyPaste */
    this.clipboard = c.clipboard;
    // A document's language, line ending and encoding (doc_format.js).
    /** this.docFormat: DocFormat */
    this.docFormat = c.docFormat;
    // The editor's whole configuration (`config.get`), as its plugins read
    // it (`getConfig`).
    /** this.editorConfig: EditorConfig */
    this.editorConfig = c.editorConfig;
    // The indentation the editor gives a buffer of no file and no
    // language (`config.indentation`); a buffer's own is asked for
    // (`learnIndentation`).
    /** this.plainIndentation: Indentation */
    this.plainIndentation = c.plainIndentation;
    // What the editor's Enter reads for a buffer of no language
    // (`config.new_line`); a buffer's own is asked for with its
    // indentation.
    /** this.plainNewLine: {auto_indent: Boolean, indent: Json, edit_rules: Json[]} */
    this.plainNewLine = c.plainNewLine;
    // The editor's own words this client shows where the editor does, in
    // its locale (`i18n.strings`), by their keys (`t`).
    /** this.editorStrings: Map<String, String> */
    this.editorStrings = new Map(Object.entries(c.editorStrings));
    // The settings as the client uses them: the editor's, with what this
    // browser keeps (settings.js).
    const settings /*: Settings */ = c.settings;
    this.settings = settings;
    // The theme the page shows (a preview's while one is up).
    /** this.themeKey: String */
    this.themeKey = settings.theme;
    // The plugins' own panels, drawn here (widget_runtime.js).
    /** this.runtime: WidgetRuntime */
    this.runtime = c.runtime;
    // The plugins' composite buffers, which the server lays out
    // (composite.js).
    /** this.composites: Composites */
    this.composites = c.composites;
    // The settings being written, one after another (saveSettings).
    /** this.settingWrites: Promise<Undefined> */
    this.settingWrites = Promise.resolve(undefined);
    // The page's query (`?ws=…&open=…`), as the page was loaded.
    /** this.params: {get: (String) => String | Null} */
    this.params = c.params;
    /** this.workspaces: Workspaces */
    this.workspaces = c.workspaces;
    // The keyboard to the docked panel and back (`toggle_dock_focus`):
    // false when none is docked.
    /** this.dockFocus: () => Boolean */
    this.dockFocus = c.dockFocus;
    this.skins = c.skins;
    /** this.editing: Editing */
    this.editing = c.editing;
    this.ui = c.ui;
    this.prompt = c.prompt;
    this.host = c.host;
    this.macros = c.macros;
    this.menubar = c.menubar;
    this.wasm = c.wasm; // the WebAssembly module (wasm.js): buffers' marker lists, the syntax engine
    this.input = c.input;
    // The page, which draws the chrome from the parts' state.
    /** this.chrome: Chrome */
    this.chrome = c.chrome;
    // The editor area, which the page draws (`areaView`): its box as laid
    // out, whether the editor has the keyboard (its carets show), each
    // split's size as laid out (by its place in the layout), and a tab
    // being dragged (a list of at most one) with where it would drop.
    /** this.areaBox: DOMRect */
    this.areaBox = { left: 0, top: 0, width: 0, height: 0, right: 0, bottom: 0, x: 0, y: 0 };
    this.keyboardIn = false;
    /** this.tabDrag: TabDrag[] */
    this.tabDrag = [];
    this.paneEditor = c.paneEditor; // what each pane asks of the editor
    // Whether the page has started (`start` done): the trust question
    // waits for it, so it is not lost under the first window's drawing.
    this.started = false;
    // Whether the trust question is on screen (one at a time).
    this.askingTrust = false;
  }

  // Wire the parts up, load the plugins and show the first window.
  async start(plugins) {
    // The skin first: the editor's cell is measured in its fonts.
    await this.skins.load();
    document.body.style.setProperty("--editor-zoom", String(this.settings.zoom));
    this.measure();
    // The workspace's name heads the page.
    this.workspaces.renderTitle();
    this.showKeys();
    connectEvents((ev, workspace) => { this.onEvent(ev, workspace); }, () => { this.lostServer(); });
    this.listenInput();
    this.registerCoreCommands();
    for (const c of this.macros.commands()) this.commands.set(c.id, { title: c.title, run: asCommand(c.run), source: "core", hidden: () => false });
    for (const c of this.menubar.commands()) this.commands.set(c.id, { title: c.title, run: asCommand(c.run), source: "core", hidden: () => true });
    // The keyboard to the dock and back, as the editor's
    // `toggle_dock_focus`: with none docked, the orchestrator's dock opens.
    this.commands.set("orchestrator.focus", {
      title: "Toggle Dock Focus", source: "core", hidden: () => false,
      run: async () => { if (!this.dockFocus()) await this.runPluginAction("orchestrator_dock_toggle"); },
    });
    this.relayout();
    setInterval(() => { this.autoSave(); }, 1000);
    // The status bar's `{clock}`, kept to the minute.
    setInterval(() => { this.updateStatus(); }, 15000);
    this.engineLoad.settle(loadHighlighting(this.wasm, (b) => { this.coloursChanged(b); }, (text) => { this.note(text); }).then((hl) => {
      this.hl = [hl];
      for (const w of this.windows.values()) for (const b of w.buffers.values()) if (terminalOf(b.source).length === 0) hl.attach(b);
      this.renderAll();
      return hl;
    }));
    onFailure(this.highlighting, (why) => { this.report(`syntax highlighting: ${why}`); });
    // The plugins ([{name, activate}], see plugins/index.js), in order; one
    // that throws is reported and the rest still load.
    for (const { name, activate } of plugins) {
      try { activate(this); } catch (e) { this.report(`plugin ${name}: ${failure(e)}`); }
    }
    // Then the editor's own plugins (editor_plugins.js).
    try { await this.editorPlugins.load(); } catch (e) { this.report(`plugins: ${failure(e)}`); }
    // What was open in this workspace last time, unless a file is named.
    // (The first window's: the plugins may show another meanwhile.)
    const first = this.win;
    const open = this.params.get("open");
    await this.startWindow(first, open === null);
    // What every window holds is remembered as the page goes or hides.
    window.addEventListener("pagehide", () => { this.keepWindows(); });
    document.addEventListener("visibilitychange", () => { if (document.hidden) this.keepWindows(); });
    // This page is the client in use: the terminals are drawn in its
    // theme's colours.
    window.addEventListener("focus", () => { for (const w of this.windows.values()) w.terminals.inUse(); });
    this.host.emit("app.ready");
    if (open !== null) await first.files.open(open, { line: null, column: 1, place: "tab", preview: null, focus: true, followed: false });
    if (first === this.win) this.activate(first.activePane);
    // The window restored: the editor's plugins' `ready`.
    this.editorPlugins.ready();
    this.started = true;
    // Something wanted more trust than the folder has while the page
    // started: asked now.
    this.askForTrust(this.win);
  }

  // Window `w` started, the first time it is shown: its terminals
  // attached, what was open in it last time put back (when `restore`) with
  // the unsaved documents no client shows, then an agent's terminal not
  // open in a tab opens in one, in front — on the first visit, each of its
  // terminals, as the editor's new window shows the terminal it was made
  // with.
  /** method startWindow(w: EditorWindow, restore: Boolean) => Promise<Undefined> */
  async startWindow(w, restore) {
    w.started = true;
    w.session.open(w.hostName, w.root);
    await w.terminals.adopt(w.hello.terminals);
    const firstVisit = w.session.layout === null;
    if (restore) await w.memory.restore();
    if (restore) await this.showUnshown(w);
    for (const id of firstVisit ? w.terminals.ids() : w.terminals.agents()) if (w.terminalTabs.views(id).length === 0) w.terminalTabs.show(id, w.activePane);
    w.memory.restoring = false;
    w.memory.remember();
  }

  // What each window holds remembered now (the page is going, or hidden):
  // its layout, and every view's state.
  /** method keepWindows() => Undefined */
  keepWindows() {
    for (const w of this.windows.values()) { w.memory.remember(); w.session.flush(); }
    this.viewStates.flush();
  }

  // Workspace `id`'s window, made from what the server says of it the
  // first time (started by `show`).
  /** method windowFor(id: WindowId) => Promise<EditorWindow> */
  async windowFor(id) {
    for (const w of found(this.windows.get(id))) return w;
    /** const hello: WorkspaceHello */
    const hello = await rpcIn(id, "workspace.hello", {});
    // Made meanwhile (an event can't make one: only `show` does).
    for (const w of found(this.windows.get(id))) return w;
    const w = this.makeWindow(hello);
    this.windows.set(id, w);
    return w;
  }

  // Workspace `id`'s miniature for the gallery (gallery.js): its window's
  // splits as they last drew, at the size they were laid out at (none: the
  // page has not shown it, so has nothing drawn of it).
  /** method previewOf(id: WindowId) => Preview[] */
  previewOf(id) {
    return found(this.windows.get(id)).filter((w) => w.started).map((w) => windowPreview({
      id: w.id,
      layoutTree: w.layoutTree,
      activePane: w.activePane,
      maximized: this.maximizedIn(w),
      screen: (t) => w.terminals.screen(t),
    }));
  }

  // Show workspace `id`'s window in place of the one shown, the page
  // staying as it is: made and started the first time, else as it was
  // left (its documents, unsaved edits, cursors and scroll, splits and
  // terminals kept meanwhile, and kept current by the server's events).
  // Nothing is saved: the window shown before stays as it is, unseen.
  // The address names the workspace shown. (Only the editor's plugins
  // switch windows, `setActiveWindow`: EditorPlugins.move, which tells
  // them; it comes here.)
  /** method show(id: WindowId) => Promise<Undefined> */
  async show(id) {
    if (id === this.win.id) return;
    const w = await this.windowFor(id);
    const was = this.win;
    was.memory.remember();
    this.hidePopup();
    this.tabDrag = [];
    this.win = w;
    this.workspaces.show(id);
    const params = new URLSearchParams(location.search);
    params.set("ws", id);
    params.delete("open");
    history.replaceState(null, "", `?${params}`);
    if (!w.started) await this.startWindow(w, true);
    // Another shown meanwhile: that one is drawn, not this one.
    if (this.win !== w) return;
    this.drawer = false;
    this.sideShown();
    this.relayout();
    this.workspaces.renderTitle();
    this.host.emitStatus(w.lspStatus);
    this.host.emit("window.shown");
    this.activate(w.activePane);
    for (const b of [...w.changedOnDisk]) { w.changedOnDisk.delete(b); void this.askChangedOnDisk(b); }
    this.updateStatus();
    this.askForTrust(w);
    // Switched away from as its workspace was closed: it goes.
    if (!this.workspaces.list.some((x) => x.id === was.id)) this.forgetWindow(was.id);
  }

  // The window workspace `id` was closed in: forgotten, and its buffers
  // with it, which the plugins hear of as the editor tells of a closed
  // window's (`EditorPlugins.windowDropped`: each buffer closed, then the
  // window); a workspace this page never showed has none. (A shown one
  // was switched away from first: Workspaces.removed.)
  /** method forgetWindow(id: WindowId) => Undefined */
  forgetWindow(id) {
    /** let buffers: Buffer[] */
    let buffers = [];
    for (const w of found(this.windows.get(id))) {
      if (w === this.win) return;
      this.windows.delete(id);
      w.memory.remember();
      w.session.flush();
      w.terminals.dispose();
      forgetPictures(w.id);
      buffers = [...w.buffers.values()];
      for (const b of buffers) { this.unsaved.forget(b.id); this.viewStates.drop(b); for (const hl of this.hl) hl.detach(b); }
    }
    this.editorPlugins.windowDropped(id, buffers);
  }

  // Close workspace `id` on the server: what its window's views were left
  // at is written first (the workspace's documents go with it), and its
  // unsaved text stays in the recovery store (`workspace.close`).
  /** method closeWorkspace(id: WindowId) => Promise<Undefined> */
  async closeWorkspace(id) {
    for (const w of found(this.windows.get(id))) await this.viewStates.settle(id, [...w.buffers.values()]);
    try {
      await rpc("workspace.close", { workspace: id });
    } catch (e) {
      this.viewStates.reopened(id);
      throw e;
    }
  }

  // The sidebar shown, or hidden (the explorer's toggle, a section asking
  // to be seen). In a wide window it is the window shown's own (`sidebar`),
  // pinned beside the editor, drawn and remembered with its layout; in a
  // narrow one (narrow.js) it is the drawer, opened or shut, and what the
  // window remembers for a wide one is left as it is.
  /** method showSidebar(on: Boolean) => Undefined */
  showSidebar(on) {
    if (narrowWindow()) {
      this.setDrawer(on);
      return;
    }
    this.drawer = false;
    this.win.sidebar = on;
    this.win.memory.remember();
    this.sideShown();
  }

  // Whether the sidebar is on screen: pinned, or in the open drawer.
  /** method sidebarOnScreen() => Boolean */
  sidebarOnScreen() { return narrowWindow() ? this.drawer : this.win.sidebar; }

  // The drawer opened or shut.
  /** method setDrawer(on: Boolean) => Undefined */
  setDrawer(on) {
    if (this.drawer === on) return;
    this.drawer = on;
    this.sideShown();
  }

  // The sidebar's panels are shown (`ui.sidebarShown`) while the sidebar is
  // pinned or the drawer is open.
  /** method sideShown() => Undefined */
  sideShown() { this.ui.showSidebar((!narrowWindow() && this.win.sidebar) || this.drawer); }

  // The window crossed the width a desktop's layout needs (narrow.js): the
  // drawer starts shut, the sidebar and the splits are laid out again.
  /** method narrowChanged() => Undefined */
  narrowChanged() {
    this.drawer = false;
    this.sideShown();
    this.chrome.mark();
    this.renderAll();
  }

  // The splits maximized: the window's, or in a narrow window with more
  // than one split, the active one (one split at a time on a phone; the
  // window's own is kept for a wide one).
  /** method maximizedShown() => Pane[] */
  maximizedShown() { return this.maximizedIn(this.win); }
  // The split window `w` shows alone (a list of at most one): its
  // maximized one, or in a narrow window its active one (one at a time).
  /** method maximizedIn(w: EditorWindow) => Pane[] */
  maximizedIn(w) {
    if (narrowWindow() && panesOf(w.layoutTree).length > 1) return [w.activePane];
    return w.maximized;
  }

  // The buffer active in the window shown, announced to the plugins, as
  // the editor's window switch announces it (after `active_window_changed`).
  /** method announceActive() => Undefined */
  announceActive() { for (const v of this.win.activePane.shown) this.bufferEvent("buffer.activated", v.buf, [], false); }

  // The window holding buffer `b` (none: it was let go of).
  /** method windowOf(b: Buffer) => EditorWindow[] */
  windowOf(b) { return found(this.windows.get(b.window)).filter((w) => w.buffers.get(b.id) === b); }
  // The window split `p` is one of (none: it was closed).
  /** method windowOfPane(p: Pane) => EditorWindow[] */
  windowOfPane(p) { return [...this.windows.values()].filter((w) => w.hasPane(p)); }
  // Workspace `id`'s window: one asked for by its id must be held (a
  // plugin's work for a window let go of fails, and is not done in
  // another).
  /** method windowById(id: WindowId) => EditorWindow */
  windowById(id) {
    for (const w of found(this.windows.get(id))) return w;
    throw new Error(`window ${id} is not open here`);
  }
  // Whether buffer `b` is a window's not shown: the plugins hear of the
  // window shown alone.
  /** method inBackground(b: Buffer) => Boolean */
  inBackground(b) { return this.windowOf(b).some((w) => w !== this.win); }

  // The hidden input that takes the keyboard, and keys pressed with nothing
  // focused (after a click on the status bar, say), which go to the editor
  // (to the plugin's panel holding the keyboard, if one does).
  listenInput() {
    const input = this.input;
    input.addEventListener("keydown", (e) => { this.keyboard.onKey(e); });
    // The carets show only while the editor has the keyboard (not while a
    // terminal, a panel or the palette has it).
    input.addEventListener("focus", () => { this.keyboardIn = true; this.chrome.mark(); });
    input.addEventListener("blur", () => { this.keyboardIn = false; this.chrome.mark(); });
    window.addEventListener("keydown", (e) => {
      if (e.target === document.body) {
        if (this.runtime.keyboardOwner().length === 0) this.focusPane(this.win.activePane);
        this.keyboard.onKey(e);
        return;
      }
      if (!e.defaultPrevented && this.keyboard.panelKey(e)) e.preventDefault();
    });
    input.addEventListener("compositionstart", () => { this.composing = true; });
    input.addEventListener("compositionend", () => { this.composing = false; this.onInput(); });
    input.addEventListener("input", () => { if (!this.composing) this.onInput(); });
    input.addEventListener("paste", (e) => { e.preventDefault(); const data = e.clipboardData; if (data) this.clipboard.paste(data.getData("text")); });
    input.addEventListener("copy", (e) => { this.clipboard.onCopy(e, false); });
    input.addEventListener("cut", (e) => { this.clipboard.onCopy(e, true); });
  }

  // ------------------------------------------------------------- the workspace's layout, remembered


  measure() {
    const s = document.createElement("span");
    s.className = "measure";
    s.textContent = "M".repeat(100);
    document.body.appendChild(s);
    const r = s.getBoundingClientRect();
    this.metrics = { cw: r.width / 100, lh: Math.ceil(r.height) };
    // The editor text's line and character, for what the page sizes in
    // them (a plugin's fixed split: so many lines of its text).
    document.documentElement.style.setProperty("--lh", `${this.metrics.lh}px`);
    document.documentElement.style.setProperty("--cw", `${this.metrics.cw}px`);
    s.remove();
  }

  // After the editor font changes (a skin's density or fonts): measure the
  // cell again and redraw every view and terminal at it.
  remeasure() {
    // The page's own lists step by the skin's row (js/ui.js): drawn again.
    this.chrome.mark();
    const { cw, lh } = this.metrics;
    this.measure();
    for (const w of this.windows.values()) w.terminals.applyFont();
    if (cw === this.metrics.cw && lh === this.metrics.lh) return;
    for (const w of this.windows.values()) for (const p of w.panes()) p.clearRows();
    this.renderAll();
  }

  report(msg) {
    this.log.push(msg);
    console.error(msg);
    this.setStatus(msg.split("\n")[0]);
  }
  // A line for the log alone (Show Log).
  note(msg) {
    this.log.push(msg);
    console.warn(msg);
  }

  // ------------------------------------------------------------- panes

  panes() { return panesOf(this.win.layoutTree); } // for the plugin API
  // The splits laid out again (the layout changed): drawn now, the panes
  // drawn at their sizes, and the layout remembered.
  relayout() {
    this.showMaximized();
    this.chrome.flush();
    this.renderAll();
    this.win.memory.remember();
  }

  // The editor area: its splits as the layout lays them out. Its size,
  // when it changes, draws the panes again.
  /** method areaView(b: Builder) => Undefined */
  areaView(b) {
    b.open("div", "editor-area", (this.maximizedShown().length > 0 ? "maximized" : "") + (this.keyboardIn ? " keyboard" : ""));
    b.attr("id", "editor-area");
    b.on("resize", (e) => {
      this.areaBox = boxOf(e);
      this.renderAll();
    });
    this.layoutView(b, this.win.layoutTree, "root", "1 1 0", []);
    b.close();
  }

  // Layout `n` (at `key`, its place in the layout), grown as `flex` says
  // in the split it is in: a split, its two sides with a sash between
  // them; a pane; or a pane showing a buffer group: its tabs over the
  // group's panels. `fixed`, when given, is the lines (or, beside the rest,
  // the columns) a plugin asked for a pane over or under the rest of its
  // group (a toolbar): the pane, not `flex`, says how big it is
  // (`paneView`).
  /** method layoutView(
   *   b: Builder,
   *   n: Layout<Pane>,
   *   key: String,
   *   flex: String,
   *   fixed: Fixed[],
   * ) => Undefined */
  layoutView(b, n, key, flex, fixed) {
    for (const pane of listOf(paneAt(n))) {
      for (const g of pane.groupShown) {
        b.open("div", `group-${pane.id}`, "group-host");
        b.style("flex", flex);
        pane.tabsView(b, [], (_e, _d) => {});
        this.layoutView(b, shownTree(g), `${key}g`, "1 1 0", []);
        b.close();
        return;
      }
      this.paneView(b, pane, flex, fixed);
      return;
    }
    for (const f of listOf(forkAt(n))) {
      const size = f.size;
      const x = f.dir === "h";
      b.open("div", key, `split ${f.dir}`);
      b.style("flex", flex);
      b.on("resize", (e) => { this.win.splitSizes.set(key, x ? e.targetWidth : e.targetHeight); });
      // A fixed side is as big as its pane draws itself (`paneView`).
      const grow = sidesFlex(f, (_side) => "0 0 auto");
      // One side a number of rows (or columns): there is no sash; that
      // side is the pane's to size.
      if (size.fixed.length > 0) {
        /** const fixedA: Fixed[] */
        const fixedA = size.fixed.filter((r) => r.side === "a").map((r) => ({ axis: f.dir, cells: r.cells }));
        /** const fixedB: Fixed[] */
        const fixedB = size.fixed.filter((r) => r.side === "b").map((r) => ({ axis: f.dir, cells: r.cells }));
        this.layoutView(b, f.a, `${key}a`, grow.a, fixedA);
        this.layoutView(b, f.b, `${key}b`, grow.b, fixedB);
        b.close();
        return;
      }
      this.layoutView(b, f.a, `${key}a`, grow.a, []);
      // Its sash moves the line between them; the panes redraw at their
      // new sizes (each observes its own).
      sashView(b, {
        key: `${key}-sash`,
        name: "",
        axis: x ? "x" : "y",
        begin: () => ({ at: size.ratio, size: this.win.splitSizes.get(key) ?? 0 }),
        drag: (c, delta) => {
          const min = Math.min(0.45, 60 / Math.max(1, c.size));
          size.ratio = clamp(c.at + delta / Math.max(1, c.size), min, 1 - min);
          this.chrome.mark();
        },
        end: () => { this.win.memory.remember(); },
        reset: () => {
          size.ratio = 0.5;
          this.chrome.mark();
          this.win.memory.remember();
        },
      });
      this.layoutView(b, f.b, `${key}b`, grow.b, []);
      b.close();
    }
  }

  // A split: its tabs, its surface (or a terminal's screen), each its own
  // element the page places; active while it has the editor's keys, `max`
  // while maximized, `panel` as a buffer group's panel, `terminal` while it
  // shows a terminal, `fixed` over, under or beside the rest of a buffer
  // group (`layoutView`'s `fixed`: the lines or columns asked for, which
  // its stylesheet reads as so many of a buffer's text, and ignores for a
  // panel, which is as big as the skin draws it). A tab dragged over it marks
  // where it would drop: all of it, or the half a new split on that side
  // would take.
  /** method paneView(b: Builder, pane: Pane, flex: String, fixed: Fixed[]) => Undefined */
  paneView(b, pane, flex, fixed) {
    const drop = this.tabDrag.flatMap((t) => t.over).filter((d) => d.pane === pane);
    /** const cls: String[] */
    const cls = ["pane"];
    if (pane === this.win.activePane) cls.push("active");
    if (this.maximizedShown().includes(pane)) cls.push("max");
    if (pane.panelOf.length > 0) cls.push("panel");
    if (pane.showsTerminal()) cls.push("terminal");
    for (const r of fixed) cls.push(r.axis === "h" ? "fixed cols" : "fixed");
    for (const d of drop.filter((x) => x.tab === -1)) cls.push(`drop-${d.side}`);
    b.open("div", `pane-${pane.id}`, cls.join(" "));
    if (fixed.length === 0) b.style("flex", flex);
    for (const r of fixed) b.style("--fixed-cells", String(r.cells));
    b.on("resize", (e) => { pane.box = boxOf(e); });
    // Dragged over (not over its tabs): near an edge, a new split on that
    // side; else into it. Not a group's panel: its tabs are the group's.
    b.on("pointermove", (e) => { if (pane.panelOf.length === 0) this.dragOver(e, this.tabDrop(e, pane)); });
    pane.tabsView(b, drop, (e, d) => { this.dragOver(e, [d]); });
    // One split at a time (a narrow window): which of how many this is,
    // and a press shows the next.
    const panes = panesOf(this.win.layoutTree);
    if (narrowWindow() && panes.length > 1 && pane === this.win.activePane) {
      b.leaf("button", "pane-switch", "pane-switch", `${panes.indexOf(pane) + 1}/${panes.length} ›`);
      b.attr("title", "Next split");
      b.on("mousedown", (e) => { e.preventDefault(); this.focusPane(panes[(panes.indexOf(pane) + 1) % panes.length]); });
    }
    b.place("surface", pane.surfaceEl);
    b.place("term", pane.termEl);
    b.close();
  }

  renderAll() {
    for (const p of everyPaneOf(this.win.layoutTree)) p.renderTabs();
    for (const p of panesOf(this.win.layoutTree)) p.scheduleRender();
  }
  // Buffer `b`'s syntax colours changed: draw them, then tell the plugins
  // (once a frame, after it is drawn).
  coloursChanged(b) {
    this.renderBuffer(b.id);
    if (this.colourNews.has(b)) return;
    this.colourNews.add(b);
    requestAnimationFrame(() => { requestAnimationFrame(() => { this.colourNews.delete(b); this.bufferEvent("buffer.colours", b, [], false); }); });
  }
  // The exact syntax colours of bytes [start, end) of `b` (see
  // Highlighting.exactly).
  highlightsOf(b, start, end) {
    for (const hl of this.hl) return hl.exactly(b, start, end);
    return Promise.reject(new Error("syntax highlighting is not loaded"));
  }
  // What the editor's features read of buffer `b`'s syntax (its held text).
  syntaxOf(b) { return new LineSyntax(this.hl.flatMap((hl) => hl.colours(b)), b.held); }
  // Colour plugin buffer `b` in declared regions (Highlighting.declare):
  // what became of each region, in order. Those the engine dropped or
  // cannot colour are logged; a file buffer is refused.
  async setSyntaxRegions(b, regions) {
    if (!b.isVirtual) throw new Error(`setSyntaxRegions: ${b.name} is a file, which its grammar colours; regions are for a plugin's buffer`);
    const hl = await this.highlighting;
    const statuses = await hl.declare(b, regions);
    statuses.forEach((s, i) => {
      const r = regions[i];
      if (s !== "kept") this.note(`setSyntaxRegions: ${b.name}: region ${i} (bytes ${r.start}..${r.end}, ${r.language}) ${REGION_NOTES[s]}`);
    });
    return statuses;
  }
  // Add a plugin's grammar (Grammars.register); one that does not build is
  // reported, and the plugin told why.
  registerGrammar(language, source, extensions) {
    return this.grammars.register(language, source, extensions).catch((e) => {
      this.report(`registerGrammar(${language}): ${failure(e)}`);
      throw e;
    });
  }
  // (A composite is drawn again with its sources: their colours.)
  renderBuffer(id) { for (const p of panesOf(this.win.layoutTree)) if (p.shown.some((v) => v.buf.id === id || this.composites.shows(v.buf.id, id))) p.scheduleRender(); }
  // The active view (none: the active split shows nothing).
  view() { return this.win.activePane.shown.length > 0 ? some(this.win.activePane.view) : none(); }
  // Where the active view is, to go back to (a list of at most one):
  // remembered for Go Back, or restored.
  here() {
    if (this.win.activePane.shown.length === 0) return [];
    const v = this.win.activePane.shown[0];
    const pos = v.primary.pos, top = v.top;
    return [spot(() => { this.pushHistory(v, pos); }, () => { v.setTop(top); this.editing.place(v.pane, pos, false); })];
  }
  // Split `p` made the active one, the keyboard to it unless a panel or
  // the palette has it (opened while the window was being restored).
  /** method activate(p: Pane) => Undefined */
  activate(p) { this.makeActive(p, !this.keyboardElsewhere()); }
  // Whether a panel holds the keyboard: the page's focus is in one, or a
  // plugin's panel was given it (drawn or not yet: the dock taking it back
  // as the page loads).
  /** method keyboardElsewhere() => Boolean */
  keyboardElsewhere() { return keyboardInPanel() || this.runtime.keyboardOwner().length > 0; }
  // Split `p` made the active one, with the keyboard.
  /** method focusPane(p: Pane) => Undefined */
  focusPane(p) { this.makeActive(p, true); }
  // Window `w`'s split a file opens in: the active one, unless that is the
  // utility dock, which holds the plugins' panels and not files — then the
  // split last active that is not, else the first that is not (as the editor's
  // `redirect_active_split_away_from_dock_if_needed`).
  /** method fileTarget(w: EditorWindow) => Pane */
  fileTarget(w) {
    const p = w.activePane;
    if (!p.dock) return p;
    const live = w.panes();
    return [...w.focusOrder.filter((x) => live.includes(x)), ...live].find((x) => !x.dock) ?? p;
  }
  /** method makeActive(p: Pane, keyboard: Boolean) => Undefined */
  makeActive(p, keyboard) {
    // A split of a window not shown (its terminal tabs, a file it opened):
    // the active one there, for when it is shown.
    for (const w of [...this.windows.values()].filter((x) => x !== this.win && x.hasPane(p))) {
      w.activePane = p;
      w.focusOrder = [p, ...w.focusOrder.filter((x) => x !== p)];
      return;
    }
    this.win.scrollDriver = [];
    const changed = this.win.activePane !== p;
    this.win.activePane = p;
    const live = this.panes();
    this.win.focusOrder = [p, ...this.win.focusOrder.filter((x) => x !== p && live.includes(x))];
    this.chrome.mark();
    if (keyboard) this.giveKeyboard(p);
    // A maximized split gives way to the one focused.
    if (this.win.maximized.length > 0 && !this.win.maximized.includes(p)) { this.win.maximized = [p]; this.showMaximized(); }
    if (changed) { this.renderAll(); for (const v of p.shown) this.bufferEvent("buffer.activated", v.buf, [], false); }
  }
  // ------------------------------------------------------------- buffer groups

  // The split a tab shown in `p` goes to: `p`, or for a group's panel the
  // split the group is a tab of.
  /** method tabHost(p: Pane) => Pane */
  tabHost(p) { return p.panelOf.map((g) => g.host).at(0) ?? p; }
  // The mode of buffer `b` shown in `p`: a group's in its panels, else
  // the buffer's own.
  /** method modeOf(p: Pane, b: Buffer) => String | Null */
  modeOf(p, b) { return b.modeSet.at(0) ?? p.panelOf.map((g) => g.mode).at(0) ?? b.mode; }
  // A plugin's buffer group (the editor's `createBufferGroup`, `layout`
  // as it reads it): a tab named `title` of the active split (of the
  // split its group is a tab of, in a group's panel), shown. Each leaf is
  // a panel showing a new read-only buffer `*<id>*` (a `fixed` one its
  // `height` rows high), or one naming a buffer or a file (`bufferId`,
  // `path`) the buffer `given` has for it; keys in it are mode `mode`'s;
  // the first scrollable panel takes them. Asked to be in the tab of a
  // buffer (`inTabOf`) that is the split's tab shown, it is shown in that
  // tab instead of a tab of its own: the tab stays the buffer's (its name,
  // its place, closing it), only what it shows changes, and the group goes
  // when the tab does (`closeGroupsOutOfTabs`).
  /** method createGroup(
   *   title: String,
   *   mode: String,
   *   layout: GroupLayout,
   *   given: Map<String, Buffer>,
   *   inTabOf: Buffer[],
   * ) => Group */
  createGroup(title, mode, layout, given, inTabOf) {
    const host = this.tabHost(this.win.activePane);
    const tabOf = host.groupShown.length > 0 ? [] : inTabOf.filter((b) => host.shown.some((v) => v.buf === b));
    // (One group to a tab: one already there gives the tab up.)
    for (const old of host.groups.filter((x) => x.tabOf.some((b) => tabOf.includes(b)))) old.tabOf = [];
    /** const g: Group */
    const g = { id: ++this.groupCount, title, segments: [], mode, tree: leaf(host), host, panels: new Map(), first: [], tabOf, hidden: [] };
    /** const build: (GroupLayout) => Layout<Pane> */
    const build = (n) => {
      if (n.type === "split") {
        const a = build(n.first), b = build(n.second);
        // The editor's "h" puts them side by side, as this client's does.
        /** const fixed: {side: String, cells: Number}[] */
        /** const sides: [String, GroupLayout][] */
        const sides = [["a", n.first], ["b", n.second]];
        const fixed = sides.flatMap(([side, x]) => (x.type === "fixed" ? [{ side, cells: x.height }] : [])).slice(0, 1);
        return { kind: "split", fork: { dir: n.direction === "h" ? "h" : "v", size: { ratio: clamp(n.ratio, 0.05, 0.95), fixed }, a, b } };
      }
      const { id, bufferId, path } = n.panel;
      if (g.panels.has(id)) throw new Error(`createBufferGroup: two panels named ${id}`);
      const named = bufferId !== null || path !== null;
      const shown = found(given.get(id));
      if (named && shown.length === 0) throw new Error(`createBufferGroup: panel ${id}'s buffer was not given`);
      const b = shown.at(0) ?? this.createVirtual(this.win, { name: `*${id}*`, entries: [], mode, readOnly: true, language: null, keep: false, place: null, lineNumbers: false });
      const p = new Pane(this.paneEditor);
      p.listen();
      p.panelOf = [g];
      g.panels.set(id, p);
      if (n.type === "scrollable" && g.first.length === 0) g.first = [p];
      // (A buffer of the group's own has no line numbers; a file's has.)
      const v = p.show(b, false);
      if (!named) v.opts.lineNumbers = false;
      return leaf(p);
    };
    g.tree = build(layout);
    if (g.first.length === 0) g.first = panesOf(g.tree).slice(0, 1);
    host.groups.push(g);
    this.showGroup(g);
    return g;
  }
  // Show group `g` in its split's place, its first scrollable panel
  // taking the keys.
  /** method showGroup(g: Group) => Undefined */
  showGroup(g) {
    if (!g.host.groups.includes(g)) return;
    g.host.groupShown = [g];
    this.relayout();
    // (Its first panel, unless that is hidden: then the first shown.)
    for (const p of [...g.first.filter((x) => !g.hidden.includes(x)), ...panesOf(shownTree(g))].slice(0, 1)) this.focusPane(p);
  }
  // Close group `g`: its split shows its own tab again, and the buffers
  // its panels show go, as the editor's group closes them (its own, and
  // any a plugin showed in a panel that no other tab shows). False when
  // it is closed already.
  /** method closeGroup(g: Group) => Boolean */
  closeGroup(g) {
    const host = g.host;
    if (!host.groups.includes(g)) return false;
    // (Its split's window: shown or not.)
    const ws = this.windowOfPane(host);
    const panels = panesOf(g.tree);
    const focused = ws.map((w) => (panels.includes(w.activePane) ? host : w.activePane));
    host.groups = host.groups.filter((x) => x !== g);
    host.groupShown = host.groupShown.filter((x) => x !== g);
    const shown = [...new Set(panels.flatMap((p) => p.views.map((v) => v.buf)))];
    for (const p of panels) {
      for (const v of p.views) p.untrack(v);
      p.views = [];
      p.shown = [];
    }
    for (const b of shown) this.dropIfUnshown(b);
    ws.forEach((w, i) => {
      // Its panels' scrolling together goes with them.
      w.scrollLinks = w.scrollLinks.filter((k) => !panels.includes(k.a) && !panels.includes(k.b));
      if (w !== this.win) { w.activePane = focused[i]; w.memory.remember(); return; }
      this.relayout();
      this.focusPane(focused[i]);
    });
    this.editorPlugins.groupClosed(g);
    return true;
  }
  // Close the groups shown in a buffer's tab that no tab of their split
  // shows any more: a tab leaves its split by closing, by a drag or by its
  // buffer going, and the group goes with it.
  /** method closeGroupsOutOfTabs(w: EditorWindow) => Undefined */
  closeGroupsOutOfTabs(w) {
    for (const p of w.everyPane()) {
      for (const g of p.groups.filter((x) => x.tabOf.length > 0 && !p.views.some((v) => x.tabOf.includes(v.buf)))) this.closeGroup(g);
    }
  }
  // The group shown in the tab of buffer `b` in split `p` (a list of at
  // most one).
  /** method groupInTab(p: Pane, b: Buffer) => Group[] */
  groupInTab(p, b) { return p.groups.filter((g) => g.tabOf.includes(b)).slice(0, 1); }
  // Group `g`'s panel `p` shown or hidden (the editor's
  // `setBufferGroupPanelVisible`): a hidden panel keeps its buffer and its
  // place, its neighbours taking its room until it is shown again; the
  // keys of a hidden panel that had them go to one still shown. False:
  // the group's last panel shown would be hidden.
  /** method setPanelShown(g: Group, p: Pane, shown: Boolean) => Boolean */
  setPanelShown(g, p, shown) {
    const hidden = shown ? g.hidden.filter((x) => x !== p) : [...new Set([...g.hidden, p])];
    if (panesOf(g.tree).every((x) => hidden.includes(x))) return false;
    g.hidden = hidden;
    this.relayout();
    if (!shown && this.win.activePane === p) for (const q of panesOf(shownTree(g)).slice(0, 1)) this.focusPane(q);
    return true;
  }
  /** method groupById(id: Number) => Group[] */
  groupById(id) { return everyPaneOf(this.win.layoutTree).flatMap((p) => p.groups).filter((g) => g.id === id).slice(0, 1); }

  // ------------------------------------------------------------- terminals, as tabs


  // Split the active split in direction `dir` ("h", "v"), it keeping
  // `ratio` of it, the new one after it showing `shown` (a list of at most
  // one buffer).
  split(dir, ratio, shown) { return this.splitAt([this.win.activePane], dir, ratio, false, shown); }
  // Split `target` (a list of at most one split; none: the whole editor
  // area) in direction `dir`, the first part `ratio` of it: the new split
  // after it, else (`before`) before it, showing `shown` (a list of at most
  // one buffer). The new split takes the keys.
  /** method splitAt(
   *   target: Pane[],
   *   dir: String,
   *   ratio: Number,
   *   before: Boolean,
   *   shown: Buffer[],
   * ) => Pane */
  splitAt(target, dir, ratio, before, shown) { return this.splitIn(this.win, target, dir, ratio, before, shown); }
  // As `splitAt`, in window `w`: one not shown has its split made, and
  // active, for when it is shown.
  /** method splitIn(
   *   w: EditorWindow,
   *   target: Pane[],
   *   dir: String,
   *   ratio: Number,
   *   before: Boolean,
   *   shown: Buffer[],
   * ) => Pane */
  splitIn(w, target, dir, ratio, before, shown) {
    for (const old of target) for (const v of old.shown) this.keep(v);
    const np = new Pane(this.paneEditor);
    np.listen();
    const pair = (n) => (before ? fork(dir, ratio, leaf(np), n) : fork(dir, ratio, n, leaf(np)));
    w.layoutTree = target.length === 0 ? pair(w.layoutTree) : withSplitBy(w.layoutTree, target[0], pair);
    for (const b of shown) np.show(b, false);
    w.activePane = np;
    if (w !== this.win) return np;
    this.relayout();
    this.focusPane(np);
    return np;
  }
  // Split the active split in half, showing its buffer in both.
  splitActive(dir) {
    return this.split(dir, 0.5, this.win.activePane.shown.map((v) => v.buf));
  }
  // Close a split. Files whose last views are in it and have unsaved
  // changes are asked about first (see `mayClose`).
  // One split filling the editor area (the others hidden, not closed), or
  // none.
  showMaximized() {
    const panes = panesOf(this.win.layoutTree);
    this.win.maximized = this.win.maximized.filter((m) => panes.includes(m));
    this.chrome.mark();
  }
  // A group's panel closes the group; a split closes its groups with it.
  // (The split's own window, shown or not: the user's answer about
  // unsaved changes may come once another is shown.)
  async closePane(p) {
    for (const g of p.panelOf) { this.closeGroup(g); return; }
    for (const w of this.windowOfPane(p)) {
      if (leavesOf(w.layoutTree).length === 1) return;
      for (const b of new Set(p.views.map((v) => v.buf))) if (!(await this.mayClose(b, p.views))) return;
      if (!w.hasPane(p)) return; // closed meanwhile
      for (const g of [...p.groups]) this.closeGroup(g);
      w.layoutTree = without(w.layoutTree, p);
      for (const v of [...p.views]) { p.untrack(v); this.dropIfUnshown(v.buf); }
      // The keys stay where they are, unless they were in the split closed.
      if (!panesOf(w.layoutTree).includes(w.activePane)) w.activePane = panesOf(w.layoutTree)[0];
      if (w !== this.win) { w.memory.remember(); return; }
      this.relayout();
      this.focusPane(w.activePane);
    }
  }
  // Close a tab; resolves false when the user cancelled.
  // (In the split's own window, shown or not.)
  async closeTab(p, v) {
    for (const w of this.windowOfPane(p)) {
      // (The views of a group shown in the tab close with it.)
      const inTab = this.groupInTab(p, v.buf).flatMap((g) => panesOf(g.tree).flatMap((x) => x.views));
      if (!(await this.mayClose(v.buf, [v, ...inTab]))) return false;
      if (!p.views.includes(v)) return true; // closed meanwhile
      p.closeView(v);
      this.closeGroupsOutOfTabs(w);
      // A terminal's last tab closed closes the terminal.
      terminalOf(v.buf.source).forEach((id) => { if (w.terminalTabs.views(id).length === 0) { w.buffers.delete(v.buf.id); w.terminals.close(id); } });
      this.dropIfUnshown(v.buf);
      // (A group's panel left with no tab stays: the group is what closes.)
      if (!p.views.length && p.panelOf.length === 0 && leavesOf(w.layoutTree).length > 1) await this.closePane(p);
      this.drawn(w);
      w.memory.remember();
      return true;
    }
    // (Its split was closed meanwhile.)
    return true;
  }
  // Whether closing `views` may let go of buffer `b`. When they are the
  // last views of a file with unsaved changes, the user picks: Save (and
  // close once saved), Discard (the document is closed with `discard`, see
  // `dropIfUnshown`), or Cancel.
  // The user is asked only while the buffer's window is shown: one not
  // shown keeps it.
  async mayClose(b, views) {
    if (!b.doc || !b.modified) return true;
    const ws = this.windowOf(b);
    if (ws.some((w) => w.everyPane().some((p) => p.views.some((v) => v.buf === b && !views.includes(v))))) return true;
    if (!ws.includes(this.win)) return false;
    const pick = await this.prompt.choose(`${b.name} has unsaved changes`, [
      { label: "Save", value: "save" },
      { label: "Discard", value: "discard" },
      { label: "Cancel", value: "cancel" },
    ]);
    if (pick === "save") { await this.saveBuffer(b, true); return !b.modified; }
    if (pick === "discard") { b.discard = true; return true; }
    return false;
  }
  // Let go of a buffer no view shows. A file's document is closed; with
  // `discard` its unsaved changes go too, unless another client holds it.
  dropIfUnshown(b) {
    // Its window's (none: let go of already).
    for (const w of this.windowOf(b)) this.dropIn(w, b);
  }
  /** method dropIn(w: EditorWindow, b: Buffer) => Undefined */
  dropIn(w, b) {
    if (w.everyPane().some((x) => x.views.some((y) => y.buf === b))) return;
    if (b.keep) return;
    // The plugins hear of it while it is still the window's.
    this.bufferEvent("buffer.closed", b, [], false);
    w.buffers.delete(b.id);
    this.unsaved.forget(b.id);
    this.viewStates.forget(b);
    for (const hl of this.hl) hl.detach(b);
    for (const doc of listOf(b.doc)) {
      w.docs.delete(doc);
      w.earlyDiagnostics.delete(doc);
      const discard = b.discard;
      rpcIn(w.id, "doc.close", { doc, discard }).then((r) => {
        if (!discard) return;
        if (r.dropped) this.setStatus(`Discarded the changes to ${b.name}`);
        else if (r.others) this.setStatus(`${b.name} is open in ${plural(r.others, "other window")}; its unsaved changes stay there`);
      }).catch((e) => { this.report(failure(e)); });
    }
  }
  async closeBuffer(b) {
    for (const p of this.windowOf(b).flatMap((w) => w.everyPane())) for (const v of [...p.views]) if (v.buf === b && !(await this.closeTab(p, v))) return false;
    if (!(await this.mayClose(b, []))) return false;
    this.dropIfUnshown(b);
    return true;
  }
  // The keyboard to what split `p` shows: a terminal's tab gives it to the
  // terminal, any other to the editor.
  giveKeyboard(p) {
    // The drawer is over the editor: the editor taking the keyboard back
    // (Escape in a panel in it, which goes back to the editor) shuts it.
    this.setDrawer(false);
    // A plugin's panel shown in `p` takes it (below); one elsewhere
    // holding it gives it up.
    const panels = p.shown.flatMap((v) => this.runtime.ofBuffer(v.buf.id));
    this.runtime.release(panels);
    const terms = p.shown.filter((v) => terminalOf(v.buf.source).length > 0);
    if (terms.length > 0) { terms.forEach((v) => { terminalOf(v.buf.source).forEach((id) => { this.win.terminals.focus(id); }); }); return; }
    this.win.terminals.unfocus();
    for (const panel of panels) { panel.takeKeyboard(); return; }
    this.input.focus({ preventScroll: true });
  }
  onViewShown(pane, v) {
    // A tab a group is shown in shows the group.
    for (const g of this.groupInTab(pane, v.buf)) {
      if (!pane.groupShown.includes(g)) this.showGroup(g);
      this.win.memory.remember();
      this.updateStatus();
      return;
    }
    // A tab of its own shown in a split showing a buffer group: the split
    // shows it again in the group's place (the group stays a tab).
    if (pane.groupShown.length > 0) {
      const panels = panesOf(this.win.layoutTree);
      pane.groupShown = [];
      if (panels.includes(this.win.activePane)) this.win.activePane = pane;
      this.relayout();
    }
    this.win.memory.remember();
    // The keyboard follows to it, unless it is in a panel or the palette
    // (a list previewing what it selects keeps it).
    if (pane === this.win.activePane) {
      if (!this.keyboardElsewhere()) this.giveKeyboard(pane);
      this.bufferEvent("buffer.activated", v.buf, [], false);
    }
    this.updateStatus();
  }
  // Show a buffer in a tab of the active pane, and focus it.
  /** method showInTab(b: Buffer) => View[] */
  showInTab(b) { return this.showBuffer(b, "tab", { preview: null, focus: true }); }
  // Show a buffer: in the active pane ("tab"), a new split below ("split")
  // or to the right ("right").
  // `preview` and `focus` as for `FileOpening.open`; preview tabs are a setting.
  /** method showBuffer(
   *   b: Buffer,
   *   place: String,
   *   o: {preview: Boolean | Null, focus: Boolean},
   * ) => View[] */
  showBuffer(b, place, o) { return this.showBufferIn(this.win.activePane, b, place, o); }
  // As `showBuffer`, a "tab" being one of split `pane`'s.
  /** method showBufferIn(
   *   pane: Pane,
   *   b: Buffer,
   *   place: String,
   *   o: {preview: Boolean | Null, focus: Boolean},
   * ) => View[] */
  showBufferIn(pane, b, place, o) {
    const { preview, focus } = o;
    // A tab asked for in a group's panel is a tab of the split the group
    // is a tab of.
    pane = this.tabHost(pane);
    if (place === "split" || place === "right") {
      // A split beside this one that shows it already, else a new one (in
      // the split's window).
      for (const w of this.windowOfPane(pane)) {
        const existing = panesOf(w.layoutTree).filter((p) => p !== w.activePane && p.shown.some((v) => v.buf === b));
        for (const p of existing.slice(0, 1)) { this.focusPane(p); return p.shown; }
        return this.splitIn(w, [w.activePane], place === "split" ? "v" : "h", 0.6, false, [b]).shown;
      }
      return [];
    }
    // A file shown from the drawer (the explorer's) is what it was opened
    // for: the drawer shuts.
    this.setDrawer(false);
    const v = pane.show(b, preview === true && this.settings.flags.preview_tabs === true);
    // Opened to stay (not as a preview): a preview tab of it is kept.
    if (preview === false) this.keep(v);
    if (focus) this.focusPane(pane);
    return [v];
  }
  // A preview tab made a tab of its own (it was edited, clicked, split or
  // kept open).
  keep(v) {
    if (!v.keepOpen()) return;
    v.pane.renderTabs();
    for (const w of this.windowOfPane(v.pane)) w.memory.remember();
  }

  // ------------------------------------------------------------- scrolling together

  // After split `pane` drew view `v`: when it leads (the focused split, or
  // one the pointer scrolled since), the other splits follow it — a split
  // linked to it (a plugin's scroll-sync group) always, both held whole:
  // one showing the same buffer (a file's source beside its document)
  // lined up in visual rows (`syncRows`; a document not yet measured
  // through waits, and the leader's sync runs again once it is drawn), a
  // comparison's other side row
  // for row, filler rows counted (`syncFlat`), or where either is wrapped
  // or folded through the link's line mapping (the editor's, `syncMap`),
  // at the line at its top; else one showing the same buffer in source
  // while Scroll Sync is on (the editor's same-buffer sync), at the same
  // top.
  syncScroll(pane, v) {
    const leader = this.win.scrollDriver.at(0) ?? this.win.activePane;
    if (pane !== leader) {
      // A follower drawn that the leader's sync waited for: it again.
      for (const k of this.win.scrollLinks) {
        if (!k.waiting || !((k.a === pane && k.b === leader) || (k.b === pane && k.a === leader))) continue;
        k.waiting = false;
        for (const lv of leader.shown) if (lv.buf === v.buf) this.syncScroll(leader, lv);
      }
      return;
    }
    for (const L of listOf(v.buf.text)) {
      const line = L.indexOf(v.top);
      if (line < 0) return;
      for (const p of panesOf(this.win.layoutTree)) {
        if (p === pane) continue;
        for (const w of p.shown) {
          for (const M of listOf(w.buf.text)) {
            const links = this.win.scrollLinks.filter((k) => (k.a === pane && k.b === p) || (k.b === pane && k.a === p));
            if (w.buf === v.buf && v.buf.full && links.length > 0) {
              for (const k of links.slice(0, 1)) k.waiting = !this.syncRows(k, pane, v, p, w);
              continue;
            }
            if (w.buf !== v.buf && links.slice(0, 1).some((k) => this.syncFlat(k, pane, v, p, w))) continue;
            const tops = links.length > 0
              ? links.slice(0, v.buf.full && w.buf.full ? 1 : 0).map((k) => M.starts[Math.max(0, Math.min(M.count - 1, syncMap(this.wasm, anchorsFrom(k, pane), line)))])
              : w.buf === v.buf && v.mode === "source" && w.mode === "source" && this.settings.flags.scroll_sync === true ? [v.top] : [];
            // (A linked follower at that line already, scrolled into it,
            // stays: a link maps lines.)
            const at = (top) => (links.length > 0 ? M.indexOf(top) === M.indexOf(w.top) : top === w.top);
            for (const top of tops) if (!at(top)) { w.setTop(top); p.scheduleRender(); }
          }
        }
      }
    }
  }
  // Link `k`'s two splits, showing one text laid out differently, lined
  // up in visual rows as the editor lines its same-buffer pairs up
  // (fresh-core `scroll_sync::partner_top`, through wasm.js `syncRows`):
  // `pane` (showing `v`) and `p` (showing `w`). The one that moved since
  // the last sync leads, else the one that led then; the other follows,
  // never against the scroll. Whether both panes' rows were had (not for a
  // document not measured through yet: the line mapping does then).
  /** method syncRows(k: ScrollLink, pane: Pane, v: View, p: Pane, w: View) => Boolean */
  syncRows(k, pane, v, p, w) {
    for (const a of pane.syncSide(v)) {
      for (const o of p.syncSide(w)) {
        const activeLeads = listOf(k.last).every((l) => (l.driver === pane ? a.top !== l.driverTop || o.top === l.partnerTop : a.top !== l.partnerTop));
        const driver = activeLeads ? pane : p, partner = activeLeads ? p : pane;
        const d = activeLeads ? a : o, q = activeLeads ? o : a, shown = activeLeads ? w : v;
        // (The leader's last tops, when it led the last sync too and has
        // moved since: what "against the scroll" is measured from.)
        const previous = listOf(k.last).filter((l) => l.driver === driver && l.driverTop !== d.top).map((l) => [l.driverTop, l.partnerTop]);
        const leftLeads = k.a === driver;
        const target = leftLeads ? syncRows(this.wasm, d, q, true, previous) : syncRows(this.wasm, q, d, false, previous);
        let now = q.top;
        if (target !== q.top) {
          now = partner.syncTo(shown, target);
          partner.scheduleRender();
        }
        k.last = some({ driver, driverTop: d.top, partnerTop: now });
        return true;
      }
    }
    return false;
  }

  // Link `k`'s two splits showing two texts (a comparison), unwrapped,
  // lined up row for row as the editor lines them up, their filler rows
  // counted (fresh-core `scroll_sync::flat_partner_top`, through wasm.js
  // `syncFlatRows`): `p` (showing `w`) follows `pane` (showing `v`), its
  // top inside its fillers where the rows say. Whether both panes are laid
  // out so (not wrapped, folded or composed; held whole).
  /** method syncFlat(k: ScrollLink, pane: Pane, v: View, p: Pane, w: View) => Boolean */
  syncFlat(k, pane, v, p, w) {
    for (const a of pane.flatSide(v)) {
      for (const o of p.flatSide(w)) {
        const to = syncFlatRows(this.wasm, anchorsFrom(k, pane), a, o);
        if (to.row !== o.top) {
          p.flatTo(w, to.line, to.into);
          p.scheduleRender();
        }
        return true;
      }
    }
    return false;
  }

  // Scroll splits `a` and `b` together through `anchors`, which pair the
  // lines of the buffers they show, each [a's line, b's], ordered by a's
  // (none: the origin); returns the undo.
  /** method linkScroll(a: Pane, b: Pane, anchors: () => Number[][]) => () => Undefined */
  linkScroll(a, b, anchors) {
    /** const link: ScrollLink */
    const link = { a, b, anchors, last: none(), waiting: false };
    this.win.scrollLinks.push(link);
    return () => { this.win.scrollLinks = this.win.scrollLinks.filter((k) => k !== link); };
  }

  // ------------------------------------------------------------- tabs

  // A press on a tab shows it. Dragged a few pixels, the tab moves: along
  // its strip to where it is dropped, to another split — onto its tabs (at
  // that place) or its text (at the end) — or, dropped near an edge of a
  // split's text, to a new split on that side of it, as the terminal
  // editor's drag does. The drop place is marked on the tab it lands beside
  // (`.drop-before` / `.drop-after`), the split (`.drop-into`), or the half
  // of it the new split takes (`.drop-left`, `.drop-right`, `.drop-top`,
  // `.drop-bottom`).
  /** method tabPress(e: Ev, pane: Pane, v: View) => Undefined */
  tabPress(e, pane, v) {
    this.keep(v);
    pane.show(v.buf, false);
    this.focusPane(pane);
    /** const d: TabDrag */
    const d = { view: v, dragging: false, over: [], claimed: -1 };
    this.tabDrag = [d];
    drag(e, (m) => {
      if (!d.dragging && Math.hypot(m.clientX - e.clientX, m.clientY - e.clientY) < 5) return;
      if (!d.dragging) {
        d.dragging = true;
        document.documentElement.classList.add("tab-dragging");
      }
      // Where it would drop: what the pointer is over said so, as the move
      // reached it (none: not over a split).
      if (d.claimed !== m.timeStamp) d.over = [];
      this.chrome.mark();
    }, (_u) => {
      document.documentElement.classList.remove("tab-dragging");
      this.tabDrag = [];
      this.chrome.mark();
      if (!d.dragging) return;
      for (const t of d.over) {
        if (t.tab === -1 && t.side !== "into") this.splitFromTab(v, t.pane, t.side);
        else this.moveView(v, t.pane, t.index);
      }
    });
  }
  // A tab being dragged is over `place` (a list of at most one; none: it
  // would not drop there): the first to hear a move (a tab, its strip, then
  // the split it is in) says where it would drop.
  /** method dragOver(e: Ev, place: TabDrop[]) => Undefined */
  dragOver(e, place) {
    for (const d of this.tabDrag) {
      if (!d.dragging || d.claimed === e.timeStamp) continue;
      d.claimed = e.timeStamp;
      d.over = place;
    }
  }
  // Where a tab dragged over split `pane` (not over its tabs) would drop, as
  // the terminal editor decides it (tab_drag.rs): within a quarter of its
  // width of its left or right edge, then of its height of its top or
  // bottom, a new split on that side; else into it — nowhere in the split
  // the tab is in, where it already is. A split's only tab makes no new
  // split beside it: it would leave its split empty.
  /** method tabDrop(e: Ev, pane: Pane) => TabDrop[] */
  tabDrop(e, pane) {
    const into = { pane, index: pane.views.length, tab: -1, side: "into" };
    const edge = (side) => ({ pane, index: 0, tab: -1, side });
    const x = e.clientX - e.targetLeft;
    const y = e.clientY - e.targetTop;
    const w = e.targetWidth;
    const h = e.targetHeight;
    const ex = Math.max(24, w * 0.25);
    const ey = Math.max(24, h * 0.25);
    const side = x < ex ? "left" : x >= w - ex ? "right" : y < ey ? "top" : y >= h - ey ? "bottom" : "into";
    const own = this.tabDrag.filter((d) => d.view.pane === pane);
    if (side === "into") return own.length > 0 ? [] : [into];
    if (own.length > 0 && pane.views.length === 1) return [];
    return [edge(side)];
  }
  // Tab `v` dropped against side `side` ("left", "right", "top", "bottom")
  // of split `to`: a new split there, taking half of it, shows it — a new
  // view of its buffer keeping its cursors, scroll, mode and folds — and
  // takes the keys. Its old split loses it, closing when left with no tabs.
  /** method splitFromTab(v: View, to: Pane, side: String) => Undefined */
  splitFromTab(v, to, side) {
    const from = v.pane;
    if (!this.win.hasPane(to)) return;
    const np = this.splitAt([to], side === "left" || side === "right" ? "h" : "v", 0.5, side === "left" || side === "top", []);
    copyTab(v, np, 0);
    np.show(v.buf, false);
    from.closeView(v);
    this.closeGroupsOutOfTabs(this.win);
    if (from.views.length === 0 && from.panelOf.length === 0 && leavesOf(this.win.layoutTree).length > 1) this.closePane(from);
    this.focusPane(np);
    this.renderAll();
    this.win.memory.remember();
  }
  // Move view `v` to place `index` among the tabs of `to`. In another split
  // it is a new view of the buffer there, keeping its cursors, scroll,
  // mode and folds (or that split's own view of it, when it has one); a
  // split left with no tabs closes.
  moveView(v, to, index) {
    const from = v.pane;
    if (from === to) {
      const i = from.views.indexOf(v);
      if (i < 0) return;
      from.views.splice(i, 1);
      from.views.splice(index > i ? index - 1 : index, 0, v);
      from.renderTabs();
      this.win.memory.remember();
      return;
    }
    if (!to.views.some((x) => x.buf === v.buf)) copyTab(v, to, index);
    to.show(v.buf, false);
    from.closeView(v);
    this.closeGroupsOutOfTabs(this.win);
    if (from.views.length === 0 && from.panelOf.length === 0 && leavesOf(this.win.layoutTree).length > 1) this.closePane(from);
    this.focusPane(to);
    this.renderAll();
    this.win.memory.remember();
  }
  // Close the tabs of `pane` that `which(view, index)` picks, one at a
  // time (each may ask about unsaved changes; a cancel stops there).
  async closeTabs(pane, which) {
    const list = pane.views.filter((x, i) => which(x, i));
    for (const x of list) if (pane.views.includes(x) && !(await this.closeTab(pane, x))) return;
  }
  // A tab's menu: closing it and its neighbours, splitting it, its path.
  tabMenu(pane, v, at) {
    const b = v.buf;
    const copy = (t) => navigator.clipboard?.writeText(t).then((_r) => this.setStatus(`Copied ${t}`)).catch((_e) => this.setStatus("The browser did not allow writing the clipboard"));
    this.ui.menu([
      ...(v.preview ? [action("Keep Open", null, () => this.keep(v))] : []),
      action("Close", this.keyboard.keyLabel("view.closeTab").at(0) ?? null, () => this.closeTab(pane, v)),
      action("Close Others", null, () => this.closeTabs(pane, (x, _i) => x !== v)),
      actionOf("Close to the Right", null, null, pane.views.indexOf(v) === pane.views.length - 1, () => this.closeTabs(pane, (x, i) => i > pane.views.indexOf(v))),
      action("Close Saved", null, () => this.closeTabs(pane, (x, _i) => !x.buf.modified)),
      action("Close All", null, () => this.closeTabs(pane, (_x, _i) => true)),
      SEPARATOR,
      action("Split Right", this.keyboard.keyLabel("view.splitRight").at(0) ?? null, () => { this.focusPane(pane); this.splitActive("h"); }),
      action("Split Down", null, () => { this.focusPane(pane); this.splitActive("v"); }),
      ...filePath(b.origin).flatMap((path) => [
        SEPARATOR,
        action("Copy Path", null, () => copy(path)),
        action("Copy Relative Path", null, () => copy(shownFrom(this.win.root, path))),
        action("Reveal in Explorer", null, () => this.run("explorer.reveal", undefined)),
      ]),
    ], at);
  }
  // The editor's menu: the clipboard, the language server's actions on
  // what is under the caret, and editing the selection.
  editorMenu(pane, at) {
    this.focusPane(pane);
    if (pane.shown.length === 0) return;
    const b = pane.shown[0].buf;
    const lsp = this.lspAvailable(b);
    // A command's row, its title without its group ("Edit: ").
    const row = (id) => {
      const c = this.commands.get(id);
      return menuRow(id, c ? c.title.replace(/^(Edit|LSP|File|View): /, "") : null);
    };
    this.ui.menu(this.menubar.resolve([
      ...["edit.cut", "edit.copy", "edit.paste"].map(row),
      SEP,
      ...(lsp ? [...["lsp.definition", "lsp.implementation", "lsp.references", "lsp.rename", "lsp.codeActions", "lsp.hover"].map(row), SEP, row("lsp.format")] : []),
      ...["edit.toggleComment", "edit.duplicateLine", "edit.deleteLine"].map(row),
      SEP,
      ...["select.all", "select.allOccurrences"].map(row),
      ...(b.doc ? [SEP, row("file.revert")] : []),
    ]), at);
  }

  // ------------------------------------------------------------- buffers

  watchBuffer(b) {
    for (const hl of this.hl) hl.attach(b);
    this.learnIndentation(b);
    b.listeners.add((told) => {
      const news /*: BufferNews */ = told;
      if (news.kind === "edit") this.afterEdit(b, news.op, news.gone, news.local);
      else if (news.kind === "text") { this.bufferEvent("buffer.changed", b, [], false); this.renderBuffer(b.id); }
      else if (news.kind === "syntax") for (const hl of this.hl) hl.resyntax(b);
      else if (news.kind === "error") this.setStatus(news.message);
      else if (news.kind === "refused") { this.setStatus(news.message); for (const w of this.windowOf(b)) this.reloadedDoc(w, b, news.info); }
    });
  }

  // Window `w`'s buffer for a file, opening its document without showing
  // it.
  // (`followed`: by going to a definition in it.)
  /** method loadFile(w: EditorWindow, path: String, followed: Boolean) => Promise<Buffer> */
  async loadFile(w, path, followed) {
    // Absolute: `/…`, or a Windows drive or share path.
    const abs = /^(\/|[A-Za-z]:[\\/]|\\\\)/.test(path) ? path : `${w.root}/${path}`;
    const open = [...w.buffers.values()].find((x) => filePath(x.origin).includes(abs));
    if (open) return open;
    return this.adoptDoc(w, await rpcIn(w.id, "doc.open", { path: abs, followed }));
  }
  // Window `w`'s buffer for an untitled document the server keeps (the
  // page was reloaded with its unsaved text).
  /** method loadUntitled(w: EditorWindow, n: Number) => Promise<Buffer> */
  async loadUntitled(w, n) {
    const open = [...w.buffers.values()].find((x) => untitledNumber(x.origin).includes(n));
    if (open !== undefined) return open;
    return this.adoptDoc(w, await rpcIn(w.id, "doc.open", { untitled: n }));
  }
  // The documents holding unsaved text no client shows (`doc.unshown`:
  // what the server brings back from recovery now, an editor's unnamed
  // buffers among it, or kept when its last client let it go), each in a tab, as
  // the editor shows them at startup: a file's, an untitled document's,
  // and an unsaved copy of a file that changed on disk since, said in the
  // status bar. Each goes behind as it comes, and one is shown only if the
  // split shows nothing: what the user opened while they were loading stays
  // in front (as the remembered tabs do: layout_memory.js).
  /** method showUnshown(w: EditorWindow) => Promise<Undefined> */
  async showUnshown(w) { await this.showKept(w, (await rpcIn(w.id, "doc.unshown", {})).docs); }
  // The unsaved copies beside `b`'s file, which changed on disk since they
  // were kept (`doc.recover`), each in a tab behind.
  /** method showCopies(b: Buffer) => Promise<Undefined> */
  async showCopies(b) {
    for (const f of b.file) {
      const w = this.windowById(f.workspace);
      const docs = (await rpcIn(w.id, "doc.recover", { docs: [f.doc] })).docs;
      await this.showKept(w, docs.filter((d) => d.copy_of !== null));
    }
  }
  // Pick unsaved text of an unnamed buffer or an untitled document that
  // nobody holds, any workspace's (`doc.unnamed`), and bring it back here,
  // in front.
  /** method recoverUnnamed() => Promise<Undefined> */
  async recoverUnnamed() {
    const w = this.win;
    const kept = (await rpcIn(w.id, "doc.unnamed", {})).kept;
    if (kept.length === 0) { this.setStatus("No unsaved buffers to recover"); return; }
    const choices = kept.map((k) => ({ label: k.text ?? "(can't be read)", detail: k.place, value: k.id }));
    for (const id of await pickAmong(this.prompt, "Recover unsaved buffer", choices, null)) {
      const d = await rpcIn(w.id, "doc.recover_unnamed", { id });
      for (const n of listOf(d.untitled)) this.showBufferIn(w.activePane, await this.loadUntitled(w, n), "tab", { preview: null, focus: true });
    }
  }
  /** method showKept(w: EditorWindow, docs: UnshownDoc[]) => Promise<Undefined> */
  async showKept(w, docs) {
    /** const place: (Buffer) => Undefined */
    const place = (b) => {
      const pane = this.tabHost(w.activePane);
      if (pane.shown.length === 0) this.showBufferIn(pane, b, "tab", { preview: null, focus: false });
      else pane.behind(b);
    };
    for (const d of docs) {
      try {
        for (const path of listOf(d.path)) place(await this.loadFile(w, path, false));
        for (const n of listOf(d.untitled)) place(await this.loadUntitled(w, n));
      } catch (e) { this.report(`unsaved document: ${failure(e)}`); }
      for (const from of listOf(d.copy_of)) this.setStatus(`${from} changed on disk; its unsaved changes are in a copy beside it`);
    }
  }
  // A new untitled document, shown: an empty buffer bound to no file,
  // named Untitled-N, until it is saved as one.
  // (In the window it was asked in, shown or not by then.)
  async newUntitled() {
    const w = this.win;
    const b = await this.adoptDoc(w, await rpcIn(w.id, "doc.new", {}));
    this.showBufferIn(w.activePane, b, "tab", { preview: null, focus: true });
    return b;
  }
  // A document's diagnostics (`lsp.diagnostics`), anchored at the version
  // they describe, then carried through every edit applied since, ours
  // included. Diagnostics older than the log kept here can't be placed: the
  // next ones replace them.
  /** method placeDiagnostics(b: Buffer, ev: LspDiagnostics) => Undefined */
  placeDiagnostics(b, ev) {
    const since = b.file.flatMap((f) => opsSince(f, ev.version));
    if (since.length === 0) return;
    const items = ev.items.map((d) => ({ ...d }));
    for (const ops of since) for (const op of ops) for (const d of items) shiftRange(d, op);
    b.decor.setDiagnostics(items);
    b.lspUri = ev.uri;
    this.renderBuffer(b.id);
    this.bufferEvent("diagnostics.changed", b, [], false);
    this.updateStatus();
  }
  // Window `w`'s buffer of an opened document ({doc, path, ...} from the
  // server).
  /** method adoptDoc(w: EditorWindow, info: DocInfo) => Promise<Buffer> */
  async adoptDoc(w, info) {
    const known = w.docs.get(info.doc);
    if (known !== undefined) return known;
    const b = fileBuffer(info, this.wasm, w.id);
    w.buffers.set(b.id, b);
    w.docs.set(info.doc, b);
    for (const ev of found(w.earlyDiagnostics.get(info.doc))) {
      w.earlyDiagnostics.delete(info.doc);
      this.placeDiagnostics(b, ev);
    }
    this.watchBuffer(b);
    // Its text, and the view state kept for its file (put on its first
    // view).
    await Promise.all([b.ensure(0, ENSURE_AFTER), this.viewStates.load(b)]);
    this.unsaved.schedule(b);
    this.bufferEvent("buffer.opened", b, [], false);
    return b;
  }

  // A virtual buffer of window `w` (`o`: VirtualOptions, types/fresh.d.js).
  /** method createVirtual(w: EditorWindow, o: VirtualOptions) => Buffer */
  createVirtual(w, o) {
    const b = virtualBuffer(o.name, o.entries, o.mode, o.readOnly, this.wasm, w.id);
    b.language = o.language;
    // Its colours: the grammar the catalog has for its language. One made
    // with none is of the language its name stands for, as the editor
    // detects it (`*abc1234:src/a.rs*`, a file at a commit: Rust).
    for (const lang of listOf(o.language)) {
      this.docFormat.formats(w.id)
        .then((f) => { b.setSyntax(f.languages.filter((l) => l.language === lang).map((l) => l.syntax).at(0) ?? null); })
        .catch((e) => { this.report(`${b.name}: ${failure(e)}`); });
    }
    if (o.language === null) this.languageOfName(b, o.name);
    b.keep = o.keep;
    w.buffers.set(b.id, b);
    this.watchBuffer(b);
    for (const place of listOf(o.place)) {
      for (const v of this.showBufferIn(w.activePane, b, place, { preview: null, focus: true })) if (!o.lineNumbers) v.opts.lineNumbers = false;
    }
    return b;
  }

  // Buffer `b`'s language and colours: those a buffer named `name` has, as
  // the editor detects a virtual buffer's from its name (`*a.rs*`, or the
  // name of a language's grammar, `review.diff`).
  /** method languageOfName(b: Buffer, name: String) => Undefined */
  languageOfName(b, name) {
    rpc("language.of_name", { name })
      .then((r) => {
        /** const named: NamedLanguage */
        const named = r;
        b.language = named.language;
        b.setSyntax(named.syntax);
      })
      .catch((e) => { this.report(`${b.name}: ${failure(e)}`); });
  }

  // Buffer `b`'s document's `info`; its indentation asked for again when
  // its file or language changed.
  /** method setInfo(b: Buffer, info: DocInfo) => Undefined */
  setInfo(b, info) {
    const was = indentationKey(b);
    b.setInfo(info);
    if (indentationKey(b) !== was) this.learnIndentation(b);
  }
  // Buffer `b`'s indentation: the editor's for it, or, while that is
  // still being asked for, the editor's for a buffer of no file and no
  // language. Its tab stops, its indent unit and what plugins are told.
  /** method indentationOf(b: Buffer) => Indentation */
  indentationOf(b) { return b.indentation.at(0) ?? this.plainIndentation; }
  // What the editor's Enter reads of buffer `b`'s language: the editor's
  // answer for it, or, while that is asked for, for no language.
  /** method newLineOf(b: Buffer) => {auto_indent: Boolean, indent: Json, edit_rules: Json[]} */
  newLineOf(b) { return b.newLine.at(0) ?? this.plainNewLine; }
  // Buffer `b`'s indentation, as the editor resolves it for a buffer it
  // opens (`config.indentation`: its file's .editorconfig, else its
  // language's settings, else the editor's).
  /** method learnIndentation(b: Buffer) => Undefined */
  learnIndentation(b) {
    const key = indentationKey(b);
    const path = filePath(b.origin).at(0) ?? null, language = b.language;
    // Its workspace's configuration (its window may not be shown).
    const workspace = b.window;
    rpcIn(workspace, "config.new_line", { language })
      .then((r) => { if (indentationKey(b) === key) b.newLine = [r]; })
      .catch((e) => { this.report(`${b.name}: ${failure(e)}`); });
    if (path === null && language === null) { b.indentation = [this.plainIndentation]; return; }
    rpcIn(workspace, "config.indentation", { path, language })
      .then((r) => { if (indentationKey(b) === key) b.indentation = [r]; })
      .catch((e) => { this.report(`${b.name}: ${failure(e)}`); });
  }

  // An edit to buffer `b`: one undo step (see buffer.js).
  applyEdit(b, ops) {
    if (b.readOnly) { this.setStatus("Read-only buffer"); return; }
    // A read-only mode (a plugin's `defineMode`) edits nothing it is on.
    const mode = this.win.activePane.shown.some((v) => v.buf === b) ? this.modeOf(this.win.activePane, b) : null;
    if (mode !== null && this.readOnlyModes.has(mode)) { this.setStatus("Read-only buffer"); return; }
    b.edit(ops, true);
  }

  // Whether a menu's check is on: a setting, or a piece of the editor's
  // state by name.
  isOn(kind, name) { return kind === "setting" ? this.settings.flags[name] === true : this.stateOn(name); }
  stateOn(name) {
    const v = this.win.activePane.shown;
    if (name === "readOnly") return v.some((x) => x.buf.readOnly);
    if (name === "lineNumbers") return v.some((x) => showsLineNumbers(x));
    if (name === "compose") return v.some((x) => x.mode === "compose");
    if (name === "wrap") return v.some((x) => x.opts.wrap);
    if (name === "terminal") return panesOf(this.win.layoutTree).some((p) => p.shown.some((x) => terminalOf(x.buf.source).length > 0));
    if (name === "keymapDefault") return this.settings.keymap === "default";
    if (name === "keymapEmacs") return this.settings.keymap === "emacs";
    return false;
  }

  // The editor's menu context key `name` (`context_keys`: what a plugin's
  // menu row names for its check and for when it is enabled), as this
  // client has it, of the active split's tab as the editor's is of its
  // active buffer: a list of at most one (none: a key it has no value for).
  // The left dock's (`dock`) and the explorer's are the page's (main.js).
  /** method menuContext(name: String) => Boolean[] */
  menuContext(name) {
    const v = this.win.activePane.shown;
    // A tab of a document: not a terminal's, nor a plugin's buffer.
    const text = v.filter((x) => !x.buf.isVirtual);
    const keymap = name.startsWith("keymap_") ? [name.slice("keymap_".length).replace("_", "-")] : [];
    for (const k of keymap) if (["default", "emacs", "vscode", "macos", "macos-gui"].includes(k)) return [this.settings.keymap === k];
    switch (name) {
      case "has_buffer": return [v.length > 0];
      case "has_text_buffer": return [text.length > 0];
      case "can_edit": return [text.some((x) => !x.buf.readOnly)];
      case "can_save": return [text.some((x) => x.buf.modified)];
      case "can_save_all": return [[...this.win.buffers.values()].some((b) => b.modified)];
      case "can_revert": return [text.some((x) => filePath(x.buf.origin).length > 0)];
      case "has_selection": return [v.some((x) => sel(x.primary) !== null)];
      case "line_numbers": return [this.stateOn("lineNumbers")];
      case "line_wrap": return [this.stateOn("wrap")];
      case "page_view": case "compose_mode": return [this.stateOn("compose")];
      case "inlay_hints": case "scroll_sync": return [this.settings.flags[name] === true];
      // Else a plugin's own context, as the editor reads a plugin's
      // contexts beside its keys.
      default: return this.editorPlugins.pluginContext(name);
    }
  }

  // The open files, and the problems the language servers found in them.
  counts() {
    const bufs = [...this.win.buffers.values()];
    const severities = bufs.flatMap((b) => b.decor.severities());
    return { files: bufs.filter((b) => !b.isVirtual).length, errors: severities.filter((s) => s === 1).length, warnings: severities.filter((s) => s === 2).length };
  }
  // The editor theme `key`, when a theme plugin is there to put it on.
  async useTheme(key) { if (this.commands.has("theme.use")) await this.run("theme.use", key); }

  // Buffer `b`'s event to the plugins (`ops`: what changed, `local`: made
  // here).
  // (The plugins hear of the window shown's buffers alone.)
  bufferEvent(event, b, ops, local) { if (!this.inBackground(b)) this.host.emitBuffer(event, bufferHandle(this, b), { ops, local, gone: [] }); }

  // Edit `op` of buffer `b` applied (`gone`: the text it deleted, when
  // known).
  /** method afterEdit(b: Buffer, op: Op, gone: String | Null, local: Boolean) => Undefined */
  afterEdit(b, op, gone, local) {
    // Editing a preview tab's file keeps it.
    if (local) for (const v of this.viewsOf(b)) this.keep(v);
    if (!this.inBackground(b)) this.host.emitBuffer("buffer.changed", bufferHandle(this, b), { ops: [op], local, gone: listOf(gone) });
    this.unsaved.schedule(b);
    this.renderBuffer(b.id);
    // Its tabs, and those of the groups showing it (a group's title marks
    // a panel's unsaved file).
    const shows = (p) => p.views.some((v) => v.buf === b);
    for (const p of this.win.everyPane()) if (shows(p) || p.groups.some((g) => panesOf(g.tree).some(shows))) p.renderTabs();
  }

  // Save a file. The server refuses when the file changed on disk since it
  // was opened or last saved; an explicit save (`ask`) then offers to
  // overwrite it, auto-save leaves it and says so.
  // `ask`: a file changed on disk asks whether to overwrite it.
  // (Said while its window is shown; asked about only then: a buffer of
  // a window not shown is left unsaved where it would be asked.)
  async saveBuffer(b, ask) {
    if (b.file.length === 0) return;
    // An untitled document is saved as a file, asked for.
    if (filePath(b.origin).length === 0) { await this.saveBufferAs(b); return; }
    const say = (text) => { if (this.windowOf(b).includes(this.win)) this.setStatus(text); };
    try {
      // Keeping one's changes over the file's (`askChangedOnDisk`) was the
      // choice to overwrite it.
      const refused = await b.save(b.keepMine);
      b.keepMine = false;
      for (const r of refused) {
        if (!ask || r.code !== "changed_on_disk" || !this.windowOf(b).includes(this.win)) { say(`Not saved: ${r.detail}`); return; }
        if (!(await this.prompt.confirm(`${b.name} changed on disk since it was opened. Overwrite it?`, "Overwrite"))) { say(`Not saved: ${b.name}`); return; }
        for (const again of await b.save(true)) { say(`Not saved: ${again.detail}`); return; }
      }
    } catch (e) { say(`Not saved: ${failure(e)}`); return; }
    say(`Saved ${b.name}`);
    for (const w of this.windowOf(b)) this.drawn(w);
    this.unsaved.schedule(b);
    this.bufferEvent("buffer.saved", b, [], false);
  }

  // Save As: a document is written to the file asked for and bound to it
  // (`doc.save_as`: an untitled one gets its file, a file's moves to the
  // new one and the old file stays as last saved); a file there is
  // overwritten once confirmed. A buffer with no document (a plugin's
  // panel) has its text written to the file, which then opens.
  // (In the buffer's own window, asked while it is shown: a buffer of a
  // window not shown is not saved as anything.)
  async saveBufferAs(b) {
    for (const w of this.windowOf(b)) {
      if (w !== this.win) return;
      const rel = (p) => shownFrom(w.root, p);
      const name = (await this.prompt.ask({ title: "Save as", value: filePath(b.origin).map(rel).at(0) ?? b.name, hint: "", select: true })) ?? "";
      if (name === "") return;
      const path = name.startsWith("/") ? name : `${w.root}/${name}`;
      if (filePath(b.origin).includes(path)) { await this.saveBuffer(b, true); return; }
      const st = await rpcIn(w.id, "fs.stat", { path });
      const say = (text) => { if (w === this.win) this.setStatus(text); };
      if (st.dir) { say(`${name} is a folder`); return; }
      if (st.exists && (w !== this.win || !(await this.prompt.confirm(`${name} exists. Overwrite it?`, "Overwrite")))) return;
      try {
        if (b.file.length > 0) {
          const f = b.file[0];
          await whenSynced(f);
          const info = await rpcIn(f.workspace, "doc.save_as", { doc: f.doc, path, overwrite: st.exists });
          this.setInfo(b, info);
          b.modified = info.modified;
          for (const p of filePath(b.origin)) w.memory.noteRecent(p);
          this.drawn(w);
          this.unsaved.schedule(b);
          this.bufferEvent("buffer.saved", b, [], false);
        } else {
          await rpcIn(w.id, "fs.write", { path, text: await b.textAsync(0, b.len) });
          await w.files.open(path, { line: null, column: 1, place: "tab", preview: null, focus: true, followed: false });
        }
      } catch (e) { say(`Not saved: ${failure(e)}`); return; }
      say(`Saved as ${name}`);
    }
  }

  async askChangedOnDisk(b) {
    const pick = await this.prompt.choose(`${b.name} changed on disk, and you have unsaved changes`, [
      { label: "Reload (discard my changes)", value: "reload" },
      { label: "Keep mine (the next save overwrites the file)", value: "keep" },
    ]);
    if (pick === "reload") {
      try {
        for (const f of b.file) await rpcIn(f.workspace, "doc.reload", { doc: f.doc });
        this.setStatus(`Reloaded ${b.name}`);
      } catch (e) { this.setStatus(`Not reloaded: ${failure(e)}`); }
    } else if (pick === "keep") {
      b.keepMine = true;
      this.setStatus(`Keeping your changes to ${b.name}; saving overwrites the file`);
    }
  }

  autoSave() {
    if (this.settings.flags.auto_save !== true) return;
    const now = Date.now();
    // Every window's: one not shown keeps saving as it did.
    for (const b of [...this.windows.values()].flatMap((w) => [...w.buffers.values()])) {
      // An untitled document waits for a name.
      if (filePath(b.origin).length > 0 && b.modified && b.file.some(synced) && now - b.lastEdit > this.settings.auto_save_seconds * 1000) {
        b.lastEdit = now;
        this.saveBuffer(b, false);
      }
    }
  }

  // A view's cursor moved: the popup goes, the status bar follows, and
  // plugins hear of it ("cursor.moved").
  cursorMoved(v, old) {
    this.hidePopup();
    this.updateStatus();
    this.bufferEvent("cursor.moved", v.buf, [], false);
    this.editorPlugins.cursorMoved(v, old);
  }

  // Move a view's cursor to `pos`, loading the text there first.
  // `center`: scroll it to the middle; `extend`: extend the selection;
  // `history`: remember where the view was, for Go Back.
  async moveTo(v, pos, { center, extend, history }) {
    if (history) this.pushHistory(v, v.primary.pos);
    const pane = v.pane;
    await v.buf.ensure(pos, pane.metrics().rows + 10);
    if (!pane.shown.includes(v)) pane.show(v.buf, false);
    this.editing.place(pane, pos, extend);
    if (center) pane.reveal(true);
    pane.scheduleRender();
  }

  async gotoByte(p, extend) {
    if (this.win.activePane.shown.length === 0) return;
    const v = this.win.activePane.shown[0];
    await this.moveTo(v, p, { center: !extend && Math.abs(p - v.primary.pos) > 5000, extend, history: false });
  }

  // `history`: remember where the view was, for Go Back.
  // Go to line `line` and column `col` (both from 0); `history`: remember
  // where the cursor was.
  async gotoLine(line, col, history) {
    for (const v of this.win.activePane.shown.slice(0, 1)) await this.gotoLineIn(v, line, col, history);
  }
  // As `gotoLine`, in view `v`.
  /** method gotoLineIn(
   *   v: View,
   *   line: Number,
   *   col: Number,
   *   history: Boolean,
   * ) => Promise<Undefined> */
  async gotoLineIn(v, line, col, history) {
    // Only the latest navigation lands: a newer one (the palette previews a
    // jump on every keystroke) supersedes any still waiting on the server.
    this.navSeq += 1;
    const seq = this.navSeq;
    const b = v.buf;
    // Where the line starts (none: not known yet).
    let start = noBytes();
    const held = b.text;
    if (held !== null && b.full) start = [held.starts[Math.max(0, Math.min(line, held.count - 1))]];
    else for (const f of b.file) {
      const r = await rpcIn(f.workspace, "doc.line_start", { doc: f.doc, line });
      if (seq !== this.navSeq) return;
      if (r.pos === null) { this.setStatus("The line index is still being built"); return; }
      start = [r.pos];
    }
    for (const s of start) {
      await b.ensure(s, 100);
      if (seq !== this.navSeq) return;
      for (const L of listOf(b.text)) {
        const i = L.indexOf(s);
        const p = L.posAt(i, L.idxFrom(i, col));
        if (history) this.pushHistory(v, v.primary.pos);
        await this.moveTo(v, p, { center: true, extend: false, history: false });
      }
    }
  }

  // ------------------------------------------------------------- position history

  // (In the window of the view's split.)
  pushHistory(v, pos) {
    for (const w of this.windowOfPane(v.pane)) this.pushHistoryIn(w, v, pos);
  }
  /** method pushHistoryIn(w: EditorWindow, v: View, pos: Number) => Undefined */
  pushHistoryIn(w, v, pos) {
    const h = w.history;
    const top = h.back.at(-1);
    if (top !== undefined && top.buf === v.buf && top.pos === pos) return;
    h.back.push({ buf: v.buf, pos });
    if (h.back.length > 100) h.back.shift();
    h.fwd = [];
  }
  async historyStep(dir) {
    const h = this.win.history;
    const from = dir < 0 ? h.back : h.fwd, to = dir < 0 ? h.fwd : h.back;
    const e = from.pop();
    if (e === undefined) return;
    const here = this.win.activePane.shown;
    // An entry for a closed buffer, or for where the view already is, is
    // passed over.
    if (!this.win.buffers.has(e.buf.id) || here.some((v) => v.buf === e.buf && v.primary.pos === e.pos)) { await this.historyStep(dir); return; }
    for (const v of here) to.push({ buf: v.buf, pos: v.primary.pos });
    for (const nv of this.showInTab(e.buf)) await this.moveTo(nv, Math.min(e.pos, e.buf.len), { center: true, extend: false, history: false });
  }

  // ------------------------------------------------------------- server events

  // The server's news, in order. The workspaces' news and the editor's
  // settings are the page's; a workspace's own event (tagged with it) is
  // its window's, shown or not (none made yet: the page holds nothing of
  // it).
  onEvent(news, workspace) {
    const ev /*: ServerEvent */ = news;
    if (toPlugins(ev)) {
      // The page's list first, then the plugins (the orchestrator's dock)
      // hear it.
      if (ev.ev === "workspace.added") this.workspaces.added(ev.workspace);
      if (ev.ev === "workspace.changed") this.workspaces.changed(ev.workspace);
      if (ev.ev === "workspace.removed") this.workspaces.removed(ev.workspace);
      if (ev.ev === "workspace.status") this.workspaces.statusOf(ev.workspace, ev.status);
      if (ev.ev === "orchestrator.folders") this.workspaces.foldersChanged(ev.folders);
      this.editorPlugins.serverEvent(ev);
      return;
    }
    if (ev.ev === "settings.changed") { onFailure(this.reloadSettings(), (why) => { this.report(`settings: ${why}`); }); return; }
    // A search's results go to the search that asked, whichever window.
    if (ev.ev === "search.found") { this.editorPlugins.searchFound(ev); return; }
    for (const w of [...this.windows.values()].filter((x) => x.id === workspace)) this.windowEvent(w, ev);
  }

  // Window `w`'s workspace's event: its state follows it; the page and the
  // plugins hear of it while it is shown.
  /** method windowEvent(w: EditorWindow, news: ServerEvent) => Undefined */
  windowEvent(w, news) {
    const ev /*: ServerEvent */ = news;
    const shown = w === this.win;
    if (ev.ev === "doc.ops") {
      const b = w.docs.get(ev.doc);
      if (!b) return;
      b.onOps(ev, clientId());
      this.renderBuffer(b.id);
      return;
    }
    if (ev.ev === "doc.indexing") {
      for (const b of found(w.docs.get(ev.doc))) if (shown) this.setStatus(`Indexing lines of ${b.name}: ${Math.round((100 * ev.done) / Math.max(1, ev.total))}%`);
      return;
    }
    if (ev.ev === "doc.indexed") {
      // The document has a line index now: fetch the window again, and it
      // comes with line numbers.
      for (const b of found(w.docs.get(ev.doc))) {
        this.reindexed(w, b, ev.lines);
        if (shown) this.setStatus(`${b.name}: ${ev.lines} lines`);
      }
      return;
    }
    if (ev.ev === "doc.index_failed") {
      // Its lines stay without numbers (a huge file's count failed).
      for (const b of found(w.docs.get(ev.doc))) if (shown) this.setStatus(`${b.name}: lines not counted: ${ev.why}`);
      return;
    }
    if (ev.ev === "doc.saved") {
      const b = w.docs.get(ev.doc);
      // Saved, or reloaded (its encoding may be another now): its text is
      // its file's again.
      if (b) {
        this.setInfo(b, ev.info);
        this.drawn(w);
        this.unsaved.schedule(b);
        this.bufferEvent("buffer.synced", b, [], false);
      }
      return;
    }
    if (ev.ev === "doc.renamed") {
      // The file was renamed or moved (here or by another client): the
      // buffer follows it.
      const b = w.docs.get(ev.doc);
      if (!b) return;
      this.setInfo(b, ev.info);
      this.drawn(w);
      return;
    }
    if (ev.ev === "doc.info") {
      // Its language, line ending or encoding changed (`doc.set`).
      const b = w.docs.get(ev.doc);
      if (!b) return;
      this.setInfo(b, ev.info);
      this.drawn(w);
      this.bufferEvent("buffer.info", b, [], false);
      return;
    }
    if (ev.ev === "doc.reloaded") {
      // A huge file changed on disk and was loaded again.
      const b = w.docs.get(ev.doc);
      if (!b) return;
      this.reloadedDoc(w, b, ev.info);
      if (shown) this.setStatus(ev.lost ? `${b.name} changed on disk and was reloaded; its unsaved changes are lost` : `${b.name} changed on disk and was reloaded`);
      return;
    }
    if (ev.ev === "doc.changed_on_disk") {
      // Changed on disk under unsaved changes: reload the file (giving
      // them up), or keep them, and the next save overwrites the file.
      // (Asked when its window is shown.)
      for (const b of found(w.docs.get(ev.doc))) {
        if (shown) void this.askChangedOnDisk(b);
        else w.changedOnDisk.add(b);
      }
      return;
    }
    if (ev.ev === "doc.deleted") {
      // The file was deleted: the buffer keeps its text, unsaved, and
      // saving writes the file again.
      const b = w.docs.get(ev.doc);
      if (!b) return;
      this.setInfo(b, ev.info);
      if (!shown) return;
      this.renderAll();
      this.setStatus(`${b.name} was deleted; its text is kept unsaved (save to write it again)`);
      return;
    }
    if (ev.ev === "lsp.diagnostics") {
      const b = w.docs.get(ev.doc);
      // A document this page is still opening (they can come before the
      // answer to `doc.open`): kept until it is adopted.
      if (b === undefined) w.earlyDiagnostics.set(ev.doc, ev);
      else this.placeDiagnostics(b, ev);
      return;
    }
    if (ev.ev === "term.data") { w.terminals.onEvent(ev); return; }
    if (ev.ev === "term.exit") { w.terminals.onEvent(ev); return; }
    if (ev.ev === "term.size") { w.terminals.onEvent(ev); return; }
    if (ev.ev === "term.colors") { w.terminals.onEvent(ev); return; }
    if (ev.ev === "proc.data") {
      // A piped process's output (`startPipe`), to who hears it; one
      // still being started keeps it until it is.
      const to = w.piped.get(ev.proc);
      if (to !== undefined) to(ev.stream, ev.data);
      else if (w.pipesStarting > 0) w.earlyData.set(ev.proc, [...(w.earlyData.get(ev.proc) ?? []), { stream: ev.stream, data: ev.data }]);
      return;
    }
    if (ev.ev === "proc.exit") {
      const r = procResult(ev.code, ev.stdout, ev.stderr);
      const done = w.waiting.get(ev.proc);
      if (done !== undefined) { w.waiting.delete(ev.proc); done(r); } else w.exited.set(ev.proc, r);
      return;
    }
    if (ev.ev === "lsp.status") {
      // A language server was stopped, restarted or failed to start, or
      // said what it offers.
      w.lspStatus = ev.status;
      if (shown) { this.host.emitStatus(ev.status); this.updateStatus(); }
      return;
    }
    if (ev.ev === "lsp.published") {
      // Any file's, open or not: the plugins hear of each, as the editor's
      // do.
      if (ev.items.length === 0) w.published.delete(ev.uri); else w.published.set(ev.uri, ev.items);
      if (shown) this.editorPlugins.fire({ hook: "diagnostics_updated", args: { uri: ev.uri, count: ev.items.length } });
      return;
    }
    if (ev.ev === "lsp.ended") {
      // A language server ended (exited, or its link went): it is failed
      // until restarted.
      w.lspStatus[ev.language] = failedServer(ev.why);
      if (shown) { this.host.emitStatus(w.lspStatus); this.updateStatus(); }
      return;
    }
    if (ev.ev === "lsp.refresh") { if (shown) this.host.emitRefresh(ev.language, ev.what); return; }
    if (ev.ev === "lsp.edited") {
      // A language server edited files (running a command, typically a
      // code action's): those that were not open are opened, unsaved, in
      // tabs behind the one shown, as the terminal editor opens them.
      for (const p of ev.opened) w.files.openBehind(p).catch((e) => { this.report(failure(e)); });
      for (const l of listOf(ev.label)) if (shown) this.setStatus(`Applied: ${l} (${ev.changes} change(s))`);
      return;
    }
    if (ev.ev === "workspace.trust_state") {
      // The workspace's trust changed, here or in another client, or
      // something was refused for want of a decision: the window shows it
      // as it is now, and the person is asked while something waits.
      const told = () => [this.trustAt(w, null), ...w.trustProjects].map((p) => `${p.folder}\0${p.level}\0${p.chosen ? "chosen" : ""}`).join("\0");
      const was = told();
      w.trustLevel = ev.level;
      w.trustChosen = ev.chosen;
      w.trusted = ev.level === "trusted";
      w.trustWanted = ev.wanted;
      w.trustProjects = ev.projects;
      if (shown && was !== told()) this.editorPlugins.trustChanged(w.trustLevel);
      if (shown) { this.updateStatus(); this.askForTrust(w); }
      return;
    }
    if (ev.ev === "workspace.trusted") {
      // The workspace became trusted (its `workspace.trust_state` came
      // first, and told the plugins): the language servers start now, and
      // the event names them.
      w.lspLanguages = new Set(ev.lsp);
      if (shown) this.host.emit("workspace.trusted");
      return;
    }
    if (ev.ev === "fs.changed") {
      // A picture of the file read before is read again when it is next
      // drawn (its watcher, a plugin following the file, draws it again).
      picturesOf(w.id).changed(ev.path);
      w.watches.get(ev.watch)?.(ev.path);
      return;
    }
  }
  // The trust of the project the file at `path` belongs to, in window `w`:
  // another project's it was opened from, else the workspace's (as with no
  // path).
  /** method trustAt(w: EditorWindow, path: String | Null) => ProjectTrust */
  trustAt(w, path) {
    const own = { folder: w.root, level: w.trustLevel, chosen: w.trustChosen, wanted: w.trustWanted };
    if (path === null) return own;
    const within = (file, dir) => file === dir || (file.startsWith(dir) && /[\\/]/.test(file.slice(dir.length - 1, dir.length + 1)));
    const around = w.trustProjects.filter((p) => within(path, p.folder) && !(within(path, w.root) && within(w.root, p.folder)));
    return around.sort((a, b) => b.folder.length - a.folder.length).at(0) ?? own;
  }

  // Ask the trust question of window `w` when something there was refused
  // for want of a decision (`wanted`, as the server says), it is the one
  // shown and the page has started: about one project at a time.
  /** method askForTrust(w: EditorWindow) => Undefined */
  askForTrust(w) {
    if (!this.started || this.askingTrust || w !== this.win) return;
    const waits = [this.trustAt(w, null), ...w.trustProjects].filter((p) => !p.chosen && p.level === "restricted" && p.wanted.length > 0);
    for (const project of waits.slice(0, 1)) {
      this.askingTrust = true;
      this.trustQuestion(w, project)
        .then(() => { this.askingTrust = false; this.askForTrust(w); })
        .catch((e) => { this.askingTrust = false; this.report(failure(e)); });
    }
  }

  // The trust question about `project`, as the editor asks it: what wants
  // to run, and the two answers, each for the project or for every folder
  // from now on. The answer is every client's; Esc puts the question off
  // for the session (`workspace.trust_later`), the project still undecided.
  /** method trustQuestion(w: EditorWindow, project: ProjectTrust) => Promise<Undefined> */
  async trustQuestion(w, project) {
    const { folder, wanted } = project;
    const wants = wanted.length > 0 ? ` Wants to run: ${wanted.join(", ")}.` : "";
    const choices = [
      { label: "Trust", detail: "programs can run this project's code", value: { level: "trusted", everywhere: false } },
      { label: "Keep restricted", detail: "programs that could run this project's code stay off", value: { level: "restricted", everywhere: false } },
      { label: "Trust every folder", detail: "and don't ask again", value: { level: "trusted", everywhere: true } },
      { label: "Keep every folder restricted", detail: "and don't ask again", value: { level: "restricted", everywhere: true } },
    ];
    const answers = await pickAmong(this.prompt, `Trust ${folder}?${wants}`, choices, null);
    if (answers.length === 0) {
      // Put off, unless another client answered meanwhile.
      const now = [this.trustAt(w, null), ...w.trustProjects].find((p) => p.folder === folder);
      if (now !== undefined && !now.chosen && wanted.length > 0) await rpcIn(w.id, "workspace.trust_later", { folder });
      return;
    }
    for (const { level, everywhere } of answers) await rpcIn(w.id, "workspace.trust", { level, folder, everywhere });
  }

  // The user did something in window `id` that runs `program` in the folder
  // `path` (none: the workspace's). Where that needs a trust its project
  // hasn't got, the server has every page ask, unless it was answered or put
  // off already: the status bar says then why nothing happened.
  /** method askToRun(id: WindowId, program: String, path: String | Null) => Promise<Undefined> */
  async askToRun(id, program, path) {
    const { level } = await rpcIn(id, "workspace.trust_ask", { program, path });
    if (level === "trusted") return;
    this.setStatus(level === "blocked" ? `${program} not run: this project is blocked` : `${program} needs trust: run Workspace Trust…`);
  }

  // The project of the file shown, whose trust the commands are about.
  /** method shownTrust() => ProjectTrust */
  shownTrust() {
    const path = listOf(this.view()).flatMap((v) => filePath(v.buf.origin)).at(0) ?? null;
    return this.trustAt(this.win, path);
  }

  // Window `w`'s buffers' names or states changed: drawn again, when it is
  // shown.
  /** method drawn(w: EditorWindow) => Undefined */
  drawn(w) {
    if (w !== this.win) return;
    this.renderAll();
    this.updateStatus();
  }

  // A process started on the workspace's host: its handle, to wait for its
  // result or kill it (types/fresh.d.js HostProcess).
  // With `stdoutTo` (a list of at most one path), its output goes to that
  // file instead, written as it comes.
  // (Window `w`'s: its exit comes to it, shown or not.)
  /** method startProcess(
   *   w: EditorWindow,
   *   program: String,
   *   args: String[],
   *   opts: {cwd: String},
   *   stdoutTo: String[],
   * ) => Promise<HostProcess> */
  async startProcess(w, program, args, opts, stdoutTo) {
    const workspace = w.id;
    const { proc } = await rpcIn(workspace, "proc.run", { program, args, cwd: opts.cwd, stdout_to: stdoutTo.at(0) ?? null });
    return { id: proc, result: this.exitOf(w, proc), kill: async () => (await rpcIn(workspace, "proc.kill", { proc })).killed };
  }
  // A process started on the server's own computer, whatever host the
  // workspace is on (a plugin's `spawnHostProcess`), in `cwd` there (none:
  // the server's default): its handle, as `startProcess`'s.
  /** method startHostProcess(
   *   w: EditorWindow,
   *   program: String,
   *   args: String[],
   *   cwd: String[],
   * ) => Promise<HostProcess> */
  async startHostProcess(w, program, args, cwd) {
    const workspace = w.id;
    const { proc } = await rpcIn(workspace, "proc.run", { program, args, cwd: cwd.at(0) ?? null, host: true });
    return { id: proc, result: this.exitOf(w, proc), kill: async () => (await rpcIn(workspace, "proc.kill", { proc })).killed };
  }
  // A process on window `w`'s host with its standard streams piped
  // (`proc.pipe`, a plugin's `spawnBackgroundProcess`), in `cwd` (none: the
  // workspace's root): its handle, with `write` for its standard input.
  // Without `stdin` its input is closed at once, so it reads nothing, as
  // the editor starts one. `hear(stream, text)` hears its output as it
  // comes ("out" or "err"), the last of it when it exits.
  /** method startPipe(
   *   w: EditorWindow,
   *   program: String,
   *   args: String[],
   *   cwd: String[],
   *   stdin: Boolean,
   *   hear: (String, String) => Undefined,
   * ) => Promise<PipeHandle> */
  async startPipe(w, program, args, cwd, stdin, hear) {
    const workspace = w.id;
    w.pipesStarting++;
    const proc = await this.openPipe(workspace, program, args, cwd).catch((e) => {
      w.pipesStarting--;
      if (w.pipesStarting === 0) w.earlyData.clear();
      throw e;
    });
    w.pipesStarting--;
    const decoders = { out: new TextDecoder(), err: new TextDecoder() };
    const to = (stream, data) => { hear(stream, (stream === "err" ? decoders.err : decoders.out).decode(bytesOf(data), { stream: true })); };
    w.piped.set(proc, to);
    for (const x of w.earlyData.get(proc) ?? []) to(x.stream, x.data);
    w.earlyData.delete(proc);
    if (w.pipesStarting === 0) w.earlyData.clear();
    if (!stdin) await rpcIn(workspace, "proc.close_stdin", { proc }).catch(() => undefined);
    const result = this.exitOf(w, proc).then((r) => {
      w.piped.delete(proc);
      // A character split across its last output.
      hear("out", decoders.out.decode());
      hear("err", decoders.err.decode());
      return r;
    });
    return {
      id: proc,
      result,
      kill: async () => (await rpcIn(workspace, "proc.kill", { proc })).killed,
      write: async (text) => { await rpcIn(workspace, "proc.write", { proc, data: base64Of(text) }); },
    };
  }
  // A pipe opened on workspace `workspace`'s host: its process.
  /** method openPipe(
   *   workspace: String,
   *   program: String,
   *   args: String[],
   *   cwd: String[],
   * ) => Promise<Number> */
  async openPipe(workspace, program, args, cwd) {
    /** const opened: {proc: Number} */
    const opened = await rpcIn(workspace, "proc.pipe", { program, args, cwd: cwd.at(0) ?? null });
    return opened.proc;
  }
  // Window `w`'s process `proc`'s result: the one that came before its
  // start was answered, else the one to come.
  /** method exitOf(w: EditorWindow, proc: Number) => Promise<ProcResult> */
  exitOf(w, proc) {
    const early = w.exited.get(proc);
    if (early !== undefined) { w.exited.delete(proc); return Promise.resolve(early); }
    return new Promise((resolve) => { w.waiting.set(proc, resolve); });
  }
  // A process on window `w`'s host, run to its end: its result.
  /** method runProcess(
   *   w: EditorWindow,
   *   program: String,
   *   args: String[],
   *   opts: {cwd: String},
   * ) => Promise<ProcResult> */
  async runProcess(w, program, args, opts) { return (await this.startProcess(w, program, args, opts, [])).result; }

  // Watch `path` in window `w`'s workspace: `f` hears of each change, the
  // window shown or not.
  /** method watch(
   *   w: EditorWindow,
   *   path: String,
   *   f: (String) => Undefined,
   * ) => Promise<() => Undefined> */
  async watch(w, path, f) {
    const workspace = w.id;
    const { watch } = await rpcIn(workspace, "fs.watch", { path });
    w.watches.set(watch, f);
    return () => { w.watches.delete(watch); rpcIn(workspace, "fs.unwatch", { watch }); };
  }

  // A language server answers for `b`: one is installed for its language
  // and not stopped (`lsp.stop`).
  // Whether the server of `b`'s language answers `method`, as it said
  // when it started.
  /** method lspOffers(b: Buffer, method: String) => Boolean */
  lspOffers(b, method) {
    const lang = b.language;
    if (lang === null || !this.lspAvailable(b)) return false;
    /** const s: LspState | Undefined */
    const s = this.win.lspStatus[lang];
    return s !== undefined && s.kind === "running" && s.offers.includes(method);
  }
  /** method lspAvailable(b: Buffer) => Boolean */
  lspAvailable(b) {
    const lang = b.language;
    return b.doc !== null && lang !== null && !b.large && this.win.lspLanguages.has(lang) && serverUp(this.win.lspStatus[lang]);
  }

  // ------------------------------------------------------------- input

  // The active view's mode's binding for key `k` (a list of at most one).
  /** method modeBinding(k: String) => ModeKey[] */
  modeBinding(k) {
    return this.win.activePane.shown.flatMap((v) => found(modeKey(this.modes, this.modeOf(this.win.activePane, v.buf), k))).slice(0, 1);
  }

  onInput() {
    const t = this.input.value;
    this.input.value = "";
    if (!t) return;
    if (this.win.activePane.shown.length === 0) return;
    const v = this.win.activePane.shown[0];
    if (v.buf.readOnly) return;
    // A buffer mode may claim printable keys (a panel's single-key commands).
    for (const bound of t.length === 1 ? this.modeBinding(t) : []) { bound.run(); return; }
    this.macros.text(t, true);
    this.editing.type(this.win.activePane, t);
  }

  // A virtual buffer of `text`, shown in a tab.
  showText(name, text) {
    this.createVirtual(this.win, { name, entries: [{ text, props: {}, style: null, inline: [] }], mode: null, readOnly: true, language: null, keep: false, place: "tab", lineNumbers: true });
  }

  // Theme `key`: every colour variable ({"--bg": "#1e1e1e", ...}). Everything
  // the page draws reads them; only the terminal's canvas copies them, and
  // the widget panels are drawn again by the server in it.
  applyTheme(key, vars) {
    for (const [k, v] of Object.entries(vars)) document.documentElement.style.setProperty(k, v);
    // The browser's own controls (check boxes, selects, scrollbars) in the
    // theme's light or dark, by its ground.
    for (const ground of listOf(/^#([0-9a-f]{6})$/i.exec(vars["--bg"] ?? "")).map((m) => parseInt(m[1], 16))) {
      const luma = 0.2126 * (ground >> 16) + 0.7152 * ((ground >> 8) & 255) + 0.0722 * (ground & 255);
      document.documentElement.style.colorScheme = luma < 128 ? "dark" : "light";
      // A skin's rules for a light or a dark ground (`.ground-light`).
      document.documentElement.classList.toggle("ground-light", luma >= 128);
      document.documentElement.classList.toggle("ground-dark", luma < 128);
    }
    for (const w of this.windows.values()) w.terminals.applyTheme();
    if (key !== this.themeKey) { this.themeKey = key; this.host.emit("theme.changed"); }
  }

  // What the top bar says of the keys: its hint, and the tooltips of the
  // workspace's name and the skin button.
  showKeys() {
    const said = (id, what) => this.keyboard.keyLabel(id).map((k) => `${k} ${what}`);
    this.keysSaid = {
      hint: [...said("palette.commands", "commands"), ...said("palette.files", "files"), ...said("terminal.toggle", "terminal")].join(" · "),
      workspace: this.keyboard.titled("Dock", "orchestrator.focus"),
      skin: this.keyboard.keyLabel("skin.next").map((k) => `Select Skin… (${k}: next skin)`).at(0) ?? "Select Skin…",
    };
    this.chrome.mark();
  }
  // Run the editor plugins' action `name` (a handler `registerCommand`
  // named): nothing when no plugin registered it.
  /** method runPluginAction(name: String) => Promise<Undefined> */
  runPluginAction(name) {
    for (const id of found(this.keyboard.pluginActions.get(name))) return this.run(id, undefined);
    return Promise.resolve(undefined);
  }
  // Run command `id`, with its one optional argument (a theme name for
  // `theme.use`, …). Resolves when it is done; a failure is reported. A
  // macro being recorded takes it (not the commands it runs itself).
  /** method run(id: String, arg: CommandArg) => Promise<Undefined> */
  run(id, arg) {
    const c = this.commands.get(id);
    if (c === undefined) { this.setStatus(`No command “${id}”`); return Promise.resolve(undefined); }
    this.macros.command(id, arg);
    this.macros.depth++;
    try {
      return c.run(arg).catch((e) => { this.report(`${id}: ${failure(e)}`); });
    } catch (e) {
      this.report(`${id}: ${failure(e)}`);
      return Promise.resolve(undefined);
    } finally {
      this.macros.depth--;
    }
  }

  // ------------------------------------------------------------- core commands

  registerCoreCommands() {
    const ed = () => this.editing;
    const P = () => this.win.activePane;
    // The active view, for the commands that run only when there is one
    // (vcmd, mv).
    // The active split's view (the commands that use it run only when it
    // has one: `hasView`).
    const V = () => {
      for (const v of this.win.activePane.shown) return v;
      throw new Error("the active split shows no view");
    };
    const hasView = () => this.win.activePane.shown.length > 0;
    const ro = () => { const v = V(); return !v || v.buf.readOnly; };
    // A command, listed in the palette or not (`hiddenCmd`). Declared
    // functions, so each takes an action of its own kind.
    const commands = this.commands;
    function cmd(id, title, run) { commands.set(id, { title, run: asCommand(run), source: "core", hidden: () => false }); }
    function hiddenCmd(id, title, run) { commands.set(id, { title, run: asCommand(run), source: "core", hidden: () => true }); }
    const toggle = (k) => () => {
      const on = this.settings.flags[k] !== true;
      this.settings.flags[k] = on;
      this.saveSettings();
      this.setStatus(`${k.replace(/_/g, " ")}: ${on ? "on" : "off"}`);
    };
    const page = (dir, extend) => () => P().page(dir, extend);
    const mutate = (f) => () => { if (!ro()) f(); };

    cmd("file.save", "File: Save", () => { for (const v of listOf(this.view())) if (v.buf.doc !== null) this.saveBuffer(v.buf, true); });
    cmd("file.saveAll", "File: Save All", async () => {
      const mod = [...this.win.buffers.values()].filter((b) => b.doc !== null && b.modified);
      for (const b of mod) await this.saveBuffer(b, true);
      this.setStatus(mod.length ? `Saved ${mod.length} file(s)` : "Nothing to save");
    });
    cmd("file.toggleReadOnly", "Toggle Read-Only Mode (Current Buffer)", () => { const b = V()?.buf; if (b) { b.readOnly = !b.readOnly; this.renderAll(); } });
    // Save As: the text written to another file (through the server's
    // file operations), which then opens; the original stays as it is.
    cmd("file.saveAs", "File: Save As…", () => { for (const v of listOf(this.view())) this.saveBufferAs(v.buf); });
    cmd("file.new", "File: New File", () => this.newUntitled());
    cmd("file.recoverUnsaved", "Recover Unsaved Buffer…", () => this.recoverUnnamed());
    cmd("file.language", "Set Language…", () => this.docFormat.pickLanguage());
    cmd("file.encoding", "Set Encoding… (reopen or save with)", () => this.docFormat.pickEncoding());
    cmd("file.lineEnding", "Set Line Ending…", () => this.docFormat.pickLineEnding());
    cmd("file.revert", "File: Revert (reload from disk)", async () => {
      const b = V()?.buf;
      if (!b?.doc) return;
      if (b.modified && !(await this.prompt.confirm(`Revert ${b.name}? Its unsaved changes are lost`, "Revert"))) return;
      try {
        for (const f of b.file) await rpcIn(f.workspace, "doc.reload", { doc: f.doc });
        this.setStatus(`Reverted ${b.name}`);
      } catch (e) { this.setStatus(`Not reverted: ${failure(e)}`); }
    });
    // The clipboard, from a menu: written and read where the browser allows
    // it (the keys go through the browser's own copy and paste).
    cmd("edit.copy", "Edit: Copy", async () => { for (const t of this.clipboard.copied(false)) await navigator.clipboard.writeText(t); });
    cmd("edit.cut", "Edit: Cut", async () => { for (const t of this.clipboard.copied(true)) await navigator.clipboard.writeText(t); });
    cmd("edit.paste", "Edit: Paste", async () => {
      try { this.clipboard.paste(await navigator.clipboard.readText()); } catch { this.setStatus("The browser did not allow reading the clipboard here: paste with Ctrl+V"); }
    });
    cmd("edit.undo", "Edit: Undo", () => { for (const v of listOf(this.view())) this.afterUndo(v, v.buf.doUndo()); });
    cmd("edit.redo", "Edit: Redo", () => { for (const v of listOf(this.view())) this.afterUndo(v, v.buf.doRedo()); });
    cmd("palette.commands", "Command Palette", () => this.prompt.palette(">"));
    cmd("palette.files", "Open File…", () => this.prompt.palette(""));
    cmd("palette.buffers", "Switch Buffer…", () => this.prompt.palette("#"));
    cmd("palette.line", "Go to Line…", () => this.prompt.palette(":"));
    commands.set("palette.open", { title: "Palette with a Prefix", run: asArgCommand((prefix) => this.prompt.palette(prefix ?? "")), source: "core", hidden: () => true });
    cmd("terminal.toggle", "Terminal: Toggle", () => this.win.terminalTabs.toggle());
    // (Each in the window shown as it starts: its terminal and tab are
    // that window's, shown or not once the server answers.)
    cmd("terminal.new", "Terminal: New", async () => {
      const w = this.win;
      w.terminalTabs.show(await w.terminals.create(null, null, null), w.terminalTabs.pane());
    });
    // The current terminal closed and a new one started in its tab's place.
    cmd("terminal.restart", "Terminal: Restart", async () => {
      const w = this.win;
      const p = w.terminalTabs.pane();
      for (const v of p.shown) if (terminalOf(v.buf.source).length > 0) await this.closeTab(p, v);
      w.terminalTabs.show(await w.terminals.create(null, null, null), p);
    });
    // The selection (or the cursor's line) typed into the terminal shown
    // last, as if pasted there; the terminal shows (and has the keys).
    cmd("terminal.sendSelection", "Terminal: Send Selection", async () => {
      const v = V();
      if (!v) return;
      const texts = copyText(v);
      if (texts.length === 0) { this.setStatus(UNHELD_COPY); return; }
      const text = texts[0];
      const w = this.win;
      const p = w.terminalTabs.pane();
      const id = p.shown.flatMap((v) => terminalOf(v.buf.source)).at(0) ?? await w.terminals.create(null, null, null);
      w.terminalTabs.show(id, p);
      await w.terminals.send(id, text);
    });
    cmd("skin.select", "Select Skin…", () => this.skins.pick());
    cmd("skin.next", "Next Skin", () => this.skins.cycle(1));
    cmd("view.splitRight", "View: Split Right", () => this.splitActive("h"));
    cmd("view.splitDown", "View: Split Down", () => this.splitActive("v"));
    cmd("view.closeSplit", "View: Close Split", () => this.closePane(P()));
    cmd("view.nextSplit", "View: Next Split", () => { const ps = panesOf(this.win.layoutTree); this.focusPane(ps[(ps.indexOf(P()) + 1) % ps.length]); });
    cmd("view.prevSplit", "View: Previous Split", () => { const ps = panesOf(this.win.layoutTree); this.focusPane(ps[(ps.indexOf(P()) - 1 + ps.length) % ps.length]); });
    cmd("view.closeTab", "View: Close Tab", () => { const p = P(); for (const v of p.shown) this.closeTab(p, v); });
    cmd("view.keepOpen", "View: Keep Tab Open (preview tab)", () => { for (const v of listOf(this.view())) this.keep(v); });
    cmd("settings.previewTabs", "Settings: Toggle Preview Tabs", toggle("preview_tabs"));
    // Zoom: the editor's and the terminals' text, a tenth at a time.
    const zoom = (z) => {
      this.settings.zoom = Math.round(clamp(z, 0.5, 3) * 10) / 10;
      document.body.style.setProperty("--editor-zoom", String(this.settings.zoom));
      this.saveSettings();
      this.remeasure();
      this.setStatus(`Zoom ${Math.round(this.settings.zoom * 100)}%`);
    };
    cmd("view.zoomIn", "View: Zoom In", () => zoom(this.settings.zoom + 0.1));
    cmd("view.zoomOut", "View: Zoom Out", () => zoom(this.settings.zoom - 0.1));
    cmd("view.zoomReset", "View: Reset Zoom", () => zoom(1));
    cmd("view.toggleSidebar", "View: Toggle Sidebar", () => { this.showSidebar(!this.sidebarOnScreen()); });
    hiddenCmd("view.showSidebar", "View: Show Sidebar", () => { this.showSidebar(true); });
    cmd("file.recent", "File: Open Recent…", () => {
      const rel = (p) => shownFrom(this.win.root, p);
      const list = this.win.memory.recent();
      if (!list.length) { this.setStatus("No recent files"); return; }
      this.prompt.open({
        title: "Open Recent",
        value: "",
        items: list.map((p) => ({ label: rel(p), detail: baseName(p), value: p })),
        start: 0,
        onAccept: (it) => { this.win.files.open(it.value, { line: null, column: 1, place: "tab", preview: null, focus: true, followed: false }); },
        onChange: (_it) => {},
        onCancel: () => {},
      });
    });
    cmd("view.maximizeSplit", "View: Toggle Maximize Split", () => {
      this.win.maximized = this.win.maximized.length > 0 || panesOf(this.win.layoutTree).length < 2 ? [] : [P()];
      this.showMaximized();
      this.renderAll();
    });
    cmd("view.closeOtherTabs", "View: Close Other Tabs", () => { const p = P(); for (const v of p.shown) this.closeTabs(p, (x, _i) => x !== v); });
    cmd("view.closeAllTabs", "View: Close All Tabs", async () => { for (const p of panesOf(this.win.layoutTree)) await this.closeTabs(p, (_x, _i) => true); });
    cmd("view.nextTab", "View: Next Tab", () => this.cycleTab(1));
    cmd("view.prevTab", "View: Previous Tab", () => this.cycleTab(-1));
    cmd("view.toggleWrap", "View: Toggle Line Wrap (Current Buffer)", () => { for (const v of listOf(this.view())) { v.opts.wrap = !v.opts.wrap; P().scheduleRender(); } });
    cmd("view.toggleLineNumbers", "View: Toggle Line Numbers (Current Buffer)", () => { for (const v of listOf(this.view())) { v.opts.lineNumbers = !showsLineNumbers(v); v.opts.lineNumbersPinned = true; P().scheduleRender(); } });
    cmd("view.toggleCurrentLine", "View: Toggle Current Line Highlight", toggle("highlight_current_line"));
    cmd("view.toggleOccurrences", "View: Toggle Occurrence Highlight", toggle("highlight_occurrences"));
    cmd("view.toggleWhitespace", "View: Toggle Whitespace Indicators", toggle("show_whitespace"));
    cmd("view.toggleIndentGuides", "View: Toggle Indentation Guides", toggle("show_indent_guides"));
    cmd("view.toggleBrackets", "View: Toggle Matching Bracket Highlight", toggle("highlight_brackets"));
    cmd("view.toggleRainbow", "View: Toggle Rainbow Brackets", toggle("rainbow_brackets"));
    cmd("view.toggleScrollSync", "View: Toggle Scroll Sync", toggle("scroll_sync"));
    hiddenCmd("view.scrollUp", "View: Scroll Up", () => P().scrollRows(-1));
    vcmd("view.recenter", "View: Recenter", () => P().reveal(true));
    hiddenCmd("view.scrollDown", "View: Scroll Down", () => P().scrollRows(1));
    cmd("view.addRuler", "View: Add Ruler", async () => {
      for (const t of listOf(await this.prompt.ask({ title: "Ruler at column", value: "80", hint: "", select: true }))) {
        const n = parseInt(t, 10);
        if (n > 0) { this.settings.rulers = [...new Set([...this.settings.rulers, n])].sort((a, b) => a - b); this.saveSettings(); }
      }
    });
    cmd("view.removeRulers", "View: Remove Rulers", () => { this.settings.rulers = []; this.saveSettings(); });
    cmd("settings.autoSave", "Settings: Toggle Auto Save", toggle("auto_save"));
    cmd("settings.autoClose", "Settings: Toggle Auto Close Brackets", toggle("auto_close"));
    cmd("settings.keymapDefault", "Keymap: Default", () => { this.settings.keymap = "default"; this.saveSettings(); });
    cmd("settings.keymapEmacs", "Keymap: Emacs", () => { this.settings.keymap = "emacs"; this.saveSettings(); });
    // Any of the editor's keymaps (the user's own among them).
    cmd("settings.keymap", "Keymap: Select…", async () => {
      const choices = this.keymaps.map((k) => ({ label: k, detail: "", value: k }));
      for (const k of await pickAmong(this.prompt, "Keymap", choices, some(this.settings.keymap))) {
        this.settings.keymap = k;
        this.saveSettings();
      }
    });
    cmd("go.back", "Go Back", () => this.historyStep(-1));
    cmd("go.forward", "Go Forward", () => this.historyStep(1));
    hiddenCmd("view.focusEditor", "View: Focus Editor", () => this.focusPane(P()));
    // The editor's Switch Project: a folder picked on the server's machine
    // becomes the workspace shown (the one open there already, else opened
    // as the editor opens a folder: its trust its own). The one shown
    // before stays open, in the dock: the server keeps its workspaces for
    // every client (another page, an editor window), so one goes when it
    // is archived there, not when a page looks elsewhere.
    cmd("workspace.switchProject", "File: Switch Project…", async () => {
      for (const root of await this.prompt.pickFolder("Switch project", this.win.root)) {
        /** const opened: {workspace: WorkspaceEntry} */
        const opened = await rpc("workspace.open", { root, trusted: false });
        this.workspaces.added(opened.workspace);
        await this.show(opened.workspace.id);
      }
    });
    cmd("workspace.trust", "Workspace: Trust (allow processes, terminals and language servers)", async () => {
      // A folder Fresh trusted by itself is trusted again, as the
      // person's choice: what waits for one (Markdown code-block tools)
      // runs then.
      const { folder, level, chosen } = this.shownTrust();
      if (level === "trusted" && chosen) { this.setStatus("The workspace is trusted"); return; }
      await rpcIn(this.win.id, "workspace.trust", { folder });
    });
    cmd("workspace.block", "Workspace: Block Process Execution", async () => {
      await rpcIn(this.win.id, "workspace.trust", { level: "blocked", folder: this.shownTrust().folder });
    });
    // The editor's trust question (`workspace_trust_prompt`, what a
    // Markdown document's trust notice and the status bar open), asked at
    // will.
    cmd("workspace.trustPrompt", "Workspace Trust…", async () => { await this.trustQuestion(this.win, this.shownTrust()); });
    // The editor's manual (its Help, `show_help`), as the server lays it
    // out (its escape codes read as the editor reads them, as styles), in
    // the read-only buffer the editor shows it in, of the editor's help
    // mode: `q` closes the tab, the other keys are the buffer's own. One
    // open already is shown again.
    this.modes.set(HELP_MODE, [{ key: "q", run: () => { this.run("view.closeTab", undefined); }, shortcut: false, on: [] }]);
    cmd("help.manual", "Help: Show Manual", async () => {
      // (Shown in the window it was asked in, while it is shown.)
      const w = this.win;
      /** function openManual(name: String) => Buffer[] */
      const openManual = (name) => [...w.buffers.values()].filter((x) => x.isVirtual && x.name === name).slice(0, 1);
      // One open already is shown without asking the server again: what
      // the user does next (`q`) is then done to it, not undone by a late
      // answer that finds it closed and opens it again.
      for (const name of listOf(this.manualName)) for (const b of openManual(name)) { this.showInTab(b); return; }
      /** const manual: HelpManual */
      const manual = await rpc("help.manual", {});
      this.manualName = some(manual.name);
      if (w !== this.win) return;
      for (const b of openManual(manual.name)) { this.showInTab(b); return; }
      this.createVirtual(w, {
        name: manual.name, entries: [{ text: manual.text, props: {}, style: null, inline: manual.styles.map(styledPart) }],
        mode: HELP_MODE, readOnly: true, language: null, keep: false, place: "tab", lineNumbers: false,
      });
    });
    cmd("help.log", "Show Log", () => this.createVirtual(this.win, {
      name: "*Log*", entries: this.log.map(logEntry),
      mode: null, readOnly: true, language: null, keep: false, place: "tab", lineNumbers: true,
    }));

    // Motion and selection: nothing to do without a view.
    // Commands on the active view (nothing without one); a motion's is hidden.
    function vcmd(id, title, f) { commands.set(id, { title, run: asCommand(() => (hasView() ? f() : undefined)), source: "core", hidden: () => false }); }
    function mv(id, title, f) { commands.set(id, { title, run: asCommand(() => (hasView() ? f() : undefined)), source: "core", hidden: () => true }); }
    // Left and Right go the way the caret's paragraph reads: in a right to
    // left line, Left steps on through the text (bidi.js).
    const rtlHere = () => listOf(P().view.buf.text).some((L) => {
      const i = L.indexOf(P().view.primary.pos);
      return i >= 0 && paragraphRtl(L.lines[i] ?? "");
    });
    /** function lr(fwd: Boolean, extend: Boolean) => Undefined */
    const lr = (fwd, extend) => (fwd !== rtlHere() ? ed().right(P(), extend) : ed().left(P(), extend));
    mv("cursor.left", "Left", () => lr(false, false)); mv("cursor.right", "Right", () => lr(true, false));
    mv("cursor.leftInLine", "Left in Line", () => ed().leftInLine(P()));
    mv("select.left", "Select Left", () => lr(false, true)); mv("select.right", "Select Right", () => lr(true, true));
    // The editor's word motions (`move_word_left`, `move_word_right`,
    // `move_word_end` and their selecting kin), run by its own code.
    // In a right to left line they swap as Left and Right do: a step back
    // becomes the step forward the keymap binds Ctrl+Right to (word end), and
    // a step forward becomes a step back.
    /** function wd(kind: WordMotion, extend: Boolean) => Undefined */
    const wd = (kind, extend) => ed().word(P(), rtlHere() ? (kind === "start_left" ? "end_right" : "start_left") : kind, extend);
    mv("cursor.wordLeft", "Word Left", () => wd("start_left", false)); mv("cursor.wordRight", "Word Right", () => wd("start_right", false));
    mv("cursor.wordEnd", "Word End", () => wd("end_right", false));
    mv("select.wordLeft", "Select Word Left", () => wd("start_left", true)); mv("select.wordRight", "Select Word Right", () => wd("start_right", true));
    mv("select.wordEnd", "Select to Word End", () => wd("end_right", true));
    mv("cursor.up", "Up", () => ed().vertical(P(), -1, false)); mv("cursor.down", "Down", () => ed().vertical(P(), 1, false));
    mv("select.up", "Select Up", () => ed().vertical(P(), -1, true)); mv("select.down", "Select Down", () => ed().vertical(P(), 1, true));
    mv("cursor.home", "Smart Home", () => ed().home(P(), false)); mv("cursor.end", "Line End", () => ed().end(P(), false));
    mv("select.home", "Select Smart Home", () => ed().home(P(), true)); mv("select.end", "Select to Line End", () => ed().end(P(), true));
    mv("cursor.lineStart", "Line Start", () => ed().lineStart(P(), false)); mv("select.lineStart", "Select to Line Start", () => ed().lineStart(P(), true));
    mv("cursor.docStart", "Document Start", () => { for (const v of listOf(this.view())) this.pushHistory(v, v.primary.pos); return this.gotoByte(0, false); });
    mv("cursor.docEnd", "Document End", () => { for (const v of listOf(this.view())) this.pushHistory(v, v.primary.pos); return this.gotoByte(V().buf.len, false); });
    mv("select.docStart", "Select to Document Start", () => this.gotoByte(0, true));
    mv("select.docEnd", "Select to Document End", () => this.gotoByte(V().buf.len, true));
    mv("cursor.pageUp", "Page Up", page(-1, false)); mv("cursor.pageDown", "Page Down", page(1, false));
    mv("select.pageUp", "Select Page Up", page(-1, true)); mv("select.pageDown", "Select Page Down", page(1, true));
    vcmd("cursor.paragraphUp", "Go to Previous Paragraph", () => ed().paragraph(P(), -1, false));
    vcmd("cursor.paragraphDown", "Go to Next Paragraph", () => ed().paragraph(P(), 1, false));
    mv("select.paragraphUp", "Select to Previous Paragraph", () => ed().paragraph(P(), -1, true));
    mv("select.paragraphDown", "Select to Next Paragraph", () => ed().paragraph(P(), 1, true));
    vcmd("cursor.matchingBracket", "Go to Matching Bracket", () => ed().matchingBracket(P()));
    vcmd("cursor.addAbove", "Add Cursor Above", () => addCursorVertical(P(), -1));
    vcmd("cursor.addBelow", "Add Cursor Below", () => addCursorVertical(P(), 1));
    cmd("select.all", "Select All", () => { for (const v of listOf(this.view())) { v.cursors = [selecting(v.buf.len, 0)]; P().scheduleRender(); } });
    vcmd("select.line", "Select Line", () => selectLine(P()));
    vcmd("select.nextOccurrence", "Select Next Occurrence", () => ed().selectNextOccurrence(P()));
    vcmd("select.allOccurrences", "Select All Occurrences", () => ed().selectAllOccurrences(P()));
    vcmd("select.expand", "Expand Selection", () => ed().expandSelection(P()));
    vcmd("select.shrink", "Shrink Selection", () => shrinkSelection(P()));
    mv("select.blockUp", "Block Select Up", () => blockSelect(P(), -1, 0));
    mv("select.blockDown", "Block Select Down", () => blockSelect(P(), 1, 0));
    mv("select.blockLeft", "Block Select Left", () => blockSelect(P(), 0, -1));
    mv("select.blockRight", "Block Select Right", () => blockSelect(P(), 0, 1));
    // Editing.
    mv("edit.newline", "Newline", mutate(() => ed().newline(P())));
    cmd("edit.insertLineBelow", "Insert Line Below", mutate(() => ed().insertLineBelow(P())));
    mv("edit.backspace", "Backspace", mutate(() => ed().backspace(P(), false)));
    mv("edit.deleteWordBack", "Delete Word Backward", mutate(() => ed().backspace(P(), true)));
    mv("edit.delete", "Delete", mutate(() => ed().del(P(), false)));
    mv("edit.deleteWordForward", "Delete Word Forward", mutate(() => ed().del(P(), true)));
    mv("edit.indent", "Indent", mutate(() => ed().indent(P(), 1)));
    mv("edit.dedent", "Dedent", mutate(() => ed().indent(P(), -1)));
    mv("edit.escape", "Escape", () => { if (this.popupShown.length === 0 && this.dismissNotice()) return; for (const v of listOf(this.view())) { v.cursors = [v.primary]; v.primary.anchor = none(); } this.hidePopup(); this.host.emit("escape"); P().scheduleRender(); });
    cmd("edit.deleteLine", "Delete Line", mutate(() => ed().deleteLine(P())));
    cmd("edit.duplicateLine", "Duplicate Line", mutate(() => ed().duplicateLine(P())));
    cmd("edit.moveLineUp", "Move Line Up", mutate(() => ed().moveLines(P(), -1)));
    cmd("edit.moveLineDown", "Move Line Down", mutate(() => ed().moveLines(P(), 1)));
    cmd("edit.toggleComment", "Toggle Comment", mutate(() => ed().toggleComment(P())));
    cmd("edit.upperCase", "Transform to Uppercase", mutate(() => ed().transform(P(), (t) => t.toUpperCase())));
    cmd("edit.lowerCase", "Transform to Lowercase", mutate(() => ed().transform(P(), (t) => t.toLowerCase())));
    cmd("edit.sortLines", "Sort Lines", mutate(() => ed().sortLines(P())));
    cmd("edit.trimTrailing", "Trim Trailing Whitespace", mutate(() => ed().trimTrailing(P())));
    cmd("edit.transposeChars", "Transpose Characters", mutate(() => ed().transposeChars(P())));
    cmd("edit.transposeLines", "Transpose Lines", mutate(() => ed().transposeLines(P())));
    vcmd("fold.toggle", "Toggle Fold", () => toggleFold(P()));
    vcmd("fold.all", "Fold All", () => foldAll(P()));
    vcmd("fold.none", "Unfold All", () => unfoldAll(P()));
    // Emacs: mark and kill ring.
    mv("edit.setMark", "Set Mark", () => { const v = V(); v.primary.anchor = some(v.primary.pos); this.setStatus("Mark set"); });
    // The primary cursor's text from `rangeOf` onto the kill ring, and
    // deleted (`cut`).
    const kill = (rangeOf, cut) => {
      const v = V();
      for (const held of ed().held(v.buf, [v.primary], rangeOf)) {
        for (const h of held.values()) this.killRing.unshift(h.text);
        if (cut) ed().replace(P(), (c) => found(held.get(c)).map((h) => put(h.start, h.end, "")).at(0) ?? KEEP);
        else { v.primary.anchor = none(); P().scheduleRender(); }
      }
    };
    // To the line's end, or the line break at its end.
    mv("edit.killLine", "Kill Line", mutate(() => kill((c) => {
      const ln = lineAt(V().buf, c.pos);
      const end = c.pos < ln.end ? ln.end : Math.min(ln.end + 1, V().buf.len);
      return end > c.pos ? { start: c.pos, end } : null;
    }, true)));
    mv("edit.killRegion", "Kill Region", mutate(() => kill(sel, true)));
    mv("edit.copyRegion", "Copy Region", () => kill(sel, false));
    mv("edit.yank", "Yank", mutate(() => { for (const text of this.killRing.slice(0, 1)) ed().type(P(), text); }));
  }

  // ------------------------------------------------------------- a document's text, again

  // Buffer `b`'s document has a line index (`lines` long) now: its window
  // is fetched again, with line numbers.
  /** method reindexed(w: EditorWindow, b: Buffer, lines: Number) => Promise<Undefined> */
  async reindexed(w, b, lines) {
    await b.indexed(lines, w.viewsOf(b).map((v) => v.top).at(0) ?? 0);
    this.renderBuffer(b.id);
    if (w === this.win) this.updateStatus();
  }

  // Window `w`'s buffer `b`'s document was loaded again (a huge file
  // changed on disk): its views go to its start, and its window is
  // fetched again.
  /** method reloadedDoc(w: EditorWindow, b: Buffer, info: DocInfo) => Promise<Undefined> */
  async reloadedDoc(w, b, info) {
    b.reloaded(info);
    const views = w.viewsOf(b);
    for (const v of views) {
      for (const c of v.cursors) { c.pos = Math.min(c.pos, b.len); c.anchor = none(); }
      v.setTop(0);
    }
    await b.ensure(views.map((v) => v.primary.pos).at(0) ?? 0, ENSURE_AFTER);
    this.drawn(w);
    this.unsaved.schedule(b);
    this.bufferEvent("buffer.synced", b, [], false);
  }
  // Every split, in layout order.
  panes() { return panesOf(this.win.layoutTree); }
  // The split of id `id` (a list of at most one).
  paneById(id) { return panesOf(this.win.layoutTree).filter((p) => p.id === id); }
  // The views of buffer `b`, in every split.
  viewsOf(b) { return panesOf(this.win.layoutTree).flatMap((p) => p.views.filter((v) => v.buf === b)); }

  /** method afterUndo(v: View, ops: Op[]) => Undefined */
  afterUndo(v, ops) {
    for (const last of found(ops.at(-1))) {
      v.keepPrimary();
      this.editing.place(v.pane, last.t === "ins" ? last.pos + byteLen(last.text) : last.pos, false);
    }
  }

  // The settings changed (a command, a plugin): this browser's part is
  // kept here and the editor's written to its config, the user's file the
  // terminal editor reads (each setting changed, one write after another),
  // and the page drawn again. Every client hears of a write
  // (`settings.changed`) and asks for the settings and keymap again.
  saveSettings() {
    saveLocal(this.settings);
    const was = this.editorSettings;
    const now = editorOf(this.settings, was);
    this.editorSettings = now;
    // (The configuration of the window shown's folder, as the editor's is
    // its active window's.)
    const workspace = this.win.id;
    for (const c of changes(was, now)) {
      this.settingWrites = this.settingWrites
        .then(() => rpcIn(workspace, "config.save", { path: this.settingPaths[c.name], value: JSON.parse(c.json) }))
        .then((_r) => undefined)
        .catch((e) => { this.report(`settings: ${failure(e)}`); });
    }
    this.keyboard.rebind();
    this.renderAll();
  }
  // The editor's settings and keymap, asked again once the writes this
  // page made are done: what another client or this one changed.
  async reloadSettings() {
    await this.settingWrites;
    // (Of the window shown's folder, as the editor's configuration is its
    // active window's. All asked at once, then each awaited: they are of
    // different types.)
    const workspace = this.win.id;
    const asked = { s: rpcIn(workspace, "settings.get", {}), k: rpcIn(workspace, "keymap.get", {}), c: rpcIn(workspace, "config.get", {}), i: rpcIn(workspace, "config.indentation", {}), n: rpcIn(workspace, "config.new_line", {}) };
    const s = await asked.s, k = await asked.k, c = await asked.c, i = await asked.i, n = await asked.n;
    this.editorSettings = s.settings;
    this.settingPaths = s.paths;
    this.keymaps = s.keymaps;
    this.keyboard.editorKeymap = k;
    this.editorConfig = c.config;
    this.updateStatus();
    this.plainIndentation = i;
    this.plainNewLine = n;
    for (const w of this.windows.values()) for (const b of w.buffers.values()) this.learnIndentation(b);
    this.settings = settingsOf(s.settings, localOf(this.settings));
    this.keyboard.rebind();
    this.renderAll();
    this.editorPlugins.configChanged();
    // The skin the configuration names, and its theme (Classic's is the
    // configuration's `theme`).
    await this.skins.follow();
  }
  cycleTab(d) {
    const p = this.win.activePane;
    if (p.views.length === 0 || p.shown.length === 0) return;
    const i = (p.views.indexOf(p.shown[0]) + d + p.views.length) % p.views.length;
    p.show(p.views[i].buf, false);
  }

  // ------------------------------------------------------------- hover and popups

  hoverProvide(f) { this.hoverProviders.push(f); }

  onHover(pane, p, x, y) {
    clearTimeout(this.hoverTimer);
    if (p == null || pane.shown.length === 0) return;
    const b = pane.shown[0].buf;
    this.hoverTimer = setTimeout(async () => {
      const parts = [];
      for (const f of this.hoverProviders) {
        try { const t = await f(b, p); if (t) parts.push(t); } catch {}
      }
      // (Not once another window is shown: the split is not on screen.)
      if (parts.length && this.win.hasPane(pane)) this.popup(parts.join("\n\n"), { x, y: y + this.metrics.lh });
    }, 600);
  }

  // Markdown `md` in the popup under the active view's caret.
  /** method popupAtCaret(md: String) => Undefined */
  popupAtCaret(md) {
    const pane = this.win.activePane;
    const r = pane.surfaceEl.getBoundingClientRect();
    const under = pane.shown.flatMap((v) => pane.caretBox(v.primary.pos)).map((c) => ({ x: c.x, y: c.y + c.h }));
    this.popup(md, under.at(0) ?? { x: r.left, y: r.top });
  }

  // Markdown `md` in the popup at `at`.
  /** method popup(md: String, at: Point) => Undefined */
  popup(md, at) {
    this.popupShown = [{ md, left: Math.min(at.x, innerWidth - 420), top: at.y }];
    this.chrome.mark();
  }
  hidePopup() {
    if (this.popupShown.length === 0) return;
    this.popupShown = [];
    this.chrome.mark();
  }
  // The popup: its markdown drawn where it was asked for (hidden while
  // none is).
  /** method popupView(b: Builder) => Undefined */
  popupView(b) {
    const shown = this.popupShown;
    b.open("div", "popup", shown.length > 0 ? "md" : "md hidden");
    b.attr("id", "popup");
    for (const p of shown) {
      b.style("left", `${p.left}px`);
      b.style("top", `${p.top}px`);
      proseView(b, p.md);
    }
    b.close();
  }

  // Put up notice `n`, in place of one under its key.
  /** method showNotice(n: Notice) => Undefined */
  showNotice(n) {
    this.notices = [...this.notices.filter((x) => x.key !== n.key), n];
    this.chrome.mark();
  }
  // Take the notice under `key` down, unanswered.
  /** method closeNotice(key: String) => Undefined */
  closeNotice(key) {
    const kept = this.notices.filter((x) => x.key !== key);
    if (kept.length === this.notices.length) return;
    this.notices = kept;
    this.chrome.mark();
  }
  // The notices shown now: those of no buffer and the active buffer's; a
  // notice whose buffer has closed (in every window) goes.
  /** method shownNotices() => Notice[] */
  shownNotices() {
    const windows = [...this.windows.values()];
    const open = this.notices.filter((n) => n.buffer.every((id) => windows.some((w) => w.buffers.has(id))));
    if (open.length !== this.notices.length) this.notices = open;
    const active = listOf(this.view()).map((v) => v.buf.id);
    return open.filter((n) => n.buffer.every((id) => active.includes(id)));
  }
  // Notice `n` answered with `actionId`: it goes, and its plugin hears.
  /** method answerNotice(n: Notice, actionId: String) => Undefined */
  answerNotice(n, actionId) {
    this.notices = this.notices.filter((x) => x !== n);
    this.chrome.mark();
    n.answer(actionId);
  }
  // Esc with a notice shown: the latest goes, dismissed. Whether one did.
  /** method dismissNotice() => Boolean */
  dismissNotice() {
    for (const n of this.shownNotices().slice(-1)) { this.answerNotice(n, "dismissed"); return true; }
    return false;
  }
  // The notices shown, in the page's bottom right, the latest lowest. A
  // press on one keeps the keyboard where it was.
  /** method noticeView(b: Builder) => Undefined */
  noticeView(b) {
    const shown = this.shownNotices();
    b.open("div", "notices", shown.length > 0 ? "notices" : "notices hidden");
    b.attr("id", "notices");
    for (const n of shown) {
      b.open("div", `notice:${n.key}`, "notice");
      b.attr("role", "status");
      b.on("mousedown", (e) => { e.preventDefault(); });
      b.leaf("div", "title", "notice-title", n.title);
      b.leaf("div", "message", "notice-message", n.message);
      b.open("div", "actions", "notice-actions");
      for (const a of n.actions) {
        b.open("button", `action:${a.id}`, "notice-action");
        b.attr("type", "button");
        b.on("click", (_e) => { this.answerNotice(n, a.id); });
        b.text(a.label);
        b.close();
      }
      b.close();
      b.close();
    }
    b.close();
  }


  // ------------------------------------------------------------- status

  setStatus(m) { this.status = m; this.updateStatus(); }
  // The server's events stopped for good (it restarted, or dropped this
  // page): nothing here is current any more. Said over the page, with the
  // way back (a reload: a new client of the server, which kept the
  // documents' unsaved text).
  lostServer() {
    const box = document.createElement("div");
    box.className = "lost-server";
    const p = document.createElement("p");
    p.textContent = "Fresh lost its connection to the server: what this page shows is no longer current. Unsaved edits the server received are kept.";
    const b = document.createElement("button");
    b.className = "ui-button primary";
    b.textContent = "Reload";
    b.onclick = () => { location.reload(); };
    const inner = document.createElement("div");
    inner.className = "lost-server-box";
    inner.append(p, b);
    box.append(inner);
    document.body.append(box);
    this.editorPlugins.stopTimers();
    this.setStatus("Lost the connection to the server");
  }
  // The editor's own words at `key`, its `%{name}` parts filled from
  // `args`, as its `t!` gives them (the key itself when it has none).
  /** method t(key: String, args: Dict<String>) => String */
  t(key, args) { return interpolate(this.editorStrings.get(key) ?? key, args); }

  // A status bar item of a part's own (made the first time).
  /** method statusItem(id: String) => StatusItem */
  statusItem(id) {
    const it = this.statusItems.get(id) ?? statusFact();
    this.statusItems.set(id, it);
    return { set: (text, o) => { it.text = text; it.title = o.title; it.onClick = o.onClick; this.updateStatus(); } };
  }

  // The status bar, laid out as the editor lays its own: the elements the
  // configuration names (`editor.status_bar.left` / `right`, each a
  // `{token}`), in its order, `separator` between them; each element this
  // client's fact for it (none: not shown). A plugin's element is the
  // value it set for the active buffer (`{plugin:token}`); a part of the
  // page's own sets its element's facts (`statusItem`: `lsp`,
  // `search_nav#next`). A fact that has an action runs it when clicked;
  // its tooltip names it and its key. The bar is written only when what it
  // shows changed.
  updateStatus() {
    const cmd = (id) => () => { this.run(id, undefined); };
    const titled = (what, id) => this.keyboard.titled(what, id);
    const fact = (text, title, run) => [statusFactOf(text, title, run)];
    /** const items: (String) => StatusFact[] */
    const items = (element) => [...this.statusItems.entries()].filter(([id, it]) => (id === element || id.startsWith(`${element}#`)) && it.text !== "").map(([_id, it]) => it);
    // The active document's view (a terminal's tab has none).
    const views = listOf(this.view()).filter((x) => terminalOf(x.buf.source).length === 0);
    /** const cursor: (Boolean) => StatusFact[] */
    const cursor = (compact) => views.flatMap((view) => {
      const b = view.buf, c = view.primary;
      const name = compact ? "cursor:compact" : "cursor";
      for (const L of listOf(b.text)) {
        const i = L.indexOf(c.pos);
        if (i < 0) continue;
        // Its line and the line's text before it, worded by the editor's
        // own code (`statusText`); a line whose start is not held (a window
        // inside a huge line), or a buffer whose lines are not counted:
        // its byte.
        // A stray byte as the module reads one (`forModule`): JSON would
        // write its lone surrogate as an escape the module refuses.
        const before = forModule(L.lines[i].slice(0, L.idxOf(i, c.pos)));
        const known = L.startsLine(i) ? listOf(L.firstLine).flatMap((f) => listOf(b.totalLines).map((n) => JSON.stringify({ element: name, line: f + i, before, line_count: n }))) : [];
        const text = statusText(known.at(0) ?? JSON.stringify({ element: name, byte: c.pos }));
        return fact(text, titled("Go to Line", "palette.line"), cmd("palette.line"));
      }
      return [];
    });
    /** const doc: (((Buffer) => StatusFact[])) => StatusFact[] */
    const doc = (f) => views.flatMap((v) => f(v.buf));
    /** const element: (String) => StatusFact[] */
    const element = (token) => {
      const name = token.replace(/^\{/, "").replace(/\}$/, "");
      if (name === "cursor") return cursor(false);
      if (name === "cursor:compact") return cursor(true);
      if (name === "filename") return doc((b) => fact(statusText(JSON.stringify({ element: name, name: b.name, modified: b.modified, read_only: b.readOnly })), filePath(b.origin).at(0) ?? "", null));
      if (name === "read_only") return doc((b) => (b.readOnly && !b.isVirtual ? fact("[RO]", "Read-only: click to allow editing", cmd("file.toggleReadOnly")) : []));
      if (name === "cursor_count") return views.flatMap((v) => (v.cursors.length > 1 ? fact(this.t("status.cursors", { count: String(v.cursors.length) }), titled("Remove the other cursors", "edit.escape"), cmd("edit.escape")) : []));
      if (name === "diagnostics") {
        return doc((b) => {
          const ss = b.decor.severities();
          // Errors, warnings, and the rest (information, hints).
          const text = statusText(JSON.stringify({ element: name, errors: ss.filter((x) => x === 1).length, warnings: ss.filter((x) => x === 2).length, infos: ss.filter((x) => x >= 3).length }));
          return text === "" ? [] : fact(text, titled("Show Diagnostics Panel", "diagnostics_panel.show_diagnostics_panel"), cmd("diagnostics_panel.show_diagnostics_panel"));
        });
      }
      if (name === "line_ending") return doc((b) => listOf(b.doc === null ? null : b.lineEnding).flatMap((e) => fact(e, titled("Line ending: Set Line Ending", "file.lineEnding"), cmd("file.lineEnding"))));
      if (name === "encoding") return doc((b) => listOf(b.doc === null ? null : b.encoding).flatMap((e) => fact(e, titled("Encoding: Reopen or Save with Encoding", "file.encoding"), cmd("file.encoding"))));
      if (name === "language") return doc((b) => (b.doc !== null ? fact(b.language ?? "plain text", titled("Language: Set Language", "file.language"), cmd("file.language")) : listOf(b.language).flatMap((l) => fact(l, "", null))));
      if (name === "messages") {
        // The message, a macro being recorded, a file read as it is
        // viewed, and what the page's parts say.
        return [
          ...(this.status === "" ? [] : fact(this.status, "", null)),
          ...this.macros.recording.flatMap((r) => fact(`● REC ${r.register}`, titled("Recording a macro: Stop Recording Macro", "macro.stop"), cmd("macro.stop"))),
          ...doc((b) => (b.large ? fact("large file", "Read from disk as it is viewed; lines are counted in the background", null) : [])),
          ...items("messages"),
        ];
      }
      if (name === "chord") return this.keyboard.chordText().flatMap((c) => fact(statusText(JSON.stringify({ element: name, keys: [c] })), "", null));
      // A key that opens the palette in the keymap in force (its commands,
      // or its files, which reach the commands with `>`); with none the
      // chip is left out rather than naming a key that does nothing.
      if (name === "palette") {
        const key = [...this.keyboard.keyLabel("palette.commands"), ...this.keyboard.keyLabel("palette.files")].slice(0, 1);
        return key.flatMap((shortcut) => fact(this.t("status.palette", { shortcut }), titled("Command Palette", "palette.commands"), cmd("palette.commands")));
      }
      if (name === "clock") {
        const d = new Date();
        return fact(statusText(JSON.stringify({ element: name, hour: d.getHours(), minute: d.getMinutes() })), "", null);
      }
      if (name === "remote") return this.win.hostName === "" ? [] : fact(this.win.hostName, "Workspace host", null);
      return items(name);
    };
    const bar = this.editorConfig.editor.status_bar;
    /** const parts: (String[]) => StatusPart[] */
    const parts = (tokens) => tokens.flatMap((token) => element(token).map((fact) => ({ element: token.replace(/^\{/, "").replace(/\}$/, ""), fact })));
    const left = parts(bar.left), right = parts(bar.right);
    const sig = [bar.separator, ...[...left, { element: "", fact: statusFactOf("", "\u0003", null) }, ...right].map((x) => `${x.element}\u0001${x.fact.text}\u0001${x.fact.title}\u0001${x.fact.onClick ? 1 : 0}`)].join("\u0002");
    this.statusFacts = { left, right, separator: bar.separator };
    if (sig === this.statusSig) return;
    this.statusSig = sig;
    this.chrome.mark();
  }

  // The status bar: its left elements, then its right ones.
  /** method statusView(b: Builder) => Undefined */
  statusView(b) {
    const side = (id, facts) => {
      b.open("span", id, "");
      b.attr("id", id);
      facts.forEach(({ element, fact: x }, k) => {
        if (k > 0 && this.statusFacts.separator !== "") b.leaf("span", `sep${k}`, "status-sep", this.statusFacts.separator);
        b.leaf("span", String(k), x.onClick ? "click" : "", x.text);
        // Which element it shows, for a skin's stylesheet (and the tests).
        b.attr("data-element", element);
        if (x.title !== "") b.attr("title", x.title);
        for (const run of listOf(x.onClick)) b.on("click", (_e) => { run(); });
      });
      b.close();
    };
    side("status-left", this.statusFacts.left);
    side("status-right", this.statusFacts.right);
  }
}

export { THEME };
