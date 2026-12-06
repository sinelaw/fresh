// The page's entry: loads the WebAssembly module (every buffer keeps its
// decorations' positions in it, so nothing starts without it), asks the
// server which workspace this page views, makes the application's parts
// (each holding a getter for the application, which is made last, from
// them) and starts it with the built-in plugins.

import { filePath } from "./buffer.js";
import { Pane } from "./view.js";
import { Composites, CompositeIn } from "./composite.js";
import { rpc, attempt, session, failure, leave, orderedBy } from "./rpc.js";
import { App, scrollToFraction, lspPosition, lspOffset } from "./app.js";
import { Keyboard, loadUserKeys, keyNamed, typedBy } from "./keyboard.js";
import { CopyPaste } from "./clipboard.js";
import { LayoutMemory } from "./layout_memory.js";
import { TerminalTabs } from "./terminal_tabs.js";
import { DocFormat } from "./doc_format.js";
import { FileOpening } from "./file_opening.js";
import { everyPaneOf, panesOf, leavesOf, distributeEvenly } from "./splits.js";
import { settingsOf, loadLocal } from "./settings.js";
import { Editing, selectWord, selectLine, setBlock, toggleFoldAt, bracketPair } from "./editing.js";
import { Terminals } from "./terminal.js";
import { UIKit } from "./ui.js";
import { Chrome, pageView } from "./chrome.js";
import { domBackend, listenWindow } from "../tree/dom.js";
import { MenuLayer } from "./menu.js";
import { Host } from "./host.js";
import { Palette } from "./palette.js";
import { Skins } from "./skins.js";
import { Workspaces } from "./workspaces.js";
import { Session } from "./session.js";
import { MenuBar } from "./menubar.js";
import { Macros } from "./macros.js";
import { EditorPlugins, entriesOf } from "./editor_plugins.js";
import { UnsavedMarks } from "./unsaved.js";
import { ViewStates } from "./view_state.js";
import { Sections } from "./sections.js";
import { Floats } from "./floating.js";
import { WidgetRuntime } from "./widget_runtime.js";
import { PLUGINS } from "../plugins/index.js";
import { loadWasm, fuzzyScores } from "./wasm.js";
import { useClusters } from "./clusters.js";
import { useTextOps, occurrenceWordAt } from "./text_ops.js";

import { $ } from "./dom.js";
import { found, listOf, some, none } from "./maybe.js";

// The editor's menu context keys of its file explorer, each the explorer's
// menu check here (the command whose rows it checks).
/** const EXPLORER_CONTEXT: Map<String, String> */
const EXPLORER_CONTEXT = new Map([
  ["file_explorer", "explorer.toggle"],
  ["file_explorer_show_hidden", "explorer.toggleHidden"],
  ["file_explorer_show_gitignored", "explorer.toggleIgnored"],
]);

// The page cannot start: it says why, in place of the editor.
function cannotStart(why) {
  const p = document.createElement("p");
  p.className = "cannot-start";
  p.textContent = `Fresh cannot start: ${why}`;
  $("#app").replaceChildren(p);
}

// What a page embedding the client (Fresh Desktop) calls, as
// `window.fresh` (`Embedder`).
/** const embedder: Embedder */
const embedder = {
  opened: [],
  open(path) { embedder.opened.push(path); },
  modified: () => 0,
};
window.fresh = embedder;

async function main() {
  // The page going (reloaded, closed) from the start: what the browser then
  // cuts off is not a failure.
  window.addEventListener("pagehide", () => { leave(); });
  // The module, or why it did not load (a list of at most one).
  /** const loaded: Wasm[] */
  const loaded = await loadWasm()
    .then((w) => [w])
    .catch((e) => {
      cannotStart(`its WebAssembly module did not load (${failure(e)}).`);
      return [];
    });
  if (loaded.length === 0) return;
  const wasm = loaded[0];
  useClusters(wasm);
  useTextOps(wasm);
  // The workspace this page views: `?ws=<id>`, or the server's first.
  const params = new URLSearchParams(location.search);
  // A query parameter of the page (none: not given).
  /** const queryParam: (String) => String | Null */
  const queryParam = (name) => params.get(name);
  const asked = params.get("ws");
  const greeted = await attempt("hello", { workspace: asked === null ? null : Number(asked) });
  if (greeted.kind === "refused") { cannotStart(`the server refused it: ${greeted.detail}.`); return; }
  const hello = greeted.value;
  orderedBy(hello.ordered);
  session.client = hello.client;
  const ws = hello.workspace;
  // None to view (the one asked for was closed, or none is open): the page
  // goes to the first the server has, else to the user's home folder,
  // opened as the editor opens the folder it starts in.
  if (ws === null) {
    for (const w of hello.workspaces.slice(0, 1)) { location.assign(`${location.pathname}?ws=${w.id}`); return; }
    const { home_dir } = await rpc("plugins.list", { file_launch: false });
    const { workspace } = await rpc("workspace.open", { root: home_dir, trusted: false });
    location.assign(`${location.pathname}?ws=${workspace.id}`);
    return;
  }
  if (params.get("ws") !== String(ws.id)) {
    params.set("ws", String(ws.id));
    history.replaceState(null, "", `?${params}`);
  }
  // The editor's settings and keymap (its configuration's, for the
  // workspace viewed), and its whole configuration, which its plugins read
  // (`getConfig`). Without any of them the page does not start (it says
  // why): it would be another editor than the user's.
  // (All asked at once, then each awaited: they are of different types.)
  const editorAsks = {
    settings: rpc("settings.get", {}),
    keymap: rpc("keymap.get", {}),
    config: rpc("config.get", {}),
    indentation: rpc("config.indentation", {}),
    newLine: rpc("config.new_line", {}),
    // The editor's own words for its language servers and its status
    // bar, in its locale.
    lspStrings: rpc("i18n.strings", { prefix: "lsp." }),
    statusStrings: rpc("i18n.strings", { prefix: "status." }),
    linesStrings: rpc("i18n.strings", { prefix: "lines." }),
  };
  const editorSettings = await editorAsks.settings;
  const editorKeymap = await editorAsks.keymap;
  const editorConfig = await editorAsks.config;
  const plainIndentation = await editorAsks.indentation;
  const plainNewLine = await editorAsks.newLine;
  const lspStrings = await editorAsks.lspStrings;
  const statusStrings = await editorAsks.statusStrings;
  const linesStrings = await editorAsks.linesStrings;
  /** const editorStrings: Dict<String> */
  const editorStrings = Object.fromEntries([...Object.entries(lspStrings.strings), ...Object.entries(statusStrings.strings), ...Object.entries(linesStrings.strings)]);
  // The page (chrome.js), drawn from the parts once they are made.
  const chrome = new Chrome();
  // What each part asks of the editor: the few functions it needs, not the
  // whole application. Terminals: let the editor take its own keys from a
  // focused terminal (true: it took one), and hear that a terminal's label
  // changed or that another client opened one.
  const terminalsEditor /*: TerminalsEditor */ = {
    key: (e) => keyboard.terminalKey(e),
    changed: (id) => { terminalTabs.changed(id); },
    appeared: (id) => { terminalTabs.appeared(id); },
    // The user did something in the workspace (the plugins hear it).
    typed: () => { editorPlugins.interacted(); },
  };
  // Skins: report a failure, say something, measure the editor's cell
  // again (a skin's fonts are in), put an editor theme on, pick from a
  // list, and count the open files and their problems.
  const skinsEditor /*: SkinsEditor */ = {
    report: (text) => { app.report(text); },
    say: (text) => { app.setStatus(text); },
    remeasure: () => { app.remeasure(); },
    useTheme: (key) => app.useTheme(key),
    shown: () => { chrome.mark(); },
    pick: (o) => { app.prompt.open(o); },
    counts: () => app.counts(),
  };
  // Macros: say something, a command's key and title, refresh the status
  // bar, run a command, put text in the active view, pick from a list, and
  // show a text.
  const macrosEditor /*: MacrosEditor */ = {
    say: (text) => { app.setStatus(text); },
    keyLabel: (id) => keyboard.keyLabel(id),
    updateStatus: () => { app.updateStatus(); },
    run: (id, arg) => app.run(id, arg),
    insert: (text, typed) => { clipboard.insertText(text, typed); },
    pick: (o) => { app.prompt.open(o); },
    titleOf: (id) => found(app.commands.get(id)).map((c) => c.title).at(0) ?? id,
    showText: (name, text) => { app.showText(name, text); },
  };
  // The editor's menu context key `name` (app.js `menuContext`). The left
  // dock's (`dock`: a dock panel is mounted) is the page's, on while a
  // panel is docked there; the explorer's are its menu checks (its
  // plugin's, plugins/explorer.js).
  /** const menuContext: (String) => Boolean[] */
  const menuContext = (name) => {
    if (name === "dock") return [app.ui.docked("left") || floats.docked()];
    for (const command of found(EXPLORER_CONTEXT.get(name))) return [app.menubar.reads(command)];
    return app.menuContext(name);
  };
  // The menu bar: a command's title (none: no such command), its key,
  // running it, whether a check is on, and the editor's menu context.
  const menuEditor /*: MenuEditor */ = {
    title: (id) => found(app.commands.get(id)).map((c) => c.title).at(0) ?? null,
    keyLabel: (id) => keyboard.keyLabel(id),
    run: (id) => { app.run(id, undefined); },
    isOn: (kind, name) => app.isOn(kind, name),
    menuContext: (name) => menuContext(name),
  };
  // The palette: where the active view is (to put it back after a
  // preview), go to a line, and the commands, buffers and files it lists.
  // Open `path` in a tab at `line` (null: where its view is) and `column`.
  /** const openInTab: (String, Number | Null, Number) => Undefined */
  const openInTab = (path, line, column) => {
    /** const at: OpenOptions */
    const at = { line, column, place: "tab", preview: null, focus: true };
    files.open(path, at);
  };
  const paletteEditor /*: PaletteEditor */ = {
    here: () => app.here(),
    goto: (line) => { app.gotoLine(line, 0, false); },
    commands: () => [...app.commands].filter(([, c]) => !c.hidden()).map(([id, c]) => ({ title: c.title, keys: keyboard.keyFor(id), source: c.source, run: () => { app.run(id, undefined); } })),
    buffers: () => [...app.buffers.values()].map((b) => ({ name: b.name, path: filePath(b.origin), modified: b.modified, stored: b.doc !== null, show: () => { app.showInTab(b); } })),
    root: () => app.root,
    recent: () => memory.recent(),
    open: (path) => { openInTab(path, null, 1); },
    openAt: (path, line, column) => { openInTab(path, line, column); },
    focus: () => { app.focusPane(app.activePane); },
    activeFile: () => app.activePane.shown.slice(0, 1).flatMap((v) => filePath(v.buf.origin)),
    showHidden: () => app.editorConfig.file_browser.show_hidden,
    report: (text) => { app.report(text); },
    fuzzy: (query, targets) => fuzzyScores(wasm, query, targets),
  };
  // The panel kit: give the keyboard back, and redraw the panes when the
  // dock takes or gives room.
  const uiEditor = {
    focus: () => { app.focusPane(app.activePane); },
    redraw: () => { app.renderAll(); },
  };
  // A pane: focus, settings and cell size, the editing a click or drag
  // does, the tab, menu, hover and scroll events it passes on, and a
  // terminal's screen for a terminal's tab.
  const paneEditor = {
    isActive: (pane) => app.activePane === pane,
    focus: (pane) => { app.focusPane(pane); },
    drive: (pane) => { app.scrollDriver = [pane]; },
    settings: () => app.settings,
    metrics: () => app.metrics,
    shown: (pane, v) => { app.onViewShown(pane, v); },
    dropIfUnshown: (buf) => { app.dropIfUnshown(buf); },
    updateStatus: () => { app.updateStatus(); },
    syncScroll: (pane, v) => { app.syncScroll(pane, v); },
    scrollTo: (pane, f) => { scrollToFraction(pane, f); },
    hover: (pane, pos, x, y) => { app.onHover(pane, pos, x, y); },
    editorMenu: (pane, at) => { app.editorMenu(pane, at); },
    tabMenu: (pane, v, at) => { app.tabMenu(pane, v, at); },
    tabPress: (e, pane, v) => { app.tabPress(e, pane, v); },
    tabsChanged: () => { chrome.mark(); },
    closeTab: (pane, v) => { app.closeTab(pane, v); },
    showGroup: (g) => { app.showGroup(g); },
    closeGroup: (g) => { app.closeGroup(g); },
    run: (id) => { app.run(id, undefined); },
    place: (pane, pos, extend) => { app.editing.place(pane, pos, extend); },
    selectWord: (pane) => { selectWord(pane); },
    selectLine: (pane) => { selectLine(pane); },
    setBlock: (pane, anchor, head) => { setBlock(pane, anchor, head); },
    toggleFold: (pane, line) => { toggleFoldAt(pane, line); },
    viewMade: (v) => { viewStates.restore(v); },
    mountTerminal: (id, box) => { app.terminals.mount(id, box); },
    widgetPanel: (buf) => runtime.ofBuffer(buf.id),
    compositeOf: (buf) => composites.ofBuffer(buf.id),
    compositeSyntax: (c, pane, line) => editorPlugins.compositeSyntax(c, pane, line),
    mouseClick: (pane, buf, pos, at) => { editorPlugins.mouseClick(pane, buf, pos, at); },
    viewport: (pane, v) => { app.editorPlugins.viewport(pane, v); viewStates.note(v); },
    offerLines: (pane, v, drawn) => { app.editorPlugins.offerLines(pane, v, drawn); },
    pendingLines: (buf, lines) => app.editorPlugins.pendingLines(buf, lines),
    wordAt: (buf, pos) => occurrenceWordAt(buf, pos),
    lspOffers: (buf, method) => app.lspOffers(buf, method),
    bracketPair: (buf, pos) => bracketPair(app.syntaxOf(buf), buf, pos),
    syntaxOf: (buf) => app.syntaxOf(buf),
    indentationOf: (buf) => app.indentationOf(buf),
    wantColours: (buf, from, to) => { for (const hl of app.hl) hl.want(buf, from, to); },
  };
  // Editing: say something, apply an edit (as typed, or not), hear that a
  // cursor moved, the auto-close setting, and language server positions.
  const editingEditor = {
    say: (text) => { app.setStatus(text); },
    t: (key, args) => app.t(key, args),
    edit: (b, ops) => { app.applyEdit(b, ops); editorPlugins.interacted(); },
    moved: (v, old) => { app.cursorMoved(v, old); },
    autoClose: () => app.settings.flags.auto_close === true,
    lspAvailable: (b) => app.lspAvailable(b),
    syntaxOf: (b) => app.syntaxOf(b),
    indentationOf: (b) => app.indentationOf(b),
    newLineOf: (b) => app.newLineOf(b),
    lspPosition: (b, pos) => lspPosition(b, pos),
    lspOffset: (b, line, character) => lspOffset(b, line, character),
  };
  // The parts the editor's plugins draw in: the palette (a plugin's
  // prompt); the application's events; the unsaved changes' marks.
  // A plugin's toolbar for its prompt: an element the widget runtime
  // draws its panel into.
  const promptToolbar = document.createElement("div");
  promptToolbar.className = "toolbar";
  promptToolbar.id = "prompt-toolbar";
  const prompt = new Palette(paletteEditor, chrome, promptToolbar);
  // The plugins' composite buffers, which the server lays out
  // (composite.js).
  const composites = new Composites();
  // The plugins' own panels, drawn here (widget_runtime.js): each one's
  // events to its plugin; its rows laid out as the editor lays out a
  // plugin's entries; its mode's keys; a key it and its place leave to
  // the editor.
  const runtime = new WidgetRuntime({
    hear: (plugin, args) => {
      /** const e: HookEvent */
      const e = { hook: "widget_event", args };
      editorPlugins.fireFor(plugin, e);
    },
    entries: (vs) => entriesOf(pluginsEditor, vs),
    modeKeys: (mode) => app.modes.get(mode) ?? [],
    keyName: (e) => keyNamed(e.key, e.code, e.shiftKey, e.ctrlKey || e.metaKey, e.altKey),
    typed: (e) => typedBy(e.key, e.ctrlKey || e.metaKey, e.altKey),
    editorKey: (k) => { keyboard.editorKey(k); },
    metrics: () => app.metrics,
  });
  // The sidebar's sections the editor's plugins mount (sections.js): drawn
  // after the sidebar's own panels, each a panel of the widget runtime.
  const sections = new Sections({
    chrome,
    runtime,
    surface: (id) => {
      const el = document.createElement("div");
      el.id = id;
      el.className = "section-surface";
      return el;
    },
    activeBufferId: () => editorPlugins.activeBufferId(),
    revealSidebar: () => { if (!app.ui.sidebarShown) app.ui.showSidebar(true); },
    focusEditor: () => { app.focusPane(app.activePane); },
  });
  // The plugins' floating panels (floating.js): over the page, or in the
  // left column.
  const floats = new Floats({
    chrome,
    runtime,
    sections,
    metrics: () => app.metrics,
    focusEditor: () => { app.focusPane(app.activePane); },
    setDockWidth: (cols) => { parts.setSize("left", [Math.round(cols * app.metrics.cw)]); },
    // (As the page last laid it out.)
    dockWidth: () => { const el = document.querySelector("#left-dock"); return el === null ? 0 : el.getBoundingClientRect().width; },
  });
  const host = new Host((text) => { app.report(text); });
  const unsavedEditor /*: UnsavedEditor */ = {
    has: (id) => app.buffers.has(id),
    renderBuffer: (id) => { app.renderBuffer(id); },
  };
  const unsaved = new UnsavedMarks(unsavedEditor);
  // Each file's cursors, scroll and folds, kept by the server as the
  // editor keeps them.
  const viewStates = new ViewStates((text) => { app.report(text); });
  // The editor's own plugins (editor_plugins.js): its buffers, splits,
  // groups and tabs, its status bar, commands and modes, processes and
  // watches, and those parts.
  const pluginsEditor /*: PluginsEditor */ = {
    workspaceId: () => listOf(app.workspace).map((w) => w.id),
    authorityLabel: () => listOf(app.workspace).map((w) => w.authority_label).join(""),
    workspaces: () => app.workspaces.list,
    // A workspace the plugins opened, listed before the server's news of
    // it comes.
    workspaceOpened: (w) => { app.workspaces.added(w); },
    // A terminal in this page's workspace, in a tab of the active split.
    runInTerminal: (name, command, resume) => terminalTabs.run(name, command, resume),
    root: () => app.root,
    editorConfig: () => app.editorConfig,
    // The configuration with this session's over it, as the server
    // answered a change of the session (`config.set`, `config.declare`).
    useConfig: (config) => { app.editorConfig = config; app.updateStatus(); },
    // The page opened naming a file (`?open=`): the editor's file launch.
    fileLaunch: () => queryParam("open") !== null,
    keyLabelIn: (command, mode) => keyboard.editorKeymap.labels[command]?.[mode] ?? null,
    pluginAction: (name, id) => { keyboard.pluginAction(name, id); },
    pluginActions: () => keyboard.pluginActions,
    indentationOf: (b) => app.indentationOf(b),
    published: () => app.published,
    metrics: () => app.metrics,
    areaBox: () => app.areaBox,
    wasm,
    host,
    prompt,
    runtime,
    composites,
    sections,
    floats,
    // A plugin's row in a menu bar menu the bar has, where `next` places
    // it (none: at the end).
    addMenuRow: (menu, row, next) => {
      if (!app.menubar.menus.some((m) => m.label === menu)) return false;
      app.menubar.insert(menu, row, next);
      return true;
    },
    menuContext: (name) => menuContext(name),
    unsavedRanges: (id) => unsaved.rangesOf(id),
    buffer: (id) => app.buffers.get(id),
    buffers: () => Array.from(app.buffers.values()),
    activePane: () => app.activePane,
    panes: () => app.panes(),
    paneById: (id) => app.paneById(id),
    view: () => app.view(),
    viewsOf: (b) => app.viewsOf(b),
    tabHost: (p) => app.tabHost(p),
    modeOf: (p, b) => app.modeOf(p, b),
    groupById: (id) => app.groupById(id),
    renderBuffer: (id) => { app.renderBuffer(id); },
    renderAll: () => { app.renderAll(); },
    updateStatus: () => { app.updateStatus(); },
    setStatus: (text) => { app.setStatus(text); },
    explorerSlotsChanged: () => { app.host.emit("explorer.slots"); },
    report: (text) => { app.report(text); },
    statusItem: (id) => app.statusItem(id),
    focusPane: (p) => { app.focusPane(p); },
    moveTo: (v, pos, o) => app.moveTo(v, pos, o),
    applyEdit: (b, ops) => { app.applyEdit(b, ops); },
    saveBuffer: (b, ask) => app.saveBuffer(b, ask),
    syntaxOf: (b) => app.syntaxOf(b),
    wantColours: (b, from, to) => { for (const hl of app.hl) hl.want(b, from, to); },
    setSyntaxRegions: (b, regions) => app.setSyntaxRegions(b, regions),
    loadFile: (path) => app.loadFile(path),
    openFile: (path, at) => files.open(path, at),
    openFileIn: (pane, path, at) => files.openIn(pane, path, at),
    createVirtual: (o) => app.createVirtual(o),
    showBufferIn: (pane, b, place, o) => app.showBufferIn(pane, b, place, o),
    splitAt: (target, dir, ratio, before, shown) => app.splitAt(target, dir, ratio, before, shown),
    linkScroll: (a, b, anchors) => app.linkScroll(a, b, anchors),
    createGroup: (title, mode, layout, given, inTabOf) => app.createGroup(title, mode, layout, given, inTabOf),
    showGroup: (g) => { app.showGroup(g); },
    closeGroup: (g) => app.closeGroup(g),
    setPanelShown: (g, p, shown) => app.setPanelShown(g, p, shown),
    languageOfName: (b, name) => { app.languageOfName(b, name); },
    closeTab: (p, v) => app.closeTab(p, v),
    closePane: (p) => app.closePane(p),
    dropIfUnshown: (b) => { app.dropIfUnshown(b); },
    run: (id, arg) => app.run(id, arg),
    addCommand: (id, c) => { app.commands.set(id, c); },
    removeCommand: (id) => { app.commands.delete(id); },
    bufferOfDoc: (doc) => found(app.docs.get(doc)),
    distributeSplitsEvenly: () => { distributeEvenly(app.layoutTree); app.relayout(); },
    setModeKeys: (mode, keys) => { app.modes.set(mode, keys); },
    setReadOnly: (mode, on) => { if (on) app.readOnlyModes.add(mode); else app.readOnlyModes.delete(mode); },
    startProcess: (program, args, opts, stdoutTo) => app.startProcess(program, args, opts, stdoutTo),
    startHostProcess: (program, args, cwd) => app.startHostProcess(program, args, cwd),
    watch: (path, f) => app.watch(path, f),
  };
  const editorPlugins = new EditorPlugins(pluginsEditor);
  // The keyboard: running a command, saying something, the active view's
  // mode's binding for a key, the widget panels in the buffer shown, the
  // hidden input, and that the keys changed (what the page says of them).
  const keyboardEditor /*: KeyboardEditor */ = {
    run: (id) => app.run(id, undefined),
    setStatus: (text) => { app.setStatus(text); },
    modeBinding: (k) => app.modeBinding(k),
    // The plugin's panel holding the keyboard, else the one shown in the
    // active split (the editor's keys are its).
    keyboardOwner: () => [...runtime.keyboardOwner(), ...app.activePane.shown.flatMap((v) => runtime.ofBuffer(v.buf.id))].slice(0, 1),
    compositeShown: () => app.activePane.shown.flatMap((v) => composites.ofBuffer(v.buf.id).map((c) => new CompositeIn(c, app.activePane.id))),
    compositeAction: (b) => editorPlugins.compositeAction(b),
    copied: (text) => { editorPlugins.copied(text); },
    input: () => app.input,
    keysChanged: () => { app.showKeys(); app.menubar.render(); },
  };
  const keyboard = new Keyboard(keyboardEditor, editorKeymap, loadUserKeys());
  // Copy, cut and paste: the active split's view, editing it, the macro
  // being recorded, and saying something.
  const clipboardEditor /*: CopyPasteEditor */ = {
    view: () => app.activePane.shown.slice(0, 1),
    replace: (f) => { app.editing.replace(app.activePane, f); },
    type: (text) => { app.editing.type(app.activePane, text); },
    deleteLine: () => { app.editing.deleteLine(app.activePane); },
    recordText: (text, typed) => { app.macros.text(text, typed); },
    setStatus: (text) => { app.setStatus(text); },
  };
  const clipboard = new CopyPaste(clipboardEditor);
  // What is open, remembered and put back: the layout and its active
  // split, a split's tab host, a new split, laying out and drawing, the
  // sidebar, a remembered tab's buffer, closing and focusing a split.
  const memoryEditor /*: LayoutMemoryEditor */ = {
    layout: () => app.layoutTree,
    activePane: () => app.activePane,
    setLayout: (tree, active) => { app.layoutTree = tree; app.activePane = active; },
    tabHost: (p) => app.tabHost(p),
    newPane: () => { const pane = new Pane(app.paneEditor); pane.listen(); return pane; },
    relayout: () => { app.relayout(); },
    sidebarShown: () => app.ui.sidebarShown,
    showSidebar: (on) => { app.ui.showSidebar(on); },
    loadFile: (path) => app.loadFile(path),
    loadUntitled: (n) => app.loadUntitled(n),
    terminalBuffer: (id) => (app.terminals.has(id) ? [terminalTabs.buffer(id)] : []),
    closePane: (p) => app.closePane(p),
    activate: (p) => { app.activate(p); },
    renderAll: () => { app.renderAll(); },
  };
  const terminals = new Terminals(terminalsEditor);
  // A part of the page taking the focus keeps it from a terminal still to
  // take it.
  document.addEventListener("focusin", (e) => { terminals.focused(e.target); });
  // The terminals' tabs: the buffers, the splits, the active split, giving
  // one the keyboard, remembering the layout, closing a split, a new split
  // under the active one, and saying something.
  const terminalTabsEditor /*: TerminalTabsEditor */ = {
    buffers: () => Array.from(app.buffers.values()),
    addBuffer: (b) => { app.buffers.set(b.id, b); },
    everyPane: () => everyPaneOf(app.layoutTree),
    panes: () => panesOf(app.layoutTree),
    leaves: () => leavesOf(app.layoutTree),
    activePane: () => app.activePane,
    focusPane: (p) => { app.focusPane(p); },
    remember: () => { memory.remember(); },
    closePane: (p) => app.closePane(p),
    splitUnder: () => app.split("v", 0.65, []),
    setStatus: (text) => { app.setStatus(text); },
  };
  const terminalTabs = new TerminalTabs(terminalTabsEditor, terminals, wasm);
  // A document's format: the active view's buffer when it is a document's,
  // and saying something.
  const docFormatEditor /*: DocFormatEditor */ = {
    activeFile: () => app.activePane.shown.filter((v) => v.buf.doc !== null).map((v) => v.buf),
    setStatus: (text) => { app.setStatus(text); },
  };
  const docFormat = new DocFormat(docFormatEditor, prompt);
  // Showing a file: its buffer, the active split, Go Back's history,
  // showing a buffer in a split, going to a line, the files opened lately,
  // remembering the layout, the status bar, and saying something.
  const filesEditor /*: FileOpeningEditor */ = {
    loadFile: (path) => app.loadFile(path),
    fileTarget: () => app.fileTarget(),
    pushHistory: (v) => { app.pushHistory(v, v.primary.pos); },
    showBufferIn: (pane, b, place, o) => app.showBufferIn(pane, b, place, o),
    gotoLineIn: (v, line, col) => app.gotoLineIn(v, line, col, false),
    noteRecent: (path) => { memory.noteRecent(path); },
    remember: () => { memory.remember(); },
    updateStatus: () => { app.updateStatus(); },
    setStatus: (text) => { app.setStatus(text); },
  };
  const files = new FileOpening(filesEditor);
  const remembered = new Session();
  // The input the keyboard types into, which the page places.
  // The menus open on the page (one at a time): closing one gives the
  // keyboard back to the editor.
  const layer = new MenuLayer(chrome, () => { app.focusPane(app.activePane); }, listenWindow);
  const input = document.createElement("textarea");
  input.id = "input";
  input.setAttribute("spellcheck", "false");
  input.setAttribute("autocomplete", "off");
  input.setAttribute("autocapitalize", "off");
  const memory = new LayoutMemory(memoryEditor, remembered);
  // The workspaces: the page's title, the viewed one's terminals' states,
  // and that it was closed (the page goes to another).
  /** const workspacesEditor: WorkspacesEditor */
  const workspacesEditor = {
    retitle: () => { chrome.mark(); },
    terminals: (states) => { app.terminals.states(states); },
    closed: () => { app.workspace = none(); editorPlugins.viewedClosed(); },
  };
  const app = new App({
    settings: settingsOf(editorSettings.settings, loadLocal()),
    editorSettings: editorSettings.settings,
    settingPaths: editorSettings.paths,
    keymaps: editorSettings.keymaps,
    editorConfig: editorConfig.config,
    plainIndentation,
    plainNewLine,
    editorStrings,
    keyboard,
    clipboard,
    memory,
    terminalTabs,
    docFormat,
    files,
    session: remembered,
    workspace: ws,
    params: { get: queryParam },
    workspaces: new Workspaces(workspacesEditor, hello.workspaces, hello.folders, ws === null ? null : ws.id),
    dockFocus: () => floats.toggleDockFocus(),
    skins: new Skins(skinsEditor, ws === null ? null : ws.id),
    editing: new Editing(editingEditor),
    ui: new UIKit(uiEditor, chrome, layer),
    prompt,
    terminals,
    host,
    macros: new Macros(macrosEditor),
    menubar: new MenuBar(menuEditor, layer, chrome),
    input,
    chrome,
    paneEditor,
    wasm,
    editorPlugins,
    unsaved,
    viewStates,
    runtime,
    composites,
  });
  // What the page is drawn from: each part's own view or state, and the
  // sizes the user gave the parts beside the editor (remembered for the
  // workspace).
  /** const parts: PageParts */
  const parts = {
    menubar: (b) => { app.menubar.view(b); },
    title: () => ({ text: app.workspaces.title(), title: app.keysSaid.workspace, open: () => { void app.runPluginAction("orchestrator_dock_toggle"); } }),
    hint: () => app.keysSaid.hint,
    skin: () => ({ label: app.skins.label(), title: app.keysSaid.skin, pick: () => { app.skins.pick(); } }),
    docked: (place) => app.ui.docked(place) || (place === "left" && floats.docked()),
    dock: (b, place) => {
      app.ui.dock(b, place);
      if (place === "left") floats.dockView(b);
    },
    sidebarShown: () => app.ui.sidebarShown,
    sections: (b) => { sections.view(b); },
    sectionsShown: () => sections.shown().length > 0,
    editorArea: (b) => { app.areaView(b); },
    status: (b) => { app.statusView(b); },
    overlays: (b) => {
      floats.view(b);
      prompt.view(b);
      app.popupView(b);
      app.ui.dialogs(b);
      layer.view(b);
    },
    input,
    sizes: () => remembered.sizes,
    setSize: (name, px) => {
      const kept = Object.entries(remembered.sizes).filter(([k]) => k !== name);
      for (const x of px) kept.push([name, x]);
      remembered.setSizes(Object.fromEntries(kept));
      chrome.mark();
    },
  };
  chrome.attach(domBackend("app"), (b) => { pageView(b, parts); });
  chrome.flush();
  // What the explorer changes on disk is the editor plugins' hook.
  app.host.onPath("explorer.changed", (p) => { editorPlugins.explorerChanged(p); });
  await app.start(PLUGINS);
  // For a page that embeds the client (Fresh Desktop): open a file in a tab
  // (those asked for while it started open now), and how many buffers hold
  // unsaved edits.
  const early = embedder.opened;
  embedder.open = (path) => { openInTab(path, null, 1); };
  embedder.modified = () => [...app.buffers.values()].filter((b) => b.modified).length;
  for (const path of early) openInTab(path, null, 1);
}

// What stops it starting is said on the page, not only in the console.
main().catch((e) => { cannotStart(`${failure(e)}.`); });
