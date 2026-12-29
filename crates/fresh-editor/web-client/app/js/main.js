// The page's entry: loads the WebAssembly module (every buffer keeps its
// decorations' positions in it, so nothing starts without it), chooses the
// workspace this page shows first (its window), makes the application's
// parts (each holding a getter for the application, which is made last,
// from them) and starts it with the built-in plugins. A window's own parts
// are made for each window, the first time it is shown (`makeWindow`).

import { filePath } from "./buffer.js";
import { Pane } from "./view.js";
import { Composites, CompositeIn } from "./composite.js";
import { rpc, rpcIn, attempt, session, failure, leave, orderedBy } from "./rpc.js";
import { App, scrollToFraction, lspPosition, lspOffset } from "./app.js";
import { Keyboard, keyNamed, typedBy } from "./keyboard.js";
import { CopyPaste } from "./clipboard.js";
import { LayoutMemory } from "./layout_memory.js";
import { TerminalTabs } from "./terminal_tabs.js";
import { DocFormat } from "./doc_format.js";
import { FileOpening } from "./file_opening.js";
import { leavesOf, distributeEvenly } from "./splits.js";
import { settingsOf, loadLocal } from "./settings.js";
import { Editing, selectWord, selectLine, setBlock, toggleFoldAt, bracketPair } from "./editing.js";
import { Terminals } from "./terminal.js";
import { UIKit } from "./ui.js";
import { Chrome, pageView } from "./chrome.js";
import { narrowWindow, onNarrowChange } from "./narrow.js";
import { domBackend, listenWindow } from "../tree/dom.js";
import { MenuLayer } from "./menu.js";
import { Host } from "./host.js";
import { Palette } from "./palette.js";
import { Skins } from "./skins.js";
import { Workspaces } from "./workspaces.js";
import { Session } from "./session.js";
import { EditorWindow } from "./editor_window.js";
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
import { found, some } from "./maybe.js";
import { Gallery } from "./gallery.js";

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
  const params = new URLSearchParams(location.search);
  const greeted = await attempt("hello", {});
  if (greeted.kind === "refused") { cannotStart(`the server refused it: ${greeted.detail}.`); return; }
  const hello = greeted.value;
  orderedBy(hello.ordered);
  session.client = hello.client;
  // The page (chrome.js), drawn from the parts once they are made.
  const chrome = new Chrome();
  // The workspace gallery (gallery.js): every workspace's miniature, over
  // the editor; a pick switches as the Orchestrator's dock does
  // (`setActiveWindow`).
  const gallery = new Gallery({
    workspaces: () => app.workspaces.list,
    current: () => app.workspaces.current,
    preview: (id) => app.previewOf(id),
    surface: () => {
      const el = document.createElement("div");
      el.className = "gallery-surface";
      return el;
    },
    fill: (el, html) => { el.innerHTML = html; },
    pick: (id) => { editorPlugins.setFront(id); },
    focusEditor: () => { app.focusPane(app.win.activePane); },
    mark: () => { chrome.mark(); },
    once: () => { chrome.once(); },
  });
  // The workspaces (workspaces.js): the page's title, a workspace's
  // terminals' states for its window's tabs, and a workspace closed: the
  // one shown is switched away from (to the first left, else the home
  // folder), another's window goes.
  /** const workspacesEditor: WorkspacesEditor */
  const workspacesEditor = {
    retitle: () => { chrome.mark(); },
    terminals: (id, states) => { for (const w of found(app.windows.get(id))) w.terminals.states(states); },
    removed: (id) => {
      // Its documents went with it: no view's state is written there now.
      viewStates.gone(id);
      if (id === app.win.id) editorPlugins.viewedClosed().catch((e) => { app.report(`switching workspaces: ${failure(e)}`); });
      else app.forgetWindow(id);
    },
  };
  const workspaces = new Workspaces(workspacesEditor, hello.workspaces, hello.folders);
  // The workspace this page shows first: `?ws=<id>` when the server has
  // it, else its first, else the user's home folder, opened as the editor
  // opens the folder it starts in.
  const first = await workspaces.choose(params.get("ws"));
  workspaces.show(first);
  /** const ws: WorkspaceHello */
  const ws = await rpcIn(first, "workspace.hello", {});
  // The address names the workspace shown, to come back to it.
  if (params.get("ws") !== ws.id) {
    params.set("ws", ws.id);
    history.replaceState(null, "", `?${params}`);
  }
  // The editor's settings and keymap (its configuration's, for the
  // workspace shown first's folder, as the editor's are its active
  // window's), and its whole configuration, which its plugins read
  // (`getConfig`). Without any of them the page does not start (it says
  // why): it would be another editor than the user's.
  // (All asked at once, then each awaited: they are of different types.)
  const editorAsks = {
    settings: rpcIn(first, "settings.get", {}),
    keymap: rpcIn(first, "keymap.get", {}),
    config: rpcIn(first, "config.get", {}),
    indentation: rpcIn(first, "config.indentation", {}),
    newLine: rpcIn(first, "config.new_line", {}),
    // The editor's own words for its language servers and its status
    // bar, in its locale.
    lspStrings: rpc("i18n.strings", { prefix: "lsp." }),
    statusStrings: rpc("i18n.strings", { prefix: "status." }),
    linesStrings: rpc("i18n.strings", { prefix: "lines." }),
    // A dual list's column headings, as the editor's.
    dualStrings: rpc("i18n.strings", { prefix: "settings.dual_list_" }),
  };
  const editorSettings = await editorAsks.settings;
  const editorKeymap = await editorAsks.keymap;
  const editorConfig = await editorAsks.config;
  const plainIndentation = await editorAsks.indentation;
  const plainNewLine = await editorAsks.newLine;
  const lspStrings = await editorAsks.lspStrings;
  const statusStrings = await editorAsks.statusStrings;
  // The editor's UI direction is the page's: an RTL locale mirrors it.
  document.documentElement.dir = statusStrings.rtl ? "rtl" : "ltr";
  const linesStrings = await editorAsks.linesStrings;
  const dualStrings = await editorAsks.dualStrings;
  /** const editorStrings: Dict<String> */
  const editorStrings = Object.fromEntries([...Object.entries(lspStrings.strings), ...Object.entries(statusStrings.strings), ...Object.entries(linesStrings.strings), ...Object.entries(dualStrings.strings)]);
  // What each part asks of the editor: the few functions it needs, not the
  // whole application. Skins: the workspace shown, report a failure, say
  // something, measure the editor's cell again (a skin's fonts are in),
  // put an editor theme on, the skin the configuration names and keep one
  // there, the configuration's theme, pick from a list, and count the open
  // files and their problems.
  const skinsEditor /*: SkinsEditor */ = {
    workspace: () => app.win.id,
    report: (text) => { app.report(text); },
    say: (text) => { app.setStatus(text); },
    remeasure: () => { app.remeasure(); },
    useTheme: (key) => app.useTheme(key),
    savedSkin: () => app.settings.skin,
    saveSkin: (id) => {
      const skin /*: String | Null */ = id;
      if (app.settings.skin !== skin) { app.settings.skin = skin; app.saveSettings(); }
    },
    configTheme: () => app.settings.theme,
    shown: () => { chrome.mark(); },
    // (A skin's description under its name.)
    pick: (o) => { app.prompt.openStacked(o); },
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
  // Open `path` in a tab of window `win` at `line` (null: where its view
  // is) and `column`.
  /** const openInTab: (WindowId, String, Number | Null, Number) => Undefined */
  const openInTab = (win, path, line, column) => {
    /** const at: OpenOptions */
    const at = { line, column, place: "tab", preview: null, focus: true, followed: false };
    app.windowById(win).files.open(path, at).then((_v) => undefined).catch((e) => { app.report(failure(e)); });
  };
  const paletteEditor /*: PaletteEditor */ = {
    here: () => app.here(),
    goto: (line) => { app.gotoLine(line, 0, false); },
    commands: () => [...app.commands].filter(([, c]) => !c.hidden()).map(([id, c]) => ({ title: c.title, keys: keyboard.keyLabel(id), source: c.source, run: () => { app.run(id, undefined); } })),
    buffers: () => [...app.win.buffers.values()].map((b) => ({ name: b.name, path: filePath(b.origin), modified: b.modified, stored: b.doc !== null, show: () => { app.showInTab(b); } })),
    window: () => app.win.id,
    root: () => app.win.root,
    recent: () => app.win.memory.recent(),
    open: (win, path) => { openInTab(win, path, null, 1); },
    openAt: (win, path, line, column) => { openInTab(win, path, line, column); },
    focus: () => { app.focusPane(app.win.activePane); },
    activeFile: () => app.win.activePane.shown.slice(0, 1).flatMap((v) => filePath(v.buf.origin)),
    showHidden: () => app.editorConfig.file_browser.show_hidden,
    report: (text) => { app.report(text); },
    fuzzy: (query, targets) => fuzzyScores(wasm, query, targets),
  };
  // The panel kit: give the keyboard back, and redraw the panes when the
  // dock takes or gives room.
  const uiEditor = {
    focus: () => { app.focusPane(app.win.activePane); },
    redraw: () => { app.renderAll(); },
    // A panel shown in a dock beside the editor in a narrow window is in
    // the drawer: the drawer opens. (The sidebar's opens as the sidebar is
    // asked to show: app.showSidebar.)
    placeShown: (place) => { if (narrowWindow() && ["left", "right"].includes(place)) app.setDrawer(true); },
  };
  // A pane: focus, settings and cell size, the editing a click or drag
  // does, the tab, menu, hover and scroll events it passes on, and a
  // terminal's screen for a terminal's tab.
  const paneEditor = {
    isActive: (pane) => app.win.activePane === pane,
    focus: (pane) => { app.focusPane(pane); },
    drive: (pane) => { app.win.scrollDriver = [pane]; },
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
    mountTerminal: (id, box, active) => { app.win.terminals.mount(id, box, active); },
    unmountTerminal: (box) => { app.win.terminals.unmount(box); },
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
    drawn: (_pane) => { gallery.changed(); },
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
  // A caption's width in the panels' face (the skin's --ui-font, the
  // page's own), in its em: the runtime lays a form's captions in a column
  // as wide as the widest. Measured once for each face and text.
  /** const measured: Map<String, Number> */
  const measured = new Map();
  const pen = document.createElement("canvas").getContext("2d");
  /** const textWidth: (String) => Number */
  const textWidth = (text) => {
    const face = window.getComputedStyle(document.body).fontFamily;
    const k = `${face}\0${text}`;
    const had = measured.get(k);
    if (had !== undefined) return had;
    if (pen === null) throw new Error("the page has no canvas to measure text with");
    pen.font = `100px ${face}`;
    const em = pen.measureText(text).width / 100;
    measured.set(k, em);
    return em;
  };
  /** const noArgs: Dict<String> */
  const noArgs = {};
  const runtime = new WidgetRuntime({
    window: () => app.win.id,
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
    textWidth,
    picture: (handle) => editorPlugins.picture(handle),
    words: (key) => app.t(key, noArgs),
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
    windowId: () => app.win.id,
    sidebarShown: () => app.sidebarOnScreen(),
    revealSidebar: () => { if (!app.sidebarOnScreen()) app.showSidebar(true); },
    focusEditor: () => { app.focusPane(app.win.activePane); },
  });
  // The plugins' floating panels (floating.js): over the page, or in the
  // left column.
  const floats = new Floats({
    chrome,
    runtime,
    sections,
    focusEditor: () => { app.focusPane(app.win.activePane); },
    // (As the page last laid it out.)
    dockWidth: () => { const el = document.querySelector("#left-dock"); return el === null ? 0 : el.getBoundingClientRect().width; },
    // Remembered for the editor's next start, as the editor remembers it
    // when its session ends.
    dockOpened: (open) => {
      // Opened in a narrow window, it is in the drawer: the drawer opens.
      if (open && narrowWindow()) app.setDrawer(true);
      rpc("chrome.dock_open", { open }).catch((e) => { app.report(`the dock: ${failure(e)}`); });
    },
  });
  const host = new Host((text) => { app.report(text); });
  const unsavedEditor /*: UnsavedEditor */ = {
    // (Any window's: one not shown keeps its marks.)
    has: (id) => [...app.windows.values()].some((w) => w.buffers.has(id)),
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
    windowId: () => app.win.id,
    // Show another window in place of the one shown (the plugins'
    // `setActiveWindow`).
    showWindow: (id) => app.show(id),
    // Close a workspace, its window's views written first.
    closeWorkspace: (id) => app.closeWorkspace(id),
    // The window to show when the one shown was closed.
    chooseWindow: () => app.workspaces.choose(null),
    // The buffer active in the window shown, announced (after a switch).
    announceActive: () => { app.announceActive(); },
    authorityLabel: () => app.win.hello.authority_label,
    terminalsRunElsewhere: () => app.win.hello.terminals_run_elsewhere === true,
    trustLevel: (path) => app.trustAt(app.win, path).level,
    trustChosen: (path) => app.trustAt(app.win, path).chosen,
    askToRun: (id, program, path) => app.askToRun(id, program, path),
    workspaces: () => app.workspaces.list,
    // A workspace the plugins opened, listed before the server's news of
    // it comes.
    workspaceOpened: (w) => { app.workspaces.added(w); },
    // A terminal in the workspace shown, in a tab of the active split.
    runInTerminal: (name, command, resume) => app.win.terminalTabs.run(name, command, resume),
    root: () => app.win.root,
    editorConfig: () => app.editorConfig,
    // The theme the page is painted in (its key).
    themeKey: () => app.themeKey,
    highlightsOf: (b, start, end) => app.highlightsOf(b, start, end),
    terminalText: (term) => app.win.terminals.text(term),
    // The configuration with this session's over it, as the server
    // answered a change of the session (`config.set`, `config.declare`).
    useConfig: (config) => { app.editorConfig = config; app.updateStatus(); },
    // The page opened naming a file (`?open=`): the editor's file launch.
    fileLaunch: () => params.get("open") !== null,
    // A client was here before this page (`hello`): it attaches to the
    // session the server keeps rather than starting it.
    attachLaunch: () => hello.attached,
    keyLabelIn: (command, mode) => keyboard.editorKeymap.labels[command]?.[mode] ?? null,
    pluginAction: (name, id) => { keyboard.pluginAction(name, id); },
    pluginActions: () => keyboard.pluginActions,
    indentationOf: (b) => app.indentationOf(b),
    published: () => app.win.published,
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
    addMenuRow: (menu, submenu, row, next) => {
      if (!app.menubar.menus.some((m) => m.label === menu)) return false;
      app.menubar.insert(menu, submenu, row, next);
      return true;
    },
    menuContext: (name) => menuContext(name),
    unsavedRanges: (id) => unsaved.rangesOf(id),
    buffer: (id) => app.win.buffers.get(id),
    buffers: () => Array.from(app.win.buffers.values()),
    activePane: () => app.win.activePane,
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
    showNotice: (n) => { app.showNotice(n); },
    closeNotice: (key) => { app.closeNotice(key); },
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
    loadFile: (win, path) => app.loadFile(app.windowById(win), path, false),
    openFile: (path, at) => app.win.files.open(path, at),
    openFileIn: (pane, path, at) => app.win.files.openIn(pane, path, at),
    createVirtual: (win, o) => app.createVirtual(app.windowById(win), o),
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
    bufferOfDoc: (win, doc) => found(app.windows.get(win)).flatMap((w) => found(w.docs.get(doc))),
    distributeSplitsEvenly: () => { distributeEvenly(app.win.layoutTree); app.relayout(); },
    setModeKeys: (mode, keys) => { app.modes.set(mode, keys); },
    setReadOnly: (mode, on) => { if (on) app.readOnlyModes.add(mode); else app.readOnlyModes.delete(mode); },
    startProcess: (win, program, args, opts, stdoutTo) => app.startProcess(app.windowById(win), program, args, opts, stdoutTo),
    startHostProcess: (win, program, args, cwd) => app.startHostProcess(app.windowById(win), program, args, cwd),
    startPipe: (win, program, args, cwd, stdin, hear) => app.startPipe(app.windowById(win), program, args, cwd, stdin, hear),
    watch: (win, path, f) => app.watch(app.windowById(win), path, f),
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
    keyboardOwner: () => [...runtime.keyboardOwner(), ...app.win.activePane.shown.flatMap((v) => runtime.ofBuffer(v.buf.id))].slice(0, 1),
    compositeShown: () => app.win.activePane.shown.flatMap((v) => composites.ofBuffer(v.buf.id).map((c) => new CompositeIn(c, app.win.activePane.id))),
    compositeAction: (b) => editorPlugins.compositeAction(b),
    copied: (text) => { editorPlugins.copied(text); },
    input: () => app.input,
    keysChanged: () => { app.showKeys(); app.menubar.render(); },
  };
  const keyboard = new Keyboard(keyboardEditor, editorKeymap);
  // Copy, cut and paste: the active split's view, editing it, the macro
  // being recorded, and saying something.
  const clipboardEditor /*: CopyPasteEditor */ = {
    view: () => app.win.activePane.shown.slice(0, 1),
    replace: (f) => { app.editing.replace(app.win.activePane, f); },
    type: (text) => { app.editing.type(app.win.activePane, text); },
    deleteLine: () => { app.editing.deleteLine(app.win.activePane); },
    recordText: (text, typed) => { app.macros.text(text, typed); },
    setStatus: (text) => { app.setStatus(text); },
  };
  const clipboard = new CopyPaste(clipboardEditor);
  // A document's format: the active view's buffer when it is a document's,
  // and saying something.
  const docFormatEditor /*: DocFormatEditor */ = {
    activeFile: () => app.win.activePane.shown.filter((v) => v.buf.doc !== null).map((v) => v.buf),
    setStatus: (text) => { app.setStatus(text); },
  };
  const docFormat = new DocFormat(docFormatEditor, prompt);
  // A window of the workspace `about` describes (editor_window.js), its
  // parts made bound to it: what they do is in that window, shown or not
  // (a terminal another client opens there, a file a language server
  // edits). What would be drawn is drawn while it is the one shown.
  /** const makeWindow: (WorkspaceHello) => EditorWindow */
  const makeWindow = (about) => {
    const pane = new Pane(paneEditor);
    pane.listen();
    // Its parts are made first, for it: they reach it once it is made.
    /** const made: EditorWindow[] */
    const made = [];
    const self = () => { for (const w of made) return w; throw new Error(`the window of ${about.id} is not made yet`); };
    const w = new EditorWindow(about, pane, windowParts(self, about.id));
    made.push(w);
    return w;
  };
  // The parts of window `self()`, of workspace `id`.
  /** const windowParts: (() => EditorWindow, WindowId) => WindowParts */
  const windowParts = (self, id) => {
    // Whether it is the window shown.
    const shown = () => app.win === self();
    // Its terminals: let the editor take its own keys from a focused
    // terminal (true: it took one), and hear that a terminal's label
    // changed or that another client opened one.
    const terminalsEditor /*: TerminalsEditor */ = {
      key: (e) => keyboard.terminalKey(e),
      changed: (id) => { terminalTabs.changed(id); },
      appeared: (id) => { terminalTabs.appeared(id); },
      // The user did something in the workspace (the plugins hear it).
      typed: () => { editorPlugins.interacted(); },
      wrote: (_id) => { gallery.changed(); },
    };
    const terminals = new Terminals(terminalsEditor, id);
    // What is open, remembered and put back: the layout and its active
    // split, a split's tab host, a new split, laying out and drawing, the
    // sidebar, a remembered tab's buffer, closing and focusing a split.
    const memoryEditor /*: LayoutMemoryEditor */ = {
      layout: () => self().layoutTree,
      activePane: () => self().activePane,
      setLayout: (tree, active) => { self().layoutTree = tree; self().activePane = active; },
      tabHost: (p) => app.tabHost(p),
      newPane: () => { const pane = new Pane(app.paneEditor); pane.listen(); return pane; },
      relayout: () => { if (shown()) app.relayout(); },
      // (Its own: what it remembers is its state, not the page's.)
      sidebarShown: () => self().sidebar,
      showSidebar: (on) => { self().sidebar = on; if (shown()) app.sideShown(); },
      loadFile: (path) => app.loadFile(self(), path, false),
      loadUntitled: (n) => app.loadUntitled(self(), n),
      terminalBuffer: (id) => (terminals.has(id) ? [terminalTabs.buffer(id)] : []),
      closePane: (p) => app.closePane(p),
      activate: (p) => { app.activate(p); },
      renderAll: () => { if (shown()) app.renderAll(); },
    };
    // The terminals' tabs: the buffers, the splits, the active split,
    // giving one the keyboard, remembering the layout, closing a split, a
    // new split under the active one, and saying something.
    const terminalTabsEditor /*: TerminalTabsEditor */ = {
      buffers: () => Array.from(self().buffers.values()),
      addBuffer: (b) => { self().buffers.set(b.id, b); },
      everyPane: () => self().everyPane(),
      panes: () => self().panes(),
      leaves: () => leavesOf(self().layoutTree),
      activePane: () => self().activePane,
      focusPane: (p) => { app.focusPane(p); },
      remember: () => { memory.remember(); },
      closePane: (p) => app.closePane(p),
      splitUnder: () => app.splitIn(self(), [self().activePane], "v", 0.65, false, []),
      setStatus: (text) => { if (shown()) app.setStatus(text); },
    };
    const terminalTabs = new TerminalTabs(terminalTabsEditor, terminals, wasm);
    // Showing a file: its buffer, the split it goes to, Go Back's history,
    // showing a buffer in a split, going to a line, the files opened
    // lately, remembering the layout, the status bar, and saying
    // something.
    const filesEditor /*: FileOpeningEditor */ = {
      loadFile: (path, followed) => app.loadFile(self(), path, followed),
      fileTarget: () => app.fileTarget(self()),
      pushHistory: (v) => { app.pushHistory(v, v.primary.pos); },
      showBufferIn: (pane, b, place, o) => app.showBufferIn(pane, b, place, o),
      showCopies: (b) => app.showCopies(b),
      gotoLineIn: (v, line, col) => app.gotoLineIn(v, line, col, false),
      noteRecent: (path) => { memory.noteRecent(path); },
      remember: () => { memory.remember(); },
      updateStatus: () => { if (shown()) app.updateStatus(); },
      setStatus: (text) => { if (shown()) app.setStatus(text); },
    };
    const files = new FileOpening(filesEditor);
    // What this browser remembers of the workspace (session.js).
    const remembered = new Session();
    const memory = new LayoutMemory(memoryEditor, remembered);
    return { terminals, terminalTabs, session: remembered, memory, files };
  };
  // The input the keyboard types into, which the page places.
  // The menus open on the page (one at a time): closing one gives the
  // keyboard back to the editor.
  const layer = new MenuLayer(chrome, () => { app.focusPane(app.win.activePane); }, listenWindow);
  const input = document.createElement("textarea");
  input.id = "input";
  input.setAttribute("spellcheck", "false");
  input.setAttribute("autocomplete", "off");
  input.setAttribute("autocapitalize", "off");
  const app = new App({
    window: makeWindow(ws),
    makeWindow,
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
    docFormat,
    params: { get: (name) => params.get(name) },
    workspaces,
    dockFocus: () => floats.toggleDockFocus(),
    skins: new Skins(skinsEditor),
    editing: new Editing(editingEditor),
    ui: new UIKit(uiEditor, chrome, layer),
    prompt,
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
  // workspace shown).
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
    sidebarPinned: () => app.win.sidebar,
    narrow: () => narrowWindow(),
    drawerOpen: () => app.drawer,
    setDrawer: (on) => { app.setDrawer(on); },
    sections: (b) => { sections.view(b); },
    sectionsShown: () => sections.shown().length > 0,
    editorArea: (b) => { app.areaView(b); },
    status: (b) => { app.statusView(b); },
    notices: (b) => { app.noticeView(b); },
    overlays: (b) => {
      floats.view(b);
      gallery.view(b);
      prompt.view(b);
      app.popupView(b);
      app.ui.dialogs(b);
      layer.view(b);
    },
    input,
    sizes: () => app.win.session.sizes,
    setSize: (name, px) => {
      const remembered = app.win.session;
      const kept = Object.entries(remembered.sizes).filter(([k]) => k !== name);
      for (const x of px) kept.push([name, x]);
      remembered.setSizes(Object.fromEntries(kept));
      chrome.mark();
    },
  };
  // A narrow window's layout (narrow.js): `<html>` says so for the
  // stylesheets, and the page is laid out again as the width crosses it.
  const markNarrow = () => { document.documentElement.classList.toggle("layout-narrow", narrowWindow()); };
  markNarrow();
  onNarrowChange(() => { markNarrow(); app.narrowChanged(); });
  // The switcher's Alt (Alt+Q steps through the gallery): whether it is
  // held, and its release, which switches to the workspace selected (and
  // is kept from the browser, which would move to its own menu bar). With
  // the page's keyboard lost (the release goes elsewhere) the gallery
  // stays open.
  let altHeld = false;
  window.addEventListener("keydown", (e) => { if (e.key === "Alt") altHeld = true; }, true);
  window.addEventListener("keyup", (e) => {
    if (e.key !== "Alt") return;
    altHeld = false;
    if (gallery.released()) e.preventDefault();
  }, true);
  window.addEventListener("blur", () => { altHeld = false; gallery.holdLost(); });
  app.commands.set("workspace.next", { title: "Workspaces: Switch to Next", source: "core", hidden: () => false, run: async () => { gallery.cycle(1, altHeld); } });
  app.commands.set("workspace.previous", { title: "Workspaces: Switch to Previous", source: "core", hidden: () => false, run: async () => { gallery.cycle(-1, altHeld); } });
  // The gallery, offered to the plugins (the Orchestrator's dock shows it
  // where the page has one) and as a command.
  editorPlugins.offerApi("workspace-gallery", { open: () => { gallery.show(); } });
  app.commands.set("workspace.gallery", { title: "Workspaces: Gallery", source: "core", hidden: () => false, run: async () => { gallery.show(); } });
  chrome.attach(domBackend("app"), (b) => { pageView(b, parts); });
  chrome.flush();
  // A part of the page taking the focus keeps it from a terminal still to
  // take it.
  document.addEventListener("focusin", (e) => { app.win.terminals.focused(e.target); });
  // What the explorer changes on disk is the editor plugins' hook.
  app.host.onPath("explorer.changed", (p) => { editorPlugins.explorerChanged(p); });
  await app.start(PLUGINS);
  // For a page that embeds the client (Fresh Desktop): open a file in a tab
  // (those asked for while it started open now), and how many buffers hold
  // unsaved edits (in every window).
  const early = embedder.opened;
  embedder.open = (path) => { openInTab(app.win.id, path, null, 1); };
  embedder.modified = () => [...app.windows.values()].flatMap((w) => [...w.buffers.values()]).filter((b) => b.modified).length;
  for (const path of early) openInTab(app.win.id, path, null, 1);
}

// What stops it starting is said on the page, not only in the console.
main().catch((e) => { cannotStart(`${failure(e)}.`); });
