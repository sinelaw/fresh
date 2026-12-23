// The plugin API: functions of the application, each taking it first.
// A plugin is a module exporting `activate(app)`; it imports this one as
// `fresh` and calls `fresh.message(app, "…")`, `fresh.activeBuffer(app)`
// and so on. Buffers and views reach plugins as handles (host.js). The
// client's own features (search, git, the language-server panels,
// markdown compose, the explorer…) are written against this API.
//
// Events come on these channels: `on` (no payload: "app.ready", "escape",
// "workspace.trusted", "theme.changed", "explorer.slots": the editor
// plugins' file-explorer decorations or slots changed, "window.shown":
// another workspace's window is shown, in place of the one shown before;
// what this API says of the workspace and its buffers is now that one's),
// `onBuffer`
// ("buffer.changed" with its ops — `onBufferChanged` —, "buffer.saved", "buffer.activated", "buffer.info",
// "buffer.opened" (a file's buffer, made), "buffer.synced" (its text is
// its file's again: saved by another client, or reloaded),
// "buffer.closed", "cursor.moved"
// (a view's cursor) and "diagnostics.changed"), `onLspStatus` and
// `onLspRefresh`; and `onPath` ("explorer.changed" with the path the
// explorer changed on disk).

import { rpcIn, failure } from "./rpc.js";
import { selectedWordAt } from "./text_ops.js";
import { whenSynced, filePath } from "./buffer.js";
import { byteLen as byteLenOf } from "./utf8.js";
import { proseEscaped as proseEscapedOf } from "./prose.js";
import { lspOffset as lspOffsetIn, lspPosition as lspPositionIn } from "./app.js";
import { found, listOf } from "./maybe.js";
import { pickSpec } from "./palette.js";
import { bufferHandle, viewHandle } from "./host.js";
import { asCommand, asArgCommand } from "./commands.js";
export { insOp, delOp } from "./ot.js";
export { byteLen } from "./utf8.js";
export { baseName, parentOf, under, shownFrom } from "./paths.js";
export { plural } from "./words.js";

// The held line holding byte `pos` of held lines `L`: its index (a list
// of at most one: none when `pos` is not held).
/** function heldLineAt(L: HeldLines, pos: Number) => Number[] */
export function heldLineAt(L, pos) {
  const n = L.starts.length;
  if (n === 0 || pos < L.starts[0]) return [];
  let lo = 0, hi = n - 1;
  while (lo < hi) {
    const mid = (lo + hi + 1) >> 1;
    if (L.starts[mid] <= pos) lo = mid;
    else hi = mid - 1;
  }
  return pos <= L.starts[lo] + byteLenOf(L.lines[lo]) ? [lo] : [];
}

// Calls settled: the function made runs `f` `ms` after the last call with
// the same `key` (each key on its own).
/** function debouncer() => (String, Number, () => Undefined) => Undefined */
export function debouncer() {
  /** const timers: Map<String, Number> */
  const timers = new Map();
  return (key, ms, f) => {
    for (const t of found(timers.get(key))) clearTimeout(t);
    timers.set(key, setTimeout(() => { timers.delete(key); f(); }, ms));
  };
}

// File line `line` (0-based) among held lines `L`: its index there (a list
// of at most one: none when the lines' place in the file is not known yet,
// or that line is not held).
/** function heldIndex(L: HeldLines, line: Number) => Number[] */
export function heldIndex(L, line) {
  const first = L.firstLine;
  if (first === null) return [];
  const i = line - first;
  return i >= 0 && i < L.starts.length ? [i] : [];
}
// A value that may be missing (null) as a list of at most one, to act on
// it if it is there.
export { listOf, found } from "./maybe.js";
export { textWidth } from "./clusters.js";

// A whole buffer's held lines (HeldLines) as the file's lines: without the
// empty one after a final newline.
/** function textLines(L: HeldLines) => String[] */
export function textLines(L) { return L.lines[L.lines.length - 1] === "" ? L.lines.slice(0, -1) : L.lines; }

// The application's buffer a handle is of (none once it is closed): in
// its own window, shown or not.
const held = (app, buffer) => app.windows.get(buffer.window)?.buffers.get(buffer.id);
// The server document of the buffer a handle names (none: it is gone, or
// virtual).
const docOfHeld = (app, buffer) => found(held(app, buffer)).flatMap((b) => listOf(b.doc)).at(0) ?? null;

// ---------------------------------------------------------------- the workspace

// The window shown: its workspace's id, which a plugin keeps its state
// of each workspace by. What a plugin asks of a workspace (its files, its
// processes, its language servers, its configuration) names the window
// it is about (`win`): this, taken as the plugin's work starts, or the
// window a state of the plugin's is of. An answer that comes once another
// window is shown is still that window's, and what it does is done there;
// a window that is gone by then refuses it. A buffer's (a handle's) are
// about its own window (`buffer.window`).
export const windowId = (app) => app.win.id;
// Whether workspace `id`'s window is still open here (one closed is let go
// of, with its work).
export const windowOpen = (app, id) => app.windows.has(id);
export const root = (app) => app.win.root;
export const hostName = (app) => app.win.hostName;
export const trusted = (app) => app.win.trusted;
// The settings (a plugin may change them, then saveSettings).
export const settings = (app) => app.settings;
// Keep a change a plugin made to the settings (the editor's in its config,
// the rest in the browser: settings.js) and redraw.
export const saveSettings = (app) => app.saveSettings();
// A plugin's own values this browser remembers, by key (store.js):
// `recall(key)` is what was remembered (null: nothing), `remember(key,
// value)` keeps it.
export { read as recall, write as remember } from "./store.js";

// ---------------------------------------------------------------- commands and keys

// `spec`: {title, hidden, run}; a hidden command is left out of the
// palette. The command's source is the first part of its id ("git.log").
// A command's failure (a promise it returns that rejects, or what it
// throws) is reported by `run`.
export const register = (app, id, spec) => {
  app.commands.set(id, { title: spec.title, run: asCommand(spec.run), source: id.split(".")[0], hidden: () => spec.hidden === true });
};
// The same, bound to `key` ("C-S-g").
export const registerKeyed = (app, id, key, spec) => {
  register(app, id, spec);
  app.keyboard.bindKey(key, id);
};
// A command whose action takes its argument (`runWith`'s).
export const registerWith = (app, id, spec) => {
  app.commands.set(id, { title: spec.title, run: asArgCommand(spec.run), source: id.split(".")[0], hidden: () => spec.hidden === true });
};
export const run = (app, id) => app.run(id, undefined);
// A command with its argument (a palette prefix: "palette.open", "@").
export const runWith = (app, id, arg) => app.run(id, arg);
export const commands = (app) => [...app.commands].map(([id, c]) => ({ id, title: c.title, source: c.source, hidden: c.hidden() }));
export const bindKey = (app, key, command) => app.keyboard.bindKey(key, command);
// The keys bound to a command (none for most), in the keymap's order.
export const keyFor = (app, command) => app.keyboard.keyFor(command);
// The effective keymap: a Map of key -> command.
export const keymap = (app) => new Map(app.keyboard.keymap());
// The same the other way: a Map of command -> its keys (the browser's
// clipboard keys among them, unless the keymap takes them).
export const keysByCommand = (app) => new Map(app.keyboard.keysByCommand());
// The user's own bindings (saved in the browser), over the defaults.
// Bind a key for the user (null: unbind it).
// Bind `key` to `command` in the editor's configuration, as the editor's
// keybinding editor writes a binding (`remove`: take the user's binding
// out): false when the command is the page's own, with no editor action.
// (The configuration of window `win`'s folder, as the editor's is its
// active window's.)
export const bindInConfig = (app, win, key, command, remove) => app.keyboard.bindInConfig(win, key, command, remove);
// Whether `command` runs one of the editor's actions (a key can be bound
// to it in the editor's configuration).
export const bindable = (app, command) => app.keyboard.actionOf(command).length > 0;
// The next key pressed, as the keymap names it.
export const captureKey = (app) => app.keyboard.captureKey();
// A row at the end of a menu bar menu: addMenuItem(app, "Go",
// fresh.menuCommand("bookmark.list", "Bookmarks…")); MENU_BAR_SEPARATOR parts.
export const addMenuItem = (app, menu, row) => app.menubar.add(menu, row);
export { cmd as menuCommand, SEP as MENU_BAR_SEPARATOR } from "./menubar.js";
// A toggle row at the end of a menu bar menu, checked while `read()` is true.
export const addMenuToggle = (app, menu, command, label, read) => app.menubar.addToggle(menu, command, label, read);
// The menu bar's rows of a plugin's toggle command (the built-in menus
// list some: "explorer.toggle") are checked
// while `read()` is true.
export const setMenuCheck = (app, command, read) => app.menubar.setCheck(command, read);
// A context menu's items (fresh.menu): an action, one with its keys, check
// and state given, or a separator.
export { action as menuAction, actionOf as menuActionOf, SEPARATOR as MENU_SEPARATOR } from "./menu.js";
// A palette mode for a prefix: paletteMode(app, "@", {hint, items(q)}).
export const paletteMode = (app, prefix, o) => app.prompt.provide(prefix, o);

// ---------------------------------------------------------------- events

export const on = (app, event, f) => app.host.on(event, () => { f(); });
export const onBuffer = (app, event, f) => app.host.onBuffer(event, (b, _change) => { f(b); });
// "buffer.changed" with what changed: its ops, and whether it was typed here.
export const onBufferChanged = (app, f) => app.host.onBuffer("buffer.changed", (b, change) => { f(b, change); });
// An event about a path ("explorer.changed"), and saying one.
export const onPath = (app, event, f) => app.host.onPath(event, (p) => { f(p); });
export const emitPath = (app, event, path) => { app.host.emitPath(event, path); };
// The theme the page is drawn in (its key, as the server names it).
export const themeKey = (app) => app.themeKey;
// The theme the skin on screen paints the page in (skins.js).
export const skinTheme = (app) => app.skins.theme();
export const onLspStatus = (app, f) => app.host.onStatus((status) => { f(status); });
// A language's server asks for what it said of its documents again:
// f(language, what), `what` a feature ("inlayHint").
export const onLspRefresh = (app, f) => app.host.onRefresh((language, what) => { f(language, what); });

// ---------------------------------------------------------------- buffers and views

export const activeBuffer = (app) => { const v = app.view(); return v ? bufferHandle(app, v.buf) : null; };
export const buffers = (app) => [...app.win.buffers.values()].map((b) => bufferHandle(app, b));
export const bufferById = (app, id) => { const b = app.win.buffers.get(id); return b === undefined ? null : bufferHandle(app, b); };
export const bufferByPath = (app, path) => { const b = [...app.win.buffers.values()].find((x) => filePath(x.origin).includes(path)); return b === undefined ? null : bufferHandle(app, b); };
// `at`: OpenOptions (types/fresh.d.js). In window `win`.
export const open = async (app, win, path, at) => (await app.windowById(win).files.open(path, at)).map((v) => bufferHandle(app, v.buf)).at(0) ?? null;
// The buffer for a file of window `win`, without showing it.
export const load = async (app, win, path) => bufferHandle(app, await app.loadFile(app.windowById(win), path, false));
// A VirtualOptions (types/fresh.d.js).
export const createVirtual = (app, o) => bufferHandle(app, app.createVirtual(app.win, o));
// (A buffer of a window not shown is shown in none.)
export const show = (app, buffer, place) => { const b = held(app, buffer); if (b !== undefined && b.window === app.win.id) app.showBuffer(b, place, { preview: null, focus: true }); };
export const closeBuffer = async (app, buffer) => { const b = held(app, buffer); if (b !== undefined) await app.closeBuffer(b); };
// The word at byte `pos` of a held buffer, as the editor's Select Word takes
// it (text_ops.js): its bytes (none: no word there, or not held).
export const wordAt = (app, buffer, pos) => { const b = held(app, buffer); return b === undefined ? null : selectedWordAt(b, pos); };
export const activeView = (app) => { const v = app.view(); return v ? viewHandle(app, v) : null; };
export const views = (app) => app.panes().flatMap((p) => p.views).map((v) => viewHandle(app, v));

// ---------------------------------------------------------------- the UI

// A PanelOptions (types/fresh.d.js).
export const panel = (app, o) => app.ui.panel(o);
// The panel `id` if it is on screen (none: it is not).
export const shown = (app, id) => app.ui.shown(id);
// A context menu of MenuItems (types/fresh.d.js: `menuAction`,
// `menuActionOf`, `MENU_SEPARATOR`) at {x, y}.
export const menu = (app, items, at) => app.ui.menu(items, at);
// Pick from a list: a PickOptions (types/fresh.d.js), of values of any type
// (`Palette.open` takes strings: a method has one type for all its calls).
export const pick = (app, o) => app.prompt.show(pickSpec(o, app.prompt.editor.fuzzy));
// Pick a file with the editor's file browser, folder by folder from the
// active file's: its absolute path (a list of at most one: none when given
// up).
export const pickFile = (app, title) => app.prompt.pickFile(title, null, null);
// Ask for text (an AskOptions): resolves with it (none: given up).
export const input = (app, o) => app.prompt.ask(o);
// Ask yes or no: (title, yes label) -> Promise<boolean>.
export const confirm = (app, title, yes) => app.prompt.confirm(title, yes);
// Ask with a few answers: (title, [{label, value}]) -> Promise<value|null>.
export const choose = (app, title, answers) => app.prompt.choose(title, answers);
export const statusItem = (app, id) => app.statusItem(id);
export const message = (app, text) => app.setStatus(text);
// The editor's own words at `key` (`args` filling its `%{name}` parts), in
// its locale: what a part says where the editor says the same.
export const t = (app, key, args) => app.t(key, args);
// A failure's text in the status bar: a refused request's detail (the
// server's own words), else the error as written.
export const errorText = failure;
export const showError = (app, e) => app.setStatus(errorText(e));
// Markdown `md` in a popup under the caret (until the caret moves, or
// `closePopup`).
export const popup = (app, md) => app.popupAtCaret(md);
export const closePopup = (app) => { app.hidePopup(); };
// `text` as markdown that reads as the text itself (its lines kept).
export const proseEscaped = (text) => text.split("\n").map(proseEscapedOf).join("  \n");
// Theme `key`'s colours: {"--var": css} for the page's colour variables
// (style.css).
export const setTheme = (app, key, vars) => app.applyTheme(key, vars);
// Text shown when the pointer rests on a position: f(buffer, pos) -> string|null.
export const hoverProvider = (app, f) => app.hoverProvide((b, p) => f(bufferHandle(app, b), p));

// ---------------------------------------------------------------- the workspace's host

// A process run to its end on window `win`'s host (`opts`: {cwd}): its
// {code, stdout, stderr}.
export const runProcess = (app, win, program, args, opts) => app.runProcess(app.windowById(win), program, args, opts);
// A process started: a handle with its `id`, its `result` once it exits,
// and `kill()` (whether it was still running), as the terminal editor's
// process handles have.
export const startProcess = (app, win, program, args, opts) => app.startProcess(app.windowById(win), program, args, opts, []);
export const watch = (app, win, path, f) => app.watch(app.windowById(win), path, f);
export const read = async (_app, win, path) => (await rpcIn(win, "fs.read", { path })).text;
// Fire the editor's plugin hook `e` (editor_plugins.js): what
// the editor's core fires, from the client feature that does that work here
// (the language-server answers the editor's own plugins show).
export const editorHook = (app, e) => { app.editorPlugins.fire(e); };
export const write = (_app, win, path, text) => rpcIn(win, "fs.write", { path, text });
// The editor's Settings, as its settings screen builds them (types/fresh.d.js
// `SettingsPages`) for window `win`'s folder (as the editor's are for its
// active window's): its pages, editing layer `layer` ("user" or
// "project"); the entry editor at the top of `levels` (`EntryLevel`), over
// the map or array setting at `path`, its control being `control`; that
// entry saved with its fields (or, `del`, removed); and the edits written
// to `layer`.
export const settingsPages = (_app, win, layer) => rpcIn(win, "settings.pages", { layer });
export const settingsEntry = (_app, win, path, control, levels) => rpcIn(win, "settings.entry", { path, control, levels });
export const settingsEntrySave = (_app, win, path, control, levels, del) => rpcIn(win, "settings.entry_save", { path, control, levels, delete: del });
export const settingsSave = (_app, win, layer, edits, changes, deletions) => rpcIn(win, "settings.save", { layer, edits, changes, deletions });
export const list = async (_app, win, path) => (await rpcIn(win, "fs.list", { path })).entries;
export const stat = (_app, win, path) => rpcIn(win, "fs.stat", { path });
export const create = (_app, win, path, dir) => rpcIn(win, "fs.create", { path, dir });
export const rename = (_app, win, from, to) => rpcIn(win, "fs.rename", { from, to });
// The file a language server's edit creates, and the file or folder it
// moves (`ignore`: nothing when the target exists): `{made}`.
export const createForEdit = (_app, win, path, ignore) => rpcIn(win, "fs.create", { path, dir: false, ignore_existing: ignore });
export const renameForEdit = (_app, win, from, to, ignore) => rpcIn(win, "fs.rename", { from, to, ignore_existing: ignore });
export const remove = (_app, win, path) => rpcIn(win, "fs.delete", { path });
export const copy = (_app, win, from, to) => rpcIn(win, "fs.copy", { from, to });
export const findFiles = async (_app, win, query) => (await rpcIn(win, "fs.find", { query })).files;
// Explorer rows of window `win` with their slots, resolved by the server
// in theme `theme` (the editor plugins' decorations and overrides,
// file-type icons), with the files that hold unsaved changes: one per
// row, in order.
export const explorerRows = async (_app, win, theme, rows, unsaved) => (await rpcIn(win, "explorer.rows", { theme, rows, unsaved })).rows;
// Every match of `query` in a buffer, found by the editor's buffer search
// on its document (the server's, once this client's edits are in): byte
// ranges ({pos, len}), the first `max`, whether there were more, and why
// none were looked for (a bad regex). `o`: {regex, case, whole}. A buffer
// with no document (a plugin's) is refused.
export const findInBuffer = async (app, buffer, query, o, max) => {
  for (const b of found(held(app, buffer))) {
    const r = await app.editorPlugins.searchBuffer(b, query, {
      fixedString: !o.regex, caseSensitive: o.case, wholeWords: o.whole,
      maxResults: undefined, fileGlob: undefined, sourceBufferId: undefined, bufferId: undefined,
    }, max);
    return { matches: r.matches.map((m) => ({ pos: m.byteOffset, len: m.length })), truncated: r.truncated, error: r.error ?? "" };
  }
  throw new Error("the buffer is closed");
};
// The replacement template expanded (`$1`, `${name}`, `\n`) for each
// match (`{pos, len}`) of regex `query` in a buffer's document, by the
// editor's own expansion on the server (`doc.expand`). Refused when the
// document moved on since the matches were found. `o`: {case, whole}.
export const expandReplacements = async (app, buffer, query, o, matches, replacement) => {
  for (const b of found(held(app, buffer))) {
    for (const f of b.file) {
      await whenSynced(f);
      return (await rpcIn(f.workspace, "doc.expand", { doc: f.doc, version: f.version, pattern: query, case: o.case, whole: o.whole, matches: matches.map((m) => [m.pos, m.len]), replacement })).texts;
    }
  }
  throw new Error("the buffer has no document");
};
// The editor's themes (the user's own from window `win`'s host): [{key,
// name}], and one fully resolved.
export const themes = async (_app, win) => (await rpcIn(win, "theme.list", {})).themes;
export const theme = (_app, win, key) => rpcIn(win, "theme.get", { key });

// ---------------------------------------------------------------- syntax

// The syntax colours of bytes [start, end) of a held buffer once they are
// exact: {version, runs: [{start, end, key}]}, `key` a theme key
// ("syntax.string"). Rejects when the buffer has no colours or that range
// is not loaded.
export const highlights = (app, buffer, start, end) => {
  const b = held(app, buffer);
  return b === undefined ? Promise.reject(new Error("not a loaded buffer")) : app.highlightsOf(b, start, end);
};
// The last known category at byte `pos`, carried forward through edits the
// engine has not answered yet (for a decision on a keystroke): a category
// and whether it is exact, plain text, or unknown.
export const categoryAt = (app, buffer, pos) => {
  const b = held(app, buffer);
  return b === undefined ? { kind: "unknown" } : app.syntaxOf(b).categoryAt(pos);
};
// Colour a plugin's (virtual) buffer by the code regions in it rather than
// by a grammar: SyntaxRegions (types/fresh.d.js), whole rows, sorted and
// not overlapping, replacing those declared before; replacing the buffer's
// text (setEntries) clears them. Resolves with what became of each region,
// in order (those not kept are logged too); rejects for a file's buffer
// or a region that does not fit the text.
export const setSyntaxRegions = (app, buffer, regions) => {
  const b = held(app, buffer);
  return b === undefined ? Promise.reject(new Error("not a loaded buffer")) : app.setSyntaxRegions(b, regions);
};
// Add a grammar: `.sublime-syntax` YAML for `language`, used for buffers
// in that language or with one of `extensions` ("zig" or ".zig"). It is
// compiled in the background; resolves once buffers are coloured with it,
// rejects with why it did not compile (the grammars there were stay).
export const registerGrammar = (app, language, source, extensions) => app.registerGrammar(language, source, extensions);

// ---------------------------------------------------------------- language servers

export const lspAvailable = (app, buffer) => { const b = held(app, buffer); return b !== undefined && app.lspAvailable(b); };
// Whether `buffer`'s language server answers `method`
// ("textDocument/documentHighlight"), as its capabilities say.
export const lspOffers = (app, buffer, method) => { const b = held(app, buffer); return b !== undefined && app.lspOffers(b, method); };
// A request about `buffer` (at byte `pos` when it is about a position).
// A request about a buffer is sent once every edit made in it here is
// sequenced: the server then has the text its positions were taken from.
const edited = async (app, buffer) => { for (const b of found(held(app, buffer))) for (const f of b.file) await whenSynced(f); };
export const lspRequest = async (app, buffer, method, params) => { await edited(app, buffer); return rpcIn(buffer.window, "lsp.call", { doc: docOfHeld(app, buffer), method, params, pos: null }); };
export const lspRequestAt = async (app, buffer, method, params, pos) => { await edited(app, buffer); return rpcIn(buffer.window, "lsp.call", { doc: docOfHeld(app, buffer), method, params, pos }); };
// A request about no document (`workspace/symbol`, `completionItem/resolve`)
// to `language`'s server in window `win`.
export const lspWorkspaceRequest = (_app, win, language, method, params) => rpcIn(win, "lsp.call", { language, method, params });
// LSP (line, character) to a byte offset in a held buffer, and back.
export const lspOffset = (app, buffer, line, character) => { const b = held(app, buffer); return b !== undefined ? lspOffsetIn(b, line, character) : null; };
export const lspPosition = (app, buffer, pos) => { const b = held(app, buffer); return b !== undefined ? lspPositionIn(b, pos) : null; };
// The diagnostics touching bytes [start, end) of `buffer` (an empty one
// covers the byte at its position), by start.
export const diagnostics = (app, buffer, start, end) => found(held(app, buffer)).flatMap((b) => b.decor.diagsIn(start, end)).map((d) => ({ start: d.start, end: d.end, severity: d.severity, message: d.message, source: d.source }));
// The languages with a server on the host.
export const lspLanguages = (app) => [...app.win.lspLanguages];
// Which servers run in window `win`: {language: running}.
export const lspStatus = (_app, win) => rpcIn(win, "lsp.status", {});
// Stop a language's server there (until restarted), or start it again;
// both resolve with {language: running}.
export const lspStop = (_app, win, language) => rpcIn(win, "lsp.stop", { language });
export const lspRestart = (_app, win, language) => rpcIn(win, "lsp.restart", { language });
