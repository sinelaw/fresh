// The editor's own plugins (crates/fresh-editor/plugins/*.ts), run in this
// client as the terminal editor runs them. The server gives them as the
// editor loads them (`plugins.list`: the same folders, enabled and ordered
// by the editor's configuration, compiled by the editor's own compiler,
// with their strings in the editor's locale). Each runs in a scope of its
// own with the globals the editor's plugin runtime gives a plugin —
// `getEditor()` and `registerHandler(name, f)` — and its `editor` is the
// editor's plugin API (plugins/lib/fresh.d.ts) over this client.
//
// That API is brought over in stages: `RUNS` names the plugins whose every
// call this client answers, and only those run here. A handler is found by
// its name as the editor finds it: one `registerHandler` named, or one the
// plugin set on `globalThis` (its own scope here, as its own context is in
// the editor).

/** import type { LineSyntax, SyntaxRuns } from "./hl.js" */
/** import type { Group, MouseAt, Pane, View } from "./view.js" */
import { interpolate } from "./words.js";
import { rpc, rpcIn, failure } from "./rpc.js";
import { found, listOf, orNull, some, none } from "./maybe.js";
import { filePath, synced, whenSynced, whenAt, terminalOf } from "./buffer.js";
import { commandOf, webKey } from "./keymap.js";
import { pluginRow } from "./menubar.js";
import { asCommand } from "./commands.js";
import { bufferHandle } from "./host.js";
import { pathToFileUri, fileUriToPath, normalizeEntries, configField } from "./wasm.js";
import { givenPrompt, givenItem, pickAmong } from "./palette.js";
import { insOp, delOp, movedRanges } from "./ot.js";
import { byteLen } from "./utf8.js";
import { Sections } from "./sections.js";
import { Floats } from "./floating.js";
import { textWidth } from "./clusters.js";
import { PluginPanel, WidgetRuntime } from "./widget_runtime.js";
import { CompositeView, CompositeIn, Composites } from "./composite.js";
import { plainStyle } from "./paint.js";
import { bytesOf } from "./pictures.js";
import { handOver } from "./hand_over.js";
import { themeDataOf, syntaxStyle } from "./theme_data.js";
import { newScope, setEditor, runIn, handlerOf, callHook, callBare, newHandlerNames, nameHandler, handlerNamed, viewOf, parsed, hostApi } from "#plugin-scope";

// Pictures programs drew kept for their handles (the editor's
// `MAX_CAPTURED`); a placed picture's blank lines come first among its
// line's lines below (the editor's `i32::MIN` priority).
const PROGRAM_IMAGES = 512;
const PICTURE_ORDER = -2147483648;

// The editor's plugins that run here.
/** const RUNS: Set<String> */
export const RUNS = new Set(["welcome_screen", "git_explorer", "merge_conflict", "search_replace", "git_statusbar", "goto_with_selection", "git_gutter", "diff_nav", "git_find_file", "find_references", "git_blame", "git_grep", "diagnostics_panel", "git_log", "compare_files", "markdown_compose", "markdown_toc", "image_viewer", "audit_mode", "live_diff", "workboard", "orchestrator"]);

// The window the plugins run in: the one this page shows (the editor's
// windows are the server's workspaces), as the editor's plugins run in
// its active window.
/** function windowOf(ed: PluginsEditor) => WindowId */
function windowOf(ed) { return ed.windowId(); }
// The editor's windows (`listWindows`): the server's workspaces, each as
// the editor's `WindowInfo` (its project: the repository it is a worktree
// of, else its root; `remote` for one on another machine), then the
// windows being prepared (`createPreparingWindow`), which the server has
// no workspace for yet.
/** function windowsOf(ed: PluginsEditor, preparing: Map<WindowId, Preparing>) => WindowInfo[] */
function windowsOf(ed, preparing) {
  // Built where their type (the plugin API's, generated) is known: inty
  // does not widen a callback's result through `map`. A window on no
  // other machine has no `remote`, as the editor leaves it out (`None`,
  // `skip_serializing_if`): a plugin reads `undefined`.
  /** const out: WindowInfo[] */
  const out = [];
  for (const w of ed.workspaces()) {
    const worktree = w.worktree, remote = w.remote;
    const project_path = worktree === null ? w.root : worktree.repo;
    if (remote === null) out.push({ id: w.id, base: false, label: w.name, root: w.root, project_path });
    else out.push({ id: w.id, base: false, label: w.name, root: w.root, project_path, remote });
  }
  // (On no machine yet.)
  for (const p of preparing.values()) {
    out.push({ id: p.id, base: false, label: p.label, root: p.root, project_path: p.root });
  }
  return out;
}

// A window being prepared: a placeholder the orchestrator shows while it
// makes the workspace (its worktree, its connect), until
// `createWindowWithTerminal` or `attachRemoteAgent` adopts it. Its id is
// minted by the server (`window.mint`), and the workspace opened for it
// takes it (`workspace.open`'s `id`), as the editor's preparing window
// grows into its workspace.
/** type Preparing = {
 *   id: WindowId,
 *   label: String,
 *   root: String,
 *   message: String,
 *   failed: Boolean,
 * } */
// How long a theme the server could not give is not asked for again (ms).
const THEME_RETRY_MS = 30000;
// How long `getHighlights` waits for the page's colours to be exact before
// it answers without them (ms): a buffer closed meanwhile never gets them.
const HIGHLIGHTS_WAIT_MS = 10000;

// How often the plugins hear the user did something in the workspace
// (`window_interaction`), in ms, as the editor tells them
// (src/app/chrome/base.rs `INTERACTION_HOOK_EVERY`).
const INTERACTION_EVERY = 30000;

// `f()`, a call given a widget spec; when the spec is one the editor would
// refuse (widget_spec.js's errors, "widget spec: …"), `false` with the
// reason in the log, as the editor answers it, rather than a throw at the
// plugin. Any other failure is thrown as before.
/** function refusedSpec(plugin: String, what: String, f: () => Boolean) => Boolean */
export function refusedSpec(plugin, what, f) {
  try {
    return f();
  } catch (e) {
    // (`String(e)` of an Error is "Error: …".)
    // A kind this client doesn't draw is no invalid spec (the editor
    // draws it): that is thrown, for the plugin to see.
    const why = failure(e).replace(/^Error: /, "");
    if (!why.startsWith("widget spec:") || why.includes("is not drawn by this client")) throw e;
    console.error(`[${plugin}] ${what}: invalid spec: ${why}`);
    return false;
  }
}

// A terminal `createTerminal` opened, as the editor answers it: in no
// buffer or split of the plugin's (the page shows it as its own).
/** function terminalOpened(terminalId: Number) => TerminalResult */
function terminalOpened(terminalId) { return { terminalId, bufferId: 0, splitId: null }; }

// A word for a POSIX shell, quoted when it needs to be; an argument list
// as the command line the server runs in the user's shell.
/** function shWord(s: String) => String */
function shWord(s) { return /^[A-Za-z0-9_\-./=:@%+,]+$/.test(s) ? s : `'${s.replace(/'/g, "'\\''")}'`; }
/** function shLine(argv: String[]) => String */
function shLine(argv) { return argv.map(shWord).join(" "); }

// `p`, a plugin's call answered later, counted as work in flight while it
// is (`EditorPlugins.move` waits for it).
/** function tracked<T>(plugins: EditorPlugins, p: Promise<T>) => Promise<T> */
function tracked(plugins, p) {
  plugins.started();
  const done = () => { plugins.answered(); };
  p.then((_v) => undefined).catch((_e) => undefined).finally(done);
  return p;
}

// The server's events the editor's plugins hear (`workspace_server_event`):
// what it tells every client, as the editor's own client of it hears them.
/** function toPlugins(ev: ServerEvent) => Boolean */
export function toPlugins(ev) {
  return ["workspace.added", "workspace.changed", "workspace.removed", "workspace.status", "orchestrator.folders", "detection.rules"].includes(ev.ev);
}

// The editor's hooks (`editor.on`) this client fires, each with what it
// fires on: an event of the application's on a buffer, the window's focus,
// or a watch of a plugin's (`path_changed`, fired by its watch).
/** function bufferActivated(args: BufferPathArgs) => HookEvent */
function bufferActivated(args) { return { hook: "buffer_activated", args }; }
/** function fileOpened(args: BufferPathArgs) => HookEvent */
function fileOpened(args) { return { hook: "after_file_open", args }; }
/** function fileSaved(args: BufferPathArgs) => HookEvent */
function fileSaved(args) { return { hook: "after_file_save", args }; }
/** function fileReverted(args: BufferPathArgs) => HookEvent */
function fileReverted(args) { return { hook: "after_file_revert", args }; }
/** const BUFFER_HOOKS: Map<String, (BufferPathArgs) => HookEvent> */
const BUFFER_HOOKS = new Map([
  ["buffer.activated", bufferActivated],
  ["buffer.opened", fileOpened],
  ["buffer.saved", fileSaved],
  ["buffer.synced", fileReverted],
]);
// A buffer of window `window` closed (`buffer_closed`, with its file's
// path: none for one with no file), as the editor tells of it: closed in
// its window, or gone with its window.
/** function bufferClosed(buffer: Number, path: String, window: WindowId) => HookEvent */
function bufferClosed(buffer, path, window) { return { hook: "buffer_closed", args: { buffer_id: buffer, path, window_id: window } }; }

// Paths as the editor's plugin API treats them (`pathJoin`, `pathDirname`
// …): `/`-separated; a part that is absolute starts the path again.
/** function pathJoin(parts: String[]) => String */
function pathJoin(parts) {
  /** let out: String */
  let out = "";
  for (const p of parts) {
    if (p === "") continue;
    out = p.startsWith("/") || out === "" ? p : `${out.replace(/\/+$/, "")}/${p}`;
  }
  return out;
}
// `pathJoin` as plugins call it, with any number of parts as arguments.
/** function joinArgs(...parts: String[]) => String */
function joinArgs(...parts) { return pathJoin(parts); }
/** function pathDirname(p: String) => String */
function pathDirname(p) {
  const trimmed = p.length > 1 ? p.replace(/\/+$/, "") : p;
  const i = trimmed.lastIndexOf("/");
  return i < 0 ? "" : i === 0 ? "/" : trimmed.slice(0, i);
}
/** function pathBasename(p: String) => String */
function pathBasename(p) {
  const trimmed = p.length > 1 ? p.replace(/\/+$/, "") : p;
  return trimmed.slice(trimmed.lastIndexOf("/") + 1);
}
/** function pathExtname(p: String) => String */
function pathExtname(p) {
  const base = pathBasename(p);
  const i = base.lastIndexOf(".");
  return i <= 0 ? "" : base.slice(i);
}

// A run of lines that separates two runs (`lines_changed`'s run-closing,
// as the editor's `line_is_blank`): empty, or nothing but whitespace.
/** function blank(text: String) => Boolean */
function blank(text) { return text.trim() === ""; }
// Held line `i`'s bytes with its line break, as a key of the lines offered.
/** function lineKey(L: Lines, i: Number) => String */
function lineKey(L, i) { return `${L.starts[i]}:${L.starts[i] + L.lens[i] + (L.hasNewline(i) ? 1 : 0)}`; }
// How far a composing buffer's offer reaches past the viewport to close a
// run, and back above it to find the run's start; and the bytes one offer
// carries at most (the editor's FLOW_RUN_MAX_LINES,
// FLOW_RUN_LOOKBEHIND_BYTES and PLUGIN_LINE_OFFER_BYTES).
const FLOW_RUN_MAX_LINES = 200;
const FLOW_RUN_LOOKBEHIND_BYTES = 8192;
const LINE_OFFER_BYTES = 64 * 1024;

// A conceal's or soft break's `activation` (the editor's
// `"unless-cursor-in"` / `"if-cursor-in"`, or none) as this client's scope
// and whether the cursor is to be in it.
/** function activationOf(
 *   call: String,
 *   activation: String | Null,
 *   start: Number | Null,
 *   end: Number | Null,
 * ) => {scope: Range | Null, ifCursorIn: Boolean} */
function activationOf(call, activation, start, end) {
  if (activation === null || activation === undefined) return { scope: null, ifCursorIn: false };
  if (activation !== "unless-cursor-in" && activation !== "if-cursor-in") throw new Error(`${call}: activation "${activation}" is not one the editor knows`);
  if (start === null || end === null || !Number.isInteger(start) || !Number.isInteger(end)) throw new Error(`${call}: activation "${activation}" needs scopeStart and scopeEnd`);
  return { scope: { start, end }, ifCursorIn: activation === "if-cursor-in" };
}

// A buffer's indentation as `listBuffers` gives it (`config.indentation`).
/** function indentationOf(ed: PluginsEditor, b: Buffer) => Indentation */
function indentationOf(ed, b) {
  const i = ed.indentationOf(b);
  return { tab_size: i.tab_size, use_tabs: i.use_tabs };
}

// The editor's style options (`OverlayOptions`: a virtual line's, an
// entry's) as this client's Style.
/** function urlOf(url: String | Null | Undefined) => String | Null */
function urlOf(url) { return typeof url === "string" ? url : null; }
/** function styleOf(o: PluginStyle) => Style */
function styleOf(o) {
  return {
    fg: orNull(o.fg), bg: orNull(o.bg), bold: o.bold === true, italic: o.italic === true,
    underline: o.underline === true, strike: o.strikethrough === true, mono: false, extendToLineEnd: o.extendToLineEnd === true,
    reverse: o.reversed === true, url: urlOf(o.url),
  };
}

// A virtual line's or a conceal's styled parts
// (`VirtualLineTextOverlay`s: byte ranges of its text).
/** function partsOf(overlays: TextOverlay[] | Null) => TextPart[] */
function partsOf(overlays) {
  return (overlays ?? []).map((o) => ({ start: o.start, end: o.end, style: styleOf({ fg: o.fg, bg: o.bg, bold: o.bold, italic: o.italic, underline: o.underline, strikethrough: o.strikethrough, extendToLineEnd: o.extendToLineEnd, reversed: o.reversed, url: o.url }) }));
}

// A namespace's overlay's style (`addOverlay`).
/** function overlayStyleOf(o: PluginOverlay) => Style */
function overlayStyleOf(o) {
  return styleOf({ fg: o.fg, bg: o.bg, bold: o.bold, italic: o.italic, underline: o.underline, strikethrough: o.strikethrough, extendToLineEnd: o.extendToLineEnd, reversed: o.reversed, url: o.url });
}
// A virtual line's style (`addVirtualLine`).
/** function virtualLineStyleOf(o: VirtualLineOptions) => Style */
function virtualLineStyleOf(o) { return styleOf({ fg: o.fg, bg: o.bg, bold: o.bold, italic: o.italic, underline: o.underline, strikethrough: o.strikethrough, extendToLineEnd: o.extendToLineEnd, reversed: o.reversed, url: o.url }); }
// Virtual text's style (`addVirtualTextStyled`).
/** function virtualTextStyleOf(o: VirtualTextOptions) => Style */
function virtualTextStyleOf(o) { return styleOf({ fg: o.fg, bg: o.bg, bold: o.bold, italic: o.italic, underline: o.underline, strikethrough: o.strikethrough, extendToLineEnd: o.extendToLineEnd, reversed: o.reversed, url: o.url }); }
// A soft break's prefix as drawn: its text, in its style.
/** function prefixOf(p: SoftBreakPrefix) => {text: String, style: Style} */
function prefixOf(p) {
  return { text: String(p.text ?? ""), style: styleOf({ fg: p.fg, bg: p.bg, bold: p.bold, italic: p.italic, underline: null, strikethrough: null, extendToLineEnd: null, reversed: null, url: null }) };
}

// A plugin's virtual buffer entries (`TextPropertyEntry`s) as this
// client's, laid out by the editor's own code (`normalizeEntries`: one
// that is not an entry left out; segments joined, truncated, padded, inline
// overlays in bytes of the text).
/** function entriesOf(ed: PluginsEditor, given: PluginValue[] | Null | Undefined) => Entry[] */
export function entriesOf(ed, given) {
  return normalizeEntries(ed.wasm, given === undefined || given === null ? noEntries() : given).map((e) => {
    const style = e.style;
    const inline = e.inlineOverlays;
    return {
      text: e.text,
      props: e.properties,
      style: style === undefined ? null : styleOf(style),
      inline: (inline === undefined ? [] : inline).map((o) => {
        const props = o.properties;
        return { start: o.start, end: o.end, style: styleOf(o.style), props: props === undefined ? noProps() : props };
      }),
    };
  });
}
// A key or chord in the editor's syntax ("z a") as the page names its
// keys ("z a"; none: one of its keys this client cannot read).
/** function pageChord(keys: String) => String[] */
function pageChord(keys) {
  const parts = keys.split(" ").map(webKey);
  return parts.every((p) => p.length > 0) ? [parts.map((p) => p[0]).join(" ")] : [];
}
// No entries; no properties (an entry's or an overlay's, none given).
/** function noEntries() => PluginValue[] */
function noEntries() { return []; }
// A language server's diagnostic of file `uri`, as the editor gives a
// plugin one (`getAllDiagnostics`): no source when it named none.
/** function diagnosticOf(uri: String, d: PublishedDiagnostic) => {
 *   uri: String,
 *   message: String,
 *   severity: Number | Null,
 *   range: LspRange,
 *   source: String | Undefined,
 * } */
function diagnosticOf(uri, d) {
  const source = d.source;
  return { uri, message: d.message, severity: orNull(d.severity), range: d.range, source: source === null ? undefined : source };
}
// A plugin's buffer as made: in split `splitId` (none: in no split).
/** function created(bufferId: Number, splitId: Number | Null) => CreatedBuffer */
function created(bufferId, splitId) { return { bufferId, splitId }; }
/** function noArgs() => Dict<String> */
function noArgs() { return {}; }
/** function noProps() => Dict<Json> */
function noProps() { return {}; }

// `showActionPopup`'s options (`ActionPopupOptions`).
const ACTION_POPUP_FIELDS = ["id", "title", "message", "actions", "buffer_id", "focus", "width"];

// A plugin's handler threw or its promise rejected: said in the console,
// where the terminal editor's log has it, with the plugin's name.
// A document line as a plugin declares it (`addDocumentLine`), checked as
// the editor checks a `DocumentLine`: a field it does not know, or one of
// another type, throws. A field not given (or null) is at its default
// (false, 0, "", []); a markup's `text` none is "". A drawing is a list
// of at most one, its rows' overlays as a virtual line's parts.
const DOC_FIELDS = ["kind", "continues", "level", "depth", "indent", "underlines", "marker", "lang", "row", "align", "cells", "markup", "src", "alt", "drawing", "report"];
const DOC_KINDS = ["paragraph", "heading", "item", "quote", "code", "table", "rule", "image"];
const DOC_ROWS = ["header", "delimiter", "body"];
const DOC_ALIGNS = ["left", "center", "right"];
/** function docLineOf(line: PluginValue) => DocDeclaration */
export function docLineOf(line) {
  /** const bad: <T>(String) => T */
  const bad = (what) => { throw new Error(`addDocumentLine: ${what}`); };
  // An object's fields (a value that is not one: `what` is not `shape`).
  /** const fieldsOf: (PluginValue, String, String) => Dict<PluginValue> */
  const fieldsOf = (v, what, shape) => {
    const w = viewOf(v);
    return w.kind === "object" ? w.fields : bad(`${what} is not ${shape}`);
  };
  /** const only: (Dict<PluginValue>, String[], String) => Undefined */
  const only = (o, keys, what) => { for (const k of Object.keys(o)) if (!keys.includes(k)) bad(`${what} has unknown field \`${k}\``); };
  /** const field: (Dict<PluginValue>, String) => PluginValueView */
  const field = (o, k) => { const v = o[k]; return v === undefined ? { kind: "none" } : viewOf(v); };
  /** const whole: (Dict<PluginValue>, String, Number, String) => Number */
  const whole = (o, k, max, what) => {
    const w = field(o, k);
    if (w.kind === "none") return 0;
    if (w.kind !== "number" || !Number.isInteger(w.value) || w.value < 0 || w.value > max) return bad(`${what}'s ${k} is not a whole number up to ${max}`);
    return w.value;
  };
  /** const text: (Dict<PluginValue>, String, String) => String */
  const text = (o, k, what) => {
    const w = field(o, k);
    if (w.kind === "none") return "";
    if (w.kind !== "string") return bad(`${what}'s ${k} is not a string`);
    return w.value;
  };
  /** const oneOf: (PluginValueView, String[], String) => String */
  const oneOf = (w, names, what) => (w.kind === "string" && names.includes(w.value) ? w.value : bad(`${what} is not one of ${names.join(", ")}`));
  /** const list: (Dict<PluginValue>, String) => PluginValue[] */
  const list = (o, k) => {
    const w = field(o, k);
    if (w.kind === "none") return [];
    if (w.kind !== "list") return bad(`${k} is not a list`);
    return w.items;
  };
  /** const range: (PluginValue, String[], String) => Range */
  const range = (r, keys, what) => {
    const o = fieldsOf(r, what, "a range");
    only(o, keys, what);
    for (const k of ["start", "end"]) if (field(o, k).kind === "none") bad(`${what} has no ${k}`);
    return { start: whole(o, "start", 0xffffffff, what), end: whole(o, "end", 0xffffffff, what) };
  };
  // A colour as the editor takes one (`TokenColor`): a name or theme
  // key, or [r, g, b].
  /** const colour: (Dict<PluginValue>, String, String) => Color | Null */
  const colour = (o, k, what) => {
    const w = field(o, k);
    if (w.kind === "none") return null;
    if (w.kind === "string") return w.value;
    const rgb = w.kind === "list" ? w.items.map(viewOf) : [];
    if (rgb.length !== 3) return bad(`${what}'s ${k} is not a colour`);
    return rgb.map((c) => (c.kind === "number" && Number.isInteger(c.value) && c.value >= 0 && c.value <= 255 ? c.value : bad(`${what}'s ${k} is not a colour`)));
  };
  /** const flag: (Dict<PluginValue>, String, String) => Boolean */
  const flag = (o, k, what) => {
    const w = field(o, k);
    if (w.kind === "none") return false;
    return w.kind === "boolean" ? w.value : bad(`${what}'s ${k} is not a boolean`);
  };
  // A drawing's row: its text and its overlays (`VirtualLineTextOverlay`).
  /** const drawnRow: (PluginValue) => DrawnRow */
  const drawnRow = (r) => {
    const ro = fieldsOf(r, "a drawing's row", "a DocumentDrawingRow");
    only(ro, ["text", "overlays"], "a drawing's row");
    if (field(ro, "text").kind === "none") bad("a drawing's row has no text");
    const overlays = list(ro, "overlays").map((x) => {
      const xo = fieldsOf(x, "an overlay", "a VirtualLineTextOverlay");
      for (const k of ["start", "end"]) if (field(xo, k).kind === "none") bad(`an overlay has no ${k}`);
      /** const ov: TextOverlay */
      const ov = { start: whole(xo, "start", 0xffffffff, "an overlay"), end: whole(xo, "end", 0xffffffff, "an overlay"), fg: colour(xo, "fg", "an overlay"), bg: colour(xo, "bg", "an overlay"), bold: flag(xo, "bold", "an overlay"), italic: flag(xo, "italic", "an overlay"), underline: flag(xo, "underline", "an overlay"), strikethrough: null, extendToLineEnd: null, reversed: null, url: null };
      return ov;
    });
    return { text: text(ro, "text", "a drawing's row"), parts: partsOf(overlays) };
  };
  // A drawing, or a check's report (`what`: which, as said in an error).
  /** const drawingOf: (PluginValueView, String) => DocDrawing[] */
  const drawingOf = (w, what) => {
    if (w.kind === "none") return [];
    const d = w.kind === "object" ? w.fields : bad(`${what} is not a DocumentDrawing`);
    only(d, ["title", "rows"], what);
    for (const k of ["title", "rows"]) if (field(d, k).kind === "none") bad(`${what} has no ${k}`);
    return [{ title: text(d, "title", what), rows: list(d, "rows").map(drawnRow) }];
  };
  const o = fieldsOf(line, "the line", "a DocumentLine");
  only(o, DOC_FIELDS, "the line");
  const continues = field(o, "continues");
  if (continues.kind !== "none" && continues.kind !== "boolean") bad("the line's continues is not a boolean");
  const underlines = field(o, "underlines");
  const row = field(o, "row");
  return {
    kind: oneOf(field(o, "kind"), DOC_KINDS, "the line's kind"),
    continues: continues.kind === "boolean" && continues.value,
    level: whole(o, "level", 0xff, "the line"),
    depth: whole(o, "depth", 0xffffffff, "the line"),
    indent: whole(o, "indent", 0xffffffff, "the line"),
    underlines: underlines.kind === "none" ? 0 : underlines.kind === "number" && (underlines.value === 1 || underlines.value === 2) ? underlines.value : bad("the line's underlines is not one of 1, 2"),
    marker: text(o, "marker", "the line"),
    lang: text(o, "lang", "the line"),
    row: row.kind === "none" ? "" : oneOf(row, DOC_ROWS, "the line's row"),
    align: list(o, "align").map((a) => { const w = viewOf(a); return w.kind === "none" ? null : oneOf(w, DOC_ALIGNS, "an alignment"); }),
    cells: list(o, "cells").map((c) => range(c, ["start", "end"], "a cell")),
    markup: list(o, "markup").map((m) => ({ ...range(m, ["start", "end", "text"], "a markup range"), text: text(fieldsOf(m, "a markup range", "a range"), "text", "a markup range") })),
    src: text(o, "src", "the line"),
    alt: text(o, "alt", "the line"),
    drawing: drawingOf(field(o, "drawing"), "the line's drawing"),
    report: drawingOf(field(o, "report"), "the line's report"),
  };
}

// A buffer group's layout as a plugin gives it (`createBufferGroup`: the
// editor's layout JSON, or that JSON as a string): splits of panels, each
// panel named, scrollable or of fixed height, showing a file or a buffer
// (or a buffer of the group's own).
/** function groupLayoutOf(v: PluginValue) => GroupLayout */
function groupLayoutOf(v) {
  const given = viewOf(v);
  const n = given.kind === "string" ? viewOf(parsed(given.value)) : given;
  if (n.kind !== "object") throw new Error("createBufferGroup: a layout node is not an object");
  const o = n.fields;
  /** const field: (String) => PluginValueView */
  const field = (k) => { const x = o[k]; return x === undefined ? { kind: "none" } : viewOf(x); };
  const type = field("type");
  const t = type.kind === "string" ? type.value : "";
  if (t === "split") {
    const direction = field("direction"), ratio = field("ratio");
    /** const child: (String) => GroupLayout */
    const child = (k) => { const x = o[k]; if (x === undefined) throw new Error(`createBufferGroup: a split has no ${k}`); return groupLayoutOf(x); };
    return { type: "split", direction: direction.kind === "string" && direction.value === "h" ? "h" : "v", ratio: ratio.kind === "number" ? ratio.value : 0.5, first: child("first"), second: child("second") };
  }
  if (t !== "scrollable" && t !== "fixed") throw new Error(`createBufferGroup: no layout node of type ${type.kind === "string" ? type.value : type.kind}`);
  const id = field("id"), bufferId = field("bufferId"), path = field("path"), height = field("height");
  if (id.kind !== "string") throw new Error("createBufferGroup: a panel has no id");
  /** const panel: GroupPanel */
  const panel = { id: id.value, bufferId: bufferId.kind === "number" ? bufferId.value : null, path: path.kind === "string" ? path.value : null };
  return t === "fixed" ? { type: "fixed", panel, height: height.kind === "number" ? Math.max(1, height.value | 0) : 1 } : { type: "scrollable", panel };
}


// A line offered to the plugins (`lines_changed`): its number, bytes and
// text, and its roles where the syntax knows them.
/** function lineInfo(
 *   line_number: Number,
 *   byte_start: Number,
 *   byte_end: Number,
 *   content: String,
 *   r: LineRoles,
 * ) => LineInfo */
function lineInfo(line_number, byte_start, byte_end, content, r) {
  if (r.kind === "unknown") return { line_number, byte_start, byte_end, content, region: undefined, table: undefined };
  const t = r.table;
  /** const region: RegionPart? */
  const region = r.region === "none" ? undefined : r.region;
  /** const table: {role: TableRole, first_row: Boolean, last: Boolean}? */
  const table = t === null ? undefined : { role: t.role, first_row: t.firstRow, last: t.last };
  return { line_number, byte_start, byte_end, content, region, table };
}

// `f`, a call of `plugin`'s (`what`) the editor answers at once and this
// client asks the server, made in order with the commands still being
// applied (`EditorPlugins.apply`): its answer.
/** function inOrder<R>(
 *   plugins: EditorPlugins,
 *   plugin: String,
 *   what: String,
 *   f: () => Promise<R>,
 * ) => Promise<R> */
function inOrder(plugins, plugin, what, f) {
  const answer = plugins.busy === 0 ? f() : plugins.tail.then(f);
  plugins.apply(plugin, what, () => answer.then(() => undefined));
  return answer;
}
// As `inOrder`, `f` given the window shown as the plugin made the call:
// what it asks is of that window's workspace, whichever is shown once it
// is made.
/** function inOrderIn<R>(
 *   plugins: EditorPlugins,
 *   plugin: String,
 *   what: String,
 *   f: (WindowId) => Promise<R>,
 * ) => Promise<R> */
function inOrderIn(plugins, plugin, what, f) {
  const win = windowOf(plugins.editor);
  return inOrder(plugins, plugin, what, () => f(win));
}

// A plugin's value that is an object's fields (none given: no fields;
// another value: `what` is refused).
/** function fieldsOf(v: PluginValue | Undefined, what: String) => Dict<PluginValue> */
function fieldsOf(v, what) {
  // (Left out: an optional argument the plugin did not pass.)
  if (v === undefined) return {};
  const w = viewOf(v);
  if (w.kind === "none") return {};
  if (w.kind !== "object") throw new Error(`${what} are not an object`);
  return w.fields;
}
// Field `k` of a plugin's object, as what it is.
/** function fieldOf(o: Dict<PluginValue>, k: String) => PluginValueView */
function fieldOf(o, k) {
  const v = o[k];
  return v === undefined ? { kind: "none" } : viewOf(v);
}
// `addMenuItem`'s options read as the editor reads them
// (`AddMenuItemOptions::into_command`): a row of menu `menu` (in its
// submenu `submenu`, when it names one) labelled `label`, running `action` (the plugin's handler of that name, else the
// editor's action: none when this client has no command for it). Placed
// after the row `after` names (by its action or its label), or, with no
// `after`, before the one `before` names; at the end when that names
// none. Checked while the editor's menu context key `checkbox` is on,
// enabled while `when` is (`context`: a key's value, none when this
// client has none, which is refused).
/** function menuItemOf(
 *   opts: PluginValue,
 *   pluginActions: Map<String, String>,
 *   context: (String) => Boolean[],
 * ) => {menu: String, submenu: String[], row: MenuRow, next: MenuPlace[]}[] */
export function menuItemOf(opts, pluginActions, context) {
  const o = fieldsOf(opts, "addMenuItem: its options");
  const menu = fieldOf(o, "menu"), label = fieldOf(o, "label"), act = fieldOf(o, "action");
  if (menu.kind !== "string" || label.kind !== "string" || act.kind !== "string") throw new TypeError("addMenuItem: `menu`, `label` and `action` are strings");
  /** const optional: (String) => String[] */
  const optional = (k) => {
    const f = fieldOf(o, k);
    if (f.kind === "none") return [];
    if (f.kind !== "string") throw new TypeError(`addMenuItem: \`${k}\` is a string`);
    return [f.value];
  };
  /** const contextKey: (String) => String | Null */
  const contextKey = (k) => {
    for (const name of optional(k)) {
      if (context(name).length === 0) throw new Error(`addMenuItem: \`${k}\` names the editor's menu context key "${name}", which this client has no value for (a plugin's own key is known once it sets it: setContext)`);
      return name;
    }
    return null;
  };
  const checkbox = contextKey("checkbox"), when = contextKey("when");
  const commandsOf = (action) => commandOf({ keys: "", action, args: {} }, pluginActions);
  /** const place: (String, Boolean) => MenuPlace[] */
  const place = (k, after) => optional(k).map((name) => ({ after, name, commands: commandsOf(name) }));
  const next = [...place("after", true), ...place("before", false)].slice(0, 1);
  const inside = optional("submenu");
  return commandsOf(act.value).slice(0, 1).map((id) => ({ menu: menu.value, submenu: inside, row: pluginRow(id, label.value, checkbox, when), next }));
}

function logged(plugin, what, e) { console.error(`plugin ${plugin}: ${what}: ${failure(e)}`); }

// A plugin's handle on a command started (`started`), as the editor gives
// it (`runOnTarget`, `spawnHostProcess`), process `id` to the plugin: its
// result, in the shape `as` makes of it, is never rejected — a command
// that could not be started (refused: a restricted workspace, say) has
// code -1 and the reason in `stderr`, as one killed before it exited has
// -1. Its `id` is the plugin's for it (`isProcessRunning`, `killProcess`),
// and `done` is called when it has ended. (Its output is not heard as it
// comes, so no event names the id.)
function commandHandle(started, as, id, done) {
  const result = (async () => {
    try {
      const r = await (await started).result;
      return as({ code: r.code ?? -1, stdout: r.stdout, stderr: r.stderr });
    } catch (e) {
      return as({ code: -1, stdout: "", stderr: failure(e) });
    } finally {
      done();
    }
  })();
  return {
    result,
    processId: id,
    kill: async () => (await started).kill(),
    // (`result` never rejects, so a rejection handler is never called.)
    then: (ok, _failed) => result.then(ok),
  };
}

// What the plugins ask of the editor they run in (main.js): its buffers,
// splits, groups and tabs; opening, showing and closing them; its status
// bar, commands and modes; processes and watches; and the parts they draw
// in (the prompt, the widget panels) or read (the unsaved marks).
// A plugin's prompt while it is open (`startPrompt`): its type (what its
// hooks name), the suggestions it gave and their rows, the prompt the
// palette shows, its toolbar (`setPromptToolbar`), and whether the input
// follows the selected suggestion (`setPromptInputSync`).
/** type PluginPrompt = {
 *   type: String,
 *   suggestions: PromptSuggestion[],
 *   items: PaletteItem[],
 *   spec: PromptSpec,
 *   toolbar: PluginPanel[],
 *   sync: Boolean,
 * } */

/** type PluginsEditor = {
 *   windowId: () => WindowId,
 *   showWindow: (WindowId) => Promise<Undefined>,
 *   closeWorkspace: (WindowId) => Promise<Undefined>,
 *   chooseWindow: () => Promise<WindowId>,
 *   announceActive: () => Undefined,
 *   authorityLabel: () => String,
 *   terminalsRunElsewhere: () => Boolean,
 *   trustLevel: (String | Null) => String,
 *   trustChosen: (String | Null) => Boolean,
 *   askToRun: (WindowId, String, String | Null) => Promise<Undefined>,
 *   workspaces: () => WorkspaceEntry[],
 *   workspaceOpened: (WorkspaceEntry) => Undefined,
 *   runInTerminal: (String | Null, String | Null, String | Null) => Promise<Number>,
 *   root: () => String,
 *   editorConfig: () => EditorConfig,
 *   themeKey: () => String,
 *   useConfig: (EditorConfig) => Undefined,
 *   fileLaunch: () => Boolean,
 *   attachLaunch: () => Boolean,
 *   keyLabelIn: (String, String) => String | Null,
 *   pluginAction: (String, String) => Undefined,
 *   pluginActions: () => Map<String, String>,
 *   indentationOf: (Buffer) => Indentation,
 *   published: () => Map<String, PublishedDiagnostic[]>,
 *   metrics: () => {cw: Number, lh: Number},
 *   areaBox: () => DOMRect,
 *   wasm: Wasm,
 *   host: Host,
 *   prompt: Palette,
 *   runtime: WidgetRuntime,
 *   composites: Composites,
 *   languageOfName: (Buffer, String) => Undefined,
 *   setPanelShown: (Group, Pane, Boolean) => Boolean,
 *   sections: Sections,
 *   floats: Floats,
 *   addMenuRow: (String, String[], MenuRow, MenuPlace[]) => Boolean,
 *   menuContext: (String) => Boolean[],
 *   unsavedRanges: (Number) => Range[],
 *   buffer: (Number) => Buffer?,
 *   buffers: () => Buffer[],
 *   activePane: () => Pane,
 *   panes: () => Pane[],
 *   paneById: (Number) => Pane[],
 *   view: () => View | Null,
 *   viewsOf: (Buffer) => View[],
 *   tabHost: (Pane) => Pane,
 *   modeOf: (Pane, Buffer) => String | Null,
 *   groupById: (Number) => Group[],
 *   renderBuffer: (Number) => Undefined,
 *   renderAll: () => Undefined,
 *   updateStatus: () => Undefined,
 *   setStatus: (String) => Undefined,
 *   showNotice: (Notice) => Undefined,
 *   closeNotice: (String) => Undefined,
 *   explorerSlotsChanged: () => Undefined,
 *   report: (String) => Undefined,
 *   statusItem: (String) => StatusItem,
 *   focusPane: (Pane) => Undefined,
 *   moveTo: (View, Number, {center: Boolean, extend: Boolean, history: Boolean}) => Promise<Undefined>,
 *   applyEdit: (Buffer, Op[]) => Undefined,
 *   saveBuffer: (Buffer, Boolean) => Promise<Undefined>,
 *   syntaxOf: (Buffer) => LineSyntax,
 *   highlightsOf: (Buffer, Number, Number) => Promise<SyntaxRuns>,
 *   themeKey: () => String,
 *   terminalText: (Number) => {lines: String[], styled: String[], palette: [Number, Number, Number][]}[],
 *   wantColours: (Buffer, Number, Number) => Undefined,
 *   setSyntaxRegions: (Buffer, SyntaxRegion[]) => Promise<RegionStatus[]>,
 *   loadFile: (WindowId, String) => Promise<Buffer>,
 *   openFile: (String, OpenOptions) => Promise<View[]>,
 *   openFileIn: (Pane[], String, OpenOptions) => Promise<View[]>,
 *   createVirtual: (WindowId, VirtualOptions) => Buffer,
 *   showBufferIn: (Pane, Buffer, String, {preview: Boolean | Null, focus: Boolean}) => View[],
 *   splitAt: (Pane[], String, Number, Boolean, Buffer[]) => Pane,
 *   linkScroll: (Pane, Pane, () => Number[][]) => () => Undefined,
 *   createGroup: (String, String, GroupLayout, Map<String, Buffer>, Buffer[]) => Group,
 *   showGroup: (Group) => Undefined,
 *   closeGroup: (Group) => Boolean,
 *   closeTab: (Pane, View) => Promise<Boolean>,
 *   closePane: (Pane) => Promise<Undefined>,
 *   dropIfUnshown: (Buffer) => Undefined,
 *   run: (String, CommandArg) => Promise<Undefined>,
 *   addCommand: (String, Command) => Undefined,
 *   removeCommand: (String) => Undefined,
 *   bufferOfDoc: (WindowId, Number) => Buffer[],
 *   distributeSplitsEvenly: () => Undefined,
 *   setModeKeys: (String, ModeKey[]) => Undefined,
 *   setReadOnly: (String, Boolean) => Undefined,
 *   startProcess: (WindowId, String, String[], {cwd: String}, String[]) => Promise<HostProcess>,
 *   startHostProcess: (WindowId, String, String[], String[]) => Promise<HostProcess>,
 *   startPipe: (WindowId, String, String[], String[], Boolean, (String, String) => Undefined) => Promise<PipeHandle>,
 *   watch: (WindowId, String, (String) => Undefined) => Promise<() => Undefined>,
 * } */

export class EditorPlugins {
  constructor(editor) {
    /** this.editor: PluginsEditor */
    this.editor = editor;
    // name -> the plugin's scope (its globals, `globalThis` to it).
    this.scopes = new Map();
    // hook -> [{plugin, name}], in the order they were added.
    this.hooks = new Map();
    // A command's id by its plugin and name (`plugin \0 name`), for
    // `unregisterCommand`.
    /** this.commandIds: Map<String, String> */
    this.commandIds = new Map();
    // The project searches started (`beginSearch`), by id, until drained.
    /** this.searches: Map<Number, SearchFound> */
    this.searches = new Map();
    this.lastSearch = 0;
    // A status bar element's value for each buffer: token -> buffer id -> text.
    this.statusValues = new Map();
    // watch handle -> {plugin, path, stop}.
    this.watched = new Map();
    this.nextWatch = 1;
    // The diff baselines the server holds for the plugins, by the id the
    // plugins know them by (this page's own: each workspace numbers its
    // own from 1): the workspace's id for it, the workspace, and the
    // buffer it is of (released with the buffer, as the editor releases
    // them).
    /** this.baselines: Map<Number, HeldBaseline> */
    this.baselines = new Map();
    this.lastBaseline = 0;
    // Each buffer's view state (`setViewState`), shared by the plugins:
    // buffer id -> key -> value.
    this.viewState = new Map();
    // The prompt a plugin opened (`startPrompt`) while it is open: its type,
    // the suggestions it gave and their rows.
    /** this.prompt: PluginPrompt | Null */
    this.prompt = null;
    // Each plugin's timers (`setTimeout`, `setInterval`): id -> {plugin, stop}.
    this.timers = new Map();
    this.nextTimer = 1;
    // A browse's preview (`previewFileInSplit`): its split and what that
    // showed before it (to go back to when it is dismissed).
    /** this.previewing: {pane: Pane, before: View[]} | Null */
    this.previewing = null;
    // Each mode's single keys' labels, by the command bound
    // (`getKeybindingLabel(command, mode)`, as the editor gives them).
    /** this.modeLabels: Map<String, Map<String, String>> */
    this.modeLabels = new Map();
    // The plugins' panels (`createVirtualBufferInSplit`'s `panelId`):
    // panel id -> its buffer's id.
    /** this.panelIds: Map<String, Number> */
    this.panelIds = new Map();
    // The contexts the plugins set (`setContext`): a command registered
    // in one is listed while it is set, or while the focused buffer's mode
    // is of its name, as the editor lists it.
    /** this.contexts: Set<String> */
    this.contexts = new Set();
    // Every context a plugin has set, on or off: a key of the plugin's own,
    // which its menu rows may read (`addMenuItem`'s `checkbox` and `when`),
    // as the editor reads a plugin's contexts beside its own keys.
    /** this.ownContexts: Set<String> */
    this.ownContexts = new Set();
    // The editor's data folder (`getDataDir`) and the user's home folder
    // (`getHomeDir`), from the server.
    this.dataDir = "";
    // The locale the plugins' strings are in, as the server gave them.
    this.locale = "en";
    // The themes the plugins read (`getThemeData`), by name, as the server
    // gave them (as JSON: each read is a copy of its own, which the plugin
    // may change), and each one being asked for.
    /** this.themes: Map<String, String> */
    this.themes = new Map();
    /** this.themeAsks: Map<String, Promise<String | Null>> */
    this.themeAsks = new Map();
    // When each theme the server had no answer for was last asked for (ms),
    // so one that can't be read is not asked for again at every read.
    /** this.themeMisses: Map<String, Number> */
    this.themeMisses = new Map();
    this.homeDir = "";
    // The plugins' namespaced state (`stateGet`): namespace -> key ->
    // value, read from the server as the plugins load and written back as
    // it is set.
    /** this.pluginState: Map<String, Map<String, String>> */
    this.pluginState = new Map();
    // The plugins' scroll-sync groups (`createScrollSyncGroup`): id ->
    // their anchors (pairs of lines, left then right) and their link's undo.
    /** this.syncGroups: Map<Number, {anchors: Number[][], unlink: () => Undefined}> */
    this.syncGroups = new Map();
    // The APIs the plugins export (`exportPluginApi`): name -> the object.
    /** this.pluginApis: Map<String, PluginValue> */
    this.pluginApis = new Map();
    // The plugins' window state (`getWindowState`): window -> plugin ->
    // key -> value, read from the server as the plugins load in a window
    // (the first time it is shown) and written back as it is set; why the
    // server keeps none, when it refuses to.
    /** this.windowState: Map<WindowId, Map<String, Map<String, PluginValue>>> */
    this.windowState = new Map();
    /** this.windowStateRefused: String | Null */
    this.windowStateRefused = null;
    // The plugins' commands still being applied (a file being opened):
    // how many, and the promise of the last, after which the next runs.
    this.busy = 0;
    /** this.tail: Promise<Undefined> */
    this.tail = Promise.resolve(undefined);
    // Each split's viewport as last told (`viewport_changed`): split id ->
    // its buffer, top byte and size, as a key.
    /** this.viewports: Map<Number, String> */
    this.viewports = new Map();
    // The lines each buffer's plugins have been offered (`lines_changed`),
    // as "start:end" byte ranges, moved through edits as the editor moves
    // them; and the buffers whose offer waits for their lines' roles.
    /** this.seen: Map<Number, Set<String>> */
    this.seen = new Map();
    // Of those, the ones offered in a batch its handlers have not had yet.
    /** this.offering: Map<Number, Set<String>> */
    this.offering = new Map();
    /** this.awaitingRoles: Set<Number> */
    this.awaitingRoles = new Set();
    // The plugins' global state (`getGlobalState`), read from the server as
    // they load and written back as it is set.
    /** this.globalState: Map<String, Map<String, PluginValue>> */
    this.globalState = new Map();
    // The latest release's notes (`releaseNotes`), read as the plugins
    // load (none: this build has none).
    /** this.releaseNotes: ReleaseNotes | Null */
    this.releaseNotes = null;
    // Pictures programs drew (`captureProgramImage`), by handle, the least
    // recently used first; past PROGRAM_IMAGES the oldest go, as the
    // editor's do. A placed one stays shown (its placement holds its URL).
    /** this.programImages: Map<Number, ProgramImage> */
    this.programImages = new Map();
    this.nextImage = 0;
    // The plugins' background processes (`spawnBackgroundProcess`), by the
    // id this client gave each (the plugin has it at once, before the
    // server answers): the window it was started in (it is stopped with
    // that window), its pipe once started, and the writes to its input, in
    // order.
    // A plugin's processes still running, by the id it has for them: their
    // window, how each is killed, how text is written to its standard input
    // (none: a command, whose input is not piped), and the writes queued.
    /** this.processes: Map<Number, {window: WindowId, kill: () => Promise<Boolean>, write: ((String) => Promise<Undefined>)[], writes: Promise<Undefined>}> */
    this.processes = new Map();
    this.nextProcess = 1;
    // The buffers whose cursor's line carries a plugin's overlay
    // (`setCursorLineOverlay`): buffer id -> its style.
    /** this.cursorLines: Map<Number, Style> */
    this.cursorLines = new Map();
    // The buffers numbered as diff streams (`setBufferDiffGutter`).
    /** this.diffGutters: Set<Number> */
    this.diffGutters = new Set();
    // The plugins' staging directories (`scratchCreate`): token -> path.
    /** this.scratch: Map<String, String> */
    this.scratch = new Map();
    // Each composite's lines whose colours were asked for: composite id ->
    // "pane:line".
    /** this.coloursAsked: Map<Number, Set<String>> */
    this.coloursAsked = new Map();
    // The windows being prepared (`createPreparingWindow`), by id.
    /** this.preparing: Map<WindowId, Preparing> */
    this.preparing = new Map();
    // The window the plugins put in front when it is not the one this page
    // shows (a list of at most one): the page shows it once the plugins'
    // work in flight is done (`move`), as the editor's switch takes effect
    // between its plugins' commands.
    /** this.front: WindowId[] */
    this.front = [];
    // The plugins' calls whose answers are still to come: work in flight
    // the page waits for before it moves. A timer is not work: it is
    // scheduled, and the page does not wait for it.
    this.inFlight = 0;
    /** this.moveTimer: Number[] */
    this.moveTimer = [];
    this.moving = false;
    // The window this page shows, closed by its plugins while the page
    // switches to another: closed once it is not shown (its plugins' work
    // runs there until then). A list of at most one.
    /** this.closeOnLeave: WindowId[] */
    this.closeOnLeave = [];
    // Whether the dock opens at this launch (`plugins.list`), until a
    // panel is mounted there or the plugins are ready without one.
    this.dockReserved = false;
    // A remote workspace being opened (`attachRemoteAgent`), until it is,
    // or is cancelled: its count, so a late answer to a cancelled one is
    // closed.
    this.attaching = 0;
    /** this.cycleOrder: WindowId[] */
    this.cycleOrder = [];
    // When the plugins last heard the user did something (`interacted`).
    this.interactedAt = -INTERACTION_EVERY;
  }

  // ---------------------------------------------------------- windows

  // The window in front for the plugins: the one they put there, else the
  // one this page shows.
  /** method activeWindow() => WindowId */
  activeWindow() { return this.front.at(0) ?? windowOf(this.editor); }

  // An API the page offers the plugins under `name` (`getPluginApi`), as
  // a plugin's export is: the Orchestrator's dock finds the page's
  // workspace gallery this way, and offers it where the page has one.
  /** method offerApi(name: String, api: {open: () => Undefined}) => Undefined */
  offerApi(name, api) { this.pluginApis.set(name, hostApi(api)); }

  // Put window `id` in front (`setActiveWindow`): the page shows it once
  // the plugins' work in flight is done; back to the one shown, it stays.
  /** method setFront(id: WindowId) => Boolean */
  setFront(id) {
    if (!windowsOf(this.editor, this.preparing).some((w) => w.id === id)) return false;
    this.front = windowOf(this.editor) === id ? [] : [id];
    this.scheduleMove();
    return true;
  }

  // A plugin's call answered later counted as work in flight (`tracked`),
  // until it is answered.
  /** method started() => Undefined */
  started() { this.inFlight++; }
  /** method answered() => Undefined */
  answered() { this.inFlight--; this.scheduleMove(); }

  /** method scheduleMove() => Undefined */
  scheduleMove() {
    if (this.front.length === 0 || this.moveTimer.length > 0) return;
    this.moveTimer = [setTimeout(() => { this.moveTimer = []; this.move().catch((e) => { this.editor.report(`switching workspaces: ${failure(e)}`); }); }, 0)];
  }

  // Show the window in front, when there is one and nothing is in flight,
  // in place of the one shown (the page stays: App `show`), as the
  // editor's window switch: its plugins' state of the window read the
  // first time, then they hear the switch (`active_window_changed`) and
  // the buffer now active. The workspace closed meanwhile closes now.
  /** method move() => Promise<Undefined> */
  async move() {
    const to = this.front.at(0) ?? null;
    if (to === null || this.moving || this.preparing.has(to) || this.inFlight > 0 || this.busy > 0) return;
    this.moving = true;
    const from = windowOf(this.editor);
    try {
      await this.loadWindowState(to);
      await this.editor.showWindow(to);
    } finally {
      this.moving = false;
    }
    if (this.front.at(0) === to) this.front = [];
    this.fire({ hook: "active_window_changed", args: { previous_id: from, active_id: to } });
    // A section about the window left goes from the screen.
    this.editor.sections.activated();
    this.editor.announceActive();
    const closing = this.closeOnLeave;
    this.closeOnLeave = [];
    for (const id of closing) await this.editor.closeWorkspace(id).catch((e) => { this.editor.report(`closing workspace ${id}: ${failure(e)}`); });
    // Put in front meanwhile: shown next.
    this.scheduleMove();
  }

  // The workspace this page shows was closed (not by its plugins, which
  // switch away first): another is shown in its place — the first left,
  // else the home folder, opened (as the page starts: Workspaces
  // `choose`).
  /** method viewedClosed() => Promise<Undefined> */
  async viewedClosed() {
    if (this.front.length > 0) return;
    this.front = [await this.editor.chooseWindow()];
    this.scheduleMove();
  }

  // The user changed a buffer or typed into a terminal: the plugins hear
  // it (`window_interaction`), as the editor tells them, at most once in
  // `INTERACTION_EVERY`.
  /** method interacted() => Undefined */
  interacted() {
    const now = Date.now();
    if (now - this.interactedAt < INTERACTION_EVERY) return;
    this.interactedAt = now;
    this.fire({ hook: "window_interaction", args: { window_id: windowOf(this.editor) } });
  }

  // A command a plugin started in window `win` (`started`) kept among its
  // processes until it ends (`done`): `isProcessRunning` and `killProcess`
  // know it by its id, as the editor's do (its handle: `commandHandle`).
  /** method command(
   *   win: WindowId,
   *   started: Promise<HostProcess>,
   * ) => {id: Number, done: () => Undefined} */
  command(win, started) {
    const id = this.nextProcess++;
    this.processes.set(id, { window: win, kill: async () => (await started).kill(), write: [], writes: Promise.resolve(undefined) });
    return { id, done: () => { this.processes.delete(id); } };
  }

  // Background process `pid` (`spawnBackgroundProcess`) stopped: whether
  // it was still running.
  /** method killProcess(pid: Number) => Promise<Boolean> */
  async killProcess(pid) {
    const p = this.processes.get(pid);
    if (p === undefined) return false;
    this.processes.delete(pid);
    try { return await p.kill(); } catch { return false; }
  }

  // The shown window's trust changed: the plugins hear its level
  // (`trust_changed`).
  /** method trustChanged(level: String) => Undefined */
  trustChanged(level) { this.fire({ hook: "trust_changed", args: { level } }); }

  // A server event the plugins hear: as the editor's windows come
  // (`window_created`), then the event itself. (One goes with its
  // buffers, `windowDropped`, once the page lets it go.)
  /** method serverEvent(ev: ServerEvent) => Undefined */
  serverEvent(ev) {
    if (ev.ev === "workspace.added") this.fire({ hook: "window_created", args: { id: ev.workspace.id, label: ev.workspace.name, root: ev.workspace.root } });
    this.fire({ hook: "workspace_server_event", args: { event: ev } });
  }

  // Window `id` let go of, its workspace closed (the one shown once the
  // page has switched away from it), with `buffers`, its buffers (none for
  // a workspace this page never showed): each is told to the plugins as
  // closed (`buffer_closed`) and what they kept of it goes, then the
  // window is (`window_closed`), as the editor tells of a window it
  // closes. Its baselines went with the workspace on the server: forgotten
  // here, not released.
  /** method windowDropped(id: WindowId, buffers: Buffer[]) => Undefined */
  windowDropped(id, buffers) {
    // Its background processes stop with it.
    for (const [pid, p] of [...this.processes]) if (p.window === id) void this.killProcess(pid);
    for (const [key, held] of [...this.baselines]) if (held.workspace === id) this.baselines.delete(key);
    for (const b of buffers) {
      this.fire(bufferClosed(b.id, filePath(b.origin).at(0) ?? "", id));
      this.forgetBuffer(b.id);
      this.editor.sections.bufferClosed(b.id);
    }
    this.windowState.delete(id);
    this.fire({ hook: "window_closed", args: { id } });
  }

  // `closeWindow`: the server closes the workspace; the one this page
  // shows, once the page has switched away from it (the editor refuses
  // the one in front).
  /** method closeWindow(plugin: String, id: WindowId) => Boolean */
  closeWindow(plugin, id) {
    if (this.preparing.delete(id)) {
      if (this.front.includes(id)) this.front = [];
      this.fire({ hook: "window_closed", args: { id } });
      return true;
    }
    if (id === this.activeWindow()) { logged(plugin, "closeWindow", new Error(`window ${id} is in front: switch away first`)); return false; }
    if (windowOf(this.editor) === id) { this.closeOnLeave = [id]; return true; }
    tracked(this, this.editor.closeWorkspace(id)).catch((e) => { logged(plugin, "closeWindow", e); });
    return true;
  }

  // A workspace opened with what a new window starts with: the agent
  // `command` runs in it (resumed later by `resume`), else the user's
  // shell; adopting preparing window `adopt` (a new workspace takes its
  // id: a folder open already is that workspace), and in front, as the
  // editor's new window is.
  /** method openWindow(
   *   spec: {
   *     root: String,
   *     label: String,
   *     host: HostSpec,
   *     command: String[],
   *     resume: String[],
   *     adopt: WindowId[],
   *   },
   * ) => Promise<{workspace: WorkspaceEntry, terminal: Number}> */
  async openWindow(spec) {
    const opened = await rpc("workspace.open", {
      root: spec.root, name: spec.label === "" ? null : spec.label, trusted: true, host: spec.host,
      agent: spec.command.length > 0 ? shLine(spec.command) : null,
      agent_resume: spec.resume.length > 0 ? shLine(spec.resume) : null,
      id: spec.adopt.at(0) ?? null,
    });
    const w = opened.workspace;
    for (const id of spec.adopt) this.preparing.delete(id);
    this.editor.workspaceOpened(w);
    const terminal = opened.agent ?? (await rpcIn(w.id, "term.open", {})).term;
    this.front = [w.id];
    this.scheduleMove();
    return { workspace: w, terminal };
  }


  // The editor's plugins this client runs, from the server, each run in
  // turn; one that fails is reported and the rest still run.
  async load() {
    const ed = this.editor;
    ed.host.onBuffer("buffer.closed", (b, _change) => { this.closed(b.id); });
    // A buffer's roles known: an offer that waited for them is made.
    ed.host.onBuffer("buffer.colours", (b, _change) => {
      if (this.awaitingRoles.delete(b.id)) ed.renderBuffer(b.id);
    });
    // The buffer that had the focus loses it before another has it.
    /** let focused: Number[] */
    let focused = [];
    ed.host.onBuffer("buffer.activated", (b, _change) => {
      for (const id of focused) if (id !== b.id) this.fire({ hook: "buffer_deactivated", args: { buffer_id: id } });
      focused = [b.id];
    });
    for (const [event, hookOf] of BUFFER_HOOKS) {
      ed.host.onBuffer(event, (b, _change) => {
        const path = found(ed.buffer(b.id)).flatMap((x) => filePath(x.origin)).at(0) ?? "";
        const e = hookOf({ buffer_id: b.id, path });
        this.fire(e);
        if (e.hook === "buffer_activated") this.showStatusValues();
      });
    }
    ed.host.onBuffer("buffer.closed", (b, _change) => {
      const path = found(ed.buffer(b.id)).flatMap((x) => filePath(x.origin)).at(0) ?? "";
      this.fire(bufferClosed(b.id, path, b.window));
    });
    // The sidebar's sections follow the active buffer (one about another
    // buffer is parked), and one about a buffer closed closes with it
    // (after its plugin heard `buffer_closed`, which may have taken it
    // out itself).
    ed.host.onBuffer("buffer.activated", (_b, _change) => { ed.sections.activated(); });
    ed.host.onBuffer("buffer.closed", (b, _change) => { ed.sections.bufferClosed(b.id); });
    // Where the keyboard is, as the editor tells its plugins when it moves
    // (`chrome_focus_changed`): a sidebar section, the explorer, a dock or
    // the editor.
    /** let chrome: String */
    let chrome = "editor::";
    document.addEventListener("focusin", (e) => {
      const at = e.target instanceof Element ? e.target : null;
      const section = at === null ? null : at.closest("[data-section-plugin]");
      const region = section !== null ? "section" : at !== null && at.closest("#sidebar") !== null ? "explorer" : at !== null && at.closest("#dock, #left-dock, #right-dock") !== null ? "dock" : "editor";
      const plugin = section === null ? null : section.getAttribute("data-section-plugin");
      const panel = section === null ? null : Number(section.getAttribute("data-section-panel"));
      const now = `${region}:${plugin ?? ""}:${panel ?? ""}`;
      if (now === chrome) return;
      chrome = now;
      this.fire({ hook: "chrome_focus_changed", args: { window_id: windowOf(ed), region, plugin, panel_id: panel } });
    });
    // Any change to a buffer's text, made here or by another client: the
    // lines offered move with it; one made here is told as the editor
    // tells its own edits (`after_insert`, `after_delete`), then
    // `buffer_modified` for every change.
    ed.host.onBuffer("buffer.changed", (b, change) => {
      for (const x of found(ed.buffer(b.id))) this.compositeSourceChanged(x);
      for (const op of change.ops) this.moveSeen(b.id, op);
      if (change.local) for (const op of change.ops) this.edited(b.id, op, change.gone);
      this.fire({ hook: "buffer_modified", args: { buffer_id: b.id, window_id: windowOf(this.editor) } });
    });
    window.addEventListener("focus", () => { this.fire({ hook: "focus_gained", args: {} }); });
    // The editor's `resize`: the window's size in cells.
    window.addEventListener("resize", () => {
      const { cw, lh } = ed.metrics();
      this.fire({ hook: "resize", args: { width: Math.floor(innerWidth / cw), height: Math.floor(innerHeight / lh) } });
    });
    // (As the configuration of the window shown first's folder enables
    // them, as the editor's are its active window's; that window's state
    // read for them.)
    const first = windowOf(ed);
    const { plugins, errors, data_dir, home_dir, dock_open, locale } = await rpcIn(first, "plugins.list", { file_launch: ed.fileLaunch() });
    this.dataDir = data_dir;
    this.locale = locale;
    // The theme shown, read now and whenever another is shown: a plugin
    // reads it at once.
    await this.themeData(ed.themeKey());
    ed.host.on("theme.changed", () => { void this.themeData(ed.themeKey()); });
    this.homeDir = home_dir;
    this.dockReserved = dock_open;
    for (const e of errors) ed.report(`plugins: ${e}`);
    await this.loadWindowState(first);
    // The plugins' global state, as the editor reads it from its data
    // folder when it starts.
    const { state: global } = await rpc("global_state.get", {});
    for (const [name, keys] of Object.entries(global)) this.globalState.set(name, new Map(Object.entries(keys)));
    // The plugins' namespaced state, as the editor's store holds it.
    const { state: owned } = await rpc("plugin_state.get", {});
    for (const [ns, keys] of Object.entries(owned)) this.pluginState.set(ns, new Map(Object.entries(keys)));
    // The release notes the editor was built with.
    const { notes } = await rpc("release.notes", {});
    this.releaseNotes = notes;
    for (const p of plugins) if (RUNS.has(p.name)) this.run(p);
    // The rest are the editor's but not run here yet (`RUNS`): said, so a
    // missing feature is not a mystery.
    const unrun = plugins.filter((p) => !RUNS.has(p.name)).map((p) => p.name);
    if (unrun.length > 0) console.info(`plugins this client does not run yet: ${unrun.join(", ")}`);
    this.fire({ hook: "plugins_loaded", args: {} });
    // The editor's `editor_initialized`, which it fires once its plugins
    // are loaded and it is made.
    this.fire({ hook: "editor_initialized", args: {} });
  }

  // A plugin's own context `name` (one it has set, on or off): whether it
  // is on; none for a name no plugin has set.
  /** method pluginContext(name: String) => Boolean[] */
  pluginContext(name) {
    return this.ownContexts.has(name) ? [this.contexts.has(name)] : [];
  }

  // Theme `name` as the server gives it, as JSON, asked of it once (null:
  // it has none of that name, or did not answer; asked again a while
  // later). Asked as the window's (`theme.get` in its workspace), so a
  // user skin's theme, which is read from the workspace's host, is found.
  /** method themeData(name: String) => Promise<String | Null> */
  themeData(name) {
    const had = this.themes.get(name);
    if (had !== undefined) return Promise.resolve(some(had));
    const asked = this.themeAsks.get(name);
    if (asked !== undefined) return asked;
    const missed = this.themeMisses.get(name);
    if (missed !== undefined && Date.now() - missed < THEME_RETRY_MS) return Promise.resolve(none());
    /** const ask: Promise<String | Null> */
    const ask = rpcIn(windowOf(this.editor), "theme.get", { key: name })
      .then((v) => { const text = JSON.stringify(v); this.themes.set(name, text); return some(text); })
      .catch((_e) => { this.themeMisses.set(name, Date.now()); return none(); })
      .finally(() => { this.themeAsks.delete(name); });
    this.themeAsks.set(name, ask);
    return ask;
  }

  // Window `id`'s plugin state, read the first time (as the editor's
  // window has it when it starts; a server that keeps no workspaces
  // refuses it).
  /** method loadWindowState(id: WindowId) => Promise<Undefined> */
  async loadWindowState(id) {
    if (this.windowState.has(id) || this.windowStateRefused !== null) return;
    try {
      const { state } = await rpcIn(id, "window_state.get", {});
      /** const held: Map<String, Map<String, PluginValue>> */
      const held = new Map();
      for (const [name, keys] of Object.entries(state)) held.set(name, new Map(Object.entries(keys)));
      this.windowState.set(id, held);
    } catch (e) {
      this.windowStateRefused = failure(e);
    }
  }

  // The workspace restored (its layout, the file the page names): the
  // editor's `ready`, which it fires once its window is restored.
  /** method ready() => Undefined */
  ready() {
    this.fire({ hook: "ready", args: {} });
    // A dock held open that nothing was mounted in is let go, as the
    // editor lets its column go once its plugins are ready.
    this.dockReserved = false;
  }

  // Run `f`, a command of `plugin`'s (`what`), in order with the commands
  // still being applied, as the editor applies a plugin's commands: at
  // once when none is, else after them. (`flush` waits for them all.)
  /** method apply(plugin: String, what: String, f: () => Promise<Undefined>) => Undefined */
  apply(plugin, what, f) {
    const r = this.busy === 0 ? f() : this.tail.then(f);
    this.busy++;
    this.tail = r.catch((e) => { logged(plugin, what, e); }).finally(() => { this.busy--; this.scheduleMove(); });
  }
  // A command that is done when it returns: at once when none is being
  // applied, else after them (as `apply`).
  /** method applyNow(plugin: String, what: String, f: () => Undefined) => Undefined */
  applyNow(plugin, what, f) {
    if (this.busy === 0) f();
    else this.apply(plugin, what, async () => { f(); });
  }

  // A project search's handle (`beginSearch`): its matches as the server
  // sends them (`searchFound`), each attributed to this client's buffer of
  // the document the server names (0: none here). `defaultMax` when the
  // options give none; `ended` runs once the search is done. (In the
  // window shown as it starts, or the buffer searched's: its matches are
  // of that window's documents, whichever is shown when they come.)
  /** method beginSearch(
   *   pattern: String,
   *   o: SearchOptions | Undefined,
   *   defaultMax: Number,
   *   ended: () => Undefined,
   * ) => SearchHandle */
  beginSearch(pattern, o, defaultMax, ended) {
    const ed = this.editor;
    const win = windowOf(ed);
    const id = ++this.lastSearch;
    /** const s: SearchFound */
    const s = { matches: [], seen: 0, done: false, truncated: false, error: null, ended };
    this.searches.set(id, s);
    /** const replica: (Number) => Replica */
    const replica = (bufferId) => {
      for (const b of found(ed.buffer(bufferId))) {
        for (const f of b.file) return f;
        throw new Error(`beginSearch: ${b.name} is not a file`);
      }
      throw new Error(`beginSearch: buffer ${bufferId} is not open`);
    };
    const bufferId = o?.bufferId ?? 0;
    const one = bufferId !== 0 ? [replica(bufferId)] : [];
    const source = bufferId !== 0 ? [] : found(ed.buffer(o?.sourceBufferId ?? 0)).flatMap((b) => b.file);
    const start = async () => {
      for (const f of [...one, ...source]) await whenSynced(f);
      await rpcIn(win, "search.begin", {
        search: id, pattern, fixed: o?.fixedString ?? true, case: o?.caseSensitive ?? true, whole: o?.wholeWords ?? false,
        max: o?.maxResults || defaultMax, glob: o?.fileGlob ?? "", doc: one.at(0)?.doc ?? null, source_doc: source.at(0)?.doc ?? null,
      });
    };
    start().catch((e) => { s.error = failure(e); s.done = true; s.ended(); });
    /** const take: () => SearchTakeResult */
    const take = () => {
      const matches = s.matches.splice(0).map((m) => ({ ...m, bufferId: m.bufferId === 0 ? 0 : ed.bufferOfDoc(win, m.bufferId).at(0)?.id ?? 0 }));
      if (s.done) this.searches.delete(id);
      return { matches, done: s.done, totalSeen: s.seen, truncated: s.truncated, error: s.error };
    };
    /** const cancel: () => Undefined */
    const cancel = () => {
      if (s.done) return;
      s.done = true;
      rpcIn(win, "search.cancel", { search: id }).catch((e) => { ed.report(`search: ${failure(e)}`); });
    };
    return { searchId: id, take, cancel };
  }
  // A search's matches from the server (`search.found`).
  /** method searchFound(ev: SearchFoundEvent) => Undefined */
  searchFound(ev) {
    for (const s of found(this.searches.get(ev.search))) {
      s.matches.push(...ev.matches);
      s.seen += ev.matches.length;
      if (ev.done) { s.done = true; s.truncated = ev.truncated; s.error = ev.error; s.ended(); }
    }
  }
  // Every match of `pattern` in buffer `b`'s document, as the server has
  // it once this client's edits are in: the editor's buffer search
  // (`search.begin` on that document), the first `max`.
  /** method searchBuffer(
   *   b: Buffer,
   *   pattern: String,
   *   o: SearchOptions,
   *   max: Number,
   * ) => Promise<SearchTakeResult> */
  searchBuffer(b, pattern, o, max) {
    return new Promise((resolve) => {
      /** let take: () => SearchTakeResult */
      let take = () => ({ matches: [], done: true, totalSeen: 0, truncated: false, error: null });
      let ended = false;
      const h = this.beginSearch(pattern, { ...o, bufferId: b.id, maxResults: max }, max, () => { ended = true; resolve(take()); });
      take = h.take;
      if (ended) resolve(take());
    });
  }
  // `replaceInFile`: the replace made in the file's buffer and saved; how
  // many matches it replaced, and in which buffer.
  /** method replaceInFile(
   *   path: String,
   *   matches: Number[][],
   *   replacement: String,
   *   bufferId: Number | Null,
   *   regex: ReplaceRegex | Null,
   * ) => Promise<ReplaceResult> */
  async replaceInFile(path, matches, replacement, bufferId, regex) {
    const ed = this.editor;
    if (matches.length === 0) return { replacements: 0, bufferId: 0 };
    const given = bufferId === null || bufferId === 0 ? [] : found(ed.buffer(bufferId));
    const b = given.at(0) ?? await ed.loadFile(windowOf(ed), path);
    if (b.readOnly) throw new Error(`${path} is read-only`);
    const f = b.file.at(0);
    if (f === undefined) throw new Error(`${b.name} is not a file`);
    await whenSynced(f);
    const version = f.version;
    // From the end backwards: each edit leaves the earlier offsets as
    // they were.
    const sorted = [...matches].sort((x, y) => y[0] - x[0]);
    const texts = regex === null ? sorted.map((_m) => replacement)
      : (await rpcIn(f.workspace, "doc.expand", { doc: f.doc, version, pattern: regex.pattern, case: regex.caseSensitive, whole: regex.wholeWords, matches: sorted, replacement })).texts;
    if (!synced(f) || f.version !== version) throw new Error(`${path} changed while its replacements were made: search again`);
    ed.applyEdit(b, sorted.flatMap((m, i) => [...(m[1] > 0 ? [delOp(m[0], m[1])] : []), ...(texts[i] !== "" ? [insOp(m[0], texts[i])] : [])]));
    await ed.saveBuffer(b, false);
    ed.dropIfUnshown(b);
    return { replacements: sorted.length, bufferId: b.id };
  }

  // A plugin's file-explorer entries given to the server (`send`, to the
  // window shown as the plugin gives them: its explorer's), in order with
  // its other commands, and the explorer drawn again with them.
  /** method explorerSlots(
   *   plugin: String,
   *   what: String,
   *   send: (WindowId) => Promise<{}>,
   * ) => Boolean */
  explorerSlots(plugin, what, send) {
    const win = windowOf(this.editor);
    this.apply(plugin, what, async () => {
      await send(win);
      this.editor.explorerSlotsChanged();
    });
    return true;
  }
  // The explorer changed a file or folder on disk (made, renamed, moved,
  // removed): the editor's `after_file_explorer_change`, with one path
  // it changed.
  /** method explorerChanged(path: String) => Undefined */
  explorerChanged(path) { this.fire({ hook: "after_file_explorer_change", args: { path } }); }

  // A change of this client's session over the configuration
  // (`config.set`: a plugin's `setSetting`; `config.declare`: a settings
  // field it declared), made by the server as the editor makes it in its
  // own, in the order asked: the configuration it answers, layered there,
  // is the one the plugins read from then on. A refusal is said by `failed`.
  /** method changeSession(
   *   answer: Promise<{config: EditorConfig}>,
   *   failed: (String) => Undefined,
   * ) => Undefined */
  changeSession(answer, failed) {
    answer.then((r) => { this.editor.useConfig(r.config); }).catch((e) => { failed(failure(e)); });
  }

  // Entry `key` of state namespace `ns` set to `value` (none: cleared),
  // here at once and by the server after; undone here if the server
  // refuses it (the editor's `false`).
  /** method writePluginState(
   *   plugin: String,
   *   ns: String,
   *   key: String,
   *   value: String | Null,
   * ) => Boolean */
  writePluginState(plugin, ns, key, value) {
    const was = found(this.pluginState.get(ns)).flatMap((m) => found(m.get(key))).at(0) ?? null;
    /** const put: (String | Null) => Undefined */
    const put = (v) => {
      const state = this.pluginState.get(ns) ?? new Map();
      if (v === null) state.delete(key); else state.set(key, v);
      if (state.size === 0) this.pluginState.delete(ns); else this.pluginState.set(ns, state);
    };
    put(value);
    rpc("plugin_state.set", { namespace: ns, key, value })
      .then((r) => { if (r.ok !== true) put(was); })
      .catch((e) => { put(was); logged(plugin, value === null ? "stateDelete" : "stateSet", e); });
    return true;
  }

  // Plugin `plugin`'s state `key` of the window shown (none: undefined).
  /** method readWindowState(plugin: String, key: String) => PluginValue | Undefined */
  readWindowState(plugin, key) {
    for (const why of listOf(this.windowStateRefused)) throw new Error(`getWindowState: ${why}`);
    return found(this.windowState.get(windowOf(this.editor))).flatMap((w) => found(w.get(plugin))).flatMap((m) => found(m.get(key))).at(0);
  }
  // Set plugin `plugin`'s window state `key` (null or undefined: delete
  // it), of the window shown or another (`windowId`: a workspace the
  // server holds): here at once for one whose state was read, and on the
  // server after.
  /** method writeWindowState(
   *   plugin: String,
   *   key: String,
   *   value: PluginValue,
   *   windowId: WindowId | Null,
   * ) => Boolean */
  writeWindowState(plugin, key, value, windowId) {
    for (const why of listOf(this.windowStateRefused)) throw new Error(`setWindowState: ${why}`);
    const kept = value === null || value === undefined ? null : structuredClone(value);
    const window = windowId ?? windowOf(this.editor);
    for (const held of found(this.windowState.get(window))) {
      const state = held.get(plugin) ?? new Map();
      if (kept === null) state.delete(key); else state.set(key, kept);
      if (state.size === 0) held.delete(plugin); else held.set(plugin, state);
    }
    rpcIn(window, "window_state.set", { plugin, key, value: kept }).catch((e) => { logged(plugin, "setWindowState", e); });
    return true;
  }

  // Pane `p` drawn showing view `v`: the editor's `viewport_changed` when
  // its buffer, scroll or size is not what it was.
  /** method viewport(p: Pane, v: View) => Undefined */
  viewport(p, v) {
    const m = p.metrics();
    const key = `${v.buf.id}:${v.top}:${m.cols}:${m.rows}`;
    if (this.viewports.get(p.id) === key) return;
    this.viewports.set(p.id, key);
    if ((this.hooks.get("viewport_changed") ?? []).length === 0) return;
    const L = listOf(v.buf.text);
    const i = L.map((x) => x.indexOf(v.top)).at(0) ?? -1;
    const topLine = i < 0 ? null : L.flatMap((x) => listOf(x.firstLine)).map((f) => f + i).at(0) ?? null;
    // (After the drawing: a handler may draw again.)
    const args = { split_id: p.id, buffer_id: v.buf.id, window_id: windowOf(this.editor), top_byte: v.top, top_line: topLine, width: m.cols, height: m.rows };
    queueMicrotask(() => { this.fire({ hook: "viewport_changed", args: args }); });
  }

  // The editor's configuration changed (settings.changed): its
  // `config_changed`.
  /** method configChanged() => Undefined */
  configChanged() {
    this.fire({ hook: "config_changed", args: {} });
  }

  // A plugin's `saveSetting(path, value)`: written to the user's config
  // file by the server as the editor writes it (`config.save`, which
  // supersedes a session's value there, and refuses a path that names no
  // setting: said in the status bar, as the editor says it); every client
  // then reads the configuration again (`settings.changed`). (The user's
  // config file on the window shown's host, as the editor's is its active
  // window's.)
  /** method saveSetting(path: String, value: PluginValue) => Boolean */
  saveSetting(path, value) {
    if (path.split(".").some((k) => k === "")) throw new Error(`saveSetting(${JSON.stringify(path)}): not a dotted setting path`);
    /** const json: Json */
    const json = JSON.parse(JSON.stringify(value ?? null));
    rpcIn(windowOf(this.editor), "config.save", { path, value: json }).catch((e) => { this.editor.setStatus(failure(e)); });
    return true;
  }

  // The lines offered to buffer `id`'s plugins moved through edit `op`,
  // as the editor moves them (ot.js `movedRanges`): only the lines it
  // touched are offered again.
  /** method moveSeen(id: Number, op: Op) => Undefined */
  moveSeen(id, op) {
    for (const seen of found(this.seen.get(id))) this.seen.set(id, movedRanges(seen, op));
  }

  // Edit `op` made here to buffer `id`: the editor's `after_insert` or
  // `after_delete` (a deletion whose text is not known is not told), with
  // its lines as the editor numbers them (`Buffer::get_line_number`): the
  // line of the text held there, else, with no line index, the byte
  // offset over the configured `estimated_line_length`.
  /** method edited(id: Number, op: Op, gone: String[]) => Undefined */
  edited(id, op, gone) {
    const ed = this.editor;
    for (const b of found(ed.buffer(id))) {
      const L = b.held;
      const i = L.indexOf(op.pos);
      const held = i < 0 ? [] : listOf(L.firstLine).map((f) => f + i);
      const estimated = (pos) => Math.floor(pos / ed.editorConfig().editor.estimated_line_length);
      const start = held.at(0) ?? estimated(op.pos);
      if (op.t === "ins") {
        const n = op.text.split("\n").length - 1;
        this.fire({ hook: "after_insert", args: { buffer_id: id, window_id: windowOf(ed), position: op.pos, text: op.text, affected_start: op.pos, affected_end: op.pos + byteLen(op.text), start_line: start, end_line: start + n, lines_added: n } });
        return;
      }
      for (const text of gone) {
        const n = text.split("\n").length - 1;
        // (The end's line before the deletion: the start's and the lines
        // it removed; estimated, by the end's own offset.)
        const end = held.map((l) => l + n).at(0) ?? estimated(op.pos + op.len);
        this.fire({ hook: "after_delete", args: { buffer_id: id, window_id: windowOf(ed), start: op.pos, end: op.pos + op.len, deleted_text: text, affected_start: op.pos, deleted_len: op.len, start_line: start, end_line: end, lines_removed: n } });
      }
    }
  }

  // Pane `p` drawn showing view `v`, lines `drawn` (held indices) on its
  // rows: the lines under it its buffer's plugins have not been offered,
  // offered (`lines_changed`), as the editor offers them as it draws
  // (`offer_visible_lines`). For a buffer composed in a split, each run
  // of non-blank lines is offered whole, from the run the top is in to
  // the end of the run the last row is in. Each line carries its roles
  // (an embedded region, a table row); until they are known for a buffer
  // that has colours, the offer waits for them.
  // An offer carries a screenful of bytes at most, as the editor's does:
  // what the walk did not reach is offered by the frames after it, one
  // offer each, so a document laying out a whole file (whose `drawn` are
  // every line it waits on, `pendingLines`) has it offered from its
  // first pending line a screenful at a time, never in one call.
  /** method offerLines(p: Pane, v: View, drawn: Number[]) => Undefined */
  offerLines(p, v, drawn) {
    if ((this.hooks.get("lines_changed") ?? []).length === 0) return;
    const ed = this.editor;
    const b = v.buf;
    const L = b.held;
    if (drawn.length === 0) return;
    const top = drawn[0];
    for (const firstLine of listOf(L.firstLine)) {
      const composing = ed.viewsOf(b).some((x) => x.mode === "compose");
      const m = p.metrics();
      const budget = Math.min(LINE_OFFER_BYTES, m.cols * Math.max(1, m.rows) * 4 + 1024);
      const text = (i) => L.lines[i] + (L.hasNewline(i) ? "\n" : "");
      // Where the walk starts: the top line, or the start of its run
      // (within the look-behind; a line not held ends it).
      let start = top;
      if (composing) {
        while (start > 0 && L.startsLine(start - 1) && L.starts[top] - L.starts[start - 1] <= FLOW_RUN_LOOKBEHIND_BYTES && !blank(L.lines[start - 1])) start--;
      }
      const last = drawn[drawn.length - 1];
      /** const walked: Number[] */
      const walked = [];
      let bytes = 0;
      for (let i = start; i < L.count; i++) {
        walked.push(i);
        bytes += L.lens[i] + (L.hasNewline(i) ? 1 : 0);
        // A line whose end is not held is the last.
        if (!L.hasNewline(i) && !L.eof) break;
        if (bytes >= budget) break;
        if (i < last) continue;
        if (!composing || blank(L.lines[i]) || i >= last + FLOW_RUN_MAX_LINES) break;
      }
      const seen = this.seen.get(b.id) ?? new Set();
      const key = (i) => lineKey(L, i);
      const send = walked.map((i) => !seen.has(key(i)));
      if (composing) {
        for (let k = 0; k < walked.length;) {
          if (blank(L.lines[walked[k]])) { k++; continue; }
          const from = k;
          while (k < walked.length && !blank(L.lines[walked[k]])) k++;
          if (k - from <= FLOW_RUN_MAX_LINES && send.slice(from, k).some((x) => x)) for (let j = from; j < k; j++) send[j] = true;
        }
      }
      const offered = walked.filter((_i, k) => send[k]);
      if (offered.length === 0) return;
      const from = offered[0], to = offered[offered.length - 1] + 1;
      ed.wantColours(b, from, to);
      const syntax = ed.syntaxOf(b);
      const roles = syntax.roles(from, to);
      if (syntax.colours.length > 0 && offered.some((i) => roles[i - from].kind === "unknown")) { this.awaitingRoles.add(b.id); return; }
      const lines = offered.map((i) => {
        const r = roles[i - from];
        return lineInfo(firstLine + i, L.starts[i], L.starts[i] + L.lens[i] + (L.hasNewline(i) ? 1 : 0), text(i), r);
      });
      for (const i of offered) seen.add(key(i));
      this.seen.set(b.id, seen);
      const keys = offered.map(key);
      const offering = this.offering.get(b.id) ?? new Set();
      for (const k of keys) offering.add(k);
      this.offering.set(b.id, offering);
      // (`epoch`: the buffer's version these ranges are of. A handler's
      // calls are applied before any later edit, so none needs remapping.)
      const args = { buffer_id: b.id, lines, epoch: b.version, is_composing_in_any_split: composing };
      // (After the drawing; then the buffer is drawn again, with what its
      // handlers declared.)
      queueMicrotask(() => {
        this.fire({ hook: "lines_changed", args: args });
        for (const k of keys) offering.delete(k);
        ed.renderBuffer(b.id);
      });
    }
  }

  // Of buffer `b`'s lines `lines` (held indices), those whose plugins'
  // word on them is pending: not offered to them yet, or offered in a
  // batch they have not had (none when no plugin takes `lines_changed`).
  // Lines that cannot be offered (their line numbers not known) are not
  // pending. A document draws no line before its plugins had it (doc.js).
  /** method pendingLines(b: Buffer, lines: Number[]) => Number[] */
  pendingLines(b, lines) {
    const L = b.held;
    if ((this.hooks.get("lines_changed") ?? []).length === 0 || L.firstLine === null) return [];
    const seen = this.seen.get(b.id) ?? new Set();
    const offering = this.offering.get(b.id) ?? new Set();
    return lines.filter((i) => { const k = lineKey(L, i); return !seen.has(k) || offering.has(k); });
  }

  // Pane `p`'s place and size, in cells as the editor counts them (this
  // client's character cell and line height) from the editor area's
  // corner.
  /** method cells(p: Pane) => {x: Number, y: Number, width: Number, height: Number} */
  cells(p) {
    const origin = this.editor.areaBox();
    const m = p.metrics();
    const r = p.box;
    return {
      x: Math.round((r.left - origin.left) / m.cw), y: Math.round((r.top - origin.top) / m.lh),
      width: Math.round(r.width / m.cw), height: Math.round(r.height / m.lh),
    };
  }

  // Buffer `b` as the editor describes it (`listBuffers`). What this
  // client does not keep of a buffer (its indentation settings) is
  // refused when it is read.
  /** method bufferInfo(b: Buffer) => BufferInfo */
  bufferInfo(b) {
    const ed = this.editor;
    const views = ed.viewsOf(b);
    // The active split's view of it, else the first.
    const own = [...listOf(ed.view()).filter((v) => v.buf === b), ...views].slice(0, 1);
    // This client has no Document Direction setting: each paragraph's own
    // letters decide.
    /** const direction: "auto" | "ltr" | "rtl" */
    const direction = "auto";
    const info = {
      id: b.id, window_id: windowOf(this.editor), path: filePath(b.origin).at(0) ?? "", name: b.name, modified: b.modified,
      length: b.len, line_count: b.totalLines, is_virtual: b.isVirtual, is_terminal: terminalOf(b.source).length > 0,
      editing_disabled: b.readOnly, view_mode: own.map((v) => v.mode).at(0) ?? "source",
      is_composing_in_any_split: views.some((v) => v.mode === "compose"),
      compose_width: own.map((v) => v.opts.composeWidth).at(0) ?? null,
      language: b.language ?? "text", is_preview: views.some((v) => v.preview),
      paragraph_direction: direction,
      splits: [...new Set(views.map((v) => v.pane.id))],
      ...indentationOf(ed, b),
    };
    return info;
  }

  // The editor as `describeWorkspace` describes it: this client's window
  // (the workspace it views) and its durable id, every window (the
  // server's workspaces), and its panes left to right and top to bottom.
  /** method describeWorkspace() => WorkspaceDescription */
  describeWorkspace() {
    const ed = this.editor;
    const panes = ed.panes().flatMap((p) => p.shown.slice(0, 1).map((v) => {
      const b = v.buf;
      const path = filePath(b.origin).at(0) ?? null;
      /** const pane: PaneDescription */
      const pane = {
        splitId: p.id, bufferId: b.id,
        kind: terminalOf(b.source).length > 0 ? "terminal" : b.isVirtual ? "virtual" : "file",
        label: null, path, name: b.name, active: p === ed.activePane(), modified: b.modified,
        ...this.cells(p),
      };
      return pane;
    }));
    panes.sort((a, b) => a.x - b.x || a.y - b.y);
    return { cwd: ed.root(), windowId: windowOf(ed), windows: windowsOf(ed, this.preparing), panes, activeSplitId: ed.activePane().id };
  }

  // Buffer group `g` closed (by its plugin, or its tab's ×).
  /** method groupClosed(g: Group) => Undefined */
  // Composite `c`'s pane `pane`'s line `line` (0-based): its source
  // buffer's syntax spans, asked for (once) while it has none.
  /** method compositeSyntax(c: CompositeView, pane: Number, line: Number) => Span[] */
  compositeSyntax(c, pane, line) {
    const ed = this.editor;
    for (const b of found(ed.buffer(c.sources[pane] ?? -1))) {
      for (const L of listOf(b.text)) {
        const li = line - (listOf(L.firstLine).at(0) ?? 0);
        if (li < 0 || li >= L.count) return [];
        const spans = ed.syntaxOf(b).spans(li);
        const asked = this.coloursAsked.get(c.id) ?? new Set();
        if (spans.length === 0 && !asked.has(`${pane}:${line}`)) {
          asked.add(`${pane}:${line}`);
          this.coloursAsked.set(c.id, asked);
          ed.wantColours(b, li, li + 1);
        }
        return spans;
      }
    }
    return [];
  }
  // Buffer `id`'s composite as the active split shows it (none: it shows
  // none there).
  /** method compositeInActive(id: Number) => CompositeIn[] */
  compositeInActive(id) {
    const ed = this.editor;
    const pane = ed.activePane();
    return found(ed.buffer(id))
      .filter((b) => ed.viewsOf(b).some((v) => v.pane === pane))
      .flatMap((_b) => ed.composites.ofBuffer(id).map((c) => new CompositeIn(c, pane.id)));
  }
  // Buffer `b`'s text changed: each composite it is a source of reads it
  // as it is now (as the editor's composite reads its source buffers
  // whenever it is drawn), and is drawn again. A file's document is the
  // server's, read there once this client's edits to it are sequenced;
  // any other buffer's text is sent.
  /** method compositeSourceChanged(b: Buffer) => Undefined */
  compositeSourceChanged(b) {
    for (const c of this.editor.composites.ofSource(b.id)) {
      if (b.file.length > 0) for (const f of b.file) c.sourceDoc(whenSynced(f));
      else c.sources.forEach((id, pane) => { if (id === b.id) c.sourceText(pane, b.textAsync(0, b.len)); });
    }
  }
  // A composite's key bound to an action it does not do itself (a
  // command's key in the editor's keymap): that action, run here.
  /** method compositeAction(b: EditorBinding) => Undefined */
  compositeAction(b) {
    const ed = this.editor;
    for (const id of commandOf(b, ed.pluginActions())) { ed.run(id, undefined); return; }
    ed.setStatus(`${b.action} is not supported in a composite buffer by this client`);
  }
  // Text a composite copied, onto the clipboard.
  /** method copied(text: String) => Undefined */
  copied(text) {
    navigator.clipboard.writeText(text).catch((e) => { this.editor.report(`copy: ${failure(e)}`); });
  }
  // A press in split `pane` showing buffer `b`, on byte `pos` of it (none:
  // on no text, as on a composite): the editor's `mouse_click`, in cells
  // from the page's corner, the line and byte column pressed where known.
  /** method mouseClick(pane: Pane, b: Buffer, pos: Number | Null, at: MouseAt) => Undefined */
  mouseClick(pane, b, pos, at) {
    if ((this.hooks.get("mouse_click") ?? []).length === 0) return;
    const { cw, lh } = this.editor.metrics();
    const box = pane.surfaceEl.getBoundingClientRect();
    /** let row: Number | Null */
    let row = null;
    /** let col: Number | Null */
    let col = null;
    for (const p of listOf(pos)) {
      for (const L of listOf(b.text)) {
        const i = L.indexOf(p);
        for (const first of listOf(L.firstLine)) if (i >= 0) { row = first + i; col = p - L.starts[i]; }
      }
    }
    this.fire({ hook: "mouse_click", args: {
      column: Math.floor(at.x / cw), row: Math.floor(at.y / lh),
      button: at.button === 2 ? "right" : at.button === 1 ? "middle" : "left", modifiers: at.shift ? "shift" : "",
      content_x: Math.floor(box.left / cw), content_y: Math.floor(box.top / lh),
      buffer_id: b.id, buffer_row: row, buffer_col: col,
    } });
  }
  // Buffer `b`'s text replaced by `entries` (a plugin's buffer): its diff
  // gutter numbered again from it, when it has one.
  /** method setContent(b: Buffer, entries: PluginValue[]) => Undefined */
  setContent(b, entries) {
    bufferHandle(this.editor, b).setEntries(entriesOf(this.editor, entries));
    this.editor.renderBuffer(b.id);
    if (this.diffGutters.has(b.id)) this.numberDiff(b);
  }
  // Buffer `b`'s rows numbered from its diff stream's hunk headers by the
  // server, as the editor numbers them (an answer for text since replaced
  // is not kept).
  /** method numberDiff(b: Buffer) => Undefined */
  numberDiff(b) {
    const gen = b.textGen;
    rpc("diff.gutter", { text: b.textRange(0, b.len) })
      .then((r) => {
        /** const d: DiffGutterNumbers */
        const d = r;
        if (b.textGen !== gen || !this.diffGutters.has(b.id)) return;
        b.diffGutter = [d];
        this.editor.renderBuffer(b.id);
      })
      .catch((e) => { this.editor.report(`${b.name}: ${failure(e)}`); });
  }
  // View `v`'s cursor's line given its buffer's cursor-line overlay
  // (`setCursorLineOverlay`), before the frame that draws the move.
  /** method placeCursorLine(v: View) => Undefined */
  placeCursorLine(v) {
    const b = v.buf;
    for (const style of found(this.cursorLines.get(b.id))) {
      b.decor.clearNamespace("ov:\u0000cursor-line");
      for (const L of listOf(b.text)) {
        const i = L.indexOf(v.primary.pos);
        if (i < 0) continue;
        b.decor.addOverlay({ ns: "ov:\u0000cursor-line", start: L.starts[i], end: L.starts[i + 1] ?? b.len, style, when: "always", mark: false, above: false, fgOnCollision: false });
      }
    }
  }

  groupClosed(g) { this.fire({ hook: "buffer_group_closed", args: { group_id: g.id, window_id: windowOf(this.editor) } }); }

  // Gutter marks of namespace `namespace` on lines `lines` of buffer
  // `bufferId` (those whose text is held), as the editor's: one a line,
  // the highest priority shown.
  /** method lineIndicators(
   *   bufferId: Number,
   *   lines: Number[],
   *   namespace: String,
   *   symbol: String,
   *   color: Number[],
   *   priority: Number,
   * ) => Boolean */
  lineIndicators(bufferId, lines, namespace, symbol, color, priority) {
    const ed = this.editor;
    for (const buf of found(ed.buffer(bufferId))) {
      const ns = `line:${namespace}`;
      for (const pos of lines.flatMap((line) => this.lineStart(bufferId, line))) {
        buf.decor.clearNamespaceRange(ns, pos, pos + 1);
        buf.decor.addGutter({ ns, start: pos, end: pos, glyph: symbol, color, title: "", priority });
      }
      ed.renderBuffer(bufferId);
      return true;
    }
    return false;
  }

  // Run plugin `p` ({name, js, strings}) in a scope of its own.
  run(p) {
    const scope = newScope();
    this.scopes.set(p.name, scope);
    const editor = this.editorFor(p.name, p.strings, scope);
    // A global of the plugin's, as the editor's runtime sets it in each
    // plugin's context: library code (lib/widgets.ts's `WidgetPanel`)
    // reads `globalThis.editor` rather than calling `getEditor()`.
    setEditor(scope, editor);
    try {
      // `editor` is the plugin's own (`const editor = getEditor()`), as in
      // the editor's runtime, where it is a global the plugin shadows.
      runIn(scope, p.js, () => editor);
    } catch (e) {
      this.editor.report(`plugin ${p.name}: ${failure(e)}`);
    }
  }

  // Run handler `name` of `plugin` (`invoke`: with what it is given): when
  // it is done (its failure is logged).
  /** method call(
   *   plugin: String,
   *   name: String,
   *   invoke: (PluginFunction) => Promise<Undefined>,
   * ) => Promise<Undefined> */
  call(plugin, name, invoke) {
    for (const scope of found(this.scopes.get(plugin))) {
      for (const f of handlerOf(scope, name)) {
        const r = invoke(f);
        r.catch((e) => { logged(plugin, name, e); });
        return r;
      }
      logged(plugin, name, new Error("no such handler"));
    }
    return Promise.resolve(undefined);
  }

  // The diff baseline the plugins know as `id` (`baselines`): refused
  // when there is none (released, or its window closed).
  /** method baselineOf(id: Number) => HeldBaseline */
  baselineOf(id) {
    const held = this.baselines.get(id);
    if (held === undefined) throw new Error(`no diff baseline ${id}`);
    return held;
  }

  // Buffer `id` closed: its baselines are released, and what the plugins
  // kept of it goes (`forgetBuffer`).
  /** method closed(id: Number) => Undefined */
  closed(id) {
    for (const [key, held] of [...this.baselines]) {
      if (held.buffer !== id) continue;
      this.baselines.delete(key);
      rpcIn(held.workspace, "baseline.release", { baseline: held.id }).catch((e) => { console.error(`baseline ${key}: ${failure(e)}`); });
    }
    this.forgetBuffer(id);
  }
  // What the plugins kept of buffer `id`, which is gone: its view state,
  // its composite, and a widget panel mounted into it (as the editor drops
  // it).
  /** method forgetBuffer(id: Number) => Undefined */
  forgetBuffer(id) {
    for (const p of this.editor.runtime.ofBuffer(id)) this.editor.runtime.unmount(p);
    for (const c of this.editor.composites.ofBuffer(id)) this.coloursAsked.delete(c.id);
    this.editor.composites.remove(id);
    this.cursorLines.delete(id);
    this.diffGutters.delete(id);
    this.viewState.delete(id);
    this.seen.delete(id);
    this.offering.delete(id);
  }

  // Open a plugin's prompt: `label`, of type `type` (what its hooks name),
  // its text `value` to start. Its rows are what the plugin gives
  // (`setPromptSuggestions`); its hooks fire as the editor fires them.
  startPrompt(label, type, value) {
    const ed = this.editor;
    // `sync` (`setPromptInputSync`): the input follows the selected
    // suggestion, and Enter confirms the input; else Enter confirms the
    // selected suggestion (the editor's `sync_input_on_navigate`).
    /** const valueOf: (Number) => String[] */
    const valueOf = (i) => [p.suggestions[i]].map((x) => x.value ?? x.text);
    /** const index: (PaletteItem | Undefined) => Number */
    const index = (it) => (it === undefined ? -1 : p.items.indexOf(it));
    // Its toolbar (`setPromptToolbar`) goes with it.
    const ended = () => {
      if (this.prompt === p) this.prompt = null;
      for (const w of p.toolbar) { w.hide(ed.prompt.toolbarEl); ed.runtime.unmount(w); }
      p.toolbar = [];
    };
    const spec = givenPrompt(label, value, () => p.items,
      (q) => { this.fire({ hook: "prompt_changed", args: { prompt_type: type, input: q } }); },
      (it) => {
        const i = index(it);
        if (i < 0) return;
        if (p.sync) for (const v of valueOf(i)) ed.prompt.fill(v);
        this.fire({ hook: "prompt_selection_changed", args: { prompt_type: type, selected_index: i } });
      },
      (it, q) => {
        ended();
        const i = index(it);
        const input = p.sync || i < 0 ? q : valueOf(i)[0];
        this.fire({ hook: "prompt_confirmed", args: { prompt_type: type, input, selected_index: i >= 0 ? i : null } });
      },
      () => { ended(); this.fire({ hook: "prompt_cancelled", args: { prompt_type: type, input: ed.prompt.query } }); });
    /** const p: PluginPrompt */
    const p = { type, suggestions: [], items: [], spec, toolbar: [], sync: false };
    this.prompt = p;
    ed.prompt.show(p.spec);
    return true;
  }

  // Plugin `plugin`'s toolbar under the prompt it opened (`setPromptToolbar`):
  // its panel 0, as the editor keys a prompt's toolbar, drawn by the
  // page's widget runtime in the prompt's toolbar element; a later spec
  // updates it. The prompt's input keeps the keyboard: a press on a
  // control is the control's, and Esc in one goes back to the input.
  // False when none of its prompts is open.
  // The picture a program drew, kept by `handle` (none: no such picture,
  // or one released).
  /** method picture(handle: Number) => ProgramImage[] */
  picture(handle) {
    const img = this.programImages.get(handle);
    return img === undefined ? [] : [img];
  }

  /** method promptToolbar(plugin: String, spec: PluginValue) => Boolean */
  promptToolbar(plugin, spec) {
    const ed = this.editor;
    for (const p of listOf(this.prompt)) {
      for (const w of p.toolbar) { w.update(ed.runtime.spec(spec)); return true; }
      const w = ed.runtime.mount(plugin, 0, {
        bufferId: null, autoFocusFirst: false, page: false,
        place: () => "toolbar", mode: () => "",
        blurred: () => { ed.prompt.focusInput(false); },
        cancelled: () => {},
      }, spec);
      p.toolbar = [w];
      w.show(ed.prompt.toolbarEl);
      return true;
    }
    return false;
  }

  // Plugin `plugin`'s panel `id`, mounted into buffer `bufferId`: drawn
  // in place of its text in every split showing it (`mountWidgetPanel`),
  // by the page's widget runtime (widget_runtime.js). Its options as the
  // editor reads them: its focus resting on its first control unless
  // `autoFocusFirst` is false; a page when `page` is true.
  /** method mountPanel(
   *   plugin: String,
   *   id: Number,
   *   bufferId: Number,
   *   spec: PluginValue,
   *   options: PluginValue | Undefined,
   * ) => Boolean */
  mountPanel(plugin, id, bufferId, spec, options) {
    const ed = this.editor;
    const o = fieldsOf(options, "mountWidgetPanel: its options");
    const auto = fieldOf(o, "autoFocusFirst"), page = fieldOf(o, "page");
    for (const b of found(ed.buffer(bufferId))) {
      // Its buffer's mode, as the pane showing it has it.
      const mode = () => ed.viewsOf(b).slice(0, 1).map((v) => ed.modeOf(v.pane, b)).at(0) ?? b.mode ?? "";
      ed.runtime.mount(plugin, id, {
        bufferId: b.id, autoFocusFirst: !(auto.kind === "boolean" && !auto.value), page: page.kind === "boolean" && page.value,
        place: () => "pane", mode, blurred: () => {}, cancelled: () => {},
      }, spec);
      ed.renderBuffer(b.id);
      return true;
    }
    return false;
  }

  // Plugin `plugin`'s sidebar section `id` (`mountSidebarSection`, as
  // sections.js places it): its scope as the editor resolves it (`editor`
  // over `buffer` over `window`; none: this window), given the keyboard
  // unless it starts blurred. A window scope can name only this client's
  // window: it shows no other.
  /** method mountSection(
   *   plugin: String,
   *   id: Number,
   *   spec: PluginValue,
   *   title: String,
   *   rows: Number,
   *   opts: PluginValue | Undefined,
   * ) => Boolean */
  mountSection(plugin, id, spec, title, rows, opts) {
    const ed = this.editor;
    const o = fieldsOf(opts, "mountSidebarSection: its options");
    const scope = fieldOf(o, "scope"), closable = fieldOf(o, "closable"), blurred = fieldOf(o, "startBlurred");
    /** let buffer: Number | Null */
    let buffer = null;
    /** let window: WindowId | Null */
    let window = null;
    if (scope.kind === "object") {
      const b = fieldOf(scope.fields, "buffer"), w = fieldOf(scope.fields, "window");
      if (b.kind === "number") buffer = b.value;
      else if (w.kind === "string") window = w.value;
    } else if (scope.kind !== "none" && !(scope.kind === "string" && scope.value === "editor")) {
      throw new Error("mountSidebarSection: its scope is not one the editor knows (`{buffer}`, `{window}` or \"editor\")");
    }
    const s = ed.sections.mount(plugin, id, spec, title, Math.max(0, Math.floor(rows)), !(closable.kind === "boolean" && !closable.value), { buffer, window });
    if (!(blurred.kind === "boolean" && blurred.value)) ed.sections.focus(s);
    return true;
  }

  // Plugin `plugin`'s floating panel `id` (`mountFloatingWidget`, as
  // floating.js places it), its arguments read
  // as the editor's binding reads them: the percents clamped to 1–100, an
  // empty title or mode none.
  /** method mountFloat(
   *   plugin: String,
   *   id: Number,
   *   spec: PluginValue,
   *   widthPct: Number,
   *   heightPct: Number,
   *   rest: (PluginValue | Undefined)[],
   * ) => Boolean */
  mountFloat(plugin, id, spec, widthPct, heightPct, rest) {
    /** const flag: (Number) => Boolean */
    const flag = (i) => { const x = rest[i]; if (x === undefined) return false; const v = viewOf(x); return v.kind === "boolean" && v.value; };
    /** const text: (Number) => String | Null */
    const text = (i) => { const x = rest[i]; if (x === undefined) return null; const v = viewOf(x); return v.kind === "string" && v.value !== "" ? v.value : null; };
    const pct = (n) => Math.round(Math.min(100, Math.max(1, n)));
    if (flag(0)) this.dockReserved = false;
    this.editor.floats.mount(plugin, id, spec, {
      width_pct: pct(widthPct), height_pct: pct(heightPct), dock: flag(0), focus_marker: flag(1), title: text(2),
      closable: flag(3), start_blurred: flag(4), mode: text(5), label_align: text(6),
    });
    return true;
  }

  // `floatingPanelControl` on plugin `plugin`'s floating panel or section
  // `id`, in order with its other commands (a jump it asked for first
  // opens its file, which takes the keyboard, before the section takes it
  // back). A floating panel takes them as floating.js says. The ops a
  // section answers: "focus", "blur", "reveal", "sidebar_rows"; "sidebar"
  // and "dock_width" change nothing for one, as in the editor; "fullscreen",
  // "fill" and "frameless" are a centred panel's, and nothing for one too.
  // "dock", "center" and "anchor" move it out of the sidebar, which this
  // client keeps apart from its floating panels: refused, as is an op the
  // editor does not know.
  /** method panelControl(plugin: String, id: Number, op: String, arg: Number) => Boolean */
  panelControl(plugin, id, op, arg) {
    const sections = this.editor.sections, floats = this.editor.floats;
    if (!["focus", "blur", "reveal", "sidebar_rows", "sidebar", "dock_width", "fullscreen", "fill", "frameless", "dock", "center", "anchor"].includes(op)) throw new Error(`floatingPanelControl(${id}, "${op}"): not an op the editor knows`);
    if (floats.get(plugin, id).length > 0) {
      this.applyNow(plugin, "floatingPanelControl", () => { for (const f of floats.get(plugin, id)) floats.control(f, op, arg); });
      return true;
    }
    if (sections.get(plugin, id).length === 0) return false;
    if (["dock", "center", "anchor"].includes(op)) throw new Error(`floatingPanelControl(${id}, "${op}"): a sidebar section moved out into a floating panel is not supported by this client`);
    this.applyNow(plugin, "floatingPanelControl", () => {
      for (const s of sections.get(plugin, id)) {
        if (op === "focus") sections.focus(s);
        else if (op === "blur") sections.blur(s);
        else if (op === "reveal") sections.reveal(s);
        else if (op === "sidebar_rows") sections.setRows(s, arg);
      }
    });
    return true;
  }

  // Show `path` at `line` and `column` (1-based) in split `splitId`'s
  // preview tab, the keys staying where they are.
  /** method preview(
   *   splitId: Number,
   *   path: String,
   *   line: Number | Null,
   *   column: Number,
   * ) => Boolean */
  preview(splitId, path, line, column) {
    const ed = this.editor;
    for (const pane of ed.paneById(splitId)) {
      const previewing = this.previewing;
      if (previewing === null || previewing.pane !== pane) this.previewing = { pane, before: pane.shown.slice(0, 1) };
      ed.openFileIn([pane], path, { line, column, place: "tab", preview: true, focus: false, followed: false }).then(() => undefined).catch((e) => { console.error(`preview ${path}: ${failure(e)}`); });
      return true;
    }
    return false;
  }

  // The browse ended without a choice: its preview tab goes (one with
  // unsaved edits stays: they were the choice) and its split shows what
  // it did.
  dismissPreview() {
    const ed = this.editor;
    for (const { pane, before } of listOf(this.previewing)) {
      this.previewing = null;
      for (const v of pane.views.filter((x) => x.preview && !x.buf.modified)) {
        pane.closeView(v);
        ed.dropIfUnshown(v.buf);
      }
      for (const v of before) if (pane.views.includes(v)) pane.show(v.buf, false);
      ed.renderAll();
      ed.updateStatus();
    }
    return true;
  }

  // A timer of `plugin`'s: `f` after `ms` (again every `ms` with `every`).
  timer(plugin, ms, every, f) {
    const id = this.nextTimer++;
    const run = () => { if (!every) this.timers.delete(id); try { f(); } catch (e) { logged(plugin, "timer", e); } };
    const t = every ? setInterval(run, Math.max(ms, 16)) : setTimeout(run, ms);
    this.timers.set(id, { plugin, stop: () => { if (every) clearInterval(t); else clearTimeout(t); } });
    return id;
  }

  // Every plugin's timers stopped: the server is gone (`lostServer`), so
  // what they would ask it is refused, again on every tick.
  /** method stopTimers() => Undefined */
  stopTimers() {
    for (const t of this.timers.values()) t.stop();
    this.timers.clear();
  }

  // Each handler of hook `e`, with what it gives.
  /** method fire(e: HookEvent) => Undefined */
  fire(e) {
    for (const h of this.hooks.get(e.hook) ?? []) {
      try { this.call(h.plugin, h.name, (f) => callHook(f, e)); } catch (x) { logged(h.plugin, e.hook, x); }
    }
  }
  // The handlers of `plugin`'s alone (a widget panel's events go to the
  // plugin that mounted it).
  /** method fireFor(plugin: String, e: HookEvent) => Undefined */
  fireFor(plugin, e) {
    for (const h of (this.hooks.get(e.hook) ?? []).filter((x) => x.plugin === plugin)) {
      try { this.call(h.plugin, h.name, (f) => callHook(f, e)); } catch (x) { logged(h.plugin, e.hook, x); }
    }
  }

  // View `v`'s cursor moved from `old`: the editor's `cursor_moved`, when
  // the line it is on is known (its text there held, with its line).
  /** method cursorMoved(v: View, old: Number) => Undefined */
  cursorMoved(v, old) {
    this.placeCursorLine(v);
    if ((this.hooks.get("cursor_moved") ?? []).length === 0) return;
    const pos = v.primary.pos;
    const L = v.buf.held;
    const i = L.indexOf(pos);
    if (i < 0) return;
    for (const first of listOf(L.firstLine)) {
      this.fire({ hook: "cursor_moved", args: {
        buffer_id: v.buf.id, cursor_id: 0, old_position: old, new_position: pos,
        line: first + i + 1, text_properties: bufferHandle(this.editor, v.buf).propsAt(pos),
      } });
    }
  }

  // A plugin's buffer in a split of its own (`createVirtualBufferInSplit`),
  // as the editor places it: into the utility dock when it asks for that
  // and the dock is there; else, when its panel is open, that panel,
  // given the new content; else in a new split — of the whole editor area
  // for the dock (which it then is), else of the active split.
  /** method createInSplit(o: VirtualBufferOptions) => Promise<CreatedBuffer> */
  async createInSplit(o) {
    const ed = this.editor;
    const entries = entriesOf(ed, o.entries);
    const make = () => {
      const b = ed.createVirtual(windowOf(ed), { name: o.name, entries, mode: orNull(o.mode), readOnly: o.readOnly === true || o.editingDisabled === true, language: null, keep: false, place: null, lineNumbers: o.showLineNumbers !== false });
      for (const id of listOf(orNull(o.panelId))) this.panelIds.set(id, b.id);
      return b;
    };
    const shown = (p, b) => {
      for (const v of p.views.filter((x) => x.buf === b)) {
        v.opts.lineNumbers = o.showLineNumbers !== false;
        v.opts.cursors = o.showCursors !== false;
        v.opts.scrollable = o.scrollable !== false;
        const wrap = o.lineWrap;
        if (wrap !== undefined && wrap !== null) v.opts.wrap = wrap === true;
      }
      ed.renderAll();
      return created(b.id, p.id);
    };
    const docked = o.role === "utility_dock";
    for (const p of docked ? ed.panes().filter((x) => x.dock).slice(0, 1) : []) {
      const b = make();
      p.show(b, false);
      ed.focusPane(p);
      return shown(p, b);
    }
    for (const id of listOf(orNull(o.panelId)).flatMap((x) => found(this.panelIds.get(x)))) {
      for (const b of found(ed.buffer(id))) {
        bufferHandle(ed, b).setEntries(entries);
        ed.renderBuffer(b.id);
        const p = ed.viewsOf(b).map((v) => v.pane).at(0);
        if (p === undefined) return created(b.id, null);
        p.show(b, false);
        ed.focusPane(p);
        return created(b.id, p.id);
      }
    }
    // (The editor's "horizontal" divider stacks the splits: this client's
    // "v".)
    const dir = o.direction === "vertical" ? "h" : "v";
    const b = make();
    const p = ed.splitAt(docked ? [] : [ed.activePane()], dir, orNull(o.ratio) ?? 0.5, o.before === true, [b]);
    p.dock = docked;
    return shown(p, b);
  }

  // The plugins' status bar elements' values for the active buffer (each
  // by its key, `plugin:token`).
  showStatusValues() {
    const id = this.activeBufferId();
    for (const [token, values] of this.statusValues) {
      this.editor.statusItem(token).set(values.get(id) ?? "", { title: token, onClick: null });
    }
  }

  activeBufferId() { return listOf(this.editor.view()).map((v) => v.buf.id).at(0) ?? 0; }

  // The view of buffer `id` to act on: the active pane's, else the first
  // pane's showing it.
  viewOf(id) {
    const ed = this.editor;
    const active = listOf(ed.view()).filter((v) => v.buf.id === id);
    if (active.length > 0) return active;
    for (const b of found(ed.buffer(id))) return ed.viewsOf(b).slice(0, 1);
    return [];
  }

  // Where line `line` (0-based) of buffer `id` starts, when its text there
  // is held (a list of at most one).
  lineStart(id, line) {
    for (const b of found(this.editor.buffer(id))) {
      for (const L of listOf(b.text)) {
        for (const first of listOf(L.firstLine)) {
          const i = line - first;
          if (i >= 0 && i < L.count && L.startsLine(i)) return [L.starts[i]];
        }
      }
    }
    return [];
  }

  // Plugin `plugin`'s `editor` (strings: its own, `%{name}` templates).
  editorFor(plugin, strings, scope) {
    const ed = this.editor;
    const own = new Map(Object.entries(strings));
    /** const t: (key: String, args?: Dict<String>) => String */
    const t = (key, args) => interpolate(own.get(key) ?? key, args === undefined ? noArgs() : args);
    // A name the editor resolves as one of the plugin's strings ("%cmd.x").
    const named = (s) => (s.startsWith("%") ? t(s.slice(1), noArgs()) : s);
    const bufferPath = (id) => found(ed.buffer(id)).flatMap((b) => filePath(b.origin)).at(0) ?? "";
    // An editor action run as this client's command (none: it has none).
    /** const action: (String) => Promise<Boolean> | Null */
    // Not the one that trusts the folder: a plugin may ask the user
    // (`requestWorkspaceTrust`), never answer for them.
    /** const actionCommands: (String) => String[] */
    const actionCommands = (name) =>
      commandOf({ keys: "", action: name, args: {} }, ed.pluginActions()).filter((id) => id !== "workspace.trust");
    /** const action: (String) => Promise<Boolean> | Null */
    const action = (name) => {
      for (const id of actionCommands(name)) return ed.run(id, undefined).then(() => true);
      return null;
    };
    // A command's key, as the editor labels it: in a plugin's mode, that
    // mode's binding; in one of the editor's contexts, its keymap's.
    /** const keybindingLabel: (String, String | Null | Undefined) => String | Null */
    const keybindingLabel = (command, mode) => {
      if (mode === null || mode === undefined) return null;
      for (const l of found(this.modeLabels.get(mode)).flatMap((m) => found(m.get(command)))) return l;
      return ed.keyLabelIn(command, mode);
    };
    // A file opened without a tab (none yet: empty), for a plugin to
    // show and follow as a process writes it (`refreshBufferFromDisk`).
    // (The server follows it too, as it follows any file unchanged
    // here: a change it is told of is the same reload.)
    /** const openFileStreaming: (String) => Promise<Number | Null> */
    const openFileStreaming = async (path) => {
      try {
        return some((await ed.loadFile(windowOf(ed), path)).id);
      } catch (e) {
        logged(plugin, "openFileStreaming", e);
        return none();
      }
    };
    // The file read again: its length now (none: the buffer has no
    // file, the file is not there yet, or it could not be read).
    /** const refreshBufferFromDisk: (Number) => Promise<Number | Null> */
    const refreshBufferFromDisk = async (bufferId) => {
      for (const b of found(ed.buffer(bufferId))) {
        for (const doc of listOf(b.doc)) {
          try {
            if (!(await rpcIn(b.window, "fs.stat", { path: bufferPath(bufferId) })).exists) return none();
            return some((await rpcIn(b.window, "doc.reload", { doc })).len);
          } catch (_e) {
            return none();
          }
        }
      }
      return none();
    };
    // Line `line` of the active buffer: from its held text, else the
    // server's line index.
    /** const getLineStartPosition: (Number) => Promise<Number | Null> */
    const getLineStartPosition = async (line) => {
      const id = this.activeBufferId();
      for (const p of this.lineStart(id, line)) return some(p);
      for (const b of found(ed.buffer(id))) {
        const doc = b.doc;
        if (doc !== null) return some((await rpcIn(b.window, "doc.line_start", { doc, line })).pos);
      }
      return none();
    };
    // Where the buffer differs from its saved file (the marks of its
    // unsaved changes, unsaved.js, as they are now).
    /** const getBufferSavedDiff: (Number) => BufferSavedDiff | Null */
    const getBufferSavedDiff = (bufferId) => {
      if (ed.buffer(bufferId) === undefined) return null;
      const ranges = ed.unsavedRanges(bufferId);
      // Pairs, as the editor gives them (built where their type is known).
      /** const pairs: [Number, Number][] */
      const pairs = [];
      for (const x of ranges) pairs.push([x.start, x.end]);
      return { equal: ranges.length === 0, byte_ranges: pairs };
    };
    // A settings field declared (`defineConfigX(name, options)`, `method`
    // naming which): read as the editor reads it (fresh-core
    // `plugin_schemas::config_field`, through wasm.js), a bad call thrown
    // as the editor throws it; the field laid for this session by the
    // server, read there the same way (`config.declare`: its default under
    // the plugin's settings, the field on the plugin's Settings page). What
    // the call answers: the setting's value now when the field takes it,
    // else its default.
    /** const defineConfig: (String, String, PluginValue) => PluginValue */
    const defineConfig = (method, name, options) => {
      const o = viewOf(options);
      // The order a map's `value` names its fields in (JSON's objects are
      // read sorted).
      /** const order: String[] */
      const order = [];
      if (o.kind === "object") {
        const value = fieldOf(o.fields, "value");
        if (value.kind === "object") order.push(...Object.keys(value.fields));
      }
      /** const given: Json */
      const given = JSON.parse(JSON.stringify(options) ?? "null");
      /** const current: Json */
      const current = ed.editorConfig()?.plugins?.[plugin]?.settings?.[name] ?? null;
      const answer = configField(ed.wasm, { method, name, options: given, order, current });
      this.changeSession(rpcIn(windowOf(ed), "config.declare", { plugin, method, field: name, options: given, order }), (why) => { logged(plugin, `${method}("${name}")`, why); });
      return parsed(JSON.stringify(answer));
    };
    // The plugin's settings as the editor's `getPluginConfig` reads them:
    // `plugins.<name>.settings` of the configuration the server lays this
    // session over (the user's, the session's `setSetting`s, the defaults
    // of the fields it declared; none: null).
    /** const getPluginConfig: () => PluginValue */
    const getPluginConfig = () => parsed(JSON.stringify(ed.editorConfig().plugins[plugin]?.settings ?? null));
    // ---------------------------------------------------------- splits and virtual buffers
    // Cursor `c` of view `v` as the editor gives a cursor to a plugin: its
    // position, its selection (none when its anchor is unset or on it) and
    // its line (none when the line isn't known here).
    /** const cursorInfo: (View, Cursor) => {
     *   position: Number,
     *   selection: {start: Number, end: Number} | Null,
     *   line: Number | Null,
     * } */
    const cursorInfo = (v, c) => {
      const pos = c.pos;
      const a = c.anchor;
      const L = v.buf.held;
      const i = L.indexOf(pos);
      return {
        position: pos,
        selection: a === null || a === pos ? null : { start: Math.min(a, pos), end: Math.max(a, pos) },
        line: i < 0 ? null : listOf(L.firstLine).map((f) => f + i).at(0) ?? null,
      };
    };
    /** const getPrimaryCursor: () => {
     *   position: Number,
     *   selection: {start: Number, end: Number} | Null,
     *   line: Number | Null,
     * } | Null */
    const getPrimaryCursor = () => {
      for (const v of listOf(ed.view())) return cursorInfo(v, v.primary);
      return null;
    };
    // Every cursor of the active view, the primary first, as
    // `getPrimaryCursor` gives one (none: no view).
    /** const getAllCursors: () => {
     *   position: Number,
     *   selection: {start: Number, end: Number} | Null,
     *   line: Number | Null,
     * }[] */
    const getAllCursors = () => listOf(ed.view()).flatMap((v) => v.cursors.map((c) => cursorInfo(v, c)));
    // The active split's viewport, in cells as the editor counts them.
    /** const getViewport: () => {
     *   height: Number,
     *   leftColumn: Number,
     *   topByte: Number,
     *   topLine: Number | Null,
     *   width: Number,
     * } | Null */
    const getViewport = () => {
      for (const v of listOf(ed.view())) {
        const m = v.pane.metrics();
        const L = listOf(v.buf.text);
        const i = L.map((x) => x.indexOf(v.top)).at(0) ?? -1;
        const topLine = i < 0 ? null : L.flatMap((x) => listOf(x.firstLine)).map((f) => f + i).at(0) ?? null;
        return { topByte: v.top, topLine, leftColumn: v.left, width: m.cols, height: m.rows };
      }
      return null;
    };
    const names = newHandlerNames();
    /** const api: WebEditorAPI */
    const api = {
      // ---------------------------------------------------------- strings and logs
      // (`t(key, ...args)`: a plugin passes one map of the `%{name}`
      // values, or nothing.)
      t: (key, ...args) => {
        const values = args.at(0);
        return t(key, values === undefined ? noArgs() : values);
      },
      debug: (msg) => { console.debug(`[${plugin}] ${msg}`); },
      info: (msg) => { console.info(`[${plugin}] ${msg}`); },
      warn: (msg) => { console.warn(`[${plugin}] ${msg}`); },
      error: (msg) => { console.error(`[${plugin}] ${msg}`); },
      setStatus: (msg) => { ed.setStatus(msg); },

      // ---------------------------------------------------------- commands, actions and hooks
      // Its command in the palette (its description is the editor's
      // tooltip, which the palette has no place for).
      // One registered in a context is listed only while it is set (or
      // the focused buffer's mode is of its name). Its handler is an
      // action a key binding can name, as in the editor: a key the
      // editor's keymap binds to it runs the command.
      registerCommand: (name, _description, handler, context, _options) => {
        const ctx = orNull(context);
        const listed = () => ctx === null || this.contexts.has(ctx) || listOf(ed.view()).some((v) => ed.modeOf(ed.activePane(), v.buf) === ctx);
        const id = `${plugin}.${handler}`;
        ed.addCommand(id, { title: named(name), run: asCommand(() => this.call(plugin, handler, callBare)), source: plugin, hidden: () => !listed() });
        ed.pluginAction(handler, id);
        this.commandIds.set(`${plugin}\u0000${name}`, id);
        return true;
      },
      // The plugin's own command of that name goes from the palette (one
      // it never registered: false).
      unregisterCommand: (name) => {
        const key = `${plugin}\u0000${name}`;
        for (const id of listOf(orNull(this.commandIds.get(key)))) {
          this.commandIds.delete(key);
          ed.removeCommand(id);
          return true;
        }
        return false;
      },
      setContext: (name, active) => {
        this.ownContexts.add(name);
        if (active) this.contexts.add(name); else this.contexts.delete(name);
        return true;
      },
      // An action this client has no command for is refused: the editor
      // would run it.
      executeAction: (name) => {
        if (action(name) === null) throw new Error(`executeAction(${JSON.stringify(name)}): an action this client does not have`);
        return true;
      },
      executeActions: (actions) => {
        let all = true;
        let chain = Promise.resolve(true);
        for (const a of actions) {
          for (let i = 0; i < (a.count ?? 1); i++) {
            if (actionCommands(a.action).length === 0) { all = false; continue; }
            chain = chain.then(() => action(a.action) ?? Promise.resolve(false));
          }
        }
        return all;
      },
      // A buffer mode's keys, each running the plugin's handler of that
      // name, else the editor's action, as the editor reads them
      // (`keys.parse`): a plugin's panel holds a chord's keys as they
      // come (widget_runtime.js); a plain buffer takes single keys. (A
      // sidebar section's are read by the server, `widget.mode`.) A binding's third element: "shortcut" (a panel's
      // dialog-wide key, ahead of its focused control), or "on:a,b" (on a
      // panel, only while control a or b has its focus), as the editor
      // reads them.
      defineMode: (name, bindings, readOnly, _allowTextInput, inheritNormalBindings, _holdKeys) => {
        const scopeOf = (b) => (typeof b[2] === "string" && b[2].startsWith("on:") ? b[2].slice(3).split(",").map((w) => w.trim()).filter((w) => w !== "") : []);
        // A read-only mode edits nothing it is on.
        ed.setReadOnly(name, readOnly === true);
        const usable = bindings;
        /** const runCommand: (String) => Undefined */
        const runCommand = (command) => {
          if (handlerOf(scope, command).length > 0) { this.call(plugin, command, callBare); return; }
          if (action(command) === null) logged(plugin, name, new Error(`no handler or action ${command}`));
        };
        rpc("keys.parse", { keys: usable.map((b) => b[0]) }).then(({ keys, labels }) => {
          /** const byCommand: Map<String, String> */
          const byCommand = new Map();
          usable.forEach((b, i) => { for (const l of listOf(labels[i])) if (!byCommand.has(b[1])) byCommand.set(b[1], l); });
          this.modeLabels.set(name, byCommand);
          ed.setModeKeys(name, usable.flatMap((b, i) => listOf(keys[i]).flatMap(pageChord).map((key) => ({ key, run: () => { runCommand(b[1]); }, shortcut: b[2] === "shortcut", on: scopeOf(b) }))));
        }).catch((e) => { logged(plugin, "defineMode", e); });
        return true;
      },
      // ---------------------------------------------------------- widget panels
      // Every plugin panel is the page's own, drawn by its widget runtime
      // (widget_runtime.js): a pane's, a floating one, a sidebar section,
      // a prompt's toolbar.
      // A spec the editor would refuse is refused as the editor refuses it:
      // said in the log, and `false` (not thrown at the plugin).
      mountWidgetPanel: (panelId, bufferId, spec, options) => refusedSpec(plugin, "mountWidgetPanel", () => this.mountPanel(plugin, panelId, bufferId, spec, options)),
      updateWidgetPanel: (panelId, spec) => refusedSpec(plugin, "updateWidgetPanel", () => {
        for (const p of ed.runtime.get(plugin, panelId)) { p.update(ed.runtime.spec(spec)); return true; }
        return false;
      }),
      unmountWidgetPanel: (panelId) => {
        for (const p of ed.runtime.get(plugin, panelId)) {
          ed.runtime.unmount(p);
          for (const id of listOf(p.holder.bufferId)) ed.renderBuffer(id);
          return true;
        }
        return false;
      },
      widgetMutate: (panelId, mutation) => {
        for (const p of ed.runtime.get(plugin, panelId)) { ed.runtime.mutate(p, mutation); return true; }
        return false;
      },
      widgetCommand: (panelId, action) => {
        for (const p of ed.runtime.get(plugin, panelId)) { ed.runtime.command(p, action); return true; }
        return false;
      },
      // ---------------------------------------------------------- sidebar sections
      // A section of the sidebar under the explorer (sections.js), and a
      // floating panel (floating.js: centred, anchored, or the left dock);
      // the floating calls answer either.
      mountSidebarSection: (panelId, spec, title, rows, opts) => refusedSpec(plugin, "mountSidebarSection", () => this.mountSection(plugin, panelId, spec, title, rows, opts)),
      mountFloatingWidget: (panelId, spec, widthPct, heightPct, asDock, focusMarker, title, closable, startBlurred, mode, labelAlign) => refusedSpec(plugin, "mountFloatingWidget", () => this.mountFloat(plugin, panelId, spec, widthPct, heightPct, [asDock, focusMarker, title, closable, startBlurred, mode, labelAlign])),
      updateFloatingWidget: (panelId, spec) => refusedSpec(plugin, "updateFloatingWidget", () => {
        for (const f of ed.floats.get(plugin, panelId)) { f.panel.update(ed.runtime.spec(spec)); return true; }
        for (const s of ed.sections.get(plugin, panelId)) { s.panel.update(ed.runtime.spec(spec)); return true; }
        return false;
      }),
      unmountFloatingWidget: (panelId) => {
        for (const f of ed.floats.get(plugin, panelId)) { ed.floats.unmount(f); return true; }
        for (const s of ed.sections.get(plugin, panelId)) { ed.sections.unmount(s); return true; }
        return false;
      },
      floatingPanelControl: (panelId, op, arg) => this.panelControl(plugin, panelId, op, arg),
      getPanelFocusKey: (panelId) => ed.runtime.get(plugin, panelId).map((p) => p.focusKey).at(0) ?? "",
      isSidebarSectionShown: (panelId) => ed.sections.get(plugin, panelId).some((s) => ed.sections.seen(s)),
      setPromptToolbar: (spec) => refusedSpec(plugin, "setPromptToolbar", () => this.promptToolbar(plugin, spec)),
      toggleOverlayToolbarWidget: (key) => {
        for (const p of listOf(this.prompt)) for (const w of p.toolbar) { ed.runtime.toggleKey(w, key); return true; }
        return false;
      },
      getKeybindingLabel: keybindingLabel,
      // The editor's configuration for this workspace with this session's
      // over it (`config.get`), as the server lays it; its `theme` the one
      // the page is painted in (the skin's, skins.js), so a plugin that
      // reads colours by it reads the page's. (The terminal's stays the
      // configuration's: `setSetting` / `saveSetting` write that.)
      getConfig: () => parsed(JSON.stringify({ ...ed.editorConfig(), theme: ed.themeKey() })),
      // A setting for this session (the editor's runtime layer, kept by
      // the server: `config.set`): over the configuration once answered,
      // not written to the user's file; refused as the editor refuses it,
      // said in the status bar.
      setSetting: (path, value) => {
        if (typeof path !== "string" || path.split(".").some((k) => k === "")) throw new Error(`setSetting(${JSON.stringify(path)}): not a dotted setting path`);
        /** const json: Json */
        const json = JSON.parse(JSON.stringify(value ?? null));
        this.changeSession(rpcIn(windowOf(ed), "config.set", { path, value: json }), (why) => { ed.setStatus(why); });
        return true;
      },
      saveSetting: (path, value) => {
        if (typeof path !== "string") throw new Error(`saveSetting(${JSON.stringify(path)}): not a dotted setting path`);
        return this.saveSetting(path, value);
      },
      // The release notes this editor was built with.
      releaseNotes: () => structuredClone(this.releaseNotes),

      on: (event, h) => {
        this.hooks.set(event, [...(this.hooks.get(event) ?? []), { plugin, name: nameHandler(scope, names, h) }]);
      },
      off: (event, h) => {
        for (const name of handlerNamed(names, h)) {
          const before = this.hooks.get(event) ?? [];
          const after = before.filter((x) => !(x.plugin === plugin && x.name === name));
          this.hooks.set(event, after);
          return after.length !== before.length;
        }
        return false;
      },

      // ---------------------------------------------------------- buffers and the workspace
      getActiveBufferId: () => this.activeBufferId(),
      getBufferPath: (id) => bufferPath(id),
      getCwd: () => ed.root(),
      // Paths are the server's, whichever filesystem a plugin names.
      authorityPath: (p) => p,
      localPath: (p) => p,
      // A path of a window: its workspace's, as every path here is.
      windowPath: (_win, p) => p,
      // "This computer" is the browser's: the file is read from the
      // workspace and handed to the browser (hand_over.js), which shows a
      // PDF or a picture in a tab of its own and downloads anything else.
      openInSystemApp: (given) => inOrderIn(this, plugin, "openInSystemApp", async (win) => {
        // (A path is a string here, whatever kind of path it names.)
        const w = viewOf(given);
        const path = w.kind === "string" ? w.value : "";
        /** let done: OpenInSystemAppResult */
        let done = { kind: "opened" };
        try {
          if (path === "") throw new Error("openInSystemApp: the path is not a string");
          const { data64 } = await rpcIn(win, "fs.read_bytes", { path });
          handOver(path, bytesOf(data64));
        } catch (e) {
          /** const failed: OpenInSystemAppResult */
          const failed = { kind: "failed", error: failure(e) };
          done = failed;
        }
        return done;
      }),
      // The files are the server's: these answer with a promise of what
      // the editor answers at once (a plugin awaits them), each made in
      // the order the plugin made its calls, as the editor makes them, in
      // the window shown as the plugin made it.
      readFile: (path) => inOrderIn(this, plugin, "readFile", async (win) => {
        /** let text: String | Null */
        let text = null;
        try { text = (await rpcIn(win, "fs.read", { path })).text; } catch (_e) { /* none */ }
        return text;
      }),
      // A file's bytes, as base64 (`fs.read_bytes` answers them so).
      readFileBase64: (path) => inOrderIn(this, plugin, "readFileBase64", async (win) => {
        /** let data64: String | Null */
        let data64 = null;
        try { data64 = (await rpcIn(win, "fs.read_bytes", { path })).data64; } catch (_e) { /* none */ }
        return data64;
      }),
      fileExists: (path) => inOrderIn(this, plugin, "fileExists", async (win) => {
        try { return (await rpcIn(win, "fs.stat", { path })).exists === true; } catch (_e) { return false; }
      }),
      // `{isFile, isDir, size, readonly}` (none: no such path).
      fileStat: (path) => inOrderIn(this, plugin, "fileStat", async (win) => {
        try {
          const st = await rpcIn(win, "fs.stat", { path });
          return st.exists === true ? { isFile: st.dir !== true, isDir: st.dir === true, size: st.size, readonly: st.readonly } : null;
        } catch (_e) { return null; }
      }),
      // A folder's entries, as the editor reads them (`plugin.read_dir`).
      readDir: (path) => inOrderIn(this, plugin, "readDir", async (win) => {
        try { return (await rpcIn(win, "plugin.read_dir", { path })).entries; } catch (_e) { return []; }
      }),
      // The git repositories nested below `root` (`fs.sub_repos`: the
      // editor's own scan, on the workspace's host).
      discoverSubRepos: (root, maxDepth) => inOrderIn(this, plugin, "discoverSubRepos", async (win) => (await rpcIn(win, "fs.sub_repos", { root, max_depth: typeof maxDepth === "number" ? maxDepth : null })).files),
      utf8ByteLength: (text) => byteLen(text),
      // Each buffer open in the window shown (the plugins see that one).
      listBuffers: (windowId) => {
        if (windowId !== undefined && windowId !== null && windowId !== windowOf(this.editor)) throw new Error(`listBuffers: window ${windowId} is not the one shown`);
        return [...ed.buffers()].map((b) => this.bufferInfo(b));
      },
      // The plugin's state of the window shown, kept with the workspace by
      // the server (`window_state.*`: in its file, where the editor's
      // windows keep theirs). Read the first time the window is shown, as
      // the editor reads it when its window starts; a value set is read
      // back at once.
      getWindowState: (key) => this.readWindowState(plugin, key),
      setWindowState: (key, value, windowId) => this.writeWindowState(plugin, key, value, windowId ?? null),
      // A new file (its folders made): false when the path is there.
      writeFile: (path, content) => inOrderIn(this, plugin, "writeFile", async (win) => {
        try {
          if ((await rpcIn(win, "fs.stat", { path })).exists === true) return false;
          await rpcIn(win, "fs.write", { path, text: content });
          return true;
        } catch (e) {
          logged(plugin, "writeFile", e);
          return false;
        }
      }),
      getDataDir: () => this.dataDir,
      getCurrentLocale: () => this.locale,
      getHomeDir: () => this.homeDir,
      // The server's environment, where this client's programs run.
      // (Unset: `null`, as the editor's `getEnvAsync` answers it.)
      getEnv: (name) => inOrder(this, plugin, "getEnv", async () => {
        /** const value: String | Null | Undefined */
        const value = (await rpc("env.get", { name })).value;
        return value === undefined ? null : value;
      }),
      // The host the workspace is on, as the editor's window names it.
      getAuthorityLabel: () => ed.authorityLabel(),
      terminalsRunElsewhere: () => ed.terminalsRunElsewhere(),
      // The window's Workspace Trust, as the editor's snapshot gives it.
      workspaceTrustLevel: (path) => ed.trustLevel(path ?? null),
      workspaceTrustChosen: (path) => ed.trustChosen(path ?? null),
      // The user asked for something that runs `program`, which needs the
      // project trusted: the page asks them, or says so.
      requestWorkspaceTrust: (program, path) => {
        ed.askToRun(windowOf(ed), program, path ?? null).catch((e) => { logged(plugin, "requestWorkspaceTrust", e); });
        return true;
      },
      // The plugins' namespaced state, in the editor's data folder: read
      // as the plugins load, answered at once, written through (a value
      // the server refuses is dropped once it says so).
      stateGet: (ns, key) => found(this.pluginState.get(ns)).flatMap((m) => found(m.get(key))).at(0) ?? null,
      stateKeys: (ns) => [...found(this.pluginState.get(ns)).flatMap((m) => [...m.keys()])],
      stateSet: (ns, key, value) => this.writePluginState(plugin, ns, key, String(value)),
      stateDelete: (ns, key) => this.writePluginState(plugin, ns, key, null),
      // The plugin's global state, kept in the editor's data folder by the
      // server (`global_state.*`, as the editor keeps it). Read as the
      // plugins load; a value set is read back at once.
      getGlobalState: (key) => found(this.globalState.get(plugin)).flatMap((m) => found(m.get(key))).at(0),
      getGlobalStateKeys: () => [...found(this.globalState.get(plugin)).flatMap((m) => [...m.keys()])].sort(),
      pluginName: () => plugin,
      // A row in a menu of the menu bar (`menuItemOf`); a menu the bar
      // does not have takes none, as in the editor.
      addMenuItem: (opts) => {
        for (const item of menuItemOf(opts, ed.pluginActions(), (name) => ed.menuContext(name))) return ed.addMenuRow(item.menu, item.submenu, item.row, item.next);
        return false;
      },
      // The editor's confirmation dialog, as this client asks a question
      // (its prompt): its buttons checked as the editor checks them, the
      // first that is not destructive selected; the answer, or the last
      // button for Esc, heard as `confirm_result`.
      showConfirm: (opts) => {
        const o = fieldsOf(opts, "showConfirm: its options");
        const id = fieldOf(o, "id"), title = fieldOf(o, "title"), message = fieldOf(o, "message"), detail = fieldOf(o, "detail"), list = fieldOf(o, "buttons");
        if (id.kind !== "string" || title.kind !== "string" || message.kind !== "string" || list.kind !== "list") throw new TypeError("showConfirm: `id`, `title` and `message` are strings and `buttons` a list");
        const buttons = list.items.map((b) => {
          const f = fieldsOf(b, "showConfirm: a button");
          const bid = fieldOf(f, "id"), blabel = fieldOf(f, "label"), destructive = fieldOf(f, "destructive");
          if (bid.kind !== "string" || blabel.kind !== "string") throw new TypeError("showConfirm: a button's `id` and `label` are strings");
          return { id: bid.value, label: blabel.value, destructive: destructive.kind === "boolean" && destructive.value };
        });
        if (buttons.length === 0) throw new Error("showConfirm: there must be a button");
        if (new Set(buttons.map((b) => b.id)).size !== buttons.length) throw new Error("showConfirm: button ids must be unique");
        const last = buttons[buttons.length - 1];
        if (last.destructive) throw new Error("showConfirm: the last button (what Esc chooses) must not be destructive");
        const first = buttons.find((b) => !b.destructive)?.id ?? last.id;
        const said = [title.value, message.value, ...(detail.kind === "string" ? [detail.value] : [])].join(" — ");
        pickAmong(ed.prompt, said, buttons.map((b) => ({ label: b.label, detail: b.destructive ? "destructive" : "", value: b.id })), first).then((picked) => {
          this.fire({ hook: "confirm_result", args: { id: id.value, button_id: picked.at(0) ?? last.id } });
        }).catch((e) => { logged(plugin, "showConfirm", e); });
        return true;
      },
      // A popup of actions, its options checked as the editor checks them
      // (an unknown field, or two actions under one id, throw). One that
      // comes up by itself (`focus: false`, a notice) is put up in the
      // page's bottom right without the keyboard, shown while its buffer
      // is active (`buffer_id`; none: over every buffer), and answered by
      // its buttons or Esc. One that takes the keyboard asks in the
      // prompt, as `showConfirm` does. The action chosen, or "dismissed",
      // heard as `action_popup_result`.
      showActionPopup: (opts) => {
        const o = fieldsOf(opts, "showActionPopup: its options");
        for (const k of Object.keys(o)) if (!ACTION_POPUP_FIELDS.includes(k)) throw new TypeError(`showActionPopup: unknown field \`${k}\``);
        const id = fieldOf(o, "id"), title = fieldOf(o, "title"), message = fieldOf(o, "message"), list = fieldOf(o, "actions");
        const buffer = fieldOf(o, "buffer_id"), focus = fieldOf(o, "focus");
        if (id.kind !== "string" || title.kind !== "string" || message.kind !== "string" || list.kind !== "list") throw new TypeError("showActionPopup: `id`, `title` and `message` are strings and `actions` a list");
        if (buffer.kind !== "none" && buffer.kind !== "number") throw new TypeError("showActionPopup: `buffer_id` is a number");
        if (focus.kind !== "none" && focus.kind !== "boolean") throw new TypeError("showActionPopup: `focus` is a boolean");
        const actions = list.items.map((a) => {
          const f = fieldsOf(a, "showActionPopup: an action");
          const aid = fieldOf(f, "id"), label = fieldOf(f, "label");
          if (aid.kind !== "string" || label.kind !== "string") throw new TypeError("showActionPopup: an action's `id` and `label` are strings");
          return { id: aid.value, label: label.value };
        });
        if (new Set(actions.map((a) => a.id)).size !== actions.length) throw new Error("showActionPopup: action ids must be unique");
        const answer = (actionId) => { this.fire({ hook: "action_popup_result", args: { popup_id: id.value, action_id: actionId } }); };
        if (focus.kind === "boolean" && !focus.value) {
          ed.showNotice({ key: id.value, title: title.value, message: message.value, actions, buffer: buffer.kind === "number" ? [buffer.value] : [], answer });
          return true;
        }
        const said = message.value === "" ? title.value : `${title.value} — ${message.value}`;
        pickAmong(ed.prompt, said, actions.map((a) => ({ label: a.label, detail: "", value: a.id })), null).then((picked) => {
          answer(picked.at(0) ?? "dismissed");
        }).catch((e) => { logged(plugin, "showActionPopup", e); });
        return true;
      },
      // The notice put up under `id` goes, unanswered.
      closeActionPopup: (id) => { ed.closeNotice(id); return true; },
      // A machine to run commands on and read files from (the editor's
      // remote agent, its own window's authority): this client reaches
      // only its workspace's files, through the server, and has no
      // machine to hand a plugin. Refused.
      openMachine: (_spec) => Promise.reject(new Error("openMachine: a machine of its own is not supported by this client")),
      setGlobalState: (key, value) => {
        const kept = value === null || value === undefined ? null : structuredClone(value);
        const state = this.globalState.get(plugin) ?? new Map();
        if (kept === null) state.delete(key); else state.set(key, kept);
        this.globalState.set(plugin, state);
        rpc("global_state.set", { plugin, key, value: kept }).catch((e) => { logged(plugin, "setGlobalState", e); });
        return true;
      },
      // The plugin's settings fields, each read as the editor reads it.
      defineConfigBoolean: (name, options) => defineConfig("defineConfigBoolean", name, options),
      defineConfigInteger: (name, options) => defineConfig("defineConfigInteger", name, options),
      defineConfigNumber: (name, options) => defineConfig("defineConfigNumber", name, options),
      defineConfigString: (name, options) => defineConfig("defineConfigString", name, options),
      defineConfigEnum: (name, options) => defineConfig("defineConfigEnum", name, options),
      defineConfigStringArray: (name, options) => defineConfig("defineConfigStringArray", name, options),
      defineConfigMap: (name, options) => defineConfig("defineConfigMap", name, options),
      getPluginConfig,
      // The editor's windows: the server's workspaces (the one this page
      // shows is the active one).
      listWindows: () => windowsOf(ed, this.preparing),
      // Every workspace is listed from the start.
      loadWorkspaces: async () => undefined,
      // The window in front, as the dock moves it (the page goes there).
      setActiveWindow: (id) => this.setFront(id),
      // (No wipe: the page shows the other window in place.)
      setActiveWindowAnimated: (id, _fromEdge) => this.setFront(id),
      // This client has no Next / Previous Window to order.
      setWindowCycleOrder: (ids) => { this.cycleOrder = [...ids]; return true; },
      closeWindow: (id) => this.closeWindow(plugin, id),
      deleteWorkspace: (root) => {
        tracked(this, rpc("workspace.forget", { root })).catch((e) => { logged(plugin, "deleteWorkspace", e); });
        return true;
      },
      signalWindow: (id, signal) => {
        if (this.preparing.has(id)) return true;
        tracked(this, rpc("workspace.signal", { workspace: id, signal })).catch((e) => { logged(plugin, "signalWindow", e); });
        return true;
      },
      // A request of the workspace server, as one of its clients; what it
      // tells them comes in `workspace_server_event`.
      workspaceServer: (op, args) => tracked(this, rpc(op, args ?? {})),
      // The dock: open when a panel is in it, or held for one at launch;
      // its width in cells as the page lays it out (0: not open).
      dockOpen: () => ed.floats.docked() || this.dockReserved,
      dockCols: () => (ed.floats.docked() ? Math.floor(ed.floats.host.dockWidth() / ed.metrics().cw) : 0),
      // A placeholder window, its id the server's (`window.mint`): the
      // workspace opened for it takes it.
      createPreparingWindow: (o) => tracked(this, (async () => {
        /** const minted: MintedWindow */
        const minted = await rpc("window.mint", {});
        const id = minted.id;
        const made = { id, label: o.label, root: o.root, message: o.message ?? "", failed: false };
        this.preparing.set(id, made);
        if (o.activate === true) this.front = [id];
        return { windowId: id, bufferId: 0 };
      })()),
      setWindowPreparing: (id, message, label, failed, done) => {
        const p = this.preparing.get(id);
        if (p === undefined) return true;
        if (done) { this.preparing.delete(id); return true; }
        p.message = message;
        p.failed = failed;
        if (label !== null && label !== "") p.label = label;
        return true;
      },
      createWindowWithTerminal: (o) => tracked(this, (async () => {
        const cwd = o.cwd ?? o.root;
        const adoptWindow = o.adoptWindow;
        if (cwd !== o.root) throw new Error(`createWindowWithTerminal: a terminal starts in its workspace's folder here, not ${cwd}`);
        if (o.env !== undefined && o.env !== null && Object.keys(o.env).length > 0) throw new Error("createWindowWithTerminal: this client starts no terminal with an environment of its own");
        const { workspace, terminal } = await this.openWindow({
          root: o.root, label: o.label ?? "", host: { kind: "local" }, command: o.command ?? [], resume: o.resume ?? [],
          adopt: adoptWindow === undefined || adoptWindow === null ? [] : [adoptWindow],
        });
        return { windowId: workspace.id, terminalId: terminal, bufferId: 0 };
      })()),
      createTerminal: (o) => tracked(this, (async () => {
        // (The options may be left out: none of their fields is needed.)
        /** const opts: CreateTerminalOptions */
        const opts = o ?? {};
        const target = opts.windowId ?? this.activeWindow();
        const w = windowsOf(ed, this.preparing).find((x) => x.id === target);
        if (w === undefined || this.preparing.has(target)) throw new Error(`createTerminal: no window ${target}`);
        if (opts.cwd !== undefined && opts.cwd !== null && opts.cwd !== w.root) throw new Error(`createTerminal: a terminal starts in its workspace's folder here, not ${opts.cwd}`);
        if (opts.env !== undefined && opts.env !== null && Object.keys(opts.env).length > 0) throw new Error("createTerminal: this client starts no terminal with an environment of its own");
        const command = opts.command ?? [];
        const resume = opts.resume ?? [];
        // Its name: the title asked for, else the terminal's own.
        const name = opts.title ?? null;
        if (windowOf(ed) === target) {
          const id = await ed.runInTerminal(name, command.length > 0 ? shLine(command) : null, resume.length > 0 ? shLine(resume) : null);
          return terminalOpened(id);
        }
        const { term } = await rpcIn(target, "term.open", { name, command: command.length > 0 ? shLine(command) : null, resume: resume.length > 0 ? shLine(resume) : null });
        return terminalOpened(term);
      })()),
      // A workspace on another machine, opened as a new window, in front
      // (`spec.window`; a window re-pointed elsewhere is the editor's own).
      attachRemoteAgent: (spec) => tracked(this, (async () => {
        const t = spec.transport;
        if (t.kind !== "ssh") throw new Error(`attachRemoteAgent: this client reaches no ${t.kind} host`);
        if (spec.window !== true) throw new Error("attachRemoteAgent: this client opens a remote workspace as a window of its own");
        const target = `${t.user ? `${t.user}@` : ""}${t.host.includes(":") ? `[${t.host}]` : t.host}${t.port ? `:${t.port}` : ""}`;
        /** const host: HostSpec */
        const host = { kind: "ssh", target, identity: t.identity_file ?? null, options: t.extra_args ?? [] };
        const attempt = ++this.attaching;
        const { workspace } = await this.openWindow({
          root: t.remote_path ?? "~", label: spec.label ?? "", host, command: spec.command ?? [], resume: [],
          adopt: spec.adopt_window === undefined || spec.adopt_window === null ? [] : [spec.adopt_window],
        });
        if (attempt !== this.attaching) {
          this.front = [];
          await this.editor.closeWorkspace(workspace.id);
          throw new Error("cancelled");
        }
        this.attaching = 0;
      })()),
      cancelRemoteAgent: () => { if (this.attaching > 0) this.attaching++; },
      // (As `readFile`: so a process the plugin starts after finds them
      // done.)
      createDir: (path) => inOrderIn(this, plugin, "createDir", async (win) => {
        try { return (await rpcIn(win, "plugin.create_dir", { path })).ok; } catch (e) { logged(plugin, "createDir", e); return false; }
      }),
      replaceFile: (path, content) => inOrderIn(this, plugin, "replaceFile", async (win) => {
        try { return (await rpcIn(win, "plugin.replace_file", { path, text: content })).ok; } catch (e) { logged(plugin, "replaceFile", e); return false; }
      }),
      // A binary file's bytes, as base64 (`plugin.replace_file` takes them so).
      replaceFileBase64: (path, data64) => inOrderIn(this, plugin, "replaceFileBase64", async (win) => {
        try { return (await rpcIn(win, "plugin.replace_file", { path, data64 })).ok; } catch (e) { logged(plugin, "replaceFileBase64", e); return false; }
      }),
      // A process on this computer (the server's), whatever host the
      // workspace is on, as the editor runs it (`proc.run` with `host`),
      // started after the plugin's commands still being applied (a file it
      // wrote for it). Its result as the editor gives it: -1 when not run.
      spawnHostProcess: (command, args, cwd, stderrTo) => {
        if (stderrTo !== undefined && stderrTo !== null) throw new Error(`spawnHostProcess("${command}"): this client sends no process's errors to a file`);
        const win = windowOf(ed);
        const started = this.tail.then(() => ed.startHostProcess(win, command, args ?? [], cwd === undefined || cwd === null ? [] : [cwd]));
        const { id, done } = this.command(win, started);
        return commandHandle(started, (r) => ({ stdout: r.stdout, stderr: r.stderr, exit_code: r.code }), id, done);
      },
      // A program kept running beside the editor (a language server, a
      // LilyPond session), on the workspace's host, its standard streams
      // piped: what it prints is heard as `onProcessStdout` and
      // `onProcessStderr` (as it comes), `writeProcessStdin` writes to it,
      // and its result is its exit (-1: it never started, or was killed).
      spawnBackgroundProcess: (command, args, cwd, stdin) => {
        const pid = this.nextProcess++;
        const hear = (stream, text) => {
          if (text === "") return;
          if (stream === "err") this.fire({ hook: "onProcessStderr", args: { process_id: pid, data: text } });
          else this.fire({ hook: "onProcessStdout", args: { process_id: pid, data: text } });
        };
        const started = this.tail.then(() => ed.startPipe(windowOf(ed), command, args ?? [], cwd ? [cwd] : [], stdin === true, hear));
        this.processes.set(pid, {
          window: windowOf(ed), kill: async () => (await started).kill(),
          write: [async (text) => { await (await started).write(text); }], writes: Promise.resolve(undefined),
        });
        const result = (async () => {
          let code = -1;
          try { code = (await (await started).result).code ?? -1; } catch (e) { logged(plugin, `spawnBackgroundProcess("${command}")`, e); }
          this.processes.delete(pid);
          return { process_id: pid, exit_code: code };
        })();
        return {
          processId: pid,
          result,
          kill: async () => this.killProcess(pid),
          // (`result` never rejects: a process that could not start ends
          // with -1. So a rejection handler is taken and never called.)
          then: (ok, _failed) => result.then(ok),
        };
      },
      writeProcessStdin: (pid, text) => {
        const p = this.processes.get(pid);
        if (p === undefined) return false;
        // (A command's input is not piped: nothing to write it to.)
        for (const write of p.write) {
          p.writes = p.writes.then(() => write(text)).catch((e) => { logged(plugin, "writeProcessStdin", e); });
          return true;
        }
        return false;
      },
      isProcessRunning: (pid) => this.processes.has(pid),
      // (Whether the kill was sent: the process is not running from then on,
      // as the editor forgets one it kills.)
      killProcess: (pid) => { const had = this.processes.has(pid); void this.killProcess(pid); return had; },
      killBackgroundProcess: (pid) => { const had = this.processes.has(pid); void this.killProcess(pid); return had; },
      // Pictures programs draw with the kitty graphics protocol, run on
      // this computer (the server's) in a terminal no pane shows, as the
      // editor runs them (`image.capture`), at this client's cell size in
      // device pixels; each kept by a handle, as the editor keeps it, until
      // it is let go (or pushed out). The program runs after the plugin's
      // commands still being applied, as `spawnHostProcess` does.
      captureProgramImage: (command, args, cols, rows) => {
        const { cw, lh } = ed.metrics();
        const dpr = window.devicePixelRatio > 0 ? window.devicePixelRatio : 1;
        const cell = [Math.max(1, Math.round(cw * dpr)), Math.max(1, Math.round(lh * dpr))];
        const win = windowOf(ed);
        return this.tail
          .then(() => rpcIn(win, "image.capture", { program: command, args: args ?? [], cols, rows, cell }))
          .then((r) => {
            const handle = ++this.nextImage;
            const url = URL.createObjectURL(new Blob([bytesOf(r.png64)], { type: "image/png" }));
            this.programImages.set(handle, { url, cols: r.cols, rows: r.rows, placed: false });
            for (const [old, img] of this.programImages) {
              if (this.programImages.size <= PROGRAM_IMAGES) break;
              this.programImages.delete(old);
              if (!img.placed) URL.revokeObjectURL(img.url);
            }
            return { handle, cols: r.cols, rows: r.rows };
          });
      },
      // A PNG file on the server's computer, as the editor reads one
      // (`image.load`), kept by a handle as a program's picture is.
      loadImageFile: (path, cols, rows) => {
        const { cw, lh } = ed.metrics();
        const dpr = window.devicePixelRatio > 0 ? window.devicePixelRatio : 1;
        const cell = [Math.max(1, Math.round(cw * dpr)), Math.max(1, Math.round(lh * dpr))];
        const win = windowOf(ed);
        return this.tail
          .then(() => rpcIn(win, "image.load", { path, cols, rows, cell }))
          .then((r) => {
            const handle = ++this.nextImage;
            const url = URL.createObjectURL(new Blob([bytesOf(r.png64)], { type: "image/png" }));
            this.programImages.set(handle, { url, cols: r.cols, rows: r.rows, placed: false });
            for (const [old, img] of this.programImages) {
              if (this.programImages.size <= PROGRAM_IMAGES) break;
              this.programImages.delete(old);
              if (!img.placed) URL.revokeObjectURL(img.url);
            }
            return { handle, cols: r.cols, rows: r.rows };
          });
      },
      // A page a plugin lays out, measured and written in the server's
      // fonts, as the editor does it in its own (`typeset.measure`,
      // `typeset.render`); a preview's picture is written on the server's
      // computer, where `loadImageFile` reads it.
      typesetMeasure: (request) => rpcIn(windowOf(ed), "typeset.measure", { request }),
      typesetRender: (request) => rpcIn(windowOf(ed), "typeset.render", { request }),
      typesetFonts: () => rpcIn(windowOf(ed), "typeset.fonts", {}),
      // As the editor shows one: blank virtual lines under the line at
      // `position` (one fewer when it covers the line's own row, at least
      // one), first among the line's lines below, and the picture over
      // them (view.js `renderPictures`); gone when they are cleared.
      placeProgramImage: (bufferId, position, handle, namespace, composeOnly, overLine) => {
        const img = this.programImages.get(handle);
        if (img === undefined) { console.debug(`[${plugin}] placeProgramImage: no picture for handle ${handle}`); return false; }
        // Used: the most recent now.
        this.programImages.delete(handle);
        this.programImages.set(handle, img);
        for (const b of found(ed.buffer(bufferId))) {
          const over = overLine === true, compose = composeOnly === true;
          /** let first: Number[] */
          let first = [];
          for (let row = 0; row < Math.max(1, img.rows - (over ? 1 : 0)); row++) {
            const id = b.decor.addLine({ ns: `vline:${namespace}`, pos: position, above: false, text: "", style: plainStyle(null, null), parts: [], when: compose ? "compose" : "always", order: PICTURE_ORDER + row, glyph: [] });
            if (first.length === 0) first = [id];
          }
          for (const id of first) b.decor.placePicture(id, { url: img.url, cols: img.cols, rows: img.rows, overLine: over, compose });
          img.placed = true;
          ed.renderBuffer(bufferId);
          return true;
        }
        return false;
      },
      releaseProgramImage: (handle) => {
        for (const img of found(this.programImages.get(handle))) {
          this.programImages.delete(handle);
          if (!img.placed) URL.revokeObjectURL(img.url);
        }
        return true;
      },
      pathJoin: joinArgs,
      pathDirname,
      pathBasename,
      pathExtname,
      pathIsAbsolute: (p) => p.startsWith("/"),
      // The editor's own conversions (fresh-core, in the client's module).
      fileUriToPath: (uri) => fileUriToPath(ed.wasm, uri),
      pathToFileUri: (p) => pathToFileUri(ed.wasm, p),
      // The language servers' diagnostics of every file they reported on,
      // open or not, by its URI, in their terms: kept by the server
      // (`lsp.published`), as the editor keeps them.
      getAllDiagnostics: () => [...ed.published()].flatMap(([uri, items]) => items.map((d) => diagnosticOf(uri, d))),

      getCursorPosition: () => listOf(ed.view()).map((v) => v.primary.pos).at(0) ?? 0,
      getBufferLength: (bufferId) => found(ed.buffer(bufferId)).map((b) => b.len).at(0) ?? 0,
      // (The held text, else the server's.)
      getBufferText: async (bufferId, start, end) => {
        for (const b of found(ed.buffer(bufferId))) return b.textAsync(start ?? 0, end ?? b.len);
        throw new Error(`no buffer ${bufferId}`);
      },
      // The buffer of the file at `path` (0: none open).
      findBufferByPath: (path) => [...ed.buffers()].find((b) => filePath(b.origin).includes(path))?.id ?? 0,
      // Two files' buffers compared by the server, in their own bytes
      // (`doc.compare`: the editor's own diff), once every edit made here
      // to either is sequenced; each side's version is its log version
      // (`replaceRange`'s `expectedVersion`). A buffer with no document
      // there (a plugin's) is refused.
      compareBuffers: async (leftId, rightId) => {
        const replica = (id) => {
          for (const b of found(ed.buffer(id))) {
            for (const f of b.file) return f;
            throw new Error(`${b.name} is not a file`);
          }
          throw new Error(`buffer ${id} is not open`);
        };
        const left = replica(leftId), right = replica(rightId);
        if (left.workspace !== right.workspace) throw new Error(`compareBuffers: buffers ${leftId} and ${rightId} are of different windows`);
        await whenSynced(left);
        await whenSynced(right);
        const r = await rpcIn(left.workspace, "doc.compare", { left: left.doc, right: right.doc });
        // Its offsets are of the text at those versions: held here once
        // the log is there.
        await whenAt(left, r.leftVersion);
        await whenAt(right, r.rightVersion);
        return r;
      },
      // One edit and one undo step: false when the buffer is read-only,
      // the range is outside it, or (`expectedVersion`) its text moved
      // past that log version or has edits of its own not yet sequenced.
      replaceRange: async (bufferId, start, end, text, expectedVersion) => {
        for (const b of found(ed.buffer(bufferId))) {
          if (b.readOnly || start < 0 || start > end || end > b.len) return false;
          if (expectedVersion !== undefined && expectedVersion !== null && !b.file.some((f) => synced(f) && f.version === expectedVersion)) return false;
          ed.applyEdit(b, [...(end > start ? [delOp(start, end - start)] : []), ...(text !== "" ? [insOp(start, text)] : [])]);
          return true;
        }
        return false;
      },
      // One edit each, as `replaceRange` without its version check (false:
      // the buffer is read-only or the place is outside it).
      insertText: (bufferId, position, text) => {
        for (const b of found(ed.buffer(bufferId))) {
          if (b.readOnly || position < 0 || position > b.len) return false;
          if (text !== "") ed.applyEdit(b, [insOp(position, text)]);
          return true;
        }
        return false;
      },
      deleteRange: (bufferId, start, end) => {
        for (const b of found(ed.buffer(bufferId))) {
          if (b.readOnly || start < 0 || start > end || end > b.len) return false;
          if (end > start) ed.applyEdit(b, [delOp(start, end - start)]);
          return true;
        }
        return false;
      },
      // The editor's project search, run by the server (`search.begin`):
      // its matches come as `search.found` events and `take()` drains them.
      // With `bufferId`, that buffer's document as the server has it once
      // this client's edits are sequenced (a plugin's buffer, which has no
      // document there, is refused).
      beginSearch: (pattern, opts) => this.beginSearch(pattern, opts, 10000, () => undefined),
      // The plugin's marker `key` as it is now (none: no such marker).
      getMarker: (bufferId, key) => found(ed.buffer(bufferId)).flatMap((b) => b.decor.pluginMarker(`${plugin}:${key}`))
        .map((m) => ({ id: key, start: m.start, end: m.end, payload: m.payload })).at(0) ?? null,
      // The matches (`[offset, length]`) in a file's buffer replaced, as one
      // edit and one undo step, and the file saved. The file is opened
      // (not shown) when no buffer has it. With `regex`, the replacement is
      // a template expanded per match by the server (`doc.expand`).
      replaceInFile: (path, matches, replacement, bufferId, regex) => this.replaceInFile(path, matches, replacement, orNull(bufferId), orNull(regex)),
      // A file picked with the editor's own file browser, as the server
      // hosts it: folder by folder from `directory` (relative: under the
      // workspace's root; none: the active file's folder), hidden files
      // shown as `showHidden` says; its absolute path, none when given up.
      pickFile: async (label, directory, showHidden) => (await ed.prompt.pickFile(label, orNull(directory), orNull(showHidden))).at(0) ?? null,
      // This client is one window, and is never started by `fresh --diff`.
      activeWindow: () => this.activeWindow(),
      diffLaunch: () => [],
      diffLaunchShown: () => true,
      // A file launch is the page opened naming a file (`?open=`); a page
      // is never given piped input.
      fileLaunch: () => ed.fileLaunch(),
      stdinLaunch: () => false,
      attachLaunch: () => ed.attachLaunch(),
      // An API for other plugins (`getPluginApi`), by name.
      exportPluginApi: (name, api) => {
        if (typeof name !== "string" || name === "") throw new TypeError("exportPluginApi: the name is empty");
        if (api === null || typeof api !== "object") throw new TypeError("exportPluginApi: the API is not an object");
        this.pluginApis.set(name, api);
        return true;
      },
      getPluginApi: (name) => this.pluginApis.get(name) ?? null,
      openFileStreaming,
      refreshBufferFromDisk,
      getLineStartPosition,
      setBufferCursor: (bufferId, pos) => {
        for (const v of this.viewOf(bufferId)) {
          ed.moveTo(v, pos, { center: false, extend: false, history: false }).catch((e) => { logged(plugin, "setBufferCursor", e); });
          return true;
        }
        return false;
      },
      // A split is a pane here; the buffer is scrolled in the pane it is
      // acted on in (`viewOf`).
      // The split in focus, as the editor's: a group's split while one of
      // its panels has the keys (its panels are the group's own).
      getActiveSplitId: () => ed.tabHost(ed.activePane()).id,
      scrollToLineCenter: (_splitId, bufferId, line) => {
        for (const v of this.viewOf(bufferId)) for (const p of this.lineStart(bufferId, line)) { v.pane.centerOn(p); return true; }
        return false;
      },
      // Every split showing the buffer scrolled so line `line` (0-based)
      // is a third of the way down, as the editor parks it.
      scrollBufferToLine: (bufferId, line) => {
        for (const b of found(ed.buffer(bufferId))) {
          for (const v of ed.viewsOf(b).filter((x) => x.pane.shown[0] === x)) {
            const top = Math.max(0, line - Math.floor(v.pane.metrics().rows / 3));
            const scroll = (pos) => { v.setTop(pos); v.pane.scheduleRender(); };
            const held = this.lineStart(bufferId, top);
            for (const pos of held) scroll(pos);
            if (held.length > 0 || b.doc === null) continue;
            rpcIn(b.window, "doc.line_start", { doc: b.doc, line: top }).then((r) => { scroll(r.pos); }).catch((e) => { logged(plugin, "scrollBufferToLine", e); });
          }
          return true;
        }
        return false;
      },
      getBufferSavedDiff,
      // A buffer's view state, shared by the plugins (not kept with the
      // workspace here).
      setViewState: (bufferId, key, value) => {
        const state = this.viewState.get(bufferId) ?? new Map();
        if (value === null || value === undefined) state.delete(key); else state.set(key, value);
        this.viewState.set(bufferId, state);
        return true;
      },
      getViewState: (bufferId, key) => found(this.viewState.get(bufferId)).flatMap((m) => found(m.get(key))).at(0),

      getPrimaryCursor,
      getAllCursors,
      getAllCursorPositions: () => getAllCursors().map((c) => c.position),
      getCursorLine: () => {
        for (const v of listOf(ed.view())) {
          const L = v.buf.held;
          const i = L.indexOf(v.primary.pos);
          return i < 0 ? 0 : listOf(L.firstLine).map((f) => f + i).at(0) ?? 0;
        }
        return 0;
      },
      // Each split: its buffer and its viewport, in cells as the editor
      // counts them (this client's character cell and line height).
      listSplits: () => ed.panes().flatMap((p) => p.shown.slice(0, 1).map((v) => {
        const m = p.metrics();
        const L = listOf(v.buf.text);
        const i = L.map((x) => x.indexOf(v.top)).at(0) ?? -1;
        const topLine = i < 0 ? null : L.flatMap((x) => listOf(x.firstLine)).map((f) => f + i).at(0) ?? null;
        return {
          splitId: p.id, bufferId: v.buf.id, label: null, ...this.cells(p),
          viewport: { topByte: v.top, topLine, leftColumn: v.left, width: m.cols, height: m.rows },
        };
      })),
      describeWorkspace: () => this.describeWorkspace(),
      // Scroll split `splitId` so the row at byte `topByte` is its first.
      setSplitScroll: (splitId, topByte) => {
        for (const p of ed.paneById(splitId)) {
          for (const v of p.shown.slice(0, 1)) {
            if (v.buf.text === null || v.buf.held.indexOf(topByte) < 0) return false;
            v.setTop(p.topNear(v, topByte));
            p.scheduleRender();
            return true;
          }
        }
        return false;
      },
      setSplitBuffer: (splitId, bufferId) => {
        for (const p of ed.paneById(splitId)) for (const b of found(ed.buffer(bufferId))) { p.show(b, false); ed.renderAll(); return true; }
        return false;
      },
      // A plugin's buffer, shown in split `splitId` in place of what it
      // showed (which keeps its tab).
      createVirtualBufferInExistingSplit: async (o) => {
        const splitId = o.splitId;
        for (const p of splitId === undefined || splitId === null ? [] : ed.paneById(splitId)) {
          const b = ed.createVirtual(windowOf(ed), { name: o.name, entries: entriesOf(ed, o.entries), mode: o.mode ?? null, readOnly: o.readOnly === true || o.editingDisabled === true, language: null, keep: false, place: null, lineNumbers: o.showLineNumbers !== false });
          const v = p.show(b, false);
          v.opts.lineNumbers = o.showLineNumbers !== false;
          if (o.lineWrap === true) v.opts.wrap = true;
          const line = o.initialCursorLine;
          for (const pos of line === undefined || line === null ? [] : this.lineStart(b.id, line)) await ed.moveTo(v, pos, { center: false, extend: false, history: false });
          ed.renderAll();
          return some(created(b.id, p.id));
        }
        return none();
      },
      createVirtualBufferInSplit: (o) => this.createInSplit(o),
      // A plugin's buffer in a tab of the focused split (of split
      // `splitId`), taking the view; its cursor on line
      // `initialCursorLine`. Indentation guides are off unless it asks.
      // `hiddenFromTabs`: made in no split and kept, in no tab bar where it
      // is shown later; `background`: its tab behind the one shown (taking
      // the split when it shows nothing); `highlightCurrentLine`: the
      // view's, over the setting.
      createVirtualBuffer: async (o) => {
        const hidden = o.hiddenFromTabs === true;
        const splitId = o.splitId;
        const target = splitId === undefined || splitId === null ? [ed.activePane()] : ed.paneById(splitId);
        for (const pane of target) {
          const lineNumbers = o.showLineNumbers === true;
          const b = ed.createVirtual(windowOf(ed), { name: o.name, entries: entriesOf(ed, o.entries), mode: o.mode ?? null, readOnly: o.readOnly === true || o.editingDisabled === true, language: null, keep: hidden, place: null, lineNumbers });
          b.indentGuides = [o.indentationGuide === true];
          b.hiddenFromTabs = hidden;
          if (hidden) return some(created(b.id, null));
          const host = ed.tabHost(pane);
          const views = o.background === true && host.shown.length > 0 ? [host.behind(b)] : ed.showBufferIn(pane, b, "tab", { preview: null, focus: true });
          for (const v of views) {
            v.opts.lineNumbers = lineNumbers;
            v.opts.cursors = o.showCursors !== false;
            v.opts.scrollable = o.scrollable !== false;
            const currentLine = o.highlightCurrentLine, line = o.initialCursorLine;
            if (typeof currentLine === "boolean") v.opts.currentLine = [currentLine];
            for (const pos of line === undefined || line === null ? [] : this.lineStart(b.id, line)) await ed.moveTo(v, pos, { center: true, extend: false, history: false });
            ed.renderAll();
            return some(created(b.id, v.pane.id));
          }
        }
        return none();
      },
      // Close split `splitId` (not the last one).
      closeSplit: (splitId) => {
        for (const p of ed.paneById(splitId)) {
          if (ed.panes().length === 1) return false;
          this.apply(plugin, "closeSplit", () => ed.closePane(p));
          return true;
        }
        return false;
      },
      // Each split's ratio set so every split gets an equal part (after the
      // splits still being made).
      distributeSplitsEvenly: () => {
        this.apply(plugin, "distributeSplitsEvenly", async () => { ed.distributeSplitsEvenly(); });
        return true;
      },
      // (After the commands still being applied: a file the plugin opened
      // takes the focus as it opens, and gives it back here after.)
      focusSplit: (splitId) => {
        for (const p of ed.paneById(splitId)) {
          this.applyNow(plugin, "focusSplit", () => { if (ed.panes().includes(p)) ed.focusPane(p); });
          return true;
        }
        return false;
      },
      // Where a plugin's buffer carries code (ed.setSyntaxRegions: the
      // declared regions the client colours). A region not of the type is
      // refused when the call is made.
      setSyntaxRegions: (bufferId, regions) => {
        regions.forEach((r, i) => {
          const ok = Number.isInteger(r.start) && Number.isInteger(r.end) && typeof r.language === "string" && Number.isInteger(r.prefix) && Array.isArray(r.streams) && r.streams.every((x) => Number.isInteger(x));
          if (!ok) throw new Error(`setSyntaxRegions: region ${i} is not a TsSyntaxRegion`);
        });
        for (const b of found(ed.buffer(bufferId))) {
          ed.setSyntaxRegions(b, regions.map((r) => ({ start: r.start, end: r.end, language: r.language, prefix: r.prefix, streams: r.streams }))).then(() => undefined).catch((e) => { logged(plugin, "setSyntaxRegions", e); });
          return true;
        }
        return false;
      },
      setVirtualBufferContent: (bufferId, entries) => {
        for (const b of found(ed.buffer(bufferId))) { this.setContent(b, entries); return true; }
        return false;
      },
      // The text of the buffer group's panel `panelName` replaced.
      setPanelContent: (groupId, panelName, entries) => {
        for (const g of ed.groupById(groupId)) {
          for (const p of found(g.panels.get(panelName))) for (const v of p.shown) { this.setContent(v.buf, entries); return true; }
        }
        return false;
      },
      // Its rows numbered from a diff stream's hunk headers (the server's
      // numbering, the editor's), in place of its line numbers; again
      // whenever its text is set.
      setBufferDiffGutter: (bufferId, enabled) => {
        for (const b of found(ed.buffer(bufferId))) {
          if (enabled) { this.diffGutters.add(b.id); this.numberDiff(b); } else {
            this.diffGutters.delete(b.id);
            b.diffGutter = [];
            ed.renderBuffer(bufferId);
          }
          return true;
        }
        return false;
      },
      // Its language and colours, as the editor gives a virtual buffer
      // named `name` (a grammar's name, `review.diff`, or a file's).
      setBufferLanguage: (bufferId, name) => {
        for (const b of found(ed.buffer(bufferId))) { ed.languageOfName(b, name); return true; }
        return false;
      },
      // The keys that apply in it: mode `mode`'s, over its group's.
      setBufferMode: (bufferId, mode) => {
        for (const b of found(ed.buffer(bufferId))) { b.modeSet = [mode]; ed.updateStatus(); return true; }
        return false;
      },
      // A one-line overlay on the line of its cursor, placed as the cursor
      // moves, before the frame draws it (null: none).
      setCursorLineOverlay: (bufferId, options) => {
        for (const b of found(ed.buffer(bufferId))) {
          if (options === null || options === undefined) { this.cursorLines.delete(b.id); b.decor.clearNamespace("ov:\u0000cursor-line"); } else {
            this.cursorLines.set(b.id, overlayStyleOf(options));
            for (const v of ed.viewsOf(b).slice(0, 1)) this.placeCursorLine(v);
          }
          ed.renderBuffer(bufferId);
          return true;
        }
        return false;
      },
      // Its carets, drawn or not, in every split showing it.
      setBufferShowCursors: (bufferId, show) => {
        for (const b of found(ed.buffer(bufferId))) {
          for (const v of ed.viewsOf(b)) v.opts.cursors = show === true;
          ed.renderBuffer(bufferId);
          return true;
        }
        return false;
      },
      // Wrapping in the splits showing it (in split `splitId` only).
      setLineWrap: (bufferId, splitId, enabled) => {
        for (const b of found(ed.buffer(bufferId))) {
          for (const v of ed.viewsOf(b).filter((x) => splitId === null || splitId === undefined || x.pane.id === splitId)) v.opts.wrap = enabled === true;
          ed.renderBuffer(bufferId);
          return true;
        }
        return false;
      },
      // Its indentation guides, on or off (none: the setting's).
      setIndentationGuide: (bufferId, enabled) => {
        for (const b of found(ed.buffer(bufferId))) {
          b.indentGuides = enabled === null || enabled === undefined ? [] : [enabled === true];
          ed.renderBuffer(bufferId);
          return true;
        }
        return false;
      },
      // Where it folds, as a language server's ranges (0-based lines, the
      // end line folded too).
      setFoldingRanges: (bufferId, ranges) => {
        for (const b of found(ed.buffer(bufferId))) {
          b.foldRanges = ranges.map((r) => ({ start: r.startLine, end: r.endLine }));
          ed.renderBuffer(bufferId);
          return true;
        }
        return false;
      },
      // Bytes [start, end) folded away in every split showing the buffer,
      // as the editor's `addFold`: the line before them its header, which
      // stays shown, and every line they touch hidden. (A placeholder is
      // not drawn by this client: refused.)
      addFold: (bufferId, start, end, placeholder) => {
        if ((placeholder ?? null) !== null) throw new Error(`addFold(${bufferId}, ${start}, ${end}): a placeholder is not supported by this client`);
        for (const b of found(ed.buffer(bufferId))) {
          if (end <= start) return true;
          const held = listOf(b.text);
          if (held.length === 0) throw new Error(`addFold(${bufferId}, ${start}, ${end}): the buffer's text is not held`);
          for (const L of held) {
            const header = L.indexOf(Math.max(0, start - 1)), last = L.indexOf(end - 1);
            if (header < 0 || last < 0) throw new Error(`addFold(${bufferId}, ${start}, ${end}): its lines are not held`);
            if (last <= header) return true;
            for (const v of ed.viewsOf(b)) {
              v.folds = v.folds.filter((f) => f.start !== header);
              v.folds.push({ start: header, end: last });
            }
          }
          ed.renderBuffer(bufferId);
          return true;
        }
        return false;
      },
      // Every fold of the buffer's, in every split showing it, opened.
      clearFolds: (bufferId) => {
        for (const b of found(ed.buffer(bufferId))) {
          for (const v of ed.viewsOf(b)) v.folds = [];
          ed.renderBuffer(bufferId);
          return true;
        }
        return false;
      },

      // ---------------------------------------------------------- buffer groups
      // Panels laid out as one tab (ed.createGroup). A panel naming a
      // file shows its buffer: the one open, else the file opened into
      // the panel without a tab; one naming a buffer shows it. With
      // `inTabOf` naming the buffer of the active split's tab, the group is
      // shown in that tab rather than a tab of its own.
      createBufferGroup: async (name, mode, layout, options) => {
        const win = windowOf(ed);
        const inTabOf = options === undefined || options === null ? [] : listOf(options.inTabOf).flatMap((id) => {
          if (id === undefined) return [];
          const b = found(ed.buffer(id));
          if (b.length === 0) throw new Error(`createBufferGroup: inTabOf names no buffer ${id}`);
          return b;
        });
        const tree = groupLayoutOf(layout);
        /** const given: Map<String, Buffer> */
        const given = new Map();
        /** const panelsOf: (GroupLayout) => GroupPanel[] */
        const panelsOf = (n) => (n.type === "split" ? [...panelsOf(n.first), ...panelsOf(n.second)] : [n.panel]);
        for (const n of panelsOf(tree)) {
          const path = n.path, bufferId = n.bufferId;
          if (path !== null) given.set(n.id, await ed.loadFile(win, path));
          else if (bufferId !== null) {
            const b = found(ed.buffer(bufferId));
            if (b.length === 0) throw new Error(`createBufferGroup: no buffer ${bufferId}`);
            given.set(n.id, b[0]);
          }
        }
        // (Laid out in the window it was asked in: refused once that is
        // no longer shown, its files loaded there.)
        if (windowOf(ed) !== win) throw new Error(`createBufferGroup: window ${win} is no longer shown`);
        const g = ed.createGroup(name, mode, tree, given, inTabOf);
        /** const panels: Dict<Number> */
        const panels = {};
        /** const panelSplits: Dict<Number> */
        const panelSplits = {};
        for (const [id, p] of g.panels) {
          for (const v of p.views.slice(0, 1)) panels[id] = v.buf.id;
          panelSplits[id] = p.id;
        }
        return { groupId: g.id, panels, panelSplits };
      },
      closeBufferGroup: (groupId) => ed.groupById(groupId).some((g) => ed.closeGroup(g)),
      // Panel `panelName` shown or hidden, its buffer kept (false: the
      // group's last panel shown would be hidden).
      setBufferGroupPanelVisible: (groupId, panelName, visible) => {
        for (const g of ed.groupById(groupId)) for (const p of found(g.panels.get(panelName))) return ed.setPanelShown(g, p, visible);
        return false;
      },
      // Its tab's title in pieces, a piece naming a panel marked `*` while
      // that panel's file has unsaved changes.
      setBufferGroupTitle: (groupId, segments) => {
        for (const g of ed.groupById(groupId)) {
          g.segments = segments.map((x) => ({ text: x.text, panel: x.panel ?? null }));
          g.host.renderTabs();
          return true;
        }
        return false;
      },
      // Splits `leftSplit` and `rightSplit` scrolled together (whichever
      // leads) through the anchors pairing their lines, as the editor
      // scrolls them (app.js `syncScroll`); the group goes with its
      // splits.
      createScrollSyncGroup: (groupId, leftSplit, rightSplit) => {
        for (const left of ed.paneById(leftSplit)) {
          for (const right of ed.paneById(rightSplit)) {
            for (const old of found(this.syncGroups.get(groupId))) old.unlink();
            const group = { anchors: [[0, 0]], unlink: () => {} };
            group.unlink = ed.linkScroll(left, right, () => group.anchors);
            this.syncGroups.set(groupId, group);
            return true;
          }
        }
        return false;
      },
      // (Pairs with fewer than two numbers are ignored; none: the origin.)
      setScrollSyncAnchors: (groupId, anchors) => {
        for (const group of found(this.syncGroups.get(groupId))) {
          const pairs = anchors.filter((a) => a.length >= 2).map((a) => [a[0], a[1]]);
          group.anchors = pairs.length > 0 ? pairs : [[0, 0]];
          return true;
        }
        return false;
      },
      removeScrollSyncGroup: (groupId) => {
        for (const group of found(this.syncGroups.get(groupId))) {
          this.syncGroups.delete(groupId);
          group.unlink();
          return true;
        }
        return false;
      },
      focusBufferGroupPanel: (groupId, panelName) => {
        for (const g of ed.groupById(groupId)) {
          for (const p of found(g.panels.get(panelName))) {
            // (A hidden panel is not focused.)
            if (g.hidden.includes(p)) return false;
            if (!g.host.groupShown.includes(g)) ed.showGroup(g);
            ed.focusPane(p);
            return true;
          }
        }
        return false;
      },
      // Panel `panelName` shows buffer `bufferId` in place of what it did.
      setBufferGroupPanelBuffer: async (groupId, panelName, bufferId) => {
        for (const g of ed.groupById(groupId)) {
          for (const p of found(g.panels.get(panelName))) {
            for (const b of found(ed.buffer(bufferId))) {
              p.show(b, false);
              ed.renderAll();
              return true;
            }
          }
        }
        return false;
      },
      getTextPropertiesAtCursor: (bufferId) => {
        for (const b of found(ed.buffer(bufferId))) for (const v of this.viewOf(bufferId)) return bufferHandle(ed, b).propsAt(v.primary.pos);
        return [];
      },
      // Close buffer `bufferId`'s tabs (`force`: unsaved changes are let
      // go without asking).
      closeBuffer: (bufferId, force) => {
        for (const b of found(ed.buffer(bufferId))) {
          // Closed, though it was kept (made `hiddenFromTabs`): it goes
          // with its last view, or now when it has none.
          b.keep = false;
          if (ed.viewsOf(b).length === 0) ed.dropIfUnshown(b);
          for (const v of ed.viewsOf(b)) {
            const p = v.pane;
            if (force === true) { b.discard = true; p.closeView(v); ed.dropIfUnshown(b); } else this.apply(plugin, "closeBuffer", () => ed.closeTab(p, v).then(() => undefined));
          }
          ed.renderAll();
          return true;
        }
        return false;
      },
      // The plugin's commands still being applied (a file being opened),
      // waited for; the rest are applied as the calls are made.
      flush: async () => { while (this.busy > 0) await this.tail; },
      copyToClipboard: (text) => { navigator.clipboard.writeText(text).catch((e) => { logged(plugin, "copyToClipboard", e); }); },
      // (The page has one clipboard: the system's.)
      setClipboard: (text) => { navigator.clipboard.writeText(text).catch((e) => { logged(plugin, "setClipboard", e); }); },

      // ---------------------------------------------------------- overlays
      // A namespace's styled ranges (`reversed` swapping the colours, a
      // `url` making the text a link, as the terminal editor's OSC 8 one).
      addOverlay: (bufferId, namespace, start, end, options) => {
        for (const b of found(ed.buffer(bufferId))) {
          b.decor.addOverlay({ ns: `ov:${namespace}`, start, end, style: overlayStyleOf(options), when: options.composeOnly === true ? "compose" : "always", mark: false, above: false, fgOnCollision: options.fgOnCollisionOnly === true });
          ed.renderBuffer(bufferId);
          return true;
        }
        return false;
      },
      // Every overlay plugins gave the buffer, whatever its namespace.
      clearAllOverlays: (bufferId) => {
        for (const b of found(ed.buffer(bufferId))) {
          for (const ns of b.decor.namespacesStarting("ov:")) if (!ns.startsWith("ov:\u0000")) b.decor.clearNamespace(ns);
          ed.renderBuffer(bufferId);
          return true;
        }
        return false;
      },
      clearNamespace: (bufferId, namespace) => {
        for (const b of found(ed.buffer(bufferId))) { b.decor.clearNamespace(`ov:${namespace}`); ed.renderBuffer(bufferId); return true; }
        return false;
      },
      clearOverlaysInRangeForNamespace: (bufferId, namespace, start, end) => {
        for (const b of found(ed.buffer(bufferId))) { b.decor.clearOverlays(`ov:${namespace}`, start, end); ed.renderBuffer(bufferId); return true; }
        return false;
      },

      // ---------------------------------------------------------- conceals and soft breaks
      // A byte range hidden or drawn as `replacement` (its parts styled by
      // `replacementOverlays`), active as `activation` says against each
      // split's own cursors, in a composing split only with `composeOnly`.
      addConceal: (bufferId, namespace, start, end, replacement, activation, scopeStart, scopeEnd, composeOnly, replacementOverlays) => {
        const { scope, ifCursorIn } = activationOf("addConceal", activation, scopeStart, scopeEnd);
        for (const b of found(ed.buffer(bufferId))) {
          b.decor.addConceal({ ns: `conceal:${namespace}`, start, end, text: replacement ?? "", parts: partsOf(replacementOverlays ?? null), scope, ifCursorIn, when: composeOnly === true ? "compose" : "always" });
          ed.renderBuffer(bufferId);
          return true;
        }
        return false;
      },
      clearConcealNamespace: (bufferId, namespace) => {
        for (const b of found(ed.buffer(bufferId))) { b.decor.clearNamespace(`conceal:${namespace}`); ed.renderBuffer(bufferId); return true; }
        return false;
      },
      clearConcealsInRange: (bufferId, start, end) => {
        for (const b of found(ed.buffer(bufferId))) { b.decor.clearConceals((ns) => ns.startsWith("conceal:"), start, end); ed.renderBuffer(bufferId); return true; }
        return false;
      },
      clearConcealsInRangeForNamespace: (bufferId, namespace, start, end) => {
        for (const b of found(ed.buffer(bufferId))) { b.decor.clearConceals((ns) => ns === `conceal:${namespace}`, start, end); ed.renderBuffer(bufferId); return true; }
        return false;
      },
      // A row break before byte `position` in a composing split (a space
      // there is consumed), the next row indented `indent` columns, its
      // `prefix` drawn in them.
      addSoftBreak: (bufferId, namespace, position, indent, activation, scopeStart, scopeEnd, prefix) => {
        const { scope, ifCursorIn } = activationOf("addSoftBreak", activation, scopeStart, scopeEnd);
        const pre = listOf(orNull(prefix));
        for (const k of pre.flatMap((x) => Object.keys(x))) {
          if (!["text", "fg", "bg", "bold", "italic"].includes(k)) throw new Error(`addSoftBreak: a prefix's ${k} is not one the editor knows`);
        }
        for (const b of found(ed.buffer(bufferId))) {
          const given = pre.map((x) => prefixOf(x));
          b.decor.addBreak({ ns: `break:${namespace}`, pos: position, indent, prefix: given, scope, ifCursorIn, when: "compose" });
          ed.renderBuffer(bufferId);
          return true;
        }
        return false;
      },
      clearSoftBreakNamespace: (bufferId, namespace) => {
        for (const b of found(ed.buffer(bufferId))) { b.decor.clearNamespace(`break:${namespace}`); ed.renderBuffer(bufferId); return true; }
        return false;
      },
      clearSoftBreaksInRange: (bufferId, start, end) => {
        for (const b of found(ed.buffer(bufferId))) { b.decor.clearBreaks((ns) => ns.startsWith("break:"), start, end); ed.renderBuffer(bufferId); return true; }
        return false;
      },
      // Width in columns, as this client lays text out.
      stringWidth: (text) => textWidth(text),

      // ---------------------------------------------------------- markers
      // Ranges kept by the plugin's key, moved with the edits.
      createMarker: (bufferId, key, start, end, payload) => {
        for (const b of found(ed.buffer(bufferId))) { b.decor.setPluginMarker({ key: `${plugin}:${key}`, start, end, payload: payload ?? null }); return true; }
        return false;
      },
      deleteMarker: (bufferId, key) => found(ed.buffer(bufferId)).some((b) => b.decor.deletePluginMarker(`${plugin}:${key}`)),
      queryMarkers: (bufferId, start, end) => found(ed.buffer(bufferId)).flatMap((b) => b.decor.pluginMarkersIn(start, end)
        .filter((m) => m.key.startsWith(`${plugin}:`))
        .map((m) => ({ id: m.key.slice(plugin.length + 1), start: m.start, end: m.end, payload: m.payload }))),

      // ---------------------------------------------------------- views
      // The lines its plugins were offered forgotten: offered again as they
      // are drawn.
      refreshLines: (bufferId) => {
        if (ed.buffer(bufferId) === undefined) return false;
        this.seen.delete(bufferId);
        ed.renderBuffer(bufferId);
        return true;
      },
      // The active split's view of it composed ("compose") or not ("source").
      setViewMode: (bufferId, mode) => {
        if (mode !== "compose" && mode !== "source") throw new Error(`setViewMode: mode "${mode}" is not one this client has`);
        for (const v of this.viewOf(bufferId)) { v.mode = mode; ed.renderBuffer(bufferId); ed.updateStatus(); return true; }
        return false;
      },
      // Its compose width in split `splitId` (none: the active split's
      // view of it).
      setLayoutHints: (bufferId, splitId, hints) => {
        const views = splitId === null || splitId === undefined ? this.viewOf(bufferId) : ed.paneById(splitId).flatMap((p) => p.views.filter((v) => v.buf.id === bufferId));
        for (const v of views) {
          v.opts.composeWidth = hints.composeWidth ?? null;
          v.opts.columnGuides = hints.columnGuides ?? [];
          ed.renderBuffer(bufferId);
          return true;
        }
        return false;
      },
      // What a line is in the document a compose view draws (doc.js).
      addDocumentLine: (bufferId, namespace, lineStart, line) => {
        const d = docLineOf(line);
        for (const b of found(ed.buffer(bufferId))) { b.decor.addDocLine(`doc:${namespace}`, lineStart, d); ed.renderBuffer(bufferId); return true; }
        return false;
      },
      clearDocumentLinesInRange: (bufferId, namespace, start, end) => {
        for (const b of found(ed.buffer(bufferId))) { b.decor.clearDocLines(`doc:${namespace}`, start, end); ed.renderBuffer(bufferId); return true; }
        return false;
      },
      clearDocumentLineNamespace: (bufferId, namespace) => {
        for (const b of found(ed.buffer(bufferId))) { b.decor.clearNamespace(`doc:${namespace}`); ed.renderBuffer(bufferId); return true; }
        return false;
      },
      // Its line numbers and fold marks shown or not (none: the views'
      // own).
      setLineNumbersDefault: (bufferId, enabled) => {
        for (const b of found(ed.buffer(bufferId))) { b.lineNumbersDefault = enabled === null || enabled === undefined ? [] : [enabled === true]; ed.renderBuffer(bufferId); return true; }
        return false;
      },
      setFoldIndicators: (bufferId, enabled) => {
        for (const b of found(ed.buffer(bufferId))) { b.foldIndicators = enabled === null || enabled === undefined ? [] : [enabled === true]; ed.renderBuffer(bufferId); return true; }
        return false;
      },
      getBufferInfo: (bufferId) => found(ed.buffer(bufferId)).map((b) => this.bufferInfo(b)).at(0) ?? null,
      getViewport,
      // The page's size in cells, as the editor's is its terminal's (what
      // a floating panel sized by percents is a share of).
      getScreenSize: () => {
        const { cw, lh } = ed.metrics();
        return { width: Math.floor(innerWidth / cw), height: Math.floor(innerHeight / lh) };
      },
      // A page shows a picture as an image, in pixels, never in half blocks.
      terminalDrawsPixels: () => true,
      // The themes are the server's, read here only as the page's colours
      // (`theme.get`, answered later): none to give at once, and a caller
      // takes its own default for a theme it can't read.
      // The window's terminals' text, as the editor gives it: each one's
      // scrollback and screen (its emulator here holds both; there is no
      // backing file to read), plain and in its colours.
      // (Unlike the editor's, `lines` hold the scrollback too, as `file`
      // would.) Another window's: none, as its terminals are not here.
      getTerminalScreens: async (windowId) => (windowId !== undefined && windowId !== windowOf(ed) ? [] : ed.buffers().flatMap((b) => terminalOf(b.source).flatMap((term) =>
        ed.terminalText(term).map((t) => ({ bufferId: b.id, lines: t.lines, styled: t.styled, palette: t.palette, file: "", name: b.name }))))),
      getThemeData: (name) => {
        // (One not read yet is asked for, and is there the next time.)
        const had = this.themes.get(name);
        if (had !== undefined) return some(themeDataOf(had));
        void this.themeData(name);
        return none();
      },
      // The syntax colours of bytes [start, end) of a buffer, as the editor
      // gives them: the page's own highlighting, once exact, each run's
      // theme key resolved in the theme shown (its colour, bold, italic).
      // None for a buffer with no colours, or bytes not held here.
      getHighlights: async (bufferId, start, end) => {
        for (const b of found(ed.buffer(bufferId))) {
          /** let runs: {start: Number, end: Number, key: String}[] */
          let runs = [];
          try {
            /** const exact: Promise<SyntaxRuns> */
            const exact = new Promise((ok, fail) => {
              setTimeout(() => { fail(new Error("timed out")); }, HIGHLIGHTS_WAIT_MS);
              // (A rejection may be anything: made an `Error` to reject with.)
              ed.highlightsOf(b, start, end).then(ok).catch((e) => { fail(new Error(failure(e))); });
            });
            runs = (await exact).runs;
          } catch (_e) { return []; }
          const theme = listOf(await this.themeData(ed.themeKey())).map(themeDataOf).at(0) ?? null;
          const plain = syntaxStyle(theme, "editor.fg", [212, 212, 212]).color;
          return runs.map((r) => {
            const st = syntaxStyle(theme, r.key, plain), c = st.color;
            /** const color: [Number, Number, Number] */
            const color = [c[0] ?? 0, c[1] ?? 0, c[2] ?? 0];
            return { start: r.start, end: r.end, color, bold: st.bold, italic: st.italic };
          });
        }
        return [];
      },

      // ---------------------------------------------------------- virtual lines
      addVirtualLine: (bufferId, position, text, options, above, namespace, priority) => {
        // Its `gutterGlyph` in the gutter's mark column on its row, in
        // `gutterColor` (none: the line numbers' colour).
        const glyph = listOf(orNull(options.gutterGlyph)).map((text) => ({ text, color: orNull(options.gutterColor) }));
        for (const b of found(ed.buffer(bufferId))) {
          b.decor.addLine({ ns: `vline:${namespace}`, pos: position, above, text, style: virtualLineStyleOf(options), parts: partsOf(orNull(options.textOverlays)), when: options.composeOnly === true ? "compose" : "always", order: priority, glyph });
          ed.renderBuffer(bufferId);
          return true;
        }
        return false;
      },
      clearVirtualTextNamespace: (bufferId, namespace) => {
        for (const b of found(ed.buffer(bufferId))) { b.decor.clearNamespace(`vline:${namespace}`); ed.renderBuffer(bufferId); return true; }
        return false;
      },
      clearVirtualLinesInRange: (bufferId, namespace, start, end) => {
        for (const b of found(ed.buffer(bufferId))) { b.decor.clearLines((ns) => ns === `vline:${namespace}`, start, end); ed.renderBuffer(bufferId); return true; }
        return false;
      },
      clearVirtualTextsInRange: (bufferId, idPrefix, start, end) => {
        for (const b of found(ed.buffer(bufferId))) { b.decor.clearInlines((ns) => ns.startsWith(`vtext:${idPrefix}`), start, end); ed.renderBuffer(bufferId); return true; }
        return false;
      },
      // Text drawn in the line at `position` (`before`: before the
      // character there, else after it), spaced from the text as the
      // editor spaces it, by its id: another of that id replaces it.
      // `padToColumn` draws it at the end of its row, padded out to that
      // column.
      addVirtualTextStyled: (bufferId, id, position, text, options, before) => {
        for (const b of found(ed.buffer(bufferId))) {
          const ns = `vtext:${id}`;
          b.decor.clearNamespace(ns);
          b.decor.addInline({ ns, pos: position, text, style: virtualTextStyleOf(options), side: before ? "before" : "after", edge: false, spaced: true, pad: orNull(options.padToColumn), when: options.composeOnly === true ? "compose" : "always" });
          ed.renderBuffer(bufferId);
          return true;
        }
        return false;
      },
      removeVirtualTextsByPrefix: (bufferId, prefix) => {
        for (const b of found(ed.buffer(bufferId))) {
          for (const ns of b.decor.namespacesStarting(`vtext:${prefix}`)) b.decor.clearNamespace(ns);
          ed.renderBuffer(bufferId);
          return true;
        }
        return false;
      },

      // ---------------------------------------------------------- the gutter and the scrollbar
      // A namespace's marks, as the editor's: one indicator a line, the
      // highest priority shown; scrollbar markers replaced as a set.
      setLineIndicator: (bufferId, line, namespace, symbol, r, g, b, priority) => this.lineStart(bufferId, line).length > 0 && this.lineIndicators(bufferId, [line], namespace, symbol, [r, g, b], priority),
      setLineIndicators: (bufferId, lines, namespace, symbol, r, g, b, priority) => this.lineIndicators(bufferId, lines, namespace, symbol, [r, g, b], priority),
      clearLineIndicators: (bufferId, namespace) => {
        for (const buf of found(ed.buffer(bufferId))) { buf.decor.clearNamespace(`line:${namespace}`); ed.renderBuffer(bufferId); return true; }
        return false;
      },
      setScrollbarMarkers: (bufferId, namespace, markers) => {
        for (const buf of found(ed.buffer(bufferId))) {
          const ns = `scroll:${namespace}`;
          buf.decor.clearNamespace(ns);
          for (const m of markers) {
            // A byte position, else a line (an end line is inclusive: the
            // marker ends where that line starts).
            const start = m.position ?? this.lineStart(bufferId, m.line ?? -1).at(0);
            if (start === undefined) continue;
            const endLine = m.endLine;
            const end = m.end ?? (endLine === undefined ? start : this.lineStart(bufferId, endLine).at(0) ?? start);
            buf.decor.addScroll({ ns, start, end: Math.max(start, end), color: m.color, priority: m.priority ?? 0 });
          }
          ed.renderBuffer(bufferId);
          return true;
        }
        return false;
      },
      // Markers of the namespace starting in [start, end) replaced by `markers`.
      setScrollbarMarkersInRange: (bufferId, namespace, start, end, markers) => {
        for (const buf of found(ed.buffer(bufferId))) {
          const ns = `scroll:${namespace}`;
          buf.decor.clearNamespaceRange(ns, start, end);
          for (const m of markers) {
            const from = m.position ?? this.lineStart(bufferId, m.line ?? -1).at(0);
            if (from === undefined) continue;
            const endLine = m.endLine;
            const to = m.end ?? (endLine === undefined ? from : this.lineStart(bufferId, endLine).at(0) ?? from);
            buf.decor.addScroll({ ns, start: from, end: Math.max(from, to), color: m.color, priority: m.priority ?? 0 });
          }
          ed.renderBuffer(bufferId);
          return true;
        }
        return false;
      },
      clearScrollbarMarkers: (bufferId, namespace) => {
        for (const buf of found(ed.buffer(bufferId))) { buf.decor.clearNamespace(`scroll:${namespace}`); ed.renderBuffer(bufferId); return true; }
        return false;
      },

      // ---------------------------------------------------------- diff baselines
      // Held by the server (`baseline.*`): the file at a git ref, in the
      // git index, or on disk. A "saved" baseline is the editor's own
      // buffer's, which the server refuses.
      // Each held in the buffer's window's workspace, known to the
      // plugins by this page's id for it (`baselines`).
      registerDiffBaseline: async (bufferId, kind, gitRef) => {
        for (const b of found(ed.buffer(bufferId))) {
          const path = bufferPath(bufferId);
          if (path === "") throw new Error(`buffer ${bufferId} has no file`);
          const { baseline } = await rpcIn(b.window, "baseline.register", { path, kind, git_ref: gitRef ?? null });
          const id = ++this.lastBaseline;
          this.baselines.set(id, { id: baseline, workspace: b.window, buffer: bufferId });
          return id;
        }
        throw new Error(`registerDiffBaseline: no buffer ${bufferId}`);
      },
      refreshDiffBaseline: async (baseline) => {
        const held = this.baselineOf(baseline);
        await rpcIn(held.workspace, "baseline.refresh", { baseline: held.id });
      },
      releaseDiffBaseline: (baseline) => {
        const held = this.baselineOf(baseline);
        this.baselines.delete(baseline);
        rpcIn(held.workspace, "baseline.release", { baseline: held.id }).catch((e) => { logged(plugin, "releaseDiffBaseline", e); });
      },
      diffBaselinePair: async (oldBaselineId, newBaselineId) => {
        const old = this.baselineOf(oldBaselineId), now = this.baselineOf(newBaselineId);
        if (old.workspace !== now.workspace) throw new Error(`diffBaselinePair: baselines ${oldBaselineId} and ${newBaselineId} are of different windows`);
        return rpcIn(old.workspace, "baseline.pair", { old: old.id, new: now.id });
      },
      // The buffer's text diffed against a baseline by the server, once
      // every edit made here is sequenced; its revision is the version of
      // the text diffed, held here when this resolves. A plugin's buffer
      // has no text there: refused.
      diffAgainstBaseline: async (bufferId, baselineId) => {
        const held = this.baselineOf(baselineId);
        for (const b of found(ed.buffer(bufferId))) {
          for (const f of b.file) {
            if (f.workspace !== held.workspace) throw new Error(`diffAgainstBaseline(${bufferId}, ${baselineId}): the baseline is of another window`);
            await whenSynced(f);
            /** const r: DiffBaselineResult */
            const r = await rpcIn(f.workspace, "baseline.diff", { baseline: held.id, doc: f.doc });
            await whenAt(f, r.revision);
            return r;
          }
          throw new Error(`diffAgainstBaseline(${bufferId}, ${baselineId}): ${b.name} is not a file, whose text the server holds`);
        }
        throw new Error(`diffAgainstBaseline(${bufferId}, ${baselineId}): no buffer ${bufferId}`);
      },
      // Lines of a baseline: each [start, count] range, without line breaks.
      getBaselineLines: async (baselineId, ranges) => {
        const held = this.baselineOf(baselineId);
        const { lines } = await rpcIn(held.workspace, "baseline.lines", { baseline: held.id, ranges: ranges.map((r) => [r[0] ?? 0, r[1] ?? 0]) });
        return lines;
      },

      // ---------------------------------------------------------- composite buffers
      // Laid out by the server with the editor's composite code
      // (composite.js), over its sources as they are whenever it is drawn:
      // a file's document, which the server holds (once this client's
      // edits to it are there), or the text of a buffer of this client's,
      // sent again when it changes (`compositeSourceChanged`). The buffer
      // showing it is a read-only one of this client's, in no split until
      // it is shown (`showBuffer`, a group's panel), and closed with its
      // last view, as the editor closes a composite's tab.
      // (In the window shown as it is asked for: its sources are that
      // window's buffers, and the server lays it out there.)
      createCompositeBuffer: async (o) => {
        const win = windowOf(ed);
        const sources = o.sources.map((x) => {
          for (const b of found(ed.buffer(x.bufferId))) return b;
          throw new Error(`createCompositeBuffer: no buffer ${x.bufferId}`);
        });
        /** const read: ({doc: Number} | {text: String})[] */
        const read = [];
        for (const b of sources) {
          if (b.file.length > 0) for (const f of b.file) { await whenSynced(f); read.push({ doc: f.doc }); }
          else read.push({ text: await b.textAsync(0, b.len) });
        }
        const { composite } = await rpcIn(win, "composite.create", { options: o, sources: read });
        const b = ed.createVirtual(win, { name: o.name, entries: [], mode: o.mode ?? null, readOnly: true, language: null, keep: false, place: null, lineNumbers: false });
        ed.composites.add(new CompositeView(composite, win, b.id, sources.map((x) => x.id), (text) => { ed.report(text); }));
        return b.id;
      },
      // The composite let go, and its buffer closed.
      closeCompositeBuffer: (bufferId) => {
        if (ed.composites.ofBuffer(bufferId).length === 0) return false;
        for (const b of found(ed.buffer(bufferId))) {
          b.keep = false;
          b.discard = true;
          for (const v of ed.viewsOf(b)) v.pane.closeView(v);
          ed.dropIfUnshown(b);
          ed.renderAll();
        }
        ed.composites.remove(bufferId);
        return true;
      },
      // (The server keeps a composite's view from when it is made: no
      // layout waits.)
      flushLayout: () => true,
      // These move the active split's view of the composite, as the
      // editor's do (each split has its own); none when the active split
      // does not show it.
      setCompositeCursorLine: (bufferId, pane, line) => {
        for (const c of this.compositeInActive(bufferId)) { c.send({ kind: "line", pane, line }, false); return true; }
        return ed.composites.ofBuffer(bufferId).length > 0;
      },
      compositeNextHunk: (bufferId) => {
        for (const c of this.compositeInActive(bufferId)) { c.send({ kind: "action", action: "composite_next_hunk" }, false); return true; }
        return ed.composites.ofBuffer(bufferId).length > 0;
      },
      compositePrevHunk: (bufferId) => {
        for (const c of this.compositeInActive(bufferId)) { c.send({ kind: "action", action: "composite_prev_hunk" }, false); return true; }
        return ed.composites.ofBuffer(bufferId).length > 0;
      },
      // Aligned again by `hunks` over its sources' lines as they are now.
      updateCompositeAlignment: (bufferId, hunks) => {
        for (const c of ed.composites.ofBuffer(bufferId)) { c.align(hunks); return true; }
        return false;
      },
      // The active buffer's composite's cursor in the active split, once
      // the moves asked for before are made (none: the active buffer is
      // not a composite).
      getCompositeCursorInfo: async () => {
        /** let info: {focusedPane: Number, paneCount: Number, lines: (Number | Null)[]} | Null */
        let info = null;
        for (const c of this.compositeInActive(this.activeBufferId())) {
          for (const f of listOf(await c.current())) info = { focusedPane: f.focused_pane, paneCount: f.panes.length, lines: f.cursor_lines };
        }
        return info;
      },
      // Shown in the active split (in the split its group is a tab of).
      showBuffer: (bufferId) => {
        for (const b of found(ed.buffer(bufferId))) { ed.showBufferIn(ed.activePane(), b, "tab", { preview: null, focus: true }); ed.renderAll(); return true; }
        return false;
      },

      // ---------------------------------------------------------- the file explorer
      // A namespace of the plugin's decorations or slot overrides (scoped
      // by its name, as the editor scopes it), kept for this client by the
      // server, which resolves the explorer's rows with them by the
      // editor's slot resolver; the explorer is drawn again.
      setFileExplorerDecorations: (namespace, decorations) => this.explorerSlots(plugin, "setFileExplorerDecorations", (win) => rpcIn(win, "explorer.decorations", { namespace: `${plugin}::${namespace}`, decorations })),
      clearFileExplorerDecorations: (namespace) => this.explorerSlots(plugin, "clearFileExplorerDecorations", (win) => rpcIn(win, "explorer.decorations", { namespace: `${plugin}::${namespace}`, decorations: null })),
      setFileExplorerSlots: (namespace, slots) => this.explorerSlots(plugin, "setFileExplorerSlots", (win) => rpcIn(win, "explorer.slots", { namespace: `${plugin}::${namespace}`, slots })),
      clearFileExplorerSlots: (namespace) => this.explorerSlots(plugin, "clearFileExplorerSlots", (win) => rpcIn(win, "explorer.slots", { namespace: `${plugin}::${namespace}`, slots: null })),

      // ---------------------------------------------------------- staging directories
      // Made and removed by the editor's own store on the server; a
      // directory's path is known here from when it is made.
      scratchCreate: async (label) => {
        const { token, path } = await rpc("scratch.create", { label });
        /** let made: String | Null */
        let made = null;
        for (const t of listOf(token)) { for (const p of listOf(path)) this.scratch.set(t, p); made = t; }
        return made;
      },
      scratchPath: (token) => this.scratch.get(token) ?? null,
      // Installed as a package of the editor's, as the editor installs one
      // (`scratch.install`: a font for the typesetter, say).
      installScratch: async (token, kind, name, subpath) => {
        const { installed } = await rpc("scratch.install", { token, kind, name, subpath: subpath ?? "" });
        if (installed && (subpath ?? "") === "") this.scratch.delete(token);
        return installed;
      },
      // A URL fetched by the server into a staging directory of this
      // client's (`scratch.fetch`), answered as the editor answers it: exit
      // code 0 for a 2xx answer, the status for another, -1 with why in
      // `stderr` for none. A file anywhere else is refused: the server
      // writes only inside its own directories.
      httpFetch: async (url, targetPath, headers) => {
        const fail = (why) => ({ stdout: "", stderr: why, exit_code: -1 });
        /** let where: {token: String, path: String}[] */
        let where = [];
        for (const [token, dir] of this.scratch) {
          const head = dir.endsWith("/") ? dir : `${dir}/`;
          if (targetPath.startsWith(head)) where = [{ token, path: targetPath.slice(head.length) }];
        }
        if (where.length === 0) return fail(`httpFetch: ${targetPath} is not in a staging directory (scratchCreate): this client fetches only into one`);
        /** const sent: [String, String][] */
        const sent = [];
        for (const h of found(headers)) {
          const w = viewOf(h);
          if (w.kind !== "object") continue;
          for (const [k, v] of Object.entries(w.fields)) { const x = viewOf(v); if (x.kind === "string") sent.push([k, x.value]); }
        }
        try {
          const { status, error } = await rpc("scratch.fetch", { token: where[0].token, path: where[0].path, url, headers: sent });
          for (const code of listOf(status)) return { stdout: "", stderr: code >= 200 && code < 300 ? "" : `HTTP ${code}`, exit_code: code >= 200 && code < 300 ? 0 : code };
          return fail(error ?? "no answer");
        } catch (e) {
          return fail(failure(e));
        }
      },
      scratchDiscard: async (token) => {
        this.scratch.delete(token);
        const { discarded } = await rpc("scratch.discard", { token });
        return discarded;
      },

      // ---------------------------------------------------------- prompts
      // (A floating overlay prompt is this client's one prompt.)
      startPrompt: (label, promptType, _floatingOverlay) => this.startPrompt(label, promptType, ""),
      startPromptWithInitial: (label, promptType, initial, _floatingOverlay) => this.startPrompt(label, promptType, initial),
      setPromptSuggestions: (suggestions, selectedIndex) => {
        const ids = new Set(suggestions.map((x) => x.id));
        if (ids.size !== suggestions.length) throw new Error("setPromptSuggestions: two suggestions share an id");
        for (const p of listOf(this.prompt)) {
          p.suggestions = suggestions;
          p.items = suggestions.map((x) => givenItem(x.text, [x.description ?? "", x.keybinding ?? ""].filter((d) => d !== "").join("  ") || null));
          ed.prompt.setItems(p.spec, p.items, selectedIndex ?? 0);
          return true;
        }
        return false;
      },
      // Whether the open prompt's input follows the selected suggestion
      // (and Enter confirms the input as it is).
      setPromptInputSync: (sync) => {
        for (const p of listOf(this.prompt)) { p.sync = sync === true; return true; }
        return false;
      },
      setPromptStatus: (status) => {
        for (const p of listOf(this.prompt)) { ed.prompt.setHint(p.spec, status); return true; }
        return false;
      },
      previewFileInSplit: (splitId, path, line, column) => this.preview(splitId, path, line ?? null, column ?? 1),
      dismissPreview: () => this.dismissPreview(),
      // (Opened in the window shown as the plugin asks, after its commands
      // still being applied; not once another window is shown: the tab
      // and its focus are that window's.)
      openFile: (path, line, column) => {
        this.previewing = null;
        const win = windowOf(ed);
        this.apply(plugin, "openFile", async () => {
          if (windowOf(ed) === win) await ed.openFile(path, { line: line ?? null, column: column ?? 1, place: "tab", preview: null, focus: true, followed: false });
        });
        return true;
      },
      openFileInSplit: (splitId, path, line, column) => {
        for (const p of ed.paneById(splitId)) {
          this.previewing = null;
          const win = windowOf(ed);
          this.apply(plugin, "openFileInSplit", async () => {
            if (windowOf(ed) === win) await ed.openFileIn([p], path, { line: line ?? null, column: column ?? 1, place: "tab", preview: null, focus: true, followed: false });
          });
          return true;
        }
        return false;
      },

      // ---------------------------------------------------------- timers
      // Work in flight, as an awaited call is (a timer is not).
      delay: (ms) => tracked(this, new Promise((ok) => { setTimeout(() => { ok(undefined); }, ms); })),
      setTimeout: (ms, handler) => this.timer(plugin, ms, false, () => { this.call(plugin, handler, callBare); }),
      setInterval: (ms, handler) => this.timer(plugin, ms, true, () => { this.call(plugin, handler, callBare); }),
      // Only the plugin's own timers.
      clearInterval: (id) => {
        const t = this.timers.get(id);
        if (t === undefined || t.plugin !== plugin) return false;
        this.timers.delete(id);
        t.stop();
        return true;
      },

      // ---------------------------------------------------------- the status bar
      // A status-bar element of the plugin's own, `{plugin:token}` in the
      // configuration's `status_bar` lists, registered with the server as
      // the editor registers one (Settings offers it); its value set per
      // buffer, the active buffer's shown.
      registerStatusBarElement: (token, title) => {
        const key = `${plugin}:${token}`;
        if (this.statusValues.has(key)) return false;
        this.statusValues.set(key, new Map());
        rpc("status.register", { plugin, token, title }).catch((e) => { logged(plugin, `registerStatusBarElement("${token}")`, e); });
        return true;
      },
      setStatusBarValue: (bufferId, token, value) => {
        const values = this.statusValues.get(`${plugin}:${token}`);
        if (values === undefined) return false;
        values.set(bufferId, value);
        if (bufferId === this.activeBufferId()) this.showStatusValues();
        return true;
      },

      // ---------------------------------------------------------- processes and watches
      // (`stdoutTo`: its output goes to that file, as it comes.)
      runOnTarget: (program, args, cwd, stdoutTo) => {
        const win = windowOf(ed);
        const started = ed.startProcess(win, program, args ?? [], { cwd: cwd ?? ed.root() }, stdoutTo === undefined || stdoutTo === null ? [] : [stdoutTo]);
        const { id, done } = this.command(win, started);
        return commandHandle(started, (r) => ({ code: r.code, stdout: r.stdout, stderr: r.stderr }), id, done);
      },
      watchPath: async (path, _recursive) => {
        const handle = this.nextWatch++;
        const stop = await ed.watch(windowOf(ed), path, (changed) => { this.fire({ hook: "path_changed", args: { handle, path: changed, kind: "modify" } }); });
        this.watched.set(handle, { plugin, path, stop });
        return handle;
      },
      unwatchPath: (handle) => {
        const w = this.watched.get(handle);
        if (w === undefined) return false;
        this.watched.delete(handle);
        w.stop();
        return true;
      },
      // ---------------------------------------------------------- the async file calls
      // The forms the editor's plugins call (`readFileAsync`, …): the same
      // answers as the calls above, which are promises here (the files are
      // the server's); the editor's sync forms are deprecated.
      readFileAsync: (path) => api.readFile(path),
      readFileBase64Async: (path) => api.readFileBase64(path),
      fileExistsAsync: (path) => api.fileExists(path),
      fileStatAsync: (path) => api.fileStat(path),
      readDirAsync: (path) => api.readDir(path),
      writeFileAsync: (path, content) => api.writeFile(path, content),
      replaceFileAsync: (path, content) => api.replaceFile(path, content),
      replaceFileBase64Async: (path, data64) => api.replaceFileBase64(path, data64),
      createDirAsync: (path) => api.createDir(path),
      getEnvAsync: (name) => api.getEnv(name),
      scratchCreateAsync: (label) => api.scratchCreate(label),
      scratchDiscardAsync: (token) => api.scratchDiscard(token),
    };
    return api;
  }
}
