// Language-server features. The server holds one connection per language
// and keeps each document in sync from its edit log; this plugin asks it
// questions about the active document and shows the answers.
//
//   F12 / Ctrl+click   go to definition        Shift+F12  find references
//   Ctrl+F12           go to implementation    (and LSP: Go to Declaration,
//                                               Go to Type Definition)
//   Ctrl+Space         completion (also after ".")
//   Alt+K / hover      hover information       F2         rename symbol
//   Alt+.              code actions            LSP: Format Document
//                                              (the selection, when there
//                                              is one: Format Selection)
//   Ctrl+Shift+O       document symbols        Ctrl+Shift+M diagnostics panel
//   ( and ,            signature help
//
// Those are the default keymap's: a command the editor has an action for
// has the editor's keys (keymap.js), the keys given here are kept only for
// the others (symbols, the diagnostics panel).
//
// The palette's `@` lists the file's symbols, its `%` the workspace's
// (`workspace/symbol`, asked of every running server). Inlay hints
// (`textDocument/inlayHint`) are drawn as inline decorations, asked again
// after edits; LSP: Toggle Inlay Hints. Where the server offers them, the
// symbol at the cursor's occurrences (`documentHighlight`), semantic
// tokens and code lenses (LSP: Run Code Lens…) are drawn too, each asked
// again when the server refreshes it. What a server offers comes with its
// status (`fresh.lspOffers`). LSP: Restart Server and Stop Server act on
// the active file's language (Show Status offers them for each).

import * as fresh from "../js/api.js";
import { insOp, delOp, found, listOf } from "../js/api.js";
import * as ui from "../js/ui.js";

// An inlay hint.
/** const HINT: Style */
const HINT = { fg: "editor.line_number_fg", bg: null, bold: false, italic: true, underline: false, strike: false, mono: false, extendToLineEnd: false };

// A palette row that only says something.
/** function note(label: String) => PaletteItem */
function note(label) { return { label, detail: null, run: null, preview: null }; }

// The references list's rows: a file's header, or a reference in it (with
// its line's text).
/** type RefRow = {kind: "file", path: String} | {kind: "ref", at: LspLocation, text: String} */
/** function refFile(path: String) => RefRow */
function refFile(path) { return { kind: "file", path }; }
/** function refRow(at: LspLocation, text: String) => RefRow */
function refRow(at, text) { return { kind: "ref", at, text }; }
// The diagnostics list's rows: a buffer's header, or one of its problems
// (with its line's number, as shown).
/** type DiagRow =
 *   | {kind: "file", b: BufferHandle}
 *   | {kind: "problem", b: BufferHandle, d: Diagnostic, line: String}
 */
/** function diagFile(b: BufferHandle) => DiagRow */
function diagFile(b) { return { kind: "file", b }; }
/** function problemRow(b: BufferHandle, d: Diagnostic, line: String) => DiagRow */
function problemRow(b, d, line) { return { kind: "problem", b, d, line }; }

export function activate(app) {
  const SEV = ["", "error", "warning", "info", "hint"];
  const status = fresh.statusItem(app, "lsp");

  /** const active: () => ViewHandle | Null */
  const active = () => {
    const v = fresh.activeView(app);
    return v !== null && fresh.lspAvailable(app, v.buffer) ? v : null;
  };
  // A request about the cursor's position. A refused one throws; each
  // command shows the server's reason (see `reg`).
  const ask = (v, method, params) => fresh.lspRequestAt(app, v.buffer, method, params, v.cursor());
  // The same, about position `pos` of view `v`'s buffer.
  const askAt = (v, method, params, pos) => fresh.lspRequestAt(app, v.buffer, method, params, pos);
  const rel = (p) => fresh.shownFrom(fresh.root(app), p);
  // A buffer as a list names it: its path from the root, or its name.
  /** const shownName: (BufferHandle) => String */
  const shownName = (b) => {
    for (const p of b.path()) return rel(p);
    return b.name();
  };

  // Open a location: `preview` as for OpenOptions (a list's selection
  // previews it, the keyboard staying in the list).
  /** const goto: (String, LspRange, Boolean | Null) => Promise<Undefined> */
  const goto = async (path, range, preview) => {
    await fresh.open(app, path, { line: range.start.line + 1, column: range.start.character + 1, place: "tab", preview, focus: preview !== true });
  };

  // ---------------------------------------------------------------- navigation

  // Go where the server says the symbol under the cursor has `what` (its
  // definition, declaration, type definition, implementation): there, or a
  // list of the places when it names several (`title`).
  /** const goTo: (String, String, String) => Promise<Undefined> */
  const goTo = async (method, what, title) => {
    const v = active();
    if (!v) return;
    /** const r: LspLocation[] */
    const r = await ask(v, method, {});
    if (!r.length) return fresh.message(app, `No ${what} found`);
    if (r.length === 1) { await goto(r[0].path, r[0].range, null); return; }
    fresh.pick(app, { title, value: "", items: r.map((l) => ({ label: `${rel(l.path)}:${l.range.start.line + 1}`, detail: "", value: l })), onAccept: (it) => { goto(it.value.path, it.value.range, null); }, onChange: (_it) => {}, onCancel: () => {} });
  };
  const definition = () => goTo("textDocument/definition", "definition", "Definitions");
  // The same, for a method not every server answers (`command`: what the
  // user asked for, when it does not).
  /** const goToOffered: (String, String, String, String) => Promise<Undefined> */
  const goToOffered = async (method, what, title, command) => {
    const v = active();
    if (v !== null && !fresh.lspOffers(app, v.buffer, method)) return fresh.message(app, `${command} is not supported by the language server`);
    await goTo(method, what, title);
  };
  const declaration = () => goToOffered("textDocument/declaration", "declaration", "Declarations", "Go to Declaration");
  const typeDefinition = () => goToOffered("textDocument/typeDefinition", "type definition", "Type definitions", "Go to Type Definition");
  const implementation = () => goToOffered("textDocument/implementation", "implementation", "Implementations", "Go to Implementation");

  const references = async () => {
    const v = active();
    if (!v) return;
    /** const r: LspLocation[] */
    const r = await ask(v, "textDocument/references", { context: { includeDeclaration: true } });
    if (!r.length) return fresh.message(app, "No references found");
    // Show each reference's line: read it from the file through the server.
    /** const texts: Map<String, String[]> */
    const texts = new Map();
    for (const l of r) {
      if (!texts.has(l.path)) {
        try { texts.set(l.path, (await fresh.read(app, l.path)).split("\n")); } catch { texts.set(l.path, []); }
      }
    }
    const lineOf = (l) => {
      const lines = texts.get(l.path) ?? [];
      const i = l.range.start.line;
      return i < lines.length ? lines[i].trim() : "";
    };
    // Each file's header row, then its references.
    /** const items: RefRow[] */
    const items = r.flatMap((l, i) => {
      const row = refRow(l, lineOf(l));
      return i === 0 || r[i - 1].path !== l.path ? [refFile(l.path), row] : [row];
    });
    const refsPanel = fresh.panel(app, { id: "references", title: `References (${r.length})`, place: "bottom", onClose: null });
    refsPanel.render(ui.list({
      ...ui.listProps("refs", items, (it) => it.kind === "file" ? ui.text({ ...ui.TEXT, bold: true }, rel(it.path)) : ui.row(ui.BOX, [ui.text({ ...ui.TEXT, dim: true }, `  ${it.at.range.start.line + 1}:${it.at.range.start.character + 1}`), ui.text({ ...ui.TEXT, mono: true }, it.text)])),
      header: (it) => it.kind === "file",
      // Selected, a reference shows in the preview tab (the keyboard stays
      // in the list); Enter or a double-click opens it for good.
      onSelect: (it) => { if (it.kind === "ref") goto(it.at.path, it.at.range, true); },
      onActivate: (it) => { if (it.kind === "ref") goto(it.at.path, it.at.range, false); },
    }));
    refsPanel.focus("refs");
  };

  // The palette's `@`: the active file's symbols, filtered by what is
  // typed, each previewed as it is selected. Asked once per opening.
  // The last file's symbols, by `id:length`.
  /** const symCache: Map<String, LspSymbol[]> */
  const symCache = new Map();
  const KINDS = new Map([[5, "class"], [6, "method"], [12, "function"], [13, "variable"], [14, "constant"], [23, "struct"], [10, "enum"], [11, "interface"], [8, "field"], [2, "module"]]);
  const kindName = (k) => KINDS.get(k) || "";
  fresh.paletteMode(app, "@", {
    hint: "symbols",
    items: async (q) => {
      const v = active();
      if (!v) return [note("No language server for this file")];
      const key = `${v.buffer.id}:${v.buffer.length()}`;
      const cached = symCache.get(key);
      /** let list: LspSymbol[] */
      let list = [];
      if (cached) list = cached;
      else {
        try { list = await ask(v, "textDocument/documentSymbol", {}); } catch (e) { return [note(fresh.errorText(e))]; }
        symCache.clear();
        symCache.set(key, list);
      }
      /** const out: PaletteItem[] */
      const out = [];
      // `path`: the symbols it is inside, dotted (null at the top).
      /** const walk: (LspSymbol[], String | Null) => Undefined */
      const walk = (symbols, path) => {
        for (const s of symbols) {
          const range = s.range;
          const go = () => { const p = fresh.lspOffset(app, v.buffer, range.start.line, range.start.character); if (p != null) v.setCursor(p, { center: true }); };
          const inside = path ?? s.container;
          if (!q || s.name.toLowerCase().includes(q.toLowerCase())) out.push({ label: s.name, detail: [kindName(s.kind), inside ?? ""].filter(Boolean).join(" · "), run: go, preview: go });
          walk(s.children, path === null ? s.name : `${path}.${s.name}`);
        }
      };
      walk(list, null);
      return out.length ? out : [note(q ? "No symbol matches" : "No symbols")];
    },
  });
  const symbols = () => fresh.runWith(app, "palette.open", "@");

  // The palette's `%`: the workspace's symbols matching what is typed,
  // from every running server.
  // Each language's server: running (true) or stopped (false), from the
  // server; a language not in it has none started.
  /** let running: Map<String, LspState> */
  let running = new Map();
  /** const statusOf: (Dict<LspState>) => Map<String, LspState> */
  const statusOf = (d) => new Map(Object.entries(d));
  /** const isUp: (String) => Boolean */
  const isUp = (l) => found(running.get(l)).some((s) => s.kind === "running");
  const runningLanguages = async () => {
    try { running = statusOf(await fresh.lspStatus(app)); } catch { running = new Map(); }
    return [...running].filter(([, s]) => s.kind === "running").map(([l]) => l).sort();
  };
  fresh.paletteMode(app, "%", {
    hint: "workspace symbols",
    items: async (q) => {
      if (!q) return [note("Type a symbol's name")];
      const langs = await runningLanguages();
      if (!langs.length) return [note("No language server is running (open a file of its language)")];
      /** const out: PaletteItem[] */
      const out = [];
      for (const l of langs) {
        /** let found: LspWorkspaceSymbol[] */
        let found = [];
        try { found = await fresh.lspWorkspaceRequest(app, l, "workspace/symbol", { query: q }); } catch { continue; }
        for (const s of found) {
          const go = () => { goto(s.path, s.range, false); };
          out.push({
            label: s.name,
            detail: [kindName(s.kind), s.container ?? "", `${rel(s.path)}:${s.range.start.line + 1}`].filter(Boolean).join(" · "),
            run: go,
            preview: null,
          });
        }
      }
      return out.length ? out : [note("No symbol matches")];
    },
  });
  const workspaceSymbols = () => fresh.runWith(app, "palette.open", "%");

  // ---------------------------------------------------------------- edits

  // Apply a WorkspaceEdit through the documents (open or not), so every
  // client and every undo sees it.
  /** const applyWorkspaceEdit: (LspFileEdit[]) => Promise<Number> */
  const applyWorkspaceEdit = async (files) => {
    let n = 0;
    for (const f of files) {
      const b = await fresh.load(app, f.path);
      if (b) n += applyTextEdits(b, f.edits);
    }
    return n;
  };
  /** const applyTextEdits: (BufferHandle, LspTextEdit[]) => Number */
  const applyTextEdits = (b, edits) => {
    /** const ops: Op[] */
    const ops = [];
    const resolved = edits
      .flatMap((e) => {
        const s = fresh.lspOffset(app, b, e.range.start.line, e.range.start.character), end = fresh.lspOffset(app, b, e.range.end.line, e.range.end.character);
        return s !== null && end !== null ? [{ s, e: end, text: e.newText }] : [];
      })
      .sort((x, y) => y.s - x.s);
    for (const e of resolved) {
      if (e.e > e.s) ops.push(delOp(e.s, e.e - e.s));
      if (e.text) ops.push(insOp(e.s, e.text));
    }
    if (ops.length) b.edit(ops);
    return resolved.length;
  };

  // The identifier characters that end `s`.
  const wordEnd = (s) => s.slice(s.search(/[\w$]*$/));
  // The identifier characters that start `s`.
  const wordStart = (s) => s.slice(0, s.search(/[^\w$]|$/));
  // The identifier around the cursor, as a rename starts from (empty:
  // none). An identifier, not a word: `$el` is one.
  /** const currentWord: (ViewHandle) => String */
  const currentWord = (v) => {
    const p = v.cursor();
    return wordEnd(v.buffer.text(Math.max(0, p - 100), p) || "") + wordStart(v.buffer.text(p, p + 100) || "");
  };

  // What a server's prepareRename names: its placeholder, else the text of
  // its range (none: neither, the client's word stands).
  /** const renamedText: (ViewHandle, LspRenameAt) => String[] */
  const renamedText = (v, at) => {
    const named = at.placeholder, r = at.range;
    if (named !== null) return [named];
    if (r === null) return [];
    const s = fresh.lspOffset(app, v.buffer, r.start.line, r.start.character), e = fresh.lspOffset(app, v.buffer, r.end.line, r.end.character);
    return s !== null && e !== null ? listOf(v.buffer.text(s, e)) : [];
  };
  // Rename the symbol at the cursor. A server that checks the place first
  // (`textDocument/prepareRename`) is asked, as the terminal editor does:
  // it may refuse, and names what is renamed.
  const rename = async () => {
    const v = active();
    if (!v) return;
    /** let from: String */
    let from = currentWord(v);
    if (fresh.lspOffers(app, v.buffer, "textDocument/prepareRename")) {
      /** let at: LspRenameAt | Null */
      let at = null;
      try { at = await ask(v, "textDocument/prepareRename", {}); } catch (e) { return fresh.message(app, `Cannot rename: ${fresh.errorText(e)}`); }
      /** const checked: LspRenameAt | Null */
      const checked = at;
      if (checked === null) return fresh.message(app, "Cannot rename at this position");
      for (const t of renamedText(v, checked)) from = t;
    }
    const name = await fresh.input(app, { title: "Rename to", value: from, hint: "", select: true });
    if (!name) return;
    /** const r: LspFileEdit[] */
    const r = await ask(v, "textDocument/rename", { newName: name });
    if (!r.length) return fresh.message(app, "Nothing to rename here");
    fresh.message(app, `Renamed: ${await applyWorkspaceEdit(r)} edit(s)`);
  };

  const codeActions = async () => {
    const v = active();
    if (!v) return;
    const sel = v.selection() ?? { start: v.cursor(), end: v.cursor() };
    const toPos = (p) => fresh.lspPosition(app, v.buffer, p);
    const diags = fresh.diagnostics(app, v.buffer, Math.max(0, sel.start - 1), sel.end + 1).filter((d) => d.start <= sel.end && d.end >= sel.start);
    /** const r: LspAction[] */
    const r = await ask(v, "textDocument/codeAction", {
      range: { start: toPos(sel.start), end: toPos(sel.end) },
      context: { diagnostics: diags.map((d) => ({ message: d.message, severity: d.severity, range: { start: toPos(d.start), end: toPos(d.end) } })) },
    });
    if (!r.length) return fresh.message(app, "No code actions here");
    fresh.pick(app, {
      title: "Code actions",
      value: "",
      items: r.map((a) => ({ label: a.title, detail: a.kind ?? "", value: a })),
      onAccept: ({ value: a }) => { applyAction(v, a).catch((e) => { fresh.showError(app, e); }); },
      onChange: (_it) => {},
      onCancel: () => {},
    });
  };
  // Apply a code action: its edit, then its command. One the server fills
  // in lazily (no edit, no command, its `data` kept) is resolved first
  // (`codeAction/resolve`), as the terminal editor does.
  /** const applyAction: (ViewHandle, LspAction) => Promise<Undefined> */
  const applyAction = async (v, given) => {
    const lazy = given.resolve, lang = v.buffer.language();
    /** let a: LspAction */
    let a = given;
    if (lazy !== null && lang !== null && fresh.lspOffers(app, v.buffer, "codeAction/resolve")) a = await fresh.lspWorkspaceRequest(app, lang, "codeAction/resolve", JSON.parse(lazy));
    const edit = a.edit, cmd = a.command;
    if (edit) fresh.message(app, `Applied: ${a.title} (${await applyWorkspaceEdit(edit)} change(s))`);
    if (cmd) await ask(v, "workspace/executeCommand", { command: cmd.command, arguments: JSON.parse(cmd.arguments) });
  };

  /** const FORMAT: {tabSize: Number, insertSpaces: Boolean} */
  const FORMAT = { tabSize: 4, insertSpaces: true };
  // Format the document; with a selection, only it when the server
  // formats ranges (as the terminal editor's Format Buffer does).
  const format = async () => {
    const v = active();
    if (!v) return;
    const sel = v.selection();
    if (sel !== null && fresh.lspOffers(app, v.buffer, "textDocument/rangeFormatting")) return formatRange(v, sel);
    /** const r: LspTextEdit[] */
    const r = await ask(v, "textDocument/formatting", { options: FORMAT });
    if (!r.length) return fresh.message(app, "Already formatted (or the server does not format)");
    fresh.message(app, `Formatted: ${applyTextEdits(v.buffer, r)} edit(s)`);
  };
  const formatSelection = async () => {
    const v = active();
    if (!v) return;
    const sel = v.selection();
    if (sel === null) return fresh.message(app, "No selection to format");
    if (!fresh.lspOffers(app, v.buffer, "textDocument/rangeFormatting")) return fresh.message(app, "Format Selection is not supported by the language server");
    await formatRange(v, sel);
  };
  // Format bytes [sel.start, sel.end) (`textDocument/rangeFormatting`).
  /** const formatRange: (ViewHandle, {start: Number, end: Number}) => Promise<Undefined> */
  const formatRange = async (v, sel) => {
    const toPos = (p) => fresh.lspPosition(app, v.buffer, p);
    /** const r: LspTextEdit[] */
    const r = await ask(v, "textDocument/rangeFormatting", { range: { start: toPos(sel.start), end: toPos(sel.end) }, options: FORMAT });
    if (!r.length) return fresh.message(app, "The selection is already formatted");
    fresh.message(app, `Formatted the selection: ${applyTextEdits(v.buffer, r)} edit(s)`);
  };

  // ---------------------------------------------------------------- completion, hover, signatures

  // Completions at `pos` (a typed "." right after it, or the cursor).
  const completion = async (pos) => {
    const v = active();
    if (!v) return;
    /** const items: LspCompletion[] */
    const items = await askAt(v, "textDocument/completion", {}, pos);
    if (!items.length) return fresh.message(app, "No completions");
    const word = wordEnd(v.buffer.text(Math.max(0, v.cursor() - 100), v.cursor()) || "");
    const lang = v.buffer.language();
    // Each item as its server fills it in (`completionItem/resolve`: its
    // documentation, the edits it makes elsewhere), asked once.
    /** const filled: Map<String, Promise<LspCompletion>> */
    const filled = new Map();
    /** const full: (LspCompletion) => Promise<LspCompletion> */
    const full = (i) => {
      if (lang === null || !fresh.lspOffers(app, v.buffer, "completionItem/resolve")) return Promise.resolve(i);
      const known = filled.get(i.resolve);
      if (known !== undefined) return known;
      /** const asked: Promise<LspCompletion> */
      const asked = fresh.lspWorkspaceRequest(app, lang, "completionItem/resolve", JSON.parse(i.resolve)).catch(() => i);
      filled.set(i.resolve, asked);
      return asked;
    };
    // The selected item's documentation, beside the list.
    /** let selected: LspCompletion | Null */
    let selected = null;
    /** const showDocs: (LspCompletion) => Promise<Undefined> */
    const showDocs = async (i) => {
      selected = i;
      const given = i.documentation;
      const doc = given !== null ? given : (await full(i)).documentation;
      if (selected !== i) return;
      if (doc === null) fresh.closePopup(app);
      else fresh.popup(app, doc);
    };
    fresh.pick(app, {
      title: "Complete",
      value: word,
      items: items.slice(0, 500).map((i) => ({ label: i.label, detail: i.detail ?? "", value: i })),
      onAccept: ({ value: i }) => { selected = null; fresh.closePopup(app); accept(i, full).catch((e) => { fresh.showError(app, e); }); },
      onChange: ({ value: i }) => { showDocs(i); },
      onCancel: () => { selected = null; fresh.closePopup(app); },
    });
  };
  // Insert completion `i` in the active view, then the edits it makes
  // elsewhere (an import): those it came with, else those `full` fills in.
  /** const accept: (
   *   LspCompletion,
   *   (LspCompletion) => Promise<LspCompletion>,
   * ) => Promise<Undefined> */
  const accept = async (i, full) => {
    const vv = fresh.activeView(app);
    if (!vv) return;
    const b = vv.buffer;
    // The range the server gave, else the word before the cursor.
    const given = listOf(i.range).flatMap((r) => {
      const s = fresh.lspOffset(app, b, r.start.line, r.start.character);
      const e = fresh.lspOffset(app, b, r.end.line, r.end.character);
      return s !== null && e !== null ? [{ start: s, end: e }] : [];
    });
    const before = fresh.byteLen(wordEnd(b.text(Math.max(0, vv.cursor() - 100), vv.cursor()) || ""));
    const at = given.at(0) ?? { start: vv.cursor() - before, end: vv.cursor() };
    b.replace(at.start, at.end, i.insert);
    vv.setCursor(at.start + fresh.byteLen(i.insert), { center: false });
    const elsewhere = i.edits.length ? i.edits : (await full(i)).edits;
    if (elsewhere.length) applyTextEdits(b, elsewhere);
  };

  // Hover contents as text: markdown's code fences dropped (the popup is
  // monospace already) and its rules shortened.
  /** const hoverText: (String | Null) => String | Null */
  const hoverText = (md) => {
    if (md === null) return null;
    const text = md.split("\n").filter((l) => !/^\s*```/.test(l)).map((l) => (/^\s*(-{3,}|\*{3,}|_{3,})\s*$/.test(l) ? "───" : l)).join("\n").trim();
    return text === "" ? null : text;
  };
  fresh.hoverProvider(app, async (b, pos) => {
    const diags = fresh.diagnostics(app, b, Math.max(0, pos - 1), pos + 1).filter((d) => pos >= d.start && pos <= Math.max(d.end, d.start + 1));
    const problems = diags.map((d) => `${SEV[d.severity] || "error"}: ${d.message}`);
    /** let about: String | Null */
    let about = null;
    if (fresh.lspAvailable(app, b)) {
      try { about = hoverText(await fresh.lspRequestAt(app, b, "textDocument/hover", {}, pos)); } catch {}
    }
    const extra = about === null ? [] : [about];
    const parts = [...problems, ...extra];
    return parts.length ? parts.join("\n\n") : null;
  });
  const hover = async () => {
    const v = active();
    if (!v) return;
    const t = hoverText(await ask(v, "textDocument/hover", {}));
    if (t) fresh.popup(app, t);
  };

  // The signature at `pos` (right after a typed "(" or ",", or the cursor).
  const signatureHelp = async (pos) => {
    const v = active();
    if (!v) return;
    /** const sig: LspSignature | Null */
    const sig = await askAt(v, "textDocument/signatureHelp", {}, pos);
    if (!sig) return;
    const doc = sig.documentation;
    fresh.popup(app, doc ? `${sig.label}\n\n${doc}` : sig.label);
  };

  fresh.onBufferChanged(app, (buffer, { ops, local }) => {
    if (!local || !fresh.lspAvailable(app, buffer)) return;
    const op = ops[0];
    if (op?.t !== "ins") return;
    // The inserted text's first character: typing "(" inserts "()".
    const ch = op.text[0];
    // Asked about the place right after it (each request waits for the
    // edit to reach the server).
    const after = op.pos + fresh.byteLen(ch);
    if (ch === "(" || ch === ",") signatureHelp(after);
    else if (ch === "." && op.text.length === 1) completion(after);
  });

  // ---------------------------------------------------------------- diagnostics

  // The line number (1-based, as text) of byte `pos` in `b`, or "?".
  /** const lineLabel: (BufferHandle, Number) => String */
  const lineLabel = (b, pos) => {
    const L = b.lines();
    if (L === null) return "?";
    const first = L.firstLine;
    for (const i of fresh.heldLineAt(L, pos)) if (first !== null) return String(first + i + 1);
    return "?";
  };
  const renderDiagnostics = () => {
    const diagPanel = fresh.shown(app, "diagnostics");
    if (!diagPanel) return;
    // Each file with problems: a header row, then a row per problem.
    /** const items: DiagRow[] */
    const items = fresh.buffers(app).flatMap((b) => {
      const ds = fresh.diagnostics(app, b, 0, b.length() + 1);
      return ds.length ? [diagFile(b), ...ds.map((d) => problemRow(b, d, lineLabel(b, d.start)))] : [];
    });
    diagPanel.render(ui.list({
      ...ui.listProps("diags", items, (it) => it.kind === "file"
        ? ui.text({ ...ui.TEXT, bold: true }, shownName(it.b))
        : ui.row(ui.BOX, [ui.text({ ...ui.TEXT, color: [it.d.severity === 1 ? "diagnostic.error" : "diagnostic.warning"] }, it.d.severity === 1 ? "  ●" : "  ▲"), ui.text({ ...ui.TEXT, dim: true }, it.line), ui.text({ ...ui.TEXT, mono: true }, it.d.message.split("\n")[0])])),
      header: (it) => it.kind === "file",
      // The problem's buffer shown, at the problem.
      onActivate: (it) => {
        if (it.kind === "file") return;
        fresh.show(app, it.b, "tab");
        for (const v of listOf(fresh.activeView(app))) v.setCursor(it.d.start, { center: true });
      },
    }));
  };
  const diagnosticsPanel = () => {
    const diagPanel = fresh.panel(app, { id: "diagnostics", title: "Diagnostics", place: "bottom", onClose: null });
    renderDiagnostics();
    diagPanel.focus("diags");
  };
  fresh.onBuffer(app, "diagnostics.changed", (_b) => { renderDiagnostics(); });

  // ---------------------------------------------------------------- folding and status

  /** const refreshFolds: (BufferHandle) => Promise<Undefined> */
  const refreshFolds = async (b) => {
    if (!fresh.lspAvailable(app, b)) return;
    try {
      /** const folds: LspFold[] */
      const folds = await fresh.lspRequest(app, b, "textDocument/foldingRange", {});
      b.setFoldRanges(folds);
    } catch {}
  };
  // The status bar: the active file's server, or `LSP (off)` when it was
  // stopped.
  /** const showStatus: (BufferHandle | Null) => Undefined */
  const showStatus = (b) => {
    status.set(b === null ? "" : statusText(b), { title: "Language servers: Show Status", onClick: () => { fresh.run(app, "lsp.status"); } });
  };
  // A file's server as the status bar shows it.
  /** const statusText: (BufferHandle) => String */
  const statusText = (b) => {
    const lang = b.language();
    if (lang === null || b.isVirtual || !fresh.lspLanguages(app).includes(lang)) return "";
    return fresh.lspAvailable(app, b) ? `LSP ${lang}` : running.has(lang) ? "LSP (off)" : "";
  };
  fresh.onBuffer(app, "buffer.activated", (buffer) => { showStatus(buffer); refreshFolds(buffer); refreshHints(buffer); });
  // Its language changed: another server, or none.
  fresh.onBuffer(app, "buffer.info", (buffer) => { if (buffer.id === fresh.activeBuffer(app)?.id) showStatus(buffer); });
  // Each language's server: running, available (started with its first
  // file), or none found on the host.
  // Picking one offers to restart or stop it.
  const lspStatus = async () => {
    await runningLanguages();
    const langs = [...new Set([...fresh.lspLanguages(app), ...running.keys()])].sort();
    /** const state: (String) => String */
    const state = (l) => {
      for (const s of found(running.get(l))) return s.kind === "failed" ? `failed to start: ${s.why}` : s.kind;
      return fresh.lspLanguages(app).includes(l) ? "available (starts with a file)" : "not started";
    };
    if (!langs.length) { fresh.message(app, "No language server found on the host"); return; }
    fresh.pick(app, {
      title: fresh.trusted(app) ? "Language servers" : "Language servers (the workspace is restricted: trust it to start them)",
      value: "",
      items: langs.map((l) => ({ label: l, detail: state(l), value: l })),
      onAccept: async (it) => {
        if (!fresh.trusted(app)) return;
        const what = await fresh.choose(app, `${it.value} language server (${state(it.value)})`, [
          { label: isUp(it.value) ? "Restart" : "Start", value: "restart" },
          ...(isUp(it.value) ? [{ label: "Stop", value: "stop" }] : []),
        ]);
        if (what) await serverOp(what, it.value);
      },
      onChange: (_it) => {},
      onCancel: () => {},
    });
  };
  // The active file's language, when a server is found for it.
  const activeLanguage = () => {
    const b = fresh.activeBuffer(app);
    const l = b === null ? null : b.language();
    return l !== null && fresh.lspLanguages(app).includes(l) ? l : null;
  };
  // Restart or stop the active file's server (the list of them when it has
  // none).
  const activeServerOp = (what) => {
    const l = activeLanguage();
    if (l === null) lspStatus();
    else serverOp(what, l);
  };
  // Restart or stop language `l`'s server.
  const serverOp = async (what, l) => {
    try {
      running = statusOf(await (what === "stop" ? fresh.lspStop(app, l) : fresh.lspRestart(app, l)));
      fresh.message(app, what === "stop" ? `Stopped the ${l} language server` : `Restarted the ${l} language server`);
    } catch (e) { fresh.showError(app, e); }
  };
  fresh.onLspStatus(app, (s) => {
    running = statusOf(s);
    const b = fresh.activeBuffer(app);
    showStatus(b);
    for (const x of fresh.buffers(app)) { refreshHints(x); refreshTokens(x); refreshLenses(x); }
  });

  // ---------------------------------------------------------------- the symbol's occurrences

  // Where the server highlights a symbol's occurrences
  // (`textDocument/documentHighlight`), those of the one at the cursor are
  // its answer, asked once the cursor rests; the view highlights the word's
  // textual occurrences where it does not (view.js).
  /** const SYMBOL: Style */
  const SYMBOL = { fg: null, bg: "editor.occurrence_bg", bold: false, italic: false, underline: false, strike: false, mono: false, extendToLineEnd: false };
  const highlightLater = fresh.debouncer();
  /** const highlightSymbol: (ViewHandle) => Promise<Undefined> */
  const highlightSymbol = async (v) => {
    const b = v.buffer;
    const deco = b.decorations("symbol");
    const on = fresh.settings(app).flags.highlight_occurrences === true && fresh.lspOffers(app, b, "textDocument/documentHighlight");
    // A selection's occurrences are the view's.
    if (!on || v.selection() !== null) { deco.clear(); b.render(); return; }
    const pos = v.cursor(), len = b.length();
    /** let found: LspHighlight[] */
    let found = [];
    try { found = await ask(v, "textDocument/documentHighlight", {}); } catch { return; }
    // Moved or edited meanwhile: the next answer draws.
    if (v.cursor() !== pos || b.length() !== len) return;
    deco.clear();
    for (const h of found) {
      const s = fresh.lspOffset(app, b, h.range.start.line, h.range.start.character), e = fresh.lspOffset(app, b, h.range.end.line, h.range.end.character);
      if (s !== null && e !== null && e > s) deco.overlay(s, e, SYMBOL, { when: "always", mark: false, above: false });
    }
    b.render();
  };
  fresh.onBuffer(app, "cursor.moved", (buffer) => {
    if (!fresh.lspOffers(app, buffer, "textDocument/documentHighlight")) return;
    for (const v of listOf(fresh.activeView(app))) {
      if (v.buffer.id !== buffer.id) continue;
      // Off the occurrences drawn: they go now, not when the answer comes.
      const deco = buffer.decorations("symbol"), at = v.cursor();
      if (!deco.overlays().some((r) => at >= r.start && at <= r.end)) { deco.clear(); buffer.render(); }
      highlightLater(String(buffer.id), 250, () => { highlightSymbol(v); });
    }
  });

  // ---------------------------------------------------------------- inlay hints

  // A document's hints, drawn before the character they are at (in the
  // line numbers' colour), asked for the whole document once its text has
  // settled after an edit. An answer to an older text is dropped.
  const later = fresh.debouncer();
  /** const refreshHints: (BufferHandle) => Promise<Undefined> */
  const refreshHints = async (b) => {
    const deco = b.decorations("inlay");
    if (fresh.settings(app).flags.inlay_hints !== true || !fresh.lspAvailable(app, b) || !b.whole()) { deco.clear(); b.render(); return; }
    const L = b.lines();
    if (!L) return;
    const len = b.length(), text0 = b.text(0, Math.min(len, 64));
    /** let hints: LspHint[] */
    let hints = [];
    try {
      hints = await fresh.lspRequest(app, b, "textDocument/inlayHint", { range: { start: { line: 0, character: 0 }, end: { line: L.lines.length, character: 0 } } });
    } catch { return; }
    if (b.length() !== len || b.text(0, Math.min(len, 64)) !== text0) return;
    deco.clear();
    for (const hnt of hints) {
      const pos = fresh.lspOffset(app, b, hnt.position.line, hnt.position.character);
      if (pos == null) continue;
      const text = (hnt.paddingLeft ? " " : "") + hnt.label + (hnt.paddingRight ? " " : "");
      deco.inline(pos, text, { style: HINT, side: "before", edge: false, when: "always" });
    }
    b.render();
  };
  /** const hintsSoon: (BufferHandle) => Undefined */
  const hintsSoon = (b) => {
    later(String(b.id), 500, () => { refreshHints(b); });
  };
  fresh.onBuffer(app, "buffer.changed", (buffer) => { if (fresh.settings(app).flags.inlay_hints === true && fresh.lspAvailable(app, buffer)) hintsSoon(buffer); });
  const toggleHints = () => {
    fresh.settings(app).flags.inlay_hints = fresh.settings(app).flags.inlay_hints !== true;
    fresh.saveSettings(app);
    for (const b of fresh.buffers(app)) refreshHints(b);
    fresh.message(app, `Inlay hints: ${fresh.settings(app).flags.inlay_hints === true ? "on" : "off"}`);
  };
  // ---------------------------------------------------------------- semantic tokens

  // Where the server colours what it knows of the code
  // (`textDocument/semanticTokens/full`), its tokens are drawn over the
  // grammar's colours, in the theme's syntax colours as the terminal
  // editor maps them, asked for the whole document once its text has
  // settled after an edit. An answer to an older text is dropped.
  /** const TOKEN_KEYS: Map<String, String> */
  const TOKEN_KEYS = new Map([
    ["keyword", "syntax.keyword"], ["modifier", "syntax.keyword"],
    ["function", "syntax.function"], ["method", "syntax.function"], ["macro", "syntax.function"], ["decorator", "syntax.function"],
    ["type", "syntax.type"], ["class", "syntax.type"], ["interface", "syntax.type"], ["struct", "syntax.type"],
    ["typeParameter", "syntax.type"], ["namespace", "syntax.type"], ["enum", "syntax.type"],
    ["number", "syntax.constant"], ["string", "syntax.string"], ["regexp", "syntax.string"],
    ["operator", "syntax.operator"], ["comment", "syntax.comment"],
  ]);
  // A token's colour: deprecated in the warnings' colour, else its type's
  // (a variable's, for the rest).
  /** const tokenStyle: (LspToken) => Style */
  const tokenStyle = (t) => {
    const fg = t.modifiers.includes("deprecated") ? "diagnostic.warning" : TOKEN_KEYS.get(t.type) ?? "syntax.variable";
    return { fg, bg: null, bold: false, italic: false, underline: false, strike: false, mono: false, extendToLineEnd: false };
  };
  /** const refreshTokens: (BufferHandle) => Promise<Undefined> */
  const refreshTokens = async (b) => {
    const deco = b.decorations("semantic");
    if (!fresh.lspOffers(app, b, "textDocument/semanticTokens/full") || !b.whole()) { deco.clear(); b.render(); return; }
    const len = b.length(), text0 = b.text(0, Math.min(len, 64));
    /** let tokens: LspToken[] */
    let tokens = [];
    try { tokens = await fresh.lspRequest(app, b, "textDocument/semanticTokens/full", {}); } catch { return; }
    if (b.length() !== len || b.text(0, Math.min(len, 64)) !== text0) return;
    deco.clear();
    for (const t of tokens) {
      const s = fresh.lspOffset(app, b, t.line, t.character), e = fresh.lspOffset(app, b, t.line, t.character + t.length);
      if (s !== null && e !== null && e > s) deco.overlay(s, e, tokenStyle(t), { when: "always", mark: false, above: false });
    }
    b.render();
  };
  fresh.onBuffer(app, "buffer.changed", (buffer) => {
    if (fresh.lspOffers(app, buffer, "textDocument/semanticTokens/full")) later(`tokens:${buffer.id}`, 500, () => { refreshTokens(buffer); });
  });
  fresh.onBuffer(app, "buffer.activated", (buffer) => { refreshTokens(buffer); });

  // ---------------------------------------------------------------- code lenses

  // Where the server offers code lenses (`textDocument/codeLens`: "3
  // references", "Run test"), each line's are drawn in a row above it, in
  // the inlay hints' colour, those it fills in lazily resolved
  // (`codeLens/resolve`); asked for the whole document once its text has
  // settled after an edit. LSP: Run Code Lens… runs one: those of the
  // cursor's line, else the file's.
  /** const LENS: Style */
  const LENS = { fg: "editor.line_number_fg", bg: null, bold: false, italic: false, underline: false, strike: false, mono: false, extendToLineEnd: false };
  // Each buffer's lenses, as last drawn.
  /** const lensesOf: Map<Number, LspLens[]> */
  const lensesOf = new Map();
  /** const refreshLenses: (BufferHandle) => Promise<Undefined> */
  const refreshLenses = async (b) => {
    const deco = b.decorations("lens");
    const lang = b.language();
    if (lang === null || !fresh.lspOffers(app, b, "textDocument/codeLens") || !b.whole()) { deco.clear(); lensesOf.delete(b.id); b.render(); return; }
    const L = b.lines();
    if (!L) return;
    const len = b.length(), text0 = b.text(0, Math.min(len, 64));
    /** let given: LspLens[] */
    let given = [];
    try { given = await fresh.lspRequest(app, b, "textDocument/codeLens", {}); } catch { return; }
    const resolves = fresh.lspOffers(app, b, "codeLens/resolve");
    /** const lenses: LspLens[] */
    const lenses = await Promise.all(given.map((l) => (l.command !== null || !resolves ? Promise.resolve(l) : fresh.lspWorkspaceRequest(app, lang, "codeLens/resolve", JSON.parse(l.resolve)).catch(() => l))));
    if (b.length() !== len || b.text(0, Math.min(len, 64)) !== text0) return;
    deco.clear();
    lensesOf.set(b.id, lenses);
    // Each line's titles, in a row above it, indented as the line is.
    /** const rows: Map<Number, String[]> */
    const rows = new Map();
    for (const l of lenses) for (const t of listOf(l.title)) rows.set(l.range.start.line, [...(rows.get(l.range.start.line) ?? []), t]);
    for (const [line, titles] of rows) {
      for (const i of fresh.heldIndex(L, line)) {
        const indent = (/^\s*/.exec(L.lines[i]) ?? [""])[0];
        deco.line(L.starts[i], { text: indent + titles.join(" | "), style: LENS, above: true, order: 0, when: "always" });
      }
    }
    b.render();
  };
  fresh.onBuffer(app, "buffer.changed", (buffer) => {
    if (fresh.lspOffers(app, buffer, "textDocument/codeLens")) later(`lenses:${buffer.id}`, 500, () => { refreshLenses(buffer); });
  });
  fresh.onBuffer(app, "buffer.activated", (buffer) => { refreshLenses(buffer); });
  const runLens = () => {
    const v = active();
    if (!v) return;
    /** const runnable: {lens: LspLens, command: LspCommand}[] */
    const runnable = (lensesOf.get(v.buffer.id) ?? []).flatMap((l) => {
      const c = l.command;
      return c !== null ? [{ lens: l, command: c }] : [];
    });
    if (!runnable.length) return fresh.message(app, "No code lenses in this file");
    const at = fresh.lspPosition(app, v.buffer, v.cursor());
    const here = runnable.filter((r) => at !== null && r.lens.range.start.line === at.line);
    const shown = here.length ? here : runnable;
    fresh.pick(app, {
      title: "Code lenses",
      value: "",
      items: shown.map((r) => ({ label: r.lens.title ?? r.command.command, detail: `line ${r.lens.range.start.line + 1}`, value: r.command })),
      onAccept: ({ value: c }) => { ask(v, "workspace/executeCommand", { command: c.command, arguments: JSON.parse(c.arguments) }).catch((e) => { fresh.showError(app, e); }); },
      onChange: (_it) => {},
      onCancel: () => {},
    });
  };

  // The server learned more (another file changed): its documents' hints,
  // tokens or lenses are asked again.
  fresh.onLspRefresh(app, (language, what) => {
    for (const b of fresh.buffers(app)) {
      if (b.language() !== language) continue;
      if (what === "inlayHint") refreshHints(b);
      if (what === "semanticTokens") refreshTokens(b);
      if (what === "codeLens") refreshLenses(b);
    }
  });
  // Trusting the workspace starts its language servers.
  fresh.on(app, "workspace.trusted", () => { const b = fresh.activeBuffer(app); showStatus(b); if (b) { refreshFolds(b); refreshHints(b); refreshTokens(b); refreshLenses(b); } });
  fresh.onBuffer(app, "buffer.saved", (buffer) => refreshFolds(buffer));

  fresh.registerKeyed(app, "lsp.definition", "F12", { title: "LSP: Go to Definition", hidden: false, run: definition });
  fresh.registerKeyed(app, "lsp.implementation", "C-F12", { title: "LSP: Go to Implementation", hidden: false, run: implementation });
  fresh.register(app, "lsp.declaration", { title: "LSP: Go to Declaration", hidden: false, run: declaration });
  fresh.register(app, "lsp.typeDefinition", { title: "LSP: Go to Type Definition", hidden: false, run: typeDefinition });
  fresh.registerKeyed(app, "lsp.references", "S-F12", { title: "LSP: Find References", hidden: false, run: references });
  fresh.registerKeyed(app, "lsp.completion", "C-Space", { title: "LSP: Completion", hidden: false, run: async () => { for (const v of listOf(active())) await completion(v.cursor()); } });
  fresh.registerKeyed(app, "lsp.hover", "C-k", { title: "LSP: Hover", hidden: false, run: hover });
  fresh.registerKeyed(app, "lsp.rename", "F2", { title: "LSP: Rename Symbol", hidden: false, run: rename });
  fresh.registerKeyed(app, "lsp.codeActions", "C-.", { title: "LSP: Code Actions", hidden: false, run: codeActions });
  fresh.registerKeyed(app, "lsp.format", "M-S-f", { title: "LSP: Format Document", hidden: false, run: format });
  fresh.register(app, "lsp.formatSelection", { title: "LSP: Format Selection", hidden: false, run: formatSelection });
  fresh.registerKeyed(app, "lsp.symbols", "C-S-o", { title: "Go to Symbol in File…", hidden: false, run: symbols });
  fresh.registerKeyed(app, "lsp.signatureHelp", "C-S-Space", { title: "LSP: Signature Help", hidden: false, run: async () => { for (const v of listOf(active())) await signatureHelp(v.cursor()); } });
  fresh.registerKeyed(app, "lsp.diagnostics", "C-S-m", { title: "Diagnostics: Show Panel", hidden: false, run: diagnosticsPanel });
  // The next (previous) diagnostic after (before) the cursor, round the
  // end of the file; its message in the status bar.
  const stepDiagnostic = async (dir) => {
    const v = fresh.activeView(app);
    if (!v) return;
    const ds = fresh.diagnostics(app, v.buffer, 0, v.buffer.length() + 1).sort((a, b) => a.start - b.start || a.severity - b.severity);
    if (!ds.length) { fresh.message(app, "No problems in this file"); return; }
    const at = v.cursor();
    const next = dir > 0 ? ds.find((x) => x.start > at) : [...ds].reverse().find((x) => x.start < at);
    const d = next !== undefined ? next : dir > 0 ? ds[0] : ds[ds.length - 1];
    await v.setCursor(d.start, { center: true });
    fresh.message(app, `${SEV[d.severity] || "error"}: ${d.message.split("\n")[0]}`);
  };
  fresh.registerKeyed(app, "lsp.nextDiagnostic", "F8", { title: "Go to Next Problem", hidden: false, run: async () => { await stepDiagnostic(1); } });
  fresh.registerKeyed(app, "lsp.prevDiagnostic", "S-F8", { title: "Go to Previous Problem", hidden: false, run: async () => { await stepDiagnostic(-1); } });
  fresh.register(app, "lsp.status", { title: "LSP: Show Status", hidden: false, run: lspStatus });
  fresh.register(app, "lsp.workspaceSymbols", { title: "Go to Symbol in Workspace…", hidden: false, run: workspaceSymbols });
  fresh.register(app, "lsp.restart", { title: "LSP: Start/Restart Server", hidden: false, run: () => activeServerOp("restart") });
  fresh.register(app, "lsp.stop", { title: "LSP: Stop Server", hidden: false, run: () => activeServerOp("stop") });
  fresh.register(app, "lsp.codeLens", { title: "LSP: Run Code Lens…", hidden: false, run: runLens });
  fresh.register(app, "lsp.toggleInlayHints", { title: "LSP: Toggle Inlay Hints", hidden: false, run: toggleHints });
}
