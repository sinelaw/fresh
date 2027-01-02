// The palette: one input over a list, in four modes picked by prefix, as in
// the editor —
//   (none) files     fuzzy file finder (server-side), `path:line:col` jumps
//   >      commands  every registered command, with its key
//   #      buffers   open buffers by name
//   :      line      go to a line, previewed as you type
//   @      symbols   (and any prefix a plugin provides: `provide`) the
//                    selected item previewed, Escape puts the view back
// — and the general pick-from-a-list / ask-for-text prompts plugins use.

/** import type { Chrome } from "./chrome.js" */
import { rpcIn } from "./rpc.js";
import { shownFrom, parentOf } from "./paths.js";
import { FilePicker, startFolder, joined } from "./file_browser.js";

import { some, none, found, listOf } from "./maybe.js";

// A palette row that runs `run` when chosen (none: a note).
/** function paletteItem(
 *   label: String,
 *   detail: String | Null,
 *   run: (() => Undefined) | Null,
 * ) => PaletteItem */
function paletteItem(label, detail, run) { return { label, detail, run, preview: null }; }
// A row that runs `preview` as it is selected.
/** function previewingItem(
 *   label: String,
 *   detail: String | Null,
 *   run: () => Undefined,
 *   preview: () => Undefined,
 * ) => PaletteItem */
function previewingItem(label, detail, run, preview) { return { label, detail, run, preview }; }

// What the prompt shows and does: its label, first text and hint; where
// its rows come from as the text changes (none: it asks for text); and
// what runs as the text changes, as a row is selected, on Enter (the
// row, if any, and the text) and when it is given up. A prompt asking for
// text has no rows. A prompt may take keys of its input first (`key`:
// whether it took the key), and Enter on a row (`enter`: whether it took
// it, the prompt staying open). The row selected at first, among those for
// its first text, is `start` (0: the first).
/** type PromptSpec = {
 *   label: String,
 *   value: String,
 *   hint: String,
 *   start: Number,
 *   source: (String) => Promise<PaletteItem[]>,
 *   onChange: (String) => Undefined,
 *   onSelect: (PaletteItem | Undefined) => Undefined,
 *   onAccept: (PaletteItem | Undefined, String) => Undefined,
 *   onCancel: () => Undefined,
 *   key: (Ev) => Boolean,
 *   enter: (PaletteItem | Undefined) => Boolean,
 *   stacked: Boolean,
 * } */
/** function promptSpec(
 *   label: String,
 *   value: String,
 *   hint: String,
 *   source: (String) => Promise<PaletteItem[]>,
 *   onChange: (String) => Undefined,
 *   onSelect: (PaletteItem | Undefined) => Undefined,
 *   onAccept: (PaletteItem | Undefined, String) => Undefined,
 *   onCancel: () => Undefined,
 * ) => PromptSpec */
function promptSpec(label, value, hint, source, onChange, onSelect, onAccept, onCancel) {
  return { label, value, hint, start: 0, source, onChange, onSelect, onAccept, onCancel, key: noKey, enter: noEnter, stacked: false };
}
/** function noKey(e: Ev) => Boolean */
function noKey(_e) { return false; }
/** function noEnter(it: PaletteItem | Undefined) => Boolean */
function noEnter(_it) { return false; }
/** function noSpec() => PromptSpec[] */
function noSpec() { return []; }
/** function noItems() => PaletteItem[] */
function noItems() { return []; }

// A palette mode (`fresh.paletteMode`): its hint, and its rows for the
// text after its prefix.
/** type PaletteMode = {hint: String, items: (String) => Promise<PaletteItem[]>} */
/** function noModes() => Map<String, PaletteMode> */
function noModes() { return new Map(); }

// Run a palette row's action, or its preview: whether it has one.
/** function ran(it: PaletteItem | Undefined) => Boolean */
function ran(it) {
  const run = it === undefined ? null : it.run;
  if (run === null) return false;
  run();
  return true;
}
/** function previewed(it: PaletteItem | Undefined) => Boolean */
function previewed(it) {
  const preview = it === undefined ? null : it.preview;
  if (preview === null) return false;
  preview();
  return true;
}

// `list` narrowed to what matches `q` by the editor's fuzzy matcher
// (`fuzzy`), ranked as the editor's palette ranks: by the first of `keys`
// that matches (a name before a description), then by score, then in the
// given order; all of it, in order, for no query.
/** function rankedBy<T>(list: T[], keys: ((T) => String)[], q: String, fuzzy: Fuzzy) => T[] */
function rankedBy(list, keys, q, fuzzy) {
  if (q.trim() === "") return list;
  const scores = keys.map((key) => fuzzy(q, list.map(key)));
  /** const hit: (Number) => {kind: Number, score: Number}[] */
  const hit = (i) => {
    for (let k = 0; k < scores.length; k++) {
      const score = scores[k][i];
      if (score !== null) return [{ kind: k, score }];
    }
    return [];
  };
  return list.flatMap((x, i) => hit(i).map((h) => ({ kind: h.kind, score: h.score, i, x })))
    .sort((a, b) => a.kind - b.kind || b.score - a.score || a.i - b.i)
    .map((r) => r.x);
}

// The longest string every one of `list` starts with.
/** function commonPrefix(list: String[]) => String */
function commonPrefix(list) {
  let p = list.at(0) ?? "";
  for (const s of list) while (!s.startsWith(p)) p = p.slice(0, -1);
  return p;
}

// The most rows the palette shows (the rest are narrowed to by typing).
const ROWS_SHOWN = 300;

// The prompt that picks from `o`'s list. Enter with nothing left to pick
// is a cancel.
/** function pickSpec<T>(o: PickOptions<T>, fuzzy: Fuzzy) => PromptSpec */
export function pickSpec(o, fuzzy) {
  const rows = o.items.map((it) => previewingItem(it.label, it.detail, () => { o.onAccept(it); }, () => { o.onChange(it); }));
  return {
    ...promptSpec(o.title, o.value, "", async (q) => rankedBy(rows, [(it) => it.label, (it) => it.detail ?? ""], q, fuzzy), (_q) => {},
      (it) => { previewed(it); },
      (it, _q) => { if (!ran(it)) o.onCancel(); },
      () => { o.onCancel(); }),
    start: o.start,
  };
}

// Pick one of `choices` in palette `palette`: the current one
// (none: no choice is) is marked and selected at first. Resolves with the
// value picked (a list of at most one: none when given up).
/** function pickAmong<T>(
 *   palette: Palette,
 *   title: String,
 *   choices: PickItem<T>[],
 *   current: T | Null,
 * ) => Promise<T[]> */
export function pickAmong(palette, title, choices, current) {
  const items = choices.map((c) => (c.value === current ? { label: c.label, detail: c.detail ? `${c.detail} · current` : "current", value: c.value } : c));
  const start = Math.max(0, items.findIndex((c) => c.value === current));
  return new Promise((resolve) => {
    palette.show(pickSpec({ title, value: "", items, start, onAccept: (it) => { resolve([it.value]); }, onChange: (_it) => {}, onCancel: () => { resolve([]); } }, palette.editor.fuzzy));
  });
}

// A prompt whose rows its owner gives as they change (`Palette.setItems`:
// the editor's plugin prompts, `startPrompt` and `setPromptSuggestions`).
// Its source answers with `rows()`, the rows given so far.
/** function givenPrompt(
 *   label: String,
 *   value: String,
 *   rows: () => PaletteItem[],
 *   onChange: (String) => Undefined,
 *   onSelect: (PaletteItem | Undefined) => Undefined,
 *   onAccept: (PaletteItem | Undefined, String) => Undefined,
 *   onCancel: () => Undefined,
 * ) => PromptSpec */
export function givenPrompt(label, value, rows, onChange, onSelect, onAccept, onCancel) {
  return promptSpec(label, value, "", async (_q) => rows(), onChange, onSelect, onAccept, onCancel);
}
// A row that only shows (choosing it is the prompt's owner's to act on).
/** function givenItem(label: String, detail: String | Null) => PaletteItem */
export function givenItem(label, detail) { return paletteItem(label, detail, null); }

export class Palette {
  // `editor` (main.js): where the active view is (to put it back), and the
  // commands, buffers, recent files and files the palette lists; `chrome`:
  // the page, which draws it; `toolbarEl`: the element a plugin's toolbar
  // for its prompt (`setPromptToolbar`) is drawn into by the widget
  // runtime (widget_runtime.js), which the page places in the prompt.
  /** method constructor(editor: PaletteEditor, chrome: Chrome, toolbarEl: El) => Undefined */
  constructor(editor, chrome, toolbarEl) {
    this.editor = editor;
    this.chrome = chrome;
    // What it says: its label, the text typed and its hint; the text to be
    // focused ("focus"), or focused and selected ("select"), as it is
    // drawn next (""; neither); and its width as laid out.
    this.label = "";
    this.query = "";
    this.hint = "";
    this.focusing = "";
    this.width = 0;
    // Its rows' layout: a row's detail under its label, both at the start
    // (`#prompt.stacked`: a list of names each with a sentence about it,
    // the skins), else beside it at the row's end.
    this.stacked = false;
    this.toolbarEl = toolbarEl;
    this.items = noItems();
    this.sel = 0;
    this.specs = noSpec(); // the prompt open: a list of at most one
    this.seq = 0;
    this.providers = noModes(); // a palette mode by its prefix
  }

  // A mode for prefix `prefix` (one character): `items(query)` resolves
  // with PaletteItems; an item's `preview()` runs as it is selected
  // (Escape puts the view back where it was).
  provide(prefix, o) { this.providers.set(prefix, o); }

  // The prompt: its label and input, a plugin's toolbar, its rows and its
  // hint (hidden while none is open).
  /** method view(b: Builder) => Undefined */
  view(b) {
    b.open("div", "prompt", [this.isOpen ? "" : "hidden", this.stacked ? "stacked" : ""].filter((c) => c !== "").join(" "));
    b.attr("id", "prompt");
    b.on("resize", (e) => { this.width = e.targetWidth; });
    // Focus moved elsewhere in the page closes it (its rows keep the focus
    // as they are pressed; switching to another window leaves it).
    b.on("focusout", (e) => { if (this.isOpen && !e.inside && document.hasFocus()) this.cancel(); });
    b.open("div", "bar", "bar");
    b.leaf("span", "label", "label", this.label);
    b.leaf("input", "input", "", "");
    b.attr("spellcheck", "false");
    b.attr("autocomplete", "off");
    b.prop("value", this.query);
    if (this.focusing !== "") {
      b.prop(this.focusing, "true");
      this.focusing = "";
      this.chrome.once();
    }
    b.on("input", (e) => {
      this.query = e.value;
      this.changed();
    });
    b.on("keydown", (e) => { this.key(e); });
    b.close();
    b.place("toolbar", this.toolbarEl);
    b.open("div", "list", "list");
    this.items.slice(0, ROWS_SHOWN).forEach((it, i) => {
      b.open("div", String(i), "item" + (i === this.sel ? " sel" : ""));
      if (i === this.sel) b.prop("reveal", "true");
      b.on("mousedown", (e) => {
        e.preventDefault();
        this.sel = i;
        this.accept();
      });
      b.leaf("span", "t", "t", it.label);
      b.leaf("span", "d", "d", it.detail ?? "");
      b.close();
    });
    // More than are shown: typing narrows them.
    if (this.items.length > ROWS_SHOWN) b.leaf("div", "more", "item more", `${this.items.length - ROWS_SHOWN} more: type to narrow`);
    b.close();
    b.leaf("div", "hint", "hint", this.hint);
    b.close();
  }

  // The keyboard to the input (`select`: its text selected, to type over),
  // now.
  /** method focusInput(select: Boolean) => Undefined */
  focusInput(select) {
    this.focusing = select ? "select" : "focus";
    this.chrome.flush();
  }

  get isOpen() { return this.specs.length > 0; }

  // The palette, in the mode `prefix` selects.
  palette(prefix) {
    const origin = this.editor.here();
    let moved = false;
    /** const modes: String[] */
    const modes = [];
    this.providers.forEach((o, k) => { modes.push(`${k} ${o.hint}`); });
    const hint = ["files · > commands · # buffers · : go to line", ...modes].join(" · ");
    this.show(promptSpec("", prefix, hint, (q) => this.paletteItems(q),
      (q) => {
        // Preview a `:N` jump; Escape puts the view back.
        const m = /^:(\d+)/.exec(q);
        if (m !== null) this.editor.goto(parseInt(m[1], 10) - 1);
      },
      // A provider's item previews where it goes.
      (it) => { if (previewed(it)) moved = true; },
      (it, q) => {
        // The jump is remembered from where the palette opened, not from
        // the preview.
        if (/^:\d/.test(q)) for (const o of origin) o.remember();
        if (!ran(it)) this.openTyped(q);
      },
      () => {
        if (!moved && !/^:\d/.test(this.query)) return;
        for (const o of origin) o.restore();
      }));
  }

  // (Of the window shown as `q` was typed: its files are found and opened
  // there.)
  async paletteItems(q) {
    const ed /*: PaletteEditor */ = this.editor;
    const win = ed.window();
    if (q.startsWith(">")) {
      const commands /*: PaletteCommand[] */ = ed.commands();
      const sorted = [...commands].sort((a, b) => a.title.localeCompare(b.title));
      return rankedBy(sorted, [(c) => c.title], q.slice(1), ed.fuzzy)
        .map((c) => paletteItem(c.title, [...(c.keys.length > 0 ? [c.keys.join(", ")] : []), ...(c.source !== "core" ? [c.source] : [])].join(" · "), c.run));
    }
    if (q.startsWith("#")) {
      const buffers /*: PaletteBuffer[] */ = ed.buffers();
      return rankedBy(buffers, [(b) => b.name], q.slice(1), ed.fuzzy)
        .map((b) => paletteItem(`${b.modified ? "● " : ""}${b.name}`, b.path.map((p) => shownFrom(ed.root(), p)).at(0) ?? (b.stored ? "unsaved" : "virtual"), b.show));
    }
    const pr = this.providers.get(q[0]);
    for (const m of found(pr)) return await m.items(q.slice(1).trim());
    if (q.startsWith(":")) {
      const n = parseInt(q.slice(1), 10);
      return [n > 0 ? paletteItem(`Go to line ${n}`, null, () => { ed.goto(n - 1); }) : paletteItem("Type a line number", null, null)];
    }
    const m = /^(.*?)(?::(\d+)(?::(\d+))?)?$/.exec(q);
    // Nothing typed: the files opened lately.
    if (!q.trim()) {
      const recent /*: String[] */ = ed.recent();
      return recent.map((p) => paletteItem(shownFrom(ed.root(), p), "recent", () => { ed.open(win, p); }));
    }
    if (!m) return [];
    const files = (await rpcIn(win, "fs.find", { query: m[1] })).files;
    return files.map((f) => paletteItem(f, null, () => { this.openAt(win, f, m[2], m[3]); }));
  }

  openTyped(q) {
    const m = /^(.+?)(?::(\d+)(?::(\d+))?)?$/.exec(q.trim());
    if (m && !/^[>#:]/.test(q) && !this.providers.has(q[0])) this.openAt(this.editor.window(), m[1], m[2], m[3]);
  }
  // Open `path` in window `win` at `line` and `column` as typed after it
  // (`path:line:col`; either may be missing).
  openAt(win, path, line, column) {
    if (line) this.editor.openAt(win, path, Number(line), column ? Number(column) : 1);
    else this.editor.open(win, path);
  }

  // Pick a value from a list (`o`: a PickOptions, types/fresh.d.js).
  /** method open(o: PickOptions<String>) => Undefined */
  open(o) { this.show(pickSpec(o, this.editor.fuzzy)); }
  // The same, each row's detail under its label, both at the start: for
  // items described in a sentence (the skins).
  /** method openStacked(o: PickOptions<String>) => Undefined */
  openStacked(o) { this.show({ ...pickSpec(o, this.editor.fuzzy), stacked: true }); }
  // Ask a question with a few answers [{label, value}]: resolves with the
  // value of the one picked, or null when cancelled.
  /** method choose(
   *   title: String,
   *   answers: {label: String, value: String}[],
   * ) => Promise<String | Null> */
  choose(title, answers) {
    return new Promise((resolve) => this.open({
      title,
      value: "",
      items: answers.map((a) => ({ label: a.label, detail: "", value: a.value })),
      start: 0,
      onAccept: (it) => { resolve(some(it.value)); },
      onChange: (_it) => {},
      onCancel: () => { resolve(none()); },
    }));
  }
  // Ask a yes/no question: resolves true when `yes` is picked.
  /** method confirm(title: String, yes: String) => Promise<Boolean> */
  async confirm(title, yes) {
    return (await this.choose(title, [{ label: yes, value: "yes" }, { label: "Cancel", value: "cancel" }])) === "yes";
  }

  // Pick a file folder by folder (file_browser.js), from folder `dir`
  // (none: the active file's, else the workspace's; relative: under the
  // workspace's), hidden files shown as `hidden` says (none: as the
  // editor's configuration does). `title` asks for it. The text filters
  // the folder's entries; a folder's row, or text naming a folder and
  // ending in "/", goes into it; Backspace with no text goes up; Alt+.
  // shows or hides hidden files; Enter on a file's row, or on text naming
  // a file, picks it. Resolves with its absolute path (a list of at most
  // one: none when given up).
  /** method pickFile(
   *   title: String,
   *   dir: String | Null,
   *   hidden: Boolean | Null,
   * ) => Promise<String[]> */
  pickFile(title, dir, hidden) { return this.pick(title, dir, hidden, false); }

  // Pick a folder (Switch Project's, as the editor's browser chooses one):
  // as `pickFile`, but Enter chooses a folder: the one the text names,
  // else the folder's row selected ("./", first: the folder shown), else
  // (no row) the folder shown; on a file's row it does nothing, and "../"
  // goes up.
  /** method pickFolder(title: String, dir: String | Null) => Promise<String[]> */
  pickFolder(title, dir) { return this.pick(title, dir, null, true); }

  // A file, or a folder (`folder`), picked folder by folder.
  /** method pick(
   *   title: String,
   *   dir: String | Null,
   *   hidden: Boolean | Null,
   *   folder: Boolean,
   * ) => Promise<String[]> */
  pick(title, dir, hidden, folder) {
    const ed = this.editor;
    const picker = new FilePicker(ed.window(), hidden ?? ed.showHidden(), folder);
    // Each row shown, by its palette row.
    /** const shown: Map<PaletteItem, Pickable> */
    const shown = new Map();
    return new Promise((resolve) => {
      // The folder last gone to (the one shown once it is listed): typed
      // text is read against it, so what is typed while a folder is
      // listed lands in that folder.
      let target = "";
      // The folders gone to, listed one after another: whether the last
      // could be.
      /** let going: Promise<Boolean> */
      let going = Promise.resolve(true);
      // Go to folder `path`, the text kept (`keep`) or gone: whether it
      // could be listed (if not, the folder shown stays).
      /** let into: (String, Boolean) => Promise<Boolean> */
      let into = async (_path, _keep) => false;
      /** const rows: (String) => Promise<PaletteItem[]> */
      const rows = async (q) => {
        // Text with a "/": the folder it names is gone to and the text
        // keeps what follows (as the editor's browser does), at once, so
        // the next keys add to it; a folder that cannot be listed gives
        // the text back.
        const cut = q.lastIndexOf("/");
        if (cut >= 0) {
          const head = q.slice(0, cut + 1);
          this.query = q.slice(cut + 1);
          this.focusInput(false);
          if (await into(joined(target, head), true)) return this.items;
          this.query = head + this.query;
          this.focusInput(false);
        }
        shown.clear();
        return picker.rows(q).map((r) => {
          const it = givenItem(r.label, null);
          shown.set(it, r);
          return it;
        });
      };
      /** const spec: PromptSpec */
      const spec = {
        // (Once the folders gone to are listed: a row of a folder left
        // is no longer one.)
        ...promptSpec(title, "", "", rows, (_q) => {}, (_it) => {}, (it, q) => { void going.then(() => {
          const row = found(it === undefined ? undefined : shown.get(it));
          if (folder) {
            // The folder the text names, else the selected row's, else
            // the one shown.
            const chosen = () => {
              for (const r of row.filter((x) => !x.dir)) ed.report(`${r.label}: not a folder`);
              resolve(row.length > 0 ? row.filter((r) => r.dir).map((r) => r.path) : [picker.at]);
            };
            if (q === "") { chosen(); return; }
            const path = joined(picker.at, q);
            picker.is(path, true).then((yes) => { if (yes) resolve([path]); else chosen(); });
            return;
          }
          for (const r of row) { resolve([r.path]); return; }
          if (q === "") { resolve([]); return; }
          const path = joined(picker.at, q);
          picker.is(path, false).then((yes) => {
            if (!yes) ed.report(`${q}: not a file`);
            resolve(yes ? [path] : []);
          });
        }); }, () => { resolve([]); }),
        key: (e) => {
          if (e.key === "Backspace" && this.query === "" && target !== "/") { into(parentOf(target), false); return true; }
          if (e.altKey && e.code === "Period") { picker.hidden = !picker.hidden; this.changed(); return true; }
          return false;
        },
        enter: (it) => {
          for (const r of found(it === undefined ? undefined : shown.get(it))) {
            // Picking a folder, a folder's row is chosen and a file's is
            // nothing (unless the text names a folder); "../" goes up.
            if (folder && !r.up) return !r.dir && this.query === "";
            if (!r.dir) return false;
            into(r.path, false);
            return true;
          }
          return false;
        },
      };
      into = (path, keep) => {
        target = path;
        if (!keep) { this.query = ""; this.focusInput(false); }
        going = going.then(async () => {
          if (!(await picker.go(path))) { target = picker.at; return false; }
          if (!this.showing(spec)) return false;
          this.setHint(spec, shownFrom(ed.root(), picker.at));
          await this.changed();
          return true;
        });
        return going;
      };
      this.show(spec);
      // The folder it starts in (the workspace's, when that one is gone).
      const root = ed.root();
      const first = startFolder(dir, ed.activeFile(), root);
      target = first;
      going = (async () => {
        if (!(await picker.go(first))) await picker.go(root);
        if (target === first) target = picker.at;
        if (!this.showing(spec)) return false;
        this.setHint(spec, shownFrom(root, picker.at));
        await this.changed();
        return true;
      })();
    });
  }

  // Ask for text (`o`: an AskOptions): resolves with it, or null when
  // cancelled.
  /** method ask(o: AskOptions) => Promise<String | Null> */
  ask(o) {
    return new Promise((resolve) => {
      this.show(promptSpec(o.title, o.value, o.hint, async (_q) => noItems(), (_q) => {}, (_it) => {}, (_it, q) => { resolve(some(q)); }, () => { resolve(none()); }));
      if (o.select) this.focusInput(true);
    });
  }

  // Whether prompt `spec` is the one open.
  /** method showing(spec: PromptSpec) => Boolean */
  showing(spec) { return this.specs.includes(spec); }
  // Prompt `spec`'s rows are now `items`, `sel` selected (it must be the
  // one open).
  /** method setItems(spec: PromptSpec, items: PaletteItem[], sel: Number) => Undefined */
  setItems(spec, items, sel) {
    if (!this.showing(spec)) return;
    this.seq++;
    this.items = items;
    this.sel = Math.max(0, Math.min(items.length - 1, sel));
    this.render();
  }
  // Prompt `spec`'s hint (the text right of its input).
  /** method setHint(spec: PromptSpec, text: String) => Undefined */
  setHint(spec, text) {
    if (!this.showing(spec)) return;
    this.hint = text;
    this.render();
  }

  show(spec) {
    if (this.isOpen) this.cancel();
    this.specs = [spec];
    this.label = spec.label;
    this.hint = spec.hint;
    this.stacked = spec.stacked;
    this.query = spec.value;
    this.items = [];
    this.sel = 0;
    this.focusInput(false);
    this.changed();
  }

  async changed() {
    for (const s of this.specs) {
      const q = this.query;
      s.onChange(q);
      const seq = ++this.seq;
      const r = await s.source(q);
      if (!this.specs.includes(s) || seq !== this.seq) return;
      this.items = r;
      // The row it starts on, for its first text; else the first.
      const start = q === s.value ? s.start : 0;
      this.sel = Math.max(0, Math.min(Math.min(r.length, ROWS_SHOWN) - 1, start));
      this.render();
      if (r.length) s.onSelect(r[this.sel]);
    }
  }

  // What it shows changed: drawn on the next frame.
  render() { this.chrome.mark(); }

  key(e) {
    for (const s of this.specs) if (s.key(e)) { e.preventDefault(); return; }
    const move = (d) => {
      this.sel = Math.max(0, Math.min(Math.min(this.items.length, ROWS_SHOWN) - 1, this.sel + d));
      this.render();
      for (const s of this.specs) s.onSelect(this.items[this.sel]);
    };
    if (e.key === "Escape") { e.preventDefault(); this.cancel(); }
    else if (e.key === "Enter") { e.preventDefault(); this.accept(); }
    else if (e.key === "ArrowDown") { e.preventDefault(); move(1); }
    else if (e.key === "ArrowUp") { e.preventDefault(); move(-1); }
    else if (e.key === "PageDown") { e.preventDefault(); move(10); }
    else if (e.key === "PageUp") { e.preventDefault(); move(-10); }
    else if (e.key === "Tab" && this.sel < this.items.length) {
      // Complete to the top suggestion (a path a folder at a time).
      e.preventDefault();
      const it = this.items[this.sel];
      const q = this.query;
      if (!/^[>#:]/.test(q) && it.label !== "") {
        const common = commonPrefix(this.items.map((x) => x.label));
        this.query = common.length > q.length ? common : it.label;
        this.render();
        this.changed();
      }
    }
  }

  // The input made `text`, selected (typing replaces it), without asking
  // for rows again: a suggestion chosen with the arrows.
  /** method fill(text: String) => Undefined */
  fill(text) {
    this.query = text;
    this.focusInput(true);
  }

  close() {
    this.specs = [];
    this.render();
    this.editor.focus();
  }

  accept() {
    const was = this.specs;
    const item = this.items.at(this.sel);
    for (const s of was) if (s.enter(item)) return;
    const q = this.query;
    this.close();
    for (const s of was) s.onAccept(item, q);
  }

  cancel() {
    const was = this.specs;
    this.close();
    for (const s of was) s.onCancel();
  }
}
