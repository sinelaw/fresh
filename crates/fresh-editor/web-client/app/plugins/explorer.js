// The file explorer: the workspace's tree in the sidebar, gitignore-aware
// (as the server lists it), with file operations through the server.
//
// Keys in the tree: Enter open/expand, Left/Right collapse/expand,
// a or C-n new file, A new folder, F2 or r rename, Delete remove, C-c copy,
// C-x cut, C-v paste, C-a select all, Escape clear the selection. Ctrl+click
// and Shift+click (Shift+Up/Down) select several; deleting, copying,
// cutting, dragging and the right-click menu act on all of them.

import * as fresh from "../js/api.js";
import * as ui from "../js/ui.js";
import { listOf } from "../js/maybe.js";

// A row of the tree.
/** type Row = {
 *   name: String,
 *   path: String,
 *   dir: Boolean,
 *   ignored: Boolean,
 *   symlink: Boolean,
 *   hidden: Boolean,
 *   depth: Number,
 * } */

// The selection: the cursor row, the rows marked (Ctrl+click, Shift+click,
// Shift+arrows, Ctrl+A) and the row a range is extended from. With none
// marked, the cursor row is the selection.
// A file or folder by its name and path.
/** type Named = {name: String, path: String} */
/** function namedOf(r: Row) => Named */
function namedOf(r) { return { name: r.name, path: r.path }; }
/** type Sel = {cursor: String | Null, marks: String[], anchor: String | Null} */
/** const NO_SEL: Sel */
const NO_SEL = { cursor: null, marks: [], anchor: null };
// `p` alone.
/** function selectOnly(p: String) => Sel */
function selectOnly(p) { return { cursor: p, marks: [p], anchor: p }; }
// `p` added to the marked rows, or taken out (the cursor row counts as
// marked when none is).
/** function selectToggled(s: Sel, p: String) => Sel */
function selectToggled(s, p) {
  const c = s.cursor;
  const marked = s.marks.length || c === null ? s.marks : [c];
  return { cursor: p, marks: marked.includes(p) ? marked.filter((x) => x !== p) : [...marked, p], anchor: p };
}
// The rows from the anchor to `p` (or `p` alone, without an anchor).
/** function selectRange(s: Sel, rows: Row[], p: String) => Sel */
function selectRange(s, rows, p) {
  const a = s.anchor;
  const i = a === null ? -1 : rows.findIndex((r) => r.path === a), j = rows.findIndex((r) => r.path === p);
  if (i < 0 || j < 0) return selectOnly(p);
  return { cursor: p, marks: rows.slice(Math.min(i, j), Math.max(i, j) + 1).map((r) => r.path), anchor: a };
}
// `paths` marked, the cursor on the first.
/** function selectPaths(paths: String[]) => Sel */
function selectPaths(paths) {
  return paths.length ? { cursor: paths[0], marks: paths, anchor: paths[0] } : NO_SEL;
}
// The cursor on `p`, the marks kept.
/** function cursorOn(s: Sel, p: String) => Sel */
function cursorOn(s, p) { return { cursor: p, marks: s.marks, anchor: s.anchor }; }

// The folder an action on row `r` (or on no row: the root) acts in.
/** function dirOf(root: String, r: Row | Undefined) => String */
function dirOf(root, r) {
  if (r === undefined) return root;
  return r.dir ? r.path : fresh.parentOf(r.path);
}
// What an action on row `r` acts on: the marked rows when `r` is one of
// them (in tree order, leaving out what a marked folder holds), else `r`.
/** function targetsOf(s: Sel, rows: Row[], r: Row | Undefined) => Row[] */
function targetsOf(s, rows, r) {
  if (r === undefined) return [];
  if (!(s.marks.length > 1 && s.marks.includes(r.path))) return [r];
  const out = [];
  for (const x of rows) if (s.marks.includes(x.path) && !out.some((o) => o.dir && x.path.startsWith(o.path + "/"))) out.push(x);
  return out;
}

// What is copied or cut, to paste.
/** type Clip = {kind: "none"} | {kind: "copy", paths: String[]} | {kind: "cut", paths: String[]} */
/** const NO_CLIP: Clip */
const NO_CLIP = { kind: "none" };
/** function copiedClip(paths: String[]) => Clip */
function copiedClip(paths) { return { kind: "copy", paths }; }
/** function cutClip(paths: String[]) => Clip */
function cutClip(paths) { return { kind: "cut", paths }; }

// A folder's entry, as the server lists it (`fs.list`).
/** type Entry = {
 *   name: String,
 *   path: String,
 *   dir: Boolean,
 *   ignored: Boolean,
 *   symlink: Boolean,
 *   hidden: Boolean,
 * } */
// A workspace's tree as the explorer holds it (one per window: the window
// shown's is drawn): its window and root, the folders open and their
// entries as the server lists them (dir -> entries), the rows, the
// selection, what is copied or cut, each row's slots as the server
// resolved them last (by the editor's slot resolver, with the editor
// plugins' decorations and overrides: path -> its leading slot, badge,
// badge tooltip and name colour), the folders watched (dir -> the watch's
// stop, once it is set up), whether a folder of it changed while it was
// not shown, and whether its explorer is open (each of the editor's
// windows has its own file explorer shown or not; open at first).
/** type ExplorerTree = {
 *   window: WindowId,
 *   root: String,
 *   open: Set<String>,
 *   children: Map<String, Entry[]>,
 *   rows: Row[],
 *   sel: Sel,
 *   clip: Clip,
 *   slots: Map<String, ExplorerRowSlot>,
 *   watching: Map<String, Promise<() => Undefined>>,
 *   stale: Boolean,
 *   panelOpen: Boolean,
 * } */
/** function treeOf(window: WindowId, root: String) => ExplorerTree */
function treeOf(window, root) {
  return { window, root, open: new Set(), children: new Map(), rows: [], sel: NO_SEL, clip: NO_CLIP, slots: new Map(), watching: new Map(), stale: false, panelOpen: true };
}

export function activate(app) {
  // The tree shown: the window shown's (`window.shown` brings another's).
  let t = treeOf(fresh.windowId(app), fresh.root(app));
  // Every window's tree, made the first time it is shown.
  const trees = [t];
  // What the tree shows besides the rest: dotfiles, and files the ignore
  // rules leave out (dimmed when shown); the editor's settings
  // (`file_explorer.show_hidden`, `show_gitignored`).
  const flags = () => fresh.settings(app).flags;
  // The rows' slots asked again (the rows, the plugins' entries, the
  // theme or the unsaved files changed), and the tree drawn with them when
  // they differ. One question at a time; one more asked after it when
  // something changed meanwhile.
  let asking = false, askAgain = false;
  // The active buffer's file, named in the theme's colour for it.
  let activePath = "";
  const resolveSlots = async () => {
    if (asking) { askAgain = true; return; }
    asking = true;
    const tree = t;
    try {
      const shown = tree.rows;
      const unsaved = fresh.buffers(app).filter((b) => b.modified()).flatMap((b) => b.path());
      const theme = fresh.themeKey(app);
      const answer = await fresh.explorerRows(app, tree.window, theme, shown.map((r) => ({ path: r.path, dir: r.dir, expanded: tree.open.has(r.path), symlink: r.symlink, hidden: r.hidden })), unsaved);
      /** const next: Map<String, ExplorerRowSlot> */
      const next = new Map();
      shown.forEach((r, i) => { next.set(r.path, answer[i]); });
      const same = next.size === tree.slots.size && [...next].every(([p, x]) => JSON.stringify(tree.slots.get(p)) === JSON.stringify(x));
      tree.slots = next;
      if (!same && tree === t) draw();
    } catch (e) {
      fresh.message(app, `Explorer: ${fresh.errorText(e)}`);
    } finally {
      asking = false;
      if (askAgain) { askAgain = false; resolveSlots(); }
    }
  };
  const visible = (e) => (flags().explorer_hidden === true || !e.name.startsWith(".")) && (flags().explorer_ignored === true || !e.ignored);
  // The explorer's panel, made again when it is reopened after a close.
  const makePanel = () => {
    const p = fresh.panel(app, { id: "explorer", title: "Explorer", place: "sidebar", onClose: null });
    p.actions([
      { icon: "+", title: "New File…", run: () => ops.newFile(dirOf(t.root, current())) },
      { icon: "⊞", title: "New Folder…", run: () => ops.newFolder(dirOf(t.root, current())) },
      { icon: "⟳", title: "Refresh", run: () => refresh(t) },
      { icon: "⊟", title: "Collapse All", run: () => fresh.run(app, "explorer.collapseAll") },
    ]);
    return p;
  };
  let panel = makePanel();

  // (Each of these is of the tree it is given, which the work began in,
  // in its window's workspace: it is drawn only while it is the one shown;
  // another is drawn from what it holds when it is shown.)
  /** const load: (ExplorerTree, String) => Promise<Undefined> */
  const load = async (tree, dir) => {
    // A folder that can't be listed shows nothing in it, and says why.
    try { tree.children.set(dir, await fresh.list(app, tree.window, dir)); }
    catch (e) { tree.children.set(dir, []); fresh.message(app, `Explorer: ${dir} can't be listed: ${fresh.errorText(e)}`); }
  };
  // Every shown folder is watched, so files made or removed outside the
  // editor (a terminal, git, another client) appear. A change to a tree
  // not shown marks it stale: it is listed again when it is shown.
  /** const expand: (ExplorerTree, String) => Promise<Undefined> */
  const expand = async (tree, dir) => {
    tree.open.add(dir);
    await load(tree, dir);
    // (Its window closed meanwhile: nothing is left to watch for.)
    if (!fresh.windowOpen(app, tree.window)) return;
    if (!tree.watching.has(dir)) {
      tree.watching.set(dir, fresh.watch(app, tree.window, dir, async () => {
        if (tree !== t) { tree.stale = true; return; }
        await load(tree, dir);
        if (tree === t) render();
      }));
    }
  };
  /** const collapse: (ExplorerTree, String) => Undefined */
  const collapse = (tree, dir) => {
    tree.open.delete(dir);
    const stop = tree.watching.get(dir);
    tree.watching.delete(dir);
    if (stop) stop.then((f) => { f(); });
  };
  // The rows: the open folders' entries, as a tree.
  /** const tree: () => Row[] */
  const tree = () => {
    const out = [];
    const walk = (dir, depth) => {
      const list = t.children.get(dir);
      if (!list) return;
      for (const e of list) {
        if (!visible(e)) continue;
        out.push({ name: e.name, path: e.path, dir: e.dir, ignored: e.ignored, symlink: e.symlink, hidden: e.hidden, depth });
        if (e.dir && t.open.has(e.path)) walk(e.path, depth + 1);
      }
    };
    walk(t.root, 0);
    return out;
  };
  const marked = (p) => t.sel.marks.length > 1 && t.sel.marks.includes(p);
  // Select row `r` as a press or a key asks: alone, toggled (`ctrl`), or
  // the range from the anchor (`shift`). The list is drawn again only when
  // the marked rows change (a redraw replaces the row under the pointer,
  // and its click never arrives): returns whether it was.
  const pick = (r, shift, ctrl) => {
    const before = t.sel.marks.length > 1 ? t.sel.marks.join("\n") : "";
    t.sel = shift ? selectRange(t.sel, t.rows, r.path) : ctrl ? selectToggled(t.sel, r.path) : selectOnly(r.path);
    const after = t.sel.marks.length > 1 ? t.sel.marks.join("\n") : "";
    if (after !== before) render();
  };
  // Whether a press or a key `e` (if any) holds Shift, or Ctrl (Cmd).
  const shiftOf = (e) => e !== undefined && e.shiftKey;
  const ctrlOf = (e) => e !== undefined && (e.ctrlKey || e.metaKey);
  const targets = (r) => targetsOf(t.sel, t.rows, r);
  const named = (list) => (list.length === 1 ? list[0].name : `${list.length} items`);
  const cutPending = (r) => { const c = t.clip; return c.kind === "cut" && c.paths.includes(r.path); };
  // A row as drawn: its indent and folder arrow, its leading slot (a
  // file-type icon, or a plugin's), its name (in the colour a decoration
  // gives it) and its badge.
  const rowNode = (r) => {
    const x = t.slots.get(r.path);
    const dim = r.ignored || cutPending(r);
    const out = [ui.twisty(r.depth, r.dir ? (t.open.has(r.path) ? "open" : "closed") : "leaf")];
    if (x !== undefined) {
      // The slot is a box of its own, so the names after it line up.
      for (const l of listOf(x.leading)) out.push(ui.text({ ...ui.TEXT, class: "ui-slot", mono: true, dim, color: listOf(l.fg) }, l.text));
    }
    // The active buffer's file is named in the theme's colour for it,
    // over a decoration's.
    const current = r.path === activePath;
    const name = x === undefined || dim || current ? [] : listOf(x.name);
    // A name in the chrome's face, as the other side panels' rows; the
    // slots (glyphs, a status letter) stay monospace so they line up.
    out.push(ui.text({ ...ui.TEXT, class: current ? "ui-current" : "", dim, color: name }, r.name));
    if (x !== undefined) {
      for (const t of listOf(x.trailing)) {
        const tip = listOf(x.tooltip).map((tt) => [tt.title, ...tt.lines].join("\n")).at(0) ?? "";
        out.push(ui.spacer());
        out.push(ui.text({ ...ui.TEXT, mono: true, color: listOf(t.fg), title: tip }, t.text));
      }
    }
    return ui.row(ui.BOX, out);
  };
  const render = () => {
    t.rows = tree();
    draw();
    resolveSlots();
  };
  const draw = () => {
    const idx = Math.max(0, t.rows.findIndex((r) => r.path === t.sel.cursor));
    panel.render(ui.list({
      // Files the ignore rules leave out, and what is cut and not yet
      // pasted, are shown dimmed.
      ...ui.listProps("tree", t.rows, rowNode),
      selected: [idx],
      // Folders of the top row stay pinned (the UI kit's tree rows).
      depth: [(r) => r.depth],
      marked: (r) => marked(r.path),
      // Moving onto a file with the keys, or a click on it, shows it in the
      // preview tab; Enter or a double-click opens it for good. With Shift
      // or Ctrl held, the press or key selects instead.
      // A plain press on a row of the selection keeps the selection (it
      // may be dragged); its click selects the row alone.
      onSelect: (r, _i, how, e) => {
        const shift = shiftOf(e), ctrl = ctrlOf(e);
        if (how === "mouse" && !shift && !ctrl && marked(r.path)) { t.sel = cursorOn(t.sel, r.path); return; }
        pick(r, shift, ctrl);
        if (how === "key" && !r.dir && !shift && !ctrl) showFile(r, true);
      },
      onActivate: (r, _i, how, e) => {
        if (shiftOf(e) || ctrlOf(e)) return;
        if (how === "click" && t.sel.marks.length > 1) pick(r, false, false);
        activate(r, how);
      },
      activateOnClick: true,
      onContext: (r, _i, at) => menu(r, at),
      onKey: (e, r) => { key(e, r.at(0)); },
      // Drag a file or folder (or the selection it is in) onto a folder (or
      // a file in it, or the space below: the root) to move it there.
      drop: [{
        canDrop: (r, onto) => {
          const to = dirOf(t.root, onto.at(0));
          return targets(r).every((x) => to !== parentOf(x.path) && to !== x.path && !to.startsWith(x.path + "/"));
        },
        onDrop: (r, onto) => { ops.move(targets(r), dirOf(t.root, onto.at(0))); },
      }],
    }));
  };
  /** const refresh: (ExplorerTree) => Promise<Undefined> */
  const refresh = async (tree) => {
    await load(tree, tree.root);
    for (const d of tree.open) if (d !== tree.root) await load(tree, d);
    if (tree === t) render();
  };
  // A folder opens or closes (on its first click); a file opens in the
  // preview tab on a click, and in a tab of its own, with the keyboard,
  // on a double-click or Enter.
  const activate = async (r, how) => {
    const tree = t;
    tree.sel = cursorOn(tree.sel, r.path);
    if (r.dir) {
      if (how === "double") return;
      if (tree.open.has(r.path)) collapse(tree, r.path);
      else await expand(tree, r.path);
      if (tree === t) render();
    } else showFile(r, how === "click");
  };
  const showFile = (r, preview) => fresh.open(app, t.window, r.path, { line: null, column: 1, place: "tab", preview, focus: !preview, followed: false });
  const parentOf = fresh.parentOf;
  /** const rel: (ExplorerTree, String) => String */
  const rel = (tree, p) => (p === tree.root ? "the workspace's root" : fresh.shownFrom(tree.root, p));
  // A file or folder the explorer changed on disk: the editor's
  // `after_file_explorer_change` (once per operation, with one path).
  const changed = (path) => { fresh.emitPath(app, "explorer.changed", path); };
  /** const forget: (ExplorerTree, String) => Undefined */
  const forget = (tree, path) => { for (const d of [...tree.open]) if (d === path || d.startsWith(path + "/")) collapse(tree, d); };
  // Run `f` on each of `list`, one after the other; says what failed.
  /** const each: (Named[], (Named) => Promise<Undefined>) => Promise<Number> */
  const each = async (list, f) => {
    const failed = [];
    for (const x of list) {
      try { await f(x); } catch (e) { failed.push(`${x.name}: ${fresh.errorText(e)}`); }
    }
    if (failed.length) fresh.message(app, `Not done: ${failed.join("; ")}`);
    return list.length - failed.length;
  };
  // (Each of the tree shown as it starts: done in its window's workspace,
  // whichever is shown once it is asked; the file made is opened only
  // while that window is shown.)
  const ops = {
    newFile: async (dir) => {
      const tree = t;
      const name = await fresh.input(app, { title: "New file", value: "", hint: "", select: true });
      if (!name) return;
      const p = `${dir}/${name}`;
      await fresh.create(app, tree.window, p, false);
      changed(p);
      await expand(tree, dir);
      tree.sel = selectOnly(p);
      await refresh(tree);
      if (tree === t) fresh.open(app, tree.window, p, { line: null, column: 1, place: "tab", preview: null, focus: true, followed: false });
    },
    newFolder: async (dir) => {
      const tree = t;
      const name = await fresh.input(app, { title: "New folder", value: "", hint: "", select: true });
      if (!name) return;
      await fresh.create(app, tree.window, `${dir}/${name}`, true);
      changed(`${dir}/${name}`);
      await expand(tree, dir);
      await refresh(tree);
    },
    rename: async (r) => {
      const tree = t;
      const name = await fresh.input(app, { title: "Rename to", value: r.name, hint: "", select: true });
      if (!name || name === r.name) return;
      const to = r.path.replace(/[^/]*$/, name);
      await fresh.rename(app, tree.window, r.path, to);
      changed(to);
      tree.sel = selectOnly(to);
      await refresh(tree);
    },
    remove: async (list) => {
      if (!list.length) return;
      const tree = t;
      const folders = list.some((x) => x.dir);
      if (!(await fresh.confirm(app, `Delete ${named(list)}${folders ? " and everything in them" : ""}?`, "Delete"))) return;
      const n = await each(list.map(namedOf), async (x) => { await fresh.remove(app, tree.window, x.path); forget(tree, x.path); });
      if (n) changed(list[0].path);
      tree.sel = NO_SEL;
      await refresh(tree);
      if (n) fresh.message(app, `Deleted ${n === list.length ? named(list) : `${n} of ${list.length} items`}`);
    },
    copy: (list) => { if (list.length) { t.clip = copiedClip(list.map((x) => x.path)); render(); fresh.message(app, `Copied ${named(list)}`); } },
    cut: (list) => { if (list.length) { t.clip = cutClip(list.map((x) => x.path)); render(); fresh.message(app, `Cut ${named(list)}`); } },
    // Paste into folder `dest`: copies get a free name there; a cut moves
    // (back into its own folder: the cut is given up).
    paste: async (dest) => {
      const tree = t;
      const c = tree.clip;
      if (c.kind === "none") return;
      const list = c.paths.map((p) => ({ path: p, name: fresh.baseName(p) }));
      if (c.kind === "cut") {
        await each(list.filter((x) => parentOf(x.path) !== dest), async (x) => { await fresh.rename(app, tree.window, x.path, `${dest}/${x.name}`); forget(tree, x.path); });
        tree.clip = NO_CLIP;
      } else await each(list, async (x) => { await fresh.copy(app, tree.window, x.path, dest); });
      changed(dest);
      await expand(tree, dest);
      await refresh(tree);
    },
    copyPath: (list) => { if (list.length) navigator.clipboard.writeText(list.map((x) => x.path).join("\n")); },
    // Move into folder `to`, once confirmed (open files follow, as a rename).
    move: async (list, to) => {
      const tree = t;
      if (!(await fresh.confirm(app, `Move ${named(list)} into ${rel(tree, to)}?`, "Move"))) return;
      const n = await each(list.map(namedOf), async (x) => { await fresh.rename(app, tree.window, x.path, `${to}/${x.name}`); forget(tree, x.path); });
      if (n) changed(to);
      await expand(tree, to);
      tree.sel = selectPaths(list.map((x) => `${to}/${x.name}`));
      await refresh(tree);
      if (n) fresh.message(app, `Moved ${n === list.length ? named(list) : `${n} of ${list.length} items`} into ${rel(tree, to)}`);
    },
  };
  // A row's menu acts on the selection when the row is in it.
  const menu = (r, at) => {
    const list = targets(r);
    const many = list.length > 1 ? ` (${list.length})` : "";
    fresh.menu(app, [
      fresh.menuAction("New File…", null, () => ops.newFile(dirOf(t.root, r))),
      fresh.menuAction("New Folder…", null, () => ops.newFolder(dirOf(t.root, r))),
      fresh.MENU_SEPARATOR,
      fresh.menuActionOf("Rename…", null, null, list.length !== 1, () => ops.rename(list[0])),
      fresh.menuAction(`Delete${many}`, "Delete", () => ops.remove(list)),
      fresh.MENU_SEPARATOR,
      fresh.menuAction(`Copy${many}`, "Ctrl+C", () => ops.copy(list)),
      fresh.menuAction(`Cut${many}`, "Ctrl+X", () => ops.cut(list)),
      fresh.menuActionOf("Paste", "Ctrl+V", null, t.clip.kind === "none", () => ops.paste(dirOf(t.root, r))),
      fresh.menuAction(`Copy Path${many}`, null, () => ops.copyPath(list)),
      fresh.MENU_SEPARATOR,
      fresh.menuAction("Select All", "Ctrl+A", selectAll),
      fresh.menuAction("Refresh", null, () => refresh(t)),
    ], at);
  };
  const selectAll = () => { t.sel = selectPaths(t.rows.map((r) => r.path)); render(); };
  // Escape gives up the selection (the cursor row stays) and a pending cut.
  const clear = () => {
    const c = t.sel.cursor;
    t.sel = c === null ? NO_SEL : selectOnly(c);
    if (t.clip.kind === "cut") t.clip = NO_CLIP;
    render();
  };
  // A key pressed in the tree, with the selected row (none in an empty
  // tree).
  /** const key: (Ev, Row | Undefined) => Undefined */
  const key = (e, r) => {
    const k = (e.ctrlKey ? "C-" : "") + e.key;
    const keys = new Map([
      ["a", () => { ops.newFile(dirOf(t.root, r)); }], ["A", () => { ops.newFolder(dirOf(t.root, r)); }], ["C-n", () => { ops.newFile(dirOf(t.root, r)); }],
      ["F2", () => { if (r !== undefined) ops.rename(r); }], ["r", () => { if (r !== undefined) ops.rename(r); }],
      ["Delete", () => { ops.remove(targets(r)); }], ["C-c", () => { ops.copy(targets(r)); }], ["C-x", () => { ops.cut(targets(r)); }],
      ["C-v", () => { ops.paste(dirOf(t.root, r)); }], ["C-a", selectAll], ["Escape", clear],
      ["ArrowRight", () => { if (r !== undefined && r.dir && !t.open.has(r.path)) activate(r, "key"); }],
      ["ArrowLeft", () => { if (r !== undefined && r.dir && t.open.has(r.path)) activate(r, "key"); }],
    ]);
    const f = keys.get(k);
    if (f) { e.preventDefault(); f(); }
  };

  // Follow the active file: open its folders and select it.
  /** const reveal: (String) => Promise<Undefined> */
  const reveal = async (path) => {
    const tree = t;
    if (!path.startsWith(tree.root + "/")) return;
    let d = fresh.parentOf(path);
    const chain = [];
    while (d.length > tree.root.length) { chain.unshift(d); d = fresh.parentOf(d); }
    for (const dir of chain) if (!tree.open.has(dir)) await expand(tree, dir);
    tree.sel = cursorOn(tree.sel, path);
    if (tree === t) render();
  };

  fresh.onBuffer(app, "buffer.activated", (buffer) => {
    activePath = buffer.path().at(0) ?? "";
    render();
    for (const p of buffer.path()) reveal(p);
  });
  fresh.onBuffer(app, "buffer.saved", (_b) => { refresh(t); });
  // The rows' slots asked again when the editor plugins' entries, the
  // theme or the unsaved files change.
  const later = fresh.debouncer();
  fresh.on(app, "explorer.slots", () => { resolveSlots(); });
  fresh.on(app, "theme.changed", () => { resolveSlots(); });
  fresh.onBufferChanged(app, (_b, _change) => { later("unsaved", 300, () => { resolveSlots(); }); });
  fresh.register(app, "explorer.focus", { title: "Explorer: Focus", hidden: false, run: () => panel.focus("tree") });
  // Hide the explorer when it shows; else show it (in the sidebar, which
  // is shown too).
  fresh.register(app, "explorer.toggle", { title: "View: Toggle File Explorer", hidden: false, run: () => {
    if (panel.visible) { panel.close(); return; }
    panel = makePanel();
    fresh.run(app, "view.showSidebar");
    render();
  } });
  fresh.setMenuCheck(app, "explorer.toggle", () => panel.visible);
  fresh.register(app, "explorer.newFile", { title: "Explorer: New File…", hidden: false, run: () => ops.newFile(t.root) });
  fresh.register(app, "explorer.refresh", { title: "Explorer: Refresh", hidden: false, run: () => refresh(t) });
  // The same on the explorer's selected row (the menu bar's Explorer menu).
  const current = () => t.rows.find((r) => r.path === t.sel.cursor);
  fresh.register(app, "explorer.newFolder", { title: "Explorer: New Folder…", hidden: false, run: () => ops.newFolder(dirOf(t.root, current())) });
  fresh.register(app, "explorer.rename", { title: "Explorer: Rename…", hidden: false, run: () => { const r = current(); if (r !== undefined) ops.rename(r); } });
  fresh.register(app, "explorer.delete", { title: "Explorer: Delete", hidden: false, run: () => ops.remove(targets(current())) });
  fresh.register(app, "explorer.selectAll", { title: "Explorer: Select All", hidden: false, run: () => { selectAll(); panel.focus("tree"); } });
  fresh.register(app, "explorer.reveal", { title: "Explorer: Reveal Active File", hidden: false, run: async () => {
    fresh.run(app, "view.showSidebar");
    const b = fresh.activeBuffer(app);
    if (b) for (const p of b.path()) await reveal(p);
    panel.focus("tree");
  } });
  /** const toggle: (String) => Undefined */
  const toggle = (name) => {
    /** const f: Dict<Boolean> */
    const f = flags();
    f[name] = f[name] !== true;
    fresh.saveSettings(app);
    render();
  };
  fresh.register(app, "explorer.toggleHidden", { title: "Explorer: Toggle Hidden Files", hidden: false, run: () => toggle("explorer_hidden") });
  fresh.register(app, "explorer.toggleIgnored", { title: "Explorer: Toggle Gitignored Files", hidden: false, run: () => toggle("explorer_ignored") });
  fresh.addMenuItem(app, "Explorer", fresh.MENU_BAR_SEPARATOR);
  fresh.addMenuToggle(app, "Explorer", "explorer.toggleHidden", "Show Hidden Files", () => flags().explorer_hidden === true);
  fresh.addMenuToggle(app, "Explorer", "explorer.toggleIgnored", "Show Gitignored Files", () => flags().explorer_ignored === true);
  fresh.register(app, "explorer.collapseAll", { title: "Explorer: Collapse All", hidden: false, run: () => { for (const d of [...t.open]) if (d !== t.root) collapse(t, d); render(); } });
  // `explorer.focus` and `explorer.toggle` have the editor's keys
  // (`focus_file_explorer`, `toggle_file_explorer`: keymap.js).
  /** const first: ExplorerTree */
  const first = t;
  expand(first, first.root).then(() => { if (first === t) render(); });
  // The explorer opened or closed as a tree has it.
  /** const showPanel: (Boolean) => Undefined */
  const showPanel = (open) => {
    if (open && !panel.open) panel = makePanel();
    if (!open && panel.open) panel.close();
  };
  // Another window shown: its tree is, as it was left (listed again if
  // something changed in it meanwhile), its explorer open or closed as it
  // was left there; listed the first time. The tree left keeps whether
  // its explorer was open.
  fresh.on(app, "window.shown", () => {
    const id = fresh.windowId(app);
    t.panelOpen = panel.open;
    // The trees of windows closed go with them.
    trees.splice(0, trees.length, ...trees.filter((x) => fresh.windowOpen(app, x.window)));
    const kept = trees.find((x) => x.window === id);
    if (kept !== undefined) {
      t = kept;
      showPanel(kept.panelOpen);
      if (!kept.stale) { render(); return; }
      kept.stale = false;
      refresh(kept);
      return;
    }
    const made = treeOf(id, fresh.root(app));
    t = made;
    trees.push(made);
    showPanel(made.panelOpen);
    render();
    expand(made, made.root).then(() => { if (made === t) render(); });
  });
}
