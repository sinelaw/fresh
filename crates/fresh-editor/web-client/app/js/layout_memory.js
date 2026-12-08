// Fresh web: what is open in the workspace, remembered for the next visit
// (session.js) and put back: the splits and their ratios, each split's
// document tabs, the active split and tab, and whether the sidebar shows;
// and the files opened lately. A file's cursors, scroll and folds are the
// server's to keep, as the editor keeps them (view_state.js): its tab
// comes back with them.
//
// What it asks of the editor is `LayoutMemoryEditor` (main.js builds it).

import { Pane, View } from "./view.js";
import { Session } from "./session.js";
import { filePath, terminalOf, untitledNumber } from "./buffer.js";
import { clamp } from "./sash.js";
import { leaf, fork, paneAt, forkAt, panesOf, leavesOf } from "./splits.js";
import { listOf, some, none } from "./maybe.js";

// The remembered layout's parts (types/fresh.d.js).
/** function savedTab(ref: TabRef, preview: Boolean) => SavedTab */
function savedTab(ref, preview) { return { ref, preview }; }
/** function tabFile(path: String) => TabRef */
function tabFile(path) { return { kind: "file", path }; }
/** function tabUntitled(n: Number) => TabRef */
function tabUntitled(n) { return { kind: "untitled", n }; }
/** function tabTerminal(term: Number) => TabRef */
function tabTerminal(term) { return { kind: "terminal", term }; }
// A tab's name in the remembered layout (which of a split's tabs shows).
/** function refKey(ref: TabRef) => String */
function refKey(ref) { return ref.kind === "file" ? ref.path : ref.kind === "untitled" ? `untitled:${ref.n}` : `terminal:${ref.term}`; }
/** function savedPane(tabs: SavedTab[], active: String | Null) => SavedNode */
function savedPane(tabs, active) { return { kind: "pane", tabs, active }; }
/** function savedSplit(dir: String, ratio: Number, a: SavedNode, b: SavedNode) => SavedNode */
function savedSplit(dir, ratio, a, b) { return { kind: "split", dir, ratio, a, b }; }

// A tab's key, to find it again (a list of at most one).
/** function tabKeys(b: Buffer) => String[] */
function tabKeys(b) { return tabRef(b).map(refKey); }
// A list's first string (none: it is empty).
/** function firstOf(xs: String[]) => String | Null */
function firstOf(xs) { return xs.length > 0 ? some(xs[0]) : none(); }

// What a tab shows, to restore it: a file, an untitled document or a
// terminal (none: a plugin's buffer).
/** function tabRef(b: Buffer) => TabRef[] */
function tabRef(b) {
  for (const p of filePath(b.origin)) return [tabFile(p)];
  for (const n of untitledNumber(b.origin)) return [tabUntitled(n)];
  for (const id of terminalOf(b.source)) return [tabTerminal(id)];
  return [];
}

// What the memory asks of the editor: the editor area's layout and its
// active split (and both put in place), the split whose tab bar a split
// shows in, a new split, laying the area out again, whether its window's
// sidebar shows (and showing it or not: its own, drawn while its window is
// the one shown), a remembered tab's buffer (a file's, an
// untitled document's, a terminal's: a list of at most one), closing a
// split, giving one the keyboard, and drawing.
/** type LayoutMemoryEditor = {
 *   layout: () => Layout<Pane>,
 *   activePane: () => Pane,
 *   setLayout: (Layout<Pane>, Pane) => Undefined,
 *   tabHost: (Pane) => Pane,
 *   newPane: () => Pane,
 *   relayout: () => Undefined,
 *   sidebarShown: () => Boolean,
 *   showSidebar: (Boolean) => Undefined,
 *   loadFile: (String) => Promise<Buffer>,
 *   loadUntitled: (Number) => Promise<Buffer>,
 *   terminalBuffer: (Number) => Buffer[],
 *   closePane: (Pane) => Promise<Undefined>,
 *   activate: (Pane) => Undefined,
 *   renderAll: () => Undefined,
 * } */

export class LayoutMemory {
  /** constructor(editor: LayoutMemoryEditor, session: Session) */
  constructor(editor, session) {
    /** this.editor: LayoutMemoryEditor */
    this.editor = editor;
    /** this.session: Session */
    this.session = session;
    // Putting the remembered layout back: nothing is remembered meanwhile
    // (until the editor has started).
    this.restoring = true;
  }

  // What is open, for the next visit (session.js): the splits and their
  // ratios, each split's document tabs (a file by its path, an untitled
  // document by its number), the active split and tab, and whether the
  // sidebar and the terminal show.
  /** method snapshot() => SavedLayout */
  snapshot() {
    const ed = this.editor;
    /** const tabs: (View[]) => SavedTab[] */
    const tabs = (views) => views.flatMap((v) => tabRef(v.buf).map((ref) => savedTab(ref, v.preview)));
    /** const node: (Layout<Pane>) => SavedNode */
    const node = (n) => {
      const pane = paneAt(n), f = forkAt(n);
      if (pane !== null) return savedPane(tabs(pane.views), firstOf(pane.shown.flatMap((v) => tabKeys(v.buf))));
      return f !== null ? savedSplit(f.dir, f.size.ratio, node(f.a), node(f.b)) : savedPane([], null);
    };
    return { tree: node(ed.layout()), active: leavesOf(ed.layout()).indexOf(ed.tabHost(ed.activePane())), sidebar: ed.sidebarShown() };
  }
  /** method remember() => Undefined */
  remember() {
    if (this.restoring) return;
    this.session.setLayout(this.snapshot());
  }
  // Put the remembered layout back: the splits, then each split's
  // documents (one that cannot be opened any more is left out — an
  // untitled one is there only while the server keeps it for its unsaved
  // text — and a split left with none closes).
  /** method restore() => Promise<Undefined> */
  async restore() {
    const ed = this.editor;
    const s = this.session.layout;
    if (s === null) return;
    ed.showSidebar(s.sidebar);
    const specs = [];
    /** const build: (SavedNode) => Layout<Pane> */
    const build = (n) => {
      if (n.kind === "pane") { const pane = ed.newPane(); specs.push({ pane, tabs: n.tabs, active: n.active }); return leaf(pane); }
      return fork(n.dir === "v" ? "v" : "h", clamp(n.ratio || 0.5, 0.05, 0.95), build(n.a), build(n.b));
    };
    const tree = build(s.tree);
    ed.setLayout(tree, specs[Math.max(0, Math.min(specs.length - 1, s.active | 0))].pane);
    ed.relayout();
    // Each tab goes behind as it comes, and a split shows its remembered
    // tab (its last one when that one is gone) only if nothing was shown
    // there meanwhile: what the user opened while the tabs were loading
    // stays in front.
    for (const { pane, tabs, active: shown } of specs) {
      const restored = [];
      for (const t of tabs) {
        for (const b of await this.loadTab(t)) {
          const v = pane.tabOf(b, t.preview && pane.views.every((x) => !x.preview));
          pane.renderTabs();
          restored.push(v);
        }
      }
      const front = listOf(shown).flatMap((key) => restored.filter((v) => tabKeys(v.buf).includes(key))).concat(restored.slice(-1));
      for (const v of front.slice(0, 1)) if (pane.shown.length === 0) pane.show(v.buf, false);
    }
    for (const { pane } of specs) if (!pane.views.length && panesOf(ed.layout()).length > 1) await ed.closePane(pane);
    ed.activate(ed.activePane());
    ed.renderAll();
  }

  // A remembered tab's buffer (a list of at most one: none when it cannot
  // be opened any more).
  /** method loadTab(t: SavedTab) => Promise<Buffer[]> */
  async loadTab(t) {
    const ref = t.ref;
    try {
      if (ref.kind === "file") return [await this.editor.loadFile(ref.path)];
      if (ref.kind === "untitled") return [await this.editor.loadUntitled(ref.n)];
      return this.editor.terminalBuffer(ref.term);
    } catch { return []; }
  }

  // Files opened lately in this workspace, the latest first.
  /** method noteRecent(path: String) => Undefined */
  noteRecent(path) {
    this.session.setRecent([path, ...this.session.recent.filter((p) => p !== path)].slice(0, 30));
  }
  /** method recent() => String[] */
  recent() { return this.session.recent; }
}
