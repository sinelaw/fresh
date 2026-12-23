// The workspace gallery: every workspace the Orchestrator lists, each a
// card with a miniature of what its editor shows, its name and its
// agent's state; a click or Enter on one switches to it (as the
// Orchestrator's dock does), the arrows move between them. The page's own
// view, drawn over the editor while it is open (chrome.js `overlays`).
//
// A miniature is the window's own drawing, not a picture of the page: its
// splits laid out as the editor area lays them out (`sidesFlex`), each
// split the rows its pane last drew (`Pane.picture`: the row painter's
// own HTML, with the theme's colours) or its terminal's screen as the
// emulator holds it (`Terminals.screen`), at the editor's size, scaled
// down to the card by CSS. The rows are HTML strings, so each split's
// miniature is an element of the gallery's own, placed (`b.place`) and
// written only when its HTML changed; everything around it is the tree.
// A workspace this page has not shown has no window yet, so nothing
// drawn to show: its card says so.

/** import type { Pane, PanePicture } from "./view.js" */
import { leaf, paneAt, forkAt, panesOf, shownTree, sidesFlex } from "./splits.js";
import { listOf, found } from "./maybe.js";
import { displayName } from "./workspaces.js";
import { hostText } from "./hosts.js";

// A window's miniature: the editor area's size (px) and its splits, each
// split's miniature keyed by its window and pane, as HTML; the active
// split marked.
/** type MiniLayout =
 *   | {kind: "pane", key: String, html: String, active: Boolean}
 *   | {kind: "split", dir: String, flexA: String, flexB: String, a: MiniLayout, b: MiniLayout} */
/** type Preview = {width: Number, height: Number, layout: MiniLayout} */

// What a miniature is made from: a window's id, layout and active split,
// the split it shows alone (a list of at most one: one maximized, or a
// narrow window's one at a time), and its terminals' screens (each a list of at most one: none, not one
// of its terminals).
/** type PreviewWindow = {
 *   id: WindowId,
 *   layoutTree: Layout<Pane>,
 *   activePane: Pane,
 *   maximized: Pane[],
 *   screen: (Number) => TermScreen[],
 * } */

// What the gallery asks of the page: the workspaces and the one shown, a
// workspace's miniature (a list of at most one: none, the page has no
// window of it), a new element for a split's miniature and writing its
// HTML, switching to a workspace, the keyboard back to the editor, and
// drawing.
/** type GalleryEditor = {
 *   workspaces: () => WorkspaceEntry[],
 *   current: () => WindowId | Null,
 *   preview: (WindowId) => Preview[],
 *   surface: () => El,
 *   fill: (El, String) => Undefined,
 *   pick: (WindowId) => Undefined,
 *   focusEditor: () => Undefined,
 *   mark: () => Undefined,
 *   once: () => Undefined,
 * } */

// A split's miniature element and the HTML written in it.
/** type Shot = {el: El, html: String} */
// A card's box as laid out (from its resizes), for the arrows.
/** type CardBox = {left: Number, top: Number, width: Number} */

// A split's miniature, from what it drew (`picture`): its terminal's
// screen, or its gutter and text rows placed where the pane placed them;
// a split that drew no rows is its ground.
/** function paneHtml(picture: PanePicture, screen: (Number) => TermScreen[]) => String */
export function paneHtml(picture, screen) {
  for (const id of picture.terminal) {
    for (const s of screen(id)) return `<div class="gallery-term" style="background:${s.background};color:${s.foreground}">${s.rows.join("")}</div>`;
    return `<div class="gallery-term"></div>`;
  }
  if (picture.rows.length === 0) return `<div class="surface"></div>`;
  return `<div class="surface" style="--cw:${picture.cw}px">`
    + `<div class="gutter" style="width:${picture.gutterW}px">${picture.gutter.join("")}</div>`
    + `<div class="text" style="left:${picture.left}px">${picture.rows.join("")}</div></div>`;
}

// Window `w`'s splits as miniatures, from layout `n` (a split showing a
// buffer group: the group's panels).
/** function miniLayout(w: PreviewWindow, n: Layout<Pane>) => MiniLayout */
export function miniLayout(w, n) {
  for (const pane of listOf(paneAt(n))) {
    for (const g of pane.groupShown) return miniLayout(w, shownTree(g));
    return { kind: "pane", key: `${w.id}:${pane.id}`, html: paneHtml(pane.picture, w.screen), active: pane === w.activePane };
  }
  for (const f of listOf(forkAt(n))) {
    // A fixed side as big as it was drawn (its panes' box).
    const grow = sidesFlex(f, (side) => {
      const boxes = panesOf(side).map((p) => p.box);
      const from = boxes.reduce((m, r) => Math.min(m, f.dir === "h" ? r.left : r.top), Infinity);
      const to = boxes.reduce((m, r) => Math.max(m, f.dir === "h" ? r.right : r.bottom), -Infinity);
      return `0 0 ${boxes.length > 0 ? to - from : 0}px`;
    });
    return { kind: "split", dir: f.dir, flexA: grow.a, flexB: grow.b, a: miniLayout(w, f.a), b: miniLayout(w, f.b) };
  }
  throw new Error("a layout is a split or a pane");
}

// Window `w`'s miniature: the splits it shows (the one it shows alone, or
// its layout), at the size they were laid out at (a hidden window's, when
// it was last shown: its splits keep what they drew then).
/** function windowPreview(w: PreviewWindow) => Preview */
export function windowPreview(w) {
  const tree = w.maximized.length > 0 ? leaf(w.maximized[0]) : w.layoutTree;
  const boxes = panesOf(tree).map((p) => p.box).filter((r) => r.width > 0 && r.height > 0);
  const left = boxes.reduce((m, r) => Math.min(m, r.left), Infinity);
  const top = boxes.reduce((m, r) => Math.min(m, r.top), Infinity);
  const right = boxes.reduce((m, r) => Math.max(m, r.right), -Infinity);
  const bottom = boxes.reduce((m, r) => Math.max(m, r.bottom), -Infinity);
  return { width: boxes.length > 0 ? right - left : 0, height: boxes.length > 0 ? bottom - top : 0, layout: miniLayout(w, tree) };
}

// What a workspace's agent is doing, as the Orchestrator says it (the
// server's `workspace.status`): its state's word ("" when it has no agent).
/** function agentState(w: WorkspaceEntry) => String */
export function agentState(w) {
  return listOf(w.status).map((s) => s.agent.state).filter((s) => s !== "").at(0) ?? "";
}

// What a card says under the name: the host, the branch, unsaved files.
/** function detailOf(w: WorkspaceEntry) => String */
function detailOf(w) {
  const s = listOf(w.status);
  const branch = s.flatMap((x) => listOf(x.branch));
  const modified = s.map((x) => x.modified).filter((n) => n > 0).map((n) => `${n} unsaved`);
  return [hostText(w.host), ...branch, ...modified].join(" · ");
}

// The card nearest `from` in the row `dir` (-1 above, 1 below) of the
// cards laid out at `boxes` (by index; none: none there).
/** function cardAcross(boxes: Map<Number, CardBox>, from: Number, dir: Number) => Number[] */
export function cardAcross(boxes, from, dir) {
  for (const at of found(boxes.get(from))) {
    const rows = [...boxes.entries()].filter(([_i, b]) => (dir < 0 ? b.top < at.top - 1 : b.top > at.top + 1));
    if (rows.length === 0) return [];
    const tops = rows.map(([_i, b]) => b.top);
    const rowTop = tops.reduce((m, t) => (dir < 0 ? Math.max(m, t) : Math.min(m, t)), tops[0]);
    const centre = at.left + at.width / 2;
    const inRow = rows.filter(([_i, b]) => Math.abs(b.top - rowTop) <= 1);
    inRow.sort((x, y) => Math.abs(x[1].left + x[1].width / 2 - centre) - Math.abs(y[1].left + y[1].width / 2 - centre));
    return inRow.slice(0, 1).map(([i]) => i);
  }
  return [];
}

export class Gallery {
  /** method constructor(editor: GalleryEditor) => Undefined */
  constructor(editor) {
    /** this.editor: GalleryEditor */
    this.editor = editor;
    this.open = false;
    // The card selected (by its place in the list), and whether the
    // keyboard is to be moved to it on the next frame.
    this.sel = 0;
    // The workspace selected: the selection stays on it as the list
    // changes, and when it goes the next one takes the keyboard.
    /** this.selId: WindowId | Null */
    this.selId = null;
    this.focusWanted = false;
    // Opened by the switcher with Alt held (`cycle`): releasing Alt
    // switches to the workspace selected.
    this.held = false;
    // Each split's miniature, by its key; each card's preview's width and
    // box as laid out, by workspace and by place.
    /** this.shots: Map<String, Shot> */
    this.shots = new Map();
    /** this.widths: Map<WindowId, Number> */
    this.widths = new Map();
    /** this.boxes: Map<Number, CardBox> */
    this.boxes = new Map();
  }

  // Open it on the workspace shown.
  show() {
    const list = this.editor.workspaces();
    this.open = true;
    this.held = false;
    this.sel = Math.max(0, list.findIndex((w) => w.id === this.editor.current()));
    this.selId = list.slice(this.sel, this.sel + 1).map((w) => w.id).at(0) ?? null;
    this.focusWanted = true;
    this.editor.mark();
  }

  // Close it (the keyboard back to the editor).
  close() {
    if (!this.open) return;
    this.open = false;
    this.held = false;
    this.shots.clear();
    this.boxes.clear();
    this.editor.mark();
    this.editor.focusEditor();
  }

  // Step through the workspaces as a window switcher does (Alt+Q): the
  // first press opens the gallery on the workspace after the one shown,
  // each one after moves on (`dir` -1: back), round the list. Pressed with
  // Alt `held`, letting Alt go switches to the one selected.
  /** method cycle(dir: Number, held: Boolean) => Undefined */
  cycle(dir, held) {
    const n = this.editor.workspaces().length;
    if (n === 0) return;
    if (!this.open) {
      this.show();
      this.held = held;
    }
    this.select((this.sel + dir + n) % n);
  }

  // Alt was let go: while it was held for the switcher, the workspace
  // selected is shown. True: it was the switcher's.
  /** method released() => Boolean */
  released() {
    if (!this.open || !this.held) return false;
    this.pick(this.sel);
    return true;
  }

  // The page lost the keyboard with Alt held (its release goes elsewhere):
  // the gallery stays open, as one opened by hand.
  holdLost() {
    if (!this.held) return;
    this.held = false;
    this.editor.mark();
  }

  // What a window draws changed (a split drew, a terminal was written):
  // its miniature is drawn again while the gallery is open.
  changed() { if (this.open) this.editor.mark(); }

  // Switch to the workspace at `i`.
  /** method pick(i: Number) => Undefined */
  pick(i) {
    for (const w of this.editor.workspaces().slice(i, i + 1)) {
      this.close();
      this.editor.pick(w.id);
    }
  }

  // Select the card at `i` (kept in the list) and move the keyboard to it.
  /** method select(i: Number) => Undefined */
  select(i) {
    const n = this.editor.workspaces().length;
    if (n === 0) return;
    this.sel = Math.max(0, Math.min(n - 1, i));
    this.selId = this.editor.workspaces()[this.sel].id;
    this.focusWanted = true;
    this.editor.mark();
  }

  // A key on the grid: the arrows, Home and End move; Enter or Space opens;
  // Escape closes.
  /** method key(e: Ev) => Undefined */
  key(e) {
    const n = this.editor.workspaces().length;
    /** const to: Number[] */
    const to = e.key === "ArrowLeft" ? [this.sel - 1]
      : e.key === "ArrowRight" ? [this.sel + 1]
      : e.key === "ArrowUp" ? cardAcross(this.boxes, this.sel, -1)
      : e.key === "ArrowDown" ? cardAcross(this.boxes, this.sel, 1)
      : e.key === "Home" ? [0]
      : e.key === "End" ? [n - 1]
      : [];
    if (e.key === "Enter" || e.key === " ") {
      e.preventDefault();
      this.pick(this.sel);
      return;
    }
    if (e.key === "Escape") {
      e.preventDefault();
      e.stopPropagation();
      this.close();
      return;
    }
    if (!["ArrowLeft", "ArrowRight", "ArrowUp", "ArrowDown", "Home", "End"].includes(e.key)) return;
    e.preventDefault();
    for (const i of to) this.select(i);
  }

  // The gallery, while it is open: over a scrim that closes it, its head
  // and its grid of cards.
  /** method view(b: Builder) => Undefined */
  view(b) {
    if (!this.open) return;
    const list = this.editor.workspaces();
    const current = this.editor.current();
    // The selection follows its workspace; one closed meanwhile leaves it
    // on the card now in its place, which takes the keyboard (the closed
    // one's card held it).
    const at = list.findIndex((w) => w.id === this.selId);
    if (at >= 0) this.sel = at;
    else {
      this.sel = Math.max(0, Math.min(this.sel, list.length - 1));
      this.selId = list.slice(this.sel, this.sel + 1).map((w) => w.id).at(0) ?? null;
      this.focusWanted = list.length > 0;
    }
    // What is kept of cards no longer listed goes.
    for (const i of [...this.boxes.keys()]) if (i >= list.length) this.boxes.delete(i);
    for (const id of [...this.widths.keys()]) if (!list.some((w) => w.id === id)) this.widths.delete(id);
    const kept = new Set();
    // Drawn as the page's dialogs and the Workboard's cards are (a
    // floating box with its head, cards of a board), so a skin that dresses
    // those dresses it.
    b.open("div", "gallery-layer", "float-layer scrim gallery-layer");
    // A press outside the box closes it.
    b.on("mousedown", (e) => {
      if (e.inside) return;
      e.preventDefault();
      this.close();
    });
    b.open("section", "gallery", `float-box gallery${this.held ? " held" : ""}`);
    b.attr("role", "dialog");
    b.attr("aria-label", "Workspace gallery");
    b.on("mousedown", (e) => { e.stopPropagation(); });
    // Its head is a dialog's (its title and its close, as a skin dresses
    // every dialog's); what the keys do is said under the cards.
    b.open("div", "head", "float-head");
    b.leaf("span", "title", "float-title", `Workspaces (${list.length})`);
    b.leaf("button", "close", "float-close", "×");
    b.attr("title", "Close");
    b.attr("aria-label", "Close");
    b.attr("tabindex", "-1");
    b.on("click", (_e) => { this.close(); });
    b.close();
    b.open("div", "grid", "float-body gallery-grid");
    b.attr("role", "listbox");
    b.attr("aria-label", "Workspaces");
    b.on("keydown", (e) => { this.key(e); });
    list.forEach((w, i) => { this.card(b, w, i, w.id === current, kept); });
    b.close();
    b.leaf("div", "hint", "gallery-hint", this.held ? "Release Alt to switch · Esc cancels" : "←↑↓→ move · Enter opens · Esc closes");
    b.close();
    b.close();
    for (const key of [...this.shots.keys()]) if (!kept.has(key)) this.shots.delete(key);
    if (this.focusWanted) {
      this.focusWanted = false;
      this.editor.once();
    }
  }

  // Workspace `w`'s card, at `i`.
  /** method card(
   *   b: Builder,
   *   w: WorkspaceEntry,
   *   i: Number,
   *   current: Boolean,
   *   kept: Set<String>,
   * ) => Undefined */
  card(b, w, i, current, kept) {
    const sel = i === this.sel;
    const state = agentState(w);
    b.open("div", w.id, `wboard-card gallery-card${sel ? " sel" : ""}${current ? " current" : ""}`);
    b.attr("role", "option");
    b.attr("aria-selected", sel ? "true" : "false");
    b.attr("tabindex", sel ? "0" : "-1");
    b.attr("data-workspace", w.id);
    if (sel && this.focusWanted) b.prop("focus", "true");
    b.on("resize", (e) => { this.boxes.set(i, { left: e.targetLeft, top: e.targetTop, width: e.targetWidth }); });
    b.on("click", (_e) => { this.pick(i); });
    b.on("focusin", (_e) => {
      if (this.sel === i) return;
      this.sel = i;
      this.selId = w.id;
      this.editor.mark();
    });
    b.open("div", "shot", "gallery-shot");
    b.on("resize", (e) => {
      if (this.widths.get(w.id) === e.targetWidth) return;
      this.widths.set(w.id, e.targetWidth);
      this.editor.mark();
    });
    const previews = this.editor.preview(w.id);
    for (const p of previews) {
      b.style("aspect-ratio", `${Math.max(1, p.width)} / ${Math.max(1, p.height)}`);
      b.open("div", "screen", "gallery-screen");
      b.style("width", `${p.width}px`);
      b.style("height", `${p.height}px`);
      b.style("--gallery-scale", String((this.widths.get(w.id) ?? 0) / Math.max(1, p.width)));
      this.layoutView(b, p.layout, "root", "1 1 0", kept);
      b.close();
    }
    if (previews.length === 0) b.leaf("div", "unseen", "gallery-unseen", "Not opened in this tab yet");
    b.close();
    // Under it, two lines, each of one size: the name, its agent's state
    // at the end; the details, "shown" at the end. The names start at the
    // card's edge, so they line up from card to card.
    b.open("div", "meta", "gallery-meta");
    b.open("div", "title", "gallery-line gallery-title");
    b.leaf("span", "name", "gallery-name", displayName(w));
    if (state !== "") b.leaf("span", "state", `gallery-state state-${state}`, state);
    b.close();
    b.open("div", "detail", "gallery-line gallery-sub");
    b.leaf("span", "detail", "gallery-detail", detailOf(w));
    if (current) b.leaf("span", "here", "gallery-here", "shown");
    b.close();
    b.close();
    b.close();
  }

  // A miniature's splits (at `key`, its place in the layout), grown as
  // `flex` says in the split it is in.
  /** method layoutView(
   *   b: Builder,
   *   n: MiniLayout,
   *   key: String,
   *   flex: String,
   *   kept: Set<String>,
   * ) => Undefined */
  layoutView(b, n, key, flex, kept) {
    if (n.kind === "split") {
      b.open("div", key, `gallery-split ${n.dir}`);
      b.style("flex", flex);
      this.layoutView(b, n.a, `${key}a`, n.flexA, kept);
      this.layoutView(b, n.b, `${key}b`, n.flexB, kept);
      b.close();
      return;
    }
    kept.add(n.key);
    b.open("div", key, `gallery-pane${n.active ? " active" : ""}`);
    b.style("flex", flex);
    b.place("shot", this.shot(n.key, n.html).el);
    b.close();
  }

  // Split `key`'s miniature element, written with `html` if it changed.
  /** method shot(key: String, html: String) => Shot */
  shot(key, html) {
    for (const s of found(this.shots.get(key))) {
      if (s.html !== html) {
        this.editor.fill(s.el, html);
        s.html = html;
      }
      return s;
    }
    const s = { el: this.editor.surface(), html };
    this.editor.fill(s.el, html);
    this.shots.set(key, s);
    return s;
  }
}
