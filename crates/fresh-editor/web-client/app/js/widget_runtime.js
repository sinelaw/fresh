// The editor's plugins' widget panels, run in the page (decided
// 2026-12-04, docs/internal/workspace-server.md "Plugin panels"): a
// plugin's widget spec (`plugins/lib/widgets.ts`, read by widget_spec.js)
// drawn as real controls on the tree library (../tree), laid out by CSS;
// each panel's state (its focus, its lists' and trees' selection and
// expansion, its fields' text and caret, its dropdowns) kept here; and the
// editor's widget events sent to the plugin's `widget_event` hook as the
// editor sends them. The editor's behaviour is the reference for what each
// kind does with keys, focus and events (fresh-editor-core's
// `widgets/kinds`, src/app/panel_host.rs, src/app/widget_runtime.rs); how
// it looks is the page's. Sizes the plugin gives in character cells (a
// field's width, a section's, a tree's indent) are the terminal's layout:
// the page sizes its controls itself (a field takes its row's room).
//
// A panel is drawn where it is placed: in a pane in place of its buffer's
// text (`mountPluginPanel`, view.js), or floating over the page or in the
// left column (`mountFloatingWidget`, floating.js). Its keys: the plugin
// mode's shortcuts first, then the focused control, then the panel's own
// (Tab round its controls, arrows, Enter in a field), then the mode's
// other keys, then Esc as its place has it; one none of them takes is the
// editor's (a dock gives the keyboard up with it; a dialog keeps it).

import { found } from "./maybe.js";
import { Chrome } from "./chrome.js";
import { elementBackend } from "../tree/dom.js";
import { drawnOf, cssOf } from "./paint.js";
import { color } from "./highlight.js";
import { byteLen, byteToIdx } from "./utf8.js";
import { specOf, nodeOf } from "./widget_spec.js";
import { clampNumber, formatNumber, draftText, isNumberChar, parseDraft } from "./number_field.js";
import { proseView } from "./prose.js";
import { viewOf } from "#plugin-scope";

// What the runtime asks of the page: the window its panels are in; a
// plugin's `widget_event` hook fired; entries laid out as the editor lays them out; a plugin mode's
// keys; a key as the keymap names it, and the character it types ("" for
// none); a key no panel took, the editor's; a text's width in the
// panels' face.
/** type RuntimeHost = {
 *   window: () => WindowId,
 *   hear: (String, WidgetEvent) => Undefined,
 *   entries: (PluginValue[]) => Entry[],
 *   modeKeys: (String) => ModeKey[],
 *   keyName: (Ev) => String,
 *   typed: (Ev) => String,
 *   editorKey: (String) => Undefined,
 *   textWidth: (String) => Number,
 *   picture: (Number) => ProgramImage[],
 *   words: (String) => String,
 * } */

// What holds a panel: the buffer it is mounted into (none: a floating
// panel, a section, a toolbar); where it is now ("pane"; "dock", the left
// column; "modal", a centred panel; "popup", an anchored one; "section",
// the sidebar's, under the explorer; "toolbar", a prompt's), which says
// what Esc and a key it leaves do; the plugin mode its keys are read against ("" for none);
// what the page does when it gives up the keyboard, and when it is
// cancelled (Esc in a dialog, its `[×]`); whether its focus rests on its
// first control when it has none (`autoFocusFirst`, else on none); and
// whether it is a page (a pane's, scrolled whole by the keys no control
// takes).
/** type PanelHolder = {
 *   bufferId: Number | Null,
 *   autoFocusFirst: Boolean,
 *   page: Boolean,
 *   place: () => String,
 *   mode: () => String,
 *   blurred: () => Undefined,
 *   cancelled: () => Undefined,
 * } */

// A text field's text and caret (a byte offset into it).
/** type FieldState = {value: String, cursor: Number} */
// A number's state: its value (unclamped, as the editor keeps it), and
// the edit open on it: its draft (none: not editing), the caret in it (a
// UTF-16 index), and whether all of it is selected (what the next key
// typed replaces).
/** type NumberState = {value: Number, draft: String | Null, caret: Number, all: Boolean} */
// A dual list's state: its included values, in order; whether the
// Included column is the one its keys drive; and each column's cursor.
/** type DualState = {included: String[], active: Boolean, avail: Number, incl: Number} */
// A field's completions shown under it (`setCompletions`): the one
// highlighted, and whether the arrows have entered the list.
/** type Completions = {items: String[], sel: Number, navigated: Boolean} */
// A visible row of a tree: the node's index among its nodes, and the node.
/** type TreeRow = {index: Number, node: WNode} */
// A tree row being dragged: its tree, its key, the row it is over (none:
// "" — over no row), and whether it has strayed from where it was pressed.
/** type Drag = {tree: String, key: String, index: Number, target: String, strayed: Boolean} */

// A place on a board: a column (by its key) and an index among its cards
// with the dragged one taken out, what `move` says.
/** type Place = {column: String, index: Number} */
// Where a card is on a board: its column's index, its index there, its key.
/** type At = {column: Number, index: Number, key: String} */
// A gap closing (numbered, so a timer ends the one it began).
/** type Slide = {at: Place, n: Number} */
// A card dragged on a board, and what still moves after it: the card as
// it was picked up and where from; whether the pointer has taken it off
// its place (it is drawn as the gap it left); the place the pointer is
// over (none: off the board); where the gap is open, the gaps closing;
// where it was dropped, drawn there until the plugin sends the board
// again; whether it has been let go.
/** type Motion = {
 *   board: String,
 *   card: WCard,
 *   source: Place,
 *   lifted: Boolean,
 *   over: Place[],
 *   target: Place[],
 *   closing: Slide[],
 *   dropped: Place[],
 *   released: Boolean,
 * } */
// What a board's column draws at one place: a card (`gap` ""), or the gap
// a dragged card left ("ring"), opens where it would land ("landing") or
// closes behind it ("closing") — the card's lines in it, to be its height.
/** type Laid = {card: WCard, gap: String, place: Place} */
// Something laid into a column at a place: the lowest `order` first among
// those at one place.
/** type Insert = {place: Place, order: Number, item: Laid} */

// How long a board's gap takes to open or close (as style.css has it),
// and how long a dropped card is drawn where it was dropped when the
// plugin does not send the board again, in ms.
const SLIDE = 160;
const SETTLE = 1500;

/** function samePlace(a: Place, b: Place) => Boolean */
function samePlace(a, b) { return a.column === b.column && a.index === b.index; }

// Tree node `n` with its box ticked or not.
/** function boxed(n: WNode, checked: Boolean) => WNode */
function boxed(n, checked) { return { ...n, checked }; }

// A short hash of `text` (0 to 65535), so a property naming it changes
// with it.
/** function hashOf(text: String) => Number */
function hashOf(text) {
  let h = 0;
  for (let i = 0; i < text.length; i++) h = (h * 31 + text.charCodeAt(i)) % 65536;
  return h;
}

// The keys that scroll a page (a pane's panel) when nothing in it takes
// them: the browser's own, as on any page.
/** const PAGE_SCROLL_KEYS: String[] */
const PAGE_SCROLL_KEYS = ["Up", "Down", "PageUp", "PageDown", "C-Home", "C-End"];

// A place on the page, in the window's px.
/** type Point = {x: Number, y: Number} */
// Under the element an event is on: at its bottom-left corner.
// What a popup hangs from: the panel acted in ("plugin\0id"), and where.
/** type Opener = {panel: String, at: Point} */
/** function below(e: Ev) => Point */
function below(e) { return { x: e.targetLeft, y: e.targetTop + e.targetHeight }; }

/** function clamp(n: Number, lo: Number, hi: Number) => Number */
function clamp(n, lo, hi) { return Math.max(lo, Math.min(hi, n)); }
// The entries of `m` keyed by none of `keys` dropped.
/** function prune<T>(m: Map<String, T>, keys: Set<String>) => Undefined */
function prune(m, keys) { for (const k of [...m.keys()]) if (!keys.has(k)) m.delete(k); }
/** function noDrag() => Drag[] */
function noDrag() { return []; }

// An entry's text in spans: its style over all of it, its inline parts'
// over theirs (byte ranges of its text). A row with an end group (the
// plugin's `trailing`, which the editor's layout marks `align: "between"`
// at `splitByte`) is two boxes: its text, which takes the room left and
// is cut (or, `fadeTail`, fades) at its end, and the end group, which
// keeps its size at the row's end.
/** function entryView(b: Builder, key: String, cls: String, e: Entry) => Undefined */
function entryView(b, key, cls, e) {
  const len = byteLen(e.text);
  const split = splitOf(e, len);
  const fade = e.props.fadeTail === true ? " fade" : "";
  b.open("span", key, cls + (split === null ? "" : " split") + fade);
  const base = e.style;
  if (base !== null) b.attr("style", cssOf(drawnOf(base)));
  if (split === null) pieces(b, e, 0, len);
  else {
    b.open("span", "start", "wstart");
    pieces(b, e, 0, split);
    b.close();
    b.open("span", "end", "wend");
    pieces(b, e, split, len);
    b.close();
  }
  b.close();
}

// Where entry `e` (its text `len` bytes) is split into its text and its
// end group; none: a row of one part.
/** function splitOf(e: Entry, len: Number) => Number | Null */
function splitOf(e, len) {
  const at = e.props.splitByte;
  return e.props.align === "between" && typeof at === "number" && at >= 0 && at < len ? at : null;
}

// Bytes `from` to `to` of entry `e`'s text: one text, or a span for each
// piece its inline parts cut it into.
/** function pieces(b: Builder, e: Entry, from: Number, to: Number) => Undefined */
function pieces(b, e, from, to) {
  const parts = e.inline.filter((p) => p.end > from && p.start < to);
  /** const cuts: Number[] */
  const cuts = [from, to];
  for (const p of parts) { cuts.push(clamp(p.start, from, to)); cuts.push(clamp(p.end, from, to)); }
  const at = [...new Set(cuts)].sort((x, y) => x - y);
  const slice = (x, y) => e.text.slice(byteToIdx(e.text, x), byteToIdx(e.text, y));
  // An element has one text: all of it, or a span for each piece.
  if (parts.length === 0) { b.text(slice(from, to)); return; }
  for (let i = 0; i + 1 < at.length; i++) {
    const x = at[i], y = at[i + 1];
    const over = parts.filter((p) => p.start <= x && p.end >= y);
    b.leaf("span", `p${x}`, "", slice(x, y));
    if (over.length > 0) b.attr("style", over.map((p) => cssOf(drawnOf(p.style))).join(""));
  }
}


// The captions in `s` that are in its form's caption column (a control's
// label with a `labelWidth`; a toggle's, when its label comes first).
/** function captions(s: WSpec) => String[] */
function captions(s) {
  if (s.kind === "row" || s.kind === "col") return s.children.flatMap(captions);
  if (s.kind === "labeledSection" || s.kind === "overlay" || s.kind === "popup" || s.kind === "component") return captions(s.child);
  if (s.kind === "text" || s.kind === "dropdown" || s.kind === "radio" || s.kind === "number") return s.labelWidth > 0 ? [s.label] : [];
  if (s.kind === "toggle") return s.labelFirst && s.labelWidth > 0 ? [s.label] : [];
  if (s.kind === "label") return s.labelWidth > 0 && s.caption !== "" ? [s.caption] : [];
  return [];
}

// The keys a focused text field takes itself, as the editor's field does
// (typing, moving its caret, editing): the browser's field does them.
const FIELD_KEYS = new Set(["Left", "Right", "Home", "End", "Backspace", "Delete", "Space", "S-Left", "S-Right", "S-Home", "S-End", "C-Left", "C-Right", "C-S-Left", "C-S-Right", "C-Backspace", "C-Delete", "C-a", "C-c", "C-x", "C-v", "C-z", "C-y"]);
// The same, for a field of several rows.
const AREA_KEYS = new Set(["Up", "Down", "PageUp", "PageDown", "Enter", "S-Up", "S-Down"]);
// The keys a markdown text leaves to the page: its scrolling, and copying
// what is selected in it.
const PROSE_KEYS = new Set(["Up", "Down", "PageUp", "PageDown", "Home", "End", "C-c", "C-a"]);

// One of a plugin's panels: its spec, its state, and where it is drawn.
export class PluginPanel {
  /** method constructor(
   *   runtime: WidgetRuntime,
   *   plugin: String,
   *   id: Number,
   *   holder: PanelHolder,
   *   spec: WSpec,
   * ) => Undefined */
  constructor(runtime, plugin, id, holder, spec) {
    this.runtime = runtime;
    this.plugin = plugin;
    this.id = id;
    this.holder = holder;
    /** this.spec: WSpec */
    this.spec = spec;
    // The focused control's key ("" for none).
    this.focus = "";
    // Whether the page's focus is to go to the focused control on the
    // next draw (the keyboard was given the panel, or a key, a command or
    // the plugin moved the focus).
    this.focusNext = false;
    // Whether the panel holds the keyboard (the page's one owner of it,
    // WidgetRuntime.owner: from when it is given it, the page's focus
    // following on the next draw), and whether it ever has, or was put up
    // without it (`startBlurred`): it taking it then is a re-focus, which
    // its plugin hears.
    this.active = false;
    this.had = false;
    // Whether this draw put the page's focus somewhere in the panel.
    this.placed = false;
    // The selection of each list and tree, by its key (an index into its
    // items or nodes, -1 for none); each tree's expanded nodes' keys.
    /** this.sel: Map<String, Number> */
    this.sel = new Map();
    /** this.expanded: Map<String, Set<String>> */
    this.expanded = new Map();
    // Each text field's text and caret; each dropdown's and radio group's
    // choice; the dropdown open ("" for none) and its highlighted option.
    /** this.fields: Map<String, FieldState> */
    this.fields = new Map();
    /** this.choice: Map<String, Number> */
    this.choice = new Map();
    /** this.numbers: Map<String, NumberState> */
    this.numbers = new Map();
    /** this.duals: Map<String, DualState> */
    this.duals = new Map();
    // The number whose draft is to be drawn selected (it was just opened
    // on its value), "" for none.
    this.selecting = "";
    // How many times a field elided at its head has been laid out at a new
    // width: each time, it is scrolled to its end again.
    this.widths = 0;
    this.open = "";
    this.highlight = 0;
    /** this.completions: Map<String, Completions> */
    this.completions = new Map();
    // The widgets whose state the user or the plugin's mutations have set:
    // until then, the spec's selection, expansion and text are live.
    /** this.touched: Set<String> */
    this.touched = new Set();
    // A tree row's move being previewed (`previewTreeMove`): its source,
    // by its tree.
    /** this.moving: Map<String, String> */
    this.moving = new Map();
    /** this.drag: Drag[] */
    this.drag = noDrag();
    // Each board's selected card, by the board's key, and the card ←/→
    // last left on it (`→` then `←` comes back to it).
    /** this.cards: Map<String, String> */
    this.cards = new Map();
    /** this.back: Map<String, String> */
    this.back = new Map();
    // A card's drag on a board (a list of at most one), and the number of
    // the last gap set closing.
    /** this.motion: Motion[] */
    this.motion = [];
    this.slides = 0;
    // A board's cards' height, by its key, and each of its columns', by
    // "board\0column", as last laid out (px): what a page of cards is.
    /** this.sizes: Map<String, Number> */
    this.sizes = new Map();
    // The list or tree whose selection is to be scrolled into view on the
    // next draw ("" for none).
    this.reveal = "";
    // What a press in the panel landed in, before it reaches the panel:
    // a keyed overlay, a field's completions, a dropdown's list.
    /** this.pressedIn: Set<String> */
    this.pressedIn = new Set();
    // The column a pane's buffer is composed into (`setLayoutHints`'
    // `composeWidth`, in cells; none: the pane's width).
    /** this.compose: Number | Null */
    this.compose = null;
    // The elements drawing it (a pane's), each with its own tree; what
    // marks the page's tree it is drawn as part of (a floating panel's).
    /** this.drawn: Map<El, Chrome> */
    this.drawn = new Map();
    /** this.marks: (() => Undefined)[] */
    this.marks = [];
    this.gone = false;
    // The keys of a chord of its mode typed so far ("" for none).
    this.chord = "";
  }

  get focusKey() { return this.focus; }

  // ------------------------------------------------------------- state

  // The state of the widgets `s` names that the user and the plugin have
  // not set: as the spec says.
  /** method seed(s: WSpec) => Undefined */
  seed(s) {
    if (s.kind === "row" || s.kind === "col") { for (const c of s.children) this.seed(c); return; }
    if (s.kind === "labeledSection" || s.kind === "overlay" || s.kind === "popup" || s.kind === "component") { this.seed(s.child); return; }
    if (s.key === "" || this.touched.has(s.key)) return;
    if (s.kind === "list") this.sel.set(s.key, s.selectedIndex);
    else if (s.kind === "tree") {
      this.sel.set(s.key, s.selectedIndex);
      this.expanded.set(s.key, new Set(s.expandedKeys));
    } else if (s.kind === "text") {
      this.fields.set(s.key, { value: s.value, cursor: s.cursorByte < 0 ? byteLen(s.value) : Math.min(s.cursorByte, byteLen(s.value)) });
    } else if (s.kind === "dropdown" || s.kind === "radio") this.choice.set(s.key, s.selectedIndex);
    else if (s.kind === "number") this.numbers.set(s.key, { value: s.value, draft: null, caret: 0, all: false });
    else if (s.kind === "dualList") this.duals.set(s.key, { included: s.included, active: s.activeIncluded, avail: s.availableCursor, incl: s.includedCursor });
  }

  // The spec `s` from now on (`update…Widget`): the state of a widget
  // still in it kept, of one gone dropped; the focus kept on its control
  // while that takes the focus, else on the first that does (no event).
  /** method update(s: WSpec) => Undefined */
  update(s) {
    this.spec = s;
    const keys = new Set(this.keys(s));
    prune(this.sel, keys);
    prune(this.expanded, keys);
    prune(this.fields, keys);
    prune(this.choice, keys);
    prune(this.numbers, keys);
    prune(this.duals, keys);
    prune(this.completions, keys);
    prune(this.moving, keys);
    prune(this.cards, keys);
    prune(this.back, keys);
    for (const k of [...this.touched]) if (!keys.has(k)) this.touched.delete(k);
    // The plugin has sent the board again since a card was dropped: the
    // card is where the plugin has put it.
    this.motion = this.motion.filter((m) => keys.has(m.board));
    for (const m of this.motion) { m.dropped = []; this.settled(m); }
    this.seed(s);
    this.refocus();
    if (!keys.has(this.open)) this.open = "";
    this.redraw();
  }

  // The focus where it rests: on its control while that takes the focus,
  // else on the first that does (none, for a panel whose focus rests on
  // none).
  refocus() {
    const ring = this.ring();
    if (ring.includes(this.focus)) return;
    this.focus = this.holder.autoFocusFirst ? ring.at(0) ?? "" : "";
  }

  // The spec with the widget keyed `key` given by `f`: what the editor's
  // mutations that write into the spec (a toggle's state, a tree's boxes,
  // a raw widget's rows) do.
  /** method rewrite(key: String, f: (WSpec) => WSpec) => Undefined */
  rewrite(key, f) {
    /** const walk: (WSpec) => WSpec */
    const walk = (s) => {
      if (s.key === key) return f(s);
      if (s.kind === "row") return { ...s, children: s.children.map(walk) };
      if (s.kind === "col") return { ...s, children: s.children.map(walk) };
      if (s.kind === "labeledSection") return { ...s, child: walk(s.child) };
      if (s.kind === "overlay") return { ...s, child: walk(s.child) };
      if (s.kind === "popup") return { ...s, child: walk(s.child) };
      if (s.kind === "component") return { ...s, child: walk(s.child) };
      return s;
    };
    this.spec = walk(this.spec);
  }

  // The keys of the widgets in `s`.
  /** method keys(s: WSpec) => String[] */
  keys(s) {
    const own = s.key === "" ? [] : [s.key];
    if (s.kind === "row" || s.kind === "col") return [...own, ...s.children.flatMap((c) => this.keys(c))];
    if (s.kind === "labeledSection" || s.kind === "overlay" || s.kind === "popup" || s.kind === "component") return [...own, ...this.keys(s.child)];
    return own;
  }

  // The widget keyed `key` (a list of at most one).
  /** method find(key: String) => WSpec[] */
  find(key) {
    if (key === "") return [];
    /** const walk: (WSpec) => WSpec[] */
    const walk = (s) => {
      if (s.key === key) return [s];
      if (s.kind === "row" || s.kind === "col") return s.children.flatMap(walk).slice(0, 1);
      if (s.kind === "labeledSection" || s.kind === "overlay" || s.kind === "popup" || s.kind === "component") return walk(s.child);
      return [];
    };
    return walk(this.spec);
  }

  // The widgets that take the focus, in order (Tab's ring): keyed; a
  // button enabled and focusable, a toggle enabled, a list focusable, a
  // field, a dropdown, a radio group, a tree and a board always.
  /** method ring() => String[] */
  ring() { return this.ringOf(this.spec); }

  // The ring under `s`.
  /** method ringOf(s: WSpec) => String[] */
  ringOf(s) {
    /** const walk: (WSpec) => String[] */
    const walk = (s) => {
      if (s.kind === "row" || s.kind === "col") return s.children.flatMap(walk);
      if (s.kind === "labeledSection" || s.kind === "overlay" || s.kind === "popup" || s.kind === "component") return walk(s.child);
      if (s.key === "") return [];
      if (s.kind === "button") return s.focusable && !s.disabled ? [s.key] : [];
      if (s.kind === "toggle") return s.disabled ? [] : [s.key];
      if (s.kind === "list") return s.focusable ? [s.key] : [];
      if (s.kind === "image") return s.focusable ? [s.key] : [];
      if (s.kind === "dualList") return [s.key];
      if (s.kind === "dropdown" || s.kind === "radio" || s.kind === "text" || s.kind === "tree" || s.kind === "board" || s.kind === "number") return [s.key];
      return [];
    };
    return walk(s);
  }

  // The ring Tab goes round: the innermost component the focus is in
  // keeps it to its own controls (the editor's focus scope), else the
  // panel's.
  /** method tabRing() => String[] */
  tabRing() {
    /** const scopes: (WSpec, WSpec[]) => WSpec[] */
    const scopes = (s, outer) => {
      if (s.kind === "row" || s.kind === "col") return s.children.flatMap((c) => scopes(c, outer));
      if (s.kind === "component") return scopes(s.child, [...outer, s]);
      if (s.kind === "labeledSection" || s.kind === "overlay" || s.kind === "popup") return scopes(s.child, outer);
      return s.key !== "" && s.key === this.focus ? outer.slice(-1) : [];
    };
    const inner = this.focus === "" ? [] : scopes(this.spec, []);
    return this.ringOf(inner.at(0) ?? this.spec);
  }

  // The list or tree the arrows in a field drive (a picker's): the first
  // keyed one (a list of at most one).
  /** method picker() => WSpec[] */
  picker() {
    /** const walk: (WSpec) => WSpec[] */
    const walk = (s) => {
      if (s.kind === "row" || s.kind === "col") return s.children.flatMap(walk);
      if (s.kind === "labeledSection" || s.kind === "overlay" || s.kind === "popup" || s.kind === "component") return walk(s.child);
      return (s.kind === "list" || s.kind === "tree") && s.key !== "" ? [s] : [];
    };
    return walk(this.spec).slice(0, 1);
  }

  // The rows of tree `s` shown: each node whose parents are all expanded.
  /** method treeRows(s: WSpec) => TreeRow[] */
  treeRows(s) {
    if (s.kind !== "tree") return [];
    const open = this.expanded.get(s.key) ?? new Set(s.expandedKeys);
    /** const rows: TreeRow[] */
    const rows = [];
    // The depth below which nodes are hidden (a collapsed node's).
    let hideBelow = Infinity;
    s.nodes.forEach((node, index) => {
      if (node.depth > hideBelow) return;
      hideBelow = Infinity;
      rows.push({ index, node });
      if (node.hasChildren && !open.has(s.itemKeys.at(index) ?? String(index))) hideBelow = node.depth;
    });
    return rows;
  }

  // --------------------------------------------------------------- events

  // Row `key` of list or tree `s`'s element id, unique on the page (its
  // `aria-activedescendant` names the selected row's).
  /** method rowId(s: WSpec, key: String) => String */
  rowId(s, key) { return ["wrow", this.plugin, String(this.id), s.key, key].map(encodeURIComponent).join("-"); }

  // The user acted in the panel at `at` (a press, a key): what a popup
  // the plugin opens on it hangs from.
  /** method opened(at: Point) => Undefined */
  opened(at) { this.runtime.openedFrom(`${this.plugin}\0${this.id}`, at); }

  // Event `type` of widget `key` to the plugin, `payload` with it.
  /** method emit(key: String, type: String, payload: Dict<Json>) => Undefined */
  emit(key, type, payload) {
    const { hear, window } = this.runtime.host;
    /** const said: Json */
    const said = payload;
    /** const e: WidgetEvent */
    const e = { window_id: window(), panel_id: this.id, widget_key: key, event_type: type, payload: said, focus_key: this.focus };
    hear(this.plugin, e);
  }

  // The focus moved to `key` by the panel (a key, a press, a command):
  // a tree it left drops its selection, a tree it reaches with none
  // selects its first row, a dropdown it left closes, all unheard; the
  // plugin hears the move, with the control it left. `page`: the page's
  // focus goes there too.
  /** method focusOn(key: String, page: Boolean) => Undefined */
  focusOn(key, page) {
    if (page) this.focusNext = true;
    if (key === this.focus) { this.redraw(); return; }
    const previous = this.focus;
    for (const s of this.find(previous)) if (s.kind === "tree") this.sel.set(s.key, -1);
    for (const s of this.find(key)) {
      if (s.kind === "tree" && (this.sel.get(s.key) ?? -1) < 0) for (const r of this.treeRows(s).slice(0, 1)) { this.sel.set(s.key, r.index); this.touched.add(s.key); }
    }
    if (this.open === previous) this.open = "";
    this.cancelNumber(previous);
    this.focus = key;
    this.emit(key, "focus", { previous });
    this.redraw();
  }

  // The focus `delta` controls round the ring (Tab, Shift+Tab: wrapping;
  // an arrow no control took: not).
  /** method advance(delta: Number, wrap: Boolean) => Undefined */
  advance(delta, wrap) {
    const ring = this.tabRing();
    if (ring.length === 0) return;
    const at = ring.indexOf(this.focus);
    if (at < 0) { this.focusOn(delta > 0 ? ring[0] : ring[ring.length - 1], true); return; }
    const to = at + delta;
    if (!wrap && (to < 0 || to >= ring.length)) return;
    this.focusOn(ring[((to % ring.length) + ring.length) % ring.length], true);
  }

  // The panel is to take the keyboard: it holds it now (a key pressed
  // before the page's focus is in it is still its, keyboard.js), and the
  // page's focus goes to its focused control (to the panel itself, with
  // none drawn) now, as it goes to the editor's input; a panel not drawn
  // yet takes it when it is. (Put off to the next frame, it would come
  // after a focus given meanwhile: the palette's, opened from a menu that
  // gave the keyboard back.)
  takeKeyboard() {
    this.keyboard(true, {});
    this.focusNext = true;
    this.redraw();
    for (const c of this.drawn.values()) c.flush();
  }

  // The panel was put up without the keyboard (`startBlurred`): its
  // plugin hears it taking it (a press in it), as the editor tells it.
  /** method mountedBlurred() => Undefined */
  mountedBlurred() { this.had = true; }

  // The panel took the keyboard (given it, or the page's focus came into
  // it) or gave it up (the page's focus left it, another part took it):
  // the page's one owner of the keyboard is it, or no longer it. A
  // floating panel's plugin hears it as the editor tells it: taking it
  // back is a re-focus of the focused control; giving it up is its blur,
  // with why.
  /** method keyboard(on: Boolean, why: Dict<Json>) => Undefined */
  keyboard(on, why) {
    if (this.active === on) return;
    this.active = on;
    const floating = this.holder.place() !== "pane";
    if (on) {
      this.runtime.own(this);
      if (this.had && floating) this.emit(this.focus, "focus", { previous: "(re-focus)" });
      this.had = true;
    } else {
      this.runtime.disown(this);
      this.focusNext = false;
      this.open = "";
      if (floating) this.emit(this.focus, "blur", why);
    }
    this.redraw();
  }

  // ----------------------------------------------------------- drawing

  // Drawn again: in each element drawing it, and in the page's tree for a
  // floating panel.
  redraw() {
    for (const c of this.drawn.values()) c.mark();
    for (const m of this.marks) m();
  }

  // Drawn in `el` (a pane's), a tree of its own there.
  /** method show(el: El) => Undefined */
  show(el) {
    if (this.drawn.has(el)) return;
    const c = new Chrome();
    // (Drawn only while it is the panel's tree there: once hidden, it
    // draws nothing.)
    c.attach(elementBackend(el), (b) => { if (this.drawn.get(el) === c) this.view(b, c); });
    this.drawn.set(el, c);
    c.flush();
  }

  // No longer drawn in `el`: what it drew there goes, for what the pane
  // shows next.
  /** method hide(el: El) => Undefined */
  hide(el) {
    for (const c of found(this.drawn.get(el))) {
      this.drawn.delete(el);
      c.flush();
    }
  }

  // The panel, in the tree `c` draws: its controls in a column; its keys,
  // its focus and its presses listened for on it.
  /** method view(b: Builder, c: Chrome) => Undefined */
  view(b, c) {
    b.open("div", "wpanel", "wpanel" + (this.active ? " active" : "") + (this.holder.page ? " page" : ""));
    b.attr("tabindex", "-1");
    for (const cols of this.compose === null ? [] : [this.compose]) b.style("max-width", `${cols}ch`);
    // The page lays the panel's form out itself: its controls' captions
    // in a column as wide as the widest of them (`labelWidth` says a
    // caption is in it, not how wide it is), the controls after it.
    const { textWidth } = this.runtime.host;
    b.style("--wlabel", `${Math.max(0, ...captions(this.spec).map((t) => textWidth(t)))}em`);
    this.placed = false;
    b.on("keydown", (e) => { this.keydown(e); });
    b.on("focusin", (e) => { if (!e.inside) this.keyboard(true, {}); });
    b.on("focusout", (e) => { if (!e.inside) this.runtime.left(this); });
    // A press in a prompt's toolbar is its control's, and the prompt's
    // input keeps the keyboard (Enter still picks): the press moves no
    // focus.
    // A press that opened a popup or a dialog (a row's menu, which the
    // plugin mounts as it hears the press) leaves the page's focus to it:
    // the browser would move it to what was pressed, which would take the
    // keyboard back. (While one is up it covers the page, so a press
    // reaching a panel under it opened it.)
    b.on("mousedown", (e) => {
      if (this.holder.place() === "toolbar" || this.runtime.keyboardOwner().some((p) => p !== this && ["popup", "modal"].includes(p.holder.place()))) e.preventDefault();
      this.pressed();
    });
    this.widget(b, c, this.spec, "w");
    b.close();
    // The page's focus to go into the panel and no control drawn took it
    // (none focused, or the focused one not drawn yet): the panel itself
    // takes it, its focused control when that is drawn.
    if (this.focusNext && !this.placed) { b.prop("focus", "true"); c.once(); }
    this.focusNext = this.focusNext && !this.placed && this.focus !== "";
  }

  // A press in the panel, after what it landed in said so: a keyed
  // overlay it is outside is dismissed, a field's completions it is
  // outside dismissed, a dropdown's list it is outside closed.
  pressed() {
    const inside = this.pressedIn;
    this.pressedIn = new Set();
    /** const walk: (WSpec) => Undefined */
    const walk = (s) => {
      if (s.kind === "row" || s.kind === "col") { for (const x of s.children) walk(x); return; }
      if (s.kind === "labeledSection" || s.kind === "popup" || s.kind === "component") { walk(s.child); return; }
      if (s.kind === "overlay") {
        if (s.key !== "" && !inside.has(s.key)) this.emit(s.key, "dismiss", { via: "click" });
        walk(s.child);
      }
    };
    walk(this.spec);
    for (const key of [...this.completions.keys()]) {
      if (inside.has(`completions:${key}`)) continue;
      this.completions.delete(key);
      this.emit(key, "completion_dismiss", {});
    }
    if (this.open !== "" && !inside.has(`dropdown:${this.open}`)) this.setOpen(this.open, false);
  }

  // The focus prop for control `key`, when the page's focus is to go to
  // it now.
  /** method focusing(b: Builder, c: Chrome, key: String) => Undefined */
  focusing(b, c, key) {
    if (!this.focusNext || key !== this.focus) return;
    b.prop("focus", "true");
    c.once();
    this.placed = true;
  }

  // Control `key`'s own focus: a press (or the page) put the page's focus
  // in it, so the panel's focus is there.
  /** method focusable(b: Builder, c: Chrome, key: String) => Undefined */
  focusable(b, c, key) {
    b.attr("data-key", key);
    b.on("focus", (_e) => { if (this.focus !== key) this.focusOn(key, false); });
    this.focusing(b, c, key);
  }

  /** method widget(b: Builder, c: Chrome, s: WSpec, path: String) => Undefined */
  widget(b, c, s, path) {
    const id = s.key !== "" ? `k:${s.key}` : path;
    if (s.kind === "row") {
      b.open("div", id, "wrow" + (s.wrap ? " wrap" : "") + (s.justifyEnd ? " end" : ""));
      s.children.forEach((x, i) => { this.widget(b, c, x, `${path}.${i}`); });
      b.close();
      return;
    }
    if (s.kind === "col") {
      b.open("div", id, s.scroll ? "wcol wscroll" : "wcol");
      s.children.forEach((x, i) => { this.widget(b, c, x, `${path}.${i}`); });
      b.close();
      return;
    }
    // A spacer parts what is either side of it (a flex one pushes them
    // apart): by the page's own gap, not by its cells.
    if (s.kind === "spacer") {
      b.leaf("span", id, s.flex ? "wspacer flex" : "wspacer", "");
      return;
    }
    // A rule (its glyph is the terminal's); titled, it heads a section:
    // the page's heading, the line after it.
    if (s.kind === "divider") {
      if (s.title === "") b.leaf("div", id, "wdivider", "");
      else {
        b.open("div", id, "wdivider titled");
        b.attr("role", "heading");
        b.leaf("span", "title", "wdivider-title", s.title);
        b.close();
      }
      { const st = s.style; if (st !== null) b.attr("style", cssOf(drawnOf(st))); }
      return;
    }
    // Tabs: the page's own (a tab list, the chosen one marked); a press
    // on one tells the plugin, which moves the choice.
    if (s.kind === "tabs") {
      b.open("div", id, "wtabs");
      b.attr("role", "tablist");
      s.tabs.forEach((t, i) => {
        const chosen = i === s.selectedIndex;
        b.open("button", `t${i}`, "wtab" + (chosen ? " sel" : ""));
        b.attr("role", "tab");
        b.attr("aria-selected", String(chosen));
        b.attr("tabindex", "-1");
        b.on("mousedown", (e) => {
          if (e.button !== 0) return;
          e.preventDefault();
          this.emit(s.key, "select", { index: i, key: String(i) });
        });
        b.leaf("span", "l", "", t.label);
        if (t.hint !== "") b.leaf("kbd", "k", "", t.hint);
        b.close();
      });
      b.close();
      return;
    }
    if (s.kind === "hintBar") {
      b.open("div", id, "whints");
      s.entries.forEach((h, i) => {
        b.open("span", `h${i}`, "whint");
        b.leaf("kbd", "k", "", h.keys);
        b.leaf("span", "l", "", h.label);
        b.close();
      });
      b.close();
      return;
    }
    if (s.kind === "label") { this.label(b, s, id); return; }
    if (s.kind === "raw") {
      b.open("div", id, "wraw");
      s.entries.forEach((e, i) => { entryView(b, `e${i}`, "wline", e); });
      b.close();
      return;
    }
    if (s.kind === "labeledSection") {
      // Unnamed, it frames nothing the page's controls do not frame
      // themselves (a field's box): it is only what it holds.
      b.open("fieldset", id, s.label !== "" ? "wsection" : "wsection bare");
      if (s.widthPct > 0) b.style("flex", `0 0 ${s.widthPct}%`);
      if (s.label !== "") b.leaf("legend", "legend", "", s.label);
      this.widget(b, c, s.child, `${path}.c`);
      b.close();
      return;
    }
    if (s.kind === "component") {
      // A scope the editor gives no look of its own: only what it holds.
      b.open("div", id, "wcomponent");
      this.widget(b, c, s.child, `${path}.c`);
      b.close();
      return;
    }
    if (s.kind === "popup") {
      // Over the panel, as an overlay, at its anchor (rows and columns,
      // the page's line and character) when it has one; one that is to
      // escape the panel's clipping is drawn over the page.
      b.open("div", id, "wpopup" + (s.screenSpace ? " screen" : ""));
      const row = s.anchor.at(0), col = s.anchor.at(1);
      if (row !== undefined && col !== undefined) {
        b.style("top", `calc(${row} * var(--w-lh))`);
        b.style("inset-inline-start", `${col}ch`);
      }
      // A press in it is the popup's (it is over what is under it); what
      // it leaves open elsewhere, the panel closes as for any press.
      b.on("mousedown", (_e) => { this.pressedIn.add(s.key); });
      this.widget(b, c, s.child, `${path}.c`);
      b.close();
      return;
    }
    if (s.kind === "overlay") {
      // Over the rows after it, which stay where they are.
      b.open("div", id, "woverlay");
      b.on("mousedown", (_e) => { this.pressedIn.add(s.key); });
      this.widget(b, c, s.child, `${path}.c`);
      b.close();
      return;
    }
    if (s.kind === "button") { this.button(b, c, s, id); return; }
    if (s.kind === "toggle") { this.toggle(b, c, s, id); return; }
    if (s.kind === "radio") { this.radio(b, c, s, id); return; }
    if (s.kind === "number") { this.number(b, c, s, id); return; }
    if (s.kind === "image") { this.image(b, c, s, id); return; }
    if (s.kind === "dualList") { this.dualList(b, c, s, id); return; }
    if (s.kind === "dropdown") { this.dropdown(b, c, s, id); return; }
    if (s.kind === "text") { this.text(b, c, s, id); return; }
    if (s.kind === "list") { this.list(b, c, s, id); return; }
    if (s.kind === "board") { this.board(b, c, s, id); return; }
    this.tree(b, c, s, id);
  }

  // A control's label before it: in the panel's caption column when it
  // has a `width` (none: as wide as it is).
  /** method caption(b: Builder, text: String, width: Number) => Undefined */
  caption(b, text, width) {
    if (text === "" && width <= 0) return;
    b.leaf("span", "caption", width > 0 ? "wcaption column" : "wcaption", text);
  }

  /** method label(b: Builder, s: WSpec, id: String) => Undefined */
  label(b, s, id) {
    if (s.kind !== "label") return;
    // With a `labelWidth`, it is in the form's field column: after the
    // caption column (an empty one is that column, left blank), or beside
    // its caption, a value shown on the form's grid.
    const captioned = s.labelWidth > 0 && s.caption !== "";
    if (captioned) {
      b.open("div", id, "wreadout" + (s.wrap ? " wrap" : ""));
      this.caption(b, s.caption, s.labelWidth);
    }
    b.open("span", captioned ? "value" : id, "wlabel" + (s.role !== "plain" ? ` ${s.role}` : "") + (s.wrap ? " wrap" : "") + (s.elide !== "none" ? ` elide ${s.elide}` : "") + (s.labelWidth > 0 && !captioned ? " infield" : ""));
    { const st = s.style; if (st !== null) b.attr("style", cssOf(drawnOf(st))); }
    if (s.segments.length === 0) b.text(s.text);
    s.segments.forEach((g, i) => {
      b.leaf("span", `g${i}`, "", g.text);
      const st = g.style;
      if (st !== null) b.attr("style", cssOf(drawnOf(st)));
    });
    b.close();
    if (captioned) b.close();
  }

  /** method button(b: Builder, c: Chrome, s: WSpec, id: String) => Undefined */
  button(b, c, s, id) {
    if (s.kind !== "button") return;
    const cls = (s.bare ? "wbutton bare" : `wbutton ${s.intent}`) + (s.fullWidth ? " full" : "") + (this.focus === s.key && s.key !== "" ? " focused" : "");
    // A key it answers to sits on it, as on a tab: the label, then the key.
    if (s.hint === "") b.leaf("button", id, cls, s.label);
    else {
      b.open("button", id, cls + " hinted");
      b.leaf("span", "label", "", s.label);
      b.leaf("kbd", "hint", "", s.hint);
    }
    b.prop("disabled", String(s.disabled));
    { const st = s.style; if (st !== null) b.attr("style", cssOf(drawnOf(st))); }
    if (s.key !== "" && s.focusable) this.focusable(b, c, s.key);
    else {
      // Pressed, it does not take the focus.
      b.attr("tabindex", "-1");
      b.on("mousedown", (e) => { e.preventDefault(); });
    }
    b.on("click", (e) => {
      if (s.disabled) return;
      this.opened(below(e));
      this.emit(s.key, "activate", { via: "click" });
    });
    if (s.hint !== "") b.close();
  }

  /** method toggle(b: Builder, c: Chrome, s: WSpec, id: String) => Undefined */
  toggle(b, c, s, id) {
    if (s.kind !== "toggle") return;
    // Whether it is checked is the plugin's: it shows what the spec says.
    const flip = () => { if (!s.disabled) this.emit(s.key, "toggle", { checked: !s.checked, via: "click" }); };
    // Its label first and a `labelWidth`: the label is a caption, in the
    // caption column; its box first: the box is in the field column.
    b.open("span", id, "wtoggle" + (s.labelFirst ? " first" : "") + (!s.labelFirst && s.labelWidth > 0 ? " infield" : "") + (s.disabled ? " disabled" : "") + (this.focus === s.key ? " focused" : ""));
    if (s.labelFirst) this.toggleLabel(b, s.label, s.labelWidth > 0, () => {});
    b.leaf("input", "box", "", "");
    b.attr("type", "checkbox");
    b.prop("checked", String(s.checked));
    b.prop("indeterminate", String(s.indeterminate));
    b.prop("disabled", String(s.disabled));
    if (s.key !== "") this.focusable(b, c, s.key);
    b.on("click", (e) => { e.preventDefault(); flip(); });
    if (!s.labelFirst) this.toggleLabel(b, s.label, false, flip);
    b.close();
  }

  // A toggle's label (in the caption column when `column`), `press` run
  // when it is pressed.
  /** method toggleLabel(
   *   b: Builder,
   *   label: String,
   *   column: Boolean,
   *   press: () => Undefined,
   * ) => Undefined */
  toggleLabel(b, label, column, press) {
    b.leaf("span", "label", column ? "wcaption column" : "wcaption", label);
    b.on("click", (_e) => { press(); });
  }

  /** method radio(b: Builder, c: Chrome, s: WSpec, id: String) => Undefined */
  radio(b, c, s, id) {
    if (s.kind !== "radio") return;
    const at = this.choice.get(s.key) ?? s.selectedIndex;
    b.open("div", id, "wradio" + (this.focus === s.key ? " focused" : ""));
    b.attr("role", "radiogroup");
    b.attr("tabindex", "0");
    if (s.key !== "") this.focusable(b, c, s.key);
    this.caption(b, s.label, s.labelWidth);
    s.options.forEach((o, i) => {
      b.leaf("span", `o${i}`, "wradio-option" + (i === at ? " on" : ""), o);
      b.attr("role", "radio");
      b.attr("aria-checked", String(i === at));
      b.on("mousedown", (_e) => { this.choose(s.key, s.options, i); });
    });
    b.close();
  }

  // A number: its value between a − and a + that step it, in a field
  // that, while an edit is open on it, is the draft being typed (the
  // browser's own field); else it shows the value, and a press on it, Enter
  // or a digit typed opens the edit.
  /** method number(b: Builder, c: Chrome, s: WSpec, id: String) => Undefined */
  number(b, c, s, id) {
    if (s.kind !== "number") return;
    const n = this.numberOf(s);
    const editing = n.draft !== null;
    const value = clampNumber(n.value, s.min, s.max);
    const focused = this.focus === s.key && s.key !== "";
    b.open("div", id, "wnumber" + (focused ? " focused" : "") + (editing ? " editing" : ""));
    this.caption(b, s.label, s.labelWidth);
    /** const stepper: (String, String, Number, Boolean) => Undefined */
    const stepper = (name, glyph, steps, at) => {
      b.leaf("button", name, "wstep", glyph);
      b.attr("tabindex", "-1");
      b.attr("aria-label", steps > 0 ? "Increase" : "Decrease");
      b.prop("disabled", String(at));
      b.on("mousedown", (e) => { e.preventDefault(); });
      b.on("click", (_e) => {
        if (s.key !== "" && this.focus !== s.key) this.focusOn(s.key, true);
        this.stepNumber(s, steps);
        this.redraw();
      });
    };
    const lo = s.min, hi = s.max;
    b.open("span", "spin", "wspin");
    // A stepper is off where a step would move nothing (`number::adjust`'s
    // own test), and on a number with no key, which holds no value of its
    // own to step (the editor's takes no focus, so no key reaches it).
    /** const still: (Number) => Boolean */
    const still = (steps) => s.key === "" || clampNumber(n.value + steps * s.step, lo, hi) === n.value;
    stepper("down", "−", -1, still(-1));
    b.leaf("input", "field", "wfield" + (focused ? " focused" : ""), "");
    b.attr("inputmode", "decimal");
    b.attr("spellcheck", "false");
    b.attr("role", "spinbutton");
    b.attr("aria-valuenow", String(value));
    b.attr("aria-valuetext", formatNumber(value, s.integer, s.percent));
    if (lo !== null) b.attr("aria-valuemin", String(lo));
    if (hi !== null) b.attr("aria-valuemax", String(hi));
    if (s.label !== "") b.attr("aria-label", s.label);
    b.prop("readOnly", String(!editing));
    b.prop("value", n.draft ?? formatNumber(value, s.integer, s.percent));
    if (s.key !== "") this.focusable(b, c, s.key);
    if (s.key !== "" && this.selecting === s.key) { b.prop("select", "true"); c.once(); this.selecting = ""; }
    // What the user types into the draft is the browser field's; it is
    // read back as it changes.
    // Only a number's characters are kept, as the editor types only those
    // into it (a paste of "$12" is 12).
    b.on("input", (e) => {
      if (n.draft === null) return;
      const kept = [...e.value].filter(isNumberChar).join("");
      const caret = e.caret < 0 ? e.value.length : e.caret;
      n.draft = kept;
      n.caret = [...e.value.slice(0, caret)].filter(isNumberChar).length;
      n.all = false;
      if (kept !== e.value) this.redraw();
    });
    b.on("click", (_e) => { if (n.draft === null && s.key !== "") { this.beginNumber(s, null); this.redraw(); } });
    stepper("up", "+", 1, still(1));
    b.close();
    b.close();
  }

  // Number `s`'s state (as its spec seeds it, before any).
  /** method numberOf(s: WSpec) => NumberState */
  numberOf(s) {
    const value = s.kind === "number" ? s.value : 0;
    const was = this.numbers.get(s.key);
    if (was !== undefined) return was;
    /** const n: NumberState */
    const n = { value, draft: null, caret: 0, all: false };
    if (s.key !== "") this.numbers.set(s.key, n);
    return n;
  }

  // Number `s` stepped `steps` times its step, clamped, any edit closed:
  // the plugin hears the value when it moved (`number::adjust`).
  /** method stepNumber(s: WSpec, steps: Number) => Undefined */
  stepNumber(s, steps) {
    if (s.kind !== "number") return;
    const n = this.numberOf(s);
    const value = clampNumber(n.value + steps * s.step, s.min, s.max);
    const moved = value !== n.value;
    n.value = value;
    n.draft = null;
    this.touched.add(s.key);
    if (moved) this.emit(s.key, "change", { value });
  }

  // An edit opened on number `s`: on its value, all of it selected, or on
  // what was typed to open it (`replace`), the caret after it.
  /** method beginNumber(s: WSpec, replace: String | Null) => Undefined */
  beginNumber(s, replace) {
    if (s.kind !== "number") return;
    const n = this.numberOf(s);
    n.value = clampNumber(n.value, s.min, s.max);
    const draft = replace ?? draftText(n.value, s.integer, s.percent);
    n.draft = draft;
    n.caret = draft.length;
    n.all = replace === null;
    if (replace === null) this.selecting = s.key;
    this.touched.add(s.key);
  }

  // Number `s`'s edit closed, its draft read into the value (one that is
  // not a number leaves it as it was), clamped: the plugin hears the
  // value when it moved (`number::commit`).
  /** method commitNumber(s: WSpec) => Undefined */
  commitNumber(s) {
    if (s.kind !== "number") return;
    const n = this.numberOf(s);
    const draft = n.draft;
    if (draft === null) return;
    n.draft = null;
    const before = clampNumber(n.value, s.min, s.max);
    const after = clampNumber(parseDraft(draft, s.integer, s.percent) ?? before, s.min, s.max);
    n.value = after;
    if (after !== before) this.emit(s.key, "change", { value: after });
  }

  // Number `key`'s edit abandoned (focus left it), if one is open.
  /** method cancelNumber(key: String) => Undefined */
  cancelNumber(key) {
    const n = this.numbers.get(key);
    if (n !== undefined) n.draft = null;
  }

  // A key to number `s`: open, Enter commits its edit, Tab and Shift+Tab
  // commit it and pass on, Esc abandons it, the caret and editing keys are
  // the field's, and keys a draft has no use for (Space, the vertical
  // ones) are swallowed; closed, ↑/→ step it up, ↓/← down, Enter opens
  // an edit, and a number's character typed opens one on it.
  /** method numberKey(k: String, ch: String, s: WSpec) => String */
  numberKey(k, ch, s) {
    if (s.kind !== "number") return "pass";
    const n = this.numberOf(s);
    const d = n.draft;
    if (d !== null) {
      if (k === "Enter") { this.commitNumber(s); this.redraw(); return "took"; }
      if (k === "Esc") { n.draft = null; this.redraw(); return "took"; }
      if (k === "Tab" || k === "S-Tab") { this.commitNumber(s); this.redraw(); return "pass"; }
      if (k === "C-a") { n.all = true; n.caret = d.length; return "native"; }
      if (["Space", "Up", "Down", "PageUp", "PageDown"].includes(k)) return "took";
      if (FIELD_KEYS.has(k)) return "native";
      if (ch !== "") return isNumberChar(ch) ? "native" : "took";
      return "pass";
    }
    if (k === "Up" || k === "Right") { this.stepNumber(s, 1); this.redraw(); return "took"; }
    if (k === "Down" || k === "Left") { this.stepNumber(s, -1); this.redraw(); return "took"; }
    if (k === "Enter") { this.beginNumber(s, null); this.redraw(); return "took"; }
    if (ch !== "" && isNumberChar(ch)) { this.beginNumber(s, ch); this.redraw(); return "took"; }
    return "pass";
  }

  // A picture a program drew (`captureProgramImage`), by its handle, as
  // the page's image at its own size; none drawn (handle 0, or one
  // released), the rows it holds blank. A Tab stop when it asks.
  /** method image(b: Builder, c: Chrome, s: WSpec, id: String) => Undefined */
  image(b, c, s, id) {
    if (s.kind !== "image") return;
    const { picture } = this.runtime.host;
    const pictures = s.handle === 0 ? [] : picture(s.handle);
    // Its rows are the editor's cells, a hint: blank, it holds them where
    // there is room, and gives them up where there is not.
    b.open("div", id, "wimage" + (pictures.length === 0 ? " blank" : "") + (this.focus === s.key && s.key !== "" ? " focused" : ""));
    if (pictures.length === 0) b.style("height", `calc(${s.rows} * var(--w-lh))`);
    if (s.key !== "" && s.focusable) {
      b.attr("tabindex", "0");
      this.focusable(b, c, s.key);
    }
    for (const pic of pictures) {
      b.leaf("img", "img", "", "");
      b.attr("src", pic.url);
      b.attr("alt", "");
    }
    b.close();
  }

  // Dual list `s`'s state (as its spec seeds it, before any).
  /** method dualOf(s: WSpec) => DualState */
  dualOf(s) {
    const was = this.duals.get(s.key);
    if (was !== undefined) return was;
    /** const d: DualState */
    const d = s.kind === "dualList"
      ? { included: s.included, active: s.activeIncluded, avail: s.availableCursor, incl: s.includedCursor }
      : { included: [], active: false, avail: 0, incl: 0 };
    if (s.key !== "") this.duals.set(s.key, d);
    return d;
  }

  // Dual list `s` given `op`, as the editor's `dual_list::apply_op` does
  // it: the plugin hears the included set when it changed.
  /** method dualOp(s: WSpec, op: DualOp) => Undefined */
  dualOp(s, op) {
    if (s.kind !== "dualList" || s.key === "") return;
    const was = this.dualOf(s);
    const next = dualApplied(s, was, op);
    this.duals.set(s.key, next);
    this.touched.add(s.key);
    const before = sanitized(s, was.included);
    if (next.included.length !== before.length || next.included.some((v, i) => v !== before[i])) {
      /** const said: (String) => Json */
      const said = (v) => v;
      this.emit(s.key, "change", { included: next.included.map(said) });
    }
  }

  // A dual list: its two columns side by side, what is left to choose and
  // what is chosen, in order; between them the buttons that move the
  // cursor's item across and reorder the chosen ones. A press on a row
  // puts the cursor there (its column the one the keys drive); a
  // double press moves it across.
  /** method dualList(b: Builder, c: Chrome, s: WSpec, id: String) => Undefined */
  dualList(b, c, s, id) {
    if (s.kind !== "dualList") return;
    const d = this.dualOf(s);
    const included = sanitized(s, d.included);
    const available = availableOf(s, included);
    const focused = this.focus === s.key && s.key !== "";
    const { words } = this.runtime.host;
    b.open("div", id, "wdual" + (focused ? " focused" : ""));
    b.attr("tabindex", "0");
    if (s.key !== "") this.focusable(b, c, s.key);
    if (s.label !== "") b.leaf("div", "label", "wdual-label", s.label);
    b.open("div", "cols", "wdual-cols");
    /** const column: (String, String, String[], Boolean) => Undefined */
    const column = (name, title, values, inIncluded) => {
      // Held to its column, as the editor holds it before a key acts.
      const cursor = Math.min(inIncluded ? d.incl : d.avail, Math.max(0, values.length - 1));
      b.open("div", name, "wdual-col" + (inIncluded ? " included" : "") + (focused && d.active === inIncluded ? " active" : ""));
      b.leaf("div", "head", "wdual-head", title);
      b.open("ul", "rows", "wdual-rows");
      b.attr("role", "listbox");
      b.style("min-height", `calc(${Math.max(1, s.visibleRows)} * var(--w-lh))`);
      values.forEach((v, i) => {
        b.leaf("li", `r${i}`, "wdual-row" + (i === cursor ? " cursor" : ""), labelOf(s, v));
        b.attr("role", "option");
        b.attr("aria-selected", String(i === cursor));
        b.on("mousedown", (_e) => { this.dualOp(s, { kind: "point", included: inIncluded, delta: i }); this.redraw(); });
        b.on("dblclick", (_e) => { this.dualOp(s, { kind: "point", included: inIncluded, delta: i }); this.dualOp(s, { kind: "across", included: false, delta: 0 }); this.redraw(); });
      });
      b.close();
      b.close();
    };
    /** const action: (String, String, String, () => Undefined) => Undefined */
    const action = (name, glyph, label, run) => {
      b.leaf("button", name, "wdual-move", glyph);
      b.attr("tabindex", "-1");
      b.attr("aria-label", label);
      b.attr("title", label);
      b.on("mousedown", (e) => { e.preventDefault(); });
      b.on("click", (_e) => {
        if (s.key !== "" && this.focus !== s.key) this.focusOn(s.key, true);
        run();
        this.redraw();
      });
    };
    column("available", words("settings.dual_list_available"), available, false);
    b.open("div", "moves", "wdual-moves");
    // Each acts on its column's cursor, whichever column the keys drive.
    action("add", "›", "Add", () => { this.dualOp(s, { kind: "column", included: false, delta: 0 }); this.dualOp(s, { kind: "carry", included: true, delta: 0 }); });
    action("remove", "‹", "Remove", () => { this.dualOp(s, { kind: "column", included: true, delta: 0 }); this.dualOp(s, { kind: "carry", included: false, delta: 0 }); });
    action("up", "↑", "Move up", () => { this.dualOp(s, { kind: "column", included: true, delta: 0 }); this.dualOp(s, { kind: "reorder", included: false, delta: -1 }); });
    action("down", "↓", "Move down", () => { this.dualOp(s, { kind: "column", included: true, delta: 0 }); this.dualOp(s, { kind: "reorder", included: false, delta: 1 }); });
    b.close();
    column("included", words("settings.dual_list_included"), included, true);
    b.close();
    if (s.hint !== "") b.leaf("div", "hint", "wdual-hint", s.hint);
    b.close();
  }

  // A key to dual list `s` (`DualList::on_key`): ↑/↓ move the active
  // column's cursor, ←/→ switch columns, Space moves the cursor's item
  // across, PgUp/PgDn and Shift+↑/↓ reorder the chosen ones,
  // Shift+→/← carry an item across and follow it, Enter moves on.
  /** method dualKey(k: String, s: WSpec) => String */
  dualKey(k, s) {
    /** const ops: Dict<DualOp> */
    const ops = {
      Up: { kind: "cursor", included: false, delta: -1 }, Down: { kind: "cursor", included: false, delta: 1 },
      PageUp: { kind: "reorder", included: false, delta: -1 }, PageDown: { kind: "reorder", included: false, delta: 1 },
      "S-Up": { kind: "reorder", included: false, delta: -1 }, "S-Down": { kind: "reorder", included: false, delta: 1 },
      Left: { kind: "column", included: false, delta: 0 }, Right: { kind: "column", included: true, delta: 0 },
      Space: { kind: "across", included: false, delta: 0 },
      "S-Right": { kind: "carry", included: true, delta: 0 }, "S-Left": { kind: "carry", included: false, delta: 0 },
    };
    if (k === "Enter") { this.advance(1, true); return "took"; }
    const op = ops[k];
    if (op === undefined) return "pass";
    this.dualOp(s, op);
    this.redraw();
    return "took";
  }

  /** method dropdown(b: Builder, c: Chrome, s: WSpec, id: String) => Undefined */
  dropdown(b, c, s, id) {
    if (s.kind !== "dropdown") return;
    const at = this.choice.get(s.key) ?? s.selectedIndex;
    const open = this.open === s.key;
    b.open("div", id, "wdropdown" + (open ? " open" : ""));
    b.on("mousedown", (_e) => { this.pressedIn.add(`dropdown:${s.key}`); });
    this.caption(b, s.label, s.labelWidth);
    b.leaf("button", "value", "wdropdown-value" + (this.focus === s.key ? " focused" : ""), `${(at < 0 ? undefined : s.options.at(at)) ?? s.placeholder} ▾`);
    b.attr("aria-haspopup", "listbox");
    if (s.key !== "") this.focusable(b, c, s.key);
    b.on("click", (_e) => { this.setOpen(s.key, !open); });
    if (open) {
      b.open("div", "options", "wdropdown-options");
      b.attr("role", "listbox");
      s.options.forEach((o, i) => {
        b.leaf("div", `o${i}`, "wdropdown-option" + (i === this.highlight ? " sel" : ""), o);
        if (i === this.highlight) { b.prop("reveal", "true"); c.once(); }
        b.on("mousedown", (e) => {
          e.preventDefault();
          this.choose(s.key, s.options, i);
          this.setOpen(s.key, false);
        });
      });
      b.close();
    }
    b.close();
  }

  // Dropdown `key` opened (its choice highlighted) or closed: the plugin
  // hears it.
  /** method setOpen(key: String, on: Boolean) => Undefined */
  setOpen(key, on) {
    if ((this.open === key) === on) return;
    this.open = on ? key : "";
    if (on) this.highlight = Math.max(0, this.choice.get(key) ?? 0);
    this.emit(key, "dropdown_open", { open: on });
    this.redraw();
  }

  // Option `i` of `options` chosen in dropdown or radio group `key`: the
  // plugin hears it when it changed.
  /** method choose(key: String, options: String[], i: Number) => Undefined */
  choose(key, options, i) {
    if (i < 0 || i >= options.length) return;
    const was = this.choice.get(key);
    this.choice.set(key, i);
    this.touched.add(key);
    if (was !== i) this.emit(key, "change", { index: i, value: options[i] });
    this.redraw();
  }

  /** method text(b: Builder, c: Chrome, s: WSpec, id: String) => Undefined */
  text(b, c, s, id) {
    if (s.kind !== "text") return;
    if (s.markdown) { this.prose(b, c, s, id); return; }
    const f = this.fields.get(s.key) ?? { value: s.value, cursor: byteLen(s.value) };
    const multi = s.rows > 1 || s.maxRows > 1;
    b.open("div", id, "wtext" + (s.fullWidth ? " full" : ""));
    this.caption(b, s.label, s.labelWidth);
    b.leaf(multi ? "textarea" : "input", "field", "wfield" + (this.focus === s.key ? " focused" : ""), "");
    if (multi) b.attr("rows", String(Math.max(s.rows, Math.max(s.minRows, 1))));
    if (s.placeholder !== "") b.attr("placeholder", s.placeholder);
    b.attr("spellcheck", "false");
    b.prop("readOnly", String(s.readOnly));
    b.prop("value", f.value);
    // Elided at its head (a path): while it isn't being edited, what shows
    // of a value too long for the field is its end, as the editor's field
    // shows it. The browser undoes that scroll whenever the field's value
    // is set, when it loses the focus, and stops it short when the field
    // is not yet laid out at its width: so the scroll is set again after
    // each (its property's value names the value (a hash of it) and how many
    // times the field was resized or left, so it changes with them, and
    // the browser clamps it to the end).
    if (s.elide === "head" && !multi) {
      if (this.focus !== s.key) b.prop("scrollLeft", String(2 ** 30 + this.widths * 65536 + hashOf(f.value)));
      const again = () => { this.widths++; this.redraw(); };
      b.on("resize", (_e) => { again(); });
      b.on("blur", (_e) => { again(); });
    }
    if (s.key !== "") this.focusable(b, c, s.key);
    // Every edit and caret move is the plugin's to hear.
    const moved = (e) => { this.edited(s.key, e.value, e.caret); };
    b.on("input", moved);
    b.on("keyup", moved);
    b.on("mouseup", moved);
    if (s.combo) {
      b.leaf("button", "combo", "wcombo", this.completions.has(s.key) ? "▲" : "▼");
      b.attr("tabindex", "-1");
      b.on("mousedown", (e) => {
        e.preventDefault();
        this.pressedIn.add(`completions:${s.key}`);
        if (this.completions.has(s.key)) { this.completions.delete(s.key); this.emit(s.key, "completion_dismiss", {}); this.redraw(); }
        else this.emit(s.key, "completion_request", {});
      });
    }
    const cs = this.completions.get(s.key);
    if (cs !== undefined && cs.items.length > 0) this.completionList(b, s.key, cs);
    b.close();
  }

  // A markdown text (code-tour's step): read, not edited. Its value is
  // parsed by the page (prose.js) and drawn as the page's own headings,
  // paragraphs, lists, code and tables, in `rows` lines that scroll; it
  // takes the focus, the keys that scroll it and copy from it.
  /** method prose(b: Builder, c: Chrome, s: WSpec, id: String) => Undefined */
  prose(b, c, s, id) {
    if (s.kind !== "text") return;
    b.open("div", id, "wprose md" + (this.focus === s.key ? " focused" : ""));
    b.attr("tabindex", "0");
    if (s.rows > 1) b.style("height", `calc(${s.rows} * var(--w-lh))`);
    if (s.key !== "") this.focusable(b, c, s.key);
    proseView(b, s.value);
    b.close();
  }

  // Field `key` now reads `value`, its caret at UTF-16 index `caret`: the
  // plugin hears it when either changed.
  /** method edited(key: String, value: String, caret: Number) => Undefined */
  edited(key, value, caret) {
    const cursor = caret < 0 ? byteLen(value) : byteLen(value.slice(0, caret));
    const was = this.fields.get(key);
    this.fields.set(key, { value, cursor });
    this.touched.add(key);
    if (was !== undefined && was.value === value && was.cursor === cursor) return;
    this.emit(key, "change", { value, cursorByte: cursor });
  }

  // Field `key`'s completions, under it.
  /** method completionList(b: Builder, key: String, cs: Completions) => Undefined */
  completionList(b, key, cs) {
    b.open("div", "completions", "wcompletions");
    b.on("mousedown", (e) => { e.preventDefault(); this.pressedIn.add(`completions:${key}`); });
    cs.items.forEach((item, i) => {
      b.leaf("div", `c${i}`, "wcompletion" + (cs.navigated && i === cs.sel ? " sel" : ""), item);
      b.on("mousedown", (_e) => { this.accept(key, i); });
    });
    b.close();
  }

  // Completion `i` of field `key` taken: the field reads it, the caret at
  // its end, and the plugin hears both.
  /** method accept(key: String, i: Number) => Undefined */
  accept(key, i) {
    const cs = this.completions.get(key);
    if (cs !== undefined) {
      const value = cs.items.at(i);
      if (value === undefined) return;
      this.completions.delete(key);
      this.fields.set(key, { value, cursor: byteLen(value) });
      this.touched.add(key);
      this.emit(key, "change", { value, cursorByte: byteLen(value) });
      this.emit(key, "completion_accept", { value });
      this.redraw();
    }
  }

  /** method list(b: Builder, c: Chrome, s: WSpec, id: String) => Undefined */
  list(b, c, s, id) {
    if (s.kind !== "list") return;
    const n = s.itemSpecs.length > 0 ? s.itemSpecs.length : s.items.length;
    const sel = clamp(this.sel.get(s.key) ?? s.selectedIndex, -1, n - 1);
    b.open("div", id, "wlist" + (this.focus === s.key ? " focused" : ""));
    b.attr("role", "listbox");
    if (sel >= 0) b.attr("aria-activedescendant", this.rowId(s, s.itemKeys.at(sel) ?? String(sel)));
    if (s.visibleRows > 0) b.style("max-height", `calc(${s.visibleRows} * var(--w-lh))`);
    if (s.key !== "" && s.focusable) { b.attr("tabindex", "0"); this.focusable(b, c, s.key); }
    for (let i = 0; i < n; i++) {
      const key = s.itemKeys.at(i) ?? String(i);
      b.open("div", `i:${key}`, "wlist-row" + (i === sel ? " sel" : ""));
      b.attr("id", this.rowId(s, key));
      b.attr("role", "option");
      if (i === sel && this.reveal === s.key) { b.prop("reveal", "true"); c.once(); }
      b.on("mousedown", (e) => {
        if (e.button !== 0) return;
        this.sel.set(s.key, i);
        this.touched.add(s.key);
        if (s.focusable && this.focus !== s.key) this.focusOn(s.key, true);
        /** const payload: Dict<Json> */
        const payload = { index: i, key, via: "click" };
        if (s.itemSpecs.length > 0) payload.list_key = s.key;
        this.emit(s.key, "select", payload);
        this.redraw();
      });
      b.on("dblclick", (_e) => { this.emit(s.key, "activate", { index: i, key }); });
      const spec = s.itemSpecs.at(i);
      if (spec !== undefined) this.widget(b, c, spec, `${id}.${i}`);
      for (const e of s.items.slice(i, i + 1)) entryView(b, "e", "wline", e);
      b.close();
    }
    b.close();
    if (this.reveal === s.key) this.reveal = "";
  }

  /** method tree(b: Builder, c: Chrome, s: WSpec, id: String) => Undefined */
  tree(b, c, s, id) {
    if (s.kind !== "tree") return;
    const sel = this.sel.get(s.key) ?? s.selectedIndex;
    const open = this.expanded.get(s.key) ?? new Set(s.expandedKeys);
    const drag = this.drag.filter((d) => d.tree === s.key && d.strayed);
    const table = s.columns.length > 0;
    b.open("div", id, "wtree" + (this.focus === s.key ? " focused" : "") + (s.cardBorders ? " cards" : "") + (table ? " table" : "") + (drag.length > 0 ? " dragging" : ""));
    b.attr("role", table ? "treegrid" : "tree");
    b.attr("tabindex", "0");
    const rows = this.treeRows(s);
    // The keyboard is on the selected row, when it is shown.
    if (rows.some((x) => x.index === sel)) b.attr("aria-activedescendant", this.rowId(s, s.itemKeys.at(sel) ?? String(sel)));
    if (s.visibleRows > 0) b.style("max-height", `calc(${s.visibleRows * Math.max(1, s.itemHeight)} * var(--w-lh))`);
    if (s.key !== "") this.focusable(b, c, s.key);
    // A table: a grid whose columns are the row's lead (its disclosure and
    // box), a track per column, the room left over, and the rows'
    // buttons. A capped column grows to its cap; the others to their
    // widest cell, and when there is too little room the widest gives
    // first. Its titles stand over it, and stay there as it scrolls.
    if (table) {
      // Only the columns are the plugin's; the stylesheet places them
      // (style.css `.wtree.table`), so a skin lays the table out.
      b.style("--cols", s.columns.map((col) => (col.maxWidth > 0 ? `fit-content(${col.maxWidth}ch)` : "minmax(0, max-content)")).join(" "));
      // Columns that all go untitled have no header row.
      if (s.columns.some((col) => col.title !== "")) {
        b.open("div", "header", "wtree-header");
        b.attr("role", "row");
        b.leaf("span", "lead", "wtree-lead", "");
        s.columns.forEach((col, k) => { b.leaf("span", `t${k}`, "wcell", col.title); b.attr("role", "columnheader"); });
        b.close();
      }
    }
    for (const r of rows) {
      const node = r.node, i = r.index;
      const key = s.itemKeys.at(i) ?? String(i);
      const lifted = drag.some((d) => d.key === key), over = drag.some((d) => d.target === key && d.key !== key);
      b.open("div", `n:${key}`, "wtree-row" + (i === sel ? " sel" : "") + (node.flush ? " flush" : "") + (lifted ? " lifted" : "") + (over ? " drop-target" : ""));
      b.attr("id", this.rowId(s, key));
      b.attr("role", "treeitem");
      if (node.hasChildren) b.attr("aria-expanded", String(open.has(key)));
      // Indented a step (the page's) a level, if the tree indents.
      if (!node.flush && s.indentCols > 0) b.style("--depth", String(node.depth));
      if (i === sel && this.reveal === s.key) { b.prop("reveal", "true"); c.once(); }
      b.on("mousedown", (e) => {
        if (e.button === 2) {
          this.select(s, i, key, false);
          this.opened({ x: e.clientX, y: e.clientY });
          this.emit(s.key, "context", { index: i, key });
          return;
        }
        if (e.button !== 0) return;
        if (node.draggable) { this.lift(s, i, key, e); return; }
        this.rowClick(s, i, key, node, e);
      });
      b.on("contextmenu", (e) => { e.preventDefault(); });
      b.on("mouseenter", (_e) => { this.over(s.key, key); });
      b.on("dblclick", (_e) => { this.emit(s.key, "activate", { index: i, key }); });
      const cells = table && node.cells.length > 0;
      b.open("div", "head", "wtree-head" + (cells ? " cells" : ""));
      // A table's row keeps its disclosure and box in the lead column.
      if (cells) b.open("span", "lead", "wtree-lead");
      if (node.hasChildren && !node.flush) {
        b.leaf("span", "disclosure", "wtree-disclosure", open.has(key) ? "▾" : "▸");
        b.on("mousedown", (e) => {
          e.stopPropagation();
          if (e.button !== 0) return;
          this.setExpanded(s, key, !open.has(key));
          this.emit(s.key, "expand", { key, expanded: open.has(key) });
        });
      }
      for (const checked of node.checked === null || !s.checkable ? [] : [node.checked]) {
        b.leaf("input", "check", "wtree-check", "");
        b.attr("type", "checkbox");
        b.attr("tabindex", "-1");
        b.prop("checked", String(checked));
        b.on("mousedown", (e) => { e.stopPropagation(); e.preventDefault(); this.emit(s.key, "toggle", { index: i, key, checked: !checked, via: "click" }); });
        b.on("click", (e) => { e.preventDefault(); });
      }
      if (cells) {
        b.close();
        // A cell a column has none for is blank: every cell stays under its title.
        s.columns.forEach((col, k) => {
          const cell = node.cells.at(k) ?? { text: "", style: null };
          b.leaf("span", `c${k}`, "wcell" + (col.elide === "head" ? " keep-tail" : ""), cell.text);
          b.attr("role", "gridcell");
          const st = cell.style;
          if (st !== null) b.attr("style", cssOf(drawnOf(st)));
        });
      } else entryView(b, "text", "wline", node.text);
      // A row's `hoverAction` (its menu's `⋯`, say) is its button while
      // the pointer is over it, in place of its end group.
      const hover = node.text.props.hoverAction;
      const action = node.action ?? (typeof hover === "string" ? hover : null);
      if (action !== null) {
        b.leaf("button", "action", "wtree-action" + (node.action === null ? " on-hover" : ""), action);
        b.attr("tabindex", "-1");
        b.on("mousedown", (e) => {
          e.stopPropagation();
          e.preventDefault();
          this.select(s, i, key, false);
          this.opened(below(e));
          this.emit(s.key, "action", { index: i, key, via: "click" });
        });
      }
      b.close();
      node.extraLines.forEach((e, k) => { entryView(b, `x${k}`, "wline extra", e); });
      b.close();
    }
    b.close();
    if (this.reveal === s.key) this.reveal = "";
  }

  // Row `i` (keyed `key`) of tree `s` selected (unheard), the focus moved
  // to the tree when `focus`.
  /** method select(s: WSpec, i: Number, key: String, focus: Boolean) => Undefined */
  select(s, i, key, focus) {
    if (focus && this.focus !== s.key) this.focusOn(s.key, true);
    this.sel.set(s.key, i);
    this.touched.add(s.key);
    this.redraw();
  }

  // A click on row `i` of tree `s` (pressed by `e`): the row selected, and
  // the plugin told where; a parent of a tree that folds on a click
  // folding instead.
  /** method rowClick(s: WSpec, i: Number, key: String, node: WNode, e: Ev) => Undefined */
  rowClick(s, i, key, node, e) {
    if (s.kind !== "tree") return;
    this.select(s, i, key, true);
    if (s.toggleOnClick && node.hasChildren) {
      const on = !(this.expanded.get(s.key) ?? new Set()).has(key);
      this.setExpanded(s, key, on);
      this.emit(s.key, "expand", { index: i, key, expanded: on });
      return;
    }
    this.opened(below(e));
    this.emit(s.key, "select", { index: i, key, via: "click" });
  }

  // Node `key` of tree `s` expanded or collapsed (unheard).
  /** method setExpanded(s: WSpec, key: String, on: Boolean) => Undefined */
  setExpanded(s, key, on) {
    if (s.kind !== "tree") return;
    const open = new Set(this.expanded.get(s.key) ?? s.expandedKeys);
    if (on) open.add(key);
    else open.delete(key);
    this.expanded.set(s.key, open);
    this.touched.add(s.key);
    this.redraw();
  }

  // A draggable row pressed (`e`): it is the click, let go where it was
  // pressed without straying; dragged, the plugin hears the row it is
  // over each time that changes, the drop on another row, and the drag's
  // end.
  /** method lift(s: WSpec, i: Number, key: String, e: Ev) => Undefined */
  lift(s, i, key, e) {
    if (s.kind !== "tree") return;
    const x0 = e.clientX, y0 = e.clientY;
    /** const d: Drag */
    const d = { tree: s.key, key, index: i, target: key, strayed: false };
    this.drag = [d];
    /** const move: (DomEvent<El>) => Undefined */
    const move = (m) => {
      if (d.strayed || Math.hypot(m.clientX - x0, m.clientY - y0) < 5) return;
      d.strayed = true;
      this.redraw();
    };
    /** const up: (DomEvent<El>) => Undefined */
    const up = (_u) => {
      window.removeEventListener("mousemove", move);
      window.removeEventListener("mouseup", up);
      this.drag = noDrag();
      if (!d.strayed) {
        for (const node of s.nodes.slice(i, i + 1)) this.rowClick(s, i, key, node, e);
        return;
      }
      if (d.target !== "" && d.target !== key) {
        const target = d.target;
        this.emit(s.key, "drop", { key, target, index: s.itemKeys.indexOf(target) });
      }
      this.emit(s.key, "dragend", { key });
      this.redraw();
    };
    window.addEventListener("mousemove", move);
    window.addEventListener("mouseup", up);
  }

  // The pointer over row `key` of tree `tree`: a drag over it says so
  // when that changed.
  /** method over(tree: String, key: String) => Undefined */
  over(tree, key) {
    for (const d of this.drag) {
      if (d.tree !== tree || !d.strayed || d.target === key) continue;
      d.target = key;
      this.emit(tree, "drag", { key: d.key, target: key });
      this.redraw();
    }
  }

  // ------------------------------------------------------------ boards

  // Where card `key` is on board `s` (a list of at most one).
  /** method locate(s: WSpec, key: String) => At[] */
  locate(s, key) {
    if (s.kind !== "board") return [];
    for (let c = 0; c < s.columns.length; c++) {
      const i = s.columns[c].cards.findIndex((x) => x.key === key);
      if (i >= 0) return [{ column: c, index: i, key }];
    }
    return [];
  }

  // Board `s`'s selected card, wherever it is now: the one chosen while
  // it is on the board, else the spec's while it is, else the first card
  // (none, on a board of no cards).
  /** method cardAt(s: WSpec) => At[] */
  cardAt(s) {
    if (s.kind !== "board") return [];
    const chosen = this.locate(s, this.cards.get(s.key) ?? "");
    if (chosen.length > 0) return chosen;
    const seed = s.selected === "" ? [] : this.locate(s, s.selected);
    if (seed.length > 0) return seed;
    for (const col of s.columns) for (const card of col.cards.slice(0, 1)) return this.locate(s, card.key);
    return [];
  }

  // Card `key` of board `s` chosen by a press, a drop or the plugin
  // (unheard): the card ←/→ last left forgotten. Whether it is there.
  /** method chooseCard(s: WSpec, key: String) => Boolean */
  chooseCard(s, key) {
    if (this.locate(s, key).length === 0) return false;
    this.cards.set(s.key, key);
    this.back.delete(s.key);
    this.touched.add(s.key);
    return true;
  }

  // Board `s`'s selection moved from `from` to `to` by a key: the plugin
  // hears it when it moved. `back`: the card a step across left ("" keeps
  // the one recorded).
  /** method moveCard(s: WSpec, from: At, to: At, back: String) => Undefined */
  moveCard(s, from, to, back) {
    if (s.kind !== "board") return;
    if (back !== "") this.back.set(s.key, back);
    this.cards.set(s.key, to.key);
    this.touched.add(s.key);
    this.reveal = s.key;
    if (from.key !== to.key) this.emit(s.key, "select", { key: to.key, column: s.columns[to.column].key });
    this.redraw();
  }

  // The card `delta` columns from `at`, in the next column that has
  // cards: the one a step across came from when it is there, else the
  // one at the nearest height (none at a wall).
  /** method across(s: WSpec, at: At, delta: Number) => At[] */
  across(s, at, delta) {
    if (s.kind !== "board") return [];
    const back = this.back.get(s.key) ?? "";
    for (let c = at.column + delta; c >= 0 && c < s.columns.length; c += delta) {
      const cards = s.columns[c].cards;
      if (cards.length === 0) continue;
      const b = cards.findIndex((x) => x.key === back);
      const i = b >= 0 ? b : Math.min(at.index, cards.length - 1);
      return [{ column: c, index: i, key: cards[i].key }];
    }
    return [];
  }

  // The move Shift+`dir` asks of card `at`: into the column beside (an
  // empty one too) at its height, or one place up or down in its own;
  // none at a wall.
  /** method shiftedTo(s: WSpec, at: At, dir: String) => Place[] */
  shiftedTo(s, at, dir) {
    if (s.kind !== "board") return [];
    if (dir === "Left" || dir === "Right") {
      const c = at.column + (dir === "Right" ? 1 : -1);
      if (c < 0 || c >= s.columns.length) return [];
      return [{ column: s.columns[c].key, index: Math.min(at.index, s.columns[c].cards.length) }];
    }
    const i = at.index + (dir === "Down" ? 1 : -1);
    if (i < 0 || i >= s.columns[at.column].cards.length) return [];
    return [{ column: s.columns[at.column].key, index: i }];
  }

  // The cards a page of column `column` of board `s` moves: those it
  // shows, less one (the card at the edge stays in view).
  /** method cardsPerPage(s: WSpec, column: String) => Number */
  cardsPerPage(s, column) {
    const shown = this.sizes.get(`${s.key}\0${column}`) ?? 0, card = this.sizes.get(s.key) ?? 0;
    return card > 0 ? Math.max(1, Math.floor(shown / card) - 1) : 1;
  }

  // A key to board `s`, as the editor's board takes it: ↑/↓, PgUp/PgDn,
  // Home/End move the selection in its column; ←/→ to the next column
  // that has cards (at a wall the key passes on, for the focus to move);
  // Shift+arrows ask the plugin to move a draggable card; Enter opens
  // it. A board of no cards keeps the keys it would move with.
  /** method boardKey(k: String, s: WSpec) => String */
  boardKey(k, s) {
    if (s.kind !== "board") return "pass";
    const nav = ["Up", "Down", "Left", "Right", "Home", "End", "PageUp", "PageDown"];
    const shifted = k.startsWith("S-") ? k.slice(2) : "";
    const ats = this.cardAt(s);
    if (ats.length === 0) return nav.includes(k) || nav.includes(shifted) ? "took" : "pass";
    const at = ats[0];
    const col = s.columns[at.column];
    if (["Left", "Right", "Up", "Down"].includes(shifted)) {
      if (!col.cards[at.index].draggable) return "pass";
      for (const to of this.shiftedTo(s, at, shifted)) this.emit(s.key, "move", { key: at.key, from: col.key, to: to.column, index: to.index });
      return "took";
    }
    if (k === "Left" || k === "Right") {
      const to = this.across(s, at, k === "Right" ? 1 : -1);
      if (to.length === 0) return "pass";
      this.moveCard(s, at, to[0], at.key);
      return "took";
    }
    const to = (i) => {
      const j = clamp(i, 0, col.cards.length - 1);
      this.moveCard(s, at, { column: at.column, index: j, key: col.cards[j].key }, "");
      return "took";
    };
    const page = this.cardsPerPage(s, col.key);
    if (k === "Up") return to(at.index - 1);
    if (k === "Down") return to(at.index + 1);
    if (k === "Home") return to(0);
    if (k === "End") return to(col.cards.length - 1);
    if (k === "PageUp") return to(at.index - page);
    if (k === "PageDown") return to(at.index + page);
    if (k === "Enter") { this.emit(s.key, "activate", { key: at.key, column: col.key }); return "took"; }
    return "pass";
  }

  // What each column of board `s` draws: its cards, and while a card is
  // dragged, the card and its gaps laid in (the plugin's board as it is,
  // the card taken out of it and put where it is drawn).
  /** method laid(s: WSpec) => Laid[][] */
  laid(s) {
    if (s.kind !== "board") return [];
    const ms = this.motion.filter((m) => m.board === s.key);
    const dragged = ms.map((m) => m.card.key);
    /** const out: Laid[][] */
    const out = s.columns.map((col) => col.cards.filter((x) => !dragged.includes(x.key)).map((card, index) => ({ card, gap: "", place: { column: col.key, index } })));
    for (const m of ms) {
      /** const inserts: Insert[] */
      const inserts = [];
      // The card: nowhere while it is off its place; where it was dropped
      // until the plugin moves it; else where the plugin has it.
      const held = this.locate(s, m.card.key);
      const heldAt = held.map((a) => ({ column: s.columns[a.column].key, index: a.index }));
      const card = held.map((a) => s.columns[a.column].cards[a.index]).at(0) ?? m.card;
      const at = m.lifted ? [] : m.dropped.length > 0 && heldAt.some((h) => samePlace(h, m.source)) ? m.dropped : heldAt;
      for (const p of at) inserts.push({ place: p, order: 1, item: { card, gap: "", place: p } });
      if (m.lifted) inserts.push({ place: m.source, order: 0, item: { card: m.card, gap: "ring", place: m.source } });
      for (const p of m.target) inserts.push({ place: p, order: 2, item: { card: m.card, gap: "landing", place: p } });
      for (const g of m.closing) inserts.push({ place: g.at, order: 2, item: { card: m.card, gap: "closing", place: g.at } });
      // The highest place first, so each leaves the places under it as
      // they were.
      inserts.sort((a, b) => b.place.index - a.place.index || b.order - a.order);
      for (const ins of inserts) {
        const ci = s.columns.findIndex((c) => c.key === ins.place.column);
        if (ci < 0) continue;
        const list = out[ci];
        list.splice(Math.min(ins.place.index, list.length), 0, ins.item);
      }
    }
    return out;
  }

  // The end of column `column` of board `s`: after its last card but the
  // one dragged.
  /** method endOf(s: WSpec, column: String) => Place[] */
  endOf(s, column) {
    if (s.kind !== "board") return [];
    const dragged = this.motion.filter((m) => m.board === s.key).map((m) => m.card.key);
    return s.columns.filter((c) => c.key === column).map((c) => ({ column, index: c.cards.filter((x) => !dragged.includes(x.key)).length }));
  }

  // A board: its columns side by side, each a heading, a rule in its
  // accent and its cards, scrolling on its own.
  /** method board(b: Builder, c: Chrome, s: WSpec, id: String) => Undefined */
  board(b, c, s, id) {
    if (s.kind !== "board") return;
    const sel = this.cardAt(s).map((a) => a.key);
    const dragging = this.motion.some((m) => m.board === s.key && m.lifted);
    b.open("div", id, "wboard" + (this.focus === s.key ? " focused" : "") + (dragging ? " dragging" : ""));
    b.attr("tabindex", "0");
    if (s.key !== "") this.focusable(b, c, s.key);
    const laid = this.laid(s);
    s.columns.forEach((col, ci) => {
      b.open("div", `col:${col.key}`, "wboard-col");
      // Below its cards, a column is its end.
      b.on("mousemove", (e) => { this.pointed(s, e, this.endOf(s, col.key)); });
      entryView(b, "head", "wboard-head", col.heading);
      b.leaf("div", "rule", "wboard-rule", "");
      for (const accent of [color(col.accent === "" ? null : col.accent)]) if (accent !== null) b.style("border-color", accent);
      b.open("div", "body", "wboard-body");
      b.on("resize", (e) => { this.sizes.set(`${s.key}\0${col.key}`, e.targetHeight); });
      const items = laid.at(ci) ?? [];
      if (items.length === 0) b.leaf("div", "empty", "wboard-empty", col.emptyText);
      for (const it of items) {
        if (it.gap === "") this.cardView(b, c, s, col, it, sel.includes(it.card.key) && !dragging);
        else this.gapView(b, s, it);
      }
      b.close();
      b.close();
    });
    b.close();
    if (this.reveal === s.key) this.reveal = "";
  }

  // A card of column `col` of board `s`: pressed, it is selected (a
  // draggable one picked up); a double click opens it.
  /** method cardView(
   *   b: Builder,
   *   c: Chrome,
   *   s: WSpec,
   *   col: WColumn,
   *   it: Laid,
   *   sel: Boolean,
   * ) => Undefined */
  cardView(b, c, s, col, it, sel) {
    const card = it.card;
    b.open("div", `c:${card.key}`, "wboard-card" + (sel ? " sel" : "") + (card.draggable ? " draggable" : ""));
    if (sel && this.reveal === s.key) { b.prop("reveal", "true"); c.once(); }
    b.on("resize", (e) => { this.sizes.set(s.key, e.targetHeight); });
    b.on("mousedown", (e) => { this.cardPress(s, col.key, card, e); });
    b.on("dblclick", (_e) => { this.emit(s.key, "activate", { key: card.key, column: col.key }); });
    b.on("mousemove", (e) => { this.pointed(s, e, [it.place]); });
    card.lines.forEach((e, i) => { entryView(b, `l${i}`, "wline", e); });
    b.close();
  }

  // A gap a dragged card left, opens or closes: an outline of the card's
  // size, as it would land (its lines dimmed) where it opens.
  /** method gapView(b: Builder, s: WSpec, it: Laid) => Undefined */
  gapView(b, s, it) {
    b.open("div", `g:${it.place.column}:${it.place.index}`, `wboard-gap ${it.gap}`);
    b.on("mousemove", (e) => { this.pointed(s, e, [it.place]); });
    b.open("div", "clip", "wboard-clip");
    b.open("div", "ghost", "wboard-ghost");
    it.card.lines.forEach((e, i) => { entryView(b, `l${i}`, "wline", e); });
    b.close();
    b.close();
    b.close();
  }

  // A press (`e`) on card `card` of column `column`: the board takes the
  // focus; a card that cannot be dragged is selected at once, and the
  // plugin hears it; a draggable one is picked up, and is that click
  // when it is let go where it was pressed.
  /** method cardPress(s: WSpec, column: String, card: WCard, e: Ev) => Undefined */
  cardPress(s, column, card, e) {
    if (e.button !== 0) return;
    e.preventDefault();
    if (this.focus !== s.key) this.focusOn(s.key, true);
    else this.takeKeyboard();
    if (!card.draggable) { this.clickCard(s, column, card.key); return; }
    for (const at of this.locate(s, card.key)) {
      /** const m: Motion */
      const m = { board: s.key, card, source: { column, index: at.index }, lifted: false, over: [], target: [], closing: [], dropped: [], released: false };
      m.over = [m.source];
      this.motion = [m];
      /** const move: (DomEvent<El>) => Undefined */
      const move = (_m) => { this.settle(m, []); };
      /** const up: (DomEvent<El>) => Undefined */
      const up = (_u) => {
        window.removeEventListener("mousemove", move);
        window.removeEventListener("mouseup", up);
        this.release(s, m);
      };
      window.addEventListener("mousemove", move);
      window.addEventListener("mouseup", up);
    }
  }

  // Card `key` of column `column` clicked: selected, and the plugin hears
  // it.
  /** method clickCard(s: WSpec, column: String, key: String) => Undefined */
  clickCard(s, column, key) {
    if (!this.chooseCard(s, key)) return;
    this.emit(s.key, "select", { key, column });
    this.redraw();
  }

  // The pointer over `place` of board `s` (none: no place) while a card
  // is held there: settled here, so the page and the column under it do
  // not take it for another.
  /** method pointed(s: WSpec, e: Ev, place: Place[]) => Undefined */
  pointed(s, e, place) {
    for (const m of this.motion) {
      if (m.board !== s.key || m.released) continue;
      e.stopPropagation();
      this.settle(m, place);
    }
  }

  // Held card `m` over `place`: off its own place the first time, it is
  // lifted; lifted, the gap opens where it is over.
  /** method settle(m: Motion, place: Place[]) => Undefined */
  settle(m, place) {
    if (m.released) return;
    m.over = place;
    const off = place.some((p) => !samePlace(p, m.source));
    const lifted = !m.lifted && off;
    if (lifted) m.lifted = true;
    if (!m.lifted) return;
    if (this.retarget(m, place.filter((p) => !samePlace(p, m.source))) || lifted) this.redraw();
  }

  // The gap of `m` open at `to` (none: nowhere): the one open closes,
  // one closing there opens again. Whether it moved.
  /** method retarget(m: Motion, to: Place[]) => Boolean */
  retarget(m, to) {
    if (to.length === m.target.length && to.every((p, i) => samePlace(p, m.target[i]))) return false;
    for (const t of m.target) this.closeGap(m, t);
    m.closing = m.closing.filter((g) => !to.some((p) => samePlace(p, g.at)));
    m.target = to;
    return true;
  }

  // The gap of `m` at `at` closing: gone once it has.
  /** method closeGap(m: Motion, at: Place) => Undefined */
  closeGap(m, at) {
    if (m.closing.some((g) => samePlace(g.at, at))) return;
    this.slides += 1;
    const n = this.slides;
    m.closing.push({ at, n });
    setTimeout(() => {
      m.closing = m.closing.filter((g) => g.n !== n);
      this.settled(m);
      this.redraw();
    }, SLIDE);
  }

  // A motion with nothing left to show is over.
  /** method settled(m: Motion) => Undefined */
  settled(m) {
    if (m.released && m.closing.length === 0 && m.dropped.length === 0) this.motion = this.motion.filter((x) => x !== m);
  }

  // Held card `m` let go where the pointer is: back on its place before
  // it ever left, the click it was; on another place of the board, the
  // plugin hears `move`, the card is drawn there and is the selection,
  // and the gap it left closes; anywhere else it is back where it was.
  /** method release(s: WSpec, m: Motion) => Undefined */
  release(s, m) {
    if (m.released || s.kind !== "board") return;
    const click = !m.lifted && m.over.some((p) => samePlace(p, m.source));
    const to = m.over.filter((p) => !samePlace(p, m.source));
    if (to.length === 0) {
      this.retarget(m, []);
      m.lifted = false;
      m.released = true;
      this.settled(m);
      if (click) this.clickCard(s, m.source.column, m.card.key);
      this.redraw();
      return;
    }
    const at = to[0];
    m.released = true;
    m.lifted = false;
    for (const t of m.target) if (!samePlace(t, at)) this.closeGap(m, t);
    m.closing = m.closing.filter((g) => !samePlace(g.at, at));
    m.target = [];
    this.closeGap(m, m.source);
    m.dropped = [at];
    setTimeout(() => {
      m.dropped = [];
      this.settled(m);
      this.redraw();
    }, SETTLE);
    this.chooseCard(s, m.card.key);
    this.emit(s.key, "move", { key: m.card.key, from: m.source.column, to: at.column, index: at.index });
    this.redraw();
  }

  // ------------------------------------------------------------- keys

  // A key pressed in the panel (or given it by the page while it holds
  // the keyboard).
  /** method keydown(e: Ev) => Undefined */
  keydown(e) {
    if (["Control", "Shift", "Alt", "Meta"].includes(e.key)) return;
    e.stopPropagation();
    // What the key opens hangs under what the keyboard is on (a list's
    // or tree's selected row, else the focused control).
    this.opened({ x: e.activeLeft, y: e.activeTop + e.activeHeight });
    const { keyName, typed } = this.runtime.host;
    const ch = typed(e);
    const took = this.key(keyName(e), ch);
    // The page's focus not yet in the control the panel's focus moved to
    // (it goes there on the next draw): what the browser would type into
    // the control it is still in is typed into the panel's.
    if (took === "native" && this.focusNext) { e.preventDefault(); if (ch !== "") this.typed(ch); return; }
    if (took !== "native") e.preventDefault();
  }

  // A key pressed while the page's focus was elsewhere (the editor's),
  // given the panel shown: it takes the keyboard, and the key; a
  // character a field would take is typed into it.
  /** method given(k: String, ch: String) => Undefined */
  given(k, ch) {
    this.takeKeyboard();
    if (this.key(k, ch) === "native" && ch !== "") this.typed(ch);
  }

  // Key `k` (the character `ch` it types, "" for none) as the editor
  // routes a panel's: a chord's next key, its mode's shortcuts, the
  // focused control, the panel's own keys, its mode's other keys (a
  // chord's first held for the next), then its place's. "native": the
  // browser's own field takes it.
  /** method key(k: String, ch: String) => String */
  key(k, ch) {
    const { modeKeys } = this.runtime.host;
    const mode = modeKeys(this.holder.mode()).filter((x) => x.on.length === 0 || x.on.includes(this.focus));
    // A chord of the mode being typed takes its next key; one that ends
    // none is dropped, and the key goes on as any other.
    const held = this.chord;
    this.chord = "";
    if (held !== "" && this.chordKey(mode, `${held} ${k}`)) return "took";
    for (const m of mode.filter((x) => x.shortcut && x.key === k)) { m.run(); return "took"; }
    const took = this.controlKey(k, ch);
    if (took !== "pass") return took;
    if (this.panelKey(k)) return "took";
    if (this.chordKey(mode.filter((x) => !x.shortcut), k)) return "took";
    return this.runtime.unclaimed(this, k, ch !== "");
  }

  // Keys `seq` typed, against the mode's keys `mode`: the binding they
  // are run, or held for the next key when they begin a chord. Whether
  // they were either.
  /** method chordKey(mode: ModeKey[], seq: String) => Boolean */
  chordKey(mode, seq) {
    for (const m of mode.filter((x) => x.key === seq)) { m.run(); return true; }
    if (!mode.some((x) => x.key.startsWith(`${seq} `))) return false;
    this.chord = seq;
    return true;
  }

  // Text `t` typed into the focused field at its caret.
  /** method typed(t: String) => Undefined */
  typed(t) {
    for (const s of this.find(this.focus)) {
      if (s.kind === "number") {
        // Only a number's characters are typed into it (`Number::on_text`).
        const typed = [...t].filter(isNumberChar).join("");
        if (typed === "") continue;
        const n = this.numberOf(s);
        const d = n.draft;
        if (d === null) this.beginNumber(s, typed);
        else if (n.all) { n.draft = typed; n.caret = typed.length; n.all = false; }
        else { n.draft = d.slice(0, n.caret) + typed + d.slice(n.caret); n.caret += typed.length; }
        this.redraw();
        continue;
      }
      if (s.kind !== "text" || s.readOnly) continue;
      const f = this.fields.get(s.key) ?? { value: s.value, cursor: byteLen(s.value) };
      const at = byteToIdx(f.value, f.cursor);
      this.edited(s.key, f.value.slice(0, at) + t + f.value.slice(at), at + t.length);
      this.redraw();
    }
  }

  // An editing key a plugin sent (`widgetCommand`'s `key`, or
  // `textInputKey`) to the focused field, made as the editor's field makes
  // it (fresh-editor-core text_edit: a character, a Unicode scalar value,
  // at a time): Backspace, Delete, Space, and in a multi-line field Enter,
  // edit; Left, Right, Home and End (a line's, in a multi-line field) move
  // the caret. The user's own keys are the browser field's. Whether it was
  // one of these keys: the others the editor's field takes (a selection,
  // a word's move, undo) are not made here yet (the conformance suite's
  // `DIVERGES`). A markdown document takes none, as in the editor.
  /** method keyEdit(k: String) => Boolean */
  keyEdit(k) {
    for (const s of this.find(this.focus)) {
      if (s.kind === "number") {
        // A number's draft, as a single-line field edits it: its
        // characters are ASCII, one UTF-16 unit each. A selection (all of
        // it) is what Backspace and Delete delete, and a move collapses.
        const n = this.numberOf(s);
        const d = n.draft;
        if (d === null) return false;
        const all = n.all;
        n.all = false;
        if (k === "Backspace" || k === "Delete") {
          if (all) { n.draft = ""; n.caret = 0; }
          else if (k === "Backspace" && n.caret > 0) { n.draft = d.slice(0, n.caret - 1) + d.slice(n.caret); n.caret -= 1; }
          else if (k === "Delete") n.draft = d.slice(0, n.caret) + d.slice(n.caret + 1);
        } else if (k === "Left") n.caret = all ? 0 : Math.max(0, n.caret - 1);
        else if (k === "Right") n.caret = all ? d.length : Math.min(d.length, n.caret + 1);
        else if (k === "Home") n.caret = 0;
        else if (k === "End") n.caret = d.length;
        else { n.all = all; return false; }
        this.redraw();
        return true;
      }
      if (s.kind !== "text" || s.readOnly || s.markdown) continue;
      const f = this.fields.get(s.key) ?? { value: s.value, cursor: byteLen(s.value) };
      const v = f.value;
      const at = byteToIdx(v, f.cursor);
      const multi = s.rows > 1 || s.maxRows > 1;
      // Where the caret's line starts and ends (the value's, single-line).
      const lineStart = multi ? v.lastIndexOf("\n", at - 1) + 1 : 0;
      const lineEnd = multi && v.indexOf("\n", at) >= 0 ? v.indexOf("\n", at) : v.length;
      // The UTF-16 index a character before or after `i` starts at.
      const before = (i) => (i >= 2 && /[\uDC00-\uDFFF]/.test(v[i - 1]) && /[\uD800-\uDBFF]/.test(v[i - 2]) ? i - 2 : Math.max(0, i - 1));
      const after = (i) => (i < v.length && /[\uD800-\uDBFF]/.test(v[i]) && /[\uDC00-\uDFFF]/.test(v[i + 1] ?? "") ? i + 2 : Math.min(v.length, i + 1));
      let value = v, caret = at;
      if (k === "Backspace") { caret = before(at); value = v.slice(0, caret) + v.slice(at); }
      else if (k === "Delete") value = v.slice(0, at) + v.slice(after(at));
      else if (k === "Left") caret = before(at);
      else if (k === "Right") caret = after(at);
      else if (k === "Home") caret = lineStart;
      else if (k === "End") caret = lineEnd;
      else if (k === "Space" || (k === "Enter" && multi)) {
        const t = k === "Space" ? " " : "\n";
        value = v.slice(0, at) + t + v.slice(at);
        caret = at + 1;
      } else return false;
      // A move that moved nothing is no change; a caret move is one (the
      // editor tells its plugin where the caret is).
      if (value !== v || caret !== at) this.edited(s.key, value, caret);
      this.redraw();
      return true;
    }
    return false;
  }

  // Key `k` (typing `ch`) to the focused control: "took" it, left it to
  // the browser's own field ("native"), or "pass".
  /** method controlKey(k: String, ch: String) => String */
  controlKey(k, ch) {
    for (const s of this.find(this.focus)) {
      if (s.kind === "button") {
        if (k !== "Enter" && k !== "Space") return "pass";
        if (!s.disabled) this.emit(s.key, "activate", {});
        return "took";
      }
      if (s.kind === "toggle") {
        if ((k !== "Enter" && k !== "Space") || s.disabled) return "pass";
        this.emit(s.key, "toggle", { checked: !s.checked });
        return "took";
      }
      if (s.kind === "radio") {
        const n = s.options.length, at = this.choice.get(s.key) ?? s.selectedIndex;
        if (n === 0) return "pass";
        if (k === "Left" || k === "Right") this.choose(s.key, s.options, (at + (k === "Right" ? 1 : -1) + n) % n);
        else if (k === "Home") this.choose(s.key, s.options, 0);
        else if (k === "End") this.choose(s.key, s.options, n - 1);
        else return "pass";
        return "took";
      }
      if (s.kind === "dropdown") return this.dropdownKey(k, ch, s.key, s.options);
      if (s.kind === "number") return this.numberKey(k, ch, s);
      if (s.kind === "dualList") return this.dualKey(k, s);
      // A focused picture is scrolled by the keys that scroll what it is in.
      if (s.kind === "image") return ["Up", "Down", "PageUp", "PageDown", "Home", "End"].includes(k) ? "native" : "pass";
      if (s.kind === "text") return this.fieldKey(k, ch, s);
      if (s.kind === "list") return this.listKey(k, s);
      if (s.kind === "tree") return this.treeKey(k, s);
      if (s.kind === "board") return this.boardKey(k, s);
    }
    return "pass";
  }

  // A key to dropdown `key`: closed, ←/→ cycle its choice and Enter,
  // Space or Alt+↓ open it; open, the arrows, PgUp/PgDn, Home/End and
  // typing move its highlight, Enter, Space or Alt+↑ choose it and close,
  // Tab and Shift+Tab choose it and pass on, Esc closes it.
  /** method dropdownKey(k: String, ch: String, key: String, options: String[]) => String */
  dropdownKey(k, ch, key, options) {
    const n = options.length;
    if (this.open !== key) {
      const at = this.choice.get(key) ?? -1;
      if ((k === "Left" || k === "Right") && n > 0) {
        this.choose(key, options, at < 0 ? (k === "Right" ? 0 : n - 1) : (at + (k === "Right" ? 1 : -1) + n) % n);
        return "took";
      }
      if (k === "Enter" || k === "Space" || k === "M-Down") { this.setOpen(key, true); return "took"; }
      return "pass";
    }
    const page = Math.max(1, Math.min(n, 8) - 1);
    const to = (i) => { this.highlight = clamp(i, 0, n - 1); this.redraw(); return "took"; };
    if (k === "Up" || k === "Down") return to(this.highlight + (k === "Down" ? 1 : -1));
    if (k === "PageUp" || k === "PageDown") return to(this.highlight + (k === "PageDown" ? page : -page));
    if (k === "Home") return to(0);
    if (k === "End") return to(n - 1);
    if (k === "Enter" || k === "Space" || k === "M-Up") { this.choose(key, options, this.highlight); this.setOpen(key, false); return "took"; }
    if (k === "Tab" || k === "S-Tab") { this.choose(key, options, this.highlight); this.setOpen(key, false); return "pass"; }
    if (k === "Esc") { this.setOpen(key, false); return "took"; }
    if (k === "Left" || k === "Right") return "took";
    if (ch !== "" && n > 0) {
      const t = ch.toLowerCase();
      for (let d = 1; d <= n; d++) {
        const i = (this.highlight + d) % n;
        if (options[i].toLowerCase().startsWith(t)) return to(i);
      }
      return "took";
    }
    return "pass";
  }

  // A key to field `s`: its completions' while they show (↑/↓ move in
  // them, Enter or Tab take the one moved to or dismiss them, Esc
  // dismisses them); a combo's ↓ asks for them; the keys a field edits
  // with are the browser's field's; the rest pass.
  /** method fieldKey(k: String, ch: String, s: WSpec) => String */
  fieldKey(k, ch, s) {
    if (s.kind !== "text") return "pass";
    const key = s.key;
    const cs = this.completions.get(key);
    if (cs !== undefined) {
      const n = cs.items.length;
      if (k === "Up" || k === "Down" || k === "PageUp" || k === "PageDown") {
        const step = k === "Down" ? 1 : k === "Up" ? -1 : k === "PageDown" ? 5 : -5;
        cs.sel = cs.navigated ? clamp(cs.sel + step, 0, n - 1) : clamp(cs.sel, 0, n - 1);
        cs.navigated = true;
        this.redraw();
        return "took";
      }
      if (k === "Enter" || k === "Tab") {
        if (cs.navigated) { this.accept(key, cs.sel); return "took"; }
        this.completions.delete(key);
        this.emit(key, "completion_dismiss", {});
        this.redraw();
        return "pass";
      }
      if (k === "Esc") {
        this.completions.delete(key);
        this.emit(key, "completion_dismiss", {});
        this.redraw();
        return "took";
      }
    }
    if (s.markdown) return PROSE_KEYS.has(k) ? "native" : "pass";
    const multi = s.rows > 1 || s.maxRows > 1;
    if (s.combo && !multi && (k === "Down" || k === "M-Down")) { this.emit(key, "completion_request", {}); return "took"; }
    if (multi && AREA_KEYS.has(k)) return "native";
    if (FIELD_KEYS.has(k) || ch !== "") return "native";
    return "pass";
  }

  // A key to list `s`: ↑/↓, PgUp/PgDn, Home/End move its selection (the
  // plugin hears a move that changed it); Enter and Space activate it.
  /** method listKey(k: String, s: WSpec) => String */
  listKey(k, s) {
    if (s.kind !== "list") return "pass";
    const n = s.itemSpecs.length > 0 ? s.itemSpecs.length : s.items.length;
    if (n === 0) return "pass";
    const sel = clamp(this.sel.get(s.key) ?? -1, -1, n - 1);
    const page = Math.max(1, (s.visibleRows > 0 ? s.visibleRows : 10) - 1);
    const to = (i) => { this.moveList(s, i); return "took"; };
    if (k === "Up" || k === "Down") return to(sel < 0 ? 0 : sel + (k === "Down" ? 1 : -1));
    if (k === "PageUp" || k === "PageDown") return to(sel < 0 ? 0 : sel + (k === "PageDown" ? page : -page));
    if (k === "Home") return to(0);
    if (k === "End") return to(n - 1);
    if ((k === "Enter" || k === "Space") && sel >= 0) { this.emit(s.key, "activate", { index: sel, key: s.itemKeys.at(sel) ?? String(sel) }); return "took"; }
    return "pass";
  }

  // List `s`'s selection moved to `i` (clamped): heard when it changed.
  /** method moveList(s: WSpec, i: Number) => Undefined */
  moveList(s, i) {
    if (s.kind !== "list") return;
    const n = s.itemSpecs.length > 0 ? s.itemSpecs.length : s.items.length;
    const to = clamp(i, 0, n - 1), was = this.sel.get(s.key) ?? -1;
    this.sel.set(s.key, to);
    this.touched.add(s.key);
    this.reveal = s.key;
    if (to !== was) this.emit(s.key, "select", { index: to, key: s.itemKeys.at(to) ?? String(to) });
    this.redraw();
  }

  // A key to tree `s`: ↑/↓, PgUp/PgDn, Home/End move among its rows
  // shown (the plugin hears each); → unfolds a folded parent, ← folds an
  // unfolded one or goes to the parent; Enter activates the row, Space
  // flips its box in a checkable tree, else activates it (said so).
  /** method treeKey(k: String, s: WSpec) => String */
  treeKey(k, s) {
    if (s.kind !== "tree") return "pass";
    const rows = this.treeRows(s).map((r) => r.index);
    if (rows.length === 0) return "pass";
    const sel = this.sel.get(s.key) ?? -1;
    const at = rows.indexOf(sel);
    const keyOf = (i) => s.itemKeys.at(i) ?? String(i);
    const to = (j) => {
      const i = rows[clamp(j, 0, rows.length - 1)];
      this.sel.set(s.key, i);
      this.touched.add(s.key);
      this.reveal = s.key;
      this.emit(s.key, "select", { index: i, key: keyOf(i) });
      this.redraw();
      return "took";
    };
    const page = Math.max(1, (s.visibleRows > 0 ? s.visibleRows : 10) - 1);
    if (k === "Down") return to(at < 0 ? 0 : at + 1);
    if (k === "Up") return to(at < 0 ? rows.length - 1 : at - 1);
    if (k === "PageDown") return to(at < 0 ? 0 : at + page);
    if (k === "PageUp") return to(at < 0 ? 0 : at - page);
    if (k === "Home") return to(0);
    if (k === "End") return to(rows.length - 1);
    if (sel < 0) return "pass";
    const node = s.nodes[sel];
    const open = (this.expanded.get(s.key) ?? new Set()).has(keyOf(sel));
    if (k === "Right") {
      if (!node.hasChildren || open) return "pass";
      this.setExpanded(s, keyOf(sel), true);
      this.emit(s.key, "expand", { index: sel, key: keyOf(sel), expanded: true });
      return "took";
    }
    if (k === "Left") {
      if (node.hasChildren && open) {
        this.setExpanded(s, keyOf(sel), false);
        this.emit(s.key, "expand", { index: sel, key: keyOf(sel), expanded: false });
        return "took";
      }
      for (let p = sel - 1; p >= 0; p--) if (s.nodes[p].depth < node.depth) return to(rows.indexOf(p));
      return "pass";
    }
    if (k === "Enter") { this.emit(s.key, "activate", { index: sel, key: keyOf(sel) }); return "took"; }
    if (k === "Space") {
      const checked = node.checked;
      if (s.checkable && checked !== null) this.emit(s.key, "toggle", { index: sel, key: keyOf(sel), checked: !checked });
      else this.emit(s.key, "activate", { index: sel, key: keyOf(sel), via: "space" });
      return "took";
    }
    return "pass";
  }

  // A key the focused control passed, as the panel takes it: Tab and
  // Shift+Tab round its controls; in a field, ↑/↓ drive the list it
  // picks from (into the tree it picks from) and Enter activates its
  // selection, else goes on; another arrow moves the focus that way.
  /** method panelKey(k: String) => Boolean */
  panelKey(k) {
    if (k === "Tab" || k === "S-Tab") { this.advance(k === "Tab" ? 1 : -1, true); return true; }
    const inField = this.find(this.focus).some((s) => s.kind === "text");
    if (inField && (k === "Up" || k === "Down")) {
      for (const t of this.picker()) {
        if (t.kind === "list") this.moveList(t, (this.sel.get(t.key) ?? -1) + (k === "Down" ? 1 : -1));
        else this.focusOn(t.key, true);
        return true;
      }
    }
    if (inField && k === "Enter") {
      for (const t of this.picker()) {
        const i = this.sel.get(t.key) ?? -1;
        if (i >= 0 && (t.kind === "list" || t.kind === "tree")) this.emit(t.key, "activate", { index: i, key: t.itemKeys.at(i) ?? String(i) });
        return true;
      }
      this.advance(1, true);
      return true;
    }
    // (From no control there is no way to go.)
    if (this.focus === "") return false;
    if (k === "Up" || k === "Left") { this.advance(-1, false); return true; }
    if (k === "Down" || k === "Right") { this.advance(1, false); return true; }
    return false;
  }
}

// Every native widget panel of the page's plugins.
export class WidgetRuntime {
  /** method constructor(host: RuntimeHost) => Undefined */
  constructor(host) {
    this.host = host;
    // "plugin\0id" -> its panel.
    /** this.panels: Map<String, PluginPanel> */
    this.panels = new Map();
    // The panel holding the keyboard (none: the editor, or another part of
    // the page, has it): at most one, so one taking it takes it from
    // another.
    /** this.owner: PluginPanel[] */
    this.owner = [];
    // What a popup a plugin opens now hangs from: the panel the user
    // last acted in ("plugin\0id") and where on the page (the window's
    // px): under the control or row pressed, or the keyboard is on, at
    // the pointer of a context click.
    /** this.opener: Opener */
    this.opener = { panel: "", at: { x: 0, y: 0 } };
  }

  // The user acted in panel `panel` at `at`: what a popup opened now
  // hangs from.
  /** method openedFrom(panel: String, at: Point) => Undefined */
  openedFrom(panel, at) { this.opener = { panel, at }; }

  // The panel holding the keyboard (a list of at most one).
  /** method keyboardOwner() => PluginPanel[] */
  keyboardOwner() { return this.owner; }
  // Panel `p` took the keyboard: the one that held it gives it up.
  /** method own(p: PluginPanel) => Undefined */
  own(p) {
    const was = this.owner.filter((x) => x !== p);
    this.owner = [p];
    for (const x of was) x.keyboard(false, {});
  }
  // Panel `p` gave the keyboard up.
  /** method disown(p: PluginPanel) => Undefined */
  disown(p) { this.owner = this.owner.filter((x) => x !== p); }
  // Another part of the page (the editor, a terminal, or panel among
  // `keep`) takes the keyboard: the panel holding it, if not among
  // `keep`, gives it up.
  /** method release(keep: PluginPanel[]) => Undefined */
  release(keep) { for (const x of this.owner.filter((y) => !keep.includes(y))) x.keyboard(false, {}); }

  // Plugin `plugin`'s panel `id` (a list of at most one).
  /** method get(plugin: String, id: Number) => PluginPanel[] */
  get(plugin, id) { const p = this.panels.get(`${plugin}\0${id}`); return p === undefined ? [] : [p]; }

  // The panel mounted into buffer `id` (a list of at most one).
  /** method ofBuffer(id: Number) => PluginPanel[] */
  ofBuffer(id) { return [...this.panels.values()].filter((p) => p.holder.bufferId === id).slice(0, 1); }

  // Plugin value `v` as a spec (refused: a kind not drawn here, a field
  // of the wrong type).
  /** method spec(v: PluginValue) => WSpec */
  spec(v) { return specOf({ entries: this.host.entries }, v); }

  // A new panel (one of the same id goes first).
  /** method mount(
   *   plugin: String,
   *   id: Number,
   *   holder: PanelHolder,
   *   v: PluginValue,
   * ) => PluginPanel */
  mount(plugin, id, holder, v) {
    const spec = this.spec(v);
    for (const old of this.get(plugin, id)) this.unmount(old);
    const p = new PluginPanel(this, plugin, id, holder, spec);
    // Its state as its spec says; its focus on its first control.
    p.seed(spec);
    p.refocus();
    this.panels.set(`${plugin}\0${id}`, p);
    return p;
  }

  /** method unmount(p: PluginPanel) => Undefined */
  unmount(p) {
    if (this.panels.get(`${p.plugin}\0${p.id}`) === p) this.panels.delete(`${p.plugin}\0${p.id}`);
    p.gone = true;
    p.drawn.clear();
    p.marks = [];
  }

  // The page's focus left panel `p` (a press elsewhere, another panel
  // taking it): it gives up the keyboard.
  /** method left(p: PluginPanel) => Undefined */
  left(p) {
    if (!p.active || p.gone) return;
    p.keyboard(false, {});
  }

  // Key `k` that panel `p` and its mode left (`typed`: a character),
  // as the panel's place has it: Esc cancels a dialog (the plugin hears
  // it on the focused control) and blurs the dock and a section; a dialog
  // keeps every other key; the dock and a section give up the keyboard
  // with a chord or a named key, which goes to the editor; a prompt's
  // toolbar gives it back to the prompt with Esc and keeps any other; a
  // pane keeps a character and gives another key to the editor, but a
  // page's scrolling keys are the browser's, which scrolls it as it
  // scrolls any page. "native": the browser takes the key; "took": it
  // goes no further.
  /** method unclaimed(p: PluginPanel, k: String, typed: Boolean) => String */
  unclaimed(p, k, typed) {
    const { editorKey } = this.host;
    const place = p.holder.place();
    if (place === "modal" || place === "popup") {
      if (k !== "Esc") return "took";
      p.emit(p.focus, "cancel", {});
      p.holder.cancelled();
      return "took";
    }
    if (place === "toolbar") {
      if (k === "Esc") { p.keyboard(false, {}); p.holder.blurred(); }
      return "took";
    }
    if (place === "dock" || place === "section") {
      if (k === "Esc") { p.keyboard(false, {}); p.holder.blurred(); return "took"; }
      if (typed) return "took";
      p.keyboard(false, { passed_on: true });
      p.holder.blurred();
      editorKey(k);
      return "took";
    }
    if (p.holder.page && PAGE_SCROLL_KEYS.includes(k)) return "native";
    // A character is the panel's; another key nothing in it binds is the
    // editor's.
    if (!typed) editorKey(k);
    return "took";
  }

  // Toggle `key` of panel `p` flipped as a press on it flips it
  // (`toggleOverlayToolbarWidget`): the plugin hears it, and sends the
  // spec again with its new state.
  /** method toggleKey(p: PluginPanel, key: String) => Undefined */
  toggleKey(p, key) {
    for (const s of p.find(key)) if (s.kind === "toggle" && !s.disabled) p.emit(key, "toggle", { checked: !s.checked });
  }

  // Mutation `v` (`widgetMutate`) on panel `p`.
  /** method mutate(p: PluginPanel, v: PluginValue) => Undefined */
  mutate(p, v) {
    const m = mutationOf(v);
    const key = m.key;
    if (m.kind === "setFocusKey") {
      // Unheard, as the editor writes it. The page's focus goes there if
      // the panel has the keyboard, or is about to (a panel just mounted).
      // A key naming no control that takes the focus (a disabled one, or
      // none) is clamped as the editor clamps it: to the first that does
      // (shared-plugin-code-design.md §12).
      const was = p.focus;
      p.focus = key;
      p.refocus();
      if (p.focus !== was) p.cancelNumber(was);
      p.focusNext = p.focusNext || p.active;
      p.redraw();
      return;
    }
    if (m.kind === "setSelectedIndex") {
      p.sel.set(key, m.index);
      p.reveal = key;
    } else if (m.kind === "setSelectedKey") {
      // A board's card, or a list's or tree's item, by its key.
      for (const s of p.find(key)) {
        if (s.kind === "board") p.chooseCard(s, m.item);
        else if (s.kind === "list" || s.kind === "tree") { const i = s.itemKeys.indexOf(m.item); if (i >= 0) p.sel.set(key, i); }
      }
      p.reveal = key;
    } else if (m.kind === "setChecked") {
      // A toggle's state is its spec's, written there as the editor
      // writes it; so are a tree's boxes and a raw widget's rows.
      p.rewrite(key, (s) => (s.kind === "toggle" ? { ...s, checked: m.checked } : s));
    } else if (m.kind === "setCheckedKeys") {
      p.rewrite(key, (s) => (s.kind === "tree" ? { ...s, nodes: s.nodes.map((n, i) => (n.checked !== null && m.keys.includes(s.itemKeys.at(i) ?? String(i)) ? boxed(n, m.checked) : n)) } : s));
    } else if (m.kind === "setTitle") {
      p.rewrite(key, (s) => (s.kind === "divider" ? { ...s, title: m.title } : s));
    } else if (m.kind === "setRawEntries") {
      const entries = this.host.entries(m.entries);
      p.rewrite(key, (s) => (s.kind === "raw" ? { ...s, entries } : s));
    } else if (m.kind === "setValue") {
      p.fields.set(key, { value: m.value, cursor: m.cursor < 0 ? byteLen(m.value) : Math.min(m.cursor, byteLen(m.value)) });
    } else if (m.kind === "setNumber") {
      // Clamped to the spec's bounds; any edit closed: the value it names
      // is the value now (`number::set_value_state`).
      for (const s of p.find(key)) if (s.kind === "number") p.numbers.set(key, { value: clampNumber(m.number, s.min, s.max), draft: null, caret: 0, all: false });
    } else if (m.kind === "setDualIncluded") {
      // Values the spec has no option for dropped, the cursors and the
      // active column kept (`dual_list::set_included_state`).
      for (const s of p.find(key)) {
        if (s.kind !== "dualList") continue;
        const d = p.dualOf(s);
        p.duals.set(key, { ...d, included: sanitized(s, m.items) });
      }
    } else if (m.kind === "setDropdown") {
      for (const s of p.find(key)) if (s.kind === "dropdown") p.choice.set(key, clamp(m.index, s.placeholder !== "" ? -1 : 0, s.options.length - 1));
      if (p.open === key) p.highlight = Math.max(0, p.choice.get(key) ?? 0);
    } else if (m.kind === "appendTreeNodes") {
      // More of a tree's nodes (results as they come), after the ones it has.
      const nodes = m.nodes.map((n) => nodeOf({ entries: this.host.entries }, n));
      p.rewrite(key, (s) => (s.kind === "tree" ? { ...s, nodes: [...s.nodes, ...nodes], itemKeys: [...s.itemKeys, ...m.newKeys] } : s));
    } else if (m.kind === "setExpandedKeys") {
      p.expanded.set(key, new Set(m.keys));
    } else if (m.kind === "setCompletions") {
      if (m.items.length === 0) p.completions.delete(key);
      else p.completions.set(key, { items: m.items, sel: 0, navigated: false });
    } else if (m.kind === "previewTreeMove") {
      p.moving.set(key, m.source);
    } else if (m.kind === "endTreeMovePreview") {
      const source = p.moving.get(key);
      p.moving.delete(key);
      if (m.commit && source !== undefined) p.emit(key, "movepreviewend", { key: source });
    } else throw new Error(`widgetMutate: "${m.kind}" is not a mutation this client makes`);
    p.touched.add(key);
    p.redraw();
  }

  // Action `v` (`widgetCommand`) on panel `p`: as the editor takes it.
  /** method command(p: PluginPanel, v: PluginValue) => Undefined */
  command(p, v) {
    const a = actionOf(v);
    if (a.kind === "focusAdvance") { p.advance(a.delta, true); return; }
    if (a.kind === "activate") {
      for (const s of p.find(p.focus)) {
        if (s.kind === "button" && !s.disabled) p.emit(s.key, "activate", {});
        else if (s.kind === "toggle" && !s.disabled) p.emit(s.key, "toggle", { checked: !s.checked });
      }
      return;
    }
    if (a.kind === "selectMove") {
      for (const s of p.find(p.focus)) if (s.kind === "list") p.moveList(s, (p.sel.get(s.key) ?? -1) + a.delta);
      return;
    }
    if (a.kind === "textInputChar") { p.typed(a.text); return; }
    // An editing key to the focused field, by its name ("Backspace").
    if (a.kind === "textInputKey") { p.keyEdit(pageKeyOf(a.key)); return; }
    // A key to the panel's controls, as a press of it is (not to its
    // mode: the mode's binding is what sends it).
    if (a.kind === "key") {
      const k = pageKeyOf(a.key);
      const done = p.controlKey(k, "");
      // A key the browser's own field would edit with: no browser event
      // carries one a plugin sent, so the edit is made here, as the
      // editor's field makes it.
      if (done === "native") p.keyEdit(k);
      else if (done === "pass") p.panelKey(k);
      return;
    }
    throw new Error(`widgetCommand: "${a.kind}" is not an action this client takes`);
  }
}

// A mutation (`WidgetMutation`) as the runtime takes it: its kind, the
// widget it is for, and what it sets.
/** type Mutation = {
 *   kind: String,
 *   key: String,
 *   index: Number,
 *   item: String,
 *   value: String,
 *   cursor: Number,
 *   keys: String[],
 *   items: String[],
 *   source: String,
 *   commit: Boolean,
 *   checked: Boolean,
 *   entries: PluginValue[],
 *   title: String,
 *   nodes: PluginValue[],
 *   newKeys: String[],
 *   number: Number,
 * } */
/** function mutationOf(v: PluginValue) => Mutation */
function mutationOf(v) {
  const o = objectOf(v, "widgetMutate: the mutation");
  /** const str: (String) => String */
  const str = (k) => {
    const x = o[k];
    if (x === undefined) return "";
    const w = viewOf(x);
    return w.kind === "string" ? w.value : "";
  };
  /** const num: (String, Number) => Number */
  const num = (k, d) => {
    const x = o[k];
    if (x === undefined) return d;
    const w = viewOf(x);
    return w.kind === "number" ? w.value : d;
  };
  /** const strs: (String) => String[] */
  const strs = (k) => {
    const x = o[k];
    if (x === undefined) return [];
    const w = viewOf(x);
    if (w.kind !== "list") return [];
    return w.items.flatMap((x) => { const y = viewOf(x); return y.kind === "string" ? [y.value] : []; });
  };
  const commit = o.commit, checked = o.checked, entries = o.entries, newNodes = o.newNodes;
  const c = commit === undefined ? null : viewOf(commit);
  const ch = checked === undefined ? null : viewOf(checked);
  const es = entries === undefined ? null : viewOf(entries);
  const ns = newNodes === undefined ? null : viewOf(newNodes);
  return {
    kind: str("kind"), key: str("widgetKey"), index: num("index", -1), item: str("key"), value: str("value"), cursor: num("cursorByte", -1),
    keys: strs("keys"), items: strs("items").length > 0 ? strs("items") : strs("included"), source: str("sourceKey"), commit: c !== null && c.kind === "boolean" && c.value,
    checked: ch !== null && ch.kind === "boolean" && ch.value, entries: es !== null && es.kind === "list" ? es.items : [],
    title: str("title"), nodes: ns !== null && ns.kind === "list" ? ns.items : [], newKeys: strs("newItemKeys"),
    number: num("value", 0),
  };
}

// An action (`WidgetAction`): its kind, its step, its text and its key.
/** function actionOf(v: PluginValue) => {kind: String, delta: Number, text: String, key: String} */
function actionOf(v) {
  const o = objectOf(v, "widgetCommand: the action");
  const kind = o.kind, delta = o.delta, text = o.text, key = o.key;
  const k = kind === undefined ? null : viewOf(kind), d = delta === undefined ? null : viewOf(delta), t = text === undefined ? null : viewOf(text);
  const n = key === undefined ? null : viewOf(key);
  return {
    kind: k !== null && k.kind === "string" ? k.value : "",
    delta: d !== null && d.kind === "number" ? d.value : 1,
    text: t !== null && t.kind === "string" ? t.value : "",
    key: n !== null && n.kind === "string" ? n.value : "",
  };
}

// A dual list's move (`dual_list::DualOp`): "column", Included (`included`)
// or Available made the one the keys drive; "cursor", its cursor moved by
// `delta`; "across", the cursor's item moved to the other column;
// "carry", the cursor's item carried into Included (`included`) or back,
// the cursor following it; "reorder", the chosen item moved by `delta`;
// "point", a press on row `delta` of a column (`included`): the cursor
// there, no change.
/** type DualOp = {kind: String, included: Boolean, delta: Number} */

// `values` with those dual list `s` has no option for left out.
/** function sanitized(s: WSpec, values: String[]) => String[] */
function sanitized(s, values) {
  if (s.kind !== "dualList") return values;
  return values.filter((v) => s.options.some((o) => o.value === v));
}

// Dual list `s`'s Available column, given `included`: its options neither
// included nor excluded, in order.
/** function availableOf(s: WSpec, included: String[]) => String[] */
function availableOf(s, included) {
  if (s.kind !== "dualList") return [];
  return s.options.map((o) => o.value).filter((v) => !included.includes(v) && !s.excluded.includes(v));
}

// What value `v` of dual list `s` says (its value, for none).
/** function labelOf(s: WSpec, v: String) => String */
function labelOf(s, v) {
  if (s.kind !== "dualList") return v;
  return s.options.find((o) => o.value === v)?.label ?? v;
}

// Dual list `s`'s state `d` after `op`, as `dual_list::apply_op` (and,
// for a press, `pointer_focus_cell`) make it: the included set
// sanitized and the cursors held to their columns first.
/** function dualApplied(s: WSpec, d: DualState, op: DualOp) => DualState */
function dualApplied(s, d, op) {
  let included = sanitized(s, d.included);
  let available = availableOf(s, included);
  /** const hold: (Number, Number) => Number */
  const hold = (c, n) => (n === 0 ? 0 : Math.min(c, n - 1));
  let active = d.active, avail = hold(d.avail, available.length), incl = hold(d.incl, included.length);
  if (op.kind === "point") {
    if (op.included) { if (op.delta < included.length) incl = op.delta; }
    else if (op.delta < available.length) avail = op.delta;
    active = op.included;
  } else if (op.kind === "column") active = op.included;
  else if (op.kind === "cursor") {
    if (active) incl = included.length === 0 ? 0 : clamp(incl + op.delta, 0, included.length - 1);
    else avail = available.length === 0 ? 0 : clamp(avail + op.delta, 0, available.length - 1);
  } else if (op.kind === "across") {
    if (active) {
      if (incl < included.length) {
        included = included.filter((_v, i) => i !== incl);
        incl = hold(incl, included.length);
      }
    } else if (avail < available.length) {
      included = [...included, available[avail]];
      available = availableOf(s, included);
      avail = hold(avail, available.length);
    }
  } else if (op.kind === "carry") {
    if (op.included && !active) {
      if (avail < available.length) {
        included = [...included, available[avail]];
        active = true;
        incl = included.length - 1;
      }
    } else if (!op.included && active && incl < included.length) {
      const value = included[incl];
      included = included.filter((_v, i) => i !== incl);
      available = availableOf(s, included);
      active = false;
      avail = Math.max(0, available.indexOf(value));
      incl = hold(incl, included.length);
    }
  } else if (op.kind === "reorder") {
    const to = incl + op.delta;
    if (active && included.length > 0 && to >= 0 && to < included.length) {
      const moved = [...included];
      moved[incl] = included[to];
      moved[to] = included[incl];
      included = moved;
      incl = to;
    }
  }
  return { included, active, avail, incl };
}

// A key as `key()` of plugins/lib/widgets.ts names it, as the page names
// its press: either form the editor reads (fresh-editor-core
// `Key::parse`), "Shift+Tab" or "S-Tab", "Ctrl+Shift+Left" or
// "C-S-Left", any case and order, to "S-Tab", "C-S-Left" (modifiers as
// the page orders them: C-, M-, S-). A capital letter is shifted, as the
// editor reads it ("Ctrl+Z" is "C-S-z").
const KEY_PREFIXES = [["shift+", "S"], ["ctrl+", "C"], ["alt+", "M"], ["c-", "C"], ["m-", "M"], ["a-", "M"], ["s-", "S"]];
const KEY_NAMES = new Map([
  ["left", "Left"], ["right", "Right"], ["up", "Up"], ["down", "Down"], ["home", "Home"], ["end", "End"],
  ["pageup", "PageUp"], ["pagedown", "PageDown"], ["enter", "Enter"], ["ret", "Enter"], ["return", "Enter"], ["tab", "Tab"],
  ["backspace", "Backspace"], ["delete", "Delete"], ["del", "Delete"], ["insert", "Insert"],
  ["escape", "Esc"], ["esc", "Esc"], ["space", "Space"],
]);
/** function pageKeyOf(name: String) => String */
function pageKeyOf(name) {
  /** const mods: Set<String> */
  const mods = new Set();
  let rest = name;
  for (let peeled = true; peeled;) {
    peeled = false;
    for (const [p, m] of KEY_PREFIXES) {
      if (rest.length > p.length && rest.slice(0, p.length).toLowerCase() === p) {
        mods.add(m);
        rest = rest.slice(p.length);
        peeled = true;
        break;
      }
    }
  }
  if (rest === "") throw new Error(`widgetCommand: "${name}" is not a key`);
  const lower = rest.toLowerCase();
  let base = KEY_NAMES.get(lower) ?? rest;
  if (lower === "backtab") { base = "Tab"; mods.add("S"); }
  const fkey = /^f(\d+)$/.exec(lower);
  if (fkey !== null) base = `F${fkey[1]}`;
  if (/^[A-Z]$/.test(base)) { base = base.toLowerCase(); mods.add("S"); }
  return (mods.has("C") ? "C-" : "") + (mods.has("M") ? "M-" : "") + (mods.has("S") ? "S-" : "") + base;
}

/** function objectOf(v: PluginValue, what: String) => Dict<PluginValue> */
function objectOf(v, what) {
  const w = viewOf(v);
  if (w.kind !== "object") throw new Error(`${what} is not an object`);
  return w.fields;
}
