// Menus: the one component every menu is made of — the menu bar's menus
// and their submenus, and the context menus (the explorer's, a tab's, the
// editor's). Its rows, highlight, keyboard, submenus, placement and closing
// live here once.
//
// An item is a MenuItem (types/fresh.d.js), made by `action`, `actionOf`,
// `submenu` or SEPARATOR: an action's `checked` (true or false, not null)
// gives the row a check column. A menu is `.ctxmenu` with `.menu-item`
// rows (`.hi` highlighted, `.sub`, `.disabled`) and `hr` separators.
//
// The open menus are state (`MenuLayer`), drawn by the page over the rest
// (chrome.js). A menu is drawn hidden first, where it was asked to be; once
// it is laid out, its size places it inside the window, and it shows.
//
// The keyboard: Up / Down (Home / End) move, Enter or Space runs, Right
// opens a submenu (or, at the menu bar, the next menu), Left closes one (or
// the previous menu), a letter moves to the next row starting with it,
// Escape closes. While a menu is open it has the keyboard; closing gives it
// back to the editor.

/** import type { Chrome } from "./chrome.js" */
import { listOf, found } from "./maybe.js";

// A row that runs `run`, with `keys` shown beside it, a check when
// `checked` is true or false, greyed out when `disabled`.
/** function actionOf<R>(
 *   label: String,
 *   keys: String | Null,
 *   checked: Boolean | Null,
 *   disabled: Boolean,
 *   run: () => R,
 * ) => MenuItem */
export function actionOf(label, keys, checked, disabled, run) {
  return { kind: "action", label, keys, checked, disabled, run: () => { run(); } };
}
/** function action<R>(label: String, keys: String | Null, run: () => R) => MenuItem */
export function action(label, keys, run) { return actionOf(label, keys, null, false, run); }
/** function submenu(label: String, items: MenuItem[]) => MenuItem */
export function submenu(label, items) { return { kind: "submenu", label, items }; }
/** const SEPARATOR: MenuItem */
export const SEPARATOR = { kind: "separator" };

// A row's label, and whether it can be chosen (a separator is no row).
/** function labelOf(it: MenuItem) => String */
function labelOf(it) { return it.kind === "separator" ? "" : it.label; }
/** function enabled(it: MenuItem) => Boolean */
function enabled(it) { return it.kind === "submenu" || (it.kind === "action" && !it.disabled); }
// A row's submenu items, when it opens one.
/** function subItems(it: MenuItem) => MenuItem[] | Null */
function subItems(it) { return it.kind === "submenu" ? it.items : null; }
// What a row shows: its check, label and keys (› for a submenu).
/** function cells(it: MenuItem) => String[] */
function cells(it) {
  if (it.kind === "submenu") return ["", it.label, "›"];
  if (it.kind === "action") return [it.checked ? "✓" : "", it.label, it.keys ?? ""];
  return ["", "", ""];
}
/** function checkedOf(it: MenuItem) => Boolean | Null */
function checkedOf(it) { return it.kind === "action" ? it.checked : null; }
// The next row from `from` in direction `d` (round the ends) that `ok`
// accepts; null when none is. Only separators are passed over: a disabled
// row is stepped onto (and does nothing when chosen), so the same keys
// always reach the same row whatever is enabled at the time.
/** function nextRow(
 *   items: MenuItem[],
 *   from: Number | Null,
 *   d: Number,
 *   ok: (MenuItem) => Boolean,
 * ) => Number | Null */
function nextRow(items, from, d, ok) {
  const n = items.length;
  const start = from === null ? (d > 0 ? -1 : n) : from;
  for (let k = 1; k <= n; k++) {
    const i = (((start + d * k) % n) + n) % n;
    if (items[i].kind !== "separator" && ok(items[i])) return i;
  }
  return null;
}

// `f()`, when there is an `f`.
/** function callIf(f: (() => Undefined) | Null) => Undefined */
function callIf(f) { if (f !== null) f(); }
// `f(d)`, when there is an `f` (a menu's Left / Right past its edge).
/** function sideIf(f: ((Number) => Undefined) | Null, d: Number) => Undefined */
function sideIf(f, d) { if (f !== null) f(d); }

// A key's name (KeyboardEvent.key).
/** function keyName(k: String) => String */
function keyName(k) { return k; }

// Nothing highlighted, no submenu open (a menu's `at.hi`, `at.subFrom`).
/** const NO_ROW: Number | Null */
const NO_ROW = null;

// A box on the page, from an event on it (its element's, as laid out).
/** function boxOf(e: Ev) => DOMRect */
export function boxOf(e) {
  const left = e.targetLeft, top = e.targetTop, width = e.targetWidth, height = e.targetHeight;
  return { left, top, width, height, right: left + width, bottom: top + height, x: left, y: top };
}

// Where a menu is asked to be: its top-left corner at (x, y), or left of
// `altX` when it would cross the window's right edge; `endAt`: ending at
// that right edge instead (a list of at most one).
/** type MenuAnchor = {x: Number, y: Number, altX: Number, endAt: Number[]} */
// At (x, y).
/** function anchorAt(x: Number, y: Number) => MenuAnchor */
export function anchorAt(x, y) { return { x, y, altX: x, endAt: [] }; }
// Under `r` (a menu bar's title), or beside it when the titles stand in a
// column.
/** function anchorUnder(r: DOMRect, beside: Boolean) => MenuAnchor */
export function anchorUnder(r, beside) {
  return beside ? { x: r.right, y: r.top, altX: r.left, endAt: [] } : { x: r.left, y: r.bottom, altX: r.left, endAt: [] };
}
// Dropping from `r` (a dropdown's control): under it, from its left edge,
// or ending at its right edge when `fromRight`.
/** function anchorBelow(r: DOMRect, fromRight: Boolean) => MenuAnchor */
export function anchorBelow(r, fromRight) { return { x: r.left, y: r.bottom, altX: r.right, endAt: fromRight ? [r.right] : [] }; }

// How a menu looks beyond its rows: its classes, its least width (0: its
// own), and, dropping from a control, that control's box (the menu's top
// edge joins it) and where a box's text starts (its values' text starts
// there too); each a list of at most one.
/** type MenuLook = {cls: String, minWidth: Number, joint: DOMRect[], fieldText: Number[]} */
/** const PLAIN: MenuLook */
export const PLAIN = { cls: "", minWidth: 0, joint: [], fieldText: [] };

// How a menu behaves: `ignore`, the presses that do not close it (on the
// menu bar's titles, on a dropdown's control); `onSide(d)`, Left / Right
// past its edge; `onClose()`.
/** type MenuSpec = {
 *   ignore: (Ev) => Boolean,
 *   onSide: ((Number) => Undefined) | Null,
 *   onClose: (() => Undefined) | Null,
 * } */
/** function menuSpec(
 *   ignore: (Ev) => Boolean,
 *   onSide: ((Number) => Undefined) | Null,
 *   onClose: (() => Undefined) | Null,
 * ) => MenuSpec */
export function menuSpec(ignore, onSide, onClose) { return { ignore, onSide, onClose }; }

// An open menu: its items (and its rows: the items but the separators),
// where it was asked to be, how it looks, its highlighted row, its open
// submenu (a list of at most one) and, for a submenu, its row in its
// parent. Once laid out: its box then and its rows' (by row), and where it
// was placed (lists of at most one).
class OpenMenu {
  /** method constructor(
   *   all: MenuItem[],
   *   at: MenuAnchor,
   *   look: MenuLook,
   *   from: Number | Null,
   * ) => Undefined */
  constructor(all, at, look, from) {
    this.all = all;
    this.items = all.filter((it) => it.kind !== "separator");
    this.at = at;
    this.look = look;
    /** this.from: Number | Null */
    this.from = from;
    /** this.hi: Number | Null */
    this.hi = NO_ROW;
    /** this.sub: OpenMenu[] */
    this.sub = [];
    /** this.laid: DOMRect[] */
    this.laid = [];
    /** this.rowBoxes: Map<Number, DOMRect> */
    this.rowBoxes = new Map();
    /** this.placed: Placed[] */
    this.placed = [];
  }

  // Row `i`'s box where the menu was placed (none before it is).
  /** method rowBox(i: Number) => DOMRect[] */
  rowBox(i) {
    /** const out: DOMRect[] */
    const out = [];
    for (const r of found(this.rowBoxes.get(i))) for (const m of this.laid) for (const p of this.placed) {
      const left = p.left + r.left - m.left, top = p.top + r.top - m.top;
      out.push({ left, top, width: r.width, height: r.height, right: left + r.width, bottom: top + r.height, x: left, y: top });
    }
    return out;
  }
}

// The menus open on the page: one at a time (opening one closes the one
// open), with its submenus. `chrome` draws them; `refocus()` gives the
// keyboard back to the editor when one closes with the keyboard in it;
// `listenWindow` hears the window's events (tree/dom.js), for a press
// anywhere else, or leaving the window, to close it.
export class MenuLayer {
  /** method constructor(
   *   chrome: Chrome,
   *   refocus: () => Undefined,
   *   listenWindow: (String, (Ev) => Undefined) => Undefined,
   * ) => Undefined */
  constructor(chrome, refocus, listenWindow) {
    this.chrome = chrome;
    this.refocus = refocus;
    this.listenWindow = listenWindow;
    // The menu open (a list of at most one), and how it behaves.
    /** this.open: OpenMenu[] */
    this.open = [];
    /** this.spec: MenuSpec */
    this.spec = menuSpec((_e) => false, null, null);
    // The menu to take the keyboard as it is drawn (a list of at most one).
    /** this.focusOn: OpenMenu[] */
    this.focusOn = [];
    // Whether the keyboard is in a menu; when a press in a menu was (its
    // event's time), so the window knows it was not elsewhere.
    this.holdsFocus = false;
    this.pressedAt = -1;
    this.listening = false;
  }

  // Open a menu of `items` at `at`, looking as `look` says and behaving
  // as `spec` does; `withKeys`: its first row highlighted.
  /** method show(
   *   items: MenuItem[],
   *   at: MenuAnchor,
   *   look: MenuLook,
   *   spec: MenuSpec,
   *   withKeys: Boolean,
   * ) => Undefined */
  show(items, at, look, spec, withKeys) {
    this.close();
    const m = new OpenMenu(items, at, look, null);
    this.open = [m];
    this.spec = spec;
    this.focusOn = [m];
    if (withKeys) this.step(m, 1);
    if (!this.listening) {
      this.listening = true;
      this.listenWindow("pointerdown", (e) => { this.away(e); });
      this.listenWindow("blur", (e) => { this.away(e); });
    }
    this.chrome.mark();
  }

  // Close the menu open, and its submenus; the keyboard goes back to the
  // editor when it was in one.
  close() {
    if (this.open.length === 0) return;
    this.open = [];
    this.focusOn = [];
    if (this.holdsFocus) this.refocus();
    this.holdsFocus = false;
    callIf(this.spec.onClose);
    this.chrome.mark();
  }

  // A press anywhere (or leaving the window): one outside the menus that
  // the menu does not ignore closes it.
  /** method away(e: Ev) => Undefined */
  away(e) {
    if (this.open.length === 0 || e.timeStamp === this.pressedAt) return;
    if (this.spec.ignore(e)) return;
    this.close();
  }

  // The open menus, over the page.
  /** method view(b: Builder) => Undefined */
  view(b) {
    for (const m of this.open) this.menuView(b, m, [], "menu");
  }

  // Menu `m` (`up`: the menus it opened from, the top first), then its
  // submenu.
  /** method menuView(b: Builder, m: OpenMenu, up: OpenMenu[], key: String) => Undefined */
  menuView(b, m, up, key) {
    const look = m.look;
    /** const cls: String[] */
    const cls = ["ctxmenu"];
    if (look.cls !== "") cls.push(look.cls);
    if (m.items.some((it) => checkedOf(it) !== null)) cls.push("checks");
    for (const p of m.placed) for (const l of m.laid) for (const r of look.joint) {
      if (p.left < r.left - 1) cls.push("overhang-left");
      if (p.left + l.width > r.right + 1) cls.push("overhang-right");
    }
    b.open("div", key, cls.join(" "));
    b.attr("role", "menu");
    b.attr("tabindex", "-1");
    if (look.minWidth > 0) b.style("min-width", `${look.minWidth}px`);
    if (m.placed.length === 0) {
      b.style("left", `${m.at.x}px`);
      b.style("top", `${m.at.y}px`);
      b.style("visibility", "hidden");
    }
    for (const p of m.placed) {
      b.style("left", `${p.left}px`);
      b.style("top", `${p.top}px`);
      for (const most of listOf(p.maxHeight)) {
        b.style("max-height", `${most}px`);
        b.style("overflow-y", "auto");
      }
      // Its top edge opens where the control sits on it, so the two are
      // one outline; a box's values start where its text does.
      for (const r of look.joint) {
        b.style("--joint-left", `${r.left - p.left}px`);
        b.style("--joint-width", `${r.width}px`);
      }
      for (const x of look.fieldText) for (const row of m.rowBox(0)) b.style("--field-text", `${Math.max(0, x - row.left)}px`);
    }
    // The keyboard goes to it once it is placed: it is drawn hidden to be
    // measured first, and a hidden element takes no focus.
    if (m.placed.length > 0 && this.focusOn.includes(m)) {
      this.focusOn = [];
      b.prop("focus", "true");
      this.chrome.once();
    }
    b.on("resize", (e) => { this.laidOut(m, boxOf(e)); });
    b.on("pointerdown", (e) => { this.pressedAt = e.timeStamp; });
    // Pressing in a menu never takes the focus (or a selection) anywhere.
    b.on("mousedown", (e) => { e.preventDefault(); });
    b.on("keydown", (e) => {
      if (!this.key(m, up, e)) return;
      e.preventDefault();
      e.stopPropagation();
    });
    b.on("focusin", (_e) => { this.holdsFocus = true; });
    b.on("focusout", (_e) => { this.holdsFocus = false; });
    let i = 0;
    m.all.forEach((it, k) => {
      if (it.kind === "separator") { b.leaf("hr", `s${k}`, "", ""); return; }
      const row = i;
      i += 1;
      const checked = checkedOf(it);
      const [check, label, keys] = cells(it);
      b.open("div", `r${k}`, "menu-item" + (it.kind === "submenu" ? " sub" : "") + (enabled(it) ? "" : " disabled") + (m.hi === row ? " hi" : ""));
      b.attr("role", checked !== null ? "menuitemcheckbox" : "menuitem");
      for (const c of listOf(checked)) b.attr("aria-checked", String(c));
      b.on("resize", (e) => { if (!m.rowBoxes.has(row)) m.rowBoxes.set(row, boxOf(e)); });
      // A move, not an enter: a menu opened under a resting pointer must
      // not take the highlight from the keyboard.
      b.on("mousemove", (_e) => { if (m.hi !== row) this.highlight(m, row, true); });
      b.on("click", (e) => {
        e.stopPropagation();
        this.activate(m, row);
      });
      b.leaf("span", "check", "check", check);
      b.leaf("span", "label", "label", label);
      b.leaf("span", "keys", "keys", keys);
      b.close();
    });
    b.close();
    for (const s of m.sub) this.menuView(b, s, [...up, m], `${key}-sub`);
  }

  // Menu `m` was laid out at `box`: the first time, placed by its size
  // (once: a menu kept short to fit scrolls, it does not move again).
  /** method laidOut(m: OpenMenu, box: DOMRect) => Undefined */
  laidOut(m, box) {
    if (m.laid.length > 0 || box.width === 0) return;
    m.laid = [box];
    const at = m.at;
    const p = placed(box.width, box.height, at.x, at.y, at.altX);
    for (const right of at.endAt) p.left = Math.max(4, right - box.width);
    m.placed = [p];
    this.chrome.mark();
  }

  /** method step(m: OpenMenu, d: Number) => Undefined */
  step(m, d) {
    for (const i of listOf(nextRow(m.items, m.hi, d, () => true))) this.highlight(m, i, false);
  }

  // Highlight row `i`. From the pointer, a submenu row opens its submenu;
  // moving off the row closes it.
  /** method highlight(m: OpenMenu, i: Number, pointer: Boolean) => Undefined */
  highlight(m, i, pointer) {
    m.hi = i;
    if (pointer && subItems(m.items[i]) !== null) this.openSub(m, i, false);
    else if (m.sub.some((open) => open.from !== i)) m.sub = [];
    this.chrome.mark();
  }

  // Open row `i`'s submenu, to the right of its row (or to its left when
  // there is no room); `withKeys`: it takes the keyboard.
  /** method openSub(m: OpenMenu, i: Number, withKeys: Boolean) => Undefined */
  openSub(m, i, withKeys) {
    for (const open of m.sub) if (open.from === i) {
      if (withKeys) this.enter(open);
      return;
    }
    m.sub = [];
    for (const its of listOf(subItems(m.items[i]))) for (const r of m.rowBox(i)) {
      const sub = new OpenMenu(its, { x: r.right, y: r.top - 4, altX: r.left, endAt: [] }, PLAIN, i);
      m.sub = [sub];
      if (withKeys) this.enter(sub);
    }
    this.chrome.mark();
  }

  // The keyboard to menu `m`, its first row highlighted if none is.
  /** method enter(m: OpenMenu) => Undefined */
  enter(m) {
    this.focusOn = [m];
    if (m.hi === null) this.step(m, 1);
    this.chrome.mark();
  }

  /** method activate(m: OpenMenu, i: Number) => Undefined */
  activate(m, i) {
    const it = m.items[i];
    if (it.kind === "submenu") { this.openSub(m, i, true); return; }
    if (it.kind !== "action" || it.disabled) return;
    this.close();
    it.run();
  }

  // Back to the menu `m` opened from (`up`'s last), or, at the top,
  // `elsewhere()`.
  /** method back(up: OpenMenu[], elsewhere: () => Undefined) => Undefined */
  back(up, elsewhere) {
    if (up.length === 0) { elsewhere(); return; }
    for (const u of up.slice(-1)) {
      u.sub = [];
      this.focusOn = [u];
    }
    this.chrome.mark();
  }

  // A key pressed while menu `m` has the keyboard; true when it was the
  // menu's.
  /** method key(m: OpenMenu, up: OpenMenu[], e: Ev) => Boolean */
  key(m, up, e) {
    const at = m.hi;
    const sideways = (d) => { sideIf(this.spec.onSide, d); };
    switch (keyName(e.key)) {
      case "ArrowDown": this.step(m, 1); return true;
      case "ArrowUp": this.step(m, -1); return true;
      case "Home": m.hi = NO_ROW; this.step(m, 1); return true;
      case "End": m.hi = NO_ROW; this.step(m, -1); return true;
      case "Enter": case " ": for (const i of listOf(at)) this.activate(m, i); return true;
      case "ArrowRight":
        for (const i of listOf(at)) if (subItems(m.items[i]) !== null) { this.openSub(m, i, true); return true; }
        sideways(1);
        return true;
      case "ArrowLeft": this.back(up, () => { sideways(-1); }); return true;
      case "Escape": this.back(up, () => { this.close(); }); return true;
      case "Tab": return true;
    }
    // A letter moves to the next row starting with it.
    if (e.key.length === 1 && !e.ctrlKey && !e.metaKey && !e.altKey) {
      const c = e.key.toLowerCase();
      for (const i of listOf(nextRow(m.items, at, 1, (it) => labelOf(it).toLowerCase().startsWith(c)))) this.highlight(m, i, false);
      return true;
    }
    return false;
  }
}

// Where a fixed box `w` × `h` goes for (x, y), kept inside the window:
// when it would cross the right edge it goes left of `altX` instead, and
// up when it would cross the bottom (no taller than the window: then it
// scrolls, `maxHeight` set).
/** type Placed = {left: Number, top: Number, maxHeight: Number | Null} */
/** function placed(w: Number, h: Number, x: Number, y: Number, altX: Number) => Placed */
function placed(w, h, x, y, altX) {
  const left = x + w > innerWidth - 4 ? Math.max(4, (altX === x ? innerWidth - 4 : altX) - w) : x;
  const room = innerHeight - 8;
  if (y + h <= innerHeight - 4) return { left, top: y, maxHeight: null };
  return { left, top: Math.max(4, innerHeight - 4 - Math.min(h, room)), maxHeight: h > room ? room : null };
}
