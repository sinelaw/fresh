// Fresh web: the editor area's layout as a tree, and the operations on
// it: the splits in order, splitting one, taking one out.

import { Pane } from "./view.js";

// The editor area's layout: a pane, or a split of two layouts, side by
// side ("h") or stacked ("v"), the first taking `size.ratio` of it (its
// sash moves it), or — `size.fixed` — one side `cells` rows or columns
// high or wide and the other the rest (it has no sash).
// (Layout, Fork, Fixed: types/fresh.d.js.) A plugin's buffer group
// (`createGroup`): `Group`, view.js.

/** function leaf<P>(pane: P) => Layout<P> */
export function leaf(pane) { return { kind: "pane", pane }; }
/** function fork<P>(dir: String, ratio: Number, a: Layout<P>, b: Layout<P>) => Layout<P> */
export function fork(dir, ratio, a, b) { return { kind: "split", fork: { dir, size: { ratio, fixed: [] }, a, b } }; }
// A layout's pane when it is one, its split when it is one.
/** function paneAt<P>(n: Layout<P>) => P | Null */
export function paneAt(n) { return n.kind === "pane" ? n.pane : null; }
/** function forkAt<P>(n: Layout<P>) => Fork<P> | Null */
export function forkAt(n) { return n.kind === "split" ? n.fork : null; }
// A plugin's buffer group (the editor's `createBufferGroup`): its panels,
// each a split of its own, laid out in `tree`; it is a tab of split
// `host`, shown in its place (`host.groupShown`). Its keys are its mode's
// in every panel; `first` is the panel that takes them when it is shown
// (types/fresh.d.js).
// Its splits, in order: the layout's own, or in the place of one that
// shows a buffer group, the group's panels it shows.
/** function panesOf(n: Layout<Pane>) => Pane[] */
export function panesOf(n) {
  if (n.kind !== "pane") return [...panesOf(n.fork.a), ...panesOf(n.fork.b)];
  const shown = n.pane.groupShown;
  return shown.length > 0 ? panesOf(shownTree(shown[0])) : [n.pane];
}
// Layout `n` without the splits `hidden`: a split one side of which is
// all hidden is its other side (a list of at most one: none when every
// split is hidden).
/** function withoutPanes(n: Layout<Pane>, hidden: Pane[]) => Layout<Pane>[] */
function withoutPanes(n, hidden) {
  if (n.kind === "pane") return hidden.includes(n.pane) ? [] : [n];
  const f = n.fork;
  const a = withoutPanes(f.a, hidden), b = withoutPanes(f.b, hidden);
  for (const x of a) {
    for (const y of b) return x === f.a && y === f.b ? [n] : [{ kind: "split", fork: { dir: f.dir, size: f.size, a: x, b: y } }];
    return a;
  }
  return b;
}
// Group `g`'s panels as laid out: its layout without the panels it hides
// (`setBufferGroupPanelVisible`), whose neighbours take their place.
/** function shownTree(g: Group) => Layout<Pane> */
export function shownTree(g) { return withoutPanes(g.tree, g.hidden).at(0) ?? g.tree; }
// Every split's ratio set so each pane under it gets an equal part (the
// editor's `distributeSplitsEvenly`): a side's share is its panes,
// counted. The panes under `n`.
/** function distributeEvenly<P>(n: Layout<P>) => Number */
export function distributeEvenly(n) {
  const f = forkAt(n);
  if (f === null) return 1;
  const a = distributeEvenly(f.a), b = distributeEvenly(f.b);
  f.size = { ratio: a / (a + b), fixed: [] };
  return a + b;
}
// The layout's own splits (each a tab bar of its own), groups aside.
/** function leavesOf<P>(n: Layout<P>) => P[] */
export function leavesOf(n) { return n.kind === "pane" ? [n.pane] : [...leavesOf(n.fork.a), ...leavesOf(n.fork.b)]; }
// Every split with tabs: those shown, those a group shows in the place
// of, and the panels of the groups not shown (what keeps a buffer open).
/** function everyPaneOf(n: Layout<Pane>) => Pane[] */
export function everyPaneOf(n) {
  if (n.kind !== "pane") return [...everyPaneOf(n.fork.a), ...everyPaneOf(n.fork.b)];
  return [n.pane, ...n.pane.groups.flatMap((g) => panesOf(g.tree))];
}
// `n` with pane `old` made `pair(old's leaf)` (a split of it and another;
// a group's panel splits its whole group).
/** function withSplitBy(
 *   n: Layout<Pane>,
 *   old: Pane,
 *   pair: (Layout<Pane>) => Layout<Pane>,
 * ) => Layout<Pane> */
export function withSplitBy(n, old, pair) {
  if (n.kind === "pane") return everyPaneOf(n).includes(old) ? pair(n) : n;
  const f = n.fork;
  return { kind: "split", fork: { dir: f.dir, size: f.size, a: withSplitBy(f.a, old, pair), b: withSplitBy(f.b, old, pair) } };
}
// `n` without pane `p` (its sibling takes its split's place).
/** function without<P>(n: Layout<P>, p: P) => Layout<P> */
export function without(n, p) {
  if (n.kind === "pane") return n;
  const f = n.fork;
  if (paneAt(f.a) === p) return f.b;
  if (paneAt(f.b) === p) return f.a;
  return { kind: "split", fork: { dir: f.dir, size: f.size, a: without(f.a, p), b: without(f.b, p) } };
}
// How a split's two sides grow (CSS `flex`): a side of a fixed number of
// rows (or columns) grows as `held` says for it (its terminal cells are
// not the page's: the editor area lets its pane size itself, a miniature
// keeps the size it was drawn at) and the other takes the rest; else each
// grows by its share, in thousandths (they sum past one, so a side left
// alone, its sibling hidden by a maximized split, fills the split). The
// editor area and the workspace gallery's miniatures lay splits out by it.
/** function sidesFlex<P>(f: Fork<P>, held: (Layout<P>) => String) => {a: String, b: String} */
export function sidesFlex(f, held) {
  for (const fixed of f.size.fixed) {
    return fixed.side === "a" ? { a: held(f.a), b: "1 1 0" } : { a: "1 1 0", b: held(f.b) };
  }
  return { a: `${f.size.ratio * 1000} 1 0`, b: `${(1 - f.size.ratio) * 1000} 1 0` };
}
