// Sashes: the handles that resize what they sit between — the editor's
// splits, the sidebar, the bottom dock, the terminal and the right dock.
//
// A sash is an element of no size in the layout (a split's sash carries the
// split's dividing line as its border) whose grip reaches a few pixels to
// either side. Dragging it measures what it resizes once, when the drag
// starts (`begin`, from sizes its owner kept as they were laid out), and
// then only writes sizes; the page draws them a frame at a time. A double
// click puts the default size back.

import { drag } from "../tree/dom.js";

// A sash: its key, its name for the stylesheet (`data-sash`; none: ""), the
// way it moves ("x": left and right, "y": up and down), and what it does:
// `begin()` returns the drag's context, `drag(ctx, d)` applies a move of `d`
// pixels from where the drag started, `end()` runs once it is let go,
// `reset()` on a double click.
/** type SashSpec<C> = {
 *   key: String,
 *   name: String,
 *   axis: String,
 *   begin: () => C,
 *   drag: (C, Number) => Undefined,
 *   end: () => Undefined,
 *   reset: () => Undefined,
 * } */

// The sash being dragged, by its key ("": none).
const held = { key: "" };

/** function sashView<C>(b: Builder, s: SashSpec<C>) => Undefined */
export function sashView(b, s) {
  b.leaf("div", s.key, `sash ${s.axis}` + (held.key === s.key ? " dragging" : ""), "");
  if (s.name !== "") b.attr("data-sash", s.name);
  b.on("pointerdown", (e) => {
    if (e.button !== 0) return;
    e.preventDefault();
    // A right-to-left page lays rows out from the right, so moving right
    // shrinks the first of the two sides (the one on the right).
    const sign = s.axis === "x" && document.documentElement.dir === "rtl" ? -1 : 1;
    const at = (ev) => (s.axis === "x" ? sign * ev.clientX : ev.clientY);
    const from = at(e);
    const ctx = s.begin();
    held.key = s.key;
    // Nothing is selected while dragging, wherever the pointer goes.
    document.documentElement.classList.add("sash-dragging");
    s.drag(ctx, 0);
    drag(e, (m) => { s.drag(ctx, at(m) - from); }, (u) => {
      held.key = "";
      document.documentElement.classList.remove("sash-dragging");
      s.drag(ctx, at(u) - from);
      s.end();
    });
  });
  b.on("dblclick", (_e) => { s.reset(); });
}

export const clamp = (x, lo, hi) => Math.max(lo, Math.min(hi, x));
