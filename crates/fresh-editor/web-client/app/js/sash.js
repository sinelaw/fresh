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
    const at = (ev) => (s.axis === "x" ? ev.clientX : ev.clientY);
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

// The editor's splits' sashes, until their layout is drawn by the page.
// Make `el` a sash along `axis` ("x": it moves left and right, "y": up and
// down). `o.begin()` measures and returns the drag's context; `o.drag(ctx,
// d)` applies a move of `d` pixels from where the drag started; `o.end()`
// runs once it is let go; `o.reset()` on a double click.
/** function sash<C>(el: El, axis: String, o: SashOptions<C>) => Undefined */
export function sash(el, axis, o) {
  el.classList.add("sash");
  el.classList.add(axis);
  el.addEventListener("pointerdown", (e) => {
    if (e.button !== 0) return;
    e.preventDefault();
    el.setPointerCapture(e.pointerId);
    el.classList.add("dragging");
    // Nothing is selected while dragging, wherever the pointer goes.
    document.documentElement.classList.add("sash-dragging");
    const at = (ev) => (axis === "x" ? ev.clientX : ev.clientY);
    const from = at(e);
    const ctx = o.begin();
    let to = from;
    // The frame asked for, to apply the move (at most one).
    let frame = noFrame();
    const move = (ev) => {
      to = at(ev);
      if (frame.length === 0) frame = [requestAnimationFrame((_t) => { frame = noFrame(); o.drag(ctx, to - from); })];
    };
    const up = (_e) => {
      el.removeEventListener("pointermove", move);
      el.removeEventListener("pointerup", up);
      el.removeEventListener("pointercancel", up);
      for (const f of frame) { cancelAnimationFrame(f); o.drag(ctx, to - from); }
      el.classList.remove("dragging");
      document.documentElement.classList.remove("sash-dragging");
      o.end();
    };
    el.addEventListener("pointermove", move);
    el.addEventListener("pointerup", up);
    el.addEventListener("pointercancel", up);
  });
  el.addEventListener("dblclick", (_e) => { o.reset(); });
}

/** function noFrame() => Number[] */
function noFrame() { return []; }

export const clamp = (x, lo, hi) => Math.max(lo, Math.min(hi, x));
