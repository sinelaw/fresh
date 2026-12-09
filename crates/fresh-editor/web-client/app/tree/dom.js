// The browser backend of the tree UI library (./tree.js): the DOM backend, the
// event layer every listener goes through, pointer gestures and canvas sizing.
//
// This is the only part of the library that touches the browser. It is
// checked with inty's DOM declarations and the host's additions to them
// (fresh's: web-client/types/browser.d.js, for `createElementNS` and the
// `PointerEvent` constructor, which inty's standard library lacks).

import { handle, handleIndex } from "#tree-ids";

// ------------------------------------------------------------------ events

// Every event a listener sees is "enriched": the facts a view needs (the
// target's box and scroll, a field's value, whether the user is typing) are
// read here, so view code never touches DOM nodes.
/** A terminal (xterm.js) takes the keys typed into it. */
const TERMINAL = ".xterm";
/** What counts as a control: a press on one does not take the keyboard back (Ev.onControl). */
const CONTROLS = "button, select, input, textarea, a";

/** function isTyping(target: DomNode) => Boolean */
function isTyping(target) {
  // (A window's or a document's event has no element for its target.)
  if (!target || typeof target.closest !== "function") return false;
  const tag = (target.tagName || "").toLowerCase();
  return tag === "input" || tag === "textarea" || tag === "select" || target.isContentEditable || !!target.closest(TERMINAL);
}

/** What an event adds to the browser's: the facts about its target (`target`) and the element
 * listening (`current`, null for the window or the document) a view reads. */
/** type Extras = {
 *   typing: Boolean,
 *   terminal: Boolean,
 *   onControl: Boolean,
 *   value: String,
 *   checked: Boolean,
 *   caret: Number,
 *   targetLeft: Number,
 *   targetTop: Number,
 *   targetWidth: Number,
 *   targetHeight: Number,
 *   activeLeft: Number,
 *   activeTop: Number,
 *   activeWidth: Number,
 *   activeHeight: Number,
 *   scrollLeft: Number,
 *   scrollTop: Number,
 * } */

/** function extras(current: DomNode | Null, target: DomNode) => Extras */
function extras(current, target) {
  const r = current ? current.getBoundingClientRect() : null;
  const found = typeof target.closest === "function";
  // The element the keyboard is on: the one the target names its active
  // descendant (a list's or tree's row, inside it), else the target.
  const id = found ? target.getAttribute("aria-activedescendant") : null;
  const named = id ? target.querySelector(`[id="${CSS.escape(id)}"]`) : null;
  const on = named ?? (found ? target : null);
  const a = on ? on.getBoundingClientRect() : null;
  return {
    typing: isTyping(target),
    terminal: found && target.closest(TERMINAL) !== null,
    onControl: found && target.closest(CONTROLS) !== null,
    value: target.value !== undefined ? String(target.value) : "",
    checked: !!target.checked,
    caret: typeof target.selectionStart === "number" ? target.selectionStart : -1,
    targetLeft: r ? r.left : 0,
    targetTop: r ? r.top : 0,
    targetWidth: r ? r.width : 0,
    targetHeight: r ? r.height : 0,
    activeLeft: a ? a.left : 0,
    activeTop: a ? a.top : 0,
    activeWidth: a ? a.width : 0,
    activeHeight: a ? a.height : 0,
    scrollLeft: current ? current.scrollLeft : 0,
    scrollTop: current ? current.scrollTop : 0,
  };
}

/** The browser's events enriched so far: an event that reaches several listeners (as it bubbles,
 * or two on the window) is enriched once, for the first, and each gets the same `Ev`. */
/** const enriched: WeakMap<DomEvent<DomNode>, Ev> */
const enriched = new WeakMap();

/** The browser's event as a listener gets it: its fields (read as it is enriched) and the extras. */
/** function enrich(e: DomEvent<DomNode>) => Ev */
function enrich(e) {
  const had = enriched.get(e);
  if (had) return had;
  const cur = e.currentTarget;
  const listening = cur && typeof cur.getBoundingClientRect === "function" ? cur : null;
  const x = extras(listening, e.target);
  // A focus or pointer moving within the element listening: what it comes
  // from or goes to is in it.
  const rel = e.relatedTarget;
  const inside = listening !== null && rel !== null && rel !== undefined && listening.contains(rel);
  /** const ev: Ev */
  const ev = {
    clientX: e.clientX,
    clientY: e.clientY,
    offsetX: e.offsetX,
    offsetY: e.offsetY,
    movementX: e.movementX,
    movementY: e.movementY,
    button: e.button,
    buttons: e.buttons,
    pointerId: e.pointerId,
    pointerType: e.pointerType,
    isPrimary: e.isPrimary,
    deltaX: e.deltaX,
    deltaY: e.deltaY,
    key: e.key,
    code: e.code,
    shiftKey: e.shiftKey,
    ctrlKey: e.ctrlKey,
    metaKey: e.metaKey,
    altKey: e.altKey,
    repeat: e.repeat,
    timeStamp: e.timeStamp,
    detail: e.detail,
    typing: x.typing,
    terminal: x.terminal,
    onControl: x.onControl,
    value: x.value,
    checked: x.checked,
    caret: x.caret,
    first: false,
    inside,
    targetLeft: x.targetLeft,
    targetTop: x.targetTop,
    targetWidth: x.targetWidth,
    targetHeight: x.targetHeight,
    activeLeft: x.activeLeft,
    activeTop: x.activeTop,
    activeWidth: x.activeWidth,
    activeHeight: x.activeHeight,
    scrollLeft: x.scrollLeft,
    scrollTop: x.scrollTop,
    preventDefault: () => e.preventDefault(),
    stopPropagation: () => e.stopPropagation(),
  };
  enriched.set(e, ev);
  return ev;
}

/** The event of a pseudo-event ("resize", "mount") on an element: its extras; nothing was pressed
 * or typed (`first`: the element's first size, as it is laid out new). */
/** function elementEv(el: DomNode, first: Boolean) => Ev */
function elementEv(el, first) {
  const x = extras(el, el);
  return {
    clientX: 0,
    clientY: 0,
    offsetX: 0,
    offsetY: 0,
    movementX: 0,
    movementY: 0,
    button: 0,
    buttons: 0,
    pointerId: 0,
    pointerType: "",
    isPrimary: false,
    deltaX: 0,
    deltaY: 0,
    key: "",
    code: "",
    shiftKey: false,
    ctrlKey: false,
    metaKey: false,
    altKey: false,
    repeat: false,
    timeStamp: 0,
    detail: 0,
    typing: x.typing,
    terminal: x.terminal,
    onControl: x.onControl,
    value: x.value,
    checked: x.checked,
    caret: x.caret,
    first: first,
    inside: false,
    targetLeft: x.targetLeft,
    targetTop: x.targetTop,
    targetWidth: x.targetWidth,
    targetHeight: x.targetHeight,
    activeLeft: x.activeLeft,
    activeTop: x.activeTop,
    activeWidth: x.activeWidth,
    activeHeight: x.activeHeight,
    scrollLeft: x.scrollLeft,
    scrollTop: x.scrollTop,
    preventDefault: () => undefined,
    stopPropagation: () => undefined,
  };
}

/** function wrap(fn: (Ev) => Undefined) => (DomEvent<DomNode>) => Undefined */
function wrap(fn) {
  return (e) => fn(enrich(e));
}

/** function listen(target: DomNode, type: String, fn: (Ev) => Undefined) => Undefined */
export function listen(target, type, fn) {
  if (type === "wheel" || type.startsWith("touch")) target.addEventListener(type, wrap(fn), { passive: false });
  else target.addEventListener(type, wrap(fn));
}

/** function listenWindow(type: String, fn: (Ev) => Undefined) => Undefined */
export function listenWindow(type, fn) {
  window.addEventListener(type, wrap(fn));
}

/** function capturePointer(el: DomNode, id: Number) => Undefined */
export function capturePointer(el, id) {
  try {
    el.setPointerCapture(id);
  } catch (_) {
    /* ignore */
  }
}

// ------------------------------------------------------------------ canvas

/** Device pixels a CSS pixel (2 on most phones and Retina screens; it follows the browser's zoom). */
/** function pixelRatio() => Number */
export function pixelRatio() {
  return window.devicePixelRatio || 1;
}

/** Size a canvas's pixels for the device pixel ratio and return its 2D
 * context. Its box is left to CSS (or the view's styles): pinning it here
 * would keep a canvas sized by its container, such as a clip's preview, at
 * its first width for good. */
/** function canvas2d(canvas: DomNode, width: Number, height: Number) => Ctx */
export function canvas2d(canvas, width, height) {
  const dpr = window.devicePixelRatio || 1;
  const w = Math.max(1, Math.floor(width * dpr));
  const h = Math.max(1, Math.floor(height * dpr));
  if (canvas.width !== w) canvas.width = w;
  if (canvas.height !== h) canvas.height = h;
  const ctx = canvas.getContext("2d");
  // (Not a canvas, or one with another kind of context.)
  if (!ctx) throw new TypeError("no 2D context");
  ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
  // Before roundRect (Firefox 112, Safari 16): a plain rectangle. (inty's context always has
  // roundRect, so the test asks whether the context has the name at all.)
  if (!("roundRect" in ctx)) {
    ctx.roundRect = function (x, y, w2, h2) {
      this.rect(x, y, w2, h2);
    };
  }
  return ctx;
}

// ------------------------------------------------------------------ gestures

/** Track a pointer gesture on the window until the button is released. */
/** function drag(start: Ev, onMove: (Ev) => Undefined, onUp: (Ev) => Undefined) => Undefined */
export function drag(start, onMove, onUp) {
  // Follow only the pointer that started the drag: other fingers on a touch
  // screen are drags of their own. (A mouse event has no pointer id.)
  /** function mine(e: Ev) => Boolean */
  const mine = (e) => start.pointerId === undefined || e.pointerId === start.pointerId;
  const move = wrap((e) => {
    if (mine(e)) onMove(e);
  });
  const up = wrap((e) => {
    if (!mine(e)) return;
    window.removeEventListener("pointermove", move);
    window.removeEventListener("pointerup", up);
    window.removeEventListener("pointercancel", up);
    onUp(e);
  });
  window.addEventListener("pointermove", move);
  window.addEventListener("pointerup", up);
  window.addEventListener("pointercancel", up);
}

/** How far a finger may move (px) and still be a tap, or a press held still (pressOrTap,
 * pressOrSweep, holdStill). */
const TAP_SLOP = 10;

// A finger on a scrollable editor scrolls it; only a tap (lifted without
// moving) acts, as a click there would. Mouse and pen act at once.
/** function pressOrTap(e: Ev, act: (Ev) => Undefined) => Undefined */
export function pressOrTap(e, act) {
  if (e.pointerType !== "touch") {
    act(e);
    return;
  }
  const id = e.pointerId;
  const x0 = e.clientX;
  const y0 = e.clientY;
  /** function done(u: DomEvent<DomNode>) => Undefined */
  const done = (u) => {
    if (u.pointerId !== id) return;
    window.removeEventListener("pointerup", done);
    window.removeEventListener("pointercancel", done);
    if (u.type !== "pointerup" || Math.hypot(u.clientX - x0, u.clientY - y0) > TAP_SLOP) return;
    act(e);
    // The finger is already up: end any drag the action started, where it began.
    window.dispatchEvent(new PointerEvent("pointerup", { clientX: x0, clientY: y0, pointerId: id, pointerType: "touch" }));
  };
  window.addEventListener("pointerup", done);
  window.addEventListener("pointercancel", done);
}

// As pressOrTap, for an element that scrolls only up and down under a finger (`touch-action:
// pan-y`): a tap acts as `act(e, false)`, and a finger first moved sideways (more than TAP_SLOP,
// more across than down) acts as `act(e, true)` from where it was pressed — the drag that action starts
// then follows the finger, down the page too. A finger first moved up or down scrolls, and does
// nothing else. Mouse and pen act at once, as `act(e, false)`.
/** function pressOrSweep(e: Ev, act: (Ev, Boolean) => Undefined) => Undefined */
export function pressOrSweep(e, act) {
  if (e.pointerType !== "touch") {
    act(e, false);
    return;
  }
  const id = e.pointerId;
  const x0 = e.clientX;
  const y0 = e.clientY;
  const stop = () => {
    window.removeEventListener("pointermove", move);
    window.removeEventListener("pointerup", end);
    window.removeEventListener("pointercancel", end);
  };
  /** function move(m: DomEvent<DomNode>) => Undefined */
  const move = (m) => {
    if (m.pointerId !== id || Math.hypot(m.clientX - x0, m.clientY - y0) <= TAP_SLOP) return;
    stop();
    // Up or down: the browser's scroll (it may send a move or two before it takes the finger).
    if (Math.abs(m.clientY - y0) > Math.abs(m.clientX - x0)) return;
    act(e, true);
    // The drag the action started has not seen this move (it began listening during it).
    window.dispatchEvent(new PointerEvent("pointermove", { clientX: m.clientX, clientY: m.clientY, pointerId: id, pointerType: "touch" }));
  };
  /** function end(u: DomEvent<DomNode>) => Undefined */
  const end = (u) => {
    if (u.pointerId !== id) return;
    stop();
    // (A flick whose moves the browser did not pass on is no tap.)
    if (u.type !== "pointerup" || Math.hypot(u.clientX - x0, u.clientY - y0) > TAP_SLOP) return;
    act(e, false);
    // The finger is already up: end any drag the action started, where it began.
    window.dispatchEvent(new PointerEvent("pointerup", { clientX: x0, clientY: y0, pointerId: id, pointerType: "touch" }));
  };
  window.addEventListener("pointermove", move);
  window.addEventListener("pointerup", end);
  window.addEventListener("pointercancel", end);
}

// A finger held still `ms` on what it pressed (a long press): any drag the press began ends where
// it started (nothing moved), then `act` runs. Moved more than TAP_SLOP or lifted before, nothing.
/** function holdStill(e: Ev, ms: Number, act: () => Undefined) => Undefined */
export function holdStill(e, ms, act) {
  if (e.pointerType !== "touch") return;
  const id = e.pointerId;
  const x0 = e.clientX;
  const y0 = e.clientY;
  let timer = 0;
  const stop = () => {
    clearTimeout(timer);
    window.removeEventListener("pointermove", move);
    window.removeEventListener("pointerup", end);
    window.removeEventListener("pointercancel", end);
  };
  // (Only this finger lifting ends it, not another.)
  /** function end(u: DomEvent<DomNode>) => Undefined */
  const end = (u) => {
    if (u.pointerId === id) stop();
  };
  /** function move(m: DomEvent<DomNode>) => Undefined */
  const move = (m) => {
    if (m.pointerId === id && Math.hypot(m.clientX - x0, m.clientY - y0) > TAP_SLOP) stop();
  };
  timer = setTimeout(() => {
    stop();
    window.dispatchEvent(new PointerEvent("pointerup", { clientX: x0, clientY: y0, pointerId: id, pointerType: "touch" }));
    act();
  }, ms);
  window.addEventListener("pointermove", move);
  window.addEventListener("pointerup", end);
  window.addEventListener("pointercancel", end);
}

// ------------------------------------------------------------------ backend

// ------------------------------------------------------------------ what each node is

/** Each node's key in its view (as tree.js gives it: "@0" for a node without one), and the events
 * it listens to: what a host's map of its UI reads (web/lib/showme.js). */
/** const keys: WeakMap<DomNode, String> */
const keys = new WeakMap();
/** const heard: WeakMap<DomNode, String[]> */
const heard = new WeakMap();

/** A node's key ("" for a node the tree did not make). */
/** function nodeKey(el: DomNode) => String */
export function nodeKey(el) {
  return keys.get(el) ?? "";
}

/** The events a node's view listens to. */
/** function nodeEvents(el: DomNode) => String[] */
export function nodeEvents(el) {
  return heard.get(el) ?? [];
}

/** The DOM backend for ./tree.js on the element of id `rootId`. */
/** function domBackend(rootId: String) => Backend */
export function domBackend(rootId) {
  return elementBackend(document.getElementById(rootId));
}

/** The DOM backend for ./tree.js on element `root`: primitive operations on handles. The element
 * need not be in the document yet (a surface its owner places later). */
/** function elementBackend(root: DomNode | Null) => Backend */
export function elementBackend(root) {
  /** The elements by handle (the root first); a removed one's is null. */
  /** const nodes: (DomNode | Null)[] */
  const nodes = [root];
  /** The handle of each element placed in the tree (its owner's), by the element. */
  /** const placed: Map<DomNode, Number> */
  const placed = new Map();
  /** Each element's text node, once it has text. */
  /** const texts: Map<Number, DomNode> */
  const texts = new Map();
  /** The element of a handle: one removed (or a missing root) has none, and an operation on it
   * throws, as it did on the null it was. */
  /** function at(h: Handle) => DomNode */
  const at = (h) => {
    const el = nodes[handleIndex(h)];
    if (!el) throw new TypeError(`no element for handle ${handleIndex(h)}`);
    return el;
  };
  const SVG = new Set([
    "svg",
    "path",
    "circle",
    "g",
    "line",
    "rect",
    "polyline",
    "defs",
    "linearGradient",
    "radialGradient",
    "stop",
    "text",
    "filter",
    "feTurbulence",
    "feDisplacementMap",
    "feGaussianBlur",
    "feComponentTransfer",
    "feFuncA",
    "feMorphology",
    "feComposite",
    "feColorMatrix",
    "feSpecularLighting",
    "feDistantLight",
    "feMerge",
    "feMergeNode",
    "feOffset",
  ]);
  return {
    root: () => handle(0),
    create: (type, key) => {
      /** const el: DomNode */
      const el = SVG.has(type) ? document.createElementNS("http://www.w3.org/2000/svg", type) : document.createElement(type);
      keys.set(el, key);
      nodes.push(el);
      return handle(nodes.length - 1);
    },
    setText: (h, s) => {
      const had = texts.get(handleIndex(h));
      if (had !== undefined) {
        had.textContent = s;
        return;
      }
      // The element's first text: a text node before its children.
      const el = at(h);
      const t = document.createTextNode(s);
      texts.set(handleIndex(h), t);
      const first = el.firstChild;
      if (first === null) el.appendChild(t);
      else el.insertBefore(t, first);
    },
    setClass: (h, c) => {
      at(h).setAttribute("class", c);
    },
    setAttr: (h, k, v) => {
      at(h).setAttribute(k, v);
    },
    removeAttr: (h, k) => {
      at(h).removeAttribute(k);
    },
    setStyle: (h, k, v) => {
      at(h).style.setProperty(k, v);
    },
    setProp: (h, k, v) => {
      const el = at(h);
      if (k === "checked") el.checked = v === "true";
      else if (k === "disabled") el.disabled = v === "true";
      else if (k === "focus" || k === "select") {
        // "select": focus a text field with its text selected, to type over. Once this flush is
        // done (the element is in the page by then) and before the next event: a part that takes
        // the keyboard in answer to a key or a click has it for the key typed next.
        if (v === "true")
          queueMicrotask(() => {
            el.focus();
            if (k === "select" && el instanceof HTMLInputElement) el.select();
          });
      } else if (k === "reveal") {
        // "reveal": scroll the node into view, only as far as it takes (not at all when it shows).
        if (v === "true")
          requestAnimationFrame(() => {
            if (el.isConnected) el.scrollIntoView({ block: "nearest", inline: "nearest" });
          });
      } else if (k === "scrollLeft" || k === "scrollTop") {
        const scroll = () => {
          if (k === "scrollLeft") el.scrollLeft = Number(v);
          else el.scrollTop = Number(v);
        };
        // Scrolling a node that is not in the document yet is ignored.
        if (el.isConnected) scroll();
        else requestAnimationFrame(() => scroll());
      } else if (typeof Reflect.get(el, k) === "boolean") {
        // A flag (readOnly, indeterminate, …): "true" sets it, anything else clears it (the string
        // "false" stored as it is would be truthy, and set it).
        if (Reflect.get(el, k) !== (v === "true")) Reflect.set(el, k, v === "true");
      } else if (Reflect.get(el, k) !== v) {
        // Any other property, by its name (a record is read by a name written out, so through
        // Reflect). A store strict code refuses (a read-only property) throws, as `el[k] = v` does.
        if (!Reflect.set(el, k, v)) throw new TypeError(`cannot set the property ${k}`);
      }
    },
    append: (p, c) => {
      at(p).appendChild(at(c));
    },
    insert: (p, c, before) => {
      at(p).insertBefore(at(c), at(before));
    },
    remove: (h) => {
      const el = nodes[handleIndex(h)];
      if (el) {
        el.remove();
        placed.delete(el);
      }
      nodes[handleIndex(h)] = null;
      texts.delete(handleIndex(h));
    },
    adopt: (el, key) => {
      // One handle for an element however often it is placed: a placed element that moves keeps
      // its handle, so the record of its old place goes without taking it out.
      const had = placed.get(el);
      if (had !== undefined) return handle(had);
      keys.set(el, key);
      nodes.push(el);
      placed.set(el, nodes.length - 1);
      return handle(nodes.length - 1);
    },
    listen: (h, event, fn) => {
      const el = at(h);
      const events = heard.get(el);
      if (events) events.push(event);
      else heard.set(el, [event]);
      if (event === "resize") {
        // `first`: the element's first size, as it is laid out new (a view opened again).
        let first = true;
        const ro = new ResizeObserver(() => {
          const ev = elementEv(el, first);
          first = false;
          fn(ev);
        });
        ro.observe(el);
        return;
      }
      if (event === "mount") {
        setTimeout(() => fn(elementEv(el, false)), 0);
        return;
      }
      if (event === "wheel") el.addEventListener(event, (e) => fn(enrich(e)), { passive: false });
      else el.addEventListener(event, (e) => fn(enrich(e)));
    },
    paint: (h, fn) => {
      const el = at(h);
      const w = el.clientWidth;
      const hh = el.clientHeight;
      if (w === 0 || hh === 0) return;
      const ctx = canvas2d(el, w, hh);
      ctx.clearRect(0, 0, w, hh);
      fn(ctx, w, hh);
    },
    frame: (fn) => {
      requestAnimationFrame(() => fn());
    },
  };
}
