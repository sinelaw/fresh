# tree — a small retained, reconciling UI library

`tree` is the UI library the web client's panels and chrome are written on.
It is a retained-mode tree in the spirit of
[fresh-ui](https://github.com/sinelaw/fresh/tree/master/crates/fresh-ui):
views are plain functions that describe the whole UI from state on every
frame, and a reconciler applies only what changed to a backend (the DOM in the
browser, an in-memory tree in tests).

It is plain ES modules: no build step, no dependencies, no framework. It is
type-checked with [inty](https://sinelaw.github.io/inty/) from the comments in
the source. It is about 1,200 lines in all.

This README covers the library alone: the three trees, the render loop,
events and gestures, canvases, and how to write widgets on it. It is copied
from the library's upstream; [Fresh's use of it](#fresh-s-use-of-it), at the
end, says what this copy changes and how the web client hosts it.

## Contents

- [Files](#files)
- [Quick start](#quick-start)
- [The model: three trees](#the-model-three-trees)
- [The builder API](#the-builder-api)
- [Keys and identity](#keys-and-identity)
- [The loop: mark and flush](#the-loop-mark-and-flush)
- [Reconciliation](#reconciliation)
- [Events](#events)
- [Gestures](#gestures)
- [Pseudo-events and pseudo-properties](#pseudo-events-and-pseudo-properties)
- [Canvas](#canvas)
- [Placed elements](#placed-elements)
- [Writing widgets](#writing-widgets)
- [Patterns](#patterns)
- [Backends](#backends)
- [Testing with the memory backend](#testing-with-the-memory-backend)
- [Types and type-checking](#types-and-type-checking)
- [Hosting the library](#hosting-the-library)
- [Pitfalls](#pitfalls)
- [Fresh's use of it](#fresh-s-use-of-it)

## Files

| file                 | what                                                                                        | checked                                   |
| -------------------- | ------------------------------------------------------------------------------------------- | ----------------------------------------- |
| `tree.js`            | the description builder (`builder`) and `mount` (reconciliation, the loop)                  | yes                                       |
| `dom.js`             | the browser backend, the event layer, pointer gestures, canvas sizing                       | yes, with the host's browser declarations |
| `memory.js`          | an in-memory backend: the "test renderer"                                                   | yes                                       |
| `types.d.js`         | the library's types: `Builder`, `Desc`, `Backend`, `Ev`, `Ctx`, `Handle`, `NodeIx`, `KS`, … | —                                         |
| `ids.js`, `ids.d.js` | the casts of the nominal types (`handle`, `nodeIx`, …): the identity at runtime             | —                                         |

`dom.js` is the only file that touches the browser. `tree.js` and `memory.js`
run anywhere, Node included.

## Quick start

```html
<div id="app"></div>
<script type="importmap">
  { "imports": { "#tree-ids": "./tree/ids.js" } }
</script>
<script type="module" src="./main.js"></script>
```

```js
// main.js
import { mount } from "./tree/tree.js";
import { domBackend } from "./tree/dom.js";

const state = { count: 0, items: ["a", "b", "c"] };

/** function view(b: Builder) => Undefined */
function view(b) {
  b.open("div", "counter", "counter");
  b.leaf("span", "value", "value", String(state.count));
  b.leaf("button", "inc", "btn", "+1");
  b.on("click", (e) => {
    state.count = state.count + 1;
    ui.mark();
  });
  b.close();

  b.open("ul", "list", "list");
  for (const it of state.items) b.leaf("li", it, "item", it); // keyed by the item
  b.close();
}

const ui = mount(domBackend("app"), view);
ui.flush(); // draw the first frame now
// From here on, anything that changes state calls ui.mark().
```

That is the whole programming model: state in plain objects, a view function
that reads it, and `mark()` after any change.

## The model: three trees

There are three trees, from cheapest to most expensive:

1. **Descriptions** (`Desc`). Plain values that a view writes into a
   `Builder`, rebuilt from scratch on every flush. They have no identity and
   no side effects. They are flat: each node records the index of its parent
   in one array, so a description costs one allocation per node and no nested
   children arrays. A description holds a node's type, key, class, text,
   attributes, styles, properties, event handlers and, for a canvas, its
   painter.

2. **Elements**. Persistent records, one for each node on screen, held by
   `mount` in a map keyed by their path. An element is matched to a
   description by the path of `type:key` pairs from the root
   (`/div:counter/span:value`). It owns the backend handle, the last applied
   class, text, attributes, styles and properties, the handlers the latest
   description holds, and its children's order. Elements survive rebuilds: an
   element is created the first time its path is described and removed on the
   first flush that does not describe it.

3. **The backend tree**. The platform's own nodes (DOM elements, or memory
   records), reached only through a `Backend`: a dozen primitive operations on
   numeric handles. Nothing else in the library touches the platform.

State flows down: views are functions of state, and data comes in as
arguments. Events flow up: handlers are callbacks in the description. There
are no signals, observers, hooks, component instances or virtual-DOM diffs of
nested objects. Anything that changes calls `mark()`, and the next frame
rebuilds every description and reconciles it against the elements.

## The builder API

A view is a function `(b: Builder) => Undefined`. Components are functions
`(b: Builder, ...args) => Undefined` that it calls. The builder keeps a stack
of open nodes over the flat buffer.

| call                           | does                                                                              |
| ------------------------------ | --------------------------------------------------------------------------------- |
| `b.open(type, key, cls)`       | opens a node that will have children; it becomes the current node                 |
| `b.close()`                    | closes the innermost open node; the node just closed becomes the current node     |
| `b.leaf(type, key, cls, text)` | adds a childless node with text; it becomes the current node                      |
| `b.text(s)`                    | sets the current node's text                                                      |
| `b.attr(name, value)`          | sets an attribute (`title`, `aria-label`, `data-*`, an SVG `d`, …)                |
| `b.style(name, value)`         | sets an inline style or CSS custom property (`"left"`, `"--v"`)                   |
| `b.prop(name, value)`          | sets a DOM property (`value`, `checked`, `disabled`) or a pseudo-property (below) |
| `b.on(event, fn)`              | adds a handler for a DOM event or a pseudo-event                                  |
| `b.canvas(key, cls, paint)`    | adds a `<canvas>` whose pixels `paint(ctx, w, h)` draws after the flush           |
| `b.place(key, node)`           | puts `node`, an element its owner made, here; the tree never looks inside it      |
| `b.nodes()`                    | the flat description buffer (what `mount` reads)                                  |

`type` is a tag name (`div`, `button`, `svg`, `path`, …). `cls` is the whole
class string. All values are strings: the backends set them as given.

Modifiers (`text`, `attr`, `style`, `prop`, `on`) apply to the **current
node**: the one just opened, added as a leaf, or closed:

```js
b.open("div", "row", "row sel"); // type, key, class
b.on("click", (e) => select(i)); // applies to the div just opened
b.leaf("span", "name", "", name); // type, key, class, text
b.attr("title", fullName); //        applies to the span
b.close();
b.style("top", "12px"); //           after close(): applies to the div again
```

That last rule lets a component write a node's children first and its
modifiers last, once it knows what they are.

A node's text and its children can both be set. In the DOM the text comes
first, before the child elements.

## Keys and identity

Each element is named by its path: its parent's path plus `/type:key`. That
path decides whether a node is the same one as last frame (updated in place)
or a new one (created).

- **Keyed nodes** (`key` not empty) keep their element however their siblings
  move. Key list items by what they show (an id, a name), not by their
  index, so a reordered list moves elements rather than rewriting them all.
- **Keyless nodes** (`key` `""`) are keyed by their position among their
  siblings _of the same type_ (`@0`, `@1`, …). Fine for static structure;
  wrong for lists that reorder.
- **Repeated keys** among siblings are told apart by occurrence: `x`, `x#1`,
  `x#2`. Every child still gets an element of its own and nothing leaks, but
  keys are meant to be unique among siblings.
- **Keys are local to their parent.** A component that opens one node with
  its own key can key its insides freely (`"label"`, `"ring"`) without
  clashing with another instance.
- **Changing a node's type, key or any ancestor's** gives it a new path: the
  old element is removed and a new one created. Its DOM state (focus, scroll,
  a text field's caret) goes with it. Keep paths stable for anything that
  holds such state.

The DOM backend remembers each node's key and the events its view listens to
(`nodeKey(el)`, `nodeEvents(el)` in `dom.js`), so a host can walk the live DOM
and name what is on screen by its views' keys.

## The loop: mark and flush

`mount(backend, view)` returns a `Ui`:

```js
const ui = mount(backend, view);
ui.flush(); // rebuild and reconcile now, synchronously
ui.mark(); //  rebuild and reconcile on the next frame
ui.stats(); // { elements, flushes, created }: for tests and debugging
```

- `mark()` schedules one flush on the backend's next frame
  (`requestAnimationFrame` in the DOM backend). Any number of `mark()` calls
  before that frame make one flush. Call it after any change to state: in an
  event handler, when a network message arrives, when a timer fires.
- `flush()` does the work now: it calls `view` with a fresh builder, matches
  the description to the elements, applies the differences to the backend,
  removes the elements no longer described, then runs the canvas painters.
  Call it once after `mount` for the first frame, and in tests.

A host usually makes one `invalidate()` the whole program calls, wired to
`mark` once the tree is mounted:

```js
export const hooks = { mark: null };
export function invalidate() {
  const mark = hooks.mark;
  if (mark) mark();
}

// at startup
const ui = mount(domBackend("app"), root);
hooks.mark = ui.mark;
ui.flush();
```

There is no partial redraw. Each frame rebuilds every description, but only
the differences reach the backend: an unchanged rebuild does no backend
operations at all. A whole UI can be redrawn this way while reports arrive
many times a second, each calling `invalidate()` (`mark()` folds them into one
flush a frame). Keep views cheap by caching what they derive from state (for example by a revision counter) and by emitting
nodes only for what is visible.

## Reconciliation

For each described node, in order, the reconciler:

1. finds its element by path, or creates one with `backend.create(type, key)`;
2. updates class, text, attributes and styles, each only if it changed. An
   attribute no longer described is removed. A style no longer described is
   set to `""`;
3. binds handlers (see [Events](#events));
4. reconciles the node's children, recursively;
5. sets its properties, after its children, so a `<select>`'s `value` finds
   its `<option>`s;
6. re-attaches the node's children only if their order changed. It finds the
   longest run of children already in order (`increasingRun`, a longest
   increasing subsequence) and moves only the others. A moved DOM node is
   repainted, and a scrolled one loses its scroll position, so moving as few
   as possible matters.

After the tree is walked, elements not described this flush are removed from
the backend, and canvases are painted.

Properties are compared with what the description said last, not with the
live DOM. A property is set only when the described value changes, and a
property no longer described is not reset. Two cases are handled specially,
both for fields the user edits under the description:

- after a `change` event on an element, its remembered properties are
  forgotten, so the next flush sets them again. A picker described with
  `value ""` ("Add…") reads `""` again after the user picks.
- an `input` event records the value typed as the element's last `value`. A
  text box whose description goes back to `""` (cleared on Enter, before any
  flush saw the text) is emptied.

## Events

`b.on(event, fn)` takes any DOM event name (`click`, `pointerdown`,
`keydown`, `wheel`, `input`, `change`, `contextmenu`, …) and the
pseudo-events `mount` and `resize`.

The backend binds **one listener per element and event type**, the first time
a description gives that element a handler for it. The listener calls
whatever handler the _latest_ description holds. Handlers can close over the
current frame's values without going stale, and are never unbound by hand. A
handler the description stops giving is simply not called.

Every handler gets an `Ev`, not the browser's event. `dom.js` copies the
event's fields and adds what a view needs to know about its target, so view
code never touches DOM nodes:

| field                                                               | what                                                                                  |
| ------------------------------------------------------------------- | ------------------------------------------------------------------------------------- |
| `clientX`, `clientY`, `offsetX`, `offsetY`, `movementX/Y`           | the pointer, as the browser gives it                                                  |
| `button`, `buttons`, `pointerId`, `pointerType`, `isPrimary`        | the pointer and its buttons (`pointerType`: `mouse`, `pen`, `touch`)                  |
| `deltaX`, `deltaY`                                                  | the wheel                                                                             |
| `key`, `code`, `repeat`, `shiftKey`, `ctrlKey`, `metaKey`, `altKey` | the keyboard                                                                          |
| `detail`, `timeStamp`                                               | click count; when                                                                     |
| `targetLeft`, `targetTop`, `targetWidth`, `targetHeight`            | the listening element's box (`getBoundingClientRect`)                                 |
| `scrollLeft`, `scrollTop`                                           | the listening element's scroll                                                        |
| `value`, `checked`                                                  | the target field's value (as a string) and checked state                              |
| `typing`                                                            | the target takes typed text (an input, textarea, select, contenteditable or terminal) |
| `terminal`                                                          | the target is inside the terminal                                                     |
| `onControl`                                                         | the target is inside a control (a button, field or link)                              |
| `first`                                                             | for `resize`: this is the element's first size                                        |
| `inside`                                                            | a focus or pointer moving within the listening element (`relatedTarget` is in it)     |
| `preventDefault()`, `stopPropagation()`                             | passed through to the browser's event                                                 |

Positions within an element are `e.clientX - e.targetLeft` and
`e.clientY - e.targetTop` (add `e.scrollLeft` / `e.scrollTop` for a scrolled
one). That is how editors hit-test.

An event that reaches several listeners (as it bubbles) is enriched once and
every listener gets the same `Ev`.

`wheel` and `touch*` listeners are not passive, so handlers can call
`preventDefault()`.

For events on the window, such as global keys, a resize or the first gesture
that may start audio, use `listenWindow(type, fn)`. It enriches its events the
same way. `listen(domNode, type, fn)` does the same for a node the tree does
not own.

`typing`, `terminal` and `onControl` come from two selectors at the top of
`dom.js`, the one place the library knows a little of its host: `TERMINAL`
(`.xterm`, whose keys are typed) and `CONTROLS` (`button, select, input,
textarea, a`). Another host changes them there.

## Gestures

`dom.js` exports helpers for pointer gestures. Each one starts from the `Ev`
of a `pointerdown`:

- **`drag(start, onMove, onUp)`** follows one pointer on the window until it
  is released or cancelled. It follows only the pointer that started it:
  other fingers are drags of their own. `onMove` and `onUp` get enriched
  `Ev`s. This is the basis of every slider, drag and splitter.

  ```js
  b.on("pointerdown", (e) => {
    e.preventDefault();
    const y0 = e.clientY;
    const v0 = value;
    drag(
      e,
      (m) => {
        setValue(clamp01(v0 + (y0 - m.clientY) / 180));
        invalidate();
      },
      (u) => commit()
    );
  });
  ```

- **`pressOrTap(e, act)`**: a mouse or pen acts at once. A finger acts only if
  it is lifted without moving more than 10 px (a tap), so a finger on a
  scrollable editor scrolls it instead.
- **`pressOrSweep(e, act)`**: like `pressOrTap`, for an element a finger
  scrolls only up and down (`touch-action: pan-y`). A tap acts as
  `act(e, false)`. A finger first moved sideways acts as `act(e, true)`, as
  the start of a drag, from where it was pressed. A finger first moved up or
  down scrolls.
- **`holdStill(e, ms, act)`**: a finger held still for `ms` (a long press)
  runs `act`, after ending any drag the press began. A move or a lift before
  then cancels it. It does nothing for a mouse or pen.
- **`capturePointer(el, id)`**: `setPointerCapture`, ignoring failures.

The touch helpers send a synthetic `pointerup` (or `pointermove`) to the
window when they act late, so a `drag` the action starts ends (or follows the
finger) correctly.

## Pseudo-events and pseudo-properties

Some things a view needs have no DOM event or property, or need timing the
description cannot express. They have names of their own.

Pseudo-events (`b.on(...)`):

- **`mount`**: called once, just after the element is created. Use it to
  measure a node or hand it to a library that needs the real element.
- **`resize`**: called by a `ResizeObserver` whenever the element's box
  changes, and once at its first size (`e.first` is `true` then). Use it for
  views that lay themselves out from their own size. Store the size in state
  and `mark()`.

Pseudo-properties (`b.prop(name, "true")`). Each acts when its value changes
to `"true"`, so it acts once when it appears, and again only if it is removed
and described again:

- **`focus`**: focus the element (after the flush).
- **`select`**: focus a text field with its text selected, ready to type over.
- **`reveal`**: scroll the element into view, only as far as it takes (not at
  all if it shows), on the next frame.
- **`scrollLeft`, `scrollTop`** (a number as a string): set the element's
  scroll, on the next frame if it is not yet in the document.

The DOM properties `checked` and `disabled` take `"true"` / `"false"`. Any
other property name is set on the element as given (`value`, `indeterminate`,
`volume`, …).

## Canvas

`b.canvas(key, cls, paint)` describes a `<canvas>` for per-pixel content
(waveforms, previews, meters, spectra). After every flush the backend:

1. reads the canvas's CSS box (`clientWidth` × `clientHeight`) and does
   nothing if either is 0;
2. sizes its pixel buffer to the box times the device pixel ratio;
3. scales the 2D context so drawing is in CSS pixels, and clears it;
4. calls `paint(ctx, w, h)` with that context and the box's size.

The canvas's size comes from CSS or from the view's styles (`b.style("width",
…)` and `b.style("height", …)` after `b.canvas`), never from its pixel buffer.
A canvas sized by its container follows it.

Painters run on every flush, so they should be cheap and should draw from
state alone. `Ctx` is the browser's `CanvasRenderingContext2D`. `roundRect`
falls back to a plain rectangle where the browser lacks it.

`canvas2d(canvasNode, w, h)` and `pixelRatio()` are exported for canvases the
tree does not own (offscreen rendering, exports).

## Placed elements

Some content is not the tree's to describe: an editor's rows written as HTML
strings, a terminal library's screen, a document's text. Its owner makes the
element, keeps it and fills it; `b.place(key, node)` puts that element where
the view says:

```js
b.open("div", pane.id, "pane" + (active ? " active" : ""));
tabStrip(b, pane); //                described, reconciled
b.place("surface", pane.surface); // the pane's own: rows, carets, scrollbar
b.close();
```

- The tree sets nothing on a placed element (class, text, attributes, styles,
  handlers) and reconciles nothing inside it. Its owner does all of that.
- It is a leaf: a `place` has no children and no modifiers.
- It moves like any other node: a view that places it under another parent
  moves it there (the backend keeps one handle per element, so the record of
  its old place goes without taking it out of the page).
- A different element placed at the same path takes the old one's place; the
  old one is taken out unless the view placed it somewhere else.
- A view that stops placing it takes it out of the page. The owner still
  holds it and may place it again.

The memory backend shows a placed element as `placed:<key>` in a dump.

## Writing widgets

There is no component class and no component state. A widget is a function
that writes descriptions into the builder:

```js
/** function name(b: Builder, spec: SomeSpec) => Undefined */
```

The conventions:

- **One root node, keyed by the caller.** Open one node with a key the caller
  passes (`spec.key`). The widget can then key its insides with fixed names,
  and two instances never clash.
- **Values in, changes out.** The widget gets the current value as an
  argument and reports changes through a callback (`onSet`). It never writes
  the program's state itself. The caller decides what a change means (an
  edit, an undo step, a network message) and calls `mark()` or `invalidate()`.
- **A spec record past three or four arguments.** `slider(b, { key, value,
  label, dflt, onSet, … })` reads better than ten positional strings,
  and inty checks every field.
- **Styling through classes and custom properties.** Put the value in a CSS
  custom property (`b.style("--v", "0.42")`) and let the stylesheet draw it
  (a rotation, a fill height). The description changes one style; the browser
  does the rest.
- **Interaction state in module-level records.** What only matters during a
  gesture (which slider is dragged or hovered) lives in a small object in the
  widget's module, not in an element: `const dragged = { id: "" }`. It
  survives rebuilds because modules do.
- **Accessibility through attributes.** `role`, `aria-valuenow`,
  `aria-label` and `title` are ordinary `b.attr` calls.

A self-contained example: a vertical slider that drags, steps with the wheel,
and resets on double click.

```js
import { drag } from "./tree/dom.js";

/** type SliderSpec = { key: String, value: Number, dflt: Number, label: String, onSet: (Number) => Undefined } */

/** function clamp01(v: Number) => Number */
function clamp01(v) {
  return Math.max(0, Math.min(1, v));
}

/** function slider(b: Builder, s: SliderSpec) => Undefined */
export function slider(b, s) {
  b.open("div", s.key, "slider");
  b.attr("role", "slider");
  b.attr("aria-label", s.label);
  b.attr("aria-valuenow", String(Math.round(s.value * 100)));
  b.style("--v", s.value.toFixed(4)); // the stylesheet places the thumb from --v
  b.on("pointerdown", (e) => {
    e.preventDefault();
    const y0 = e.clientY;
    const v0 = s.value;
    drag(
      e,
      (m) => s.onSet(clamp01(v0 + (y0 - m.clientY) / (m.shiftKey ? 900 : 180))),
      (u) => undefined
    );
  });
  b.on("wheel", (e) => {
    e.preventDefault();
    s.onSet(clamp01(s.value - e.deltaY / 2000));
  });
  b.on("dblclick", (e) => s.onSet(s.dflt));
  b.leaf("div", "track", "slider-track", "");
  b.leaf("div", "thumb", "slider-thumb", "");
  b.leaf("span", "label", "slider-label", s.label);
  b.close();
}

// In a view:
slider(b, {
  key: "gain",
  value: state.gain,
  dflt: 0.8,
  label: "Gain",
  onSet: (v) => {
    state.gain = v;
    ui.mark();
  },
});
```

Each `onMove` above reads `v0`, the value when the drag began. The handler
from the frame the drag started in stays the one running for the whole
gesture, so a value read from `s` there would be stale. Capture what you need
at the start of a gesture.

## Patterns

These are not library features but ways to use it that keep large views
fast:

- **One layout for drawing and hit-testing.** Dense views compute one layout (the rectangles of what is visible) and
  read it both to emit nodes and to find what a pointer hit. They emit nodes
  only for what is in view.
- **Canvas only for per-pixel content.** Rows, items and controls are
  elements (they get events, CSS and accessibility). Images and previews
  drawn per pixel are canvases.
- **Cache derived data by a revision counter.** A view that derives something
  expensive from the document (a layout) keeps it with the
  revision it was made from and reuses it until that changes. Rebuilding
  descriptions is cheap; recomputing what they show need not happen each
  frame.
- **Transient UI as state.** Menus, toasts, dialogs and tooltips are values
  in state (which menu is open, at what point) that the root view draws, not
  nodes created imperatively. Closing one is clearing a field and calling
  `mark()`.
- **One root view composes everything.** A shell view calls each panel's
  view in turn. There is one `mount` for the whole page.

## Backends

A backend is a record of primitive operations on numeric handles
(`Backend` in `types.d.js`):

| operation                              | does                                                  |
| -------------------------------------- | ----------------------------------------------------- |
| `root()`                               | the handle of the node the tree is mounted in         |
| `create(type, key)`                    | a new, detached node; returns its handle              |
| `setText(h, s)`, `setClass(h, c)`      | its text, its class                                   |
| `setAttr(h, k, v)`, `removeAttr(h, k)` | an attribute                                          |
| `setStyle(h, k, v)`                    | an inline style (`""` removes it)                     |
| `setProp(h, k, v)`                     | a property or pseudo-property                         |
| `append(p, c)`, `insert(p, c, before)` | attach (or move) a child                              |
| `remove(h)`                            | detach and drop a node                                |
| `listen(h, event, fn)`                 | bind the one listener of an element for an event type |
| `adopt(node, key)`                     | the handle of an element its owner made (one per element, however often placed) |
| `paint(h, painter)`                    | run a canvas painter                                  |
| `frame(fn)`                            | run `fn` on the next frame                            |

Two backends ship with the library:

- **`domBackend(rootId)`** (`dom.js`) mounts into the element with that id. It
  creates SVG elements (`svg`, `path`, `g`, `circle`, `linearGradient`, the
  `fe*` filters, …) in the SVG namespace and everything else as HTML. An
  operation on a removed handle throws.
- **`memoryBackend()`** (`memory.js`) keeps the tree in memory for tests.

A backend wrapped to observe it is still a backend. The tests spread the
memory backend into a record whose `append` and `insert` count moves.

## Testing with the memory backend

```js
import { mount } from "../tree/tree.js";
import { memoryBackend, blankEvent } from "../tree/memory.js";

const state = { items: ["a", "b"], clicks: 0 };
const mem = memoryBackend();
const ui = mount(mem.backend, (b) => {
  b.open("ul", "", "list");
  for (const it of state.items) {
    b.leaf("li", it, "item", it);
    b.on("click", (e) => {
      state.clicks = state.clicks + 1;
    });
  }
  b.close();
});

ui.flush();
console.assert(mem.dump() === 'ul.list\n  li.item "a"\n  li.item "b"\n');

mem.fire("item", "click", blankEvent()); // the first live node with class "item"
console.assert(state.clicks === 1);

const ops = mem.ops();
ui.flush();
console.assert(mem.ops() === ops); // an unchanged rebuild does nothing
```

`memoryBackend()` returns:

- `backend`: the `Backend` to mount;
- `dump()`: the tree as indented text, one node a line: `type.class "text"
[attr=value]`;
- `ops()`: how many mutating operations ran (to assert a flush did nothing,
  or little);
- `fire(cls, event, ev)`: call the handler for `event` of the first live node
  with that class; `false` if there is none;
- `nodes()`: the raw node records (type, class, text, attributes, styles,
  properties, children, alive), for finer assertions.

`blankEvent()` is an `Ev` with every field zero or empty (a primary mouse
pointer). Spread it to set what a test needs:
`{ ...blankEvent(), key: "Enter" }`.

`mark()` on the memory backend queues the flush and never runs it. Tests call
`flush()` themselves.

The library's tests are in `../test/tree.test.mjs`: rendering, in-place
updates, keyed reordering, disposal, handler dispatch, minimal moves, repeated
keys, and the picker and text-box cases above. Run them with:

```sh
node --test crates/fresh-editor/web-client/app/test/tree.test.mjs
```

## Types and type-checking

The library is checked by [inty](https://sinelaw.github.io/inty/) from
comments in the source:

```js
/** function mount(backend: Backend, view: (Builder) => Undefined) => Ui */
```

`types.d.js` declares the shared types (`Builder`, `Desc`, `Backend`, `Ev`,
`Ctx`, `Listener`, `Painter`, `KS`) and two nominal types: `Handle` (a
backend node) and `NodeIx` (an index into a description buffer). The checker
keeps them apart from plain numbers. You make and unwrap them with the casts
in `#tree-ids` (`handle`, `handleIndex`, `nodeIx`, `nodeIndex`). At runtime
the casts are the identity function (`ids.js`); `ids.d.js` gives their types.

A host loads `types.d.js` with `--lib` before its own declarations, which may
then use `Builder`, `Ev` and the rest:

```sh
inty --lib tree/types.d.js --lib types/browser.d.js … $(git ls-files '*.js')
```

`dom.js` is checked with inty's DOM declarations and the host's additions:
`document.createElementNS` and the `PointerEvent` constructor, which inty's
standard library lacks.

## Hosting the library

To use `tree/` in a page or in Node:

1. **Map `#tree-ids`** to `tree/ids.js`: an import map in the page
   (`<script type="importmap">`), `"imports"` in `package.json` for Node, and
   `"paths"` to `tree/ids.d.js` in `inty.json` for the checker.
2. **Mount once** with `mount(domBackend("app"), view)`, wire `ui.mark` to the
   program's `invalidate()`, and call `ui.flush()` for the first frame.
3. **Adjust `CONTROLS` and `TERMINAL`** at the top of `dom.js` if your
   controls and your terminal (if any) use other selectors.
4. **Optionally re-export** the DOM helpers through a platform module, so
   application code imports them from one place.

## Pitfalls

- **Don't call `mark()` from inside a view.** A flush clears its queued flag
  before it calls the view, so a `mark()` there schedules another flush, every
  frame, forever. Views only read state; handlers, timers and network
  callbacks change it.
- **Don't key list items by index** if the list can reorder or have items
  inserted. Use what identifies the item.
- **Don't let a node's path change** if it holds DOM state the user cares
  about (focus, a caret, a scroll position). Changing its type, key or
  parent recreates it.
- **Capture gesture start values.** Handlers bound in a `pointerdown` keep
  the values of that frame for the whole drag (see
  [Writing widgets](#writing-widgets)).
- **Removing a property from a description does not reset it.** Describe the
  value you want (`b.prop("disabled", "false")`) rather than leaving it out.
- **Don't reach into the DOM from views.** Everything a handler needs about
  its element is on the `Ev`. Anything else belongs in a pseudo-event
  (`mount`, `resize`) or a pseudo-property.
- **Pseudo-properties act when they change.** `prop("focus", "true")` described
  every frame focuses once. To focus again, stop describing it for one frame,
  or tie it to state that changes.

## Fresh's use of it

This copy lives in `crates/fresh-editor/web-client/app/tree/`. It differs
from its upstream in what fresh's checker and pages need:

- `dom.js`'s elements are inty's `Element`s (`DomNode` in `types.d.js`), and
  its events inty's `DomEvent`s; fresh's `web-client/types/browser.d.js`
  adds `document.createElementNS`, the `PointerEvent` constructor, and the
  element members later inty revisions declare (`isContentEditable`,
  `scrollIntoView`'s options). It loads before `types.d.js`, whose
  `DomNode` is that element.
- A new text node is made with its text, and goes in with `appendChild`
  when the element has no children (inty's `insertBefore` takes no null).
- `CONTROLS` names the browser's own controls only.
- An event says where the caret is in the text field it is on (`caret`:
  its `selectionStart`, -1 for no field), for the plugins' widget panels'
  fields (`js/widget_runtime.js`).

The page maps `#tree-ids` in `index.html`, Node in `web-client/package.json`,
the checker in `web-client/inty.json`; `typecheck.sh` loads `types.d.js`
between the browser's declarations and fresh's own. The web client draws its panels and chrome on it; a buffer's
rows stay HTML strings, which the row painter writes itself.
