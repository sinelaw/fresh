// A small retained, reconciling UI tree — in the spirit of fresh-ui
// (https://github.com/sinelaw/fresh/tree/master/crates/fresh-ui).
//
// Three layers, in order of cost:
//
//  1. Descriptions (`Desc`) — plain values rebuilt from state on every
//     flush. They have no identity and no side effects. They are *flat*: each
//     node names its parent's index, so building one costs one allocation.
//  2. Elements — persistent records matched to descriptions by their path of
//     (type, key) pairs. They own the backend handle, the last applied
//     properties and the current event handlers, and they survive rebuilds.
//  3. The backend — a set of primitive operations on numeric handles (the
//     DOM in the browser, ./dom.js; an in-memory tree in tests, ./memory.js).
//     Nothing else touches the platform.
//
// State flows down (a view is a function of state writing descriptions),
// events flow up (handlers are callbacks in the description). There are no
// signals and no observers: anything that changes calls `mark()`, and the
// next frame rebuilds and reconciles everything.

import { nodeIx, nodeIndex } from "#tree-ids";

/** function noPaint(g: Ctx, w: Number, h: Number) => Undefined */
function noPaint(g, w, h) {}

/** The description builder: a stack of open nodes over a flat buffer. */
/** function builder() => Builder */
export function builder() {
  /** const nodes: Desc[] */
  const nodes = [];
  /** const stack: NodeIx[] */
  const stack = [];
  let current = -1;

  /** function add(type: String, key: String, cls: String) => Undefined */
  function add(type, key, cls) {
    const parent = stack.length > 0 ? stack[stack.length - 1] : nodeIx(-1);
    nodes.push({ parent: parent, type: type, key: key, cls: cls, text: "", attrs: [], styles: [], props: [], on: [], paint: noPaint, canvas: false, node: [] });
    current = nodes.length - 1;
  }

  return {
    open: (type, key, cls) => {
      add(type, key, cls);
      stack.push(nodeIx(current));
    },
    close: () => {
      // Modifiers after close() apply to the node just closed.
      const closed = stack.pop();
      if (closed !== undefined) current = nodeIndex(closed);
    },
    leaf: (type, key, cls, text) => {
      add(type, key, cls);
      nodes[current].text = text;
    },
    text: (s) => {
      if (current >= 0) nodes[current].text = s;
    },
    attr: (k, v) => {
      if (current >= 0) nodes[current].attrs.push({ key: k, value: v });
    },
    style: (k, v) => {
      if (current >= 0) nodes[current].styles.push({ key: k, value: v });
    },
    prop: (k, v) => {
      if (current >= 0) nodes[current].props.push({ key: k, value: v });
    },
    on: (event, fn) => {
      if (current >= 0) nodes[current].on.push({ event: event, fn: fn });
    },
    canvas: (key, cls, paint) => {
      add("canvas", key, cls);
      nodes[current].paint = paint;
      nodes[current].canvas = true;
    },
    place: (key, node) => {
      add("placed", key, "");
      nodes[current].node = [node];
    },
    nodes: () => nodes,
  };
}

// ------------------------------------------------------------ reconciliation

/** type Elem = {
 *   path: String,
 *   handle: Handle,
 *   type: String,
 *   cls: String,
 *   text: String,
 *   attrs: KS[],
 *   styles: KS[],
 *   props: KS[],
 *   on: Listener[],
 *   bound: String[],
 *   order: String[],
 *   seen: Number,
 *   node: DomNode[],
 * } */

/** function sameKS(a: KS[], b: KS[]) => Boolean */
function sameKS(a, b) {
  if (a.length !== b.length) return false;
  for (let i = 0; i < a.length; i++) {
    if (a[i].key !== b[i].key || a[i].value !== b[i].value) return false;
  }
  return true;
}

/** Whether two placed elements (lists of at most one) are the same element. */
/** function sameNode(a: DomNode[], b: DomNode[]) => Boolean */
function sameNode(a, b) {
  if (a.length !== b.length) return false;
  for (let i = 0; i < a.length; i++) {
    if (a[i] !== b[i]) return false;
  }
  return true;
}

/** function findKS(list: KS[], key: String) => String? */
function findKS(list, key) {
  const e = list.find((x) => x.key === key);
  return e ? e.value : undefined;
}

/**
 * Which of `at` (positions, -1 for none) make up a longest strictly increasing run:
 * the children that can stay where they are.
 */
/** function increasingRun(at: Number[]) => Boolean[] */
export function increasingRun(at) {
  // tails[k]: the index in `at` ending the best run of length k + 1 found so far.
  /** const tails: Number[] */
  const tails = [];
  /** const prev: Number[] */
  const prev = at.map((_) => -1);
  for (let i = 0; i < at.length; i++) {
    if (at[i] < 0) continue;
    let lo = 0;
    let hi = tails.length;
    while (lo < hi) {
      const mid = (lo + hi) >> 1;
      if (at[tails[mid]] < at[i]) lo = mid + 1;
      else hi = mid;
    }
    if (lo > 0) prev[i] = tails[lo - 1];
    if (lo === tails.length) tails.push(i);
    else tails[lo] = i;
  }
  const stay = at.map((_) => false);
  let k = tails.length > 0 ? tails[tails.length - 1] : -1;
  while (k >= 0) {
    stay[k] = true;
    k = prev[k];
  }
  return stay;
}

/** type Ui = {
 *   mark: () => Undefined,
 *   flush: () => Undefined,
 *   stats: () => { elements: Number, flushes: Number, created: Number },
 * } */

/** Mount a view onto a backend. */
/** function mount(backend: Backend, view: (Builder) => Undefined) => Ui */
export function mount(backend, view) {
  const elems = new Map();
  let generation = 0;
  let flushes = 0;
  let created = 0;
  let queued = false;
  const rootPath = "";
  /** const rootElem: Elem */
  const rootElem = {
    path: rootPath,
    handle: backend.root(),
    type: "root",
    cls: "",
    text: "",
    attrs: [],
    styles: [],
    props: [],
    on: [],
    bound: [],
    order: [],
    seen: 0,
    node: [],
  };

  /** A new element for `d` at `path`, named `key` to the backend (which hears it too, so a host
   * can name what is on screen by its keys). A placed element is its owner's: the backend takes
   * it as it is. */
  /** function make(path: String, d: Desc, key: String) => Elem */
  function make(path, d, key) {
    const handle = d.node.length > 0 ? backend.adopt(d.node[0], key) : backend.create(d.type, key);
    created = created + 1;
    /** const el: Elem */
    const el = { path: path, handle: handle, type: d.type, cls: "", text: "", attrs: [], styles: [], props: [], on: [], bound: [], order: [], seen: 0, node: d.node };
    elems.set(path, el);
    return el;
  }

  /** function update(el: Elem, d: Desc) => Undefined */
  function update(el, d) {
    const h = el.handle;
    if (el.cls !== d.cls) {
      backend.setClass(h, d.cls);
      el.cls = d.cls;
    }
    if (el.text !== d.text) {
      backend.setText(h, d.text);
      el.text = d.text;
    }
    if (!sameKS(el.attrs, d.attrs)) {
      for (const a of el.attrs) {
        if (findKS(d.attrs, a.key) === undefined) backend.removeAttr(h, a.key);
      }
      for (const a of d.attrs) {
        if (findKS(el.attrs, a.key) !== a.value) backend.setAttr(h, a.key, a.value);
      }
      el.attrs = d.attrs;
    }
    if (!sameKS(el.styles, d.styles)) {
      for (const s of el.styles) {
        if (findKS(d.styles, s.key) === undefined) backend.setStyle(h, s.key, "");
      }
      for (const s of d.styles) {
        if (findKS(el.styles, s.key) !== s.value) backend.setStyle(h, s.key, s.value);
      }
      el.styles = d.styles;
    }
    // Handlers: bind one backend listener per event type; it dispatches to
    // whatever handler the latest description holds.
    el.on = d.on;
    for (const l of d.on) {
      if (!el.bound.includes(l.event)) {
        el.bound.push(l.event);
        const ev = l.event;
        backend.listen(h, ev, (e) => {
          // A change is the user setting a property the description holds (a select's value, an
          // input's text): forget the properties set, so the next flush puts back what the
          // description says — a picker that always reads "Add…" reads it again.
          if (ev === "change") el.props = [];
          // Typing changes the value under the description: note what the box holds now, so the
          // next flush puts back what the description says even when it says what it said last
          // (the box emptied on Enter, before a flush saw the text typed).
          if (ev === "input" && findKS(el.props, "value") !== undefined && e.value !== undefined) {
            el.props = el.props.map((p) => (p.key === "value" ? { key: "value", value: String(e.value) } : p));
          }
          const cur = el.on.find((x) => x.event === ev);
          if (cur) cur.fn(e);
        });
      }
    }
  }

  /** DOM properties go last: a select's value needs its options. */
  /** function updateProps(el: Elem, d: Desc) => Undefined */
  function updateProps(el, d) {
    if (!sameKS(el.props, d.props)) {
      for (const p of d.props) {
        if (findKS(el.props, p.key) !== p.value) backend.setProp(el.handle, p.key, p.value);
      }
      el.props = d.props;
    }
  }

  function flush() {
    queued = false;
    flushes = flushes + 1;
    generation = generation + 1;
    const b = builder();
    view(b);
    const nodes = b.nodes();
    // Children of each node, root first (index -1 stored at the end).
    /** const kids: Number[][] */
    const kids = nodes.map((_) => []);
    /** const rootKids: Number[] */
    const rootKids = [];
    for (let i = 0; i < nodes.length; i++) {
      const p = nodeIndex(nodes[i].parent);
      if (p < 0) rootKids.push(i);
      else kids[p].push(i);
    }
    /** const paths: String[] */
    const paths = nodes.map((_) => "");
    /** const painters: Number[] */
    const painters = [];
    /** Placed elements another took the place of, this flush (gone unless placed elsewhere). */
    /** const swapped: Elem[] */
    const swapped = [];

    /** function place(parent: Elem, children: Number[]) => Undefined */
    function place(parent, children) {
      /** const order: String[] */
      const order = [];
      /** Children made this flush (not in the backend's tree yet). */
      /** const fresh: String[] */
      const fresh = [];
      const counts = new Map();
      /** Paths given to children so far: each is one element. */
      const taken = new Map();
      for (const i of children) {
        const d = nodes[i];
        let key = d.key;
        if (key === "") {
          const n = counts.get(d.type) ?? 0;
          counts.set(d.type, n + 1);
          key = `@${n}`;
        }
        // A key repeated among siblings names its next occurrence ("x", "x#1",
        // …): two children never share an element (the first's would be lost
        // to the reconciler and stay in the backend's tree, one more each flush).
        const base = `${parent.path}/${d.type}:${key}`;
        let path = base;
        let again = 0;
        while (taken.get(path) !== undefined) {
          again = again + 1;
          path = `${base}#${again}`;
        }
        taken.set(path, true);
        paths[i] = path;
        // A placed element another one has taken the place of: the old one goes, the new one
        // comes in.
        const had = elems.get(path);
        if (had !== undefined && !sameNode(had.node, d.node)) {
          swapped.push(had);
          elems.delete(path);
        }
        const el = elems.get(path) ?? make(path, d, again > 0 ? `${key}#${again}` : key);
        if (el.seen === 0) fresh.push(path);
        el.seen = generation;
        order.push(path);
        // Inside a placed element is its owner's: nothing is reconciled there.
        if (d.node.length > 0) continue;
        update(el, d);
        if (d.canvas) painters.push(i);
        place(el, kids[i]);
        updateProps(el, d);
      }
      // Re-attach children only when their order changed, or one is new here (a placed
      // element that took another's place keeps its path, but is not in the tree yet).
      let same = fresh.length === 0 && order.length === parent.order.length;
      if (same) {
        for (let i = 0; i < order.length; i++) {
          if (order[i] !== parent.order[i]) {
            same = false;
            break;
          }
        }
      }
      if (!same) {
        arrange(parent, order, fresh);
        parent.order = order;
      }
    }

    /**
     * Put `parent`'s children in `order`, moving as few as it takes: the longest run
     * already in order stays where it is, and only the rest are inserted around it.
     * (A node moved is a node taken out and put back: a browser paints it again, and
     * a scrolled one is back at its top.) Children no longer described are left for
     * the disposal below.
     */
    /** function arrange(parent: Elem, order: String[], fresh: String[]) => Undefined */
    function arrange(parent, order, fresh) {
      // Where each child was before (-1: new here).
      const at = order.map((path) => (fresh.includes(path) ? -1 : parent.order.indexOf(path)));
      const stay = increasingRun(at);
      // From the last child back, each placed before the one after it.
      let last = true;
      let next = parent.handle;
      for (let i = order.length - 1; i >= 0; i--) {
        const child = elems.get(order[i]);
        if (child === undefined) continue;
        if (!stay[i]) {
          if (last) backend.append(parent.handle, child.handle);
          else backend.insert(parent.handle, child.handle, next);
        }
        last = false;
        next = child.handle;
      }
    }

    rootElem.seen = generation;
    place(rootElem, rootKids);

    // Dispose elements that were not described this time.
    /** const gone: String[] */
    const gone = [];
    elems.forEach((el, path) => {
      if (el.seen !== generation) gone.push(path);
    });
    // A placed element described somewhere else this flush (it moved to another parent) is
    // where it is now; only the record of its old place goes.
    /** const held: Handle[] */
    const held = [];
    elems.forEach((el, path) => {
      if (el.seen === generation && el.node.length > 0) held.push(el.handle);
    });
    for (const path of gone) {
      const el = elems.get(path);
      if (el) {
        if (!held.includes(el.handle)) backend.remove(el.handle);
        elems.delete(path);
      }
    }
    for (const el of swapped) {
      if (!held.includes(el.handle)) backend.remove(el.handle);
    }

    for (const i of painters) {
      const el = elems.get(paths[i]);
      if (el) backend.paint(el.handle, nodes[i].paint);
    }
  }

  return {
    mark: () => {
      if (!queued) {
        queued = true;
        backend.frame(flush);
      }
    },
    flush: flush,
    stats: () => ({ elements: elems.size, flushes: flushes, created: created }),
  };
}
