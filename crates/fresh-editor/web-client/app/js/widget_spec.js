// A plugin's widget spec (`plugins/lib/widgets.ts`' builders: `row`,
// `button`, `tree`, …) read into this client's widget runtime's terms
// (types/fresh.d.js `WSpec`), as the editor reads one (`WidgetSpec`): a
// field missing is at the builder's default; a field of the wrong type, or
// a kind the runtime does not draw, is refused with what it was.
//
// The contract is the editor's: `WidgetSpec` in plugins/lib/fresh.d.js,
// generated from its Rust types. app/test/widget_contract.test.mjs holds
// this reader to it: every kind there is read here or in `REFUSED_KINDS`,
// every field of a kind read is read or in `NOT_READ`, and nothing is
// read that the contract doesn't have. So a kind or field the editor adds
// fails that test until this client reads it or says why not.

import { viewOf } from "#plugin-scope";

// The kinds this client does not draw yet, and why (it draws every other:
// docs/internal/shared-plugin-code-design.md §13).
/** const REFUSED_KINDS: Dict<String> */
export const REFUSED_KINDS = {
  windowEmbed: "not drawn yet: another window inside a panel",
};

// The fields a spec of each kind must have, as the editor's types require
// them (fresh-core `WidgetSpec`: a field with no `#[serde(default)]`): a
// spec without one is refused here as the editor refuses it, rather than
// read at a default the editor would never draw. Every other field has a
// default, here as in the editor. (The conformance suite's
// `spec_requires_*` fixtures hold both clients to it.)
/** const REQUIRED: Dict<String[]> */
export const REQUIRED = {
  row: ["children"], col: ["children"], scroll: ["children"],
  hintBar: ["entries"], tabs: ["tabs"], toggle: ["label"], dropdown: ["options"], radio: ["options"],
  button: ["label"], list: ["items"], tree: ["nodes"], board: ["columns"], labeledSection: ["child"],
  label: ["text"], raw: ["entries"], overlay: ["child"],
  dualList: ["options"], popup: ["child"], component: ["child"], image: ["handle", "rows"],
};

// The fields of a kind read here that this client does not read, and why:
// "own", a choice this client makes for itself (what has focus, whether a
// list is open, where it scrolls); "not yet", what a plugin means that this
// client doesn't do yet. (A layout hint, a field the contract marks
// `@layoutHint`, `WidgetLayoutHint`, needs no entry: this client may lay it
// out its own way, reading it or not.)
/** const NOT_READ: Dict<Dict<String>> */
export const NOT_READ = {
  button: { focused: "own: focus is this client's" },
  number: { focused: "own: focus is this client's" },
  dualList: {
    focused: "own: focus is this client's",
    activeIncluded: "own: the editor's keys start on Available's first item whatever this says, and so do this client's (shared-plugin-code-design.md §13)",
    availableCursor: "own: as activeIncluded",
    includedCursor: "own: as activeIncluded",
  },
  radio: { focused: "own: focus is this client's" },
  toggle: { focused: "own: focus is this client's", mnemonic: "not yet: no access keys" },
  dropdown: { focused: "own: focus is this client's", open: "own: the menu opens as the user opens it", scrollOffset: "own: the menu scrolls as the page does" },
  text: {
    focused: "own: focus is this client's",
    selStart: "not yet: a plugin's selection is not shown",
    selEnd: "not yet: a plugin's selection is not shown",
  },
};

// What the reader asks of the plugin host: entries (`TextPropertyEntry`s)
// laid out as the editor lays them out (`normalizeEntries`).
/** type SpecHost = {entries: (PluginValue[]) => Entry[]} */

/** function bad<T>(what: String) => T */
function bad(what) { throw new Error(`widget spec: ${what}`); }

// A list's or tree's `keys` for its `n` items, as the editor checks them
// (fresh-core `item_keys_problem`): one per item, no two alike. The keys
// are the items' identity for selection and events.
/** fn keysFor(kind: String, key: String, n: Number, keys: Array<String>) => Array<String> */
function keysFor(kind, key, n, keys) {
  const name = key === "" ? `an unkeyed ${kind}` : `${kind} ${JSON.stringify(key)}`;
  if (keys.length !== n) bad(`${name} has ${n} items but ${keys.length} itemKeys: give each item one key`);
  const seen = new Set();
  for (const k of keys) {
    if (seen.has(k)) bad(`${name} has two items keyed ${JSON.stringify(k)}: item keys must be unique`);
    seen.add(k);
  }
  return keys;
}

/** function fieldsOf(v: PluginValue, what: String) => Dict<PluginValue> */
function fieldsOf(v, what) {
  const w = viewOf(v);
  return w.kind === "object" ? w.fields : bad(`${what} is not an object`);
}
/** function field(o: Dict<PluginValue>, k: String) => PluginValueView */
function field(o, k) { const v = o[k]; return v === undefined ? { kind: "none" } : viewOf(v); }
/** function text(o: Dict<PluginValue>, k: String, dflt: String) => String */
function text(o, k, dflt) {
  const w = field(o, k);
  if (w.kind === "none") return dflt;
  return w.kind === "string" ? w.value : bad(`${k} is not a string`);
}
/** function num(o: Dict<PluginValue>, k: String, dflt: Number) => Number */
function num(o, k, dflt) {
  const w = field(o, k);
  if (w.kind === "none") return dflt;
  return w.kind === "number" ? w.value : bad(`${k} is not a number`);
}
/** function flag(o: Dict<PluginValue>, k: String, dflt: Boolean) => Boolean */
function flag(o, k, dflt) {
  const w = field(o, k);
  if (w.kind === "none") return dflt;
  return w.kind === "boolean" ? w.value : bad(`${k} is not a boolean`);
}
/** function items(o: Dict<PluginValue>, k: String) => PluginValue[] */
function items(o, k) {
  const w = field(o, k);
  if (w.kind === "none") return [];
  return w.kind === "list" ? w.items : bad(`${k} is not a list`);
}
/** function strings(o: Dict<PluginValue>, k: String) => String[] */
function strings(o, k) {
  return items(o, k).map((v) => { const w = viewOf(v); return w.kind === "string" ? w.value : bad(`${k} holds a value that is not a string`); });
}
// A colour as the editor takes one: a name or theme key, or [r, g, b].
/** function colour(o: Dict<PluginValue>, k: String) => Color | Null */
function colour(o, k) {
  const w = field(o, k);
  if (w.kind === "none") return null;
  if (w.kind === "string") return w.value;
  const rgb = w.kind === "list" ? w.items.map(viewOf) : [];
  if (rgb.length !== 3) return bad(`${k} is not a colour`);
  return rgb.map((c) => (c.kind === "number" ? c.value : bad(`${k} is not a colour`)));
}

// A style (`Partial<OverlayOptions>`) as drawn; none given: none.
/** function styleIn(o: Dict<PluginValue>, k: String) => Style | Null */
function styleIn(o, k) {
  const w = field(o, k);
  if (w.kind === "none") return null;
  if (w.kind !== "object") return bad(`${k} is not a style`);
  const s = w.fields;
  return {
    fg: colour(s, "fg"), bg: colour(s, "bg"), bold: flag(s, "bold", false), italic: flag(s, "italic", false),
    underline: flag(s, "underline", false), strike: flag(s, "strikethrough", false), mono: false,
    extendToLineEnd: flag(s, "extendToLineEnd", false), reverse: flag(s, "reversed", false), url: null,
  };
}

// One entry (a tree node's row, a board column's heading) laid out as the editor lays it out.
/** function entryOf(host: SpecHost, v: PluginValue) => Entry */
function entryOf(host, v) {
  for (const e of host.entries([v])) return e;
  return bad("a node's text is not an entry");
}

/** function nodeOf(host: SpecHost, v: PluginValue) => WNode */
export function nodeOf(host, v) {
  const o = fieldsOf(v, "a tree node");
  const c = field(o, "checked");
  const a = field(o, "action");
  return {
    text: entryOf(host, o.text ?? bad("a tree node has no text")),
    depth: num(o, "depth", 0),
    hasChildren: flag(o, "hasChildren", false),
    flush: flag(o, "flush", false),
    draggable: flag(o, "draggable", false),
    checked: c.kind === "boolean" ? c.value : null,
    extraLines: host.entries(items(o, "extraLines")),
    action: a.kind === "string" ? a.value : null,
    cells: items(o, "cells").map(segmentOf),
  };
}

// A styled piece of text (a label's segment, a table's cell).
/** function segmentOf(v: PluginValue) => WSegment */
function segmentOf(v) {
  const g = fieldsOf(v, "a segment");
  return { text: text(g, "text", ""), style: styleIn(g, "style") };
}

// Plugin value `v` as a widget spec.
/** function specOf(host: SpecHost, v: PluginValue) => WSpec */
export function specOf(host, v) {
  const o = fieldsOf(v, "a widget");
  const kind = text(o, "kind", "");
  for (const k of REQUIRED[kind] ?? []) if (field(o, k).kind === "none") bad(`a ${kind} has no ${k}`);
  const key = text(o, "key", "");
  /** const child: (String) => WSpec */
  const child = (k) => specOf(host, o[k] ?? bad(`a ${kind} has no ${k}`));
  /** const children: () => WSpec[] */
  const children = () => items(o, "children").map((c) => specOf(host, c));
  if (kind === "row") return { kind: "row", key, children: children(), wrap: flag(o, "wrap", false), justifyEnd: flag(o, "justifyEnd", false) };
  if (kind === "col") return { kind: "col", key, children: children(), scroll: false };
  // A column that scrolls: a column to everything that walks the spec, and
  // a box that scrolls when it is drawn.
  if (kind === "scroll") return { kind: "col", key, children: children(), scroll: true };
  if (kind === "hintBar") {
    return { kind: "hintBar", key, entries: items(o, "entries").map((e) => { const h = fieldsOf(e, "a hint"); return { keys: text(h, "keys", ""), label: text(h, "label", "") }; }) };
  }
  if (kind === "tabs") {
    const tabs = items(o, "tabs").map((t) => { const f = fieldsOf(t, "a tab"); return { label: text(f, "label", ""), hint: text(f, "hint", "") }; });
    return { kind: "tabs", key, tabs, selectedIndex: num(o, "selectedIndex", 0) };
  }
  if (kind === "label") {
    const segments = items(o, "segments").map(segmentOf);
    return { kind: "label", key, text: text(o, "text", ""), segments, style: styleIn(o, "style"), labelWidth: num(o, "labelWidth", 0), caption: text(o, "caption", ""), wrap: flag(o, "wrap", false), elide: text(o, "elide", "none"), role: text(o, "role", "plain") };
  }
  if (kind === "raw") return { kind: "raw", key, entries: host.entries(items(o, "entries")) };
  if (kind === "toggle") {
    return { kind: "toggle", key, checked: flag(o, "checked", false), label: text(o, "label", ""), labelFirst: flag(o, "labelFirst", false), labelWidth: num(o, "labelWidth", 0), disabled: flag(o, "disabled", false), indeterminate: flag(o, "indeterminate", false) };
  }
  if (kind === "number") {
    // (An absent bound is none, as the editor's `Option`.)
    const min = field(o, "min").kind === "none" ? null : num(o, "min", 0);
    const max = field(o, "max").kind === "none" ? null : num(o, "max", 0);
    return {
      kind: "number", key, value: num(o, "value", 0), min, max, step: num(o, "step", 1),
      integer: flag(o, "integer", false), percent: flag(o, "percent", false), label: text(o, "label", ""), labelWidth: num(o, "labelWidth", 0),
    };
  }
  if (kind === "dropdown") {
    return { kind: "dropdown", key, options: strings(o, "options"), selectedIndex: num(o, "selectedIndex", 0), label: text(o, "label", ""), labelWidth: num(o, "labelWidth", 0), placeholder: text(o, "placeholder", "") };
  }
  if (kind === "radio") return { kind: "radio", key, options: strings(o, "options"), selectedIndex: num(o, "selectedIndex", 0), label: text(o, "label", ""), labelWidth: num(o, "labelWidth", 0) };
  if (kind === "button") {
    return {
      kind: "button", key, label: text(o, "label", ""), intent: text(o, "intent", "normal"), disabled: flag(o, "disabled", false),
      focusable: flag(o, "focusable", true), bare: flag(o, "bare", false), fullWidth: flag(o, "fullWidth", false),
      style: styleIn(o, "style"), hoverStyle: styleIn(o, "hoverStyle"), hint: text(o, "hint", ""),
    };
  }
  if (kind === "spacer") return { kind: "spacer", key, cols: num(o, "cols", 0), flex: flag(o, "flex", false) };
  if (kind === "divider") return { kind: "divider", key, ch: text(o, "ch", "─"), style: styleIn(o, "style"), title: text(o, "title", "") };
  if (kind === "list") {
    const rows = host.entries(items(o, "items")), itemSpecs = items(o, "itemSpecs").map((c) => specOf(host, c));
    return {
      kind: "list", key, items: rows, itemSpecs,
      itemKeys: keysFor("list", key, itemSpecs.length > 0 ? itemSpecs.length : rows.length, strings(o, "itemKeys")), selectedIndex: num(o, "selectedIndex", -1), visibleRows: num(o, "visibleRows", 0),
      focusable: flag(o, "focusable", true), typeAhead: flag(o, "typeAhead", false),
    };
  }
  if (kind === "tree") {
    return {
      kind: "tree", key, nodes: items(o, "nodes").map((n) => nodeOf(host, n)), itemKeys: keysFor("tree", key, items(o, "nodes").length, strings(o, "itemKeys")),
      selectedIndex: num(o, "selectedIndex", -1), visibleRows: num(o, "visibleRows", 0), expandedKeys: strings(o, "expandedKeys"),
      checkable: flag(o, "checkable", false), itemHeight: num(o, "itemHeight", 1), cardBorders: flag(o, "cardBorders", false),
      indentCols: num(o, "indentCols", 2), toggleOnClick: flag(o, "toggleOnClick", false),
      columns: items(o, "columns").map((c) => { const f = fieldsOf(c, "a table column"); return { title: text(f, "title", ""), elide: text(f, "elide", "tail"), maxWidth: num(f, "maxWidth", 0) }; }),
    };
  }
  if (kind === "text") {
    return {
      kind: "text", key, value: text(o, "value", ""), cursorByte: num(o, "cursorByte", -1), label: text(o, "label", ""),
      placeholder: text(o, "placeholder", ""), rows: num(o, "rows", 1), minRows: num(o, "minRows", 0), maxRows: num(o, "maxRows", 0),
      fieldWidth: num(o, "fieldWidth", 0), fullWidth: flag(o, "fullWidth", false), completions: strings(o, "completions"),
      labelWidth: num(o, "labelWidth", 0), readOnly: flag(o, "readOnly", false), combo: flag(o, "combo", false),
      markdown: flag(o, "markdown", false),
    };
  }
  if (kind === "board") {
    const columns = items(o, "columns").map((c) => {
      const f = fieldsOf(c, "a board column");
      const cards = items(f, "cards").map((x) => {
        const d = fieldsOf(x, "a board card");
        return { key: text(d, "key", ""), lines: host.entries(items(d, "lines")), draggable: flag(d, "draggable", false) };
      });
      return { key: text(f, "key", ""), heading: entryOf(host, f.heading ?? bad("a board column has no heading")), accent: text(f, "accent", ""), emptyText: text(f, "emptyText", "nothing here"), cards };
    });
    return { kind: "board", key, columns, selected: text(o, "selected", "") };
  }
  if (kind === "labeledSection") {
    return { kind: "labeledSection", key, label: text(o, "label", ""), child: child("child"), widthPct: num(o, "widthPct", 0), widthCols: num(o, "widthCols", 0), hoverStyle: styleIn(o, "hoverStyle") };
  }
  if (kind === "overlay") return { kind: "overlay", key, child: child("child") };
  if (kind === "popup") return { kind: "popup", key, child: child("child"), anchor: items(o, "anchor").map((v) => { const w = viewOf(v); return w.kind === "number" ? w.value : bad("a popup's anchor is not two numbers"); }), screenSpace: flag(o, "screenSpace", false) };
  if (kind === "component") return { kind: "component", key, child: child("child") };
  if (kind === "image") return { kind: "image", key, handle: num(o, "handle", 0), rows: num(o, "rows", 1), focusable: flag(o, "focusable", false) };
  if (kind === "dualList") {
    const options = items(o, "options").map((v) => { const f = fieldsOf(v, "a dual list's option"); return { value: text(f, "value", ""), label: text(f, "label", "") }; });
    return {
      kind: "dualList", key, options, included: strings(o, "included"), excluded: strings(o, "excluded"),
      label: text(o, "label", ""), hint: text(o, "hint", ""), visibleRows: num(o, "visibleRows", 6),
    };
  }
  const why = REFUSED_KINDS[kind];
  return bad(`a ${JSON.stringify(kind)} widget is not drawn by this client${why === undefined ? "" : `: ${why}`}`);
}

// Plugin value `v` as JSON, for what the server reads (a sidebar
// section's spec, its mutations): what is not JSON (a function, a value
// left undefined) left out, as JSON leaves it out.
/** function jsonOf(v: PluginValue) => Json */
export function jsonOf(v) {
  const w = viewOf(v);
  if (w.kind === "boolean" || w.kind === "number" || w.kind === "string") return w.value;
  if (w.kind === "list") return w.items.map(jsonOf);
  if (w.kind === "object") {
    /** const o: Dict<Json> */
    const o = {};
    for (const [k, x] of Object.entries(w.fields)) if (viewOf(x).kind !== "other") o[k] = jsonOf(x);
    return o;
  }
  return null;
}
