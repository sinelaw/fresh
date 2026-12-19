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

// The kinds this client does not draw yet, and why (the runtime draws the
// kinds the orchestrator and workboard plugins use, decided 2026-12-04,
// docs/internal/workspace-server.md "Plugin panels").
/** const REFUSED_KINDS: Dict<String> */
export const REFUSED_KINDS = {
  number: "not drawn yet (the Export dialog needs it)",
  dualList: "not drawn yet (the Export dialog needs it)",
  popup: "not drawn yet (the Export dialog needs it)",
  image: "not drawn yet",
  component: "not drawn yet: a plugin's own component",
  windowEmbed: "not drawn yet: another window inside a panel",
};

// The fields of a kind read here that this client does not read, and why:
// "own", a choice this client makes for itself (what has focus, whether a
// list is open, where it scrolls); "layout", a hint in the terminal's terms
// (cells, rows) this client lays out its own way; "not yet", what a plugin
// means that this client doesn't do yet.
/** const NOT_READ: Dict<Dict<String>> */
export const NOT_READ = {
  button: { focused: "own: focus is this client's" },
  radio: { focused: "own: focus is this client's" },
  toggle: { focused: "own: focus is this client's", mnemonic: "not yet: no access keys" },
  dropdown: { focused: "own: focus is this client's", open: "own: the menu opens as the user opens it", scrollOffset: "own: the menu scrolls as the page does" },
  text: {
    focused: "own: focus is this client's",
    blockCaret: "layout: the caret is the page's",
    maxVisibleChars: "layout: the field is as wide as the page lays it out",
    completionsVisibleRows: "layout: the completion list is as tall as the page lays it out",
    elide: "layout: a value too long scrolls in its field",
    selStart: "not yet: a plugin's selection is not shown",
    selEnd: "not yet: a plugin's selection is not shown",
  },
  tree: { wheelStep: "layout: the wheel scrolls as the page does" },
};

// What the reader asks of the plugin host: entries (`TextPropertyEntry`s)
// laid out as the editor lays them out (`normalizeEntries`).
/** type SpecHost = {entries: (PluginValue[]) => Entry[]} */

/** function bad<T>(what: String) => T */
function bad(what) { throw new Error(`widget spec: ${what}`); }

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
    return {
      kind: "list", key, items: host.entries(items(o, "items")), itemSpecs: items(o, "itemSpecs").map((c) => specOf(host, c)),
      itemKeys: strings(o, "itemKeys"), selectedIndex: num(o, "selectedIndex", -1), visibleRows: num(o, "visibleRows", 0),
      focusable: flag(o, "focusable", true), typeAhead: flag(o, "typeAhead", false),
    };
  }
  if (kind === "tree") {
    return {
      kind: "tree", key, nodes: items(o, "nodes").map((n) => nodeOf(host, n)), itemKeys: strings(o, "itemKeys"),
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
