// A buffer's decorations, held by this client (each kind's fields are
// typed in types/fresh.d.js):
//   overlays  styling over source text
//   conceals  source drawn as other text
//   breaks    soft breaks: a row ends before a byte (compose views)
//   inlines   text spliced into a row
//   lines     whole rows between lines
//   gutters   marks in the gutter
//   scrolls   marks on the scrollbar
//   docLines  what a line is in a document (`addDocumentLine`): its block,
//             with its markup and its table cells as ranges of their own
// plus the language server's diagnostics, and the plugins' markers (the
// editor's `createMarker`: a range and a payload by a key). Each item
// belongs to a namespace (plugin and set).
//
// Positions live in the buffer's marker list (markers.js), one marker per
// item (and one more for a conceal's or a break's activation scope); what
// else an item says is kept here by its marker's id. Every edit the buffer applies, local or
// remote, in log order, moves every marker in one call, so the decorations
// always describe the text they are drawn on; a lookup asks the list for a
// range and costs what it finds there.
//
// How each kind's positions move: a range's start goes after text inserted
// at it and its end before (the range keeps to the text it covers); inline
// text drawn before its character moves with that character, inline text
// drawn after stays; a soft break moves with the byte it is before; lines
// and gutter marks stay. An activation scope's start stays and its end
// moves, as the editor's do. A document line stays at its line's start; its
// markup and cells are ranges.

import { shiftPos } from "./ot.js";
import { found } from "./maybe.js";
import { markersIn, LEFT, RIGHT } from "./markers.js";

// A range (`o`'s start and end) moved through `op` by the rule ranges here
// follow, for positions not yet in a marker list (diagnostics carried from
// the version they describe).
export function shiftRange(o, op) {
  o.start = shiftPos(o.start, op, true);
  o.end = Math.max(o.start, shiftPos(o.end, op, false));
}

// Whether a decoration placed at `p` starts in [start, end).
/** function startsIn(p: PlacedMarker, start: Number, end: Number) => Boolean */
function startsIn(p, start, end) { return p.start >= start && p.start < end; }

// No decorations yet, typed: each kind's items by marker id. An item keeps
// the positions it was placed at; it is read placed where its marker is now.
/** function noOverlays() => Map<Number, Overlay> */
function noOverlays() { return new Map(); }
/** function noConceals() => Map<Number, Conceal> */
function noConceals() { return new Map(); }
/** function noInlines() => Map<Number, InlineText> */
function noInlines() { return new Map(); }
/** function noLines() => Map<Number, VirtualLine> */
function noLines() { return new Map(); }
/** function noGutters() => Map<Number, GutterMark> */
function noGutters() { return new Map(); }
/** function noScrolls() => Map<Number, ScrollMark> */
function noScrolls() { return new Map(); }
/** function noDiagnostics() => Map<Number, Diagnostic> */
function noDiagnostics() { return new Map(); }
/** function noBreaks() => Map<Number, SoftBreak> */
function noBreaks() { return new Map(); }
/** function noPluginMarkers() => Map<Number, PluginMarker> */
function noPluginMarkers() { return new Map(); }
/** function noDocLines() => Map<Number, HeldDocLine> */
function noDocLines() { return new Map(); }
/** function noPictures() => Map<Number, PlacedPicture> */
function noPictures() { return new Map(); }
// A conceal's or a break's activation scope's marker, by the item's.
/** function noScopes() => Map<Number, Number> */
function noScopes() { return new Map(); }
// The plugins' markers' ids, by their keys.
/** function noKeys() => Map<String, Number> */
function noKeys() { return new Map(); }
// The items of each namespace, by marker id.
/** function noNamespaces() => Map<String, Set<Number>> */
function noNamespaces() { return new Map(); }

export class Decor {
  // Decorations whose markers live in module `wasm` (wasm.js).
  constructor(wasm) {
    this.markers = markersIn(wasm);
    this.overlays = noOverlays();
    this.conceals = noConceals();
    this.breaks = noBreaks();
    this.scopes = noScopes();
    this.inlines = noInlines();
    this.lines = noLines();
    this.gutters = noGutters();
    this.scrolls = noScrolls();
    this.diags = noDiagnostics();
    this.pluginMarkers = noPluginMarkers();
    this.docLines = noDocLines();
    // Programs' pictures (`placeProgramImage`), by the virtual line each
    // is drawn from: a picture whose line is gone is gone.
    this.pictures = noPictures();
    this.markerKeys = noKeys();
    this.namespaces = noNamespaces();
    this.gen = 0; // bumped on every change
    // Bumped when what lays text out into rows changes: conceals, soft
    // breaks, inline texts and virtual lines added or removed (rows.js keys its index by
    // it; an edit moves them with the text, which the index follows).
    this.layoutGen = 0;
    // Who follows the ranges whose drawing changed (`watch`), and the
    // activation scopes' markers.
    /** this.watchers: Set<(Number, Number) => Undefined> */
    this.watchers = new Set();
    /** this.scopeMarks: Set<Number> */
    this.scopeMarks = new Set();
  }

  // Follow the ranges whose drawing changes: `fn(start, end)` for each
  // overlay, conceal, activation scope, soft break, inline text, virtual
  // line or document line added or removed. Returns the unfollowing.
  /** method watch(fn: (Number, Number) => Undefined) => () => Undefined */
  watch(fn) {
    this.watchers.add(fn);
    return () => { this.watchers.delete(fn); };
  }
  /** method touched(start: Number, end: Number) => Undefined */
  touched(start, end) { for (const f of this.watchers) f(start, end); }

  // The activation scopes holding byte `p` (`layout.js` `active`: from
  // their start up to their end), as they are now.
  /** method scopesAt(p: Number) => Range[] */
  scopesAt(p) {
    return this.markers.query(p, p + 1).filter((m) => this.scopeMarks.has(m.id) && p >= m.start && p < m.end).map((m) => ({ start: m.start, end: m.end }));
  }

  // Move every position through primitive `op` (ot.js).
  shift(op) {
    this.markers.shift(op);
    this.gen++;
  }

  // ---- lookups: the items of a kind touching [start, end) (an empty one
  // covers the byte at its position), by start, then by when they were
  // added; placed where their markers are now.

  /** method overlaysIn(start: Number, end: Number) => Overlay[] */
  overlaysIn(start, end) {
    return this.markers.query(start, end).flatMap((p) => found(this.overlays.get(p.id)).map((o) => ({ ...o, start: p.start, end: p.end })));
  }
  /** method concealsIn(start: Number, end: Number) => Conceal[] */
  concealsIn(start, end) {
    return this.markers.query(start, end).flatMap((p) => found(this.conceals.get(p.id)).map((c) => ({ ...c, start: p.start, end: p.end, scope: this.scopeOf(p.id) })));
  }
  /** method breaksIn(start: Number, end: Number) => SoftBreak[] */
  breaksIn(start, end) {
    return this.markers.query(start, end).flatMap((p) => found(this.breaks.get(p.id)).map((k) => ({ ...k, pos: p.start, scope: this.scopeOf(p.id) })));
  }
  /** method inlinesIn(start: Number, end: Number) => InlineText[] */
  inlinesIn(start, end) {
    return this.markers.query(start, end).flatMap((p) => found(this.inlines.get(p.id)).map((t) => ({ ...t, pos: p.start })));
  }
  /** method linesIn(start: Number, end: Number) => VirtualLine[] */
  linesIn(start, end) {
    return this.markers.query(start, end).flatMap((p) => found(this.lines.get(p.id)).map((l) => ({ ...l, pos: p.start })));
  }
  /** method guttersIn(start: Number, end: Number) => GutterMark[] */
  guttersIn(start, end) {
    return this.markers.query(start, end).flatMap((p) => found(this.gutters.get(p.id)).map((g) => ({ ...g, start: p.start, end: p.start })));
  }
  /** method diagsIn(start: Number, end: Number) => Diagnostic[] */
  diagsIn(start, end) {
    return this.markers.query(start, end).flatMap((p) => found(this.diags.get(p.id)).map((d) => ({ ...d, start: p.start, end: p.end })));
  }

  // The gutter marks, the scrollbar marks, the overlays the scrollbar
  // marks (`mark`) and the diagnostics in [start, end), found in one lookup.
  /** method marksIn(start: Number, end: Number) => {
   *   gutters: GutterMark[],
   *   scrolls: ScrollMark[],
   *   overlays: Overlay[],
   *   diags: Diagnostic[],
   * } */
  marksIn(start, end) {
    /** const out: {
     *   gutters: GutterMark[],
     *   scrolls: ScrollMark[],
     *   overlays: Overlay[],
     *   diags: Diagnostic[],
     * } */
    const out = { gutters: [], scrolls: [], overlays: [], diags: [] };
    for (const p of this.markers.query(start, end)) {
      for (const g of found(this.gutters.get(p.id))) out.gutters.push({ ...g, start: p.start, end: p.start });
      for (const m of found(this.scrolls.get(p.id))) out.scrolls.push({ ...m, start: p.start, end: p.end });
      for (const o of found(this.overlays.get(p.id))) if (o.mark) out.overlays.push({ ...o, start: p.start, end: p.end });
      for (const d of found(this.diags.get(p.id))) out.diags.push({ ...d, start: p.start, end: p.end });
    }
    return out;
  }

  // The document line starting at byte `ls` (the one added last there),
  // its markup and cells placed where they are now; none: the line has
  // none.
  /** method docLineAt(ls: Number) => DocLine[] */
  docLineAt(ls) {
    const at = this.markers.query(ls, ls + 1).filter((p) => p.start === ls && this.docLines.has(p.id));
    return at.slice(-1).flatMap((p) => found(this.docLines.get(p.id)).map((l) => ({
      start: p.start,
      kind: l.kind,
      continues: l.continues,
      level: l.level,
      depth: l.depth,
      indent: l.indent,
      underlines: l.underlines,
      marker: l.marker,
      lang: l.lang,
      row: l.row,
      align: l.align,
      cells: l.cells.map((id) => { const c = this.markers.get(id); return { start: c.start, end: c.end }; }),
      markup: l.markup.map((m) => { const c = this.markers.get(m.id); return { start: c.start, end: c.end, text: m.text }; }),
      src: l.src,
      alt: l.alt,
      drawing: l.drawing,
      report: l.report,
    })));
  }
  // Whether there is any document line.
  /** method hasDocLines() => Boolean */
  hasDocLines() { return this.docLines.size > 0; }

  // Item `id`'s activation scope as it is now (null: it has none).
  /** method scopeOf(id: Number) => Range | Null */
  scopeOf(id) {
    for (const r of found(this.scopes.get(id))) { const p = this.markers.get(r); return { start: p.start, end: p.end }; }
    return null;
  }

  // The plugins' markers touching [start, end] (an end on either bound
  // counts, as the editor's `queryMarkers` has it), as they are now.
  /** method pluginMarkersIn(start: Number, end: Number) => PluginMarker[] */
  pluginMarkersIn(start, end) {
    return this.markers.query(Math.max(0, start - 1), end + 1).flatMap((p) => found(this.pluginMarkers.get(p.id)).map((m) => ({ ...m, start: p.start, end: p.end })))
      .filter((m) => m.end >= start && m.start <= end);
  }

  // A plugin's marker `key` as it is now (a list of at most one).
  /** method pluginMarker(key: String) => PluginMarker[] */
  pluginMarker(key) {
    return found(this.markerKeys.get(key)).flatMap((id) => found(this.pluginMarkers.get(id)).map((m) => {
      const p = this.markers.get(id);
      return { ...m, start: p.start, end: p.end };
    }));
  }

  // Namespace `ns`'s overlays and gutter marks, as they are now.
  /** method overlaysOf(ns: String) => Overlay[] */
  overlaysOf(ns) {
    return this.idsOf(ns).flatMap((id) => found(this.overlays.get(id)).map((o) => { const p = this.markers.get(id); return { ...o, start: p.start, end: p.end }; }));
  }
  /** method guttersOf(ns: String) => GutterMark[] */
  guttersOf(ns) {
    return this.idsOf(ns).flatMap((id) => found(this.gutters.get(id)).map((g) => { const p = this.markers.get(id); return { ...g, start: p.start, end: p.start }; }));
  }
  // Namespace `ns`'s items' markers, in the order they were added.
  /** method idsOf(ns: String) => Number[] */
  idsOf(ns) { return found(this.namespaces.get(ns)).flatMap((s) => [...s]); }

  // The severity of each diagnostic.
  /** method severities() => Number[] */
  severities() { return [...this.diags.values()].map((d) => d.severity); }

  // ---- changes

  // Item `id` joins namespace `ns`.
  joined(ns, id) {
    const ids = this.namespaces.get(ns) ?? new Set();
    ids.add(id);
    this.namespaces.set(ns, ids);
    this.gen++;
  }
  // A range's marker: start after text inserted at it, end before.
  range(start, end) { return this.markers.span(start, Math.max(start, end), RIGHT, LEFT); }

  // Item `id`'s activation scope (none: it is always active).
  /** method scoped(id: Number, scope: Range | Null) => Undefined */
  scoped(id, scope) {
    if (scope === null) return;
    const r = this.markers.span(scope.start, Math.max(scope.start, scope.end), LEFT, RIGHT);
    this.scopes.set(id, r);
    this.scopeMarks.add(r);
    this.touched(scope.start, scope.end);
  }

  addOverlay(o) { const id = this.range(o.start, o.end); this.overlays.set(id, o); this.joined(o.ns, id); this.touched(o.start, o.end); }
  /** method addConceal(c: Conceal) => Undefined */
  addConceal(c) {
    this.layoutGen++;
    const id = this.range(c.start, c.end);
    this.conceals.set(id, c);
    this.scoped(id, c.scope);
    this.joined(c.ns, id);
    this.touched(c.start, c.end);
  }
  /** method addBreak(k: SoftBreak) => Undefined */
  addBreak(k) {
    this.layoutGen++;
    const id = this.markers.point(k.pos, RIGHT);
    this.breaks.set(id, k);
    this.scoped(id, k.scope);
    this.joined(k.ns, id);
    this.touched(k.pos, k.pos);
  }
  // A plugin's marker `key` (one there by that key is replaced).
  /** method setPluginMarker(m: PluginMarker) => Undefined */
  setPluginMarker(m) {
    this.deletePluginMarker(m.key);
    const id = this.range(m.start, m.end);
    this.pluginMarkers.set(id, m);
    this.markerKeys.set(m.key, id);
  }
  // Whether there was a marker `key` to delete.
  /** method deletePluginMarker(key: String) => Boolean */
  deletePluginMarker(key) {
    for (const id of found(this.markerKeys.get(key))) {
      this.markers.delete(id);
      this.pluginMarkers.delete(id);
      this.markerKeys.delete(key);
      return true;
    }
    return false;
  }
  addInline(t) { this.layoutGen++; const id = this.markers.point(t.pos, t.side === "before" ? RIGHT : LEFT); this.inlines.set(id, t); this.joined(t.ns, id); this.touched(t.pos, t.pos); }
  // (Its id: what a picture over it is placed by.)
  /** method addLine(l: VirtualLine) => Number */
  addLine(l) { this.layoutGen++; const id = this.markers.point(l.pos, LEFT); this.lines.set(id, l); this.joined(l.ns, id); this.touched(l.pos, l.pos); return id; }
  // A program's picture `p`, drawn from virtual line `id` (its first
  // blank row) down.
  /** method placePicture(id: Number, p: PlacedPicture) => Undefined */
  placePicture(id, p) {
    if (!this.lines.has(id)) return;
    this.pictures.set(id, p);
    const at = this.markers.get(id);
    this.touched(at.start, at.end);
  }
  // The pictures whose line is still there, each at its line's place now
  // (the others let go).
  /** method picturesShown() => ShownPicture[] */
  picturesShown() {
    for (const id of [...this.pictures.keys()]) if (!this.lines.has(id)) this.pictures.delete(id);
    return [...this.pictures].map(([id, p]) => ({ pos: this.markers.get(id).start, picture: p }));
  }
  addGutter(g) { const id = this.markers.point(g.start, LEFT); this.gutters.set(id, g); this.joined(g.ns, id); }
  // A document line at byte `ls` (`d`: its declaration, checked by the
  // caller), in namespace `ns`.
  /** method addDocLine(ns: String, ls: Number, d: DocDeclaration) => Undefined */
  addDocLine(ns, ls, d) {
    const id = this.markers.point(ls, LEFT);
    this.docLines.set(id, {
      ns,
      kind: d.kind,
      continues: d.continues,
      level: d.level,
      depth: d.depth,
      indent: d.indent,
      underlines: d.underlines,
      marker: d.marker,
      lang: d.lang,
      row: d.row,
      align: d.align,
      cells: d.cells.map((c) => this.range(c.start, c.end)),
      markup: d.markup.map((m) => ({ id: this.range(m.start, m.end), text: m.text })),
      src: d.src,
      alt: d.alt,
      drawing: d.drawing,
      report: d.report,
    });
    this.joined(ns, id);
    this.touched(ls, ls);
  }
  /** method addScroll(m: ScrollMark) => Undefined */
  addScroll(m) { const id = this.range(m.start, m.end); this.scrolls.set(id, m); this.joined(m.ns, id); }

  // The language server's diagnostics, replacing the last.
  /** method setDiagnostics(items: Diagnostic[]) => Undefined */
  setDiagnostics(items) {
    for (const id of this.diags.keys()) this.markers.delete(id);
    this.diags = noDiagnostics();
    for (const d of items) this.diags.set(this.range(d.start, d.end), d);
    this.gen++;
  }

  // Remove item `id` of namespace `ns`, with its markers.
  remove(ns, id) {
    if (this.conceals.has(id) || this.breaks.has(id) || this.inlines.has(id) || this.lines.has(id)) this.layoutGen++;
    if (this.overlays.has(id) || this.conceals.has(id) || this.breaks.has(id) || this.inlines.has(id) || this.lines.has(id) || this.docLines.has(id)) {
      const p = this.markers.get(id);
      this.touched(p.start, p.end);
    }
    this.markers.delete(id);
    for (const r of found(this.scopes.get(id))) {
      const p = this.markers.get(r);
      this.touched(p.start, p.end);
      this.markers.delete(r);
      this.scopeMarks.delete(r);
    }
    for (const l of found(this.docLines.get(id))) {
      for (const c of l.cells) this.markers.delete(c);
      for (const m of l.markup) this.markers.delete(m.id);
    }
    this.docLines.delete(id);
    this.scopes.delete(id);
    this.overlays.delete(id);
    this.conceals.delete(id);
    this.breaks.delete(id);
    this.inlines.delete(id);
    this.lines.delete(id);
    this.gutters.delete(id);
    this.scrolls.delete(id);
    for (const ids of found(this.namespaces.get(ns))) ids.delete(id);
  }

  // The namespaces whose names start with `prefix`.
  /** method namespacesStarting(prefix: String) => String[] */
  namespacesStarting(prefix) { return [...this.namespaces.keys()].filter((ns) => ns.startsWith(prefix)); }

  clearNamespace(ns) {
    for (const id of this.idsOf(ns)) this.remove(ns, id);
    this.namespaces.delete(ns);
    this.gen++;
  }

  // Remove the namespace's items that start in [start, end).
  clearNamespaceRange(ns, start, end) {
    const ids = this.namespaces.get(ns) ?? new Set();
    for (const p of this.markers.query(start, end)) if (ids.has(p.id) && startsIn(p, start, end)) this.remove(ns, p.id);
    this.gen++;
  }

  // Remove the items of the namespaces `keep` accepts that `hit` (given
  // an item's id and where its marker is now) says are in range; `kind`
  // says whether an item is of the kinds cleared. As the editor clears by
  // range.
  /** method clearWhere(
   *   kind: (Number) => Boolean,
   *   keep: (String) => Boolean,
   *   start: Number,
   *   end: Number,
   *   hit: (PlacedMarker) => Boolean,
   * ) => Undefined */
  clearWhere(kind, keep, start, end, hit) {
    if (end <= start) return;
    for (const [ns, ids] of [...this.namespaces]) {
      if (!keep(ns)) continue;
      for (const p of this.markers.query(start, end)) {
        if (ids.has(p.id) && kind(p.id) && hit(p)) this.remove(ns, p.id);
      }
    }
    this.gen++;
  }
  // Conceals (of namespaces `keep` accepts) overlapping [start, end).
  /** method clearConceals(keep: (String) => Boolean, start: Number, end: Number) => Undefined */
  clearConceals(keep, start, end) { this.clearWhere((id) => this.conceals.has(id), keep, start, end, (p) => p.start < end && start < p.end); }
  // Overlays of namespace `ns` overlapping [start, end).
  /** method clearOverlays(ns: String, start: Number, end: Number) => Undefined */
  clearOverlays(ns, start, end) { this.clearWhere((id) => this.overlays.has(id), (n) => n === ns, start, end, (p) => p.start < end && start < p.end); }
  // Soft breaks, inline texts or virtual lines (of namespaces `keep`
  // accepts) at a byte in [start, end).
  /** method clearBreaks(keep: (String) => Boolean, start: Number, end: Number) => Undefined */
  clearBreaks(keep, start, end) { this.clearWhere((id) => this.breaks.has(id), keep, start, end, (p) => startsIn(p, start, end)); }
  /** method clearInlines(keep: (String) => Boolean, start: Number, end: Number) => Undefined */
  clearInlines(keep, start, end) { this.clearWhere((id) => this.inlines.has(id), keep, start, end, (p) => startsIn(p, start, end)); }
  /** method clearLines(keep: (String) => Boolean, start: Number, end: Number) => Undefined */
  clearLines(keep, start, end) { this.clearWhere((id) => this.lines.has(id), keep, start, end, (p) => startsIn(p, start, end)); }
  // Namespace `ns`'s document lines starting in [start, end).
  /** method clearDocLines(ns: String, start: Number, end: Number) => Undefined */
  clearDocLines(ns, start, end) { this.clearWhere((id) => this.docLines.has(id), (n) => n === ns, start, end, (p) => startsIn(p, start, end)); }
}
