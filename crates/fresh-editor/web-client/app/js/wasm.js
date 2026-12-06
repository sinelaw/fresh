// The client's one WebAssembly module (crates/fresh-highlight-wasm): the
// syntax engine (hl.js), the buffers' marker lists (markers.js), the
// grapheme clusters text is laid out by (clusters.js), the editor's
// `file://` URI conversions and its operational transform (below). main.js loads it
// once, before anything else; the app starts with it. The grammar worker
// (grammar-worker.js) runs a second instance of the same compiled module.
//
// Its ABI is raw: every argument is a u32; a call that can fail returns a
// code (0: ok) or a pointer to its answer (0: failed), and `hl_error` then
// says why. Answers live in the module's memory until its next call.

import { insOp, delOp, len } from "./ot.js";
import { forModule } from "./utf8.js";

const dec = new TextDecoder();
const enc = new TextEncoder();

// The module's exports (crates/fresh-highlight-wasm/src/lib.rs).
/** type WasmExports = {
 *   memory: {buffer: ArrayBuffer},
 *   hl_alloc: (Number) => Number,
 *   hl_free: (Number, Number) => Undefined,
 *   hl_error: () => Number,
 *   hl_init: (Number, Number) => Number,
 *   hl_categories: () => Number,
 *   hl_open: (Number, Number, Number, Number, Number) => Number,
 *   hl_open_declared: (Number, Number, Number) => Number,
 *   hl_regions: (Number, Number, Number) => Number,
 *   hl_build: (Number, Number, Number, Number) => Number,
 *   hl_close: (Number) => Number,
 *   hl_edit: (Number, Number, Number, Number, Number) => Number,
 *   hl_want: (Number, Number, Number) => Number,
 *   hl_work: (Number) => Number,
 *   hl_take: (Number) => Number,
 *   mk_new: () => Number,
 *   mk_drop: (Number) => Number,
 *   mk_point: (Number, Number, Number) => Number,
 *   mk_span: (Number, Number, Number, Number, Number) => Number,
 *   mk_delete: (Number, Number) => Number,
 *   mk_edit: (Number, Number, Number, Number) => Number,
 *   mk_get: (Number, Number) => Number,
 *   mk_query: (Number, Number, Number) => Number,
 *   uc_clusters: (Number, Number) => Number,
 *   uri_from_path: (Number, Number) => Number,
 *   uri_to_path: (Number, Number) => Number,
 *   sync_map: (Number, Number, Number) => Number,
 *   sync_rows: (Number, Number) => Number,
 *   sync_flat_rows: (Number, Number) => Number,
 *   entries_normalize: (Number, Number) => Number,
 *   config_field: (Number, Number) => Number,
 *   fuzzy_scores: (Number, Number) => Number,
 *   ot_rebase: (Number, Number) => Number,
 *   word_motion: (Number, Number) => Number,
 *   word_at: (Number, Number) => Number,
 *   new_line: (Number, Number) => Number,
 *   status_text: (Number, Number) => Number,
 *   line_edit: (Number, Number) => Number,
 * } */
export class Wasm {
  // `module`: the compiled module `exports` are an instance's of.
  /** method constructor(exports: WasmExports, module: WebAssemblyModule) => Undefined */
  constructor(exports, module) {
    /** this.x: WasmExports */
    this.x = exports;
    /** this.module: WebAssemblyModule */
    this.module = module;
  }
  // `n` bytes of the module's memory from `ptr`.
  /** method bytesAt(ptr: Number, n: Number) => Uint8Array */
  bytesAt(ptr, n) { return new Uint8Array(this.x.memory.buffer).subarray(ptr, ptr + n); }
  // The little-endian u32 at byte `ptr` of the module's memory.
  /** method u32(ptr: Number) => Number */
  u32(ptr) {
    const b = this.bytesAt(ptr, 4);
    return (b[0] | (b[1] << 8) | (b[2] << 16) | (b[3] << 24)) >>> 0;
  }
  // A [len u32][utf8] string at `ptr`.
  /** method str(ptr: Number) => String */
  str(ptr) { return dec.decode(this.framed(ptr)); }
  // What the last failed call says.
  /** method failed() => Error */
  failed() { return new Error(this.str(this.x.hl_error() >>> 0)); }
  // A call's code: throws what failed.
  /** method check(code: Number) => Undefined */
  check(code) { if (code !== 0) throw this.failed(); }
  // A call's [n u32][n words] answer at `ptr` (0: it failed, thrown), as
  // its words.
  /** method words(ptr: Number) => Uint32Array */
  words(ptr) {
    const at = this.answer(ptr);
    // The answer buffer is u32-aligned in the module's memory.
    return new Uint32Array(this.x.memory.buffer, at + 4, this.u32(at)).slice();
  }
  // A [len u32][bytes] answer at `ptr` (0: it failed, thrown), copied out.
  /** method framed(ptr: Number) => Uint8Array */
  framed(ptr) {
    const at = this.answer(ptr);
    return this.bytesAt(at + 4, this.u32(at)).slice();
  }
  // An answer's address (0: the call failed, thrown).
  /** method answer(ptr: Number) => Number */
  answer(ptr) {
    const at = ptr >>> 0;
    if (at === 0) throw this.failed();
    return at;
  }
}

// `f(ptr)` with `n` bytes of module `w`'s memory to fill.
/** function withSpace<T>(w: Wasm, n: Number, f: (Number) => T) => T */
function withSpace(w, n, f) {
  const p = w.x.hl_alloc(n) >>> 0;
  if (p === 0) throw w.failed();
  try { return f(p); } finally { w.x.hl_free(p, n); }
}
// `f(ptr, len)` with `bytes` copied into module `w`'s memory.
/** function withBytes<T>(w: Wasm, bytes: Uint8Array, f: (Number, Number) => T) => T */
export function withBytes(w, bytes, f) {
  return withSpace(w, bytes.length, (p) => {
    w.bytesAt(p, bytes.length).set(bytes);
    return f(p, bytes.length);
  });
}
// `f(ptr, len)` with `text`'s UTF-8 written into module `w`'s memory: a
// byte held for none of a character as one byte still (utf8.js
// `forModule`), so the module's byte offsets are the text's.
/** function withText<T>(w: Wasm, text: String, f: (Number, Number) => T) => T */
export function withText(w, text, f) {
  const t = forModule(text);
  // UTF-16 to UTF-8 is at most three bytes a unit.
  const cap = 3 * t.length;
  return withSpace(w, cap, (p) => f(p, enc.encodeInto(t, w.bytesAt(p, cap)).written));
}

// The editor's own `file://` URI conversions (fresh-core `file_uri`), as
// its plugin API gives them: a path's URI, a URI's path; "" when there is
// none (a relative path, a URI that is not a file's).
/** function pathToFileUri(w: Wasm, path: String) => String */
export function pathToFileUri(w, path) { return withText(w, path, (p, n) => w.str(w.x.uri_from_path(p, n))); }
/** function fileUriToPath(w: Wasm, uri: String) => String */
export function fileUriToPath(w, uri) { return withText(w, uri, (p, n) => w.str(w.x.uri_to_path(p, n))); }

// Line `line` of one of two panes scrolled together, on the other: the
// editor's own scroll-sync mapping (fresh-core `scroll_sync`) through
// `anchors`, each [this side's line, the other's], ordered by this side.
/** function syncMap(w: Wasm, anchors: Number[][], line: Number) => Number */
export function syncMap(w, anchors, line) {
  const bytes = encodeFields([wordField(anchors.length), ...anchors.flatMap((a) => [wordField(a[0]), wordField(a[1])])]);
  return withBytes(w, bytes, (p, n) => w.words(w.x.sync_map(p, n, line)))[0];
}

// A pane of two scrolled together, as `syncRows` takes it: its rows per
// line, its top row and its height.
/** type SyncSide = {rows: Number[], top: Number, height: Number} */

// Two panes showing one text laid out differently (markdown's source
// beside its document), lined up in visual rows as the editor lines its
// panes up (fresh-core `scroll_sync::partner_top`): the partner's top, for
// `left` and `right` (the left one the source), each its rows per line,
// its top and its height, whether the left one leads, and the leader's and
// the partner's tops the last sync left (a list of at most one: when this
// leader led it too and has moved since). Any unit both measure in.
/** function syncRows(
 *   w: Wasm,
 *   left: SyncSide,
 *   right: SyncSide,
 *   leftLeads: Boolean,
 *   previous: Number[][],
 * ) => Number */
export function syncRows(w, left, right, leftLeads, previous) {
  const prev = previous.at(0) ?? [0, 0];
  const head = [leftLeads ? 1 : 0, left.top, left.height, right.top, right.height, previous.length, prev[0], prev[1]].map(wordField);
  const rows = (s) => [wordField(s.rows.length), ...s.rows.map(wordField)];
  const bytes = encodeFields([...head, ...rows(left), ...rows(right)]);
  return withBytes(w, bytes, (p, n) => w.words(w.x.sync_rows(p, n)))[0];
}

// One of a comparison's two panes, as `syncFlatRows` takes it: each line's
// rows and how many of them are drawn above its text, and its top row.
/** type FlatSide = {lines: Number[][], top: Number} */
// Where `syncFlatRows` puts the partner's top: its row, the line it is
// one of the rows of and how many of that line's rows are above it.
/** type FlatTop = {row: Number, line: Number, into: Number} */

// A comparison's two panes (two texts, unwrapped), lined up row for row as
// the editor lines them up, their filler rows counted (fresh-core
// `scroll_sync::flat_partner_top`): the partner's top for pane `from`,
// through `anchors` pairing the two sides' lines, each [from's line, the
// partner's], ordered by `from`'s.
/** function syncFlatRows(w: Wasm, anchors: Number[][], from: FlatSide, to: FlatSide) => FlatTop */
export function syncFlatRows(w, anchors, from, to) {
  const pairs = (xs) => [wordField(xs.length), ...xs.flatMap((x) => [wordField(x[0]), wordField(x[1])])];
  const bytes = encodeFields([wordField(from.top), ...pairs(anchors), ...pairs(from.lines), ...pairs(to.lines)]);
  const a = withBytes(w, bytes, (p, n) => w.words(w.x.sync_flat_rows(p, n)));
  return { row: a[0], line: a[1], into: a[2] };
}

// A plugin's virtual buffer entries as the editor lays them into the
// buffer (fresh-core `TextPropertyEntry::from_plugin`, then
// `normalize_widths`), as the plugin API's entries.
/** function normalizeEntries(w: Wasm, entries: PluginValue[]) => LaidEntry[] */
export function normalizeEntries(w, entries) {
  return JSON.parse(withText(w, JSON.stringify(entries), (p, n) => w.str(w.x.entries_normalize(p, n))));
}

// A plugin's `defineConfigX(name, options)` call (`method` naming which),
// read as the editor reads it (fresh-core `plugin_schemas::config_field`):
// what the call answers, `current` (the setting's value now, or null) when
// the field takes it, else its default; a call the editor refuses throws
// why. `order`: the order a map's `value` names its fields in.
/** function configField(
 *   w: Wasm,
 *   call: {method: String, name: String, options: Json, order: String[], current: Json},
 * ) => Json */
export function configField(w, call) {
  return JSON.parse(withText(w, JSON.stringify(call), (p, n) => w.str(w.x.config_field(p, n))));
}

// Each of `targets` matched against `query` by the editor's fuzzy matcher
// (fresh-core `fuzzy`): its score, higher is better; null when it does not
// match.
/** function fuzzyScores(w: Wasm, query: String, targets: String[]) => (Number | Null)[] */
export function fuzzyScores(w, query, targets) {
  return JSON.parse(withText(w, JSON.stringify({ query, targets }), (p, n) => w.str(w.x.fuzzy_scores(p, n))));
}

// Edits the server sequenced (`theirs`) reaching a replica with edits of
// its own not yet sequenced (`ours`: the batches sent, then those not
// sent), moved as the editor moves them (fresh-core `ot::rebase`): ours
// past theirs, theirs past ours (as they apply to the replica's text), and
// each of `steps` (its undo and redo steps) past those. One call an event;
// only each primitive's kind, place and length cross (`ot_rebase`): an
// insertion keeps the text it was given.
/** type Rebased = {ours: Op[][], theirs: Op[], steps: Op[][]} */
/** function rebase(w: Wasm, ours: Op[][], theirs: Op[], steps: Op[][]) => Rebased */
export function rebase(w, ours, theirs, steps) {
  const batches = [...ours, theirs, ...steps];
  // Two list lengths, then each batch's: its length and three words a primitive.
  const words = 2 + batches.reduce((n, b) => n + 1 + 3 * b.length, 0);
  const bytes = new Uint8Array(4 * words);
  let at = 0;
  // Little-endian, as the module reads a word.
  const put = (n) => {
    for (let k = 0; k < 4; k++) bytes[at + k] = (n >>> (8 * k)) & 255;
    at += 4;
  };
  /** const putBatch: (Op[]) => Undefined */
  const putBatch = (b) => {
    put(b.length);
    for (const o of b) { put(o.t === "ins" ? OT_INS : OT_DEL); put(o.pos); put(len(o)); }
  };
  put(ours.length);
  ours.forEach(putBatch);
  putBatch(theirs);
  put(steps.length);
  steps.forEach(putBatch);
  const a = withBytes(w, bytes, (p, n) => w.words(w.x.ot_rebase(p, n)));
  let next = 0;
  const word = () => a[next++];
  // A batch answered for batch `given`: an insertion names the one of
  // `given` whose text it inserts.
  /** const readBatch: (Op[]) => Op[] */
  const readBatch = (given) => {
    /** const out: Op[] */
    const out = [];
    for (let n = word(); n > 0; n--) {
      const kind = word(), pos = word(), x = word();
      if (kind === OT_DEL) { out.push(delOp(pos, x)); continue; }
      const o = given[x];
      if (o.t !== "ins") throw new Error("ot_rebase: an insertion that was none");
      out.push(insOp(pos, o.text));
    }
    return out;
  };
  /** const readList: (Op[][]) => Op[][] */
  const readList = (given) => {
    /** const out: Op[][] */
    const out = [];
    for (let n = word(), i = 0; i < n; i++) out.push(readBatch(given[i]));
    return out;
  };
  const movedOurs = readList(ours);
  const movedTheirs = readBatch(theirs);
  return { ours: movedOurs, theirs: movedTheirs, steps: readList(steps) };
}
// A primitive's kind, as `ot_rebase` has it.
/** const OT_INS: Number */
const OT_INS = 0;
/** const OT_DEL: Number */
const OT_DEL = 1;

// A list argument's parts (`hl_regions`, `hl_build`): a u32 word, or a
// text (behind its byte length).
/** type Field = {kind: "word", n: Number} | {kind: "text", bytes: Uint8Array} */
/** function wordField(n: Number) => Field */
export function wordField(n) { return { kind: "word", n }; }
/** function textField(s: String) => Field */
export function textField(s) { return { kind: "text", bytes: enc.encode(s) }; }
// Fields as the module reads a list: little-endian words, each text behind
// its length, nothing padded.
/** function encodeFields(fields: Field[]) => Uint8Array */
export function encodeFields(fields) {
  /** const size: (Field) => Number */
  const size = (f) => (f.kind === "word" ? 4 : 4 + f.bytes.length);
  const out = new Uint8Array(fields.reduce((n, f) => n + size(f), 0));
  let at = 0;
  const word = (n) => {
    for (let k = 0; k < 4; k++) out[at + k] = (n >>> (8 * k)) & 255;
    at += 4;
  };
  for (const f of fields) {
    if (f.kind === "word") word(f.n);
    else {
      word(f.bytes.length);
      out.set(f.bytes, at);
      at += f.bytes.length;
    }
  }
  return out;
}

// Fetch and instantiate the module the server serves.
/** function loadWasm() => Promise<Wasm> */
export async function loadWasm() {
  const r = await fetch("/hl/highlight.wasm");
  if (!r.ok) throw new Error(`the server did not serve /hl/highlight.wasm (${r.status})`);
  const { instance, module } = await WebAssembly.instantiate(await r.arrayBuffer(), {});
  return new Wasm(instance.exports, module);
}
// A new instance of a compiled module.
/** function instantiate(module: WebAssemblyModule) => Promise<Wasm> */
export async function instantiate(module) {
  const instance = await WebAssembly.instantiate(module, {});
  return new Wasm(instance.exports, module);
}
