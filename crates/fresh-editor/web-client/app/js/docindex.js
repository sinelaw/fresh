// What a document view (doc.js) knows of its document's height, kept
// line by line as the text, its decorations, its folds and its cursors
// change, so that a change costs what it touches, never a pass over the
// whole document.
//
// Each source line has a height (its block's, on the block's first line;
// 0 on the others), whether it heads a block as last measured, and
// whether it is dirty: what it draws may have changed since. Lines are
// kept in chunks, each with its sum and its dirty count, so the height
// above a line, the line at a height and the next dirty line are found
// a chunk at a time, and an edit splices only the chunk it lands in.
//
// `refresh` measures the blocks holding dirty lines, and the neighbours
// whose extent changed with them: a block whose first line did not head
// one takes lines from the block above (measured again), and a line after
// a block that did not head one now heads its own.

/** import type { Buffer, Lines, TextChange } from "./buffer.js" */
/** import type { Decor } from "./decor.js" */
import { shiftPos } from "./ot.js";

// Lines per chunk (a chunk is split past twice as many).
const CHUNK = 256;

/** type Chunk = {h: Number[], head: Boolean[], dirty: Boolean[], sum: Number, ndirty: Number} */

// `n` new lines: unmeasured, dirty.
/** function chunkOf(n: Number) => Chunk */
function chunkOf(n) {
  return { h: new Array(n).fill(0), head: new Array(n).fill(false), dirty: new Array(n).fill(true), sum: 0, ndirty: n };
}
// A chunk's sums counted again (exactly: no drift from adding and
// taking away fractions).
/** function recount(c: Chunk) => Undefined */
function recount(c) {
  let s = 0, d = 0;
  for (let k = 0; k < c.h.length; k++) { s += c.h[k]; if (c.dirty[k]) d++; }
  c.sum = s;
  c.ndirty = d;
}

// The line of `L` holding byte `b` (the first or last line for a byte
// before or past them).
/** function lineOf(L: Lines, b: Number) => Number */
function lineOf(L, b) {
  const i = L.indexOf(b);
  return i >= 0 ? i : b < L.start ? 0 : L.count - 1;
}

// A block of lines: its first and last line.
/** type LineSpan = {first: Number, last: Number} */

export class DocIndex {
  constructor() {
    /** this.chunks: Chunk[] */
    this.chunks = [];
    this.count = 0;
    // Whether it follows a held text (none yet, or the text was replaced:
    // `reset` before use).
    this.ready = false;
    // What the heights were measured for (width, line height, skin).
    this.key = "";
    // The cursors' bytes and the folds it was last measured with, moved
    // with the text.
    /** this.cursors: Number[] */
    this.cursors = [];
    /** this.folds: Range[] */
    this.folds = [];
  }

  // `n` lines, none measured.
  /** method reset(n: Number) => Undefined */
  reset(n) {
    this.chunks = [];
    for (let i = 0; i < n; i += CHUNK) this.chunks.push(chunkOf(Math.min(CHUNK, n - i)));
    this.count = n;
    this.ready = true;
  }

  // The chunk holding line `li` and the line's place in it (past the
  // last chunk for `li` == count).
  /** method locate(li: Number) => Number[] */
  locate(li) {
    let i = 0;
    for (const c of this.chunks) {
      if (li < c.h.length) return [i, li];
      li -= c.h.length;
      i++;
    }
    return [this.chunks.length, li];
  }

  // Lines [at, at + removed) replaced by `added` new ones, dirty.
  /** method splice(at: Number, removed: Number, added: Number) => Undefined */
  splice(at, removed, added) {
    let [ci, off] = this.locate(at);
    let left = removed;
    while (left > 0 && ci < this.chunks.length) {
      const c = this.chunks[ci];
      const n = Math.min(left, c.h.length - off);
      c.h.splice(off, n);
      c.head.splice(off, n);
      c.dirty.splice(off, n);
      left -= n;
      if (c.h.length === 0) this.chunks.splice(ci, 1);
      else {
        recount(c);
        if (off >= c.h.length) { ci++; off = 0; }
      }
    }
    if (added > 0) {
      if (this.chunks.length === 0) this.chunks.push(chunkOf(0));
      if (ci >= this.chunks.length) { ci = this.chunks.length - 1; off = this.chunks[ci].h.length; }
      const c = this.chunks[ci];
      const fresh = chunkOf(added);
      c.h = c.h.slice(0, off).concat(fresh.h).concat(c.h.slice(off));
      c.head = c.head.slice(0, off).concat(fresh.head).concat(c.head.slice(off));
      c.dirty = c.dirty.slice(0, off).concat(fresh.dirty).concat(c.dirty.slice(off));
      recount(c);
      if (c.h.length > 2 * CHUNK) {
        /** const parts: Chunk[] */
        const parts = [];
        for (let k = 0; k < c.h.length; k += CHUNK) {
          const p = { h: c.h.slice(k, k + CHUNK), head: c.head.slice(k, k + CHUNK), dirty: c.dirty.slice(k, k + CHUNK), sum: 0, ndirty: 0 };
          recount(p);
          parts.push(p);
        }
        this.chunks.splice(ci, 1, ...parts);
      }
    }
    this.count += added - removed;
    // The folds after the edit move with their lines.
    const d = added - removed;
    this.folds = this.folds.map((f) => (f.start > at ? { start: f.start + d, end: f.end + d } : f));
  }

  // The cursors' bytes moved through `op` (ot.js).
  /** method shift(op: Op) => Undefined */
  shift(op) { this.cursors = this.cursors.map((p) => shiftPos(p, op, true)); }

  // The cursors now at bytes `now` (of held text `L`, with decorations
  // `d`): the lines whose markup shows or hides as they moved dirty: the
  // lines one set holds and the other does not, and the activation scopes
  // (layout.js `active`) one set is in and the other is not.
  /** method cursorsAt(L: Lines, d: Decor, now: Number[]) => Undefined */
  cursorsAt(L, d, now) {
    const was = this.cursors;
    this.cursors = [...now];
    if (was.length === now.length && was.every((p, k) => p === now[k])) return;
    const lines = (ps) => new Set(ps.map((p) => `${lineOf(L, p)}:${lineOf(L, p)}`));
    const scopes = (ps) => new Set(ps.flatMap((p) => d.scopesAt(p).map((r) => `${lineOf(L, r.start)}:${lineOf(L, Math.max(r.start, r.end - 1))}`)));
    for (const [a, b] of [[lines(was), lines(now)], [scopes(was), scopes(now)]]) {
      for (const k of [...a].filter((x) => !b.has(x)).concat([...b].filter((x) => !a.has(x)))) {
        const [from, to] = k.split(":").map(Number);
        this.dirty(from, to);
      }
    }
  }

  // The view's folds now `folds` (line spans): the lines of each fold made
  // or undone dirty.
  /** method foldsAre(folds: Range[]) => Undefined */
  foldsAre(folds) {
    const key = (f) => `${f.start}:${f.end}`;
    const was = new Set(this.folds.map(key)), now = new Set(folds.map(key));
    for (const f of [...this.folds, ...folds]) if (was.has(key(f)) !== now.has(key(f))) this.dirty(f.start, f.end);
    this.folds = folds.map((f) => ({ start: f.start, end: f.end }));
  }

  // Buffer `buf`'s held text changed (`c`, a TextChange; the text is as
  // changed): the edited line dirty, the lines it made new and dirty, the
  // lines it removed gone. A text replaced (or not held whole) is followed
  // again from `reset`.
  /** method change(c: TextChange, buf: Buffer) => Undefined */
  change(c, buf) {
    if (c.kind === "held" || !buf.full) { this.ready = false; return; }
    if (!this.ready) return;
    const L = buf.held;
    const li = L.indexOf(L.start + c.at);
    const added = c.text.split("\n").length - 1;
    this.splice(li + 1, this.count + added - L.count, added);
    this.dirty(li, li);
  }

  // Bytes [s, e] of held text `L` draw otherwise (decor.js `watch`).
  /** method touch(L: Lines, s: Number, e: Number) => Undefined */
  touch(L, s, e) {
    if (!this.ready) return;
    this.dirty(lineOf(L, s), lineOf(L, Math.max(s, e - 1)));
  }

  // Lines `from` to `to` (inclusive) dirty.
  /** method dirty(from: Number, to: Number) => Undefined */
  dirty(from, to) {
    const a = Math.max(0, from), z = Math.min(this.count - 1, to);
    if (z < a) return;
    let [ci, off] = this.locate(a);
    for (let li = a; li <= z && ci < this.chunks.length;) {
      const c = this.chunks[ci];
      for (; off < c.h.length && li <= z; off++, li++) {
        if (!c.dirty[off]) { c.dirty[off] = true; c.ndirty++; }
      }
      ci++;
      off = 0;
    }
  }
  // Every line dirty (what the heights were measured for changed).
  /** method dirtyAll() => Undefined */
  dirtyAll() { this.dirty(0, this.count - 1); }

  // The first dirty line at or after `from` (-1: none).
  /** method nextDirty(from: Number) => Number */
  nextDirty(from) {
    let [ci, off] = this.locate(Math.max(0, from));
    let li = Math.max(0, from) - off;
    for (; ci < this.chunks.length; ci++) {
      const c = this.chunks[ci];
      if (c.ndirty > 0) for (let k = off; k < c.h.length; k++) if (c.dirty[k]) return li + k;
      li += c.h.length;
      off = 0;
    }
    return -1;
  }
  /** method isHead(li: Number) => Boolean */
  isHead(li) {
    const [ci, off] = this.locate(li);
    return ci < this.chunks.length && this.chunks[ci].head[off];
  }

  // Block `b` measured `h` high: its first line heads it with that height,
  // its other lines none, all clean.
  /** method setBlock(b: LineSpan, h: Number) => Undefined */
  setBlock(b, h) {
    let [ci, off] = this.locate(b.first);
    for (let li = b.first; li <= b.last && ci < this.chunks.length;) {
      const c = this.chunks[ci];
      for (; off < c.h.length && li <= b.last; off++, li++) {
        c.h[off] = li === b.first ? h : 0;
        c.head[off] = li === b.first;
        c.dirty[off] = false;
      }
      recount(c);
      ci++;
      off = 0;
    }
  }

  // The height of the lines before line `li`.
  /** method before(li: Number) => Number */
  before(li) {
    let y = 0;
    for (const c of this.chunks) {
      if (li >= c.h.length) { y += c.sum; li -= c.h.length; continue; }
      for (let k = 0; k < li; k++) y += c.h[k];
      return y;
    }
    return y;
  }
  /** method total() => Number */
  total() { return this.chunks.reduce((s, c) => s + c.sum, 0); }
  // Each line's height, in whole pixels (a block's on its first line):
  // the measured heights rounded where they add up to, so the lines'
  // heights sum to the document's.
  /** method heights() => Number[] */
  heights() {
    /** const out: Number[] */
    const out = [];
    let y = 0, at = 0;
    for (const c of this.chunks) {
      for (const h of c.h) {
        y += h;
        const end = Math.round(y);
        out.push(end - at);
        at = end;
      }
    }
    return out;
  }

  // The line whose block is at height `y` and how far into it (a list of
  // at most one: none when nothing is measured).
  /** method lineAt(y: Number) => {line: Number, px: Number}[] */
  lineAt(y) {
    let acc = 0, li = 0;
    /** let last: {line: Number, px: Number}[] */
    let last = [];
    for (const c of this.chunks) {
      if (c.sum > 0 && y < acc + c.sum) {
        let a = acc;
        for (let k = 0; k < c.h.length; k++) {
          if (c.h[k] > 0 && y < a + c.h[k]) return [{ line: li + k, px: Math.max(0, y - a) }];
          a += c.h[k];
        }
      }
      // Past it: its last block, should nothing further down be measured.
      if (c.sum > 0) {
        let k = c.h.length - 1;
        while (c.h[k] === 0) k--;
        last = [{ line: li + k, px: y - (acc + c.sum - c.h[k]) }];
      }
      acc += c.sum;
      li += c.h.length;
    }
    return last;
  }
}

// The dirty lines' blocks of index `ix` measured, with the neighbours
// whose extent changed; the lines still to be declared are left dirty and
// given back, in order. `blockOf(li)`: the block holding line `li` now;
// `pending(lines)`: those of `lines` still to come from the plugins;
// `shows(b)`: whether a block draws (a block all folded away does not);
// `measure(blocks)`: their heights, in order. A block is whatever the
// caller's are, spanning lines `first` to `last`.
/** const refresh: <B> where B has {first: Number, last: Number} => (
 *   DocIndex,
 *   (Number) => B,
 *   (Number[]) => Number[],
 *   (B) => Boolean,
 *   (B[]) => Number[],
 * ) => Number[] */
export function refresh(ix, blockOf, pending, shows, measure) {
  const plan = new Map();
  /** const waits: Number[] */
  const waits = [];
  const linesOf = (b) => { const out = []; for (let k = b.first; k <= b.last; k++) out.push(k); return out; };
  // A block to measure, unless it waits for its lines' declarations.
  const ready = (b) => {
    const w = pending(linesOf(b));
    for (const k of w) waits.push(k);
    return w.length === 0;
  };
  for (let li = ix.nextDirty(0); li >= 0;) {
    const b = blockOf(li);
    if (ready(b)) {
      plan.set(b.first, b);
      // It begins where no block began: the block above lost (or gave)
      // lines to it, and is measured again (and so on up).
      for (let up = b; up.first > 0 && !ix.isHead(up.first);) {
        up = blockOf(up.first - 1);
        if (plan.has(up.first) || !ready(up)) break;
        plan.set(up.first, up);
      }
      // The line after it did not head a block: it heads one now.
      if (b.last + 1 < ix.count && !ix.isHead(b.last + 1)) ix.dirty(b.last + 1, b.last + 1);
    }
    li = ix.nextDirty(b.last + 1);
  }
  const list = [...plan.values()].sort((a, b) => a.first - b.first);
  const drawn = list.filter(shows);
  const hs = measure(drawn);
  let i = 0;
  for (const b of list) ix.setBlock({ first: b.first, last: b.last }, shows(b) ? hs[i++] : 0);
  return [...new Set(waits)].sort((x, y) => x - y);
}
