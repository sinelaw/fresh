// A document view's height kept incrementally (docindex.js): after an
// edit, a cursor move or a width change, only the blocks that changed are
// measured again and the plugins are asked again only for the lines an
// edit touched; and what is kept is what measuring the whole document
// afresh gives. Blocks here are runs of non-blank lines (a blank line is
// its own); a block's height is a function of its text.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { random } from "./support.mjs";
import { DocIndex, refresh } from "../js/docindex.js";
import { Lines, wholeText } from "../js/buffer.js";
import { byteLen } from "../js/utf8.js";
import { insOp, delOp, movedRanges } from "../js/ot.js";

// A document of `n` lines: paragraphs of three lines between blank lines.
function documentOf(n) {
  const out = [];
  for (let i = 0; i < n; i++) out.push(i % 4 === 3 ? "" : `paragraph ${i >> 2} line ${i % 4}`);
  return out.join("\n");
}

// The block holding line `li` of `L`.
function blockIn(L, li) {
  if (L.lines[li] === "") return { first: li, last: li };
  let first = li, last = li;
  while (first > 0 && L.lines[first - 1] !== "") first--;
  while (last + 1 < L.count && L.lines[last + 1] !== "") last++;
  return { first, last };
}
// A block's height: its lines' bytes (so an edit changes it).
function heightOf(L, b) {
  let h = 4;
  for (let k = b.first; k <= b.last; k++) h += 10 + L.lens[k];
  return h;
}
// The line keys the plugins have seen, as editor_plugins.js keeps them.
function keyOf(L, i) { return `${L.starts[i]}:${L.starts[i] + L.lens[i] + (L.hasNewline(i) ? 1 : 0)}`; }
function allKeys(L) { const s = new Set(); for (let i = 0; i < L.count; i++) s.add(keyOf(L, i)); return s; }

// A document being edited: its text, its index and the plugins' seen
// lines, with counters on what is measured and what is asked.
class Doc {
  constructor(text) {
    this.text = text;
    this.L = new Lines(wholeText(text));
    this.ix = new DocIndex();
    this.seen = new Set();
    this.measured = 0;
    this.asked = 0;
    this.version = 0;
  }
  get buf() { return { full: true, held: this.L }; }
  // A frame: what is pending is offered (counted) and declared, then the
  // dirty blocks measured (counted).
  frame() {
    if (!this.ix.ready) this.ix.reset(this.L.count);
    const pending = (lines) => lines.filter((i) => !this.seen.has(keyOf(this.L, i)));
    const waits = refresh(this.ix, (li) => blockIn(this.L, li), pending, () => true, (bs) => { this.measured += bs.length; return bs.map((b) => heightOf(this.L, b)); });
    if (waits.length === 0) return;
    this.asked += waits.length;
    for (const i of waits) this.seen.add(keyOf(this.L, i));
    this.frame();
  }
  // Edit `op`, as the views and the plugins host follow it.
  edit(op) {
    const at = op.pos;
    this.text = op.t === "ins"
      ? Buffer.from(this.text).subarray(0, at).toString() + op.text + Buffer.from(this.text).subarray(at).toString()
      : Buffer.from(this.text).subarray(0, at).toString() + Buffer.from(this.text).subarray(at + op.len).toString();
    this.L = new Lines(wholeText(this.text));
    this.seen = movedRanges(this.seen, op);
    this.ix.shift(op);
    this.ix.change({ kind: "edit", version: ++this.version, at, removed: op.t === "del" ? op.len : 0, text: op.t === "ins" ? op.text : "" }, this.buf);
  }
  counted(fn) {
    this.measured = 0;
    this.asked = 0;
    fn();
    return { measured: this.measured, asked: this.asked };
  }
  // What the index keeps is what the whole document measured afresh gives.
  check() {
    const fresh = new Doc(this.text);
    fresh.seen = allKeys(fresh.L);
    fresh.frame();
    assert.equal(this.ix.count, this.L.count);
    assert.equal(this.ix.total(), fresh.ix.total());
    for (let li = 0; li <= this.L.count; li += 37) assert.equal(this.ix.before(li), fresh.ix.before(li), `height above line ${li}`);
  }
}

const NO_DECOR = { scopesAt: (_p) => [] };

test("opening asks for every line once and measures every block once", () => {
  const d = new Doc(documentOf(2000));
  const c = d.counted(() => d.frame());
  assert.equal(c.asked, 2000);
  assert.equal(c.measured, 1000);
  d.check();
  // Nothing changed: nothing more.
  assert.deepEqual(d.counted(() => d.frame()), { measured: 0, asked: 0 });
});

test("an Enter in the middle of 2,000 lines asks for the two halves and measures one block", () => {
  const d = new Doc(documentOf(2000));
  d.frame();
  const li = 1001;
  const at = d.L.starts[li] + 5;
  const c = d.counted(() => { d.edit(insOp(at, "\n")); d.frame(); });
  assert.equal(c.asked, 2);
  assert.ok(c.measured <= 2, `measured ${c.measured}`);
  d.check();
  // A Backspace joining them again.
  const back = d.counted(() => { d.edit(delOp(at, 1)); d.frame(); });
  assert.ok(back.asked <= 1, `asked ${back.asked}`);
  assert.ok(back.measured <= 2, `measured ${back.measured}`);
  d.check();
});

test("an Enter that splits a block or a blank line that joins two re-measures only them", () => {
  const d = new Doc(documentOf(2000));
  d.frame();
  // A blank line typed inside a paragraph: two blocks and a blank.
  const at = d.L.starts[802];
  const split = d.counted(() => { d.edit(insOp(at, "\n")); d.frame(); });
  assert.ok(split.asked <= 2 && split.measured <= 3, JSON.stringify(split));
  d.check();
  // The blank line between two paragraphs removed: one block.
  assert.equal(d.L.lines[1204], "");
  const blank = d.L.starts[1204];
  const join = d.counted(() => { d.edit(delOp(blank - 1, 1)); d.frame(); });
  assert.ok(join.asked <= 1 && join.measured <= 2, JSON.stringify(join));
  d.check();
});

test("a pasted run of lines and a deleted run measure only what they touch", () => {
  const d = new Doc(documentOf(2000));
  d.frame();
  const paste = d.counted(() => { d.edit(insOp(d.L.starts[500] + 3, "a\nb\n\nc\nd")); d.frame(); });
  assert.ok(paste.asked <= 5 && paste.measured <= 4, JSON.stringify(paste));
  d.check();
  const from = d.L.starts[1500] + 2, to = d.L.starts[1530] + 4;
  const cut = d.counted(() => { d.edit(delOp(from, to - from)); d.frame(); });
  assert.ok(cut.asked <= 1 && cut.measured <= 2, JSON.stringify(cut));
  d.check();
});

test("a cursor moving between lines re-measures at most the two blocks it left and entered", () => {
  const d = new Doc(documentOf(2000));
  d.ix.reset(d.L.count);
  d.ix.cursorsAt(d.L, NO_DECOR, [d.L.starts[100]]);
  d.frame();
  const c = d.counted(() => { d.ix.cursorsAt(d.L, NO_DECOR, [d.L.starts[1700] + 2]); d.frame(); });
  assert.deepEqual(c, { measured: 2, asked: 0 });
  // Along its line: nothing.
  const along = d.counted(() => { d.ix.cursorsAt(d.L, NO_DECOR, [d.L.starts[1700] + 4]); d.frame(); });
  assert.deepEqual(along, { measured: 0, asked: 0 });
  // Into an activation scope over lines 1704 to 1706 (from outside it):
  // that block too.
  const scope = { start: d.L.starts[1704], end: d.L.starts[1706] + 3 };
  const scoped = { scopesAt: (p) => (p >= scope.start && p < scope.end ? [scope] : []) };
  const into = d.counted(() => { d.ix.cursorsAt(d.L, scoped, [d.L.starts[1705]]); d.frame(); });
  assert.deepEqual(into, { measured: 2, asked: 0 });
  d.check();
});

test("a width change measures every block once; a fold its lines' blocks", () => {
  const d = new Doc(documentOf(2000));
  d.frame();
  const w = d.counted(() => { d.ix.dirtyAll(); d.frame(); });
  assert.deepEqual(w, { measured: 1000, asked: 0 });
  const fold = d.counted(() => { d.ix.foldsAre([{ start: 40, end: 50 }]); d.frame(); });
  // Lines 40 to 50: three paragraphs and the two blank lines between.
  assert.deepEqual(fold, { measured: 5, asked: 0 });
});

test("random edits keep the index what measuring afresh gives, re-asking only edited lines", () => {
  for (let seed = 1; seed <= 20; seed++) {
    const rnd = random(seed);
    const d = new Doc(documentOf(300));
    d.frame();
    for (let step = 0; step < 40; step++) {
      const size = byteLen(d.text);
      const at = Math.floor(rnd() * (size + 1));
      const op = rnd() < 0.5 || size === 0
        ? insOp(at, ["x", "\n", "\n\n", "ab\ncd"][Math.floor(rnd() * 4)])
        : delOp(Math.min(at, size - 1), Math.min(size - Math.min(at, size - 1), 1 + Math.floor(rnd() * 30)));
      const lines = op.t === "ins" ? op.text.split("\n").length : 1;
      const c = d.counted(() => { d.edit(op); d.frame(); });
      assert.ok(c.asked <= lines + 1, `seed ${seed} step ${step}: asked ${c.asked}`);
      d.check();
    }
  }
});
