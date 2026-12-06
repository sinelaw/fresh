// Held text: UTF-16 indices and UTF-8 bytes through a long line's offset
// checkpoints, kept through edits; windows cut inside a huge line. The
// oracle is the text as one string, measured from its start.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { random, pick, PIECES } from "./support.mjs";
import { Lines, wholeText } from "../js/buffer.js";
import { byteLen, fromWire, toWire, loneByte } from "../js/utf8.js";
import { insOp, delOp, wireOp } from "../js/ot.js";

const SEEDS = 30;

// Pieces with a document's stray bytes among them (each part of no
// character, held as one unit: utf8.js).
const BYTE_PIECES = [...PIECES, loneByte(0xff), loneByte(0x80), loneByte(0xe2) + loneByte(0x82)];
// A random text of `n` of `pieces`, with a newline now and then (`lines`).
function randomText(rnd, n, lines, pieces) {
  let s = "";
  for (let k = 0; k < n; k++) s += lines && rnd() < 0.002 ? "\n" : pick(rnd, pieces);
  return s;
}
// The code point boundaries of `s` in UTF-16 units, with their bytes.
function codePointBoundaries(s) {
  const out = [{ idx: 0, b: 0 }];
  let b = 0;
  for (let i = 0; i < s.length;) {
    const cp = s.codePointAt(i) ?? 0;
    b += byteLen(String.fromCodePoint(cp));
    i += cp > 0xffff ? 2 : 1;
    out.push({ idx: i, b });
  }
  return out;
}
// Every line of `L` converts each code point boundary both ways, and
// refuses an index or byte inside a character.
function assertOffsets(L, seed) {
  L.lines.forEach((s, i) => {
    const bs = codePointBoundaries(s);
    const bytes = new Set(bs.map((x) => x.b)), idxs = new Set(bs.map((x) => x.idx));
    for (const { idx, b } of bs) {
      assert.equal(L.byteAt(i, idx), b, `seed ${seed} line ${i}: byte of index ${idx}`);
      assert.equal(L.idxAt(i, b), idx, `seed ${seed} line ${i}: index of byte ${b}`);
    }
    for (let b = 0; b <= L.lens[i]; b += 7) if (!bytes.has(b)) assert.throws(() => L.idxAt(i, b), `seed ${seed}: byte ${b} is inside a character`);
    for (let idx = 0; idx <= s.length; idx += 5) if (!idxs.has(idx)) assert.throws(() => L.byteAt(i, idx), `seed ${seed}: index ${idx} is inside a character`);
    // A byte inside a character goes back to where that character starts.
    let k = 0;
    for (let b = 0; b <= L.lens[i]; b += 3) {
      while (k + 1 < bs.length && bs[k + 1].b <= b) k++;
      const start = bs[k].b;
      assert.equal(L.charStart(L.starts[i] + b), L.starts[i] + start, `seed ${seed} line ${i}: character start of byte ${b}`);
    }
  });
}

for (const [kind, pieces] of [["text", PIECES], ["text with stray bytes", BYTE_PIECES]]) {
  test(`offsets convert both ways on every code point boundary of long lines (${kind})`, () => {
    for (let seed = 1; seed <= SEEDS; seed++) {
      const rnd = random(seed);
      const L = new Lines(wholeText(randomText(rnd, 3000, true, pieces)));
      assertOffsets(L, seed);
    }
  });

  test(`offsets and text stay right through random edits (${kind})`, () => {
    for (let seed = 1; seed <= SEEDS; seed++) {
      const rnd = random(seed);
      let text = randomText(rnd, 2500, true, pieces);
      const L = new Lines(wholeText(text));
      // Convert once, so the long lines have their checkpoints to keep.
      assertOffsets(L, seed);
      for (let step = 0; step < 25; step++) {
        const bs = codePointBoundaries(text);
        const at = pick(rnd, bs);
        const op = rnd() < 0.6
          ? insOp(at.b, pick(rnd, [...pieces, "\n", "ab\ncd"]))
          : delOp(at.b, pick(rnd, bs.filter((x) => x.b > at.b).slice(0, 6).map((x) => x.b - at.b).concat([0])));
        L.splice(op);
        text = op.t === "ins" ? text.slice(0, at.idx) + op.text + text.slice(at.idx) : text.slice(0, at.idx) + text.slice((bs.find((x) => x.b === at.b + op.len) ?? at).idx);
        assert.equal(L.lines.join("\n"), text, `seed ${seed} step ${step}: the held text`);
        assert.deepEqual(L.lens, L.lines.map((s) => byteLen(s)), `seed ${seed} step ${step}: line lengths`);
      }
      assertOffsets(L, seed);
    }
  });
}

test("a window cut inside a line holds no newline at its cut ends", () => {
  const text = "x".repeat(50) + "\n" + "y".repeat(30) + "\n" + "z".repeat(40);
  // Bytes [20, 100): inside the first line to inside the third.
  const w = { start: 20, text: text.slice(20, 100), bof: false, eof: false, firstLine: 0, headCut: true, tailCut: true };
  const L = new Lines(w);
  assert.equal(L.count, 3);
  assert.equal(L.startsLine(0), false);
  assert.equal(L.startsLine(1), true);
  assert.equal(L.hasNewline(1), true);
  assert.equal(L.hasNewline(2), false, "the last held line goes on past the window");
  assert.equal(L.heldEnd(), 100);
  assert.equal(L.indexOf(100), 2);
  assert.equal(L.indexOf(101), -1);
  assert.equal(L.text(45, 85), text.slice(45, 85));
  // An edit at the cut end goes on the held part.
  L.splice(insOp(100, "!!"));
  assert.equal(L.lines[2], "z".repeat(18) + "!!");
});

test("a window holding stray bytes is measured in the document's bytes", () => {
  // As `doc.window` sends it: bytes 100.. of a document, a stray 0xFF, an
  // unfinished sequence (E2 82) and a stray 0x80 among its text.
  const parts = ["café ", 255, " and ", 226, 130, " cut\n", 128, "tail\n"];
  const L = new Lines({ start: 100, text: fromWire(parts), bof: false, eof: true, firstLine: 7, headCut: false, tailCut: false });
  assert.deepEqual(L.lens, [18, 5, 0]);
  assert.deepEqual(L.starts, [100, 119, 125]);
  // Each stray byte is one character of one byte: a boundary on either
  // side of it, and none inside é.
  assert.equal(L.charStart(104), 103);
  for (const b of [106, 107, 112, 113, 114, 119, 120]) assert.equal(L.charStart(b), b, `byte ${b}`);
  assert.equal(L.idxOf(0, 107), 6);
  assert.equal(L.posAt(0, 6), 107);
  assert.equal(L.text(106, 107), loneByte(0xff));
  assert.deepEqual(toWire(L.text(100, 125) ?? ""), parts);
});

test("an edit after a stray byte lands at the byte it was made at", () => {
  const L = new Lines({ start: 0, text: fromWire(["ab", 255, "cd\n", 226, 130, "x"]), bof: true, eof: true, firstLine: 0, headCut: false, tailCut: false });
  // Typed after the 0xFF: byte 3, as the server counts it.
  const typed = insOp(L.posAt(0, 3), "Z");
  assert.equal(typed.pos, 3);
  L.splice(typed);
  assert.deepEqual(toWire(L.lines[0]), ["ab", 255, "Zcd"]);
  assert.deepEqual(L.lens, [6, 3]);
  assert.deepEqual(L.starts, [0, 7]);
  // On the second line, after its two stray bytes.
  const end = insOp(L.posAt(1, 2), "!");
  assert.equal(end.pos, 9);
  L.splice(end);
  assert.deepEqual(toWire(L.lines[1]), [226, 130, "!x"]);
  // Deleting a stray byte, and the undo that puts it back: as the byte.
  const gone = L.text(2, 3) ?? "";
  L.splice(delOp(2, 1));
  assert.equal(L.lines[0], "abZcd");
  assert.deepEqual(wireOp(insOp(2, gone)), { t: "ins", pos: 2, text: [255] });
  L.splice(insOp(2, gone));
  assert.deepEqual(toWire(L.lines.join("\n")), ["ab", 255, "Zcd\n", 226, 130, "!x"]);
});
