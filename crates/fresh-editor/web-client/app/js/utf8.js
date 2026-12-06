// Text measured as the server measures it: in UTF-8 bytes. A code point
// is one UTF-16 unit, or a surrogate pair (4 bytes).
//
// A document's bytes need not be UTF-8: a byte that is part of no
// character (a file's stray byte, always 0x80 or more) is held as the lone
// low surrogate U+DC00 + the byte, which no decoded text holds, and
// counts as the one byte it is (the editor draws it `<XX>` and steps over
// it a byte at a time). Any other lone surrogate is written as U+FFFD (3
// bytes), as TextEncoder writes it.

// Whether UTF-16 unit `u` is the first or the second half of a surrogate
// pair.
/** function isHigh(u: Number) => Boolean */
export function isHigh(u) { return u >= 0xd800 && u < 0xdc00; }
/** function isLow(u: Number) => Boolean */
export function isLow(u) { return u >= 0xdc00 && u < 0xe000; }

// Whether `s` has a surrogate pair at `i`.
/** function pairAt(s: String, i: Number) => Boolean */
export function pairAt(s, i) {
  return isHigh(s.charCodeAt(i)) && i + 1 < s.length && isLow(s.charCodeAt(i + 1));
}
// Whether UTF-16 unit `u`, not half of a pair, holds a byte that is part
// of no character.
/** function isByteUnit(u: Number) => Boolean */
function isByteUnit(u) { return u >= 0xdc80 && u <= 0xdcff; }
// The byte held at UTF-16 index `i` of `s` for none of a character, or -1
// (a character there, or the second half of a pair).
/** function loneByteAt(s: String, i: Number) => Number */
export function loneByteAt(s, i) {
  const u = s.charCodeAt(i);
  return isByteUnit(u) && !(i > 0 && isHigh(s.charCodeAt(i - 1))) ? u - 0xdc00 : -1;
}
// Byte `b`, part of no character, as it is held.
/** function loneByte(b: Number) => String */
export function loneByte(b) { return String.fromCharCode(0xdc00 + b); }
// The bytes of one unit that is not half of a pair.
/** function unitBytes(c: Number) => Number */
function unitBytes(c) { return c < 0x80 ? 1 : c < 0x800 ? 2 : isByteUnit(c) ? 1 : 3; }

// The UTF-8 bytes of the code point at UTF-16 index `i` of `s` (4 for a
// pair, which is two units: see `charUnits`; 1 for a byte held for none).
/** function charBytes(s: String, i: Number) => Number */
export function charBytes(s, i) { return pairAt(s, i) ? 4 : unitBytes(s.charCodeAt(i)); }
// The UTF-16 units of a code point of `bytes` UTF-8 bytes.
/** function charUnits(bytes: Number) => Number */
export function charUnits(bytes) { return bytes === 4 ? 2 : 1; }

// The UTF-8 length of `s`.
/** function byteLen(s: String) => Number */
export function byteLen(s) {
  let n = 0;
  for (let i = 0; i < s.length;) {
    const w = charBytes(s, i);
    n += w;
    i += charUnits(w);
  }
  return n;
}

// The UTF-16 index of byte offset `b` within `s`.
/** function byteToIdx(s: String, b: Number) => Number */
export function byteToIdx(s, b) {
  let n = 0, i = 0;
  while (i < s.length && n < b) {
    const w = charBytes(s, i);
    n += w;
    i += charUnits(w);
  }
  return i;
}

// The code points among the first `n` UTF-16 units of `s` (a pair is one).
/** function codePoints(s: String, n: Number) => Number */
export function codePoints(s, n) {
  let k = 0;
  for (let i = 0; i < n; i++) {
    if (pairAt(s, i)) i++;
    k++;
  }
  return k;
}

// ---------------------------------------------------------------- the wire

// A lone surrogate (half of no pair), or one holding a byte.
const LONE = /[\ud800-\udbff](?![\udc00-\udfff])|(?<![\ud800-\udbff])[\udc00-\udfff]/;
const LONE_ALL = new RegExp(LONE.source, "g");
const LONE_BYTE_ALL = /(?<![\ud800-\udbff])[\udc80-\udcff]/g;

// A document's bytes as the server sends them (its `Text`: UTF-8 runs and
// lone bytes), as held here. The one way text comes from the server.
/** function fromWire(parts: (String | Number)[]) => String */
export function fromWire(parts) {
  return parts.map((p) => (typeof p === "number" ? loneByte(p) : p)).join("");
}
// Text as the server takes it: its UTF-8 runs and, as themselves, the
// bytes it holds for none of a character (so a byte taken out comes back
// as it was). Any other lone surrogate goes as U+FFFD, as it was counted.
// The one way text goes to the server.
/** function toWire(s: String) => (String | Number)[] */
export function toWire(s) {
  if (s === "") return [];
  if (!LONE.test(s)) return [s];
  /** const out: (String | Number)[] */
  const out = [];
  const run = (a, z) => { if (z > a) out.push(s.slice(a, z).replace(LONE_ALL, "�")); };
  let from = 0;
  for (let i = 0; i < s.length; i++) {
    const b = loneByteAt(s, i);
    if (b < 0) continue;
    run(from, i);
    out.push(b);
    from = i + 1;
  }
  run(from, s.length);
  return out;
}

// Text as the page's WebAssembly module reads it, its offsets kept: each
// byte held for none of a character as one control character, U+001A,
// one byte as the byte is (the module reads UTF-8 text). Its answers are
// offsets, never text: a held byte cannot come back from it.
/** function forModule(s: String) => String */
export function forModule(s) { return s.replace(LONE_BYTE_ALL, "\x1a"); }
// Whether `s` holds a byte for none of a character.
/** function holdsBytes(s: String) => Boolean */
export function holdsBytes(s) { return s.search(LONE_BYTE_ALL) >= 0; }
