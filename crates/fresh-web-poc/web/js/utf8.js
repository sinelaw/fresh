// Text measured as the server measures it: in UTF-8 bytes. A code point
// is one UTF-16 unit, or a surrogate pair (4 bytes); a lone surrogate is
// written as U+FFFD (3 bytes), as TextEncoder writes it.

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
// The bytes of one unit that is not half of a pair.
/** function unitBytes(c: Number) => Number */
function unitBytes(c) { return c < 0x80 ? 1 : c < 0x800 ? 2 : 3; }

// The UTF-8 bytes of the code point at UTF-16 index `i` of `s` (4 for a
// pair, which is two units: see `charUnits`).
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
