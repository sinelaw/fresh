// A `number` widget's value rules, as the editor's number cell has them
// (fresh-editor-core `widgets/kinds/number.rs` and `render.rs`): how the
// value is shown, what an edit of it is typed as, how a typed draft is
// read back, and its bounds. The plugin hears the value these give, so
// they are the editor's to the digit.

// Rounded half away from zero, as Rust's `f64::round` (JavaScript's
// `Math.round` takes -2.5 to -2).
/** function roundAway(n: Number) => Number */
export function roundAway(n) {
  return n < 0 ? -Math.round(-n) : Math.round(n);
}

// `value` held to `[min, max]`, either bound absent (null) for none.
/** function clampNumber(value: Number, min: Number | Null, max: Number | Null) => Number */
export function clampNumber(value, min, max) {
  let v = value;
  if (min !== null && v < min) v = min;
  if (max !== null && v > max) v = max;
  return v;
}

// `n` rounded (half away from zero) as Rust's `as i64` takes it: held to
// the i64 range, NaN as 0, written out in full.
/** function i64Text(n: Number) => String */
function i64Text(n) {
  if (Number.isNaN(n)) return "0";
  if (n >= 9223372036854775807) return "9223372036854775807";
  if (n <= -9223372036854775808) return "-9223372036854775808";
  return integerText(roundAway(n));
}

// Integer `n` (a whole double) written out in full, as Rust writes it:
// `toFixed` does that exactly below 1e21, and turns to an exponent from
// there; above, the digits are its mantissa doubled up to its size.
/** function integerText(n: Number) => String */
function integerText(n) {
  if (Math.abs(n) < 1e21) return n.toFixed(0);
  let m = Math.abs(n), e = 0;
  while (m >= 2 ** 53) { m /= 2; e += 1; }
  let digits = m.toFixed(0);
  for (let i = 0; i < e; i++) {
    let carry = 0, out = "";
    for (let j = digits.length - 1; j >= 0; j--) {
      const d = Number(digits[j]) * 2 + carry;
      out = String(d % 10) + out;
      carry = Math.floor(d / 10);
    }
    digits = carry > 0 ? String(carry) + out : out;
  }
  return (n < 0 ? "-" : "") + digits;
}

// `value` to four places as Rust's `{:.4}` writes it: its exact decimal
// rounded, an exact tie to the even digit (JavaScript's `toFixed` rounds
// a tie up), a negative zero signed, infinities and NaN by Rust's names.
/** function fixed4(value: Number) => String */
function fixed4(value) {
  if (Number.isNaN(value)) return "NaN";
  if (!Number.isFinite(value)) return value > 0 ? "inf" : "-inf";
  // (`toFixed` turns to an exponent from 1e21; a double that large has no
  // fraction.)
  if (Math.abs(value) >= 1e21) return `${integerText(value)}.0000`;
  let s = value.toFixed(4);
  // An exact tie at the fifth place: its expansion ends there in a 5.
  const exact = Math.abs(value).toFixed(30);
  const point = exact.indexOf(".");
  if (exact[point + 5] === "5" && /^0*$/.test(exact.slice(point + 6))) {
    const truncated = exact.slice(0, point + 5);
    const last = Number(truncated.at(-1));
    if (last % 2 === 0) s = (value < 0 ? "-" : "") + truncated;
  }
  const negativeZero = value === 0 && 1 / value < 0;
  if (negativeZero || (value < 0 && !s.startsWith("-"))) s = `-${s}`;
  return s;
}

// The value as the cell shows it: a percent's `0.25` as `25%`, an
// integer's rounded, else at most four places, trailing zeros dropped
// (`format_number_value`).
/** function formatNumber(value: Number, integer: Boolean, percent: Boolean) => String */
export function formatNumber(value, integer, percent) {
  if (percent) return `${i64Text(value * 100)}%`;
  if (integer) return i64Text(value);
  const s = fixed4(value);
  return s.includes(".") ? s.replace(/0+$/, "").replace(/\.$/, "") : s;
}

// What an edit of the value opens on: its display units, without a
// percent's `%` (`draft_text`).
/** function draftText(value: Number, integer: Boolean, percent: Boolean) => String */
export function draftText(value, integer, percent) {
  return percent ? i64Text(value * 100) : formatNumber(value, integer, false);
}

// The characters a number is typed with (`is_number_char`).
/** function isNumberChar(c: String) => Boolean */
export function isNumberChar(c) {
  return /^[0-9.-]$/.test(c);
}

// A draft read back as a value: parsed as Rust parses an `f64` (a sign,
// digits with at most one point, an exponent), a percent's scaled back,
// an integer's rounded; none (null) when it is not a number.
/** function parseDraft(text: String, integer: Boolean, percent: Boolean) => Number | Null */
export function parseDraft(text, integer, percent) {
  const t = text.trim();
  if (!/^[+-]?(\d+\.?\d*|\.\d+)([eE][+-]?\d+)?$/.test(t)) return null;
  const n = percent ? Number(t) / 100 : Number(t);
  return integer ? roundAway(n) : n;
}
