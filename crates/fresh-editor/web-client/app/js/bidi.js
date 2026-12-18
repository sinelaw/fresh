// Bidirectional text in the grid (Unicode UAX #9, the parts a row of
// plain text needs): a row's cells are reordered to the order they are
// seen in, a right-to-left paragraph's rows are drawn from the right
// edge, brackets in right-to-left runs are mirrored and Arabic letters take
// the presentation form their neighbours call for (each cell is drawn on
// its own, so the browser cannot join them). The terminal editor does the
// same (fresh-core's bidi and fresh-ui's arabic_shaping), so both agree
// on a row.

// A character's bidi class, as far as these rules tell them apart.
/** function classOf(c: String) => String */
export function classOf(c) {
  const cp = c.codePointAt(0) ?? 0;
  if (cp >= 0x30 && cp <= 0x39) return "EN";
  if (cp >= 0x6f0 && cp <= 0x6f9) return "EN";
  if ((cp >= 0x660 && cp <= 0x669) || (cp >= 0x66b && cp <= 0x66c)) return "AN";
  if (cp === 0x200f) return "R";
  if (cp === 0x200e) return "L";
  if (cp === 0x61c) return "AL";
  if (/\p{Mn}|\p{Me}/u.test(c)) return "NSM";
  if ((cp >= 0x590 && cp <= 0x5ff) || (cp >= 0x7c0 && cp <= 0x85f) || (cp >= 0xfb1d && cp <= 0xfb4f) || (cp >= 0x10800 && cp <= 0x10fff)) return "R";
  if ((cp >= 0x600 && cp <= 0x6ff) || (cp >= 0x700 && cp <= 0x7bf) || (cp >= 0x860 && cp <= 0x8ff) || (cp >= 0xfb50 && cp <= 0xfdff) || (cp >= 0xfe70 && cp <= 0xfefc)) return "AL";
  if (c === "+" || c === "-") return "ES";
  if (c === "," || c === "." || c === ":" || c === "/" || c === " ") return "CS";
  if (/[#$%¢-¥°±‰-‴₠-⃏]/u.test(c)) return "ET";
  if (c === " " || c === "\t") return "WS";
  if (/\p{L}|\p{Mc}/u.test(c)) return "L";
  return "ON";
}

// Whether `text` has a right-to-left character (else nothing moves). (Not
// U+FEFF, the byte order mark: it is boundary-neutral, as in Rust.)
/** function hasRtl(text: String) => Boolean */
export function hasRtl(text) { return /[֐-ࣿיִ-﷿ﹰ-ﻼ‏]|[\u{10800}-\u{10fff}]/u.test(text); }

// The direction of the paragraph `text`: its first strong character's.
/** function paragraphRtl(text: String) => Boolean */
export function paragraphRtl(text) {
  for (const ch of text) {
    const k = classOf(ch);
    if (k === "L") return false;
    if (k === "R" || k === "AL") return true;
  }
  return false;
}

// Each unit's resolved level (even: left to right), units given in
// logical order, by their first character.
/** function levelsOf(units: String[], rtl: Boolean) => Number[] */
export function levelsOf(units, rtl) {
  const base = rtl ? 1 : 0;
  const e = rtl ? "R" : "L";
  const t = units.map((u) => classOf(u));
  // W1: a mark takes the class of what it rides on.
  for (let i = 0; i < t.length; i++) if (t[i] === "NSM") t[i] = i === 0 ? e : t[i - 1] === "WS" ? "ON" : t[i - 1];
  // W2, W3: digits after Arabic letters are Arabic numbers; AL is R.
  let strong = e;
  for (let i = 0; i < t.length; i++) {
    if (t[i] === "L" || t[i] === "R" || t[i] === "AL") strong = t[i];
    else if (t[i] === "EN" && strong === "AL") t[i] = "AN";
  }
  for (let i = 0; i < t.length; i++) if (t[i] === "AL") t[i] = "R";
  // W4: one separator between two numbers of a kind joins them.
  for (let i = 1; i + 1 < t.length; i++) {
    if (t[i] === "ES" && t[i - 1] === "EN" && t[i + 1] === "EN") t[i] = "EN";
    else if (t[i] === "CS" && t[i - 1] === t[i + 1] && (t[i - 1] === "EN" || t[i - 1] === "AN")) t[i] = t[i - 1];
  }
  // W5: terminators next to European numbers are numbers.
  for (let i = 0; i < t.length; i++) {
    if (t[i] !== "ET") continue;
    let j = i;
    while (j < t.length && t[j] === "ET") j++;
    if ((i > 0 && t[i - 1] === "EN") || (j < t.length && t[j] === "EN")) for (let k = i; k < j; k++) t[k] = "EN";
    i = j - 1;
  }
  // W6: the rest of the separators and terminators are neutral.
  for (let i = 0; i < t.length; i++) if (t[i] === "ES" || t[i] === "ET" || t[i] === "CS") t[i] = "ON";
  // W7: European numbers after a left-to-right letter are left to right.
  strong = e;
  for (let i = 0; i < t.length; i++) {
    if (t[i] === "L" || t[i] === "R") strong = t[i];
    else if (t[i] === "EN" && strong === "L") t[i] = "L";
  }
  // N0: a bracket pair takes the direction of what it holds, so
  // "(world)" stays whole in a right-to-left paragraph.
  /** function dirOf(k: String) => String */
  const dirOf = (k) => (k === "L" ? "L" : k === "R" || k === "EN" || k === "AN" ? "R" : "");
  /** let open: Number[] */
  let open = [];
  for (let i = 0; i < t.length; i++) {
    if (t[i] !== "ON") continue;
    const u = units[i];
    if (u === "(" || u === "[" || u === "{") { open.push(i); continue; }
    const want = u === ")" ? "(" : u === "]" ? "[" : u === "}" ? "{" : "";
    if (want === "") continue;
    let at = open.length - 1;
    while (at >= 0 && units[open[at]] !== want) at--;
    if (at < 0) continue;
    const o = open[at];
    open = open.slice(0, at);
    const inside = t.slice(o + 1, i).map(dirOf);
    let d = "";
    if (inside.includes(e)) d = e;
    else if (inside.some((x) => x !== "")) {
      const opp = e === "L" ? "R" : "L";
      const prior = t.slice(0, o).map(dirOf).filter((x) => x !== "").at(-1) ?? e;
      d = prior === opp ? opp : e;
    }
    if (d !== "") { t[o] = d; t[i] = d; }
  }
  // N1, N2: neutrals between two of a direction take it (numbers count as
  // right to left); otherwise the paragraph's.
  for (let i = 0; i < t.length; i++) {
    if (dirOf(t[i]) !== "") continue;
    let j = i;
    while (j < t.length && dirOf(t[j]) === "") j++;
    const before = i === 0 ? e : dirOf(t[i - 1]);
    const after = j === t.length ? e : dirOf(t[j]);
    const d = before === after ? before : e;
    for (let k = i; k < j; k++) t[k] = d;
    i = j - 1;
  }
  // I1, I2.
  return t.map((k) => {
    if (base === 0) return k === "R" ? 1 : k === "AN" || k === "EN" ? 2 : 0;
    return k === "L" || k === "EN" || k === "AN" ? 2 : 1;
  });
}

// The logical index of each unit in the order they are seen (L2).
/** function visualOrder(levels: Number[]) => Number[] */
export function visualOrder(levels) {
  const order = levels.map((_, i) => i);
  const top = levels.reduce((m, l) => Math.max(m, l), 0);
  const low = levels.reduce((m, l) => (l % 2 === 1 ? Math.min(m, l) : m), top + 1);
  for (let lv = top; lv >= low; lv--) {
    for (let i = 0; i < order.length; i++) {
      if (levels[order[i]] < lv) continue;
      let j = i;
      while (j < order.length && levels[order[j]] >= lv) j++;
      const run = order.slice(i, j).reverse();
      for (let k = 0; k < run.length; k++) order[i + k] = run[k];
      i = j;
    }
  }
  return order;
}

const MIRRORS = "()[]{}<>«»‹›⁅⁆⁽⁾₍₎≤≥≦≧⟨⟩⟪⟫┌┐└┘├┤╭╮╰╯▌▐▏▕";
// Character `c` as a right-to-left run draws it (a bracket faces the other
// way).
/** function mirror(c: String) => String */
export function mirror(c) {
  const i = MIRRORS.indexOf(c);
  if (i < 0 || c.length !== 1) return c;
  return MIRRORS[i % 2 === 0 ? i + 1 : i - 1];
}

// (base, isolated, final, initial, medial); 0 where a form does not exist.
const FORMS = [
  [0x0621, 0xFE80, 0x0000, 0x0000, 0x0000],
  [0x0622, 0xFE81, 0xFE82, 0x0000, 0x0000],
  [0x0623, 0xFE83, 0xFE84, 0x0000, 0x0000],
  [0x0624, 0xFE85, 0xFE86, 0x0000, 0x0000],
  [0x0625, 0xFE87, 0xFE88, 0x0000, 0x0000],
  [0x0626, 0xFE89, 0xFE8A, 0xFE8B, 0xFE8C],
  [0x0627, 0xFE8D, 0xFE8E, 0x0000, 0x0000],
  [0x0628, 0xFE8F, 0xFE90, 0xFE91, 0xFE92],
  [0x0629, 0xFE93, 0xFE94, 0x0000, 0x0000],
  [0x062A, 0xFE95, 0xFE96, 0xFE97, 0xFE98],
  [0x062B, 0xFE99, 0xFE9A, 0xFE9B, 0xFE9C],
  [0x062C, 0xFE9D, 0xFE9E, 0xFE9F, 0xFEA0],
  [0x062D, 0xFEA1, 0xFEA2, 0xFEA3, 0xFEA4],
  [0x062E, 0xFEA5, 0xFEA6, 0xFEA7, 0xFEA8],
  [0x062F, 0xFEA9, 0xFEAA, 0x0000, 0x0000],
  [0x0630, 0xFEAB, 0xFEAC, 0x0000, 0x0000],
  [0x0631, 0xFEAD, 0xFEAE, 0x0000, 0x0000],
  [0x0632, 0xFEAF, 0xFEB0, 0x0000, 0x0000],
  [0x0633, 0xFEB1, 0xFEB2, 0xFEB3, 0xFEB4],
  [0x0634, 0xFEB5, 0xFEB6, 0xFEB7, 0xFEB8],
  [0x0635, 0xFEB9, 0xFEBA, 0xFEBB, 0xFEBC],
  [0x0636, 0xFEBD, 0xFEBE, 0xFEBF, 0xFEC0],
  [0x0637, 0xFEC1, 0xFEC2, 0xFEC3, 0xFEC4],
  [0x0638, 0xFEC5, 0xFEC6, 0xFEC7, 0xFEC8],
  [0x0639, 0xFEC9, 0xFECA, 0xFECB, 0xFECC],
  [0x063A, 0xFECD, 0xFECE, 0xFECF, 0xFED0],
  [0x0641, 0xFED1, 0xFED2, 0xFED3, 0xFED4],
  [0x0642, 0xFED5, 0xFED6, 0xFED7, 0xFED8],
  [0x0643, 0xFED9, 0xFEDA, 0xFEDB, 0xFEDC],
  [0x0644, 0xFEDD, 0xFEDE, 0xFEDF, 0xFEE0],
  [0x0645, 0xFEE1, 0xFEE2, 0xFEE3, 0xFEE4],
  [0x0646, 0xFEE5, 0xFEE6, 0xFEE7, 0xFEE8],
  [0x0647, 0xFEE9, 0xFEEA, 0xFEEB, 0xFEEC],
  [0x0648, 0xFEED, 0xFEEE, 0x0000, 0x0000],
  [0x0649, 0xFEEF, 0xFEF0, 0xFBE8, 0xFBE9],
  [0x064A, 0xFEF1, 0xFEF2, 0xFEF3, 0xFEF4],
  [0x0671, 0xFB50, 0xFB51, 0x0000, 0x0000],
  [0x0677, 0xFBDD, 0x0000, 0x0000, 0x0000],
  [0x0679, 0xFB66, 0xFB67, 0xFB68, 0xFB69],
  [0x067A, 0xFB5E, 0xFB5F, 0xFB60, 0xFB61],
  [0x067B, 0xFB52, 0xFB53, 0xFB54, 0xFB55],
  [0x067E, 0xFB56, 0xFB57, 0xFB58, 0xFB59],
  [0x067F, 0xFB62, 0xFB63, 0xFB64, 0xFB65],
  [0x0680, 0xFB5A, 0xFB5B, 0xFB5C, 0xFB5D],
  [0x0683, 0xFB76, 0xFB77, 0xFB78, 0xFB79],
  [0x0684, 0xFB72, 0xFB73, 0xFB74, 0xFB75],
  [0x0686, 0xFB7A, 0xFB7B, 0xFB7C, 0xFB7D],
  [0x0687, 0xFB7E, 0xFB7F, 0xFB80, 0xFB81],
  [0x0688, 0xFB88, 0xFB89, 0x0000, 0x0000],
  [0x068C, 0xFB84, 0xFB85, 0x0000, 0x0000],
  [0x068D, 0xFB82, 0xFB83, 0x0000, 0x0000],
  [0x068E, 0xFB86, 0xFB87, 0x0000, 0x0000],
  [0x0691, 0xFB8C, 0xFB8D, 0x0000, 0x0000],
  [0x0698, 0xFB8A, 0xFB8B, 0x0000, 0x0000],
  [0x06A4, 0xFB6A, 0xFB6B, 0xFB6C, 0xFB6D],
  [0x06A6, 0xFB6E, 0xFB6F, 0xFB70, 0xFB71],
  [0x06A9, 0xFB8E, 0xFB8F, 0xFB90, 0xFB91],
  [0x06AD, 0xFBD3, 0xFBD4, 0xFBD5, 0xFBD6],
  [0x06AF, 0xFB92, 0xFB93, 0xFB94, 0xFB95],
  [0x06B1, 0xFB9A, 0xFB9B, 0xFB9C, 0xFB9D],
  [0x06B3, 0xFB96, 0xFB97, 0xFB98, 0xFB99],
  [0x06BA, 0xFB9E, 0xFB9F, 0x0000, 0x0000],
  [0x06BB, 0xFBA0, 0xFBA1, 0xFBA2, 0xFBA3],
  [0x06BE, 0xFBAA, 0xFBAB, 0xFBAC, 0xFBAD],
  [0x06C0, 0xFBA4, 0xFBA5, 0x0000, 0x0000],
  [0x06C1, 0xFBA6, 0xFBA7, 0xFBA8, 0xFBA9],
  [0x06C5, 0xFBE0, 0xFBE1, 0x0000, 0x0000],
  [0x06C6, 0xFBD9, 0xFBDA, 0x0000, 0x0000],
  [0x06C7, 0xFBD7, 0xFBD8, 0x0000, 0x0000],
  [0x06C8, 0xFBDB, 0xFBDC, 0x0000, 0x0000],
  [0x06C9, 0xFBE2, 0xFBE3, 0x0000, 0x0000],
  [0x06CB, 0xFBDE, 0xFBDF, 0x0000, 0x0000],
  [0x06CC, 0xFBFC, 0xFBFD, 0xFBFE, 0xFBFF],
  [0x06D0, 0xFBE4, 0xFBE5, 0xFBE6, 0xFBE7],
  [0x06D2, 0xFBAE, 0xFBAF, 0x0000, 0x0000],
  [0x06D3, 0xFBB0, 0xFBB1, 0x0000, 0x0000]
];
/** let formsBy: Map<Number, Number[]> */
let formsBy = new Map();
/** function formsOf(cp: Number) => Number[] */
function formsOf(cp) {
  if (formsBy.size === 0) for (const f of FORMS) formsBy.set(f[0], f);
  return formsBy.get(cp) ?? [];
}
// How a letter joins: D(ual), R(ight only), C(ausing), T(ransparent), N(one).
/** function joinOf(u: String) => String */
function joinOf(u) {
  const cp = u.codePointAt(0) ?? 0;
  if (cp === 0x640 || cp === 0x200d) return "C";
  if (/^[\p{Mn}\p{Me}]/u.test(u)) return "T";
  const f = formsOf(cp);
  if (f.length === 0 || (f[2] === 0 && f[3] === 0)) return "N";
  return f[3] !== 0 ? "D" : "R";
}

// The lam-alef ligature for lam followed by alef `cp`: [isolated, final]
// (none for another letter).
/** function lamAlef(cp: Number) => Number[] */
function lamAlef(cp) {
  if (cp === 0x622) return [0xfef5, 0xfef6];
  if (cp === 0x623) return [0xfef7, 0xfef8];
  if (cp === 0x625) return [0xfef9, 0xfefa];
  if (cp === 0x627) return [0xfefb, 0xfefc];
  return [];
}

// The units (logical order) with each Arabic letter in its joined form;
// the units themselves when there is nothing to shape.
/** function shapeUnits(units: String[]) => String[] */
export function shapeUnits(units) {
  if (!units.some((u) => /[ؠ-ۿ]/u.test(u))) return units;
  const jt = units.map(joinOf);
  return units.map((u, i) => {
    const cp = u.codePointAt(0) ?? 0;
    // Lam-alef: the ligature in the lam's cell (with both letters' marks),
    // the alef's cell blank (as the terminal editor draws it).
    if (i > 0 && (units[i - 1].codePointAt(0) ?? 0) === 0x644 && lamAlef(cp).length > 0) return " ";
    if (cp === 0x644 && i + 1 < units.length) {
      const next = units[i + 1].codePointAt(0) ?? 0;
      const lig = lamAlef(next);
      if (lig.length > 0) {
        let p = i - 1;
        while (p >= 0 && jt[p] === "T") p--;
        const joined = p >= 0 && (jt[p] === "D" || jt[p] === "C");
        return String.fromCodePoint(joined ? lig[1] : lig[0]) + u.slice(1) + units[i + 1].slice(String.fromCodePoint(next).length);
      }
    }
    const f = formsOf(cp);
    if (f.length === 0) return u;
    let p = i - 1;
    while (p >= 0 && jt[p] === "T") p--;
    let n = i + 1;
    while (n < jt.length && jt[n] === "T") n++;
    const before = p >= 0 && (jt[p] === "D" || jt[p] === "C");
    const after = jt[i] === "D" && n < jt.length && (jt[n] === "D" || jt[n] === "R" || jt[n] === "C");
    const form = before && after && f[4] !== 0 ? f[4] : before && f[2] !== 0 ? f[2] : !before && after && f[3] !== 0 ? f[3] : f[1];
    return String.fromCodePoint(form) + u.slice(String.fromCodePoint(cp).length);
  });
}
