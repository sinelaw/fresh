/**
 * A formula written as text: what a page, a PDF or the compose view shows
 * of `$…$` or `$$…$$` when no program draws it.
 *
 * `formulaPieces` reads the common part of LaTeX's math — letters, digits,
 * operators, Greek letters and symbols, scripts, fractions, roots, accents,
 * `\text{…}` and the like — into pieces of text, each a variable (set in
 * italic), upright, or raised or lowered as a script. What it doesn't read
 * (an environment, `&`, a command it doesn't know) gives null, and the
 * formula is shown as written. Each place draws the pieces its own way:
 * `formulaHtml` for a page, the typesetter with its own looks, and
 * `formulaUnicode` with Unicode's script characters, for a terminal.
 */

/** A piece of a formula: its text, whether it is a variable (italic),
 * and its script level (1 raised, -1 lowered, 0 on the line). */
export type FormulaPiece = { text: string; italic: boolean; script: number };

/** Greek letters: the lower case is set in italic as a variable is, the
 * capitals upright. */
const GREEK: Record<string, string> = {
  alpha: "α", beta: "β", gamma: "γ", delta: "δ", epsilon: "ϵ", varepsilon: "ε", zeta: "ζ", eta: "η",
  theta: "θ", vartheta: "ϑ", iota: "ι", kappa: "κ", lambda: "λ", mu: "μ", nu: "ν", xi: "ξ", pi: "π",
  varpi: "ϖ", rho: "ρ", varrho: "ϱ", sigma: "σ", varsigma: "ς", tau: "τ", upsilon: "υ", phi: "ϕ",
  varphi: "φ", chi: "χ", psi: "ψ", omega: "ω",
  Gamma: "Γ", Delta: "Δ", Theta: "Θ", Lambda: "Λ", Xi: "Ξ", Pi: "Π", Sigma: "Σ", Upsilon: "Υ",
  Phi: "Φ", Psi: "Ψ", Omega: "Ω",
};

/** Operators and relations, set with a space either side between two
 * operands. */
const BINARY: Record<string, string> = {
  cdot: "·", times: "×", div: "÷", pm: "±", mp: "∓", ast: "∗", star: "⋆", circ: "∘", bullet: "∙",
  cup: "∪", cap: "∩", wedge: "∧", land: "∧", vee: "∨", lor: "∨", oplus: "⊕", otimes: "⊗", setminus: "∖",
  leq: "≤", le: "≤", geq: "≥", ge: "≥", neq: "≠", ne: "≠", approx: "≈", equiv: "≡", sim: "∼",
  simeq: "≃", cong: "≅", propto: "∝", ll: "≪", gg: "≫", in: "∈", notin: "∉", ni: "∋",
  subset: "⊂", subseteq: "⊆", supset: "⊃", supseteq: "⊇", perp: "⊥", parallel: "∥", mid: "∣",
  to: "→", rightarrow: "→", leftarrow: "←", gets: "←", leftrightarrow: "↔", Rightarrow: "⇒",
  implies: "⇒", Leftarrow: "⇐", Leftrightarrow: "⇔", iff: "⇔", mapsto: "↦",
};

/** Symbols set as they are, upright. */
const SYMBOL: Record<string, string> = {
  infty: "∞", partial: "∂", nabla: "∇", forall: "∀", exists: "∃", neg: "¬", lnot: "¬",
  emptyset: "∅", varnothing: "∅", ldots: "…", dots: "…", cdots: "⋯", vdots: "⋮", ddots: "⋱",
  prime: "′", degree: "°", angle: "∠", hbar: "ℏ", ell: "ℓ", Re: "ℜ", Im: "ℑ", aleph: "ℵ",
  sum: "∑", prod: "∏", coprod: "∐", int: "∫", iint: "∬", iiint: "∭", oint: "∮", bigcup: "⋃",
  bigcap: "⋂", surd: "√", top: "⊤", bot: "⊥", triangle: "△", square: "□", checkmark: "✓",
  lbrace: "{", rbrace: "}", langle: "⟨", rangle: "⟩", lfloor: "⌊", rfloor: "⌋", lceil: "⌈",
  rceil: "⌉", vert: "|", Vert: "‖", backslash: "∖", "{": "{", "}": "}", "%": "%", "$": "$",
  "#": "#", "&": "&", _: "_", "|": "‖",
};

/** Functions named in upright letters. */
const FUNCTIONS = new Set([
  "sin", "cos", "tan", "cot", "sec", "csc", "arcsin", "arccos", "arctan", "sinh", "cosh", "tanh",
  "log", "ln", "lg", "exp", "lim", "liminf", "limsup", "max", "min", "sup", "inf", "det", "dim",
  "ker", "deg", "gcd", "arg", "Pr", "hom", "mod",
]);

/** Spaces, as a number of thin spaces. */
const SPACES: Record<string, string> = { ",": "\u2009", ":": "\u2005", ";": "\u2004", " ": " ", quad: "\u2003", qquad: "\u2003\u2003", "!": "" };

/** Accents, as the combining character put after each letter. */
const ACCENTS: Record<string, string> = {
  bar: "\u0304", overline: "\u0305", hat: "\u0302", widehat: "\u0302", tilde: "\u0303", widetilde: "\u0303",
  vec: "\u20D7", dot: "\u0307", ddot: "\u0308", acute: "\u0301", grave: "\u0300", breve: "\u0306", check: "\u030C",
  underline: "\u0332",
};

/** Letters in blackboard bold, for `\mathbb`. */
const DOUBLE_STRUCK: Record<string, string> = { C: "ℂ", H: "ℍ", N: "ℕ", P: "ℙ", Q: "ℚ", R: "ℝ", Z: "ℤ" };

/** Commands that only size or style what follows, read as nothing. */
const IGNORED = new Set([
  "left", "right", "big", "Big", "bigg", "Bigg", "bigl", "bigr", "Bigl", "Bigr", "biggl", "biggr",
  "displaystyle", "textstyle", "scriptstyle", "limits", "nolimits", "middle",
]);

/** Commands whose argument is set upright, as text. */
const UPRIGHT = new Set(["text", "textrm", "mathrm", "operatorname", "mathbf", "textbf", "boldsymbol", "mathsf", "mathtt", "textit", "mathit", "mbox"]);

const OPERATOR_CHARS = "+-=<>";

class Unreadable extends Error {}

/** A formula's pieces, or null when it has something not read here. */
export function formulaPieces(formula: string): FormulaPiece[] | null {
  try {
    const out: FormulaPiece[] = [];
    new Reader(formula).read(out, 0, null);
    return merge(out);
  } catch (e) {
    if (e instanceof Unreadable) return null;
    throw e;
  }
}

/** Pieces side by side with the same look, as one. */
function merge(pieces: FormulaPiece[]): FormulaPiece[] {
  const out: FormulaPiece[] = [];
  for (const p of pieces) {
    if (p.text === "") continue;
    const last = out[out.length - 1];
    if (last && last.italic === p.italic && last.script === p.script) last.text += p.text;
    else out.push({ ...p });
  }
  // No space at either end of a script, nor of the formula.
  for (const p of out) if (p.script !== 0) p.text = p.text.trim();
  if (out.length > 0) {
    out[0].text = out[0].text.trimStart();
    out[out.length - 1].text = out[out.length - 1].text.trimEnd();
  }
  return out.filter((p) => p.text !== "");
}

class Reader {
  private i = 0;
  private readonly s: string;
  constructor(s: string) {
    this.s = s;
  }

  /** Reads into `out` at `level` until `stop` (a closing brace) or the end. */
  read(out: FormulaPiece[], level: number, stop: string | null): void {
    // Whether the last thing read is an operand: an operator after one is
    // binary, spaced; after none (`-x`, `(-1)`) it is a sign.
    let operand = false;
    // A big operator (`\sum`, `\int`) or a fraction was last: the next
    // operand is set a thin space after it (and a big operator's scripts),
    // so `\frac{m}{2} c` doesn't read as m/(2c). Not before what ends an
    // operand (`)`, `,`), nor where a space is already.
    let spaced = false;
    const put = (text: string, italic: boolean, starts = true) => {
      if (spaced && starts && text.trim() !== "") out.push({ text: "\u2009", italic: false, script: level });
      spaced = false;
      out.push({ text, italic, script: level });
    };
    // Spaced on the line, set close in a script, as TeX sets them.
    const binary = (op: string) => {
      spaced = false;
      if (operand && level === 0) put(` ${op} `, false);
      else put(op, false);
      operand = false;
    };
    while (this.i < this.s.length) {
      const c = this.s[this.i];
      if (stop !== null && c === stop) {
        this.i++;
        return;
      }
      if (c === "}" || c === "&") throw new Unreadable();
      if (c === "{") {
        this.i++;
        this.read(out, level, "}");
        operand = true;
      } else if (c === "^" || c === "_") {
        this.i++;
        const wasSpaced: boolean = spaced;
        spaced = false;
        this.atom(out, level + (c === "^" ? 1 : -1));
        spaced = wasSpaced;
        operand = true;
      } else if (c === "\\") {
        const read = this.command(out, level, operand, binary, put);
        spaced = read === "spaced";
        operand = read !== "none";
      } else if (/\s/.test(c)) {
        this.i++;
      } else if (OPERATOR_CHARS.includes(c)) {
        this.i++;
        binary(c === "-" ? "−" : c);
      } else if (c === "," || c === ";") {
        this.i++;
        put(`${c} `, false, false);
        operand = false;
      } else if (c === "'") {
        this.i++;
        put("′", false, false);
      } else if (c === "(" || c === "[") {
        this.i++;
        put(c, false);
        operand = false;
      } else if (/\p{L}/u.test(c)) {
        this.i++;
        put(c, true);
        operand = true;
      } else {
        // A digit, a closing bracket, `|`, `!`: an operand ends there; a
        // slash leaves what follows a sign (`a/-b`).
        this.i++;
        put(c, false, /[\p{N}.]/u.test(c));
        operand = c !== "/";
      }
    }
    if (stop !== null) throw new Unreadable();
  }

  /** One argument: a group in braces, a command, or a character. */
  private atom(out: FormulaPiece[], level: number): void {
    while (/\s/.test(this.s[this.i] ?? "")) this.i++;
    const c = this.s[this.i];
    if (c === undefined) throw new Unreadable();
    if (c === "{") {
      this.i++;
      this.read(out, level, "}");
    } else if (c === "\\") {
      this.command(out, level, false, (op) => out.push({ text: op, italic: false, script: level }));
    } else {
      this.i++;
      out.push({ text: c === "-" ? "−" : c, italic: /\p{L}/u.test(c), script: level });
    }
  }

  /** A group's pieces, read on their own. */
  private group(level: number): FormulaPiece[] {
    const out: FormulaPiece[] = [];
    this.atom(out, level);
    return out;
  }

  /** A group's text as written, for `\text{…}`. */
  private literal(): string {
    while (/\s/.test(this.s[this.i] ?? "")) this.i++;
    if (this.s[this.i] !== "{") throw new Unreadable();
    let depth = 0;
    const from = this.i + 1;
    for (; this.i < this.s.length; this.i++) {
      if (this.s[this.i] === "{") depth++;
      else if (this.s[this.i] === "}" && --depth === 0) return this.s.slice(from, this.i++);
    }
    throw new Unreadable();
  }

  /** A command at `\`: what it gave, an operand, one the next operand is
   * set a thin space after (a big operator, a fraction), or neither (a
   * space, a sign, a function's name). */
  private command(out: FormulaPiece[], level: number, operand: boolean, binary: (op: string) => void,
    put: (text: string, italic: boolean, starts?: boolean) => void = (text, italic) => out.push({ text, italic, script: level }),
  ): "operand" | "spaced" | "none" {
    const was = operand ? "operand" : "none";
    this.i++;
    const m = /^(?:[A-Za-z]+|.)/.exec(this.s.slice(this.i));
    if (!m) throw new Unreadable();
    const name = m[0];
    this.i += name.length;
    if (name in SPACES) {
      put(SPACES[name], false);
      return was;
    }
    if (IGNORED.has(name)) return was;
    if (name in GREEK) {
      put(GREEK[name], name[0] === name[0].toLowerCase());
      return "operand";
    }
    if (name in BINARY) {
      binary(BINARY[name]);
      return "none";
    }
    if (name in SYMBOL) {
      const big = /^(?:sum|prod|coprod|int|iint|iiint|oint|bigcup|bigcap)$/.test(name);
      if (big && operand && level === 0) put("\u2009", false);
      put(SYMBOL[name], false, !/^r(?:angle|brace|floor|ceil)$/.test(name));
      if (big) return "spaced";
      return /^(?:neg|lnot|forall|exists|lbrace|langle|lfloor|lceil)$/.test(name) ? "none" : "operand";
    }
    if (FUNCTIONS.has(name)) {
      if (operand) put(" ", false);
      put(name === "mod" ? " mod " : `${name}\u2009`, false);
      return "none";
    }
    if (UPRIGHT.has(name)) {
      put(this.literal(), false);
      return "operand";
    }
    if (name === "mathbb") {
      const letters = this.literal();
      put([...letters].map((l) => DOUBLE_STRUCK[l] ?? l).join(""), false);
      return "operand";
    }
    if (name in ACCENTS) {
      const accent = ACCENTS[name];
      for (const p of this.group(level)) out.push({ ...p, text: [...p.text].map((ch) => ch + accent).join("") });
      return "operand";
    }
    if (name === "frac" || name === "dfrac" || name === "tfrac") {
      const top = this.group(level);
      const bottom = this.group(level);
      // On one line: a/b, each in brackets when it is more than one thing.
      if (operand) put(" ", false);
      out.push(...bracketed(top, level), { text: "/", italic: false, script: level }, ...bracketed(bottom, level));
      return "spaced";
    }
    if (name === "sqrt") {
      if (this.s[this.i] === "[") {
        const close = this.s.indexOf("]", this.i);
        if (close < 0) throw new Unreadable();
        const index = this.s.slice(this.i + 1, close);
        this.i = close + 1;
        new Reader(index).read(out, level + 1, null);
      }
      put("√", false);
      out.push(...bracketed(this.group(level), level));
      return "operand";
    }
    throw new Unreadable();
  }
}

/** `pieces` in brackets unless they are one letter or number, with or
 * without its scripts (`s_p`, `x^2`). */
function bracketed(pieces: FormulaPiece[], level: number): FormulaPiece[] {
  const base = pieces.filter((p) => p.script === level).map((p) => p.text).join("");
  const scriptsLast = pieces.findIndex((p) => p.script !== level) < 0 ||
    pieces.slice(pieces.findIndex((p) => p.script !== level)).every((p) => p.script !== level);
  const single = scriptsLast && /^(?:\p{L}\p{M}*|[\p{N}.]+|.)$/u.test(base.trim());
  return single ? pieces : [{ text: "(", italic: false, script: level }, ...pieces, { text: ")", italic: false, script: level }];
}

const SUPERSCRIPTS: Record<string, string> = {
  ..."0123456789".split("").reduce((o, d, i) => ({ ...o, [d]: "⁰¹²³⁴⁵⁶⁷⁸⁹"[i] }), {}),
  "+": "⁺", "-": "⁻", "−": "⁻", "=": "⁼", "(": "⁽", ")": "⁾", " ": "",
  a: "ᵃ", b: "ᵇ", c: "ᶜ", d: "ᵈ", e: "ᵉ", f: "ᶠ", g: "ᵍ", h: "ʰ", i: "ⁱ", j: "ʲ", k: "ᵏ",
  l: "ˡ", m: "ᵐ", n: "ⁿ", o: "ᵒ", p: "ᵖ", r: "ʳ", s: "ˢ", t: "ᵗ", u: "ᵘ", v: "ᵛ", w: "ʷ",
  x: "ˣ", y: "ʸ", z: "ᶻ", "′": "′",
};
const SUBSCRIPTS: Record<string, string> = {
  ..."0123456789".split("").reduce((o, d, i) => ({ ...o, [d]: "₀₁₂₃₄₅₆₇₈₉"[i] }), {}),
  "+": "₊", "-": "₋", "−": "₋", "=": "₌", "(": "₍", ")": "₎", " ": "",
  a: "ₐ", e: "ₑ", h: "ₕ", i: "ᵢ", j: "ⱼ", k: "ₖ", l: "ₗ", m: "ₘ", n: "ₙ", o: "ₒ",
  p: "ₚ", r: "ᵣ", s: "ₛ", t: "ₜ", u: "ᵤ", v: "ᵥ", x: "ₓ",
};

/** A formula on one row of a terminal, its scripts in Unicode's script
 * characters: `x^{n+1}` is `xⁿ⁺¹`, `\alpha_i` is `αᵢ`. Null when it isn't
 * read, or a script has a character with no such form (Unicode has no
 * superscript q, and few subscript letters), or a script in a script. */
export function formulaUnicode(formula: string): string | null {
  const pieces = formulaPieces(formula);
  if (pieces === null) return null;
  let out = "";
  for (const p of pieces) {
    if (p.script === 0) {
      out += p.text;
      continue;
    }
    if (Math.abs(p.script) > 1) return null;
    const script = scriptUnicode(p.text, p.script > 0);
    if (script === null) return null;
    out += script;
  }
  return out;
}

/** `text` raised (`up`) or lowered in Unicode's script characters: `-1` is
 * `⁻¹`, `2` is `₂`. Null when a character has no such form. */
export function scriptUnicode(text: string, up: boolean): string | null {
  const map = up ? SUPERSCRIPTS : SUBSCRIPTS;
  let out = "";
  for (const ch of text) {
    const mapped = map[ch];
    if (mapped === undefined) return null;
    out += mapped;
  }
  return out;
}

/** A formula as HTML: its variables in `<i>`, its scripts in `<sup>` and
 * `<sub>`. Null when it isn't read. */
export function formulaHtml(formula: string, escape: (s: string) => string): string | null {
  const pieces = formulaPieces(formula);
  if (pieces === null) return null;
  // A script's pieces in one `<sup>` or `<sub>`.
  let html = "";
  for (let k = 0; k < pieces.length;) {
    const level = pieces[k].script;
    let run = "";
    for (; k < pieces.length && pieces[k].script === level; k++) {
      const t = escape(pieces[k].text);
      run += pieces[k].italic ? `<i>${t}</i>` : t;
    }
    for (let n = 0; n < Math.abs(level); n++) run = level > 0 ? `<sup>${run}</sup>` : `<sub>${run}</sub>`;
    html += run;
  }
  return html;
}
