/**
 * Reading Typst: what its lines are, the headings and numbered things of a
 * whole document, and the definitions a drawing of one block needs from the
 * rest of it.
 *
 * Shared by the compose view (`markdown_compose`) and the contents list
 * (`markdown_toc`). Nothing here talks to the editor, so it is tested on its
 * own (`tests/typst.test.ts`).
 */

import { byteLength } from "./text.ts";

// ---------------------------------------------------------------------------
// Lines
// ---------------------------------------------------------------------------

/** A statement: code from `#` to the end of its line (or its brackets). */
const TYPST_STATEMENT = /^#(?:let|set|show|import|include|if|else|for|while|context|return|break|continue)\b/;

/** A rule across the page: `#line(length: 100%)` on a line of its own. */
export const TYPST_RULE = /^#line\(\s*length\s*:\s*100%\s*\)$/;

/** A line that is one call and nothing after it: `#name(…)`, maybe with
 * content after it (`#rect(…)[…]`, group 2) and a label (`<fig:a>`). */
export const TYPST_CALL_LINE = /^#([A-Za-z_][\w.-]*)\(.*\)(\[.*\])?(?:\s*<[\w.:-]+>)?$/;

/** The end of a call's last line: its `)` or `]`, maybe with a label. */
export const TYPST_CALL_END = /[)\]](?:\s*<[\w.:-]+>)?$/;

/** Calls drawn when they are a line of their own: what makes a picture. */
export const TYPST_DRAWN_CALLS = new Set([
  "table", "figure", "grid", "rect", "square", "circle", "ellipse", "polygon",
  "line", "curve", "path", "box", "block", "stack", "rotate", "scale",
]);

/** Calls never drawn, even over several lines: they lay out the page or
 * refer to the rest of the document, which a picture of one block lacks. */
export const TYPST_UNDRAWN_CALLS = new Set([
  "outline", "bibliography", "pagebreak", "colbreak", "v", "h", "place",
  "metadata", "counter", "state", "footnote", "include", "import", "set",
  "show", "let", "context", "heading", "par", "document", "page",
]);

/** A line of Typst without what can hold a `$` or a comment marker that is
 * neither: raw text, strings, URLs, comments within the line. */
export function typstBareLine(text: string): string {
  return text
    .replace(/`+[^`]*`+/g, "")
    .replace(/"(?:[^"\\\n]|\\.)*"/g, "")
    .replace(/https?:\/\/[^\s()[\]{}"]*/g, "")
    .replace(/\/\*.*?\*\//g, "")
    .replace(/(?<!:)\/\/.*$/, "");
}

/** What of a document's text a program would draw: `"typst"` when a line
 * starts a call that draws (a figure, a table, a shape), `"typst-math"`
 * when one starts a formula of its own. Read line by line, as compose
 * finds such blocks, so what it can't tell from one line (a call over
 * several lines whose name draws nothing) counts as drawn: this says what
 * may be drawn, to tell the user what waits for them. */
export function typstDrawnLanguages(text: string): string[] {
  let figures = false;
  let formulas = false;
  let inRaw = false;
  let inComment = false;
  for (const line of text.split("\n")) {
    const trimmed = line.trim();
    if (/^`{3,}/.test(trimmed)) {
      inRaw = !inRaw;
      continue;
    }
    if (inRaw) continue;
    let commented: boolean;
    [commented, inComment] = typstBlockComment(trimmed, inComment);
    if (commented) continue;
    // A formula on a line of its own, or one that starts a line and goes on
    // past it.
    if (!formulas && (typstDisplayMathLine(trimmed)
      || (/^\$(?:\s|$)/.test(trimmed) && typstMathDelimiters(trimmed) === 1))) formulas = true;
    const call = /^#([A-Za-z_][\w.-]*)\(/.exec(trimmed);
    if (!figures && call && !TYPST_RULE.test(trimmed)) {
      // One line: drawn when its name is; over several: unless it never is.
      figures = TYPST_CALL_LINE.test(trimmed)
        ? TYPST_DRAWN_CALLS.has(call[1])
        : !TYPST_UNDRAWN_CALLS.has(call[1]);
    }
    if (figures && formulas) break;
  }
  return [...(figures ? ["typst"] : []), ...(formulas ? ["typst-math"] : [])];
}

/** Whether a line is inside a `/* … *\/` comment running over several lines
 * (`open`: one is open before it), and whether one is open after it. A
 * line that opens one is inside it from its start only when it starts it. */
export function typstBlockComment(text: string, open: boolean): [boolean, boolean] {
  if (open) return [true, !text.includes("*/")];
  const opens = typstBareLine(text).includes("/*");
  return [opens && text.trimStart().startsWith("/*"), opens];
}

/** The unescaped `$`s of a line outside raw text, strings and comments. */
export function typstMathDelimiters(text: string): number {
  const bare = typstBareLine(text);
  let n = 0;
  for (let i = 0; i < bare.length; i++) {
    if (bare[i] !== "$") continue;
    let k = 0;
    for (let j = i - 1; j >= 0 && bare[j] === "\\"; j--) k++;
    if (k % 2 === 0) n++;
  }
  return n;
}

/** `[indent, markerLen, level]` for a `=` heading. */
export function typstHeading(text: string): [number, number, number] | null {
  const m = /^(\s*)(=+)([ \t]+)(?=\S)/.exec(text);
  if (!m) return null;
  return [m[1].length, m[2].length + m[3].length, m[2].length];
}

/** An image on a line of its own: `#image("path", …)`, `[alt, path]`. */
export function typstImageLine(trimmed: string): [string, string] | null {
  const m = /^#image\(\s*"([^"]+)"(.*)\)$/.exec(trimmed);
  if (!m) return null;
  const alt = /\balt\s*:\s*"([^"]*)"/.exec(m[2]);
  return [alt ? alt[1] : "", m[1]];
}

/** Where a line's hard break starts: a `\` ending it (not itself escaped),
 * with the blanks before it; null when it has none. */
export function typstHardBreak(text: string): number | null {
  const m = /[ \t]*(\\+)$/.exec(text);
  if (!m || m[1].length % 2 === 0) return null;
  return m.index;
}


/** Whether a line of Typst is code, shown as written: a statement, a call
 * alone on its line (unless it is an image or a rule, drawn as such), a
 * comment, or a bracket opening or closing a call's content. */
export function typstCodeLine(trimmed: string): boolean {
  if (TYPST_STATEMENT.test(trimmed) || trimmed.startsWith("//")) return true;
  const call = TYPST_CALL_LINE.exec(trimmed);
  // Content after the call is prose unless the call draws it
  // (`#link(…)[docs]` is a link, `#rect(…)[hi]` a picture).
  if (call && (call[2] === undefined || TYPST_DRAWN_CALLS.has(call[1]))) {
    return typstImageLine(trimmed) === null && !TYPST_RULE.test(trimmed);
  }
  if (/^#[\w.-]+(\(.*\))?\[$/.test(trimmed)) return true;
  return /^[\])}]+$/.test(trimmed);
}

/** Whether a line of Typst is display math alone on it: `$ x $`, with blanks
 * inside both dollars. */
export function typstDisplayMathLine(trimmed: string): boolean {
  // Two dollars: `$ a $ and $ b $` is prose with two formulas in it.
  return (/^\$\s[\s\S]*\s\$$/.test(trimmed) && typstMathDelimiters(trimmed) === 2) || trimmed === "$ $";
}

// ---------------------------------------------------------------------------
// The prelude: a document's definitions
// ---------------------------------------------------------------------------

/** Names a `#set` rule may use after a wildcard import, which could bind any
 * other: Typst's own functions and values that settings are written with. */
const TYPST_SETTING_NAMES = new Set([
  "text", "par", "heading", "list", "enum", "terms", "table", "figure", "math", "equation", "raw",
  "block", "box", "align", "rect", "grid", "stack", "link", "strong", "emph", "underline", "highlight",
  "rgb", "luma", "cmyk", "oklab", "oklch", "color", "stroke", "gradient", "linear", "radial", "conic",
  "none", "auto", "true", "false", "left", "right", "center", "top", "bottom", "horizon", "start", "end",
  "ltr", "rtl", "black", "gray", "silver", "white", "navy", "blue", "aqua", "teal", "eastern", "purple",
  "fuchsia", "maroon", "red", "orange", "yellow", "olive", "green", "lime", "em", "pt", "fr", "mm", "cm",
]);

/** A Typst document's definitions, as a prelude: its top-level `#let`,
 * `#set` and `#show` statements, each with the lines its brackets run on.
 *
 * Imports are left out — fetching a package to draw a preview is not this
 * plugin's to do, and a relative path would not resolve from where the tool
 * runs — and so is every statement that reads a file, and every statement
 * that uses a name one of those binds, and so on. After a wildcard import,
 * which can bind any name, only `#set` rules written with Typst's own names
 * are kept. Also left out: a page's settings (the tool sizes the page to the
 * drawing), a `#show:` rule applied to the whole document (a template, which
 * would put its title page around a formula), statements in raw blocks and
 * comments, and one whose brackets are still open at the next blank line
 * (being typed, or not Typst). A prelude that fails to compile fails every
 * drawing, so whatever is in doubt is left out. */
export function typstPrelude(text: string): string {
  const lines = text.split("\n");
  const live = typstLiveLines(lines);

  type Stmt = { text: string; binds: string[]; keep: boolean };
  const stmts: Stmt[] = [];
  const excluded = new Set<string>();
  let wildcard = false;
  for (let i = 0; i < lines.length; i++) {
    if (!live[i]) continue;
    // An indented definition is inside something (a list item, a block):
    // not the document's, and what uses its name is left out with it.
    if (/^\s+#let\b/.test(lines[i])) for (const n of typstBoundNames(lines[i].trim())) excluded.add(n);
    if (!/^#(let|set|show|import)\b/.test(lines[i])) continue;
    // The statement runs on while a bracket it opened is open, up to a blank
    // line or the next statement: one still open there is dropped. A
    // formula's brackets need not balance.
    let depth = 0;
    let j = i;
    let closed = false;
    for (; j < lines.length; j++) {
      if (j > i && (lines[j].trim() === "" || /^#(let|set|show|import)\b/.test(lines[j]))) break;
      for (const ch of typstBareLine(lines[j]).replace(/\$[^$]*\$/g, "")) {
        if (ch === "(" || ch === "[" || ch === "{") depth++;
        else if (ch === ")" || ch === "]" || ch === "}") depth--;
      }
      if (depth <= 0) { closed = true; break; }
    }
    const stmt = lines.slice(i, Math.min(j, lines.length - 1) + 1).join("\n");
    i = closed ? j : j - 1;
    const binds = typstBoundNames(stmt);
    if (stmt.startsWith("#import")) {
      const items = /^#import\s+(?:"[^"]*"|[\w.-]+)\s*:\s*\(?([\s\S]*?)\)?\s*$/.exec(stmt);
      if (items && items[1].trim().startsWith("*")) wildcard = true;
      else if (items) {
        for (const item of items[1].split(",")) {
          const name = /(?:\bas\s+)?([\w-]+)\s*$/.exec(item.trim());
          if (name) excluded.add(name[1]);
        }
      } else {
        const as = /\sas\s+([\w-]+)\s*$/.exec(stmt);
        const source = /^#import\s+(?:"([^"]*)"|([\w.-]+))/.exec(stmt);
        const base = as?.[1] ?? (source?.[1] ?? source?.[2] ?? "")
          .replace(/^@\w+\//, "").replace(/:.*$/, "").replace(/\.typ$/, "").split("/").pop();
        if (base) excluded.add(base);
      }
      continue;
    }
    const keep = closed
      && !/^#show\s*:/.test(stmt) && !/^#set\s+page\b/.test(stmt)
      && !/\b(read|json|csv|yaml|toml|xml|cbor|image|bibliography|include|plugin)\s*\(/.test(stmt)
      && (!wildcard || (/^#set\b/.test(stmt) && typstNamesIn(stmt).every((n) => TYPST_SETTING_NAMES.has(n))));
    if (!keep) for (const n of binds) excluded.add(n);
    stmts.push({ text: stmt, binds, keep });
  }
  // What uses a left-out name is left out, and so is what uses its names.
  for (let changed = true; changed;) {
    changed = false;
    for (const st of stmts) {
      if (!st.keep || !typstNamesIn(st.text).some((n) => excluded.has(n))) continue;
      st.keep = false;
      changed = true;
      for (const n of st.binds) excluded.add(n);
    }
  }
  return stmts.filter((st) => st.keep).map((st) => st.text).join("\n");
}

/** Which of a Typst document's lines code and markup can start on: not in a
 * raw block or a comment. */
function typstLiveLines(lines: string[]): boolean[] {
  const live: boolean[] = [];
  let inRaw = false;
  let inComment = false;
  for (const line of lines) {
    if (inRaw) {
      live.push(false);
      if ((line.match(/`{3,}/g) ?? []).length % 2 === 1) inRaw = false;
      continue;
    }
    let commented: boolean;
    [commented, inComment] = typstBlockComment(line, inComment);
    live.push(!commented);
    if (!commented && (line.replace(/"(?:[^"\\\n]|\\.)*"/g, "").match(/`{3,}/g) ?? []).length % 2 === 1) inRaw = true;
  }
  return live;
}

function typstBoundNames(stmt: string): string[] {
  const m = /^#let\s+(?:([A-Za-z_][\w-]*)|\(([^)]*)\))/.exec(stmt);
  if (!m) return [];
  if (m[1] !== undefined) return [m[1]];
  return m[2].split(",").map((n) => n.replace(/^\.\./, "").trim()).filter((n) => /^[A-Za-z_][\w-]*$/.test(n));
}

/** The names a statement mentions in its code (not in strings or comments),
 * a field after a `.` and an argument's name before a `:` aside. */
function typstNamesIn(stmt: string): string[] {
  const code = stmt.split("\n").map(typstBareLine).join("\n").replace(/^#(let|set|show)\b/, "");
  const out: string[] = [];
  for (const m of code.matchAll(/(?<![\w.-])([A-Za-z_][\w-]*)(?![\w-])(?!\s*:(?!:))/g)) {
    // A number's unit (`2pt`) is not a name.
    if (m.index !== undefined && m.index > 0 && /\d/.test(code[m.index - 1])) continue;
    out.push(m[1]);
  }
  return out;
}


// ---------------------------------------------------------------------------
// The document: its headings and what it numbers
// ---------------------------------------------------------------------------

/** A heading: at the byte its `=`s start, on its line (from 0), its level,
 * its title, and whether the document numbers it there. */
export interface TypstHeading {
  at: number;
  line: number;
  level: number;
  title: string;
  numbered: boolean;
}

/** What a Typst document numbers, each at the byte it starts at: a figure
 * (its kind, as a counter can be told it: `image`, `table`, `raw` or a
 * string), a display equation, a heading (its level). Only what Typst steps
 * a counter for: a figure not made unnumbered, and an equation or a heading
 * once a `#set` numbers them. */
export type TypstNumbered =
  | { at: number; figure: string }
  | { at: number; equation: true }
  | { at: number; heading: number };

/** A Typst document's headings, and what it numbers, in its order. */
export interface TypstDocument {
  headings: TypstHeading[];
  numbered: TypstNumbered[];
}

/** How deep brackets nest before a document is not read at all. */
const TYPST_NESTING_LIMIT = 200;

/** The kinds of figure a counter update can name without a definition of
 * the document's own (which the prelude may leave out). */
const TYPST_FIGURE_KINDS = new Set(["image", "table", "raw"]);

/** Keywords whose statement defines what is drawn elsewhere. */
const TYPST_DEFINING = new Set(["let", "set", "show", "import", "include"]);

/** Keywords whose statement is drawn where it stands. */
const TYPST_FLOW = new Set(["if", "else", "for", "while", "context", "return"]);

/** Where a string, raw text or comment that starts at `j` ends (after it),
 * or -1 when none starts there. Comments nest, as Typst's do. */
export function typstLiteralEnd(text: string, j: number): number {
  const c = text[j];
  if (c === '"') {
    for (j++; j < text.length && text[j] !== '"'; j++) if (text[j] === "\\") j++;
    return Math.min(j + 1, text.length);
  }
  if (c === "`") {
    let k = j;
    while (text[k] === "`") k++;
    const ticks = k - j;
    if (ticks === 2) return k; // `` is empty raw text
    const end = text.indexOf("`".repeat(ticks), k);
    return end < 0 ? text.length : end + ticks;
  }
  if (text.startsWith("//", j)) {
    const end = text.indexOf("\n", j);
    return end < 0 ? text.length : end;
  }
  if (text.startsWith("/*", j)) {
    let depth = 0;
    while (j < text.length) {
      if (text.startsWith("/*", j)) {
        depth++;
        j += 2;
      } else if (text.startsWith("*/", j)) {
        j += 2;
        if (--depth === 0) return j;
      } else j++;
    }
    return text.length;
  }
  return -1;
}

/** An argument of a call: its name (`kind` of `kind: …`), or null for one
 * given by position, and its text. */
export interface TypstArgument {
  name: string | null;
  text: string;
}

/** The arguments of the call whose `(` is at `open`, split at their own
 * commas, and where the call ends (after its `)`). */
export function typstArguments(text: string, open: number): { args: TypstArgument[]; end: number } {
  const args: TypstArgument[] = [];
  const add = (from: number, to: number) => {
    const arg = text.slice(from, to);
    if (arg.trim() === "") return;
    const named = /^\s*([A-Za-z_][\w-]*)\s*:(?!:)/.exec(arg);
    args.push(named ? { name: named[1], text: arg.slice(named[0].length) } : { name: null, text: arg });
  };
  let depth = 0;
  let from = open + 1;
  for (let j = open; j < text.length;) {
    const literal = typstLiteralEnd(text, j);
    if (literal >= 0) {
      j = literal;
      continue;
    }
    const c = text[j];
    if ("([{".includes(c)) depth++;
    else if (")]}".includes(c) && --depth === 0) {
      add(from, j);
      return { args, end: j + 1 };
    } else if (c === "," && depth === 1) {
      add(from, j);
      from = j + 1;
    }
    j++;
  }
  add(from, text.length);
  return { args, end: text.length };
}

/** The kind of the figure given `text[start, end)` — its arguments in
 * parentheses and the content after them — as Typst decides it: the `kind:`
 * it names, else what its body holds first of an image, a table and raw
 * text, else an image. Null for one that is not counted (`numbering:
 * none`), or whose kind is a name a counter could not be told without the
 * document's own definitions. */
function typstFigureKind(text: string, start: number, end: number): string | null {
  let body = "";
  let kind: string | undefined;
  let j = start;
  if (text[j] === "(") {
    const call = typstArguments(text, j);
    for (const arg of call.args) {
      if (arg.name === null) body += `${arg.text},`;
      else if (arg.name === "kind") kind = arg.text.trim();
      else if (arg.name === "numbering" && arg.text.trim() === "none") return null;
    }
    j = call.end;
  }
  body += text.slice(j, end);
  if (kind !== undefined) return kind.startsWith('"') || TYPST_FIGURE_KINDS.has(kind) ? kind : null;
  const first = /(?<![\w.-])(image|table|raw)\(|`/.exec(body.replace(/"(?:[^"\\\n]|\\.)*"/g, '""'));
  return first === null ? "image" : first[1] ?? "raw";
}

/** Read a Typst document's headings and what it numbers. Each block is
 * drawn on its own, so a figure would always be Figure 1 and an equation
 * (1); its drawing is told how many of each came before it instead
 * (`typstCountersBefore`).
 *
 * Read as Typst reads it: markup, the code a `#` starts, the content
 * blocks and math in either, and what holds none of them (strings, raw
 * text, comments). A figure is a `figure` call, an equation a `$ … $` with
 * space inside both ends, a heading `=`s and a space where a line starts
 * (after a list marker, too) or a content block does. What a `let`, `set`
 * or `show` holds is a definition, drawn where it is used and neither a
 * heading nor counted where it stands. A `set` turns a numbering on or off
 * from where it stands to the end of its block. What this cannot see — a
 * figure made by a function of the document's own or in a loop, a
 * numbering set by a template — is not counted.
 *
 * A call, formula or content block still open at the end of the document
 * (being typed) is read from the line after its start as markup again, so
 * the headings below it are not lost while it is written. */
export function readTypstDocument(text: string): TypstDocument {
  const n = text.length;
  type Found = {
    at: number;
    item: { figure: string } | { equation: true } | { heading: number; title: string; numbered: boolean };
  };
  const found: Found[] = [];
  let figuresNumbered = true;
  let equationsNumbered = false;
  let headingsNumbered = false;
  // A `set` holds to the end of the block it is in.
  const numbering = () => [figuresNumbered, equationsNumbered, headingsNumbered];
  const restore = (flags: boolean[]) => {
    [figuresNumbered, equationsNumbered, headingsNumbered] = flags;
  };
  let depth = 0;
  const tooDeep = new Error("nested too deep");
  // Whether the last scan ran off the end of the text, its bracket open.
  let unclosed = false;
  const toEnd = () => {
    unclosed = true;
    return n;
  };
  const idStart = (c: string | undefined) => c !== undefined && /[A-Za-z_]/.test(c);
  const idAt = (j: number) => /^[A-Za-z_][\w-]*/.exec(text.slice(j, j + 64))?.[0] ?? "";
  // An identifier, not the end of a longer word, a field or a number's unit.
  const nameStarts = (j: number) => idStart(text[j]) && (j === 0 || !/[\w.\-]/.test(text[j - 1]));
  const literal = (j: number) => typstLiteralEnd(text, j);
  const lineEnd = (j: number) => {
    const nl = text.indexOf("\n", j);
    return nl < 0 ? n : nl;
  };

  /** Scan from markup with `scan`; one left open at the end is read again,
   * from the line after `j`, as markup. */
  function recovering(j: number, scan: () => number): number {
    const mark = found.length;
    const flags = numbering();
    unclosed = false;
    const end = scan();
    if (!unclosed) return end;
    unclosed = false;
    found.length = mark;
    restore(flags);
    return lineEnd(j);
  }

  /** Math from its `$` at `j`; after its closing `$`. */
  function math(j: number, def: boolean): number {
    const start = j++;
    const spacedOpen = j < n && /\s/.test(text[j]);
    while (j < n) {
      const c = text[j];
      if (c === "\\") j += 2;
      else if (c === '"' || text.startsWith("//", j) || text.startsWith("/*", j)) j = literal(j);
      else if (c === "#") j = embedded(j, def);
      else if (c === "$") {
        if (!def && equationsNumbered && spacedOpen && j - 1 > start && /\s/.test(text[j - 1])) {
          found.push({ at: start, item: { equation: true } });
        }
        return j + 1;
      } else j++;
    }
    return toEnd();
  }

  /** Markup from `j`: the document (`top`), or a content block, to its `]`
   * (then after it). */
  function markup(j: number, def: boolean, top: boolean): number {
    const outer = numbering();
    if (++depth > TYPST_NESTING_LIMIT) throw tooDeep;
    try {
      return markupIn(j, def, top);
    } finally {
      depth--;
      if (!top) restore(outer);
    }
  }

  function markupIn(j: number, def: boolean, top: boolean): number {
    let lineStart = true;
    while (j < n) {
      const c = text[j];
      if (c === "\n") {
        lineStart = true;
        j++;
        continue;
      }
      if (lineStart) {
        if (c === " " || c === "\t") {
          j++;
          continue;
        }
        const marker = /^(?:[-+]|\d+\.)[ \t]+/.exec(text.slice(j, j + 16));
        if (marker) {
          j += marker[0].length;
          continue;
        }
        lineStart = false;
        const heading = /^(=+)(?=\s|$)/.exec(text.slice(j, j + 16));
        if (heading) {
          if (!def) {
            const title = typstHeadingTitle(text.slice(j, lineEnd(j)), !top);
            found.push({ at: j, item: { heading: heading[1].length, title, numbered: headingsNumbered } });
          }
          j += heading[1].length;
          continue;
        }
      }
      if (c === "\\") j += 2;
      // `//` after a `:` is a URL's.
      else if (text.startsWith("//", j) && text[j - 1] === ":") j += 2;
      else if (c === "`" || text.startsWith("//", j) || text.startsWith("/*", j)) j = literal(j);
      else if (c === "$") j = top ? recovering(j, () => math(j, def)) : math(j, def);
      else if (c === "#") j = top ? recovering(j, () => embedded(j, def)) : embedded(j, def);
      else if (c === "[") j = top ? recovering(j, () => markup(j + 1, def, false)) : markup(j + 1, def, false);
      else if (c === "]" && !top) return j + 1;
      else j++;
    }
    return top ? n : toEnd();
  }

  /** Code from `j` to `close` (then after it), or to a bracket that closes
   * what holds it (then at it). */
  function code(j: number, close: string, def: boolean): number {
    const outer = numbering();
    if (++depth > TYPST_NESTING_LIMIT) throw tooDeep;
    try {
      return codeIn(j, close, def);
    } finally {
      depth--;
      if (close === "}") restore(outer);
    }
  }

  function codeIn(j: number, close: string, def: boolean): number {
    while (j < n) {
      const c = text[j];
      if (c === close) return j + 1;
      if (c === ")" || c === "]" || c === "}") return j;
      if (c === '"' || c === "`" || text.startsWith("//", j) || text.startsWith("/*", j)) j = literal(j);
      else if (c === "$") j = math(j, def);
      else if (c === "[") j = markup(j + 1, def, false);
      else if (c === "(") j = code(j + 1, ")", def);
      else if (c === "{") j = code(j + 1, "}", def);
      else if (nameStarts(j)) j = word(j, j, def);
      else j++;
    }
    return toEnd();
  }

  /** What a `#` at `j` starts, embedded in markup or math; where they go on. */
  function embedded(j: number, def: boolean): number {
    const c = text[j + 1];
    if (c === "{") return code(j + 2, "}", def);
    if (c === "(") return code(j + 2, ")", def);
    if (c === "[") return markup(j + 2, def, false);
    if (!idStart(c)) return j + 1;
    return word(j + 1, j, def);
  }

  /** A name at `j` in code (`from`: where its expression starts, its `#`
   * if it has one): the statement a keyword starts, or a call chain —
   * `a.b(…)[…]` — and what its arguments hold. */
  function word(j: number, from: number, def: boolean): number {
    const name = idAt(j);
    if (TYPST_DEFINING.has(name)) return statement(j + name.length, true, name === "set" ? j : -1);
    if (TYPST_FLOW.has(name)) return statement(j + name.length, def, -1);
    let k = j + name.length;
    let chained = false;
    while (text[k] === "." && idStart(text[k + 1])) {
      k += 1 + idAt(k + 1).length;
      chained = true;
    }
    const args = k;
    const counted = !def && figuresNumbered;
    // What it is given, counted in its turn (a figure in a figure is one too).
    while (text[k] === "(" || text[k] === "[") {
      k = text[k] === "(" ? code(k + 1, ")", def) : markup(k + 1, def, false);
    }
    if (name === "figure" && !chained && k > args && counted) {
      const kind = typstFigureKind(text, args, k);
      if (kind !== null) found.push({ at: from, item: { figure: kind } });
    }
    return k;
  }

  /** A statement from after its keyword at `j` to the end of its line (or a
   * `;`), outside the brackets it opens. In a definition (`def`) nothing is
   * counted where it stands. A `set` (starting at `set`) of a numbering
   * turns it on or off, to the end of its block. */
  function statement(j: number, def: boolean, set: number): number {
    while (j < n) {
      const c = text[j];
      if (c === "\n" || c === ";" || c === ")" || c === "]" || c === "}") break;
      if (c === '"' || c === "`" || text.startsWith("//", j) || text.startsWith("/*", j)) j = literal(j);
      else if (c === "$") j = math(j, def);
      else if (c === "[") j = markup(j + 1, def, false);
      else if (c === "(") j = code(j + 1, ")", def);
      else if (c === "{") j = code(j + 1, "}", def);
      else if (nameStarts(j)) j = word(j, j, def);
      else j++;
    }
    const target = set < 0 ? null : /^set\s+(heading|math\.equation|figure)\s*\(/.exec(text.slice(set, j));
    if (target) {
      const given = typstArguments(text, set + target[0].length - 1).args.find((a) => a.name === "numbering");
      if (given) {
        const on = given.text.trim() !== "none";
        if (target[1] === "heading") headingsNumbered = on;
        else if (target[1] === "figure") figuresNumbered = on;
        else equationsNumbered = on;
      }
    }
    return j;
  }

  try {
    markup(0, false, true);
  } catch (e) {
    if (e === tooDeep) return { headings: [], numbered: [] };
    throw e;
  }
  found.sort((a, b) => a.at - b.at);
  // Character positions to bytes and lines, in one pass.
  const doc: TypstDocument = { headings: [], numbered: [] };
  let char = 0;
  let byte = 0;
  let line = 0;
  for (const { at, item } of found) {
    const between = text.slice(char, at);
    byte += byteLength(between);
    for (let k = between.indexOf("\n"); k >= 0; k = between.indexOf("\n", k + 1)) line++;
    char = at;
    if ("heading" in item) {
      doc.headings.push({ at: byte, line, level: item.heading, title: item.title, numbered: item.numbered });
      if (!item.numbered) continue;
      doc.numbered.push({ at: byte, heading: item.heading });
    } else doc.numbered.push({ at: byte, ...item } as TypstNumbered);
  }
  return doc;
}

/** A heading's title, from the text its `=`s start: without them and a
 * closing label, and, in a content block (`inBlock`), without the `]`s
 * that close it on the line. */
function typstHeadingTitle(from: string, inBlock: boolean): string {
  let title = from.replace(/^=+\s*/, "").replace(/\s*<[\w\-:.]+>\s*$/, "").trim();
  if (inBlock) {
    let open = 0;
    for (const c of title) open += c === "[" ? 1 : c === "]" ? -1 : 0;
    while (open < 0 && title.endsWith("]")) {
      title = title.slice(0, -1).trimEnd();
      open++;
    }
  }
  return title;
}

/** Typst lines that set the counters a drawing of the block at byte `at`
 * numbers with to what the document has before it: its figures of each
 * kind, its equations and its headings. Empty for a block with nothing
 * numbered before it. */
export function typstCountersBefore(numbered: TypstNumbered[], at: number): string {
  const figures = new Map<string, number>();
  let equations = 0;
  const headings: number[] = [];
  for (const item of numbered) {
    if (item.at >= at) break;
    if ("figure" in item) figures.set(item.figure, (figures.get(item.figure) ?? 0) + 1);
    else if ("equation" in item) equations++;
    else {
      while (headings.length < item.heading) headings.push(0);
      headings.length = item.heading;
      headings[item.heading - 1]++;
    }
  }
  const out = [...figures].map(([kind, count]) => `#counter(figure.where(kind: ${kind})).update(${count})`);
  if (equations > 0) out.push(`#counter(math.equation).update(${equations})`);
  if (headings.length > 0) out.push(`#counter(heading).update((${headings.join(", ")},))`);
  return out.join("\n");
}

/** `numbered` after an edit: `removed` bytes at `start` taken out (what was
 * there gone, what came after moved back), or `inserted` put in (what is at
 * or after it moved on). */
export function shiftTypstNumbered(
  numbered: TypstNumbered[],
  start: number,
  removed: number,
  inserted: number,
): TypstNumbered[] {
  const end = start + removed;
  const out: TypstNumbered[] = [];
  for (const item of numbered) {
    if (item.at < start) out.push(item);
    else if (item.at >= end) out.push({ ...item, at: item.at + inserted - removed });
  }
  return out;
}

/** What `numbered` numbers, apart from where: two readings with the same
 * shape number every block alike. */
export function typstNumberingShape(numbered: TypstNumbered[]): string {
  return numbered.map((item) => ("figure" in item ? `f${item.figure}` : "equation" in item ? "e" : `h${item.heading}`)).join(" ");
}
