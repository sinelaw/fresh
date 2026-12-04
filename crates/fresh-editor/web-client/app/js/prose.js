// Markdown prose, parsed and drawn by the page: a plugin's read-only
// `text` widget with `markdown: true` (code-tour's step), and a language
// server's hover, are drawn from these blocks and runs, as real elements,
// where the editor renders them with its own markdown engine into cells.
// Blocks: headings, paragraphs, list items (with their depth, number and
// check box), quotes, fenced code, rules and tables; runs: bold, italic,
// struck, code and links, and hard breaks.

// A stretch of text and how it is set.
/** type MdRun = {
 *   text: String,
 *   bold: Boolean,
 *   italic: Boolean,
 *   strike: Boolean,
 *   code: Boolean,
 *   href: String,
 *   br: Boolean,
 * } */
/** type MdStyle = {bold: Boolean, italic: Boolean, strike: Boolean, code: Boolean, href: String} */
// A block: `kind` is "heading" (`level` 1–6), "para", "quote", "item"
// (`depth` from 0, `ordered` with its `number`, `check` "", "open" or
// "done"), "code" (its `code`, in language `lang`), "rule" or "table"
// (`rows` of cells of runs, the first its head).
/** type MdBlock = {
 *   kind: String,
 *   level: Number,
 *   runs: MdRun[],
 *   depth: Number,
 *   ordered: Boolean,
 *   number: Number,
 *   check: String,
 *   code: String,
 *   lang: String,
 *   rows: MdRun[][][],
 * } */
// An inline rule: its pattern, the text it sets (from the match), and how.
/** type MdRule = {
 *   re: RegExp,
 *   inner: (String[]) => String,
 *   apply: (MdStyle, String[]) => MdStyle,
 *   code: Boolean,
 * } */

/** const PLAIN: MdStyle */
const PLAIN = { bold: false, italic: false, strike: false, code: false, href: "" };

// A backslash-escaped punctuation character is set aside (as a private-use
// character) while the inline rules look, so it never opens or closes one.
const hide = (s) => s.replace(/\\([!-/:-@[-`{-~])/g, (m) => String.fromCharCode(0xe000 + m.charCodeAt(1)));
const shown = (s) => s.replace(/[\ue000-\ue07f]/g, (c) => String.fromCharCode(c.charCodeAt(0) - 0xe000));
// In code an escape is not one: the backslash stays.
const shownInCode = (s) => s.replace(/[\ue000-\ue07f]/g, (c) => `\\${String.fromCharCode(c.charCodeAt(0) - 0xe000)}`);

/** const RULES: MdRule[] */
const RULES = [
  { re: /(`+)([^`]|[^`][\s\S]*?[^`])\1(?!`)/, inner: (m) => m[2].replace(/^ ([\s\S]*) $/, "$1"), apply: (s, _m) => ({ ...s, code: true }), code: true },
  { re: /\[([^\]]*)\]\(\s*<?([^)\s>]*)>?(?:\s+"[^"]*")?\s*\)/, inner: (m) => m[1], apply: (s, m) => ({ ...s, href: shown(m[2]) }), code: false },
  { re: /\*\*(?=\S)([\s\S]*?\S)\*\*|(?<![A-Za-z0-9])__(?=\S)([\s\S]*?\S)__(?![A-Za-z0-9])/, inner: (m) => m[1] || m[2], apply: (s, _m) => ({ ...s, bold: true }), code: false },
  { re: /~~(?=\S)([\s\S]*?\S)~~/, inner: (m) => m[1], apply: (s, _m) => ({ ...s, strike: true }), code: false },
  { re: /\*(?=[^\s*])([\s\S]*?[^\s*])\*|(?<![A-Za-z0-9_])_(?=\S)([\s\S]*?\S)_(?![A-Za-z0-9_])/, inner: (m) => m[1] || m[2], apply: (s, _m) => ({ ...s, italic: true }), code: false },
];

/** function run(text: String, s: MdStyle) => MdRun */
function run(text, s) {
  return { text, bold: s.bold, italic: s.italic, strike: s.strike, code: s.code, href: s.href, br: false };
}

// Text with no rule left in it: its hard breaks (a line ending in a
// backslash or two spaces) are breaks, its other line ends spaces.
/** function plain(src: String, s: MdStyle) => MdRun[] */
function plain(src, s) {
  /** const out: MdRun[] */
  const out = [];
  src.split("\n").forEach((line, i, all) => {
    const last = i === all.length - 1;
    const hard = !last && /(?: {2,}|\\)$/.test(line);
    const text = shown(last ? line : hard ? line.replace(/(?: {2,}|\\)$/, "") : `${line} `);
    if (text !== "") out.push(run(text, s));
    if (hard) out.push({ ...run("", s), br: true });
  });
  return out;
}

// The runs of inline text `src` (escapes hidden) set as `s`: the first
// rule found (the earliest; at one place, the first listed) sets its text,
// and the text after it is read the same way.
/** function inline(src: String, s: MdStyle) => MdRun[] */
function inline(src, s) {
  /** let best: {at: Number, m: String[], rule: MdRule}[] */
  let best = [];
  for (const rule of RULES) {
    const at = src.search(rule.re);
    const m = rule.re.exec(src);
    if (at < 0 || m === null) continue;
    if (best.every((b) => at < b.at)) best = [{ at, m: [...m].map((x) => x ?? ""), rule }];
  }
  for (const { at, m, rule } of best) {
    const inner = rule.inner(m);
    const set = rule.apply(s, m);
    const middle = rule.code ? [run(shownInCode(inner), set)] : inline(inner, set);
    return [...plain(src.slice(0, at), s), ...middle, ...inline(src.slice(at + m[0].length), s)];
  }
  return plain(src, s);
}

// The runs of a block's inline text.
/** function runsOf(text: String) => MdRun[] */
function runsOf(text) {
  return inline(hide(text), PLAIN);
}

/** function block(kind: String) => MdBlock */
function block(kind) {
  return { kind, level: 0, runs: [], depth: 0, ordered: false, number: 0, check: "", code: "", lang: "", rows: [] };
}

const FENCE = /^ {0,3}(`{3,}|~{3,})\s*([^`\s]*)/;
const HEADING = /^ {0,3}(#{1,6})(?:\s+(.*?))?(?:\s+#+)?\s*$/;
const RULE = /^ {0,3}([-*_])(?:\s*\1){2,}\s*$/;
const QUOTE = /^ {0,3}>\s?(.*)$/;
const ITEM = /^(\s*)([-*+]|\d{1,9}[.)])\s+(.*)$/;
const TABLE_SEP = /^\s*\|?\s*:?-+:?\s*(\|\s*:?-+:?\s*)*\|?\s*$/;

// A table row's cells.
/** function cellsOf(line: String) => String[] */
function cellsOf(line) {
  const t = line.trim().replace(/^\|/, "").replace(/(?<!\\)\|$/, "");
  return t.split(/(?<!\\)\|/).map((c) => c.trim().replace(/\\\|/g, "|"));
}

// Whether line `line` starts a block of its own (ending a paragraph).
/** function starts(line: String) => Boolean */
function starts(line) {
  return FENCE.test(line) || HEADING.test(line) || RULE.test(line) || QUOTE.test(line) || ITEM.test(line);
}

// The blocks of markdown text `src`.
/** function parseProse(src: String) => MdBlock[] */
export function parseProse(src) {
  const lines = src.replace(/\r\n?/g, "\n").replace(/\t/g, "    ").split("\n");
  /** const out: MdBlock[] */
  const out = [];
  let i = 0;
  while (i < lines.length) {
    const line = lines[i];
    if (line.trim() === "") { i++; continue; }
    const fence = FENCE.exec(line);
    if (fence !== null) {
      const close = new RegExp(`^ {0,3}${fence[1][0]}{${fence[1].length},}\\s*$`, "");
      /** const code: String[] */
      const code = [];
      i++;
      while (i < lines.length && !close.test(lines[i])) { code.push(lines[i]); i++; }
      i++;
      out.push({ ...block("code"), code: code.join("\n"), lang: fence[2] });
      continue;
    }
    const heading = HEADING.exec(line);
    if (heading !== null) {
      out.push({ ...block("heading"), level: heading[1].length, runs: runsOf(heading[2] ?? "") });
      i++;
      continue;
    }
    if (RULE.test(line)) { out.push(block("rule")); i++; continue; }
    if (QUOTE.test(line)) {
      /** const quoted: String[] */
      const quoted = [];
      for (let q = QUOTE.exec(lines[i]); i < lines.length && q !== null; q = i < lines.length ? QUOTE.exec(lines[i]) : null) { quoted.push(q[1]); i++; }
      out.push({ ...block("quote"), runs: runsOf(quoted.join("\n")) });
      continue;
    }
    const item = ITEM.exec(line);
    if (item !== null) {
      // Its text goes on over the lines after it, up to a blank line or
      // the next block.
      const body = [item[3]];
      i++;
      while (i < lines.length && lines[i].trim() !== "" && !starts(lines[i])) { body.push(lines[i].trim()); i++; }
      const check = /^\[([ xX])\]\s+/.exec(body[0]);
      if (check !== null) body[0] = body[0].slice(check[0].length);
      const ordered = /\d/.test(item[2]);
      out.push({
        ...block("item"),
        depth: Math.floor(item[1].length / 2),
        ordered,
        number: ordered ? parseInt(item[2], 10) : 0,
        check: check === null ? "" : check[1] === " " ? "open" : "done",
        runs: runsOf(body.join("\n")),
      });
      continue;
    }
    if (line.includes("|") && i + 1 < lines.length && TABLE_SEP.test(lines[i + 1])) {
      const rows = [cellsOf(line)];
      i += 2;
      while (i < lines.length && lines[i].trim() !== "" && lines[i].includes("|")) { rows.push(cellsOf(lines[i])); i++; }
      out.push({ ...block("table"), rows: rows.map((r) => r.map((c) => runsOf(c))) });
      continue;
    }
    const para = [line.replace(/^\s+/, "")];
    i++;
    while (i < lines.length && lines[i].trim() !== "" && !starts(lines[i])) { para.push(lines[i].replace(/^\s+/, "")); i++; }
    out.push({ ...block("para"), runs: runsOf(para.join("\n")) });
  }
  return out;
}

// Markdown `src` drawn as the page's elements: its blocks in order.
/** function proseView(b: Builder, src: String) => Undefined */
export function proseView(b, src) {
  parseProse(src).forEach((blk, i) => { proseBlock(b, blk, `b${i}`); });
}

// `text` as markdown that reads as the text itself: its markdown
// characters escaped.
/** function proseEscaped(text: String) => String */
export function proseEscaped(text) { return text.replace(/[!-/:-@[-`{-~]/g, (c) => `\\${c}`); }

// A block of markdown prose, as the page's element (key `key`).
/** function proseBlock(b: Builder, blk: MdBlock, key: String) => Undefined */
function proseBlock(b, blk, key) {
  if (blk.kind === "rule") { b.leaf("hr", key, "", ""); return; }
  if (blk.kind === "code") {
    b.open("pre", key, "md-code");
    b.leaf("code", "c", "", blk.code);
    b.close();
    return;
  }
  if (blk.kind === "table") {
    b.open("table", key, "md-table");
    blk.rows.forEach((row, r) => {
      b.open("tr", `r${r}`, "");
      row.forEach((cell, k) => {
        b.open(r === 0 ? "th" : "td", `c${k}`, "");
        proseRuns(b, cell);
        b.close();
      });
      b.close();
    });
    b.close();
    return;
  }
  if (blk.kind === "item") {
    b.open("div", key, "md-item");
    b.style("padding-left", `${blk.depth * 2 + 2}ch`);
    const mark = blk.check === "open" ? "\u2610" : blk.check === "done" ? "\u2611" : blk.ordered ? `${blk.number}.` : "\u2022";
    b.leaf("span", "mark", "md-mark", mark);
  } else b.open(blk.kind === "heading" ? `h${blk.level}` : blk.kind === "quote" ? "blockquote" : "p", key, "");
  proseRuns(b, blk.runs);
  b.close();
}

// Runs of markdown prose: a link opens in a tab of its own when it is a
// web or mail address, and is only shown as one otherwise.
/** function proseRuns(b: Builder, runs: MdRun[]) => Undefined */
function proseRuns(b, runs) {
  runs.forEach((r, i) => {
    const key = `t${i}`;
    if (r.br) { b.leaf("br", key, "", ""); return; }
    const cls = [r.bold ? "md-b" : "", r.italic ? "md-i" : "", r.strike ? "md-s" : "", r.code ? "md-c" : ""].filter((x) => x !== "").join(" ");
    if (r.href === "") { b.leaf(r.code ? "code" : "span", key, cls, r.text); return; }
    b.leaf("a", key, cls, r.text);
    if (/^(https?:|mailto:)/i.test(r.href)) {
      b.attr("href", r.href);
      b.attr("target", "_blank");
      b.attr("rel", "noopener");
    }
  });
}
