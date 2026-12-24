/**
 * A Markdown document as a page of HTML, for "Export…".
 *
 * The document is read in two passes, as CommonMark reads it: its blocks
 * (headings, paragraphs, lists, block quotes, fenced code, tables, display
 * math), then the inline markup of each (emphasis, code, links, images,
 * inline math). What a program draws — a fenced block in a language that has
 * renderer tools (LaTeX, TikZ, Typst, LilyPond, ABC, Mermaid, …), display
 * and inline math — is asked for by `drawRequests`, drawn by the plugin with
 * the same tools the compose view uses, and given back to `renderHtml`,
 * which puts each drawing in its block's place: a picture as an `<img>`, a
 * text drawing as preformatted text. A block nothing drew stays code.
 *
 * Nothing here runs a program or reads a file: the module is the document's
 * reading and the page's writing, and is tested on its own.
 */

import { formulaHtml, formulaPieces, formulaUnicode } from "./math_text.ts";
import { BASE_CSS, designFor } from "./page_designs.ts";
import { readableMarkdown, WORD } from "../lib/prose.ts";
import { type HtmlLength, htmlImageSources, rawHtmlEnd, withImageUrls } from "./html_image.ts";

/** What a program drew of a block: a picture (`src` a `data:` URL, its size
 * in CSS pixels), or text (a diagram drawn in characters). */
export type Drawing =
  | { kind: "picture"; src: string; width: number; height: number }
  | { kind: "text"; text: string; title?: string };

/** A drawing the page needs: a fenced block's text in its language, or a
 * formula (`lang` "math"), shown in a line of text (`inline`) or on its own. */
export type DrawRequest = { key: string; lang: string; source: string; inline: boolean };

export type Inline =
  | { t: "text"; v: string }
  | { t: "code"; v: string }
  | { t: "html"; v: string }
  | { t: "br" }
  | { t: "soft" }
  | { t: "em" | "strong" | "del"; c: Inline[] }
  /** `<sup>`…`</sup>`, `<sub>`…`</sub>`: text raised or lowered. */
  | { t: "sup" | "sub"; c: Inline[] }
  /** A footnote's mark (`[^label]`): `n` is its number, by the order the
   * text cites the notes in. */
  | { t: "note"; n: number }
  | { t: "link"; href: string; title: string; c: Inline[] }
  /** An image; one of raw HTML may ask for its size. */
  | { t: "img"; src: string; alt: string; title: string; width?: HtmlLength; height?: HtmlLength }
  | { t: "math"; v: string; display: boolean };

export type ListItem = { task: boolean | null; c: Block[] };
export type Align = "" | "left" | "center" | "right";

export type Block =
  | { t: "heading"; level: number; c: Inline[] }
  | { t: "para"; c: Inline[] }
  | { t: "code"; lang: string; source: string }
  | { t: "math"; source: string }
  | { t: "hr" }
  | { t: "quote"; c: Block[] }
  | { t: "list"; ordered: boolean; start: number; tight: boolean; items: ListItem[] }
  | { t: "table"; align: Align[]; head: Inline[][]; rows: Inline[][][] }
  | { t: "html"; v: string }
  /** The footnotes, numbered as cited, after the text. */
  | { t: "notes"; items: Note[] }
  | Listing;

/** A footnote: its number and what it says. */
export type Note = { n: number; c: Block[] };

/** A file that isn't Markdown, its text as written: a program's source in
 * its syntax's colors under line numbers, or plain text, or a terminal's
 * lines. */
export type Listing = { t: "listing"; source: string; spans: ListingSpan[]; numbered: boolean };

/** A run of a listing's text (from `start` to `end`, as string indices) in
 * a color, as six hex digits. */
export type ListingSpan = { start: number; end: number; color: string; bold?: boolean; italic?: boolean };

type LinkRef = { href: string; title: string };

// =============================================================================
// Blocks
// =============================================================================

/** Raw blocks: the inline text of paragraphs, headings and cells kept as
 * written until every link reference definition is known. */
type RawBlock =
  | { t: "heading"; level: number; raw: string }
  | { t: "para"; raw: string }
  | { t: "code"; lang: string; source: string }
  | { t: "math"; source: string }
  | { t: "hr" }
  | { t: "quote"; c: RawBlock[] }
  | { t: "list"; ordered: boolean; start: number; tight: boolean; items: { task: boolean | null; c: RawBlock[] }[] }
  | { t: "table"; align: Align[]; head: string[]; rows: string[][] }
  | { t: "html"; v: string };

const isBlank = (line: string) => /^[ \t]*$/.test(line);

/** Leading tabs as spaces, to the next multiple of four, as Markdown counts
 * indentation. */
function expandTabs(line: string): string {
  if (!line.includes("\t")) return line;
  let out = "";
  let i = 0;
  for (; i < line.length && (line[i] === " " || line[i] === "\t"); i++) {
    out += line[i] === "\t" ? " ".repeat(4 - (out.length % 4)) : " ";
  }
  return out + line.slice(i);
}

function indentOf(line: string): number {
  return line.length - line.trimStart().length;
}

/** `line` with up to `n` columns of its indentation taken off. */
function dedent(line: string, n: number): string {
  let i = 0;
  while (i < n && line[i] === " ") i++;
  return line.slice(i);
}

const FENCE = /^(`{3,}|~{3,})(.*)$/;
const ATX = /^(#{1,6})(?:[ \t]+(.*?))?(?:[ \t]+#+)?[ \t]*$/;
const HR = /^([-*_])(?:[ \t]*\1){2,}[ \t]*$/;
const LIST = /^( {0,3})([-*+]|(\d{1,9})([.)]))(?:([ \t]+)(.*)|$)/;
const NOTE_DEF = /^ {0,3}\[\^([^\]\s]+)\]:[ \t]*(.*)$/;
const LINK_DEF = /^ {0,3}\[([^\]]+)\]:[ \t]*<?([^\s>]*)>?(?:[ \t]+(?:"([^"]*)"|'([^']*)'|\(([^)]*)\)))?[ \t]*$/;
const TABLE_DELIM = /^[ \t]*\|?[ \t]*:?-+:?[ \t]*(?:\|[ \t]*:?-+:?[ \t]*)*\|?[ \t]*$/;
const HTML_BLOCK_TAGS = new Set([
  "address", "article", "aside", "blockquote", "body", "center", "details", "dialog", "dd", "div", "dl", "dt",
  "fieldset", "figcaption", "figure", "footer", "form", "h1", "h2", "h3", "h4", "h5", "h6", "head", "header",
  "hr", "html", "iframe", "legend", "li", "main", "nav", "ol", "p", "pre", "section", "summary", "table",
  "tbody", "td", "tfoot", "th", "thead", "tr", "ul", "video", "audio", "picture", "source", "style", "script",
  "img", "br", "svg", "math", "canvas",
]);

type Marker = { ordered: boolean; delim: string; start: number; width: number; content: string };

/** A list item's marker on `line`, its content and where that starts. */
function listMarker(line: string): Marker | null {
  const m = LIST.exec(line);
  if (!m) return null;
  const indent = m[1].length;
  const marker = m[2];
  const spaces = m[5] ?? "";
  const rest = m[6] ?? "";
  // A marker with only blanks after it, or more than four: the content
  // starts a column past it (the rest is indented code in the item).
  const gap = spaces.length === 0 || rest === "" ? 1 : spaces.length > 4 ? 1 : spaces.length;
  const content = spaces.length > 4 && rest !== "" ? " ".repeat(spaces.length - 1) + rest : rest;
  return {
    ordered: m[3] !== undefined,
    delim: m[4] ?? marker,
    start: m[3] !== undefined ? Number(m[3]) : 1,
    width: indent + marker.length + gap,
    content,
  };
}

function htmlBlockStart(s: string): boolean {
  if (s.startsWith("<!--")) return true;
  const m = /^<\/?([A-Za-z][A-Za-z0-9-]*)(?:[\s/>]|$)/.exec(s);
  return m !== null && HTML_BLOCK_TAGS.has(m[1].toLowerCase());
}

/** Whether the line is one whole tag, which opens an HTML block where a
 * paragraph would start (an `<a …>` around an image on the next line). */
function tagAlone(s: string): boolean {
  return HTML_TAG.exec(s)?.[0] === s.trimEnd();
}

function displayMathOpener(s: string): "$$" | "\\]" | null {
  if (s.startsWith("$$")) return "$$";
  if (s.startsWith("\\[")) return "\\]";
  return null;
}

/** The closer of the display math the line at `k` opens: `$$` or `\[` at
 * its start, closed at the end of that line or of one after it before a
 * blank line. Null for an opener never closed, which is text (`\[TODO\]
 * write it`, `$$100 a month`): taking it for math would make the rest of
 * the document one formula. */
function displayMathAt(lines: string[], k: number): "$$" | "\\]" | null {
  const t = lines[k].trim();
  const closer = displayMathOpener(t);
  if (closer === null) return null;
  const rest = t.slice(2);
  if (rest.includes(closer)) return rest.endsWith(closer) && !rest.slice(0, -closer.length).includes(closer) ? closer : null;
  for (let j = k + 1; j < lines.length && !isBlank(lines[j]); j++) {
    if (lines[j].trimEnd().endsWith(closer)) return closer;
  }
  return null;
}

/** Whether the line at `k` starts a block that ends a paragraph above it. */
function interrupts(lines: string[], k: number): boolean {
  const line = lines[k];
  if (isBlank(line) || indentOf(line) >= 4) return false;
  const s = line.trimStart();
  if (FENCE.test(s) || ATX.test(s) || HR.test(s) || s.startsWith(">")) return true;
  if (displayMathAt(lines, k) !== null || htmlBlockStart(s)) return true;
  const mk = listMarker(line);
  // An empty item, or a numbered one not starting at 1, can't interrupt one.
  return mk !== null && mk.content.trim() !== "" && (!mk.ordered || mk.start === 1);
}

function splitCells(row: string): string[] {
  let s = row.trim();
  if (s.startsWith("|")) s = s.slice(1);
  if (s.endsWith("|") && !s.endsWith("\\|")) s = s.slice(0, -1);
  const cells: string[] = [];
  let cell = "";
  let code = 0;
  for (let i = 0; i < s.length; i++) {
    const ch = s[i];
    if (ch === "\\" && s[i + 1] === "|") {
      cell += "|";
      i++;
    } else if (ch === "`") {
      let n = 0;
      while (s[i + n] === "`") n++;
      code = code === 0 ? n : code === n ? 0 : code;
      cell += "`".repeat(n);
      i += n - 1;
    } else if (ch === "|" && code === 0) {
      cells.push(cell.trim());
      cell = "";
    } else {
      cell += ch;
    }
  }
  cells.push(cell.trim());
  return cells;
}

/** The footnotes a document defines, by label; what each says kept as
 * written until every link reference definition is known. */
type NoteDefs = Map<string, RawBlock[]>;

function parseRawBlocks(input: string[], refs: Map<string, LinkRef>, notes: NoteDefs): RawBlock[] {
  const lines = input.map(expandTabs);
  const out: RawBlock[] = [];
  let i = 0;
  const n = lines.length;
  while (i < n) {
    const line = lines[i];
    if (isBlank(line)) {
      i++;
      continue;
    }
    const ind = indentOf(line);
    // Indented code.
    if (ind >= 4) {
      const body: string[] = [];
      while (i < n && (isBlank(lines[i]) || indentOf(lines[i]) >= 4)) body.push(dedent(lines[i++], 4));
      while (body.length > 0 && isBlank(body[body.length - 1])) body.pop();
      out.push({ t: "code", lang: "", source: body.join("\n") });
      continue;
    }
    const s = line.slice(ind);

    // Fenced code.
    const fence = FENCE.exec(s);
    if (fence && !(fence[1][0] === "`" && fence[2].includes("`"))) {
      const mark = fence[1];
      const lang = (/^[ \t]*\{?\.?([A-Za-z0-9_+#.-]+)/.exec(fence[2])?.[1] ?? "").toLowerCase();
      const body: string[] = [];
      i++;
      while (i < n) {
        const l = lines[i];
        const c = l.trim();
        if (indentOf(l) < 4 && c.length >= mark.length && c === mark[0].repeat(c.length)) {
          i++;
          break;
        }
        body.push(dedent(l, ind));
        i++;
      }
      out.push({ t: "code", lang, source: body.join("\n") });
      continue;
    }

    // Display math: `$$ … $$` or `\[ … \]`, on one line or several.
    const opener = displayMathAt(lines, i);
    if (opener !== null) {
      const closer = opener;
      const t = s.trimEnd();
      if (t.length > 2 + closer.length - 1 && t.endsWith(closer) && t.length >= 4 && t.slice(2).includes(closer)) {
        const inner = t.slice(2, t.length - closer.length);
        if (!inner.includes(closer)) {
          out.push({ t: "math", source: inner.trim() });
          i++;
          continue;
        }
      }
      const body: string[] = [];
      const first = t.slice(2).trim();
      if (first !== "") body.push(first);
      i++;
      let closed = false;
      while (i < n) {
        const l = lines[i++].trimEnd();
        if (l.trimStart().endsWith(closer)) {
          const before = l.slice(0, l.length - closer.length).trim();
          if (before !== "") body.push(before);
          closed = true;
          break;
        }
        body.push(l);
      }
      if (closed || body.length > 0) {
        out.push({ t: "math", source: body.join("\n").trim() });
        continue;
      }
    }

    // ATX heading.
    const atx = ATX.exec(s);
    if (atx) {
      out.push({ t: "heading", level: atx[1].length, raw: (atx[2] ?? "").trim() });
      i++;
      continue;
    }

    // Thematic break (before lists: `* * *` is a rule).
    if (HR.test(s)) {
      out.push({ t: "hr" });
      i++;
      continue;
    }

    // Block quote: its lines with their markers taken off, and the
    // paragraph lines that carry on lazily under them.
    if (s.startsWith(">")) {
      const inner: string[] = [];
      while (i < n) {
        const l = lines[i];
        const ls = l.trimStart();
        if (indentOf(l) < 4 && ls.startsWith(">")) {
          inner.push(ls.slice(1).startsWith(" ") ? ls.slice(2) : ls.slice(1));
          i++;
        } else if (!isBlank(l) && inner.length > 0 && !isBlank(inner[inner.length - 1]) && !interrupts(lines, i)) {
          inner.push(l);
          i++;
        } else {
          break;
        }
      }
      out.push({ t: "quote", c: parseRawBlocks(inner, refs, notes) });
      continue;
    }

    // A list: its items, each the lines indented under its marker.
    const first = listMarker(line);
    if (first) {
      const items: { task: boolean | null; c: RawBlock[] }[] = [];
      let tight = true;
      while (i < n) {
        const mk = listMarker(lines[i]);
        if (!mk || mk.ordered !== first.ordered || mk.delim !== first.delim || HR.test(lines[i].trimStart())) break;
        const body = [mk.content];
        i++;
        while (i < n) {
          const l = lines[i];
          if (isBlank(l)) {
            body.push("");
            i++;
          } else if (indentOf(l) >= mk.width) {
            body.push(dedent(l, mk.width));
            i++;
          } else if (!isBlank(body[body.length - 1]) && !interrupts(lines, i) && !listMarker(l)) {
            body.push(l.trimStart());
            i++;
          } else {
            break;
          }
        }
        let trailing = 0;
        while (body.length > 1 && isBlank(body[body.length - 1])) {
          body.pop();
          trailing++;
        }
        // A blank line between items, or between two blocks of one, makes
        // the list loose: its items' paragraphs are paragraphs.
        if (trailing > 0 && i < n && listMarker(lines[i])?.ordered === first.ordered) tight = false;
        let task: boolean | null = null;
        const box = /^\[([ xX])\](?:[ \t]+|$)/.exec(body[0]);
        if (box) {
          task = box[1] !== " ";
          body[0] = body[0].slice(box[0].length);
        }
        const c = parseRawBlocks(body, refs, notes);
        if (c.length > 1 && body.some((l, k) => k > 0 && isBlank(l) && !insideFence(body, k))) tight = false;
        items.push({ task, c });
      }
      out.push({ t: "list", ordered: first.ordered, start: first.start, tight, items });
      continue;
    }

    // A table: a header row, its delimiter row, then rows up to a blank line.
    if (s.includes("|") && i + 1 < n && TABLE_DELIM.test(lines[i + 1]) && lines[i + 1].includes("-")) {
      const head = splitCells(s);
      const delims = splitCells(lines[i + 1]);
      if (delims.length === head.length || lines[i + 1].includes("|")) {
        const align: Align[] = delims.map((d) => {
          const l = d.startsWith(":");
          const r = d.endsWith(":");
          return l && r ? "center" : r ? "right" : l ? "left" : "";
        });
        const rows: string[][] = [];
        i += 2;
        while (i < n && !isBlank(lines[i]) && lines[i].includes("|") && !interrupts(lines, i)) {
          rows.push(splitCells(lines[i++]));
        }
        out.push({ t: "table", align: head.map((_, k) => align[k] ?? ""), head, rows });
        continue;
      }
    }

    // HTML, as written, up to a blank line, or to a comment's or `<pre>`'s end.
    if (htmlBlockStart(s) || tagAlone(s)) {
      const body: string[] = [];
      const end = rawHtmlEnd(s);
      while (i < n && (end !== null || !isBlank(lines[i]))) {
        body.push(lines[i++]);
        if (end?.test(body[body.length - 1])) break;
      }
      out.push({ t: "html", v: body.join("\n") });
      continue;
    }

    // A footnote (`[^label]: …`): its paragraph, and what is indented under
    // it, kept for where the text cites it.
    const note = NOTE_DEF.exec(line);
    if (note) {
      const body = [note[2]];
      i++;
      while (i < n && !isBlank(lines[i]) && indentOf(lines[i]) < 4 && !interrupts(lines, i) && !NOTE_DEF.test(lines[i])) {
        body.push(lines[i++].trimStart());
      }
      while (i < n) {
        if (!isBlank(lines[i]) && indentOf(lines[i]) >= 4) {
          body.push(dedent(lines[i++], 4));
          continue;
        }
        let j = i;
        while (j < n && isBlank(lines[j])) j++;
        if (j === i || j >= n || indentOf(lines[j]) < 4) break;
        for (; i < j; i++) body.push("");
      }
      const label = normalizeLabel(note[1]);
      if (!notes.has(label)) notes.set(label, parseRawBlocks(body, refs, notes));
      continue;
    }

    // A link reference definition: kept for the links, not shown.
    const def = LINK_DEF.exec(line);
    if (def) {
      const label = normalizeLabel(def[1]);
      if (!refs.has(label)) refs.set(label, { href: def[2], title: def[3] ?? def[4] ?? def[5] ?? "" });
      i++;
      continue;
    }

    // A paragraph, up to a blank line or a block that ends it; underlined
    // (`===`, `---`), a heading.
    // Blanks at a line's end are kept: two make a hard break.
    const para: string[] = [line.trimStart()];
    i++;
    let heading = 0;
    while (i < n) {
      const l = lines[i];
      if (isBlank(l)) break;
      if (indentOf(l) < 4 && /^=+[ \t]*$/.test(l.trim())) {
        heading = 1;
        i++;
        break;
      }
      if (indentOf(l) < 4 && /^-+[ \t]*$/.test(l.trim())) {
        heading = 2;
        i++;
        break;
      }
      if (interrupts(lines, i)) break;
      // A table under a line of text starts there, not in the paragraph.
      if (l.includes("|") && i + 1 < n && TABLE_DELIM.test(lines[i + 1]) && lines[i + 1].includes("-")) break;
      para.push(l.trimStart());
      i++;
    }
    const raw = para.join("\n").trimEnd();
    out.push(heading > 0 ? { t: "heading", level: heading, raw: raw.trim() } : { t: "para", raw });
  }
  return out;
}

/** Whether line `k` of `lines` is inside a fenced block. */
function insideFence(lines: string[], k: number): boolean {
  let open: string | null = null;
  for (let j = 0; j < k; j++) {
    const s = lines[j].trim();
    const f = FENCE.exec(s);
    if (!f) continue;
    if (open === null) open = f[1][0];
    else if (s[0] === open && f[2].trim() === "") open = null;
  }
  return open !== null;
}

function normalizeLabel(label: string): string {
  return label.trim().replace(/\s+/g, " ").toLowerCase();
}

/** A document's footnotes, for its text to cite: the labels it defines
 * and the order they are cited in, a note's number its place there. */
export type NoteCites = { defined: ReadonlySet<string>; cited: string[] };

/** The document's blocks, front matter (`---` … `---` at the top) left
 * out; its footnotes, those the text cites, last, as a `notes` block.
 * With `quotes`, a language (`en`, `de-AT`; `""` for none in particular),
 * the text's straight quotes become that language's quotation marks
 * ([`curlQuotes`]). */
export function parseMarkdown(text: string, quotes?: string): Block[] {
  let lines = text.replace(/\r\n?/g, "\n").split("\n");
  if (lines[0] === "---") {
    const end = lines.findIndex((l, k) => k > 0 && (l === "---" || l === "..."));
    if (end > 0) lines = lines.slice(end + 1);
  }
  const refs = new Map<string, LinkRef>();
  const defs: NoteDefs = new Map();
  const raw = parseRawBlocks(lines, refs, defs);
  const notes: NoteCites = { defined: new Set(defs.keys()), cited: [] };
  const marks = quotes === undefined ? null : quoteMarks(quotes);
  const inline = (src: string) => {
    const items = parseInline(src, refs, notes);
    return marks ? curlQuotes(items, marks) : items;
  };
  const cook = (b: RawBlock): Block => {
    switch (b.t) {
      case "heading": return { t: "heading", level: b.level, c: inline(b.raw) };
      case "para": return { t: "para", c: inline(b.raw) };
      case "quote": return { t: "quote", c: b.c.map(cook) };
      case "list": return { ...b, items: b.items.map((it) => ({ task: it.task, c: it.c.map(cook) })) };
      case "table": return {
        t: "table", align: b.align,
        head: b.head.map(inline),
        rows: b.rows.map((r) => b.head.map((_, k) => inline(r[k] ?? ""))),
      };
      default: return b;
    }
  };
  const blocks = raw.map(cook);
  // A note can cite another, which then comes after it.
  const items: Note[] = [];
  for (let k = 0; k < notes.cited.length; k++) items.push({ n: k + 1, c: defs.get(notes.cited[k])!.map(cook) });
  if (items.length > 0) blocks.push({ t: "notes", items });
  return blocks;
}

// =============================================================================
// Inline markup
// =============================================================================

type Delim = { d: true; char: string; count: number; orig: number; canOpen: boolean; canClose: boolean };
type Item = Inline | Delim;

const isDelim = (x: Item): x is Delim => (x as Delim).d === true;
const isWhite = (ch: string) => /\s/.test(ch);
const isPunct = (ch: string) => /[!-/:-@[-`{-~\p{P}\p{S}]/u.test(ch);
const ENTITY = /^&(?:#\d{1,7}|#[xX][0-9a-fA-F]{1,6}|[A-Za-z][A-Za-z0-9]{1,31});/;
const AUTOLINK = /^<([A-Za-z][A-Za-z0-9+.-]{1,31}:[^\s<>]*)>/;
const EMAIL = /^<([A-Za-z0-9.!#$%&'*+/=?^_`{|}~-]+@[A-Za-z0-9](?:[A-Za-z0-9-]{0,61}[A-Za-z0-9])?(?:\.[A-Za-z0-9](?:[A-Za-z0-9-]{0,61}[A-Za-z0-9])?)*)>/;
const HTML_TAG =
  /^(?:<\/?[A-Za-z][A-Za-z0-9-]*(?:\s+[A-Za-z_:][\w.:-]*(?:\s*=\s*(?:"[^"]*"|'[^']*'|[^\s"'=<>`]+))?)*\s*\/?>|<!--[\s\S]*?-->)/;
const BARE_URL = /^https?:\/\/[^\s<]+/;

/** Where the `]` closing the bracket at `open` is, or -1. */
function closingBracket(s: string, open: number): number {
  let depth = 0;
  for (let i = open; i < s.length; i++) {
    const ch = s[i];
    if (ch === "\\") {
      i++;
    } else if (ch === "`") {
      let n = 0;
      while (s[i + n] === "`") n++;
      const close = s.indexOf("`".repeat(n), i + n);
      if (close > 0) i = close + n - 1;
      else i += n - 1;
    } else if (ch === "[") {
      depth++;
    } else if (ch === "]") {
      depth--;
      if (depth === 0) return i;
    }
  }
  return -1;
}

/** A link's `(destination "title")` at `at`: its parts and where it ends. */
function linkTail(s: string, at: number): { href: string; title: string; end: number } | null {
  if (s[at] !== "(") return null;
  let i = at + 1;
  while (i < s.length && isWhite(s[i])) i++;
  let href = "";
  if (s[i] === "<") {
    const close = s.indexOf(">", i);
    if (close < 0) return null;
    href = s.slice(i + 1, close);
    i = close + 1;
  } else {
    let depth = 0;
    while (i < s.length && !isWhite(s[i])) {
      if (s[i] === "\\" && i + 1 < s.length) {
        href += s[i + 1];
        i += 2;
        continue;
      }
      if (s[i] === "(") depth++;
      if (s[i] === ")") {
        if (depth === 0) break;
        depth--;
      }
      href += s[i++];
    }
  }
  while (i < s.length && isWhite(s[i])) i++;
  let title = "";
  const q = s[i];
  if (q === '"' || q === "'" || q === "(") {
    const end = q === "(" ? ")" : q;
    const close = s.indexOf(end, i + 1);
    if (close < 0) return null;
    title = s.slice(i + 1, close);
    i = close + 1;
    while (i < s.length && isWhite(s[i])) i++;
  }
  if (s[i] !== ")") return null;
  return { href, title, end: i + 1 };
}

/** A language's quotation marks: the outer pair, the inner pair, and its
 * apostrophe. */
export type QuoteMarks = { open: string; close: string; open2: string; close2: string; apostrophe: string };

/** The marks a language quotes with; `null` where a straight mark is more
 * than a quote. Hebrew writes `"` and `'` inside words as gershayim and
 * geresh (צה"ל), and in right-to-left text a curly mark's look depends on
 * the font's mirroring: Hebrew and Arabic keep what was typed. */
export function quoteMarks(lang: string): QuoteMarks | null {
  const l = lang.toLowerCase().split(/[-_]/)[0];
  const marks = (open: string, close: string, open2: string, close2: string): QuoteMarks =>
    ({ open, close, open2, close2, apostrophe: "\u2019" });
  switch (l) {
    case "he": case "yi": case "ar": case "fa": case "ur": return null;
    case "de": case "cs": case "sk": case "bg": case "lt": case "is": return marks("\u201E", "\u201C", "\u201A", "\u2018");
    case "ru": case "uk": case "be": return marks("\u00AB", "\u00BB", "\u201E", "\u201C");
    // French sets its guillemets off with a narrow no-break space.
    case "fr": return marks("\u00AB\u202F", "\u202F\u00BB", "\u201C", "\u201D");
    case "es": case "it": case "ca": case "el": return marks("\u00AB", "\u00BB", "\u201C", "\u201D");
    case "ja": return marks("\u300C", "\u300D", "\u300E", "\u300F");
    case "pl": case "hu": case "ro": case "nl": return marks("\u201E", "\u201D", "\u201A", "\u2019");
    default: return marks("\u201C", "\u201D", "\u2018", "\u2019");
  }
}

/** `items` with straight quotes curled, as a typesetter would: a `"` or
 * `'` opens after a space, an opening bracket or dash, or at the start,
 * and closes elsewhere; a `'` between letters, or before a digit at a
 * word's start ('90s), is an apostrophe. The marks are read across the
 * inline's parts, so `"*word*"` is quoted, and code, math, raw HTML and
 * pictures are left as written. */
export function curlQuotes(items: Inline[], m: QuoteMarks): Inline[] {
  // The text as one string, each part not to change one letter-like
  // stand-in, so a mark sees what is next to it.
  const texts: { node: { v: string }; at: number }[] = [];
  let flat = "";
  const copy = (xs: Inline[]): Inline[] => xs.map((x): Inline => {
    switch (x.t) {
      case "text": {
        const node = { ...x };
        texts.push({ node, at: flat.length });
        flat += x.v;
        return node;
      }
      case "em": case "strong": case "del": case "sup": case "sub": case "link":
        return { ...x, c: copy(x.c) };
      case "br": case "soft":
        flat += " ";
        return x;
      default:
        flat += "x";
        return x;
    }
  });
  const out = copy(items);
  const letter = (c: string) => /[\p{L}\p{N}]/u.test(c);
  const opens = (c: string) => c === "" || /[\s([{\u2014\u2013\u201C\u2018«-]/u.test(c);
  const chars = [...flat];
  const at: number[] = [];
  for (let k = 0, u = 0; k < chars.length; u += chars[k].length, k++) at.push(u);
  const put = new Map<number, string>();
  // Single quotes open: a `'` after a word closes one only if one is open
  // (else it is an apostrophe: "the writers' room").
  let single = 0;
  for (let k = 0; k < chars.length; k++) {
    const c = chars[k];
    if (c !== '"' && c !== "'") continue;
    const prev = chars[k - 1] ?? "";
    const next = chars[k + 1] ?? "";
    if (c === "'" && ((letter(prev) && letter(next)) || (opens(prev) && /\p{N}/u.test(next)))) {
      put.set(at[k], m.apostrophe);
    } else if (opens(prev) && next !== "" && !/\s/u.test(next)) {
      put.set(at[k], c === '"' ? m.open : m.open2);
      if (c === "'") single++;
    } else if (c === '"') {
      put.set(at[k], m.close);
    } else if (single > 0) {
      put.set(at[k], m.close2);
      single--;
    } else {
      put.set(at[k], m.apostrophe);
    }
  }
  if (put.size === 0) return items;
  for (const { node, at: start } of texts) {
    let v = "";
    for (let u = 0; u < node.v.length; u++) v += put.get(start + u) ?? node.v[u];
    node.v = v;
  }
  return out;
}

/** The inline markup of `src`; `notes`, the document's footnotes, for
 * the marks that cite them (a `[^label]` of no note is text). */
export function parseInline(src: string, refs: Map<string, LinkRef> = new Map(), notes: NoteCites | null = null): Inline[] {
  const items: Item[] = [];
  let text = "";
  const flush = () => {
    if (text !== "") items.push({ t: "text", v: text });
    text = "";
  };
  const push = (node: Inline | Delim) => {
    flush();
    items.push(node);
  };
  let i = 0;
  while (i < src.length) {
    const ch = src[i];
    const rest = src.slice(i);
    if (ch === "\\") {
      const next = src[i + 1];
      if (next === "\n") {
        push({ t: "br" });
        i += 2;
      } else if (next === "(") {
        const close = src.indexOf("\\)", i + 2);
        if (close > 0) {
          push({ t: "math", v: src.slice(i + 2, close).trim(), display: false });
          i = close + 2;
        } else {
          text += "(";
          i += 2;
        }
      } else if (next !== undefined && isPunct(next) && next.charCodeAt(0) < 128) {
        text += next;
        i += 2;
      } else {
        text += "\\";
        i++;
      }
      continue;
    }
    if (ch === "`") {
      let n = 0;
      while (src[i + n] === "`") n++;
      let close = src.indexOf("`".repeat(n), i + n);
      while (close >= 0 && (src[close + n] === "`" || src[close - 1] === "`")) {
        let k = close;
        while (src[k] === "`") k++;
        close = src.indexOf("`".repeat(n), k);
      }
      if (close >= 0) {
        let code = src.slice(i + n, close).replace(/\n/g, " ");
        if (code.length > 2 && code.startsWith(" ") && code.endsWith(" ") && code.trim() !== "") code = code.slice(1, -1);
        push({ t: "code", v: code });
        i = close + n;
      } else {
        text += "`".repeat(n);
        i += n;
      }
      continue;
    }
    if (ch === "$") {
      const display = src[i + 1] === "$";
      const mark = display ? "$$" : "$";
      const from = i + mark.length;
      let close = -1;
      if (display) {
        close = src.indexOf("$$", from);
      } else if (src[from] !== undefined && !isWhite(src[from]) && src[from] !== "$") {
        for (let k = from; k < src.length; k++) {
          if (src[k] === "\\") {
            k++;
            continue;
          }
          if (src[k] === "$" && !isWhite(src[k - 1]) && !/[0-9]/.test(src[k + 1] ?? "")) {
            close = k;
            break;
          }
        }
      }
      if (close > from) {
        push({ t: "math", v: src.slice(from, close).trim(), display });
        i = close + mark.length;
      } else {
        text += mark;
        i += mark.length;
      }
      continue;
    }
    if (ch === "!" && src[i + 1] === "[") {
      const close = closingBracket(src, i + 1);
      const link = close > 0 ? resolveLink(src, close, src.slice(i + 2, close), refs) : null;
      if (link) {
        push({ t: "img", src: link.href, alt: plainText(parseInline(src.slice(i + 2, close), refs)), title: link.title });
        i = link.end;
      } else {
        text += "!";
        i++;
      }
      continue;
    }
    if (ch === "[" && src[i + 1] === "^" && notes) {
      const close = src.indexOf("]", i + 2);
      const label = close > i + 2 ? normalizeLabel(src.slice(i + 2, close)) : "";
      if (label !== "" && !/\s/.test(label) && notes.defined.has(label)) {
        if (!notes.cited.includes(label)) notes.cited.push(label);
        push({ t: "note", n: notes.cited.indexOf(label) + 1 });
        i = close + 1;
        continue;
      }
    }
    if (ch === "[") {
      const close = closingBracket(src, i);
      const link = close > 0 ? resolveLink(src, close, src.slice(i + 1, close), refs) : null;
      if (link) {
        push({ t: "link", href: link.href, title: link.title, c: parseInline(src.slice(i + 1, close), refs, notes) });
        i = link.end;
      } else {
        text += "[";
        i++;
      }
      continue;
    }
    if (ch === "<") {
      const auto = AUTOLINK.exec(rest);
      const email = auto ? null : EMAIL.exec(rest);
      const tag = auto || email ? null : HTML_TAG.exec(rest);
      if (auto) {
        push({ t: "link", href: auto[1], title: "", c: [{ t: "text", v: auto[1] }] });
        i += auto[0].length;
      } else if (email) {
        push({ t: "link", href: `mailto:${email[1]}`, title: "", c: [{ t: "text", v: email[1] }] });
        i += email[0].length;
      } else if (tag) {
        push({ t: "html", v: tag[0] });
        i += tag[0].length;
      } else {
        text += "<";
        i++;
      }
      continue;
    }
    if (ch === "&") {
      const ent = ENTITY.exec(rest);
      if (ent) {
        push({ t: "html", v: ent[0] });
        i += ent[0].length;
      } else {
        text += "&";
        i++;
      }
      continue;
    }
    if (ch === "h" && (i === 0 || /[\s(]/.test(src[i - 1]))) {
      const url = BARE_URL.exec(rest);
      if (url) {
        const href = url[0].replace(/[.,:;!?'")\]]+$/, "");
        push({ t: "link", href, title: "", c: [{ t: "text", v: href }] });
        i += href.length;
        continue;
      }
    }
    if (ch === "*" || ch === "_" || ch === "~") {
      let n = 0;
      while (src[i + n] === ch) n++;
      const before = i === 0 ? " " : src[i - 1];
      const after = src[i + n] ?? " ";
      const left = !isWhite(after) && (!isPunct(after) || isWhite(before) || isPunct(before));
      const right = !isWhite(before) && (!isPunct(before) || isWhite(after) || isPunct(after));
      if (ch === "~" && n !== 2) {
        text += ch.repeat(n);
      } else {
        const canOpen = ch === "_" ? left && (!right || isPunct(before)) : left;
        const canClose = ch === "_" ? right && (!left || isPunct(after)) : right;
        push({ d: true, char: ch, count: n, orig: n, canOpen, canClose });
      }
      i += n;
      continue;
    }
    if (ch === "\n") {
      // Two blanks at a line's end: a hard break.
      if (/ {2,}$/.test(text)) {
        text = text.replace(/ +$/, "");
        push({ t: "br" });
      } else {
        text = text.replace(/ +$/, "");
        push({ t: "soft" });
      }
      i++;
      while (src[i] === " ") i++;
      continue;
    }
    text += ch;
    i++;
  }
  flush();
  return scripts(emphasis(items));
}

/** `<sup>`…`</sup>` and `<sub>`…`</sub>`, a pair of tags at one level of
 * the markup, as the text they raise or lower; a tag without its pair
 * stays HTML. */
function scripts(nodes: Inline[]): Inline[] {
  const out: Inline[] = [];
  for (let k = 0; k < nodes.length; k++) {
    let n = nodes[k];
    const open = n.t === "html" ? /^<(sup|sub)>$/i.exec(n.v) : null;
    if (open) {
      const tag = open[1].toLowerCase() as "sup" | "sub";
      const close = nodes.findIndex((m, j) => j > k && m.t === "html" && m.v.toLowerCase() === `</${tag}>`);
      if (close > k) {
        out.push({ t: tag, c: scripts(nodes.slice(k + 1, close)) });
        k = close;
        continue;
      }
    }
    if (inlineChildren(n).length > 0) n = { ...n, c: scripts(inlineChildren(n)) } as Inline;
    out.push(n);
  }
  return out;
}

/** A link's target from what follows its text's `]` at `close`: inline
 * `(…)`, a reference `[label]`, or its text as the label. */
function resolveLink(
  src: string, close: number, label: string, refs: Map<string, LinkRef>,
): { href: string; title: string; end: number } | null {
  const tail = linkTail(src, close + 1);
  if (tail) return tail;
  if (src[close + 1] === "[") {
    const end = src.indexOf("]", close + 2);
    if (end > 0) {
      const name = src.slice(close + 2, end);
      const ref = refs.get(normalizeLabel(name === "" ? label : name));
      if (ref) return { ...ref, end: end + 1 };
    }
  }
  const ref = refs.get(normalizeLabel(label));
  return ref ? { ...ref, end: close + 1 } : null;
}

/** Emphasis, strong emphasis and strikethrough, matched from their
 * delimiter runs as CommonMark matches them. */
function emphasis(items: Item[]): Inline[] {
  let ci = 0;
  while (ci < items.length) {
    const c = items[ci];
    if (!isDelim(c) || !c.canClose || c.count === 0) {
      ci++;
      continue;
    }
    let found = -1;
    for (let oi = ci - 1; oi >= 0; oi--) {
      const o = items[oi];
      if (!isDelim(o) || o.char !== c.char || !o.canOpen || o.count === 0) continue;
      // The rule of three: `*foo**bar*` is not `<em>foo</em><em>bar`.
      if ((o.canClose || c.canOpen) && (o.orig + c.orig) % 3 === 0 && !(o.orig % 3 === 0 && c.orig % 3 === 0)) continue;
      found = oi;
      break;
    }
    if (found < 0) {
      ci++;
      continue;
    }
    const o = items[found] as Delim;
    const use = c.char === "~" ? 2 : o.count >= 2 && c.count >= 2 ? 2 : 1;
    o.count -= use;
    c.count -= use;
    const inner = items.splice(found + 1, ci - found - 1);
    const node: Inline = { t: c.char === "~" ? "del" : use === 2 ? "strong" : "em", c: literal(inner) };
    items.splice(found + 1, 0, node);
    ci = found + 2;
    if (o.count === 0) {
      items.splice(found, 1);
      ci--;
    }
    if (c.count === 0) items.splice(ci, 1);
  }
  return literal(items);
}

/** Delimiters left unmatched, as the text they are; neighbouring text joined. */
function literal(items: Item[]): Inline[] {
  const out: Inline[] = [];
  for (const it of items) {
    const node: Inline = isDelim(it) ? { t: "text", v: it.char.repeat(it.count) } : it;
    if (node.t === "text" && node.v === "") continue;
    const last = out[out.length - 1];
    if (node.t === "text" && last?.t === "text") last.v += node.v;
    else out.push(node);
  }
  return out;
}

/** The markup inside `n`: an emphasis's, a link's, a raised text's; none
 * for the rest. */
export function inlineChildren(n: Inline): Inline[] {
  return "c" in n ? n.c : [];
}

/** Which way inline markup reads: its prose's way, code and formulas left
 * out, since `get_user_by_id(user_id)` or `a^2 + b^2` would outweigh the
 * words around them; failing that (all code, say), the way all of it does. */
export function inlineDirection(nodes: Inline[]): TextDirection | null {
  return textDirection(proseText(nodes)) ?? textDirection(plainText(nodes));
}

/** `plainText` without code spans and formulas. */
function proseText(nodes: Inline[]): string {
  return nodes.map((n) => {
    switch (n.t) {
      case "code": case "math": case "note": return " ";
      case "text": case "soft": case "br": case "html": case "img": return plainText([n]);
      default: return proseText(n.c);
    }
  }).join("");
}

/** The text of inline markup, markup taken off (an image's alt text, a
 * heading's anchor). */
export function plainText(nodes: Inline[]): string {
  return nodes.map((n) => {
    switch (n.t) {
      case "text": case "code": return n.v;
      case "math": return n.v;
      case "soft": return " ";
      case "br": return " ";
      case "html": case "note": return "";
      case "img": return n.alt;
      default: return plainText(n.c);
    }
  }).join("");
}

// =============================================================================
// Drawings
// =============================================================================

/** What a drawing is known by: its language, where it shows, and its text. */
export function drawKey(lang: string, source: string, inline: boolean): string {
  return `${lang}\u0000${inline ? "inline" : "block"}\u0000${source}`;
}

/** Every drawing the page could show, each once, in document order: fenced
 * blocks in a language `drawn` says a program draws, and the formulas. */
export function drawRequests(blocks: Block[], drawn: (lang: string) => boolean): DrawRequest[] {
  const out = new Map<string, DrawRequest>();
  const ask = (lang: string, source: string, inline: boolean) => {
    const key = drawKey(lang, source, inline);
    if (!out.has(key)) out.set(key, { key, lang, source, inline });
  };
  const inlines = (nodes: Inline[]) => {
    for (const n of nodes) {
      if (n.t === "math") ask("math", n.v, !n.display);
      else inlines(inlineChildren(n));
    }
  };
  const walk = (bs: Block[]) => {
    for (const b of bs) {
      switch (b.t) {
        case "code": if (b.lang !== "" && drawn(b.lang)) ask(b.lang, b.source, false); break;
        case "math": ask("math", b.source, false); break;
        case "heading": case "para": inlines(b.c); break;
        case "quote": walk(b.c); break;
        case "list": for (const it of b.items) walk(it.c); break;
        case "table": for (const row of [b.head, ...b.rows]) for (const cell of row) inlines(cell); break;
        case "notes": for (const note of b.items) walk(note.c); break;
      }
    }
  };
  walk(blocks);
  return [...out.values()];
}

/** How many of the blocks `requests` asked to be drawn are shown as
 * written: not drawn, and not a formula set as text (`formulaPieces`). */
export function leftAsWritten(requests: DrawRequest[], drawn: (key: string) => boolean): number {
  return requests.filter((r) => !drawn(r.key) && !(r.lang === "math" && formulaPieces(r.source) !== null)).length;
}

/** `["math"]` when a Markdown document has a formula (`$…$` or `$$…$$`),
 * which a program draws as it does a fenced block: the languages its
 * fences name leave formulas out, so the install help and the trust
 * notice would not know of them. */
export function formulaLanguages(text: string): string[] {
  // A line at a time, as compose finds them, and stopping at the first: it
  // is asked after each edit, and parsing the whole document for it would
  // hold up the plugin thread.
  for (const line of withoutFences(text.replace(/\r\n?/g, "\n")).split("\n")) {
    if (!line.includes("$") && !line.includes("\\[")) continue;
    if (/\$`[^`\n]+`\$/.test(line)) return ["math"];
    const prose = line.replace(/`+[^`]*`+/g, "");
    if (/^\s*(?:\$\$|\\\[)/.test(prose) || DISPLAY_MATH.test(prose) || INLINE_MATH.test(prose)) return ["math"];
  }
  return [];
}
/** `$$…$$` on one line. */
const DISPLAY_MATH = /(?<!\\)\$\$[^$\n]+\$\$/;
/** `$…$`: not opened by a space, nor closed after one or before a digit,
 * so that "$5 or $10" and "$5-$10" are prices. */
const INLINE_MATH = /(?<![\\$])\$(?=[^\s$])(?:\\.|[^$\\\n])*?[^\s\\$]\$(?![\d$])|(?<![\\$])\$[^\s$\\]\$(?![\d$])/;

/** The images the page shows (`![alt](src)`, and the `<img>`s of raw HTML,
 * with `sets` those of their `srcset`s), each once. */
export function imageSources(blocks: Block[], sets = false): string[] {
  const out = new Set<string>();
  const html = (v: string) => { for (const src of htmlImageSources(v, sets)) out.add(src); };
  const inlines = (nodes: Inline[]) => {
    for (const n of nodes) {
      if (n.t === "img") out.add(n.src);
      else if (n.t === "html") html(n.v);
      else inlines(inlineChildren(n));
    }
  };
  const walk = (bs: Block[]) => {
    for (const b of bs) {
      if (b.t === "heading" || b.t === "para") inlines(b.c);
      else if (b.t === "quote") walk(b.c);
      else if (b.t === "list") for (const it of b.items) walk(it.c);
      else if (b.t === "table") for (const row of [b.head, ...b.rows]) for (const cell of row) inlines(cell);
      else if (b.t === "notes") for (const note of b.items) walk(note.c);
      else if (b.t === "html") html(b.v);
    }
  };
  walk(blocks);
  return [...out];
}

// =============================================================================
// PNG pictures
// =============================================================================

const B64 = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

/** The first `max` bytes of base64 `data`. */
function base64Bytes(data: string, max: number): number[] {
  const out: number[] = [];
  let bits = 0;
  let value = 0;
  for (let i = 0; i < data.length && out.length < max; i++) {
    const v = B64.indexOf(data[i]);
    if (v < 0) continue;
    value = (value << 6) | v;
    bits += 6;
    if (bits >= 8) {
      bits -= 8;
      out.push((value >> bits) & 0xff);
    }
  }
  return out;
}

/** A PNG's size in pixels and the resolution it says it was drawn at (dots
 * per inch, null when it doesn't say), from its base64 bytes; null for what
 * isn't a PNG. */
export function pngInfo(base64: string): { width: number; height: number; dpi: number | null } | null {
  // The header, then chunks: the resolution (pHYs) comes before the pixels.
  const bytes = base64Bytes(base64, 4096);
  const sig = [137, 80, 78, 71, 13, 10, 26, 10];
  if (bytes.length < 24 || sig.some((b, k) => bytes[k] !== b)) return null;
  const u32 = (at: number) => ((bytes[at] << 24) >>> 0) + (bytes[at + 1] << 16) + (bytes[at + 2] << 8) + bytes[at + 3];
  const width = u32(16);
  const height = u32(20);
  let dpi: number | null = null;
  for (let at = 8; at + 8 <= bytes.length;) {
    const len = u32(at);
    const type = String.fromCharCode(...bytes.slice(at + 4, at + 8));
    if (type === "pHYs" && at + 17 <= bytes.length) {
      const ppm = u32(at + 8);
      if (bytes[at + 16] === 1 && ppm > 0 && ppm === u32(at + 12)) dpi = ppm * 0.0254;
      break;
    }
    if (type === "IDAT" || type === "IEND") break;
    at += 12 + len;
  }
  return { width, height, dpi };
}

// =============================================================================
// The page
// =============================================================================

export function escapeHtml(s: string): string {
  return s.replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;").replace(/"/g, "&quot;");
}

/** The local file an image's source names, decoded: a path, or a `file:`
 * URL's. A Windows path (`C:/pics/a.png`) is a path, not a URL. Null for a
 * web address or another URL. */
export function imageSourcePath(src: string): string | null {
  if (src === "") return null;
  let path = src;
  if (/^file:/i.test(src)) {
    path = src.replace(/^file:(?:\/\/(?:localhost)?)?/i, "");
    // `file:///C:/a.png`: the drive's path.
    if (/^\/[A-Za-z]:[\\/]/.test(path)) path = path.slice(1);
  } else if (/^[a-z][a-z0-9+.-]*:/i.test(src) && !/^[A-Za-z]:[\\/]/.test(src)) {
    return null;
  }
  try {
    return decodeURI(path);
  } catch (_e) {
    // Not percent-encoded: the path as written.
    return path;
  }
}

/** A link target as an attribute: `javascript:` and the like are dropped,
 * however written: a browser reads a scheme with tabs and line breaks
 * taken out of it (`java\tscript:`). */
export function safeHref(href: string): string {
  const scheme = href.replace(/[\t\n\r]/g, "").trimStart();
  return /^(?:javascript|vbscript|data(?!:image\/)):/i.test(scheme) ? "#" : href;
}

/** A heading's anchor, as GitHub makes one. */
export function slug(text: string, used: Map<string, number>): string {
  const base = text.toLowerCase().trim().replace(/[^\p{L}\p{N}\s_-]/gu, "").replace(/\s/g, "-") || "section";
  const n = used.get(base) ?? 0;
  used.set(base, n + 1);
  return n === 0 ? base : `${base}-${n}`;
}

/** The page's typefaces: its text's, its code's (and in the terminal style,
 * every line's), and its text's size in CSS pixels. A name the browser
 * doesn't have falls back to its kind's own. */
export type PageFonts = { text: string; code: string; size: number };

export type PageOptions = {
  title: string;
  /** The drawings `drawRequests` asked for, by `key`; one not here was not
   * drawn, and its block stays code. A picture's size is as it shows beside
   * 16px text, and is scaled with `fonts.size`. */
  drawings: Map<string, Drawing>;
  /** Images by the `src` the document gives them: the `data:` URL they are
   * put in the page as. One not here keeps its `src`. */
  images: Map<string, string>;
  /** The page's colors, as six hex digits each: its text, its background
   * and its links, and in the terminal style its headings' by level.
   * Omitted: ink on paper. */
  colors?: { fg: string; bg: string; link: string; headings?: string[] };
  /** A typeset page in one of the designs (`page_designs.ts`: "book",
   * "article", "modern", "magazine"; "document" is the article), or "terminal": the
   * compose view's page — one monospace face at one size, `columns` wide,
   * code and tables framed in box-drawing lines, headings told apart by
   * color. */
  style?: "document" | "book" | "article" | "modern" | "magazine" | "terminal";
  fonts?: PageFonts;
  /** The terminal style's width in columns (the compose width). */
  columns?: number;
  /** The document's language (`en`, `de-CH`): what a justified page
   * hyphenates by. */
  lang?: string;
  /** Which way the page reads: "rtl" for a Hebrew or Arabic document. A
   * block written the other way (an English paragraph in a Hebrew page)
   * reads its own way. Omitted: left to right. */
  dir?: TextDirection;
  /** Every block reads the page's way, whatever its words: the file is set
   * to that direction in the editor, which shows it so. */
  fixedDir?: boolean;
  /** The page is in a script whose letters join (Arabic): no drop capital
   * and no letter spacing, which would break the letters apart. */
  joined?: boolean;
  /** What the front matter says of the document: a title block. */
  meta?: FrontMatter;
  /** A sheet of the user's own, after the page's. */
  extraCss?: string;
  /** The stylesheets of the fonts an HTML page links to (`font_links.ts`):
   * each an `https:` address. */
  fontLinks?: string[];
};

/** What a document's front matter says of it, as a title block shows it. */
export type FrontMatter = { title?: string; subtitle?: string; author?: string; date?: string; lang?: string; dir?: string };

export type TextDirection = "ltr" | "rtl";

/** A paragraph shorter than this, in characters, is less than two lines of
 * a page's measure: too short for a drop capital, which takes three (the
 * PDF measures its lines, `prepareParagraph`). */
const UNCAPPED_CHARS = 140;

/** One line of a document's front matter, as `frontMatter` reads it. */
export interface FrontMatterLine {
  /** The `---` (or closing `...`) fence; a `key: value` field; a `- value`
   * item of the field above; or anything else (a comment, a blank). */
  kind: "fence" | "field" | "item" | "other";
  /** The field the line gives values of, lowercased. */
  key?: string;
  /** Its values, unquoted. */
  values?: string[];
  /** Where its value is written in the line, as offsets, without the quotes
   * around it: what reads as the value once the rest is hidden. */
  shown?: [number, number];
}

/** The lines of the front matter `lines` start with, from its opening
 * fence to its closing one; null when they start with none, or it is never
 * closed. */
export function frontMatterLines(lines: string[]): FrontMatterLine[] | null {
  if (lines[0] !== "---") return null;
  const end = lines.findIndex((l, k) => k > 0 && (l === "---" || l === "..."));
  if (end < 0) return null;
  const quoted = /^(["'])(.*)\1$/;
  const unquote = (v: string) => v.trim().replace(quoted, "$2").trim();
  // A comment: `#` after a space, outside a quoted value; a quoted value
  // ends at its closing quote.
  const uncomment = (v: string) => {
    const t = v.trim();
    const q = /^(["'])/.exec(t)?.[1];
    const close = q ? t.indexOf(q, 1) : -1;
    if (close > 0) return t.slice(0, close + 1);
    return t.startsWith("#") ? "" : t.replace(/\s+#.*$/, "");
  };
  // Where `v`, written from `at`, reads once its quotes or brackets are hidden.
  const shown = (at: number, v: string): [number, number] | undefined =>
    v === "" ? undefined : quoted.test(v) || /^\[.*\]$/.test(v) ? [at + 1, at + v.length - 1] : [at, at + v.length];
  const out: FrontMatterLine[] = [{ kind: "fence" }];
  let key: string | undefined;
  for (const line of lines.slice(1, end)) {
    const kv = /^([A-Za-z_][\w-]*):(\s*)(.*)$/.exec(line);
    if (kv) {
      key = kv[1].toLowerCase();
      const v = uncomment(kv[3]);
      const list = /^\[(.*)\]$/.exec(v);
      const values = list ? list[1].split(",").map(unquote).filter((x) => x !== "") : v === "" ? [] : [unquote(v)];
      out.push({ kind: "field", key, values, shown: shown(kv[1].length + 1 + kv[2].length, v) });
      continue;
    }
    const item = /^(\s+-\s+(?:name:\s*)?)(.*)$/.exec(line);
    if (item && key) {
      const v = uncomment(item[2]);
      out.push({ kind: "item", key, values: v === "" ? [] : [unquote(v)], shown: shown(item[1].length, v) });
      continue;
    }
    out.push({ kind: "other" });
  }
  out.push({ kind: "fence" });
  return out;
}

/** The document's front matter (`---` … `---` at the top), read for its
 * title, subtitle, author (a name or a list of them), date and language.
 * YAML's plain `key: value` lines and `- item` lists only. */
export function frontMatter(text: string): FrontMatter {
  const lines = frontMatterLines(text.replace(/\r\n?/g, "\n").split("\n"));
  if (!lines) return {};
  const out: Record<string, string[]> = {};
  for (const l of lines) {
    if (l.kind === "field") out[l.key!] = [...l.values!];
    else if (l.kind === "item") out[l.key!].push(...l.values!);
  }
  const one = (k: string) => (out[k] && out[k].length > 0 ? out[k].join(", ") : undefined);
  const meta: FrontMatter = {};
  for (const k of ["title", "subtitle", "author", "date", "lang", "dir"] as const) {
    const v = one(k === "author" && !out.author ? "authors" : k);
    if (v) meta[k] = v;
  }
  return meta;
}

/** What the text under a title block follows: the title, as a top-level
 * heading, so the paragraph opening the text opens a section (a design's
 * drop capital, a lead), as it would under the heading the title block
 * stands for. */
export const TITLE_HEADING: Block = { t: "heading", level: 1, c: [] };

/** `meta` with its title, subtitle and author's straight quotes curled as
 * `parseMarkdown` curls the text's for `lang` (`curlQuotes`), so the title
 * block quotes as the page under it does: What’s, not What's. */
export function curledFrontMatter(meta: FrontMatter, lang: string): FrontMatter {
  const marks = quoteMarks(lang);
  if (!marks) return meta;
  const curl = (s: string) => plainText(curlQuotes([{ t: "text", v: s }], marks));
  const out: FrontMatter = { ...meta };
  for (const k of ["title", "subtitle", "author"] as const) {
    const v = meta[k];
    if (v !== undefined) out[k] = curl(v);
  }
  return out;
}

/** `blocks` without a first heading that repeats the front matter's title,
 * which the title block already sets: a post often carries both, for a
 * site that shows only its heading. A first heading of other words stays.
 * The heading's quotes are curled (`curlQuotes`) and the title's are as
 * typed, so any quotation mark reads as the straight one, and spacing
 * (French sets its guillemets off) is not compared. */
export function withoutRepeatedTitle(blocks: Block[], meta: FrontMatter): Block[] {
  const first = blocks[0];
  if (!meta.title || !first || first.t !== "heading" || first.level !== 1) return blocks;
  const words = (s: string) => s.normalize("NFC")
    .replace(/[\u2018\u2019\u201A\u201B\u2039\u203A]/g, "'")
    .replace(/[\u201C\u201D\u201E\u201F\u00AB\u00BB\u300C\u300D\u300E\u300F]/g, '"')
    .replace(/\s+/g, "").toLowerCase();
  return words(plainText(first.c)) === words(meta.title) ? blocks.slice(1) : blocks;
}

/** Letters of the scripts written right to left: Hebrew, and Arabic and
 * the scripts that join their letters as it does (Syriac, Thaana, N'Ko). */
const HEBREW = /[\u0590-\u05FF\uFB1D-\uFB4F]/gu;
const JOINED = /[\u0600-\u06FF\u0700-\u074F\u0750-\u077F\u0780-\u07BF\u07C0-\u07FF\u0860-\u08FF\uFB50-\uFDFF\uFE70-\uFEFF]/gu;
const LETTER = /\p{L}/gu;
/** The languages written right to left, by their primary subtag. */
const RTL_LANGS = new Set(["ar", "arc", "ckb", "dv", "fa", "he", "iw", "ks", "ku", "ps", "sd", "syr", "ug", "ur", "yi"]);
const JOINED_LANGS = new Set(["ar", "arc", "ckb", "dv", "fa", "ks", "ku", "ps", "sd", "syr", "ug", "ur"]);

/** A terminal's tab label (`bash — user@host: ~/src`, `claude`) as an
 * export's name and its title and subtitle: the program before the dash,
 * made fit for a file name, and what follows it. */
export function terminalExportName(label: string): { name: string; title: string; subtitle?: string } {
  const at = label.indexOf(" \u2014 ");
  const head = (at < 0 ? label : label.slice(0, at)).trim();
  const rest = at < 0 ? "" : label.slice(at + 3).trim();
  const name = head.replace(/[\\/:*?"<>|\x00-\x1f]/g, "_").replace(/^\.+/, "").trim();
  return {
    name: name !== "" ? name : "terminal",
    title: head !== "" ? head : "terminal",
    ...(rest !== "" ? { subtitle: rest } : {}),
  };
}

/** How many of `s`'s letters are Hebrew, how many join (Arabic), and how
 * many are written left to right. */
function letterCounts(s: string): { hebrew: number; joined: number; ltr: number } {
  const hebrew = (s.match(HEBREW) ?? []).length;
  const joined = (s.match(JOINED) ?? []).length;
  return { hebrew, joined, ltr: (s.match(LETTER) ?? []).length - hebrew - joined };
}

/** The way most of `s`'s words read, or, with as many each way, most of
 * its letters; null when it has none, or those are even too (the page's
 * way, then). Words, not letters, because Hebrew and Arabic are written
 * without most vowels: "שלום רב לצוות של Northwind Readers," has more Latin
 * letters than Hebrew, but it is a Hebrew sentence that ends in a name. */
export function textDirection(s: string): TextDirection | null {
  let rtlWords = 0;
  let ltrWords = 0;
  // A word (`WORD`) reads the way its first letter does; a number has none.
  for (const word of s.match(WORD) ?? []) {
    const letter = /\p{L}/u.exec(word)?.[0];
    if (letter === undefined) continue;
    if (RTL_LETTER.test(letter)) rtlWords++;
    else ltrWords++;
  }
  if (rtlWords !== ltrWords) return rtlWords > ltrWords ? "rtl" : "ltr";
  const n = letterCounts(s);
  const rtl = n.hebrew + n.joined;
  return rtl === n.ltr ? null : rtl > n.ltr ? "rtl" : "ltr";
}
const RTL_LETTER = new RegExp(`^(?:${HEBREW.source}|${JOINED.source})`, "u");

/** `text` without its fenced code blocks: from a fence to the fence that
 * closes it (as long, or longer, of the same character), or to the end. */
function withoutFences(text: string): string {
  const out: string[] = [];
  let open: string | null = null;
  for (const line of text.split("\n")) {
    const fence = /^ {0,3}(`{3,}|~{3,})/.exec(line)?.[1];
    if (open === null) {
      if (fence) open = fence;
      else out.push(line);
    } else if (fence && fence[0] === open[0] && fence.length >= open.length && line.trim() === fence) {
      open = null;
    }
  }
  return out.join("\n");
}

/** Which way a document reads, whether its letters join, and its language.
 * The front matter's `dir` says; else `fileDir`, the direction the file is
 * set to in the editor (Document Direction), when it is not automatic; else
 * the front matter's `lang`; otherwise the prose does,
 * as a paragraph's direction is found (`textDirection`; not its code,
 * links' addresses or formulas). A page
 * in Hebrew or Arabic is in that language unless `locale` (the editor's)
 * is another written in the same script; a left-to-right page is not in a
 * right-to-left `locale`. */
export function readingOrder(text: string, meta: FrontMatter, locale: string, fileDir = "auto"): {
  dir: TextDirection; joined: boolean; lang: string | undefined;
} {
  const primary = (tag: string | undefined) => (tag ?? "").toLowerCase().split(/[-_]/)[0];
  // What a reader reads, without its code and formulas: they read left to
  // right in any language.
  const prose = withoutFences(readableMarkdown(text))
    .replace(/`[^`\n]*`/g, "")
    .replace(/\$\$[\s\S]*?\$\$|\$[^$\n]+\$/g, "")
    .replace(/https?:\/\/\S+/g, "");
  const n = letterCounts(prose);
  const asked = (meta.dir ?? "").toLowerCase();
  const said = primary(meta.lang);
  const dir: TextDirection = asked === "rtl" || asked === "ltr" ? asked
    : fileDir === "rtl" || fileDir === "ltr" ? fileDir
    : said !== "" ? (RTL_LANGS.has(said) ? "rtl" : "ltr")
    : textDirection(prose) === "rtl" ? "rtl" : "ltr";
  const joined = dir === "rtl" && (said !== "" ? JOINED_LANGS.has(said) : n.joined > n.hebrew);
  const own = primary(locale);
  let lang: string | undefined = meta.lang ?? locale;
  if (!meta.lang) {
    if (dir === "rtl" && joined && !JOINED_LANGS.has(own)) lang = "ar";
    else if (dir === "rtl" && !joined && own !== "he" && own !== "iw" && own !== "yi") lang = "he";
    else if (dir === "ltr" && RTL_LANGS.has(own)) lang = undefined;
  }
  return { dir, joined, lang: lang === "" ? undefined : lang };
}

/** `css` for a right-to-left page: what is on the left goes on the right
 * and the other way round — properties (`padding-left`), values (`float:
 * left`), page-margin boxes (`@bottom-right`), and the left and right of a
 * four-sided `margin` or `padding`. `start` and `end` are left as they are:
 * they already follow the page's direction. */
export function mirrorCss(css: string): string {
  const tokens = (v: string) => {
    const out: string[] = [];
    let depth = 0;
    let cur = "";
    for (const ch of v.trim()) {
      if (ch === "(") depth++;
      if (ch === ")") depth--;
      if (/\s/.test(ch) && depth === 0) {
        if (cur !== "") out.push(cur);
        cur = "";
      } else cur += ch;
    }
    if (cur !== "") out.push(cur);
    return out;
  };
  return css
    .replace(/\b(left|right)\b/g, (m) => (m === "left" ? "right" : "left"))
    .replace(/(^|[\s{;])(margin|padding|border-width|border-style|border-color|border-radius)(\s*:\s*)([^;}!]+)/g,
      (m, before: string, prop: string, colon: string, value: string) => {
        const t = tokens(value);
        if (t.length !== 4) return m;
        // Top right bottom left; a radius's corners: top-left top-right
        // bottom-right bottom-left.
        const swapped = prop === "border-radius" ? [t[1], t[0], t[3], t[2]] : [t[0], t[3], t[2], t[1]];
        return `${before}${prop}${colon}${swapped.join(" ")}${value.endsWith(" ") ? " " : ""}`;
      });
}

/** A character drawn over the one before it, taking no column of its own:
 * accents, Hebrew points, Arabic vowel marks, variation selectors. */
const COMBINING = /^[\p{Mn}\p{Me}]$/u;

/** The columns `s` takes in a terminal: two for a wide character. */
export function displayWidth(s: string): number {
  let w = 0;
  for (const ch of s) {
    const c = ch.codePointAt(0)!;
    if (c < 32 || c === 0x200d || COMBINING.test(ch)) continue;
    const wide = (c >= 0x1100 && c <= 0x115f) || (c >= 0x2e80 && c <= 0xa4cf) || (c >= 0xac00 && c <= 0xd7a3) ||
      (c >= 0xf900 && c <= 0xfaff) || (c >= 0xfe30 && c <= 0xfe4f) || (c >= 0xff00 && c <= 0xff60) ||
      (c >= 0xffe0 && c <= 0xffe6) || (c >= 0x1f300 && c <= 0x1faff) || (c >= 0x20000 && c <= 0x3fffd);
    w += wide ? 2 : 1;
  }
  return w;
}

/** `line` cut into pieces at most `width` columns wide. */
function cutToWidth(line: string, width: number): string[] {
  if (displayWidth(line) <= width) return [line];
  const out: string[] = [];
  let cur = "";
  let w = 0;
  for (const ch of line) {
    const cw = displayWidth(ch);
    if (w + cw > width && cur !== "") {
      out.push(cur);
      cur = "";
      w = 0;
    }
    cur += ch;
    w += cw;
  }
  out.push(cur);
  return out;
}

const pad = (s: string, width: number) => s + " ".repeat(Math.max(0, width - displayWidth(s)));

/** A frame's top line, `label` in it when it fits, as the compose view
 * draws a drawn block's. */
function frameTop(width: number, label = ""): string {
  const inner = Math.max(1, width - 2);
  const lbl = label ? ` ${label} ` : "";
  if (lbl && inner >= displayWidth(lbl) + 3) return "┌──" + lbl + "─".repeat(inner - 2 - displayWidth(lbl)) + "┐";
  return "┌" + "─".repeat(inner) + "┐";
}

/** `rows` in a box-drawing frame `width` columns wide, as the compose view
 * frames a code block: escaped, cut to fit. */
function framedRows(rows: string[], width: number, label = ""): string {
  const w = Math.max(6, width);
  const inner = w - 4;
  const lines = [`<span class="rail">${frameTop(w, label)}</span>`];
  for (const row of rows) {
    for (const piece of cutToWidth(row, inner)) {
      lines.push(`<span class="rail">│</span> ${escapeHtml(pad(piece, inner))} <span class="rail">│</span>`);
    }
  }
  lines.push(`<span class="rail">└${"─".repeat(w - 2)}┘</span>`);
  return lines.join("\n");
}

/** A picture's `<img>`, at its size for text `size` pixels high. */
function pictureTag(d: Extract<Drawing, { kind: "picture" }>, alt: string, cls: string, size: number): string {
  const k = size / 16;
  const dims = d.width > 0 ? ` width="${Math.round(d.width * k)}"` + (d.height > 0 ? ` height="${Math.round(d.height * k)}"` : "") : "";
  return `<img class="${cls}" src="${d.src}" alt="${escapeHtml(alt)}"${dims}>`;
}

/** The page: a whole HTML document, its styles in it and its pictures
 * inside it, so the one file is the whole export. */
/** An image alone in its paragraph, which is a figure, and its caption:
 * its title, or else its alt text. */
export function figureOf(c: Inline[]): { img: Extract<Inline, { t: "img" }>; caption: string } | null {
  const only = c.length === 1 ? c[0] : null;
  if (only?.t !== "img") return null;
  return { img: only, caption: (only.title || only.alt).trim() };
}

export function renderHtml(blocks: Block[], opts: PageOptions): string {
  const used = new Map<string, number>();
  const term = opts.style === "terminal";
  const fonts: PageFonts = opts.fonts ?? { text: "", code: "", size: 16 };
  const size = fonts.size > 0 ? fonts.size : 16;
  const columns = Math.max(20, opts.columns ?? 80);
  const pic = (d: Extract<Drawing, { kind: "picture" }>, alt: string, cls: string) => pictureTag(d, alt, cls, size);
  const pageDir: TextDirection = opts.dir ?? "ltr";
  /** ` dir="…"` for a block that reads the other way from the page. */
  const dirOf = (text: Inline[] | string): string => {
    if (opts.fixedDir) return "";
    const d = typeof text === "string" ? textDirection(text) : inlineDirection(text);
    return d && d !== pageDir ? ` dir="${d}"` : "";
  };

  const marked = new Set<number>();
  const inl = (nodes: Inline[]): string => nodes.map((n) => {
    switch (n.t) {
      case "text": return escapeHtml(n.v);
      case "code": return `<code>${escapeHtml(n.v)}</code>`;
      case "html": return withImageUrls(n.v, opts.images);
      case "br": return "<br>\n";
      case "soft": return "\n";
      case "em": return `<em>${inl(n.c)}</em>`;
      case "strong": return `<strong>${inl(n.c)}</strong>`;
      case "del": return `<del>${inl(n.c)}</del>`;
      case "sup": case "sub": return `<${n.t}>${inl(n.c)}</${n.t}>`;
      case "note": {
        // The first mark of a note is the one its note links back to.
        const id = marked.has(n.n) ? "" : ` id="fnref-${n.n}"`;
        marked.add(n.n);
        return `<sup class="note-ref"${id}><a href="#fn-${n.n}">${n.n}</a></sup>`;
      }
      case "link": {
        const title = n.title ? ` title="${escapeHtml(n.title)}"` : "";
        return `<a href="${escapeHtml(safeHref(n.href))}"${title}>${inl(n.c)}</a>`;
      }
      case "img": {
        const src = opts.images.get(n.src) ?? n.src;
        const title = n.title ? ` title="${escapeHtml(n.title)}"` : "";
        return `<img src="${escapeHtml(safeHref(src))}" alt="${escapeHtml(n.alt)}"${title}>`;
      }
      case "math": {
        const d = opts.drawings.get(drawKey("math", n.v, !n.display));
        if (d?.kind === "picture") return pic(d, n.v, n.display ? "math display" : "math");
        if (d?.kind === "text" && !d.text.includes("\n")) return `<span class="math">${escapeHtml(d.text)}</span>`;
        // A drawing of several rows can't sit in a line of text.
        if (d?.kind === "text" && n.display) return `<pre class="drawing math">${escapeHtml(d.text)}</pre>`;
        // No program drew it: as text, unless it can't be read.
        const f = term ? formulaUnicode(n.v) : formulaHtml(n.v, escapeHtml);
        if (f !== null) return `<span class="math${n.display ? " display" : ""}">${term ? escapeHtml(f) : f}</span>`;
        return `<code class="math">${escapeHtml(n.v)}</code>`;
      }
    }
  }).join("");

  /** A table as the compose view draws one: box-drawing lines around cells
   * padded to their column's widest. */
  const boxTable = (b: Extract<Block, { t: "table" }>): string => {
    const rows = [b.head, ...b.rows];
    const widths = b.head.map((_, k) => Math.max(1, ...rows.map((r) => displayWidth(plainText(r[k] ?? [])))) + 2);
    const line = (l: string, m: string, r: string) => `<span class="rail">${l}${widths.map((w) => "─".repeat(w)).join(m)}${r}</span>`;
    const cells = (r: Inline[][], head: boolean) => {
      const out = r.map((c, k) => {
        const room = widths[k] - 2 - displayWidth(plainText(c));
        const left = b.align[k] === "right" ? room : b.align[k] === "center" ? Math.floor(room / 2) : 0;
        const html = head ? `<strong>${inl(c)}</strong>` : inl(c);
        return " " + " ".repeat(left) + html + " ".repeat(room - left) + " ";
      });
      return `<span class="rail">│</span>${out.join(`<span class="rail">│</span>`)}<span class="rail">│</span>`;
    };
    const lines = [line("┌", "┬", "┐"), cells(b.head, true), line("├", "┼", "┤"), ...b.rows.map((r) => cells(r, false)), line("└", "┴", "┘")];
    return `<pre class="table">${lines.join("\n").replace(/\n/g, "\n")}</pre>`;
  };

  /** A block; `cols` is the width it has in the terminal style. */
  // `after`: the block before it, at the top level.
  const block = (b: Block, tight: boolean, cols: number, after?: Block): string => {
    switch (b.t) {
      case "heading": {
        const id = slug(plainText(b.c), used);
        return `<h${b.level} id="${escapeHtml(id)}"${dirOf(b.c)}>${inl(b.c)}</h${b.level}>`;
      }
      case "para": {
        // An image on its own: a figure, captioned by its title or alt text.
        const fig = figureOf(b.c);
        if (fig) {
          const caption = fig.caption ? `\n<figcaption${dirOf(fig.caption)}>${escapeHtml(fig.caption)}</figcaption>` : "";
          return `<figure class="figure">${inl(b.c)}${caption}</figure>`;
        }
        // Opening a section, too short for its drop capital (a byline under
        // the title): the styles that set one leave it out (`p.short`).
        const short = !tight && after?.t === "heading" && after.level === 1 && plainText(b.c).trim().length < UNCAPPED_CHARS
          ? ` class="short"` : "";
        return tight ? inl(b.c) : `<p${short}${dirOf(b.c)}>${inl(b.c)}</p>`;
      }
      case "code": {
        const d = b.lang !== "" ? opts.drawings.get(drawKey(b.lang, b.source, false)) : undefined;
        if (d?.kind === "picture") return `<figure class="drawing" data-lang="${escapeHtml(b.lang)}">${pic(d, b.source, "drawing")}</figure>`;
        if (d?.kind === "text") {
          if (term) return `<pre class="frame">${framedRows(d.text.split("\n"), cols - 4, d.title ?? b.lang)}</pre>`;
          return `<pre class="drawing" data-lang="${escapeHtml(b.lang)}">${escapeHtml(d.text)}</pre>`;
        }
        if (term) return `<pre class="frame">${framedRows(b.source.split("\n"), cols - 4)}</pre>`;
        const cls = b.lang !== "" ? ` class="language-${escapeHtml(b.lang)}"` : "";
        const label = b.lang !== "" ? ` data-lang="${escapeHtml(b.lang)}"` : "";
        return `<pre${label}><code${cls}>${escapeHtml(b.source)}</code></pre>`;
      }
      case "math": {
        const d = opts.drawings.get(drawKey("math", b.source, false));
        if (d?.kind === "picture") return `<div class="math display">${pic(d, b.source, "math")}</div>`;
        if (d?.kind === "text") {
          if (term) return `<pre class="frame">${framedRows(d.text.split("\n"), cols - 4, d.title ?? "math")}</pre>`;
          return `<pre class="drawing math">${escapeHtml(d.text)}</pre>`;
        }
        const f = term ? formulaUnicode(b.source) : formulaHtml(b.source, escapeHtml);
        if (f !== null) return `<div class="math display">${term ? escapeHtml(f) : f}</div>`;
        if (term) return `<pre class="frame">${framedRows(b.source.split("\n"), cols - 4)}</pre>`;
        return `<pre class="math"><code>${escapeHtml(b.source)}</code></pre>`;
      }
      case "hr":
        return term ? `<div class="rule">${"─".repeat(Math.max(1, cols - 2))}</div>` : "<hr>";
      case "quote": return `<blockquote>\n${b.c.map((x) => block(x, false, cols - 2)).join("\n")}\n</blockquote>`;
      case "list": {
        const tag = b.ordered ? "ol" : "ul";
        const start = b.ordered && b.start !== 1 ? ` start="${b.start}"` : "";
        const counter = term && b.ordered ? ` style="counter-reset: item ${b.start - 1}"` : "";
        const loose = b.tight ? "" : ` class="loose"`;
        const indent = b.ordered ? String(b.start + b.items.length - 1).length + 2 : 2;
        const items = b.items.map((it) => {
          const box = it.task === null ? "" : term
            ? `<span class="box">${it.task ? "[x]" : "[ ]"}</span> `
            : `<input type="checkbox" disabled${it.task ? " checked" : ""}> `;
          // An item's text reads its own way, but sits beside its marker,
          // on the page's side: isolated, not turned the other way.
          const body = it.c.map((x) => {
            const d = x.t === "para" && !figureOf(x.c) ? dirOf(x.c) : "";
            if (d === "" || x.t !== "para") return block(x, b.tight, cols - indent);
            const text = `<bdi${d}>${inl(x.c)}</bdi>`;
            return b.tight ? text : `<p>${text}</p>`;
          }).join("\n");
          return `<li${it.task !== null ? ` class="task"` : ""}>${box}${body}</li>`;
        });
        return `<${tag}${start}${counter}${loose}>\n${items.join("\n")}\n</${tag}>`;
      }
      case "table": {
        if (term) return boxTable(b);
        const cell = (tag: string, c: Inline[], k: number) =>
          `<${tag}${b.align[k] ? ` style="text-align:${b.align[k]}"` : ""}${dirOf(c)}>${inl(c)}</${tag}>`;
        const head = `<tr>${b.head.map((c, k) => cell("th", c, k)).join("")}</tr>`;
        const rows = b.rows.map((r) => `<tr>${r.map((c, k) => cell("td", c, k)).join("")}</tr>`).join("\n");
        return `<table>\n<thead>\n${head}\n</thead>\n<tbody>\n${rows}\n</tbody>\n</table>`;
      }
      case "html": return withImageUrls(b.v, opts.images);
      case "listing": return listingHtml(b);
      case "notes": {
        // Each note's way back to its mark, at the end of its last paragraph.
        const back = (n: number): Inline => ({ t: "html", v: `<a class="note-back" href="#fnref-${n}">\u21A9\uFE0E</a>` });
        const items = b.items.map((note) => {
          const c = [...note.c];
          const last = c[c.length - 1];
          if (last?.t === "para") c[c.length - 1] = { t: "para", c: [...last.c, { t: "text", v: " " }, back(note.n)] };
          const body = c.map((x) => block(x, c.length === 1, cols - 4)).join("\n");
          return `<li id="fn-${note.n}">${body}${last?.t === "para" ? "" : inl([back(note.n)])}</li>`;
        });
        return `<section class="notes" role="doc-endnotes">\n<ol>\n${items.join("\n")}\n</ol>\n</section>`;
      }
    }
  };

  const meta = opts.meta ?? {};
  // The front matter's title, subtitle, author and date; in the terminal
  // style as lines of its one size, ruled off from the text.
  const titleBlock = meta.title
    ? `<header class="title-block">\n<h1 class="title"${dirOf(meta.title)}>${escapeHtml(meta.title)}</h1>\n` +
      (meta.subtitle ? `<p class="subtitle"${dirOf(meta.subtitle)}>${escapeHtml(meta.subtitle)}</p>\n` : "") +
      (meta.author ? `<p class="author"${dirOf(meta.author)}>${escapeHtml(meta.author)}</p>\n` : "") +
      (meta.date ? `<p class="date">${escapeHtml(meta.date)}</p>\n` : "") +
      (term ? `<div class="rule">${"─".repeat(Math.max(1, columns - 2))}</div>\n` : "") + "</header>\n"
    : "";
  const body = titleBlock + blocks.map((b, k) => block(b, false, columns, k > 0 ? blocks[k - 1] : titleBlock ? TITLE_HEADING : undefined)).join("\n");
  const lang = /^[A-Za-z]{2,3}(?:[-_][A-Za-z0-9]{2,8})*$/.test(opts.lang ?? "") ? opts.lang!.replace(/_/g, "-") : "";
  return `<!DOCTYPE html>
<html${lang ? ` lang="${lang}"` : ""}${pageDir === "rtl" ? ` dir="rtl"` : ""}>
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<meta name="generator" content="Fresh">
<title>${escapeHtml(opts.title)}</title>
${linkTags(opts.fontLinks ?? [])}<style>
${pageStyle(opts, size, columns)}
</style>
</head>
<body class="${term ? "terminal" : designName(opts.style)}${blocks.some((b) => b.t === "listing") ? " listing" : ""}">
<main>
${body}
</main>
</body>
</html>
`;
}

/** `links` as a page's `<link>`s, after one to their server: only
 * `https:` addresses, each attribute-escaped. */
function linkTags(links: string[]): string {
  const ok = links.filter((u) => /^https:\/\/[^\s"'<>]+$/.test(u));
  if (ok.length === 0) return "";
  const origins = [...new Set(ok.map((u) => u.replace(/^(https:\/\/[^/]+).*$/, "$1")))];
  return origins.map((o) => `<link rel="preconnect" href="${escapeHtml(o)}" crossorigin>\n`).join("") +
    ok.map((u) => `<link rel="stylesheet" href="${escapeHtml(u)}">\n`).join("");
}

export const TEXT_FONTS = `-apple-system, BlinkMacSystemFont, "Segoe UI", "Noto Sans", Helvetica, Arial, sans-serif`;
export const CODE_FONTS = `ui-monospace, SFMono-Regular, "SF Mono", Menlo, Consolas, "DejaVu Sans Mono", "Liberation Mono", monospace`;

/** The design a page is set in, by its style's name. */
function designName(style: PageOptions["style"]): string {
  return style === "book" || style === "modern" || style === "magazine" ? style : "article";
}

/** `s` as a CSS string. */
function cssString(s: string): string {
  // `<` as an escape, so a title never closes the page's `<style>`.
  return `"${s.replace(/[\\"]/g, (ch) => `\\${ch}`).replace(/[\n\r]/g, " ").replace(/</g, "\\3C ")}"`;
}

/** A font family's name as CSS reads it, before `fallback`. */
function fontStack(name: string, fallback: string): string {
  const n = name.replace(/["'\\;{}<>]/g, "").trim();
  if (n === "") return fallback;
  // A generic family is a keyword, not a name.
  if (/^(?:serif|sans-serif|monospace|cursive|fantasy|system-ui|ui-serif|ui-sans-serif|ui-monospace)$/i.test(n)) {
    return `${n.toLowerCase()}, ${fallback}`;
  }
  return `"${n}", ${fallback}`;
}

/** The page's style, in its colors: ink on paper, or those given (the
 * editor theme's). Code, rules and borders are shades of the text over the
 * background, so they read on either; worked out here (`pagePalette`),
 * where the editor's own layout reads them too. */
/** The width a printed page has for its text, in CSS pixels: A4 (the
 * narrower of A4 and Letter) less the margins `@page` sets. */
const PRINT_WIDTH_PX = (210 - 2 * 16) / 25.4 * 96;
/** How wide a monospace font's character is, for its size: most are 0.6 of
 * it, and a little over that keeps the line inside the page. */
const MONO_ADVANCE = 0.61;

/** The terminal style's size on a printed page: its own, or smaller when
 * `columns` of it would not fit across the page. */
export function printSize(size: number, columns: number): number {
  return Math.min(size, Math.floor(PRINT_WIDTH_PX / (columns * MONO_ADVANCE) * 10) / 10);
}

/** A page's colors, as six hex digits each: its ink, paper and links
 * (`colors`, else the style's own), and what is mixed of ink and paper —
 * muted text, rules, code's shades — and the terminal style's headings by
 * level. The HTML page and the typeset one share them. */
export type PagePalette = {
  fg: string; bg: string; link: string; muted: string; line: string; shade: string; shade2: string; headings: string[];
};

export function pagePalette(opts: PageOptions): PagePalette {
  const c: NonNullable<PageOptions["colors"]> = opts.colors ??
    (opts.style === "terminal" ? { fg: "1F2328", bg: "FFFFFF", link: "0969DA" } : designFor(opts.style ?? "article").paper);
  const rgb = (v: string, d: number) => {
    const n = /^[0-9a-fA-F]{6}$/.test(v) ? parseInt(v, 16) : d;
    return [(n >> 16) & 255, (n >> 8) & 255, n & 255];
  };
  const fg = rgb(c.fg, 0x1f2328);
  const bg = rgb(c.bg, 0xffffff);
  const hex = (v: number[]) => v.map((x) => Math.round(x).toString(16).padStart(2, "0")).join("").toUpperCase();
  const mix = (p: number) => hex(fg.map((x, k) => x * p + bg[k] * (1 - p)));
  // Headings by level, as the compose view tells them apart: by color.
  const headings = (c.headings && c.headings.length >= 6 ? c.headings : ["CF222E", "8250DF", "953800", "953800", "0550AE", "0550AE"])
    .map((h) => hex(rgb(h, 0x1f2328)));
  return {
    fg: hex(fg), bg: hex(bg), link: hex(rgb(c.link, 0x0969da)),
    muted: mix(0.62), line: mix(0.22), shade: mix(0.045), shade2: mix(0.09), headings,
  };
}

function pageStyle(opts: PageOptions, size: number, columns: number): string {
  const ink = pagePalette(opts);
  const css = (hex: string) => `#${hex.toLowerCase()}`;
  const headings = ink.headings.map(css);
  const bg = [0, 2, 4].map((i) => parseInt(ink.bg.slice(i, i + 2), 16));
  const fonts = opts.fonts ?? { text: "", code: "", size };
  const term = opts.style === "terminal";
  const design = designFor(opts.style ?? "article");
  // The face chosen in the dialog is the text's. A style with headings of
  // their own (Magazine's bold sans) keeps them, the chosen face behind
  // them for what they lack; one whose headings are in its text face
  // (Book) has them in the chosen one.
  const text = term ? fontStack(fonts.text, TEXT_FONTS) : fontStack(fonts.text, design.text);
  const heading = design.heading === "" ? text : `${design.heading}, ${text}`;
  const values: Record<string, string> = {
    fg: css(ink.fg), bg: css(ink.bg), link: css(ink.link),
    muted: css(ink.muted), line: css(ink.line), shade: css(ink.shade), shade2: css(ink.shade2),
    text, heading, code: fontStack(fonts.code, term ? CODE_FONTS : design.code),
    measure: design.measure, leading: String(design.leading), gap: design.gap,
    runningtitle: cssString(opts.meta?.title ?? opts.title),
    size: `${size}px`, columns: `${columns}ch`, printsize: `${printSize(size, columns)}px`,
    h1: headings[0], h2: headings[1], h3: headings[2], h4: headings[3], h5: headings[4], h6: headings[5],
  };
  const dark = (0.2126 * bg[0] + 0.7152 * bg[1] + 0.0722 * bg[2]) / 255 < 0.5;
  const ours = PAGE_CSS + "\n" + (term ? TERMINAL_CSS : `${BASE_CSS}\n${design.css}`) + `\n${LISTING_CSS}` +
    (opts.joined ? `\n${JOINED_CSS}` : "");
  const sheet = opts.dir === "rtl" ? mirrorCss(ours) : ours;
  // The user's sheet is theirs: their variables are left as written.
  const own = opts.extraCss ? `\n/* export_css */\n${opts.extraCss.replace(/<\/style/gi, "<\\/style")}` : "";
  return `:root { color-scheme: ${dark ? "dark" : "light"}; }\n` +
    sheet.replace(/var\(--([a-z0-9]+)\)/g, (m, name: string) => values[name] ?? m) + own;
}

/** A listing, in every style: the page's whole width (one column in the
 * magazine), long lines wrapped under the line's start, line numbers in a
 * gutter of their own, and the page breaking between lines. */
const LISTING_CSS = `body.listing main { column-count: 1; column-rule: none; max-width: 62em; }
pre.listing { white-space: pre-wrap; overflow-wrap: anywhere; word-break: normal; background: none; border: 0;
  border-radius: 0; padding: 0; margin: 0; font-size: 0.75em; line-height: 1.45; break-inside: auto; overflow: visible;
  font-variant-ligatures: none; font-feature-settings: "liga" 0, "calt" 0; }
pre.listing .line { display: block; break-inside: avoid; }
pre.listing.numbered .line { padding-left: 6ch; }
pre.listing .ln { display: inline-block; width: 6ch; margin-left: -6ch; padding-right: 2ch; box-sizing: border-box;
  text-align: right; color: var(--muted); -webkit-user-select: none; user-select: none; }
pre.listing .ln::before { content: attr(data-n); }`;

/** A listing's lines, each in its spans' colors, numbered when asked. */
function listingHtml(b: Listing): string {
  const lines: string[][] = [[]];
  const put = (text: string, span: ListingSpan | null) => {
    text.split("\n").forEach((part, k) => {
      if (k > 0) lines.push([]);
      if (part === "") return;
      const esc = escapeHtml(part);
      if (!span) {
        lines[lines.length - 1].push(esc);
        return;
      }
      const style = [span.color ? `color:#${span.color}` : "", span.bold ? "font-weight:bold" : "", span.italic ? "font-style:italic" : ""]
        .filter((x) => x !== "").join(";");
      lines[lines.length - 1].push(`<span style="${style}">${esc}</span>`);
    });
  };
  const spans = b.spans.filter((x) => /^(?:[0-9a-fA-F]{6})?$/.test(x.color)).sort((x, y) => x.start - y.start);
  let at = 0;
  for (const x of spans) {
    const start = Math.max(at, x.start);
    const end = Math.min(b.source.length, x.end);
    if (end <= start) continue;
    put(b.source.slice(at, start), null);
    put(b.source.slice(start, end), x);
    at = end;
  }
  put(b.source.slice(at), null);
  // The file's last newline ends its last line; it opens none.
  if (lines.length > 1 && lines[lines.length - 1].length === 0 && b.source.endsWith("\n")) lines.pop();
  // A line is a block of its own: an empty one holds a space, to keep its
  // height. Line numbers are drawn by CSS, so copied text has none.
  const rows = lines.map((l, k) => {
    const n = b.numbered ? `<span class="ln" data-n="${k + 1}"></span>` : "";
    return `<span class="line">${n}${l.length ? l.join("") : " "}</span>`;
  });
  return `<pre class="listing${b.numbered ? " numbered" : ""}"><code>${rows.join("")}</code></pre>`;
}

/** `spans` given in UTF-8 byte offsets into `text` (as the editor counts),
 * in string indices. */
export function spansFromBytes<T extends { start: number; end: number }>(text: string, spans: T[]): T[] {
  const marks = [...new Set(spans.flatMap((x) => [x.start, x.end]))].sort((a, b) => a - b);
  const index = new Map<number, number>();
  let byte = 0;
  let k = 0;
  let m = 0;
  while (m < marks.length) {
    if (marks[m] <= byte) {
      index.set(marks[m++], k);
      continue;
    }
    if (k >= text.length) break;
    const c = text.codePointAt(k)!;
    byte += c < 0x80 ? 1 : c < 0x800 ? 2 : c < 0x10000 ? 3 : 4;
    k += c >= 0x10000 ? 2 : 1;
  }
  return spans.map((x) => ({ ...x, start: index.get(x.start) ?? text.length, end: index.get(x.end) ?? text.length }));
}

/** The 16 colors a terminal names, as most draw them: six hex digits each. */
const ANSI_16 = [
  "000000", "CD3131", "0DBC79", "E5E510", "2472C8", "BC3FBC", "11A8CD", "E5E5E5",
  "666666", "F14C4C", "23D18B", "F5F543", "3B8EEA", "D670D6", "29B8DB", "FFFFFF",
];

/** Color `n` of a terminal's 256, its first 16 being `ansi16`, as six hex
 * digits. */
function ansi256(n: number, ansi16: string[]): string {
  if (n < 16) return ansi16[n];
  const hex = (v: number) => v.toString(16).padStart(2, "0");
  if (n >= 232) return hex(8 + 10 * (n - 232)).repeat(3).toUpperCase();
  const steps = [0, 95, 135, 175, 215, 255];
  const k = n - 16;
  return [Math.floor(k / 36), Math.floor(k / 6) % 6, k % 6].map((i) => hex(steps[i])).join("").toUpperCase();
}

/** A terminal's text, its escape sequences read: the text as it shows, and
 * the runs its SGR codes color (the foreground, bold, italic), the 16 colors
 * they name being `ansi16`. Other sequences (cursor moves, titles) and
 * control characters are dropped. */
export function ansiListing(text: string, ansi16: string[] = ANSI_16): { source: string; spans: ListingSpan[] } {
  let source = "";
  const spans: ListingSpan[] = [];
  let color: string | null = null;
  let bold = false;
  let italic = false;
  let from = 0;
  const close = () => {
    if ((color || bold || italic) && source.length > from) {
      spans.push({ start: from, end: source.length, color: color ?? "", ...(bold ? { bold } : {}), ...(italic ? { italic } : {}) });
    }
    from = source.length;
  };
  // CSI … final byte, OSC … BEL or ST, or another two-byte escape.
  const re = /\x1b(?:\[([0-9;:?]*)([@-~])|\][^\x07\x1b]*(?:\x07|\x1b\\)?|[@-Z\\-_])|[\x00-\x08\x0b-\x1f\x7f]/g;
  let at = 0;
  for (let m = re.exec(text); m !== null; m = re.exec(text)) {
    source += text.slice(at, m.index);
    at = re.lastIndex;
    if (m[2] !== "m") continue;
    close();
    const codes = (m[1] === "" ? "0" : m[1]).split(/[;:]/).map((c) => parseInt(c, 10) || 0);
    for (let i = 0; i < codes.length; i++) {
      const c = codes[i];
      if (c === 0) [color, bold, italic] = [null, false, false];
      else if (c === 1) bold = true;
      else if (c === 3) italic = true;
      else if (c === 22) bold = false;
      else if (c === 23) italic = false;
      else if (c >= 30 && c <= 37) color = ansi16[c - 30];
      else if (c >= 90 && c <= 97) color = ansi16[c - 90 + 8];
      else if (c === 39) color = null;
      else if ((c === 38 || c === 48) && codes[i + 1] === 5) {
        if (c === 38) color = ansi256(Math.min(255, codes[i + 2] ?? 0), ansi16);
        i += 2;
      } else if ((c === 38 || c === 48) && codes[i + 1] === 2) {
        const rgb = codes.slice(i + 2, i + 5).map((v) => Math.min(255, v).toString(16).padStart(2, "0")).join("");
        if (c === 38) color = rgb.toUpperCase();
        i += 4;
      }
    }
  }
  source += text.slice(at);
  close();
  // A run that is only bold or italic keeps the page's color.
  return { source, spans };
}

/** `fg` (six hex digits) darkened or lightened, its hue kept, until it reads
 * on `bg` (contrast at least `min`): a dark theme's pale syntax colors on
 * white paper. */
export function readableOn(fg: string, bg: string, min = 4.5): string {
  const rgb = (h: string) => [0, 2, 4].map((i) => parseInt(h.slice(i, i + 2), 16));
  const lum = (c: number[]) => {
    const [r, g, b] = c.map((v) => {
      const x = v / 255;
      return x <= 0.03928 ? x / 12.92 : Math.pow((x + 0.055) / 1.055, 2.4);
    });
    return 0.2126 * r + 0.7152 * g + 0.0722 * b;
  };
  const contrast = (a: number[], b: number[]) => {
    const [x, y] = [lum(a), lum(b)].sort((p, q) => q - p);
    return (x + 0.05) / (y + 0.05);
  };
  const back = rgb(bg);
  const toward = lum(back) > 0.5 ? 0 : 255;
  let c = rgb(fg);
  for (let i = 0; i < 40 && contrast(c, back) < min; i++) c = c.map((v) => Math.round(v + (toward - v) * 0.08));
  return c.map((v) => v.toString(16).padStart(2, "0")).join("").toUpperCase();
}

/** What both styles share. */
const PAGE_CSS = `html { background: var(--bg); -webkit-print-color-adjust: exact; print-color-adjust: exact; }
body { margin: 0; background: var(--bg); color: var(--fg); font-size: var(--size); }
a { color: var(--link); text-decoration: none; } a:hover { text-decoration: underline; }
img { max-width: 100%; height: auto; }
img.math { vertical-align: middle; }
figure { margin-left: 0; margin-right: 0; }
figcaption { margin-top: 0.45em; font-size: 0.88em; font-style: italic; color: var(--muted); }
sup.note-ref { font-size: 0.7em; line-height: 0; }
sup.note-ref a, a.note-back { border-bottom: 0; text-decoration: none; }
section.notes { font-size: 0.85em; margin-top: 2.5em; }
section.notes::before { content: ""; display: block; width: 30%; margin-bottom: 1em; border-top: 0.55pt solid var(--line); }
section.notes li > p { margin: 0 0 0.4em; text-indent: 0; }
/* Code reads left to right on any page, kept apart from the text around it. */
code, pre, kbd, samp { direction: ltr; unicode-bidi: isolate; }
@page { margin: 18mm 16mm; }
@media print {
  main { max-width: none; padding: 0; }
  pre, figure, table, img, .math.display, blockquote { break-inside: avoid; }
  h1, h2, h3, h4, h5, h6 { break-after: avoid; }
}`;

/** A page in a script whose letters join (Arabic): a drop capital, a
 * small-capital first line or spaced letters would break a word's letters
 * apart, so a design's are undone. */
const JOINED_CSS = `*::first-letter { float: none !important; font: inherit !important; color: inherit !important;
  padding: 0 !important; margin: 0 !important; }
*::first-line { font-variant: normal !important; letter-spacing: normal !important; }
* { letter-spacing: normal !important; }`;

/** The compose view's page: one monospace face at one size, a row a line,
 * a blank row between blocks, and the compose width. */
const TERMINAL_CSS = `body { font-family: var(--code); line-height: 1.3; }
main { width: var(--columns); max-width: 100%; margin: 0 auto; padding: 1.3em 2ch 2.6em; }
h1, h2, h3, h4, h5, h6, p, ul, ol, blockquote, pre, table, figure, .math.display, .rule { font-size: 1em; margin: 0 0 1.3em; }
h1, h2, h3, h4, h5, h6 { font-weight: bold; }
h1 { color: var(--h1); } h2 { color: var(--h2); } h3 { color: var(--h3); } h4 { color: var(--h4); font-style: italic; }
h5 { color: var(--h5); font-style: italic; } h6 { color: var(--h6); font-style: italic; font-weight: normal; }
main > :first-child { margin-top: 0; }
code, pre { font-family: inherit; font-size: 1em; }
:not(pre) > code { background: var(--shade2); }
pre { margin: 0 0 1.3em; padding: 0; line-height: 1.15; white-space: pre; overflow-x: auto; }
.rail { color: var(--fg); }
pre.drawing { padding: 0; }
.rule { color: var(--line); white-space: pre; overflow: hidden; }
a { text-decoration: underline; }
blockquote { margin-left: 0; padding-left: 2ch; position: relative; }
blockquote::before { content: ""; position: absolute; left: 0; top: 0; bottom: 0; border-left: 0.5ch solid var(--muted); }
ul, ol { list-style: none; padding-left: 0; }
li { position: relative; padding-left: 2ch; }
ul.loose > li, ol.loose > li { margin-bottom: 1.3em; }
ul > li::before { content: "•"; position: absolute; left: 0; }
ol { counter-reset: item; } ol > li { counter-increment: item; padding-left: 3ch; }
ol > li::before { content: counter(item) "."; position: absolute; left: 0; }
ul > li.task::before { content: ""; } ul > li.task { padding-left: 0; }
li > p, li > ul, li > ol, li > pre { margin: 0; } li > ul, li > ol { margin-top: 0; }
figure.drawing { text-align: left; } .math.display { text-align: left; }
table { border-collapse: collapse; }
header.title-block { margin: 0 0 1.3em; }
header.title-block h1, header.title-block p { margin: 0; }
header.title-block .rule { margin: 0.65em 0 0; }
header.title-block .subtitle { font-style: italic; }
header.title-block .author, header.title-block .date { color: var(--muted); }
@media print { body { font-size: var(--printsize); } main { width: var(--columns); } }`;
