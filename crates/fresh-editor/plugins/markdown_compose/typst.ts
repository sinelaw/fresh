/**
 * Typst's markup reads much as Markdown's does — `=` headings, `-` and `+`
 * items, `*strong*`, `_emphasis_`, `` `raw` ``, ```` ```lang ```` blocks,
 * `$math$` — and compose lays it out the same way. What has no Markdown
 * counterpart is code: a line can be a statement (`#set text(…)`,
 * `#let x = …`) or a call whose arguments run over several lines
 * (`#figure(` … `)`), and neither is prose. Such lines are shown as
 * written (`asWritten`), and a call that draws something — a figure, a
 * table, a shape — and a formula on lines of its own are drawn by the
 * `typst` compiler in their place, as a picture (`drawnBlocks`), when it is
 * installed. The editor says which lines are inside a multi-line call or
 * formula (`line.block`); without that answer those lines read as prose.
 */

import { byteLength } from "../lib/text.ts";
import {
  readTypstDocument, shiftTypstNumbered, TYPST_CALL_END, TYPST_CALL_LINE, TYPST_DRAWN_CALLS, TYPST_RULE,
  TYPST_UNDRAWN_CALLS, typstBlockComment, typstCodeLine, typstCountersBefore, typstDisplayMathLine, typstHardBreak,
  typstDrawnLanguages, typstHeading, typstImageLine, typstNumberingShape, typstPrelude, type TypstNumbered,
} from "../lib/typst.ts";
import {
  charToByte, DOC_NS, expandListIndent, getFenceLanguage, isCodeRegion, lineText, overlapsAny, sourceColumns,
} from "./lines.ts";
import type { Dialect, DialectDocuments, InlineSpan, LineInfoLike, ListLineInfo, ParsedBlock } from "./types.ts";

/** What the Typst dialect asks of the compose plugin. */
export interface TypstHost {
  /** Whether a buffer is composed in some split: only then is it read. */
  isComposing(bufferId: number): boolean;
  /** Whether a buffer is read as Typst. */
  isTypst(bufferId: number): boolean;
  /** The most of a buffer read whole; a larger one has no prelude. */
  byteLimit(): number;
  /** The file an image's target names, for a document line. */
  imageFilePath(bufferId: number, target: string): string | null;
  /** The same, when files are local (and so can be watched). */
  localImagePath(bufferId: number, target: string): string | null;
  /** Redraw the buffer when the image file changes. */
  followImage(bufferId: number, path: string): void;
}

/** A raw block's delimiter: backticks only (`~~~` is three non-breaking
 * spaces in Typst). */
const TYPST_FENCE = /^\s*`{3,}/;

/** The Typst dialect, with what it reads of each buffer kept for `host`'s
 * buffers. */
export function createTypstDialect(host: TypstHost): Dialect {
  const documents = typstDocuments(host);
  return {
    name: "typst",
    matches: (path) => path.endsWith(".typ"),
    heading: (text) => typstHeading(text),
    headingLevel: (text) => typstHeading(text)?.[2] ?? 0,
    fence: TYPST_FENCE,
    // Besides a raw block's backticks: a call's brackets, a formula's `$`, a
    // comment's `/*`.
    structureChars: /[`$()[\]{}]|\/\*|\*\//,
    documentHeadings: (text) => readTypstDocument(text).headings,
    documents,
    listItem: (text, measure) => typstListItem(text, measure),
    quoteRun: () => null,
    inlineSpans: (text) => typstInlineSpans(text),
    isThematicBreak: (trimmed) => TYPST_RULE.test(trimmed),
    isRuleLine: (text) => TYPST_RULE.test(text.trim()),
    imageLine: (trimmed) => typstImageLine(trimmed),
    isTableRow: () => false,
    endsWithHardBreak: (text) => typstHardBreak(text) !== null,
    verbatimStates: (lines) => typstVerbatimStates(lines),
    singleLineDisplayMath: () => null,
    displayMathBlocks: () => [],
    displayMathEdges: () => ["", ""],
    drawnBlocks: (lines) => typstDrawnBlocks(lines),
    asWritten: (line, verbatim) => verbatim === true && !isCodeRegion(line.region),
    prelude: (bufferId, at) => documents.prelude(bufferId, at),
    parseBlocks: (text) => typstParseBlocks(text),
    declareLine: (bufferId, line, verbatim) => typstDeclareLine(host, bufferId, line, verbatim),
  };
}

/** A list item: `-` (bulleted), `+` or `1.` (numbered), `/ Term:` (a term). */
function typstListItem(text: string, measure: number): ListLineInfo | null {
  const m = /^(\s*)(-|\+|\d+\.)([ \t]+)(?=\S)/.exec(text) ?? /^(\s*)(\/)([ \t]+)(?=[^:\n]*:)/.exec(text);
  if (!m) return null;
  const sourceIndent = m[1].length;
  return {
    sourceIndent,
    renderedIndent: expandListIndent(sourceIndent, measure),
    // A term's `/` is drawn as a bullet too, its term in bold (see
    // `typstInlineSpans`); `+` keeps its sign, Typst numbering it in print.
    bullet: m[2] === "-" || m[2] === "/" ? m[2] : null,
    markerLen: m[2].length + m[3].length,
  };
}

/** The inline markup of a line of Typst. */
function typstInlineSpans(text: string): InlineSpan[] {
  const spans: InlineSpan[] = [];
  // Text no later rule reads: raw text, math, comments, link targets.
  const taken: Array<[number, number]> = [];
  // Characters a span's conceal already covers, so no two conceal the same.
  const concealed: Array<[number, number]> = [];
  let m: RegExpExecArray | null;
  const hide = (start: number, end: number, replacement: string | null = null) => {
    concealed.push([start, end]);
    return { start, end, replacement };
  };
  const free = (start: number, end: number) => !overlapsAny(taken, start, end) && !overlapsAny(concealed, start, end);
  /** Whether the character at `i` is escaped by a backslash. */
  const escaped = (i: number) => {
    let n = 0;
    for (let k = i - 1; k >= 0 && text[k] === "\\"; k--) n++;
    return n % 2 === 1;
  };

  // Raw text: `code`, ```code```; two backticks alone are an empty raw, not
  // a delimiter (``x`` is two empty raws around x).
  const rawRe = /(?<!`)``(?!`)|(`)([^`]+)`|(`{3,})([\s\S]+?)\3(?!`)/g;
  while ((m = rawRe.exec(text)) !== null) {
    const ms = m.index;
    const me = ms + m[0].length;
    if (escaped(ms)) continue;
    const d = m[1] !== undefined ? 1 : m[3] !== undefined ? m[3].length : 1;
    taken.push([ms, me]);
    spans.push({
      type: "code", matchStart: ms, matchEnd: me, contentStart: ms + d, contentEnd: me - d,
      concealRanges: [hide(ms, ms + d), hide(me - d, me)],
    });
  }

  // Comments: hidden. `//` starts one where it starts a word (a link's
  // `https://` does not).
  const blockCommentRe = /\/\*[\s\S]*?\*\//g;
  while ((m = blockCommentRe.exec(text)) !== null) {
    const ms = m.index;
    const me = ms + m[0].length;
    if (!free(ms, me)) continue;
    taken.push([ms, me]);
    spans.push({ type: "entity", matchStart: ms, matchEnd: me, contentStart: ms, contentEnd: me, concealRanges: [hide(ms, me)] });
  }
  const lineCommentRe = /(^|[ \t]+)\/\/[^\r\n]*/g;
  while ((m = lineCommentRe.exec(text)) !== null) {
    const ms = m.index;
    const me = ms + m[0].length;
    if (!free(ms + m[1].length, me)) continue;
    taken.push([ms, me]);
    spans.push({ type: "entity", matchStart: ms, matchEnd: me, contentStart: ms, contentEnd: me, concealRanges: [hide(ms, me)] });
    break;
  }

  // Math: `$x^2$`. Its dollars are hidden and its text styled as math; no
  // program draws it here, so it reads as written.
  const dollars: number[] = [];
  for (let i = 0; i < text.length; i++) {
    if (text[i] === "$" && !escaped(i) && !overlapsAny(taken, i, i + 1)) dollars.push(i);
  }
  for (let k = 0; k + 1 < dollars.length; k += 2) {
    const ms = dollars[k];
    const me = dollars[k + 1] + 1;
    taken.push([ms, me]);
    spans.push({
      type: "math", matchStart: ms, matchEnd: me, contentStart: ms + 1, contentEnd: me - 1,
      concealRanges: [hide(ms, ms + 1), hide(me - 1, me)],
    });
  }

  // Links: `#link("url")[text]` shows its text, `#link("url")` its address.
  const linkRe = /#link\(\s*"([^"]*)"\s*\)(?:\[([^\]]*)\])?/g;
  while ((m = linkRe.exec(text)) !== null) {
    const ms = m.index;
    const me = ms + m[0].length;
    if (!free(ms, me)) continue;
    const url = m[1];
    if (m[2] !== undefined) {
      const cs = me - 1 - m[2].length;
      spans.push({
        type: "link", matchStart: ms, matchEnd: me, contentStart: cs, contentEnd: me - 1, linkUrl: url,
        concealRanges: [hide(ms, cs), hide(me - 1, me)],
      });
    } else {
      const cs = text.indexOf('"', ms) + 1;
      spans.push({
        type: "link", matchStart: ms, matchEnd: me, contentStart: cs, contentEnd: cs + url.length, linkUrl: url,
        concealRanges: [hide(ms, cs), hide(cs + url.length, me)],
      });
    }
    taken.push([ms, me]);
  }
  const urlRe = /https?:\/\/[^\s<>"()\[\]]+/g;
  while ((m = urlRe.exec(text)) !== null) {
    const ms = m.index;
    const me = ms + m[0].length;
    if (!free(ms, me)) continue;
    taken.push([ms, me]);
    spans.push({ type: "link", matchStart: ms, matchEnd: me, contentStart: ms, contentEnd: me, linkUrl: m[0], concealRanges: [] });
  }

  // Emphasis by function: `#strong[…]`, `#emph[…]`, `#strike[…]`.
  const funcRe = /#(strong|emph|strike)\[([^\]\n]*)\]/g;
  while ((m = funcRe.exec(text)) !== null) {
    const ms = m.index;
    const me = ms + m[0].length;
    if (!free(ms, me)) continue;
    const cs = ms + m[1].length + 2;
    const type = m[1] === "strong" ? "bold" : m[1] === "emph" ? "italic" : "strikethrough";
    spans.push({ type, matchStart: ms, matchEnd: me, contentStart: cs, contentEnd: me - 1, concealRanges: [hide(ms, cs), hide(me - 1, me)] });
  }

  // Strong `*…*` and emphasis `_…_`: a delimiter not inside a word, with
  // text right inside it.
  for (const [ch, type] of [["*", "bold"], ["_", "italic"]] as const) {
    const c = ch === "*" ? "\\*" : "_";
    // The closer is not escaped: in `*a\* b*` the strong runs to the end.
    const re = new RegExp(String.raw`(?<![A-Za-z0-9\\])${c}(?=\S)((?:\\.|[^\\])*?(?:\\.|[^\s\\]))${c}(?![A-Za-z0-9])`, "g");
    while ((m = re.exec(text)) !== null) {
      const ms = m.index;
      const me = ms + m[0].length;
      if (overlapsAny(taken, ms, ms + 1) || overlapsAny(taken, me - 1, me)) continue;
      if (overlapsAny(concealed, ms, ms + 1) || overlapsAny(concealed, me - 1, me)) continue;
      spans.push({ type, matchStart: ms, matchEnd: me, contentStart: ms + 1, contentEnd: me - 1, concealRanges: [hide(ms, ms + 1), hide(me - 1, me)] });
    }
  }

  // A term's name (`/ Term: …`), in bold.
  const term = /^(\s*\/[ \t]+)([^:\n]*):/.exec(text);
  if (term) {
    const cs = term[1].length;
    const ce = cs + term[2].length;
    spans.push({ type: "bold", matchStart: cs, matchEnd: ce, contentStart: cs, contentEnd: ce, concealRanges: [] });
  }

  // Labels (`<intro>`) are hidden; a reference (`@intro`) reads as a link.
  const labelRe = /<[A-Za-z_][\w\-:.]*>/g;
  while ((m = labelRe.exec(text)) !== null) {
    const ms = m.index;
    const me = ms + m[0].length;
    if (!free(ms, me)) continue;
    spans.push({ type: "entity", matchStart: ms, matchEnd: me, contentStart: ms, contentEnd: me, concealRanges: [hide(ms, me)] });
  }
  const refRe = /(?<![\w@])@[A-Za-z_][\w\-:.]*[\w]/g;
  while ((m = refRe.exec(text)) !== null) {
    const ms = m.index;
    const me = ms + m[0].length;
    if (!free(ms, me)) continue;
    spans.push({ type: "link", matchStart: ms, matchEnd: me, contentStart: ms, contentEnd: me, concealRanges: [] });
  }

  // Escapes: `\*` shows `*`; a `\` ending the line is a line break, hidden.
  for (let i = 0; i < text.length; i++) {
    if (text[i] !== "\\" || escaped(i) || !free(i, i + 1)) continue;
    const next = text[i + 1];
    if (next === undefined || /\s/.test(next)) {
      spans.push({ type: "entity", matchStart: i, matchEnd: i + 1, contentStart: i, contentEnd: i + 1, concealRanges: [hide(i, i + 1)] });
    } else if (/[\\\/\[\]{}#*_=~`$<>@.+-]/.test(next)) {
      spans.push({ type: "entity", matchStart: i, matchEnd: i + 2, contentStart: i + 1, contentEnd: i + 2, concealRanges: [hide(i, i + 1)] });
      taken.push([i, i + 2]);
      i++;
    }
  }

  // Typography: dashes, an ellipsis, a non-breaking space.
  const punctRe = /---|--|\.\.\.|~/g;
  while ((m = punctRe.exec(text)) !== null) {
    const ms = m.index;
    const me = ms + m[0].length;
    if (!free(ms, me) || escaped(ms)) continue;
    // A list item's `-` marker, or a rule of dashes, is not a dash.
    if (m[0] !== "~" && /^\s*-*$/.test(text.slice(0, ms))) continue;
    const replacement = m[0] === "---" ? "—" : m[0] === "--" ? "–" : m[0] === "..." ? "…" : " ";
    spans.push({ type: "entity", matchStart: ms, matchEnd: me, contentStart: ms, contentEnd: me, concealRanges: [hide(ms, me, replacement)] });
  }

  return spans;
}

/** Each line of a batch: verbatim (`true`) — in a raw block, a multi-line
 * call or formula, a block comment, or a code line — prose (`false`), or not
 * known (`null`, a raw-block delimiter the editor did not classify). */
function typstVerbatimStates(lines: LineInfoLike[]): Array<boolean | null> {
  const out: Array<boolean | null> = [];
  // As `markdownVerbatimStates`: with no fence in sight, none is open; a gap
  // in the batch, or a fence the editor did not classify, leaves it unknown.
  const noFenceInSight = !lines.some((l) => isCodeRegion(l.region) || TYPST_FENCE.test(lineText(l)));
  let inFence: boolean | null = noFenceInSight ? false : null;
  let inComment = false;
  let prev = -2;
  for (const line of lines) {
    if (line.line_number !== prev + 1) {
      inFence = noFenceInSight || line.line_number === 0 ? false : null;
      inComment = false;
    }
    prev = line.line_number;
    const trimmed = lineText(line).trim();
    if (isCodeRegion(line.region)) {
      inFence = line.region !== "close";
      out.push(true);
      continue;
    }
    if (TYPST_FENCE.test(trimmed)) {
      // With no seed, a language name is what tells an opener from a closer.
      if (inFence === null && !/^`{3,}\S/.test(trimmed)) { out.push(null); continue; }
      inFence = !inFence;
      out.push(true);
      continue;
    }
    if (inFence === true) { out.push(true); continue; }
    let commented: boolean;
    [commented, inComment] = typstBlockComment(trimmed, inComment);
    if (commented) { out.push(true); continue; }
    if (line.block !== undefined) { out.push(true); continue; }
    if (trimmed !== "" && (typstCodeLine(trimmed) || typstDisplayMathLine(trimmed))) { out.push(true); continue; }
    out.push(inFence === null ? null : false);
  }
  return out;
}

/** Typst's blocks a program draws: formulas on lines of their own, and calls
 * that make a picture (a figure, a table, a shape), over one line or more. */
function typstDrawnBlocks(lines: LineInfoLike[]): Array<{ open: number; close: number; lang: string; source: string }> {
  const out: Array<{ open: number; close: number; lang: string; source: string }> = [];
  const textOf = (a: number, b: number) => lines.slice(a, b + 1).map(lineText).join("\n");
  let open = -1;
  let inComment = false;
  for (let i = 0; i < lines.length; i++) {
    const line = lines[i];
    const trimmed = lineText(line).trim();
    // Nothing commented out is drawn (the editor keeps no block open in a
    // comment, so only lines of their own need the check).
    if (i > 0 && line.line_number !== lines[i - 1].line_number + 1) inComment = false;
    let commented: boolean;
    [commented, inComment] = isCodeRegion(line.region) ? [false, inComment] : typstBlockComment(trimmed, inComment);
    if (commented) { open = -1; continue; }
    const block = line.block;
    if (block !== undefined) {
      if (block.role === "open") open = i;
      else if (open >= 0 && lines[i].line_number !== lines[i - 1].line_number + 1) open = -1;
      if (block.role !== "close" || open < 0) continue;
      const head = lineText(lines[open]).trim();
      const from = open;
      open = -1;
      if (block.kind === "math") {
        if (head.startsWith("$") && trimmed.endsWith("$")) {
          out.push({ open: from, close: i, lang: "typst-math", source: textOf(from, i) });
        }
        continue;
      }
      const call = /^#([A-Za-z_][\w.-]*)\(/.exec(head);
      if (call && !TYPST_UNDRAWN_CALLS.has(call[1]) && TYPST_CALL_END.test(trimmed)) {
        out.push({ open: from, close: i, lang: "typst", source: textOf(from, i) });
      }
      continue;
    }
    open = -1;
    if (isCodeRegion(line.region)) continue;
    if (typstDisplayMathLine(trimmed)) {
      out.push({ open: i, close: i, lang: "typst-math", source: lineText(line) });
      continue;
    }
    const call = TYPST_CALL_LINE.exec(trimmed);
    if (call && TYPST_DRAWN_CALLS.has(call[1]) && !TYPST_RULE.test(trimmed)) {
      out.push({ open: i, close: i, lang: "typst", source: lineText(line) });
    }
  }
  return out;
}

/** The structure of a flow block's head line, for its wrapping. */
function typstParseBlocks(text: string): ParsedBlock[] {
  const trimmed = text.trim();
  const leadingIndent = text.length - text.trimStart().length;
  const base = {
    startByte: 0, endByte: text.length, leadingIndent, marker: "", markerStartByte: leadingIndent,
    contentStartByte: leadingIndent, content: trimmed, hangingIndent: leadingIndent, forceHardBreak: true,
  };
  if (trimmed === "") return [{ ...base, type: "empty" }];
  const heading = typstHeading(text);
  if (heading) return [{ ...base, type: "heading", headingLevel: heading[2] }];
  if (typstImageLine(trimmed)) return [{ ...base, type: "image" }];
  if (TYPST_RULE.test(trimmed)) return [{ ...base, type: "hr" }];
  const item = typstListItem(text, 0);
  if (item) {
    const marker = text.slice(item.sourceIndent, item.sourceIndent + item.markerLen);
    return [{
      ...base, type: item.bullet !== null ? "list-item" : "ordered-list", marker,
      contentStartByte: item.sourceIndent + item.markerLen, hangingIndent: item.sourceIndent + item.markerLen,
    }];
  }
  return [{ ...base, type: "paragraph", forceHardBreak: typstHardBreak(text) !== null }];
}

/** A Typst line's place in the document's structure (see `markdownDeclareLine`). */
function typstDeclareLine(host: TypstHost, bufferId: number, line: LineInfoLike, verbatim: boolean | null): void {
  const editor = getEditor();
  const s = line.byte_start;
  editor.clearDocumentLinesInRange(bufferId, DOC_NS, s, Math.max(line.byte_end, s + 1));
  const t = lineText(line);
  const at = (i: number) => charToByte(t, i, s);
  const end = at(t.length);
  const declare = (d: DocumentLine) => { editor.addDocumentLine(bufferId, DOC_NS, s, d); };
  const whole: DocumentMarkup[] = end > s ? [{ start: s, end }] : [];
  const span = (a: number, b: number): DocumentMarkup[] => (b > a ? [{ start: at(a), end: at(b) }] : []);
  const inline = (): DocumentMarkup[] =>
    typstInlineSpans(t).flatMap((sp) => sp.concealRanges.map((r) => (
      r.replacement !== null
        ? { start: at(r.start), end: at(r.end), text: r.replacement }
        : { start: at(r.start), end: at(r.end) }
    )));
  const hardBreak = (): DocumentMarkup[] => {
    const from = typstHardBreak(t);
    if (from === null || !line.content.endsWith("\n")) return [];
    const nl = charToByte(line.content, line.content.length - 1, s);
    return [...span(from, t.length), { start: end, end: nl + 1, text: "\n" }];
  };

  if (isCodeRegion(line.region)) {
    if (line.region === "open") declare({ kind: "code", lang: getFenceLanguage(t), markup: whole });
    else declare({ kind: "code", continues: true, markup: line.region === "close" ? whole : [] });
    return;
  }
  if (verbatim === true) { declare({ kind: "code", continues: true }); return; }
  if (t.trim() === "") return;
  if (TYPST_RULE.test(t.trim())) { declare({ kind: "rule", markup: whole }); return; }
  const image = typstImageLine(t.trim());
  if (image) {
    const src = host.imageFilePath(bufferId, image[1]);
    const local = host.localImagePath(bufferId, image[1]);
    if (local !== null) host.followImage(bufferId, local);
    const named: DocumentMarkup[] = end > s ? [{ start: s, end, text: `Image: ${image[0]} — ${image[1]}` }] : [];
    declare({ kind: "image", alt: image[0], ...(src === null ? {} : { src }), markup: named });
    return;
  }
  const heading = typstHeading(t);
  if (heading) {
    const [indent, markerLen, level] = heading;
    declare({ kind: "heading", level: Math.min(level, 6), markup: [...span(0, indent + markerLen), ...inline()] });
    return;
  }
  const item = typstListItem(t, 0);
  if (item) {
    const markEnd = item.sourceIndent + item.markerLen;
    const marker = item.bullet !== null ? "•" : t.slice(item.sourceIndent, markEnd).trim();
    declare({
      kind: "item", indent: sourceColumns(t.slice(0, markEnd)), marker,
      markup: [...span(0, markEnd), ...inline(), ...hardBreak()],
    });
    return;
  }
  const lead = t.length - t.trimStart().length;
  declare({ kind: "paragraph", continues: true, markup: [...span(0, lead), ...inline(), ...hardBreak()] });
}

// ---------------------------------------------------------------------------
// The whole document, read between batches
// ---------------------------------------------------------------------------

/** How long typing must pause before a buffer is read again. */
const TYPST_READ_SETTLE_MS = 400;

/** What is read of a Typst buffer's whole text: its definitions, a prelude
 * for a program drawing one of its blocks, which sees that block alone; and
 * what it numbers, so a drawing is numbered as the document does. The
 * decoration pass cannot read it (it sees one batch, and must not wait), so
 * it is read when compose turns on and after each edit, and the lines are
 * redrawn when it changes. */
function typstDocuments(host: TypstHost): DialectDocuments & { prelude(bufferId: number, at?: number): string } {
  const preludes = new Map<number, string>();
  const numberings = new Map<number, TypstNumbered[]>();
  const drawn = new Map<number, string>();
  // One read at a time per buffer; one asked for while a read runs is made
  // when it ends, or an edit that settled during the read is missed.
  const pending = new Set<number>();
  const rerun = new Set<number>();
  const edits = new Map<number, number>();
  const forget = (bufferId: number) => {
    preludes.delete(bufferId);
    numberings.delete(bufferId);
    drawn.delete(bufferId);
  };

  async function refresh(bufferId: number): Promise<void> {
    if (!host.isTypst(bufferId)) return;
    if (pending.has(bufferId)) {
      rerun.add(bufferId);
      return;
    }
    pending.add(bufferId);
    const editor = getEditor();
    try {
      const limit = host.byteLimit();
      const text = await editor.getBufferText(bufferId, 0, limit + 1);
      // Closed, or no longer composed, while the read ran: nothing to keep
      // (a later batch asks again).
      if (!editor.getBufferInfo(bufferId) || !host.isComposing(bufferId)) {
        forget(bufferId);
        return;
      }
      // Too large to read whole: no prelude, as for a document with none,
      // and nothing numbered.
      const whole = byteLength(text) <= limit;
      const prelude = whole ? typstPrelude(text) : "";
      const numbered = whole ? readTypstDocument(text).numbered : [];
      const renumbered = typstNumberingShape(numberings.get(bufferId) ?? []) !== typstNumberingShape(numbered);
      numberings.set(bufferId, numbered);
      const languages = typstDrawnLanguages(text).join(" ");
      const redrawn = drawn.get(bufferId) !== languages;
      drawn.set(bufferId, languages);
      if (!preludes.has(bufferId) || preludes.get(bufferId) !== prelude || renumbered || redrawn) {
        preludes.set(bufferId, prelude);
        editor.refreshLines(bufferId);
      }
    } catch (e) {
      editor.debug(`Typst document not read for buffer ${bufferId}: ${e}`);
    } finally {
      pending.delete(bufferId);
      if (rerun.delete(bufferId)) void refresh(bufferId);
    }
  }

  return {
    known: (bufferId) => preludes.has(bufferId),
    drawnLanguages: (bufferId) => (drawn.get(bufferId) ?? "").split(" ").filter((l) => l !== ""),
    refresh,
    async afterEdit(bufferId) {
      if (!preludes.has(bufferId)) return;
      // Not composed any more: drop it rather than keep reading the buffer.
      if (!host.isComposing(bufferId)) {
        forget(bufferId);
        return;
      }
      const edit = (edits.get(bufferId) ?? 0) + 1;
      edits.set(bufferId, edit);
      await getEditor().delay(TYPST_READ_SETTLE_MS);
      if (edits.get(bufferId) !== edit) return;
      await refresh(bufferId);
    },
    shift(bufferId, start, removed, inserted) {
      const numbered = numberings.get(bufferId);
      if (numbered) numberings.set(bufferId, shiftTypstNumbered(numbered, start, removed, inserted));
    },
    forget(bufferId) {
      forget(bufferId);
      edits.delete(bufferId);
      rerun.delete(bufferId);
    },
    /** The definitions; with `at`, the counters for the block at that byte. */
    prelude(bufferId, at) {
      const base = preludes.get(bufferId) ?? "";
      const counters = at === undefined ? "" : typstCountersBefore(numberings.get(bufferId) ?? [], at);
      return base === "" || counters === "" ? base + counters : `${base}\n${counters}`;
    },
  };
}
