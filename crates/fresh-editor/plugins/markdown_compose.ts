/// <reference path="./lib/fresh.d.ts" />
// Markdown Compose Mode Plugin
// Provides compose mode for Markdown documents with:
// - Soft wrapping at a configurable width
// - Hanging indents for lists and block quotes
// - Centered margins
//
// Syntax highlighting is handled by the TextMate grammar (built-in to the editor)
// This plugin only adds the compose mode layout features.
import { externalImageProgramsOn, fillArgs, type Picture, READ_IN_PROCESS } from "./lib/images.ts";
import { byteLength as utf8Length, wrapToWidth } from "./lib/text.ts";
import {
  charToByte, DOC_NS, expandListIndent, fenceLanguages, getFenceLanguage, isCodeRegion, lineText, sourceColumns,
} from "./markdown_compose/lines.ts";
import { abcMarks, abcTranslation } from "./markdown_compose/abc.ts";
import { createTrustNotice } from "./markdown_compose/trust.ts";
import { installRows, type Needed, programSite } from "./markdown_compose/install.ts";
import { type HostPlatform, hostPlatform, installCommand } from "./markdown_compose/install_methods.ts";
import { createTypstDialect } from "./markdown_compose/typst.ts";
import { type HtmlImage, loneImages, rawHtmlEnd } from "./markdown_compose/html_image.ts";
import {
  type Block, type Drawing, type DrawRequest, drawRequests, formulaLanguages, type FrontMatter, type FrontMatterLine, frontMatterLines, leftAsWritten, frontMatter, type Listing,
  type ListingSpan, ansiListing, terminalExportName, readableOn, spansFromBytes, imageSourcePath, imageSources, parseMarkdown, plainText, pngInfo,
  type PageOptions, readingOrder, renderHtml,
} from "./markdown_compose/export.ts";
import { formulaUnicode, scriptUnicode } from "./markdown_compose/math_text.ts";
import { fontFamilies, hasTypesetter, installedFamilies, typesetPdf, typesetPreview } from "./markdown_compose/typeset_export.ts";
import { fontLinks } from "./markdown_compose/font_links.ts";
import { canDownloadFonts, downloadFont, fontOnFontsource } from "./markdown_compose/font_download.ts";
import { FONTSOURCE_IDS, fontsToOffer, scriptsOf } from "./markdown_compose/font_offer.ts";
import {
  type ExportOptions, type PreviewRoom, openExportDialog, registerExportDialog, showExportFonts, showExportPreview,
  showExportProgress,
} from "./markdown_compose/export_dialog.ts";
import type {
  Dialect, HtmlImageBlock, InlineSpan, LineInfoLike, ListLineInfo, ParsedBlock, QuoteRun, RegionLine, TableLine, TextRange,
} from "./markdown_compose/types.ts";

const editor = getEditor();

// Everything this plugin draws is the composed rendering of one pane, but
// decorations live on the buffer: a pane showing the same buffer as source
// must not draw them. `composeOnly` is the editor's switch for that — every
// conceal, overlay and virtual text below goes through these helpers or
// carries it in its options.
function addComposeConceal(
  bufferId: number, namespace: string, start: number, end: number,
  replacement: string | null,
  activation?: string, scopeStart?: number, scopeEnd?: number,
  replacementOverlays?: VirtualLineTextOverlay[],
): void {
  editor.addConceal(
    bufferId, namespace, start, end, replacement,
    activation ?? null, scopeStart ?? null, scopeEnd ?? null, true,
    replacementOverlays && replacementOverlays.length > 0 ? replacementOverlays : null,
  );
}

function addComposeOverlay(
  bufferId: number, namespace: string, start: number, end: number,
  options: Record<string, unknown>,
): void {
  editor.addOverlay(bufferId, namespace, start, end, { ...options, composeOnly: true });
}


interface MarkdownConfig {
  // Page width for compose mode, as a three-state value:
  //   * `undefined` — the user has not chosen one for this session; resolve it
  //     from the editor config (see `configuredPageWidth`). This is the
  //     startup state, so compose defaults to a readable measure.
  //   * `number`    — an explicit width in columns.
  //   * `null`      — explicitly full viewport width ("None" in the
  //                   Set Compose Width prompt).
  // The `undefined`/`null` distinction is what lets a config-driven default
  // exist without overriding a user who deliberately asked for full width.
  composeWidth: number | null | undefined;
  maxWidth: number;
  hideLineNumbers: boolean;
}

const config: MarkdownConfig = {
  composeWidth: undefined,
  maxWidth: 100,
  hideLineNumbers: true,
};

// Fallback measure when the editor config can't be read at all. Matches the
// editor's own `editor.page_width` default (see `default_page_width` in
// config.rs) so the two never disagree.
const FALLBACK_PAGE_WIDTH = 80;

/** Shape of the bits of the resolved editor config this plugin reads. */
interface PageWidthConfig {
  editor?: { page_width?: number | null };
  languages?: Record<string, { page_width?: number | null } | undefined>;
}

/**
 * The compose width the *config* asks for, in columns, or `null` for the full
 * viewport width.
 *
 * Mirrors the Rust resolution in `buffer_config_resolve::page_view`:
 * `languages.markdown.page_width` wins over the global `editor.page_width`,
 * and a language-level `0` means "unset at this level" (inherit the global)
 * rather than "full width" — the same rule `Config::normalize_zero_sentinels`
 * applies. A global `0`/`null` *does* mean full width, which is how the
 * pre-default behaviour stays reachable.
 */
function configuredPageWidth(): number | null {
  const cfg = editor.getConfig() as PageWidthConfig | null;
  if (!cfg || typeof cfg !== "object") return FALLBACK_PAGE_WIDTH;

  const lang = cfg.languages?.markdown?.page_width;
  if (typeof lang === "number" && lang > 0) return lang;

  const global = cfg.editor?.page_width;
  if (typeof global === "number") return global > 0 ? global : null;
  if (global === null) return null;

  return FALLBACK_PAGE_WIDTH;
}

/**
 * The compose width in effect right now: an explicit session choice if the
 * user made one, else whatever the config resolves to.
 */
function activeComposeWidth(): number | null {
  if (config.composeWidth !== undefined) return config.composeWidth;
  return configuredPageWidth();
}

// When true, compose/preview mode is automatically enabled for all open and
// newly opened markdown buffers.  Toggled by the "Toggle Compose/Preview
// (All Files)" command.  Persisted across sessions via global plugin state.
function getGlobalComposeEnabled(): boolean {
  return (editor.getGlobalState("globalComposeEnabled") as boolean) ?? false;
}
function setGlobalComposeEnabled(value: boolean): void {
  editor.setGlobalState("globalComposeEnabled", value);
}

// Helper: check whether the active split has compose mode for this buffer
function isComposing(bufferId: number): boolean {
  const info = editor.getBufferInfo(bufferId);
  return info != null && info.view_mode === "compose";
}

/**
 * The cursor that decides whether a drawn block (a diagram, display math)
 * shows its source instead: the active pane's, when that pane is a composed
 * view of this buffer; otherwise none. In Source/Compose dual mode the cursor
 * in the source pane is in no composed view, so moving it through a block
 * leaves the compose pane's drawing whole — as its conceals, which follow the
 * compose pane's own cursor, already do.
 */
function composeCursor(bufferId: number): number | null {
  if (editor.getActiveBufferId() !== bufferId || !isComposing(bufferId)) return null;
  return editor.getCursorPosition();
}

/**
 * What the cursors of the pane with the keyboard are on, in a block whose
 * text is `bodyLines`, for a picture that shows it (`{selection}`): the
 * block edited in the compose pane, its picture under its code, or in dual
 * mode's source pane, its picture in the compose pane. Each selection, as
 * far as it is in the block; for a cursor with none, the word it is in or
 * just after (text between spaces), or with `byChar` the character it is on
 * or just after (ABC writes a beam of notes as one word). None while another
 * file has the keyboard.
 */
function cursorMarks(bufferId: number, bodyLines: LineInfoLike[], byChar = false): TextRange[] {
  if (bodyLines.length === 0 || editor.getActiveBufferId() !== bufferId) return [];
  const lines = bodyLines.map((l) => ({ start: l.byte_start, chars: [...l.content.replace(/\r?\n$/, "")] }));
  const lineEnd = (i: number) => lines[i].start + utf8Length(lines[i].chars.join(""));
  const bodyStart = lines[0].start;
  const bodyEnd = lineEnd(lines.length - 1);
  // The line and character a byte offset in the block's text is at.
  const at = (byte: number): [number, number] => {
    let i = lines.length - 1;
    while (i > 0 && byte < lines[i].start) i--;
    let b = lines[i].start;
    let c = 0;
    while (c < lines[i].chars.length && b < byte) b += utf8Length(lines[i].chars[c++]);
    return [i, c];
  };
  const isWord = (ch: string | undefined) => ch !== undefined && !/\s/.test(ch);
  const marks: TextRange[] = [];
  for (const cursor of editor.getAllCursors()) {
    const sel = cursor.selection;
    if (sel && sel.end > sel.start) {
      const from = Math.max(sel.start, bodyStart);
      const to = Math.min(sel.end, bodyEnd);
      if (from >= to) continue;
      const [startLine, startChar] = at(from);
      const [endLine, endChar] = at(to);
      marks.push({ startLine, startChar, endLine, endChar });
      continue;
    }
    if (cursor.position < bodyStart || cursor.position > bodyEnd) continue;
    const [line, char] = at(cursor.position);
    const chars = lines[line].chars;
    const k = isWord(chars[char]) ? char : isWord(chars[char - 1]) ? char - 1 : -1;
    if (k < 0) continue;
    if (byChar) {
      marks.push({ startLine: line, startChar: k, endLine: line, endChar: k + 1 });
      continue;
    }
    let start = k;
    while (isWord(chars[start - 1])) start--;
    let end = k + 1;
    while (isWord(chars[end])) end++;
    marks.push({ startLine: line, startChar: start, endLine: line, endChar: end });
  }
  return marks;
}

// Helper: check whether ANY split showing this buffer has compose mode.
// Use this for decoration maintenance (conceals, soft breaks, overlays) since
// decorations live on the buffer and are filtered per-split at render time.
function isComposingInAnySplit(bufferId: number): boolean {
  const info = editor.getBufferInfo(bufferId);
  return info != null && info.is_composing_in_any_split;
}

// =============================================================================
// Table borders: per-line, like conceals (NO stored table model, NO byte state)
// =============================================================================
//
// Table border virtual lines (the `┌─┬─┐` / `├─┼─┤` / `└─┴─┘` frame) are emitted
// PER LINE, in lockstep with the per-line conceal pass, and that is the whole
// design:
//
//   * For every line in a `lines_changed` batch we `clearVirtualLinesInRange`
//     the single byte at that row's start (removing its old frame) and re-add
//     the frame for its role. Role — first / last / source-separator-adjacent —
//     is local: it comes from the row plus its immediate neighbours in the same
//     batch (see the `lines_changed` handler + `emitRowBorders`).
//   * All borders live in ONE namespace (`md-tb`); the clears are byte-range
//     scoped, so adjacent rows and distinct tables never collide.
//   * Column widths are computed per render from the batch's table groups
//     (`computeRowWidths`) and shared by the border and conceal passes, so they
//     always line up. There is no cross-frame width memory.
//
// Why per-line instead of a stored table model: the previous design held each
// table as a core interval marker with a stored row array and rebuilt the whole
// frame from it. But `lines_changed` is fired fire-and-forget to the plugin
// thread, which reads markers off a snapshot the editor mutates concurrently —
// so a batch for edit N could be processed after the marker was shifted for edit
// N+1, leaving the stored rows a few bytes off the event and doubling the
// separators. The fix removes the stored model entirely: positions come only
// from the live event each frame (the conceals are rendered from them, so they
// are always correct), and the marker-backed border virtual lines auto-shift
// between frames, so nothing the plugin persists can desync. Edits need no
// special handling — the affected lines re-fire `lines_changed` and are
// cleared+rebuilt; unaffected rows' borders just ride. See
// docs/internal/MARKDOWN_COMPOSE_TABLE_POSITION_OWNERSHIP.md.



// =============================================================================
// Dialects: the syntax a document is read in
// =============================================================================
//
// Almost everything this plugin does is about laying out a document — flowing
// paragraphs to the measure, framing code, drawing formulas, hiding markup
// under a conceal — and nothing about how that document is written. What is
// written differently from one markup language to the next is a short list:
// what makes a line a heading, a list item or a quote, which inline runs are
// markup, which lines are verbatim (shown as written), where display math
// starts and ends. A `Dialect` is that list for one language, and every pass
// below asks it rather than testing Markdown's syntax itself.
//
// The passes read the dialect of the document they are working on through
// `syntax`, set at the top of each `lines_changed` batch (the only entry point
// that decorates lines) rather than passed down through every helper: one
// batch is one buffer, the pass is synchronous, and a parameter threaded
// through the dozen helpers that read syntax would buy nothing but noise.
// Code that reads a buffer outside that pass (the heading pre-scan, which
// awaits) takes its dialect as an argument instead.



const MARKDOWN_FENCE = /^\s*(?:`{3,}|~{3,})/;

/** A footnote's text: `[^label]: …`. */
const MARKDOWN_NOTE_DEF = /^ {0,3}\[\^[^\]\s]+\]:/;

const MARKDOWN: Dialect = {
  name: "markdown",
  matches: (path) => path.endsWith(".md") || path.endsWith(".markdown"),
  heading: (text) => markdownHeading(text),
  headingLevel: (text) => markdownHeadingLevel(text),
  fence: MARKDOWN_FENCE,
  structureChars: /[`~$]/,
  drawnLanguages: (text) => [...new Set([...fenceLanguages(text, MARKDOWN_FENCE), ...formulaLanguages(text)])],
  listItem: (text, measure) => markdownListItem(text, measure),
  quoteRun: (text) => markdownQuoteRun(text),
  inlineSpans: (text, bufferId) => markdownInlineSpans(text, bufferId),
  isThematicBreak: (trimmed) => /^(-{3,}|\*{3,}|_{3,})$/.test(trimmed),
  isRuleLine: (text) => markdownIsRuleLine(text),
  imageLine: (trimmed) => {
    const m = /^!\[([^\]]*)\]\(([^)]+)\)$/.exec(trimmed);
    return m ? [m[1], m[2]] : null;
  },
  isTableRow: (text) => markdownIsTableRow(text),
  opensBlock: (text) => MARKDOWN_NOTE_DEF.test(text),
  // Two trailing spaces or a trailing backslash: markdown's one line ending
  // that is not read as a space.
  endsWithHardBreak: (text) => /(?:  |\\)$/.test(text),
  verbatimStates: (lines, images) => markdownVerbatimStates(lines, images),
  singleLineDisplayMath: (trimmed) => markdownSingleLineDisplayMath(trimmed),
  displayMathBlocks: (lines) => markdownDisplayMathBlocks(lines),
  displayMathEdges: (openTrimmed, closeTrimmed) => {
    const closer = displayMathOpener(openTrimmed) ?? "$$";
    return [
      openTrimmed.slice(2).trim(),
      closeTrimmed.slice(0, closeTrimmed.length - closer.length).trim(),
    ];
  },
  drawnBlocks: () => [],
  asWritten: () => false,
  prelude: () => "",
  parseBlocks: (text) => markdownParseBlocks(text),
  declareLine: (bufferId, line, verbatim) => markdownDeclareLine(bufferId, line, verbatim),
};


const TYPST: Dialect = createTypstDialect({
  isComposing: (bufferId) => isComposingInAnySplit(bufferId),
  isTypst: (bufferId) => dialectOf(bufferId) === TYPST,
  byteLimit: () => prescanByteLimit(),
  imageFilePath: (bufferId, target) => imageFilePath(bufferId, target),
  localImagePath: (bufferId, target) => localImagePath(bufferId, target),
  followImage: (bufferId, path) => followImage(bufferId, path),
});

const DIALECTS: Dialect[] = [MARKDOWN, TYPST];

// The popup that a document's blocks wait for the folder to be trusted, or
// for programs to be installed (see markdown_compose/trust.ts).
const trustNotice = createTrustNotice({
  dialectOf: (bufferId) => dialectOf(bufferId),
  isComposing: (bufferId) => isComposingInAnySplit(bufferId),
  byteLimit: () => prescanByteLimit(),
  toolsMayRun: (bufferId) => toolsMayRun(bufferId),
  waitingCommand: (bufferId, lang) => {
    const waiting = toolWaitingForTrust(bufferId, lang);
    return waiting ? commandName(waiting.tool.command) : null;
  },
  missingCommands: (bufferId, lang) => missingPrograms(bufferId, lang).filter((p) => !hiddenPrograms().has(p)),
  probe: (langs) => probeLanguages(langs),
  openInstallHelp: (bufferId) => void showInstallHelp(bufferId, true),
  hidePrograms: (programs) => setProgramsHidden(programs, true),
});

/** The dialect files at `path` are written in, or null for none. */
function dialectForPath(path: string): Dialect | null {
  const lower = path.toLowerCase();
  return DIALECTS.find((d) => d.matches(lower)) ?? null;
}

// The dialect each buffer was last seen in, for when the state snapshot
// lags (see the `lines_changed` handler).
const bufferDialects = new Map<number, Dialect>();

/** The dialect a buffer is written in. Any buffer can be composed (the
 * built-in page view composes a `.txt` or an unsaved buffer too), and one
 * that is neither Markdown nor Typst by name is read as Markdown, as it was
 * before there were dialects. */
function dialectOf(bufferId: number): Dialect {
  const info = editor.getBufferInfo(bufferId);
  if (!info) return bufferDialects.get(bufferId) ?? MARKDOWN;
  const d = dialectForPath(info.path) ?? MARKDOWN;
  bufferDialects.set(bufferId, d);
  return d;
}

/** The dialect of the batch being decorated (see above). */
let syntax: Dialect = MARKDOWN;

// The current dialect's rules, under the names the passes call them by.
function atxHeading(content: string): [number, number, number] | null {
  return syntax.heading(content);
}
function headingLevel(content: string): number {
  return syntax.headingLevel(content);
}
function listItemInfo(content: string, measure: number): ListLineInfo | null {
  return syntax.listItem(content, measure);
}
function quoteMarkerRun(lineContent: string): QuoteRun | null {
  return syntax.quoteRun(lineContent);
}
function findInlineSpans(text: string, bufferId: number | null = null): InlineSpan[] {
  return syntax.inlineSpans(text, bufferId);
}
function isRuleLine(text: string): boolean {
  return syntax.isRuleLine(text);
}
function isTableRowContent(content: string): boolean {
  return syntax.isTableRow(content);
}
function verbatimStates(lines: LineInfoLike[], images?: HtmlImageBlock[]): Array<boolean | null> {
  return syntax.verbatimStates(lines, images);
}
function singleLineDisplayMath(trimmed: string): string | null {
  return syntax.singleLineDisplayMath(trimmed);
}
function displayMathBlocks(lines: LineInfoLike[]): Array<[number, number]> {
  return syntax.displayMathBlocks(lines);
}

/** Whether a line reads as a fence delimiter from its own text alone.
 *
 * Only ever used to decide whether an *edit* may have restructured the
 * document (see `fenceEditArmed`) — never to decide how a line renders, which
 * is what `region` is for. It has to be textual precisely because it must also
 * fire for a line that has just STOPPED being a delimiter. */
function looksLikeFence(content: string, d: Dialect = syntax): boolean {
  return d.fence.test(content);
}

// Region membership is the one per-line property an edit can change for lines
// it does not touch: appending a word to a closing ``` (CommonMark forbids an
// info string on a closer) turns every line below it into code. The editor
// re-fires `lines_changed` only for the edited line when the edit doesn't
// change the line count — a structural edit already forces a whole-viewport
// refresh in `event_apply` — so those lines below would keep the frame they
// were last rendered with, disagreeing with the highlighting, which does
// re-converge.
//
// Two narrow triggers force the one extra whole-viewport pass that repairs it,
// between them covering both directions:
//
//   * the edit put a fence character into, or took one out of, the buffer —
//     the only way to create or destroy a delimiter outright
//     (`touchesFenceChars`, checked on the edit itself because the *deleted*
//     text is not visible in any later batch);
//   * the edited line is still delimiter-shaped afterwards — the ``` that just
//     stopped closing because a word was appended to it (`fenceEditArmed`,
//     checked on the batch, since only there is the line's new text known).
//
// Deliberately NOT "the edited line is inside a block": that is true of every
// keystroke while typing code, and would put a whole-viewport refresh behind
// each one. Typing that restructures a block always types a backtick.
//
// The armed flag is disarmed by the batch that acts on it, so the refresh's own
// whole-viewport batch cannot re-arm it.
const fenceEditArmed = new Set<number>();

// Buffers whose last edit was inside a block drawn as a picture: the batch
// that edit fires may hold the block's lines without its fences, so it can't
// draw the block, and asks for the whole view once (see `strayPictureLines`).
// Armed by the edit, not the batch, so typing next to a picture doesn't
// redraw the view on every key.
const pictureEditArmed = new Set<number>();

/** The picture the block whose opening line starts at `start` last showed,
 * whatever its language (`lastBlockPictures`). */
function lastPictureAt(bufferId: number, start: number): Picture | undefined {
  for (const [place, picture] of lastBlockPictures) {
    const [buffer, , at] = place.split("\u0000");
    if (Number(buffer) === bufferId && Number(at) === start) return picture;
  }
  return undefined;
}

/** Whether `at` is inside a block last drawn as a picture. */
function inPictureBlock(bufferId: number, at: number): boolean {
  return (specialBlockRangesByBuffer.get(bufferId) ?? []).some((r) => r.picture && at >= r.start && at < r.end);
}

/** Whether an edit's text could create or destroy a fence delimiter — or,
 * in Typst, a block of several lines: a call's brackets, a formula's `$`, a
 * comment's `/*`. */
function touchesFenceChars(text: string, bufferId: number): boolean {
  return dialectOf(bufferId).structureChars.test(text);
}

/** Total rendered width of a code block's frame, borders and side rails alike.
 *
 * One function so the four edges cannot disagree — a rail computed against a
 * different budget than the border it has to meet is off by exactly the
 * difference, on every line of the block.
 *
 * Four columns short of the measure, where the thematic-break rule needs only
 * two. The extra pair is for the rails specifically: a body row is assembled
 * as `│ ` + code + padding + ` │`, and that padding is a run of *spaces* —
 * break opportunities to the word-wrap machine, which sees inline virtual text
 * (`splice_inline_virtual_text` runs before wrapping in `wrap_index`). At the
 * measure the closing rail is the word that no longer fits, and it wraps onto
 * a row of its own. */
function codeFrameWidth(measure: number): number {
  return Math.max(4, measure - 4);
}

/** A horizontal code-block frame line of the given corner style.
 *
 * Deliberately unlabelled. The fence's info string is not repeated in the
 * border: the block's language is already legible from the code itself, which
 * is highlighted with that language's grammar, so the tag was a caption on a
 * picture that says the same thing. */
function buildCodeFrameLine(measure: number, left: string, right: string): string {
  const inner = Math.max(
    1, codeFrameWidth(measure) - displayWidth(left) - displayWidth(right),
  );
  return left + "─".repeat(inner) + right;
}

/** A horizontal frame line with a centered or left-aligned text label */
function buildCodeFrameLineWithLabel(measure: number, left: string, right: string, label: string): string {
  const lbl = ` ${label.trim()} `;
  const lblW = displayWidth(lbl);
  const totalW = codeFrameWidth(measure) - displayWidth(left) - displayWidth(right);
  if (totalW < lblW + 2) {
    return buildCodeFrameLine(measure, left, right);
  }
  const prefix = "──";
  const suffix = "─".repeat(Math.max(1, totalW - displayWidth(prefix) - lblW));
  return left + prefix + lbl + suffix + right;
}


// fg matches the table frame's so the two kinds of block read as one system.
const codeFrameStyle = { fg: "editor.fg", composeOnly: true };

const MATH_VIRTUAL_LINE_NS = "md-math";
const MERMAID_VIRTUAL_LINE_NS = "md-mermaid";
/**
 * Display math written on one line, `$$ … $$` or MathJax/KaTeX's `\[ … \]`:
 * the formula between the delimiters, or null for any other line.
 */
function markdownSingleLineDisplayMath(trimmed: string): string | null {
  const m = trimmed.match(/^\$\$(.+)\$\$$/) ?? trimmed.match(/^\\\[(.+)\\\]$/);
  return m ? m[1].trim() : null;
}

/**
 * Display math written on one line, as the math program draws it: the
 * block's indent and measure and the program's rows; null while it is not
 * drawn (no program, still running, failed), undefined for any other line.
 * `bufferId` is the buffer redrawn when the drawing arrives; without one,
 * only a drawing already made is read. The per-line pass draws it in the
 * cells, and the document declares the same rows for a client that draws
 * a document.
 */
function oneLineMathDrawing(
  lineContent: string,
  region: RegionLine | undefined,
  measure: number,
  bufferId: number | null,
): { blockIndent: number; blockMeasure: number; rows: ToolRow[]; tool: string } | null | undefined {
  if (isCodeRegion(region) || looksLikeFence(lineContent)) return undefined;
  const formula = singleLineDisplayMath(lineContent.trim());
  if (formula === null) return undefined;
  const blockIndent = leadingIndent(lineContent);
  const blockMeasure = Math.max(4, measure - blockIndent);
  // `tool`: the program that drew it, for the frame's title; none for text.
  const drawn = externalRows("math", formula, codeInnerWidth(blockMeasure), bufferId);
  const rows = drawn ?? textFormulaRows(formula);
  return rows === null ? null : { blockIndent, blockMeasure, rows, tool: drawn ? toolName(bufferId, "math") : "" };
}

/** A display formula no tool drew, as one row of text (`formulaUnicode`,
 * as an inline formula is written); null when it can't be written so. */
function textFormulaRows(formula: string): ToolRow[] | null {
  const text = formulaUnicode(formula);
  return text === null ? null : [{ text, spans: [] }];
}

/**
 * A line that opens display math running over several lines, and the
 * delimiter that closes it: `$$` (with or without a formula after it), or a
 * `\[` alone on its line. A `\[` followed by text is not taken as an opener,
 * since markdown also uses `\[` to write a literal bracket (`\[citation]`).
 */
function displayMathOpener(trimmed: string): "$$" | "\\]" | null {
  if (trimmed.startsWith("$$") && !trimmed.slice(2).includes("$$")) return "$$";
  if (trimmed === "\\[") return "\\]";
  return null;
}

/**
 * The display-math blocks among a batch's lines, as [opener, closer] indices
 * (a one-line `$$ … $$` is a block whose opener is its closer).
 *
 * Nothing classifies `$$` lines the way the editor classifies fences (see
 * "Fenced code blocks" below), so a batch that starts inside a block sees its
 * closer first and would pair it with the next block's opener, drawing the
 * prose between them as math. A blank line settles it: no markdown engine
 * lets display math run across one, so a "block" that reaches a blank line
 * was never one, and its lines are left as written. The same rule stops a
 * `$$` that is never closed from swallowing the rest of the document.
 * Lines in a code fence, and a gap in the batch, end any block in progress.
 */
function markdownDisplayMathBlocks(lines: LineInfoLike[]): Array<[number, number]> {
  const blocks: Array<[number, number]> = [];
  let open = -1;
  let closer: string | null = null;
  let prevLineNumber: number | null = null;
  for (let i = 0; i < lines.length; i++) {
    const line = lines[i];
    const text = line.content;
    const gap = prevLineNumber !== null && line.line_number !== prevLineNumber + 1;
    prevLineNumber = line.line_number;
    if (gap || isCodeRegion(line.region) || looksLikeFence(text)) {
      closer = null;
      continue;
    }
    const trimmed = text.trim();
    if (closer !== null) {
      if (trimmed === "") closer = null;
      else if (trimmed.endsWith(closer)) {
        blocks.push([open, i]);
        closer = null;
      }
      continue;
    }
    if (singleLineDisplayMath(trimmed) !== null) {
      blocks.push([i, i]);
      continue;
    }
    closer = displayMathOpener(trimmed);
    if (closer !== null) open = i;
  }
  return blocks;
}

// =============================================================================
// Previews of code blocks and math: drawn by external tools
// =============================================================================
//
// Compose draws no diagram or formula itself. Two settings name the programs
// that do:
//
//   * `renderer_tools`: named tools. A tool runs a command (and, with
//     `then`, a second one once the first succeeds) on a block's text, and
//     either prints the drawing as text or, with `"output": "png"`, writes
//     it to a PNG file that is shown as a picture in the block's place.
//     `template` wraps the block's text before the tool sees it (a TeX
//     preamble, say, in the theme's colors), and `requires` names what the
//     terminal must be able to do for the tool to be used.
//   * `renderer_languages`: for each code-block language, the tools to try,
//     in order. `math` also draws `$…$`, `$$…$$`, `\(…\)` and `\[…\]` (with
//     text tools only: a formula in a sentence has to fit on its row), and
//     `image` draws an image on a line of its own (`![alt](path)`).
//
// A block is drawn by the first tool on its language's list that can draw
// it here: the tool exists, the terminal has what it requires, its commands
// were not found missing, and it has not already failed on this block's
// text. So by default a ```latex formula is typeset by TeX where TeX is
// installed and the terminal draws pictures in pixels, laid out as text by
// `utftex` where not, and shown as written when neither works.
//
// Both settings are read over the built-in ones, by name: a user's
// `tex-math` replaces that tool only, a user's `latex` list that language's
// only, and an empty list shows a language as code. The built-in tools:
//
//   * `termaid` (github.com/fasouto/termaid), for `mermaid`: a graph layout
//     for 18 diagram types; of the terminal Mermaid renderers compared for
//     this, it drew every diagram tried correctly;
//   * `utftex` (github.com/bartp5/libtexprintf), for `math` and as the
//     fallback for `latex` and `katex`: lays a formula out in two
//     dimensions, as text;
//   * `tex-math`, `tex-tikz`: `pdflatex` then `pdftocairo` (TeX Live or
//     MiKTeX, and Poppler), a formula or a TikZ figure typeset as a picture;
//   * `typst`: the `typst` compiler, for Typst markup and math;
//   * `typst-math`: the same, for a Typst document's formulas, where the
//     terminal draws pixels;
//   * `kitten-icat`, for `image`: kitty's image tool, for an image file in a
//     format the editor doesn't read itself (PNG, GIF, JPEG, WebP and BMP are
//     read in-process, `loadImageFile`, and need no program; see `picture`),
//     where External Image Programs is on. It prints kitty
//     graphics (`"output": "kitty"`), run in a terminal no pane shows
//     (`captureProgramImage`); what it draws is shown under the line
//     (`placeProgramImage`). Its arguments take `{file}` (the image),
//     `{width}` and `{height}` (the cells it may fill). `chafa -f kitty` or
//     `timg -pk` work as well.
//
// The older `renderers` setting (a command per language) is still read as it
// was: an entry there is its language's only tool (unless `renderer_languages`
// lists other tools for it), and a language it drew by default but a user's
// map leaves out stays off, as when that map replaced the defaults.
//
// Drawing is synchronous and a command is not, so a block shows its source
// the first time it is seen while the command runs; the output is cached by
// tool, width and text, and the lines are redrawn when it arrives. A command
// that cannot be started is noted once and not retried this session (when no
// other tool draws the language, the document's notice, a popup, names it,
// with install help: see "What to install").

/** A program that draws a block, from `renderer_tools`.
 *
 * `output`: "text", it prints the drawing; "png", it writes the drawing to
 * `{out}` and the block is shown as that picture; "kitty", it prints kitty
 * graphics (an `image` tool); "check", it checks the block (a compiler, a
 * proof checker): the block stays code, and what it printed is shown under
 * it, its exit status the verdict. `then`: a second command, run once the first
 * succeeds; a text tool's drawing is what the last command prints.
 * `template`: the text the tool is given, `{source}` in it standing for the
 * block's. `requires`: the capabilities it needs (`CAPABILITIES`). */
type Tool = {
  command: string;
  args: string[];
  then?: { command: string; args: string[] };
  template?: string;
  output: "text" | "png" | "kitty" | "check";
  requires: string[];
  /** A program kept running: for a check tool, a language server and how it
   * is asked for a document's diagnostics (see "Checks by a language
   * server"); for a png tool, a LilyPond session (see "Pictures by a
   * kept-running LilyPond"). */
  server?: ServerKind | "lilypond";
  /** "abc": the block is ABC notation, given to the tool translated to
   * LilyPond (see "ABC notation, translated to LilyPond"). */
  translate?: "abc";
  /** An old `renderers` entry: a png tool is given `{file}` and `{out}` as
   * whole paths and run where Fresh runs, as it was (a script that changes
   * directory still finds them). */
  legacy?: boolean;
};
type NamedTool = { name: string; tool: Tool };

/** What a tool may require. A capability not named here is never met, so a
 * tool written for a later version of Fresh is skipped rather than misused.
 * `pixels`: pictures are drawn in pixels (kitty graphics, or sixel), not in
 * colored half blocks, where a cell has two pixels and a formula can't be
 * read (a plot still can). */
const CAPABILITIES: Record<string, () => boolean> = {
  pixels: () => editor.terminalDrawsPixels(),
};

// Pictures in composed documents: images on a line of their own, and the
// blocks programs draw as pictures (TeX, TikZ, Typst, LilyPond, ABC). In a
// terminal that can only draw colored half blocks they are coarse, so they
// can be kept to terminals that draw pixels, or turned off; and turned off
// or on again in one document with "Markdown: Toggle Pictures". Without
// pictures an image's line names it, and a block is drawn by its language's
// next tool that prints text (`latex` by utftex) or shown as code.
type PicturesSetting = "always" | "pixels" | "never";
editor.defineConfigEnum("pictures", {
  values: ["always", "pixels", "never"] as const,
  default: "always",
  description:
    "Pictures in composed documents: images on a line of their own, and blocks drawn as pictures " +
    "(TeX, TikZ, Typst, LilyPond, ABC). 'always'; 'pixels': only where the terminal draws pixels " +
    "(kitty graphics or sixel), not colored half blocks; 'never': an image's line names it, and a block " +
    "is drawn by its language's next text tool or shown as code. " +
    "'Markdown: Toggle Pictures' turns them off or on again in one document.",
});

/** Whether the setting lets pictures be drawn here. */
function picturesAllowed(): boolean {
  const setting = (editor.getPluginConfig() as { pictures?: PicturesSetting } | null)?.pictures ?? "always";
  if (setting === "never") return false;
  if (setting === "pixels") return editor.terminalDrawsPixels();
  return true;
}

/** Buffers whose pictures were turned off with "Markdown: Toggle Pictures". */
const picturesHidden = new Set<number>();

/** Whether pictures are drawn in a buffer: the setting lets them, and they
 * weren't turned off in it. */
function picturesIn(bufferId: number): boolean {
  return picturesAllowed() && !picturesHidden.has(bufferId);
}

/** The `renderer_languages` entry that draws images (`![alt](path)`), not code. */
const IMAGE_RENDERER = "image";

// TeX: typeset to `{name}.pdf`, then that page turned into the PNG, `{name}.png`.
const PDFLATEX_ARGS = ["-interaction=nonstopmode", "-halt-on-error", "-no-shell-escape", "-jobname={name}", "{file}"];
const PDF_TO_PNG = ["pdftocairo", "-png", "-transp", "-singlefile", "-r", "270", "{name}.pdf", "{name}"];
const TEX_PREAMBLE = [
  "\\documentclass[border=2pt]{standalone}",
  "\\usepackage{amsmath,amssymb,array,xcolor}",
  "\\definecolor{fg}{HTML}{{theme_fg}}",
  "\\definecolor{bg}{HTML}{{theme_bg}}",
];

// LilyPond: the block's music engraved, every part of it in the theme's text
// color, and the parts written in the text under the cursors and
// selections in its keyword color. Each part's color is chosen by where
// in the block's text the music it belongs to is written (its `origin`): a
// note's head, and the stem, flag and dots that follow from it, by the
// note's; a slur or a beam by its `(` or `[`.
const LILYPOND_TEMPLATE = [
  "\\version \"2.24.0\"",
  "#(define (fresh-color hex)",
  "  (map (lambda (i) (/ (string->number (substring hex i (+ i 2)) 16) 255)) '(0 2 4)))",
  "#(define fresh-ink (fresh-color \"{theme_fg}\"))",
  "#(define fresh-mark-ink (fresh-color \"{theme_mark}\"))",
  "#(define fresh-marks '({selection}))",
  "#(define (fresh-event x)",
  "  (cond ((ly:stream-event? x) x) ((ly:grob? x) (fresh-event (ly:grob-property x 'cause))) (else #f)))",
  "#(define (fresh-marked? line char)",
  "  (let loop ((m fresh-marks))",
  "    (and (pair? m)",
  "         (or (and (or (> line (car m)) (and (= line (car m)) (>= char (cadr m))))",
  "                  (or (< line (caddr m)) (and (= line (caddr m)) (< char (cadddr m)))))",
  "             (loop (cddddr m))))))",
  "#(define (fresh-ink-engraver context)",
  "  (make-engraver",
  "    (acknowledgers",
  "      ((grob-interface engraver grob source)",
  "        (let* ((event (fresh-event (ly:grob-property grob 'cause)))",
  "               (origin (and event (ly:event-property event 'origin #f)))",
  "               (at (and (ly:input-location? origin) (ly:input-file-line-char-column origin))))",
  "          (ly:grob-set-property! grob 'color",
  "            (if (and at (fresh-marked? (cadr at) (caddr at))) fresh-mark-ink fresh-ink)))))))",
  "\\paper { indent = 0 ragged-right = ##t tagline = ##f }",
  "\\layout { \\context { \\Score \\consists #fresh-ink-engraver } }",
  "{source}",
];

/** The built-in `renderer_tools`, as the setting holds them. */
const DEFAULT_TOOLS: Record<string, Record<string, unknown>> = {
  "termaid": { command: "termaid", args: ["{file}", "--width", "{width}"] },
  "utftex": { command: "utftex", args: ["--line-width", "{width}", "--", "{source}"] },
  "tex-math": {
    command: "pdflatex",
    args: PDFLATEX_ARGS,
    then: PDF_TO_PNG,
    output: "png",
    requires: ["pixels"],
    template: [
      ...TEX_PREAMBLE,
      "\\begin{document}\\color{fg}",
      "$\\begin{array}{@{}>{\\displaystyle}l@{}}",
      "{source}",
      "\\end{array}$",
      "\\end{document}",
    ],
  },
  "tex-tikz": {
    command: "pdflatex",
    args: PDFLATEX_ARGS,
    then: PDF_TO_PNG,
    output: "png",
    template: [
      // TikZ as a package, not the class's `tikz` option, which makes each
      // picture a page of its own: all of a block's pictures are drawn,
      // side by side, on one page.
      ...TEX_PREAMBLE.slice(0, 1),
      "\\usepackage{tikz}",
      ...TEX_PREAMBLE.slice(1),
      "\\begin{document}\\color{fg}",
      "{source}",
      "\\end{document}",
    ],
  },
  "typst": {
    command: "typst",
    args: ["compile", "--format", "png", "--ppi", "250", "{file}", "{out}"],
    output: "png",
    template: [
      "{prelude}",
      "#set page(width: auto, height: auto, margin: 3pt, fill: none)",
      "#let fg = rgb(\"#{theme_fg}\")",
      "#let bg = rgb(\"#{theme_bg}\")",
      "#set text(fill: fg)",
      "#set line(stroke: fg)",
      "#set curve(stroke: fg)",
      "#set rect(stroke: fg)",
      "#set circle(stroke: fg)",
      "#set ellipse(stroke: fg)",
      "#set polygon(stroke: fg)",
      "#set table(stroke: fg)",
      "{source}",
    ],
  },
  // Lean 4 checks the block, and prints what `#eval` shows and what is wrong.
  "lean": { command: "lean", args: ["--server"], output: "check", server: "lean" },
  // LilyPond engraves the block's music, in a session kept running.
  "lilypond": {
    command: "lilypond",
    args: ["--png", "-dcrop", "-dno-print-pages", "-dpixmap-format=pngalpha", "-dresolution=230", "scheme-sandbox"],
    output: "png",
    server: "lilypond",
    template: LILYPOND_TEMPLATE,
  },
  // The same, for ABC notation: the block translated to LilyPond.
  "abc": {
    command: "lilypond",
    args: ["--png", "-dcrop", "-dno-print-pages", "-dpixmap-format=pngalpha", "-dresolution=230", "scheme-sandbox"],
    output: "png",
    server: "lilypond",
    translate: "abc",
    template: LILYPOND_TEMPLATE,
  },
  "kitten-icat": {
    command: "kitten",
    args: ["icat", "--place", "{width}x{height}@0x0", "--align", "left", "--transfer-mode=stream", "--stdin=no", "{file}"],
    output: "kitty",
  },
};

// A Typst document's own formulas: the `typst` tool, where the terminal draws
// pixels. In half blocks a formula can't be read, and there is no text
// fallback for Typst's math, so it is shown as written instead.
DEFAULT_TOOLS["typst-math"] = { ...DEFAULT_TOOLS["typst"], requires: ["pixels"] };

/** The built-in `renderer_languages`. */
const DEFAULT_LANGUAGES: Record<string, Record<string, unknown>> = {
  mermaid: { tools: ["termaid"] },
  math: { tools: ["utftex"] },
  latex: { tools: ["tex-math", "utftex"] },
  katex: { tools: ["tex-math", "utftex"] },
  tikz: { tools: ["tex-tikz"] },
  typst: { tools: ["typst"] },
  lean: { tools: ["lean"] },
  // A Typst document's own formulas (`$ … $` on lines of their own).
  "typst-math": { tools: ["typst-math"] },
  lilypond: { tools: ["lilypond"] },
  abc: { tools: ["abc"] },
  [IMAGE_RENDERER]: { tools: ["kitten-icat"] },
};

const PLACEHOLDER_HELP =
  "Placeholders: {file} is a file holding the block's text, {source} the text itself, " +
  "{width} the columns available, {lang} the block's language. A png tool runs in {dir}, " +
  "a directory of its own, where {file} is and {out}, the PNG to write, goes; " +
  "{name} is the run's own name, which both are named after ({name}.png is {out}). " +
  "For an image tool, {file} is the image and {height} the rows available.";

editor.defineConfigMap("renderer_tools", {
  default: DEFAULT_TOOLS,
  value: {
    command: {
      type: "string",
      description: "The program to run, found on PATH. Empty: the tool is off.",
    },
    args: { type: "string[]", description: "Arguments for the command. " + PLACEHOLDER_HELP },
    then: {
      type: "string[]",
      description:
        "A second command and its arguments, run once the first succeeds (the same placeholders): " +
        "pdftocairo turning the PDF TeX wrote into a PNG, say. A text tool's drawing is what the last command prints.",
    },
    output: {
      type: "string",
      description:
        "\"text\" (or empty): the tool prints the drawing. \"png\": it writes the drawing to {out}, " +
        "shown as a picture. \"kitty\": it prints kitty graphics (for images). " +
        "\"check\": it checks the block (a compiler, a proof checker); the block stays code, with what " +
        "the tool printed under it and a mark for whether it passed.",
    },
    server: {
      type: "string",
      description:
        "For a \"check\" tool: the command is a language server (LSP on stdin and stdout), started once " +
        "and kept running; each block is a document it is sent as it changes, and the problems and messages " +
        "it reports show under the block. \"lsp\": a server that gives a document's diagnostics on request " +
        "(LSP pull diagnostics). \"lean\": Lean's server, asked with its textDocument/waitForDiagnostics. " +
        "For a \"png\" tool, \"lilypond\": the command is LilyPond's scheme-sandbox, started once and kept " +
        "running, its options giving the output's form; each drawing compiles {file} in it, and the cropped PNG " +
        "it writes is the picture. Empty: the command runs once per drawing or check.",
    },
    translate: {
      type: "string",
      description:
        "\"abc\": the block is ABC notation, and the tool is given it translated to LilyPond " +
        "(with {selection} still marking what the cursors are on). Empty: the block as written.",
    },
    requires: {
      type: "string[]",
      description:
        "What the terminal must do for this tool to be used; where it can't, the language's next tool draws the block. " +
        "\"pixels\": pictures are drawn in pixels (kitty graphics or sixel), not colored half blocks, " +
        "where a plot reads but a formula doesn't.",
    },
    template: {
      type: "string[]",
      description:
        "The text the tool is given, a line per item, {source} in it standing for the block's " +
        "(a TeX preamble around a formula, say). " +
        "{theme_fg} and {theme_bg} are the theme's text and background colors, and {theme_mark} its keyword color, " +
        "as six hex digits. {prelude} is, in a Typst document, its own definitions (its #let, #set and #show lines, " +
        "but not its imports or what uses them), and empty elsewhere. {selection} is what the cursors of the pane " +
        "with the keyboard are on in the block: each selection, or the word a cursor is in, as " +
        "'line char line char' in the text the tool is given (lines from 1, characters from 0, the end left out); a " +
        "picture using it is drawn again as they move. Put it on a line before {source}. " +
        "Empty: the block's text as it is.",
    },
  },
  displayField: "command",
  description:
    "Programs that draw a preview of a code block. renderer_languages says which tools each language tries, in order. " +
    "None runs until you trust the folder (Workspace Trust…): a block's text is the document's, not yours. " +
    "Entries here are read over the built-in ones by name; Reset in a built-in tool's dialog puts it back as built. " +
    "To stop using one, take it off the languages' lists.",
});

editor.defineConfigMap("renderer_languages", {
  default: DEFAULT_LANGUAGES,
  value: {
    tools: {
      type: "string[]",
      description:
        "Tools from renderer_tools to try, in order: the first that can draw the block here draws it " +
        "(its program is installed, the terminal has what it requires, and it doesn't fail on the block). " +
        "Empty: the language is shown as code.",
    },
  },
  displayField: "tools",
  description:
    "The tools that draw each code-block language, in order of preference. `math` also draws $…$, $$…$$, \\(…\\) " +
    "and \\[…\\] (with text tools only); `image` draws an image on a line of its own. " +
    "Entries here are read over the built-in ones by name; Reset in a built-in language's dialog puts it back as built. " +
    "To show one as code, empty its list.",
});

/** The defaults of the `renderers` setting older versions read, a command
 * per language. */
const OLD_DEFAULT_RENDERERS: Record<string, { command: string; args: string[] }> = {
  mermaid: { command: "termaid", args: ["{file}", "--width", "{width}"] },
  math: { command: "utftex", args: ["--line-width", "{width}", "--", "{source}"] },
  latex: { command: "utftex", args: ["--line-width", "{width}", "--", "{source}"] },
  katex: { command: "utftex", args: ["--line-width", "{width}", "--", "{source}"] },
  [IMAGE_RENDERER]: {
    command: "kitten",
    args: ["icat", "--place", "{width}x{height}@0x0", "--align", "left", "--transfer-mode=stream", "--stdin=no", "{file}"],
  },
};

/** A `renderer_tools` (or old `renderers`) entry as a tool; null when it has
 * no command, which turns it off. */
function parseTool(entry: Record<string, unknown> | undefined): Tool | null {
  const strings = (v: unknown): string[] =>
    Array.isArray(v) ? v.filter((a): a is string => typeof a === "string") : [];
  const command = typeof entry?.command === "string" ? entry.command.trim() : "";
  if (!entry || !command) return null;
  const then = strings(entry.then).map((a) => a.trim());
  const output = typeof entry.output === "string" ? entry.output.trim().toLowerCase() : "";
  // A line per item (as the Settings UI edits it), or one string.
  const template = Array.isArray(entry.template) && entry.template.length > 0
    ? strings(entry.template).join("\n") + "\n"
    : typeof entry.template === "string" && entry.template !== "" ? entry.template : undefined;
  return {
    command,
    args: strings(entry.args),
    ...(then.length > 0 && then[0] !== "" ? { then: { command: then[0], args: then.slice(1) } } : {}),
    ...(template !== undefined ? { template } : {}),
    output: output === "png" || output === "kitty" || output === "check" ? output : "text",
    requires: strings(entry.requires).map((r) => r.trim().toLowerCase()).filter((r) => r !== ""),
    ...((output === "check" && (entry.server === "lsp" || entry.server === "lean")) ||
        (output === "png" && entry.server === "lilypond")
      ? { server: entry.server }
      : {}),
    ...(entry.translate === "abc" ? { translate: "abc" as const } : {}),
  };
}

function settingMap(v: unknown): Record<string, Record<string, unknown>> {
  return v && typeof v === "object" && !Array.isArray(v) ? (v as Record<string, Record<string, unknown>>) : {};
}

/** The tools by name and each language's list: the built-in ones, the old
 * `renderers` entries over them, and the user's over those. The config holds
 * the built-in maps until the user changes them, and a changed map holds what
 * the user saw and kept: so a language entry equal to the built-in one is the
 * built-in one, which an old `renderers` entry still overrides. */
function toolTable(): { tools: Map<string, Tool>; languages: Map<string, string[]> } {
  const cfg = settingMap(editor.getPluginConfig());
  const tools = new Map<string, Tool>();
  const languages = new Map<string, string[]>();
  const listOf = (entry: Record<string, unknown> | undefined): string[] =>
    Array.isArray(entry?.tools) ? entry.tools.filter((t): t is string => typeof t === "string").map((t) => t.trim()) : [];
  for (const [name, entry] of Object.entries(DEFAULT_TOOLS)) {
    const tool = parseTool(entry);
    if (tool) tools.set(name, tool);
  }
  for (const [lang, entry] of Object.entries(DEFAULT_LANGUAGES)) languages.set(lang, listOf(entry));
  // The old `renderers` map replaced the built-in one as a whole: a language
  // it had by default and the map leaves out stays off. An entry equal to its
  // old default is that default, now drawn as the built-in lists say.
  const legacy = settingMap(cfg.renderers);
  if (Object.keys(legacy).length > 0) {
    const listed = new Set(Object.keys(legacy).map((l) => l.toLowerCase()));
    for (const lang of Object.keys(OLD_DEFAULT_RENDERERS)) if (!listed.has(lang)) languages.set(lang, []);
  }
  for (const [lang, entry] of Object.entries(legacy)) {
    const key = lang.toLowerCase();
    const old = OLD_DEFAULT_RENDERERS[key];
    if (old && entry?.command === old.command && JSON.stringify(entry?.args) === JSON.stringify(old.args)) continue;
    const name = `${key} (renderers)`;
    const tool = parseTool(entry);
    if (tool) tools.set(name, key === IMAGE_RENDERER ? { ...tool, output: "kitty" } : { ...tool, legacy: true });
    languages.set(key, tool ? [name] : []);
  }
  for (const [name, entry] of Object.entries(settingMap(cfg.renderer_tools))) {
    const tool = parseTool(entry);
    if (tool) tools.set(name, tool);
    else tools.delete(name);
  }
  for (const [lang, entry] of Object.entries(settingMap(cfg.renderer_languages))) {
    const builtIn = DEFAULT_LANGUAGES[lang];
    if (builtIn && JSON.stringify(listOf(entry)) === JSON.stringify(listOf(builtIn))) continue;
    languages.set(lang.toLowerCase(), listOf(entry));
  }
  return { tools, languages };
}

/** The commands `tool` runs. */
function toolCommands(tool: Tool): string[] {
  return tool.then ? [tool.command, tool.then.command] : [tool.command];
}

/** Whether tools may run on the document in `doc`. A block's text is the
 * document's, and a tool can do whatever that text asks of it (Lean's `#eval`
 * runs programs; TeX reads files): so no tool runs until the user has trusted
 * the document's project themselves. A folder Fresh trusted by itself, for
 * having no project files, is a folder of documents: exactly where an
 * untrusted one would come from. Without a document (measuring text, where
 * only drawings already made are read): whether they may run on any. */
function toolsMayRun(doc: number | null): boolean {
  if (doc === null) return toolsMayRunSomewhere();
  const path = editor.getBufferPath(doc) || editor.getCwd();
  return editor.workspaceTrustLevel(path) === "trusted" && editor.workspaceTrustChosen(path);
}

/** Whether tools may run on some composed document. */
function toolsMayRunSomewhere(): boolean {
  return editor.listBuffers().some((b) => isComposingInAnySplit(b.id) && toolsMayRun(b.id));
}

/** The tools that may draw `lang` in `doc`, in order: on its list, defined,
 * with what they require, and none of their commands found missing a moment
 * ago. None until its project is trusted (`toolsMayRun`). */
function toolsFor(doc: number | null, lang: string): NamedTool[] {
  if (!toolsMayRun(doc)) return [];
  return configuredTools(lang);
}

/** `toolsFor`, whether or not the folder is trusted: what would draw `lang`. */
function configuredTools(lang: string): NamedTool[] {
  return listedTools(lang).filter((t) => !toolCommands(t.tool).some((c) => unavailableCommands.has(c)));
}

/** The tools on `lang`'s list that the terminal has what they require for,
 * whether or not their programs could be run. */
function listedTools(lang: string): NamedTool[] {
  const { tools, languages } = toolTable();
  const out: NamedTool[] = [];
  for (const name of languages.get(lang.toLowerCase()) ?? []) {
    const tool = tools.get(name);
    if (!tool) continue;
    if (!tool.requires.every((c) => CAPABILITIES[c]?.() === true)) continue;
    // A picture tool isn't used where the setting keeps pictures off: the
    // language's next tool draws, and no program is missing for it.
    if (tool.output === "png" && !picturesAllowed()) continue;
    out.push({ name, tool });
  }
  return out;
}

/** The theme's text (`fg`), background (`bg`) or keyword (`mark`, which
 * stands out from the text in every built-in theme) color as six hex digits,
 * for a tool's template: a picture drawn in the theme's colors. A theme
 * color that isn't plain RGB (the terminal's own, say) gives the dark
 * theme's. */
function themeHex(key: "fg" | "bg" | "mark"): string {
  return key === "mark"
    ? themeColorHex("syntax", "keyword", "569CD6")
    : themeColorHex("editor", key, key === "fg" ? "D4D4D4" : "1E1E1E");
}

/** A color of the theme, `section.key` (`editor.fg`, `syntax.function`), as
 * six hex digits, or `fallback` where it isn't plain RGB. */
function themeColorHex(section: "editor" | "syntax", key: string, fallback: string): string {
  const theme = editor.getConfig()?.theme;
  const data = typeof theme === "string" && theme !== ""
    ? (editor.getThemeData(theme) as { editor?: Record<string, unknown>; syntax?: Record<string, unknown> } | null)
    : null;
  const value = data?.[section]?.[key];
  // A syntax color can come with modifiers: `{ color, modifier }`.
  const rgb = value && typeof value === "object" && !Array.isArray(value)
    ? (value as { color?: unknown }).color
    : value;
  if (Array.isArray(rgb) && rgb.length >= 3 && rgb.slice(0, 3).every((c) => typeof c === "number")) {
    return (rgb.slice(0, 3) as number[])
      .map((c) => Math.max(0, Math.min(255, Math.round(c))).toString(16).padStart(2, "0"))
      .join("").toUpperCase();
  }
  return fallback;
}


/** The colors a drawing is made in (`{theme_fg}`, `{theme_bg}`,
 * `{theme_mark}`), as six hex digits. */
type InkColors = { fg: string; bg: string; mark: string };

/** The theme's colors: a drawing in the compose view. */
function themeColors(): InkColors {
  return { fg: themeHex("fg"), bg: themeHex("bg"), mark: themeHex("mark") };
}

/** The text `tool` is given for a block whose text is `source`: its
 * template filled in, or the text as it is. `{selection}` is `marks`, where
 * they fall in that text: `line char line char` for each, lines from 1 and
 * characters from 0, as LilyPond counts them. `colors`: the theme's, unless
 * given (an export draws in ink on paper). */
function toolInput(
  tool: Tool, lang: string, source: string, width: number, marks: TextRange[] = [], colors?: InkColors,
): string {
  if (tool.translate === "abc") {
    const translated = abcTranslation(source);
    marks = abcMarks(translated, marks);
    source = translated.text;
  }
  if (tool.template === undefined) return source;
  const ink = colors ?? themeColors();
  const values: Record<string, string> = {
    source, lang, width: String(width),
    theme_fg: ink.fg, theme_bg: ink.bg, theme_mark: ink.mark,
    prelude: currentPrelude, selection: "",
  };
  if (marks.length > 0) {
    // Where the block's text starts in the template: its first line is
    // counted from there, the others from their start.
    const filled = fillPlaceholders(tool.template, { ...values, source: "\u0000" });
    const at = filled.indexOf("\u0000");
    if (at >= 0) {
      const before = filled.slice(0, at);
      const firstLine = before.split("\n").length;
      const firstChar = [...before.slice(before.lastIndexOf("\n") + 1)].length;
      const where = (line: number, char: number) => `${firstLine + line} ${line === 0 ? firstChar + char : char}`;
      values.selection = marks
        .map((m) => `${where(m.startLine, m.startChar)} ${where(m.endLine, m.endChar)}`)
        .join(" ");
    }
  }
  return fillPlaceholders(tool.template, values);
}

/** The `{prelude}` of the batch being decorated: what its dialect says a
 * program drawing one of its blocks needs from the rest of the document
 * (`Dialect.prelude`). Set with `syntax`. */
let currentPrelude = "";

// The width of the pane the batch is composed for, set at the top of each
// `lines_changed` batch, as `syntax` is. It is the composing pane's, which the
// batch carries: with the source and its rendered view side by side, the
// pane in focus — the one `getViewport()` reports — is usually the source,
// and a paragraph reflowed to the source's width spilled a word's trailing
// space onto a blank row of the narrower rendered pane.
let batchPaneWidth = 80;

/** What a tool's drawing of a block is cached by. */
function toolKey(kind: string, lang: string, t: NamedTool, input: string, width: number): string {
  const steps = toolCommands(t.tool).join("\u0001") + "\u0002" + t.tool.args.join("\u0001") +
    "\u0002" + (t.tool.then?.args.join("\u0001") ?? "");
  return [kind, lang, t.name, steps, String(width), input].join("\u0000");
}

/** The tool that draws a fenced block of `lang` here: the first of its
 * tools that hasn't failed on this text. A png tool draws a picture at most
 * `pictureWidth` columns wide, showing `marks(t)` marked, a text tool rows
 * `textWidth` wide. Without `pictures` (turned off in the buffer), png
 * tools are passed over. */
function fenceTool(
  doc: number, lang: string, source: string, pictureWidth: number, textWidth: number, marks: (t: NamedTool) => TextRange[],
  pictures: boolean,
): NamedTool | null {
  for (const t of toolsFor(doc, lang)) {
    if (t.tool.output === "png") {
      if (!pictures) continue;
      const input = toolInput(t.tool, lang, source, pictureWidth, marks(t));
      if (pictureCache.get(toolKey("block", lang, t, input, pictureWidth)) !== null) return t;
    } else if (t.tool.output === "text") {
      const input = toolInput(t.tool, lang, source, textWidth);
      if (externalCache.get(toolKey("text", lang, t, input, textWidth)) !== null) return t;
    }
  }
  return null;
}

/** Whether a picture tool comes before `t` (or any tool, with none) in
 * `lang`'s tools here: `fenceTool` passed it over, so it failed on the text. */
function failedPictureToolBefore(doc: number, lang: string, t: NamedTool | null): boolean {
  for (const c of toolsFor(doc, lang)) {
    if (t && c.name === t.name) return false;
    if (c.tool.output === "png") return true;
  }
  return false;
}

/** The text tool that draws `source` as `lang` here: the first that hasn't
 * failed on it. */
function textTool(doc: number | null, lang: string, source: string, width: number): NamedTool | null {
  for (const t of toolsFor(doc, lang)) {
    if (t.tool.output !== "text") continue;
    if (externalCache.get(toolKey("text", lang, t, toolInput(t.tool, lang, source, width), width)) !== null) return t;
  }
  return null;
}

/** Whether `lang` is drawn by some tool (installed or not yet known not to be). */
function hasRenderer(doc: number, lang: string): boolean {
  return toolsFor(doc, lang).some((t) => t.tool.output !== "kitty" && t.tool.output !== "check");
}

/** The tool that checks blocks of `lang`, when the first of its tools is one. */
function checkTool(doc: number, lang: string): NamedTool | null {
  const first = toolsFor(doc, lang)[0];
  return first?.tool.output === "check" ? first : null;
}

/** The tool that would draw or check `lang` in a trusted folder, when this
 * one isn't: the document's notice names it. */
function toolWaitingForTrust(doc: number, lang: string): NamedTool | null {
  if (toolsMayRun(doc)) return null;
  return configuredTools(lang).find((t) => t.tool.output !== "kitty") ?? null;
}

/** A program's own name, for a frame's title: `utftex`, not its path. */
function commandName(command: string): string {
  return command.split(/[\\/]/).pop() ?? "";
}

/** The name of the program that would draw `lang` as text, for a title. */
function toolName(doc: number | null, lang: string): string {
  const t = toolsFor(doc, lang).find((c) => c.tool.output === "text") ?? toolsFor(doc, lang)[0];
  return t ? commandName(t.tool.command) : "";
}

/** A tool's command could not be run at all (missing, or refused by
 * Workspace Trust): it isn't run again until `retryUnavailableCommands` lets
 * it, the language's next tool draws instead, and when none does the
 * document's notice says what to install. */
function noteNotRun(doc: number, lang: string, command: string, reason: string): void {
  const added = !unavailableCommands.has(command);
  unavailableCommands.add(command);
  editor.debug(`markdown_compose: ${command} not run (${reason})`);
  if (added) redrawNotices();
  if (toolsFor(doc, lang).length > 0) return;
  // Named as the frame names it: a long path would push what went wrong off
  // the end of the status bar (the debug log has the whole path).
  const name = commandName(command);
  // A program that isn't there is named by the notice (`redrawNotices`),
  // with its install help. A kept-running program that isn't installed
  // says only that it did not start: whether it is there is asked of the
  // program itself.
  if (/os error 2\b|not found|cannot find/i.test(reason)) return;
  if (programSite(command)) {
    void probeCommand(command, toolsMayRun(doc)).then((there) => {
      if (there !== false) editor.setStatus(`${name}: ${reason}`);
    });
  } else {
    editor.setStatus(`${name}: ${reason}`);
  }
}

/** Redraw the composed buffers, and show their notices again where what
 * they say changed. */
function redrawNotices(): void {
  for (const b of editor.listBuffers()) {
    if (!isComposingInAnySplit(b.id)) continue;
    editor.refreshLines(b.id);
    trustNotice.update(b.id);
  }
}

// ---------------------------------------------------------------------------
// What to install
//
// A language whose tools' programs could not be run is shown as written, and
// the document's notice (`trust.ts`), a popup, names the programs, with a
// button that opens the install help (`install.ts`). Whether a program is installed
// is found by running it, as a block's drawing would, or, for the programs
// the built-in tools run, by starting it with `--version` as soon as a
// document uses it: so the notice names them before their blocks are
// scrolled to. A user's own command is only ever run on blocks, as they set
// it up.

/** Programs a probe started: there, and not asked again. */
const presentCommands = new Set<string>();
/** Probes running, by command. */
const probes = new Map<string, Promise<boolean | null>>();
/** A probe still running after this long: the program is there. */
const PROBE_TIMEOUT_MS = 5000;

/** Whether `command` is installed, asked of the program itself (started with
 * `--version`); null when it can't be asked (a program with no install help,
 * or not `may` it run: no document that wants it is trusted). A program not
 * there joins the unavailable ones; one that is leaves them. */
function probeCommand(command: string, may: boolean): Promise<boolean | null> {
  if (!programSite(command) || !may) return Promise.resolve(null);
  if (presentCommands.has(command)) return Promise.resolve(true);
  const running = probes.get(command);
  if (running) return running;
  const probe = (async (): Promise<boolean> => {
    let there: boolean;
    try {
      const handle = editor.spawnHostProcess(command, ["--version"]);
      const done = await Promise.race([handle.result, editor.delay(PROBE_TIMEOUT_MS).then(() => null)]);
      if (done === null) void handle.kill();
      there = done === null || done.exit_code !== -1;
    } catch {
      there = false;
    }
    probes.delete(command);
    const was = unavailableCommands.has(command);
    if (there) {
      presentCommands.add(command);
      unavailableCommands.delete(command);
    } else {
      unavailableCommands.add(command);
    }
    if (was !== !there) redrawNotices();
    return there;
  })();
  probes.set(command, probe);
  return probe;
}

/** Ask of the programs `langs`' tools run whether they are installed, for a
 * document they may run on. */
async function probeLanguages(langs: string[]): Promise<void> {
  const commands = new Set(langs.flatMap((lang) => listedTools(lang).flatMap((t) => toolCommands(t.tool))));
  await Promise.all([...commands].map((c) => probeCommand(c, true)));
}

/** The programs, by name, that `lang` has none of its tools for because
 * they could not be run: empty when some tool can draw it, or the folder
 * isn't trusted (nothing runs, so nothing is known missing). */
function missingPrograms(doc: number, lang: string): string[] {
  if (!toolsMayRun(doc)) return [];
  const listed = listedTools(lang).filter((t) => t.tool.output !== "kitty");
  if (listed.length === 0 || configuredTools(lang).some((t) => t.tool.output !== "kitty")) return [];
  const names = listed.flatMap((t) => toolCommands(t.tool).filter((c) => unavailableCommands.has(c)).map(commandName));
  return [...new Set(names)];
}

/** The programs the user asked the notice not to name. */
const HIDDEN_PROGRAMS_KEY = "hidden_programs";
function hiddenPrograms(): Set<string> {
  const v = editor.getGlobalState(HIDDEN_PROGRAMS_KEY);
  return new Set(Array.isArray(v) ? v.filter((p): p is string => typeof p === "string") : []);
}

const INSTALL_POPUP_ID = "markdown-compose-install";
/** What the open install popup's rows do: the programs listed, and the
 * text of each row with something to give: a site its row copies, or a
 * command its row types into a terminal. */
let installPopupState: { needed: Needed[]; texts: string[] } | null = null;

/** This computer's platform, learned once: the renderer programs run here
 * (`spawnHostProcess`) whatever the window's authority, so it is this
 * computer's OS (a machine opened on the local authority reports it) and
 * os-release that say which install command to suggest. */
let hostPlatformPromise: Promise<HostPlatform | null> | null = null;
function thisComputer(): Promise<HostPlatform | null> {
  hostPlatformPromise ??= hostPlatform({
    localOs: async () => {
      try {
        const machine = await editor.openMachine({
          filesystem: { kind: "local" },
          spawner: { kind: "local" },
          terminal_wrapper: { kind: "host-shell" },
        });
        const os = machine.platform;
        await machine.close();
        return os;
      } catch {
        return null;
      }
    },
    readLocalFile: async (path) => {
      const text = await editor.readFileAsync(editor.localPath(path));
      return typeof text === "string" ? text : null;
    },
  })
    .catch(() => null)
    .then((host) => {
      // Not learned (the machine didn't open): ask again next time.
      if (host === null) hostPlatformPromise = null;
      return host;
    });
  return hostPlatformPromise;
}

/** The languages of the blocks in a buffer's whole text. */
async function bufferLanguages(bufferId: number): Promise<string[]> {
  const info = editor.getBufferInfo(bufferId);
  const dialect = info ? dialectForPath(info.path) : null;
  if (!dialect) return [];
  const text = await editor.getBufferText(bufferId, 0, prescanByteLimit());
  return dialect.drawnLanguages(text);
}

/** The install help for a buffer's blocks: the programs they need that are
 * not installed (`fromNotice`: those its notice names). Asked for from the
 * palette, it says so too when nothing is missing, and what would run once
 * the folder is trusted. */
async function showInstallHelp(bufferId: number, fromNotice: boolean): Promise<void> {
  const langs = await bufferLanguages(bufferId);
  if (toolsMayRun(bufferId)) await probeLanguages(langs);
  const byProgram = new Map<string, string[]>();
  const add = (program: string, lang: string) => {
    const list = byProgram.get(program) ?? [];
    if (!list.includes(lang)) list.push(lang);
    byProgram.set(program, list);
  };
  const hidden = hiddenPrograms();
  const untrusted = !toolsMayRun(bufferId);
  for (const lang of langs) {
    if (!untrusted) {
      for (const p of missingPrograms(bufferId, lang)) if (!fromNotice || !hidden.has(p)) add(p, lang);
    } else {
      // Not trusted: nothing has been run, so the programs that would be.
      for (const t of listedTools(lang)) {
        if (t.tool.output === "kitty") continue;
        for (const c of toolCommands(t.tool)) add(commandName(c), lang);
      }
    }
  }
  const needed: Needed[] = [...byProgram].map(([program, languages]) => ({ program, languages }));
  if (needed.length === 0) {
    editor.setStatus(editor.t(langs.length > 0 ? "install.none_missing" : "install.no_blocks"));
    return;
  }
  showInstallPopup(needed, untrusted, await thisComputer());
}

/** The popup: a row per program showing its official site, which copies
 * the link when chosen, and one with the command that probably installs it
 * on `host`, which types the command into a new terminal (`typeInTerminal`);
 * then the rows that hide or show the notice. */
function showInstallPopup(needed: Needed[], untrusted: boolean, host: HostPlatform | null): void {
  const { rows, texts } = installRows(
    needed,
    {
      copyUrl: (program, url) => editor.t("install.copy_url", { program, url }),
      maybe: (program, command) => editor.t("install.maybe", { program, command }),
      notOnPath: editor.t("install.not_on_path"),
    },
    (program) => installCommand(program, host),
  );
  if (!untrusted) {
    const hidden = hiddenPrograms();
    const shown = needed.filter((n) => !hidden.has(n.program)).map((n) => n.program);
    const quiet = needed.filter((n) => hidden.has(n.program)).map((n) => n.program);
    if (shown.length > 0) rows.push({ id: "hide", label: editor.t("install.hide", { programs: shown.join(", ") }) });
    if (quiet.length > 0) rows.push({ id: "unhide", label: editor.t("install.unhide", { programs: quiet.join(", ") }) });
  }
  rows.push({ id: "dismiss", label: editor.t("install.dismiss") });
  installPopupState = { needed, texts };
  editor.showActionPopup({
    id: INSTALL_POPUP_ID,
    title: editor.t(untrusted ? "install.title_untrusted" : "install.title"),
    message: untrusted ? editor.t("install.untrusted") : editor.t("install.choose"),
    actions: rows,
  });
}

editor.on("action_popup_result", (data) => {
  if (data.popup_id !== INSTALL_POPUP_ID || !installPopupState) return;
  const state = installPopupState;
  installPopupState = null;
  const id = data.action_id;
  if (id.startsWith("copy:")) {
    const text = state.texts[Number(id.slice("copy:".length))];
    if (text !== undefined) {
      editor.setClipboard(text);
      editor.setStatus(editor.t("install.copied", { command: text }));
    }
  } else if (id.startsWith("type:")) {
    const command = state.texts[Number(id.slice("type:".length))];
    if (command !== undefined) void typeInTerminal(command);
  } else if (id.startsWith("unknown:")) {
    editor.setStatus(editor.t("install.unknown", { program: id.slice("unknown:".length) }));
  } else if (id === "hide" || id === "unhide") {
    setProgramsHidden(state.needed.map((n) => n.program), id === "hide");
  }
});

/** Type an install command into a new terminal, below the document, without
 * running it: the user reads it, and presses Enter there to run it (or
 * edits it, or closes the terminal). The renderer programs run on this
 * computer, so the terminal does too (`local`), even in a window whose
 * terminals otherwise open on an SSH host or in a container. The command is
 * copied instead when the terminal can't be opened. */
async function typeInTerminal(command: string): Promise<void> {
  const copy = () => {
    editor.setClipboard(command);
    editor.setStatus(editor.t("install.copied", { command }));
  };
  let terminal: TerminalResult;
  try {
    terminal = await editor.createTerminal({ direction: "horizontal", ratio: 0.65, focus: true, local: true });
  } catch {
    copy();
    return;
  }
  // Input sent before the shell reads its line can be echoed twice, or
  // land above the prompt: wait (a few seconds at most) until the screen
  // shows something and then stops changing — the prompt, after whatever
  // the shell's startup files print.
  let last = "";
  let steadySince = 0;
  for (let waited = 0; waited < 4000; waited += 50) {
    const screens = await editor.getTerminalScreens();
    const screen = screens.find((s) => s.bufferId === terminal.bufferId);
    const text = screen ? screen.lines.join("\n").trimEnd() : "";
    if (text !== last) {
      last = text;
      steadySince = waited;
    } else if (text !== "" && waited - steadySince >= 300) {
      break;
    }
    await editor.delay(50);
  }
  if (editor.sendTerminalInput(terminal.terminalId, command)) {
    editor.setStatus(editor.t("install.typed", { command }));
  } else {
    copy();
  }
}

/** Stop the notice naming `programs` (`hide`), or let it again. */
function setProgramsHidden(programs: string[], hide: boolean): void {
  const hidden = hiddenPrograms();
  for (const p of programs) {
    if (hide) hidden.add(p);
    else hidden.delete(p);
  }
  editor.setGlobalState(HIDDEN_PROGRAMS_KEY, [...hidden].sort());
  redrawNotices();
}

function markdownInstallHelp(): void {
  const bufferId = editor.getActiveBufferId();
  const info = editor.getBufferInfo(bufferId);
  if (!info || !isComposableFile(info.path)) {
    editor.setStatus(editor.t("status.not_markdown_file"));
    return;
  }
  void showInstallHelp(bufferId, false);
}
registerHandler("markdownInstallHelp", markdownInstallHelp);

/** Whether `lang` has a tool after `t` that could draw it instead. */
function hasLaterTool(doc: number, lang: string, t: NamedTool): boolean {
  const all = toolsFor(doc, lang);
  const at = all.findIndex((c) => c.name === t.name);
  return at >= 0 && at < all.length - 1;
}

/** How long a stopped tool is waited for before its directory is removed. */
const TOOL_KILL_WAIT_MS = 2000;

/** Runs `tool`'s commands in turn, each with its arguments filled from
 * `values`, in `cwd` when given; resolves with the last one's result. A
 * command that can't be started throws `ToolNotRun`; one that fails or runs
 * too long, an `Error`. */
async function runToolSteps(tool: Tool, values: Record<string, string>, cwd?: string): Promise<SpawnResult> {
  const last = tool.then ?? tool;
  const steps = tool.then ? [{ command: tool.command, args: tool.args }, tool.then] : [tool];
  let result: SpawnResult | null = null;
  for (const step of steps) {
    const args = step.args.map((a) => fillPlaceholders(a, values));
    let handle: ProcessHandle<SpawnResult>;
    try {
      handle = cwd === undefined
        ? editor.spawnHostProcess(step.command, args)
        : editor.spawnHostProcess(step.command, args, cwd);
    } catch (e) {
      throw new ToolNotRun(String(e), step.command);
    }
    const done = await Promise.race([handle.result, editor.delay(TOOL_TIMEOUT_MS).then(() => null)]);
    if (done === null) {
      // Stopped, and waited for (a little), before its directory goes.
      await handle.kill();
      await Promise.race([handle.result, editor.delay(TOOL_KILL_WAIT_MS)]);
      throw new Error(`${step.command} took over ${TOOL_TIMEOUT_MS} ms; stopped`);
    }
    if (done.exit_code === -1) throw new ToolNotRun(done.stderr.trim(), step.command);
    // A check's verdict is its exit status: failing is a result, not a failure.
    if (done.exit_code !== 0 && !(tool.output === "check" && step === last)) {
      throw new Error(`${step.command}: ${done.stderr.trim() || `exit code ${done.exit_code}`}`);
    }
    result = done;
  }
  return result!;
}

/** Rendered rows by request key; "pending" while the tool runs, null when it failed. */
const externalCache = new Map<string, ToolRow[] | null | "pending">();
const EXTERNAL_CACHE_LIMIT = 500;
/** Commands that could not be run — not installed, not on PATH, or refused by
 * Workspace Trust. Not run again until a buffer enters preview (compose is
 * turned on, or a composed buffer is opened or shown again) or the settings
 * change: installing a tool, then closing and reopening the document, picks it
 * up without restarting the editor. */
const unavailableCommands = new Set<string>();

/** Forget which commands could not be run, so the next drawing tries them.
 * A program with install help is asked again instead (`probeCommand`), and
 * kept unavailable until it answers: its notice doesn't come and go. */
function retryUnavailableCommands(): void {
  const may = toolsMayRunSomewhere();
  for (const command of [...unavailableCommands]) {
    if (programSite(command) && may) {
      presentCommands.delete(command);
      void probeCommand(command, may);
    } else {
      unavailableCommands.delete(command);
    }
  }
}

/** At most this many tools run at once; more wait for a later redraw. */
const MAX_RUNNING = 4;
let running = 0;
/** A request was turned away for want of a free slot: redraw once one frees. */
let deferred = false;
/** A tool still running after this long is stopped, and its block left as source. */
const TOOL_TIMEOUT_MS = 15_000;

// A new path for a command, or a new command: try it now.
editor.on("config_changed", () => {
  retryUnavailableCommands();
  stopUnusedLilypondSessions();
  redrawIfPicturesChanged();
});

/** Whether the setting let pictures be drawn, when last asked. */
let lastPicturesAllowed = picturesAllowed();

/** The setting turned pictures on or off (or the terminal came to draw
 * pixels, or stopped, under "pixels"): the composed documents are drawn
 * again, their pictures taken away or asked for, and their notices say
 * what the tools now used need. */
function redrawIfPicturesChanged(): void {
  const allowed = picturesAllowed();
  if (allowed === lastPicturesAllowed) return;
  lastPicturesAllowed = allowed;
  for (const b of editor.listBuffers()) {
    if (isComposingInAnySplit(b.id)) editor.clearVirtualTextNamespace(b.id, IMAGE_NS);
  }
  redrawNotices();
}

/** "Markdown: Toggle Pictures": turn the pictures off in the active
 * document, or on again. Where the setting keeps them off, it says so. */
function markdownTogglePictures(): void {
  const bufferId = editor.getActiveBufferId();
  const info = editor.getBufferInfo(bufferId);
  if (!info || !isComposableFile(info.path)) {
    editor.setStatus(editor.t("status.not_markdown_file"));
    return;
  }
  if (!picturesAllowed()) {
    editor.setStatus(editor.t("status.pictures_off_in_settings"));
    return;
  }
  const hide = !picturesHidden.has(bufferId);
  if (hide) picturesHidden.add(bufferId);
  else picturesHidden.delete(bufferId);
  editor.clearVirtualTextNamespace(bufferId, IMAGE_NS);
  editor.refreshLines(bufferId);
  editor.setStatus(editor.t(hide ? "status.pictures_hidden" : "status.pictures_shown"));
}
registerHandler("markdownTogglePictures", markdownTogglePictures);

// A project was trusted (or no longer is): the tools that waited for it run,
// or the drawings they made give way to the blocks' text.
editor.on("trust_changed", () => {
  if (!toolsMayRunSomewhere()) {
    stopLspServers();
    stopLilypondSessions();
  }
  retryUnavailableCommands();
  for (const b of editor.listBuffers()) {
    if (!isComposingInAnySplit(b.id)) continue;
    editor.refreshLines(b.id);
    void trustNotice.refresh(b.id);
  }
});

// The notice's buttons: Workspace Trust, the install help, or putting it away.
editor.on("action_popup_result", (data) => trustNotice.answer(data.popup_id, data.action_id));

// Pictures came to be drawn in pixels, or stopped being (the terminal said
// how it draws them, another of a session's clients took over, or the
// setting changed): a tool that requires `pixels` may now draw its blocks or
// no longer, so every composed document is drawn again with the tools that
// fit.
editor.on("terminal_graphics_changed", () => {
  for (const b of editor.listBuffers()) {
    if (isComposingInAnySplit(b.id)) editor.refreshLines(b.id);
  }
  redrawIfPicturesChanged();
});

/**
 * The rows an external tool draws for `source`, or null when there is no
 * tool, it failed, or its output has not arrived yet. A request not yet
 * made is started, and `bufferId`'s lines are redrawn when it is in; with
 * no `bufferId` (measuring text, or a block whose source the cursor is
 * showing) only output already in hand is used and nothing is started.
 */
function externalRows(
  lang: string, source: string, width: number, bufferId: number | null, chosen?: NamedTool,
): ToolRow[] | null {
  // Only a text tool prints rows; `$…$` and `$$` math take the first text
  // tool on the `math` list that hasn't failed on the formula.
  const t = chosen ?? textTool(bufferId, lang, source, width);
  if (!t || t.tool.output !== "text") return null;
  const input = toolInput(t.tool, lang, source, width);
  const key = toolKey("text", lang, t, input, width);
  const hit = externalCache.get(key);
  if (hit !== undefined) return hit === "pending" ? null : hit;
  if (bufferId === null) return null;
  if (running >= MAX_RUNNING) {
    deferred = true;
    return null;
  }
  if (externalCache.size >= EXTERNAL_CACHE_LIMIT) externalCache.clear();
  externalCache.set(key, "pending");
  running++;
  void runExternal(bufferId, lang, t, input, width).then(async (rows) => {
    running--;
    // `undefined`: not run at all (refused); asked again on a later redraw.
    if (rows === undefined) externalCache.delete(key);
    else externalCache.set(key, rows);
    const retryDeferred = deferred;
    deferred = false;
    // Nothing drawn: redrawn only when a later tool may draw it instead.
    if (!rows && !retryDeferred && !(rows === null ? hasLaterTool(bufferId, lang, t) : toolsFor(bufferId, lang).length > 0)) return;
    editor.refreshLines(bufferId);
    // Several tools finishing together ask for several refreshes, and one
    // asked for while another is being drawn can be folded into it before
    // this result is read. Asking once more a moment later draws it.
    await editor.delay(100);
    editor.refreshLines(bufferId);
  });
  return null;
}

// -----------------------------------------------------------------------------
// Checks: a tool that checks a block (`output: "check"`)
// -----------------------------------------------------------------------------
//
// The block stays code, highlighted as its language; under it, in its frame,
// go what the tool printed and the verdict, read from its exit status. A
// message about the block's file (`input-3.lean:9:14: error: …`) names the
// line of the document instead.

/** Virtual lines under a checked block: the check's report. */
const CHECK_NS = "md-check";

/** What a check printed, the input file's path in it replaced by `FILE_MARK`,
 * and whether it passed. */
type CheckResult = {
  output: string;
  passed: boolean;
  /** What a language server reported, each with its kind and line; when set
   * it is the report, and `output` is unused. */
  messages?: CheckMessage[];
};
/** A server's message about the block: `line` is 1-based in the block. */
type CheckMessage = { line: number; severity: "error" | "warning" | "info"; text: string };
const FILE_MARK = "\u0001";

/** Results by request key; "pending" while the tool runs, null when it could
 * not be run or ran too long. */
const checkCache = new Map<string, CheckResult | null | "pending">();

/** The result of checking `source` with `t`, or null when it isn't in yet. A
 * check not yet made is started, and `bufferId`'s lines are redrawn when it is
 * in; with no `bufferId` (the cursor is in the block) nothing is started. */
function checkResult(
  lang: string, t: NamedTool, source: string, width: number, bufferId: number | null,
  place = "",
): CheckResult | null {
  const input = toolInput(t.tool, lang, source, width);
  const key = toolKey("check", lang, t, input, width);
  const hit = checkCache.get(key);
  if (hit !== undefined) return hit === "pending" ? null : hit;
  if (bufferId === null) return null;
  if (running >= MAX_RUNNING) {
    deferred = true;
    return null;
  }
  if (checkCache.size >= EXTERNAL_CACHE_LIMIT) checkCache.clear();
  checkCache.set(key, "pending");
  running++;
  void runCheck(bufferId, lang, t, input, width, place).then(async (result) => {
    running--;
    // `undefined`: not run at all (refused); asked again on a later redraw.
    if (result === undefined) checkCache.delete(key);
    else checkCache.set(key, result);
    deferred = false;
    editor.refreshLines(bufferId);
    await editor.delay(100);
    editor.refreshLines(bufferId);
  });
  return null;
}

/** How long typing in a checked block has to pause before what it now
 * holds is checked: a check per keystroke would mostly report the line still
 * being typed. */
const CHECK_DEBOUNCE_MS = 300;

/** Each checked block's latest report, by place, kept up while the block is
 * edited and until the check of its new text is in. */
const lastCheckReports = new Map<string, CheckResult>();
const LAST_CHECK_REPORTS_LIMIT = 200;

/** The text each place's debounce waits on; a newer text replaces it, and
 * the older wait then ends without checking. */
const checkWaits = new Map<string, string>();

/** The report to show for a checked block at `place`: its text's own when
 * it is in, else the block's latest. The text's check starts now when the
 * cursor is elsewhere, or once typing in the block pauses. */
function checkReport(
  place: string, lang: string, t: NamedTool, source: string, width: number,
  bufferId: number, cursorIn: boolean,
): { report: CheckResult | null; busy: boolean } {
  const result = checkResult(lang, t, source, width, cursorIn ? null : bufferId, place);
  if (result) {
    spinners.delete(place);
    lastCheckReports.delete(place);
    lastCheckReports.set(place, result);
    if (lastCheckReports.size > LAST_CHECK_REPORTS_LIMIT) {
      lastCheckReports.delete(lastCheckReports.keys().next().value!);
    }
    return { report: result, busy: false };
  }
  if (cursorIn && checkWaits.get(place) !== source) {
    checkWaits.set(place, source);
    void editor.delay(CHECK_DEBOUNCE_MS).then(() => {
      if (checkWaits.get(place) !== source) return;
      checkWaits.delete(place);
      // Started now: redrawn, to show it running (or its result, if known).
      checkResult(lang, t, source, width, bufferId, place);
      editor.refreshLines(bufferId);
    });
  }
  const busy = checkRunning(lang, t, source, width);
  if (busy) spin(place, bufferId);
  else spinners.delete(place);
  return { report: lastCheckReports.get(place) ?? null, busy };
}

/** Whether the check of `source` with `t` is running now. */
function checkRunning(lang: string, t: NamedTool, source: string, width: number): boolean {
  return checkCache.get(toolKey("check", lang, t, toolInput(t.tool, lang, source, width), width)) === "pending";
}

/** A running check turns this in its divider, a frame every `SPINNER_MS`. */
const SPINNER = "⠋⠙⠹⠸⠼⠴⠦⠧⠇⠏";
const SPINNER_MS = 80;
/** Blocks whose check is running, by place: their buffer, and when each was
 * last drawn. */
const spinners = new Map<string, { bufferId: number; seen: number }>();
let spinnerTurning = false;

function spinnerFrame(): string {
  return SPINNER[Math.floor(Date.now() / SPINNER_MS) % SPINNER.length];
}

/** Keeps the block at `place` redrawn while its check runs, so its spinner
 * turns. A block not drawn for a second (scrolled away, deleted) is let go. */
function spin(place: string, bufferId: number): void {
  spinners.set(place, { bufferId, seen: Date.now() });
  if (spinnerTurning) return;
  spinnerTurning = true;
  void (async () => {
    while (spinners.size > 0) {
      await editor.delay(SPINNER_MS);
      const now = Date.now();
      const buffers = new Set<number>();
      for (const [p, s] of spinners) {
        if (now - s.seen > 1000) spinners.delete(p);
        else buffers.add(s.bufferId);
      }
      for (const b of buffers) editor.refreshLines(b);
    }
    spinnerTurning = false;
  })();
}

/** Runs a check on `input`, always given as a file; resolves with what it
 * printed (out, then err) and its verdict, null when it failed to finish, or
 * undefined when it could not be started. */
async function runCheck(
  doc: number, lang: string, t: NamedTool, input: string, width: number, place = "",
): Promise<CheckResult | null | undefined> {
  // A check tool's server is a language server (`parseTool`).
  const server = t.tool.server;
  if (server === "lsp" || server === "lean") return serverCheck(doc, lang, t, server, input, place);
  const values = { width: String(width), lang, source: input, theme_fg: themeHex("fg"), theme_bg: themeHex("bg") };
  try {
    return await withInputFile(lang, input, async (file) => {
      const result = await runToolSteps(t.tool, { ...values, file });
      const printed = [result.stdout, result.stderr].filter((o) => o.trim() !== "").join("\n");
      return { output: printed.split(file).join(FILE_MARK), passed: result.exit_code === 0 };
    });
  } catch (e) {
    if (e instanceof ToolNotRun) {
      noteNotRun(doc, lang, e.command, e.message);
      return undefined;
    }
    editor.debug(`markdown_compose: ${t.name} did not finish: ${String(e)}`);
    return null;
  }
}

// -----------------------------------------------------------------------------
// Checks by a language server (`server`)
// -----------------------------------------------------------------------------
//
// A check tool that is a language server is started once, the first time a
// block needs it, and kept running: each block is a document it was sent, and
// a change to the block is sent as the document's next version. The server
// keeps what it learned (Lean: the imports it loaded, and what it already
// checked above the first changed line), so a check is the work the change
// needs, not a program starting from nothing.
//
// A check ends on the server's word that the document's diagnostics are
// complete, never on a guess:
// - "lsp": a `textDocument/diagnostic` request (LSP pull diagnostics), whose
//   reply is the document's diagnostics. A server that doesn't offer it
//   (`diagnosticProvider`) can't be used.
// - "lean": Lean's `textDocument/waitForDiagnostics` request, answered once
//   the version is checked and its diagnostics sent. Messages come in order,
//   so when the answer arrives the diagnostics last published for the
//   document are the version's (none published: it has none).
// The check passes when none is an error.

type ServerKind = "lsp" | "lean";

type LspDiagnostic = {
  range: { start: { line: number; character: number } };
  severity?: number;
  message: string;
};

type LspServer = {
  kind: ServerKind;
  pid: number;
  handle: ProcessHandle<BackgroundProcessResult>;
  /** What it printed that isn't a whole message yet. */
  pending: string;
  nextId: number;
  /** Requests waiting on an answer: given the result, or null for an error
   * answer (or the server ending). */
  replies: Map<number, (result: unknown) => void>;
  /** Answered `initialize` (and, for "lsp", offers pull diagnostics). */
  ready: Promise<boolean>;
  /** Its documents by block place: uri and last version sent. */
  docs: Map<string, { uri: string; version: number }>;
  /** The diagnostics it last published, by uri. */
  published: Map<string, LspDiagnostic[]>;
};

/** Running servers by command line. */
const lspServers = new Map<string, LspServer>();
/** By process id, for its output. */
const lspServersByPid = new Map<number, LspServer>();
let nextServerDoc = 0;

function lspSend(server: LspServer, message: Record<string, unknown>): void {
  const body = JSON.stringify({ jsonrpc: "2.0", ...message });
  editor.writeProcessStdin(server.pid, `Content-Length: ${utf8Length(body)}\r\n\r\n${body}`);
}

function lspRequest(server: LspServer, method: string, params: unknown): Promise<unknown> {
  const id = server.nextId++;
  return new Promise((resolve) => {
    server.replies.set(id, resolve);
    lspSend(server, { id, method, params });
  });
}

/** The whole messages at the front of what `server` printed, taken off it.
 * A message is a header naming its body's length in bytes, then the body. */
function lspMessages(server: LspServer): Array<Record<string, unknown>> {
  const out: Array<Record<string, unknown>> = [];
  for (;;) {
    const head = server.pending.indexOf("\r\n\r\n");
    if (head < 0) break;
    const length = /^Content-Length:\s*(\d+)\s*$/im.exec(server.pending.slice(0, head));
    if (!length) {
      // Not the protocol: the server is of no use.
      editor.debug("markdown_compose: a language server sent a message with no length; stopping it");
      void server.handle.kill();
      server.pending = "";
      break;
    }
    const want = Number(length[1]);
    let i = head + 4;
    let bytes = 0;
    while (bytes < want && i < server.pending.length) {
      const c = server.pending.charCodeAt(i);
      if (c >= 0xd800 && c <= 0xdbff) { bytes += 4; i += 2; }
      else { bytes += c < 0x80 ? 1 : c < 0x800 ? 2 : 3; i++; }
    }
    if (bytes < want) break;
    const body = server.pending.slice(head + 4, i);
    server.pending = server.pending.slice(i);
    out.push(JSON.parse(body) as Record<string, unknown>);
  }
  return out;
}

registerHandler("markdown_compose_lsp_stdout", (data: { process_id: number; data: string }) => {
  const server = lspServersByPid.get(data.process_id);
  if (server) {
    server.pending += data.data;
    for (const message of lspMessages(server)) lspHandle(server, message);
    return;
  }
  const session = lilypondSessionsByPid.get(data.process_id);
  if (session) lilypondHear(session, data.data);
});
editor.on("onProcessStdout", "markdown_compose_lsp_stdout");
registerHandler("markdown_compose_session_stderr", (data: { process_id: number; data: string }) => {
  const session = lilypondSessionsByPid.get(data.process_id);
  if (session) session.said = (session.said + data.data).slice(-LILYPOND_SAID_MAX);
});
editor.on("onProcessStderr", "markdown_compose_session_stderr");

function lspHandle(server: LspServer, message: Record<string, unknown>): void {
  const method = typeof message.method === "string" ? message.method : null;
  if (method === null) {
    // An answer to a request of ours.
    const reply = server.replies.get(message.id as number);
    server.replies.delete(message.id as number);
    reply?.(message.error !== undefined ? null : message.result ?? {});
    return;
  }
  // A request of the server's (registering a capability, asking for a
  // refresh), each of which has no result: answered so.
  if (message.id !== undefined) lspSend(server, { id: message.id, result: null });
  if (method === "textDocument/publishDiagnostics") {
    const params = message.params as { uri: string; diagnostics: LspDiagnostic[] };
    server.published.set(params.uri, params.diagnostics);
  }
}

/** `t`'s server, started if it isn't running. Throws `ToolNotRun` when it
 * can't be started. */
function lspServer(t: NamedTool, kind: ServerKind): LspServer {
  const key = [t.tool.command, ...t.tool.args].join("\u0000");
  const running = lspServers.get(key);
  if (running) return running;
  let handle: ProcessHandle<BackgroundProcessResult>;
  try {
    handle = editor.spawnBackgroundProcess(t.tool.command, t.tool.args, "", true);
  } catch (e) {
    throw new ToolNotRun(String(e), t.tool.command);
  }
  const server: LspServer = {
    kind, pid: handle.processId, handle, pending: "", nextId: 1, replies: new Map(),
    ready: Promise.resolve(false), docs: new Map(), published: new Map(),
  };
  lspServers.set(key, server);
  lspServersByPid.set(server.pid, server);
  const exited = handle.result.then(() => {
    lspServers.delete(key);
    lspServersByPid.delete(server.pid);
    for (const reply of server.replies.values()) reply(null);
    server.replies.clear();
  });
  server.ready = Promise.race([
    lspRequest(server, "initialize", {
      processId: null,
      rootUri: null,
      workspaceFolders: null,
      capabilities: { textDocument: { publishDiagnostics: { versionSupport: true }, diagnostic: {} } },
    }).then((reply) => {
      const capabilities = (reply as { capabilities?: Record<string, unknown> } | null)?.capabilities;
      if (!capabilities || (kind === "lsp" && !capabilities.diagnosticProvider)) return false;
      lspSend(server, { method: "initialized", params: {} });
      return true;
    }),
    exited.then(() => false),
    editor.delay(TOOL_TIMEOUT_MS).then(() => false),
  ]);
  void server.ready.then((ok) => {
    if (!ok) void handle.kill();
  });
  return server;
}

/** Checks `input` with `t`'s server as the document at `place`: resolves
 * like `runCheck` (undefined also when a newer text of the block overtook
 * it). */
async function serverCheck(
  bufferId: number, lang: string, t: NamedTool, kind: ServerKind, input: string, place: string,
): Promise<CheckResult | null | undefined> {
  let server: LspServer;
  try {
    server = lspServer(t, kind);
  } catch (e) {
    if (e instanceof ToolNotRun) noteNotRun(bufferId, lang, e.command, e.message);
    return undefined;
  }
  if (!(await server.ready)) {
    noteNotRun(bufferId, lang, t.tool.command, kind === "lsp"
      ? "did not start as a language server that gives diagnostics on request"
      : "did not start as a language server");
    return undefined;
  }
  let doc = server.docs.get(place);
  const version = (doc?.version ?? 0) + 1;
  if (!doc) {
    const ext = lang.replace(/[^a-z0-9_+-]/gi, "") || "txt";
    const path = editor.pathJoin(editor.getDataDir(), "markdown_compose", "renderer-input", `block-${nextServerDoc++}.${ext}`)
      .replace(/\\/g, "/");
    doc = { uri: `file://${path.startsWith("/") ? "" : "/"}${encodeURI(path)}`, version };
    server.docs.set(place, doc);
    lspSend(server, {
      method: "textDocument/didOpen",
      params: { textDocument: { uri: doc.uri, languageId: lang, version, text: input } },
    });
  } else {
    doc.version = version;
    lspSend(server, {
      method: "textDocument/didChange",
      params: { textDocument: { uri: doc.uri, version }, contentChanges: [{ text: input }] },
    });
  }
  const uri = doc.uri;
  const answered = kind === "lsp"
    ? lspRequest(server, "textDocument/diagnostic", { textDocument: { uri } })
    : lspRequest(server, "textDocument/waitForDiagnostics", { uri, version });
  const reply = await Promise.race([answered, editor.delay(TOOL_TIMEOUT_MS).then(() => undefined)]);
  if (doc.version !== version) return undefined;
  if (reply === undefined || reply === null) {
    editor.debug(`markdown_compose: ${t.name} gave no diagnostics for the block`);
    return null;
  }
  const diagnostics = kind === "lsp"
    ? ((reply as { items?: LspDiagnostic[] }).items ?? [])
    : (server.published.get(uri) ?? []);
  const messages: CheckMessage[] = [...diagnostics]
    .sort((a, b) => a.range.start.line - b.range.start.line || a.range.start.character - b.range.start.character)
    .map((d) => ({
      line: d.range.start.line + 1,
      severity: d.severity === 1 ? "error" : d.severity === 2 ? "warning" : "info",
      text: d.message,
    }));
  return { output: "", passed: !messages.some((m) => m.severity === "error"), messages };
}

/** Stops every language server (the folder is no longer trusted). */
function stopLspServers(): void {
  for (const server of lspServers.values()) void server.handle.kill();
}

// -----------------------------------------------------------------------------
// Pictures by a kept-running LilyPond (`server: "lilypond"`)
// -----------------------------------------------------------------------------
//
// LilyPond spends about two seconds starting (loading Guile, its Scheme and
// its fonts) and a fraction of one engraving a block. A png tool with
// `server: "lilypond"` is LilyPond's Scheme sandbox (`scheme-sandbox`), run
// with the tool's options (`--png`, `-dcrop`, …) once and kept running; each
// drawing is the block's file compiled in it. The tool's options give the
// output its form: the picture is the cropped PNG LilyPond writes, moved to
// `{out}`. A drawing ends when the session says so, with a line of its own
// after the compile returns: `\u0001<id> ok` or `\u0001<id> fail`.

/** Compiles `file` in `dir` and moves the cropped PNG it makes to `out`;
 * says `\u0001<id> ok`, or `\u0001<id> fail` when the file has errors or no
 * picture came of it. Each file is compiled in a module of its own, as when
 * LilyPond is given several files. */
const LILYPOND_DRIVER = `
(define (fresh-draw id dir file out)
  (let ((ok (catch #t
              (lambda ()
                (chdir dir)
                (ly:parse-file file)
                (let* ((dot (string-rindex file #\\.))
                       (png (string-append (if dot (substring file 0 dot) file) ".cropped.png")))
                  (and (file-exists? png) (begin (rename-file png out) #t))))
              (lambda args #f))))
    (display (string-append "\\n\\x01" (number->string id) (if ok " ok" " fail") "\\n"))
    (force-output)))
(display "\\n\\x010 ok\\n")
(force-output)
`;

/** How much of what a session last printed to stderr is kept, for saying
 * why a drawing failed. */
const LILYPOND_SAID_MAX = 4000;

type LilyPondSession = {
  pid: number;
  handle: ProcessHandle<BackgroundProcessResult>;
  /** What it printed that isn't a whole line yet. */
  pending: string;
  /** What it printed to stderr lately (LilyPond's messages). */
  said: string;
  nextId: number;
  /** Drawings waiting on their line: true for ok, false for fail or the
   * session ending. */
  jobs: Map<number, (ok: boolean) => void>;
  /** Said `\u0001 0 ok`: the driver is loaded. */
  ready: Promise<boolean>;
  /** The drawings, one after another. */
  queue: Promise<unknown>;
  /** Not ended: a drawing queued behind one that stopped it is drawn by the
   * next session. */
  alive: boolean;
};

/** How long LilyPond may take to start: the first run on a computer also
 * builds its font cache. */
const LILYPOND_START_TIMEOUT_MS = 90_000;

/** A drawing the session ended before (`lilypondDraw`): asked for again. */
class LilyPondSessionLost extends Error {}

/** Running sessions by command line. */
const lilypondSessions = new Map<string, LilyPondSession>();
/** By process id, for their output. */
const lilypondSessionsByPid = new Map<number, LilyPondSession>();

/** A session's stdout: the lines that end its drawings. */
function lilypondHear(session: LilyPondSession, text: string): void {
  session.pending += text;
  const done = /\u0001(\d+) (ok|fail)\n/g;
  let end = 0;
  for (let m = done.exec(session.pending); m !== null; m = done.exec(session.pending)) {
    const id = Number(m[1]);
    const job = session.jobs.get(id);
    session.jobs.delete(id);
    job?.(m[2] === "ok");
    end = done.lastIndex;
  }
  // Keep what may be the start of a line not whole yet.
  const open = session.pending.lastIndexOf("\u0001");
  session.pending = open >= end ? session.pending.slice(open) : "";
}

/** `t`'s session, started if it isn't running. Throws `ToolNotRun` when it
 * can't be started. */
function lilypondSession(t: NamedTool): LilyPondSession {
  const key = [t.tool.command, ...t.tool.args].join("\u0000");
  const running = lilypondSessions.get(key);
  if (running) return running;
  let handle: ProcessHandle<BackgroundProcessResult>;
  try {
    handle = editor.spawnBackgroundProcess(t.tool.command, t.tool.args, "", true);
  } catch (e) {
    throw new ToolNotRun(String(e), t.tool.command);
  }
  const session: LilyPondSession = {
    pid: handle.processId, handle, pending: "", said: "", nextId: 1, jobs: new Map(),
    ready: Promise.resolve(false), queue: Promise.resolve(), alive: true,
  };
  lilypondSessions.set(key, session);
  lilypondSessionsByPid.set(session.pid, session);
  const exited = handle.result.then(() => {
    session.alive = false;
    lilypondSessions.delete(key);
    lilypondSessionsByPid.delete(session.pid);
    for (const job of session.jobs.values()) job(false);
    session.jobs.clear();
  });
  session.ready = Promise.race([
    new Promise<boolean>((resolve) => {
      session.jobs.set(0, resolve);
      editor.writeProcessStdin(session.pid, LILYPOND_DRIVER);
    }),
    exited.then(() => false),
    editor.delay(LILYPOND_START_TIMEOUT_MS).then(() => false),
  ]);
  void session.ready.then((ok) => {
    if (!ok) void handle.kill();
  });
  return session;
}

/** A Scheme string of `text`. */
function schemeString(text: string): string {
  return `"${text.replace(/\\/g, "\\\\").replace(/"/g, '\\"')}"`;
}

/** Draws `file` (in `dir`) to `out` with `t`'s LilyPond session, as
 * `runToolSteps` would with its command: throws `ToolNotRun` when the
 * session can't be started, an `Error` when the drawing fails. */
async function lilypondDraw(t: NamedTool, dir: string, file: string, out: string): Promise<void> {
  const session = lilypondSession(t);
  if (!(await session.ready)) {
    throw new ToolNotRun(`${session.said.trim() || "did not start"}`, t.tool.command);
  }
  // One drawing at a time: each waits for the one before.
  const drawn = session.queue.then(() => {
    if (!session.alive) return false;
    const id = session.nextId++;
    session.said = "";
    const finished = new Promise<boolean>((resolve) => session.jobs.set(id, resolve));
    editor.writeProcessStdin(
      session.pid, `(fresh-draw ${id} ${schemeString(dir)} ${schemeString(file)} ${schemeString(out)})\n`,
    );
    return Promise.race([finished, editor.delay(TOOL_TIMEOUT_MS).then(() => null)]);
  });
  session.queue = drawn;
  const ok = await drawn;
  if (ok === null) {
    void session.handle.kill();
    throw new Error(`${t.tool.command} took over ${TOOL_TIMEOUT_MS} ms; stopped`);
  }
  if (!ok && !session.alive) throw new LilyPondSessionLost(`${t.tool.command} ended before drawing it`);
  if (!ok) throw new Error(`${t.tool.command}: ${session.said.trim() || "no picture"}`);
}

/** The sessions of LilyPond command lines no tool has now (the tool
 * changed or went, or the setting turned pictures off), stopped. */
function stopUnusedLilypondSessions(): void {
  const used = new Set<string>();
  const pictures = picturesAllowed();
  for (const tool of toolTable().tools.values()) {
    if (tool.output === "png" && !pictures) continue;
    if (tool.server === "lilypond") used.add([tool.command, ...tool.args].join("\u0000"));
  }
  for (const [key, session] of lilypondSessions) {
    if (!used.has(key)) void session.handle.kill();
  }
}

/** Stops every LilyPond session (the folder is no longer trusted). */
function stopLilypondSessions(): void {
  for (const session of lilypondSessions.values()) void session.handle.kill();
}

/** `text` in rows at most `width` columns, a long line carried on to the next
 * with an indent, each in `fg` (its own colours kept). */
function wrappedRows(text: string, width: number, fg?: TokenColor): ToolRow[] {
  const rows: ToolRow[] = [];
  let rest = text;
  let indent = "";
  do {
    let chunk = "";
    for (const ch of rest) {
      if (displayWidth(indent + chunk + ch) > width) break;
      chunk += ch;
    }
    if (chunk === "") chunk = [...rest][0] ?? "";
    // Break after the last space that fits, where there is one.
    const space = chunk.lastIndexOf(" ");
    if (chunk.length < rest.length && space > 0) chunk = chunk.slice(0, space + 1);
    rest = rest.slice(chunk.length);
    if (indent !== "") chunk = chunk.trimStart();
    const row = parseToolRow(indent + chunk);
    if (fg && row.spans.length === 0 && row.text !== "") row.spans.push({ start: 0, end: row.text.length, fg });
    rows.push(row);
    indent = "  ";
  } while (rest !== "");
  return rows;
}

/** The most rows of what a check printed that are shown; a tool that says
 * more ends in a count of the rest. */
const CHECK_REPORT_ROWS = 10;

/** The rows a check's result draws under its block's divider: what the tool
 * printed (its messages naming lines of the document, whose first body line
 * is `firstLine`, 1-based), at most `CHECK_REPORT_ROWS` of them, and the
 * verdict. */
function checkReportRows(result: CheckResult, command: string, firstLine: number, width: number): ToolRow[] {
  const rows: ToolRow[] = [];
  const at = new RegExp(`${FILE_MARK}:(\\d+):(\\d+):\\s*`, "g");
  let warned = false;
  // A server's messages come with their kind and line. A problem's first
  // line is coloured by its kind, and the lines after it (the terms and
  // types it is about, the goal) are set in under it.
  for (const m of result.messages ?? []) {
    const lines = m.text.replace(/\s+$/, "").split("\n");
    if (m.severity === "info") {
      for (const line of lines) rows.push(...wrappedRows(line, width));
      continue;
    }
    warned ||= m.severity === "warning";
    const where = editor.t("check.line", { line: String(firstLine + m.line - 1) });
    rows.push(...wrappedRows(`${where}: ${m.severity}: ${lines[0]}`, width,
      m.severity === "error" ? "LightRed" : "Yellow"));
    for (const line of lines.slice(1)) rows.push(...wrappedRows(`  ${line}`, width));
  }
  for (const raw of result.output.replace(/\r/g, "").replace(/\s+$/, "").split("\n")) {
    if (raw.trim() === "" && rows.length === 0) continue;
    at.lastIndex = 0;
    const line = raw
      .replace(at, (_m, l: string) => `${editor.t("check.line", { line: String(firstLine + Number(l) - 1) })}: `)
      .split(FILE_MARK).join("");
    const error = /\berror\b/i.test(line);
    const warning = !error && /\bwarning\b/i.test(line);
    warned ||= warning;
    rows.push(...wrappedRows(line, width, error ? "LightRed" : warning ? "Yellow" : undefined));
  }
  if (rows.length > CHECK_REPORT_ROWS) {
    const more = rows.length - (CHECK_REPORT_ROWS - 1);
    rows.splice(CHECK_REPORT_ROWS - 1);
    rows.push(...wrappedRows(editor.t("check.more", { count: String(more) }), width, "DarkGray"));
  }
  if (rows.length > 0) rows.push(EMPTY_ROW);
  const [key, fg] = !result.passed
    ? ["check.failed", "LightRed"]
    : warned ? ["check.warnings", "Yellow"] : ["check.passed", "LightGreen"];
  const verdict = wrappedRows(editor.t(key, { command }), width, fg as TokenColor);
  for (const row of verdict) row.spans.forEach((sp) => (sp.bold = true));
  rows.push(...verdict);
  return rows;
}

// -----------------------------------------------------------------------------
// Pictures: an image on a line of its own, read by the editor itself, or
// drawn by the `image` program for a format it doesn't read
// -----------------------------------------------------------------------------

/** Virtual lines (and so pictures) under image lines. */
const IMAGE_NS = "md-image";
/** The tallest a picture is drawn, in rows. */
const IMAGE_MAX_ROWS = 20;
/** A picture being read or drawn. Each request has its own, so only the
 * request still wanted keeps its result: one let go of (its file changed,
 * the cache was cleared) and asked for again may finish after the new one. */
class Pending {
  private readonly pending = true;
}
/** Pictures by request; a `Pending` while being read or drawn, null when
 * there is none. */
const pictureCache = new Map<string, Picture | null | Pending>();
const PICTURE_CACHE_LIMIT = 100;

/** Pictures being read or drawn, at most `MAX_LOADING` at once; the rest
 * wait, the newest first (the lines in view now). Past `MAX_WAITING` the
 * oldest waiting is dropped, from lines likely scrolled past: its line asks
 * again when it is drawn, and every picture done redraws the lines in view.
 * However many images a page names, few are in memory at once. */
const MAX_LOADING = 2;
const MAX_WAITING = 8;
let loading = 0;
const waiting: { key: string; request: Pending; start: () => Promise<void> }[] = [];

/** `start`, for `request` of the picture `key`, once a place is free. */
function queuePicture(key: string, request: Pending, start: () => Promise<void>): void {
  waiting.push({ key, request, start });
  if (waiting.length > MAX_WAITING) {
    const dropped = waiting.shift()!;
    if (pictureCache.get(dropped.key) === dropped.request) pictureCache.delete(dropped.key);
  }
  startPictures();
}

function startPictures(): void {
  while (loading < MAX_LOADING && waiting.length > 0) {
    const job = waiting.pop()!;
    // Let go of since it was asked for (`forgetPictures`): not wanted.
    if (pictureCache.get(job.key) !== job.request) continue;
    loading++;
    job.start().finally(() => {
      loading--;
      startPictures();
    });
  }
}
/** The picture each drawn block last showed, by buffer, language and where
 * the block's opening fence starts. While a block's new source is being
 * drawn, or doesn't draw (half typed in the source pane of dual mode, say),
 * it keeps showing this one rather than falling back to its code. Keyed by
 * position, not by counting blocks: the lines come in batches of what
 * changed, so a block's index among the blocks in a batch isn't its own. */
const lastBlockPictures = new Map<string, Picture>();
/** Positions shift as text above a block is edited, leaving entries no
 * block will look up again: keep the most recent ones. */
const LAST_BLOCK_PICTURES_LIMIT = 200;

/** Image files the `image` program is run on. Others (an `.svg`, a `.pdf`)
 * keep the line naming them: a document can name any file, and a program
 * that falls back to a general converter for formats it doesn't read itself
 * shouldn't be handed whatever a document points at. */
const IMAGE_EXTENSIONS = new Set(["png", "jpg", "jpeg", "gif", "webp", "bmp", "tif", "tiff"]);

/** Whether the active window's files are on this computer, where the `image`
 * program runs. */
function filesAreLocal(): boolean {
  const id = editor.activeWindow();
  const window = editor.listWindows().find((w) => w.id === id);
  return window === undefined || !window.remote;
}

/** The pictures cache let go of: placed pictures stay shown, the handles
 * are released. */
function forgetPictures(): void {
  for (const entry of pictureCache.values()) {
    if (entry !== null && !(entry instanceof Pending)) editor.releaseProgramImage(entry.handle);
  }
  pictureCache.clear();
  lastBlockPictures.clear();
}

/** Drawings asked for again after their LilyPond session ended under them
 * (`LilyPondSessionLost`): only once, in case it is the drawing that ends it. */
const lostOnce = new Set<string>();

/** Room in the pictures cache for another: the oldest it holds let go of,
 * but not the ones being drawn or a block's last picture (still shown, and
 * shown again while its next is drawn). A picture that follows the cursor
 * is drawn for each place it moves to, so the cache fills fast. */
function makeRoomForPicture(): void {
  if (pictureCache.size < PICTURE_CACHE_LIMIT) return;
  const shown = new Set<Picture>(lastBlockPictures.values());
  for (const [key, entry] of pictureCache) {
    if (pictureCache.size < PICTURE_CACHE_LIMIT * 0.75) break;
    if (entry instanceof Pending || (entry !== null && shown.has(entry))) continue;
    if (entry !== null) editor.releaseProgramImage(entry.handle);
    pictureCache.delete(key);
  }
}

/** The pictures of image file `path` let go of, so the next drawing of
 * its lines captures it again. */
function forgetPicturesOf(path: string): void {
  for (const [key, entry] of pictureCache) {
    if (key.split("\u0000")[2] !== path) continue;
    if (entry !== null && !(entry instanceof Pending)) editor.releaseProgramImage(entry.handle);
    pictureCache.delete(key);
  }
}

// The image files composed documents show, followed on disk
// (`watchPath`), so a picture is drawn again when its file changes: by
// path, the watch's handle (null while it is asked for, or when it could
// not be set up) and the buffers showing the file.
type ImageWatch = { handle: number | null; buffers: Set<number> };
const imageWatches = new Map<string, ImageWatch>();
/** Image files changed on disk, not yet drawn again. */
const changedImages = new Set<string>();
/** A program writing an image changes it several times over: its lines are
 * drawn again this long after the first change, once, with what it wrote. */
const IMAGE_SETTLE_MS = 200;

/** Follow image file `path`, shown by `bufferId`. */
function followImage(bufferId: number, path: string): void {
  const known = imageWatches.get(path);
  if (known !== undefined) {
    known.buffers.add(bufferId);
    return;
  }
  const watch: ImageWatch = { handle: null, buffers: new Set([bufferId]) };
  imageWatches.set(path, watch);
  editor.watchPath(path, false).then(
    (handle) => {
      // Let go of while the watch was being set up.
      if (imageWatches.get(path) !== watch) editor.unwatchPath(handle);
      else watch.handle = handle;
    },
    // Not followed (no file there yet, a kernel limit): its picture is
    // drawn as it was read.
    (e) => { editor.debug(`markdown_compose: ${path} not followed: ${e}`); },
  );
}

/** The image files `bufferId` shows no longer followed for it. */
function unfollowImages(bufferId: number): void {
  for (const [path, w] of imageWatches) {
    if (!w.buffers.delete(bufferId) || w.buffers.size > 0) continue;
    imageWatches.delete(path);
    if (w.handle !== null) editor.unwatchPath(w.handle);
  }
}

// An image file changed: its pictures are captured again and the buffers
// showing it drawn again (a client that reads the file itself reads it
// again as it draws it).
editor.on("path_changed", (data) => {
  for (const [path, w] of imageWatches) {
    if (w.handle !== data.handle) continue;
    if (changedImages.size === 0) void redrawChangedImages();
    changedImages.add(path);
  }
});

async function redrawChangedImages(): Promise<void> {
  await editor.delay(IMAGE_SETTLE_MS);
  const buffers = new Set<number>();
  for (const path of changedImages) {
    forgetPicturesOf(path);
    for (const b of imageWatches.get(path)?.buffers ?? []) buffers.add(b);
  }
  changedImages.clear();
  for (const b of buffers) editor.refreshLines(b);
}

let lastImagesOn = externalImageProgramsOn();
// Turned off or on: the active composed buffer's image lines are drawn again
// (others are as they are next shown), as pictures or as the lines naming
// them.
editor.on("config_changed", () => {
  const on = externalImageProgramsOn();
  if (on === lastImagesOn) return;
  lastImagesOn = on;
  forgetPictures();
  const bufferId = editor.getActiveBufferId();
  if (isComposingInAnySplit(bufferId)) {
    editor.clearVirtualTextNamespace(bufferId, IMAGE_NS);
    editor.refreshLines(bufferId);
  }
});

/** The file an image link names, on the document's filesystem, or null
 * for a URL (nothing is fetched from the network to show a document) or
 * one not of an image type. A relative path is the document's folder's.
 * (Whether it is there is for whoever reads it to find.) */
function imageFilePath(bufferId: number, target: string): string | null {
  // `![alt](path "title")` and `![alt](<path with spaces>)`.
  const written = target.trim();
  const angled = written.match(/^<([^>]+)>/);
  const path = angled ? angled[1] : written.split(/\s+/)[0];
  if (!path || /^[a-z][a-z0-9+.-]*:/i.test(path)) return null;
  return imageFileAt(bufferId, path);
}

/** As `imageFilePath`, for the file an HTML `src` names. */
function htmlImageFilePath(bufferId: number, src: string): string | null {
  const path = imageSourcePath(src);
  return path === null ? null : imageFileAt(bufferId, path);
}

/** `path`, from the document's folder when relative; null for one not of an
 * image type. */
function imageFileAt(bufferId: number, path: string): string | null {
  const ext = editor.pathExtname(path).toLowerCase().replace(/^\./, "");
  if (!IMAGE_EXTENSIONS.has(ext)) return null;
  if (!editor.pathIsAbsolute(path)) {
    const doc = editor.getBufferPath(bufferId);
    if (!doc) return null;
    path = editor.pathJoin(editor.pathDirname(doc), path);
  }
  return path;
}

/** The local file an image link names, where the `image` program runs on
 * it: as `imageFilePath`, and null for a document on another machine. */
function localImagePath(bufferId: number, target: string): string | null {
  return filesAreLocal() ? imageFilePath(bufferId, target) : null;
}

/** The picture of the image at `path`, at most `width` columns wide and
 * `rows` rows tall, or null while there is none: no file there, not a format
 * read here and no program for it, it failed, or it is still being read
 * (then `bufferId`'s lines are redrawn when it is done). */
function picture(bufferId: number, path: string, width: number, rows = IMAGE_MAX_ROWS): Picture | null {
  const ext = editor.pathExtname(path).toLowerCase().replace(/^\./, "");
  const inProcess = READ_IN_PROCESS.has(ext);
  const tool = externalImageProgramsOn() ? (toolsFor(bufferId, IMAGE_RENDERER)[0]?.tool ?? null) : null;
  if (!inProcess && !tool) return null;
  const args = tool ? fillArgs(tool.args, path, width, rows) : [];
  // The path is the key's third field (`forgetPicturesOf`).
  const key = [tool?.command ?? "", inProcess ? "in-process" : args.join("\u0001"), path, String(width), String(rows)].join("\u0000");
  const hit = pictureCache.get(key);
  if (hit !== undefined) return hit instanceof Pending ? null : hit;
  makeRoomForPicture();
  const request = new Pending();
  pictureCache.set(key, request);
  // No file there: no picture (asked before it is read or a program run on it).
  const draw = async (): Promise<Picture | null> => {
    if (!(await editor.fileExistsAsync(path))) return null;
    if (inProcess) {
      try {
        return await editor.loadImageFile(path, width, rows);
      } catch (e) {
        // A build that reads only PNG, a file that isn't what its name
        // says: the program may still draw it, where it is allowed to.
        if (!tool) throw e;
      }
    }
    return await editor.captureProgramImage(tool!.command, args, width, rows);
  };
  queuePicture(key, request, () => draw().then(
    (drawn) => {
      // Let go of while it was drawn: its handle isn't kept.
      if (pictureCache.get(key) !== request) {
        if (drawn !== null) editor.releaseProgramImage(drawn.handle);
        return;
      }
      pictureCache.set(key, drawn);
      editor.refreshLines(bufferId);
    },
    (e) => {
      if (pictureCache.get(key) !== request) return;
      pictureCache.set(key, null);
      const reason = String(e);
      editor.debug(`markdown_compose: no picture of ${path}: ${reason}`);
      if (tool && /not found|doesn't exist|no such file|os error 2/i.test(reason) && !reason.includes(path)) {
        // Not installed: said once, as for the other renderers, and not
        // tried again until a buffer enters preview. Forgotten, so the
        // image list's next tool draws it now.
        noteNotRun(bufferId, IMAGE_RENDERER, tool.command, reason);
        if (toolsFor(bufferId, IMAGE_RENDERER).length > 0) {
          pictureCache.delete(key);
          editor.refreshLines(bufferId);
        }
      }
      // Lines whose pictures were dropped from the queue ask again.
      editor.refreshLines(bufferId);
    },
  ));
  return null;
}

/** The tallest a block drawn as a picture is, in rows. */
const BLOCK_PICTURE_MAX_ROWS = 24;

/** A directory of one tool run's own (`{dir}`), and the name its files
 * take there (`{name}`): `{name}.<lang>` the text it is given, `{name}.png`
 * the picture it writes. The editor makes the directory (a staging
 * directory, named by this process, a counter and the clock) and removes it
 * once `run` is done, so no two runs — in this editor or another one sharing
 * its data — ever write or read the same file, and nothing one run leaves is
 * taken for another's: a TeX run that makes no page has no earlier PDF to
 * find. */
async function inToolDir<T>(run: (dir: string, name: string) => Promise<T>): Promise<T> {
  const token = await editor.scratchCreateAsync("markdown-compose");
  if (token === null) throw new Error("cannot make a directory to run the tool in");
  try {
    const dir = await editor.scratchPath(token);
    if (dir === null) throw new Error("cannot make a directory to run the tool in");
    return await run(dir, `draw-${token.replace(/[^A-Za-z0-9_-]/g, "_")}`);
  } finally {
    await editor.scratchDiscardAsync(token);
  }
}

/** Runs `run` with `input` in a file of a tool run's own (`{file}`), named
 * with the language as its extension. */
async function withInputFile<T>(lang: string, input: string, run: (file: string) => Promise<T>): Promise<T> {
  return inToolDir(async (dir, name) => {
    const file = editor.pathJoin(dir, `${name}.${inputExtension(lang)}`);
    if (!(await editor.replaceFileAsync(editor.localPath(file), input))) throw new Error(`cannot write ${file}`);
    return await run(file);
  });
}

/** The extension of the file a fenced `lang` block's text is given in, for
 * a tool that reads the kind of input from the name. */
function inputExtension(lang: string): string {
  return lang.replace(/[^a-z0-9_+-]/gi, "") || "txt";
}

/** A tool that could not be run at all (missing, or refused by Workspace
 * Trust): its blocks are tried again when `retryUnavailableCommands` lets it. */
class ToolNotRun extends Error {
  constructor(reason: string, readonly command: string) {
    super(reason);
  }
}

/** Per block place (see `lastBlockPictures`): the drawing wanted next, and
 * whether a drawing is running. A change is drawn at once when the block has
 * none running; while one runs, only the latest source waits, so typing in
 * dual mode's source pane keeps one renderer busy rather than starting one
 * per key, and the sources typed past in between are never drawn. */
type PictureJob = { key: string; bufferId: number; run: () => Promise<void> };
const pictureQueues = new Map<string, { next: PictureJob | null; running: boolean }>();

/** Run a block's waiting drawing, and any that arrives meanwhile. Drawings
 * share the text renderers' `MAX_RUNNING` slots, so many blocks drawn at
 * once (opening a long document) wait their turn instead of starting a tool
 * each. */
async function drainPictureQueue(place: string): Promise<void> {
  const queue = pictureQueues.get(place);
  if (!queue || queue.running) return;
  queue.running = true;
  try {
    while (queue.next) {
      while (running >= MAX_RUNNING) await editor.delay(50);
      const job = queue.next;
      queue.next = null;
      if (!job || pictureCache.has(job.key)) continue;
      // Pictures turned off in its document while it waited: not drawn.
      if (!picturesIn(job.bufferId)) continue;
      makeRoomForPicture();
      pictureCache.set(job.key, new Pending());
      running++;
      try {
        await job.run();
      } finally {
        running--;
        if (deferred) {
          deferred = false;
          editor.refreshLines(job.bufferId);
        }
      }
    }
  } finally {
    queue.running = false;
    pictureQueues.delete(place);
  }
}

/** Runs png tool `t` on `toolText` (the text it is given, `toolInput`) in a
 * directory of its own, `{dir}`, given the text in `{file}` and writing
 * `{out}` there (both named relative to it, so a path with spaces in it never
 * reaches TeX; an old `renderers` entry gets whole paths and runs where Fresh
 * does, as it did), and reads the PNG it wrote with `read` before the
 * directory goes. */
function drawPng<T>(
  lang: string, t: NamedTool, toolText: string, width: number, colors: InkColors,
  read: (out: string) => Promise<T>,
): Promise<T> {
  const tool = t.tool;
  return inToolDir(async (dir, name) => {
    const input = `${name}.${inputExtension(lang)}`;
    const file = editor.pathJoin(dir, input);
    const out = editor.pathJoin(dir, `${name}.png`);
    const values: Record<string, string> = {
      source: toolText, lang, width: String(width), dir, name, theme_fg: colors.fg, theme_bg: colors.bg,
      file: tool.legacy ? file : input, out: tool.legacy ? out : `${name}.png`,
    };
    if (!(await editor.replaceFileAsync(editor.localPath(file), toolText))) throw new Error(`cannot write ${file}`);
    if (tool.server === "lilypond") await lilypondDraw(t, dir, values.file, values.out);
    else await runToolSteps(tool, values, tool.legacy ? undefined : dir);
    return await read(out);
  });
}

/** The picture png tool `t` draws of a fenced `lang` block's `source`, at
 * most `width` columns wide, or null while there is none: it failed, or it
 * is being drawn (then `bufferId`'s lines are redrawn when it is done). With
 * no `bufferId` only a picture already drawn is used. `place` names the
 * block; its drawings run one at a time, the latest source next. The tool
 * runs as `drawPng` runs it; the PNG is read into a picture with no program
 * in a terminal. */
function blockPicture(
  lang: string, t: NamedTool, source: string, width: number, bufferId: number | null, place: string,
  marks: TextRange[] = [],
): Picture | null {
  const tool = t.tool;
  if (tool.output !== "png") return null;
  const toolText = toolInput(tool, lang, source, width, marks);
  const key = toolKey("block", lang, t, toolText, width);
  const hit = pictureCache.get(key);
  if (hit !== undefined) return hit instanceof Pending ? null : hit;
  if (bufferId === null) return null;
  const queue = pictureQueues.get(place) ?? { next: null, running: false };
  pictureQueues.set(place, queue);
  if (queue.next?.key === key) return null;
  const draw = (): Promise<Picture | null> =>
    drawPng(lang, t, toolText, width, themeColors(), (out) => editor.loadImageFile(out, width, BLOCK_PICTURE_MAX_ROWS));
  queue.next = {
    key,
    bufferId,
    run: async () => {
      try {
        const drawn = await draw();
        pictureCache.set(key, drawn);
        // The block's picture from now on, until a newer one is drawn: while
        // its source is typed, the text it shows has always moved on by the
        // time a drawing is done, and the picture of what was typed so far
        // is what it should show, not its code.
        if (drawn !== null && place !== "") {
          lastBlockPictures.delete(place);
          lastBlockPictures.set(place, drawn);
          if (lastBlockPictures.size > LAST_BLOCK_PICTURES_LIMIT) {
            lastBlockPictures.delete(lastBlockPictures.keys().next().value!);
          }
        }
        editor.refreshLines(bufferId);
      } catch (e) {
        // Not run at all: forgotten, so it is asked for again once the
        // command may be run, and the language's next tool draws meanwhile;
        // any other failure is remembered, and the next tool draws this text.
        if (e instanceof ToolNotRun) {
          pictureCache.delete(key);
          noteNotRun(bufferId, lang, e.command, e.message);
          if (toolsFor(bufferId, lang).length > 0) editor.refreshLines(bufferId);
        } else if (e instanceof LilyPondSessionLost && !lostOnce.has(key)) {
          // The session ended under it, stopped by the drawing before it:
          // asked for once more, from a new one.
          if (lostOnce.size >= PICTURE_CACHE_LIMIT) lostOnce.clear();
          lostOnce.add(key);
          pictureCache.delete(key);
          editor.refreshLines(bufferId);
        } else {
          pictureCache.set(key, null);
          if (hasLaterTool(bufferId, lang, t)) editor.refreshLines(bufferId);
        }
        editor.debug(`markdown_compose: ${t.name} drew no picture of a ${lang} block: ${String(e)}`);
      }
    },
  };
  void drainPictureQueue(place);
  return null;
}

/** The placeholders in an argument or a template (`{file}`, `{source}`,
 * `{width}`, …), each replaced by its value as it is — a `$` in the source
 * is not a pattern. One with no value here is left as written. */
function fillPlaceholders(arg: string, values: Record<string, string>): string {
  return arg.replace(/\{(file|width|height|lang|source|out|dir|name|theme_fg|theme_bg|theme_mark|prelude|selection)\}/g,
    (m, name: string) => values[name] ?? m);
}

// =============================================================================
// A tool's colours
// =============================================================================
//
// Tools that draw with colour — delta, chafa, bat, a coloured plot — print
// ANSI escape codes. Drawn as text, an escape code is invisible yet counted as
// columns, so a coloured row came out short, its frame's right rail ragged,
// and a drawing made of coloured cells (an image) garbled. Each row is read
// here into its plain text and the styled runs within it: the SGR codes
// (`ESC [ … m`) become colours, and every other escape code is dropped.

/** A run of a tool row in one style; `start`/`end` index the row's text. */
interface ToolSpan {
  start: number;
  end: number;
  fg?: TokenColor;
  bg?: TokenColor;
  bold?: boolean;
  italic?: boolean;
  underline?: boolean;
}

/** One row a tool printed: its text, and the styled runs within it. */
interface ToolRow {
  text: string;
  spans: ToolSpan[];
}

const EMPTY_ROW: ToolRow = { text: "", spans: [] };

/** The 16 ANSI colours, by SGR offset (30–37 normal, 90–97 bright). */
const ANSI_COLORS = ["Black", "Red", "Green", "Yellow", "Blue", "Magenta", "Cyan", "Gray"];
const ANSI_BRIGHT_COLORS = [
  "DarkGray", "LightRed", "LightGreen", "LightYellow",
  "LightBlue", "LightMagenta", "LightCyan", "White",
];

/** The colour an extended SGR code names (`38;5;N`, `38;2;R;G;B`), read from
 * `params` at `i` (just past the 38/48); returns it and the index after it. */
function extendedColor(params: number[], i: number): [TokenColor | undefined, number] {
  if (params[i] === 5 && i + 1 < params.length) {
    return [`Indexed:${Math.min(255, params[i + 1])}`, i + 2];
  }
  if (params[i] === 2 && i + 3 < params.length) {
    const c = (v: number) => Math.max(0, Math.min(255, v));
    return [[c(params[i + 1]), c(params[i + 2]), c(params[i + 3])], i + 4];
  }
  return [undefined, params.length];
}

/** `style` after the SGR parameters `params`. */
function applySgr(style: Omit<ToolSpan, "start" | "end">, params: number[]): Omit<ToolSpan, "start" | "end"> {
  const next = { ...style };
  if (params.length === 0) params = [0];
  for (let i = 0; i < params.length; i++) {
    const p = params[i];
    if (p === 0) {
      for (const k of Object.keys(next)) delete (next as Record<string, unknown>)[k];
    } else if (p === 1) next.bold = true;
    else if (p === 3) next.italic = true;
    else if (p === 4) next.underline = true;
    else if (p === 22) delete next.bold;
    else if (p === 23) delete next.italic;
    else if (p === 24) delete next.underline;
    else if (p >= 30 && p <= 37) next.fg = ANSI_COLORS[p - 30];
    else if (p >= 90 && p <= 97) next.fg = ANSI_BRIGHT_COLORS[p - 90];
    else if (p >= 40 && p <= 47) next.bg = ANSI_COLORS[p - 40];
    else if (p >= 100 && p <= 107) next.bg = ANSI_BRIGHT_COLORS[p - 100];
    else if (p === 39) delete next.fg;
    else if (p === 49) delete next.bg;
    else if (p === 38 || p === 48) {
      const [color, after] = extendedColor(params, i + 1);
      if (color !== undefined) {
        if (p === 38) next.fg = color;
        else next.bg = color;
      }
      i = after - 1;
    }
    // Anything else (blink, reverse, …) is left out.
  }
  return next;
}

function hasStyle(style: Omit<ToolSpan, "start" | "end">): boolean {
  return Object.keys(style).length > 0;
}

/**
 * A row as a tool printed it, read into text and styled runs. SGR codes set
 * the style; any other escape code (cursor moves, titles, hyperlinks) and
 * any other control character are dropped, as the row has nowhere to act on
 * them. Trailing blanks are trimmed unless a background colours them.
 */
function parseToolRow(raw: string): ToolRow {
  let text = "";
  const spans: ToolSpan[] = [];
  let style: Omit<ToolSpan, "start" | "end"> = {};
  let runStart = 0;
  const closeRun = () => {
    if (text.length > runStart && hasStyle(style)) spans.push({ start: runStart, end: text.length, ...style });
    runStart = text.length;
  };
  let i = 0;
  while (i < raw.length) {
    const ch = raw[i];
    if (ch === "\x1b" || ch === "\x9b") {
      const csi = ch === "\x9b" || raw[i + 1] === "[";
      if (csi) {
        // CSI: parameter bytes, intermediate bytes, one final byte.
        let j = i + (ch === "\x9b" ? 1 : 2);
        const paramStart = j;
        while (j < raw.length && raw.charCodeAt(j) >= 0x30 && raw.charCodeAt(j) <= 0x3f) j++;
        const paramText = raw.slice(paramStart, j);
        while (j < raw.length && raw.charCodeAt(j) >= 0x20 && raw.charCodeAt(j) <= 0x2f) j++;
        const final = raw[j];
        if (final === "m" && /^[0-9;:]*$/.test(paramText)) {
          closeRun();
          // `38:2::r:g:b` colon forms are read as if they were semicolons
          // (an empty colour-space field is skipped).
          const params = paramText.replace(/::/g, ":").split(/[;:]/).map((p) => (p === "" ? 0 : parseInt(p, 10)));
          style = applySgr(style, params);
        }
        i = j + 1;
        continue;
      }
      const next = raw[i + 1];
      if (next === "]" || next === "P" || next === "_" || next === "^" || next === "X") {
        // OSC / DCS / APC / PM / SOS: a string ended by BEL or ESC \.
        let j = i + 2;
        while (j < raw.length && raw[j] !== "\x07" && !(raw[j] === "\x1b" && raw[j + 1] === "\\")) j++;
        i = raw[j] === "\x07" ? j + 1 : j + 2;
        continue;
      }
      // A two-byte escape (ESC 7, ESC =, …), with any intermediate bytes.
      let j = i + 1;
      while (j < raw.length && raw.charCodeAt(j) >= 0x20 && raw.charCodeAt(j) <= 0x2f) j++;
      i = j + 1;
      continue;
    }
    const code = raw.charCodeAt(i);
    if (code === 0x09) {
      // A tab, to the next stop of eight: a tab cell would be drawn at the
      // editor's own tab width, not the tool's.
      const width = displayWidth(text);
      text += " ".repeat(8 - (width % 8));
    } else if (code >= 0x20 && code !== 0x7f && !(code >= 0x80 && code < 0xa0)) {
      text += ch;
    }
    i++;
  }
  closeRun();
  // Trailing blanks no background colours are not part of the drawing.
  let end = text.length;
  const lastBg = spans.reduce((m, sp) => (sp.bg !== undefined ? Math.max(m, sp.end) : m), 0);
  while (end > lastBg && /\s/.test(text[end - 1])) end--;
  return clipRow({ text, spans }, end);
}

/** `row` cut to its first `end` UTF-16 units. */
function clipRow(row: ToolRow, end: number): ToolRow {
  if (end >= row.text.length) return row;
  return {
    text: row.text.slice(0, end),
    spans: row.spans.filter((sp) => sp.start < end).map((sp) => ({ ...sp, end: Math.min(sp.end, end) })),
  };
}

function isBlankRow(row: ToolRow): boolean {
  return row.text.trim() === "" && !row.spans.some((sp) => sp.bg !== undefined);
}

/** A row ready to draw: its text, and its colours as byte-offset overlays. */
interface DrawnRow {
  text: string;
  overlays: VirtualLineTextOverlay[];
}

/** `row`'s spans as overlays on a text that has `prefix` before it. */
function rowOverlays(row: ToolRow, prefix: string): VirtualLineTextOverlay[] {
  const base = utf8Length(prefix);
  return row.spans.map((sp) => {
    const o: VirtualLineTextOverlay = {
      start: base + utf8Length(row.text.slice(0, sp.start)),
      end: base + utf8Length(row.text.slice(0, sp.end)),
      bold: sp.bold ?? false,
      underline: sp.underline ?? false,
      italic: sp.italic ?? false,
    };
    if (sp.fg !== undefined) o.fg = sp.fg;
    if (sp.bg !== undefined) o.bg = sp.bg;
    return o;
  });
}

/** What the tool printed, as rows; null when it failed or drew nothing;
 * `undefined` when it was not allowed to run (not a result to keep).
 * `input` is the text it is given (`toolInput`). */
async function runExternal(
  doc: number, lang: string, t: NamedTool, input: string, width: number, colors?: InkColors,
): Promise<ToolRow[] | null | undefined> {
  const tool = t.tool;
  const ink = colors ?? themeColors();
  const values = { file: "", width: String(width), lang, source: input, theme_fg: ink.fg, theme_bg: ink.bg };
  try {
    // The text in a file of the run's own, for a tool that reads `{file}`.
    const result = [...tool.args, ...(tool.then?.args ?? [])].some((a) => a.includes("{file}"))
      ? await withInputFile(lang, input, (file) => runToolSteps(tool, { ...values, file }))
      : await runToolSteps(tool, values);
    // Colours the tool printed are kept, every other escape code is dropped:
    // the rows are what is drawn, a column per character.
    const rows = result.stdout.split(/\r?\n/).map(parseToolRow);
    // A tool that prints nothing, or only blank rows, has not drawn anything.
    while (rows.length > 0 && isBlankRow(rows[0])) rows.shift();
    while (rows.length > 0 && isBlankRow(rows[rows.length - 1])) rows.pop();
    return rows.length > 0 ? rows : null;
  } catch (e) {
    if (e instanceof ToolNotRun) {
      // Not run at all: not installed, not on PATH, or refused (Workspace
      // Trust). Nothing is cached for the block, and the command is left
      // alone until the next time a buffer enters preview.
      noteNotRun(doc, lang, e.command, e.message);
      return undefined;
    }
    editor.debug(`markdown_compose: ${t.name} drew nothing: ${String(e)}`);
    return null;
  }
}

/**
 * Draws one row of a tool's drawing in place of a block's line: a conceal
 * over the line's text, active while the cursor is outside the block. An empty
 * line has no text to conceal, so its row is inline virtual text at its line
 * break instead (named like a code rail, so the rail clear removes it), and is
 * left out while the cursor is in the block — the source shows then.
 */
function drawBlockRow(
  bufferId: number, line: LineInfoLike, start: number, end: number, row: DrawnRow,
  scopeStart: number, scopeEnd: number, style: Record<string, unknown>, cursorInBlock: boolean,
): void {
  if (end <= start) {
    // Inline virtual text takes one style: the row is drawn in the frame's.
    if (!cursorInBlock) {
      editor.addVirtualTextStyled(bufferId, `${CODE_RAIL_ID_PREFIX}${line.byte_start}:e`, line.byte_start, row.text, style, true);
    }
    return;
  }
  addComposeConceal(
    bufferId, "md-syntax", start, end, row.text, "unless-cursor-in", scopeStart, scopeEnd, row.overlays,
  );
  addComposeOverlay(bufferId, "md-emphasis", start, end, style);
}

/** `follows`: a picture its tool draws again as the cursors and selections
 * move in the block (a template with `{selection}`). */
type BlockRange = { start: number; end: number; picture?: boolean; follows?: boolean };
type StrayLine = { line: LineInfoLike; range: BlockRange; picture?: Picture };

/** A line's place in a block drawn as a picture: in a fenced code block
 * (`line.region`) or a Typst figure or formula of several lines
 * (`line.block`, which decides for a listing inside a figure). */
function pictureLineRole(line: LineInfoLike): RegionLine | null {
  if (line.block !== undefined) return line.block.role;
  return isCodeRegion(line.region) ? line.region ?? null : null;
}

/**
 * The lines of a batch that belong to a block drawn as a picture whose opening
 * fence is not in the batch, or is without its closing one, each with that
 * block's range.
 *
 * An edit that keeps the line count re-fires `lines_changed` for the edited
 * line's run alone (the lines between blank lines). When a picture's block
 * has a blank line, that run can hold some of its lines without its fences,
 * and they can't be told apart from lines of a plain code block, so they were
 * shown as one, in a frame of their own where the picture was, until a batch
 * holding the whole block drew it again: a flicker on every keystroke while
 * the block is edited in dual mode's source pane. Such lines stay hidden under
 * the picture instead, as the full pass hides them.
 *
 * Only while the batch agrees the block is still that picture: no line of it
 * is part of a block found in the batch, they are all code, none but the
 * first opens a block and nothing follows a close, and an opening fence in
 * the batch still has a picture tool, and the block a picture last drawn.
 * Otherwise the range is dropped and its lines render as what they now are.
 * The picture goes with the closing line, under which it is placed; a cursor
 * in the block shows its lines over it, as in the full pass.
 */
function strayPictureLines(
  bufferId: number,
  lines: LineInfoLike[],
  foundBlocks: Array<{ openLine: LineInfoLike; closeLine: LineInfoLike; bodyLines: LineInfoLike[] }>,
): StrayLine[] {
  const strays: StrayLine[] = [];
  const pictures = (specialBlockRangesByBuffer.get(bufferId) ?? []).filter((r) => r.picture);
  if (pictures.length === 0 || lines.length === 0 || !picturesIn(bufferId)) return strays;
  const inBlock = new Set<number>();
  for (const sb of foundBlocks) {
    for (const l of [sb.openLine, ...sb.bodyLines, sb.closeLine]) inBlock.add(l.byte_start);
  }
  const within = (at: number, r: BlockRange) => at >= r.start && at < r.end;
  const batchStart = lines[0].byte_start;
  for (const range of pictures) {
    const own = lines.filter((l) => within(l.byte_start, range));
    if (own.length === 0) continue;
    // The opening fence is in the batch exactly when the range starts in it.
    const opensHere = range.start >= batchStart;
    if (opensHere) {
      const open = own[0];
      if (open.byte_start !== range.start || pictureLineRole(open) !== "open") continue;
      const lang = open.block !== undefined
        ? (open.block.kind === "math" ? "typst-math" : "typst")
        : getFenceLanguage(open.content).toLowerCase();
      if (!toolsFor(bufferId, lang).some((t) => t.tool.output === "png")) continue;
    }
    // The picture goes under the closing line, wherever the batch starts.
    const picture = lastPictureAt(bufferId, range.start);
    if (!picture) continue;
    let closed = false;
    const ok = own.every((l, i) => {
      const role = pictureLineRole(l);
      if (closed || inBlock.has(l.byte_start) || role === null) return false;
      if (role === "open" && !(opensHere && i === 0)) return false;
      if (role === "close") closed = true;
      return true;
    });
    if (!ok) continue;
    own.forEach((line) => strays.push(pictureLineRole(line) === "close" ? { line, range, picture } : { line, range }));
  }
  return strays;
}

/**
 * Where a block's cursor scope ends: the end of its closing line, so a cursor
 * at the start of the line after the block is outside it — moving down past a
 * diagram does not flash its source.
 */
function blockScopeEnd(closeLine: LineInfoLike): number {
  return lineScopeEnd(closeLine.content, closeLine.byte_end);
}

/** Where the cursor stops being on a line that ends at `byteEnd`: past its
 * newline, which is the start of the next line, so a cursor there is on
 * that line, not this one; the buffer's last line has no newline, and its
 * end, a cursor position of its own, is on it. */
function lineScopeEnd(content: string, byteEnd: number): number {
  return byteEnd + (content.endsWith("\n") ? 0 : 1);
}

// `picture`: the range is a block drawn as a picture (see `strayPictureLines`).
const specialBlockRangesByBuffer = new Map<number, BlockRange[]>();

/** Formats a single rendered diagram row with side rails matching code frame width */
function buildDiagramRow(content: ToolRow, blockMeasure: number, blockIndent: number): DrawnRow {
  const innerW = codeInnerWidth(blockMeasure);
  // Cut to the row's width in columns, a whole character at a time (a wide
  // CJK character is two columns; an astral symbol is two UTF-16 units).
  let row = content;
  if (displayWidth(content.text) > innerW) {
    let clamped = "";
    for (const ch of content.text) {
      if (displayWidth(clamped + ch) > innerW) break;
      clamped += ch;
    }
    row = clipRow(content, clamped.length);
  }
  const contentW = displayWidth(row.text);
  const padRight = Math.max(0, innerW - contentW);
  const lead = " ".repeat(blockIndent) + RAIL_GLYPH + " ";
  return {
    text: lead + row.text + " ".repeat(padRight) + " " + RAIL_GLYPH,
    overlays: rowOverlays(row, lead),
  };
}


// =============================================================================
// Code block side rails
// =============================================================================
//
// The block's left and right edges, closing the box the delimiters cap. They
// have to be *inline virtual text* rather than conceals: a conceal replaces
// source bytes, and a rail adds columns that no byte pays for — concealing a
// real character to make room would cost that character its syntax colour, on
// every line, and blank lines inside a block have no character to spend.
//
// Rails are the one part of the block that touches its body lines, so they are
// deliberately the *only* thing that does: the code itself is still never read
// as markdown, and the highlighting still comes through untouched.
//
// Clearing follows the same per-line discipline as the borders, via the
// id-prefix + byte-range form (`clearVirtualTextsInRange`). A byte-exact
// removal by id would not do: under the async `lines_changed` lag a rail
// placed on the previous pass rides a few bytes ahead of the event's
// `byteStart`, so its id — derived from where it *was* — is not the id derived
// from where the event says the line is now, and the stale rail would survive
// alongside the new one. The range clear resolves anchors live, so it catches
// the rail wherever it drifted to.
const CODE_RAIL_ID_PREFIX = "mdcr:";

// The rail glyphs carry no padding of their own: the renderer adds exactly one
// space between inline virtual text and the source text it anchors to — after a
// `before` hint, in front of an `after` hint, and on both sides of a `before`
// hint anchored on a newline (`splice_inline_virtual_text`). That is the inlay
// hint convention and it is not optional, so the widths below count it rather
// than trying to avoid it: a left rail costs 2 columns, a right rail its
// padding plus 2.
/** Columns of leading whitespace on a line, ignoring its terminator. */
function leadingIndent(content: string): number {
  const text = content.replace(/\r?\n$/, "");
  return text.length - text.trimStart().length;
}

const RAIL_GLYPH = "│";
const RAIL_RENDERED_COLUMNS = 2;

/** Remove this line's rails, clearing its whole content range for the same
 * reason `clearRowBorders` does. Called for *every* line in a batch, so a line
 * that stops being code loses its rails. */
function clearCodeRails(bufferId: number, byteStart: number, byteEnd: number): void {
  editor.clearVirtualTextsInRange(
    bufferId, CODE_RAIL_ID_PREFIX, byteStart, Math.max(byteEnd, byteStart + 1),
  );
}

/** Columns of code a framed row can hold: the frame less both rails. */
function codeInnerWidth(measure: number): number {
  return Math.max(1, codeFrameWidth(measure) - 2 * RAIL_RENDERED_COLUMNS);
}

/** How one code line is split across framed rows: where each row breaks, and
 * the `[start, end)` char range of each row's text.
 *
 * A code line too wide for the frame has to break *somewhere* — the buffer has
 * line wrap on, so the renderer will otherwise fold it to column zero, outside
 * the frame and with no rails. Choosing the break points here instead means
 * every row is a row this pass knows the width of, so every row can be railed
 * and padded to the frame.
 *
 * Breaks prefer the last space that leaves a non-empty row, and fall back to
 * cutting mid-word at the frame's inner width when there is no such space — a
 * bare URL is one token and one row of the frame is not wide enough for it.
 * The two cases differ in whether the break character survives: a break *on* a
 * space consumes it (the row ends there), while a mid-word break sits before a
 * character that still has to be drawn.
 *
 * Shared by the rail pass and the soft-break pass so the two cannot disagree
 * about where the rows are, exactly as `widthsForRow` is shared for tables. */
interface CodeRow { start: number; end: number }
function codeRowLayout(text: string, measure: number, continuationIndent = 0): { breaks: number[]; rows: CodeRow[] } {
  const inner = codeInnerWidth(measure);
  const breaks: number[] = [];
  const rows: CodeRow[] = [];
  let rowStart = 0;
  let lastSpace = -1;
  let column = 0;
  let rowInner = inner;

  let i = 0;
  while (i < text.length) {
    const cp = text.codePointAt(i)!;
    const charLen = cp > 0xffff ? 2 : 1;
    const ch = text.slice(i, i + charLen);
    const w = displayWidth(ch);
    if (column + w > rowInner && i > rowStart) {
      if (lastSpace > rowStart) {
        // Word break: the space ends the row and is consumed by it.
        breaks.push(lastSpace);
        rows.push({ start: rowStart, end: lastSpace });
        rowStart = lastSpace + 1;
      } else {
        // Nothing to break at — cut the word. The break sits *before* this
        // character, which starts the next row rather than being consumed.
        breaks.push(i);
        rows.push({ start: rowStart, end: i });
        rowStart = i;
      }
      lastSpace = -1;
      rowInner = Math.max(1, inner - continuationIndent);
      column = displayWidth(text.slice(rowStart, i + charLen));
      i += charLen;
      continue;
    }
    if (ch === " ") lastSpace = i;
    column += w;
    i += charLen;
  }
  rows.push({ start: rowStart, end: text.length });
  return { breaks, rows };
}

/** Draw the rails for one code-body line, one pair per framed row.
 *
 * Rows come from `codeRowLayout`, so a wrapped line is railed and padded on
 * every row rather than only its first. A row still wider than the frame — a
 * long unbroken token, which has no space to break at — gets its left rail and
 * no right one: forcing a right rail there would push the row past the wrap
 * width and put the rail on a line of its own, which is worse than an open
 * edge. */
function emitCodeRails(
  bufferId: number,
  lineContent: string,
  byteStart: number,
  measure: number,
  // Columns the whole block is indented by — its opening delimiter's indent.
  // The frame sits that far in, and the block's own measure shrinks to match,
  // so an indented block wraps where its narrower box actually ends.
  blockIndent: number,
): void {
  const contentEnd = lineContentEndByte(lineContent, byteStart);
  const text = lineContent.replace(/\r?\n$/, "");
  const blockMeasure = Math.max(4, measure - blockIndent);
  const inner = codeInnerWidth(blockMeasure);

  // An empty line has no character to hang two separate rails off, so both
  // edges and the gap between them go in one piece at its line break. Anchored
  // on the newline of a line with nothing else in it, which the renderer pads
  // on neither side, so the glyphs land in the frame's own columns.
  if (contentEnd <= byteStart) {
    editor.addVirtualTextStyled(
      bufferId, `${CODE_RAIL_ID_PREFIX}${byteStart}:e`, byteStart,
      " ".repeat(blockIndent) + RAIL_GLYPH + " ".repeat(inner + 2) + RAIL_GLYPH,
      codeFrameStyle, true,
    );
    return;
  }

  // The block's indent is real text on this line, drawn before the rail — so
  // the rail is anchored past it and the layout measures only what follows.
  const body = text.slice(blockIndent);
  const codeIndent = body.length - body.trimStart().length;
  // The indent the rail supplies on the rows a line wraps onto (see below),
  // which the layout leaves room for.
  const continuationIndent = Math.min(codeIndent, Math.max(0, inner - 1));
  const { rows } = codeRowLayout(body, blockMeasure, continuationIndent);
  // A code line's indent WITHIN the block is real text too, so the first row
  // draws it and the rows it wraps onto do not — they would restart flush
  // against the rail, left of the code they continue. The rail supplies it for
  // those rows, because the wrap's own hanging indent would push the RAIL right
  // instead of the code.
  // The renderer pads the rail to this column from the row it is drawing. A
  // width computed here lags: this pass is always an edit or two behind.
  const railColumn = { ...codeFrameStyle, padToColumn: codeFrameWidth(measure) };
  for (let r = 0; r < rows.length; r++) {
    const row = rows[r];
    if (row.end <= row.start) continue;
    const rowText = body.slice(row.start, row.end);
    const railIndent = r === 0 ? 0 : continuationIndent;
    // Only the first row has the block's indent as real text ahead of it.
    const railLead = r === 0 ? "" : " ".repeat(blockIndent);

    const rowStartByte = charToByte(lineContent, blockIndent + row.start, byteStart);
    editor.addVirtualTextStyled(
      bufferId, `${CODE_RAIL_ID_PREFIX}${byteStart}:${r}:l`, rowStartByte,
      railLead + RAIL_GLYPH + " ".repeat(railIndent), codeFrameStyle, true,
    );

    const pad = inner - displayWidth(rowText) - railIndent;
    if (pad < 0) continue; // unbreakable over-long row: leave the edge open

    // The closing rail hangs off the row's FIRST byte: `padToColumn` draws it at
    // the row's end anyway, so the anchor's only job is to name the row, and
    // this is the one byte an edit at the row's end cannot move. Anchored at the
    // end it drifts — typing outruns it, deleting orphans it onto the line
    // break, and Enter carries it onto the next line, whose clear then deletes
    // it for good.
    editor.addVirtualTextStyled(
      bufferId, `${CODE_RAIL_ID_PREFIX}${byteStart}:${r}:r`, rowStartByte,
      RAIL_GLYPH, railColumn, true,
    );
  }
}

// Table borders are emitted PER LINE, exactly like conceals: for each table row
// in a `lines_changed` batch we clear the virtual lines anchored at that row and
// re-add its frame, reading column widths from a per-render map. There is no
// stored table model — row positions come straight from the live event each
// frame, and the marker-backed border virtual lines auto-shift between frames,
// so nothing the plugin persists can desync. This replaced an interval-marker
// "block" model whose stored byte positions desynced across the async
// `lines_changed` thread boundary and doubled separators
// (see docs/internal/MARKDOWN_COMPOSE_TABLE_POSITION_OWNERSHIP.md).

// All table borders share one namespace; per-line clears are byte-range scoped
// via `clearVirtualLinesInRange`, so adjacent rows / distinct tables never
// collide and a tall table needs no whole-table rebuild.
const TABLE_BORDER_NS = "md-tb";

// =============================================================================
// Heading markers on the scrollbar
// =============================================================================
//
// Headings are marked on the scrollbar track so a document's structure is
// visible at a glance and off-screen sections can be located without
// scrolling. This rides the same per-line pass as conceals and borders, and
// uses the *range-scoped* form of the API for the same reason the conceal
// clears are range-scoped:
//
//   * `lines_changed` only ever reports the lines the editor decided to
//     (re)process — typically the viewport, or the lines an edit touched. A
//     whole-namespace replace would therefore delete the markers for every
//     heading currently off-screen, and the scrollbar would show only the
//     headings near the viewport.
//   * `setScrollbarMarkersInRange` replaces only the markers anchored inside
//     the batch's byte span, so headings scrolled past keep their marks and
//     coverage accumulates as the document is explored. Editor-side byte
//     anchors then shift those accumulated markers through later edits, so
//     nothing goes stale between batches.
//
// Marks are emitted for every batch — including batches with no headings —
// so a line that stops being a heading loses its mark.
const HEADING_MARKER_NS = "md-headings";

// Heading level → marker color. Theme keys resolve at render time, so the
// marks follow theme changes like the emphasis overlays do.
const HEADING_MARKER_COLORS: string[] = [
  "syntax.keyword",  // # h1
  "syntax.function", // ## h2
  "syntax.type",     // ### h3+
];

function headingMarkerColor(level: number): string {
  return HEADING_MARKER_COLORS[Math.min(level, HEADING_MARKER_COLORS.length) - 1];
}

/** Heading level of a source line (1-6), or 0 when it isn't an ATX heading. */
function markdownHeadingLevel(content: string): number {
  const m = content.match(/^\s*(#{1,6})\s+\S/);
  return m ? m[1].length : 0;
}

// Deepest heading level that earns a mark. The track oversamples hard — one
// cell covers many lines in any real document — so marking every level packs
// several headings into one cell where only the shallowest survives anyway.
const HEADING_MARKER_MAX_LEVEL = 1;

/**
 * The headings in `text`, skipping fenced code blocks.
 *
 * A `#` at the start of a line inside a fence is a comment in whatever
 * language the block is written in — `# Binary package (recommended)` in a
 * bash block is the common case — not a heading. This scan tracks fences
 * itself because it works from raw text, where the editor's `region`
 * classification (which the per-line pass uses for exactly this question)
 * isn't available. Both answer the same question from the same rule; only
 * the input differs.
 */
function scanHeadings(text: string, d: Dialect): ScrollbarMarker[] {
  const marker = (position: number, level: number): ScrollbarMarker => ({
    position,
    color: headingMarkerColor(level),
    priority: 10 - level,
  });
  // A dialect where more than fences hide a heading reads the whole text.
  if (d.documentHeadings) {
    return d.documentHeadings(text)
      .filter((h) => h.level <= HEADING_MARKER_MAX_LEVEL)
      .map((h) => marker(h.at, h.level));
  }
  const markers: ScrollbarMarker[] = [];
  let offset = 0;
  let inFence = false;
  let fenceChar = "";

  for (const line of text.split("\n")) {
    const lineBytes = utf8Length(line);
    if (looksLikeFence(line, d)) {
      // A closer has to match its opener's character, so a ``` inside a ~~~
      // block is content, not a delimiter.
      const char = line.trimStart()[0];
      if (!inFence) {
        inFence = true;
        fenceChar = char;
      } else if (char === fenceChar) {
        inFence = false;
      }
    } else if (!inFence) {
      const level = d.headingLevel(line);
      if (level > 0 && level <= HEADING_MARKER_MAX_LEVEL) markers.push(marker(offset, level));
    }
    offset += lineBytes + 1; // +1 for the "\n" the split consumed
  }

  return markers;
}

// Byte cap for the one-shot scan, from the editor's own large-file setting.
function prescanByteLimit(): number {
  const cfg = editor.getConfig() as { editor?: { large_file_threshold_bytes?: number } } | null;
  const v = cfg?.editor?.large_file_threshold_bytes;
  return typeof v === "number" && v > 0 ? v : 1048576;
}

/**
 * Mark every heading in the document, once, when compose mode turns on.
 *
 * Without this the track only ever shows the parts of the file that have been
 * scrolled through, because `lines_changed` reports the viewport. Worse than
 * the missing marks: a track cell covers many lines, so which heading wins a
 * shared cell depended on how far the reader had scrolled, and cells changed
 * colour under them. A complete set makes the winner a property of the
 * document.
 *
 * The whole-namespace `setScrollbarMarkers` is correct here even though the
 * per-batch pass uses the range-scoped form: this runs first and publishes
 * everything, and each later batch replaces only its own byte span.
 *
 * Over-limit files keep the old lazy behaviour rather than losing marks. The
 * size probe is the read itself — asking for `limit + 1` bytes costs a bounded
 * copy and tells us whether the buffer exceeds the limit, so no separate
 * length API is needed.
 */
async function prescanHeadingMarkers(bufferId: number): Promise<void> {
  const d = dialectOf(bufferId);
  const limit = prescanByteLimit();
  let text: string;
  try {
    text = await editor.getBufferText(bufferId, 0, limit + 1);
    // The caller turned compose on with `setViewMode`, which is queued. The
    // host answers the read above from inside the same drain — before it
    // republishes the snapshot `getBufferInfo` reads — so without this the
    // gate below races that republish and can still see compose off, and the
    // scan is skipped for a document that is composing. `flush` is what makes
    // a read observe the caller's own writes.
    await editor.flush();
  } catch (e) {
    editor.debug(`Heading pre-scan skipped for buffer ${bufferId}: ${e}`);
    return;
  }
  if (utf8Length(text) > limit) {
    editor.debug(`Heading pre-scan skipped for buffer ${bufferId}: over ${limit} bytes`);
    return;
  }
  // The awaits gave the user time to toggle compose off (or close the buffer);
  // publishing now would strand marks the disable path has already cleared.
  if (!isComposingInAnySplit(bufferId)) return;

  editor.setScrollbarMarkers(bufferId, HEADING_MARKER_NS, scanHeadings(text, d));
}

// Per-render column widths, keyed by a row's byte_start. Rebuilt at the top of
// every `lines_changed` pass (computeRowWidths) and read synchronously in the
// same pass by the conceal and border code.
let currentRowWidths: Map<number, number[]> = new Map();
/** Per row (keyed by `byte_start`): its table runs right to left — the
 * table's first strong letter is Hebrew/Arabic. Such a table is drawn as one
 * right-to-left block: every row (and every border line) starts with an RLM,
 * so the renderer lays even an all-English row of it out right to left, with
 * the first column on the right and the frame mirrored. */
let currentRowRtl: Map<number, boolean> = new Map();
/** Per row (keyed by `byte_start`): its table's column alignments, from the
 * delimiter row (`null`: as written, which is the start of the cell). */
let currentRowAlign: Map<number, Array<DocumentAlign | null>> = new Map();

/** How a cell's `pad` blank columns split around its content: `before` it
 * and `after` it, in the row's logical order. The cell is drawn
 * `␣ before content after`, so a right-aligned one keeps a blank before its
 * divider as a left-aligned one does after its own. */
function cellPadSplit(byteStart: number, col: number, pad: number): { before: number; after: number } {
  const align = currentRowAlign.get(byteStart)?.[col] ?? null;
  const ltr = align === "right"
    ? { before: Math.max(0, pad - 1), after: Math.min(1, pad) }
    : align === "center"
    ? { before: Math.floor(pad / 2), after: pad - Math.floor(pad / 2) }
    : { before: 0, after: pad };
  // Alignment is physical (`--:` is the right edge in either direction),
  // and an RTL row draws its logical start on the right, so an RTL row
  // mirrors an explicit left or right; a column with none keeps to its
  // start, as written.
  if (!currentRowRtl.get(byteStart) || (align !== "left" && align !== "right")) return ltr;
  const before = Math.max(0, ltr.after - 1);
  return { before, after: pad - before };
}

/** Whether `s`'s first strong letter is right-to-left (`null`: none). */
function firstStrongRtl(s: string): boolean | null {
  const m = s.match(/[\u0590-\u08FF\uFB1D-\uFDFF\uFE70-\uFEFF]|\p{L}/u);
  if (!m) return null;
  return /[\u0590-\u08FF\uFB1D-\uFDFF\uFE70-\uFEFF]/.test(m[0]);
}

/** The direction mark a row of an RTL table starts with ("" otherwise). */
function rowDirMark(byteStart: number): string {
  return currentRowRtl.get(byteStart) ? "\u200F" : "";
}

/** A cell divider of the row at `byteStart`. In an RTL table it is fenced by
 * direction marks, so an English word and a number in neighbouring cells
 * ("Avi | 25") stay in their own cells instead of joining into one
 * left-to-right run across the divider. */
function rowGlyph(byteStart: number, glyph: string): string {
  const m = rowDirMark(byteStart);
  return m ? m + glyph + m : glyph;
}

// Width memo: each table carries a marker whose payload is its accumulated
// per-column max content widths — NUMBERS ONLY, no positions. The marker's byte
// range is editor-owned and auto-shifts; it is used only to associate a later
// `lines_changed` batch with the same table (a race-tolerant overlap query),
// never for rendering — rows/borders are still positioned from the live event.
//
// Why a memo at all: the plugin only ever sees the rows in the current batch
// (off-screen rows aren't readable synchronously), so column widths computed
// from a single partial batch (e.g. a mouse-wheel scroll that misses the widest
// row) come out narrower than a batch that includes it — and the two render at
// different widths side by side. Accumulating GROW-ONLY across batches makes
// the widths converge upward and stay consistent as a table scrolls into view.
// Widths are numbers, so the memo is immune to the marker/event desync that the
// per-line border model removed. The marker is reset on edits that touch the
// table (see after_insert/after_delete) so a narrowed cell isn't stuck wide.
const TABLE_WIDTH_NS_PREFIX = "tw"; // marker id prefix
let nextTableWidthId = 1;

// Allocated column widths for the table row starting at `byte`, for the current
// render pass. Undefined if it isn't a width-resolved table row this pass.
function widthsForRow(byte: number): number[] | undefined {
  const w = currentRowWidths.get(byte);
  return w && w.length ? w : undefined;
}

/** How a table row is laid out across visual rows: the row texts the conceal
 * pass draws, and the source positions the soft-break pass breaks at.
 *
 * One function because the two passes have to agree exactly — the conceal for
 * visual row N covers the source between break N-1 and break N, so a break the
 * other pass didn't pick puts a row's text on the wrong side of a fold. They
 * were two copies of the same loop under a "must match" comment, which is how
 * they came to disagree.
 *
 * Returns `null` for a row that fits on one visual line.
 *
 * Break positions must be spaces: a Space token carries its own source offset,
 * while the characters inside a Text token all share the token's start, so a
 * break asked for mid-token silently never happens. They must also be spread
 * out — segment N+1 runs from the previous break + 1 up to this one, so two
 * adjacent spaces leave it empty, and a conceal over an empty range renders
 * nothing at all: the row it was carrying disappears into a blank line through
 * the middle of the table.
 */
interface TableRowLayout { visualLines: string[]; breakChars: number[] }
function tableRowLayout(
  lineContent: string,
  colWidths: number[],
  byteStart: number,
): TableRowLayout | null {
  let inner = lineContent.trim();
  if (inner.startsWith('|')) inner = inner.slice(1);
  if (inner.endsWith('|')) inner = inner.slice(0, -1);
  const cells = inner.split('|');
  const numCols = Math.min(cells.length, colWidths.length);

  const cellWrapped: string[][] = [];
  let maxVisualLines = 1;
  for (let ci = 0; ci < numCols; ci++) {
    // 1 leading + 1 trailing space margin, matching the frame's cell padding.
    const wrapped = wrapText(
      concealedText(cells[ci]).trim(), Math.max(1, colWidths[ci] - 2),
    );
    cellWrapped.push(wrapped);
    maxVisualLines = Math.max(maxVisualLines, wrapped.length);
  }

  // Cap to available source characters (excluding the trailing newline): each
  // extra visual row costs one break position, and there are only so many.
  let effLen = lineContent.length;
  if (effLen > 0 && lineContent[effLen - 1] === '\n') effLen--;
  if (effLen > 0 && lineContent[effLen - 1] === '\r') effLen--;
  maxVisualLines = Math.min(maxVisualLines, effLen);
  if (maxVisualLines <= 1) return null;

  const breakChars: number[] = [];
  let lastBreak = -1;
  for (let i = 1; i < effLen - 1 && breakChars.length < maxVisualLines - 1; i++) {
    if (lineContent[i] !== ' ' || i <= lastBreak + 1) continue;
    breakChars.push(i);
    lastBreak = i;
  }
  // A row with too few usable break positions renders the rows it can.
  const rows = breakChars.length + 1;

  const visualLines: string[] = [];
  for (let vl = 0; vl < rows; vl++) {
    let vline = '│';
    for (let ci = 0; ci < numCols; ci++) {
      const wrapW = Math.max(1, colWidths[ci] - 2);
      const text = cellWrapped[ci][vl] ?? '';
      // Laid out as a single-line cell is: `␣`, then the content placed as
      // the column's alignment says, in the rest of the column.
      const { before, after } = cellPadSplit(
        byteStart, ci, Math.max(0, wrapW + 1 - displayWidth(text)),
      );
      vline += ' ' + ' '.repeat(before) + text + ' '.repeat(after) + '│';
    }
    visualLines.push(vline);
  }
  return { visualLines, breakChars };
}

/** Whether a source line is a list item, for the inter-item spacing pass.
 * Indent widening doesn't matter here, so the measure is irrelevant. */
function isListItemContent(content: string): boolean {
  return listItemInfo(content, 0) !== null;
}

function markdownIsTableRow(content: string): boolean {
  const t = content.trim();
  return t.startsWith("|") || t.endsWith("|");
}

function isSepRowContent(content: string): boolean {
  return /^\|[-:\s|]+\|$/.test(content.trim());
}

function tableCells(content: string): string[] {
  let inner = content.trim();
  if (inner.startsWith("|")) inner = inner.slice(1);
  if (inner.endsWith("|")) inner = inner.slice(0, -1);
  return inner.split("|");
}

// Viewport-constrained per-column widths from accumulated max raw widths.
//
// The frame's own columns come off the top: one `│` per column plus the
// closing one. Two more go the way the thematic-break rule's do — the renderer
// reserves an end-of-line column, and a frame that reaches it wraps its right
// edge onto a row of its own. A table laid out at the full measure only got
// away with it while the pane was wider than the measure; in a pane narrower
// than the configured compose width (a vertical split, the file explorer
// open), `effectiveComposeWidth` clamps to the pane and every border line
// folded.
function allocatedFor(maxW: number[]): number[] {
  const composeW = effectiveComposeWidth(batchPaneWidth);
  const available = composeW - 2 - (maxW.length + 1);
  return distributeColumnWidths(maxW, available);
}

// Static map of named HTML entities to their Unicode replacements
const HTML_ENTITY_MAP: Record<string, string> = {
  nbsp: "\u00A0", amp: "&", lt: "<", gt: ">", mdash: "\u2014", ndash: "\u2013",
  hellip: "\u2026", rsquo: "\u2019", lsquo: "\u2018", rdquo: "\u201D", ldquo: "\u201C",
  bull: "\u2022", middot: "\u00B7", copy: "\u00A9", reg: "\u00AE", trade: "\u2122",
  times: "\u00D7", divide: "\u00F7", plusmn: "\u00B1", deg: "\u00B0",
  frac12: "\u00BD", frac14: "\u00BC", rarr: "\u2192", larr: "\u2190",
  harr: "\u2194", uarr: "\u2191", darr: "\u2193", euro: "\u20AC", pound: "\u00A3",
  yen: "\u00A5", cent: "\u00A2", sect: "\u00A7", para: "\u00B6",
  laquo: "\u00AB", raquo: "\u00BB", ensp: "\u2002", emsp: "\u2003", thinsp: "\u2009",
};

// =============================================================================
// Table border virtual lines (top/bottom + inter-row separators)
// =============================================================================
//
// Markdown tables source-encode only an underline-style separator between the
// header and the first data row.  In compose mode we already conceal the
// pipe characters into Unicode box-drawing (`│`, `├`, `┼`, `┤`).  This module
// adds the *missing* visual frame: a `┌─┬─┐` top border above the header,
// `├─┼─┤` separators between consecutive data rows (so each row reads as a
// distinct cell), and a `└─┴─┘` bottom border below the last row.
//
// Implementation:
//
//   * Borders are virtual lines (no source bytes) anchored at a row's
//     byte_start, emitted PER LINE in the shared namespace `md-tb`. Each row's
//     frame is cleared (byte-range scoped) and re-added every time that line is
//     in a `lines_changed` batch — exactly like the per-line conceal pass.
//   * First/last/source-separator classification is local: it comes from the
//     row plus its immediate neighbours in the same batch (see emitRowBorders).
//   * Border column widths are this render's `widthsForRow`, the same widths the
//     conceal pass uses, so borders line up with the cell conceals.

/** Build a horizontal table border line of the given style for a row. */
function buildTableBorderLine(
  allocated: number[],
  left: string,
  mid: string,
  right: string,
): string {
  // Each cell render is `│ <text padded to allocated[i] - 2> │` (2 chars of
  // inside padding).  The matching border slot must therefore be
  // `allocated[i]` wide of `─` characters between the corner/junction marks.
  const parts: string[] = [];
  for (let i = 0; i < allocated.length; i++) {
    const fill = "─".repeat(Math.max(1, allocated[i]));
    parts.push(fill);
  }
  return left + parts.join(mid) + right;
}

// Theme keys (resolved at render time so borders follow theme changes — same
// pattern as addOverlay's fg/bg). fg → editor.fg matches the concealed
// `│`/`─` glyphs inside rows so the frame has no seam; bg → editor.bg blends
// with the page rather than carving an opaque slab.
const tableBorderOptions = { fg: "editor.fg", bg: "editor.bg", composeOnly: true };

/** Remove table border virtual lines for this row, clearing its *whole content
 * range* `[byteStart, byteEnd)` — exactly like the per-line conceal clear.
 *
 * The frame is anchored at `byteStart`, but the clear must be range-wide, not a
 * single byte: under the async `lines_changed` lag a previously-emitted frame
 * rides a few bytes ahead of the event's `byteStart`, so a one-byte clear would
 * miss it and leave a stale doubled separator. A line-wide range tolerates that
 * lag the same way `clearConcealsInRange` does. The next row's frame (anchored
 * at this row's `byte_end`) is excluded by the half-open range, and re-emitted
 * by its own line. Called for *every* line in a batch — table or not — so a row
 * that stops being a table row loses its frame. */
function clearRowBorders(bufferId: number, byteStart: number, byteEnd: number): void {
  editor.clearVirtualLinesInRange(
    bufferId, TABLE_BORDER_NS, byteStart, Math.max(byteEnd, byteStart + 1),
  );
}

/** Emit this row's border frame, anchored at `byteStart`, for the current
 * render. Role is local: `isFirst`/`isLast` come from the row's immediate
 * neighbours in the same batch; `isSep`/`prevIsSep` skip the virtual separator
 * adjacent to the source `|---|` row (the conceals already render it). Pairs
 * with `clearRowBorders` (called first) so the clear+add land in one
 * `process_commands` batch — no one-frame strobe. */
function emitRowBorders(
  bufferId: number,
  byteStart: number,
  widths: number[],
  isFirst: boolean,
  isSep: boolean,
  prevIsSep: boolean,
  isLast: boolean,
): void {
  if (widths.length === 0) return;

  // The editor auto-stamps the lines_changed epoch onto each addVirtualLine and
  // remaps the anchor forward before placing it (see CoordMap) — the plugin
  // passes no epoch.
  const opts = tableBorderOptions;
  const dir = rowDirMark(byteStart);

  if (isFirst) {
    // Top border above the first row. ┌─┬─┐
    editor.addVirtualLine(
      bufferId, byteStart,
      dir + buildTableBorderLine(widths, "┌", "┬", "┐"),
      opts, true, TABLE_BORDER_NS, 0,
    );
  } else if (!isSep && !prevIsSep) {
    // Inter-row separator above this row. ├─┼─┤
    editor.addVirtualLine(
      bufferId, byteStart,
      dir + buildTableBorderLine(widths, "├", "┼", "┤"),
      opts, true, TABLE_BORDER_NS, 1,
    );
  }

  if (isLast) {
    // Bottom border below the last row. └─┴─┘
    editor.addVirtualLine(
      bufferId, byteStart,
      dir + buildTableBorderLine(widths, "└", "┴", "┘"),
      opts, false, TABLE_BORDER_NS, 0,
    );
  }
}

// =============================================================================
// Block-based parser for hanging indent support
// =============================================================================


/**
 * Parse a markdown document into blocks with structure info for wrapping
 */
function markdownParseBlocks(text: string): ParsedBlock[] {
  const blocks: ParsedBlock[] = [];
  const lines = text.split('\n');
  let byteOffset = 0;
  let inCodeBlock = false;
  // The delimiter that closes the display-math block we are in, or null.
  let mathCloser: string | null = null;

  for (let i = 0; i < lines.length; i++) {
    const line = lines[i];
    const lineStart = byteOffset;
    const lineEnd = byteOffset + line.length;

    // Code block detection
    const trimmed = line.trim();
    if (trimmed.startsWith('```')) {
      inCodeBlock = !inCodeBlock;
      blocks.push({
        type: 'code-fence',
        startByte: lineStart,
        endByte: lineEnd,
        leadingIndent: line.length - line.trimStart().length,
        marker: '',
        markerStartByte: lineStart,
        contentStartByte: lineStart,
        content: line,
        hangingIndent: 0,
        forceHardBreak: true,
      });
      byteOffset = lineEnd + 1;
      continue;
    }

    if (inCodeBlock) {
      blocks.push({
        type: 'code-content',
        startByte: lineStart,
        endByte: lineEnd,
        leadingIndent: 0,
        marker: '',
        markerStartByte: lineStart,
        contentStartByte: lineStart,
        content: line,
        hangingIndent: 0,
        forceHardBreak: true,
      });
      byteOffset = lineEnd + 1;
      continue;
    }

    // Display math (`$$ … $$`, `\[ … \]`): each line kept as written, never
    // re-flowed into the paragraph around it.
    const inDisplayMath = mathCloser !== null;
    if (inDisplayMath) {
      // A blank line ends it either way, as in `displayMathBlocks`.
      if (trimmed === "" || trimmed.endsWith(mathCloser!)) mathCloser = null;
    } else if (singleLineDisplayMath(trimmed) === null) {
      mathCloser = displayMathOpener(trimmed);
    }
    if ((inDisplayMath && trimmed !== "") || mathCloser !== null || singleLineDisplayMath(trimmed) !== null) {
      blocks.push({
        type: 'code-content',
        startByte: lineStart,
        endByte: lineEnd,
        leadingIndent: line.length - line.trimStart().length,
        marker: '',
        markerStartByte: lineStart,
        contentStartByte: lineStart,
        content: line,
        hangingIndent: 0,
        forceHardBreak: true,
      });
      byteOffset = lineEnd + 1;
      continue;
    }

    // Empty line
    if (trimmed.length === 0) {
      blocks.push({
        type: 'empty',
        startByte: lineStart,
        endByte: lineEnd,
        leadingIndent: 0,
        marker: '',
        markerStartByte: lineStart,
        contentStartByte: lineStart,
        content: '',
        hangingIndent: 0,
        forceHardBreak: true,
      });
      byteOffset = lineEnd + 1;
      continue;
    }

    // Headers: # Heading
    const headerMatch = line.match(/^(\s*)(#{1,6})\s+(.*)$/);
    if (headerMatch) {
      const leadingIndent = headerMatch[1].length;
      const marker = headerMatch[2] + ' ';
      const content = headerMatch[3];
      blocks.push({
        type: 'heading',
        startByte: lineStart,
        endByte: lineEnd,
        leadingIndent,
        marker,
        markerStartByte: lineStart + leadingIndent,
        contentStartByte: lineStart + leadingIndent + marker.length,
        content,
        hangingIndent: 0,
        forceHardBreak: true,
        headingLevel: headerMatch[2].length,
      });
      byteOffset = lineEnd + 1;
      continue;
    }

    // Horizontal rule
    if (trimmed.match(/^(-{3,}|\*{3,}|_{3,})$/)) {
      blocks.push({
        type: 'hr',
        startByte: lineStart,
        endByte: lineEnd,
        leadingIndent: line.length - line.trimStart().length,
        marker: '',
        markerStartByte: lineStart,
        contentStartByte: lineStart,
        content: line,
        hangingIndent: 0,
        forceHardBreak: true,
      });
      byteOffset = lineEnd + 1;
      continue;
    }

    // Checkbox: - [ ] or - [x]
    const checkboxMatch = line.match(/^(\s*)([-*+])\s+(\[[ x]\])\s+(.*)$/);
    if (checkboxMatch) {
      const leadingIndent = checkboxMatch[1].length;
      const bullet = checkboxMatch[2];
      const checkbox = checkboxMatch[3];
      const marker = bullet + ' ' + checkbox + ' ';
      const content = checkboxMatch[4];
      const checked = checkbox === '[x]';
      blocks.push({
        type: 'checkbox',
        startByte: lineStart,
        endByte: lineEnd,
        leadingIndent,
        marker,
        markerStartByte: lineStart + leadingIndent,
        contentStartByte: lineStart + leadingIndent + marker.length,
        content,
        hangingIndent: leadingIndent + marker.length,
        forceHardBreak: true,
        checked,
      });
      byteOffset = lineEnd + 1;
      continue;
    }

    // Unordered list: - item or * item or + item
    const bulletMatch = line.match(/^(\s*)([-*+])\s+(.*)$/);
    if (bulletMatch) {
      const leadingIndent = bulletMatch[1].length;
      const bullet = bulletMatch[2];
      const marker = bullet + ' ';
      const content = bulletMatch[3];
      blocks.push({
        type: 'list-item',
        startByte: lineStart,
        endByte: lineEnd,
        leadingIndent,
        marker,
        markerStartByte: lineStart + leadingIndent,
        contentStartByte: lineStart + leadingIndent + marker.length,
        content,
        hangingIndent: leadingIndent + marker.length,
        forceHardBreak: true,
      });
      byteOffset = lineEnd + 1;
      continue;
    }

    // Ordered list: 1. item
    const orderedMatch = line.match(/^(\s*)(\d+\.)\s+(.*)$/);
    if (orderedMatch) {
      const leadingIndent = orderedMatch[1].length;
      const number = orderedMatch[2];
      const marker = number + ' ';
      const content = orderedMatch[3];
      blocks.push({
        type: 'ordered-list',
        startByte: lineStart,
        endByte: lineEnd,
        leadingIndent,
        marker,
        markerStartByte: lineStart + leadingIndent,
        contentStartByte: lineStart + leadingIndent + marker.length,
        content,
        hangingIndent: leadingIndent + marker.length,
        forceHardBreak: true,
      });
      byteOffset = lineEnd + 1;
      continue;
    }

    // Block quote: > text
    const quoteMatch = line.match(/^(\s*)(>)\s*(.*)$/);
    if (quoteMatch) {
      const leadingIndent = quoteMatch[1].length;
      const marker = '> ';
      const content = quoteMatch[3];
      blocks.push({
        type: 'blockquote',
        startByte: lineStart,
        endByte: lineEnd,
        leadingIndent,
        marker,
        markerStartByte: lineStart + leadingIndent,
        contentStartByte: lineStart + leadingIndent + 2, // "> " is 2 chars
        content,
        hangingIndent: leadingIndent + 2,
        forceHardBreak: true,
      });
      byteOffset = lineEnd + 1;
      continue;
    }

    // Image: ![alt](url)
    if (trimmed.match(/^!\[.*\]\(.*\)$/)) {
      blocks.push({
        type: 'image',
        startByte: lineStart,
        endByte: lineEnd,
        leadingIndent: line.length - line.trimStart().length,
        marker: '',
        markerStartByte: lineStart,
        contentStartByte: lineStart,
        content: line,
        hangingIndent: 0,
        forceHardBreak: true,
      });
      byteOffset = lineEnd + 1;
      continue;
    }

    // Table row: | cell | cell | or separator |---|---|
    if (trimmed.startsWith('|') || trimmed.endsWith('|')) {
      blocks.push({
        type: 'table-row',
        startByte: lineStart,
        endByte: lineEnd,
        leadingIndent: line.length - line.trimStart().length,
        marker: '',
        markerStartByte: lineStart,
        contentStartByte: lineStart,
        content: line,
        hangingIndent: 0,
        forceHardBreak: true,
      });
      byteOffset = lineEnd + 1;
      continue;
    }

    // Hard break (trailing spaces or backslash)
    const hasHardBreak = line.endsWith('  ') || line.endsWith('\\');

    // Default: paragraph
    const leadingIndent = line.length - line.trimStart().length;
    blocks.push({
      type: 'paragraph',
      startByte: lineStart,
      endByte: lineEnd,
      leadingIndent,
      marker: '',
      markerStartByte: lineStart + leadingIndent,
      contentStartByte: lineStart + leadingIndent,
      content: trimmed,
      hangingIndent: leadingIndent,  // Paragraph continuation aligns with first line
      forceHardBreak: hasHardBreak,
    });
    byteOffset = lineEnd + 1;
  }

  return blocks;
}

// Check if a file is a markdown file
/** Whether compose mode reads files at `path`: in some dialect. */
function isComposableFile(path: string): boolean {
  return dialectForPath(path) !== null;
}


// Enable full compose mode for a buffer (explicit toggle or restore from session).
// Idempotent: safe to call when already in compose mode (re-applies line numbers,
// line wrap, and layout hints — needed after session restore where Rust already has
// ViewMode::Compose but the plugin hasn't applied its settings yet).
// `splitId` names the pane to compose; by default, the one in focus.
function enableMarkdownCompose(bufferId: number, splitId: number | null = null): void {
  const info = editor.getBufferInfo(bufferId);
  if (!info || !isComposableFile(info.path)) return;

  // Entering preview: a renderer that could not be run before (not yet
  // installed, say) is tried again.
  retryUnavailableCommands();

  // Tell Rust side this buffer is in compose mode (idempotent)
  editor.setViewMode(bufferId, "compose");

  // Hide line numbers in compose mode. This runs again on every
  // `buffer_activated`, including switching back to a tab that is already
  // composing, so it passes an opinion rather than a setting: the editor keeps
  // it apart from the user's own "Toggle Line Numbers (Current Buffer)" pin,
  // which still wins here and is what comes back on the way out (issue #2931).
  editor.setLineNumbersDefault(bufferId, false);

  // Same for the gutter's fold arrows: they are a code-editor affordance, and
  // a document preview with no line numbers has no use for them — they only
  // break up the clean left edge.
  editor.setFoldIndicators(bufferId, false);

  // And for indentation guides. They are a code-editor affordance too, and a
  // composed document has nothing for them to guide: the indentation they would
  // track belongs to the SOURCE — a list item's continuation lines, a fenced
  // block's body — which compose mode has already re-laid-out or concealed. The
  // guides that survived that drew as a column of disconnected verticals beside
  // reflowed paragraphs, tracking indents no longer on screen.
  editor.setIndentationGuide(bufferId, false);

  // Enable native line wrapping so that long lines without whitespace
  // (which the plugin can't soft-break) are force-wrapped by the Rust
  // wrapping transform at the content width.
  //
  // Scoped to THIS split, not to every split showing the buffer (which is what
  // a `null` split id means). Compose mode is a property of one pane: a
  // markdown buffer open in two panes, one composing and one in source, had
  // wrap forced on in the source pane every time focus landed on the composing
  // one — this hook runs on `buffer_activated`, so merely switching between
  // the two rewrote the source pane's setting.
  editor.setLineWrap(bufferId, splitId ?? editor.getActiveSplitId(), true);

  // Set layout hints for centered margins. With no explicit session choice
  // this resolves to the configured page width (default 80), so compose opens
  // as a readable measure rather than running the full pane width.
  editor.setLayoutHints(bufferId, splitId, { composeWidth: activeComposeWidth() ?? undefined });

  // Trigger a refresh so lines_changed hooks fire for visible content
  editor.refreshLines(bufferId);

  // Mark every heading in the document, not just the ones scrolled past.
  // Fire-and-forget: the per-batch pass below keeps the marks current either
  // way, so a failed or skipped scan degrades to the old lazy behaviour.
  void prescanHeadingMarkers(bufferId);
  // What the dialect reads of the whole document (a Typst document's
  // definitions and numbering, for the programs that draw its blocks).
  void dialectOf(bufferId).documents?.refresh(bufferId);
  // What waits for the folder to be trusted, or programs to be installed,
  // for the document's notice.
  void trustNotice.refresh(bufferId);

  editor.debug(`Markdown compose enabled for buffer ${bufferId}`);
}

// Disable compose mode for a buffer
function disableMarkdownCompose(bufferId: number): void {
  if (isComposing(bufferId)) {
    // Tell Rust side this buffer is back in source mode
    editor.setViewMode(bufferId, "source");

    // Withdraw the line-number opinion rather than forcing the gutter back on:
    // `null` restores whatever the user's own setting resolves to, which for
    // someone who had `editor.line_numbers` off, or who pinned this buffer, is
    // not necessarily "on".
    editor.setLineNumbersDefault(bufferId, null);

    // Same for the fold indicators and the indentation guides — `null`
    // withdraws the opinion rather than forcing them on, so a user who had
    // either turned off keeps them off on the way out.
    editor.setFoldIndicators(bufferId, null);
    editor.setIndentationGuide(bufferId, null);

    clearComposeDecorations(bufferId);
    editor.debug(`Markdown compose disabled for buffer ${bufferId}`);
  }
}

// Remove everything compose drew on the buffer, and its page-width layout
// hints. Decorations live on the buffer, not on a pane, so this is for when
// no pane composes the buffer any more.
function clearComposeDecorations(bufferId: number): void {
  // Clear all table border virtual lines (one shared namespace) so the frame
  // can't linger as orphaned virtual lines after compose is toggled off, and
  // drop the per-table width memos.
  editor.clearVirtualTextNamespace(bufferId, TABLE_BORDER_NS);
  // Same for the inter-list-item spacer rows, so they can't linger as
  // orphaned virtual lines after compose is toggled off.
  editor.clearVirtualTextNamespace(bufferId, LIST_SPACING_NS);
  editor.clearVirtualTextNamespace(bufferId, MERMAID_VIRTUAL_LINE_NS);
  editor.clearVirtualTextNamespace(bufferId, MATH_VIRTUAL_LINE_NS);
  editor.clearVirtualTextNamespace(bufferId, IMAGE_NS);
  trustNotice.clear(bufferId);
  unfollowImages(bufferId);
  specialBlockRangesByBuffer.delete(bufferId);
  // And the code blocks' side rails, which are inline virtual text rather
  // than virtual lines and so are not covered by the namespace clears.
  editor.removeVirtualTextsByPrefix(bufferId, CODE_RAIL_ID_PREFIX);
  const memos = (editor.queryMarkers(bufferId, 0, 0x7fffffff) as Array<{ id: string }>) || [];
  for (const m of memos) {
    if (m.id.startsWith(TABLE_WIDTH_NS_PREFIX)) editor.deleteMarker(bufferId, m.id);
  }

  // Clear layout hints, emphasis overlays, conceals, and soft breaks
  editor.setLayoutHints(bufferId, null, {});
  editor.clearNamespace(bufferId, "md-emphasis");
  editor.clearConcealNamespace(bufferId, "md-syntax");
  editor.clearSoftBreakNamespace(bufferId, "md-wrap");
  editor.clearScrollbarMarkers(bufferId, HEADING_MARKER_NS);
  editor.clearDocumentLineNamespace(bufferId, DOC_NS);

  editor.refreshLines(bufferId);
}

// Toggle markdown compose mode for current buffer

// Toggle compose/preview mode for ALL open (and future) markdown buffers.
function markdownToggleComposeAll(): void {
  const newValue = !getGlobalComposeEnabled();
  setGlobalComposeEnabled(newValue);

  const buffers = editor.listBuffers();
  for (const buf of buffers) {
    if (!isComposableFile(buf.path)) continue;

    if (newValue) {
      enableMarkdownCompose(buf.id);
    } else {
      disableMarkdownCompose(buf.id);
    }
  }

  const active = editor.getActiveBufferId();
  const info = editor.getBufferInfo(active);
  updateViewContexts(!info || !isComposableFile(info.path) ? null
    : dualHere(active) ? "dual" : newValue ? "rendered" : "source");
  if (newValue) {
    editor.setStatus(editor.t("status.compose_all_on"));
  } else {
    editor.setStatus(editor.t("status.compose_all_off"));
  }
}
registerHandler("markdownToggleComposeAll", markdownToggleComposeAll);

// =============================================================================
// View modes: Source, Rendered, and Source/Compose dual mode (the source
// beside its composed view)
// =============================================================================
//
// Source and Rendered act on the pane in focus, as Toggle Compose does. Dual mode
// shows the file twice in that pane, side by side: a source panel and a
// rendered one, scrolling together. It is a buffer group whose panels show the
// file itself, so both edit it, shown in the file's own tab. Leaving dual mode
// closes the group, and the tab shows the file again, as it was.

/** A dual-mode tab: its buffer group, the file it shows, and the pane it opened
 * in. Group ids are per window, so the window is part of its name. */
interface DualView {
  groupId: number;
  windowId: WindowId;
  bufferId: number;
  hostSplit: number;
}
const duals: DualView[] = [];

/** The dual view of `bufferId` in the pane in focus, if there is one. One whose
 * pane is gone (closed, its tabs taken by a neighbour) matches any pane. */
function dualHere(bufferId: number): DualView | undefined {
  const info = editor.getBufferInfo(bufferId);
  const active = editor.getActiveSplitId();
  // Panes on screen, and the panes holding the file behind a tab (a pane
  // showing a dual-mode tab is listed only there).
  const panes = [
    ...(editor.listSplits() || []).map((s: SplitSnapshot) => s.splitId),
    ...(info?.splits ?? []),
  ];
  return duals.find((d) =>
    d.bufferId === bufferId && d.windowId === info?.window_id
    && (d.hostSplit === active || !panes.includes(d.hostSplit)));
}

function forgetDual(dual: DualView): void {
  duals.splice(duals.indexOf(dual), 1);
}

/** A dual-mode tab closed: the user closed it or the file, or a mode command
 * left dual mode. With no pane composing the file any more, compose's decorations go. */
editor.on("buffer_group_closed", async (data) => {
  const dual = duals.find((d) => d.groupId === data.group_id && d.windowId === data.window_id);
  if (!dual) return;
  forgetDual(dual);
  await editor.flush();
  if (editor.getBufferInfo(dual.bufferId) && !isComposingInAnySplit(dual.bufferId)) {
    clearComposeDecorations(dual.bufferId);
  }
});

/** Close the dual-mode tab of `bufferId` in the pane in focus, if it has one, and
 * wait for the pane to show the file again. */
async function leaveDual(bufferId: number): Promise<void> {
  const dual = dualHere(bufferId);
  if (!dual) return;
  forgetDual(dual);
  editor.closeBufferGroup(dual.groupId);
  await editor.flush();
  if (!isComposingInAnySplit(bufferId)) clearComposeDecorations(bufferId);
}

type ViewMode = "source" | "rendered" | "dual";

function currentViewMode(bufferId: number): ViewMode {
  if (dualHere(bufferId)) return "dual";
  return isComposing(bufferId) ? "rendered" : "source";
}

/** The contexts the View menu's Markdown rows read (`addMenuItem`): a row
 * is enabled in a document compose reads, and the view the active one is
 * in is checked. `mode`: the view just chosen (the buffer's info may not
 * say so yet), else read from the active buffer; null for no document. */
const VIEW_CONTEXTS: Record<ViewMode, string> = {
  source: "markdown-view-source",
  rendered: "markdown-view-rendered",
  dual: "markdown-view-dual",
};
const DOCUMENT_CONTEXT = "markdown-document";
function updateViewContexts(mode?: ViewMode | null): void {
  if (mode === undefined) {
    const bufferId = editor.getActiveBufferId();
    const info = editor.getBufferInfo(bufferId);
    mode = info && isComposableFile(info.path) ? currentViewMode(bufferId) : null;
  }
  editor.setContext(DOCUMENT_CONTEXT, mode !== null);
  for (const [m, name] of Object.entries(VIEW_CONTEXTS)) editor.setContext(name, m === mode);
}

/** The active buffer, if it is a markdown file; otherwise says so and returns null. */
function activeMarkdownBuffer(): number | null {
  const bufferId = editor.getActiveBufferId();
  const info = editor.getBufferInfo(bufferId);
  if (!info) return null;
  if (!isComposableFile(info.path)) {
    editor.setStatus(editor.t("status.not_markdown_file"));
    return null;
  }
  return bufferId;
}

async function markdownModeSource(): Promise<void> {
  const bufferId = activeMarkdownBuffer();
  if (bufferId === null) return;
  await leaveDual(bufferId);
  disableMarkdownCompose(bufferId);
  updateViewContexts("source");
  editor.setStatus(editor.t("cmd.mode_source"));
}
registerHandler("markdownModeSource", markdownModeSource);

/** The rendered view; chosen in it, back to the source (as its View menu
 * row, checked, is unchecked). */
async function markdownModeRendered(): Promise<void> {
  const bufferId = activeMarkdownBuffer();
  if (bufferId === null) return;
  if (currentViewMode(bufferId) === "rendered") return markdownModeSource();
  await leaveDual(bufferId);
  enableMarkdownCompose(bufferId);
  editor.refreshLines(bufferId);
  updateViewContexts("rendered");
  editor.setStatus(editor.t("cmd.mode_rendered"));
}
registerHandler("markdownModeRendered", markdownModeRendered);

/** The source and rendered views side by side; chosen in them, back to the
 * source alone. */
async function markdownModeDual(): Promise<void> {
  const bufferId = activeMarkdownBuffer();
  if (bufferId === null) return;
  if (dualHere(bufferId)) return markdownModeSource();
  // Dual mode opens in the pane in focus, which leaves compose first if it
  // was composing.
  disableMarkdownCompose(bufferId);
  const name = editor.getBufferInfo(bufferId)?.name ?? "";
  // The group opens in this pane.
  const hostSplit = editor.getActiveSplitId();
  const panel = (id: string) => ({ type: "scrollable", id, bufferId });
  // Shown in the file's own tab, not a tab of its own.
  const group = await editor.createBufferGroup(
    editor.t("dual.tab_name", { name }),
    "",
    JSON.stringify({ type: "split", direction: "h", ratio: 0.5, first: panel("source"), second: panel("preview") }),
    { inTabOf: bufferId },
  );
  duals.push({
    groupId: group.groupId,
    windowId: editor.getBufferInfo(bufferId)?.window_id ?? editor.activeWindow(),
    bufferId,
    hostSplit,
  });
  // Compose the preview panel. The settings that name no pane apply to
  // the one in focus, so it takes the focus while they are made.
  editor.focusBufferGroupPanel(group.groupId, "preview");
  enableMarkdownCompose(bufferId, group.panelSplits.preview);
  // Indentation guides are a setting of the buffer, not of a pane, so
  // compose's opinion would hide them in the source panel too. Withdraw
  // it: the source panel is where the user edits.
  editor.setIndentationGuide(bufferId, null);
  // The preview panel's split id names the sync group: unique while the
  // panel lives, which is as long as the group does, so a reloaded plugin
  // never reuses an id an earlier dual view still holds.
  const { source, preview } = group.panelSplits;
  editor.createScrollSyncGroup(preview, source, preview);
  editor.focusBufferGroupPanel(group.groupId, "source");
  updateViewContexts("dual");
  editor.setStatus(editor.t("cmd.mode_dual"));
}
registerHandler("markdownModeDual", markdownModeDual);

// Source → Rendered → side by side → Source.
async function markdownCycleMode(): Promise<void> {
  const bufferId = activeMarkdownBuffer();
  if (bufferId === null) return;
  const mode = currentViewMode(bufferId);
  if (mode === "source") await markdownModeRendered();
  else if (mode === "rendered") await markdownModeDual();
  else await markdownModeSource();
}
registerHandler("markdownCycleMode", markdownCycleMode);


/**
 * Extract text content from incoming tokens
 * Reconstructs the source text from ViewTokenWire tokens
 */
function extractTextFromTokens(tokens: ViewTokenWire[]): string {
  let text = '';
  for (const token of tokens) {
    const kind = token.kind;
    if (kind === "Newline") {
      text += '\n';
    } else if (kind === "Space") {
      text += ' ';
    } else if (kind === "Break") {
      // Soft break, ignore for text extraction
    } else if (typeof kind === 'object' && 'Text' in kind) {
      text += kind.Text;
    }
  }
  return text;
}


// =============================================================================
// Line-level conceal/overlay processing
// =============================================================================
// Conceals and overlays are managed per-line using targeted range-based clearing.
// The lines_changed hook processes newly visible or edited lines.
// The after_insert/after_delete hooks clear affected byte ranges.
// and soft wrapping.


// ---------------------------------------------------------------------------
// Shared inline span detection — used by both processLineConceals (to apply
// conceals + overlays) and concealedText (to compute visible table widths).
// ---------------------------------------------------------------------------


/** Columns given to the math tool for an inline formula: enough that it
 * never wraps one, so its output is one row when the formula fits on one. */
const INLINE_MATH_WIDTH = 1000;

/** Find all inline spans that would produce conceals in the given text. */

/**
 * `bufferId` is the buffer to redraw when the math tool's drawing of an
 * inline formula arrives; without one (measuring text) only drawings already
 * in hand are used.
 */
function markdownInlineSpans(text: string, bufferId: number | null = null): InlineSpan[] {
  const spans: InlineSpan[] = [];
  let m: RegExpExecArray | null;

  // Inline math, as `[start, end)` character ranges. Filled by step 0 and 1.5.
  const mathSpanCharRanges: [number, number][] = [];
  function overlapsMath(start: number, end: number): boolean {
    for (const [s, e] of mathSpanCharRanges) {
      if (start < e && end > s) return true;
    }
    return false;
  }
  function pushMath(ms: number, me: number, delimLen: number, formula: string): void {
    mathSpanCharRanges.push([ms, me]);
    // The tool's drawing replaces the formula when it is one row; otherwise
    // the source stays, still styled (and still kept from emphasis) as math.
    // A formula the tool can't draw on one row (`V^4_3` stacks its scripts),
    // or that no tool draws, is written as text, its scripts in Unicode's
    // script characters (`math_text.ts`, as an export without the tool
    // sets it), when it can be.
    const rows = externalRows("math", formula, INLINE_MATH_WIDTH, bufferId);
    const drawn = rows !== null && rows.length === 1 ? rows[0].text.trim() : formulaUnicode(formula);
    spans.push({
      type: 'math',
      matchStart: ms, matchEnd: me,
      contentStart: ms + delimLen, contentEnd: me - delimLen,
      concealRanges: drawn !== null ? [{ start: ms, end: me, replacement: drawn }] : [],
    });
  }

  // 0. GitLab's inline math, $`...`$. Taken before code spans, which would
  //    otherwise claim the backticked part and leave the dollars around it.
  const gitlabMathRe = /\$`([^`\n]+)`\$/g;
  while ((m = gitlabMathRe.exec(text)) !== null) {
    pushMath(m.index, m.index + m[0].length, 2, m[1]);
  }

  // 1. Code spans (also builds exclusion set)
  const codeSpanCharRanges: [number, number][] = [];
  const codeRe = /(?<!`)(`)((?:[^`]|(?<=\\)`)+)\1(?!`)/g;
  while ((m = codeRe.exec(text)) !== null) {
    const ms = m.index;
    const me = ms + m[0].length;
    if (overlapsMath(ms, me)) continue;
    codeSpanCharRanges.push([ms, me]);
    spans.push({
      type: 'code',
      matchStart: ms, matchEnd: me,
      contentStart: ms + 1, contentEnd: me - 1,
      concealRanges: [
        { start: ms, end: ms + 1, replacement: null },
        { start: me - 1, end: me, replacement: null },
      ],
    });
  }

  function inCodeSpan(charPos: number): boolean {
    for (const [s, e] of codeSpanCharRanges) {
      if (charPos >= s && charPos < e) return true;
    }
    return false;
  }
  function overlapsCode(start: number, end: number): boolean {
    for (const [s, e] of codeSpanCharRanges) {
      if (start < e && end > s) return true;
    }
    return false;
  }

  // 1.5 Inline math: $...$, and MathJax/KaTeX's \(...\)
  // Pandoc's rule, which keeps prices from pairing up: the formula neither
  // starts nor ends with a space, and the closing `$` is not followed by a
  // digit. "$10 and $20", "$5-$10" and "$20/month or $200/year" are text.
  const mathRe = /(?<![\\$])\$(?![$\s])([^$\n]*?[^$\s\\])\$(?![$\d])/g;
  while ((m = mathRe.exec(text)) !== null) {
    const ms = m.index;
    const me = ms + m[0].length;
    if (overlapsCode(ms, me) || overlapsMath(ms, me)) {
      // Not this pair; the closing `$` may still open the next one.
      mathRe.lastIndex = me - 1;
      continue;
    }
    pushMath(ms, me, 1, m[1]);
  }
  const parenMathRe = /(?<!\\)\\\(([^\n]+?)\\\)/g;
  while ((m = parenMathRe.exec(text)) !== null) {
    const ms = m.index;
    const me = ms + m[0].length;
    if (overlapsCode(ms, me) || overlapsMath(ms, me)) continue;
    pushMath(ms, me, 2, m[1]);
  }

  function inMathSpan(charPos: number): boolean {
    for (const [s, e] of mathSpanCharRanges) {
      if (charPos >= s && charPos < e) return true;
    }
    return false;
  }

  // 2. Emphasis
  const emphasisPatterns: [RegExp, InlineSpan['type'], number][] = [
    [/\*{3}([^*]+)\*{3}/g, 'bold-italic', 3],
    [/(?<!\*)\*{2}(?!\*)([^*]+?)(?<!\*)\*{2}(?!\*)/g, 'bold', 2],
    [/(?<!\*)\*(?!\*)([^*]+?)(?<!\*)\*(?!\*)/g, 'italic', 1],
    [/~~([^~]+)~~/g, 'strikethrough', 2],
  ];
  for (const [pattern, type, markerLen] of emphasisPatterns) {
    const re = new RegExp(pattern.source, pattern.flags);
    while ((m = re.exec(text)) !== null) {
      if (inCodeSpan(m.index) || inMathSpan(m.index)) continue;
      const ms = m.index;
      const me = ms + m[0].length;
      spans.push({
        type,
        matchStart: ms, matchEnd: me,
        contentStart: ms + markerLen,
        contentEnd: ms + markerLen + m[1].length,
        concealRanges: [
          { start: ms, end: ms + markerLen, replacement: null },
          { start: me - markerLen, end: me, replacement: null },
        ],
      });
    }
  }

  // 3. Links
  const linkRe = /(?<!!)\[([^\]]+)\]\(([^)]+)\)/g;
  while ((m = linkRe.exec(text)) !== null) {
    if (inCodeSpan(m.index) || inMathSpan(m.index)) continue;
    const ms = m.index;
    const me = ms + m[0].length;
    const textEnd = ms + 1 + m[1].length;
    spans.push({
      type: 'link',
      matchStart: ms, matchEnd: me,
      contentStart: ms + 1, contentEnd: textEnd,
      concealRanges: [
        { start: ms, end: ms + 1, replacement: null },
        { start: textEnd, end: me, replacement: ` — ${m[2]}` },
      ],
      linkUrl: m[2],
    });
  }

  // 4. Raised and lowered text, `<sup>…</sup>` and `<sub>…</sub>`: in
  //    Unicode's script characters where each has one (`s⁻¹`, `H₂O`), as
  //    the formulas are; else its text, the tags hidden.
  const scriptRe = /<(sup|sub)>([^<>\n]*)<\/\1>/gi;
  while ((m = scriptRe.exec(text)) !== null) {
    if (inCodeSpan(m.index) || inMathSpan(m.index)) continue;
    const ms = m.index;
    const me = ms + m[0].length;
    const open = m[1].length + 2;
    const script = scriptUnicode(m[2], m[1].toLowerCase() === "sup");
    spans.push({
      type: 'script',
      matchStart: ms, matchEnd: me,
      contentStart: ms + open, contentEnd: me - open - 1,
      concealRanges: script !== null && m[2] !== ""
        ? [{ start: ms, end: me, replacement: script }]
        : [{ start: ms, end: ms + open, replacement: null }, { start: me - open - 1, end: me, replacement: null }],
    });
  }

  // 5. Footnotes: a mark (`[^label]`), and the label opening a note's text
  //    (`[^label]: …`), raised where its characters can be (`[^1]` is `¹`).
  const noteRe = /\[\^([^\]\s]+)\](:?)/g;
  while ((m = noteRe.exec(text)) !== null) {
    if (inCodeSpan(m.index) || inMathSpan(m.index)) continue;
    const raised = scriptUnicode(m[1], true);
    if (raised === null) continue;
    const ms = m.index;
    const definition = m[2] === ":" && MARKDOWN_NOTE_DEF.test(text.slice(0, ms + m[0].length));
    const me = ms + m[0].length - (definition ? 0 : m[2].length);
    spans.push({
      type: 'note',
      matchStart: ms, matchEnd: me,
      contentStart: ms + 2, contentEnd: ms + 2 + m[1].length,
      concealRanges: [{ start: ms, end: me, replacement: raised }],
    });
  }

  // 6. HTML entities
  const namedEntityRe = /&(nbsp|amp|lt|gt|mdash|ndash|hellip|rsquo|lsquo|rdquo|ldquo|bull|middot|copy|reg|trade|times|divide|plusmn|deg|frac12|frac14|rarr|larr|harr|uarr|darr|euro|pound|yen|cent|sect|para|laquo|raquo|ensp|emsp|thinsp);/g;
  while ((m = namedEntityRe.exec(text)) !== null) {
    if (inCodeSpan(m.index)) continue;
    const replacement = HTML_ENTITY_MAP[m[1]];
    if (!replacement) continue;
    spans.push({
      type: 'entity',
      matchStart: m.index, matchEnd: m.index + m[0].length,
      contentStart: m.index, contentEnd: m.index + m[0].length,
      concealRanges: [{ start: m.index, end: m.index + m[0].length, replacement }],
    });
  }
  const numericDecEntityRe = /&#(\d{1,6});/g;
  while ((m = numericDecEntityRe.exec(text)) !== null) {
    if (inCodeSpan(m.index)) continue;
    const cp = parseInt(m[1], 10);
    if (cp < 1 || cp > 0x10FFFF) continue;
    spans.push({
      type: 'entity',
      matchStart: m.index, matchEnd: m.index + m[0].length,
      contentStart: m.index, contentEnd: m.index + m[0].length,
      concealRanges: [{ start: m.index, end: m.index + m[0].length, replacement: String.fromCodePoint(cp) }],
    });
  }
  const numericHexEntityRe = /&#x([0-9a-fA-F]{1,6});/g;
  while ((m = numericHexEntityRe.exec(text)) !== null) {
    if (inCodeSpan(m.index)) continue;
    const cp = parseInt(m[1], 16);
    if (cp < 1 || cp > 0x10FFFF) continue;
    spans.push({
      type: 'entity',
      matchStart: m.index, matchEnd: m.index + m[0].length,
      contentStart: m.index, contentEnd: m.index + m[0].length,
      concealRanges: [{ start: m.index, end: m.index + m[0].length, replacement: String.fromCodePoint(cp) }],
    });
  }

  return spans;
}

/**
 * Return the visible text of a string after applying all inline conceals.
 * Used for table column width calculation so emphasis/link syntax is not
 * counted towards cell width.
 */
function concealedText(text: string): string {
  const ranges: Array<{start: number; end: number; replacement: string | null}> = [];
  for (const span of findInlineSpans(text)) {
    ranges.push(...span.concealRanges);
  }
  ranges.sort((a, b) => a.start - b.start);

  let result = '';
  let pos = 0;
  for (const r of ranges) {
    if (r.start < pos) continue; // overlapping range
    if (r.start > pos) result += text.slice(pos, r.start);
    if (r.replacement !== null) result += r.replacement;
    pos = r.end;
  }
  result += text.slice(pos);
  return result;
}

// Terminal column width (wide glyphs = 2), matching the renderer's layout.
function displayWidth(text: string): number {
  return editor.stringWidth(text);
}

const MIN_COL_W = 3;

/**
 * Return the effective compose width for layout: the configured compose
 * width clamped to the available viewport width.
 *
 * When `config.composeWidth` is explicitly set (e.g. 80) but the editor
 * content area is smaller (e.g. after the File Explorer sidebar opens),
 * using the configured value verbatim overflows the viewport. The Rust
 * render layer already clamps the compose area the same way in
 * `calculate_compose_layout`; plugin-side computations (table column
 * allocation, soft-wrap width) need to match.
 */
function effectiveComposeWidth(viewportWidth: number): number {
  const cw = activeComposeWidth();
  if (cw == null) return viewportWidth;
  return Math.min(cw, viewportWidth);
}

/**
 * Fit a table's columns into `available` columns.
 *
 * A column that fits in an even share of the room keeps its natural width,
 * and the columns wider than that share what is left, in proportion to
 * their natural widths. Shrinking every column in proportion instead wrapped
 * a 5-wide `Water` column under a long description cell beside it, though
 * the short column's width was a sliver of the cut it was asked to take.
 */
function distributeColumnWidths(maxW: number[], available: number): number[] {
  const numCols = maxW.length;
  const total = maxW.reduce((s, w) => s + w, 0);
  if (total <= available) return maxW;
  if (numCols * MIN_COL_W >= available) return maxW.map(() => MIN_COL_W);

  const widths = maxW.map(() => 0);
  let open = maxW.map((_, c) => c);
  let left = available;
  // Settle the columns that fit in an even share, until none does.
  for (;;) {
    const share = Math.floor(left / open.length);
    const fits = open.filter((c) => maxW[c] <= share);
    if (fits.length === 0) break;
    for (const c of fits) {
      widths[c] = Math.max(MIN_COL_W, maxW[c]);
      left -= widths[c];
    }
    open = open.filter((c) => maxW[c] > share);
    if (open.length === 0) return widths;
  }
  const openTotal = open.reduce((s, c) => s + maxW[c], 0);
  for (const c of open) {
    widths[c] = Math.max(MIN_COL_W, Math.floor(left * maxW[c] / openTotal));
  }
  return widths;
}

/**
 * Wrap text into lines of at most `width` columns, breaking at word boundaries.
 */
function wrapText(text: string, width: number): string[] {
  return wrapToWidth(text, width, displayWidth);
}

// =============================================================================
// Heading text styling
// =============================================================================
//
// Headings ride the same conceal + overlay pass as emphasis: the `#` run is
// concealed (so the rendered line is just its text) and the text carries an
// overlay chosen by level. Both are per-line and stateless, so headings need
// none of the block bookkeeping tables need.
//
// This is deliberately separate from the scrollbar heading marks
// (HEADING_MARKER_NS above), which answer a different question — "where are
// the headings in the whole document" rather than "how does this line look".
//
// Theme keys resolve at render time, so heading colors follow theme changes
// the way the emphasis overlays do. Levels descend in visual weight: the top
// three are bold and colour-coded, deeper ones lighten to italic so a heading
// still reads as structure without shouting.
const HEADING_TEXT_STYLES: Array<Record<string, unknown>> = [
  { fg: "syntax.keyword", bold: true },                // #
  { fg: "syntax.function", bold: true },               // ##
  { fg: "syntax.type", bold: true },                   // ###
  { fg: "syntax.type", bold: true, italic: true },     // ####
  { fg: "syntax.constant", bold: true, italic: true }, // #####
  { fg: "syntax.constant", italic: true },             // ######
];

// =============================================================================
// List rendering
// =============================================================================
//
// Three things, each decided from a single source line so the whole pass stays
// per-line and stateless:
//   * the `-`/`*`/`+` bullet becomes a real bullet glyph (1 char for 1 char,
//     so nothing shifts),
//   * a nested item's leading indent is widened, so nesting depth is legible
//     at a glance rather than by counting two-space steps,
//   * each item gets a blank row after it (see LIST_SPACING_NS).
//
// The indent widening is the one piece that has to be known by *both* decoration
// passes: the conceal pass renders it, and the soft-break pass has to charge the
// wider indent against the wrap budget and use it as the hanging indent, or a
// wrapped nested item's continuation rows would not line up under its text and
// could run past the measure. `listItemInfo` is the single source of truth both
// call.
const LIST_BULLET = "•";




/** List-item structure for a source line, or null when it isn't one.
 *
 * Requires whitespace and then non-space content after the marker, so a line
 * that merely starts with `*` (e.g. `*emphasis*`) is not treated as a bullet.
 * Ordered markers follow `markdownParseBlocks`' `\d+.` form. Thematic breaks
 * never reach here — they are handled and returned earlier in the pass. */
function markdownListItem(content: string, measure: number): ListLineInfo | null {
  const m = content.match(/^(\s*)([-*+]|\d+\.)([ \t]+)(?=\S)/);
  if (!m) return null;
  const sourceIndent = m[1].length;
  return {
    sourceIndent,
    renderedIndent: expandListIndent(sourceIndent, measure),
    bullet: /^[-*+]$/.test(m[2]) ? m[2] : null,
    markerLen: m[2].length + m[3].length,
  };
}

// Blank rows between consecutive list items. Emitted per line in their own
// namespace and cleared range-scoped for *every* line in a batch — exactly the
// discipline the table border frame uses, and for the same reason: a line that
// stops being a list item has to lose its spacer, and a spacer that rides a few
// bytes ahead under the async `lines_changed` lag must still be caught by the
// clear.
const LIST_SPACING_NS = "md-ls";
const listSpacingOptions = { bg: "editor.bg", composeOnly: true };
const listBulletStyle = { fg: "syntax.keyword" };

// Block-quote rendering. The bar is a left half-block: it fills the full cell
// height, so consecutive quote lines join into an unbroken vertical rule the
// way a rendered blockquote's border does. Theme keys resolve at render time,
// like the emphasis overlays.
const QUOTE_BAR = "▌";
const quoteBarStyle = { fg: "syntax.type" };
const quoteTextStyle = { fg: "syntax.comment", italic: true };

/** The leading `>` marker run of a block quote line, or null if there is none.
 *
 * `runStart`/`runEnd` are character offsets into `lineContent`; `rendered` is
 * how the run's columns look once compose mode has concealed it — every `>`
 * replaced by the bar glyph, every other character (the leading indent, the
 * spaces between and after markers) left as a space. Width is preserved
 * one-for-one, so the quoted text keeps its source column.
 *
 * Shared by the conceal pass, which draws the run in place on the source row,
 * and the soft-break pass, which repeats it as the continuation rows' indent.
 * Both must agree on where the run ends: that column is where the quoted text
 * starts, and therefore where every wrapped row has to line up.
 */
function markdownQuoteRun(
  lineContent: string,
): QuoteRun | null {
  // Spaces and tabs only, never `\s`: `lineContent` can carry its trailing
  // newline, and `[>\s]*` would swallow it into the run — putting a phantom
  // column into `rendered` and pushing `runEnd` past the end of the row.
  const match = lineContent.match(/^([ \t]*)(>[> \t]*)/);
  if (!match) return null;
  const runStart = match[1].length;
  const runEnd = runStart + match[2].length;
  let rendered = "";
  for (let i = 0; i < runEnd; i++) {
    rendered += lineContent[i] === '>' ? QUOTE_BAR : " ";
  }
  return { runStart, runEnd, rendered };
}

function headingTextStyle(level: number): Record<string, unknown> {
  const idx = Math.min(Math.max(level, 1), HEADING_TEXT_STYLES.length) - 1;
  return HEADING_TEXT_STYLES[idx];
}

/** `[indent, markerLen, level]` for an ATX heading line, else null.
 *
 * `markerLen` covers the `#` run *and* the spaces after it, so concealing
 * `[indent, indent + markerLen)` leaves the heading text starting at the
 * line's left edge. Requires at least one space and some non-space text after
 * the hashes, so a bare `#` or a `#hashtag` is left alone — matching how
 * CommonMark reads them. */
/** Byte offset of the end of a line's *content*, excluding any trailing
 * newline.
 *
 * `lines_changed` line content can carry its terminator, and a conceal whose
 * range covers the newline swallows the line break — the concealed line and
 * the one after it render as a single row. Whole-line conceals must therefore
 * stop here rather than at the reported `byte_end`. Same trailing-CR/LF trim
 * the table wrapping path does for its segment ranges. */
function lineContentEndByte(lineContent: string, byteStart: number): number {
  let len = lineContent.length;
  if (len > 0 && lineContent[len - 1] === '\n') len--;
  if (len > 0 && lineContent[len - 1] === '\r') len--;
  return charToByte(lineContent, len, byteStart);
}

function markdownHeading(content: string): [number, number, number] | null {
  const m = content.match(/^(\s*)(#{1,6})([ \t]+)(?=\S)/);
  if (!m) return null;
  return [m[1].length, m[2].length + m[3].length, m[2].length];
}

/**
 * Process a single line: add overlays (emphasis, link styling) and conceals
 * (hide markdown syntax markers).
 *
 * Cursor-dependent rendering (revealing the markup under the cursor,
 * un-truncating the table row the cursor is on) is expressed as *activation
 * scopes* on the markers themselves — for each cursor-revealable decoration
 * this pass emits the concealed variant tagged `unless-cursor-in` and, where
 * the cursor-row rendering differs, a counterpart tagged `if-cursor-in`.
 * The renderer picks per frame from the live cursor positions, so this pass
 * runs only when *content* changes — never on cursor movement. That is what
 * keeps arrow-key navigation free of marker churn (and of the whole-buffer
 * cache invalidation it used to cause).
 */
// =============================================================================
// Title block: the front matter, as the export's title block shows it
// =============================================================================
//
// A document's front matter (`---` … `---` at its top) gives the title,
// subtitle, author and date an export sets above the text (`frontMatter`).
// Composed, it reads the same way: those values in the heading's colours,
// their keys, quotes and the fences hidden, and any other field (`lang:`,
// `dir:`) dimmed. While the cursor is anywhere in it, it is shown as
// written, to edit.

/** How each value of the title block reads. */
const TITLE_BLOCK_STYLES: Record<string, Record<string, unknown>> = {
  title: HEADING_TEXT_STYLES[0],
  subtitle: { fg: "syntax.keyword", italic: true },
  author: { bold: true },
  authors: { bold: true },
  date: { fg: "syntax.comment" },
};

/** The front matter in a batch, by each line's start, and the bytes it
 * spans; null when the batch doesn't start the buffer with one. A batch
 * that has any of its lines has its first (it runs from the buffer's first
 * line, see `markdownVerbatimStates`). */
function titleBlockLines(
  lines: LineInfoLike[],
): { lines: Map<number, FrontMatterLine>; start: number; end: number } | null {
  if (lines.length === 0 || lines[0].line_number !== 0) return null;
  const read = frontMatterLines(lines.map((l) => lineText(l).replace(/\r$/, "")));
  if (!read) return null;
  const out = new Map<number, FrontMatterLine>();
  read.forEach((fm, k) => out.set(lines[k].byte_start, fm));
  const last = lines[read.length - 1];
  return { lines: out, start: lines[0].byte_start, end: lineScopeEnd(last.content, last.byte_end) };
}

/** Decorate one line of the title block: shown as the export shows it,
 * unless the cursor is in the block (`start`…`end`). */
function processTitleBlockLine(
  bufferId: number, line: LineInfoLike, fm: FrontMatterLine, start: number, end: number,
): void {
  editor.clearConcealsInRange(bufferId, line.byte_start, line.byte_end);
  editor.clearOverlaysInRangeForNamespace(bufferId, "md-emphasis", line.byte_start, line.byte_end);
  const text = lineText(line).replace(/\r$/, "");
  const lineEnd = lineContentEndByte(line.content, line.byte_start);
  const hide = (from: number, to: number) => {
    if (to > from) addComposeConceal(bufferId, "md-syntax", from, to, "", "unless-cursor-in", start, end);
  };
  const style = fm.key !== undefined ? TITLE_BLOCK_STYLES[fm.key] : undefined;
  if (fm.kind === "fence" || ((fm.kind === "field" || fm.kind === "item") && style && !fm.shown)) {
    // A fence, or a field whose values are on the lines under it.
    hide(line.byte_start, lineEnd);
    return;
  }
  if (style && fm.shown) {
    const [from, to] = fm.shown.map((c) => charToByte(text, c, line.byte_start));
    hide(line.byte_start, from);
    hide(to, lineEnd);
    addComposeOverlay(bufferId, "md-emphasis", from, to, style);
    return;
  }
  // Another field, a comment: as written, dimmed.
  if (lineEnd > line.byte_start) addComposeOverlay(bufferId, "md-emphasis", line.byte_start, lineEnd, { fg: "syntax.comment" });
}

function processLineConceals(
  bufferId: number,
  lineContent: string,
  byteStart: number,
  byteEnd: number,
  measure: number,
  region: RegionLine | undefined,
  lineNumber?: number,
  /** This line is a flow continuation: its leading indent and `>` run are
   * already inside the join conceal that merges it into the block above (see
   * `processFlowBlock`), so the decorations that would render them in place
   * stand down. Overlapping conceals over the same bytes would otherwise both
   * fire and the run would render twice. */
  joined = false,
  specialBlockLineStarts?: Set<number>,
  /** The dialect shows this line as written (`Dialect.asWritten`). */
  asWritten = false,
): void {
  // Clear existing conceals and overlays for this line first.
  // This ensures clear+add commands are sent together from the plugin thread
  // and processed atomically in the same process_commands() batch, avoiding
  // the one-frame glitch where conceals are cleared but not yet rebuilt.
  editor.clearConcealsInRange(bufferId, byteStart, byteEnd);
  // Only clear our own emphasis overlays — clearing ALL overlays in the range
  // would also wipe editor-owned overlays like LSP diagnostics (issue #2146).
  editor.clearOverlaysInRangeForNamespace(bufferId, "md-emphasis", byteStart, byteEnd);

  // If this line is part of a special block (Mermaid, Math fence, or multiline $$),
  // return early so the dedicated block pass can apply unified block-scoped conceals.
  if (specialBlockLineStarts && specialBlockLineStarts.has(byteStart)) {
    return;
  }
  if (asWritten) return;

  // Activation scope of "the cursor on this line": from its start to its
  // end, the cursor at the end of its text included, and the start of the
  // next line not (a cursor there is on that line).
  const lineScope = lineScopeEnd(lineContent, byteEnd);

  const trimmed = lineContent.trim();

  // --- Fenced code blocks ---
  // The delimiters become the block's frame; the body is left entirely alone,
  // so the embedded-language highlighting shows through untouched and none of
  // the inline markdown rules below fire inside code (a `*` in a glob, a `-`
  // starting a shell line, a `#` comment are not emphasis, a bullet, or a
  // heading). See the RegionLine notes above for why this is the editor's
  // answer and not a local guess.
  if (region === "body") return;
  if (region === "open" || region === "close") {
    const frameEnd = lineContentEndByte(lineContent, byteStart);
    const blockIndent = leadingIndent(lineContent);
    const frameStart = charToByte(lineContent, blockIndent, byteStart);
    const blockMeasure = Math.max(4, measure - blockIndent);
    let frame: string;
    if (region === "open") {
      frame = buildCodeFrameLine(blockMeasure, "┌", "┐");
    } else {
      frame = buildCodeFrameLine(blockMeasure, "└", "┘");
    }
    addComposeConceal(
      bufferId, "md-syntax", frameStart, frameEnd, frame,
      "unless-cursor-in", byteStart, lineScope,
    );
    addComposeOverlay(bufferId, "md-emphasis", frameStart, frameEnd, codeFrameStyle);
    return;
  }
  // A fence-looking line the editor could not classify: leave it literal
  // rather than guess a corner. Same conservative choice the table frame
  // makes for a row whose neighbour is off-screen.
  if (looksLikeFence(lineContent)) return;

  // --- Display math on a single line: `$$formula$$` or `\[formula\]` ---
  const oneLineMath = oneLineMathDrawing(lineContent, region, measure, bufferId);
  if (oneLineMath !== undefined) {
    // Not drawn (yet): shown as written.
    if (oneLineMath === null) return;
    // A tool's drawing can take several rows: the first replaces the line,
    // the rest are virtual lines under it, above the frame's bottom.
    const { blockIndent, blockMeasure, rows, tool } = oneLineMath;
    const mathLabel = tool ? `math · ${tool}` : "math";
    const frameStart = byteStart;
    const frameEnd = lineContentEndByte(lineContent, byteStart);
    const rowReplacement = buildDiagramRow(rows[0], blockMeasure, blockIndent);

    const cursorPos = composeCursor(bufferId);
    // Half-open, like the conceal's scope below.
    const cursorOnLine = cursorPos !== null && cursorPos >= byteStart && cursorPos < lineScope;

    if (!cursorOnLine) {
      editor.addVirtualLine(
        bufferId, byteStart,
        " ".repeat(blockIndent) + buildCodeFrameLineWithLabel(blockMeasure, "┌", "┐", mathLabel),
        codeFrameStyle, true, MATH_VIRTUAL_LINE_NS, 0,
      );
    }
    const mathStyle = { fg: "syntax.constant", italic: true, composeOnly: true };
    addComposeConceal(
      bufferId, "md-syntax", frameStart, frameEnd, rowReplacement.text,
      "unless-cursor-in", byteStart, lineScope, rowReplacement.overlays,
    );
    addComposeOverlay(bufferId, "md-emphasis", frameStart, frameEnd, mathStyle);
    if (!cursorOnLine) {
      for (let i = 1; i < rows.length; i++) {
        const row = buildDiagramRow(rows[i], blockMeasure, blockIndent);
        editor.addVirtualLine(
          bufferId, byteStart, row.text, { ...mathStyle, textOverlays: row.overlays },
          false, MATH_VIRTUAL_LINE_NS, i - 1,
        );
      }
      editor.addVirtualLine(
        bufferId, byteStart,
        " ".repeat(blockIndent) + buildCodeFrameLine(blockMeasure, "└", "┘"),
        codeFrameStyle, false, MATH_VIRTUAL_LINE_NS, rows.length,
      );
    }
    return;
  }

  // --- Thematic breaks: `---` / `***` / `___` → one full-measure rule ---
  // Rendered as a single conceal replacement rather than per-character
  // substitution so the rule spans the page measure regardless of how many
  // dashes the source used. Two columns short of the measure for the same
  // reason the wrap budget is (see `wrapBudget`): the renderer reserves an
  // end-of-line column, and a rule that reaches it would wrap onto a second
  // visual row. Matches the `hr` pattern in `markdownParseBlocks`.
  if (syntax.isThematicBreak(trimmed)) {
    const hrWidth = Math.max(1, measure - 2);
    const hrEnd = lineContentEndByte(lineContent, byteStart);
    addComposeConceal(
      bufferId, "md-syntax", byteStart, hrEnd, "─".repeat(hrWidth),
      "unless-cursor-in", byteStart, lineScope,
    );
    addComposeOverlay(
      bufferId, "md-emphasis", byteStart, hrEnd, { fg: "ui.split_separator_fg" },
    );
    return;
  }

  // --- Table row handling ---
  // Table conceals apply even when the cursor is on the line (pipes stay
  // box-drawing). Tables are structural: pipes → box-drawing, cells padded
  // for alignment. Only *cell padding* and *truncation/wrapping* differ on
  // the cursor row, and those are emitted as unless/if-cursor-in pairs.
  const truncatedByteRanges: Array<{start: number; end: number}> = [];
  let isTableRow = false;
  if (isTableRowContent(trimmed)) {
    isTableRow = true;
    const isSeparator = /^\|[-:\s|]+\|$/.test(trimmed);

    // Column widths come from this render's per-row width map (computed from the
    // batch's table groups at the top of the lines_changed pass).
    const colWidths = widthsForRow(byteStart);

    // Split the line into cells to compute per-cell padding
    let inner = trimmed;
    if (inner.startsWith('|')) inner = inner.slice(1);
    if (inner.endsWith('|')) inner = inner.slice(0, -1);
    const cells = inner.split('|');

    // Pipe char positions, shared by truncation and both padding variants.
    const pipePositions: number[] = [];
    for (let i = 0; i < lineContent.length; i++) {
      if (lineContent[i] === '|') pipePositions.push(i);
    }

    // Check if any data cell needs multi-line wrapping (concealed widths —
    // the wrapped rendering is the cursor-OFF variant).
    let handledByWrapping = false;
    if (colWidths && !isSeparator) {
      const layout = tableRowLayout(lineContent, colWidths, byteStart);
      if (layout) {
        const { visualLines, breakChars } = layout;

        // Divide source bytes into segments, one per visual line.
        // Soft breaks at segment boundaries (added by processFlowBlock, from
        // the same `tableRowLayout`) create the visual line breaks; conceals
        // replace each segment.
        //
        // The consumed space (replaced by Newline) must NOT be covered by
        // any segment's conceal range, so segment N+1 starts at spacePos+1.
        // Exclude trailing newline from segment range so the Newline token
        // at the end of the source line is NOT concealed (preserves the
        // line break between adjacent source rows).
        let lineCharLen = lineContent.length;
        if (lineCharLen > 0 && lineContent[lineCharLen - 1] === '\n') lineCharLen--;
        if (lineCharLen > 0 && lineContent[lineCharLen - 1] === '\r') lineCharLen--;
        // Segments: first starts at 0, subsequent start AFTER the consumed space
        const segStarts = [0, ...breakChars.map(c => c + 1)];
        const segEnds = [...breakChars, lineCharLen];
        for (let vl = 0; vl < visualLines.length; vl++) {
          const sByteS = charToByte(lineContent, segStarts[vl], byteStart);
          const sByteE = charToByte(lineContent, segEnds[vl], byteStart);
          addComposeConceal(
            bufferId, "md-syntax", sByteS, sByteE,
            rowDirMark(byteStart) + (visualLines[vl] || '').replace(/│/g, rowGlyph(byteStart, "│")),
            "unless-cursor-in", byteStart, lineScope,
          );
        }
        handledByWrapping = true;

        // Cursor-ON variant: the row the cursor is on renders as a plain
        // single-line row — raw text, raw-width padding, no wrapping — so
        // its full content stays editable.
        let pipeIdx = 0;
        for (let i = 0; i < lineContent.length; i++) {
          if (lineContent[i] !== '|') continue;
          const pipeByte = charToByte(lineContent, i, byteStart);
          const pipeByteEnd = charToByte(lineContent, i + 1, byteStart);
          let padOn = "";
          const cellIdx = pipeIdx - 1;
          if (pipeIdx > 0 && cellIdx < cells.length && cellIdx < colWidths.length) {
            const rawW = displayWidth(cells[cellIdx]);
            if (rawW <= colWidths[cellIdx]) {
              padOn = " ".repeat(colWidths[cellIdx] - rawW);
            }
          }
          addComposeConceal(
            bufferId, "md-syntax", pipeByte, pipeByteEnd,
            padOn + rowGlyph(byteStart, "│"),
            "if-cursor-in", byteStart, lineScope,
          );
          pipeIdx++;
        }
      }
    }

    if (!handledByWrapping) {
      // Precompute which cells the cursor-off state truncates (concealed
      // width exceeds the allocation), so the '-' substitution pass —
      // which visits a cell's chars BEFORE its closing pipe — can tell.
      const truncatedCellCharRanges: Array<{start: number; end: number}> = [];
      if (colWidths) {
        for (let ci = 0; ci < Math.min(cells.length, colWidths.length); ci++) {
          if (displayWidth(concealedText(cells[ci])) > colWidths[ci]) {
            const prevPipe = pipePositions[ci];
            const nextPipe = pipePositions[ci + 1];
            if (prevPipe !== undefined && nextPipe !== undefined) {
              truncatedCellCharRanges.push({ start: prevPipe + 1, end: nextPipe });
            }
          }
        }
      }

      // A data cell's surrounding spaces are alignment, not content.
      //
      // The wrapping path above already reads a cell as `concealedText(...)
      // .trim()` and re-lays it out as `␣content␣pad`. This path used to
      // measure the cell verbatim, so a hand-aligned source — `|What
      // ..........|`, which is how most people write a markdown table — read
      // as a cell 14 columns wide, overflowed a 10-column allocation, and came
      // out truncated to `What     -`: the header row of an otherwise fine
      // table, mangled and a column out of step with the rows under it.
      //
      // So normalise here too. Concealing the cell's two whitespace RUNS
      // rather than the whole cell is what keeps the content's own conceals
      // and emphasis overlays alive inside it — the whole-cell replacement
      // below is still the fallback for content that genuinely doesn't fit.
      // `lead === 0` has no run to conceal, so its single space is appended to
      // the *opening* pipe's replacement instead.
      interface CellNorm {
        charStart: number; charEnd: number;
        lead: number; trail: number;
        width: number;      // display width of the trimmed, concealed content
        truncate: boolean;
      }
      //
      // Only for a row that opens with a pipe, which is what makes `cells[ci]`
      // the text between `pipePositions[ci]` and `[ci + 1]`. A row written
      // without its leading `|` shifts that correspondence by one, and this
      // pass conceals source rather than merely padding it — so it stands down
      // there and the old width-only path below handles the row.
      const cellNorms = new Map<number, CellNorm>();
      if (colWidths && !isSeparator && trimmed.startsWith('|')) {
        for (let ci = 0; ci < Math.min(cells.length, colWidths.length); ci++) {
          const prevPipe = pipePositions[ci];
          const nextPipe = pipePositions[ci + 1];
          if (prevPipe === undefined || nextPipe === undefined) continue;
          const charStart = prevPipe + 1;
          const raw = lineContent.slice(charStart, nextPipe);
          const trimmedStart = raw.trimStart();
          // An all-whitespace cell is one run, not two: counting it twice
          // would emit two overlapping conceals over the same bytes.
          const lead = raw.length - trimmedStart.length;
          const trail = trimmedStart.length === 0
            ? 0
            : raw.length - raw.trimEnd().length;
          const width = displayWidth(concealedText(raw).trim());
          cellNorms.set(ci, {
            charStart, charEnd: nextPipe, lead, trail, width,
            // One column goes to the leading space, so the content has
            // `allocated - 1` to live in.
            truncate: width > colWidths[ci] - 1,
          });
        }
      }

      // Track which pipe index we're on (0 = leading pipe)
      let pipeIdx = 0;
      for (let i = 0; i < lineContent.length; i++) {
        if (lineContent[i] === '|') {
          const pipeByte = charToByte(lineContent, i, byteStart);
          const pipeByteEnd = charToByte(lineContent, i + 1, byteStart);

          // Compute padding for the cell that just ended, in both cursor
          // states.
          //
          // Columns are sized to the widest *raw* cell, so a row only aligns
          // when its rendered cell is padded out to that width. The row the
          // cursor is on renders raw (emphasis markers revealed), so it must be
          // padded too — otherwise that row's cell collapses to its natural
          // width and its borders fall out of the frame as the cursor passes
          // through it (a very visible "the table breaks under the cursor"
          // glitch). Trailing padding never hides content, so it is safe on the
          // cursor row; we still skip *truncation* there so a too-wide cell
          // stays fully visible for editing.
          let padOff = ""; // cursor elsewhere: concealed text width
          let padOn = ""; // cursor on this row: raw text width
          // The single leading space of the cell this pipe OPENS, when that
          // cell has no whitespace run of its own to normalise into one.
          let leadOff = "";
          const cellIdx = pipeIdx - 1;
          if (colWidths && pipeIdx > 0 && cellIdx < cells.length && cellIdx < colWidths.length) {
            const rawWidth = displayWidth(cells[cellIdx]);
            const allocatedWidth = colWidths[cellIdx];
            const norm = cellNorms.get(cellIdx);

            if (norm && !norm.truncate) {
              // Normalised: `␣` + content + pad, the two whitespace runs
              // concealed away so the content keeps its own decorations.
              // The pad goes where the column's alignment puts it: after
              // the content, before it (`--:`), or either side (`:-:`).
              const { before, after } = cellPadSplit(
                byteStart, cellIdx, Math.max(0, allocatedWidth - 1 - norm.width),
              );
              if (norm.lead > 0) {
                addComposeConceal(
                  bufferId, "md-syntax",
                  charToByte(lineContent, norm.charStart, byteStart),
                  charToByte(lineContent, norm.charStart + norm.lead, byteStart),
                  " " + " ".repeat(before), "unless-cursor-in", byteStart, lineScope,
                );
              }
              if (norm.trail > 0) {
                addComposeConceal(
                  bufferId, "md-syntax",
                  charToByte(lineContent, norm.charEnd - norm.trail, byteStart),
                  pipeByte, "", "unless-cursor-in", byteStart, lineScope,
                );
              }
              if (after > 0) padOff = " ".repeat(after);
            } else if (norm) {
              // Content too wide even trimmed: replace the whole cell, leading
              // space included, and mark the range so the inline passes below
              // don't decorate bytes that are no longer drawn.
              const cellByteStart = charToByte(lineContent, norm.charStart, byteStart);
              const content = concealedText(
                lineContent.slice(norm.charStart, norm.charEnd),
              ).trim();
              addComposeConceal(
                bufferId, "md-syntax", cellByteStart, pipeByte,
                " " + content.slice(0, Math.max(0, allocatedWidth - 2)) + "-",
                "unless-cursor-in", byteStart, lineScope,
              );
              truncatedByteRanges.push({start: cellByteStart, end: pipeByte});
              // padOff stays "" — the replacement fills the cell.
            } else {
              // A separator row — whose `─` fill is the whole point, so it is
              // never normalised — or a row whose pipes and cells don't line
              // up, which leaves the cell without a normalisation to apply.
              // Both pad from the concealed width, as this path always did.
              const offText = concealedText(cells[cellIdx]);
              const offWidth = displayWidth(offText);
              if (offWidth > allocatedWidth) {
                const prevPipeCharPos = pipePositions[pipeIdx - 1];
                const cellByteStart = charToByte(lineContent, prevPipeCharPos + 1, byteStart);
                addComposeConceal(
                  bufferId, "md-syntax", cellByteStart, pipeByte,
                  isSeparator
                    ? '─'.repeat(allocatedWidth)
                    : offText.slice(0, allocatedWidth - 1) + '-',
                  "unless-cursor-in", byteStart, lineScope,
                );
                truncatedByteRanges.push({start: cellByteStart, end: pipeByte});
              } else if (allocatedWidth > offWidth) {
                const padCount = allocatedWidth - offWidth;
                padOff = isSeparator ? "─".repeat(padCount) : " ".repeat(padCount);
              }
            }
            if (rawWidth <= allocatedWidth) {
              const padCount = allocatedWidth - rawWidth;
              if (padCount > 0) {
                padOn = isSeparator ? "─".repeat(padCount) : " ".repeat(padCount);
              }
            }
            // rawWidth > allocatedWidth: the cursor row keeps the too-wide
            // cell raw (no padding, no truncation) so it stays editable.
          }
          const opening = cellNorms.get(pipeIdx);
          if (opening && opening.lead === 0 && !opening.truncate && colWidths) {
            const { before } = cellPadSplit(
              byteStart, pipeIdx, Math.max(0, colWidths[pipeIdx] - 1 - opening.width),
            );
            leadOff = " " + " ".repeat(before);
          }

          let glyph = "│";
          if (isSeparator) {
            const pipeIndex = lineContent.substring(0, i + 1).split('|').length - 1;
            const totalPipes = lineContent.split('|').length - 1;
            glyph = '┼';
            if (pipeIndex === 1) glyph = '├';
            else if (pipeIndex === totalPipes) glyph = '┤';
          }
          // An RTL table's rows open with a direction mark (see
          // `currentRowRtl`), carried by the row's first pipe.
          glyph = rowGlyph(byteStart, glyph);
          if (padOff === padOn && leadOff === "") {
            // Same rendering in both cursor states — one always-active conceal.
            addComposeConceal(bufferId, "md-syntax", pipeByte, pipeByteEnd, padOff + glyph);
          } else {
            addComposeConceal(
              bufferId, "md-syntax", pipeByte, pipeByteEnd, padOff + glyph + leadOff,
              "unless-cursor-in", byteStart, lineScope,
            );
            addComposeConceal(
              bufferId, "md-syntax", pipeByte, pipeByteEnd, padOn + glyph,
              "if-cursor-in", byteStart, lineScope,
            );
          }
          pipeIdx++;
        } else if (isSeparator && (lineContent[i] === '-' || lineContent[i] === ':')) {
          // A delimiter row is the rule under the header: its alignment
          // colons are drawn as rule too (the columns show the alignment).
          // Per-character conceals inside a truncated cell are suppressed in
          // the cursor-off state — the cell-wide truncate conceal already
          // renders the replacement; if both fired, the cell would come out
          // one character wider than allocated. On the cursor row the cell is
          // raw (no truncate conceal), so the ─ substitution applies there.
          const inTruncated = truncatedCellCharRanges.some(r => i >= r.start && i < r.end);
          const db = charToByte(lineContent, i, byteStart);
          const de = charToByte(lineContent, i + 1, byteStart);
          if (inTruncated) {
            addComposeConceal(
              bufferId, "md-syntax", db, de, "─",
              "if-cursor-in", byteStart, lineScope,
            );
          } else {
            addComposeConceal(bufferId, "md-syntax", db, de, "─");
          }
        }
      }
    }
    // For wrapped rows, entire line is concealed — skip emphasis processing.
    // For non-wrapped rows, fall through to emphasis / link / entity processing.
    if (handledByWrapping) return;
  }

  // --- Image links: ![alt](url) → "Image: alt — url" ---
  // The concealed banner deactivates while the cursor is on the line, which
  // leaves the raw `![alt](url)` markup visible for editing.
  const imageMatch = syntax.imageLine(trimmed);
  if (imageMatch) {
    const [alt, url] = imageMatch;
    const path = picturesIn(bufferId) ? localImagePath(bufferId, url) : null;
    const drawn = path === null ? null : picture(bufferId, path, Math.max(4, measure - leadingIndent(lineContent)));
    // Its line ending stays: the row below is the next line's, not its own.
    const end = lineContentEndByte(lineContent, byteStart);
    drawImageLine(bufferId, byteStart, end, drawn, `Image: ${alt} — ${url}`, byteStart, lineScope);
    return;
  }

  // --- Block quotes: `>` markers become a left bar ---
  // Each `>` is concealed into a bar glyph in place, one character for one
  // character, so the quote's text keeps its source column and the bars of
  // consecutive quote lines stack into a continuous rule down the block. A
  // nested quote (`> >`) therefore renders as two bars, which is the nesting
  // depth made visible for free.
  //
  // Per-character rather than one conceal over the whole marker run because
  // width must be preserved exactly: the run can contain spaces between the
  // markers, and collapsing them would shift the quoted text left of where the
  // soft-break hanging indent (leadingIndent + 2) puts its continuation rows.
  //
  // Falls through to inline-span processing, so emphasis and links inside a
  // quote still render.
  const quoteRun = quoteMarkerRun(lineContent);
  if (quoteRun) {
    const { runStart, runEnd } = quoteRun;
    // A joined continuation's own markers are concealed by the join; only the
    // quoted-text overlay below still applies to it. The bar it would have
    // drawn is supplied for the whole block by the head row and by the
    // continuation rows' soft-break prefix.
    for (let i = joined ? runEnd : runStart; i < runEnd; i++) {
      if (lineContent[i] !== '>') continue;
      const markerByte = charToByte(lineContent, i, byteStart);
      const markerByteEnd = charToByte(lineContent, i + 1, byteStart);
      addComposeConceal(
        bufferId, "md-syntax", markerByte, markerByteEnd, QUOTE_BAR,
        "unless-cursor-in", byteStart, lineScope,
      );
      addComposeOverlay(
        bufferId, "md-emphasis", markerByte, markerByteEnd, quoteBarStyle,
      );
    }
    // Quoted text reads as an aside, not as body copy.
    const quotedStart = charToByte(lineContent, runEnd, byteStart);
    const quotedEnd = lineContentEndByte(lineContent, byteStart);
    if (quotedEnd > quotedStart) {
      addComposeOverlay(
        bufferId, "md-emphasis", quotedStart, quotedEnd, quoteTextStyle,
      );
    }
  }

  // --- ATX headings: conceal the `#` run, style the text by level ---
  // Falls through to inline-span processing below, so emphasis and links
  // inside a heading still render. The conceal is cursor-revealable (the `#`
  // markers come back while editing the line); the overlay is not, so the
  // heading keeps its colour in both states and doesn't flicker weight as the
  // cursor passes through it.
  const heading = atxHeading(lineContent);
  if (heading) {
    const [indent, markerLen, level] = heading;
    const markerByteStart = charToByte(lineContent, indent, byteStart);
    const markerByteEnd = charToByte(lineContent, indent + markerLen, byteStart);
    addComposeConceal(
      bufferId, "md-syntax", markerByteStart, markerByteEnd, null,
      "unless-cursor-in", byteStart, lineScope,
    );
    addComposeOverlay(
      bufferId, "md-emphasis", markerByteEnd, byteEnd, headingTextStyle(level),
    );
  }

  // --- List items: bullet glyph + widened nesting indent ---
  // Falls through to inline-span processing so emphasis inside an item works.
  const listInfo = listItemInfo(lineContent, measure);
  if (listInfo) {
    if (listInfo.renderedIndent > listInfo.sourceIndent) {
      // Widen the indent by concealing the source whitespace and replacing it
      // with a longer run. processLineSoftBreaks charges the same widened
      // indent against the wrap budget, so the two passes agree.
      const indentEndByte = charToByte(lineContent, listInfo.sourceIndent, byteStart);
      addComposeConceal(
        bufferId, "md-syntax", byteStart, indentEndByte,
        " ".repeat(listInfo.renderedIndent),
        "unless-cursor-in", byteStart, lineScope,
      );
    }
    if (listInfo.bullet !== null) {
      const bulletByte = charToByte(lineContent, listInfo.sourceIndent, byteStart);
      const bulletByteEnd = charToByte(lineContent, listInfo.sourceIndent + 1, byteStart);
      addComposeConceal(
        bufferId, "md-syntax", bulletByte, bulletByteEnd, LIST_BULLET,
        "unless-cursor-in", byteStart, lineScope,
      );
      addComposeOverlay(
        bufferId, "md-emphasis", bulletByte, bulletByteEnd, listBulletStyle,
      );
    }
  }

  // --- Inline spans: code, emphasis, links, entities ---
  const spans = findInlineSpans(lineContent, bufferId);
  for (const span of spans) {
    const byteCS = charToByte(lineContent, span.contentStart, byteStart);
    const byteCE = charToByte(lineContent, span.contentEnd, byteStart);
    const byteMS = charToByte(lineContent, span.matchStart, byteStart);
    const byteME = charToByte(lineContent, span.matchEnd, byteStart);

    // Skip overlays and conceals for spans inside truncated table cells —
    // the cell content has already been fully replaced by truncated text.
    const inTruncated = truncatedByteRanges.some(r => byteMS >= r.start && byteME <= r.end);
    if (inTruncated) continue;

    // Overlays (styling)
    switch (span.type) {
      case 'code':
        addComposeOverlay(bufferId, "md-emphasis", byteCS, byteCE, { fg: "syntax.constant" });
        break;
      case 'math':
        addComposeOverlay(bufferId, "md-emphasis", byteMS, byteME, { fg: "syntax.constant", italic: true });
        break;
      case 'bold':
        addComposeOverlay(bufferId, "md-emphasis", byteCS, byteCE, { bold: true });
        break;
      case 'italic':
        addComposeOverlay(bufferId, "md-emphasis", byteCS, byteCE, { italic: true });
        break;
      case 'bold-italic':
        addComposeOverlay(bufferId, "md-emphasis", byteCS, byteCE, { bold: true, italic: true });
        break;
      case 'strikethrough':
        addComposeOverlay(bufferId, "md-emphasis", byteCS, byteCE, { strikethrough: true });
        break;
      case 'link':
        addComposeOverlay(bufferId, "md-emphasis", byteCS, byteCE, {
          fg: "syntax.link",
          underline: true,
          url: span.linkUrl,
        });
        break;
      // entities: no overlay
    }

    // Conceals deactivate while a cursor is inside their reveal scope.
    // For table rows the scope is the whole line ("auto-expose entire row"):
    // this keeps the row layout consistent with the raw-text-based column
    // widths, preventing overflow/wrapping. For other lines the scope is the
    // span itself, so only the markup under the cursor is revealed.
    const scopeStart = isTableRow ? byteStart : byteMS;
    const scopeEnd = isTableRow ? lineScope : byteME + 1;
    for (const range of span.concealRanges) {
      const rStart = charToByte(lineContent, range.start, byteStart);
      const rEnd = charToByte(lineContent, range.end, byteStart);
      addComposeConceal(
        bufferId, "md-syntax", rStart, rEnd, range.replacement,
        "unless-cursor-in", scopeStart, scopeEnd,
      );
    }
  }
}


// Track viewport width per buffer for resize detection
let lastViewportWidth = 0;

// =============================================================================
// Reflow: a run of source lines renders as one flowed block
// =============================================================================
//
// Markdown reads consecutive non-blank lines as ONE paragraph (or one list
// item, or one quote): the newlines between them are word separators, not line
// breaks. Compose mode has to render that reading, or a hard-wrapped source
// file — the ordinary way markdown is written — shows every source break as a
// rendered break, leaving the page ragged and the continuation rows hanging
// under nothing.
//
// Reflow is expressed with the two decorations already in play, so it needs no
// machinery of its own:
//
//   * a JOIN conceal over `[end of the previous line's text, start of this
//     line's text)` — the newline, this line's leading indent, and its `>` run
//     when it is a quote — replaced by a single space. A conceal whose range
//     covers a newline swallows the line break (see `lineContentEndByte`), so
//     the two source rows render as one;
//   * soft breaks computed over the WHOLE block instead of per line, so rows
//     break at the measure and hang under the item's text rather than
//     restarting at each source line's own column.
//
// Both are decided from a `lines_changed` batch alone. That is sound because
// the editor makes such a batch *run-closed* for a composing buffer: a line is
// never offered without the rest of its blank-line-delimited run (see
// `flow_run_start` in `app/render.rs`). A line whose predecessor is absent
// from the batch is therefore either its run's first line or part of a run too
// long to close, and both are treated as block heads — the conservative
// answer, the same one the table frame gives a row whose neighbour it cannot
// see.

/** The kind of block a flow head opens. A continuation has to match it: a
 * quote continues only with more quote lines, and prose only with prose. */
type FlowKind = "paragraph" | "list" | "quote";


/** A line that is only `=`s or `-`s: a setext heading's underline, or a
 * thematic break. Never joins to the line above (it *decorates* it) and never
 * opens a flow block of its own. */
function markdownIsRuleLine(text: string): boolean {
  return /^\s*(?:=+|-+)\s*$/.test(text);
}

/** An image on a line of its own, which compose mode renders as a banner. */
function isImageLine(text: string): boolean {
  return syntax.imageLine(text.trim()) !== null;
}

/** The picture `drawn` in the place of the line [start, end), or without one
 * `name` naming it; its markup while a cursor is in [scopeStart, scopeEnd). */
function drawImageLine(
  bufferId: number, start: number, end: number, drawn: Picture | null, name: string,
  scopeStart: number, scopeEnd: number,
): void {
  // With a picture a space, not nothing: a line hidden whole takes no row,
  // and the picture's top row is the line's.
  addComposeConceal(
    bufferId, "md-syntax", start, end, drawn === null ? name : " ", "unless-cursor-in", scopeStart, scopeEnd,
  );
  if (drawn !== null) editor.placeProgramImage(bufferId, start, drawn.handle, IMAGE_NS, true, true);
}

/** CSS pixels a cell is taken to be, for an image's `width` and `height`. */
const CELL_CSS_PX = { width: 10, height: 20 };

/** The picture of an HTML image, no larger than its `width` and `height`
 * ask or `room` columns; null as for `picture`. */
function htmlImagePicture(bufferId: number, image: HtmlImage, room: number): Picture | null {
  const path = picturesIn(bufferId) && filesAreLocal() ? htmlImageFilePath(bufferId, image.src) : null;
  if (path === null) return null;
  const { width: w, height: h } = image;
  const cells = (n: number, px: number) => Math.max(1, Math.round(n / px));
  const cols = !w ? room : w.unit === "%" ? cells(room * w.n, 100) : cells(w.n, CELL_CSS_PX.width);
  const rows = h?.unit === "px" ? cells(h.n, CELL_CSS_PX.height) : IMAGE_MAX_ROWS;
  return picture(bufferId, path, Math.min(cols, room), Math.min(rows, IMAGE_MAX_ROWS));
}

/** Draw raw HTML that is one image: on one line as an image line is drawn, on
 * several as a drawn block, the picture under them while a cursor is in it. */
function drawHtmlImage(bufferId: number, lines: LineInfoLike[], block: HtmlImageBlock, measure: number): void {
  const { image } = block;
  const own = lines.slice(block.open, block.close + 1);
  const last = own[own.length - 1];
  const scopeStart = own[0].byte_start;
  const scopeEnd = blockScopeEnd(last);
  const line = lines[block.line];
  const drawn = htmlImagePicture(bufferId, image, Math.max(4, measure - leadingIndent(line.content)));
  const name = `Image: ${image.alt} — ${image.src}`;
  for (const l of own) {
    const end = lineContentEndByte(l.content, l.byte_start);
    editor.clearDocumentLinesInRange(bufferId, DOC_NS, l.byte_start, Math.max(l.byte_end, l.byte_start + 1));
    // For a client drawing the document: a block whose place the picture
    // takes, or with none, its name.
    const markup: DocumentMarkup[] = drawn !== null || end <= l.byte_start ? [] : [
      { start: l.byte_start, end, ...(l === line ? { text: name } : {}) },
    ];
    editor.addDocumentLine(bufferId, DOC_NS, l.byte_start, { kind: "code", ...(l === own[0] ? {} : { continues: true }), markup });
    if (own.length === 1 || (l === line && drawn === null)) {
      drawImageLine(bufferId, l.byte_start, end, drawn, name, scopeStart, scopeEnd);
    } else {
      addComposeConceal(
        bufferId, "md-syntax", l.byte_start, Math.max(end, l.byte_end), null, "unless-cursor-in", scopeStart, scopeEnd,
      );
    }
  }
  if (own.length > 1 && drawn !== null) editor.placeProgramImage(bufferId, last.byte_start, drawn.handle, IMAGE_NS, true);
  const path = filesAreLocal() ? htmlImageFilePath(bufferId, image.src) : null;
  if (path !== null) followImage(bufferId, path);
}

/** A line that is raw HTML rather than prose: an open or close tag, or a
 * comment, that makes up the whole line.
 *
 * Requiring the line to END in `>` is what keeps a paragraph that merely
 * *starts* with an inline tag — `<em>like this</em> and then prose` — reading
 * as the prose it is. An unterminated `<!--` still opens: a comment spanning
 * several lines is the common case that would otherwise flow. */
function isHtmlBlockLine(text: string): boolean {
  const t = text.trim();
  if (t.startsWith("<!--")) return true;
  if (!/^<(?:\/?[A-Za-z][A-Za-z0-9-]*(?:[\s/>]|$)|[!?])/.test(t)) return false;
  return t.endsWith(">");
}

/** A line that opens an indented code block: four columns of indent or a tab,
 * and not a list marker.
 *
 * Only asked of a run's FIRST line, because an indented code block cannot
 * interrupt a paragraph — it can only begin where a block can. That is exactly
 * what keeps a list item's continuation lines out of it: they are indented too,
 * often past four columns for a wide marker like `12. `, but they are never a
 * run's first line. */
function opensIndentedCode(text: string): boolean {
  if (!/^(?: {4}|\t)/.test(text)) return false;
  return !/^\s*(?:[-*+]|\d{1,9}[.)])\s/.test(text);
}

/** A `---` or `+++` on a line of its own: a front-matter delimiter, when it is
 * the buffer's first line or the one that closes the block it opened. */
const FRONT_MATTER_FENCE = /^(?:---|\+\+\+)\s*$/;

/** Whether each line of a batch is *verbatim* — text the reader must see laid
 * out as written, never re-flowed as prose, and never read as a heading.
 * `true` for a line inside a fenced code block, a raw HTML block or the file's
 * front matter; `false` for ordinary markdown; `null` where the batch cannot
 * say.
 *
 * `region` is the editor's answer for the fenced case and wins wherever it is
 * present, but it is absent BOTH for an ordinary line and when the engine
 * could not resolve the state (see `RegionLine`), so "no region" is not
 * evidence of "outside a fence". The rest is recovered the way `scanHeadings`
 * does it, by tracking the delimiters textually across the batch, seeded
 * wherever the batch proves the state: the buffer's first line is outside
 * every fence, the line after a `close` is too, and an opener is the only
 * fence delimiter that may carry an info string (CommonMark forbids one on a
 * closer).
 *
 * The other three need no such seeding, because a batch is run-closed: an HTML
 * block, an indented code block and a front-matter block all run to a blank
 * line — front matter from the buffer's first line — so a batch that carries
 * any of their lines carries the opener too.
 *
 * Consumers differ in what they do with `null`, and should: the flow pass
 * falls back to reading the line as prose, which is what every other per-line
 * pass in this plugin already does with an unresolved region, while the
 * heading marks stand down rather than replace a correct pre-scan mark with a
 * guess.
 *
 * The raw HTML that is only images is added to `images`. */
function markdownVerbatimStates(lines: LineInfoLike[], images: HtmlImageBlock[] = []): Array<boolean | null> {
  const out: Array<boolean | null> = [];
  // A batch showing no sign of a fence anywhere starts outside one.
  //
  // Without this the fenced state is unknowable for most batches of a document
  // that has no fences at all: the seeds are the buffer's first line, a line
  // the engine placed in a region, and a delimiter carrying an info string, and
  // such a document offers none of them below line 0. Every line then came back
  // `null`, and the heading marks — which stand down on `null` rather than
  // guess — stopped republishing below the first screen: a heading typed
  // mid-document never got a mark, and one that stopped being a heading kept a
  // stale one, since only the pre-scan could correct it and it re-runs on
  // backtick edits alone.
  //
  // Evidence of a fence is a delimiter line or a line the engine gave a region,
  // both of which the tracking below already handles. Their complete absence is
  // what is being read as "no fence is in play here", and it is the same
  // reading the pre-scan makes of the whole document.
  const noFenceInSight = !lines.some(
    (line) => isCodeRegion(line.region) || looksLikeFence(lineText(line)),
  );
  let inFence: boolean | null = noFenceInSight ? false : null;
  let fenceChar = "";
  let inHtml = false;
  let inIndentedCode = false;
  let inFrontMatter = false;
  // The last line of the HTML images found, and of the HTML read for them.
  let imagesEnd = -1;
  let imagesRead = -1;
  // What ends the comment or `<pre>` the lines are in, blank ones included.
  let rawEnd: RegExp | null = null;
  const mathLines = new Set<number>();
  for (const [open, close] of displayMathBlocks(lines)) {
    for (let k = open; k <= close; k++) mathLines.add(k);
  }
  // The next non-blank line opens a block, so it is the one that may open an
  // indented code block. True for the batch's own first line: the walk that
  // built it backed up to the run's start.
  let atRunStart = true;
  let prevLineNumber = -2;
  for (const line of lines) {
    // A gap in the batch loses the state: the lines in between could have
    // opened or closed any of these.
    if (line.line_number !== prevLineNumber + 1) {
      inFence = noFenceInSight ? false : null;
      inHtml = false;
      inIndentedCode = false;
      inFrontMatter = false;
      atRunStart = true;
      rawEnd = null;
    }
    prevLineNumber = line.line_number;
    const text = lineText(line);
    const blank = text.trim() === "";
    const openingRun = atRunStart && !blank;
    if (!blank) atRunStart = false;

    if (line.line_number === 0) {
      inFence = false;
      fenceChar = "";
      inHtml = false;
      inFrontMatter = FRONT_MATTER_FENCE.test(text);
      if (inFrontMatter) { out.push(true); continue; }
    }
    if (inFrontMatter) {
      out.push(true);
      if (FRONT_MATTER_FENCE.test(text)) inFrontMatter = false;
      continue;
    }

    if (isCodeRegion(line.region)) {
      out.push(true);
      inFence = line.region !== "close";
      inHtml = false;
      continue;
    }

    if (inFence === true) {
      out.push(true);
      // A closer has to match its opener's character, so a ``` inside a ~~~
      // block is content, not a delimiter.
      if (looksLikeFence(text) && text.trimStart()[0] === fenceChar) inFence = false;
      continue;
    }
    if (looksLikeFence(text)) {
      const marker = text.trimStart();
      // With no seed, an info string is what tells an opener from a closer.
      if (inFence === false || /^(?:`{3,}|~{3,})\S/.test(marker)) {
        inFence = true;
        fenceChar = marker[0];
        out.push(true);
      } else {
        out.push(null);
      }
      continue;
    }

    // Display math is kept as written (`out` has one entry per line so far,
    // so its length is this line's index).
    if (mathLines.has(out.length)) {
      out.push(true);
      continue;
    }

    // An HTML block and an indented code block both run to a blank line, which
    // is also what ends a flow run.
    if (blank) {
      inHtml = false;
      inIndentedCode = false;
      atRunStart = true;
      out.push(inFence);
      continue;
    }
    if (openingRun) inIndentedCode = opensIndentedCode(text);
    if (inIndentedCode) {
      out.push(true);
      continue;
    }
    const inRaw = rawEnd !== null;
    if (rawEnd === null) rawEnd = rawHtmlEnd(text);
    else if (rawEnd.test(text)) rawEnd = null;
    if (!inHtml && !inRaw && out.length > imagesRead) {
      const above = openingRun || out[out.length - 1] === true ? "" : lineText(lines[out.length - 1]);
      const inParagraph = above !== "" && !atxHeading(above) && !isRuleLine(above) && !isImageLine(above);
      // Of the tags an image may start with, these end a paragraph.
      if (inParagraph ? /^\s*<(?:div|p|center|figure)[\s>]/i.test(text) : text.trimStart().startsWith("<")) {
        const read = htmlImagesAt(lines, out.length);
        imagesRead = read.end;
        if (read.images.length > 0) imagesEnd = read.images[read.images.length - 1].close;
        images.push(...read.images);
      }
    }
    if (inHtml || out.length <= imagesEnd || isHtmlBlockLine(text)) {
      inHtml = true;
      out.push(true);
      continue;
    }
    out.push(inFence);
  }
  return out;
}

/** The images of the raw HTML from line `at` to the next blank line (`end` is
 * its last), when it holds nothing else: each with the wrappers around it. */
function htmlImagesAt(lines: LineInfoLike[], at: number): { images: HtmlImageBlock[]; end: number } {
  let end = at;
  const texts: string[] = [];
  for (let i = at; i < lines.length && lineText(lines[i]).trim() !== ""; i++) {
    if (isCodeRegion(lines[i].region) || lines[i].line_number !== lines[at].line_number + i - at) return { images: [], end };
    texts.push(lineText(lines[i]));
    end = i;
  }
  const html = texts.join("\n");
  if (!/<img/i.test(html)) return { images: [], end };
  const lineOf = (offset: number) => at + html.slice(0, offset).split("\n").length - 1;
  const images = loneImages(html).map((f) => ({ open: lineOf(f.start), close: lineOf(f.end), line: lineOf(f.at), image: f.image }));
  return { images, end };
}

/** The kind of flow block this line opens, or null when it opens none —
 * blank, code, fence, heading, rule, table row or image. Those either have no
 * prose to flow or are single-line by definition. */
function flowHeadKind(
  line: LineInfoLike,
  measure: number,
  verbatim: boolean | null,
): FlowKind | null {
  if (isCodeRegion(line.region) || verbatim === true) return null;
  const text = lineText(line);
  if (text.trim() === "") return null;
  if (looksLikeFence(text) || isRuleLine(text) || isImageLine(text)) return null;
  if (atxHeading(text) || isTableRowContent(text)) return null;
  if (quoteMarkerRun(text)) return "quote";
  if (listItemInfo(text, measure)) return "list";
  return "paragraph";
}

/** Whether `line` continues the `kind` block that `prev` is part of.
 *
 * Everything that opens a block of its own ends the one above it, and so does
 * a hard break — two trailing spaces or a trailing backslash are markdown's
 * one line ending that is NOT read as a space, which is exactly what a reflow
 * must not swallow. */
function continuesFlow(
  kind: FlowKind,
  prev: LineInfoLike,
  line: LineInfoLike,
  measure: number,
  verbatim: boolean | null,
): boolean {
  if (line.line_number !== prev.line_number + 1) return false;
  if (isCodeRegion(prev.region) || isCodeRegion(line.region)) return false;
  if (verbatim === true) return false;
  if (syntax.endsWithHardBreak(lineText(prev))) return false;

  const text = lineText(line);
  if (text.trim() === "") return false;
  if (looksLikeFence(text) || isRuleLine(text) || isImageLine(text)) return false;
  if (atxHeading(text) || isTableRowContent(text) || syntax.opensBlock(text)) return false;

  const run = quoteMarkerRun(text);
  if (kind === "quote") {
    // Same depth only: `> a` followed by `> > b` opens a quote INSIDE the
    // first one, and flowing them together would erase exactly the nesting
    // the second row exists to show.
    const prevRun = quoteMarkerRun(lineText(prev));
    return run !== null && prevRun !== null
      && quoteDepth(run.rendered) === quoteDepth(prevRun.rendered);
  }
  if (run) return false;
  // A marker starts a new item rather than continuing the one above, however
  // it is indented.
  return listItemInfo(text, measure) === null;
}

/** Nesting depth of a quote marker run: how many bars its rendering draws. */
function quoteDepth(rendered: string): number {
  let depth = 0;
  for (const ch of rendered) if (ch === QUOTE_BAR) depth++;
  return depth;
}

/** Character offset where a continuation line's flowed text begins: past its
 * leading whitespace, and past the `>` run when the block is a quote. That
 * span is what the join conceal replaces with a single space. */
function flowContentStart(kind: FlowKind, text: string): number {
  if (kind === "quote") {
    const run = quoteMarkerRun(text);
    if (run) return run.runEnd;
  }
  return text.length - text.trimStart().length;
}

/** One block of the batch: its head line plus every line that flows into it.
 * A line that opens no block (blank, code, table, heading) is a block of one
 * with `kind === null`, so the blocks always partition the batch and every
 * line's soft breaks are cleared and rebuilt exactly once. */
interface FlowBlock {
  kind: FlowKind | null;
  lines: LineInfoLike[];
  /** `contentStart[i]` is the char offset in `lines[i]`; always 0 for the head. */
  contentStart: number[];
}

/** Partition a `lines_changed` batch into flow blocks, in batch order. */
function groupFlowBlocks(
  lines: LineInfoLike[],
  measure: number,
  verbatim: Array<boolean | null>,
): FlowBlock[] {
  const blocks: FlowBlock[] = [];
  let cur: FlowBlock | null = null;
  for (let i = 0; i < lines.length; i++) {
    const line = lines[i];
    if (
      cur !== null && cur.kind !== null &&
      continuesFlow(cur.kind, cur.lines[cur.lines.length - 1], line, measure, verbatim[i])
    ) {
      cur.contentStart.push(flowContentStart(cur.kind, lineText(line)));
      cur.lines.push(line);
      continue;
    }
    cur = { kind: flowHeadKind(line, measure, verbatim[i]), lines: [line], contentStart: [0] };
    blocks.push(cur);
  }
  return blocks;
}

/** Per-character visual width of a source line as compose mode renders it:
 * concealed markup costs nothing, an entity costs its replacement, and a list
 * item's widened indent is charged to its first column (the shape the indent
 * conceal produces). Shared by every line of a flow block so the wrap measures
 * the rendering, not the source. */
function composedCharWidths(text: string, listInfo: ListLineInfo | null): number[] {
  const charW = new Array<number>(text.length).fill(1);
  if (listInfo && listInfo.sourceIndent > 0) {
    for (let c = 0; c < listInfo.sourceIndent && c < charW.length; c++) charW[c] = 0;
    charW[0] = listInfo.renderedIndent;
  }
  for (const span of findInlineSpans(text)) {
    for (const range of span.concealRanges) {
      for (let c = range.start; c < range.end && c < text.length; c++) charW[c] = 0;
      if (range.replacement !== null && range.start < text.length) {
        charW[range.start] = range.replacement.length;
      }
    }
  }
  return charW;
}

/** One column of a flow block's rendered text.
 *
 * `li`/`ci` locate the cell in the block: the character at `ci` of
 * `lines[li]`, or — when `ci` is `JOIN_CELL` — the join *before* `lines[li]`,
 * the single space a swallowed newline renders as. A break taken there falls
 * on the join itself, which is why the joins' conceal replacements are decided
 * after the wrap and not before it. */
const JOIN_CELL = -1;
interface FlowCell {
  w: number;
  /** A break opportunity: a space that survives concealment, or a join. */
  brk: boolean;
  li: number;
  ci: number;
}

// =============================================================================
// Hook handlers
// =============================================================================

/**
 * Emit one flow block's soft breaks — and, when it spans more than one source
 * line, the join conceals that make those lines render as a single flowed
 * block.
 *
 * A block of one line is the old per-line pass unchanged: code rows break at
 * the frame's inner width, table rows at their cells' segment boundaries, and
 * prose at the measure. A block of several adds only the two things reflow
 * needs — the wrap runs over the block's concatenated text instead of
 * restarting at each source line, and the newlines between them are concealed.
 */
function processFlowBlock(
  bufferId: number,
  block: FlowBlock,
  width: number,
  blockIndents: Map<number, number>,
  specialBodyLineStarts?: Set<number>,
  asWrittenStarts?: Set<number>,
): void {
  const head = block.lines[0];
  // Clear existing soft breaks for every line in the block, so a block that
  // has shrunk (an edit split it) leaves none behind.
  for (const line of block.lines) {
    editor.clearSoftBreaksInRange(bufferId, line.byte_start, line.byte_end);
  }

  if (specialBodyLineStarts && specialBodyLineStarts.has(head.byte_start)) {
    return;
  }
  // A line shown as written is not prose: its markup is not concealed, so the
  // prose wrap (which measures concealed text) would misplace its breaks. The
  // editor's own wrap folds it at the measure instead.
  if (asWrittenStarts?.has(head.byte_start)) return;

  const lineContent = head.content;
  const byteStart = head.byte_start;
  const byteEnd = head.byte_end;

  // Code is never re-flowed as prose: its line breaks are significant, and a
  // body line is not a markdown block at all. `markdownParseBlocks` cannot tell
  // — it sees one line with no fence context — so it would read an indented
  // code line as a paragraph and wrap it at the measure.
  //
  // A code line too wide for the frame does still have to break, because the
  // buffer has line wrap on and the renderer will otherwise fold it to column
  // zero, outside the frame and unrailed. Breaking it here instead puts the
  // fold where `emitCodeRails` expects a row to end, at the frame's inner
  // width, and hangs the continuation under the code rather than under the
  // rail. Same positions from the same helper, so the two passes agree.
  if (isCodeRegion(head.region)) {
    if (head.region !== "body") return;
    const text = lineText(head);
    // The block's own indent is ahead of the rail and outside its box, so the
    // rows are measured on what follows it — the same split `emitCodeRails`
    // makes, or the two passes would disagree about where a row ends.
    const blockIndent = blockIndents.get(head.byte_start) ?? 0;
    const body = text.slice(blockIndent);
    const blockWidth = Math.max(4, width - blockIndent);
    const inner = codeInnerWidth(blockWidth);
    const codeIndent = body.length - body.trimStart().length;
    const railIndent = Math.min(codeIndent, Math.max(0, inner - 1));
    for (const charPos of codeRowLayout(body, blockWidth, railIndent).breaks.map(
      (p) => p + blockIndent,
    )) {
      // Indent 0, not the rail's width: the continuation row's own left rail
      // is virtual text spliced in ahead of the wrap, so it already supplies
      // those columns — including the code's own leading indent, which
      // `emitCodeRails` folds into the rail for exactly this reason. Asking for
      // it here instead indents the RAIL, not the code.
      editor.addSoftBreak(
        bufferId, "md-wrap", charToByte(lineContent, charPos, byteStart), 0,
      );
    }
    return;
  }

  // Parse the head line to get block structure
  const blocks = syntax.parseBlocks(lineContent);
  if (blocks.length === 0) return;

  const parsed = blocks[0]; // Single line = single block

  // Determine if this block type should be soft-wrapped
  const noWrap = parsed.type === 'table-row' || parsed.type === 'code-fence' ||
                 parsed.type === 'code-content' || parsed.type === 'hr' ||
                 parsed.type === 'heading' || parsed.type === 'image' ||
                 parsed.type === 'empty';

  // Table row wrapping: add soft breaks for multi-line cells. Computed from
  // concealed cell widths — the cursor-OFF rendering. The breaks deactivate
  // while the cursor is on the row (the line's scope, as the segment
  // conceals have it), where the row renders as a plain single line.
  if (parsed.type === 'table-row') {
    const isSep = /^\|[-:\s|]+\|$/.test(lineContent.trim());
    if (!isSep) {
      const colWidths = widthsForRow(byteStart);
      // Exactly the positions `processLineConceals` cut its segments at — one
      // layout, so a fold can never land somewhere no conceal ends.
      const layout = colWidths ? tableRowLayout(lineContent, colWidths, byteStart) : null;
      for (const charPos of layout?.breakChars ?? []) {
        const breakBytePos = byteStart + editor.utf8ByteLength(lineContent.slice(0, charPos));
        editor.addSoftBreak(
          bufferId, "md-wrap", breakBytePos, 0,
          "unless-cursor-in", byteStart, lineScopeEnd(lineContent, byteEnd),
        );
      }
    }
  }

  if (noWrap) return;

  // A nested list item renders at a widened indent (see listItemInfo), so both
  // the wrap budget and the continuation indent have to use the *rendered*
  // width, not the source's. Otherwise a wrapped nested item's continuation
  // rows sit left of its text and its last row can overrun the measure.
  const headText = lineText(head);
  const listInfo = listItemInfo(headText, width);

  // A block quote's bar is drawn by concealing its `>` markers, which only
  // exist on the source row — so a quote long enough to wrap used to lose the
  // bar on every continuation row and the block's left edge broke apart.
  // Repeat the concealed marker run as the continuation rows' indent instead:
  // the run's own columns, `>` rendered as the bar and everything else blank.
  // It replaces the indent rather than adding to it (the editor charges the
  // prefix against `indent`), so the quoted text stays in its source column.
  //
  // Deliberately not cursor-gated, unlike the conceals: the head of a
  // continuation row is entirely virtual — there is no source markup there to
  // reveal for editing — so hiding the bar while the cursor sits on the quote
  // would only break the block's edge exactly when the user is working in it.
  const quoteRun = parsed.type === 'blockquote' ? quoteMarkerRun(headText) : null;
  const quotePrefix = quoteRun
    ? { text: quoteRun.rendered, ...quoteBarStyle }
    : null;

  const hangingIndent = listInfo
    ? listInfo.renderedIndent + listInfo.markerLen
    : quoteRun
    ? editor.stringWidth(quoteRun.rendered)
    : parsed.hangingIndent;

  // The block's rendered columns, head first and then each continuation
  // preceded by the join it renders as. Compose-mode widths throughout
  // (`composedCharWidths`), so concealed markup doesn't count towards the
  // measure.
  const cells: FlowCell[] = [];
  for (let li = 0; li < block.lines.length; li++) {
    const text = li === 0 ? headText : lineText(block.lines[li]);
    if (li > 0) cells.push({ w: 1, brk: true, li, ci: JOIN_CELL });
    const charW = composedCharWidths(text, li === 0 ? listInfo : null);
    for (let ci = block.contentStart[li]; ci < text.length; ci++) {
      cells.push({
        w: charW[ci],
        brk: text[ci] === ' ' && charW[ci] > 0,
        li,
        ci,
      });
    }
  }

  // Walk the block's columns and find word-wrap break points.
  //
  // The wrap budget must reserve columns to match the Rust renderer's
  // `apply_wrapping_transform`, which subtracts one from `content_width`
  // to keep the end-of-line cursor off the scrollbar track. If the
  // plugin uses the full viewport width, it produces lines that fit
  // exactly N columns; the renderer then re-wraps them at N-1, splitting
  // off the trailing word into a single-word "orphan" visual row
  // (issue #1789).
  //
  // We subtract two rather than just one so the plugin's wrap output
  // stays a column inside the renderer's threshold across platforms,
  // covering minor differences in scrollbar / gutter / EOL-cursor
  // reservation between terminals.
  const wrapBudget = Math.max(1, width - 2);
  const breaks: FlowCell[] = [];
  let column = 0;

  for (let i = 0; i < cells.length; i++) {
    const cell = cells[i];
    if (cell.brk && column > 0) {
      // Look ahead to find the next word's visual length
      let nextWordLen = 0;
      for (let j = i + 1; j < cells.length; j++) {
        if (cells[j].brk) break;
        nextWordLen += cells[j].w;
      }

      // Check if the separator + next word would exceed the wrap budget
      if (column + cell.w + nextWordLen > wrapBudget && nextWordLen > 0) {
        breaks.push(cell);
        column = hangingIndent;
        continue;
      }
    }
    column += cell.w;
  }

  // The joins themselves. Anchored from the end of the previous line's text
  // (trailing whitespace included in the concealed span, so a line padded with
  // spaces doesn't flow with two) to the start of this line's own text.
  for (let li = 1; li < block.lines.length; li++) {
    const prev = block.lines[li - 1];
    const line = block.lines[li];
    const prevText = lineText(prev).replace(/\s+$/, "");
    const joinStart = prev.byte_start + editor.utf8ByteLength(prevText);
    const text = lineText(line);
    const joinEnd = line.byte_start
      + editor.utf8ByteLength(text.slice(0, block.contentStart[li]));
    addComposeConceal(
      bufferId, "md-syntax", joinStart, joinEnd, " ",
    );
  }

  for (const cell of breaks) {
    const line = block.lines[cell.li];
    let breakBytePos: number;
    if (cell.ci === JOIN_CELL) {
      // Past the join, not at it. A row break falling on a join is a break
      // between two words whose separator is the swallowed line ending: like
      // any other wrap between words, that separator trails the row it ends
      // rather than opening the next one. Anchoring at the join instead put
      // its replacement space at the head of the row below — a stray leading
      // column — and left the row above with no separator for the caret.
      breakBytePos = line.byte_start
        + editor.utf8ByteLength(lineText(line).slice(0, block.contentStart[cell.li]));
    } else {
      const text = lineText(line);
      breakBytePos = line.byte_start + editor.utf8ByteLength(text.slice(0, cell.ci));
    }
    if (quotePrefix) {
      editor.addSoftBreak(
        bufferId, "md-wrap", breakBytePos, hangingIndent,
        undefined, undefined, undefined, quotePrefix,
      );
    } else {
      editor.addSoftBreak(bufferId, "md-wrap", breakBytePos, hangingIndent);
    }
  }
}

/** Group consecutive table rows in a `lines_changed` batch (adjacency by
 * line_number). Each group is one table's currently-visible run; column widths
 * are uniform within a group. Lines inside a fenced code block are not table
 * rows however many pipes they contain, so they both fail to join a group and
 * break one — matching how a code block separates two tables in the source. */
function groupTableRows(lines: LineInfoLike[]): LineInfoLike[][] {
  const groups: LineInfoLike[][] = [];
  let cur: LineInfoLike[] = [];
  let lastLn = -2;
  for (const line of lines) {
    const isRow = !isCodeRegion(line.region) && isTableRowContent(line.content);
    if (isRow && line.line_number === lastLn + 1) {
      cur.push(line);
    } else if (isRow) {
      if (cur.length) groups.push(cur);
      cur = [line];
    } else {
      if (cur.length) groups.push(cur);
      cur = [];
    }
    lastLn = line.line_number;
  }
  if (cur.length) groups.push(cur);
  return groups;
}

/** Populate `currentRowWidths` for this render: one allocated-width array per
 * table row in the batch, uniform within each table.
 *
 * Column widths are accumulated GROW-ONLY in the table's width memo (a
 * widths-only marker, see TABLE_WIDTH_NS_PREFIX) so a partial batch that misses
 * the table's widest row doesn't lay its rows out narrower than a batch that
 * includes it. The marker's coordinates are only ever used to find the same
 * table's memo across batches (overlap query) and to extend its span as more of
 * a tall table scrolls into view; rows and borders are still positioned from the
 * live event, so an offset memo marker can at worst contribute stale *numbers*
 * (recovered on the next batch), never a misplaced border.
 *
 * Returns true if any table's accumulated widths grew this batch — the caller
 * then forces one `refreshLines` so already-visible rows (which were laid out at
 * the old, narrower width before the wider row scrolled in) re-render at the new
 * width. The follow-up pass finds the memo unchanged, so it does not loop. */
function computeRowWidths(bufferId: number, lines: LineInfoLike[]): boolean {
  currentRowWidths = new Map();
  currentRowRtl = new Map();
  currentRowAlign = new Map();
  let grew = false;
  for (const group of groupTableRows(lines)) {
    const gStart = group[0].byte_start;
    const gEnd = group[group.length - 1].byte_end;

    // This batch's per-column max content width.
    const batchMaxW: number[] = [];
    for (const line of group) {
      const isSep = isSepRowContent(line.content);
      const cells = tableCells(line.content);
      for (let c = 0; c < cells.length; c++) {
        // Separator-row cells (`---`) adapt to data rows: width 0. Use RAW
        // display width (not concealed) so columns fit revealed emphasis markers
        // and wide/CJK/emoji cells — and at least the content and the blank
        // either side of it that a cell is drawn with, so a cell written
        // against its pipe (`| Shade|`) is not one column short and wrapped.
        const w = isSep || /^[-:\s]+$/.test(cells[c])
          ? 0
          : Math.max(displayWidth(cells[c]), displayWidth(cells[c].trim()) + 2);
        batchMaxW[c] = Math.max(batchMaxW[c] ?? 0, w);
      }
    }

    // Find this table's width memo (overlap query; write-through means two
    // groups of one table in the same batch share it). Consolidate duplicates.
    // Clamp the low end at 0: `queryMarkers`'s binding takes a u32, so a table
    // at byte 0 (`gStart - 1 === -1`) would throw an underflow out of the whole
    // handler and leave the file rendering raw `|`.
    const near = (editor.queryMarkers(bufferId, Math.max(0, gStart - 1), gEnd + 1) as Array<{
      id: string; start: number; end: number; payload: unknown;
    }>) || [];
    const memo = near.filter((m) => m.id.startsWith(TABLE_WIDTH_NS_PREFIX));
    const existing = memo.length ? memo[0] : undefined;
    for (let k = 1; k < memo.length; k++) editor.deleteMarker(bufferId, memo[k].id);

    // Accumulate (grow-only).
    const acc: number[] = [];
    if (existing) {
      const p = (existing.payload || {}) as { maxW?: number[] };
      for (const w of p.maxW ?? []) acc.push(w);
    }
    const prevLen = acc.length;
    for (let c = 0; c < batchMaxW.length; c++) {
      const before = acc[c] ?? 0;
      acc[c] = Math.max(before, batchMaxW[c]);
      if (acc[c] > before || c >= prevLen) grew = true;
    }

    // Upsert. Extend the marker's span to cover every row seen so far, so the
    // next batch (further down a tall table) still overlaps and finds this memo
    // instead of starting a second one.
    const id = existing ? existing.id : `${TABLE_WIDTH_NS_PREFIX}${nextTableWidthId++}`;
    const start = existing ? Math.min(existing.start, gStart) : gStart;
    const end = existing ? Math.max(existing.end, gEnd) : gEnd;
    // The table's direction: its first strong letter, from the top down.
    // Remembered with its widths, so a batch that sees only an English row
    // further down a Hebrew table keeps drawing it RTL; a batch that starts
    // at the table's top row (where the header is) reads it again, so an
    // edit to the header changes it.
    let rtl: boolean | null = null;
    const fromTop = !existing || gStart <= existing.start;
    if (existing && !fromTop) {
      const p = (existing.payload || {}) as { rtl?: boolean };
      if (typeof p.rtl === "boolean") rtl = p.rtl;
    }
    if (rtl === null) {
      for (const line of group) {
        if (isSepRowContent(line.content)) continue;
        const d = firstStrongRtl(tableCells(line.content).join(" "));
        if (d !== null) { rtl = d; break; }
      }
    }
    // The columns' alignment (`:--`, `--:`, `:-:`), read from the delimiter
    // row and remembered with the widths, the way the direction is: a batch
    // that starts below the header still aligns the columns, and one that
    // holds the delimiter row reads it again, so an edit to it shows.
    const delimiter = group.find((line) => isSepRowContent(line.content));
    const align: Array<DocumentAlign | null> = delimiter
      ? tableCells(delimiter.content).map(columnAlign)
      : ((existing?.payload || {}) as { align?: Array<DocumentAlign | null> }).align ?? [];
    editor.createMarker(bufferId, id, start, end, {
      maxW: acc,
      ...(rtl === null ? {} : { rtl }),
      ...(align.some((x) => x !== null) ? { align } : {}),
    });

    const widths = allocatedFor(acc);
    for (const line of group) {
      currentRowWidths.set(line.byte_start, widths);
      currentRowRtl.set(line.byte_start, rtl === true);
      currentRowAlign.set(line.byte_start, align);
    }
  }
  return grew;
}


// lines_changed: called for newly visible or invalidated lines


// after_insert: no-op for conceals/overlays.
// The edit automatically invalidates seen_byte_ranges for affected lines,
// causing lines_changed to fire on the next render. processLineConceals
// handles clearing and rebuilding atomically.
// Marker-based positions auto-adjust with buffer edits, so existing conceals
// remain visually correct until lines_changed rebuilds them.


// after_delete: no-op for conceals/overlays (same reasoning as after_insert).


// Soft wrapping is handled by
// marker-based soft breaks (computed in lines_changed), and layout hints
// are set directly via setLayoutHints. This eliminates the one-frame flicker
// caused by an async round-trip.

// Handle buffer close events - clean up compose mode tracking


// viewport_changed: recalculate table column widths on terminal resize


// Re-enable compose mode for buffers restored from a saved session.
// The Rust side restores ViewMode::Compose and compose_width, but the plugin
// needs to re-apply line numbers, line wrap, and layout hints when activated.


// Register hooks
// =============================================================================
// Document structure, for a client that draws compose views as documents
// =============================================================================
//
// The web client draws a compose view as a document — headings at their
// sizes, paragraphs its browser flows, lists, quotes, code blocks and tables
// as themselves — rather than in character cells. What each line is in that
// document comes from here (`addDocumentLine`), read from the line with the
// same helpers the conceal pass reads it with: the cells the passes above
// draw are the same document, for a client that draws cells. As with every
// per-line pass here, a line's declaration is decided from the line alone,
// so a batch holding only an edited line redeclares it as a whole viewport
// would.


/** A table delimiter cell's column alignment (`:--`, `--:`, `:-:`). */
function columnAlign(cell: string): DocumentAlign | null {
  const c = cell.trim();
  if (c.startsWith(":") && c.endsWith(":") && c.length > 1) return "center";
  if (c.endsWith(":")) return "right";
  if (c.startsWith(":")) return "left";
  return null;
}

function markdownDeclareLine(bufferId: number, line: LineInfoLike, verbatim: boolean | null): void {
  const s = line.byte_start;
  editor.clearDocumentLinesInRange(bufferId, DOC_NS, s, Math.max(line.byte_end, s + 1));
  const t = lineText(line);
  const at = (i: number) => charToByte(t, i, s);
  const end = at(t.length);
  const declare = (d: DocumentLine) => { editor.addDocumentLine(bufferId, DOC_NS, s, d); };
  // The whole line is markup (a fence, a delimiter row, a rule).
  const whole: DocumentMarkup[] = end > s ? [{ start: s, end }] : [];
  // Markup from character `a` to `b` of the line.
  const span = (a: number, b: number): DocumentMarkup[] => (b > a ? [{ start: at(a), end: at(b) }] : []);
  // The inline markup the conceal pass hides (`**`, backticks, link targets,
  // entities, drawn math), with what it shows in its place.
  const inline = (): DocumentMarkup[] =>
    findInlineSpans(t, bufferId).flatMap((sp) => sp.concealRanges.map((r) => (
      r.replacement !== null
        ? { start: at(r.start), end: at(r.end), text: r.replacement }
        : { start: at(r.start), end: at(r.end) }
    )));
  // A hard break (two trailing spaces or a backslash): the trailing run
  // hidden, the line break drawn as one.
  const hardBreak = (): DocumentMarkup[] => {
    const m = /( {2,}|\\)$/.exec(t);
    if (!m || !line.content.endsWith("\n")) return [];
    const nl = charToByte(line.content, line.content.length - 1, s);
    return [...span(m.index, t.length), { start: end, end: nl + 1, text: "\n" }];
  };

  if (isCodeRegion(line.region)) {
    if (line.region === "open") declare({ kind: "code", lang: getFenceLanguage(t), markup: whole });
    else declare({ kind: "code", continues: true, markup: line.region === "close" ? whole : [] });
    return;
  }
  // Raw HTML, front matter, an indented code block: shown as written.
  if (verbatim === true) { declare({ kind: "code", continues: true }); return; }
  if (t.trim() === "") return;

  if (line.table) {
    const role = line.table.role;
    const row: DocumentTableRow = role === "row" ? "body" : role;
    if (role === "delimiter") {
      declare({ kind: "table", continues: true, row, align: tableCells(t).map(columnAlign), markup: whole });
      return;
    }
    // A cell starts at the line's start (when no pipe leads) and at every
    // pipe with text after it; a closing pipe, and each cell's pipe and the
    // blanks around its text, are markup.
    const pipes: number[] = [];
    for (let x = 0; x < t.length; x++) if (t[x] === "|" && t[x - 1] !== "\\") pipes.push(x);
    const cuts = pipes.length === 0 || t.slice(0, pipes[0]).trim() !== "" ? [0, ...pipes] : pipes;
    const closed = cuts.length > 1 && t.slice(cuts[cuts.length - 1] + 1).trim() === "";
    const close = closed ? cuts[cuts.length - 1] : t.length;
    const bounds = closed ? cuts.slice(0, -1) : cuts;
    const cells: DocumentRange[] = [];
    const markup: DocumentMarkup[] = [...span(close, t.length)];
    bounds.forEach((a, k) => {
      const last = k + 1 === bounds.length;
      const z = last ? close : bounds[k + 1];
      const raw = t.slice(a, z);
      const lead = (/^\|?\s*/.exec(raw) ?? [""])[0].length;
      const trail = raw.length - raw.trimEnd().length;
      cells.push({ start: at(a), end: last ? end : at(z) });
      markup.push(...span(a, a + lead));
      if (z - trail > a + lead) markup.push(...span(z - trail, z));
    });
    declare({ kind: "table", continues: role !== "header", row, cells, markup: [...markup, ...inline()] });
    return;
  }

  // A line of `=`s or `-`s underlines a paragraph right above it, making it
  // a heading (setext); with none above it is what it is alone (`---` a
  // rule, `-` an empty item, `===` text).
  const underline = /^ {0,3}(=+|-+)[ \t]*$/.exec(t);
  const under: { underlines?: number } = underline === null ? {} : { underlines: underline[1][0] === "=" ? 1 : 2 };
  if (/^(-{3,}|\*{3,}|_{3,})$/.test(t.trim())) { declare({ kind: "rule", ...under, markup: whole }); return; }

  // An image on a line of its own: the picture, read from its file (a URL
  // is not fetched); its line names it where it is not shown, as the
  // cells do.
  const image = /^!\[([^\]]*)\]\(([^)]+)\)$/.exec(t.trim());
  if (image) {
    const src = picturesIn(bufferId) ? imageFilePath(bufferId, image[2]) : null;
    // Followed on disk where this editor's watches reach it (its own
    // computer): drawn again when it changes.
    const local = localImagePath(bufferId, image[2]);
    if (local !== null) followImage(bufferId, local);
    const named: DocumentMarkup[] = end > s ? [{ start: s, end, text: `Image: ${image[1]} — ${image[2]}` }] : [];
    declare({ kind: "image", alt: image[1], ...(src === null ? {} : { src }), markup: named });
    return;
  }

  const heading = atxHeading(t);
  if (heading) {
    const [indent, markerLen, level] = heading;
    declare({ kind: "heading", level, markup: [...span(0, indent + markerLen), ...inline()] });
    return;
  }

  const item = listItemInfo(t, 0);
  if (item) {
    let markEnd = item.sourceIndent + item.markerLen;
    const box = /^\[([ xX])\][ \t]+/.exec(t.slice(markEnd));
    const marker = box !== null
      ? (box[1] === " " ? "☐" : "☑")
      : item.bullet !== null ? "•" : t.slice(item.sourceIndent, markEnd).trim();
    if (box !== null) markEnd += box[0].length;
    declare({
      kind: "item", ...under, indent: sourceColumns(t.slice(0, markEnd)), marker,
      markup: [...span(0, markEnd), ...inline(), ...hardBreak()],
    });
    return;
  }

  const run = quoteMarkerRun(t);
  if (run) {
    declare({
      kind: "quote", continues: true, depth: quoteDepth(run.rendered),
      markup: [...span(0, run.runEnd), ...inline(), ...hardBreak()],
    });
    return;
  }

  const lead = t.length - t.trimStart().length;
  // A footnote's text is a paragraph of its own, not the one above's.
  const own = MARKDOWN_NOTE_DEF.test(t);
  declare({ kind: "paragraph", continues: !own, ...under, markup: [...span(0, lead), ...inline(), ...hardBreak()] });
}

editor.on("lines_changed", (data) => {
  // Gate on the batch's OWN compose flag, not on `getBufferInfo`. The two
  // answer the same question, but only this one is guaranteed to be about the
  // buffer these lines came from: `getBufferInfo` reads the editor's state
  // snapshot, which is refreshed on the editor thread's schedule and can still
  // say "source" for a buffer whose compose commands the same frame already
  // applied. The lines in a batch are marked seen when the batch is sent, so a
  // batch dropped on a stale read is not offered again — turning compose on
  // left the document literal until an edit or a scroll happened to produce
  // another batch (#2968). The payload cannot lag what it was built from.
  if (!data.is_composing_in_any_split) return;
  // The syntax every helper below reads the batch in (see `syntax`).
  const d = dialectOf(data.buffer_id);
  syntax = d;
  // However compose came on (its command, the built-in page view, a reload),
  // the whole document is read once it is shown.
  if (d.documents && !d.documents.known(data.buffer_id)) void d.documents.refresh(data.buffer_id);
  currentPrelude = d.prelude(data.buffer_id);
  batchPaneWidth = data.composing_pane_width ?? editor.getViewport()?.width ?? 80;
  // Cursor reveal/conceal decisions are NOT made here: every emitted
  // decoration carries an activation scope and the renderer evaluates it
  // per frame against each split's own cursors. This handler runs only
  // when content changes — cursor movement re-renders with the existing
  // markers, so navigating never rebuilds anything.

  // Column widths for every table row in this batch (uniform per table, via the
  // grow-only memo). If a wider row scrolled into view and grew a table's
  // columns, force a refresh so already-visible rows re-render at the new width.
  const tableWidthsGrew = computeRowWidths(data.buffer_id, data.lines);

  // Line-number → line, for local first/last-row classification of borders.
  const byLineNum = new Map<number, LineInfoLike>();
  for (const line of data.lines) byLineNum.set(line.line_number, line);

  // Buffer end byte, so a table whose last row is the final line of the buffer
  // (no following line in the batch, ever) still closes its frame. Without this
  // `isLast` can never be true at end-of-buffer and the bottom border is missing.
  const bufEnd = editor.getBufferLength(data.buffer_id);

  // The page measure, read once for the batch rather than per line — the
  // conceal pass needs it for the thematic-break rule and the list indent, and
  // it can't change within a single render.
  const measure = effectiveComposeWidth(batchPaneWidth);

  // The batch's flow blocks, computed before the per-line pass because the
  // conceal pass needs to know which lines are continuations: their leading
  // indent and `>` run are inside a join conceal, so the per-line decorations
  // that would otherwise render them must stand down.
  const htmlImages: HtmlImageBlock[] = [];
  const verbatim = verbatimStates(data.lines, htmlImages);
  // Lines shown as written: no list spacing, table frame or prose wrap.
  const asWritten = data.lines.map((line, i) => syntax.asWritten(line, verbatim[i]));
  const asWrittenStarts = new Set(data.lines.filter((_, i) => asWritten[i]).map((l) => l.byte_start));
  const blocks = groupFlowBlocks(data.lines, measure, verbatim);
  const joined = new Set<number>();
  for (const block of blocks) {
    for (let i = 1; i < block.lines.length; i++) joined.add(block.lines[i].byte_start);
  }

  // Per line: clear+rebuild conceals and the table border frame — all anchored
  // to this one line. No whole-table rebuild, no stored row model; borders for
  // lines not in this batch keep riding their auto-shift markers. Soft breaks
  // are the one pass that is per *block* rather than per line (see
  // `processFlowBlock`), and they run below, after every line's clear.
  // Columns each fenced line's BLOCK is indented by, keyed by line start.
  //
  // A fenced block inside a list item is indented to the item's content column,
  // and its frame belongs there too. The indent is the OPENING delimiter's: a
  // body line's own leading whitespace is code, not block indent, so a
  // `    if x:` inside the block must not push the frame right for that row
  // alone. Computed once here because two passes need it — the rails and border
  // below, and the code rows' soft breaks after them — and they have to agree
  // about the box's width or a row will break where the frame does not end.
  //
  // Absent when the opening delimiter is not in this batch, which a block whose
  // body spans a blank line can be re-offered without. Those rows render as
  // they did before the frame learned about indents, rather than at a guess.
  const blockIndents = new Map<number, number>();
  {
    let indent: number | null = null;
    for (const line of data.lines) {
      if (line.region === "open") indent = leadingIndent(line.content);
      if (isCodeRegion(line.region) && indent !== null) {
        blockIndents.set(line.byte_start, indent);
      }
      if (line.region === "close") indent = null;
    }
  }

  interface SpecialBlock {
    // A fenced block in a language with a renderer, or display math
    // (`$$` / `\[`), which the `math` renderer draws.
    kind: "fence" | "math";
    lang: string;
    openLine: LineInfoLike;
    closeLine: LineInfoLike;
    bodyLines: LineInfoLike[];
    blockIndent: number;
    // Display math only: a formula written on the delimiter lines themselves
    // (`$$ E = mc^2` opening a block, `x^2 $$` closing one).
    openFormula?: string;
    closeFormula?: string;
    // The tool's drawing of the block.
    rows?: ToolRow[];
    // Or, from an `output: "png"` tool, its picture: shown in the block's place.
    picture?: Picture;
    // The picture shows what the cursors are on (`{selection}`).
    follows?: boolean;
    // The program that drew it, for the frame's title.
    toolName?: string;
    // The text the tool is given, when it is not the block's body: a block
    // the dialect finds (`Dialect.drawnBlocks`), which is shown only as a
    // picture.
    source?: string;
  }

  const specialBlocks: SpecialBlock[] = [];
  // Lines of a block drawn as a picture whose opening fence isn't in this batch.
  let strays: StrayLine[] = [];
  const specialBodyLineStarts = new Set<number>();
  const specialBlockLineStarts = new Set<number>();
  // Blocks shown as source because the cursor is in them, not yet drawn: their
  // ranges are kept like a drawn block's, so leaving one redraws it.
  const waitingRanges: Array<{ start: number; end: number }> = [];
  // Blocks that stay code with a check's report under them, and those
  // blocks' ranges. The rows stay while the block is edited.
  const notes: Array<{ sb: SpecialBlock; label: string; rows: ToolRow[] }> = [];
  const belowBlocks: Array<{ start: number; end: number }> = [];
  {
    let currentSpecial: {
      kind: "fence";
      lang: string;
      openLine: LineInfoLike;
      bodyLines: LineInfoLike[];
      blockIndent: number;
    } | null = null;

    for (let i = 0; i < data.lines.length; i++) {
      const line = data.lines[i];
      if (currentSpecial === null) {
        // A fence line inside another fence's body is that block's content.
        if (line.region === "open" || (line.region !== "body" && looksLikeFence(line.content))) {
          const lang = getFenceLanguage(line.content).toLowerCase();
          if (
            lang && lang !== IMAGE_RENDERER
            && (hasRenderer(data.buffer_id, lang) || checkTool(data.buffer_id, lang) !== null)
          ) {
            currentSpecial = {
              kind: "fence",
              lang,
              openLine: line,
              bodyLines: [],
              blockIndent: leadingIndent(line.content),
            };
            continue;
          }
        }
      } else if (line.region === "close" || (line.region !== "body" && looksLikeFence(line.content))) {
        specialBlocks.push({
          kind: currentSpecial.kind,
          lang: currentSpecial.lang,
          openLine: currentSpecial.openLine,
          closeLine: line,
          bodyLines: currentSpecial.bodyLines,
          blockIndent: currentSpecial.blockIndent,
        });
        currentSpecial = null;
      } else {
        currentSpecial.bodyLines.push(line);
      }
    }

    // Display math over several lines (`$$` / `\[` blocks). One on a single
    // line is drawn by the per-line pass.
    const fencedLines = new Set<number>();
    for (const sb of specialBlocks) {
      fencedLines.add(sb.openLine.byte_start).add(sb.closeLine.byte_start);
      for (const bl of sb.bodyLines) fencedLines.add(bl.byte_start);
    }
    for (const [open, close] of displayMathBlocks(data.lines)) {
      if (open === close) continue;
      const openLine = data.lines[open];
      const closeLine = data.lines[close];
      if (fencedLines.has(openLine.byte_start) || fencedLines.has(closeLine.byte_start)) continue;
      const [openFormula, closeFormula] = syntax.displayMathEdges(
        openLine.content.trim(), closeLine.content.trim(),
      );
      specialBlocks.push({
        kind: "math",
        lang: "math",
        openLine,
        closeLine,
        bodyLines: data.lines.slice(open + 1, close),
        blockIndent: leadingIndent(openLine.content),
        openFormula,
        closeFormula,
      });
    }

    // Blocks the dialect has a program draw (a Typst formula or figure).
    // A Typst block is drawn once the document's prelude is known: drawn
    // before, with none, it would be drawn twice, and fail where it uses the
    // document's definitions.
    const preludeKnown = syntax.documents?.known(data.buffer_id) ?? true;
    for (const b of preludeKnown ? syntax.drawnBlocks(data.lines) : []) {
      const openLine = data.lines[b.open];
      const closeLine = data.lines[b.close];
      if (fencedLines.has(openLine.byte_start) || fencedLines.has(closeLine.byte_start)) continue;
      if (!hasRenderer(data.buffer_id, b.lang)) continue;
      specialBlocks.push({
        kind: "fence",
        lang: b.lang,
        openLine,
        closeLine,
        bodyLines: data.lines.slice(b.open + 1, b.close),
        blockIndent: leadingIndent(openLine.content),
        source: b.source,
      });
    }

    // Only a block its tool has drawn is drawn here; any other is left to
    // render as what it is in the source — a code block, or lines of text —
    // and is picked up when the tool's output arrives and the lines redraw.
    // A block the cursor is in shows its source: a tool drawing text is
    // not started for it, so editing a diagram does not run one per
    // keystroke, and it is drawn when the cursor leaves; a picture is drawn
    // under it, the latest text next once a drawing is done.
    const cursorAt = composeCursor(data.buffer_id);
    const drawnBlocks = specialBlocks.filter((sb) => {
      const innerWidth = codeInnerWidth(Math.max(4, measure - sb.blockIndent));
      const start = sb.openLine.byte_start;
      const end = blockScopeEnd(sb.closeLine);
      const cursorIn = cursorAt !== null && cursorAt >= start && cursorAt < end;
      const redraw = cursorIn ? null : data.buffer_id;
      // Its drawing numbers as the document does at the block.
      currentPrelude = syntax.prelude(data.buffer_id, start);
      const source = sb.source !== undefined ? sb.source : sb.kind === "fence"
        ? sb.bodyLines.map((l) => l.content.replace(/\r?\n$/, "")).join("\n")
        : [sb.openFormula ?? "", ...sb.bodyLines.map((l) => l.content.trim()), sb.closeFormula ?? ""]
          .filter((f) => f !== "").join("\n");
      // A checked block stays code, its report under it.
      if (sb.kind === "fence") {
        const check = checkTool(data.buffer_id, sb.lang);
        if (check) {
          belowBlocks.push({ start, end });
          const { report, busy } = checkReport(
            [data.buffer_id, sb.lang, start].join("\u0000"),
            sb.lang, check, source, innerWidth, data.buffer_id, cursorIn,
          );
          // While it runs, a spinner turns by the tool's name in the divider,
          // over the last report (or none yet).
          const name = commandName(check.tool.command);
          if (report || busy) {
            notes.push({
              sb,
              label: busy ? `${name} ${spinnerFrame()}` : name,
              rows: report ? checkReportRows(report, name, sb.openLine.line_number + 2, innerWidth) : [],
            });
          }
          return false;
        }
      }
      const pictureWidth = Math.max(4, measure - sb.blockIndent);
      // A picture that shows what the cursors are on is drawn again as
      // they move (see the cursor_moved hook).
      const follows = (c: NamedTool) => c.tool.template?.includes("{selection}") === true;
      const marksFor = (c: NamedTool) =>
        follows(c) ? cursorMarks(data.buffer_id, sb.bodyLines, c.tool.translate === "abc") : [];
      const pictures = picturesIn(data.buffer_id);
      const t = sb.kind === "fence"
        ? fenceTool(data.buffer_id, sb.lang, source, pictureWidth, innerWidth, marksFor, pictures)
        : textTool(data.buffer_id, "math", source, innerWidth);
      if (t) sb.toolName = commandName(t.tool.command);
      const place = [data.buffer_id, sb.lang, start].join("\u0000");
      // A picture tool before `t` failed on this text (a half-typed line in
      // dual mode's source pane): the block's previous picture stays, as it
      // does where the picture tool is the only one, rather than the block
      // turning to code and to the next tool's text until the line is whole.
      const kept = pictures && sb.kind === "fence" && t?.tool.output !== "png" ? lastBlockPictures.get(place) : undefined;
      if (kept && failedPictureToolBefore(data.buffer_id, sb.lang, t)) {
        sb.picture = kept;
        sb.rows = [];
        return true;
      }
      // A block the dialect found is drawn as a picture or not at all: its
      // delimiter lines hold its text, which a text drawing's frame would hide.
      if (sb.source !== undefined && t?.tool.output !== "png") {
        if (cursorIn) waitingRanges.push({ start, end });
        return false;
      }
      if (t?.tool.output === "png") {
        // Drawn while the cursor is in it too: its code shows, and the
        // picture of what it says so far under it.
        sb.follows = follows(t);
        let drawn = blockPicture(sb.lang, t, source, pictureWidth, data.buffer_id, place, marksFor(t));
        if (drawn !== null) {
          lastBlockPictures.delete(place);
          lastBlockPictures.set(place, drawn);
          if (lastBlockPictures.size > LAST_BLOCK_PICTURES_LIMIT) {
            lastBlockPictures.delete(lastBlockPictures.keys().next().value!);
          }
        }
        else drawn = lastBlockPictures.get(place) ?? null;
        if (drawn === null) {
          if (cursorIn) waitingRanges.push({ start, end });
          return false;
        }
        sb.picture = drawn;
        sb.rows = [];
        return true;
      }
      const drawnRows = t ? externalRows(sb.kind === "fence" ? sb.lang : "math", source, innerWidth, redraw, t) : null;
      sb.rows = drawnRows ?? (sb.kind === "math" ? textFormulaRows(source) : null) ?? undefined;
      if (drawnRows === null && sb.rows !== undefined) sb.toolName = "";
      if (sb.rows === undefined && cursorIn) waitingRanges.push({ start, end });
      return sb.rows !== undefined;
    });
    currentPrelude = syntax.prelude(data.buffer_id);
    strays = strayPictureLines(data.buffer_id, data.lines, specialBlocks);
    specialBlocks.length = 0;
    specialBlocks.push(...drawnBlocks);

    for (const sb of specialBlocks) {
      specialBlockLineStarts.add(sb.openLine.byte_start);
      specialBlockLineStarts.add(sb.closeLine.byte_start);
      for (const bl of sb.bodyLines) {
        specialBodyLineStarts.add(bl.byte_start);
        specialBlockLineStarts.add(bl.byte_start);
      }
    }
    const imageLines = htmlImages.flatMap((b) => data.lines.slice(b.open, b.close + 1));
    for (const line of [...strays.map((stray) => stray.line), ...imageLines]) {
      specialBodyLineStarts.add(line.byte_start);
      specialBlockLineStarts.add(line.byte_start);
    }
  }

  const titleBlock = syntax === MARKDOWN ? titleBlockLines(data.lines) : null;
  for (const [i, line] of data.lines.entries()) {
    // Clear this row's border range first (covers a row that stopped being a
    // table row, e.g. its pipes were deleted, and stale frames left a few bytes
    // off by the async lag).
    clearRowBorders(data.buffer_id, line.byte_start, line.byte_end);
    // Same clear-then-rebuild for the code block's side rails, so a line that
    // stops being code loses them. Re-added below only for `body` lines — the
    // delimiter rows draw their own corners as part of the border conceal.
    clearCodeRails(data.buffer_id, line.byte_start, line.byte_end);
    if (line.region === "body" && !specialBodyLineStarts.has(line.byte_start)) {
      emitCodeRails(
        data.buffer_id, line.content, line.byte_start, measure,
        blockIndents.get(line.byte_start) ?? 0,
      );
    }
    // Same range-scoped clear-then-rebuild as the borders, so a line that stops
    // being a list item loses its spacer.
    editor.clearVirtualLinesInRange(
      data.buffer_id, LIST_SPACING_NS,
      line.byte_start, Math.max(line.byte_end, line.byte_start + 1),
    );
    editor.clearVirtualLinesInRange(
      data.buffer_id, MATH_VIRTUAL_LINE_NS,
      line.byte_start, Math.max(line.byte_end, line.byte_start + 1),
    );
    editor.clearVirtualLinesInRange(
      data.buffer_id, IMAGE_NS,
      line.byte_start, Math.max(line.byte_end, line.byte_start + 1),
    );
    editor.clearVirtualLinesInRange(
      data.buffer_id, MERMAID_VIRTUAL_LINE_NS,
      line.byte_start, Math.max(line.byte_end, line.byte_start + 1),
    );
    editor.clearVirtualLinesInRange(
      data.buffer_id, CHECK_NS,
      line.byte_start, Math.max(line.byte_end, line.byte_start + 1),
    );

    const fm = titleBlock?.lines.get(line.byte_start);
    if (fm && titleBlock) {
      processTitleBlockLine(data.buffer_id, line, fm, titleBlock.start, titleBlock.end);
    } else {
      processLineConceals(
        data.buffer_id, line.content, line.byte_start, line.byte_end, measure,
        line.region, line.line_number, joined.has(line.byte_start),
        specialBlockLineStarts, asWritten[i],
      );
    }

    // Blank row after each list item, so items read as discrete entries.
    //
    // Deliberately decided from this line ALONE, not from its neighbours. The
    // obvious rule — "a spacer above an item whose predecessor is also an
    // item" — needs two lines, and an edit-sized `lines_changed` batch
    // contains only the lines the edit touched. The spacer would then be
    // cleared (this line is in the batch) but not re-derivable (its neighbour
    // isn't), so editing inside a list silently dropped its spacing and never
    // got it back: unlike the table frame, there is no later batch that
    // restores it, because `lines_changed` is edge-triggered on ranges it
    // hasn't seen.
    //
    // Anchoring below every item is line-local, so clear-and-rebuild is always
    // a complete decision. The cost is one blank row after a list's final item
    // as well as between items, which reads as ordinary block separation.
    //
    // Inside a fence none of this applies: `- foo` in a shell block is not a
    // list item and `| a | b |` in a code sample is not a table row, so both
    // the spacer and the frame are skipped (the clears above already ran, so a
    // line that becomes code loses whichever it had). The same goes for a
    // line of a math block or a diagram: `+ x` there is a formula — and for
    // a line shown as written (Typst's `+ 2x` in a formula of several lines).
    if (
      !isCodeRegion(line.region) && !specialBlockLineStarts.has(line.byte_start)
      && !asWritten[i] && isListItemContent(line.content)
    ) {
      editor.addVirtualLine(
        data.buffer_id, line.byte_start, "",
        listSpacingOptions, false, LIST_SPACING_NS, 0,
      );
    }

    if (!isCodeRegion(line.region) && !asWritten[i] && isTableRowContent(line.content)) {
      const widths = currentRowWidths.get(line.byte_start) ?? [];
      let isFirst: boolean, isSep: boolean, prevIsSep: boolean, isLast: boolean;
      if (line.table) {
        // The engine placed this row in its table (see `TableLine`). Every
        // edge is then a property of the line itself, so the frame is the same
        // whether the batch is a whole viewport or the one line an edit
        // touched — which is the entire point.
        isFirst = line.table.role === "header";
        isSep = line.table.role === "delimiter";
        // The delimiter row already renders as `├─┼─┤` from its own pipes, so
        // the first data row must not draw a second one above itself.
        prevIsSep = line.table.first_row;
        isLast = line.table.last;
      } else {
        // No answer from the engine — the grammar doesn't scope this as a
        // table (it is inside a blockquote, say, or interrupts a paragraph),
        // or the buffer is too large to resolve the state. Fall back to the
        // batch-local rules: a row is first if it's the buffer's line 0 or its
        // previous line is present in this batch and is NOT a table row; last
        // if its next line is present and not a table row. When a neighbour is
        // off-screen we conservatively treat the row as mid-table, so a tall
        // table scrolled past its top/bottom never draws a spurious frame edge
        // — it redraws when that neighbour re-enters a batch.
        const prev = byLineNum.get(line.line_number - 1);
        const next = byLineNum.get(line.line_number + 1);
        isFirst = line.line_number === 0 || (prev !== undefined && !isTableRowContent(prev.content));
        // Last if the next line is present and not a table row, OR this row is
        // the final line of the buffer (no next line exists at all — distinct
        // from a next line merely off-screen, which we treat as mid-table).
        isLast =
          (next !== undefined && !isTableRowContent(next.content)) ||
          (next === undefined && line.byte_end >= bufEnd);
        isSep = isSepRowContent(line.content);
        prevIsSep = prev !== undefined && isSepRowContent(prev.content);
      }
      emitRowBorders(data.buffer_id, line.byte_start, widths, isFirst, isSep, prevIsSep, isLast);
    }
  }

  // Soft breaks, and the joins that make a run of source lines flow as one
  // block. Deliberately a second pass: a join conceal is anchored in the line
  // ABOVE the continuation it belongs to, and the per-line pass above clears
  // conceals by range — so emitting joins inside that loop would have the next
  // line's clear delete the join just added.
  for (const block of blocks) {
    processFlowBlock(data.buffer_id, block, measure, blockIndents, specialBodyLineStarts, asWrittenStarts);
  }

  // What each line is in the document (for a client that draws one).
  data.lines.forEach((line, i) => { syntax.declareLine(data.buffer_id, line, verbatim[i]); });
  // Display math on one line, drawn by the per-line pass, is a block of one
  // line here, with the rows the cells show.
  const oneLineMath: SpecialBlock[] = [];
  for (const line of data.lines) {
    if (specialBlockLineStarts.has(line.byte_start)) continue;
    const drawn = oneLineMathDrawing(line.content, line.region, measure, null);
    if (!drawn) continue;
    oneLineMath.push({
      kind: "math", lang: "math", openLine: line, closeLine: line, bodyLines: [],
      blockIndent: drawn.blockIndent, rows: drawn.rows, toolName: drawn.tool,
    });
  }
  // A block its program drew is a code block whose drawing takes its place
  // (the source shows while a cursor is in it), as the cells draw it.
  for (const sb of [...specialBlocks, ...oneLineMath]) {
    // A picture is not rows of a drawing: it is placed (`placeProgramImage`,
    // below), where a client drawing from the document model (the web
    // client) finds it under the block and draws it in the block's place.
    if (sb.picture) continue;
    const lines = sb.openLine === sb.closeLine ? [sb.openLine] : [sb.openLine, ...sb.bodyLines, sb.closeLine];
    const label = sb.kind === "fence" ? sb.lang : "math";
    lines.forEach((line, i) => {
      const s = line.byte_start;
      editor.clearDocumentLinesInRange(data.buffer_id, DOC_NS, s, Math.max(line.byte_end, s + 1));
      // A fence is markup, as in any code block; display math is shown as
      // written.
      const e = lineContentEndByte(line.content, s);
      const fence = sb.kind === "fence" && (i === 0 || i === lines.length - 1) && e > s;
      const markup: DocumentMarkup[] = fence ? [{ start: s, end: e }] : [];
      if (i > 0) { editor.addDocumentLine(data.buffer_id, DOC_NS, s, { kind: "code", continues: true, markup }); return; }
      editor.addDocumentLine(data.buffer_id, DOC_NS, s, {
        kind: "code",
        ...(sb.kind === "fence" ? { lang: sb.lang } : {}),
        markup,
        drawing: {
          title: `${label} · ${sb.toolName ?? toolName(data.buffer_id, sb.lang)}`,
          rows: sb.rows!.map((row) => ({ text: row.text, overlays: rowOverlays(row, "") })),
        },
      });
    });
  }

  // Special blocks: Mermaid diagrams and LaTeX Math blocks
  const cursorPos = composeCursor(data.buffer_id);
  const rangesForBuf: BlockRange[] = [...waitingRanges];

  for (const line of data.lines) {
    const trimmed = line.content.trim();
    if (singleLineDisplayMath(trimmed) !== null) {
      rangesForBuf.push({ start: line.byte_start, end: lineScopeEnd(line.content, line.byte_end) });
    }
  }

  for (const block of htmlImages) drawHtmlImage(data.buffer_id, data.lines, block, measure);

  // As the full pass below hides a picture's lines, and puts the picture
  // under the last.
  for (const { line, range, picture } of strays) {
    const end = lineContentEndByte(line.content, line.byte_start);
    addComposeConceal(
      data.buffer_id, "md-syntax", line.byte_start, Math.max(end, line.byte_end), null,
      "unless-cursor-in", range.start, range.end,
    );
    if (picture) editor.placeProgramImage(data.buffer_id, line.byte_start, picture.handle, IMAGE_NS, true);
    if (!rangesForBuf.includes(range)) rangesForBuf.push(range);
  }

  for (const sb of specialBlocks) {
    const scopeStart = sb.openLine.byte_start;
    const scopeEnd = blockScopeEnd(sb.closeLine);
    rangesForBuf.push({
      start: scopeStart, end: scopeEnd,
      ...(sb.picture ? { picture: true } : {}), ...(sb.follows ? { follows: true } : {}),
    });

    const blockIndent = sb.blockIndent;
    const blockMeasure = Math.max(4, measure - blockIndent);
    // Half-open, like the conceals' own scope: a cursor at the start of the
    // next line is outside the block.
    const cursorInBlock = cursorPos !== null && cursorPos >= scopeStart && cursorPos < scopeEnd;

    if (sb.kind === "fence" && sb.picture) {
      // The picture takes the block's place: the block's lines are hidden,
      // taking no rows, and the picture is under its last. While a cursor
      // is in the block its lines show, and the picture stays under them.
      const lines = sb.closeLine === sb.openLine ? [sb.openLine] : [sb.openLine, ...sb.bodyLines, sb.closeLine];
      for (const line of lines) {
        const end = lineContentEndByte(line.content, line.byte_start);
        addComposeConceal(
          data.buffer_id, "md-syntax", line.byte_start, Math.max(end, line.byte_end), null,
          "unless-cursor-in", scopeStart, scopeEnd,
        );
      }
      editor.placeProgramImage(data.buffer_id, sb.closeLine.byte_start, sb.picture.handle, IMAGE_NS, true);
    } else if (sb.kind === "fence") {
      const rendered = { title: `${sb.lang} · ${sb.toolName ?? toolName(data.buffer_id, sb.lang)}`, lines: sb.rows! };

      // Open fence
      const openStart = charToByte(sb.openLine.content, blockIndent, sb.openLine.byte_start);
      const openEnd = lineContentEndByte(sb.openLine.content, sb.openLine.byte_start);
      const openFrame = buildCodeFrameLineWithLabel(blockMeasure, "┌", "┐", rendered.title);
      addComposeConceal(
        data.buffer_id, "md-syntax", openStart, openEnd, openFrame,
        "unless-cursor-in", scopeStart, scopeEnd,
      );
      addComposeOverlay(data.buffer_id, "md-emphasis", openStart, openEnd, codeFrameStyle);

      // Close fence
      const closeStart = charToByte(sb.closeLine.content, blockIndent, sb.closeLine.byte_start);
      const closeEnd = lineContentEndByte(sb.closeLine.content, sb.closeLine.byte_start);
      const closeFrame = buildCodeFrameLine(blockMeasure, "└", "┘");
      addComposeConceal(
        data.buffer_id, "md-syntax", closeStart, closeEnd, closeFrame,
        "unless-cursor-in", scopeStart, scopeEnd,
      );
      addComposeOverlay(data.buffer_id, "md-emphasis", closeStart, closeEnd, codeFrameStyle);

      // Body lines
      const B = sb.bodyLines.length;
      const M = rendered.lines.length;
      for (let i = 0; i < B; i++) {
        const bodyLine = sb.bodyLines[i];
        const lineStart = bodyLine.byte_start;
        const lineEnd = lineContentEndByte(bodyLine.content, bodyLine.byte_start);
        // A source line past the drawing's last row is an empty row of the
        // frame, rails and all.
        const row = buildDiagramRow(rendered.lines[i] ?? EMPTY_ROW, blockMeasure, blockIndent);
        drawBlockRow(
          data.buffer_id, bodyLine, lineStart, lineEnd, row,
          scopeStart, scopeEnd, codeFrameStyle, cursorInBlock,
        );
      }

      // Overflow visual rows as virtual lines (suppressed when cursor is in block)
      if (!cursorInBlock && M > B) {
        for (let i = B; i < M; i++) {
          const row = buildDiagramRow(rendered.lines[i], blockMeasure, blockIndent);
          editor.addVirtualLine(
            data.buffer_id, sb.closeLine.byte_start, row.text,
            { ...codeFrameStyle, textOverlays: row.overlays }, true, MERMAID_VIRTUAL_LINE_NS, i - B,
          );
        }
      }
    } else if (sb.kind === "math") {
      const label = "math";

      const mathStyle = { fg: "syntax.constant", italic: true, composeOnly: true };

      // The rows to draw, and the lines that hold them ("slots"): the body
      // lines, and a delimiter line that carries a formula of its own
      // (`$$ E = mc^2`). The tool draws the whole formula in as many rows
      // as it needs: fewer than the slots leaves the rest blank, more spill
      // into virtual lines above the frame's bottom.
      const slots: Array<{ line: LineInfoLike; formula: string; delimiter: boolean }> = [];
      if (sb.openFormula) slots.push({ line: sb.openLine, formula: sb.openFormula, delimiter: true });
      for (const bodyLine of sb.bodyLines) slots.push({ line: bodyLine, formula: bodyLine.content.trim(), delimiter: false });
      if (sb.closeFormula) slots.push({ line: sb.closeLine, formula: sb.closeFormula, delimiter: true });
      const rows = sb.rows!;
      const overflow = Math.max(0, rows.length - slots.length);
      const tool = sb.toolName ?? toolName(data.buffer_id, "math");
      const titled = tool ? `${label} · ${tool}` : label;

      // Open fence: the frame's top, concealing the delimiter — or, when the
      // delimiter line is a slot, a virtual line above it.
      const openStart = charToByte(sb.openLine.content, blockIndent, sb.openLine.byte_start);
      const openEnd = lineContentEndByte(sb.openLine.content, sb.openLine.byte_start);
      const openFrame = buildCodeFrameLineWithLabel(blockMeasure, "┌", "┐", titled);
      if (sb.openFormula) {
        if (!cursorInBlock) {
          editor.addVirtualLine(
            data.buffer_id, sb.openLine.byte_start, " ".repeat(blockIndent) + openFrame,
            codeFrameStyle, true, MATH_VIRTUAL_LINE_NS, 0,
          );
        }
      } else {
        addComposeConceal(
          data.buffer_id, "md-syntax", openStart, openEnd, openFrame,
          "unless-cursor-in", scopeStart, scopeEnd,
        );
        addComposeOverlay(data.buffer_id, "md-emphasis", openStart, openEnd, codeFrameStyle);
      }

      // Close fence, likewise; rows that did not fit the slots go above it.
      const closeStart = charToByte(sb.closeLine.content, blockIndent, sb.closeLine.byte_start);
      const closeEnd = lineContentEndByte(sb.closeLine.content, sb.closeLine.byte_start);
      const closeFrame = buildCodeFrameLine(blockMeasure, "└", "┘");
      if (!cursorInBlock) {
        for (let i = 0; i < overflow; i++) {
          const row = buildDiagramRow(rows[slots.length + i], blockMeasure, blockIndent);
          editor.addVirtualLine(
            data.buffer_id, sb.closeLine.byte_start, row.text,
            { ...mathStyle, textOverlays: row.overlays }, !sb.closeFormula, MATH_VIRTUAL_LINE_NS, i,
          );
        }
      }
      if (sb.closeFormula) {
        if (!cursorInBlock) {
          editor.addVirtualLine(
            data.buffer_id, sb.closeLine.byte_start, " ".repeat(blockIndent) + closeFrame,
            codeFrameStyle, false, MATH_VIRTUAL_LINE_NS, overflow,
          );
        }
      } else {
        addComposeConceal(
          data.buffer_id, "md-syntax", closeStart, closeEnd, closeFrame,
          "unless-cursor-in", scopeStart, scopeEnd,
        );
        addComposeOverlay(data.buffer_id, "md-emphasis", closeStart, closeEnd, codeFrameStyle);
      }

      // The slots. A delimiter line is concealed from the block's indent
      // (its own rows carry none); a body line from its start.
      slots.forEach((slot, i) => {
        const line = slot.line;
        const start = slot.delimiter ? charToByte(line.content, blockIndent, line.byte_start) : line.byte_start;
        const end = lineContentEndByte(line.content, line.byte_start);
        // A delimiter line's row has no indent of its own: it starts at the rail.
        const row = buildDiagramRow(rows[i] ?? EMPTY_ROW, blockMeasure, slot.delimiter ? 0 : blockIndent);
        drawBlockRow(
          data.buffer_id, line, start, end, row,
          scopeStart, scopeEnd, mathStyle, cursorInBlock,
        );
      });
    }
  }

  // Under a checked block, inside its frame: the check's report.
  rangesForBuf.push(...belowBlocks);
  for (const { sb, label, rows } of notes) {
    // A client drawing from the document model (the web client) shows the
    // report under the block's code: its opening line, declared again with
    // the report, as a drawn block's is with its drawing.
    {
      const open = sb.openLine;
      const s = open.byte_start;
      const e = lineContentEndByte(open.content, s);
      editor.clearDocumentLinesInRange(data.buffer_id, DOC_NS, s, Math.max(open.byte_end, s + 1));
      editor.addDocumentLine(data.buffer_id, DOC_NS, s, {
        kind: "code",
        lang: sb.lang,
        markup: e > s ? [{ start: s, end: e }] : [],
        report: { title: label, rows: rows.map((row) => ({ text: row.text, overlays: rowOverlays(row, "") })) },
      });
    }
    const blockMeasure = Math.max(4, measure - sb.blockIndent);
    // A divider naming the tool sets what it said apart from the code.
    editor.addVirtualLine(
      data.buffer_id, sb.closeLine.byte_start,
      " ".repeat(sb.blockIndent) + buildCodeFrameLineWithLabel(blockMeasure, "├", "┤", label),
      codeFrameStyle, true, CHECK_NS, 0,
    );
    rows.forEach((content, i) => {
      const row = buildDiagramRow(content, blockMeasure, sb.blockIndent);
      editor.addVirtualLine(
        data.buffer_id, sb.closeLine.byte_start, row.text,
        { ...codeFrameStyle, textOverlays: row.overlays }, true, CHECK_NS, i + 1,
      );
    });
  }

  // Drawn before the notice read the document (its read when compose was
  // turned on can come before the buffer shows as composed): read it now.
  trustNotice.drawn(data.buffer_id);

  // A batch covers only some of the document: keep the blocks found by
  // earlier batches outside its span, and replace those inside it.
  if (data.lines.length > 0) {
    const batchStart = data.lines[0].byte_start;
    const batchEnd = data.lines[data.lines.length - 1].byte_end;
    const kept = (specialBlockRangesByBuffer.get(data.buffer_id) ?? [])
      .filter((r) => r.end <= batchStart || r.start > batchEnd);
    specialBlockRangesByBuffer.set(data.buffer_id, [...kept, ...rangesForBuf]);
  }

  // Publish this batch's heading marks. Range-scoped to the batch's byte span
  // so headings outside it — the rest of the document, marked by the pre-scan
  // at compose time — keep their marks; see HEADING_MARKER_NS. Emitted even
  // when the batch has no headings, so a line that stops being one loses its
  // mark.
  if (data.lines.length > 0) {
    const batchStart = data.lines[0].byte_start;
    const batchEnd = data.lines[data.lines.length - 1].byte_end;
    const headingMarkers: ScrollbarMarker[] = [];
    // False once any `#` line in the batch could not be told apart from a
    // comment inside a fence (see `verbatimStates`). The whole republish is then
    // skipped rather than replacing the pre-scan's marks with a guess — an
    // out-of-date mark beats a wrong one, and the next batch that can see a
    // fence boundary refreshes the range.
    let classified = true;
    for (let i = 0; i < data.lines.length; i++) {
      const line = data.lines[i];
      const level = headingLevel(lineText(line));
      if (level === 0 || level > HEADING_MARKER_MAX_LEVEL) continue;
      // `# ...` inside a fenced block is a comment in the block's language,
      // and inside front matter it is a YAML comment. Neither is a heading.
      if (verbatim[i] === null) { classified = false; continue; }
      if (verbatim[i]) continue;
      headingMarkers.push({
        // Byte offsets, not line numbers: they are exact regardless of file
        // size, and the editor anchors them so later edits shift the marks.
        position: line.byte_start,
        color: headingMarkerColor(level),
        priority: 10 - level, // shallower headings win a shared track cell
      });
    }
    if (classified) {
      editor.setScrollbarMarkersInRange(
        data.buffer_id, HEADING_MARKER_NS,
        batchStart, Math.max(batchEnd, batchStart + 1),
        headingMarkers,
      );
    }
  }

  // One whole-viewport re-fire when an edit left a delimiter-shaped line
  // behind: every line below it may have crossed into or out of a block, and
  // those lines are not in this batch (see `fenceEditArmed`). Disarmed first,
  // so the refresh's own batch — which contains the same line — cannot re-arm.
  const fenceEdit = fenceEditArmed.delete(data.buffer_id)
    && data.lines.some((l) => looksLikeFence(l.content));
  // An edit inside a block drawn as a picture re-fires only the edited lines,
  // which can't draw the block: they were kept hidden under its picture (see
  // `strayPictureLines`), and the whole view is redrawn to draw it anew.
  const pictureEdit = pictureEditArmed.delete(data.buffer_id)
    && (strays.length > 0 || data.lines.some((l) => inPictureBlock(data.buffer_id, l.byte_start)));

  if (tableWidthsGrew || fenceEdit || pictureEdit) {
    editor.refreshLines(data.buffer_id);
  }
});
// after_insert / after_delete: conceals and borders need no work — an edit
// invalidates `seen_byte_ranges`, so `lines_changed` re-fires for the affected
// lines and the per-line pass clears+rebuilds them; unaffected rows' borders
// auto-shift. We only reset the *width memo* of a table the edit touched, so a
// cell that just got narrower (or a row removed) isn't stuck at the old wide
// column. The memo re-accumulates from scratch on the following render.
function resetEditedTableWidths(bufferId: number, affStart: number, affEnd: number): void {
  const near = (editor.queryMarkers(bufferId, affStart, affEnd) as Array<{
    id: string; start: number; end: number; payload: unknown;
  }>) || [];
  for (const m of near) {
    if (m.id.startsWith(TABLE_WIDTH_NS_PREFIX)) editor.deleteMarker(bufferId, m.id);
  }
}
// The drawn blocks' ranges (see `specialBlockRangesByBuffer`) are byte
// offsets, so every edit moves the ones after it. A batch only replaces the
// ranges inside its own span, so without this a block below an edit would be
// looked for at its old place, and the cursor crossing into it missed.
/** `inserted` bytes put in at `at`. */
function shiftRangesForInsert(bufferId: number, at: number, inserted: number): void {
  const ranges = specialBlockRangesByBuffer.get(bufferId);
  if (!ranges) return;
  for (const r of ranges) {
    if (r.start >= at) r.start += inserted;
    if (r.end > at) r.end += inserted;
  }
}
/** The bytes `[start, end)` removed. A range losing all its bytes goes. */
function shiftRangesForDelete(bufferId: number, start: number, end: number): void {
  const ranges = specialBlockRangesByBuffer.get(bufferId);
  if (!ranges) return;
  const removed = end - start;
  const map = (x: number) => (x <= start ? x : x >= end ? x - removed : start);
  specialBlockRangesByBuffer.set(
    bufferId,
    ranges.map((r) => ({ ...r, start: map(r.start), end: map(r.end) })).filter((r) => r.end > r.start),
  );
}
/** Buffers whose last edit came with positions (`after_insert`/`after_delete`). */
const shiftedByEdit = new Set<number>();

editor.on("after_insert", (data) => {
  shiftRangesForInsert(data.buffer_id, data.position, utf8Length(data.text));
  dialectOf(data.buffer_id).documents?.shift(data.buffer_id, data.position, 0, utf8Length(data.text));
  shiftedByEdit.add(data.buffer_id);
  if (inPictureBlock(data.buffer_id, data.position)) pictureEditArmed.add(data.buffer_id);
  if (!isComposingInAnySplit(data.buffer_id)) return;
  resetEditedTableWidths(data.buffer_id, data.affected_start, data.affected_end);
  // Typed backticks can open or close a block; anything else can only stop an
  // already-delimiter-shaped line from being one, which the batch will see.
  if (touchesFenceChars(data.text, data.buffer_id)) {
    editor.refreshLines(data.buffer_id);
    // A fence flip changes whether the `#` lines under it are headings, for
    // the whole document — including the parts this batch cannot see.
    void prescanHeadingMarkers(data.buffer_id);
  } else fenceEditArmed.add(data.buffer_id);
});
editor.on("after_delete", (data) => {
  shiftRangesForDelete(data.buffer_id, data.start, data.end);
  dialectOf(data.buffer_id).documents?.shift(data.buffer_id, data.start, data.end - data.start, 0);
  shiftedByEdit.add(data.buffer_id);
  if (inPictureBlock(data.buffer_id, data.start)) pictureEditArmed.add(data.buffer_id);
  if (!isComposingInAnySplit(data.buffer_id)) return;
  resetEditedTableWidths(data.buffer_id, data.affected_start, data.affected_start);
  // Deleted backticks are checked here, not in the batch: the text that is gone
  // appears in no later `lines_changed` payload.
  if (touchesFenceChars(data.deleted_text, data.buffer_id)) {
    editor.refreshLines(data.buffer_id);
    void prescanHeadingMarkers(data.buffer_id);
  } else fenceEditArmed.add(data.buffer_id);
});

// `buffer_modified` carries no positions, and for a bulk edit (multi-cursor
// typing, a replace-all, their undo) no `after_insert`/`after_delete` came
// before it, so the ranges cannot be moved: they are dropped, and a redraw
// finds them again.
editor.on("buffer_modified", (data) => {
  void dialectOf(data.buffer_id).documents?.afterEdit(data.buffer_id);
  void trustNotice.afterEdit(data.buffer_id);
  if (shiftedByEdit.delete(data.buffer_id)) return;
  if (!specialBlockRangesByBuffer.has(data.buffer_id)) return;
  specialBlockRangesByBuffer.delete(data.buffer_id);
  if (isComposingInAnySplit(data.buffer_id)) editor.refreshLines(data.buffer_id);
});

// Cursor movement: refresh lines only when crossing into or out of a special block
// (Mermaid diagram with virtual lines or display math with virtual border lines).
editor.on("cursor_moved", (data) => {
  if (!isComposingInAnySplit(data.buffer_id)) return;
  const ranges = specialBlockRangesByBuffer.get(data.buffer_id);
  if (!ranges || ranges.length === 0) return;
  // A picture that shows what the cursors are on is drawn again as they
  // move in its block, from either pane.
  const touches = (r: BlockRange, at: number) => at >= r.start && at < r.end;
  if (ranges.some((r) => r.follows && (touches(r, data.old_position) || touches(r, data.new_position)))) {
    editor.refreshLines(data.buffer_id);
    return;
  }
  // A cursor in a pane showing the source (dual mode's other side) does not
  // change what the compose pane draws otherwise (see `composeCursor`).
  if (composeCursor(data.buffer_id) === null) return;
  const oldIdx = ranges.findIndex((r) => data.old_position >= r.start && data.old_position < r.end);
  const newIdx = ranges.findIndex((r) => data.new_position >= r.start && data.new_position < r.end);
  if (oldIdx !== newIdx) {
    editor.refreshLines(data.buffer_id);
  }
});

// The View menu's rows follow the document in focus.
editor.on("buffer_activated", () => updateViewContexts());

// The source pane or the compose pane taking the keyboard shows, or stops
// showing, what the source pane's cursors are on.
editor.on("buffer_activated", (data) => {
  if (!isComposingInAnySplit(data.buffer_id)) return;
  if ((specialBlockRangesByBuffer.get(data.buffer_id) ?? []).some((r) => r.follows)) {
    editor.refreshLines(data.buffer_id);
  }
});

editor.on("buffer_closed", (data) => {
  specialBlockRangesByBuffer.delete(data.buffer_id);
  picturesHidden.delete(data.buffer_id);
  unfollowImages(data.buffer_id);
  for (const d of DIALECTS) d.documents?.forget(data.buffer_id);
  trustNotice.forget(data.buffer_id);
  bufferDialects.delete(data.buffer_id);
  // View state is cleaned up automatically when the buffer is removed from keyed_states
});
editor.on("viewport_changed", (data) => {
  if (!isComposingInAnySplit(data.buffer_id)) return;
  if (data.width === lastViewportWidth) return;
  lastViewportWidth = data.width;

  // Refresh all visible lines: the per-line pass recomputes column widths for
  // the new viewport width (allocatedFor reads the live viewport) and re-emits
  // each row's border frame to match.
  editor.refreshLines(data.buffer_id);
});
editor.on("prompt_confirmed", (args) => {
  if (args.prompt_type !== "markdown-compose-width") return;

  const input = args.input.trim();
  if (input.toLowerCase() === "none") {
    config.composeWidth = null;
    editor.setStatus(editor.t("status.width_none"));

    const bufferId = editor.getActiveBufferId();
    if (isComposing(bufferId)) {
      editor.setLayoutHints(bufferId, null, {});
      editor.refreshLines(bufferId);
    }
    return;
  }

  const width = parseInt(input, 10);
  if (!isNaN(width) && width > 20 && width < 300) {
    config.composeWidth = width;
    editor.setStatus(editor.t("status.width_set", { width: String(width) }));

    // Re-process active buffer if in compose mode
    const bufferId = editor.getActiveBufferId();
    if (isComposing(bufferId)) {
      editor.setLayoutHints(bufferId, null, { composeWidth: config.composeWidth ?? undefined });
      editor.refreshLines(bufferId);  // Trigger soft break recomputation
    }
  } else {
    editor.setStatus(editor.t("status.invalid_width"));
  }
});
editor.on("buffer_activated", (data) => {
  const bufferId = data.buffer_id;
  // Dual mode set its panels up itself; what this reads is the pane holding
  // the dual-mode tab, not the panel in focus.
  if (dualHere(bufferId)) return;

  const info = editor.getBufferInfo(bufferId);
  if (!info || !isComposableFile(info.path)) return;

  if (info.view_mode === "compose") {
    // Restore config.composeWidth from the persisted session value
    // before enabling compose mode, so enableMarkdownCompose uses
    // the correct width (same path as a fresh toggle).
    if (info.compose_width != null) {
      config.composeWidth = info.compose_width;
    }
    enableMarkdownCompose(bufferId);
  } else if (getGlobalComposeEnabled()) {
    // Global compose/preview mode is active — auto-enable for newly opened
    // markdown buffers that aren't already in compose mode.
    enableMarkdownCompose(bufferId);
  }
});

// Set compose width command - starts interactive prompt
function markdownSetComposeWidth() : void {
  const active = activeComposeWidth();
  const currentValue = active === null ? "None" : String(active);
  editor.startPromptWithInitial(editor.t("prompt.compose_width"), "markdown-compose-width", currentValue);
  editor.setPromptInputSync(true);
  editor.setPromptSuggestions([
    { id: "None", text: "None", description: editor.t("suggestion.none") },
    { id: "120", text: "120", description: editor.t("suggestion.default") },
  ]);
}
registerHandler("markdownSetComposeWidth", markdownSetComposeWidth);

// Handle compose width prompt confirmation



// =============================================================================
// Export: the document as a page of HTML, or as a PDF
// =============================================================================
//
// The page is the document read as Markdown (`markdown_compose/export.ts`),
// its drawn blocks drawn by the tools the compose view draws them with: a
// LaTeX formula, a TikZ picture, Typst, LilyPond and ABC music as the
// pictures those tools make, put in the page as `data:` URLs, so the one file
// is the whole export; a Mermaid diagram as the text termaid prints. Display
// and inline math are drawn by the first picture tool of `latex`, then by the
// `math` tools. The Export dialog (`markdown_compose/export_dialog.ts`) asks
// what to make and where: the page is light, its pictures in ink on paper,
// or in the editor theme's colors. As in
// the compose view, no tool runs until the folder is trusted: an untrusted
// document's blocks are exported as written.
//
// A PDF, and the dialog's preview of either format, is the editor's own
// typesetting (`markdown_compose/typeset/`): the same blocks laid out here,
// in the same five designs, and shaped and written by the editor
// (`typesetMeasure`, `typesetRender`), so no program is needed. The fonts
// are the computer's and those Fresh downloaded for the designs
// (`markdown_compose/font_download.ts`).

/** The colors an exported drawing is made in on a light page: ink on paper. */
const EXPORT_COLORS: InkColors = { fg: "000000", bg: "FFFFFF", mark: "000000" };
/** The columns a text tool's drawing may take in an export (`{width}`). */
const EXPORT_WIDTH = 80;
/** Drawings made at once in an export. */
const EXPORT_PARALLEL = 3;
/** A picture's size on the page, in CSS pixels per inch it was drawn at:
 * TeX's 10pt text as big as the page's 16px. */
const EXPORT_CSS_PER_INCH = 96 * 1.2;
/** The resolution a picture that doesn't say is taken to be drawn at. */
const EXPORT_DEFAULT_DPI = 250;
editor.defineConfigString("export_css", {
  default: "",
  description:
    "A CSS file of your own, added after an exported HTML page's style: only what you change, " +
    "e.g. a typeface or the headings' color. A relative path is from the document's folder. " +
    "A PDF is set in the style's own design.",
});

/** The name the setting `export_css` gives, or "". */
function exportCssName(): string {
  const cfg = settingMap(editor.getPluginConfig()) as Record<string, unknown>;
  return typeof cfg.export_css === "string" ? cfg.export_css.trim() : "";
}

/** The user's own sheet (`export_css`), or undefined. */
async function exportCss(bufferId: number): Promise<string | undefined> {
  const name = exportCssName();
  if (name === "") return undefined;
  const doc = editor.getBufferPath(bufferId);
  const path = editor.pathIsAbsolute(name) ? name : editor.pathJoin(doc ? editor.pathDirname(doc) : editor.getCwd(), name);
  return (await editor.readFileAsync(path)) ?? undefined;
}

/** The tools that draw `lang` in an export, in order: as `toolsFor`, but a
 * page has pixels whatever the terminal draws, and only a picture or text
 * goes in it. */
function exportTools(lang: string): NamedTool[] {
  const { tools, languages } = toolTable();
  const out: NamedTool[] = [];
  for (const name of languages.get(lang.toLowerCase()) ?? []) {
    const tool = tools.get(name);
    if (!tool || (tool.output !== "png" && tool.output !== "text")) continue;
    if (!tool.requires.every((c) => c === "pixels" || CAPABILITIES[c]?.() === true)) continue;
    out.push({ name, tool });
  }
  return out;
}

/** The tools that draw a formula in an export, each with the language it
 * draws it as: the picture tools of `latex`, then the `math` tools. */
function exportMathTools(): Array<{ t: NamedTool; lang: string }> {
  const seen = new Set<string>();
  const out: Array<{ t: NamedTool; lang: string }> = [];
  for (const t of exportTools("latex")) {
    if (t.tool.output === "png" && !seen.has(t.name)) out.push({ t, lang: "latex" }), seen.add(t.name);
  }
  for (const t of exportTools("math")) if (!seen.has(t.name)) out.push({ t, lang: "math" }), seen.add(t.name);
  return out;
}

/** The resolution a tool draws its pictures at, read from its arguments
 * (`-r 270`, `--ppi 250`, `-dresolution=230`), or null. */
function toolDpi(tool: Tool): number | null {
  const args = [...tool.args, ...(tool.then ? [tool.then.command, ...tool.then.args] : [])];
  for (let i = 0; i < args.length; i++) {
    const joined = /^-+(?:d?resolution|ppi|density|r)=(\d+(?:\.\d+)?)$/i.exec(args[i]);
    if (joined) return Number(joined[1]);
    if (/^-+(?:resolution|ppi|density|r)$/i.test(args[i]) && /^\d+(?:\.\d+)?$/.test(args[i + 1] ?? "")) {
      return Number(args[i + 1]);
    }
  }
  return null;
}

/** A drawing for the page: what the first of the request's tools that
 * draws it makes, or null when none does. */
async function exportDrawing(doc: number, req: DrawRequest, ink: InkColors): Promise<Drawing | null> {
  const tools = req.lang === "math" ? exportMathTools() : exportTools(req.lang).map((t) => ({ t, lang: req.lang }));
  for (const { t, lang } of tools) {
    try {
      if (t.tool.output === "png") {
        // A formula in a line of text, in a TeX template that sets it
        // displayed: set as it would be in the line.
        const tex = req.inline && (t.tool.template ?? "").includes("\\documentclass");
        const source = tex ? `\\textstyle ${req.source}` : req.source;
        const toolText = toolInput(t.tool, lang, source, EXPORT_WIDTH, [], ink);
        const data = await drawPng(
          lang, t, toolText, EXPORT_WIDTH, ink,
          async (out) => await editor.readFileBase64Async(editor.localPath(out)),
        );
        const info = data ? pngInfo(data) : null;
        if (!data || !info) continue;
        const scale = EXPORT_CSS_PER_INCH / (info.dpi ?? toolDpi(t.tool) ?? EXPORT_DEFAULT_DPI);
        return { kind: "picture", src: `data:image/png;base64,${data}`, width: info.width * scale, height: info.height * scale };
      }
      const input = toolInput(t.tool, lang, req.source, EXPORT_WIDTH, [], ink);
      const rows = await runExternal(doc, lang, t, input, EXPORT_WIDTH, ink);
      if (rows) {
        return { kind: "text", text: rows.map((r) => r.text.trimEnd()).join("\n"), title: `${req.lang} · ${commandName(t.tool.command)}` };
      }
    } catch (e) {
      if (e instanceof ToolNotRun) noteNotRun(doc, lang, e.command, e.message);
      editor.debug(`markdown_compose: export: ${t.name} drew no ${req.lang}: ${String(e)}`);
    }
  }
  return null;
}

const EXPORT_IMAGE_TYPES: Record<string, string> = {
  png: "image/png", jpg: "image/jpeg", jpeg: "image/jpeg", gif: "image/gif", webp: "image/webp",
  bmp: "image/bmp", svg: "image/svg+xml", avif: "image/avif",
};

/** An image the document shows, as a `data:` URL, or null for one that
 * isn't a local image file (a web address, a missing file). */
async function exportImage(bufferId: number, src: string): Promise<string | null> {
  let path = imageSourcePath(src);
  if (path === null) return null;
  const type = EXPORT_IMAGE_TYPES[editor.pathExtname(path).toLowerCase().replace(/^\./, "")];
  if (!type) return null;
  if (!editor.pathIsAbsolute(path)) {
    const doc = editor.getBufferPath(bufferId);
    path = editor.pathJoin(doc ? editor.pathDirname(doc) : editor.getCwd(), path);
  }
  const data = await editor.readFileBase64Async(path);
  return data ? `data:${type};base64,${data}` : null;
}

/** Runs `run` on each of `items`, `width` at a time. */
async function eachAtOnce<T>(items: T[], width: number, run: (item: T) => Promise<void>): Promise<void> {
  let next = 0;
  const worker = async () => {
    while (next < items.length) await run(items[next++]);
  };
  await Promise.all(Array.from({ length: Math.min(width, items.length) }, worker));
}

/** Whether a program would draw `lang` (`"math"`: a formula) in an export
 * of a trusted document. */
function exportDrawable(lang: string): boolean {
  return lang === "math" ? exportMathTools().length > 0 : exportTools(lang).length > 0;
}

/** The drawings an export of `blocks` would have a program make. */
function exportWanted(blocks: ReturnType<typeof parseMarkdown>): DrawRequest[] {
  return drawRequests(blocks, exportDrawable).filter((r) => exportDrawable(r.lang));
}

/** Drawings made for exports and their previews, by request and colors:
 * a preview's are the export's, and choices that don't change a drawing
 * don't draw it again. */
const exportDrawings = new Map<string, Promise<Drawing | null>>();
const EXPORT_DRAWINGS_LIMIT = 300;

function cachedExportDrawing(doc: number, req: DrawRequest, ink: InkColors): Promise<Drawing | null> {
  const key = `${req.key}\u0001${ink.fg}${ink.bg}${ink.mark}`;
  let drawn = exportDrawings.get(key);
  if (!drawn) {
    if (exportDrawings.size >= EXPORT_DRAWINGS_LIMIT) exportDrawings.clear();
    drawn = exportDrawing(doc, req, ink);
    exportDrawings.set(key, drawn);
  }
  return drawn;
}

/** Forget the drawings that failed, so a program installed since is tried. */
function forgetFailedExportDrawings(): void {
  for (const [key, drawn] of [...exportDrawings]) {
    void drawn.then((d) => {
      if (d === null && exportDrawings.get(key) === drawn) exportDrawings.delete(key);
    });
  }
}

editor.on("config_changed", () => exportDrawings.clear());

/** The page `options` make of `bufferId`'s document: its blocks and how
 * to set them (as HTML, `renderHtml`, or typeset, `typesetPdf`), and how
 * many of its blocks are shown as written for want of a drawing (a formula
 * set as text is not). `allImages`: put every image in it
 * (a preview, read from a folder of its own, has no other way to show them).
 * `progress` hears of each drawing made. */
async function buildPage(
  bufferId: number, options: ExportOptions, allImages: boolean,
  progress?: (done: number, total: number) => void,
): Promise<{ blocks: Block[]; page: PageOptions; asWritten: number }> {
  const theme = options.colors === "theme";
  const ink: InkColors = theme ? themeColors() : EXPORT_COLORS;
  // A file that isn't Markdown is exported as a listing: its text as
  // written, under its name.
  const listing = isMarkdownBuffer(bufferId) ? null : await listingOf(bufferId, ink.bg, !theme);
  const text = listing ? "" : await editor.getBufferText(bufferId);
  const meta: FrontMatter = listing ? { title: listing.title, subtitle: listing.subtitle } : frontMatter(text);
  // Which way the page reads (a Hebrew or Arabic document right to left, or
  // the way the file is set to in the editor), and the language a justified page hyphenates and quotes by: the document's, or
  // else the editor's when it is written in the document's script. A
  // listing is code: left to right.
  const fileDir = editor.getBufferInfo(bufferId)?.paragraph_direction ?? "auto";
  const order = listing
    ? { dir: "ltr" as const, joined: false, lang: undefined }
    : readingOrder(text, meta, editor.getCurrentLocale(), fileDir);
  // Straight quotes are set as the language's quotation marks.
  const blocks: Block[] = listing ? [listing.block] : parseMarkdown(text, order.lang ?? "");
  const wanted = exportWanted(blocks);
  const requests = options.draw && toolsMayRun(bufferId) ? wanted : [];
  const drawings = new Map<string, Drawing>();
  let done = 0;
  progress?.(0, requests.length);
  await eachAtOnce(requests, EXPORT_PARALLEL, async (r) => {
    const d = await cachedExportDrawing(bufferId, r, ink);
    if (d) drawings.set(r.key, d);
    progress?.(++done, requests.length);
  });
  const images = new Map<string, string>();
  if (options.embedImages || allImages) {
    for (const src of imageSources(blocks, !allImages)) {
      const url = await exportImage(bufferId, src);
      if (url) images.set(src, url);
    }
  }
  const docPath = editor.getBufferPath(bufferId);
  const h1 = blocks.find((b) => b.t === "heading" && b.level === 1);
  const title = h1 && h1.t === "heading"
    ? plainText(h1.c)
    : docPath ? editor.pathBasename(docPath).replace(/\.[^.]*$/, "") : "document";
  // The terminal style's headings in the compose view's colors, by level.
  const headings = ["keyword", "function", "type", "type", "constant", "constant"]
    .map((k) => themeColorHex("syntax", k, ink.fg));
  const page: PageOptions = {
    // A Markdown file's front matter is the page's metadata: its title
    // names the page (the PDF's title, the running head, the tab), its
    // author is the PDF's. It is drawn as a title block only when asked
    // (Pandoc's and Jekyll's way); every `#` is a heading, the first too.
    title: meta.title ?? title, drawings, images, meta: listing || options.titleBlock ? meta : undefined, author: meta.author,
    lang: order.lang, dir: order.dir, joined: order.joined,
    // Set to one way, the file reads that way throughout, as the editor
    // shows it: not each paragraph by its own words.
    fixedDir: !listing && fileDir === order.dir,
    extraCss: await exportCss(bufferId),
    colors: theme ? { fg: ink.fg, bg: ink.bg, link: ink.mark, headings } : undefined,
    style: options.style,
    fonts: { text: options.textFont, code: options.codeFont, size: options.fontSize },
    columns: activeComposeWidth() ?? FALLBACK_PAGE_WIDTH,
  };
  return { blocks, page, asWritten: leftAsWritten(wanted, (key) => drawings.has(key)) };
}

/** Past this many bytes a listing is exported without its syntax's colors
 * (working them out for the whole file would hold the editor up). */
const LISTING_COLOR_LIMIT = 2 * 1024 * 1024;

/** A buffer that isn't Markdown as a listing, with its title and subtitle:
 * a program's source in its syntax's colors under line numbers, plain text
 * as written, or a terminal's scrollback and screen in its colors. Colors
 * are made to read on the page's background `bg`: a dark theme's on a
 * `light` page, and a terminal's on any. */
async function listingOf(bufferId: number, bg: string, light: boolean): Promise<{ block: Listing; title: string; subtitle?: string }> {
  const info = editor.getBufferInfo(bufferId);
  const path = editor.getBufferPath(bufferId);
  const paper = light ? bg : null;
  const hex = (c: [number, number, number]) => c.map((v) => v.toString(16).padStart(2, "0")).join("").toUpperCase();
  if (info?.is_terminal) {
    const { text, palette } = await terminalText(bufferId);
    const { source, spans } = ansiListing(text, palette?.map(hex));
    const read = spans.map((x) => (x.color ? { ...x, color: readableOn(x.color, bg) } : x));
    const named = terminalExportName(info.name);
    return { block: { t: "listing", source, spans: read, numbered: false }, title: named.title, subtitle: named.subtitle };
  }
  const source = await editor.getBufferText(bufferId);
  const name = path ? editor.pathBasename(path) : info?.name || "document";
  const where = path ? editor.pathDirname(path) : undefined;
  const lang = info?.language ?? "";
  // Plain text and logs are read as written; a program's lines are counted.
  const code = !/^(?:|text|plaintext|plain_text|log)$/i.test(lang);
  let spans: ListingSpan[] = [];
  if (code && utf8Length(source) <= LISTING_COLOR_LIMIT) {
    const found = await editor.getHighlights(bufferId, 0, utf8Length(source));
    spans = spansFromBytes(source, found.map((h) => ({
      start: h.start, end: h.end, bold: h.bold, italic: h.italic,
      color: paper ? readableOn(hex(h.color), paper) : hex(h.color),
    })));
  }
  return { block: { t: "listing", source, spans, numbered: code }, title: name, subtitle: where };
}

/** A terminal's text: the lines that scrolled off it (its backing file),
 * then its screen, its blank rows at the foot left out; all in their
 * colors, and what the 16 they name look like in it. */
async function terminalText(bufferId: number): Promise<{ text: string; palette?: [number, number, number][] }> {
  const screen = (await editor.getTerminalScreens()).find((t) => t.bufferId === bufferId);
  const plain = screen?.lines ?? [];
  const palette = screen?.palette;
  const rows = screen && screen.styled.length === plain.length ? [...screen.styled] : [...plain];
  while (rows.length > 0 && ansiListing(rows[rows.length - 1]).source.trim() === "") rows.pop();
  const file = screen?.file ? await editor.readFileAsync(screen.file) : null;
  const lines = (file ?? "").split("\n");
  const blank = (l: string) => ansiListing(l).source.trim() === "";
  while (lines.length > 0 && blank(lines[lines.length - 1])) lines.pop();
  // The file can end with the screen already, in its colors (scroll-back
  // shows it from there, and a checkpoint leaves it there), its rows broken
  // where the terminal wrapped them: then the file is the whole of it.
  const flat = (ls: string[]) => ls.map((l) => ansiListing(l).source).join("").replace(/\s+/g, "");
  const shown = flat(rows);
  for (let k = Math.max(0, lines.length - 4 * rows.length - 60); shown !== "" && k < lines.length; k++) {
    if (flat(lines.slice(k)) === shown) return { text: lines.join("\n"), palette };
  }
  return { text: [...lines, ...rows].join("\n"), palette };
}

/** Whether `bufferId` holds a Markdown document (else it is exported as a
 * listing). */
function isMarkdownBuffer(bufferId: number): boolean {
  const path = editor.getBufferPath(bufferId);
  const language = (editor.getBufferInfo(bufferId) as { language?: string } | null)?.language;
  return (path !== "" && path !== null && MARKDOWN.matches(path.toLowerCase())) || language === "markdown";
}


// -----------------------------------------------------------------------------
// The preview: the page, drawn in the Export dialog
// -----------------------------------------------------------------------------
//
// The page's first page is typeset and drawn to a PNG by the editor
// (`typesetPreview`), read as the image viewer reads one, and shown in the
// dialog's picture widget: kitty graphics, sixel or colored half blocks,
// whatever the terminal shows. An HTML page is previewed as its first
// printed page: the same design, set the same way. Each change of the
// dialog's choices draws it again, once they settle; the drawings of the
// document's blocks are made once and kept (`exportDrawings`), so only the
// page is made again.

/** How long the choices must stay put before the preview is drawn again. */
const PREVIEW_SETTLE_MS = 350;
/** The preview page's width in pixels: the least, and per column of room
 * (a terminal's cells are rarely wider), so the page fills the preview's
 * width without being enlarged. */
const PREVIEW_PAGE_PX = 900;
const PREVIEW_PX_PER_COL = 20;
/** Rows the preview's picture may take per column of room: a page as wide
 * as the room is taller than it, and scrolls. */
const PREVIEW_ROWS_PER_COL = 4;

type ExportPreview = {
  /** The document previewed. */
  docBufferId: number;
  /** Counts the requests: an answer to an older one is dropped. */
  gen: number;
  /** The latest drawing's scratch directory. */
  token: string | null;
};
let exportPreview: ExportPreview | null = null;

/** Offers the fonts `page` wants that aren't installed, for download. */
async function offerFonts(pv: ExportPreview, page: PageOptions, current: () => boolean): Promise<void> {
  const installed = await installedFamilies();
  const text = await editor.getBufferText(pv.docBufferId);
  const all = fontsToOffer(page, scriptsOf(text), installed);
  // A design's own faces are known to be there; a font the user named is
  // asked about first, so no download is offered that can't be had.
  const can = canDownloadFonts();
  const found = await Promise.all(all.map((w) => (!can || FONTSOURCE_IDS[w.family] ? "open" : fontOnFontsource(w))));
  if (!current()) return;
  const wanted = all.filter((_, k) => found[k] === "open" || found[k] === "unknown");
  const unavailable = all.filter((_, k) => found[k] === "absent" || found[k] === "closed").map((w) => w.family);
  showExportFonts(all.length === 0 ? null : {
    families: wanted.map((w) => w.family),
    unavailable,
    download: !can || wanted.length === 0 ? null : async (progress) => {
      for (const w of wanted) {
        const failed = await downloadFont(w, (done, total) => {
          progress(editor.t("export.fonts_downloading", { family: w.family, done: String(done), total: String(total) }));
        });
        if (failed !== null) return editor.t("export.fonts_failed", { family: w.family, reason: failed });
      }
      return null;
    },
  });
}

/** Draws `options`' page of the document and shows it in the dialog. */
async function drawPreview(pv: ExportPreview, options: ExportOptions, room: PreviewRoom, gen: number): Promise<void> {
  const current = () => exportPreview === pv && pv.gen === gen;
  if (!(await hasTypesetter())) {
    if (current()) showExportPreview({ message: editor.t("export.no_preview") });
    return;
  }
  const page = await buildPage(pv.docBufferId, options, true, (done, total) => {
    if (current() && total > 0 && done < total) {
      showExportProgress(editor.t("status.export_drawing", { done: String(done), total: String(total) }));
    }
  });
  if (!current()) return;
  void offerFonts(pv, page.page, current);
  const token = await editor.scratchCreateAsync("markdown-export-preview");
  const dir = token ? await editor.scratchPath(token) : null;
  if (!token || !dir) {
    if (token) void editor.scratchDiscardAsync(token);
    return;
  }
  const png = editor.pathJoin(dir, "page.png");
  const px = Math.max(PREVIEW_PAGE_PX, room.cols * PREVIEW_PX_PER_COL);
  const set = await typesetPreview(page.blocks, page.page, png, px);
  if (!current()) {
    void editor.scratchDiscardAsync(token);
    return;
  }
  if ("error" in set) {
    void editor.scratchDiscardAsync(token);
    showExportPreview({ message: editor.t("export.preview_failed", { reason: set.error }) });
    return;
  }
  let picture: Picture;
  try {
    // As wide as the room; as tall as that makes it, which can be taller
    // than the room: the dialog scrolls it.
    picture = await editor.loadImageFile(png, room.cols, room.cols * PREVIEW_ROWS_PER_COL);
  } catch (e) {
    void editor.scratchDiscardAsync(token);
    if (current()) showExportPreview({ message: editor.t("export.preview_failed", { reason: String(e) }) });
    return;
  }
  if (!current()) {
    editor.releaseProgramImage(picture.handle);
    void editor.scratchDiscardAsync(token);
    return;
  }
  if (pv.token) void editor.scratchDiscardAsync(pv.token);
  pv.token = token;
  showExportPreview({ handle: picture.handle, cols: picture.cols, rows: picture.rows, pages: set.pages });
}

/** The dialog's choices changed: the preview drawn again once they settle. */
function schedulePreview(options: ExportOptions, room: PreviewRoom): void {
  const pv = exportPreview;
  if (!pv) return;
  const gen = ++pv.gen;
  void (async () => {
    await editor.delay(PREVIEW_SETTLE_MS);
    if (exportPreview !== pv || pv.gen !== gen) return;
    try {
      await drawPreview(pv, options, room, gen);
    } catch (e) {
      if (exportPreview === pv && pv.gen === gen) {
        showExportPreview({ message: editor.t("export.preview_failed", { reason: String(e) }) });
      }
    }
  })();
}

function endPreview(): void {
  const pv = exportPreview;
  exportPreview = null;
  if (pv?.token) void editor.scratchDiscardAsync(pv.token);
  // The drawings were kept for the dialog and its export: once neither is
  // left, let them go. (The export the dialog closes for starts in this
  // same turn, so it is under way by then; it lets them go when done.)
  void editor.delay(0).then(() => {
    if (!exporting && exportPreview === null) exportDrawings.clear();
  });
}

// -----------------------------------------------------------------------------
// The command
// -----------------------------------------------------------------------------

let exporting = false;

/** "Export…": opens the export dialog on the active buffer, its
 * preview beside it: a Markdown document, or any other text as a
 * listing. */
async function markdownExport(): Promise<void> {
  const bufferId = editor.getActiveBufferId();
  const docPath = editor.getBufferPath(bufferId);
  if (exporting) {
    editor.setStatus(editor.t("status.export_busy"));
    return;
  }
  // A terminal's file is its scrollback, kept with Fresh's own data: its
  // export goes to the working folder, named for the program in its tab.
  const terminal = editor.getBufferInfo(bufferId)?.is_terminal === true;
  const dir = docPath && !terminal ? editor.pathDirname(docPath) : editor.getCwd();
  // A buffer with no file (a scratch buffer) by its tab's name.
  const tab = (editor.getBufferInfo(bufferId)?.name ?? "").replace(/[\\/:*?"<>|\x00-\x1f]/g, "_").trim();
  const name = terminal
    ? terminalExportName(editor.getBufferInfo(bufferId)?.name ?? "").name
    : docPath ? editor.pathBasename(docPath) : tab !== "" ? tab : "document.md";
  const markdown = isMarkdownBuffer(bufferId);
  const text = markdown ? await editor.getBufferText(bufferId) : "";
  let stem = editor.pathJoin(dir, markdown ? name.replace(/\.[^.]*$/, "") : name);
  // Terminals running one program share its name: a second export of
  // `bash` is `bash-2`, not over the first.
  if (terminal) stem = await freeStem(stem);
  forgetFailedExportDrawings();
  endPreview();
  exportPreview = { docBufferId: bufferId, gen: 0, token: null };
  openExportDialog({
    name,
    stem,
    dir,
    trusted: toolsMayRun(bufferId),
    hasDrawn: markdown && exportWanted(parseMarkdown(text)).length > 0,
    listing: !markdown,
    frontMatter: markdown && (() => {
      const m = frontMatter(text);
      return [m.title, m.subtitle, m.author, m.date].some((v) => v);
    })(),
    typesetter: await hasTypesetter(),
    fonts: (mono) => fontFamilies(mono),
    preview: (options, room) => schedulePreview(options, room),
    run: (options) => void exportDocument(bufferId, options),
    closed: () => endPreview(),
  });
}
registerHandler("markdownExport", markdownExport);

/** `stem`, or `stem-2`, `stem-3`…: the first with no export of either
 * format there. */
async function freeStem(stem: string): Promise<string> {
  for (let n = 1; n < 100; n++) {
    const s = n === 1 ? stem : `${stem}-${n}`;
    if (!(await editor.fileExistsAsync(`${s}.html`)) && !(await editor.fileExistsAsync(`${s}.pdf`))) return s;
  }
  return stem;
}

/** The notice an export ends with: where the file went and what to know
 * about it, with Open and Show folder. */
const EXPORT_DONE_POPUP = "markdown-export-done";
let exportedLast: { bufferId: number; path: string } | null = null;

/** Opens `path` (a file or a folder) in the program the system opens it
 * with: null once it has, else why not. */
async function openExported(path: string): Promise<string | null> {
  const opened = await editor.openInSystemApp(editor.windowPath(editor.activeWindow(), path));
  return opened.kind === "failed" ? opened.error : null;
}

editor.on("action_popup_result", (data) => {
  if (data.popup_id !== EXPORT_DONE_POPUP || !exportedLast) return;
  const target = data.action_id === "open" ? exportedLast.path
    : data.action_id === "folder" ? editor.pathDirname(exportedLast.path) : null;
  if (target === null) return;
  void openExported(target).then((failed) => {
    if (failed !== null) editor.setStatus(editor.t("export_done.open_failed", { reason: failed }));
  });
});

/** Exports `bufferId`'s document as `options` say. */
async function exportDocument(bufferId: number, options: ExportOptions): Promise<void> {
  if (exporting) {
    editor.setStatus(editor.t("status.export_busy"));
    return;
  }
  const out = options.path;
  const dir = editor.pathDirname(out);
  exporting = true;
  try {
    // What the notice says it did: put a file in place of one, or made
    // the folder for it.
    const replaced = await editor.fileExistsAsync(out);
    const madeFolder = dir !== "" && !(await editor.fileExistsAsync(dir));
    // A PDF's pages, once it is written.
    let pages: number | null = null;
    // A PDF has its pictures in it whatever the choice.
    const page = await buildPage(bufferId, options, options.format === "pdf", (done, total) => {
      if (total > 0) editor.setStatus(editor.t("status.export_drawing", { done: String(done), total: String(total) }));
    });
    if (options.format === "html") {
      // The page links to its fonts' stylesheets on Fontsource's CDN.
      const links = fontLinks(page.page, scriptsOf(await editor.getBufferText(bufferId)));
      const html = renderHtml(page.blocks, { ...page.page, fontLinks: links });
      if (!(await editor.replaceFileAsync(out, html))) {
        editor.setStatus(editor.t("status.export_failed", { reason: `cannot write ${out}` }));
        return;
      }
    } else {
      editor.setStatus(editor.t("status.export_printing"));
      const set = await typesetPdf(page.blocks, page.page, out);
      if ("error" in set) {
        editor.setStatus(editor.t("status.export_failed", { reason: set.error }));
        return;
      }
      pages = set.pages;
    }
    const notes: string[] = [editor.t("export_done.where", { dir })];
    if (pages !== null) notes.push(editor.t("export_done.pages", { count: pages.toLocaleString() }));
    if (replaced) notes.push(editor.t("export_done.replaced"));
    if (madeFolder) notes.push(editor.t("export_done.made_folder"));
    // A PDF is set in the fonts this computer has; a page names its own,
    // which the reader's browser fetches.
    if (options.format === "pdf") {
      const missing = fontsToOffer(page.page, scriptsOf(await editor.getBufferText(bufferId)), await installedFamilies());
      if (missing.length > 0) notes.push(editor.t("export_done.fonts", { names: missing.map((w) => w.family).join(", ") }));
    }
    const asWritten = page.asWritten;
    if (asWritten > 0 && options.draw) {
      notes.push(toolsMayRun(bufferId)
        ? editor.t("export_done.as_written", { count: String(asWritten) })
        : editor.t("export_done.untrusted"));
    }
    if (options.open) {
      const opened = await openExported(out);
      if (opened !== null) notes.push(editor.t("export_done.open_failed", { reason: opened }));
    }
    const title = editor.t("export_done.title", { name: editor.pathBasename(out) });
    editor.setStatus(title);
    exportedLast = { bufferId, path: out };
    editor.showActionPopup({
      id: EXPORT_DONE_POPUP,
      title,
      message: notes.join("\n"),
      actions: [
        { id: "open", label: editor.t("export_done.open") },
        { id: "folder", label: editor.t("export_done.show_folder") },
        { id: "dismiss", label: editor.t("export_done.close") },
      ],
      buffer_id: bufferId,
      focus: false,
    });
  } catch (e) {
    editor.setStatus(editor.t("status.export_failed", { reason: String(e) }));
  } finally {
    exporting = false;
    if (exportPreview === null) exportDrawings.clear();
  }
}

registerExportDialog();

// Register commands
editor.registerCommand(
  "%cmd.toggle_compose_all",
  "%cmd.toggle_compose_all_desc",
  "markdownToggleComposeAll",
  null
);

editor.registerCommand(
  "%cmd.set_compose_width",
  "%cmd.set_compose_width_desc",
  "markdownSetComposeWidth",
  null
);

editor.registerCommand(
  "%cmd.mode_source",
  "%cmd.mode_source_desc",
  "markdownModeSource",
  null
);

editor.registerCommand(
  "%cmd.mode_rendered",
  "%cmd.mode_rendered_desc",
  "markdownModeRendered",
  null
);

editor.registerCommand(
  "%cmd.mode_dual",
  "%cmd.mode_dual_desc",
  "markdownModeDual",
  null
);

editor.registerCommand(
  "%cmd.cycle_mode",
  "%cmd.cycle_mode_desc",
  "markdownCycleMode",
  null
);

editor.registerCommand(
  "%cmd.toggle_pictures",
  "%cmd.toggle_pictures_desc",
  "markdownTogglePictures",
  null
);

editor.registerCommand(
  "%cmd.install_help",
  "%cmd.install_help_desc",
  "markdownInstallHelp",
  null
);

editor.registerCommand(
  "%cmd.export",
  "%cmd.export_desc",
  "markdownExport",
  null
);

// View ▸ the document's views, after the line-wrap toggle: enabled in a
// Markdown document, the view it is in checked. Choosing the checked one
// goes back to the source, as its command does. Each row follows the one
// before it, so they keep this order. The contexts are set first: a row's
// keys are the plugin's own once it has set them.
updateViewContexts();
{
  let after = "toggle_line_wrap";
  for (const [mode, action] of [
    ["source", "markdownModeSource"], ["rendered", "markdownModeRendered"], ["dual", "markdownModeDual"],
  ] as Array<[ViewMode, string]>) {
    editor.addMenuItem({
      menu: "View",
      label: editor.t(`cmd.mode_${mode}`),
      action,
      when: DOCUMENT_CONTEXT,
      checkbox: VIEW_CONTEXTS[mode],
      after,
    });
    after = action;
  }
}

// File ▸ Export…, under Reload with Encoding: a row any buffer has (one
// that isn't Markdown goes out as a listing: a program's source, text, a
// terminal). The anchor is the neighbouring row's action, so the placement
// holds in every locale.
editor.addMenuItem({
  menu: "File",
  label: editor.t("menu.export"),
  action: "markdownExport",
  when: "has_buffer",
  after: "reload_with_encoding",
});

// Initialization
editor.debug("Markdown Compose plugin loaded");
