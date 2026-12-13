/// <reference path="./lib/fresh.d.ts" />
// Markdown Compose Mode Plugin
// Provides compose mode for Markdown documents with:
// - Soft wrapping at a configurable width
// - Hanging indents for lists and block quotes
// - Centered margins
//
// Syntax highlighting is handled by the TextMate grammar (built-in to the editor)
// This plugin only adds the compose mode layout features.
import { wrapToWidth } from "./lib/text.ts";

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

type LineInfoLike = {
  line_number: number;
  byte_start: number;
  byte_end: number;
  content: string;
  region?: RegionLine;
  table?: TableLine;
  block?: BlockLine;
};

// Where a line sits in a block the grammar keeps open over several lines: a
// Typst formula (`math`) or a call whose arguments run on (`code`). The
// editor's answer, like `region`, and absent both outside one and when the
// state is unknown.
type BlockLine = { kind: "math" | "code"; role: RegionLine };

// Where a line sits in a table, as the highlighting engine classifies it from
// the Markdown grammar's own `meta.table` scope while parsing.
//
// This is the same trick `region` is (see below), one step generalized, and it
// exists for the half of the table frame that has always been guesswork.
// "Is this line a table row" is decided from the line alone — that part was
// never the problem. What is NOT line-local is which *edge* of the frame a row
// carries: the `┌─┬─┐` goes above the header and the `└─┴─┘` below the last
// row, and both of those are facts about the line's *neighbours*. A
// `lines_changed` batch holds only the lines a scroll or an edit touched, so
// when the neighbour was off-screen the plugin had to guess, and guessed
// conservatively: a table scrolled past its top drew a `├─┼─┤` where its `┌─┬─┐`
// belonged, and kept it even after scrolling back, because by then the line
// above was no longer in a batch either.
//
// The engine has the answer for free — it already tracks where the table's
// scope opens and closes while parsing — so it now says so per line, alongside
// coordinates the plugin already trusts. Nothing is stored, so nothing goes
// stale.
//
// Unlike `region`, absence here is *recoverable*: the batch-local rules below
// still work, just conservatively. So absence falls back to them rather than
// dropping the frame — which matters, because the grammar scopes fewer things
// as tables than this plugin renders as tables (a table inside a blockquote,
// for one), and a buffer too large to resolve would otherwise lose every frame.
type TableRole = "header" | "delimiter" | "row";
type TableLine = { role: TableRole; first_row: boolean; last: boolean };

// =============================================================================
// Fenced code blocks: framed from the editor's own region classification
// =============================================================================
//
// A code block gets the same treatment a table does — its delimiters concealed
// into a box-drawing frame, its body left to the syntax highlighter (embedded
// fence highlighting has worked since issue #2689, so the body already renders
// in the fence's own language).
//
// The one thing that is NOT like a table: "is this line a table row" is decided
// from that line alone, but "is this line inside a fence" is not. A bare ```
// opens or closes depending on every fence above it, `lines_changed` batches
// carry only the lines an edit or scroll touched, and the plugin cannot read
// the buffer above its batch synchronously (`getBufferText` is a Promise, and
// the decoration pass has to emit its clear+add in one command batch).
//
// Deriving it plugin-side is therefore not possible correctly: any batch-local
// rule frames a block whose opening fence happens to be visible and gives up on
// one that isn't, so the frame appears and disappears with scroll position.
// Nor can it be memoised — the table width memo is safe *because* it carries
// only numbers, where staleness costs a column width for one frame; a memo of
// fence extents would carry structure, and staleness there means framing the
// wrong lines.
//
// So the editor answers it. `line.region` on the `lines_changed` payload is the
// classification the highlighting engine already makes per line while parsing
// (`open` / `body` / `close`, absent outside a region) — the same source of
// truth that colours the block's contents, so the frame can never disagree with
// the highlighting. It arrives with the batch, alongside coordinates the plugin
// already trusts, so there is nothing to store and nothing to go stale.
//
// `region` is absent both for ordinary lines and when the editor could not
// resolve the state (a >1MiB buffer whose viewport has no parse checkpoint
// before it yet). Absence therefore means *unknown*, and an unknown fence line
// is left rendering literally — the same conservative choice the table frame
// makes when a neighbouring row is off-screen.
type RegionLine = "open" | "body" | "close";

/** Whether a line is inside a fenced code block (delimiters included). */
function isCodeRegion(region: RegionLine | undefined): boolean {
  return region !== undefined;
}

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

/** A block quote's marker run: where it starts and ends in the line, and the
 * run as drawn (bars for markers, blanks for the rest). */
type QuoteRun = { runStart: number; runEnd: number; rendered: string };

interface Dialect {
  /** The language's name, as its renderer languages and messages call it. */
  name: string;
  /** Whether a file at `path` is written in this dialect. */
  matches(path: string): boolean;
  /** A heading line: `[indent, markerLen, level]`, `markerLen` covering the
   * marker and the blanks after it. */
  heading(text: string): [number, number, number] | null;
  /** A heading's level from raw text (0 for none), for the scrollbar marks. */
  headingLevel(text: string): number;
  /** How many math delimiters a line of raw text holds, for a scan of the
   * whole text that must skip formulas running over several lines (a
   * Typst `$ … $`, where a line can read as a heading); absent where none
   * can hide one. */
  mathDelimiters?(text: string): number;
  /** For the same scan: whether a line of raw text is inside a comment
   * running over several lines, given whether one was open before it, and
   * whether one is open after it; absent where none can hide a heading. */
  blockComment?(text: string, open: boolean): [inside: boolean, openAfter: boolean];
  /** A list item: its marker and indents. */
  listItem(text: string, measure: number): ListLineInfo | null;
  /** A block quote's marker run. */
  quoteRun(text: string): QuoteRun | null;
  /** The inline markup of a line: emphasis, code, links, inline math. */
  inlineSpans(text: string, bufferId: number | null): InlineSpan[];
  /** A thematic break, drawn as a rule across the measure (`trimmed`: the
   * line without its surrounding blanks). */
  isThematicBreak(trimmed: string): boolean;
  /** A line that decorates the one above or stands alone (a setext
   * underline, a rule): it never flows into a paragraph. */
  isRuleLine(text: string): boolean;
  /** An image on a line of its own: `[alt, target]`. */
  imageLine(trimmed: string): [string, string] | null;
  /** A table row. */
  isTableRow(text: string): boolean;
  /** Whether a line ends in a hard line break, which a reflow keeps. */
  endsWithHardBreak(text: string): boolean;
  /** Each line of a batch: verbatim (`true`), prose (`false`), or unknown
   * (`null`). See `markdownVerbatimStates`. */
  verbatimStates(lines: LineInfoLike[]): Array<boolean | null>;
  /** Display math on one line: its formula, or null. */
  singleLineDisplayMath(trimmed: string): string | null;
  /** The display-math blocks of a batch, as `[opener, closer]` indices. */
  displayMathBlocks(lines: LineInfoLike[]): Array<[number, number]>;
  /** The formula written on a display-math block's delimiter lines
   * themselves: `[after the opener, before the closer]`. */
  displayMathEdges(openTrimmed: string, closeTrimmed: string): [string, string];
  /** Blocks a program draws in their place, beyond fenced code blocks and
   * display math: each as its first and last line's indices in the batch,
   * the `renderer_languages` entry that draws it, and the text the program
   * is given. Only a picture is drawn in their place. */
  drawnBlocks(lines: LineInfoLike[]): Array<{ open: number; close: number; lang: string; source: string }>;
  /** Whether a line is shown exactly as written, its markup not read: code
   * in a language whose markup and code share lines (Typst's `#set …`).
   * `verbatim` is the line's `verbatimStates` entry. */
  asWritten(line: LineInfoLike, verbatim: boolean | null): boolean;
  /** Text a program drawing one of the document's blocks needs from the rest
   * of the document (Typst's definitions), placed in a tool's template as
   * `{prelude}`; empty for none. With `at`, for the block that starts at
   * that byte: also what numbers it as the document does (Typst's figures,
   * equations and headings before it). */
  prelude(bufferId: number, at?: number): string;
  /** The structure of a flow block's head line, for its wrapping. */
  parseBlocks(text: string): ParsedBlock[];
  /** Declare a line's place in the document's structure (`addDocumentLine`),
   * for a client that draws the compose view as a document. */
  declareLine(bufferId: number, line: LineInfoLike, verbatim: boolean | null): void;
}

const MARKDOWN: Dialect = {
  name: "markdown",
  matches: (path) => path.endsWith(".md") || path.endsWith(".markdown"),
  heading: (text) => markdownHeading(text),
  headingLevel: (text) => markdownHeadingLevel(text),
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
  // Two trailing spaces or a trailing backslash: markdown's one line ending
  // that is not read as a space.
  endsWithHardBreak: (text) => /(?:  |\\)$/.test(text),
  verbatimStates: (lines) => markdownVerbatimStates(lines),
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

const TYPST: Dialect = {
  name: "typst",
  matches: (path) => path.endsWith(".typ"),
  heading: (text) => typstHeading(text),
  headingLevel: (text) => typstHeading(text)?.[2] ?? 0,
  mathDelimiters: (text) => typstMathDelimiters(text),
  blockComment: (text, open) => typstBlockComment(text, open),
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
  prelude: (bufferId, at) => {
    const base = typstPreludes.get(bufferId) ?? "";
    const counters = at === undefined ? "" : typstCountersBefore(bufferId, at);
    return base === "" || counters === "" ? base + counters : `${base}\n${counters}`;
  },
  parseBlocks: (text) => typstParseBlocks(text),
  declareLine: (bufferId, line, verbatim) => typstDeclareLine(bufferId, line, verbatim),
};

const DIALECTS: Dialect[] = [MARKDOWN, TYPST];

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
function verbatimStates(lines: LineInfoLike[]): Array<boolean | null> {
  return syntax.verbatimStates(lines);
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
  // Typst's raw blocks open with backticks only: `~~~` is three non-breaking
  // spaces.
  return (d === TYPST ? /^\s*`{3,}/ : /^\s*(?:`{3,}|~{3,})/).test(content);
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

/** Whether `at` is inside a block last drawn as a picture. */
function inPictureBlock(bufferId: number, at: number): boolean {
  return (specialBlockRangesByBuffer.get(bufferId) ?? []).some((r) => r.picture && at >= r.start && at < r.end);
}

/** Whether an edit's text could create or destroy a fence delimiter — or,
 * in Typst, a block of several lines: a call's brackets, a formula's `$`, a
 * comment's `/*`. */
function touchesFenceChars(text: string, bufferId: number): boolean {
  if (dialectOf(bufferId) === TYPST) return /[`$()[\]{}]|\/\*|\*\//.test(text);
  return /[`~$]/.test(text);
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

function getFenceLanguage(lineContent: string): string {
  const match = lineContent.trim().match(/^(`{3,}|~{3,})\s*([a-zA-Z0-9_\-]+)?/);
  return match && match[2] ? match[2].toLowerCase() : "";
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
): { blockIndent: number; blockMeasure: number; rows: ToolRow[] } | null | undefined {
  if (isCodeRegion(region) || looksLikeFence(lineContent)) return undefined;
  const formula = singleLineDisplayMath(lineContent.trim());
  if (formula === null) return undefined;
  const blockIndent = leadingIndent(lineContent);
  const blockMeasure = Math.max(4, measure - blockIndent);
  const rows = externalRows("math", formula, codeInnerWidth(blockMeasure), bufferId);
  return rows === null ? null : { blockIndent, blockMeasure, rows };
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
//   * `kitten-icat`, for `image`: kitty's image tool. It prints kitty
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
// that cannot be started is noted once and not retried this session (the
// status bar says what to install when no other tool draws the language).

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
  /** A check tool that is a language server, kept running, and how it is
   * asked for a document's diagnostics (see "Checks by a language server"). */
  server?: ServerKind;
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
        "Empty: the command runs once per check.",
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
        "{theme_fg} and {theme_bg} are the theme's text and background colors, as six hex digits. " +
        "{prelude} is, in a Typst document, its own definitions (its #let, #set and #show lines, " +
        "but not its imports or what uses them), and empty elsewhere. Empty: the block's text as it is.",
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
    ...(output === "check" && (entry.server === "lsp" || entry.server === "lean") ? { server: entry.server } : {}),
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

/** Whether tools may run on this folder's documents. A block's text is the
 * document's, and a tool can do whatever that text asks of it (Lean's `#eval`
 * runs programs; TeX reads files): so no tool runs until the user has trusted
 * the folder themselves. A folder Fresh trusted by itself, for having no
 * project files, is a folder of documents: exactly where an untrusted one
 * would come from. */
function toolsMayRun(): boolean {
  return editor.workspaceTrustLevel() === "trusted" && editor.workspaceTrustChosen();
}

/** The tools that may draw `lang` here, in order: on its list, defined, with
 * what they require, and none of their commands found missing a moment ago.
 * None until the folder is trusted (`toolsMayRun`). */
function toolsFor(lang: string): NamedTool[] {
  if (!toolsMayRun()) return [];
  return configuredTools(lang);
}

/** `toolsFor`, whether or not the folder is trusted: what would draw `lang`. */
function configuredTools(lang: string): NamedTool[] {
  const { tools, languages } = toolTable();
  const out: NamedTool[] = [];
  for (const name of languages.get(lang.toLowerCase()) ?? []) {
    const tool = tools.get(name);
    if (!tool) continue;
    if (!tool.requires.every((c) => CAPABILITIES[c]?.() === true)) continue;
    if (toolCommands(tool).some((c) => unavailableCommands.has(c))) continue;
    out.push({ name, tool });
  }
  return out;
}

/** The theme's text (`fg`) or background (`bg`) color as six hex digits,
 * for a tool's template: a picture drawn in the theme's colors. A theme
 * color that isn't plain RGB (the terminal's own, say) gives a light gray on
 * dark. */
function themeHex(key: "fg" | "bg"): string {
  const theme = editor.getConfig()?.theme;
  const data = typeof theme === "string" && theme !== ""
    ? (editor.getThemeData(theme) as { editor?: Record<string, unknown> } | null)
    : null;
  const rgb = data?.editor?.[key];
  if (Array.isArray(rgb) && rgb.length >= 3 && rgb.slice(0, 3).every((c) => typeof c === "number")) {
    return (rgb.slice(0, 3) as number[])
      .map((c) => Math.max(0, Math.min(255, Math.round(c))).toString(16).padStart(2, "0"))
      .join("").toUpperCase();
  }
  return key === "fg" ? "D4D4D4" : "1E1E1E";
}

/** The text `tool` is given for a block whose text is `source`: its
 * template filled in, or the text as it is. */
function toolInput(tool: Tool, lang: string, source: string, width: number): string {
  if (tool.template === undefined) return source;
  return fillPlaceholders(tool.template, {
    source, lang, width: String(width), theme_fg: themeHex("fg"), theme_bg: themeHex("bg"),
    prelude: currentPrelude,
  });
}

/** The `{prelude}` of the batch being decorated: what its dialect says a
 * program drawing one of its blocks needs from the rest of the document
 * (`Dialect.prelude`). Set with `syntax`. */
let currentPrelude = "";

/** What a tool's drawing of a block is cached by. */
function toolKey(kind: string, lang: string, t: NamedTool, input: string, width: number): string {
  const steps = toolCommands(t.tool).join("\u0001") + "\u0002" + t.tool.args.join("\u0001") +
    "\u0002" + (t.tool.then?.args.join("\u0001") ?? "");
  return [kind, lang, t.name, steps, String(width), input].join("\u0000");
}

/** The tool that draws a fenced block of `lang` here: the first of its
 * tools that hasn't failed on this text. A png tool draws a picture at most
 * `pictureWidth` columns wide, a text tool rows `textWidth` wide. */
function fenceTool(lang: string, source: string, pictureWidth: number, textWidth: number): NamedTool | null {
  for (const t of toolsFor(lang)) {
    if (t.tool.output === "png") {
      const input = toolInput(t.tool, lang, source, pictureWidth);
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
function failedPictureToolBefore(lang: string, t: NamedTool | null): boolean {
  for (const c of toolsFor(lang)) {
    if (t && c.name === t.name) return false;
    if (c.tool.output === "png") return true;
  }
  return false;
}

/** The text tool that draws `source` as `lang` here: the first that hasn't
 * failed on it. */
function textTool(lang: string, source: string, width: number): NamedTool | null {
  for (const t of toolsFor(lang)) {
    if (t.tool.output !== "text") continue;
    if (externalCache.get(toolKey("text", lang, t, toolInput(t.tool, lang, source, width), width)) !== null) return t;
  }
  return null;
}

/** Whether `lang` is drawn by some tool (installed or not yet known not to be). */
function hasRenderer(lang: string): boolean {
  return toolsFor(lang).some((t) => t.tool.output !== "kitty" && t.tool.output !== "check");
}

/** The tool that checks blocks of `lang`, when the first of its tools is one. */
function checkTool(lang: string): NamedTool | null {
  const first = toolsFor(lang)[0];
  return first?.tool.output === "check" ? first : null;
}

/** The tool that would draw or check `lang` in a trusted folder, when this
 * one isn't: its block says it wasn't run. */
function toolWaitingForTrust(lang: string): NamedTool | null {
  if (toolsMayRun()) return null;
  return configuredTools(lang).find((t) => t.tool.output !== "kitty") ?? null;
}

/** A program's own name, for a frame's title: `utftex`, not its path. */
function commandName(command: string): string {
  return command.split(/[\\/]/).pop() ?? "";
}

/** The name of the program that would draw `lang` as text, for a title. */
function toolName(lang: string): string {
  const t = toolsFor(lang).find((c) => c.tool.output === "text") ?? toolsFor(lang)[0];
  return t ? commandName(t.tool.command) : "";
}

/** A tool's command could not be run at all (missing, or refused by
 * Workspace Trust): it isn't run again until `retryUnavailableCommands` lets
 * it, the language's next tool draws instead, and when none does the status
 * bar says what to install. */
function noteNotRun(lang: string, command: string, reason: string): void {
  unavailableCommands.add(command);
  editor.debug(`markdown_compose: ${command} not run (${reason})`);
  if (toolsFor(lang).length > 0) return;
  // Named as the frame names it: a long path would push what went wrong off
  // the end of the status bar (the debug log has the whole path).
  const name = commandName(command);
  editor.setStatus(
    /os error 2\b|not found|cannot find/i.test(reason)
      ? editor.t("status.no_renderer", { command: name, lang })
      : `${name}: ${reason}`,
  );
}

/** Whether `lang` has a tool after `t` that could draw it instead. */
function hasLaterTool(lang: string, t: NamedTool): boolean {
  const all = toolsFor(lang);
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

/** Forget which commands could not be run, so the next drawing tries them. */
function retryUnavailableCommands(): void {
  unavailableCommands.clear();
}

/** At most this many tools run at once; more wait for a later redraw. */
const MAX_RUNNING = 4;
let running = 0;
/** A request was turned away for want of a free slot: redraw once one frees. */
let deferred = false;
/** A tool still running after this long is stopped, and its block left as source. */
const TOOL_TIMEOUT_MS = 15_000;

// A new path for a command, or a new command: try it now.
editor.on("config_changed", () => retryUnavailableCommands());

// The folder was trusted (or no longer is): the tools that waited for it run,
// or the drawings they made give way to the blocks' text.
editor.on("trust_changed", () => {
  if (!toolsMayRun()) stopLspServers();
  retryUnavailableCommands();
  for (const b of editor.listBuffers()) {
    if (isComposingInAnySplit(b.id)) editor.refreshLines(b.id);
  }
});

// Pictures came to be drawn in pixels, or stopped being (the terminal said
// how it draws them, another of a session's clients took over, or the
// setting changed): a tool that requires `pixels` may now draw its blocks or
// no longer, so every composed document is drawn again with the tools that
// fit.
editor.on("terminal_graphics_changed", () => {
  for (const b of editor.listBuffers()) {
    if (isComposingInAnySplit(b.id)) editor.refreshLines(b.id);
  }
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
  const t = chosen ?? textTool(lang, source, width);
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
  void runExternal(lang, t, input, width).then(async (rows) => {
    running--;
    // `undefined`: not run at all (refused); asked again on a later redraw.
    if (rows === undefined) externalCache.delete(key);
    else externalCache.set(key, rows);
    const retryDeferred = deferred;
    deferred = false;
    // Nothing drawn: redrawn only when a later tool may draw it instead.
    if (!rows && !retryDeferred && !(rows === null ? hasLaterTool(lang, t) : toolsFor(lang).length > 0)) return;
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

/** Virtual lines under a checked block: the check's report, or the note that
 * a tool waits for the folder to be trusted. */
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
  void runCheck(lang, t, input, width, place).then(async (result) => {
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
  lang: string, t: NamedTool, input: string, width: number, place = "",
): Promise<CheckResult | null | undefined> {
  if (t.tool.server) return serverCheck(lang, t, t.tool.server, input, place);
  const file = await writeInputFile(lang, input);
  if (file === null) return null;
  const values = { file, width: String(width), lang, source: input, theme_fg: themeHex("fg"), theme_bg: themeHex("bg") };
  try {
    const result = await runToolSteps(t.tool, values);
    const printed = [result.stdout, result.stderr].filter((o) => o.trim() !== "").join("\n");
    return { output: printed.split(file).join(FILE_MARK), passed: result.exit_code === 0 };
  } catch (e) {
    if (e instanceof ToolNotRun) {
      noteNotRun(lang, e.command, e.message);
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
  if (!server) return;
  server.pending += data.data;
  for (const message of lspMessages(server)) lspHandle(server, message);
});
editor.on("onProcessStdout", "markdown_compose_lsp_stdout");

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
  lang: string, t: NamedTool, kind: ServerKind, input: string, place: string,
): Promise<CheckResult | null | undefined> {
  let server: LspServer;
  try {
    server = lspServer(t, kind);
  } catch (e) {
    if (e instanceof ToolNotRun) noteNotRun(lang, e.command, e.message);
    return undefined;
  }
  if (!(await server.ready)) {
    noteNotRun(lang, t.tool.command, kind === "lsp"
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
// Pictures: an image on a line of its own, drawn by the `image` program
// -----------------------------------------------------------------------------

/** Virtual lines (and so pictures) under image lines. */
const IMAGE_NS = "md-image";
/** The tallest a picture is drawn, in rows. */
const IMAGE_MAX_ROWS = 20;
type Picture = { handle: number; cols: number; rows: number };
/** Pictures by request; "pending" while the program runs, null when it drew none. */
const pictureCache = new Map<string, Picture | null | "pending">();
const PICTURE_CACHE_LIMIT = 100;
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

/** The editor's switch for drawing images with external programs
 * (Settings → Editor → Display, `editor.external_image_programs`; off by
 * default). Off: no program runs and an image line names the image. */
function externalImageProgramsOn(): boolean {
  return editor.getConfig()?.editor?.external_image_programs === true;
}

/** The pictures cache let go of: placed pictures stay shown, the handles
 * are released. */
function forgetPictures(): void {
  for (const entry of pictureCache.values()) {
    if (entry !== null && entry !== "pending") editor.releaseProgramImage(entry.handle);
  }
  pictureCache.clear();
  lastBlockPictures.clear();
}

/** The pictures of image file `path` let go of, so the next drawing of
 * its lines captures it again. */
function forgetPicturesOf(path: string): void {
  for (const [key, entry] of pictureCache) {
    if (key.split("\u0000")[2] !== path) continue;
    if (entry !== null && entry !== "pending") editor.releaseProgramImage(entry.handle);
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
  let path = target.trim();
  const angled = path.match(/^<([^>]+)>/);
  path = angled ? angled[1] : path.split(/\s+/)[0];
  if (!path || /^[a-z][a-z0-9+.-]*:/i.test(path)) return null;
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

/** The picture of the image at `path`, at most `width` columns wide, or
 * null while there is none: no file there, no program for it, it failed, or
 * it is still running (then `bufferId`'s lines are redrawn when it is
 * done). */
function picture(bufferId: number, path: string, width: number): Picture | null {
  if (!externalImageProgramsOn()) return null;
  const tool = toolsFor(IMAGE_RENDERER)[0]?.tool;
  if (!tool) return null;
  const key = [tool.command, tool.args.join("\u0001"), path, String(width)].join("\u0000");
  const hit = pictureCache.get(key);
  if (hit !== undefined) return hit === "pending" ? null : hit;
  if (pictureCache.size >= PICTURE_CACHE_LIMIT) forgetPictures();
  pictureCache.set(key, "pending");
  const values: Record<string, string> = { file: path, width: String(width), height: String(IMAGE_MAX_ROWS) };
  const args = tool.args.map((a) => fillPlaceholders(a, values));
  // No file there: no picture (asked before the program is run on it).
  const draw = async (): Promise<Picture | null> =>
    (await editor.fileExists(path)) ? await editor.captureProgramImage(tool.command, args, width, IMAGE_MAX_ROWS) : null;
  draw().then(
    (drawn) => {
      pictureCache.set(key, drawn);
      editor.refreshLines(bufferId);
    },
    (e) => {
      pictureCache.set(key, null);
      const reason = String(e);
      editor.debug(`markdown_compose: ${tool.command} drew no picture of ${path}: ${reason}`);
      if (/not found|doesn't exist|no such file|os error 2/i.test(reason) && !reason.includes(path)) {
        // Not installed: said once, as for the other renderers, and not
        // tried again until a buffer enters preview. Forgotten, so the
        // image list's next tool draws it now.
        noteNotRun(IMAGE_RENDERER, tool.command, reason);
        if (toolsFor(IMAGE_RENDERER).length > 0) {
          pictureCache.delete(key);
          editor.refreshLines(bufferId);
        }
      }
    },
  );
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
  const token = await editor.scratchCreate("markdown-compose");
  if (token === null) throw new Error("cannot make a directory to run the tool in");
  try {
    const dir = await editor.scratchPath(token);
    if (dir === null) throw new Error("cannot make a directory to run the tool in");
    return await run(dir, `draw-${token.replace(/[^A-Za-z0-9_-]/g, "_")}`);
  } finally {
    await editor.scratchDiscard(token);
  }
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
      if (pictureCache.size >= PICTURE_CACHE_LIMIT) forgetPictures();
      pictureCache.set(job.key, "pending");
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

/** The picture png tool `t` draws of a fenced `lang` block's `source`, at
 * most `width` columns wide, or null while there is none: it failed, or it
 * is being drawn (then `bufferId`'s lines are redrawn when it is done). With
 * no `bufferId` only a picture already drawn is used. `place` names the
 * block; its drawings run one at a time, the latest source next. The tool
 * runs in a directory of its own, `{dir}`, given the text in `{file}` and
 * writing `{out}` there (both named relative to it, so a path with spaces in
 * it never reaches TeX; an old `renderers` entry gets whole paths and runs
 * where Fresh does, as it did); the PNG is read into a picture with no
 * program in a terminal. */
function blockPicture(
  lang: string, t: NamedTool, source: string, width: number, bufferId: number | null, place: string,
): Picture | null {
  const tool = t.tool;
  if (tool.output !== "png") return null;
  const toolText = toolInput(tool, lang, source, width);
  const key = toolKey("block", lang, t, toolText, width);
  const hit = pictureCache.get(key);
  if (hit !== undefined) return hit === "pending" ? null : hit;
  if (bufferId === null) return null;
  const queue = pictureQueues.get(place) ?? { next: null, running: false };
  pictureQueues.set(place, queue);
  if (queue.next?.key === key) return null;
  const draw = (): Promise<Picture | null> => inToolDir(async (dir, name) => {
    const input = `${name}.${inputExtension(lang)}`;
    const file = editor.pathJoin(dir, input);
    const out = editor.pathJoin(dir, `${name}.png`);
    const values: Record<string, string> = {
      source: toolText, lang, width: String(width), dir, name, theme_fg: themeHex("fg"), theme_bg: themeHex("bg"),
      file: tool.legacy ? file : input, out: tool.legacy ? out : `${name}.png`,
    };
    if (!(await editor.replaceFile(editor.localPath(file), toolText))) throw new Error(`cannot write ${file}`);
    await runToolSteps(tool, values, tool.legacy ? undefined : dir);
    return await editor.loadImageFile(out, width, BLOCK_PICTURE_MAX_ROWS);
  });
  queue.next = {
    key,
    bufferId,
    run: async () => {
      try {
        const drawn = await draw();
        pictureCache.set(key, drawn);
        editor.refreshLines(bufferId);
      } catch (e) {
        // Not run at all: forgotten, so it is asked for again once the
        // command may be run, and the language's next tool draws meanwhile;
        // any other failure is remembered, and the next tool draws this text.
        if (e instanceof ToolNotRun) {
          pictureCache.delete(key);
          noteNotRun(lang, e.command, e.message);
          if (toolsFor(lang).length > 0) editor.refreshLines(bufferId);
        } else {
          pictureCache.set(key, null);
          if (hasLaterTool(lang, t)) editor.refreshLines(bufferId);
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
  return arg.replace(/\{(file|width|height|lang|source|out|dir|name|theme_fg|theme_bg|prelude)\}/g,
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
  lang: string, t: NamedTool, input: string, width: number,
): Promise<ToolRow[] | null | undefined> {
  const tool = t.tool;
  const values = { file: "", width: String(width), lang, source: input, theme_fg: themeHex("fg"), theme_bg: themeHex("bg") };
  try {
    // The text in a file of the run's own, for a tool that reads `{file}`.
    const result = [...tool.args, ...(tool.then?.args ?? [])].some((a) => a.includes("{file}"))
      ? await inToolDir(async (dir, name) => {
        const file = editor.pathJoin(dir, `${name}.${inputExtension(lang)}`);
        if (!(await editor.replaceFile(editor.localPath(file), input))) throw new Error(`cannot write ${file}`);
        return await runToolSteps(tool, { ...values, file });
      })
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
      noteNotRun(lang, e.command, e.message);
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

type BlockRange = { start: number; end: number; picture?: boolean };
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
 * the batch still has a picture tool and the picture last drawn there. Otherwise the range is
 * dropped and its lines render as what they now are.
 *
 * A block the compose cursor is in shows its source (`waiting`), as the full
 * pass shows it.
 */
function strayPictureLines(
  bufferId: number,
  lines: LineInfoLike[],
  foundBlocks: Array<{ openLine: LineInfoLike; closeLine: LineInfoLike; bodyLines: LineInfoLike[] }>,
  cursorAt: number | null,
): { strays: StrayLine[]; waiting: BlockRange[] } {
  const strays: StrayLine[] = [];
  const waiting: BlockRange[] = [];
  const pictures = (specialBlockRangesByBuffer.get(bufferId) ?? []).filter((r) => r.picture);
  if (pictures.length === 0 || lines.length === 0) return { strays, waiting };
  const inBlock = new Set<number>();
  for (const sb of foundBlocks) {
    for (const l of [sb.openLine, ...sb.bodyLines, sb.closeLine]) inBlock.add(l.byte_start);
  }
  const within = (at: number, r: BlockRange) => at >= r.start && at < r.end;
  const batchStart = lines[0].byte_start;
  for (const range of pictures) {
    const own = lines.filter((l) => within(l.byte_start, range));
    if (own.length === 0) continue;
    if (cursorAt !== null && within(cursorAt, range)) {
      waiting.push({ start: range.start, end: range.end });
      continue;
    }
    // The opening fence is in the batch exactly when the range starts in it.
    const opensHere = range.start >= batchStart;
    let picture: Picture | undefined;
    if (opensHere) {
      const open = own[0];
      if (open.byte_start !== range.start || pictureLineRole(open) !== "open") continue;
      const lang = open.block !== undefined
        ? (open.block.kind === "math" ? "typst-math" : "typst")
        : getFenceLanguage(open.content).toLowerCase();
      if (!toolsFor(lang).some((t) => t.tool.output === "png")) continue;
      picture = lastBlockPictures.get([bufferId, lang, range.start].join("\u0000"));
      if (!picture) continue;
    }
    let closed = false;
    const ok = own.every((l, i) => {
      const role = pictureLineRole(l);
      if (closed || inBlock.has(l.byte_start) || role === null) return false;
      if (role === "open" && !(opensHere && i === 0)) return false;
      if (role === "close") closed = true;
      return true;
    });
    if (!ok) continue;
    own.forEach((line, i) => strays.push(opensHere && i === 0 ? { line, range, picture } : { line, range }));
  }
  return { strays, waiting };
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
  const markers: ScrollbarMarker[] = [];
  let offset = 0;
  let inFence = false;
  let fenceChar = "";
  let inMath = false;
  let inComment = false;

  for (const line of text.split("\n")) {
    const lineBytes = utf8Length(line);
    // A line inside a comment or a formula is not a heading, whatever it
    // starts with.
    let commented = false;
    if (!inFence && !inMath && d.blockComment) [commented, inComment] = d.blockComment(line, inComment);
    const mathBefore = inMath;
    if (!inFence && !commented && d.mathDelimiters && d.mathDelimiters(line) % 2 === 1) inMath = !inMath;
    if (mathBefore || commented) {
      offset += lineBytes + 1;
      continue;
    }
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
      if (level > 0 && level <= HEADING_MARKER_MAX_LEVEL) {
        markers.push({
          position: offset,
          color: headingMarkerColor(level),
          priority: 10 - level,
        });
      }
    }
    offset += lineBytes + 1; // +1 for the "\n" the split consumed
  }

  return markers;
}

/** UTF-8 byte length; marker positions are byte offsets, JS indices are not. */
function utf8Length(str: string): number {
  let n = 0;
  for (let i = 0; i < str.length; i++) {
    const code = str.charCodeAt(i);
    if (code <= 0x7f) n += 1;
    else if (code <= 0x7ff) n += 2;
    else if (code >= 0xd800 && code <= 0xdfff) { n += 4; i++; }
    else n += 3;
  }
  return n;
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
      vline += ' ' + text + ' '.repeat(Math.max(0, wrapW - displayWidth(text))) + ' │';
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
  const viewport = editor.getViewport();
  const composeW = effectiveComposeWidth(viewport ? viewport.width : 80);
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

  if (isFirst) {
    // Top border above the first row. ┌─┬─┐
    editor.addVirtualLine(
      bufferId, byteStart,
      buildTableBorderLine(widths, "┌", "┬", "┐"),
      opts, true, TABLE_BORDER_NS, 0,
    );
  } else if (!isSep && !prevIsSep) {
    // Inter-row separator above this row. ├─┼─┤
    editor.addVirtualLine(
      bufferId, byteStart,
      buildTableBorderLine(widths, "├", "┼", "┤"),
      opts, true, TABLE_BORDER_NS, 1,
    );
  }

  if (isLast) {
    // Bottom border below the last row. └─┴─┘
    editor.addVirtualLine(
      bufferId, byteStart,
      buildTableBorderLine(widths, "└", "┴", "┘"),
      opts, false, TABLE_BORDER_NS, 0,
    );
  }
}

// =============================================================================
// Block-based parser for hanging indent support
// =============================================================================

interface ParsedBlock {
  type: 'paragraph' | 'list-item' | 'ordered-list' | 'checkbox' | 'blockquote' |
        'heading' | 'code-fence' | 'code-content' | 'hr' | 'empty' | 'image' |
        'table-row';
  startByte: number;           // First byte of the line
  endByte: number;             // Byte after last char (before newline)
  leadingIndent: number;       // Spaces before marker/content
  marker: string;              // "- ", "1. ", "> ", "## ", etc.
  markerStartByte: number;     // Where marker begins
  contentStartByte: number;    // Where content begins (after marker)
  content: string;             // The actual text content (after marker)
  hangingIndent: number;       // Continuation indent for wrapped lines
  forceHardBreak: boolean;     // Should this block end with hard newline?
  headingLevel?: number;       // For headings (1-6)
  checked?: boolean;           // For checkboxes
}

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
  // A Typst document's definitions, for the programs that draw its blocks.
  if (dialectOf(bufferId) === TYPST) void refreshTypstPrelude(bufferId);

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
function markdownToggleCompose() : void {
  const bufferId = editor.getActiveBufferId();
  const info = editor.getBufferInfo(bufferId);

  if (!info) return;

  // Only work with files compose mode reads
  if (!isComposableFile(info.path)) {
    editor.setStatus(editor.t("status.not_markdown_file"));
    return;
  }

  if (isComposing(bufferId)) {
    disableMarkdownCompose(bufferId);
    editor.setStatus(editor.t("status.compose_off"));
  } else {
    enableMarkdownCompose(bufferId);
    // Trigger a re-render to apply the transform
    editor.refreshLines(bufferId);
    editor.setStatus(editor.t("status.compose_on"));
  }
}
registerHandler("markdownToggleCompose", markdownToggleCompose);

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

function currentViewMode(bufferId: number): "source" | "rendered" | "dual" {
  if (dualHere(bufferId)) return "dual";
  return isComposing(bufferId) ? "rendered" : "source";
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
  editor.setStatus(editor.t("status.mode_source"));
}
registerHandler("markdownModeSource", markdownModeSource);

async function markdownModeRendered(): Promise<void> {
  const bufferId = activeMarkdownBuffer();
  if (bufferId === null) return;
  await leaveDual(bufferId);
  enableMarkdownCompose(bufferId);
  editor.setStatus(editor.t("status.mode_rendered"));
}
registerHandler("markdownModeRendered", markdownModeRendered);

async function markdownModeDual(): Promise<void> {
  const bufferId = activeMarkdownBuffer();
  if (bufferId === null) return;
  if (!dualHere(bufferId)) {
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
  }
  editor.setStatus(editor.t("status.mode_dual"));
}
registerHandler("markdownModeDual", markdownModeDual);

// Source → Rendered → Source/Compose dual → Source.
async function markdownCycleMode(): Promise<void> {
  const bufferId = activeMarkdownBuffer();
  if (bufferId === null) return;
  const mode = currentViewMode(bufferId);
  if (mode === "source") await markdownModeRendered();
  else if (mode === "rendered") await markdownModeDual();
  else await markdownModeSource();
}
registerHandler("markdownCycleMode", markdownCycleMode);

// Dual mode on, or back to a single source pane.
async function markdownToggleDual(): Promise<void> {
  const bufferId = activeMarkdownBuffer();
  if (bufferId === null) return;
  if (currentViewMode(bufferId) === "dual") await markdownModeSource();
  else await markdownModeDual();
}
registerHandler("markdownToggleDual", markdownToggleDual);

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

/**
 * Convert a char offset within lineContent to a buffer byte offset.
 * Handles UTF-8 multi-byte characters correctly.
 */
function charToByte(lineContent: string, charOffset: number, lineByteStart: number): number {
  return lineByteStart + editor.utf8ByteLength(lineContent.slice(0, charOffset));
}

// ---------------------------------------------------------------------------
// Shared inline span detection — used by both processLineConceals (to apply
// conceals + overlays) and concealedText (to compute visible table widths).
// ---------------------------------------------------------------------------

interface InlineSpan {
  type: 'code' | 'bold-italic' | 'bold' | 'italic' | 'strikethrough' | 'link' | 'entity' | 'math';
  matchStart: number;    // char offset of full match start
  matchEnd: number;      // char offset of full match end
  contentStart: number;  // char offset of visible content start
  contentEnd: number;    // char offset of visible content end
  concealRanges: Array<{start: number; end: number; replacement: string | null}>;
  linkUrl?: string;
}

/** Find all inline spans that would produce conceals in the given text. */
/** Columns given to the math tool for an inline formula: enough that it
 * never wraps one, so its output is one row when the formula fits on one. */
const INLINE_MATH_WIDTH = 1000;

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
    const rows = externalRows("math", formula, INLINE_MATH_WIDTH, bufferId);
    const drawn = rows !== null && rows.length === 1 ? rows[0].text.trim() : null;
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

  // 4. HTML entities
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
 * W3C-inspired column width distribution.
 * Constrains columns to fit within `available` width, distributing space
 * proportionally to each column's natural (max) width.
 */
function distributeColumnWidths(maxW: number[], available: number): number[] {
  const numCols = maxW.length;
  const total = maxW.reduce((s, w) => s + w, 0);
  if (total <= available) return maxW;
  if (numCols * MIN_COL_W >= available) return maxW.map(() => MIN_COL_W);

  const remaining = available - numCols * MIN_COL_W;
  const excess = maxW.reduce((s, w) => s + Math.max(0, w - MIN_COL_W), 0);
  return maxW.map(w => {
    const extra = excess > 0 ? Math.floor(remaining * Math.max(0, w - MIN_COL_W) / excess) : 0;
    return MIN_COL_W + extra;
  });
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

// A nested item's indent renders as written, because markdown's own indent is
// already the alignment: a child item is nested precisely by being indented to
// where its parent's TEXT begins, so `2. ` puts its children at three columns
// and `- ` at two. Rendering that unchanged lands each child's marker under the
// first letter of its parent, which is what the nesting means and what every
// other renderer draws.
//
// Scaling it — this was doubled once, to keep relative depth when the source's
// own step is unknown — breaks that: three source columns became six, so a
// sub-bullet under `2. ` sat three columns right of the text it belongs to,
// reading as a deeper level than it is. Depth is already carried by the source,
// and doubling it only doubles the error when the guess is wrong.
//
// Still capped, so a deeply nested list cannot push its text off the page.
const LIST_INDENT_SCALE = 1;

interface ListLineInfo {
  sourceIndent: number;  // chars of leading whitespace
  renderedIndent: number; // columns it renders as
  bullet: string | null;  // the `-`/`*`/`+` char, or null for an ordered item
  markerLen: number;      // chars of marker + the whitespace after it
}

function expandListIndent(sourceIndent: number, measure: number): number {
  if (sourceIndent === 0) return 0;
  const cap = Math.max(sourceIndent, Math.floor(measure / 4));
  return Math.min(sourceIndent * LIST_INDENT_SCALE, cap);
}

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
    const { blockIndent, blockMeasure, rows } = oneLineMath;
    const mathLabel = `math · ${toolName("math")}`;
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
      const layout = tableRowLayout(lineContent, colWidths);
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
            bufferId, "md-syntax", sByteS, sByteE, visualLines[vl] || '',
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
            bufferId, "md-syntax", pipeByte, pipeByteEnd, padOn + "│",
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
              if (norm.lead > 0) {
                addComposeConceal(
                  bufferId, "md-syntax",
                  charToByte(lineContent, norm.charStart, byteStart),
                  charToByte(lineContent, norm.charStart + norm.lead, byteStart),
                  " ", "unless-cursor-in", byteStart, lineScope,
                );
              }
              if (norm.trail > 0) {
                addComposeConceal(
                  bufferId, "md-syntax",
                  charToByte(lineContent, norm.charEnd - norm.trail, byteStart),
                  pipeByte, "", "unless-cursor-in", byteStart, lineScope,
                );
              }
              const padCount = allocatedWidth - 1 - norm.width;
              if (padCount > 0) padOff = " ".repeat(padCount);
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
          if (opening && opening.lead === 0 && !opening.truncate) leadOff = " ";

          let glyph = "│";
          if (isSeparator) {
            const pipeIndex = lineContent.substring(0, i + 1).split('|').length - 1;
            const totalPipes = lineContent.split('|').length - 1;
            glyph = '┼';
            if (pipeIndex === 1) glyph = '├';
            else if (pipeIndex === totalPipes) glyph = '┤';
          }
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
        } else if (isSeparator && lineContent[i] === '-') {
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
    // The picture takes the line's place when a program draws it, as an
    // image does in a rendered document. The cursor on the line shows its
    // markup instead, to edit (the conceal steps aside, and so does a
    // picture over its line); without a picture the line names the image.
    const path = localImagePath(bufferId, url);
    const drawn = path === null ? null : picture(bufferId, path, Math.max(4, measure - leadingIndent(lineContent)));
    if (drawn !== null) {
      // A space, not nothing: a line hidden whole takes no row, and the
      // picture's top row is the line's.
      addComposeConceal(bufferId, "md-syntax", byteStart, byteEnd, " ", "unless-cursor-in", byteStart, lineScope);
      editor.placeProgramImage(bufferId, byteStart, drawn.handle, IMAGE_NS, true, true);
    } else {
      addComposeConceal(
        bufferId, "md-syntax", byteStart, byteEnd, `Image: ${alt} — ${url}`,
        "unless-cursor-in", byteStart, lineScope,
      );
    }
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

/** A source line's text without its terminator.
 *
 * `lines_changed` content carries the newline, and every flow decision here is
 * about the text — a trailing `\n` would read as a trailing space, break the
 * hard-break test, and put a phantom column into the wrap. */
function lineText(line: LineInfoLike): string {
  return line.content.replace(/\r?\n$/, "");
}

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
 * guess. */
function markdownVerbatimStates(lines: LineInfoLike[]): Array<boolean | null> {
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
    if (inHtml || isHtmlBlockLine(text)) {
      inHtml = true;
      out.push(true);
      continue;
    }
    out.push(inFence);
  }
  return out;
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
  if (atxHeading(text) || isTableRowContent(text)) return false;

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

  // Image blocks: add a trailing blank line for visual separation when
  // concealed. Deactivates while the cursor is on the line (same scope as
  // the image conceal), where the raw markup shows instead.
  if (parsed.type === 'image') {
    editor.addSoftBreak(
      bufferId, "md-wrap", byteEnd - 1, 0,
      "unless-cursor-in", byteStart, lineScopeEnd(lineContent, byteEnd),
    );
  }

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
      const layout = colWidths ? tableRowLayout(lineContent, colWidths) : null;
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
        // and wide/CJK/emoji cells.
        const w = isSep || /^[-:\s]+$/.test(cells[c]) ? 0 : displayWidth(cells[c]);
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
    editor.createMarker(bufferId, id, start, end, { maxW: acc });

    const widths = allocatedFor(acc);
    for (const line of group) currentRowWidths.set(line.byte_start, widths);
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
const DOC_NS = "md-doc";

/** The columns `text` takes in the source: a tab to the next multiple of
 * four, as Markdown counts indentation. */
function sourceColumns(text: string): number {
  let col = 0;
  for (const ch of text) col = ch === "\t" ? col + 4 - (col % 4) : col + 1;
  return col;
}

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
    const src = imageFilePath(bufferId, image[2]);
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
  declare({ kind: "paragraph", continues: true, ...under, markup: [...span(0, lead), ...inline(), ...hardBreak()] });
}

// =============================================================================
// Typst
// =============================================================================
//
// Typst's markup reads much as Markdown's does — `=` headings, `-` and `+`
// items, `*strong*`, `_emphasis_`, `` `raw` ``, ```` ```lang ```` blocks,
// `$math$` — and compose lays it out the same way. What has no Markdown
// counterpart is code: a line can be a statement (`#set text(…)`,
// `#let x = …`) or a call whose arguments run over several lines
// (`#figure(` … `)`), and neither is prose. Such lines are shown as
// written (`asWritten`), and a call that draws something — a figure, a
// table, a shape — and a formula on lines of its own are drawn by the
// `typst` compiler in their place, as a picture (`drawnBlocks`), when it is
// installed. The editor says which lines are inside a multi-line call or
// formula (`line.block`); without that answer those lines read as prose.

/** A statement: code from `#` to the end of its line (or its brackets). */
const TYPST_STATEMENT = /^#(?:let|set|show|import|include|if|else|for|while|context|return|break|continue)\b/;

/** A rule across the page: `#line(length: 100%)` on a line of its own. */
const TYPST_RULE = /^#line\(\s*length\s*:\s*100%\s*\)$/;

/** A line that is one call and nothing after it: `#name(…)`, maybe with
 * content after it (`#rect(…)[…]`, group 2) and a label (`<fig:a>`). */
const TYPST_CALL_LINE = /^#([A-Za-z_][\w.-]*)\(.*\)(\[.*\])?(?:\s*<[\w.:-]+>)?$/;

/** The end of a call's last line: its `)` or `]`, maybe with a label. */
const TYPST_CALL_END = /[)\]](?:\s*<[\w.:-]+>)?$/;

/** Calls drawn when they are a line of their own: what makes a picture. */
const TYPST_DRAWN_CALLS = new Set([
  "table", "figure", "grid", "rect", "square", "circle", "ellipse", "polygon",
  "line", "curve", "path", "box", "block", "stack", "rotate", "scale",
]);

/** Calls never drawn, even over several lines: they lay out the page or
 * refer to the rest of the document, which a picture of one block lacks. */
const TYPST_UNDRAWN_CALLS = new Set([
  "outline", "bibliography", "pagebreak", "colbreak", "v", "h", "place",
  "metadata", "counter", "state", "footnote", "include", "import", "set",
  "show", "let", "context", "heading", "par", "document", "page",
]);

/** A line of Typst without what can hold a `$` or a comment marker that is
 * neither: raw text, strings, URLs, comments within the line. */
function typstBareLine(text: string): string {
  return text
    .replace(/`+[^`]*`+/g, "")
    .replace(/"(?:[^"\\\n]|\\.)*"/g, "")
    .replace(/https?:\/\/[^\s()[\]{}"]*/g, "")
    .replace(/\/\*.*?\*\//g, "")
    .replace(/(?<!:)\/\/.*$/, "");
}

/** Whether a line is inside a `/* … *\/` comment running over several lines
 * (`open`: one is open before it), and whether one is open after it. A
 * line that opens one is inside it from its start only when it starts it. */
function typstBlockComment(text: string, open: boolean): [boolean, boolean] {
  if (open) return [true, !text.includes("*/")];
  const opens = typstBareLine(text).includes("/*");
  return [opens && text.trimStart().startsWith("/*"), opens];
}

/** The unescaped `$`s of a line outside raw text, strings and comments. */
function typstMathDelimiters(text: string): number {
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
function typstHeading(text: string): [number, number, number] | null {
  const m = /^(\s*)(=+)([ \t]+)(?=\S)/.exec(text);
  if (!m) return null;
  return [m[1].length, m[2].length + m[3].length, m[2].length];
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

/** An image on a line of its own: `#image("path", …)`, `[alt, path]`. */
function typstImageLine(trimmed: string): [string, string] | null {
  const m = /^#image\(\s*"([^"]+)"(.*)\)$/.exec(trimmed);
  if (!m) return null;
  const alt = /\balt\s*:\s*"([^"]*)"/.exec(m[2]);
  return [alt ? alt[1] : "", m[1]];
}

/** Where a line's hard break starts: a `\` ending it (not itself escaped),
 * with the blanks before it; null when it has none. */
function typstHardBreak(text: string): number | null {
  const m = /[ \t]*(\\+)$/.exec(text);
  if (!m || m[1].length % 2 === 0) return null;
  return m.index;
}

/** Whether `[start, end)` overlaps a range of `ranges`. */
function overlapsAny(ranges: Array<[number, number]>, start: number, end: number): boolean {
  return ranges.some(([s, e]) => start < e && end > s);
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

/** Whether a line of Typst is code, shown as written: a statement, a call
 * alone on its line (unless it is an image or a rule, drawn as such), a
 * comment, or a bracket opening or closing a call's content. */
function typstCodeLine(trimmed: string): boolean {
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
function typstDisplayMathLine(trimmed: string): boolean {
  // Two dollars: `$ a $ and $ b $` is prose with two formulas in it.
  return (/^\$\s[\s\S]*\s\$$/.test(trimmed) && typstMathDelimiters(trimmed) === 2) || trimmed === "$ $";
}

/** Each line of a batch: verbatim (`true`) — in a raw block, a multi-line
 * call or formula, a block comment, or a code line — prose (`false`), or not
 * known (`null`, a raw-block delimiter the editor did not classify). */
function typstVerbatimStates(lines: LineInfoLike[]): Array<boolean | null> {
  const out: Array<boolean | null> = [];
  // As `markdownVerbatimStates`: with no fence in sight, none is open; a gap
  // in the batch, or a fence the editor did not classify, leaves it unknown.
  const noFenceInSight = !lines.some((l) => isCodeRegion(l.region) || looksLikeFence(lineText(l)));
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
    if (looksLikeFence(trimmed)) {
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
function typstDeclareLine(bufferId: number, line: LineInfoLike, verbatim: boolean | null): void {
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
    const src = imageFilePath(bufferId, image[1]);
    const local = localImagePath(bufferId, image[1]);
    if (local !== null) followImage(bufferId, local);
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

// The `{prelude}` of each Typst buffer: its own definitions, for a program
// drawing one of its blocks, which sees that block alone. Read from the whole
// buffer, which the decoration pass cannot do (it sees one batch, and must not
// wait), so it is gathered when compose turns on and after each edit, and the
// lines are redrawn when it changes.
const typstPreludes = new Map<number, string>();
const typstPreludePending = new Set<number>();
// Buffers whose prelude was asked for while a read was running: read again
// when it ends, or an edit that settled during the read is missed.
const typstPreludeRerun = new Set<number>();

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
function typstPrelude(text: string): string {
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

/** What a Typst document numbers, in its order, each at the byte it starts
 * at: a figure (its kind, as a counter can be told it: `image`, `table`,
 * `raw` or a string), a display equation, a heading (its level). Only what
 * Typst steps a counter for: a figure not made unnumbered, and an equation
 * or a heading once a `#set` numbers them. */
type TypstNumbered =
  | { at: number; figure: string }
  | { at: number; equation: true }
  | { at: number; heading: number };

/** Each Typst buffer's numbered things, read with its prelude, and moved
 * with each edit until the next read. */
const typstNumberings = new Map<number, TypstNumbered[]>();

/** The kinds of figure a counter update can name without a definition of
 * the document's own (which the prelude may leave out). */
/** How deep brackets nest before a document's numbering is not read. */
const TYPST_NUMBERING_DEPTH = 200;

const TYPST_FIGURE_KINDS = new Set(["image", "table", "raw"]);

/** Keywords whose statement defines what is drawn elsewhere. */
const TYPST_DEFINING = new Set(["let", "set", "show", "import", "include"]);

/** Keywords whose statement is drawn where it stands. */
const TYPST_FLOW = new Set(["if", "else", "for", "while", "context", "return"]);

/** Read what a Typst document numbers. Each block is drawn on its own, so a
 * figure would always be Figure 1 and an equation (1); its drawing is told
 * how many of each came before it instead (`typstCountersBefore`).
 *
 * Read as Typst reads it: markup, the code a `#` starts, the content
 * blocks and math in either, and what holds none of them (strings, raw
 * text, comments). A figure is a `figure` call, an equation a `$ … $` with
 * space inside both ends, a heading `=`s and a space where a line starts
 * (after a list marker, too) or a content block does. What a `let`, `set`
 * or `show` holds is a definition, drawn where it is used and not counted
 * where it stands. A `#set` of the document (not one inside a block) turns
 * a numbering on or off from where it stands. What this cannot see — a
 * figure made by a function of the document's own, a numbering set by a
 * template — is not counted. */
function typstNumbering(text: string): TypstNumbered[] {
  const n = text.length;
  const found: { at: number; item: { figure: string } | { equation: true } | { heading: number } }[] = [];
  let figuresNumbered = true;
  let equationsNumbered = false;
  let headingsNumbered = false;
  // Brackets nested deeper than any document has (an unfinished edit, say)
  // are not read: nothing is numbered.
  let depth = 0;
  const tooDeep = new Error("nested too deep");
  // A `set` holds to the end of the block it is in.
  const numbered = () => [figuresNumbered, equationsNumbered, headingsNumbered];
  const restore = (flags: boolean[]) => {
    [figuresNumbered, equationsNumbered, headingsNumbered] = flags;
  };
  const idStart = (c: string | undefined) => c !== undefined && /[A-Za-z_]/.test(c);
  const idAt = (j: number) => /^[A-Za-z_][\w-]*/.exec(text.slice(j, j + 64))?.[0] ?? "";
  // An identifier, not the end of a longer word, a field or a number's unit.
  const nameStarts = (j: number) => idStart(text[j]) && (j === 0 || !/[\w.\-]/.test(text[j - 1]));

  const lineComment = (j: number) => {
    const end = text.indexOf("\n", j);
    return end < 0 ? n : end;
  };
  const blockComment = (j: number) => {
    let depth = 0;
    while (j < n) {
      if (text.startsWith("/*", j)) {
        depth++;
        j += 2;
      } else if (text.startsWith("*/", j)) {
        j += 2;
        if (--depth === 0) return j;
      } else j++;
    }
    return n;
  };
  const string = (j: number) => {
    for (j++; j < n && text[j] !== '"'; j++) if (text[j] === "\\") j++;
    return Math.min(j + 1, n);
  };
  const raw = (j: number) => {
    let k = j;
    while (k < n && text[k] === "`") k++;
    const ticks = k - j;
    if (ticks === 2) return k; // `` is empty raw text
    const end = text.indexOf("`".repeat(ticks), k);
    return end < 0 ? n : end + ticks;
  };

  /** Math from its `$` at `j`; after its closing `$`. */
  function math(j: number, def: boolean): number {
    const start = j++;
    const spacedOpen = j < n && /\s/.test(text[j]);
    while (j < n) {
      const c = text[j];
      if (c === "\\") j += 2;
      else if (c === '"') j = string(j);
      else if (text.startsWith("//", j)) j = lineComment(j);
      else if (text.startsWith("/*", j)) j = blockComment(j);
      else if (c === "#") j = embedded(j, def);
      else if (c === "$") {
        if (!def && equationsNumbered && spacedOpen && j - 1 > start && /\s/.test(text[j - 1])) {
          found.push({ at: start, item: { equation: true } });
        }
        return j + 1;
      } else j++;
    }
    return n;
  }

  /** Markup from `j`: the document (`top`), or a content block, to its `]`
   * (then after it). */
  function markup(j: number, def: boolean, top: boolean): number {
    const outer = numbered();
    if (++depth > TYPST_NUMBERING_DEPTH) throw tooDeep;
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
          if (!def && headingsNumbered) found.push({ at: j, item: { heading: heading[1].length } });
          j += heading[1].length;
          continue;
        }
      }
      if (c === "\\") j += 2;
      // `//` after a `:` is a URL's.
      else if (text.startsWith("//", j) && text[j - 1] !== ":") j = lineComment(j);
      else if (text.startsWith("/*", j)) j = blockComment(j);
      else if (c === "`") j = raw(j);
      else if (c === "$") j = math(j, def);
      else if (c === "#") j = embedded(j, def);
      else if (c === "[") j = markup(j + 1, def, false);
      else if (c === "]" && !top) return j + 1;
      else j++;
    }
    return n;
  }

  /** Code from `j` to `close` (then after it), or to a bracket that closes
   * what holds it (then at it). */
  function code(j: number, close: string, def: boolean): number {
    const outer = numbered();
    if (++depth > TYPST_NUMBERING_DEPTH) throw tooDeep;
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
      if (c === '"') j = string(j);
      else if (text.startsWith("//", j)) j = lineComment(j);
      else if (text.startsWith("/*", j)) j = blockComment(j);
      else if (c === "`") j = raw(j);
      else if (c === "$") j = math(j, def);
      else if (c === "[") j = markup(j + 1, def, false);
      else if (c === "(") j = code(j + 1, ")", def);
      else if (c === "{") j = code(j + 1, "}", def);
      else if (nameStarts(j)) j = word(j, j, def);
      else j++;
    }
    return n;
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
    // A figure: its kind from all it was given.
    if (name === "figure" && !chained && k > args && counted) {
      const kind = typstFigureKind(text.slice(args, k));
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
      if (c === '"') j = string(j);
      else if (text.startsWith("//", j)) j = lineComment(j);
      else if (text.startsWith("/*", j)) j = blockComment(j);
      else if (c === "`") j = raw(j);
      else if (c === "$") j = math(j, def);
      else if (c === "[") j = markup(j + 1, def, false);
      else if (c === "(") j = code(j + 1, ")", def);
      else if (c === "{") j = code(j + 1, "}", def);
      else if (nameStarts(j)) j = word(j, j, def);
      else j++;
    }
    const target = set < 0 ? null : /^set\s+(heading|math\.equation|figure)\s*\(/.exec(text.slice(set, j));
    if (target) {
      const numbering = typstTopLevel(text.slice(set + target[0].length, j)).match(/(?:^|,)\s*numbering\s*:\s*(none\b)?/);
      if (numbering) {
        const on = numbering[1] === undefined;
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
    if (e === tooDeep) return [];
    throw e;
  }
  found.sort((a, b) => a.at - b.at);
  // Character positions to bytes, in one pass.
  const items: TypstNumbered[] = [];
  let char = 0;
  let byte = 0;
  for (const { at, item } of found) {
    byte += utf8Length(text.slice(char, at));
    char = at;
    items.push({ at: byte, ...item } as TypstNumbered);
  }
  return items;
}

/** The text of a call's arguments at their own level: what nested brackets,
 * comments and raw text hold is blanked; strings stay. */
function typstTopLevel(args: string): string {
  let out = "";
  let depth = 0;
  for (let j = 0; j < args.length; j++) {
    const c = args[j];
    if (c === '"') {
      let k = j + 1;
      for (; k < args.length && args[k] !== '"'; k++) if (args[k] === "\\") k++;
      if (depth === 0) out += args.slice(j, k + 1);
      j = k;
      continue;
    }
    if (args.startsWith("//", j) || args.startsWith("/*", j) || c === "`") {
      const end = args.startsWith("/*", j) ? args.indexOf("*/", j + 2) + 2
        : c === "`" ? args.indexOf("`", j + 1) + 1 : args.indexOf("\n", j);
      j = end <= j ? args.length : end - 1;
      continue;
    }
    if ("([{".includes(c)) depth++;
    else if (")]}".includes(c)) depth--;
    else if (depth === 0) out += c;
  }
  return out;
}

/** The kind of a figure, from its arguments and content (`(…)[…]`, as
 * written): the `kind:` it names, else what its body holds first of an
 * image, a table and raw text, else `image`, as Typst decides. Null for
 * one that is not counted (`numbering: none`) or whose kind is a name a
 * counter could not be told without the document's own definitions. */
function typstFigureKind(args: string): string | null {
  // Arguments in parentheses are the call's; a content block after them is
  // its body. Split the parenthesised ones at their own commas.
  const parens = args.startsWith("(") ? args.slice(1, typstCloseIndex(args)) : "";
  const top = typstTopLevel(parens);
  if (/(?:^|,)\s*numbering\s*:\s*none\b/.test(top)) return null;
  const named = /(?:^|,)\s*kind\s*:\s*([A-Za-z_][\w-]*|"(?:[^"\\]|\\.)*")/.exec(top);
  if (named) return named[1].startsWith('"') || TYPST_FIGURE_KINDS.has(named[1]) ? named[1] : null;
  // The body: the argument with no name, or the content block after.
  const body = typstPositionalArgs(parens).join(",") + args.slice(parens === "" ? 0 : parens.length + 2);
  const first = /(?<![\w.-])(image|table|raw)\(|`/.exec(body.replace(/"(?:[^"\\\n]|\\.)*"/g, '""'));
  return first === null ? "image" : first[1] ?? "raw";
}

/** The index of the bracket that closes the one `text` starts with (or the
 * text's length), strings and raw text skipped. */
function typstCloseIndex(text: string): number {
  let depth = 0;
  for (let j = 0; j < text.length; j++) {
    const c = text[j];
    if (c === '"') {
      for (j++; j < text.length && text[j] !== '"'; j++) if (text[j] === "\\") j++;
    } else if (c === "`") {
      const end = text.indexOf("`", j + 1);
      j = end < 0 ? text.length : end;
    } else if ("([{".includes(c)) depth++;
    else if (")]}".includes(c) && --depth === 0) return j;
  }
  return text.length;
}

/** A call's arguments with no name (`kind: …` and the like left out),
 * split at their own commas. */
function typstPositionalArgs(args: string): string[] {
  const out: string[] = [];
  let depth = 0;
  let from = 0;
  for (let j = 0; j <= args.length; j++) {
    const c = args[j];
    if (c === '"') {
      for (j++; j < args.length && args[j] !== '"'; j++) if (args[j] === "\\") j++;
      continue;
    }
    if (c !== undefined && "([{".includes(c)) depth++;
    else if (c !== undefined && ")]}".includes(c)) depth--;
    else if (j === args.length || (c === "," && depth === 0)) {
      const arg = args.slice(from, j);
      if (!/^\s*[A-Za-z_][\w-]*\s*:/.test(arg)) out.push(arg);
      from = j + 1;
    }
  }
  return out;
}

/** Typst lines that set the counters a drawing of the block at byte `at`
 * numbers with to what the document has before it: its figures of each
 * kind, its equations and its headings. Empty for a block with nothing
 * numbered before it. */
function typstCountersBefore(bufferId: number, at: number): string {
  const items = typstNumberings.get(bufferId);
  if (!items) return "";
  const figures = new Map<string, number>();
  let equations = 0;
  const headings: number[] = [];
  for (const item of items) {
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

/** Move a Typst buffer's numbered things with an edit, until the next read
 * finds them again: `removed` bytes at `start` taken out (those things
 * gone, those after moved back), or `inserted` put in (those at or after
 * it moved on). */
function shiftTypstNumbering(bufferId: number, start: number, removed: number, inserted: number): void {
  const items = typstNumberings.get(bufferId);
  if (!items) return;
  const end = start + removed;
  const moved: TypstNumbered[] = [];
  for (const item of items) {
    if (item.at < start) moved.push(item);
    else if (item.at >= end) moved.push({ ...item, at: item.at + inserted - removed });
  }
  typstNumberings.set(bufferId, moved);
}

/** What a numbering would number, apart from where: a read that finds the
 * same redraws nothing. */
function typstNumberingShape(items: TypstNumbered[] | undefined): string {
  return (items ?? []).map((item) => ("figure" in item ? `f${item.figure}` : "equation" in item ? "e" : `h${item.heading}`)).join(" ");
}

/** The names a `#let` binds: `#let x`, `#let f(…)`, `#let (a, b) = …`. */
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

/** Gather a Typst buffer's prelude again, and redraw its lines if it
 * changed. One read at a time per buffer; a request while one runs is
 * served by the next read. */
async function refreshTypstPrelude(bufferId: number): Promise<void> {
  if (dialectOf(bufferId) !== TYPST) return;
  if (typstPreludePending.has(bufferId)) {
    typstPreludeRerun.add(bufferId);
    return;
  }
  typstPreludePending.add(bufferId);
  try {
    const limit = prescanByteLimit();
    const text = await editor.getBufferText(bufferId, 0, limit + 1);
    // Closed, or no longer composed, while the read ran: nothing to keep (a
    // later batch asks again).
    if (!editor.getBufferInfo(bufferId) || !isComposingInAnySplit(bufferId)) {
      typstPreludes.delete(bufferId);
      typstNumberings.delete(bufferId);
      return;
    }
    // Too large to read whole: no prelude, as for a document with none, and
    // nothing numbered.
    const whole = utf8Length(text) <= limit;
    const prelude = whole ? typstPrelude(text) : "";
    const numbering = whole ? typstNumbering(text) : [];
    const numberingChanged = typstNumberingShape(typstNumberings.get(bufferId)) !== typstNumberingShape(numbering);
    typstNumberings.set(bufferId, numbering);
    if (!typstPreludes.has(bufferId) || typstPreludes.get(bufferId) !== prelude || numberingChanged) {
      typstPreludes.set(bufferId, prelude);
      editor.refreshLines(bufferId);
    }
  } catch (e) {
    editor.debug(`Typst prelude not read for buffer ${bufferId}: ${e}`);
  } finally {
    typstPreludePending.delete(bufferId);
    if (typstPreludeRerun.delete(bufferId)) void refreshTypstPrelude(bufferId);
  }
}

const typstPreludeEdits = new Map<number, number>();
const TYPST_PRELUDE_SETTLE_MS = 400;

/** After an edit to a Typst buffer: gather its prelude again once typing
 * settles, not on every keystroke. */
async function typstPreludeAfterEdit(bufferId: number): Promise<void> {
  if (!typstPreludes.has(bufferId)) return;
  // Not composed any more: drop it rather than keep reading the buffer.
  if (!isComposingInAnySplit(bufferId)) {
    typstPreludes.delete(bufferId);
    typstNumberings.delete(bufferId);
    return;
  }
  const edit = (typstPreludeEdits.get(bufferId) ?? 0) + 1;
  typstPreludeEdits.set(bufferId, edit);
  await editor.delay(TYPST_PRELUDE_SETTLE_MS);
  if (typstPreludeEdits.get(bufferId) !== edit) return;
  await refreshTypstPrelude(bufferId);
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
  // a Typst document's prelude is gathered once it is shown.
  if (d === TYPST && !typstPreludes.has(data.buffer_id)) void refreshTypstPrelude(data.buffer_id);
  currentPrelude = d.prelude(data.buffer_id);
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
  const batchViewport = editor.getViewport();
  const measure = effectiveComposeWidth(batchViewport ? batchViewport.width : 80);

  // The batch's flow blocks, computed before the per-line pass because the
  // conceal pass needs to know which lines are continuations: their leading
  // indent and `>` run are inside a join conceal, so the per-line decorations
  // that would otherwise render them must stand down.
  const verbatim = verbatimStates(data.lines);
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
  // Blocks that stay code with rows under them (a check's report, or a note
  // that the folder isn't trusted), and those blocks' ranges. The rows stay
  // while the block is edited.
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
            && (hasRenderer(lang) || checkTool(lang) !== null || toolWaitingForTrust(lang) !== null)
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
    const preludeKnown = syntax !== TYPST || typstPreludes.has(data.buffer_id);
    for (const b of preludeKnown ? syntax.drawnBlocks(data.lines) : []) {
      const openLine = data.lines[b.open];
      const closeLine = data.lines[b.close];
      if (fencedLines.has(openLine.byte_start) || fencedLines.has(closeLine.byte_start)) continue;
      if (!hasRenderer(b.lang)) continue;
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
    // A block the cursor is in shows its source whatever the tool draws, so
    // no tool is started for it: editing a diagram does not run one per
    // keystroke. It is drawn when the cursor leaves.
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
      // A checked block stays code, its report under it; so does one whose
      // tool waits for the folder to be trusted, with a note saying so.
      if (sb.kind === "fence") {
        const check = checkTool(sb.lang);
        const waiting = check ? null : toolWaitingForTrust(sb.lang);
        if (check || waiting) {
          belowBlocks.push({ start, end });
          if (waiting) {
            notes.push({ sb, label: commandName(waiting.tool.command), rows: wrappedRows(
              editor.t("check.untrusted", { command: commandName(waiting.tool.command) }),
              innerWidth, "DarkGray",
            ) });
            return false;
          }
          const { report, busy } = checkReport(
            [data.buffer_id, sb.lang, start].join("\u0000"),
            sb.lang, check!, source, innerWidth, data.buffer_id, cursorIn,
          );
          // While it runs, a spinner turns by the tool's name in the divider,
          // over the last report (or none yet).
          const name = commandName(check!.tool.command);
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
      const t = sb.kind === "fence"
        ? fenceTool(sb.lang, source, pictureWidth, innerWidth)
        : textTool("math", source, innerWidth);
      if (t) sb.toolName = commandName(t.tool.command);
      const place = [data.buffer_id, sb.lang, start].join("\u0000");
      // A picture tool before `t` failed on this text (a half-typed line in
      // dual mode's source pane): the block's previous picture stays, as it
      // does where the picture tool is the only one, rather than the block
      // turning to code and to the next tool's text until the line is whole.
      const kept = sb.kind === "fence" && t?.tool.output !== "png" ? lastBlockPictures.get(place) : undefined;
      if (kept && !cursorIn && failedPictureToolBefore(sb.lang, t)) {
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
        // A picture can't show the source over it, so a block the cursor is
        // in is left as code, and drawn again when the cursor leaves.
        if (cursorIn) {
          waitingRanges.push({ start, end });
          return false;
        }
        let drawn = blockPicture(sb.lang, t, source, pictureWidth, data.buffer_id, place);
        if (drawn !== null) {
          lastBlockPictures.delete(place);
          lastBlockPictures.set(place, drawn);
          if (lastBlockPictures.size > LAST_BLOCK_PICTURES_LIMIT) {
            lastBlockPictures.delete(lastBlockPictures.keys().next().value!);
          }
        }
        else drawn = lastBlockPictures.get(place) ?? null;
        if (drawn === null) return false;
        sb.picture = drawn;
        sb.rows = [];
        return true;
      }
      sb.rows = t ? externalRows(sb.kind === "fence" ? sb.lang : "math", source, innerWidth, redraw, t) ?? undefined : undefined;
      if (sb.rows === undefined && cursorIn) waitingRanges.push({ start, end });
      return sb.rows !== undefined;
    });
    currentPrelude = syntax.prelude(data.buffer_id);
    const stray = strayPictureLines(data.buffer_id, data.lines, specialBlocks, cursorAt);
    strays = stray.strays;
    waitingRanges.push(...stray.waiting);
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
    for (const { line } of strays) {
      specialBodyLineStarts.add(line.byte_start);
      specialBlockLineStarts.add(line.byte_start);
    }
  }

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

    processLineConceals(
      data.buffer_id, line.content, line.byte_start, line.byte_end, measure,
      line.region, line.line_number, joined.has(line.byte_start),
      specialBlockLineStarts, asWritten[i],
    );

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
      blockIndent: drawn.blockIndent, rows: drawn.rows,
    });
  }
  // A block its program drew is a code block whose drawing takes its place
  // (the source shows while a cursor is in it), as the cells draw it.
  for (const sb of [...specialBlocks, ...oneLineMath]) {
    // A picture is placed in the cells only; the document model has no way to
    // carry it, so a client drawing from that model (the web client) shows
    // the block as the code block it is rather than an empty frame.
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
          title: `${label} · ${sb.toolName ?? toolName(sb.lang)}`,
          rows: sb.rows!.map((row) => ({ text: row.text, overlays: rowOverlays(row, "") })),
        },
      });
    });
  }

  // Special blocks: Mermaid diagrams and LaTeX Math blocks
  const cursorPos = composeCursor(data.buffer_id);
  const rangesForBuf: Array<{ start: number; end: number }> = [...waitingRanges];

  for (const line of data.lines) {
    const trimmed = line.content.trim();
    if (singleLineDisplayMath(trimmed) !== null) {
      rangesForBuf.push({ start: line.byte_start, end: lineScopeEnd(line.content, line.byte_end) });
    }
  }

  // As the full pass below hides a picture's lines.
  for (const { line, range, picture } of strays) {
    const end = lineContentEndByte(line.content, line.byte_start);
    if (picture) {
      addComposeConceal(data.buffer_id, "md-syntax", line.byte_start, end, " ", "unless-cursor-in", range.start, range.end);
      editor.placeProgramImage(data.buffer_id, line.byte_start, picture.handle, IMAGE_NS, true, true);
    } else {
      addComposeConceal(
        data.buffer_id, "md-syntax", line.byte_start, Math.max(end, line.byte_end), null,
        "unless-cursor-in", range.start, range.end,
      );
    }
    if (!rangesForBuf.includes(range)) rangesForBuf.push(range);
  }

  for (const sb of specialBlocks) {
    const scopeStart = sb.openLine.byte_start;
    const scopeEnd = blockScopeEnd(sb.closeLine);
    rangesForBuf.push({ start: scopeStart, end: scopeEnd, ...(sb.picture ? { picture: true } : {}) });

    const blockIndent = sb.blockIndent;
    const blockMeasure = Math.max(4, measure - blockIndent);
    // Half-open, like the conceals' own scope: a cursor at the start of the
    // next line is outside the block.
    const cursorInBlock = cursorPos !== null && cursorPos >= scopeStart && cursorPos < scopeEnd;

    if (sb.kind === "fence" && sb.picture) {
      // The picture takes the block's place, as an image takes its line's:
      // its top row is the opening fence's (a space, not nothing, keeps that
      // row), and the other lines of the block are hidden, taking no rows.
      const openEnd = lineContentEndByte(sb.openLine.content, sb.openLine.byte_start);
      addComposeConceal(
        data.buffer_id, "md-syntax", sb.openLine.byte_start, openEnd, " ",
        "unless-cursor-in", scopeStart, scopeEnd,
      );
      const rest = sb.closeLine === sb.openLine ? sb.bodyLines : [...sb.bodyLines, sb.closeLine];
      for (const line of rest) {
        const end = lineContentEndByte(line.content, line.byte_start);
        addComposeConceal(
          data.buffer_id, "md-syntax", line.byte_start, Math.max(end, line.byte_end), null,
          "unless-cursor-in", scopeStart, scopeEnd,
        );
      }
      editor.placeProgramImage(data.buffer_id, sb.openLine.byte_start, sb.picture.handle, IMAGE_NS, true, true);
    } else if (sb.kind === "fence") {
      const rendered = { title: `${sb.lang} · ${sb.toolName ?? toolName(sb.lang)}`, lines: sb.rows! };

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
      const titled = `${label} · ${sb.toolName ?? toolName("math")}`;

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

  // Under a block that stays code, inside its frame: a check's report, or the
  // note that its tool waits for the folder to be trusted.
  rangesForBuf.push(...belowBlocks);
  for (const { sb, label, rows } of notes) {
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
  shiftTypstNumbering(data.buffer_id, data.position, 0, utf8Length(data.text));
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
  shiftTypstNumbering(data.buffer_id, data.start, data.end - data.start, 0);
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
  void typstPreludeAfterEdit(data.buffer_id);
  if (shiftedByEdit.delete(data.buffer_id)) return;
  if (!specialBlockRangesByBuffer.has(data.buffer_id)) return;
  specialBlockRangesByBuffer.delete(data.buffer_id);
  if (isComposingInAnySplit(data.buffer_id)) editor.refreshLines(data.buffer_id);
});

// Cursor movement: refresh lines only when crossing into or out of a special block
// (Mermaid diagram with virtual lines or display math with virtual border lines).
editor.on("cursor_moved", (data) => {
  if (!isComposingInAnySplit(data.buffer_id)) return;
  // A cursor in a pane showing the source (dual mode's other side) does not
  // change what the compose pane draws (see `composeCursor`).
  if (composeCursor(data.buffer_id) === null) return;
  const ranges = specialBlockRangesByBuffer.get(data.buffer_id);
  if (!ranges || ranges.length === 0) return;
  const oldIdx = ranges.findIndex((r) => data.old_position >= r.start && data.old_position < r.end);
  const newIdx = ranges.findIndex((r) => data.new_position >= r.start && data.new_position < r.end);
  if (oldIdx !== newIdx) {
    editor.refreshLines(data.buffer_id);
  }
});

editor.on("buffer_closed", (data) => {
  specialBlockRangesByBuffer.delete(data.buffer_id);
  unfollowImages(data.buffer_id);
  typstPreludes.delete(data.buffer_id);
  typstNumberings.delete(data.buffer_id);
  typstPreludeEdits.delete(data.buffer_id);
  typstPreludeRerun.delete(data.buffer_id);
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


// Register commands
editor.registerCommand(
  "%cmd.toggle_compose",
  "%cmd.toggle_compose_desc",
  "markdownToggleCompose",
  null
);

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
  "%cmd.toggle_dual",
  "%cmd.toggle_dual_desc",
  "markdownToggleDual",
  null
);

// Initialization
editor.debug("Markdown Compose plugin loaded - use 'Markdown: Toggle Compose/Preview' command");
