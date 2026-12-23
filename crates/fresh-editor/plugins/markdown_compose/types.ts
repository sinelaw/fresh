/**
 * The shapes the compose plugin's passes and its dialects share: a line as a
 * `lines_changed` batch gives it, the inline markup and block structure read
 * from a line, and a `Dialect`, the syntax a document is read in.
 */

import type { HtmlImage } from "./html_image.ts";

export type LineInfoLike = {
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
export type BlockLine = { kind: "math" | "code"; role: RegionLine };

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
export type TableRole = "header" | "delimiter" | "row";
export type TableLine = { role: TableRole; first_row: boolean; last: boolean };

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
export type RegionLine = "open" | "body" | "close";

/** A block quote's marker run: where it starts and ends in the line, and the
 * run as drawn (bars for markers, blanks for the rest). */
export type QuoteRun = { runStart: number; runEnd: number; rendered: string };

export interface InlineSpan {
  type: 'code' | 'bold-italic' | 'bold' | 'italic' | 'strikethrough' | 'link' | 'entity' | 'math' | 'script' | 'note';
  matchStart: number;    // char offset of full match start
  matchEnd: number;      // char offset of full match end
  contentStart: number;  // char offset of visible content start
  contentEnd: number;    // char offset of visible content end
  concealRanges: Array<{start: number; end: number; replacement: string | null}>;
  linkUrl?: string;
}

export interface ListLineInfo {
  sourceIndent: number;  // chars of leading whitespace
  renderedIndent: number; // columns it renders as
  bullet: string | null;  // the `-`/`*`/`+` char, or null for an ordered item
  markerLen: number;      // chars of marker + the whitespace after it
}

export interface ParsedBlock {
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

export interface Dialect {
  /** The language's name, as its renderer languages and messages call it. */
  name: string;
  /** Whether a file at `path` is written in this dialect. */
  matches(path: string): boolean;
  /** A heading line: `[indent, markerLen, level]`, `markerLen` covering the
   * marker and the blanks after it. */
  heading(text: string): [number, number, number] | null;
  /** A heading's level from raw text (0 for none), for the scrollbar marks. */
  headingLevel(text: string): number;
  /** A line that opens or closes a fenced block, read from its own text. */
  fence: RegExp;
  /** Characters an edit can open or close a block of several lines with:
   * typed or deleted, the lines below may read differently. */
  structureChars: RegExp;
  /** The headings of a whole document, where a line alone cannot tell (a
   * heading-shaped line in a formula or a comment): each at its byte, with
   * its level. Absent where fences are all that hide one. */
  documentHeadings?(text: string): Array<{ at: number; level: number }>;
  /** The languages of the blocks in a whole document that a program would
   * draw or check: its fenced blocks', and the dialect's own (Typst's
   * figures and formulas). Tells what waits for the folder to be trusted. */
  drawnLanguages(text: string): string[];
  /** What the dialect reads from a whole document between batches (Typst's
   * definitions and numbering), absent where it reads nothing. */
  documents?: DialectDocuments;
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
  /** The raw HTML of a batch that is one image each, drawn as an image line
   * is; absent in a language without raw HTML. */
  htmlImages?(lines: LineInfoLike[]): HtmlImageBlock[];
  /** A table row. */
  isTableRow(text: string): boolean;
  /** A line of prose that opens a block of its own (a Markdown footnote's
   * text, `[^1]: …`): it never flows into the line above. */
  opensBlock(text: string): boolean;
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

/** An image written as raw HTML: its first and last lines' indices in the
 * batch, and the one its `<img>` starts on. */
export type HtmlImageBlock = { open: number; close: number; line: number; image: HtmlImage };

/** What a dialect keeps of each composed buffer's whole text, read outside
 * the decoration pass (which sees one batch and must not wait). */
export interface DialectDocuments {
  /** Whether a buffer has been read. */
  known(bufferId: number): boolean;
  /** Read a buffer again, and redraw its lines when what was read changed. */
  refresh(bufferId: number): Promise<void>;
  /** After an edit: read again once typing settles. */
  afterEdit(bufferId: number): Promise<void>;
  /** Move what was read with an edit, until the next read. */
  shift(bufferId: number, start: number, removed: number, inserted: number): void;
  /** Forget a buffer (closed). */
  forget(bufferId: number): void;
}

/** A stretch of a block's text: from line `startLine`, character
 * `startChar` up to (not including) line `endLine`, character `endChar`;
 * lines from 0, characters (code points) from 0. */
export type TextRange = { startLine: number; startChar: number; endLine: number; endChar: number };
