/**
 * Small helpers on a line's text and position, shared by the compose
 * plugin's passes and its dialects.
 */

import { byteLength } from "../lib/text.ts";
import type { LineInfoLike, RegionLine } from "./types.ts";

/** A source line's text without its terminator.
 *
 * `lines_changed` content carries the newline, and every flow decision here is
 * about the text — a trailing `\n` would read as a trailing space, break the
 * hard-break test, and put a phantom column into the wrap. */
export function lineText(line: LineInfoLike): string {
  return line.content.replace(/\r?\n$/, "");
}

/** Whether a line is inside a fenced code block (delimiters included). */
export function isCodeRegion(region: RegionLine | undefined): boolean {
  return region !== undefined;
}

/**
 * Convert a char offset within lineContent to a buffer byte offset.
 * Handles UTF-8 multi-byte characters correctly.
 */
export function charToByte(lineContent: string, charOffset: number, lineByteStart: number): number {
  return lineByteStart + byteLength(lineContent.slice(0, charOffset));
}

/** The columns `text` takes in the source: a tab to the next multiple of
 * four, as Markdown counts indentation. */
export function sourceColumns(text: string): number {
  let col = 0;
  for (const ch of text) col = ch === "\t" ? col + 4 - (col % 4) : col + 1;
  return col;
}

export function getFenceLanguage(lineContent: string): string {
  const match = lineContent.trim().match(/^(`{3,}|~{3,})\s*([a-zA-Z0-9_\-]+)?/);
  return match && match[2] ? match[2].toLowerCase() : "";
}

/** Whether `[start, end)` overlaps a range of `ranges`. */
export function overlapsAny(ranges: Array<[number, number]>, start: number, end: number): boolean {
  return ranges.some(([s, e]) => start < e && end > s);
}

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

export function expandListIndent(sourceIndent: number, measure: number): number {
  if (sourceIndent === 0) return 0;
  const cap = Math.max(sourceIndent, Math.floor(measure / 4));
  return Math.min(sourceIndent * LIST_INDENT_SCALE, cap);
}

/** The namespace a buffer's document lines are declared in. */
export const DOC_NS = "md-doc";

/** The languages of a text's fenced blocks (`fence` tells their delimiter
 * lines), each once, in their order. A block closes at a fence of its own
 * character with no language. */
export function fenceLanguages(text: string, fence: RegExp): string[] {
  const found = new Set<string>();
  let open: string | null = null;
  for (const line of text.split("\n")) {
    if (!fence.test(line)) continue;
    const char = line.trim()[0];
    if (open === null) {
      open = char;
      const lang = getFenceLanguage(line);
      if (lang !== "") found.add(lang);
    } else if (char === open && getFenceLanguage(line) === "") {
      open = null;
    }
  }
  return [...found];
}
