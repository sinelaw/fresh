/**
 * Counting a document's words, as a writer means them: the words of its
 * text, not its markup.
 *
 * A word is a `WORD` (lib/prose.ts). Chinese and Japanese are written
 * without spaces, so each of their characters is a word, as a word
 * processor counts them. Markdown's markup (`#`, `**`, `>`, `|`) has no
 * letters and so is no word, and what a reader never sees is left out
 * (`readableMarkdown`). Code and formulas are read, so they count.
 */

import { readableMarkdown, WORD } from "../lib/prose.ts";

/** One character of a script written without spaces between words. */
const UNSPACED = /[\p{Script=Han}\p{Script=Hiragana}\p{Script=Katakana}]/u;

/** The words in `text`, written in `language` (the editor's id for it:
 * "markdown" leaves out the markup a reader doesn't see). */
export function countWords(text: string, language = "text"): number {
  const prose = language === "markdown" ? readableMarkdown(text) : text;
  let n = 0;
  for (const word of prose.match(WORD) ?? []) {
    if (!UNSPACED.test(word)) {
      n++;
      continue;
    }
    // A run of Chinese or Japanese: each character a word, and each run of
    // other letters in it (a Latin name) one.
    for (const piece of word.match(/[\p{Script=Han}\p{Script=Hiragana}\p{Script=Katakana}]|[^\p{Script=Han}\p{Script=Hiragana}\p{Script=Katakana}]+/gu) ?? []) {
      if (UNSPACED.test(piece) || /[\p{L}\p{N}]/u.test(piece)) n++;
    }
  }
  return n;
}

/** The languages whose files are prose, written to be read: they show a
 * word count. */
export const PROSE_LANGUAGES = new Set(["markdown", "text", "latex", "tex", "typst"]);
