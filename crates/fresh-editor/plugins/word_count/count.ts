/**
 * Counting a document's words, as a writer means them: the words of its
 * text, not its markup.
 *
 * A word is a run of letters, marks and digits, joined by an apostrophe, a
 * hyphen, a period or an underscore inside it ("don't", "well-known",
 * "2.1", "snake_case"). Chinese and Japanese are written without spaces, so
 * each of their characters is a word, as a word processor counts them.
 * Markdown's markup (`#`, `**`, `>`, `|`) has no letters and so is no word.
 * What a reader never sees is left out: a Markdown file's front matter, a
 * link's address and an HTML tag.
 */

/** One character of a script written without spaces between words. */
const UNSPACED = /[\p{Script=Han}\p{Script=Hiragana}\p{Script=Katakana}]/u;
const WORD = /[\p{L}\p{M}\p{N}]+(?:['\u2019.\-_][\p{L}\p{M}\p{N}]+)*/gu;

/** The words in `text`, written in `language` (the editor's id for it:
 * "markdown" leaves out the markup a reader doesn't see). */
export function countWords(text: string, language = "text"): number {
  let prose = text.replace(/\r\n?/g, "\n");
  if (language === "markdown") {
    prose = prose
      .replace(/^---\n[\s\S]*?\n(?:---|\.\.\.)(?:\n|$)/, "")
      .replace(/\]\([^)]*\)/g, "]")
      .replace(/^\s*\[[^\]\n]+\]:\s*\S+.*$/gm, "")
      .replace(/<\/?[A-Za-z][^>\n]*>/g, " ");
  }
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
