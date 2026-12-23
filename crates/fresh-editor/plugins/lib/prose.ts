/**
 * A Markdown document's prose: the text a reader reads, and its words.
 * Shared by the word count and the export's reading of a page's direction.
 */

/**
 * A word: a run of letters, the marks on them and digits, joined by an
 * apostrophe, a hyphen, a dot, an underscore or a geresh inside it
 * ("don't", "well-known", "2.1", "snake_case", "צה״ל", or `צה"ל` as it is
 * usually typed).
 */
export const WORD = /[\p{L}\p{M}\p{N}]+(?:['\u2019.\-_\u05F3\u05F4"][\p{L}\p{M}\p{N}]+)*/gu;

/**
 * `markdown` without what a reader never sees: its front matter, a code
 * fence's language (```` ```sh ````), a link's address, a link definition's
 * line, and HTML tags and `<…>` autolinks.
 * Line endings become `\n`.
 */
export function readableMarkdown(markdown: string): string {
  return markdown
    .replace(/\r\n?/g, "\n")
    .replace(/^---\n[\s\S]*?\n(?:---|\.\.\.)(?:\n|$)/, "")
    .replace(/^( {0,3}(?:`{3,}|~{3,})).*$/gm, "$1")
    .replace(/\]\([^)]*\)/g, "]")
    .replace(/^\s*\[[^\]\n]+\]:\s*\S+.*$/gm, "")
    .replace(/<[^>\n]*>/g, " ");
}
