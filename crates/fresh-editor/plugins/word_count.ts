/// <reference path="./lib/fresh.d.ts" />

/**
 * Word count: the status bar shows how many words a document has, and how
 * many are selected, for files written to be read (Markdown, plain text,
 * LaTeX, Typst). The count is `{word_count:words}` in the status bar's
 * layout, there by default; Settings can move or remove it.
 */

import { countWords, PROSE_LANGUAGES } from "./word_count/count.ts";

const editor = getEditor();

const WORDS = "words";

/** Past this many bytes a file is not counted: reading all of it on each
 * edit would hold the editor up. */
const COUNT_LIMIT = 4 * 1024 * 1024;

/** Each buffer's count, so a selection made in it is counted against it
 * without reading the whole file again. */
const totals = new Map<number, number>();
/** The latest recount asked of each buffer: an earlier one still reading
 * the file gives way to it. */
const pending = new Map<number, number>();

function proseBuffer(bufferId: number): BufferInfo | null {
  const info = editor.getBufferInfo(bufferId);
  if (!info || info.is_virtual || info.length > COUNT_LIMIT) return null;
  return PROSE_LANGUAGES.has(info.language) ? info : null;
}

/** The words in the active buffer's selections, if it has any. */
async function selectedWords(bufferId: number, language: string): Promise<number | null> {
  const ranges = editor.getAllCursors()
    .map((c) => c.selection)
    .filter((s): s is { start: number; end: number } => s !== null && s.start !== s.end);
  if (ranges.length === 0) return null;
  let n = 0;
  for (const r of ranges) {
    n += countWords(await editor.getBufferText(bufferId, Math.min(r.start, r.end), Math.max(r.start, r.end)), language);
  }
  return n;
}

async function show(bufferId: number, language: string): Promise<void> {
  const total = totals.get(bufferId);
  if (total === undefined) return;
  const selected = bufferId === editor.getActiveBufferId() ? await selectedWords(bufferId, language) : null;
  editor.setStatusBarValue(bufferId, WORDS, selected === null
    ? editor.t("status.words", { count: total.toLocaleString() })
    : editor.t("status.words_selected", { selected: selected.toLocaleString(), count: total.toLocaleString() }));
}

/** Count the buffer's words again, a moment after the last edit: typing
 * a sentence recounts once, not at each letter. */
async function recount(bufferId: number, wait: number): Promise<void> {
  const ask = (pending.get(bufferId) ?? 0) + 1;
  pending.set(bufferId, ask);
  if (wait > 0) await editor.delay(wait);
  if (pending.get(bufferId) !== ask) return;
  const info = proseBuffer(bufferId);
  if (!info) {
    totals.delete(bufferId);
    editor.setStatusBarValue(bufferId, WORDS, "");
    return;
  }
  const text = await editor.getBufferText(bufferId, 0, info.length);
  if (pending.get(bufferId) !== ask) return;
  totals.set(bufferId, countWords(text, info.language));
  await show(bufferId, info.language);
}

const fail = (e: unknown) => editor.debug(`word count: ${e}`);

editor.registerStatusBarElement(WORDS, editor.t("statusbar.words"));

editor.on("buffer_activated", (args) => {
  if (!totals.has(args.buffer_id)) recount(args.buffer_id, 0).catch(fail);
});
editor.on("buffer_modified", (args) => {
  recount(args.buffer_id, 250).catch(fail);
});
editor.on("cursor_moved", (args) => {
  const info = totals.has(args.buffer_id) ? proseBuffer(args.buffer_id) : null;
  if (info) show(args.buffer_id, info.language).catch(fail);
});
editor.on("language_changed", (args) => {
  recount(args.buffer_id, 0).catch(fail);
});
editor.on("buffer_closed", (args) => {
  totals.delete(args.buffer_id);
  pending.delete(args.buffer_id);
});

const active = editor.getActiveBufferId();
if (active !== 0) recount(active, 0).catch(fail);
