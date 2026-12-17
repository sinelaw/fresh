/**
 * The export's PDF and preview made by the editor itself: the page laid
 * out by `typeset/` and written by the editor's typesetter
 * (`typesetMeasure`, `typesetRender`), with no browser or other program.
 *
 * A browser still prints the page when the user asks for one: a PDF
 * program of their own (`export_pdf_command`), or a style sheet of their
 * own (`export_css`), which only a browser reads. A build of Fresh without
 * the typesetter prints with a browser too.
 */

import type { Block, PageOptions } from "./export.ts";
import { typesetDocument } from "./typeset/index.ts";

const editor = getEditor();

/** Whether this Fresh has the typesetter: until a call says it hasn't. */
let typesetter = true;

/** Whether the editor's typesetter can make this page. */
export function typesetterAvailable(): boolean {
  return typesetter && typeof editor.typesetMeasure === "function";
}

function noted(e: unknown): string {
  const why = e instanceof Error ? e.message : String(e);
  if (/no typesetter/.test(why)) typesetter = false;
  return why;
}

/** `blocks` as a PDF written to `out`: null when it is, else why not. */
export async function typesetPdf(blocks: Block[], opts: PageOptions, out: string): Promise<string | null> {
  try {
    const req = await typesetDocument(blocks, opts, (r) => editor.typesetMeasure(r));
    const res = await editor.typesetRender({ ...req, pdf: true });
    if (!res.pdf) return "the typesetter wrote no PDF";
    return (await editor.replaceFileBase64(out, res.pdf)) ? null : `cannot write ${out}`;
  } catch (e) {
    return noted(e);
  }
}

/** `blocks`' first page as a picture `width` pixels wide, written to the
 * PNG `png`: null when it is, else why not. */
export async function typesetPreview(blocks: Block[], opts: PageOptions, png: string, width: number): Promise<string | null> {
  try {
    const req = await typesetDocument(blocks, opts, (r) => editor.typesetMeasure(r));
    await editor.typesetRender({ ...req, pdf: false, preview: { page: 0, width, path: png } });
    return null;
  } catch (e) {
    return noted(e);
  }
}
