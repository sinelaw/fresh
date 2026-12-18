/**
 * The export's PDF and preview, made by the editor: the page laid out by
 * `typeset/` and written by the editor's typesetter (`typesetMeasure`,
 * `typesetRender`); and the font families it can set a page in
 * (`typesetFonts`), for the dialog to offer; and the fonts an HTML page
 * links to, the ones the PDF would be set in.
 */

import type { Block, PageOptions } from "./export.ts";
import { fontsourceFamily } from "./font_download.ts";
import { type FontLinks, fontsUsed, linkFonts } from "./font_links.ts";
import { fontsourceId } from "./font_offer.ts";
import { typesetDocument } from "./typeset/index.ts";

const editor = getEditor();

function reason(e: unknown): string {
  return e instanceof Error ? e.message : String(e);
}

/** `blocks` as a PDF written to `out`: null when it is, else why not. */
export async function typesetPdf(blocks: Block[], opts: PageOptions, out: string): Promise<string | null> {
  try {
    const req = await typesetDocument(blocks, opts, (r) => editor.typesetMeasure(r));
    const res = await editor.typesetRender({ ...req, pdf: true });
    if (!res.pdf) return "the typesetter wrote no PDF";
    return (await editor.replaceFileBase64(out, res.pdf)) ? null : `cannot write ${out}`;
  } catch (e) {
    return reason(e);
  }
}

/** The fonts the page of `blocks` is set in, as an HTML page links to
 * them on Fontsource's CDN; null when they can't be worked out. */
export async function pageFontLinks(blocks: Block[], opts: PageOptions): Promise<FontLinks | null> {
  try {
    let used: ReturnType<typeof fontsUsed> = new Map();
    await typesetDocument(blocks, opts, async (r) => {
      const res = await editor.typesetMeasure(r);
      used = fontsUsed(r, res);
      return res;
    });
    return await linkFonts(used, async (family) => (await fontsourceFamily(fontsourceId(family))).meta);
  } catch (e) {
    editor.debug(`markdown_compose: export: no font links for the page: ${reason(e)}`);
    return null;
  }
}

/** `blocks`' first page as a picture `width` pixels wide, written to the
 * PNG `png`: null when it is, else why not. */
export async function typesetPreview(blocks: Block[], opts: PageOptions, png: string, width: number): Promise<string | null> {
  try {
    const req = await typesetDocument(blocks, opts, (r) => editor.typesetMeasure(r));
    // Only the first page goes to the typesetter, with only its pictures.
    const pages = req.pages.slice(0, 1);
    const used = new Set<number>();
    for (const page of pages) for (const it of page.items) if (it.t === "image") used.add(it.image);
    const images = req.images?.map((src, k) => (used.has(k) ? src : ""));
    await editor.typesetRender({ ...req, pages, images, outline: [], pdf: false, preview: { page: 0, width, path: png } });
    return null;
  } catch (e) {
    return reason(e);
  }
}

/** Whether this build of Fresh has the typesetter (the `pdf-export`
 * feature; Debian's build hasn't): without it there is no PDF and no
 * preview. Asked once. */
let typesetter: Promise<boolean> | null = null;
export function hasTypesetter(): Promise<boolean> {
  typesetter ??= editor.typesetFonts().then((list) => list.typesetter, () => false);
  return typesetter;
}

/** The families a page can be set in (`mono`: the fixed-width ones), by
 * name: this computer's and Fresh's own. */
export async function fontFamilies(mono: boolean): Promise<string[]> {
  try {
    const list = await editor.typesetFonts();
    return list.families.filter((f) => !mono || f.monospace).map((f) => f.name);
  } catch (_e) {
    return [];
  }
}

/** Whether a family is installed, by name (any case). */
export async function installedFamilies(): Promise<(family: string) => boolean> {
  const names = new Set((await fontFamilies(false)).map((f) => f.toLowerCase()));
  return (family) => names.has(family.trim().toLowerCase());
}
