/**
 * A document typeset by the editor itself, for "Export…": the
 * page laid out here, in the plugin, with the editor's typesetter
 * measuring the text (`typesetMeasure`: fonts, shaping, bidirectional
 * levels, where lines may break and words hyphenate) and writing the PDF
 * and a picture of a page (`typesetRender`). No other program is
 * needed.
 *
 * Laying out goes in three steps: every block says what text it needs
 * measured (`blocks.ts` and the modules beside it), the editor measures
 * it all at once, and the blocks become lines of a column that `flow.ts`
 * pours into columns and pages. The page's design is data (`design.ts`),
 * the designs `page_designs.ts` gives the HTML page as CSS.
 */

import { TITLE_HEADING, type Block, type PageOptions } from "../export.ts";
import { prepareBlocks, prepareTitleBlock } from "./blocks.ts";
import type { Ctx, Doc } from "./context.ts";
import { specFor, type Spec } from "./design.ts";
import { drawLine } from "./draw.ts";
import { digits, Env, sequence, type Laid } from "./env.ts";
import { flow, type Frame } from "./flow.ts";
import { oneLine } from "./paragraph.ts";
import { Collector, Measured, type Look } from "./text.ts";

export type MeasureFn = (request: TypesetMeasureRequest) => Promise<TypesetMeasureResult>;

export { specFor };

/** The images that can be drawn: one of a type not read here (SVG), or
 * damaged, is shown as its alt text, as one that isn't there. */
async function readable(images: Map<string, string>, measure: MeasureFn): Promise<Map<string, string>> {
  if (images.size === 0) return images;
  const sizes = (await measure({ styles: {}, paragraphs: [], images: [...images.values()] })).images;
  return new Map([...images].filter((_, k) => sizes[k]));
}

/** `blocks` as pages, ready for `typesetRender`. */
export async function typesetDocument(blocks: Block[], opts: PageOptions, measure: MeasureFn): Promise<TypesetRenderRequest> {
  let spec: Spec = specFor(opts);
  // A file's listing runs the page's width, in one column.
  const listing = blocks.some((b) => b.t === "listing");
  if (listing) spec = { ...spec, columns: 1, columnRule: null, measure: 0 };
  const dir = opts.dir === "rtl" ? "rtl" : "ltr";
  const c = new Collector(spec.families);
  const doc: Doc = {
    spec, c, drawings: opts.drawings, images: await readable(opts.images, measure), lang: opts.lang, dir, fixedDir: opts.fixedDir, anchors: new Map(),
    prepare: (bs, ctx) => prepareBlocks(bs, doc, ctx),
    // A drawing's size is as it shows beside 16px text: here, beside the body's.
    drawingScale: spec.body / 16,
  };
  const columns = Math.max(20, opts.columns ?? 80);
  const body: Look = { face: "text", size: spec.body, color: spec.ink.fg };
  const ctx: Ctx = { look: body, prev: null, tight: false, cols: columns, top: true };
  const meta = opts.meta ?? {};
  const titleBlock = prepareTitleBlock(meta, doc, ctx);
  const main = prepareBlocks(blocks, doc, { ...ctx, prev: titleBlock ? TITLE_HEADING : null, first: titleBlock === null });
  // What every page has: its number, and the title at its head.
  const folio = spec.folio
    ? digits(c, { face: spec.folio.face, weight: spec.folio.weight, size: spec.folio.size, color: spec.folio.color })
    : null;
  const runningTitle = meta.title ?? opts.title;
  const r = spec.running;
  const running = r && runningTitle
    ? c.para([{ text: runningTitle, attrs: { face: r.face, weight: r.weight, size: r.size, color: r.color, smcp: r.smcp, upper: r.upper, track: r.track } }], { dir: "" })
    : -1;
  const zero = c.para([{ text: "0", attrs: { face: "code", size: spec.body, color: spec.ink.fg } }], { dir: "ltr" });

  const m = new Measured(c, await measure(c.request()));

  const ch = (m.para(zero).p.segments[0]?.runs[0]?.glyphs[0]?.[1] ?? 0.6) * spec.body;
  const page = spec.page;
  let width = page.w - 2 * spec.margin.side;
  if (spec.terminal) width = Math.min(width, columns * ch);
  else if (spec.measure > 0) width = Math.min(width, spec.measure);
  const frame: Frame = {
    x: (page.w - width) / 2, width, top: spec.margin.top, bottom: page.h - spec.margin.bottom,
    columns: spec.columns, gap: spec.columnGap, rule: spec.columnRule, dir,
  };
  const colW = (width - spec.columnGap * (spec.columns - 1)) / spec.columns;
  const env = new Env(spec, m, dir, colW, width, frame.bottom - frame.top, ch);
  const box = { start: 0, end: 0 };
  const parts: { laid: Laid }[] = [];
  if (titleBlock) parts.push({ laid: titleBlock(env, box) });
  parts.push({ laid: main(env, box) });
  const flowed = flow(sequence(parts).lines, frame);

  const paper = spec.ink.bg.toUpperCase() !== "FFFFFF";
  const pages: TypesetPage[] = flowed.pages.map((items, k) => {
    const out: TypesetItem[] = [];
    if (paper) out.push({ t: "rect", x: 0, y: 0, w: page.w, h: page.h, color: spec.ink.bg });
    for (const one of items) out.push(one);
    // A page alone is numbered by nothing: no "1" under a flyer.
    if (folio && spec.folio && (k > 0 || (spec.folio.first && flowed.pages.length > 1))) {
      const line = env.number(folio, String(k + 1));
      const x = spec.folio.align === "center" ? (page.w - line.width) / 2 : dir === "rtl" ? frame.x : frame.x + width - line.width;
      drawLine(line, x, page.h - spec.margin.bottom / 2 + spec.folio.size / 3, out);
    }
    if (running >= 0 && r && k > 0) {
      const line = oneLine(m, running);
      if (line) {
        const x = r.align === "center" ? (page.w - line.width) / 2 : dir === "rtl" ? frame.x + width - line.width : frame.x;
        drawLine(line, x, spec.margin.top / 2 + r.size / 3, out);
      }
    }
    return { width: page.w, height: page.h, items: out };
  });
  return {
    pages,
    outline: flowed.outline,
    images: c.images,
    title: runningTitle,
    author: opts.author ?? meta.author,
    lang: opts.lang,
    pdf: true,
  };
}
