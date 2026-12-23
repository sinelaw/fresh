/**
 * What preparing a document's blocks shares, and where each block is.
 */

import { type Block, type Inline, inlineDirection, textDirection } from "../export.ts";
import type { Prep } from "./env.ts";
import type { InlineContext } from "./inline.ts";
import type { Look } from "./text.ts";

/** What preparing the document shares: the inline context, the page's
 * language, the anchors made so far, and how blocks inside a block are
 * prepared (`blocks.ts`'s `prepareBlocks`). */
export type Doc = InlineContext & {
  lang?: string;
  /** The page's direction. */
  dir: "ltr" | "rtl";
  /** Every paragraph reads the page's way (`PageOptions.fixedDir`). */
  fixedDir?: boolean;
  anchors: Map<string, number>;
  prepare: (blocks: Block[], ctx: Ctx) => Prep;
};

/** The direction a paragraph reads in, its inline markup or plain text:
 * the way most of its words read, code and formulas aside (as an HTML
 * page has it), or the page's without letters. */
export function paraDir(text: Inline[] | string, doc: Doc): "ltr" | "rtl" {
  if (doc.fixedDir) return doc.dir;
  return (typeof text === "string" ? textDirection(text) : inlineDirection(text)) ?? doc.dir;
}

/** Where a block is: the look of the text around it, the block before it,
 * whether it is in a tight list, the characters' width it has (the
 * terminal style), whether it is at the top level, whether its
 * paragraphs are set plain (ragged, not indented: a pull quote), whether
 * it is the document's first, and the side its paragraphs' lines start
 * from (none: each its own, the way its first letter reads). */
export type Ctx = {
  look: Look; prev: Block | null; tight: boolean; cols: number; top: boolean; plain?: boolean; first?: boolean;
  side?: "ltr" | "rtl";
};
