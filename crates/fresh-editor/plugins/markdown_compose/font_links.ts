/**
 * The fonts an HTML export links to: Fontsource's own stylesheets, on the
 * jsDelivr CDN, for each family the page is set in (as `font_offer.ts`
 * names them: the design's first that Fontsource has, the faces of the
 * document's scripts, and a font chosen in the dialog), at each weight and
 * slant the design sets it in. A stylesheet holds an `@font-face` per
 * script with its `unicode-range`, so a reader's browser fetches only the
 * files of the characters on the page. Worked out with nothing fetched:
 * the reader's browser fetches them, when the page is read online.
 *
 * A family Fontsource doesn't have, or a weight it hasn't, is a link the
 * browser finds missing, which costs it nothing: the page's font stacks
 * still name the reader's own fonts after it.
 */

import type { PageOptions } from "./export.ts";
import { fontsToOffer, type Script } from "./font_offer.ts";
import { type Face, specFor } from "./typeset/design.ts";

/** Fontsource's stylesheets: `<id>@5/<weight>[-italic].css`. */
export const FONTSOURCE_CSS = "https://cdn.jsdelivr.net/npm/@fontsource/";

/** The weights and slants of the designs' families on Fontsource. A
 * family not here (one the user typed) is linked at the weights asked. */
const KNOWN: Record<string, { weights: number[]; italic: boolean }> = {
  "eb-garamond": { weights: [400, 500, 600, 700, 800], italic: true },
  "cmu-serif": { weights: [500, 700], italic: true },
  "cmu-typewriter-text": { weights: [200, 500, 700], italic: true },
  "inter": { weights: [100, 200, 300, 400, 500, 600, 700, 800, 900], italic: true },
  "source-serif-4": { weights: [200, 300, 400, 500, 600, 700, 800, 900], italic: true },
  "jetbrains-mono": { weights: [100, 200, 300, 400, 500, 600, 700, 800], italic: true },
  "noto-serif-hebrew": { weights: [100, 200, 300, 400, 500, 600, 700, 800, 900], italic: false },
  "noto-sans-hebrew": { weights: [100, 200, 300, 400, 500, 600, 700, 800, 900], italic: false },
  "noto-naskh-arabic": { weights: [400, 500, 600, 700], italic: false },
  "noto-sans-arabic": { weights: [100, 200, 300, 400, 500, 600, 700, 800, 900], italic: false },
};

/** A Fontsource id as a link may name it. */
const ID = /^[a-z0-9]+(?:-[a-z0-9]+)*$/;

/** The weights and slants `opts`' design sets each part of the page in
 * (`700i`: bold italic): regular and bold, upright and italic, for the text
 * inside any part, and every heading's, title's, quote's and folio's own. */
export function facesOf(opts: PageOptions): Map<Face, Set<string>> {
  const out = new Map<Face, Set<string>>();
  const add = (face: Face, weight: number, italic: boolean) => {
    if (!Number.isInteger(weight) || weight < 1 || weight > 1000) return;
    let set = out.get(face);
    if (!set) out.set(face, (set = new Set()));
    set.add(`${weight}${italic ? "i" : ""}`);
  };
  for (const face of ["text", "heading", "code"] as const) {
    for (const w of [400, 700]) for (const i of [false, true]) add(face, w, i);
  }
  // Every `{ face, weight, italic? }` in the spec.
  const walk = (v: unknown) => {
    if (typeof v !== "object" || v === null) return;
    if (Array.isArray(v)) return v.forEach(walk);
    const o = v as Record<string, unknown>;
    if ((o.face === "text" || o.face === "heading" || o.face === "code") && typeof o.weight === "number") {
      add(o.face, o.weight, o.italic === true);
    }
    for (const k of Object.keys(o)) walk(o[k]);
  };
  walk(specFor(opts));
  return out;
}

/** The stylesheets `opts`' page links to, for a document in `scripts`. */
export function fontLinks(opts: PageOptions, scripts: Script[]): string[] {
  const faces = facesOf(opts);
  const out = new Set<string>();
  // Every family as if none were installed: the reader's computer isn't
  // this one.
  for (const font of fontsToOffer(opts, scripts, () => false)) {
    if (!ID.test(font.id)) continue;
    const known = KNOWN[font.id];
    for (const face of font.faces) {
      for (const key of faces.get(face) ?? []) {
        const italic = key.endsWith("i");
        if (italic && known && !known.italic) continue;
        const weight = nearest(parseInt(key, 10), known?.weights);
        out.add(`${FONTSOURCE_CSS}${font.id}@5/${weight}${italic ? "-italic" : ""}.css`);
      }
    }
  }
  return [...out].sort();
}

/** The weight of `have` nearest `w`, the heavier of two as near; `w`
 * itself when nothing is known of the family. */
function nearest(w: number, have: number[] | undefined): number {
  if (!have || have.length === 0) return w;
  return have.reduce((best, x) => {
    const d = Math.abs(x - w);
    const b = Math.abs(best - w);
    return d < b || (d === b && x > best) ? x : best;
  });
}
