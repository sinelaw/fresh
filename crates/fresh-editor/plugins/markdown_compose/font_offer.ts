/**
 * Which fonts "Export…" offers to download, and which files make
 * one: worked out from the designs and Fontsource's answer, with nothing
 * fetched (`font_download.ts` fetches).
 *
 * A design names its faces best first (`page_designs.ts`). When its own
 * face is not installed, the page is set in the next one that is, and the
 * dialog offers the design's face: the first in its list that Fontsource
 * has, unless one before it is installed. A font the user chose that isn't
 * installed is offered by its own name. Hebrew and Arabic have faces of
 * their own in each design, offered for a document in those scripts.
 */

import type { PageOptions } from "./export.ts";
import { ARABIC_SANS, ARABIC_SERIF, HEBREW_SANS, HEBREW_SERIF } from "./page_designs.ts";
import { type Face, families, specFor } from "./typeset/design.ts";

/** Where Fontsource's font files are: a file from anywhere else is not
 * taken (`filesOf`). */
export const FONTSOURCE_FILES = "https://cdn.jsdelivr.net/fontsource/fonts/";
/** The weights the designs set text in: each the nearest the family has. */
const WEIGHTS = [400, 600, 700, 800];

/** The faces the designs name that Fontsource has, by its id. */
export const FONTSOURCE_IDS: Record<string, string> = {
  "EB Garamond": "eb-garamond",
  "CMU Serif": "cmu-serif",
  "CMU Typewriter Text": "cmu-typewriter-text",
  "Inter": "inter",
  "Source Serif 4": "source-serif-4",
  "JetBrains Mono": "jetbrains-mono",
  "Noto Serif Hebrew": "noto-serif-hebrew",
  "Noto Sans Hebrew": "noto-sans-hebrew",
  "Noto Naskh Arabic": "noto-naskh-arabic",
  "Noto Sans Arabic": "noto-sans-arabic",
};

/** A family to download: its name, Fontsource's id for it, and the parts
 * of the page it sets. */
export type WantedFont = { family: string; id: string; faces: Face[] };

/** The scripts a design has faces of its own for, after its Latin ones. */
export type Script = "hebrew" | "arabic";
const SCRIPT_STACKS: Array<[Script, string[]]> = [
  ["hebrew", families(HEBREW_SERIF)],
  ["hebrew", families(HEBREW_SANS)],
  ["arabic", families(ARABIC_SERIF)],
  ["arabic", families(ARABIC_SANS)],
];

/** The scripts of `text` a design sets in their own faces. */
export function scriptsOf(text: string): Script[] {
  const out: Script[] = [];
  if (/[\u0590-\u05FF\uFB1D-\uFB4F]/.test(text)) out.push("hebrew");
  if (/[\u0600-\u06FF\u0750-\u077F\u08A0-\u08FF\uFB50-\uFDFF\uFE70-\uFEFF]/.test(text)) out.push("arabic");
  return out;
}

/** Fontsource's id for a family it may have: its name in lower case, words
 * joined by hyphens. */
export function fontsourceId(family: string): string {
  return FONTSOURCE_IDS[family] ??
    family.toLowerCase().normalize("NFKD").replace(/[^a-z0-9]+/g, "-").replace(/^-+|-+$/g, "");
}

/** The families `opts`' page wants that aren't installed and can be
 * downloaded, for a document in `scripts`: for each face, the design's
 * first that Fontsource has, unless one before it is installed; and a font
 * the user chose that isn't installed. `installed` says whether a family
 * is. */
export function fontsToOffer(opts: PageOptions, scripts: Script[], installed: (family: string) => boolean): WantedFont[] {
  const spec = specFor(opts);
  const chosen = new Set([opts.fonts?.text ?? "", opts.fonts?.code ?? ""].map((f) => f.trim()).filter((f) => f !== ""));
  const scriptFaces = new Set(SCRIPT_STACKS.flatMap(([, list]) => list.map((f) => f.toLowerCase())));
  const out = new Map<string, WantedFont>();
  const want = (family: string, face: Face) => {
    const id = fontsourceId(family);
    if (id === "") return;
    const had = out.get(id);
    if (!had) out.set(id, { family, id, faces: [face] });
    else if (!had.faces.includes(face)) had.faces.push(face);
  };
  // The first of `list` installed ends it; else the first Fontsource has.
  const take = (list: string[], face: Face) => {
    for (const f of list) {
      if (installed(f)) return;
      if (FONTSOURCE_IDS[f]) return want(f, face);
    }
  };
  for (const face of ["text", "heading", "code"] as const) {
    const chain = spec.families[face];
    const first = chain[0] ?? "";
    if (chosen.has(first)) {
      if (!installed(first)) want(first, face);
      continue;
    }
    take(chain.filter((f) => !scriptFaces.has(f.toLowerCase())), face);
    for (const [script, list] of SCRIPT_STACKS) {
      if (scripts.includes(script) && chain.some((f) => f.toLowerCase() === list[0].toLowerCase())) take(list, face);
    }
  }
  return [...out.values()];
}

/** What Fontsource says of a family (the parts used here). */
export type FontsourceFamily = {
  id: string;
  family: string;
  license: string;
  npmVersion: string;
  weights: number[];
  styles: string[];
  subsets: string[];
  variants: Record<string, Record<string, Record<string, { url?: { ttf?: string; woff?: string; woff2?: string } }>>>;
  /** Each script's characters, as a CSS `unicode-range`. */
  unicodeRange?: Record<string, string>;
};

/** `json` as Fontsource's answer for a family, or null when it isn't one:
 * the answer comes off the network, so each part used is checked. */
export function familyOf(json: unknown): FontsourceFamily | null {
  if (typeof json !== "object" || json === null) return null;
  const m = json as Record<string, unknown>;
  const strings = (v: unknown) => Array.isArray(v) && v.every((x) => typeof x === "string");
  if (typeof m.family !== "string" || typeof m.license !== "string" || typeof m.npmVersion !== "string") return null;
  if (!Array.isArray(m.weights) || !m.weights.every((w) => typeof w === "number")) return null;
  if (!strings(m.styles) || !strings(m.subsets)) return null;
  if (typeof m.variants !== "object" || m.variants === null || Array.isArray(m.variants)) return null;
  return json as FontsourceFamily;
}

/** A part of a file's name: lowercase letters, digits and dashes. */
const NAME_PART = /^[a-z0-9-]+$/;
/** A font file on Fontsource's CDN: `<family>@<version>/<file>.<ext>`. */
const fileUrl = (ext: string) =>
  new RegExp(`^https://cdn\\.jsdelivr\\.net/fontsource/fonts/[a-z0-9-]+@[0-9A-Za-z.-]+/[a-z0-9-]+\\.${ext}$`);
const TTF_URL = fileUrl("ttf");
const WOFF_URL = fileUrl("woff");

/** A file to fetch: `url`, saved as `name`; else, when `url` is not there
 * (Fontsource lists a TrueType file for every family, but has one only for
 * those from Google Fonts: CMU Serif's is a 404), `woff`, saved as
 * `woffName` (the typesetter reads WOFF too). */
export type FontFile = { url: string; name: string; woff?: { url: string; name: string } };

/** The files to fetch for `meta`: each script's TrueType file at the
 * designs' weights (the nearest the family has), upright and italic, named
 * `<script>-<weight>-<style>.ttf`, with its WOFF file in case it isn't
 * there. A file not on Fontsource's CDN, or one whose script or weight
 * isn't a plain name or number, is left out. */
export function filesOf(meta: FontsourceFamily): FontFile[] {
  const have = meta.weights.filter((w) => Number.isInteger(w) && w >= 1 && w <= 1000);
  const weights = have.length === 0 ? [] : [...new Set(WEIGHTS.map((w) =>
    have.reduce((best, x) => (Math.abs(x - w) < Math.abs(best - w) ? x : best))
  ))];
  const out: FontFile[] = [];
  for (const w of weights) {
    for (const style of ["normal", "italic"]) {
      if (!meta.styles.includes(style)) continue;
      for (const subset of meta.subsets) {
        if (!NAME_PART.test(subset)) continue;
        const urls = meta.variants[String(w)]?.[style]?.[subset]?.url;
        const url = urls?.ttf;
        if (typeof url !== "string" || !TTF_URL.test(url)) continue;
        const base = `${subset}-${w}-${style}`;
        const file: FontFile = { url, name: `${base}.ttf` };
        const woff = urls?.woff;
        if (typeof woff === "string" && WOFF_URL.test(woff)) file.woff = { url: woff, name: `${base}.woff` };
        out.push(file);
      }
    }
  }
  return out;
}
