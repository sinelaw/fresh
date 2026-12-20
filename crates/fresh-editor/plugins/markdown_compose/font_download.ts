/// <reference path="../lib/fresh.d.ts" />

/**
 * Fonts for "Export…", downloaded when the user asks: the
 * families `font_offer.ts` names, from Fontsource (fontsource.org), whose
 * files are the Google Fonts and other open-licensed releases, served by
 * the jsDelivr CDN. Fontsource's API is asked of a family when the user
 * types its name in the dialog (a few kilobytes: whether it can be
 * downloaded), and its files are fetched when the user asks for them.
 *
 * A family is downloaded as Fontsource gives it: a TrueType file for each
 * script (Latin, Cyrillic, Hebrew…), weight and slant (or, for a family
 * Fontsource has no TrueType files of, its WOFF ones), with the license
 * Fontsource ships with it. Only a family under the SIL Open Font License
 * or the Apache License is taken: both let a font be embedded in a PDF and
 * passed on with it. The files are staged in a directory of their own and
 * installed as one `font` package (`installScratch`), so a download that
 * fails half way leaves nothing behind; the typesetter finds them on its
 * next call (`typesetFonts`).
 */

import { familyOf, filesOf, type FontsourceFamily, type WantedFont } from "./font_offer.ts";

const editor = getEditor();

/** Fontsource's API: a family's files, weights, scripts and license. */
const API = "https://api.fontsource.org/v1/fonts/";
/** Where a family's license is: in its npm package, as published. */
const PACKAGES = "https://cdn.jsdelivr.net/npm/@fontsource/";
/** The licenses a family may be under (Fontsource's names for them). */
const LICENSES = ["OFL-1.1", "Apache-2.0"];
/** Files fetched at once. */
const PARALLEL = 4;

/** Whether this editor can download fonts: fetch files and install them
 * in its own fonts folder (the web client does neither). */
export function canDownloadFonts(): boolean {
  const e = editor as unknown as Record<string, unknown>;
  return typeof e.httpFetch === "function" && typeof e.installScratch === "function";
}

/** Fetches `url` to `path`: null, or why not. */
async function fetchTo(url: string, path: string): Promise<string | null> {
  const r = await editor.httpFetch(url, path);
  if (r.exit_code === 0) return null;
  return r.exit_code > 0 ? `HTTP ${r.exit_code}` : r.stderr.trim() || "no connection";
}

/** Whether Fontsource has a family to download: under an open license
 * (`open`), under another (`closed`), not at all (`absent`), or no answer
 * (`unknown`: offline, say; the download itself will say why). */
export type Availability = "open" | "closed" | "absent" | "unknown";

/** Fontsource's answer for a family: what it said (`meta`), or that it has
 * no such family (`absent`), or no answer (`unknown`: offline, say). */
export type FontsourceAnswer = { meta: FontsourceFamily } | { meta: null; why: "absent" | "unknown" };

/** What Fontsource said of each family asked about, by its id (as the
 * user types a font's name): kept for the session, but for no answer, which
 * the next ask tries again. */
const asked = new Map<string, Promise<FontsourceAnswer>>();

/** Fontsource's answer for the family `id` (a few kilobytes; no font file
 * is fetched). */
export function fontsourceFamily(id: string): Promise<FontsourceAnswer> {
  let answer = asked.get(id);
  if (!answer) {
    answer = lookUp(id);
    asked.set(id, answer);
    // No answer isn't kept: the next ask tries again.
    void answer.then((a) => {
      if (a.meta === null && a.why === "unknown" && asked.get(id) === answer) asked.delete(id);
    });
  }
  return answer;
}

async function lookUp(id: string): Promise<FontsourceAnswer> {
  if (typeof (editor as unknown as Record<string, unknown>).httpFetch !== "function") return { meta: null, why: "unknown" };
  const token = await editor.scratchCreateAsync(`font-${id}`);
  if (!token) return { meta: null, why: "unknown" };
  try {
    const dir = await editor.scratchPath(token);
    if (!dir) return { meta: null, why: "unknown" };
    const metaPath = editor.pathJoin(dir, "fontsource.json");
    const failed = await fetchTo(API + encodeURIComponent(id), metaPath);
    if (failed === "HTTP 404") return { meta: null, why: "absent" };
    if (failed !== null) return { meta: null, why: "unknown" };
    let json: unknown = null;
    try {
      json = JSON.parse((await editor.readFileAsync(metaPath)) ?? "");
    } catch (_e) {
      // Not JSON: no answer.
    }
    const meta = familyOf(json);
    return meta ? { meta } : { meta: null, why: "unknown" };
  } finally {
    await editor.scratchDiscardAsync(token);
  }
}

/** Whether Fontsource has `font` to download. */
export async function fontOnFontsource(font: WantedFont): Promise<Availability> {
  const a = await fontsourceFamily(font.id);
  if (a.meta === null) return a.why;
  // The id is guessed from the name ("Fira" is `fira`): a family of
  // another name isn't the one asked for, and wouldn't be found once
  // installed.
  if (otherName(a.meta.family, font.family)) return "absent";
  return LICENSES.includes(a.meta.license) && filesOf(a.meta).length > 0 ? "open" : "closed";
}

/** Whether two families' names differ: case and spacing aside. */
function otherName(a: string, b: string): boolean {
  const norm = (s: string) => s.normalize("NFKC").trim().replace(/\s+/g, " ").toLowerCase();
  return norm(a) !== norm(b);
}

/** Downloads `font` into Fresh's fonts: null when it is installed, else
 * why not. `progress` is told of each file fetched. */
export async function downloadFont(
  font: WantedFont, progress: (done: number, total: number) => void,
): Promise<string | null> {
  const token = await editor.scratchCreateAsync(`font-${font.id}`);
  if (!token) return editor.t("export.fonts_no_folder");
  try {
    const dir = await editor.scratchPath(token);
    if (!dir) return editor.t("export.fonts_no_folder");
    const metaPath = editor.pathJoin(dir, "fontsource.json");
    const failed = await fetchTo(API + encodeURIComponent(font.id), metaPath);
    if (failed === "HTTP 404") return editor.t("export.fonts_not_found", { family: font.family });
    if (failed !== null) return failed;
    let answer: unknown = null;
    try {
      answer = JSON.parse((await editor.readFileAsync(metaPath)) ?? "");
    } catch (_e) {
      // Not JSON: not an answer.
    }
    const meta = familyOf(answer);
    if (meta === null) return editor.t("export.fonts_bad_answer");
    if (!LICENSES.includes(meta.license)) {
      return editor.t("export.fonts_license", { family: font.family, license: meta.license });
    }
    const files = filesOf(meta);
    if (files.length === 0) return editor.t("export.fonts_bad_answer");
    // The license first: a family is not installed without it.
    const version = encodeURIComponent(meta.npmVersion);
    const license = await fetchTo(`${PACKAGES}${encodeURIComponent(font.id)}@${version}/LICENSE`, editor.pathJoin(dir, "LICENSE.txt"));
    if (license !== null) return license;
    let done = 0;
    let error: string | null = null;
    let next = 0;
    const worker = async () => {
      while (error === null && next < files.length) {
        const f = files[next++];
        let why = await fetchTo(f.url, editor.pathJoin(dir, f.name));
        // Listed but not there (a family not from Google Fonts): its WOFF.
        if (why === "HTTP 404" && f.woff) why = await fetchTo(f.woff.url, editor.pathJoin(dir, f.woff.name));
        if (why !== null) error ??= why;
        else progress(++done, files.length);
      }
    };
    await Promise.all(Array.from({ length: Math.min(PARALLEL, files.length) }, worker));
    if (error !== null) return error;
    return (await editor.installScratch(token, "font", font.id, "")) ? null : editor.t("export.fonts_no_folder");
  } finally {
    // Spent once installed: then this removes nothing.
    await editor.scratchDiscardAsync(token);
  }
}
