/**
 * The fonts an HTML export links to: the faces the editor's typesetter set
 * the document in (as for its PDF), from Fontsource's CDN (jsDelivr), each
 * as an `@font-face` rule per script file whose `unicode-range` is the
 * characters that face set. A browser then sets each character in the face
 * the PDF has it in, wherever the page is read (online). No font goes in
 * the page itself.
 *
 * A face Fontsource doesn't have (a font of the computer's own) is left to
 * the reader's fonts, by name, as the page's font stacks give it.
 */

// No imports but types from `font_offer.ts`'s answer: `export.ts` reads
// this, and the plugin bundler keeps even a type's import, which from
// `typeset/` would make a cycle.

/** A part of the page, as `typeset/design.ts` names them. */
export type Face = "text" | "heading" | "code";

/** What a page needs of Fontsource's answer for a family. */
export type LinkableFamily = {
  family: string;
  weights: number[];
  styles: string[];
  subsets: string[];
  unicodeRange?: Record<string, string>;
  variants: Record<string, Record<string, Record<string, { url?: { woff2?: string } }>>>;
};

/** A face the page is set in: its family, weight and slant, the characters
 * it set (code points), and how many it set in each part of the page. */
export type FontUse = { family: string; weight: number; italic: boolean; chars: Set<number>; roles: Map<Face, number> };

/** What a page links of its fonts: the rules, and by part of the page the
 * families to name first in its font stack, most used first. `left`: the
 * families it set text in that it doesn't link, by name. */
export type FontLinks = { css: string; families: Partial<Record<Face, string[]>>; left: string[] };

/** The faces `res` set the paragraphs of `req` in, by family, weight and
 * slant, each with the characters it set. */
export function fontsUsed(req: TypesetMeasureRequest, res: TypesetMeasureResult): Map<string, FontUse> {
  const out = new Map<string, FontUse>();
  res.paragraphs.forEach((p, i) => {
    const spans = req.paragraphs[i]?.spans ?? [];
    for (const seg of p.segments) {
      for (const run of seg.runs) {
        const font = res.fonts[run.font];
        if (!font || font.family === "") continue;
        const key = `${font.family}\u0000${font.weight}\u0000${font.italic}`;
        let use = out.get(key);
        if (!use) {
          use = { family: font.family, weight: font.weight, italic: font.italic, chars: new Set(), roles: new Map() };
          out.set(key, use);
        }
        const role = roleOf(spans[run.span]?.style ?? "");
        let n = 0;
        for (const ch of run.text) {
          const cp = ch.codePointAt(0)!;
          // A picture's place, not a character.
          if (cp === 0xfffc) continue;
          use.chars.add(cp);
          n++;
        }
        if (role) use.roles.set(role, (use.roles.get(role) ?? 0) + n);
      }
    }
  });
  return out;
}

/** The part of the page a style key (`text-400-n`) is for. */
function roleOf(style: string): Face | null {
  const r = style.split("-")[0];
  return r === "text" || r === "heading" || r === "code" ? r : null;
}

/** `cps` as a CSS `unicode-range`: sorted, runs joined. */
export function unicodeRange(cps: Iterable<number>): string {
  const sorted = [...new Set(cps)].sort((a, b) => a - b);
  const out: string[] = [];
  const hex = (n: number) => n.toString(16).toUpperCase();
  for (let i = 0; i < sorted.length;) {
    let j = i;
    while (j + 1 < sorted.length && sorted[j + 1] === sorted[j] + 1) j++;
    out.push(i === j ? `U+${hex(sorted[i])}` : `U+${hex(sorted[i])}-${hex(sorted[j])}`);
    i = j + 1;
  }
  return out.join(", ");
}

/** A CSS `unicode-range` (`U+0000-00FF,U+0131`) as a test of a code point;
 * null when it isn't one. */
export function rangeTest(range: string): ((cp: number) => boolean) | null {
  const spans: Array<[number, number]> = [];
  for (const part of range.split(",")) {
    const m = /^\s*U\+([0-9A-Fa-f]{1,6})(?:-([0-9A-Fa-f]{1,6}))?\s*$/.exec(part);
    if (!m) return null;
    spans.push([parseInt(m[1], 16), parseInt(m[2] ?? m[1], 16)]);
  }
  return (cp) => spans.some(([lo, hi]) => cp >= lo && cp <= hi);
}

/** A file on Fontsource's CDN: `<family>@<version>/<file>.woff2`. */
const FILE_URL = /^https:\/\/cdn\.jsdelivr\.net\/fontsource\/fonts\/[a-z0-9-]+@[0-9A-Za-z.-]+\/[a-z0-9-]+\.woff2$/;

/** A family's name as a CSS string. */
function cssName(s: string): string {
  return `"${s.replace(/[\\"]/g, (c) => `\\${c}`).replace(/[\n\r]/g, " ").replace(/</g, "\\3C ")}"`;
}

/** Characters every face is given as well as those it set: the space
 * between words, and the hyphen a browser breaks a word with. */
const ALWAYS = [0x20, 0xa0, 0x2d, 0x2010];

/** The rules linking the faces `used` to Fontsource's files, `lookup`
 * giving its answer for a family (null: none), and the families each part
 * of the page names first. */
export async function linkFonts(
  used: Map<string, FontUse>,
  lookup: (family: string) => Promise<LinkableFamily | null>,
): Promise<FontLinks> {
  const metas = new Map<string, LinkableFamily | null>();
  const rules: string[] = [];
  const linked = new Set<string>();
  const left = new Set<string>();
  const byRole = new Map<Face, Map<string, number>>();
  for (const use of used.values()) {
    for (const [role, n] of use.roles) {
      const counts = byRole.get(role) ?? new Map<string, number>();
      byRole.set(role, counts);
      counts.set(use.family, (counts.get(use.family) ?? 0) + n);
    }
    if (!metas.has(use.family)) {
      const meta = await lookup(use.family);
      // Fontsource's family by that name, not another its id was guessed for.
      metas.set(use.family, meta && meta.family.toLowerCase() === use.family.toLowerCase() ? meta : null);
    }
    const meta = metas.get(use.family);
    const made = meta ? rulesFor(use, meta) : [];
    if (made.length === 0) {
      left.add(use.family);
      continue;
    }
    rules.push(...made);
    linked.add(use.family);
  }
  for (const f of linked) left.delete(f);
  const families: Partial<Record<Face, string[]>> = {};
  for (const [role, counts] of byRole) {
    const names = [...counts.entries()].filter(([n]) => linked.has(n)).sort((a, b) => b[1] - a[1]).map(([n]) => n);
    if (names.length > 0) families[role] = names;
  }
  return { css: [...new Set(rules)].join("\n"), families, left: [...left] };
}

/** The rules for one face: one a script file of Fontsource's that has any
 * character it set, at the weight nearest the face's, in its slant (upright
 * when the family has no italic: the browser slants it). */
function rulesFor(use: FontUse, meta: LinkableFamily): string[] {
  const weights = meta.weights.filter((w) => Number.isInteger(w) && w >= 1 && w <= 1000);
  if (weights.length === 0) return [];
  const weight = weights.reduce((best, w) => (Math.abs(w - use.weight) < Math.abs(best - use.weight) ? w : best));
  const style = use.italic && meta.styles.includes("italic") ? "italic" : "normal";
  const out: string[] = [];
  for (const subset of meta.subsets) {
    const test = rangeTest(meta.unicodeRange?.[subset] ?? "");
    const url = meta.variants[String(weight)]?.[style]?.[subset]?.url?.woff2;
    if (!test || typeof url !== "string" || !FILE_URL.test(url)) continue;
    const chars = [...use.chars, ...ALWAYS].filter(test);
    if (!chars.some((c) => use.chars.has(c))) continue;
    out.push(
      `@font-face { font-family: ${cssName(use.family)}; font-weight: ${weight}; font-style: ${style}; ` +
        `font-display: swap; unicode-range: ${unicodeRange(chars)}; src: url(${url}) format("woff2"); }`,
    );
  }
  return out;
}

/** `stack` (a CSS font stack) with `first` named before it, and not again. */
export function stackWith(first: string[] | undefined, stack: string): string {
  if (!first || first.length === 0) return stack;
  const named = new Set(first.map(cssName));
  const rest = stack.split(/,\s*/).filter((n) => !named.has(n));
  return [...named, ...rest].join(", ");
}
