/**
 * The fonts an HTML export carries, when it carries its pictures too ("Put
 * images in the file"): the faces the editor's typesetter set the document
 * in (as for its PDF), each as an `@font-face` rule whose `unicode-range` is
 * the characters it set. A browser then sets each character in the face the
 * PDF has it in, whatever is installed where the page is read.
 *
 * Only a face its licence lets go whole into a document, read from a file
 * of one face (a browser can't take a collection), and not too big.
 */

// No imports: `export.ts` reads this, and the plugin bundler keeps even a
// type's import, which from `typeset/` would make a cycle.

/** A part of the page, as `typeset/design.ts` names them. */
export type Face = "text" | "heading" | "code";

/** A face the page is set in: its file, the characters it set (code
 * points), and how many it set in each part of the page. */
export type FontUse = { file: TypesetFontFile; chars: Set<number>; roles: Map<Face, number> };

/** What a page carries of its fonts: the rules, and by part of the page
 * the families to name first in its font stack, most used first. `left`:
 * the families it set text in but does not carry, by name. */
export type EmbeddedFonts = { css: string; families: Partial<Record<Face, string[]>>; left: string[] };

/** A face bigger than this is not put in a page. */
export const MAX_FONT_BYTES = 4 * 1024 * 1024;
/** Nor more than this of them in all. */
export const MAX_FONTS_BYTES = 16 * 1024 * 1024;
/** A face bigger than this is carried only for a share of the page's
 * characters (`FEW`): one drawing a symbol or two is left to the reader's
 * fonts. */
export const SMALL_FONT_BYTES = 512 * 1024;
const FEW = 0.01;

/** The faces `res` set the paragraphs of `req` in, by font index, each with
 * the characters it set. A face not read from a file isn't one. */
export function fontsUsed(req: TypesetMeasureRequest, res: TypesetMeasureResult): Map<number, FontUse> {
  const out = new Map<number, FontUse>();
  const files = res.files ?? [];
  res.paragraphs.forEach((p, i) => {
    const spans = req.paragraphs[i]?.spans ?? [];
    for (const seg of p.segments) {
      for (const run of seg.runs) {
        const file = files[run.font];
        if (!file) continue;
        let use = out.get(run.font);
        if (!use) out.set(run.font, (use = { file, chars: new Set(), roles: new Map() }));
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

/** A file's type for a `data:` URL, and the `format()` CSS knows it by. */
function fontType(path: string): { mime: string; format: string } {
  const ext = /\.([a-z0-9]+)$/i.exec(path)?.[1].toLowerCase() ?? "";
  if (ext === "otf") return { mime: "font/otf", format: "opentype" };
  if (ext === "woff2") return { mime: "font/woff2", format: "woff2" };
  if (ext === "woff") return { mime: "font/woff", format: "woff" };
  return { mime: "font/ttf", format: "truetype" };
}

/** A family's name as a CSS string. */
function cssName(s: string): string {
  return `"${s.replace(/[\\"]/g, (c) => `\\${c}`).replace(/[\n\r]/g, " ").replace(/</g, "\\3C ")}"`;
}

/** Characters every face is given as well as those it set: the space
 * between words, and the hyphen a browser breaks a word with. */
const ALWAYS = [0x20, 0xa0, 0x2d, 0x2010];

/** The rules for the faces `used`, read (base64) by `read`, and the
 * families each part of the page names first. */
export async function embedFonts(
  used: Map<number, FontUse>,
  read: (path: string) => Promise<string | null> | string | null,
): Promise<EmbeddedFonts> {
  // One rule a file and slant: a variable face's weights in one, as a range.
  type Rule = { file: TypesetFontFile; weights: number[]; chars: Set<number>; count: number };
  const rules = new Map<string, Rule>();
  const left = new Set<string>();
  const byRole = new Map<Face, Map<string, number>>();
  for (const use of used.values()) {
    const f = use.file;
    for (const [role, n] of use.roles) {
      const counts = byRole.get(role) ?? new Map<string, number>();
      byRole.set(role, counts);
      counts.set(f.family, (counts.get(f.family) ?? 0) + n);
    }
    if (!f.embeddable || f.collection || f.family === "") {
      left.add(f.family);
      continue;
    }
    const key = `${f.path}\u0000${f.italic}\u0000${f.variable ? "v" : f.weight}`;
    const rule = rules.get(key) ?? { file: f, weights: [], chars: new Set<number>(), count: 0 };
    rules.set(key, rule);
    rule.weights.push(f.weight);
    for (const c of use.chars) rule.chars.add(c);
    for (const n of use.roles.values()) rule.count += n;
  }
  const all = [...rules.values()].reduce((n, r) => n + r.count, 0);
  // The most used first, so that what is left out past the limit is least.
  const order = [...rules.values()].sort((a, b) => b.count - a.count);
  const data = new Map<string, string | null>();
  const carried = new Set<string>();
  const css: string[] = [];
  let total = 0;
  for (const rule of order) {
    const f = rule.file;
    if (!data.has(f.path)) {
      const b64 = await read(f.path);
      const size = b64 ? Math.floor(b64.length * 3 / 4) : 0;
      const worth = size <= SMALL_FONT_BYTES || rule.count >= all * FEW;
      const fits = b64 !== null && worth && size <= MAX_FONT_BYTES && total + size <= MAX_FONTS_BYTES;
      data.set(f.path, fits ? b64 : null);
      if (fits) total += size;
    }
    const b64 = data.get(f.path);
    if (!b64) {
      left.add(f.family);
      continue;
    }
    const lo = Math.min(...rule.weights);
    const hi = Math.max(...rule.weights);
    const weight = f.variable && hi > lo ? `${lo} ${hi}` : String(lo);
    const { mime, format } = fontType(f.path);
    css.push(
      `@font-face { font-family: ${cssName(f.family)}; font-weight: ${weight}; ` +
        `font-style: ${f.italic ? "italic" : "normal"}; unicode-range: ${unicodeRange([...rule.chars, ...ALWAYS])}; ` +
        `src: url(data:${mime};base64,${b64}) format("${format}"); }`,
    );
    carried.add(f.family);
  }
  for (const f of carried) left.delete(f);
  const families: Partial<Record<Face, string[]>> = {};
  for (const [role, counts] of byRole) {
    const names = [...counts.entries()].filter(([n]) => carried.has(n)).sort((a, b) => b[1] - a[1]).map(([n]) => n);
    if (names.length > 0) families[role] = names;
  }
  return { css: css.join("\n"), families, left: [...left].filter((n) => n !== "") };
}

/** `stack` (a CSS font stack) with `first` named before it, and not again. */
export function stackWith(first: string[] | undefined, stack: string): string {
  if (!first || first.length === 0) return stack;
  const named = new Set(first.map(cssName));
  const rest = stack.split(/,\s*/).filter((n) => !named.has(n));
  return [...named, ...rest].join(", ");
}
