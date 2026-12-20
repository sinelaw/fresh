/** The fonts the export offers to download, and the files that make one
 * (`markdown_compose/font_offer.ts`). */
import type { PageOptions } from "../markdown_compose/export.ts";
import {
  familyOf, filesOf, FONTSOURCE_FILES, fontsourceId, fontsToOffer, type FontsourceFamily, scriptsOf,
} from "../markdown_compose/font_offer.ts";

let failures = 0;
function eq(actual: unknown, expected: unknown, name: string): void {
  const a = JSON.stringify(actual);
  const e = JSON.stringify(expected);
  if (a !== e) {
    console.log(`FAIL ${name}\n  got      ${a}\n  expected ${e}`);
    failures++;
  } else {
    console.log(`ok   ${name}`);
  }
}

const page = (style: PageOptions["style"], fonts?: { text?: string; code?: string }): PageOptions => ({
  title: "t", drawings: new Map(), images: new Map(), style,
  fonts: { text: fonts?.text ?? "", code: fonts?.code ?? "", size: 16 },
});
/** A computer with these families (and Fresh's own JetBrains Mono). */
const has = (...names: string[]) => {
  const set = new Set(["jetbrains mono", ...names.map((n) => n.toLowerCase())]);
  return (f: string) => set.has(f.toLowerCase());
};
const offered = (opts: PageOptions, text: string, installed = has()) =>
  fontsToOffer(opts, scriptsOf(text), installed).map((w) => w.family);

// Scripts with faces of their own.
eq(scriptsOf("plain text"), [], "Latin: none");
eq(scriptsOf("שלום world"), ["hebrew"], "Hebrew");
eq(scriptsOf("مرحبا שלום"), ["hebrew", "arabic"], "both");

eq(fontsourceId("EB Garamond"), "eb-garamond", "a design's face: its id");
eq(fontsourceId("Source Serif 4"), "source-serif-4", "numbers kept");
eq(fontsourceId("  Lora  "), "lora", "a chosen font: its name in lower case");

// Each design's own faces, when nothing before them is installed.
eq(offered(page("book"), "x"), ["EB Garamond"], "Book: its serif (the code's JetBrains Mono is Fresh's own)");
eq(offered(page("book"), "x", has("P052")), ["EB Garamond"], "a face further down doesn't stop the design's own");
eq(offered(page("book"), "x", has("EB Garamond")), [], "installed: nothing");
eq(offered(page("article"), "x"), ["CMU Serif", "CMU Typewriter Text"], "Article: Computer Modern, text and code");
eq(offered(page("article"), "x", has("Latin Modern Roman", "Latin Modern Mono")), [], "Latin Modern installed: nothing");
eq(offered(page("modern"), "x"), ["Inter"], "Modern: Inter, once for text and headings");
eq(offered(page("magazine"), "x"), ["Source Serif 4", "Inter"], "Magazine: its serif and its grotesque");
eq(offered(page("terminal"), "x"), [], "Terminal: the system's monospace, nothing to download");

// Hebrew and Arabic.
eq(offered(page("book"), "שלום"), ["EB Garamond", "Noto Serif Hebrew"], "a Hebrew book: the Hebrew serif too");
eq(offered(page("book"), "שלום", has("EB Garamond", "Noto Serif Hebrew")), [], "its Hebrew face installed: nothing");
eq(offered(page("book"), "שלום", has("EB Garamond", "Frank Ruehl CLM")), ["Noto Serif Hebrew"],
  "a Hebrew face further down doesn't stop the design's own");
eq(offered(page("modern"), "مرحبا", has("Inter")), ["Noto Sans Arabic"], "Modern in Arabic: the Arabic sans");
eq(offered(page("magazine"), "שלום", has("Source Serif 4", "Inter")), ["Noto Serif Hebrew", "Noto Sans Hebrew"],
  "Magazine in Hebrew: both its faces' Hebrew ones");

// A font the user chose.
eq(offered(page("book", { text: "Lora" }), "x"), ["Lora"], "a chosen font not installed: it, not the design's");
eq(offered(page("book", { text: "Lora" }), "x", has("Lora")), [], "a chosen font installed: nothing");
eq(offered(page("terminal", { code: "Fira Code" }), "x"), ["Fira Code"], "Terminal: a chosen font");

// The files of a family.
{
  const url = (w: number, s: string, sub: string) => ({ url: { ttf: `${FONTSOURCE_FILES}x@1/${sub}-${w}-${s}.ttf` } });
  const meta: FontsourceFamily = {
    id: "x", family: "X", license: "OFL-1.1", npmVersion: "1.0.0",
    weights: [400, 500, 700], styles: ["normal", "italic"], subsets: ["latin", "hebrew"],
    variants: {
      "400": { normal: { latin: url(400, "normal", "latin"), hebrew: url(400, "normal", "hebrew") }, italic: { latin: url(400, "italic", "latin") } },
      "500": { normal: { latin: url(500, "normal", "latin") } },
      "700": { normal: { latin: { url: { ttf: "https://example.com/latin-700-normal.ttf" } } } },
    },
  };
  eq(filesOf(meta).map((f) => f.name),
    ["latin-400-normal.ttf", "hebrew-400-normal.ttf", "latin-400-italic.ttf", "latin-500-normal.ttf"],
    "each script, weight and slant there is; 600 as 500, 800 as 700; a file off the CDN left out");
  eq(filesOf({ ...meta, styles: ["normal"] }).some((f) => f.name.includes("italic")), false, "no italics when the family has none");
  eq(filesOf({ ...meta, subsets: ["../etc"], variants: { "400": { normal: { "../etc": url(400, "normal", "latin") } } } }),
    [], "a script that isn't a plain name: left out");
  eq(filesOf({ ...meta, weights: ["1/../../x" as unknown as number] }), [], "a weight that isn't a number: nothing");
  const dots = { url: { ttf: `${FONTSOURCE_FILES}../../npm/evil@1/latin-400-normal.ttf` } };
  eq(filesOf({ ...meta, variants: { "400": { normal: { latin: dots } } } }), [], "a URL that climbs out of the fonts: left out");
  const both = { url: { ttf: `${FONTSOURCE_FILES}x@1/latin-400-normal.ttf`, woff: `${FONTSOURCE_FILES}x@1/latin-400-normal.woff` } };
  eq(filesOf({ ...meta, weights: [400], styles: ["normal"], subsets: ["latin"], variants: { "400": { normal: { latin: both } } } }),
    [{ url: both.url.ttf, name: "latin-400-normal.ttf", woff: { url: both.url.woff, name: "latin-400-normal.woff" } }],
    "its WOFF file too, for when the TrueType one isn't there");
  const badWoff = { url: { ttf: both.url.ttf, woff: "https://example.com/latin-400-normal.woff" } };
  eq(filesOf({ ...meta, weights: [400], styles: ["normal"], subsets: ["latin"], variants: { "400": { normal: { latin: badWoff } } } })[0].woff,
    undefined, "a WOFF file off the CDN: left out");
  eq(familyOf(meta) !== null, true, "an answer with every part: taken");
  eq(familyOf(null), null, "no answer: none");
  eq(familyOf({ license: "OFL-1.1" }), null, "an answer without its files: none");
  eq(familyOf({ ...meta, weights: "400" }), null, "weights not a list: none");
}

if (failures > 0) {
  console.log(`${failures} failure(s)`);
  process.exit(1);
}
