/** The fonts an HTML export links to (`markdown_compose/font_links.ts`). */
import { parseMarkdown, renderHtml } from "../markdown_compose/export.ts";
import {
  type FontUse, fontsUsed, type LinkableFamily, linkFonts, rangeTest, stackWith, unicodeRange,
} from "../markdown_compose/font_links.ts";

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
function has(haystack: string, needle: string, name: string): void {
  if (!haystack.includes(needle)) {
    console.log(`FAIL ${name}\n  ${JSON.stringify(needle)} not in\n  ${JSON.stringify(haystack.slice(0, 3000))}`);
    failures++;
  } else {
    console.log(`ok   ${name}`);
  }
}

const font = (family: string, weight = 400, italic = false): TypesetFont =>
  ({ name: family, family, weight, italic, ascent: 0.8, descent: -0.2, capHeight: 0.7, xHeight: 0.5, monospace: false });
const run = (f: number, span: number, text: string): TypesetRun => ({ font: f, span, level: 0, text, glyphs: [], hyphen: [0, 0] });

// Which faces set what, from the measured runs.
{
  const req: TypesetMeasureRequest = {
    styles: {},
    paragraphs: [
      { spans: [{ text: "ab שלום\uFFFC", style: "text-400-n" }, { text: "x", style: "code-400-n" }] },
      { spans: [{ text: "Hi", style: "heading-700-n" }, { text: "c", style: "text-400-n" }] },
    ],
  };
  const res: TypesetMeasureResult = {
    paragraphs: [
      { rtl: false, segments: [{ runs: [run(0, 0, "ab\uFFFC"), run(1, 0, "שלום"), run(2, 1, "x")], space: 0, level: 0, breaks: [], hard: false }] },
      // Two fonts of one face (a family in a file a script): one use.
      { rtl: false, segments: [{ runs: [run(3, 0, "Hi"), run(4, 1, "c")], space: 0, level: 0, breaks: [], hard: false }] },
    ] as unknown as TypesetMeasuredParagraph[],
    fonts: [font("Lora"), font("Noto Serif Hebrew"), font(""), font("Lora", 700), font("Lora")],
    images: [],
  };
  const used = fontsUsed(req, res);
  eq([...used.values()].map((u) => `${u.family} ${u.weight}`), ["Lora 400", "Noto Serif Hebrew 400", "Lora 700"], "faces by family, weight and slant; one with no family is left out");
  eq([...used.values()][0].chars.size, 3, "two fonts of one face are one use");
  eq([...[...used.values()][0].chars], [0x61, 0x62, 0x63], "a picture's place is not a character");
  eq([...[...used.values()][2].roles], [["heading", 2]], "and the part of the page it set them in");
}

eq(unicodeRange([0x63, 0x61, 0x62, 0x5d0, 0x61]), "U+61-63, U+5D0", "unicode-range: runs joined, sorted, once");
eq([rangeTest("U+0000-00FF,U+0131")!(0x131), rangeTest("U+0000-00FF,U+0131")!(0x130)], [true, false], "a unicode-range read");
eq(rangeTest("not a range"), null, "or not");

/** Fontsource's answer for a family, in Latin and Hebrew, at 400 and 700. */
const CDN = "https://cdn.jsdelivr.net/fontsource/fonts/";
function meta(family: string, id: string, styles = ["normal", "italic"]): LinkableFamily {
  const v: LinkableFamily["variants"] = {};
  for (const w of [400, 700]) {
    v[String(w)] = {};
    for (const s of styles) {
      v[String(w)][s] = {};
      for (const sub of ["latin", "hebrew"]) v[String(w)][s][sub] = { url: { woff2: `${CDN}${id}@5.2.0/${sub}-${w}-${s}.woff2` } };
    }
  }
  return {
    family, weights: [400, 700], styles, subsets: ["latin", "hebrew"], variants: v,
    unicodeRange: { latin: "U+0000-00FF,U+2000-206F", hebrew: "U+0590-05FF,U+200C-2010" },
  };
}
const use = (family: string, text: string, roles: Array<[string, number]>, weight = 400, italic = false): FontUse => ({
  family, weight, italic, chars: new Set([...text].map((c) => c.codePointAt(0)!)), roles: new Map(roles) as FontUse["roles"],
});

{
  const asked: string[] = [];
  const out = await linkFonts(new Map([
    ["a", use("Lora", "abc", [["text", 30]])],
    ["b", use("Lora", "d", [["text", 1]], 400, true)],
    ["c", use("Lora", "e", [["heading", 5]], 650)],
    ["d", use("Noto Serif Hebrew", "ש", [["text", 4], ["code", 2]])],
    ["e", use("DejaVu Sans", "g", [["code", 9]])],
    ["f", use("Guessed", "h", [["code", 9]])],
    ["g", use("Noto Serif Hebrew", "ש", [["text", 1]], 400, true)],
  ]), async (family) => {
    asked.push(family);
    if (family === "Lora") return meta("Lora", "lora");
    if (family === "Noto Serif Hebrew") return meta("Noto Serif Hebrew", "noto-serif-hebrew", ["normal"]);
    // A family its id was guessed for, under another name.
    if (family === "Guessed") return meta("Something Else", "guessed");
    return null;
  });
  has(out.css, `@font-face { font-family: "Lora"; font-weight: 400; font-style: normal; font-display: swap; unicode-range: U+20, U+2D, U+61-63, U+A0, U+2010; src: url(${CDN}lora@5.2.0/latin-400-normal.woff2) format("woff2"); }`, "a face's rule: its script's file, for the characters it set");
  has(out.css, `font-style: italic; font-display: swap; unicode-range: U+20, U+2D, U+64, U+A0, U+2010; src: url(${CDN}lora@5.2.0/latin-400-italic.woff2)`, "an italic");
  has(out.css, `font-weight: 700; font-style: normal; font-display: swap; unicode-range: U+20, U+2D, U+65, U+A0, U+2010; src: url(${CDN}lora@5.2.0/latin-700-normal.woff2)`, "the nearest weight the family has");
  has(out.css, `font-family: "Noto Serif Hebrew"; font-weight: 400; font-style: normal; font-display: swap; unicode-range: U+5E9, U+2010; src: url(${CDN}noto-serif-hebrew@5.2.0/hebrew-400-normal.woff2)`, "only the script files with a character it set");
  eq(out.css.includes("noto-serif-hebrew@5.2.0/latin"), false, "not its Latin file");
  eq(out.css.split("@font-face").length - 1, 4, "an upright for a family with no italic, once");
  eq(asked, ["Lora", "Noto Serif Hebrew", "DejaVu Sans", "Guessed"], "each family asked about once");
  eq(out.families, { text: ["Lora", "Noto Serif Hebrew"], heading: ["Lora"], code: ["Noto Serif Hebrew"] }, "the families, most used first, only those linked");
  eq(out.left, ["DejaVu Sans", "Guessed"], "one Fontsource hasn't (or has by another name) is left to the reader's fonts");
}

// A file that isn't on Fontsource's CDN isn't linked.
{
  const m = meta("Lora", "lora");
  m.variants["400"].normal.latin = { url: { woff2: "https://example.com/lora.woff2" } };
  const out = await linkFonts(new Map([["a", use("Lora", "a", [["text", 1]])]]), async () => m);
  eq([out.css, out.left], ["", ["Lora"]], "a file elsewhere isn't linked");
}

eq(stackWith(["A \"B\""], "serif"), `"A \\"B\\"", serif`, "a stack with the linked families first");
eq(stackWith(["Lora"], `"Lora", Georgia, serif`), `"Lora", Georgia, serif`, "named once");
eq(stackWith([], "serif"), "serif", "or as it was");

// The page names them first and has their rules, outside the mirrored sheet.
{
  const html = renderHtml(parseMarkdown("# T\n\ntext `c`"), {
    title: "t", drawings: new Map(), images: new Map(), dir: "rtl",
    fontLinks: { css: `@font-face { font-family: "Lora"; src: url(${CDN}lora@1/left-400-normal.woff2) }`, families: { text: ["Lora"], code: ["Mono X"] }, left: [] },
  });
  has(html, `@font-face { font-family: "Lora"; src: url(${CDN}lora@1/left-400-normal.woff2) }`, "the rules, as written");
  has(html, "font-family: \"Lora\", ", "the text named first");
  has(html, "font-family: \"Mono X\", ", "and the code");
  eq(html.includes("base64"), false, "no font in the page");
}

if (failures > 0) {
  console.log(`${failures} failure(s)`);
  process.exit(1);
}
