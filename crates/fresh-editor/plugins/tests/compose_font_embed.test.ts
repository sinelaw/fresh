/** The fonts an HTML export carries (`markdown_compose/font_embed.ts`). */
import { parseMarkdown, renderHtml } from "../markdown_compose/export.ts";
import {
  embedFonts, type FontUse, fontsUsed, MAX_FONT_BYTES, SMALL_FONT_BYTES, stackWith, unicodeRange,
} from "../markdown_compose/font_embed.ts";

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
    console.log(`FAIL ${name}\n  ${JSON.stringify(needle)} not in\n  ${JSON.stringify(haystack.slice(0, 2000))}`);
    failures++;
  } else {
    console.log(`ok   ${name}`);
  }
}

const file = (o: Partial<TypesetFontFile>): TypesetFontFile => ({
  path: "/f/a.ttf", family: "Lora", weight: 400, italic: false, variable: false, collection: false, embeddable: true, ...o,
});
const run = (font: number, span: number, text: string): TypesetRun => ({ font, span, level: 0, text, glyphs: [], hyphen: [0, 0] });

// Which faces set what, from the measured runs.
{
  const req: TypesetMeasureRequest = {
    styles: {},
    paragraphs: [
      { spans: [{ text: "ab שלום\uFFFC", style: "text-400-n" }, { text: "x", style: "code-400-n" }] },
      { spans: [{ text: "Hi", style: "heading-700-n" }] },
    ],
  };
  const res: TypesetMeasureResult = {
    paragraphs: [
      { segments: [{ runs: [run(0, 0, "ab\uFFFC"), run(1, 0, "שלום"), run(2, 1, "x")], space: 0, level: 0, breaks: [], hard: false }] },
      { segments: [{ runs: [run(3, 0, "Hi")], space: 0, level: 0, breaks: [], hard: false }] },
    ] as unknown as TypesetMeasuredParagraph[],
    fonts: [],
    images: [],
    files: [file({}), file({ path: "/f/h.ttf", family: "Noto Sans Hebrew" }), null, file({ weight: 700, path: "/f/b.ttf" })],
  };
  const used = fontsUsed(req, res);
  eq([...used.keys()], [0, 1, 3], "a face not from a file is left out");
  eq([...used.get(1)!.chars], [..."שלום"].map((c) => c.codePointAt(0)), "a face's characters");
  eq([...used.get(0)!.roles], [["text", 2]], "and the part of the page it set them in");
  eq([...used.get(0)!.chars], [0x61, 0x62], "a picture's place is not a character");
  eq([...used.get(3)!.roles], [["heading", 2]], "headings");
}

eq(unicodeRange([0x63, 0x61, 0x62, 0x5d0, 0x61]), "U+61-63, U+5D0", "unicode-range: runs joined, sorted, once");

// The rules, and the families named first.
{
  const use = (f: TypesetFontFile, text: string, roles: Array<[string, number]>): FontUse => ({
    file: f, chars: new Set([...text].map((c) => c.codePointAt(0)!)), roles: new Map(roles) as FontUse["roles"],
  });
  const read: Record<string, string | null> = {
    "/f/a.ttf": "QUFB", "/f/b.otf": "QkJC", "/f/v.ttf": "VlZW", "/f/h.ttf": "SEhI", "/f/r.ttf": "UlJS", "/f/c.ttc": "Q0ND",
  };
  const reads: string[] = [];
  const out = await embedFonts(new Map([
    [0, use(file({}), "abc", [["text", 30]])],
    [1, use(file({ path: "/f/b.otf", italic: true }), "d", [["text", 1]])],
    [2, use(file({ path: "/f/v.ttf", family: "Inter", variable: true, weight: 400 }), "e", [["heading", 5]])],
    [3, use(file({ path: "/f/v.ttf", family: "Inter", variable: true, weight: 700 }), "f", [["heading", 4]])],
    [4, use(file({ path: "/f/h.ttf", family: "Noto Sans Hebrew" }), "ש", [["text", 4], ["code", 2]])],
    [5, use(file({ path: "/f/r.ttf", family: "Closed", embeddable: false }), "g", [["code", 9]])],
    [6, use(file({ path: "/f/c.ttc", family: "Coll", collection: true }), "h", [["code", 9]])],
  ]), (p) => {
    reads.push(p);
    return read[p] ?? null;
  });
  has(out.css, `@font-face { font-family: "Lora"; font-weight: 400; font-style: normal; unicode-range: U+20, U+2D, U+61-63, U+A0, U+2010; src: url(data:font/ttf;base64,QUFB) format("truetype"); }`, "a face's rule");
  has(out.css, `font-family: "Lora"; font-weight: 400; font-style: italic;`, "an italic");
  has(out.css, `url(data:font/otf;base64,QkJC) format("opentype")`, "an OpenType file");
  has(out.css, `font-family: "Inter"; font-weight: 400 700;`, "a variable face's weights in one rule");
  eq(out.css.split("@font-face").length - 1, 4, "one rule a file and slant");
  eq(reads.includes("/f/r.ttf") || reads.includes("/f/c.ttc"), false, "what can't be carried isn't read");
  eq(out.families, { text: ["Lora", "Noto Sans Hebrew"], heading: ["Inter"], code: ["Noto Sans Hebrew"] }, "the families, most used first, only those carried");
  eq(out.left.sort(), ["Closed", "Coll"], "a restricted face and a collection are left out");
}

// Past the limits.
{
  const big = "A".repeat(Math.ceil(MAX_FONT_BYTES * 4 / 3) + 8);
  const out = await embedFonts(new Map([
    [0, { file: file({}), chars: new Set([0x61]), roles: new Map([["text", 1]]) } as FontUse],
  ]), () => big);
  eq([out.css, out.families, out.left], ["", {}, ["Lora"]], "a face too big stays out");
  const none = await embedFonts(new Map([
    [0, { file: file({}), chars: new Set([0x61]), roles: new Map([["text", 1]]) } as FontUse],
  ]), () => null);
  eq(none.left, ["Lora"], "one that can't be read too");

  // A big face for a symbol or two stays out; for much of the page, it's carried.
  const bigger = "A".repeat(Math.ceil(SMALL_FONT_BYTES * 4 / 3) + 8);
  const symbols = await embedFonts(new Map([
    [0, { file: file({}), chars: new Set([0x61]), roles: new Map([["text", 500]]) } as FontUse],
    [1, { file: file({ path: "/f/sym.ttf", family: "Symbols" }), chars: new Set([0x2610]), roles: new Map([["text", 2]]) } as FontUse],
  ]), (p) => (p === "/f/sym.ttf" ? bigger : "QUFB"));
  eq([symbols.families, symbols.left], [{ text: ["Lora"] }, ["Symbols"]], "a big face for two symbols stays out");
  const much = await embedFonts(new Map([
    [0, { file: file({}), chars: new Set([0x61]), roles: new Map([["text", 500]]) } as FontUse],
    [1, { file: file({ path: "/f/sym.ttf", family: "Symbols" }), chars: new Set([0x2610]), roles: new Map([["text", 50]]) } as FontUse],
  ]), (p) => (p === "/f/sym.ttf" ? bigger : "QUFB"));
  eq(much.families, { text: ["Lora", "Symbols"] }, "but not one that sets much of it");
}

eq(stackWith(["A \"B\""], "serif"), `"A \\"B\\"", serif`, "a stack with the carried families first");
eq(stackWith(["Lora"], `"Lora", Georgia, serif`), `"Lora", Georgia, serif`, "named once");
eq(stackWith([], "serif"), "serif", "or as it was");

// The page names them first and carries their rules, outside the mirrored sheet.
{
  const html = renderHtml(parseMarkdown("# T\n\ntext `c`"), {
    title: "t", drawings: new Map(), images: new Map(), dir: "rtl",
    embeddedFonts: { css: "@font-face { font-family: \"Lora\"; src: url(data:font/ttf;base64,left) }", families: { text: ["Lora"], code: ["Mono X"] }, left: [] },
  });
  has(html, "@font-face { font-family: \"Lora\"; src: url(data:font/ttf;base64,left) }", "the rules, as written");
  has(html, "font-family: \"Lora\", ", "the text named first");
  has(html, "font-family: \"Mono X\", ", "and the code");
}

if (failures > 0) {
  console.log(`${failures} failure(s)`);
  process.exit(1);
}
