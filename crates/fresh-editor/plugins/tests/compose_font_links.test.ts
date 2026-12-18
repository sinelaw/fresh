/** The fonts an HTML export links to (`markdown_compose/font_links.ts`). */
import { parseMarkdown, renderHtml, type PageOptions } from "../markdown_compose/export.ts";
import { facesOf, FONTSOURCE_CSS, fontLinks } from "../markdown_compose/font_links.ts";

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

const page = (o: Partial<PageOptions>): PageOptions => ({ title: "t", drawings: new Map(), images: new Map(), ...o });
const css = (id: string, w: string) => `${FONTSOURCE_CSS}${id}@5/${w}.css`;
const ids = (links: string[]) => [...new Set(links.map((u) => u.slice(FONTSOURCE_CSS.length).split("@")[0]))].sort();

// The book: EB Garamond for its text and headings, JetBrains Mono for code.
{
  const links = fontLinks(page({ style: "book" }), []);
  eq(ids(links), ["eb-garamond", "jetbrains-mono"], "the book's families");
  for (const w of ["400", "400-italic", "700", "700-italic"]) {
    eq(links.includes(css("eb-garamond", w)), true, `its text at ${w}`);
    eq(links.includes(css("jetbrains-mono", w)), true, `its code at ${w}`);
  }
  eq(links.every((u) => /^https:\/\/cdn\.jsdelivr\.net\/npm\/@fontsource\/[a-z0-9-]+@5\/\d+(-italic)?\.css$/.test(u)), true, "each a Fontsource stylesheet");
  eq([...links].sort(), links, "in order");
  eq(new Set(links).size, links.length, "each once");
}

// A weight the family hasn't: the nearest it has.
{
  const links = fontLinks(page({ style: "article" }), []);
  eq(links.some((u) => u.includes("cmu-serif@5/400")), false, "CMU Serif has no 400");
  eq(links.includes(css("cmu-serif", "500")), true, "its 500 for the text");
}

// The magazine's 900 title and 600 italic headings.
{
  const faces = facesOf(page({ style: "magazine" }));
  eq(faces.get("heading")?.has("900"), true, "the magazine's title weight");
  eq(faces.get("text")?.has("600i"), true, "its italic subheads");
}

// A Hebrew document: the design's Hebrew face too, which has no italic.
{
  const links = fontLinks(page({ style: "book", dir: "rtl" }), ["hebrew"]);
  eq(links.includes(css("noto-serif-hebrew", "400")), true, "the Hebrew face");
  eq(links.some((u) => u.includes("noto-serif-hebrew") && u.includes("italic")), false, "with no italic it hasn't");
  eq(fontLinks(page({ style: "book" }), []).some((u) => u.includes("hebrew")), false, "none for a document without Hebrew");
}

// A font chosen in the dialog, linked by its name's id, at the weights asked.
{
  const links = fontLinks(page({ style: "book", fonts: { text: "Lora", code: "", size: 16 } }), []);
  eq(links.includes(css("lora", "400")), true, "the chosen font");
  eq(links.includes(css("lora", "700-italic")), true, "bold italic too");
  eq(links.some((u) => u.includes("eb-garamond")), false, "not the design's, which it replaces");
  eq(fontLinks(page({ fonts: { text: "\"><script>", code: "", size: 16 } }), []).every((u) => !/[<>"]/.test(u)), true, "a name never breaks out");
}

// The terminal style: no design faces; a chosen code font.
{
  eq(fontLinks(page({ style: "terminal" }), []), [], "nothing of its own");
  eq(ids(fontLinks(page({ style: "terminal", fonts: { text: "", code: "Fira Code", size: 16 } }), [])), ["fira-code"], "its chosen font");
}

// The page has them as `<link>`s in its head; nothing else of a font.
{
  const html = renderHtml(parseMarkdown("# T\n\ntext"), page({ fontLinks: [css("lora", "400"), "javascript:alert(1)", "https://x/\"a"] }));
  has(html, `<link rel="preconnect" href="https://cdn.jsdelivr.net" crossorigin>`, "a connection made early");
  has(html, `<link rel="stylesheet" href="${css("lora", "400")}">`, "the stylesheet");
  eq(html.includes("javascript:"), false, "only https: addresses");
  eq(html.includes("https://x/"), false, "with nothing to escape");
  eq(html.indexOf("<link rel=\"stylesheet\"") < html.indexOf("<style>"), true, "before the page's sheet");
  eq(/@font-face|base64/.test(html), false, "no font in the page");
  eq(renderHtml(parseMarkdown("x"), page({})).includes("<link"), false, "and no links without fonts");
}

if (failures > 0) {
  console.log(`${failures} failure(s)`);
  process.exit(1);
}
