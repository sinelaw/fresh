/** A Markdown document as HTML, for the export (`markdown_compose/export.ts`). */
import {
  drawKey, drawRequests, frontMatter, imageSources, parseInline, parseMarkdown, pngInfo, printSize, renderHtml, type Drawing,
  withoutScripts,
} from "../markdown_compose/export.ts";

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
    console.log(`FAIL ${name}\n  ${JSON.stringify(needle)} not in\n  ${JSON.stringify(haystack)}`);
    failures++;
  } else {
    console.log(`ok   ${name}`);
  }
}

/** The page's body, for a document, with these drawings and images. */
function body(md: string, drawings: Map<string, Drawing> = new Map(), images: Map<string, string> = new Map()): string {
  const html = renderHtml(parseMarkdown(md), { title: "t", drawings, images });
  return html.slice(html.indexOf("<main>") + 7, html.indexOf("</main>") - 1);
}

// Inline markup.
eq(body("a *b* **c** ***d*** ~~e~~ `f`"),
  "<p>a <em>b</em> <strong>c</strong> <em><strong>d</strong></em> <del>e</del> <code>f</code></p>", "emphasis and code");
eq(body("snake_case_name and *a **b** c*"), "<p>snake_case_name and <em>a <strong>b</strong> c</em></p>", "intraword _ and nesting");
eq(body("2 * 3 * 4"), "<p>2 * 3 * 4</p>", "a lone * is text");
eq(body("[x](http://a.b \"T\") <https://c.d> see https://e.f."),
  `<p><a href="http://a.b" title="T">x</a> <a href="https://c.d">https://c.d</a> see <a href="https://e.f">https://e.f</a>.</p>`,
  "links");
eq(body("[x][r]\n\n[r]: /u"), `<p><a href="/u">x</a></p>`, "a reference link");
eq(body("a<b & c &amp; <kbd>K</kbd>"), "<p>a&lt;b &amp; c &amp; <kbd>K</kbd></p>", "escaping, entities, inline html");
eq(body("line  \nnext\\\nlast"), "<p>line<br>\nnext<br>\nlast</p>", "hard breaks");
eq(body("\\*not\\* em"), "<p>*not* em</p>", "escapes");
eq(body("[bad](javascript:alert(1))"), `<p><a href="#">bad</a></p>`, "no script links");
eq(parseInline("costs $5 and $10"), [{ t: "text", v: "costs $5 and $10" }], "dollars are not math");
eq(parseInline("$x^2$ and \\(y\\)"),
  [{ t: "math", v: "x^2", display: false }, { t: "text", v: " and " }, { t: "math", v: "y", display: false }], "inline math");

// Blocks.
eq(body("# One #\n\nTwo\n===\n\n## One"), `<h1 id="one">One</h1>\n<h1 id="two">Two</h1>\n<h2 id="one-1">One</h2>`, "headings and anchors");
eq(body("- a\n- b\n  - c\n\n1. x\n2. y"),
  "<ul>\n<li>a</li>\n<li>b\n<ul>\n<li>c</li>\n</ul></li>\n</ul>\n<ol>\n<li>x</li>\n<li>y</li>\n</ol>", "lists, nested");
eq(body("- a\n\n- b"), "<ul class=\"loose\">\n<li><p>a</p></li>\n<li><p>b</p></li>\n</ul>", "a loose list");
eq(body("3. c\n4. d"), `<ol start="3">\n<li>c</li>\n<li>d</li>\n</ol>`, "an ordered list's start");
eq(body("- [x] done\n- [ ] todo"),
  `<ul>\n<li class="task"><input type="checkbox" disabled checked> done</li>\n<li class="task"><input type="checkbox" disabled> todo</li>\n</ul>`,
  "task lists");
eq(body("> quoted\nlazy\n\n> - item"), "<blockquote>\n<p>quoted\nlazy</p>\n</blockquote>\n<blockquote>\n<ul>\n<li>item</li>\n</ul>\n</blockquote>", "block quotes");
eq(body("| a | b |\n|:--|--:|\n| 1 | `x|y` |"),
  `<table>\n<thead>\n<tr><th style="text-align:left">a</th><th style="text-align:right">b</th></tr>\n</thead>\n<tbody>\n<tr><td style="text-align:left">1</td><td style="text-align:right"><code>x|y</code></td></tr>\n</tbody>\n</table>`,
  "tables");
eq(body("```rust\nfn main() {}\n```\n\n    indented"),
  `<pre data-lang="rust"><code class="language-rust">fn main() {}</code></pre>\n<pre><code>indented</code></pre>`, "code");
eq(body("---\ntitle: x\n---\n\ntext\n\n***"), "<p>text</p>\n<hr>", "front matter left out; rules");
eq(body("<div>\n*raw*\n</div>"), "<div>\n*raw*\n</div>", "html blocks as written");

// Drawings: what is asked for, and where it goes.
const doc = "Euler: $e^{i\\pi}+1=0$.\n\n$$\n\\int_0^1 x\\,dx\n$$\n\n```lilypond\n{ c' d' e' }\n```\n\n```mermaid\ngraph TD\n```\n\n```rust\nfn x() {}\n```\n\n![cat](cat.png)";
const blocks = parseMarkdown(doc);
const reqs = drawRequests(blocks, (lang) => lang !== "rust");
eq(reqs.map((r) => [r.lang, r.source, r.inline]), [
  ["math", "e^{i\\pi}+1=0", true],
  ["math", "\\int_0^1 x\\,dx", false],
  ["lilypond", "{ c' d' e' }", false],
  ["mermaid", "graph TD", false],
], "drawings asked for, in order, each language a program draws");
eq(imageSources(blocks), ["cat.png"], "images");
const pic = (src: string): Drawing => ({ kind: "picture", src, width: 100, height: 20 });
const drawings = new Map<string, Drawing>([
  [drawKey("math", "e^{i\\pi}+1=0", true), pic("data:image/png;base64,AA")],
  [drawKey("math", "\\int_0^1 x\\,dx", false), pic("data:image/png;base64,BB")],
  [drawKey("lilypond", "{ c' d' e' }", false), pic("data:image/png;base64,CC")],
  [drawKey("mermaid", "graph TD", false), { kind: "text", text: "┌─┐\n└─┘" }],
]);
const page = body(doc, drawings, new Map([["cat.png", "data:image/png;base64,DD"]]));
has(page, `<img class="math" src="data:image/png;base64,AA" alt="e^{i\\pi}+1=0" width="100" height="20">`, "inline math as a picture");
has(page, `<div class="math display"><img class="math" src="data:image/png;base64,BB"`, "display math as a picture");
has(page, `<figure class="drawing" data-lang="lilypond"><img class="drawing" src="data:image/png;base64,CC"`, "music as a picture");
has(page, `<pre class="drawing" data-lang="mermaid">┌─┐\n└─┘</pre>`, "a text drawing");
has(page, `<code class="language-rust">fn x() {}</code>`, "code no program draws stays code");
has(page, `<p class="figure"><img src="data:image/png;base64,DD" alt="cat"></p>`, "an image put in the page");
has(body("```tikz\n\\draw (0,0);\n```"), `<code class="language-tikz">\\draw (0,0);</code>`, "a block not drawn stays code");
has(body("$$x$$"), `<pre class="math"><code>x</code></pre>`, "a formula not drawn, as written");

// The terminal style: the compose view's page.
function termPage(md: string, columns = 40): string {
  return renderHtml(parseMarkdown(md), {
    title: "t", drawings: new Map(), images: new Map(), style: "terminal", columns,
    fonts: { text: "", code: "Iosevka", size: 16 },
  });
}
function termBody(md: string, columns = 40): string {
  const html = termPage(md, columns);
  return html.slice(html.indexOf("<main>") + 7, html.indexOf("</main>") - 1);
}
has(termBody("| a | bb |\n|---|---:|\n| 1 | 2 |"), `<pre class="table">`, "terminal: a table drawn in lines");
has(termBody("| a | bb |\n|---|---:|\n| 1 | 2 |"), `<span class="rail">│</span> 1 <span class="rail">│</span>  2 <span class="rail">│</span>`,
  "terminal: a table's cells aligned");
has(termBody("```rust\nfn x() {}\n```"), `<span class="rail">│</span>`, "terminal: code framed");
has(termBody("```rust\nfn x() {}\n```"), "┌", "terminal: a frame's top");
has(termBody("---"), `<div class="rule">${"─".repeat(38)}</div>`, "terminal: a rule across the page");
has(termBody("3. c\n4. d"), `style="counter-reset: item 2"`, "terminal: an ordered list's start");
has(termBody("- a\n- [x] b"), `<li class="task"><span class="box">[x]</span> b</li>`, "terminal: a task's box");
has(termPage("x"), `font-family: "Iosevka", `, "terminal: the chosen font first");
has(termPage("x"), "width: 40ch", "terminal: the compose width");
has(termPage("x"), `@media print { body { font-size: ${printSize(16, 40)}px; }`, "terminal: the printed size");
eq(printSize(16, 40), 16, "a narrow page prints at its size");
eq(printSize(16, 80) < 14, true, "a wide page prints smaller, to fit");
eq(termPage("x").includes("var(--"), false, "no CSS variables left (wkhtmltopdf has none)");
has(withoutScripts(termPage("x")), `<head>\n<meta http-equiv="Content-Security-Policy" content="script-src 'none'">`,
  "a page to print refuses scripts");

// The typeset designs: one base, each design only its type.
eq(frontMatter("---\ntitle: \"A: B\"\nauthor:\n  - Ann\n  - name: Bo\ndate: 2026\nlang: de\n---\n# x"),
  { title: "A: B", author: "Ann, Bo", date: "2026", lang: "de" }, "front matter: title, authors, date, language");
eq(frontMatter("---\nauthors: [Ann, Bo]\n---"), { author: "Ann, Bo" }, "front matter: a list of authors");
eq(frontMatter("# no front matter"), {}, "no front matter");
eq(parseMarkdown("---\ntitle: T\n---\nbody").length, 1, "front matter is not the document's text");
for (const style of ["book", "article", "modern", "document"] as const) {
  const page = renderHtml(parseMarkdown("# H\n\ntext"), {
    title: "t", drawings: new Map(), images: new Map(), style, lang: "en",
    meta: { title: "My \"Title\"", author: "Ann" }, extraCss: "h1 { color: var(--mine); }",
  });
  eq(/var\(--(?!mine)/.test(page), false, `${style}: every variable filled in`);
  has(page, `<html lang="en">`, `${style}: the page's language`);
  has(page, `<header class="title-block">\n<h1 class="title">My &quot;Title&quot;</h1>`, `${style}: the title block`);
  has(page, `<p class="author">Ann</p>`, `${style}: the author`);
  has(page, "/* export_css */\nh1 { color: var(--mine); }", `${style}: the user's sheet last, as written`);
}
has(renderHtml([], { title: "t", drawings: new Map(), images: new Map(), style: "book" }), `<body class="book">`, "a book's page");
has(renderHtml([], { title: "t", drawings: new Map(), images: new Map(), style: "book", meta: { title: "A \"B\"" } }),
  `content: "A \\"B\\""`, "the running title, as a CSS string");
has(renderHtml([], { title: "t", drawings: new Map(), images: new Map(), style: "book", fonts: { text: "Georgia", code: "", size: 16 } }),
  `font-family: "Georgia", "EB Garamond"`, "a chosen face before the design's");
eq(renderHtml([], { title: "t", drawings: new Map(), images: new Map(), lang: "en\"><x" }).includes("<html>"), true,
  "a language that is not one is left out");

// A PNG's size and resolution.
// 1×1 PNG with pHYs 9449 px/m (240 dpi).
const png = "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAACXBIWXMAACTpAAAk6QFQJOf4AAAAC0lEQVR4nGNgAAIAAAUAAXpeqz8AAAAASUVORK5CYII=";
const info = pngInfo(png);
eq(info && [info.width, info.height, Math.round(info.dpi ?? 0)], [1, 1, 240], "a PNG's size and resolution");
eq(pngInfo("R0lGODlh"), null, "not a PNG");

if (failures > 0) {
  console.log(`${failures} failed`);
  process.exit(1);
}
