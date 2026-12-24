/** A Markdown document as HTML, for the export (`markdown_compose/export.ts`). */
import {
  displayWidth, drawKey, drawRequests, formulaLanguages, frontMatter, frontMatterLines, curledFrontMatter, withoutRepeatedTitle, leftAsWritten, imageSourcePath, imageSources, mirrorCss, parseInline, parseMarkdown, pngInfo,
  ansiListing, plainText, printSize, readableOn, readingOrder, renderHtml, spansFromBytes, terminalExportName, textDirection,
  type Block, type Drawing, type Inline,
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

// A drop capital opens a section in the Book and Magazine styles: not a
// paragraph shorter than it, such as a byline under the title.
{
  const long = "word ".repeat(40).trim();
  eq(body(`# Essay\n\n*by Marcus Hale*\n\n${long}`),
    `<h1 id="essay">Essay</h1>\n<p class="short"><em>by Marcus Hale</em></p>\n<p>${long}</p>`, "a short paragraph is marked");
  for (const style of ["book", "magazine"] as const) {
    const page = renderHtml(parseMarkdown("# E\n\ntext"), { title: "t", drawings: new Map(), images: new Map(), style });
    eq(page.includes("h1:not(.title) + p:not(.short)::first-letter"), true, `${style}: no drop capital on a short paragraph`);
  }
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
eq(leftAsWritten(reqs, () => false), 2,
  "with nothing drawn, the diagrams are shown as written; the formulas are set as text");
eq(leftAsWritten(reqs, (key) => key === reqs[2].key), 1, "a drawn diagram is not");
eq(leftAsWritten(drawRequests(parseMarkdown("$$\\begin{aligned} a \\end{aligned}$$"), () => true), () => false), 1,
  "a formula that can't be set as text is");
eq(imageSources(blocks), ["cat.png"], "images");
{
  const html = '<p><img src="a.png" srcset="b.png 2x"></p>\n\ntext <img src=\'c.png\' alt="c">\n\n![d](d.png)';
  eq(imageSources(parseMarkdown(html)), ["a.png", "c.png", "d.png"], "raw HTML's images");
  eq(imageSources(parseMarkdown(html), true), ["a.png", "b.png", "c.png", "d.png"], "with those a browser may choose");
  const raw = "<!-- one\n\n<img src=no.png>\n\n-->\nText\n\n<pre>\n\n# x\n\n</pre>\n";
  eq(parseMarkdown(raw).map((b) => b.t), ["html", "para", "html"], "a comment and a <pre> go past blank lines");
  eq(imageSources(parseMarkdown(raw)), [], "and a comment shows no image");
  const page = body(html, new Map(), new Map([["a.png", "data:a"], ["b.png", "data:b"], ["c.png", "data:c"]]));
  has(page, '<p><img src="data:a" srcset="data:b 2x"></p>', "raw HTML's images in the page");
  has(page, 'text <img src="data:c" alt="c">', "and one in a line of text");
  eq(parseMarkdown('<a href="x">\n<img src="a.png">\n</a>').map((b) => b.t), ["html"], "a tag alone on its line opens HTML");
  eq(parseMarkdown('text\n<b>\nmore').map((b) => b.t), ["para"], "but not in a paragraph");
}
// A document's formulas are drawn by a program as its fences are: its
// install help and trust notice must know of them.
eq(formulaLanguages("Energy: $E = mc^2$, as Einstein had it."), ["math"], "an inline formula is drawn");
eq(formulaLanguages("$$\n\\int_0^1 x\\,dx\n$$"), ["math"], "a display formula is drawn");
eq(formulaLanguages("It costs $5 or so.\n\n```\n$x$\n```\n\nSay `$x$`."), [], "a dollar sign, or one in code, is no formula");
eq(formulaLanguages("From $5-$10, or \\$x\\$."), [], "nor a range of prices, nor escaped dollars");
eq(formulaLanguages("GitLab's $`x^2`$ and $x$ too"), ["math"], "GitLab's inline math is drawn");
eq(formulaLanguages("$x ".repeat(30000)), [], "a long line of dollars is read once, not once a dollar");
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
has(page, `<figure class="figure"><img src="data:image/png;base64,DD" alt="cat">\n<figcaption>cat</figcaption></figure>`, "an image put in the page, its alt text its caption");

// A figure's caption: the image's title, or else its alt text; none for
// an image in a line of text, or one with neither.
has(body(`![A cat](cat.png "Figure 1. The cat, asleep.")`), `<figcaption>Figure 1. The cat, asleep.</figcaption>`, "a figure's title is its caption");
eq(body(`![](cat.png)`), `<figure class="figure"><img src="cat.png" alt=""></figure>`, "an image with neither has no caption");
eq(body(`A cat ![cat](cat.png) here.`).includes("figcaption"), false, "an image in a line of text is no figure");

// Raised and lowered text: HTML's <sup> and <sub>, kept as such.
eq(parseInline("E = mc<sup>2</sup> and H<sub>2</sub>O"), [
  { t: "text", v: "E = mc" }, { t: "sup", c: [{ t: "text", v: "2" }] }, { t: "text", v: " and H" },
  { t: "sub", c: [{ t: "text", v: "2" }] }, { t: "text", v: "O" },
], "sup and sub are raised and lowered text");
eq(parseInline("*the 1<sup>st</sup>*"), [{ t: "em", c: [{ t: "text", v: "the 1" }, { t: "sup", c: [{ t: "text", v: "st" }] }] }], "in emphasis too");
eq(parseInline("a <sup>b"), [{ t: "text", v: "a " }, { t: "html", v: "<sup>" }, { t: "text", v: "b" }], "a tag without its pair stays HTML");
has(body("x<sup>2</sup>"), "x<sup>2</sup>", "the page has them");

// Footnotes: numbered as the text cites them, after the text.
{
  const md = [
    "Water boils[^heat] and freezes.[^cold] Boiling again.[^heat] Not a note: [^none].",
    "",
    "[^cold]: At 0 °C.",
    "[^heat]: At 100 °C, at sea level.",
    "    Less on a mountain.",
    "",
    "    A second paragraph, indented.",
    "[^unused]: Never cited.",
    "[^ibid]: Ibid.",
  ].join("\n");
  const blocks = parseMarkdown(md);
  eq(blocks.length, 2, "the text, then its notes");
  eq((blocks[0] as { c: unknown[] }).c.filter((n) => (n as { t: string }).t === "note"),
    [{ t: "note", n: 1 }, { t: "note", n: 2 }, { t: "note", n: 1 }], "a note's number is the order it is first cited in");
  eq(JSON.stringify(blocks[0]).includes("Not a note: [^none]."), true, "a mark of no note is text");
  const notes = blocks[1] as Extract<Block, { t: "notes" }>;
  eq(notes.items.map((n) => n.n), [1, 2], "the notes cited, in order; one never cited left out");
  eq(notes.items[0].c.map((b) => b.t), ["para", "para"], "a note's lines and its indented paragraphs are its own");
  eq(plainText((notes.items[0].c[0] as { c: Inline[] }).c), "At 100 °C, at sea level. Less on a mountain.", "its first paragraph");
  eq(parseMarkdown("See[^i].\n\n[^i]: Ibid.").length, 2, "a one-word note is a note, not a link's reference");
  const html = body(md);
  has(html, `boils<sup class="note-ref" id="fnref-1"><a href="#fn-1">1</a></sup>`, "the mark links to its note");
  has(html, `again.<sup class="note-ref"><a href="#fn-1">1</a></sup>`, "a second mark of one note, without the first's anchor");
  has(html, `<section class="notes" role="doc-endnotes">\n<ol>\n<li id="fn-1">`, "the notes after the text");
  has(html, `<li id="fn-2">At 0 °C. <a class="note-back" href="#fnref-2">\u21A9\uFE0E</a></li>`, "a note links back to its mark");
  eq(drawRequests(parseMarkdown("A[^m].\n\n[^m]: $x^2$"), () => true).map((r) => r.source), ["x^2"], "a formula in a note is drawn");
}
has(body("```tikz\n\\draw (0,0);\n```"), `<code class="language-tikz">\\draw (0,0);</code>`, "a block not drawn stays code");
has(body("$$x^2$$"), `<div class="math display"><i>x</i><sup>2</sup></div>`, "a formula no program draws is set as text");
has(body("Energy: $E = mc^2$."), `<span class="math"><i>E</i> = <i>mc</i><sup>2</sup></span>`, "an inline one too");
has(body("$$\\begin{aligned} a \\end{aligned}$$"), `<pre class="math"><code>\\begin{aligned} a \\end{aligned}</code></pre>`,
  "one that can't be read as text, as written");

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
eq(termPage("x").includes("var(--"), false, "no CSS variables left");

// The typeset designs: one base, each design only its type.
eq(frontMatter("---\ntitle: \"A: B\"\nauthor:\n  - Ann\n  - name: Bo\ndate: 2026\nlang: de\n---\n# x"),
  { title: "A: B", author: "Ann, Bo", date: "2026", lang: "de" }, "front matter: title, authors, date, language");
eq(frontMatter("---\nauthors: [Ann, Bo]\n---"), { author: "Ann, Bo" }, "front matter: a list of authors");
eq(frontMatter("# no front matter"), {}, "no front matter");
{
  const doc = "---\ntitle: \"I hate   packaging\"\n---\n\n# I hate packaging\n\nAll I wanted.";
  eq(withoutRepeatedTitle(parseMarkdown(doc), frontMatter(doc)).map((b) => b.t), ["para"],
    "a first heading that repeats the front matter's title is left to the title block");
  const other = "---\ntitle: Notes\n---\n# Monday\n\ntext";
  eq(withoutRepeatedTitle(parseMarkdown(other), frontMatter(other)).map((b) => b.t), ["heading", "para"],
    "a first heading of other words stays");
  const later = "---\ntitle: Notes\n---\nintro\n\n# Notes";
  eq(withoutRepeatedTitle(parseMarkdown(later), frontMatter(later)).map((b) => b.t), ["para", "heading"],
    "the title's words as a later heading stay");
  eq(withoutRepeatedTitle(parseMarkdown("# Notes\n\ntext"), {}).map((b) => b.t), ["heading", "para"],
    "without front matter, the first heading is the title and stays");
  eq(withoutRepeatedTitle(parseMarkdown("---\ntitle: Notes\n---\n## Notes"), { title: "Notes" }).map((b) => b.t), ["heading"],
    "a second-level heading is not the title");
  // The heading's quotes are curled as the page's language curls them; the
  // title's are as typed.
  const quoted = "---\ntitle: What's New in \"Fresh\"\n---\n# What's New in \"Fresh\"\n\ntext";
  for (const lang of ["", "en", "de", "fr", "ja"]) {
    eq(withoutRepeatedTitle(parseMarkdown(quoted, lang), frontMatter(quoted)).map((b) => b.t), ["para"],
      `a repeated title with quotes, curled for "${lang}", is still the title`);
  }
  eq(curledFrontMatter({ title: "What's \"New\"", author: "O'Brien", date: "2026" }, ""),
    { title: "What\u2019s \u201CNew\u201D", author: "O\u2019Brien", date: "2026" },
    "the title block's quotes are curled as the text's");
  eq(curledFrontMatter({ title: "What's" }, "he"), { title: "What's" }, "a language that keeps straight marks keeps the title's");
}
{
  // Each line of the front matter, and where its value reads once the key
  // and the quotes are hidden (compose's title block shows just that).
  const src = ["---", 'title: "A: B"', "author:", "  - Ann", "  - name: Bo", "tags: [x, y]  # two", "# note", "---", "# x"];
  const fm = frontMatterLines(src)!;
  eq(fm.map((l) => l.kind), ["fence", "field", "field", "item", "item", "field", "other", "fence"], "front matter lines: their kinds");
  const seen = fm.map((l, k) => (l.shown ? src[k].slice(...l.shown) : null));
  eq(seen, [null, "A: B", null, "Ann", "Bo", "x, y", null, null], "front matter lines: each value as it reads");
  eq(fm[3].key, "author", "an item is of the field above it");
  eq(frontMatterLines(["---", "title: x"]), null, "front matter never closed");
  eq(frontMatterLines(["# Title"]), null, "no front matter lines");
}
eq(parseMarkdown("---\ntitle: T\n---\nbody").length, 1, "front matter is not the document's text");
for (const style of ["book", "article", "modern", "magazine", "document", "terminal"] as const) {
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
has(renderHtml([], { title: "t", drawings: new Map(), images: new Map(), style: "terminal", columns: 20, meta: { title: "T" } }),
  `<h1 class="title">T</h1>\n<div class="rule">${"─".repeat(18)}</div>\n</header>`, "the terminal style's title block, ruled off");
has(renderHtml([], { title: "t", drawings: new Map(), images: new Map(), style: "book" }), `<body class="book">`, "a book's page");
{
  const page = renderHtml([], { title: "t", drawings: new Map(), images: new Map(), style: "magazine" });
  has(page, `<body class="magazine">`, "a magazine's page");
  has(page, "main { column-count: 2;", "a magazine's page: two columns");
  has(page, "header.title-block, h1 { column-span: all;", "a magazine's page: the title and sections span both");
}
has(renderHtml([], { title: "t", drawings: new Map(), images: new Map(), style: "book", meta: { title: "A \"B\"" } }),
  `content: "A \\"B\\""`, "the running title, as a CSS string");
has(renderHtml([], { title: "t", drawings: new Map(), images: new Map(), style: "book", fonts: { text: "Georgia", code: "", size: 16 } }),
  `font-family: "Georgia", "EB Garamond"`, "a chosen face before the design's");
eq(renderHtml([], { title: "t", drawings: new Map(), images: new Map(), lang: "en\"><x" }).includes("<html>"), true,
  "a language that is not one is left out");

// Display math that never closes is text, not the rest of the document.
eq(parseMarkdown("\\[TODO\\] write the intro\n\nSecond paragraph.\n\n# Heading").map((b) => b.t), ["para", "para", "heading"],
  "a line opening with an escaped bracket is text");
eq(parseMarkdown("$$100 is what it costs.\n\nNext").map((b) => b.t), ["para", "para"], "a price is text");
eq(parseMarkdown("Price list:\n$$ signs everywhere\n\nNext").map((b) => b.t), ["para", "para"],
  "an unclosed $$ does not interrupt a paragraph");
eq(parseMarkdown("Text\n$$\nx\n$$\n\nmore").map((b) => b.t), ["para", "math", "para"], "display math closed lines later");
eq(parseMarkdown("$$ x\ny $$").map((b) => b.t === "math" ? b.source : b.t), ["x\ny"], "display math opened and closed mid-line");

// What a document says cannot break out of where it is put.
{
  const page = renderHtml(parseMarkdown("# Closing `</style>` early\n\ntext"), {
    title: "Closing </style><b>x</b> early", drawings: new Map(), images: new Map(), style: "book",
  });
  eq(page.split("</style>").length, 2, "a running title never closes the page's style");
  has(page, `content: "Closing \\3C /style>\\3C b>x\\3C /b> early"`, "the running title, its < escaped");
  has(renderHtml(parseMarkdown("[x](<java\tscript:alert(1)>)"), { title: "t", drawings: new Map(), images: new Map() }),
    `<a href="#">x</a>`, "a script link with a tab in its scheme is dropped");
}

// The local file an image names.
eq(imageSourcePath("img/fig%201.png"), "img/fig 1.png", "a relative path, decoded");
eq(imageSourcePath("C:/pics/a.png"), "C:/pics/a.png", "a Windows path is a path, not a URL");
eq(imageSourcePath("C:\\pics\\a.png"), "C:\\pics\\a.png", "a Windows path with backslashes");
eq(imageSourcePath("file:///home/u/a%20b.png"), "/home/u/a b.png", "a file: URL's path");
eq(imageSourcePath("file:///C:/pics/a.png"), "C:/pics/a.png", "a file: URL of a Windows drive");
eq(imageSourcePath("https://example.com/a.png"), null, "a web address is not a local file");
eq(imageSourcePath("data:image/png;base64,AAAA"), null, "a data: URL is not a local file");

// Front matter: YAML's comments are not values.
eq(frontMatter("---\nauthor: A. Writer        # or a list: [A, B]\ndir: rtl   # right to left\nlang: en # x\n" +
  "title: \"Hash # inside\" # and a comment\ndate: #2026\n---"),
  { title: "Hash # inside", author: "A. Writer", lang: "en", dir: "rtl" }, "front matter: comments left out");
eq(frontMatter("---\nauthors:\n  - Ann # first\n  - Bo\n---"), { author: "Ann, Bo" }, "front matter: a list item's comment");

// A terminal's columns: points and vowel marks take none.
eq(displayWidth("שָׁלוֹם"), 4, "pointed Hebrew: a column a letter");
eq(displayWidth("مَرْحَبًا"), 5, "vocalised Arabic: a column a letter");
eq(displayWidth("e\u0301"), 1, "an accent over a letter");

// Right-to-left documents.
{
  const code = Array.from({ length: 10 }, (_, k) => `const value${k} = computeSomethingLong(${k});`).join("\n");
  eq(readingOrder(`שלום עולם, זו פסקה קצרה.\n\n\`\`\`js\n${code}\n\`\`\`\n\nועוד שורה.\n`, {}, "en").dir, "rtl",
    "a long code block is not counted as the document's text");
  eq(readingOrder("Short English text.\n\n~~~~\nשלום שלום שלום שלום שלום\n~~~\nשלום שלום שלום שלום שלום שלום\n~~~~\n", {}, "en").dir,
    "ltr", "a fence closes only on one as long, of the same character");
}
eq(textDirection("שלום עולם, hello"), "rtl", "mostly Hebrew reads right to left");
eq(textDirection("Fresh הוא עורך טקסט"), "rtl", "a Hebrew sentence that opens with an English name");
eq(textDirection("hello, שלום"), "ltr", "mostly English reads left to right");
eq(textDirection("123 — !"), null, "no letters, no direction");
eq(textDirection("abcd שלום"), null, "as many each way: the page's");
eq(textDirection("שלום רב לצוות של Northwind Readers,"), "rtl",
  "a Hebrew greeting to an English name: most of its words read right to left, though most of its letters are English");
eq(textDirection("The word שלום is how you greet a friend"), "ltr", "an English sentence with a Hebrew word in it");
eq(textDirection("שלום U.S.A."), "rtl", "initials are one word");
eq(readingOrder("שלום רב לצוות של Northwind Readers,", {}, "en").dir, "rtl", "a page reads the way its paragraphs do");
eq(readingOrder("# כותרת\n\nזו פסקה בעברית עם `some_code()` ו-[קישור](https://example.com/long/english/path).\n", {}, "en"),
  { dir: "rtl", joined: false, lang: "he" }, "a Hebrew document: right to left, in Hebrew");
eq(readingOrder("# مرحبا\n\nهذه فقرة بالعربية.\n\n```rust\nfn main() { println!(\"a long english line of code\"); }\n```\n", {}, "en"),
  { dir: "rtl", joined: true, lang: "ar" }, "an Arabic document: right to left, letters joined; code is not counted");
eq(readingOrder("این یک متن فارسی است.", {}, "fa-IR"), { dir: "rtl", joined: true, lang: "fa-IR" },
  "the editor's language when it is written in the document's script");
eq(readingOrder("Plain English text.", {}, "he"), { dir: "ltr", joined: false, lang: undefined },
  "an English document is not in the editor's Hebrew");
eq(readingOrder("Plain English text.", { dir: "rtl" }, "en").dir, "rtl", "the front matter's dir");
// The file's direction as the editor is set to show it, where the front
// matter says none: a Hebrew letter typed in English prose, a page of
// numbers, are still the way the writer set the file to read.
eq(readingOrder("Plain English text.", {}, "en", "rtl").dir, "rtl", "the file is set right to left");
{
  const md = "## כותרת\n\nAn English paragraph.\n";
  const page = (fixedDir: boolean) => renderHtml(parseMarkdown(md), { title: "t", drawings: new Map(), images: new Map(), dir: "rtl", fixedDir });
  has(page(false), `<p dir="ltr">An English paragraph.</p>`, "a page that lets each paragraph read its own way");
  has(page(true), `<p>An English paragraph.</p>`, "the file set right to left: every paragraph reads the page's way");
}
eq(readingOrder("שלום עולם", {}, "en", "ltr").dir, "ltr", "the file is set left to right");
eq(readingOrder("שלום עולם", {}, "en", "auto").dir, "rtl", "automatic: the prose decides");
eq(readingOrder("Plain English text.", { dir: "ltr" }, "en", "rtl").dir, "ltr", "the front matter's dir before the file's");
eq(readingOrder("Plain text.", { lang: "en" }, "en", "rtl").dir, "rtl", "the file's direction before the front matter's lang");
eq(readingOrder("Plain English text.", { lang: "yi" }, "en"), { dir: "rtl", joined: false, lang: "yi" },
  "the front matter's language says the direction");
eq(mirrorCss("ul { padding-left: 1.5em; } p { float: left; text-align: start; margin: 0 0.5em 0 calc(-1 * 2em); }"),
  "ul { padding-right: 1.5em; } p { float: right; text-align: start; margin: 0 calc(-1 * 2em) 0 0.5em; }",
  "a sheet mirrored: sides, values and four-sided margins");
eq(mirrorCss("@page { @bottom-right { content: counter(page); } } a { border-radius: 1px 2px 3px 4px; padding: 1em 2em; }"),
  "@page { @bottom-left { content: counter(page); } } a { border-radius: 2px 1px 4px 3px; padding: 1em 2em; }",
  "page-margin boxes and corners mirrored; two-sided values kept");
{
  const opts = { title: "t", drawings: new Map<string, Drawing>(), images: new Map<string, string>(), lang: "he", dir: "rtl" as const };
  const page = renderHtml(parseMarkdown("# כותרת\n\nפסקה בעברית.\n\nAn English paragraph.\n\n- פריט\n- an item\n\n```\ncode\n```"),
    { ...opts, style: "book" });
  has(page, `<html lang="he" dir="rtl">`, "a right-to-left page");
  has(page, `<p class="short">פסקה בעברית.</p>`, "a block that reads the page's way has no dir of its own");
  has(page, `<p dir="ltr">An English paragraph.</p>`, "an English paragraph on a Hebrew page reads left to right");
  has(renderHtml(parseMarkdown("שלום רב לצוות של Northwind Readers,"), { ...opts, style: "book" }),
    `<p>שלום רב לצוות של Northwind Readers,</p>`, "a Hebrew greeting to an English name reads the page's way");
  const technical = renderHtml(parseMarkdown("הנוסחה $a^2 + b^2 = c^2$ ידועה.\n\nקראו לפונקציה `get_user_by_id(user_id)` עם המזהה."), { ...opts, style: "book" });
  eq(technical.includes(`<p dir="ltr">`), false, "a Hebrew paragraph with a formula or code in it reads the page's way: they are not counted");
  has(renderHtml(parseMarkdown("`get_user_by_id(user_id)`"), { ...opts, style: "book" }), `<p dir="ltr">`, "a paragraph of only code reads its way");
  has(page, `<li><bdi dir="ltr">an item</bdi></li>`, "an English item too, beside its bullet on the right");
  has(renderHtml(parseMarkdown("- פריט\n\n- an item."), { ...opts, style: "book" }), `<li><p><bdi dir="ltr">an item.</bdi></p></li>`,
    "a loose list's English item too");
  has(page, "ul, ol { padding-right: 1.5em; }", "the sheet mirrored: a list's indent on the right");
  has(page, "code, pre, kbd, samp { direction: ltr;", "code reads left to right");
  eq(page.includes("letter-spacing: normal !important"), false, "Hebrew's letters do not join: the design is kept");
  has(renderHtml(parseMarkdown("مرحبا"), { ...opts, lang: "ar", joined: true, style: "book" }),
    "*::first-letter { float: none !important;", "Arabic: no drop capital");
  has(renderHtml(parseMarkdown("שלום"), { ...opts, style: "terminal" }), `<html lang="he" dir="rtl">`, "a right-to-left terminal page");
}

// A PNG's size and resolution.
// 1×1 PNG with pHYs 9449 px/m (240 dpi).
const png = "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAACXBIWXMAACTpAAAk6QFQJOf4AAAAC0lEQVR4nGNgAAIAAAUAAXpeqz8AAAAASUVORK5CYII=";
const info = pngInfo(png);
eq(info && [info.width, info.height, Math.round(info.dpi ?? 0)], [1, 1, 240], "a PNG's size and resolution");
eq(pngInfo("R0lGODlh"), null, "not a PNG");

// A file that isn't Markdown: a listing.
{
  const listing = (source: string, spans: { start: number; end: number; color: string; bold?: boolean }[], numbered: boolean, style?: "book" | "magazine" | "terminal") =>
    renderHtml([{ t: "listing", source, spans, numbered }], { title: "x.py", drawings: new Map(), images: new Map(), style });
  const src = "def f(x):\n    return x < 1\n\nprint(f(2))\n";
  const page = listing(src, [{ start: 0, end: 3, color: "AF00DB", bold: true }, { start: 14, end: 20, color: "098658" }], true);
  has(page, `<pre class="listing numbered"><code><span class="line"><span class="ln" data-n="1"></span><span style="color:#AF00DB;font-weight:bold">def</span> f(x):</span>`,
    "a listing: line 1 numbered, its keyword in its color");
  has(page, `<span class="line"><span class="ln" data-n="2"></span>    <span style="color:#098658">return</span> x &lt; 1</span>`, "a line escaped, its indent kept");
  has(page, `<span class="line"><span class="ln" data-n="3"></span> </span>`, "an empty line keeps its height");
  eq((page.match(/class="line"/g) ?? []).length, 4, "the last newline opens no line");
  has(page, `<body class="article listing">`, "the page knows it is a listing");
  has(listing(src, [], true, "magazine"), "body.listing main { column-count: 1;", "a listing is one column in the magazine");
  const span = listing("ab\ncd", [{ start: 1, end: 4, color: "112233" }], false);
  has(span, `<span class="line">a<span style="color:#112233">b</span></span><span class="line"><span style="color:#112233">c</span>d</span>`,
    "a span across lines is closed and opened again");
  eq(listing("x", [{ start: 0, end: 1, color: "red;}" }], false).includes("red;"), false, "a color that isn't six hex digits is dropped");
  has(listing("plain text", [], false), `<pre class="listing"><code><span class="line">plain text</span></code></pre>`, "plain text: no numbers");
  has(listing("ls", [], false, "terminal"), `<pre class="listing">`, "the terminal style lists too");
  eq(spansFromBytes("aé€😀z", [{ start: 1, end: 3 }, { start: 3, end: 6 }, { start: 6, end: 10 }, { start: 10, end: 11 }]),
    [{ start: 1, end: 2 }, { start: 2, end: 3 }, { start: 3, end: 5 }, { start: 5, end: 6 }], "byte offsets as string indices");
  eq(spansFromBytes("ab", [{ start: 1, end: 99 }]), [{ start: 1, end: 2 }], "past the end: the end");
  eq(ansiListing("a\x1b[1;32mok\x1b[0m b"), { source: "aok b", spans: [{ start: 1, end: 3, color: "0DBC79", bold: true }] },
    "a terminal's green bold word");
  eq(ansiListing("\x1b[38;5;196mR\x1b[38;2;1;2;3mG\x1b[39mx\x1b[38;5;244mg").spans.map((x) => x.color), ["FF0000", "010203", "808080"],
    "256 colors and 24-bit colors");
  const own = Array.from({ length: 16 }, (_, n) => `0000${n.toString(16).padStart(2, "0").toUpperCase()}`);
  eq(ansiListing("\x1b[31mR\x1b[38;5;2mG\x1b[94mB\x1b[38;5;16mk", own).spans.map((x) => x.color), ["000001", "000002", "00000C", "000000"],
    "the 16 are the terminal's own");
  eq(ansiListing("\x1b]0;title\x07$ ls\x1b[K\r\n\x1b[2Jdone\x07").source, "$ ls\ndone", "titles, cursor moves and controls dropped");
  eq(ansiListing("\x1b[1mB\x1b[22mn").spans, [{ start: 0, end: 1, color: "", bold: true }], "bold alone keeps the page's color");
  has(renderHtml([{ t: "listing", ...ansiListing("\x1b[1mB"), numbered: false }], { title: "t", drawings: new Map(), images: new Map() }),
    `<span style="font-weight:bold">B</span>`, "a bold run without a color");
  eq(readableOn("000080", "FFFFFF"), "000080", "a color that reads is kept");
  const pale = readableOn("DCDCAA", "FFFFFF");
  eq(pale !== "DCDCAA" && parseInt(pale.slice(0, 2), 16) < 0x90, true, "a dark theme's pale yellow is darkened for paper");
  const dim = readableOn("101060", "1E1E1E");
  eq(parseInt(dim.slice(4, 6), 16) > 0x60, true, "a dark color is lightened for a dark page");
}

// Straight quotes are set as the document's language's quotation marks.
{
  const text = (md: string, lang?: string) => plainText((parseMarkdown(md, lang)[0] as { c: Inline[] }).c);
  eq(text(`She said "go" and 'stay'.`, "en"), "She said \u201Cgo\u201D and \u2018stay\u2019.", "a quotation opens after a space and closes after a word");
  eq(text(`Don't "*mind*" the '90s, the writers' room.`, "en"),
    "Don\u2019t \u201Cmind\u201D the \u201990s, the writers\u2019 room.", "apostrophes, and a quotation around emphasis");
  eq(text(`"A 'b' c"`, "en"), "\u201CA \u2018b\u2019 c\u201D", "a quotation inside one has the inner marks");
  eq(text(`Er sagte "ja".`, "de"), "Er sagte \u201Eja\u201C.", "German quotes low and high");
  eq(text(`Il a dit "oui".`, "fr"), "Il a dit \u00AB\u202Foui\u202F\u00BB.", "French guillemets, set off");
  eq(text(`צה"ל "שלום"`, "he"), `צה"ל "שלום"`, "Hebrew keeps what was typed: a mark inside a word is gershayim");
  eq(text(`Use \`"x"\` here`, "en"), `Use "x" here`, "code is left as written");
  eq(text(`She said "go".`), `She said "go".`, "without a language asked for, quotes are as typed");
}

// Book indents a paragraph's first line, but not one set in lines of its own.
{
  const html = renderHtml(parseMarkdown("One.\n\nWith thanks,  \nDana"), { title: "t", drawings: new Map(), images: new Map(), style: "book" });
  has(html, "p + p:has(br) { text-indent: 0; }", "a sign-off's paragraph isn't indented");
}

// A terminal's export: named for its program, titled with its tab's label.
eq(terminalExportName("bash \u2014 root@vm: /tmp/demo"), { name: "bash", title: "bash", subtitle: "root@vm: /tmp/demo" },
  "a terminal's program names its export, the rest is its subtitle");
eq(terminalExportName("claude"), { name: "claude", title: "claude" }, "a label with no dash is the whole name");
eq(terminalExportName("a/b: c"), { name: "a_b_ c", title: "a/b: c" }, "what a file name can't hold is replaced");
eq(terminalExportName(""), { name: "terminal", title: "terminal" }, "an unnamed terminal is \"terminal\"");

if (failures > 0) {
  console.log(`${failures} failed`);
  process.exit(1);
}
