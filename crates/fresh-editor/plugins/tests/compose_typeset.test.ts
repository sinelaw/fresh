/** The editor's own page layout for the export (`markdown_compose/typeset/`),
 * against a stand-in for the editor's measuring: every character half an em
 * wide, words broken at spaces, Hebrew letters right to left. */
import { drawKey, parseMarkdown, type PageOptions } from "../markdown_compose/export.ts";
import { fill } from "../markdown_compose/typeset/flow.ts";
import { typesetDocument } from "../markdown_compose/typeset/index.ts";
import { columnWidths } from "../markdown_compose/typeset/tables.ts";
import type { FlowLine } from "../markdown_compose/typeset/draw.ts";
import { specFor } from "../markdown_compose/typeset/design.ts";
import { setParagraph } from "../markdown_compose/typeset/paragraph.ts";
import { Collector, Measured } from "../markdown_compose/typeset/text.ts";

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
function ok(cond: boolean, name: string): void {
  eq(cond, true, name);
}

const HEBREW = /[\u0590-\u05FF]/;
const ADVANCE = 0.5;

/** Measures as the editor would, roughly: one face, every character half
 * an em; a segment a word and the spaces after it; a word of six letters
 * or more in a paragraph that asks may be hyphenated in its middle. */
async function fakeMeasure(req: TypesetMeasureRequest): Promise<TypesetMeasureResult> {
  const paragraphs = req.paragraphs.map((p): TypesetMeasuredParagraph => {
    const rtl = p.dir === "rtl" || (p.dir !== "ltr" && HEBREW.test(p.spans.map((s) => s.text).join("").replace(/[^\p{L}]/gu, "").charAt(0)));
    const segments: TypesetSegment[] = [];
    let cur: TypesetSegment = { runs: [], space: 0, spaceLevel: rtl ? 1 : 0, hyphens: [], hard: false };
    const flush = (hard: boolean) => {
      cur.hard = hard;
      if (cur.runs.length > 0 || hard || cur.space > 0) segments.push(cur);
      cur = { runs: [], space: 0, spaceLevel: rtl ? 1 : 0, hyphens: [], hard: false };
    };
    p.spans.forEach((span, si) => {
      for (const ch of span.text) {
        if (ch === "\n") {
          flush(true);
          continue;
        }
        if (ch === " ") {
          cur.space += 0.25;
          continue;
        }
        const level = HEBREW.test(ch) ? 1 : rtl && !/[\p{L}\p{N}]/u.test(ch) ? 1 : rtl ? 2 : 0;
        if (cur.space > 0) {
          // A space between two words of one direction is theirs (the
          // bidirectional algorithm's rule N1); else the paragraph's.
          const before = cur.runs[cur.runs.length - 1]?.level;
          if (before === level) cur.spaceLevel = level;
          flush(false);
        }
        let run = cur.runs[cur.runs.length - 1];
        if (!run || run.span !== si || run.level !== level) {
          run = { font: 0, span: si, level, text: "", glyphs: [], hyphen: [1, 0.3] };
          cur.runs.push(run);
        }
        run.glyphs.push([ch.codePointAt(0)!, ADVANCE, 0, 0, run.text.length]);
        run.text += ch;
      }
    });
    flush(false);
    if (p.hyphenate) {
      for (const seg of segments) {
        seg.runs.forEach((run, ri) => {
          if (run.level === 0 && /^[a-z]{6,}$/.test(run.text)) seg.hyphens.push([ri, Math.floor(run.text.length / 2)]);
        });
      }
    }
    // Right-to-left runs' glyphs are drawn last letter first.
    for (const seg of segments) for (const run of seg.runs) if (run.level % 2 === 1) run.glyphs.reverse();
    return { rtl, segments };
  });
  return {
    paragraphs,
    fonts: [{ name: "Fake", ascent: 0.8, descent: -0.2, capHeight: 0.7, xHeight: 0.5, monospace: true }],
    // An SVG is not read.
    images: (req.images ?? []).map((src) => (src.startsWith("data:image/svg") ? null : { width: 200, height: 100 })),
  };
}

const opts = (o: Partial<PageOptions> = {}): PageOptions => ({ title: "t", drawings: new Map(), images: new Map(), ...o });
const glyphTexts = (page: TypesetPage) =>
  page.items.filter((i): i is Extract<TypesetItem, { t: "glyphs" }> => i.t === "glyphs");
/** Each baseline's text, top to bottom, its runs left to right. */
function linesOf(page: TypesetPage): string[] {
  const rows = new Map<number, { x: number; s: string }[]>();
  for (const g of glyphTexts(page)) {
    const y = Math.round(g.y * 10) / 10;
    const s = g.glyphs.map((x) => String.fromCodePoint(x[0])).join("");
    if (!rows.has(y)) rows.set(y, []);
    rows.get(y)!.push({ x: g.x, s });
  }
  return [...rows.entries()].sort((a, b) => a[0] - b[0]).map(([, r]) => r.sort((a, b) => a.x - b.x).map((p) => p.s).join(" "));
}

const words = (n: number) => Array.from({ length: n }, (_, i) => ["alpha", "beta", "gamma", "delta"][i % 4]).join(" ");

// ---------------------------------------------------------------- columns of a table

eq(columnWidths([10, 20], [5, 5], 100, false), [10, 20], "a table with room keeps its columns' widths");
eq(columnWidths([10, 30], [5, 5], 80, true), [20, 60], "a table across the page shares the room out");
eq(columnWidths([50, 50], [10, 30], 60, false).map(Math.round), [23, 37], "without room, a column keeps its widest word and a share");

// ---------------------------------------------------------------- columns and pages

const line = (h: number, canBreak = true, before = 0): FlowLine => ({ h, before, canBreak, items: [] });
{
  const ls = [line(10), line(10), line(10), line(10, false), line(10)];
  const f = fill(ls, 0, ls.length, 35, 2, true);
  eq(f.cols, [[0, 1], [2, 3, 4]], "a column ends before a line that may begin one, not after a heading");
  const g = fill([line(10), line(10), line(10, false), line(10)], 0, 4, 25, 1, true);
  eq(g.next, 1, "lines that keep together go on together; the column ends before them");
  eq(fill([line(50)], 0, 1, 20, 1, false).next, 0, "a line too tall for what is left of a page waits for the next");
  eq(fill([line(50)], 0, 1, 20, 1, true).next, 1, "on an empty page, it goes in anyway");
  eq(fill([line(10), line(10, true, 8)], 0, 2, 100, 1, true).heights, [28], "the space before a line counts, except at a column's top");
}

// ---------------------------------------------------------------- whole documents

const run = async () => {
  // A justified paragraph fills its lines to the column's width.
  {
    const req = await typesetDocument(parseMarkdown(words(1200)), opts({ style: "article" }), fakeMeasure);
    ok(req.pages.length >= 2, "a long paragraph runs on to a second page");
    const page = req.pages[0];
    const rows = new Map<number, Extract<TypesetItem, { t: "glyphs" }>[]>();
    for (const g of glyphTexts(page)) rows.set(g.y, [...(rows.get(g.y) ?? []), g]);
    const spans = [...rows.values()].filter((r) => r.length > 1).map((r) => {
      const last = r.reduce((a, b) => (a.x > b.x ? a : b));
      return Math.round(last.x + last.glyphs.reduce((s, g) => s + g[1], 0) * last.size - Math.min(...r.map((g) => g.x)));
    });
    ok(spans.length > 10 && new Set(spans.slice(0, -1)).size === 1, "every justified line but the last is as wide as the others");
    const folio = linesOf(page).pop();
    eq(folio, "1", "the page's number at its foot");
  }

  // A paragraph `w` points wide, justified or not, each line's text.
  const setLines = async (text: string, w: number, justify = true) => {
    const c = new Collector({ text: ["Fake"], heading: ["Fake"], code: ["Fake"] });
    const id = c.para([{ text, attrs: { face: "text", size: 10, color: "000000" } }], { lang: "en", hyphenate: true, dir: "ltr" });
    const m = new Measured(c, await fakeMeasure(c.request()));
    return setParagraph(m, id, { width: () => w, justify, align: "start" })
      .map((l) => l.pieces.map((p) => (p.kind === "text" ? p.text.slice(0, p.end) : "")).join(" "));
  };
  {
    // As TeX sets them: no hyphen where the spacing is fine without one,
    const plain = await setLines("a shimmered considerably the the river to a of river remembered garden to the beautifully quietly", 314);
    ok(plain.every((l) => !l.endsWith("-")), `no word is hyphenated when the lines space well without it: ${JSON.stringify(plain)}`);
    // and not so that a word's tail is the paragraph's last line.
    const tail = await setLines("a remembered garden to quietly beautifully garden beautifully in morning morning we morning in a morning", 237, false);
    const last = tail[tail.length - 1];
    ok(!tail[tail.length - 2].endsWith("-") || last.includes(" "), `a word's tail isn't the last line alone: ${JSON.stringify(tail)}`);
    // Nor is a last line left empty to dodge that.
    const full = await setLines("a considerably remembered shimmered we garden considerably of considerably the the to remembered light to considerably considerably garden the", 342);
    ok(full.every((l) => l !== ""), `no line is empty: ${JSON.stringify(full)}`);
  }

  // A page alone has no number: no "1" under a flyer.
  {
    const req = await typesetDocument(parseMarkdown("A flyer."), opts({ style: "article" }), fakeMeasure);
    eq(linesOf(req.pages[0]), ["A flyer."], "a one-page document has no page number");
  }

  // A text font chosen for Magazine leaves its headline in its own sans.
  {
    const spec = specFor(opts({ style: "magazine", fonts: { text: "Lora", code: "", size: 0 } }));
    ok(spec.families.text[0] === "Lora" && spec.families.heading[0] !== "Lora" && spec.families.heading.includes("Lora"),
      "the style's heading face stays, the chosen text face behind it");
    const book = specFor(opts({ style: "book", fonts: { text: "Lora", code: "", size: 0 } }));
    eq(book.families.heading[0], "Lora", "a style whose headings are in its text face has them in the chosen one");
  }

  // Book indents a paragraph's first line, but not one set in lines of its
  // own: a sign-off's name lines up under its greeting.
  {
    const req = await typesetDocument(parseMarkdown("Thank you for the letter.\n\nWith thanks,  \nDana"), opts({ style: "book" }), fakeMeasure);
    const g = glyphTexts(req.pages[0]);
    const x = (word: string) => g.find((i) => i.glyphs.map((q) => String.fromCodePoint(q[0])).join("") === word)!.x;
    eq(x("With"), x("Dana"), "a sign-off's first line isn't indented");
  }

  // Hyphens: a word broken across lines ends in a hyphen that copies as one.
  {
    const req = await typesetDocument(parseMarkdown("internationalization ".repeat(60)), opts({ style: "magazine", lang: "en" }), fakeMeasure);
    const hy = req.pages.flatMap((p) => glyphTexts(p)).filter((g) => g.text === "-");
    ok(hy.length > 0, "a justified page hyphenates");
    ok(hy.every((g) => g.glyphs.length === 1 && g.glyphs[0][0] === 1), "a hyphen is the run's hyphen glyph, its text \"-\"");
    const heads = req.pages.flatMap((p) => glyphTexts(p)).filter((g) => g.end !== undefined);
    ok(heads.length > 0 && heads.every((g) => g.end === 10), "a word's first half copies only as far as the hyphen");
  }

  // Headings: an anchor, an outline entry, and links to them.
  {
    const md = "# One\n\nSee [two](#two-parts).\n\n## Two parts\n\ntext\n\n[out](https://example.com) [here](other.md)";
    const req = await typesetDocument(parseMarkdown(md), opts({ style: "modern" }), fakeMeasure);
    const items = req.pages[0].items;
    eq(items.filter((i) => i.t === "anchor").map((i) => (i as { name: string }).name), ["one", "two-parts"], "each heading has the HTML page's anchor");
    eq(req.outline!.map((o) => [o.title, o.level, o.page]), [["One", 1, 0], ["Two parts", 2, 0]], "the outline lists the headings");
    eq(items.filter((i) => i.t === "link").map((i) => (i as { href: string }).href), ["#two-parts", "https://example.com"],
      "links go to a heading or a URL; a path beside the document has none");
  }

  // The magazine: two columns, its headline across them.
  {
    const md = `---\ntitle: Paper\n---\n\n# Head\n\n${words(150)}\n\n${words(150)}`;
    const req = await typesetDocument(parseMarkdown(md), opts({ style: "magazine", meta: { title: "Paper" } }), fakeMeasure);
    const page = req.pages[0];
    const xs = new Set(glyphTexts(page).filter((g) => g.size < 10).map((g) => Math.round(g.x / 100)));
    ok(xs.size >= 2, "the text runs in two columns");
    const head = glyphTexts(page).find((g) => g.glyphs.map((x) => String.fromCodePoint(x[0])).join("") === "Head")!;
    ok(head.size > 15, "the section's heading is set large");
    const rule = page.items.find((i) => i.t === "rect" && i.w < 1 && i.h > 50);
    ok(rule !== undefined, "a rule between the columns");
    eq(req.title, "Paper", "the PDF is titled from the front matter");
  }

  // Right to left: lines read from the right, a Hebrew word's letters reversed.
  {
    const req = await typesetDocument(parseMarkdown("שלום עולם abc"), opts({ style: "article", dir: "rtl" }), fakeMeasure);
    const g = glyphTexts(req.pages[0]).filter((x) => x.size > 9);
    const shalom = g.find((x) => x.text === "שלום")!;
    const abc = g.find((x) => x.text === "abc")!;
    ok(shalom.x > abc.x, "the first word of a right-to-left line is at its right");
    eq(String.fromCodePoint(shalom.glyphs[0][0]), "ם", "a right-to-left word's glyphs are drawn from its last letter");
  }

  // A list in a right-to-left document: an item in English still sits
  // beside its bullet, on the right, as the Hebrew one does.
  {
    const req = await typesetDocument(parseMarkdown("- שלום\n- abc"), opts({ style: "article", dir: "rtl" }), fakeMeasure);
    const g = glyphTexts(req.pages[0]).filter((x) => x.size > 9);
    const bullets = g.filter((x) => x.text === "\u2022").sort((a, b) => a.y - b.y);
    const shalom = g.find((x) => x.text === "שלום")!;
    const abc = g.find((x) => x.text === "abc")!;
    const end = (x: { x: number; size: number; glyphs: unknown[] }) => x.x + x.glyphs.length * ADVANCE * x.size;
    eq(bullets.length, 2, "both items have their bullets");
    ok(bullets[1].x > abc.x, "the English item's bullet is at its right");
    eq(Math.round(end(abc)), Math.round(end(shalom)), "it ends where the Hebrew item ends, beside its bullet");
  }

  // Words of English in a right-to-left paragraph: read left to right,
  // in their order, on a line of their own as among Hebrew words.
  {
    const req = await typesetDocument(parseMarkdown("- third item in English\n\nשלום big world עולם"), opts({ style: "article", dir: "rtl" }), fakeMeasure);
    const rows = linesOf(req.pages[0]).filter((r) => r !== "");
    ok(rows.includes("third item in English •"), "an English item of a right-to-left list keeps its words' order");
    ok(rows.includes("םלוע big world םולש"), "so do English words among Hebrew ones");
    // A Hebrew paragraph run on in English: its later lines, all English,
    // read in order.
    const long = await typesetDocument(parseMarkdown(`שלום ${words(60)}`), opts({ style: "article", dir: "rtl" }), fakeMeasure);
    const later = linesOf(long.pages[0]).filter((r) => r !== "").slice(1, -1);
    ok(later.length > 0 && later.every((r) => words(60).includes(r)), "a right-to-left paragraph's lines all in English keep its words' order");
  }

  // A paragraph's direction is its letters' (as the HTML page has it), not
  // its first letter's: an English sentence with a Hebrew word first reads
  // left to right in a right-to-left document, and the other way about.
  {
    const req = await typesetDocument(parseMarkdown("שלום means hello in Hebrew\n\nFresh הוא עורך טקסט נהדר"), opts({ style: "article", dir: "rtl" }), fakeMeasure);
    const rows = linesOf(req.pages[0]).filter((r) => r !== "");
    ok(rows.includes("םולש means hello in Hebrew"), "a mostly English paragraph reads left to right");
    ok(rows.includes("רדהנ טסקט ךרוע אוה Fresh"), "a mostly Hebrew one right to left");
    // Hebrew is written without most of its vowels, so a greeting to an
    // English name can have more English letters than Hebrew ones: its
    // words still read right to left.
    const greeting = await typesetDocument(parseMarkdown("שלום רב לצוות של Northwind Readers,"), opts({ style: "article", dir: "rtl" }), fakeMeasure);
    ok(linesOf(greeting.pages[0]).includes(", Northwind Readers לש תווצל בר םולש"), "a greeting to an English name reads right to left");
    // Code in a Hebrew sentence is not counted for its direction.
    const code = await typesetDocument(parseMarkdown("קראו לפונקציה `get_user_by_id(user_id)` עם המזהה."), opts({ style: "article", dir: "rtl" }), fakeMeasure);
    const cg = glyphTexts(code.pages[0]);
    ok(cg.find((x) => x.text === "קראו")!.x > cg.find((x) => x.text === "עם")!.x, "a Hebrew sentence with code in it reads right to left");
  }

  // A file set to read right to left in the editor reads so throughout,
  // a mostly English paragraph included, as the editor shows it.
  {
    const md = "שלום means hello in Hebrew";
    const fixed = await typesetDocument(parseMarkdown(md), opts({ style: "article", dir: "rtl", fixedDir: true }), fakeMeasure);
    // The Hebrew word first, at the right; the English words after it, in
    // their order.
    ok(linesOf(fixed.pages[0]).includes("means hello in Hebrew םולש"), "the file set right to left: every paragraph reads so");
  }

  // A drop capital opens a section's first paragraph, but not one shorter
  // than the capital, such as a byline under the title.
  {
    const req = await typesetDocument(parseMarkdown(`# On Walking\n\n*by Marcus Hale*\n\n# Morning\n\n${words(80)}`), opts({ style: "book" }), fakeMeasure);
    const g = glyphTexts(req.pages[0]);
    const big = (t: string) => g.some((x) => x.text === t && x.size > 20);
    ok(linesOf(req.pages[0]).includes("by Marcus Hale") && !big("b"), "a one-line byline is set whole, without a capital");
    ok(big("a") && linesOf(req.pages[0]).some((r) => r.startsWith("lpha beta")), "a section's long first paragraph opens with one");
  }

  // A formula no program drew is set as text: its variables in italic,
  // its scripts smaller and raised or lowered; a display formula centred.
  {
    const req = await typesetDocument(parseMarkdown("Energy is $mc^2$ here.\n\n$$s_p$$"), opts({ style: "article" }), fakeMeasure);
    const g = glyphTexts(req.pages[0]);
    const mc = g.find((x) => x.text === "mc")!;
    const two = g.find((x) => x.text === "2")!;
    const s = g.find((x) => x.text === "s")!;
    const p = g.find((x) => x.text === "p")!;
    ok(mc !== undefined && two.size < mc.size && two.y < mc.y, "a superscript, smaller and raised");
    ok(p.size < s.size && p.y > s.y, "a subscript, smaller and lowered");
    ok(!g.some((x) => x.text.includes("^") || x.text.includes("$")), "no source shown");
    ok(Math.abs(s.x + 5 - (req.pages[0].width ?? 0) / 2) < 60, "a display formula centred");
  }

  // A right-to-left word too long for a line: cut from its first letter.
  {
    const word = "אבגדהוזחטיכלמנסעפצקרשת".repeat(12);
    const req = await typesetDocument(parseMarkdown(word), opts({ style: "article", dir: "rtl" }), fakeMeasure);
    const pieces = glyphTexts(req.pages[0]).filter((x) => x.size > 9).sort((a, b) => a.y - b.y);
    // Each piece drawn last letter first: read back, it is the word in order.
    const read = pieces.map((p) => p.glyphs.map((x) => String.fromCodePoint(x[0])).reverse().join(""));
    ok(pieces.length > 1, "the word is cut over lines");
    eq(read.join(""), word, "its first line has its start, and each piece reads on from the last");
  }

  // Lists, quotes, tables and code.
  {
    const md = "- one\n- two\n\n1. first\n\n> quoted\n\n| a | b |\n|---|---|\n| 1 | 2 |\n\n```\ncode\n  indented\n```";
    const req = await typesetDocument(parseMarkdown(md), opts({ style: "modern" }), fakeMeasure);
    const rows = linesOf(req.pages[0]);
    ok(rows.includes("• one") && rows.includes("1. first"), "items under their bullets and numbers");
    ok(rows.includes("quoted"), "a quote's text");
    ok(rows.includes("A B") && rows.includes("1 2"), "a table's cells side by side, its head in capitals");
    const code = glyphTexts(req.pages[0]).filter((x) => x.text === "indented")[0];
    const first = glyphTexts(req.pages[0]).filter((x) => x.text === "code")[0];
    ok(code.x > first.x, "code keeps its indentation");
    ok(req.pages[0].items.some((i) => i.t === "rect" && i.h > 10 && i.w > 100), "code is shaded");
  }

  // The terminal style: one face, framed code, a rule under the title.
  {
    const md = "```\nx = 1\n```\n\n| a | b |\n|---|---|\n| 1 | 2 |";
    const req = await typesetDocument(parseMarkdown(md), opts({ style: "terminal", columns: 40, meta: { title: "T" } }), fakeMeasure);
    const rows = linesOf(req.pages[0]);
    ok(rows.some((r) => r.startsWith("┌") && r.endsWith("┐")), "code is framed in box-drawing lines");
    ok(rows.some((r) => r.startsWith("─")), "the title block is ruled off");
    ok(rows.some((r) => r.includes("┬")), "a table is drawn in box-drawing lines");
  }

  // Images of raw HTML: drawn at the size asked for, else named.
  {
    const images = new Map([["pic.png", "data:image/png;base64,BB"], ["logo.svg", "data:image/svg+xml;base64,BB"]]);
    const set = async (md: string) => {
      const page = (await typesetDocument(parseMarkdown(md), opts({ style: "article", images }), fakeMeasure)).pages[0];
      const pics = page.items.filter((i): i is Extract<TypesetItem, { t: "image" }> => i.t === "image");
      return { sizes: pics.map((i) => [Math.round(i.w), Math.round(i.h)]), text: linesOf(page) };
    };
    eq(await set('<div class="x">\n  <img src="pic.png" alt="A" />\n</div>'), { sizes: [[150, 75]], text: [] }, "in a wrapper, no caption");
    eq((await set('<img src="pic.png" width="100">')).sizes, [[75, 38]], "a width, the shape kept");
    eq((await set('<img src="pic.png" height="50">')).sizes, [[75, 38]], "a height, the shape kept");
    const [[full], [half]] = [(await set('<img src="pic.png" width="100%">')).sizes[0], (await set('<img src="pic.png" width="50%">')).sizes[0]];
    ok(full > 150 && Math.abs(full - 2 * half) <= 1, "a share of the column");
    eq(await set('Text <img src="pic.png" width="20"> here.'), { sizes: [[15, 8]], text: ["Text here."] }, "in a line of text");
    eq((await set('<p>\n<img src="pic.png" width="20">\n<img src="pic.png" width="40">\n</p>')).sizes, [[15, 8], [30, 15]], "two side by side");
    eq((await set('<a href="x">\n<img src="pic.png">\n</a>')).sizes, [[150, 75]], "in a link on lines of its own");
    eq(await set('<div>\n<img src="gone.png" alt="Gone &amp; lost">\n<p>Under it</p></div>'), { sizes: [], text: ["[Gone & lost]", "Under it"] },
      "one that isn't there is its alt text");
    eq((await set('<img src="logo.svg" alt="Logo">\n\n![Mark](logo.svg)')).text, ["[Logo]", "[Mark]"], "and so is one of a type not read");
  }

  // Pictures: images and drawings, scaled to the column.
  {
    const md = "![a](pic.png)\n\n```lilypond\nc d e\n```";
    const blocks = parseMarkdown(md);
    const code = blocks[1] as { lang: string; source: string };
    const drawings = new Map([[drawKey(code.lang, code.source, false), { kind: "picture" as const, src: "data:image/png;base64,AA", width: 4000, height: 400 }]]);
    const images = new Map([["pic.png", "data:image/png;base64,BB"]]);
    const req = await typesetDocument(blocks, opts({ style: "article", drawings, images }), fakeMeasure);
    const pics = req.pages[0].items.filter((i): i is Extract<TypesetItem, { t: "image" }> => i.t === "image");
    eq(pics.length, 2, "an image and a drawing on the page");
    eq(req.images!.length, 2, "both sent along to be drawn");
    eq([Math.round(pics[0].w), Math.round(pics[0].h)], [150, 75], "an image at its size, a pixel ¾ of a point");
    ok(pics[1].w < 400 && Math.abs(pics[1].w / pics[1].h - 10) < 0.01, "a wide drawing made to fit the column, its shape kept");
  }

  // Footnotes: the mark raised and smaller in the line, the notes after
  // the text under their numbers; raised and lowered text likewise.
  {
    const md = "Water boils[^1] at sea level, as H<sub>2</sub>O does.\n\n[^1]: At 100 degrees.";
    const req = await typesetDocument(parseMarkdown(md), opts({ style: "article" }), fakeMeasure);
    const gs = glyphTexts(req.pages[0]);
    const text = (t: string) => gs.find((g) => g.glyphs.map((x) => String.fromCodePoint(x[0])).join("") === t)!;
    const boils = text("boils");
    const mark = gs.find((g) => g.y < boils.y + 0.01 && g.x > boils.x && g.glyphs.length === 1 && String.fromCodePoint(g.glyphs[0][0]) === "1")!;
    ok(mark !== undefined && mark.size < boils.size && mark.y < boils.y, "a footnote's mark is smaller and raised");
    const two = gs.find((g) => g.glyphs.length === 1 && String.fromCodePoint(g.glyphs[0][0]) === "2")!;
    ok(two.size < boils.size && two.y > boils.y, "subscript text is smaller and lowered");
    const rows = linesOf(req.pages[0]).filter((r) => r !== "");
    const note = rows.indexOf("1. At 100 degrees.");
    ok(note > rows.findIndex((r) => r.includes("boils")), "the note after the text, under its number");
    ok(text("degrees.").size < boils.size, "in smaller type");
    ok(req.pages[0].items.some((i) => i.t === "rect"), "under a rule");
  }

  // A figure's caption under it, from its title or else its alt text.
  {
    const images = new Map([["pic.png", "data:image/png;base64,BB"]]);
    const req = await typesetDocument(parseMarkdown(`![A cat asleep](pic.png)\n\nAfter.`), opts({ style: "article", images }), fakeMeasure);
    const pic = req.pages[0].items.find((i): i is Extract<TypesetItem, { t: "image" }> => i.t === "image")!;
    const caption = glyphTexts(req.pages[0]).find((g) => g.glyphs.map((x) => String.fromCodePoint(x[0])).join("") === "asleep")!;
    ok(caption !== undefined && caption.y > pic.y + pic.h, "the alt text is the caption, under the picture");
    const after = glyphTexts(req.pages[0]).find((g) => g.glyphs.map((x) => String.fromCodePoint(x[0])).join("") === "After.")!;
    ok(caption.size < after.size && caption.y < after.y, "smaller than the text, and before what follows");
    // A book runs a paragraph on from the one before it, indented; not
    // from a figure.
    const book = await typesetDocument(parseMarkdown(`Before.\n\n![cap](pic.png)\n\nAfter.\n\nThen.`), opts({ style: "book", images }), fakeMeasure);
    const at = (t: string) => glyphTexts(book.pages[0]).find((g) => g.glyphs.map((x) => String.fromCodePoint(x[0])).join("") === t)!;
    eq(at("After.").x, at("Before.").x, "the paragraph after a figure starts a new run, not indented");
    ok(at("Then.").x > at("After.").x, "the one after that runs on, indented");
  }

  // A figure that does not fit goes to the next page alone after a table
  // or under a heading's table: the heading and the table stay where they
  // fit. The line that introduces a figure goes with it.
  {
    const images = new Map([["pic.png", "data:image/png;base64,BB"]]);
    const pageOf = (req: { pages: TypesetPage[] }, word: string) =>
      req.pages.findIndex((pg) => glyphTexts(pg).some((g) => g.glyphs.map((x) => String.fromCodePoint(x[0])).join("") === word));
    const picPage = (req: { pages: TypesetPage[] }) => req.pages.findIndex((pg) => pg.items.some((i) => i.t === "image"));
    const table = "| Group | Mean |\n|:--|--:|\n| Control | 62 |\n| Audio | 88 |\n| Print | 104 |";
    let leftAbove = false;
    let introduced = true;
    for (let n = 200; n <= 1400 && !leftAbove; n += 15) {
      const after = await typesetDocument(parseMarkdown(`${words(n)}\n\n## Results\n\n${table}\n\n![](pic.png)\n\nEnd.`), opts({ style: "article", images }), fakeMeasure);
      if (picPage(after) === 1 && pageOf(after, "Results") === 0 && pageOf(after, "Audio") === 0) leftAbove = true;
      const lead = await typesetDocument(parseMarkdown(`${words(n)}\n\nSee chart:\n\n![](pic.png)\n\nEnd.`), opts({ style: "article", images }), fakeMeasure);
      if (picPage(lead) === 1 && pageOf(lead, "chart:") !== 1) introduced = false;
    }
    ok(leftAbove, "a figure that goes over leaves the heading and the table before it on their page");
    ok(introduced, "a line that introduces a figure goes over with it");
  }

  // A listing: lines numbered in a gutter.
  {
    const req = await typesetDocument([{ t: "listing", source: "a\nb\n", spans: [], numbered: true }], opts({ style: "book" }), fakeMeasure);
    eq(linesOf(req.pages[0]).slice(0, 2), ["1 a", "2 b"], "a listing's lines under their numbers");
  }

  if (failures > 0) {
    console.log(`${failures} failure(s)`);
    process.exit(1);
  }
};

run();
