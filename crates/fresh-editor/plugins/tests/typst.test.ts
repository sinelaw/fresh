/** Reading Typst (`lib/typst.ts`): headings, numbering, the prelude. The
 *  counts expected below are the ones Typst 0.15 gives for each document. */
import {
  readTypstDocument,
  shiftTypstNumbered,
  typstArguments,
  typstCountersBefore,
  typstDrawnLanguages,
  typstNumberingShape,
  typstPrelude,
} from "../lib/typst.ts";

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

/** What a document numbers by the end: figures by kind, equations, the
 *  heading counter. */
function counts(doc: string): Record<string, string> {
  const out: Record<string, string> = {};
  for (const line of typstCountersBefore(readTypstDocument(doc).numbered, Infinity).split("\n")) {
    const figure = /kind: ("?[\w-]+"?)\)\)\.update\((\d+)\)/.exec(line);
    if (figure) out[figure[1]] = figure[2];
    const equation = /math\.equation\)\.update\((\d+)\)/.exec(line);
    if (equation) out.equation = equation[1];
    const heading = /heading\)\.update\(\(([\d, ]+),\)\)/.exec(line);
    if (heading) out.heading = heading[1].replace(/, /g, ".");
  }
  return out;
}

// Figures.
eq(counts("The figure(s) below\n#figure(rect(), caption: [a])\n"), { image: "1" }, "a figure in prose is a word");
eq(counts("#figure(rect(), numbering: none)\n#figure(rect())\n"), { image: "1" }, "an unnumbered figure is not counted");
eq(
  counts('#figure(image("x.png"), caption: [The new kind: weird])\n#figure(table())\n'),
  { image: "1", table: "1" },
  "a caption's words are no kind",
);
eq(
  counts("#figure(rect(), kind: algorithm, supplement: [Alg])\n#figure(rect())\n"),
  { image: "1" },
  "a kind the document defines is left out",
);
eq(
  counts('#figure(rect(), kind: "chart", supplement: [C])\n#figure(rect(), kind: "chart", supplement: [C])\n'),
  { '"chart"': "2" },
  "a kind given as a string",
);
eq(counts('#figure(grid(image("x.png"), table()))\n#figure(table())\n'), { image: "1", table: "1" }, "the first of a body's image, table and raw");
eq(counts("#figure(caption: [x])[#table()]\n#figure(caption: [y], rect())\n"), { table: "1", image: "1" }, "a body after the arguments");
eq(counts("#figure(grid(figure(rect(), caption: [i]), figure(rect(), caption: [ii])), caption: [o])\n"), { image: "3" }, "figures in a figure");
eq(counts("#context figure(rect())\n#align(center, figure(table()))\n#align(center)[#figure(rect())]\n"), { image: "2", table: "1" }, "figures in calls and blocks");
eq(counts("/* #figure(rect()) */\n// #figure(rect())\n```\n#figure(rect())\n```\n#figure(rect())\n"), { image: "1" }, "comments and raw blocks");
eq(counts("#figure(rect())\n#set figure(numbering: none)\n#figure(rect())\n"), { image: "1" }, "a set turns figures off");
eq(counts("#let f(x) = {\n  figure(x)\n}\n#figure(rect())\n"), { image: "1" }, "a definition's figure is not counted where it stands");

// Equations.
eq(counts("$ a $\n#set math.equation(supplement: text(red)[Eq], numbering: \"(1)\")\n$ b $\n$ c $\n"), { equation: "2" }, "equations count once numbered");
eq(counts('#[\n#set math.equation(numbering: "(1)")\n$ a $\n]\n$ b $\n'), { equation: "1" }, "a set holds to the end of its block");
eq(counts('#let x = 1// $\n#set math.equation(numbering: "(1)")\n$ y $\n'), { equation: "1" }, "// after code is a comment");
eq(counts('#figure(rect(), caption: "costs $5")\n#set math.equation(numbering: "1")\n$ x $\n'), { image: "1", equation: "1" }, "a $ in a string");

// Headings.
eq(
  counts('= A\n#set heading(numbering: "1.")\n= B\n  = B2\n#block[= C]\n- = D\n#let f() = [\n= Inner\n]\n== E\n'),
  { heading: "4.1" },
  "numbered headings, wherever a line or a block starts",
);
eq(
  readTypstDocument("= A <a>\n- = D\n#block[= C]\n/* c\n= hidden\n*/\n$ x\n= 1 $\n  == E\n").headings.map((h) => [h.line, h.level, h.title]),
  [[0, 1, "A"], [1, 1, "D"], [2, 1, "C"], [8, 2, "E"]],
  "headings and their titles",
);
eq(
  readTypstDocument("= A\n#figure(rect(\n= B\n== C\n").headings.map((h) => h.title),
  ["A", "B", "C"],
  "a call being typed keeps the headings below it",
);
eq(readTypstDocument("#figure(".repeat(3000)).headings, [], "brackets nested past any document");

// Positions.
const numbered = readTypstDocument("= A\n#figure(rect())\nxx\n#figure(rect())\n").numbered;
eq(typstCountersBefore(numbered, numbered[1].at), "#counter(figure.where(kind: image)).update(1)", "counters before a block");
eq(typstCountersBefore(numbered, numbered[0].at), "", "nothing before the first");
eq(
  shiftTypstNumbered(numbered, 4, 0, 3).map((i) => i.at),
  numbered.map((i) => i.at + 3),
  "an insertion before moves what follows",
);
eq(shiftTypstNumbered(numbered, numbered[0].at, 5, 0).length, 1, "a deletion takes what it held");
eq(typstNumberingShape(shiftTypstNumbered(numbered, 0, 0, 9)), typstNumberingShape(numbered), "a move keeps the shape");

// Arguments.
eq(
  typstArguments('f(a, kind: "x", [b, c], numbering: none) tail', 1).args,
  [{ name: null, text: "a" }, { name: "kind", text: ' "x"' }, { name: null, text: " [b, c]" }, { name: "numbering", text: " none" }],
  "arguments split at their own commas",
);

// The prelude.
eq(
  typstPrelude('#import "tpl.typ": accent\n#let a = 1\n#let b = accent\n#set text(size: 10pt)\n#show: doc => doc\n#set page(width: 5cm)\n'),
  "#let a = 1\n#set text(size: 10pt)",
  "the prelude keeps what compiles alone",
);

// What a document may have drawn.
eq(typstDrawnLanguages("= Title\n\nProse with $x$ in it.\n#set text(size: 10pt)\n"), [], "prose draws nothing");
eq(typstDrawnLanguages("#figure(rect(), caption: [A])\n"), ["typst"], "a figure on one line");
eq(typstDrawnLanguages("#figure(\n  rect(),\n)\n"), ["typst"], "a figure over lines");
eq(typstDrawnLanguages("#outline(\n  depth: 2,\n)\n#line(length: 100%)\n"), [], "an outline and a rule are not drawn");
eq(typstDrawnLanguages("$ a + b $\n"), ["typst-math"], "a formula on its own line");
eq(typstDrawnLanguages("$\n  a + b\n$\n"), ["typst-math"], "a formula over lines");
eq(typstDrawnLanguages("$ a $ and $ b $ are prose.\n"), [], "two formulas in prose");
eq(typstDrawnLanguages("```typ\n#figure(rect())\n```\n/*\n$ a $\n*/\n"), [], "raw text and comments");
eq(typstDrawnLanguages("$ a $\n#table(columns: 2, [a], [b])\n"), ["typst", "typst-math"], "both");

if (failures > 0) {
  console.log(`${failures} failed`);
  process.exit(1);
}
