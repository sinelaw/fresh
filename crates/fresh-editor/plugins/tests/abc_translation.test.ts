/** ABC notation translated to LilyPond (`markdown_compose/abc.ts`). */
import { abcMarks, abcToLilypond } from "../markdown_compose/abc.ts";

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

/** The notes and bar lines of the translation, one string per music line. */
function music(abc: string): string[] {
  return abcToLilypond(abc).text.split("\n")
    .filter((l) => l.startsWith("    "))
    .map((l) => l.trim())
    .filter((l) => l !== "" && l !== "}");
}

/** The syllables of each verse, in order. */
function verses(abc: string): string[][] {
  return abcToLilypond(abc).text.split("\n")
    .filter((l) => l.includes("\\lyricsto"))
    .map((l) => [...l.replace(/^.*\\lyricsto "[^"]*" \{/, "").matchAll(/"([^"]*)"/g)].map((m) => m[1]));
}

function staves(abc: string): number {
  return abcToLilypond(abc).text.split("\\new Staff").length - 1;
}

eq(music("M:9/16\nL:1/16\nK:C\n(c2G) | G6 (d2G) | G6 |"),
  ["c''8([ g'16)] \\bar \"|\" g'4. d''8([ g'16)] \\bar \"|\" g'4. \\bar \"|\" }"],
  "lengths in units, slurs, beams as written, bar lines");
eq(abcToLilypond("M:9/16\nL:1/16\nK:C\n(c2G) | G6 |").text.includes("\\partial 1*3/16"), true,
  "music before the first bar line shorter than a bar is an upbeat");
eq(music("L:1/8\nK:G\nG5 A|"), ["g'2~ g'8 a'8 \\bar \"|\" }"], "a length no one note has is tied notes");
eq(music("M:3/4\nK:C\nCDE F2G|[M:2/4] CDEF|"),
  ["c'8[ d'8 e'8] f'4 g'8 \\bar \"|\" \\numericTimeSignature \\time 2/4 c'8[ d'8 e'8 f'8] \\bar \"|\" }"],
  "with no L:, the unit length comes from the tune's meter, once");

eq(verses("M:9/16\nL:1/16\nK:C\n(c2G) | G6 (d2G) | G6 |\nw: Le-be-wohl, Wie-sen-grund."),
  [["Le", "be", "wohl,", "Wie", "sen", "grund."]], "a syllable to each note");
eq(abcToLilypond("L:1/4\nK:C\n(CD)|\nw: a b").text.includes("\\set melismaBusyProperties = #'(melismaBusy tieMelismaBusy)"),
  true, "a slur doesn't hold a syllable over the next note, a tie does");
eq(verses("L:1/4\nK:C\nC D E F|\nG A B c|\nw: one two three four"),
  [["", "", "", "", "one", "two", "three", "four"]], "a w: line is sung to the music line above it");
eq(verses("L:1/4\nK:C\nC D E F|\nw: la la la la"), [["la", "la", "la", "la"]],
  "any space ends a syllable");
eq(verses("L:1/4\nK:C\nC D|\nw: one two\nw: three four"), [["one", "two"], ["three", "four"]],
  "a verse per w: line");

eq(staves("M:4/4\nL:1/4\nK:C\n[V:RH] CDEF|\n[V:LH] C,D,E,F,|"), 2,
  "no staff for music no voice was named for, when there is none");
eq(music("L:1/4\nV:A\nV:B\nK:C\nCDEF|\nV:B\nC,D,E,F,|"), ["c'4 d'4 e'4 f'4 \\bar \"|\" }", "c4 d4 e4 f4 \\bar \"|\" }"],
  "music before any V: in the body is the first voice the header names");
eq(music("L:1/4\nK:C\n!constructor!C !p!D|"), ["c'4 d'4\\p \\bar \"|\" }"], "only decorations ABC has");

// Which ABC each stretch of LilyPond came from, for the cursor.
const motif = abcToLilypond("L:1/4\nK:C\nC !p!\nE|");
const lyLine = (n: number) => motif.text.split("\n")[n];
const e = motif.map.find((m) => m.abc[0] === 3 && m.abc[1] === 0);
eq(e && [...lyLine(e.ly.startLine)].slice(e.ly.startChar, e.ly.endChar).join(""), "e'4\\p",
  "a decoration left from the line before belongs to the note it marks");
eq(abcMarks(motif, [{ startLine: 3, startChar: 0, endLine: 3, endChar: 1 }]).length > 0, true,
  "a cursor on an ABC note marks its LilyPond");

if (failures > 0) {
  console.log(`${failures} failed`);
  process.exit(1);
}
