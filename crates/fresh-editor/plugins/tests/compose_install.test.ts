/** What to install for a block to be drawn (`markdown_compose/install.ts`):
 *  which programs have help, and what a program's popup offers. */
import { PROGRAM_HELP, programHelp, programPopup } from "../markdown_compose/install.ts";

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

// A program is known by its name, wherever it is.
eq(programHelp("termaid") !== null, true, "by name");
eq(programHelp("/opt/tools/bin/utftex") === PROGRAM_HELP.utftex, true, "by a path");
eq(programHelp("C:\\TeX\\bin\\pdflatex.exe") === PROGRAM_HELP.pdflatex, true, "by a Windows path");
eq(programHelp("my-renderer"), null, "a program of a user's own tool");
eq(programHelp("constructor"), null, "not a property of every object");

// Every program a built-in tool runs has help, with a command or a page.
for (const program of ["termaid", "utftex", "pdflatex", "pdftocairo", "typst", "lean", "lilypond", "kitten"]) {
  const help = programHelp(program);
  eq(help !== null && help.url.startsWith("https://"), true, `${program} has help`);
}

// A program's popup: what it draws, for which languages, then a row per
// install command and one for its page, each copying what it shows.
const termaid = programPopup({ program: "termaid", languages: ["mermaid"] });
eq(termaid.message, "Draws Mermaid diagrams, as text. Needed for: mermaid.", "message");
eq(termaid.actions.map((a) => a.id), ["copy:0", "copy:1", "copy:2", "copy:3"], "rows");
eq(termaid.actions[0].label, "Copy (pip): pip install termaid", "a row's label");
eq(termaid.copies, ["pip install termaid", "pipx install termaid", "brew install termaid", "https://github.com/fasouto/termaid"], "copies");

// A program Fresh knows nothing about: where to put it, and nothing to copy.
const own = programPopup({ program: "my-renderer", languages: ["dot", "graphviz"] });
eq(own.copies, [], "no copies for an unknown program");
eq(own.message.startsWith("my-renderer was not found. Needed for: dot, graphviz."), true, "unknown program's message");

if (failures > 0) {
  console.log(`${failures} failed`);
  process.exit(1);
}
