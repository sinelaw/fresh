/** Where to get the renderer programs (`markdown_compose/install.ts`):
 *  which programs have a site, and the install popup's rows. */
import { installRows, PROGRAM_SITES, programSite } from "../markdown_compose/install.ts";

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
eq(programSite("termaid"), "https://github.com/fasouto/termaid", "by name");
eq(programSite("/opt/tools/bin/utftex"), PROGRAM_SITES.utftex, "by a path");
eq(programSite("C:\\TeX\\bin\\pdflatex.exe"), PROGRAM_SITES.pdflatex, "by a Windows path");
eq(programSite("my-renderer"), null, "a program of a user's own tool");
eq(programSite("constructor"), null, "not a property of every object");

// Every program a built-in tool runs has a site.
for (const program of ["termaid", "utftex", "pdflatex", "pdftocairo", "typst", "lean", "lilypond", "kitten"]) {
  eq((programSite(program) ?? "").startsWith("https://"), true, `${program} has a site`);
}

// A row per program: its site, which the row copies; a program Fresh
// doesn't know says it isn't on the PATH.
const { rows, sites } = installRows(
  [
    { program: "termaid", languages: ["mermaid"] },
    { program: "my-renderer", languages: ["dot"] },
    { program: "typst", languages: ["typst"] },
  ],
  "not on your PATH",
);
eq(rows, [
  { id: "site:0", label: "termaid — https://github.com/fasouto/termaid" },
  { id: "unknown:my-renderer", label: "my-renderer — not on your PATH" },
  { id: "site:1", label: "typst — https://github.com/typst/typst" },
], "rows");
eq(sites, ["https://github.com/fasouto/termaid", "https://github.com/typst/typst"], "sites");

if (failures > 0) {
  console.log(`${failures} failed`);
  process.exit(1);
}
