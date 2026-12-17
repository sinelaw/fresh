/** The renderers' notice (`markdown_compose/trust.ts`): its title, the
 *  programs it names, fitted to the notice's top row. */
import { fitList } from "../markdown_compose/trust.ts";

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

eq(fitList(["termaid"], 20), "termaid", "one name that fits");
eq(fitList(["termaid", "typst"], 20), "termaid, typst", "names that fit, all of them");
eq(fitList(["termaid", "utftex", "pdflatex", "typst", "lilypond"], 20), "termaid, utftex, …", "the rest said by an ellipsis");
eq(fitList(["termaid", "utftex", "pdflatex"], 25), "termaid, utftex, pdflatex", "the last one needs no room for the ellipsis");
eq(fitList(["a-very-long-program-name"], 10), "a-very-lo…", "a first name too long is cut");
eq(fitList([], 20), "", "none");

if (failures > 0) {
  console.log(`${failures} failed`);
  process.exit(1);
}
