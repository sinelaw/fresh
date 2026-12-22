// The spell checker's place among a language's servers:
// node --experimental-strip-types tests/spell_check.test.ts
import { hasChecker, serverList, withChecker } from "../spell_check/servers.ts";

let failed = 0;
function eq(got: unknown, want: unknown, name: string): void {
  if (JSON.stringify(got) === JSON.stringify(want)) console.log(`ok   ${name}`);
  else { failed++; console.log(`FAIL ${name}\n  got      ${JSON.stringify(got)}\n  expected ${JSON.stringify(want)}`); }
}

const marksman = { command: "marksman", args: ["server"] };
const harper = { command: "harper-ls", args: ["--stdio"], name: "Harper" };
eq(withChecker([marksman], harper, true), [marksman, harper], "on: after the language's own server");
eq(withChecker([marksman, harper], harper, true), [marksman, harper], "on twice: once");
eq(withChecker([harper, marksman], harper, false), [marksman], "off: the others kept");
eq(withChecker([], harper, true), [harper], "a language with no server");
eq(serverList(marksman), [marksman], "one server written alone");
eq(serverList(undefined), [], "none");
eq(hasChecker([marksman, harper], "harper-ls"), true, "on");
eq(hasChecker([marksman, { ...harper, enabled: false }], "harper-ls"), false, "disabled is off");

if (failed > 0) { console.log(`${failed} failed`); throw new Error(`${failed} failed`); }
