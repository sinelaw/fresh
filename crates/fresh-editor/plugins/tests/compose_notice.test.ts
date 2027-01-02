/** The renderers' notice (`markdown_compose/trust.ts`): its title, the
 *  programs it names, fitted to the notice's top row. */
import { createTrustNotice, fitList, type TrustHost } from "../markdown_compose/trust.ts";
import type { Dialect } from "../markdown_compose/types.ts";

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

// An answer to a notice that was shown again while it was on its way: the
// user pressed "Don't show again" on the notice naming one program, and a
// second was found missing before the answer arrived, so the notice was
// shown again naming both. The answer hides the one the user read about —
// not the other, which they never saw — and the notice that is up then
// names only the other. (It once hid both, and left the popup shown again
// up for good, naming programs that were hidden.)
await (async () => {
  /** The popups up, by id: what each says. */
  const up = new Map<string, string>();
  (globalThis as { getEditor?: unknown }).getEditor = () => ({
    t: (key: string, args?: Record<string, string>) => `${key}${args ? JSON.stringify(args) : ""}`,
    flush: async () => {},
    getBufferInfo: () => ({ id: 1 }),
    getBufferText: async () => "",
    debug: () => {},
    delay: async () => {},
    executeAction: () => {},
    showActionPopup: (o: { id: string; message: string }) => { up.set(o.id, o.message); },
    closeActionPopup: (id: string) => { up.delete(id); },
  });
  const missing = new Map<string, string[]>([["mermaid", ["mmdc"]]]);
  const hidden = new Set<string>();
  // (Assigned below: the host's `hidePrograms` asks it to update, as the
  // compose plugin's `redrawNotices` does.)
  let notice: ReturnType<typeof createTrustNotice> | null = null;
  const host: TrustHost = {
    dialectOf: () => ({ drawnLanguages: () => ["mermaid", "dot"] }) as unknown as Dialect,
    isComposing: () => true,
    byteLimit: () => 1 << 20,
    toolsMayRun: () => true,
    waitingCommand: () => null,
    missingCommands: (_bufferId, lang) => (missing.get(lang) ?? []).filter((p) => !hidden.has(p)),
    probe: async () => {},
    openInstallHelp: () => {},
    hidePrograms: (programs) => {
      for (const p of programs) hidden.add(p);
      notice?.update(1);
    },
  };
  notice = createTrustNotice(host);
  await notice.refresh(1);
  eq([...up.values()], ['install.notice{"langs":"mermaid"}'], "the notice names the program found missing");
  // The user presses "Don't show again": the editor takes the popup down
  // and sends the answer, which has not arrived when…
  const [id] = [...up.keys()];
  up.delete(id);
  // …the second program is found missing, and the notice shown again.
  missing.set("dot", ["dot"]);
  notice.update(1);
  eq([...up.values()], ['install.notice{"langs":"mermaid, dot"}'], "shown again, naming both");
  notice.answer(id, "hide");
  eq([...hidden].sort(), ["mmdc"], "the answer hides the program the notice answered named");
  eq([...up.values()], ['install.notice{"langs":"dot"}'], "and the notice up names only the other");
})();

if (failures > 0) {
  console.log(`${failures} failed`);
  process.exit(1);
}
