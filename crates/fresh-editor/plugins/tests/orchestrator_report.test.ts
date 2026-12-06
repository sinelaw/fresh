/** What a change in an agent's own report means for the dock
 *  (`orchestrator/agent_report.ts`): a turn that ends unseen is ✓. */
import { turnEndedUnseen } from "../orchestrator/agent_report.ts";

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

eq(turnEndedUnseen("working", "idle", false), true, "report: working → idle in a window you are not on is unseen work (✓)");
eq(turnEndedUnseen("working", "done", false), true, "report: working → done likewise");
eq(turnEndedUnseen("working", "idle", true), false, "report: a turn you watched end is seen");
eq(turnEndedUnseen("blocked", "idle", false), false, "report: a question answered and dismissed is no finished turn");
eq(turnEndedUnseen("idle", "idle", false), false, "report: at rest all along");
eq(turnEndedUnseen(undefined, "idle", false), false, "report: a first report says nothing about work done");
eq(turnEndedUnseen("working", "blocked", false), false, "report: a turn that stops to ask is waiting (●), not done");
eq(turnEndedUnseen("working", undefined, false), false, "report: a process that went away reports nothing");
eq(turnEndedUnseen("working", "unknown", false), false, "report: an unknown status is not a finish");

if (failures > 0) {
  console.log(`${failures} failure(s)`);
  process.exit(1);
}
