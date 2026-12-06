// What a change in an agent's own report (Claude Code's session registry,
// read by `refreshAgentReports`) means for the dock. Pure, so it is
// unit-tested without an editor (`tests/orchestrator_report.test.ts`).

import type { AgentState } from "./types.ts";

// Whether a report going from `before` to `after` is a turn that ended
// while the workspace was not the active window: unseen work, shown as ✓,
// whatever the terminal printed meanwhile (an agent in a tmux pane opened
// from the board may print little).
export function turnEndedUnseen(
  before: AgentState | undefined,
  after: AgentState | undefined,
  active: boolean,
): boolean {
  return !active && before === "working" && (after === "idle" || after === "done");
}
