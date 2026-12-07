/// <reference path="../lib/fresh.d.ts" />

// Agent state: working / needs you / done / idle, as the workspace server
// reads it off each workspace's terminals (one reading, for every client:
// the rules, the timings and the screens are the server's), what an agent
// reports about itself on top of it, and the explanation behind "Explain
// State".

import { dockSettings } from "./settings.ts";
import { type AgentSession, type AgentState, type DetectionReport, type ServerReading, type ServerTerminal, type StateExplanation, type StatusSymbol } from "./types.ts";

const editor = getEditor();

// The server's rules, as it last reported them, and its readings of each
// workspace's terminals, by the workspace's stable id. Make one with
// `createAgentStateRules`; only this module and `activity.ts` change it.
export interface AgentStateRules {
  // Null until the server has said (`loadDetectionRules`).
  rules: DetectionReport | null;
  readings: Map<WindowId, ServerReading>;
}

export function createAgentStateRules(): AgentStateRules {
  return { rules: null, readings: new Map() };
}

// What the server says of a workspace's terminals: its status's `agent`
// (the state they decide, and the terminal that decided it) and its
// `terminals`.
export function readingOf(status: unknown): ServerReading | null {
  if (!status || typeof status !== "object") return null;
  const st = status as { agent?: { state?: string; terminal?: number | null }; terminals?: ServerTerminal[] };
  if (!st.agent || !Array.isArray(st.terminals)) return null;
  const terminals = st.terminals;
  return {
    state: (st.agent.state ?? "idle") as ServerReading["state"],
    terminal: terminals.find((t) => t.id === st.agent?.terminal) ?? null,
    terminals,
  };
}

// The server's reading of `s`'s terminals, once it has given one.
export function readingFor(rs: AgentStateRules, s: AgentSession): ServerReading | undefined {
  return rs.readings.get(s.id);
}

// The terminal a workspace is named after: its agent's, else its first.
export function namingTerminal(r: ServerReading): ServerTerminal | undefined {
  return r.terminals.find((t) => t.agent) ?? r.terminals[0];
}

// Take what the server reports of its rules, and say what it said.
export function adoptDetectionRules(rs: AgentStateRules, r: DetectionReport): void {
  rs.rules = r;
  for (const m of r.messages ?? []) {
    if (m.level === "info") editor.info(`orchestrator: ${m.text}`);
    else editor.warn(`orchestrator: ${m.text}`);
  }
}

// The rules file the last load could not use, by name, or null.
export function rulesFileProblem(rs: AgentStateRules): string | null {
  return rs.rules?.problem ?? null;
}

// Have the server read its rules file again, and — with `fetch`, when
// `detection_rules_url` is set — download the published set (what that
// finds comes later, as the `detection.rules` event).
export async function loadDetectionRules(rs: AgentStateRules, fetch: boolean): Promise<DetectionReport> {
  const url = fetch ? (dockSettings().detection_rules_url ?? "").trim() : "";
  const r = (await editor.workspaceServer("detection.load", url ? { url } : {})) as DetectionReport;
  adoptDetectionRules(rs, r);
  return r;
}

// The line of the agent terminal's screen that reads as a question for
// the user, with the rule that matched it — or null when none does.
export function agentQuestionMatch(rs: AgentStateRules, s: AgentSession): { line: string; rule: string; index: number } | null {
  return readingFor(rs, s)?.terminal?.question ?? null;
}

// What the agent is waiting for, in words: its own reason when it reports
// one, else the line on screen that a rule matched.
export function agentQuestion(rs: AgentStateRules, s: AgentSession): string | null {
  if (s.reported) return s.reported.state === "blocked" ? (s.reported.reason ?? s.reported.status) : null;
  return agentQuestionMatch(rs, s)?.line ?? null;
}

// The question alone, as the notice's repeat guard keys on it. A reported
// wait is keyed on when it began too: every permission prompt has the same
// reason, and the second one is news.
export function agentQuestionLine(rs: AgentStateRules, s: AgentSession): string | null {
  if (s.reported) return s.reported.state === "blocked" ? `${s.reported.reason ?? s.reported.status}@${s.reported.since}` : null;
  return agentQuestionMatch(rs, s)?.line ?? null;
}

// Work nobody has seen, as the server tells it, or a turn the agent reported
// ending out of sight — unless the window is the one in front, whose work is
// seen as it happens.
function unseenWork(rs: AgentStateRules, s: AgentSession): boolean {
  const worked = readingFor(rs, s)?.terminal?.worked === true || s.reportedUnseen === true;
  return worked && s.id !== editor.activeWindow();
}

export function explainState(rs: AgentStateRules, s: AgentSession): StateExplanation {
  const state = sessionState(rs, s);
  const r = readingFor(rs, s);
  const t = r?.terminal ?? null;
  const age = t?.output_at == null ? null : Date.now() - t.output_at;
  const secs = (ms: number): string => `${(ms / 1000).toFixed(1)}s`;
  const idle = rs.rules ? secs(rs.rules.idle_after_ms) : "?";
  const q = t?.question ?? null;
  const reasons: string[] = [];
  if (s.reported && !s.discovered && !s.pending) {
    const rep = s.reported;
    reasons.push(
      `the agent reports "${rep.status}"${rep.reason ? ` (${rep.reason})` : ""} since ${secs(Date.now() - rep.since)} ago (Claude Code session registry, pid ${rep.pid})`,
    );
    if (rep.state !== "blocked" && rep.state !== "working") {
      reasons.push(unseenWork(rs, s) ? "it worked while another window was active, and has not been viewed" : "no unseen work since the window was last viewed");
    }
  } else if (s.discovered) reasons.push("on-disk worktree with no live window");
  else if (s.pending) reasons.push("workspace still being created");
  else if (!r) reasons.push("the workspace server has not reported this workspace");
  else if (!t) reasons.push("no terminal in this window");
  else {
    if (r.terminals.length > 1) reasons.push(`read from its terminal "${t.title || t.name}" (#${t.id}), of ${r.terminals.length}`);
    if (t.state === "exited") reasons.push("its program exited");
    else if (t.osc === true) reasons.push("shell integration marks a command as running (OSC 133/9;4)");
    else if (age === null) reasons.push("the terminal has produced no output yet");
    else {
      if (t.osc === false) reasons.push("shell integration marks the last command finished");
      if (t.state === "working") reasons.push(`output ${secs(age)} ago, inside the ${idle} idle window`);
      else {
        reasons.push(`quiet for ${secs(age)} (idle window ${idle})`);
        if (q) reasons.push(`line ${JSON.stringify(q.line)} matched rule ${q.index + 1}: /${q.rule}/i`);
        else reasons.push(`none of the screen's last ${t.lines.length} lines reads as a question`);
        if (!q) {
          if (unseenWork(rs, s)) {
            const min = rs.rules ? ` of at least ${secs(rs.rules.work_min_ms)}` : "";
            reasons.push(`a burst of output${min} arrived while another window was active and has not been viewed`);
          } else if (t.worked) {
            reasons.push("unseen work, but this window is active so it counts as seen");
          } else {
            reasons.push("no unseen work since the window was last viewed");
          }
        }
      }
    }
  }
  return {
    state,
    reasons,
    question: agentQuestion(rs, s),
    rule: s.reported ? null : q ? q.rule : null,
    outputAgeMs: age,
    osc: t?.osc ?? null,
    unseenWork: t?.worked === true,
    recentLines: t?.lines ?? [],
    rules: { version: rs.rules?.version ?? 0, source: rs.rules?.source ?? "not loaded" },
  };
}

// A session's activity: what the agent says about itself when it says
// anything, else the server's reading of its terminals. The stored `state`
// field is a cache of this for persistence and sorting.
export function sessionState(rs: AgentStateRules, s: AgentSession): AgentState {
  // What the agent says about itself is the answer, when it says anything:
  // working, or waiting on you. At rest, whether it left work you have not
  // seen is still the server's to say.
  if (s.reported) {
    if (s.reported.state === "blocked" || s.reported.state === "working") return s.reported.state;
    return unseenWork(rs, s) ? "done" : "idle";
  }
  const r = readingFor(rs, s);
  // No reading: a row with no live workspace behind it has nothing to wait on.
  if (!r) return "idle";
  switch (r.state) {
    case "waiting":
      return "blocked";
    case "working":
      return "working";
    case "done":
      return unseenWork(rs, s) ? "done" : "idle";
    case "idle":
      return "idle";
    case "unknown":
    case "exited":
      return "unknown";
  }
}

export const STATE_SYMBOL: Record<AgentState, StatusSymbol> = {
  // In progress — amber/warning, an asterisk reads as "busy/spinner".
  working: { glyph: "*", fg: "diagnostic.warning_fg" },
  // Needs you — a solid red dot, the only glyph meant to pull the eye.
  blocked: { glyph: "●", fg: "diagnostic.error_fg" },
  // Unseen finished work — a green check: something to review.
  done: { glyph: "✓", fg: "ui.file_status_added_fg" },
  // Quiet / nothing pending — a small dim dot. Deliberately understated:
  // idle is the resting state, so it shouldn't draw the eye.
  idle: { glyph: "·", fg: "ui.menu_disabled_fg" },
  // No signal at all (never printed, or the terminal exited).
  unknown: { glyph: "?", fg: "ui.menu_disabled_fg" },
};
