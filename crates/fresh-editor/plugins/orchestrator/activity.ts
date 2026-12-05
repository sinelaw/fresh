/// <reference path="../lib/fresh.d.ts" />

// Agent activity: the workspace server's readings of each workspace's
// terminals as they come (its `workspace.status`), what agents report about
// themselves, and when the dock is redrawn for them.

import { latestReportByCwd, liveNormPath, parseClaudeReports } from "../lib/live_sessions.ts";
import { turnEndedUnseen } from "./agent_report.ts";
import { type AgentStateRules, namingTerminal, readingFor, readingOf, sessionState } from "./agent_state.ts";
import { type Attention, sweepAttention } from "./attention.ts";
import { type DockStore, markSessionActiveToday, serverWorkspace } from "./dock_store.ts";
import { type PlaceholderPages, applyResolvedLabel } from "./placeholder.ts";
import { type Sessions, allSessions, getSession } from "./sessions.ts";
import { type AgentSession, type DockView } from "./types.ts";

const editor = getEditor();

// When the dock was last redrawn for a reading. Make one with
// `createActivity`; only this module reads or changes its fields.
export interface Activity {
  dock: DockView;
  sessions: Sessions;
  agentState: AgentStateRules;
  attention: Attention;
  dockStore: DockStore;
  placeholders: PlaceholderPages;
  outputRefreshPending: boolean;
  lastOutputRefreshAt: number;
  // A registry read (`refreshAgentReports`) is running: the next tick skips.
  reportInFlight: boolean;
  // The window in front when last told (`frontChanged`).
  front: number | null;
}

export function createActivity(dock: DockView, sessions: Sessions, agentState: AgentStateRules, attention: Attention, dockStore: DockStore, placeholders: PlaceholderPages): Activity {
  const ac: Activity = {
    dock,
    sessions,
    agentState,
    attention,
    dockStore,
    placeholders,
    outputRefreshPending: false,
    lastOutputRefreshAt: 0,
    reportInFlight: false,
    front: null,
  };
  dockStore.onStatus = (stableId, status) => onServerStatus(ac, stableId, status);
  return ac;
}

// Readings arrive a few times a second while terminals print, and each
// refresh rebuilds the whole dock: one that changes what a row shows
// (`now`) goes at once, the rest at most every OUTPUT_REFRESH_MIN_INTERVAL_MS.
export const OUTPUT_REFRESH_MIN_INTERVAL_MS = 250;

export function scheduleOutputRefresh(ac: Activity, now: boolean): void {
  const run = (): void => {
    ac.lastOutputRefreshAt = Date.now();
    sweepAttention(ac.attention);
    ac.dock.redraw();
  };
  const wait = OUTPUT_REFRESH_MIN_INTERVAL_MS - (Date.now() - ac.lastOutputRefreshAt);
  if (now || (wait <= 0 && !ac.outputRefreshPending)) {
    run();
    return;
  }
  if (ac.outputRefreshPending) return;
  ac.outputRefreshPending = true;
  // A timer: the redraw is scheduled, not work in progress.
  registerHandler("orchestrator_output_refresh", () => {
    ac.outputRefreshPending = false;
    run();
  });
  editor.setTimeout(wait, "orchestrator_output_refresh");
}

// The workspace with stable id `stableId` has a new status from the server
// (null: it stopped): keep its reading, and bring its row up to date.
export function onServerStatus(ac: Activity, stableId: string, status: unknown): void {
  const s = [...allSessions(ac.sessions)].find((x) => x.stableId === stableId && !x.discovered);
  const before = s ? sessionState(ac.agentState, s) : null;
  const reading = readingOf(status);
  if (reading) ac.agentState.readings.set(stableId, reading);
  else ac.agentState.readings.delete(stableId);
  if (!s) return;
  const renamed = applyReading(ac, s);
  scheduleOutputRefresh(ac, before !== s.state || renamed);
}

// Bring every row up to date with its reading: rows the server reported
// before they were rows. Redraws when a name changed.
export function applyReadings(ac: Activity): void {
  let renamed = false;
  for (const s of allSessions(ac.sessions)) {
    if (!s.discovered && readingFor(ac.agentState, s) && applyReading(ac, s)) renamed = true;
  }
  if (renamed) ac.dock.redraw();
}

// Take `s`'s reading into its row: its state, when it last printed (for
// the recency order), and the name it takes from its terminal. Whether
// the name changed.
function applyReading(ac: Activity, s: AgentSession): boolean {
  const reading = readingFor(ac.agentState, s);
  const printed = Math.max(0, ...(reading?.terminals ?? []).map((t) => t.output_at ?? 0));
  s.lastOutputAt = printed > 0 ? printed : null;
  s.state = sessionState(ac.agentState, s);
  // Terminal output is activity: the dock's day-granularity recency order
  // (persisted at most once per session per day).
  if (s.state === "working") markSessionActiveToday(ac.dockStore, s);
  const title = ((reading && namingTerminal(reading)?.title) ?? "").trim();
  if (!title || s.terminalTitle === title) return false;
  s.terminalTitle = title;
  applyResolvedLabel(ac.placeholders, s);
  return true;
}

// Another window is in front: what the one left did while in front was
// seen as it happened, and what the one now in front did is seen now.
export function frontChanged(ac: Activity): void {
  const now = editor.activeWindow();
  for (const id of new Set([ac.front, now])) {
    const s = id === null ? undefined : getSession(ac.sessions, id);
    if (s) seeSession(ac, s);
  }
  ac.front = now;
}

// The user looked at `s`: the work it did is seen (the server's to forget,
// for every client).
export function seeSession(ac: Activity, s: AgentSession): void {
  const w = serverWorkspace(ac.dockStore, s);
  if (!w || !readingFor(ac.agentState, s)) return;
  editor.workspaceServer("workspace.seen", { workspace: w.id }).catch((e) => {
    editor.warn(`orchestrator: workspace.seen: ${e}`);
  });
}

// =============================================================================
// What agents report about themselves
//
// Claude Code keeps a record of each running process in its session registry
// (`<config>/sessions/<pid>.json`) with its status: `busy` while it works,
// `waiting` the moment it asks you something (and why: `permission prompt`),
// `idle` at its prompt. For a workspace with Claude in it, that is the state —
// better than anything read off the screen, which cannot tell a question from
// a line that merely looks like one, nor a blinking cursor from work.
// =============================================================================

// How often the registry is read: one directory listing and a few small files.
export const AGENT_REPORT_MS = 1500;

/** The Claude CLI's config directory: `$CLAUDE_CONFIG_DIR`, or `~/.claude`. */
async function claudeConfigDir(): Promise<string> {
  return (await editor.getEnv("CLAUDE_CONFIG_DIR")) || editor.pathJoin(editor.getHomeDir(), ".claude");
}

/** Read the registry and set each local workspace's `reported` from the live
 *  process working in its root, or clear it when there is none. A workspace
 *  on another machine has its agents' records there, so its state is the
 *  server's reading of its screen. Redraws and announces when a state changed. */
export async function refreshAgentReports(ac: Activity): Promise<void> {
  if (ac.reportInFlight) return;
  ac.reportInFlight = true;
  try {
    // A pid is checked with `ps`, which Windows lacks.
    if ((await editor.getEnv("OS")) === "Windows_NT") return;
    await readAgentReports(ac);
  } finally {
    ac.reportInFlight = false;
  }
}

async function readAgentReports(ac: Activity): Promise<void> {
  const local = [...allSessions(ac.sessions)].filter((s) => !s.discovered && !s.pending && !s.remote);
  if (local.length === 0) return;
  const dir = editor.pathJoin(await claudeConfigDir(), "sessions");
  const records: string[] = [];
  try {
    for (const entry of await editor.readDir(editor.localPath(dir))) {
      if (!entry.is_file || !/^\d+\.json$/.test(entry.name)) continue;
      const text = await editor.readFile(editor.localPath(editor.pathJoin(dir, entry.name)));
      if (text) records.push(text);
    }
  } catch {
    // No registry: nothing reports.
  }
  const roots = new Set(local.map((s) => liveNormPath(s.root)));
  const reports = parseClaudeReports(records).filter((r) => roots.has(r.cwd));
  let alive = new Set<number>();
  if (reports.length > 0) {
    // A session that crashed leaves its record; only a running process counts.
    const ps = await editor.spawnHostProcess("ps", ["-o", "pid=", "-p", [...new Set(reports.map((r) => r.pid))].join(",")]);
    alive = new Set(ps.stdout.split("\n").map((l) => Number(l.trim())).filter((n) => n > 0));
  }
  const byCwd = latestReportByCwd(reports, alive);
  let changed = false;
  for (const s of local) {
    // The session may have gone while `ps` ran.
    if (getSession(ac.sessions, s.id) !== s) continue;
    const before = sessionState(ac.agentState, s);
    const r = byCwd.get(liveNormPath(s.root));
    const next = r
      ? { state: r.state, status: r.status, reason: r.waitingFor ?? null, since: r.since, pid: r.pid }
      : undefined;
    const same = (s.reported === undefined && next === undefined) ||
      (s.reported !== undefined && next !== undefined && s.reported.status === next.status &&
        s.reported.since === next.since && s.reported.pid === next.pid && s.reported.reason === next.reason);
    if (same) continue;
    // A turn that ended while you looked elsewhere is unseen work (✓).
    if (turnEndedUnseen(s.reported?.state, next?.state, s.id === editor.activeWindow())) {
      s.workedSinceSeen = true;
    }
    s.reported = next;
    if (sessionState(ac.agentState, s) !== before) changed = true;
  }
  if (changed) {
    sweepAttention(ac.attention);
    ac.dock.redraw();
  }
}
