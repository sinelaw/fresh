/// <reference path="../lib/fresh.d.ts" />

// Agent activity: what a workspace's terminal output and exit say about
// its agent (working, quiet, a question on screen), and when the dock is
// redrawn for it.

import { type AgentStateRules, QUESTION_CONTEXT_LINES, SCREEN_POLL_JITTER_MS, SCREEN_POLL_MS, idleAfterMs, noteRecentLine, noteTerminalExit, noteTerminalOutput, reapTerminalStamps, recentLineCount, sessionState, workMinMs } from "./agent_state.ts";
import { type Attention, sweepAttention } from "./attention.ts";
import { type DockStore, markSessionActiveToday } from "./dock_store.ts";
import { type PlaceholderPages, applyResolvedLabel } from "./placeholder.ts";
import { type Sessions, getSession } from "./sessions.ts";
import { type AgentSession, type DockView } from "./types.ts";

const editor = getEditor();

// When the layout last changed and the dock redraws output asks for. Make
// one with `createActivity`; only this module reads or changes its fields.
export interface Activity {
  dock: DockView;
  sessions: Sessions;
  agentState: AgentStateRules;
  attention: Attention;
  dockStore: DockStore;
  placeholders: PlaceholderPages;
  // When the layout changes (the terminal resized, the dock shown or
  // hidden) every terminal redraws at once; that burst is not the agent
  // working. Output inside this window from a session that was quiet is
  // ignored — a real burst that starts at the same moment counts from its
  // next line.
  layoutChangedAt: number;
  // `sessionState` buckets `working`/`idle` from `lastOutputAt` at render
  // time, but a re-render only happens on *new* output. So when a session
  // goes quiet nothing repaints it, and the row freezes on `working` until
  // some unrelated event forces a redraw. This schedules one refresh just
  // past the idle window so the working→idle flip happens on its own. The
  // token collapses back-to-back outputs into a single pending sweep, and
  // because it covers the *most recent* output across all sessions, the
  // sweep recomputes (and idles) every quiet session at once.
  idleSweepToken: number;
  outputRefreshPending: boolean;
  lastOutputRefreshAt: number;
}

export function createActivity(dock: DockView, sessions: Sessions, agentState: AgentStateRules, attention: Attention, dockStore: DockStore, placeholders: PlaceholderPages): Activity {
  return {
    dock,
    sessions,
    agentState,
    attention,
    dockStore,
    placeholders,
    layoutChangedAt: 0,
    idleSweepToken: 0,
    outputRefreshPending: false,
    lastOutputRefreshAt: 0,
  };
}

// Record one terminal line for the blocked-prompt heuristic. Blank lines
// and pure control noise are skipped so a redraw can't push the real
// question out of the window; the buffer is capped at recentLineCount().
//
// Four escape shapes, not one, and the order matters: OSC first (it runs to
// a BEL or ST and would otherwise be eaten piecemeal), then CSI, then the
// charset designators and the remaining two-character escapes, then the bare
// C0 bytes an agent emits for a spinner. Tab survives; it is content.
//
// These rows are shown verbatim in the Explain popup, so a line that is only
// cursor-parking and a bell has to read as empty rather than as the question
// that blocked the agent.
// Read the bottom of the agent's screen (see `AgentSession.screenTail`):
// every SCREEN_POLL_MS while output flows, and once more when it stops. One
// read loop per session: a chatty terminal calls this on every output
// batch, and a call that finds the loop running leaves it to it.
export function scheduleScreenTail(ac: Activity, s: AgentSession): void {
  if (s.screenTailPending) return;
  s.screenTailPending = true;
  const quietFor = (): number => (s.lastOutputAt === null ? Infinity : Date.now() - s.lastOutputAt);
  const run = async (): Promise<void> => {
    // The first read comes soon: output after a quiet spell is when the
    // screen most likely changed (a question answered, a new one asked).
    let wait = 250;
    for (;;) {
      const idle = idleAfterMs(ac.agentState);
      if (quietFor() < idle) {
        await editor.delay(Math.max(50, Math.min(wait, idle - quietFor() + 50)));
      }
      wait = SCREEN_POLL_MS + Math.floor(Math.random() * SCREEN_POLL_JITTER_MS);
      const screens = await editor.getTerminalScreens(s.id);
      if (getSession(ac.sessions, s.id) !== s) break;
      const before = sessionState(ac.agentState, s);
      noteScreenTail(ac, s, screens);
      if (sessionState(ac.agentState, s) !== before) {
        sweepAttention(ac.attention);
        ac.dock.redraw();
      }
      if (quietFor() >= idleAfterMs(ac.agentState)) break;
    }
    s.screenTailPending = false;
  };
  void run().catch(() => {
    s.screenTailPending = false;
  });
}

// Keep what a screen read found: the bottom rows of the agent's own
// terminal — the window's only one, or the one its tab names after the
// agent. With several and none named for it there is no telling which is
// the agent's, and a side shell's `[y/N]` must not mark the agent as
// needing you, so there is no tail and the cursor-row history (which keeps
// to the agent's own terminal) is what counts.
function noteScreenTail(ac: Activity, s: AgentSession, screens: TerminalScreen[]): void {
  const own = screens.length <= 1
    ? screens
    : screens.filter((sc) => s.terminalTitle && sc.name === s.terminalTitle);
  if (own.length === 0) {
    s.screenTail = undefined;
    s.screenContext = undefined;
    s.screenTailSince = undefined;
    s.screenTailReads = 0;
    return;
  }
  const lines = recentLineCount(ac.agentState);
  const tail: string[] = [];
  const context: string[] = [];
  for (const sc of own) {
    const rows = sc.lines.map((l) => l.trim()).filter((l) => l !== "");
    tail.push(...rows.slice(-lines));
    context.push(...rows.slice(-(lines + QUESTION_CONTEXT_LINES)));
  }
  if (s.screenTail === undefined || s.screenTail.join("\n") !== tail.join("\n")) {
    s.screenTailSince = Date.now();
    s.screenTailReads = 1;
  } else {
    s.screenTailReads = (s.screenTailReads ?? 0) + 1;
  }
  s.screenTail = tail;
  s.screenContext = context;
}

// Grace window after a session becomes active during which terminal
// output is attributed to the activation redraw (or an attach's shell
// startup), not the agent — so selecting a session doesn't flash it
// `working`.
export const ACTIVATION_GRACE_MS = 1500;

export function noteLayoutChange(ac: Activity): void {
  ac.layoutChangedAt = Date.now();
}

// =============================================================================
// Agent activity tracking from terminal output / exit
//
// We only claim what the terminal can prove: a session is "working" while
// it's actively printing, "idle" once it goes quiet. The signal is the
// timestamp of the last output; `sessionState` buckets it against
// idleAfterMs() at render time. We don't poll the process, so this tracks
// *output*, not liveness — a wedged agent reads idle, same as a finished
// one, which is the honest limit of what we can see from here.
//
// Keyed by `window_id`, not the one terminal id Orchestrator spawned: a
// session is its editor window (its id == the session id), so output from
// ANY terminal in that window counts — a second shell the user opened, an
// agent that re-execs, etc. The host fires `terminal_output` on every PTY
// read, so this also lights up for in-place redraws and carriage-return
// progress bars, not just newline-terminated lines.
// =============================================================================

// Output arrives dozens of times a second and each refresh rebuilds the
// whole dock: one that changes what a row shows (`now`) goes at once, the
// rest at most every OUTPUT_REFRESH_MIN_INTERVAL_MS.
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
  void editor.delay(wait).then(() => {
    ac.outputRefreshPending = false;
    run();
  });
}

export function scheduleIdleSweep(ac: Activity): void {
  const token = ++ac.idleSweepToken;
  void editor.delay(idleAfterMs(ac.agentState) + 100).then(() => {
    if (ac.idleSweepToken !== token) return;
    // Quiet is when a session turns blocked or done — announce it.
    sweepAttention(ac.attention);
    ac.dock.redraw();
  });
}

export function onTerminalOutput(ac: Activity, payload: HookEventMap["terminal_output"]): void {
  noteTerminalOutput(ac.agentState, payload.terminal_id);
  const s = getSession(ac.sessions, payload.window_id);
  if (s) {
    // Ignore the redraw burst a terminal emits right after its window
    // becomes active — that's not the agent working, and counting it
    // would flash the card to `working` on every selection.
    if (s.activatedAt !== undefined && Date.now() - s.activatedAt < ACTIVATION_GRACE_MS) {
      return;
    }
    // Likewise the redraw every terminal emits when the layout changes
    // (a resize, the dock toggled): a quiet session stays quiet.
    if (
      Date.now() - ac.layoutChangedAt < ACTIVATION_GRACE_MS &&
      (s.lastOutputAt === null || Date.now() - s.lastOutputAt >= idleAfterMs(ac.agentState))
    ) {
      return;
    }
    // Stamp the moment of output. `sessionState` turns this into
    // working/idle; the cached `state` is updated so persistence and
    // any non-render reader see a fresh value too.
    const now = Date.now();
    // Burst bookkeeping for the "done" state: a run of output with gaps
    // shorter than idleAfterMs() is one burst; once it has lasted
    // workMinMs() while the user was looking at another window, there is
    // unseen work. Output while the window is active is seen as it
    // happens, so it never arms the flag (and clears a stale one).
    // A quiet session starting to print flips its row to working.
    const startsWork = s.lastOutputAt === null || now - s.lastOutputAt >= idleAfterMs(ac.agentState);
    if (startsWork) {
      s.burstStartAt = now;
    }
    if (s.id === editor.activeWindow()) {
      s.workedSinceSeen = false;
    } else if (now - (s.burstStartAt ?? now) >= workMinMs(ac.agentState)) {
      s.workedSinceSeen = true;
    }
    s.lastOutputAt = now;
    s.state = "working";
    // Keep the trailing lines of the agent terminal for the blocked-prompt
    // heuristic — only the session's own terminal, so a side shell can't
    // make the row look blocked.
    if (
      (s.terminalId === null || s.terminalId === payload.terminal_id) &&
      typeof payload.last_line === "string"
    ) {
      noteRecentLine(ac.agentState, s, payload.last_line);
      scheduleScreenTail(ac, s);
    }
    // Terminal output is activity — feed the dock's day-granularity recency
    // order (persists at most once per session per day).
    markSessionActiveToday(ac.dockStore, s);
    // Adopt any explicit OSC activity signal (OSC 133 / OSC 9;4) from the
    // session's own terminal — authoritative for the working/idle dot. Only
    // the session's agent terminal (when it has one), so a second shell in
    // the same window can't drive the indicator. `null`/`undefined` leaves
    // the previous state (a program that emits markers, then a batch without
    // one, is still considered running/idle per the last marker).
    if (
      (s.terminalId === null || s.terminalId === payload.terminal_id) &&
      (payload.osc_activity === true || payload.osc_activity === false)
    ) {
      s.oscRunning = payload.osc_activity;
    }
    // Track the terminal's tab title so an un-renamed workspace names itself
    // after whatever it's running. Only adopt the session's own agent
    // terminal (when it has one) so a second shell the user opened in the
    // same window can't hijack the workspace name.
    const title = (payload.terminal_title ?? "").trim();
    let renamed = false;
    if (
      title &&
      (s.terminalId === null || s.terminalId === payload.terminal_id) &&
      s.terminalTitle !== title
    ) {
      s.terminalTitle = title;
      applyResolvedLabel(ac.placeholders, s);
      renamed = true;
    }
    scheduleOutputRefresh(ac, startsWork || renamed);
    // Ensure the row flips back to idle once output stops, even if no
    // further event arrives to trigger a render.
    scheduleIdleSweep(ac);
  }
}

export function onTerminalExit(ac: Activity, payload: HookEventMap["terminal_exit"]): void {
  noteTerminalExit(ac.agentState, payload.terminal_id);
  // The stamps only matter for the seconds after a launch; a dead terminal's
  // are read once at most, so they are dropped on the next exit rather than
  // kept for the life of the editor.
  reapTerminalStamps(ac.agentState);
  const s = getSession(ac.sessions, payload.window_id);
  // Only the session's own agent terminal (or any terminal, when it has
  // none) resets the row: a side shell closing must not blank the badge.
  if (s && (s.terminalId === null || s.terminalId === payload.terminal_id)) {
    // A terminal in this session ended — it can't be the source of work
    // anymore. Drop to idle and clear the timestamp so the row reads idle
    // immediately rather than riding out the idleAfterMs() tail. If another
    // terminal in the same window is still printing, the next
    // `terminal_output` re-marks it working within the debounce window.
    s.lastOutputAt = null;
    s.state = "unknown";
    s.recentLines = [];
    s.screenTail = undefined;
    s.screenContext = undefined;
    s.screenTailSince = undefined;
    s.screenTailReads = 0;
    s.workedSinceSeen = false;
    s.burstStartAt = undefined;
    // The terminal is gone, so any running OSC marker is stale — clear it so
    // a command that never emitted its "done" marker (killed, detached)
    // doesn't leave the row stuck "working".
    s.oscRunning = null;
    sweepAttention(ac.attention);
    ac.dock.redraw();
  }
}
