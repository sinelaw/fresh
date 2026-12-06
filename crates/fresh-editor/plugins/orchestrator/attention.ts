/// <reference path="../lib/fresh.d.ts" />

// Attention: announcing a workspace that turned blocked or done while the
// user was elsewhere, and Jump / Jump Back between the ones waiting.

import { text } from "../lib/widgets.ts";
import { type AgentStateRules, STATE_SYMBOL, agentQuestionLine, sessionState } from "./agent_state.ts";
import { type DockStore, workspaceCustomName } from "./dock_store.ts";
import { type Sessions, allSessions, getSession, hasSession, ownsWindow } from "./sessions.ts";
import { dockSettings } from "./settings.ts";
import { type AgentSession, type AgentState } from "./types.ts";

const editor = getEditor();

// The status-bar notice in force and the chain of jumps under way. Make
// one with `createAttention`; only this module reads or changes its fields.
export interface Attention {
  sessions: Sessions;
  agentState: AgentStateRules;
  dockStore: DockStore;
  // Where "Jump Back" returns to: the window the first jump of a chain left.
  jumpReturnId: WindowId | null;
  // The windows visited by the current chain of jumps (blocked → done → …),
  // so the same command walks each pending workspace once and then goes
  // back, instead of bouncing between two that stay pending.
  jumpVisited: Set<WindowId>;
  // The notice currently in the status bar, so it can be retired when its
  // workspace is looked at or moves on. `setStatus` writes to whichever window
  // is active at the time and only that window can clear it, so the notice has
  // to remember where it landed or a retired one lingers there.
  lastNotice: { id: WindowId; state: AgentState; windowId: WindowId } | null;
  noticeWindows: Set<WindowId>;
}

export function createAttention(sessions: Sessions, agentState: AgentStateRules, dockStore: DockStore): Attention {
  return {
    sessions,
    agentState,
    dockStore,
    jumpReturnId: null,
    jumpVisited: new Set<WindowId>(),
    lastNotice: null,
    noticeWindows: new Set<WindowId>(),
  };
}

export function showNotice(at: Attention, text: string): void {
  editor.setStatus(text);
  at.noticeWindows.add(editor.activeWindow());
}

export function clearNoticeHere(at: Attention): void {
  editor.setStatus("");
  at.noticeWindows.delete(editor.activeWindow());
}

// No host API rings the terminal bell, so write BEL to the controlling tty
// from a child process; the terminal (or tmux, which forwards it) sounds it.
export function ringBell(): void {
  try {
    void Promise.resolve(editor.spawnHostProcess("sh", ["-c", "printf '\\a' > /dev/tty"])).catch(
      () => undefined,
    );
  } catch {
    // No shell / no tty: the notice still shows.
  }
}

// `● name needs you · <key> to jump` — the key from the user's binding for
// `orchestrator_jump` when there is one, else the command's palette name.
export function noticeText(at: Attention, s: AgentSession, st: AgentState): string {
  // The status bar's message slot is short, so: the workspace's own name
  // (rename or host label, not the `name · title` dock row), and the jump
  // key only when one is bound — the palette command is always there.
  const name = workspaceCustomName(at.dockStore, s) || s.hostLabel || s.label;
  const body =
    st === "blocked"
      ? editor.t("notify.needs_you", { name })
      : editor.t("notify.done", { name });
  const key =
    editor.getKeybindingLabel("orchestrator_jump", "normal") ??
    editor.getKeybindingLabel("orchestrator_jump", null);
  return `${STATE_SYMBOL[st].glyph} ${body}` + (key ? ` ${editor.t("notify.jump_key", { key })}` : "");
}

// Announce every session whose state just became blocked/done while the
// user was elsewhere, and retire a notice whose workspace was looked at
// or moved on. Called wherever a state can change: terminal output, the
// idle sweep, a terminal exit, a window switch.
export function sweepAttention(at: Attention): void {
  const active = editor.activeWindow();
  const settings = dockSettings();
  const mode = settings.notifications ?? "all";
  if (at.noticeWindows.has(active) && at.lastNotice?.windowId !== active) clearNoticeHere(at);
  // One sweep can flip several sessions at once (they went quiet in the
  // same window); the status bar holds one line, so a needs-you wins over
  // a finished, and the bell rings once.
  let announce: { s: AgentSession; st: AgentState } | null = null;
  for (const s of allSessions(at.sessions)) {
    if (s.discovered || s.pending) continue;
    const st = sessionState(at.agentState, s);
    if (st === s.notifiedState) continue;
    s.notifiedState = st;
    if (s.id === active) continue;
    if (st !== "blocked" && st !== "done") continue;
    if (mode === "off" || (mode === "needs-you" && st !== "blocked")) continue;
    if (st === "blocked") {
      // `done` can't repeat without a fresh burst (activation clears it);
      // `blocked` can, so it is keyed on the question itself.
      const prompt = agentQuestionLine(at.agentState, s) ?? "";
      if (prompt === s.announcedPrompt) continue;
      s.announcedPrompt = prompt;
    }
    if (!announce || (st === "blocked" && announce.st !== "blocked")) announce = { s, st };
  }
  if (announce) {
    at.lastNotice = { id: announce.s.id, state: announce.st, windowId: active };
    showNotice(at, noticeText(at, announce.s, announce.st));
    if (settings.notify_sound) ringBell();
  }
  if (at.lastNotice) {
    const s = getSession(at.sessions, at.lastNotice.id);
    if (!s || s.id === active || sessionState(at.agentState, s) !== at.lastNotice.state) {
      if (at.lastNotice.windowId === active) clearNoticeHere(at);
      at.lastNotice = null;
    }
  }
}

// The workspace the user should look at next: blocked before done, each in
// the order the dock lists them, never the one they are already in.
export function attentionTarget(at: Attention): WindowId | null {
  const active = editor.activeWindow();
  // A create that failed waits on the user (retry or dismiss) just as a
  // blocked agent does, and the Workboard's beacon counts it as waiting.
  const failed = (s: AgentSession): boolean => s.pending?.phase === "error";
  const live = [...allSessions(at.sessions)].filter(
    (s) =>
      !s.discovered && (!s.pending || failed(s)) && ownsWindow(s.id) && s.id !== active &&
      !at.jumpVisited.has(s.id),
  );
  const pick = (st: AgentState): WindowId | null =>
    live.find((s) => (failed(s) ? "blocked" : sessionState(at.agentState, s)) === st)?.id ?? null;
  return pick("blocked") ?? pick("done");
}

// Remember where a jump to `target` came from, so Jump Back returns there.
// A fresh chain starts from wherever the user is; a continued one keeps its
// original return point.
export function recordJump(at: Attention, target: WindowId): void {
  const from = editor.activeWindow();
  if (!at.jumpVisited.has(from)) {
    at.jumpReturnId = from;
    at.jumpVisited.clear();
    at.jumpVisited.add(from);
  }
  at.jumpVisited.add(target);
}

// Jump to what needs you; with nothing pending, the same command returns
// to where the last jump came from (so one key toggles there and back).
export function jumpToAttention(at: Attention): void {
  const target = attentionTarget(at);
  if (target === null) {
    if (at.jumpReturnId === null) {
      at.jumpVisited.clear();
      editor.setStatus(editor.t("notify.nothing"));
      return;
    }
    jumpBack(at);
    return;
  }
  recordJump(at, target);
  editor.setActiveWindow(target);
}

export function jumpBack(at: Attention): void {
  at.jumpVisited.clear();
  if (at.jumpReturnId === null || !hasSession(at.sessions, at.jumpReturnId)) {
    at.jumpReturnId = null;
    editor.setStatus(editor.t("notify.no_return"));
    return;
  }
  const to = at.jumpReturnId;
  at.jumpReturnId = editor.activeWindow();
  editor.setActiveWindow(to);
}
