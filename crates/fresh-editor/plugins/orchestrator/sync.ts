/// <reference path="../lib/fresh.d.ts" />

// Keeping the session list in step with the editor: its windows, the
// workspaces it has saved, and the git worktrees on disk that are not open
// in any window.

import { label, raw } from "../lib/widgets.ts";
import { type Creator, claimPendingRemoteFacet, settleDismissed } from "./create.ts";
import { type DockStore, customNameFor, workspaceCustomName } from "./dock_store.ts";
import { isInternalWorktreePath, listLinkedWorktrees, resolveCanonicalRepoRoot } from "./git.ts";
import { type PlaceholderPages, applyResolvedLabel } from "./placeholder.ts";
import { type Sessions, allSessions, discoveredIdFor, dropSession, forgetDiscoveredId, getSession, isClosing, putSession, sessionEntries, sessionIds, settleClosing } from "./sessions.ts";
import { configuredWorktreeRefreshMs } from "./settings.ts";
import { type AgentSession, type DockView, type SessionBackend } from "./types.ts";
import { normRoot } from "./util.ts";

const editor = getEditor();

// What the session list was last synced from: the workspace files scanned,
// whether the full workspace registry was asked for, the worktree scan
// under way and the timer that repeats it. Make one with
// `createSessionSync`; only this module reads or changes its fields.
export interface SessionSync {
  dock: DockView;
  sessions: Sessions;
  dockStore: DockStore;
  placeholders: PlaceholderPages;
  creator: Creator;
  sessionContentByRoot: Map<string, SessionContent>;
  // The editor reads only the launch directory's workspaces at startup; the
  // rest of the registry is read once something lists them to the user. The
  // dock is that something: the first time it lists
  // workspaces, ask for the rest and redraw when they are in.
  allWorkspacesRequested: boolean;
  discoveryInFlight: boolean;
  // Periodic re-scan. Discovery otherwise runs only when the dock opens, so a dock left open kept listing worktrees that had been removed
  // and never showed new ones until it was toggled. One host timer at the
  // configured period (`worktree_refresh_seconds`, 0 = off); each tick is a
  // no-op unless a panel is up with its discovered rows shown, so a closed
  // dock spawns no git.
  worktreeRefreshTimer: number | null;
  worktreeRefreshPeriodMs: number;
}

export function createSessionSync(dock: DockView, sessions: Sessions, dockStore: DockStore, placeholders: PlaceholderPages, creator: Creator): SessionSync {
  return {
    dock,
    sessions,
    dockStore,
    placeholders,
    creator,
    sessionContentByRoot: new Map<string, SessionContent>(),
    allWorkspacesRequested: false,
    discoveryInFlight: false,
    worktreeRefreshTimer: null,
    worktreeRefreshPeriodMs: 0,
  };
}

// Per-session content summary keyed by canonical session root, built
// from the on-disk workspace files. The restored shell windows don't
// carry their open-tab layout (it's lazily re-warmed on first dive), so
// the workspace file is the only place to learn how much a session
// holds. Rebuilt each time the dock opens. A session is "trivial"
// when it has no terminal and at most one real file/unnamed buffer —
// the empty-unnamed-buffer and single-file cases the filter targets.
export interface SessionContent {
  files: number;
  hasTerminal: boolean;
  trivial: boolean;
}

// What the workspace at this root holds, as of the last scan.
export function sessionContent(sy: SessionSync, root: string): SessionContent | undefined {
  return sy.sessionContentByRoot.get(normRoot(root));
}

// Scan `<dataDir>/workspaces/*.json` and summarise each session's open
// content. Mirrors the host's own `discover_sessions` (which keys on the
// file's `working_dir`), so a root matches regardless of how the
// filename was percent-encoded. Best-effort: unreadable / unparseable
// files are skipped, and a missing summary is treated as "not trivial"
// (shown) by the filter, so we never hide a session we couldn't classify.
export function scanSessionContent(sy: SessionSync): void {
  sy.sessionContentByRoot.clear();
  const dir = editor.pathJoin(editor.getDataDir(), "workspaces");
  let entries: DirEntry[];
  try {
    entries = editor.readDir(editor.localPath(dir));
  } catch {
    return;
  }
  if (!entries) return;
  for (const e of entries) {
    if (!e.is_file || !e.name.endsWith(".json")) continue;
    const raw = editor.readFile(editor.localPath(editor.pathJoin(dir, e.name)));
    if (!raw) continue;
    let ws: Record<string, unknown>;
    try {
      ws = JSON.parse(raw);
    } catch {
      continue;
    }
    const wd = ws["working_dir"];
    if (typeof wd !== "string") continue;
    let files = 0;
    let hasTerminal = Array.isArray(ws["terminals"]) &&
      (ws["terminals"] as unknown[]).length > 0;
    const splits = ws["split_states"];
    if (splits && typeof splits === "object") {
      for (const sv of Object.values(splits as Record<string, unknown>)) {
        const tabs = (sv as Record<string, unknown> | null)?.["open_tabs"];
        if (!Array.isArray(tabs)) continue;
        for (const t of tabs) {
          if (t && typeof t === "object") {
            if ("File" in t || "Unnamed" in t) files++;
            else if ("Terminal" in t) hasTerminal = true;
          }
        }
      }
    }
    sy.sessionContentByRoot.set(normRoot(wd), {
      files,
      hasTerminal,
      trivial: !hasTerminal && files <= 1,
    });
  }
}

// =============================================================================
// Session-list reconciliation
// =============================================================================

// Remote facet derived from the host's `WindowInfo.remote` backend identity.
// Present for SSH/Kubernetes sessions — including *dormant* ones restored
// from disk that have never connected this run — so their dock rows carry
// the backend glyph + detail and a disconnected ("stopped") state instead of
// masquerading as local sessions. Plugin-managed backends (devcontainer)
// carry no host facet; theirs still arrives via `pendingRemoteFacet`.
export function backendFacet(info: WindowInfo): AgentSession["remote"] | undefined {
  if (!info.remote) return undefined;
  return {
    kind: info.remote.kind as SessionBackend,
    detail: info.remote.detail,
    state: info.remote.connected ? "running" : "stopped",
  };
}

export function requestAllWorkspaces(sy: SessionSync): void {
  if (sy.allWorkspacesRequested) return;
  sy.allWorkspacesRequested = true;
  void editor.loadWorkspaces().then(() => {
    reconcileSessions(sy);
    sy.dock.redraw();
  });
}

export function reconcileSessions(sy: SessionSync): void {
  const editorSessions = editor.listWindows();
  const seen = new Set<number>();
  for (const s of editorSessions) {
    seen.add(s.id);
    // A window we just closed for a lifecycle action still shows up in the
    // host snapshot until the deferred close lands. Keep it out of the
    // model rather than re-adding the row the user just deleted.
    if (isClosing(sy.sessions, s.id)) {
      dropSession(sy.sessions, s.id);
      continue;
    }
    const existing = getSession(sy.sessions, s.id);
    if (!existing) {
      // A born-attached remote window (created by core after
      // `attachRemoteAgent({ window: true })`) surfaces here for the first
      // time. Core makes it the *active* window, so claim the pending facet
      // only for the active id — otherwise a pre-existing untracked window
      // processed first would wrongly grab it. Cleared once claimed.
      const remote = s.id === editor.activeWindow() ? claimPendingRemoteFacet(sy.creator) : undefined;
      putSession(sy.sessions, s.id, {
        id: s.id,
        stableId: s.stable_id || undefined,
        label: customNameFor(sy.dockStore, s.stable_id || undefined, s.root) ?? s.label,
        hostLabel: s.label,
        root: s.root,
        projectPath: s.project_path,
        sharedWorktree: s.shared_worktree ?? false,
        terminalId: null,
        // Idle until the terminal actually prints something — we have
        // no evidence of work yet. `lastOutputAt` is the real signal;
        // `state` is recomputed from it at render time.
        state: "idle",
        lastOutputAt: null,
        createdAt: Date.now(),
        remote: remote ?? backendFacet(s),
      });
    } else {
      // Track the host's raw label, then re-resolve the display name (a
      // manual rename or terminal auto-name overrides it). The stable id
      // is adopted first — the manual-name lookup is keyed by it.
      existing.stableId = s.stable_id || undefined;
      existing.hostLabel = s.label;
      applyResolvedLabel(sy.placeholders, existing);
      existing.root = s.root;
      existing.projectPath = s.project_path;
      if (s.shared_worktree != null) existing.sharedWorktree = s.shared_worktree;
      // Keep the backend facet in step with the host's view: adopt it when
      // missing (a dormant session that predates the facet, or one whose
      // plugin-side record was created before the snapshot carried it), and
      // track the connected/disconnected flip so a promoted or dropped
      // backend re-badges the row. A plugin-owned lifecycle state
      // ("starting") is left alone — it resolves through its own path.
      const facet = backendFacet(s);
      if (facet) {
        if (!existing.remote) {
          existing.remote = facet;
        } else if (existing.remote.state !== "starting") {
          existing.remote.state = facet.state;
        }
      } else if (existing.remote && existing.remote.state !== "starting") {
        // The window detached: drop the badge, or the row keeps naming a
        // backend it has left. "starting" is left alone; the connect sets it
        // before the window has a backend to report.
        existing.remote = undefined;
      }
    }
  }
  // Live windows live in the positive id space; their absence from
  // `listWindows()` means they were closed, so drop them. Discovered
  // worktrees (negative ids) are NOT backed by a window and must
  // survive this sweep — they're pruned separately, against the
  // on-disk worktree set, by `refreshDiscoveredWorktrees`.
  for (const id of sessionIds(sy.sessions)) {
    if (id > 0 && !seen.has(id)) {
      // A placeholder's window closed under it: its create is over.
      if (getSession(sy.sessions, id)?.pending) settleDismissed(sy.creator, id);
      dropSession(sy.sessions, id);
    }
  }
  // Retire tombstones whose window the host has now actually closed: a
  // live window is added to `seen` above (before the tombstone skip), so
  // `!seen.has(id)` means the close landed and `listWindows()` no longer
  // reports it. Clearing it keeps a future window that reuses the id from
  // being wrongly suppressed.
  settleClosing(sy.sessions, seen);
  // A worktree that's now open as a live window must not also linger
  // as a discovered row. Drop any discovered entry whose root a live
  // session already occupies.
  const liveRoots = new Set<string>();
  for (const s of allSessions(sy.sessions)) {
    if (!s.discovered) liveRoots.add(s.root);
  }
  for (const [id, s] of sessionEntries(sy.sessions)) {
    if (s.discovered && liveRoots.has(s.root)) dropSession(sy.sessions, id);
  }
}

// =============================================================================
// Discovered-worktree scan
//
// Surfaces worktrees that exist on disk but have no live editor
// window, so the user doesn't have to add them by hand. Because
// open sessions can span several repos, `git worktree list` must
// run once *per project*: the scan set is the distinct canonical
// repo roots of every live session, plus the editor's cwd repo.
// Each linked worktree not already open (and not an
// orchestrator-internal tree) becomes a discovered row that dives
// by attaching a fresh session to it.
// =============================================================================

export async function refreshDiscoveredWorktrees(sy: SessionSync): Promise<void> {
  if (sy.discoveryInFlight) return;
  sy.discoveryInFlight = true;
  try {
    reconcileSessions(sy);

    // (1) Candidate dirs: every live session's root + the editor
    //     cwd. Resolve each to its canonical main repo root and
    //     dedupe so a repo with N open worktrees is scanned once.
    const candidates = new Set<string>([editor.getCwd()]);
    for (const s of allSessions(sy.sessions)) {
      if (!s.discovered) candidates.add(s.root);
    }
    const mainRoots = new Set<string>();
    for (const dir of candidates) {
      const canonical = await resolveCanonicalRepoRoot(dir);
      if (canonical) mainRoots.add(canonical);
    }

    // (2) Roots already occupied by a live session — discovered rows
    //     for these would be duplicates.
    const liveRoots = new Set<string>();
    for (const s of allSessions(sy.sessions)) {
      if (!s.discovered) liveRoots.add(s.root);
    }

    // (3) Scan each repo and collect the linked worktrees worth
    //     surfacing.
    const foundPaths = new Set<string>();
    for (const repoRoot of mainRoots) {
      const listed = await listLinkedWorktrees(repoRoot);
      if (!listed) continue;
      for (const wt of listed.worktrees) {
        if (liveRoots.has(wt.path)) continue;
        if (isInternalWorktreePath(wt.path)) continue;
        foundPaths.add(wt.path);
        const id = discoveredIdFor(sy.sessions, wt.path);
        const label = wt.branch || editor.pathBasename(wt.path);
        const existing = getSession(sy.sessions, id);
        if (existing) {
          existing.hostLabel = label;
          applyResolvedLabel(sy.placeholders, existing);
          existing.root = wt.path;
          existing.projectPath = listed.mainRoot;
          existing.branch = wt.branch;
        } else {
          putSession(sy.sessions, id, {
            id,
            label: customNameFor(sy.dockStore, undefined, wt.path) ?? label,
            hostLabel: label,
            root: wt.path,
            projectPath: listed.mainRoot,
            sharedWorktree: false,
            terminalId: null,
            // Discovered on-disk rows have no live terminal; they render
            // a `· on-disk` tag, not a pill, so state is moot — idle.
            state: "idle",
            lastOutputAt: null,
            createdAt: Date.now(),
            discovered: true,
            branch: wt.branch,
          });
        }
      }
    }

    // (4) Prune discovered rows that vanished from disk (or got
    //     opened, picked up by the liveRoots check above).
    for (const [id, s] of sessionEntries(sy.sessions)) {
      if (s.discovered && !foundPaths.has(s.root)) {
        dropSession(sy.sessions, id);
        forgetDiscoveredId(sy.sessions, s.root);
      }
    }
  } finally {
    sy.discoveryInFlight = false;
  }
  sy.dock.redraw();
}

export function syncWorktreeRefreshTimer(sy: SessionSync): void {
  const want = configuredWorktreeRefreshMs();
  if (want === sy.worktreeRefreshPeriodMs) return;
  if (sy.worktreeRefreshTimer !== null) {
    editor.clearInterval(sy.worktreeRefreshTimer);
    sy.worktreeRefreshTimer = null;
  }
  sy.worktreeRefreshPeriodMs = want;
  if (want > 0) {
    sy.worktreeRefreshTimer = editor.setInterval(want, "orchestrator_worktree_refresh_tick");
  }
}

/// Resolve the `workspaceId | windowId` pair every workspace verb takes to a
/// live session, or `null` when nothing matches.
///
/// Reconciles first for the same reason `listWorkspaces` does: a workspace
/// created moments ago is only in the model once the host's window list has
/// been folded in, and a caller acting on an id it was just handed should not
/// have to sleep first.
export function resolveWorkspace(sy: SessionSync, target: string | number): AgentSession | null {
  reconcileSessions(sy);
  // Match on either identity. `workspaceId` (the host's `stable_id`) is the
  // one worth recording; `windowId` is accepted because it is right there in
  // the same summary and a caller reaching for it is not wrong to.
  if (typeof target === "number") return getSession(sy.sessions, target) ?? null;
  if (!target) return null;
  const windows = editor.listWindows();
  for (const session of allSessions(sy.sessions)) {
    const stable = windows.find((w) => w.id === session.id)?.stable_id;
    if (stable === target) return session;
  }
  // A CLI caller may only have the dock's name or the window number.
  if (/^-?\d+$/.test(target)) return getSession(sy.sessions, Number(target)) ?? null;
  for (const session of allSessions(sy.sessions)) {
    if (session.label === target || session.hostLabel === target || workspaceCustomName(sy.dockStore, session) === target) {
      return session;
    }
  }
  return null;
}
