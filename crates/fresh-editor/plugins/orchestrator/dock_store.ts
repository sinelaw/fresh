/// <reference path="../lib/fresh.d.ts" />

// What the dock keeps per workspace across restarts: folders and which
// workspace is in which, expanded folders, custom names, and the day each
// workspace was last active.
//
// The dock presents sessions in a user-organised hierarchy: arbitrary
// folders the user creates to group, nest, and arrange their agent
// sessions and remote connections however they like. Folders and the
// session→folder assignment are editor-global plugin state (the dock
// lists every project's sessions, so the organisation is global, not
// per-project) and persist across restarts.
//
// A session is assigned by a durable key, not its numeric window id:
// the id churns (a discovered on-disk worktree carries a synthetic
// negative id that becomes a positive window id the moment it is
// opened) and isn't stable run-to-run. The durable key is the window's
// stable id when the host reports one (`stableIdKey` — co-tenant
// workspaces share a root, so a per-root key would file them all
// together), falling back to the canonical root path for windowless
// rows and entries written before stable-id keying (§3 of
// orchestrator-sessions.md).

import { raw } from "../lib/widgets.ts";
import { orchestratorSessions } from "./sessions.ts";
import { type AgentSession, type DockFolder } from "./types.ts";
import { normRoot } from "./util.ts";

const editor = getEditor();

export const FOLDERS_KEY = "orchestrator.dock.folders";

export const ASSIGN_KEY = "orchestrator.dock.assignments";

export const EXPANDED_KEY = "orchestrator.dock.expanded";

export const FOLDER_COUNTER_KEY = "orchestrator.dock.folder_counter";

export const FOLDER_NODE_PREFIX = "folder:";

export const SESSION_NODE_PREFIX = "session:";

// Lazily-hydrated in-memory caches, written through to global state on
// every mutation so a later read (or the next launch) sees the change.
let dockFolders: DockFolder[] | null = null;

let dockAssign: Record<string, string> | null = null;

let dockExpanded: Set<string> | null = null;

export function loadFolders(): DockFolder[] {
  if (dockFolders) return dockFolders;
  const raw = editor.getGlobalState(FOLDERS_KEY);
  const out: DockFolder[] = [];
  if (Array.isArray(raw)) {
    for (const e of raw) {
      if (e && typeof e === "object") {
        const rec = e as Record<string, unknown>;
        const id = rec.id;
        const name = rec.name;
        const parent = rec.parent;
        if (typeof id === "string" && typeof name === "string") {
          out.push({ id, name, parent: typeof parent === "string" ? parent : null });
        }
      }
    }
  }
  dockFolders = out;
  return out;
}

export function saveFolders(): void {
  editor.setGlobalState(FOLDERS_KEY, (dockFolders ?? []) as unknown as object);
}

export function loadAssign(): Record<string, string> {
  if (dockAssign) return dockAssign;
  const raw = editor.getGlobalState(ASSIGN_KEY);
  const out: Record<string, string> = {};
  if (raw && typeof raw === "object" && !Array.isArray(raw)) {
    for (const [k, v] of Object.entries(raw as Record<string, unknown>)) {
      if (typeof v === "string") out[k] = v;
    }
  }
  dockAssign = out;
  return out;
}

export function saveAssign(): void {
  editor.setGlobalState(ASSIGN_KEY, (dockAssign ?? {}) as unknown as object);
}

export function loadExpanded(): Set<string> {
  if (dockExpanded) return dockExpanded;
  const raw = editor.getGlobalState(EXPANDED_KEY);
  const out = new Set<string>();
  if (Array.isArray(raw)) {
    for (const v of raw) if (typeof v === "string") out.add(v);
  }
  dockExpanded = out;
  return out;
}

export function saveExpanded(): void {
  editor.setGlobalState(
    EXPANDED_KEY,
    Array.from(dockExpanded ?? new Set<string>()) as unknown as object,
  );
}

export function allocFolderId(): string {
  const raw = editor.getGlobalState(FOLDER_COUNTER_KEY);
  const n = (typeof raw === "number" && raw >= 0 ? Math.floor(raw) : 0) + 1;
  editor.setGlobalState(FOLDER_COUNTER_KEY, n as unknown as object);
  return `df${n}`;
}

export function folderNodeKey(id: string): string {
  return FOLDER_NODE_PREFIX + id;
}

export function sessionNodeKey(id: number): string {
  return SESSION_NODE_PREFIX + id;
}

// Durable store key for a workspace-scoped entry (manual name, folder
// assignment). Keyed by the host's stable id: co-tenant workspaces (a
// tab extracted to a new workspace) share one root, so a per-root key
// would apply the entry to all of them at once. The bare root remains
// both the legacy key (entries written before stable-id keying) and the
// only key available for rows without a live window (discovered
// worktrees).
export function stableIdKey(stableId: string): string {
  return "id:" + stableId;
}

// Whether another live workspace co-tenants `s`'s root. When one does, a
// legacy per-root store entry may still describe *that* workspace, so
// writers must leave it alone — touching it is the "renaming the
// extracted workspace renamed the original too" bug, and its
// move-to-folder twin.
// A workspace still being created is not one: it only borrows its project's
// folder until its own exists, and never reads or writes the folder entry.
export function hasLiveCoTenant(s: AgentSession): boolean {
  const rootKey = normRoot(s.root);
  return [...orchestratorSessions.values()].some(
    (o) => o.id !== s.id && !o.discovered && !o.pending && o.id > 0 && normRoot(o.root) === rootKey,
  );
}

// The folder (root) key a workspace's own settings may use, or null when that
// key is not its own. A row with no stable id has only its folder to go by. A
// workspace with one keeps its settings under it, and the folder entry speaks
// for it only when nothing else claims that folder: not while it is still
// being created (the folder is its project's, borrowed until its worktree
// exists), and not while another live workspace shares the folder (the entry
// may be that one's). The per-workspace stores read and write the folder key
// through this, so a pin, a date or an activity day can't cross over.
export function ownRootKey(s: AgentSession): string | null {
  if (!s.stableId) return normRoot(s.root);
  return s.pending || hasLiveCoTenant(s) ? null : normRoot(s.root);
}

export function folderById(id: string): DockFolder | undefined {
  return loadFolders().find((f) => f.id === id);
}

// Direct child folders of `parent` (null = top level), sorted by name so
// the tree order is stable and predictable.
export function childFoldersOf(parent: string | null): DockFolder[] {
  return loadFolders()
    .filter((f) => (f.parent ?? null) === parent)
    .sort((a, b) => {
      const la = a.name.toLowerCase();
      const lb = b.name.toLowerCase();
      if (la !== lb) return la < lb ? -1 : 1;
      return a.id < b.id ? -1 : 1;
    });
}

// The folder a live session is filed under, or null when it is unfiled
// or its folder was deleted out from under it (treated as top level).
// The session's own stable-id entry wins; an empty string there is an
// explicit "top level" (recorded when unfiling next to a co-tenant, so
// the legacy per-root entry can't pull the row back into a folder).
// Only a session with no entry of its own falls back to the legacy /
// windowless per-root entry.
export function folderOfSession(id: number): string | null {
  const s = orchestratorSessions.get(id);
  if (!s) return null;
  const assign = loadAssign();
  const own = s.stableId ? assign[stableIdKey(s.stableId)] : undefined;
  // A workspace still being created borrows its project's directory as a
  // root (its own doesn't exist yet), so the root-keyed fallback would file
  // it wherever the *project's* workspace lives. Its stable id is its own
  // from birth — that alone speaks for it.
  const a = own !== undefined
    ? own
    : (s.pending && s.stableId ? undefined : assign[normRoot(s.root)]);
  return a && folderById(a) ? a : null;
}

export function createFolder(name: string, parent: string | null): string {
  const id = allocFolderId();
  loadFolders().push({ id, name, parent });
  saveFolders();
  // New folders open expanded so their contents are immediately visible.
  loadExpanded().add(folderNodeKey(id));
  saveExpanded();
  return id;
}

export function renameFolder(id: string, name: string): void {
  const f = folderById(id);
  if (f) {
    f.name = name;
    saveFolders();
  }
}

// ── Per-workspace "last active" day — the dock's within-folder sort key ──
//
// Within a folder the dock lists the most-recently-active workspaces first,
// but at DAY granularity so the order is stable through the day and only
// reshuffles when a workspace crosses a day boundary (a finer key would
// re-sort — and, since a changed serialized row forces a full panel
// teardown/rebuild, flicker — on every render; same rationale as
// `ageString`). We persist the last-active *day number* keyed by canonical
// root so the recency order survives restarts: the in-memory `lastOutputAt`
// / `activatedAt` reset each launch and `createdAt` is stamped at reconcile
// time, so without persistence every workspace would read "active today"
// after a relaunch and the order would collapse to first-seen.
export const LAST_ACTIVE_KEY = "orchestrator.dock.last_active";

export const MS_PER_DAY = 86_400_000;

let dockLastActive: Record<string, number> | null = null;

export function loadLastActive(): Record<string, number> {
  if (dockLastActive) return dockLastActive;
  const raw = editor.getGlobalState(LAST_ACTIVE_KEY);
  const out: Record<string, number> = {};
  if (raw && typeof raw === "object" && !Array.isArray(raw)) {
    for (const [k, v] of Object.entries(raw as Record<string, unknown>)) {
      if (typeof v === "number" && Number.isFinite(v)) out[k] = v;
    }
  }
  dockLastActive = out;
  return out;
}

export function saveLastActive(): void {
  editor.setGlobalState(LAST_ACTIVE_KEY, (dockLastActive ?? {}) as unknown as object);
}

export function todayDayNumber(): number {
  return Math.floor(Date.now() / MS_PER_DAY);
}

// Record that a session was active "today". Writes through to global state
// only when the stored day actually advances, so a chatty terminal (this
// fires on every output batch) persists at most once per session per day
// rather than thrashing the store on every keystroke.
export function markSessionActiveToday(s: AgentSession): void {
  // On-disk (discovered) rows have no activity of their own — their recency
  // is meaningless, so don't record (and they sort oldest, see below).
  if (s.discovered) return;
  // Under its stable id, so workspaces sharing a folder keep their own day,
  // and under the folder when that is its own (a discovered row at the same
  // folder, or a workspace re-made with a new id, finds it there).
  const keys = [s.stableId ? stableIdKey(s.stableId) : null, ownRootKey(s)].filter((k): k is string => !!k);
  const day = todayDayNumber();
  const store = loadLastActive();
  if (keys.every((k) => store[k] === day)) return;
  for (const k of keys) store[k] = day;
  saveLastActive();
}

// The most recent day this session was active, at day granularity. Prefer
// the persisted value — it's the real last-active day, updated on every
// output / activation — so a workspace last used days ago sorts below one
// used today even though both are live *now* (`createdAt` is stamped at
// reconcile time and would otherwise pin every restored session to "today").
// A session with no persisted day yet (never active this run, no history)
// falls back to today, so a brand-new workspace still sorts as current. A
// discovered on-disk row is keyed by the same root as the live session it
// becomes, so opening it never changes its day — hence never its position.
export function sessionLastActiveDay(s: AgentSession): number {
  const store = loadLastActive();
  const key = ownRootKey(s);
  const stored = (s.stableId ? store[stableIdKey(s.stableId)] : undefined) ?? (key ? store[key] : undefined);
  if (stored !== undefined) return stored;
  const liveMs = Math.max(s.lastOutputAt ?? 0, s.activatedAt ?? 0, s.createdAt ?? 0);
  return liveMs > 0 ? Math.floor(liveMs / MS_PER_DAY) : todayDayNumber();
}

// ── Workspace names: manual rename + terminal-tracking auto-name ─────────
//
// A workspace's display name comes from three sources, most-specific first:
//   1. a manual rename (persisted per workspace, survives restarts),
//   2. else, when it has a terminal that reports a title, an auto-name that
//      tracks that terminal: a constant prefix (the workspace's own name, so
//      you can still tell which workspace it is) + the changing terminal/
//      process title (the same string the terminal tab shows),
//   3. else the host's own label (root basename).
// Manual rename always wins, so naming a workspace pins it against the
// auto-name (which would otherwise keep overwriting it as the tab title
// shifts).
export const WORKSPACE_NAMES_KEY = "orchestrator.dock.names";

// Separator between the constant workspace prefix and the changing terminal
// title in an auto-name (e.g. `proj · bash — root@host: ~/proj`).
export const WORKSPACE_AUTONAME_SEP = " \u{b7} ";

let dockNames: Record<string, string> | null = null;

export function loadNames(): Record<string, string> {
  if (dockNames) return dockNames;
  const raw = editor.getGlobalState(WORKSPACE_NAMES_KEY);
  const out: Record<string, string> = {};
  if (raw && typeof raw === "object" && !Array.isArray(raw)) {
    for (const [k, v] of Object.entries(raw as Record<string, unknown>)) {
      if (typeof v === "string" && v.length > 0) out[k] = v;
    }
  }
  dockNames = out;
  return out;
}

export function saveNames(): void {
  editor.setGlobalState(WORKSPACE_NAMES_KEY, (dockNames ?? {}) as unknown as object);
}

// The manual name pinned to a workspace, if any: its own stable-id entry
// first, else the legacy / windowless per-root entry.
export function customNameFor(stableId: string | undefined, root: string): string | undefined {
  const store = loadNames();
  if (stableId) {
    const own = store[stableIdKey(stableId)];
    if (own) return own;
  }
  return store[normRoot(root)];
}

// The manual name pinned to this session, if any.
//
// A workspace that is still being created is rooted at its *project*
// directory until its worktree exists, which another workspace may already
// occupy — so the root-keyed fallback would hand it that workspace's name.
// It has a stable id of its own from birth, so key it by that alone.
export function workspaceCustomName(s: AgentSession): string | undefined {
  if (s.pending && s.stableId) return loadNames()[stableIdKey(s.stableId)];
  return customNameFor(s.stableId, s.root);
}

// The workspace's own name, without the terminal-title suffix a dock row
// carries.
//
// `label` is built for a wide row: with no manual rename and a live terminal it
// is `<workspace> · <terminal title>`, and a shell's title is routinely its
// whole `user@host: /long/path`. Beside a row that is useful context; as the
// only line of a dialog heading it is actively harmful, because the heading
// truncates and what gets cut is the end — leaving
// `Delete workspace demo-3 · bash — root@vm: ~/.local/share/…/dem`, which
// answers everything except the one question the heading exists for: *which
// workspace*. A manual rename is the user's own name for it and is kept as is.
export function sessionShortName(s: AgentSession): string {
  return workspaceCustomName(s) || s.hostLabel || editor.pathBasename(s.root) || "";
}

// Compute the display name for a session from the three sources above.
export function workspaceDisplayName(s: AgentSession): string {
  const manual = workspaceCustomName(s);
  if (manual) return manual;
  const title = (s.terminalTitle ?? "").trim();
  if (title && !s.discovered) {
    const prefix = (s.hostLabel || editor.pathBasename(s.root) || "workspace").trim();
    return prefix + WORKSPACE_AUTONAME_SEP + title;
  }
  return s.hostLabel;
}

// Delete a folder. Its child folders and member sessions reparent to the
// deleted folder's own parent so nothing is orphaned — the subtree
// bubbles up one level rather than disappearing.
export function deleteFolder(id: string): void {
  const f = folderById(id);
  if (!f) return;
  const parent = f.parent ?? null;
  const folders = loadFolders();
  for (const c of folders) {
    if ((c.parent ?? null) === id) c.parent = parent;
  }
  dockFolders = folders.filter((x) => x.id !== id);
  saveFolders();
  const assign = loadAssign();
  for (const [k, v] of Object.entries(assign)) {
    if (v === id) {
      if (parent) assign[k] = parent;
      else delete assign[k];
    }
  }
  saveAssign();
  loadExpanded().delete(folderNodeKey(id));
  saveExpanded();
}

export function assignSessionToFolder(id: number, folderId: string | null): void {
  const s = orchestratorSessions.get(id);
  if (!s) return;
  const assign = loadAssign();
  const rootKey = normRoot(s.root);
  if (s.stableId) {
    const idKey = stableIdKey(s.stableId);
    const coTenant = hasLiveCoTenant(s);
    if (folderId) assign[idKey] = folderId;
    // Unfiling next to a co-tenant records an explicit "top level" ("")
    // rather than deleting the entry — a bare delete would fall back to
    // the co-tenant's legacy per-root entry and the move wouldn't stick.
    else if (coTenant) assign[idKey] = "";
    else delete assign[idKey];
    // Keep the per-root entry in step when it can only mean this
    // workspace, so root-keyed lookups (a later discovered row at this
    // root, a legacy workspace file) agree with the move. A still-being-
    // created workspace is only borrowing this root, so it never writes it.
    if (!coTenant && !s.pending) {
      if (folderId) assign[rootKey] = folderId;
      else delete assign[rootKey];
    }
  } else {
    if (folderId) assign[rootKey] = folderId;
    else delete assign[rootKey];
  }
  saveAssign();
}

// Pinned workspaces: listed under a Pinned heading at the top of the dock,
// out of whatever folder they are filed in (the filing is kept, and an
// unpinned row goes back to it). Keyed like a folder assignment — the
// stable id where there is one, else the root — and a pin made on an
// on-disk worktree (root only) still holds once it is opened.
export const PINNED_KEY = "orchestrator.dock.pinned";

let dockPinned: Set<string> | null = null;

export function loadPinned(): Set<string> {
  if (dockPinned) return dockPinned;
  const raw = editor.getGlobalState(PINNED_KEY);
  dockPinned = new Set(Array.isArray(raw) ? raw.filter((x): x is string => typeof x === "string") : []);
  return dockPinned;
}

export function isPinned(s: AgentSession): boolean {
  const set = loadPinned();
  const rootKey = ownRootKey(s);
  return (!!s.stableId && set.has(stableIdKey(s.stableId))) || (!!rootKey && set.has(rootKey));
}

export function setPinned(s: AgentSession, on: boolean): void {
  const set = loadPinned();
  const rootKey = ownRootKey(s);
  if (on) {
    set.add(s.stableId ? stableIdKey(s.stableId) : normRoot(s.root));
  } else {
    if (s.stableId) set.delete(stableIdKey(s.stableId));
    if (rootKey) set.delete(rootKey);
  }
  editor.setGlobalState(PINNED_KEY, [...set] as unknown as object);
}

// ── Last interaction, and the dock's "By date" grouping ──────────────────
//
// When the user last *did* something in a workspace: typed into one of its
// buffers or its terminal (the host's `window_interaction`), or created it.
// Switching to a workspace, or an agent printing in it, is not an
// interaction — a workspace you only glanced at is no more recent for it.
// Keyed like a pin (stable id, else root), in ms, persisted.
export const INTERACTED_KEY = "orchestrator.dock.last_interaction";

let dockInteracted: Record<string, number> | null = null;

export function loadInteracted(): Record<string, number> {
  if (dockInteracted) return dockInteracted;
  const raw = editor.getGlobalState(INTERACTED_KEY);
  const out: Record<string, number> = {};
  if (raw && typeof raw === "object" && !Array.isArray(raw)) {
    for (const [k, v] of Object.entries(raw as Record<string, unknown>)) {
      if (typeof v === "number" && Number.isFinite(v)) out[k] = v;
    }
  }
  dockInteracted = out;
  return out;
}

// Written under the root as well as the stable id: a window that is not
// restored but re-made (the launch window of a fresh editor) comes back with
// a new stable id, and the root is what still says it is the same workspace.
// The stable id's own entry wins where both exist, so co-tenants sharing a
// root keep their own dates.
// Entries kept: the most recent, so a store that outlives deleted workspaces
// can't grow without bound. Far more than a dock lists.
export const INTERACTED_MAX = 400;

export function recordInteraction(stableId: string | undefined, rootKey: string | null, at = Date.now()): void {
  const store = loadInteracted();
  if (stableId) store[stableIdKey(stableId)] = at;
  if (rootKey) store[rootKey] = at;
  const keys = Object.keys(store);
  if (keys.length > INTERACTED_MAX) {
    keys.sort((a, b) => store[a] - store[b]);
    for (const k of keys.slice(0, keys.length - INTERACTED_MAX)) delete store[k];
  }
  editor.setGlobalState(INTERACTED_KEY, store as unknown as object);
}

export function lastInteractionMs(s: AgentSession): number | null {
  const store = loadInteracted();
  const own = s.stableId ? store[stableIdKey(s.stableId)] : undefined;
  const rootKey = ownRootKey(s);
  return own ?? (rootKey ? store[rootKey] : undefined) ?? null;
}

// How the dock arranges workspaces: the user's folders, or headings by
// when each was last interacted with. Persisted.
export const GROUP_BY_KEY = "orchestrator.dock.group_by";

export type DockGroupBy = "folders" | "date";

export function dockGroupBy(): DockGroupBy {
  return editor.getGlobalState(GROUP_BY_KEY) === "date" ? "date" : "folders";
}

export function setDockGroupBy(g: DockGroupBy): void {
  editor.setGlobalState(GROUP_BY_KEY, g as unknown as object);
}

// The date headings, nearest first: Today, This week (since Monday, before
// today) and Older. Few on purpose — the point is "what am I on now", not a
// calendar. A heading with no rows (This week, on a Monday) is not drawn.
export const DATE_BUCKETS = ["today", "this_week", "older"] as const;

export type DateBucket = typeof DATE_BUCKETS[number];

// Which heading `at` (ms) falls under, on the local calendar as of `now`.
// Weeks start on Monday. A workspace never worked in is Older (listed after
// every dated one, see `buildDockTree`).
export function dateBucketOf(at: number | null, now: Date = new Date()): DateBucket {
  if (at === null) return "older";
  const y = now.getFullYear();
  const m = now.getMonth();
  const d = now.getDate();
  const sinceMonday = (now.getDay() + 6) % 7;
  if (at >= new Date(y, m, d).getTime()) return "today";
  if (at >= new Date(y, m, d - sinceMonday).getTime()) return "this_week";
  return "older";
}
