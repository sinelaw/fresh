/// <reference path="../lib/fresh.d.ts" />

// What the dock keeps per workspace across restarts: folders and which
// workspace is in which, expanded folders, custom names, and the day each
// workspace was last active.
//
// The dock presents sessions in a user-organised hierarchy: arbitrary
// folders the user creates to group, nest, and arrange their agent
// sessions and remote connections however they like. The folders, and
// which workspace is in which, are the workspace server's (its dock,
// which the web client shows too): a folder is its path there ("A/B"
// nested), and a workspace's folder is a field of the workspace. Rows that
// are no workspace of the server (an on-disk worktree not open, a
// workspace still being made) are filed here, by root or stable id, until
// the server lists them.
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
import { type Sessions, allSessions, getSession } from "./sessions.ts";
import { type AgentSession, type DockFolder } from "./types.ts";
import { normRoot } from "./util.ts";

const editor = getEditor();

// What the dock keeps across restarts, read lazily from the editor's global
// state and written through on every change. Make one with
// `createDockStore`; only this module reads or changes its fields.
export interface DockStore {
  sessions: Sessions;
  // The server's dock, as it last told us: its folders (paths) and each
  // workspace's folder, by stable id. Written through: a change is made
  // here and asked of the server, which tells every client.
  server: ServerDock;
  // Called when the server's dock changed behind the plugin's back.
  onServerChange: (() => void) | null;
  // Given each workspace's status as the server tells it (null: the
  // workspace stopped), by stable id: the activity module's.
  onStatus: ((stableId: string, status: unknown) => void) | null;
  // Lazily-hydrated in-memory caches, written through to global state on
  // every mutation so a later read (or the next launch) sees the change.
  folders: DockFolder[] | null;
  assign: Record<string, string> | null;
  expanded: Set<string> | null;
  lastActive: Record<string, number> | null;
  names: Record<string, string> | null;
  pinned: Set<string> | null;
  interacted: Record<string, number> | null;
}

interface ServerDock {
  folders: string[];
  byStable: Map<string, { id: number; root: string; folder: string }>;
}

export function createDockStore(sessions: Sessions): DockStore {
  return {
    sessions,
    server: { folders: [], byStable: new Map() },
    onServerChange: null,
    onStatus: null,
    folders: null,
    assign: null,
    expanded: null,
    lastActive: null,
    names: null,
    pinned: null,
    interacted: null,
  };
}

const FOLDERS_KEY = "orchestrator.dock.folders";

const ASSIGN_KEY = "orchestrator.dock.assignments";

const EXPANDED_KEY = "orchestrator.dock.expanded";

// Kept by the plugin before the folders were the server's: read once, to
// bring them over (`syncDockServer`), then dropped.
const FOLDER_COUNTER_KEY = "orchestrator.dock.folder_counter";

export const FOLDER_NODE_PREFIX = "folder:";

export const SESSION_NODE_PREFIX = "session:";

// The server's folders as the dock's tree: a folder's id is its path.
function loadFolders(ds: DockStore): DockFolder[] {
  if (ds.folders) return ds.folders;
  ds.folders = ds.server.folders.map((path) => {
    const at = path.lastIndexOf("/");
    return at < 0
      ? { id: path, name: path, parent: null }
      : { id: path, name: path.slice(at + 1), parent: path.slice(0, at) };
  });
  return ds.folders;
}

// The folders the plugin kept itself, before they were the server's.
function legacyFolders(): DockFolder[] {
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
  return out;
}

// A folder named `name` in `parent`: its path. A "/" in a name would nest
// it, so it is written as a look-alike.
function folderPath(parent: string | null, name: string): string {
  const clean = name.replace(/\//g, "\u2215").trim() || "Folder";
  return parent ? `${parent}/${clean}` : clean;
}

// Where folder path `p` lands when folder `from` becomes `to` ("" for the
// top level), or null when it is not `from` or under it.
function movedPath(p: string, from: string, to: string): string | null {
  if (p === from) return to;
  if (!p.startsWith(from + "/")) return null;
  const rest = p.slice(from.length + 1);
  return to ? `${to}/${rest}` : rest;
}

// Ask the server for `op`; when it refuses, take its dock as it is.
function ask(ds: DockStore, op: string, args: Record<string, unknown>): void {
  editor.workspaceServer(op, args).catch((e) => {
    editor.warn(`orchestrator: ${op}: ${e}`);
    void syncDockServer(ds);
  });
}

// The server's workspace `s` is, when it is one.
export function serverWorkspace(ds: DockStore, s: AgentSession) {
  return s.stableId ? ds.server.byStable.get(s.stableId) : undefined;
}

// The server's dock as it is now; the folders the plugin kept before are
// brought over the first time. Then the workspaces' own filings kept here
// while the server did not list them yet go to the server.
export async function syncDockServer(ds: DockStore): Promise<void> {
  const r = (await editor.workspaceServer("workspace.list", {})) as {
    workspaces: { id: number; stable_id?: string; root: string; folder: string; status?: unknown }[];
    folders: string[];
  };
  ds.server.folders = [...r.folders];
  ds.server.byStable.clear();
  for (const w of r.workspaces) {
    if (!w.stable_id) continue;
    ds.server.byStable.set(w.stable_id, { id: w.id, root: w.root, folder: w.folder ?? "" });
    ds.onStatus?.(w.stable_id, w.status ?? null);
  }
  ds.folders = null;
  bringOverLegacyFolders(ds);
  for (const sid of [...ds.server.byStable.keys()]) fileWithServer(ds, sid);
  ds.onServerChange?.();
}

// The plugin's own folders (ids, parents) as the server's paths, with the
// filings and expanded folders that named them. A folder filing of a root
// the server has one workspace at goes to that workspace.
function bringOverLegacyFolders(ds: DockStore): void {
  const old = legacyFolders();
  if (old.length === 0) return;
  const byId = new Map(old.map((f) => [f.id, f]));
  const paths = new Map<string, string>();
  const pathOf = (f: DockFolder, depth = 0): string => {
    const known = paths.get(f.id);
    if (known !== undefined) return known;
    const parent = f.parent ? byId.get(f.parent) : undefined;
    const p = folderPath(parent && depth < 64 ? pathOf(parent, depth + 1) : null, f.name);
    paths.set(f.id, p);
    return p;
  };
  for (const f of old) {
    const p = pathOf(f);
    if (!ds.server.folders.includes(p)) {
      ds.server.folders.push(p);
      ask(ds, "folder.create", { path: p });
    }
  }
  ds.folders = null;
  const assign = loadAssign(ds);
  const atRoot = new Map<string, number[]>();
  for (const w of ds.server.byStable.values()) {
    const k = normRoot(w.root);
    atRoot.set(k, [...(atRoot.get(k) ?? []), w.id]);
  }
  for (const [k, v] of Object.entries(assign)) {
    if (v === "") continue;
    const p = paths.get(v);
    if (p === undefined) {
      delete assign[k];
      continue;
    }
    assign[k] = p;
    const ids = atRoot.get(k);
    if (ids && ids.length === 1) {
      for (const w of ds.server.byStable.values()) if (w.id === ids[0]) w.folder = p;
      ask(ds, "workspace.set", { workspace: ids[0], folder: p });
    }
  }
  saveAssign(ds);
  const expanded = loadExpanded(ds);
  for (const [id, p] of paths) {
    if (expanded.delete(folderNodeKey(id))) expanded.add(folderNodeKey(p));
  }
  saveExpanded(ds);
  editor.setGlobalState(FOLDERS_KEY, null);
  editor.setGlobalState(FOLDER_COUNTER_KEY, null);
}

// Workspace `sid` was filed here before the server listed it: the filing
// goes to the server now.
function fileWithServer(ds: DockStore, sid: string): void {
  const w = ds.server.byStable.get(sid);
  const assign = loadAssign(ds);
  const k = stableIdKey(sid);
  if (!w || !(k in assign)) return;
  const folder = assign[k];
  delete assign[k];
  saveAssign(ds);
  if (folder !== "" && !ds.server.folders.includes(folder)) return;
  w.folder = folder;
  ask(ds, "workspace.set", { workspace: w.id, folder });
}

// What the server told its clients: a workspace's folder, or the folders,
// changed; or a workspace's status (to `onStatus`).
export function onWorkspaceServerEvent(ds: DockStore, ev: { ev: string; [key: string]: unknown }): void {
  if (ev.ev === "workspace.status") {
    for (const [sid, w] of ds.server.byStable) {
      if (w.id === ev.workspace) ds.onStatus?.(sid, ev.status);
    }
    return;
  }
  if (ev.ev === "workspace.added" || ev.ev === "workspace.changed") {
    const w = ev.workspace as { id: number; stable_id?: string; root: string; folder?: string; status?: unknown };
    if (!w.stable_id) return;
    ds.server.byStable.set(w.stable_id, { id: w.id, root: w.root, folder: w.folder ?? "" });
    ds.onStatus?.(w.stable_id, w.status ?? null);
    fileWithServer(ds, w.stable_id);
  } else if (ev.ev === "workspace.removed") {
    for (const [sid, w] of ds.server.byStable) {
      if (w.id !== ev.workspace) continue;
      ds.server.byStable.delete(sid);
      ds.onStatus?.(sid, null);
    }
  } else if (ev.ev === "orchestrator.folders") {
    ds.server.folders = [...(ev.folders as string[])];
    ds.folders = null;
  } else {
    return;
  }
  ds.onServerChange?.();
}

function loadAssign(ds: DockStore): Record<string, string> {
  if (ds.assign) return ds.assign;
  const raw = editor.getGlobalState(ASSIGN_KEY);
  const out: Record<string, string> = {};
  if (raw && typeof raw === "object" && !Array.isArray(raw)) {
    for (const [k, v] of Object.entries(raw as Record<string, unknown>)) {
      if (typeof v === "string") out[k] = v;
    }
  }
  ds.assign = out;
  return out;
}

function saveAssign(ds: DockStore): void {
  editor.setGlobalState(ASSIGN_KEY, (ds.assign ?? {}) as unknown as object);
}

export function loadExpanded(ds: DockStore): Set<string> {
  if (ds.expanded) return ds.expanded;
  const raw = editor.getGlobalState(EXPANDED_KEY);
  const out = new Set<string>();
  if (Array.isArray(raw)) {
    for (const v of raw) if (typeof v === "string") out.add(v);
  }
  ds.expanded = out;
  return out;
}

export function saveExpanded(ds: DockStore): void {
  editor.setGlobalState(
    EXPANDED_KEY,
    Array.from(ds.expanded ?? new Set<string>()) as unknown as object,
  );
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
export function hasLiveCoTenant(ds: DockStore, s: AgentSession): boolean {
  const rootKey = normRoot(s.root);
  return [...allSessions(ds.sessions)].some(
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
export function ownRootKey(ds: DockStore, s: AgentSession): string | null {
  if (!s.stableId) return normRoot(s.root);
  return s.pending || hasLiveCoTenant(ds, s) ? null : normRoot(s.root);
}

export function folderById(ds: DockStore, id: string): DockFolder | undefined {
  return loadFolders(ds).find((f) => f.id === id);
}

// Direct child folders of `parent` (null = top level), sorted by name so
// the tree order is stable and predictable.
export function childFoldersOf(ds: DockStore, parent: string | null): DockFolder[] {
  return loadFolders(ds)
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
export function folderOfSession(ds: DockStore, id: number): string | null {
  const s = getSession(ds.sessions, id);
  if (!s) return null;
  // A workspace of the server is where the server files it.
  const w = serverWorkspace(ds, s);
  if (w) return w.folder && folderById(ds, w.folder) ? w.folder : null;
  const assign = loadAssign(ds);
  const own = s.stableId ? assign[stableIdKey(s.stableId)] : undefined;
  // A workspace still being created borrows its project's directory as a
  // root (its own doesn't exist yet), so the root-keyed fallback would file
  // it wherever the *project's* workspace lives. Its stable id is its own
  // from birth — that alone speaks for it.
  const a = own !== undefined
    ? own
    : (s.pending && s.stableId ? undefined : assign[normRoot(s.root)]);
  return a && folderById(ds, a) ? a : null;
}

// A path no folder has yet: `p`, else `p 2`, `p 3`, ...
function freePath(ds: DockStore, p: string): string {
  let out = p;
  for (let n = 2; ds.server.folders.includes(out); n++) out = `${p} ${n}`;
  return out;
}

export function createFolder(ds: DockStore, name: string, parent: string | null): string {
  const id = freePath(ds, folderPath(parent, name));
  ds.server.folders.push(id);
  ds.folders = null;
  ask(ds, "folder.create", { path: id });
  // New folders open expanded so their contents are immediately visible.
  loadExpanded(ds).add(folderNodeKey(id));
  saveExpanded(ds);
  return id;
}

// Folder `from` and everything under it is at `to` now ("" for the top
// level, as a deleted folder's contents go): its subfolders, the
// workspaces and rows in them, and which of them are expanded.
function moveFolder(ds: DockStore, from: string, to: string): void {
  const folders: string[] = [];
  for (const p of ds.server.folders) {
    const n = movedPath(p, from, to) ?? p;
    if (n && !folders.includes(n)) folders.push(n);
  }
  ds.server.folders = folders;
  ds.folders = null;
  for (const w of ds.server.byStable.values()) w.folder = movedPath(w.folder, from, to) ?? w.folder;
  const assign = loadAssign(ds);
  for (const [k, v] of Object.entries(assign)) {
    const n = movedPath(v, from, to);
    if (n === null) continue;
    if (n) assign[k] = n;
    else delete assign[k];
  }
  saveAssign(ds);
  const expanded = loadExpanded(ds);
  for (const key of [...expanded]) {
    if (!key.startsWith(FOLDER_NODE_PREFIX)) continue;
    const n = movedPath(key.slice(FOLDER_NODE_PREFIX.length), from, to);
    if (n === null) continue;
    expanded.delete(key);
    if (n) expanded.add(folderNodeKey(n));
  }
  saveExpanded(ds);
}

export function renameFolder(ds: DockStore, id: string, name: string): void {
  const f = folderById(ds, id);
  if (!f) return;
  const to = folderPath(f.parent, name);
  if (to === id) return;
  const free = freePath(ds, to);
  moveFolder(ds, id, free);
  ask(ds, "folder.rename", { from: id, to: free });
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
const LAST_ACTIVE_KEY = "orchestrator.dock.last_active";

const MS_PER_DAY = 86_400_000;

function loadLastActive(ds: DockStore): Record<string, number> {
  if (ds.lastActive) return ds.lastActive;
  const raw = editor.getGlobalState(LAST_ACTIVE_KEY);
  const out: Record<string, number> = {};
  if (raw && typeof raw === "object" && !Array.isArray(raw)) {
    for (const [k, v] of Object.entries(raw as Record<string, unknown>)) {
      if (typeof v === "number" && Number.isFinite(v)) out[k] = v;
    }
  }
  ds.lastActive = out;
  return out;
}

function saveLastActive(ds: DockStore): void {
  editor.setGlobalState(LAST_ACTIVE_KEY, (ds.lastActive ?? {}) as unknown as object);
}

function todayDayNumber(): number {
  return Math.floor(Date.now() / MS_PER_DAY);
}

// Record that a session was active "today". Writes through to global state
// only when the stored day actually advances, so a chatty terminal (this
// fires on every output batch) persists at most once per session per day
// rather than thrashing the store on every keystroke.
export function markSessionActiveToday(ds: DockStore, s: AgentSession): void {
  // On-disk (discovered) rows have no activity of their own — their recency
  // is meaningless, so don't record (and they sort oldest, see below).
  if (s.discovered) return;
  // Under its stable id, so workspaces sharing a folder keep their own day,
  // and under the folder when that is its own (a discovered row at the same
  // folder, or a workspace re-made with a new id, finds it there).
  const keys = [s.stableId ? stableIdKey(s.stableId) : null, ownRootKey(ds, s)].filter((k): k is string => !!k);
  const day = todayDayNumber();
  const store = loadLastActive(ds);
  if (keys.every((k) => store[k] === day)) return;
  for (const k of keys) store[k] = day;
  saveLastActive(ds);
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
export function sessionLastActiveDay(ds: DockStore, s: AgentSession): number {
  const store = loadLastActive(ds);
  const key = ownRootKey(ds, s);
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
const WORKSPACE_NAMES_KEY = "orchestrator.dock.names";

// Separator between the constant workspace prefix and the changing terminal
// title in an auto-name (e.g. `proj · bash — root@host: ~/proj`).
const WORKSPACE_AUTONAME_SEP = " \u{b7} ";

export function loadNames(ds: DockStore): Record<string, string> {
  if (ds.names) return ds.names;
  const raw = editor.getGlobalState(WORKSPACE_NAMES_KEY);
  const out: Record<string, string> = {};
  if (raw && typeof raw === "object" && !Array.isArray(raw)) {
    for (const [k, v] of Object.entries(raw as Record<string, unknown>)) {
      if (typeof v === "string" && v.length > 0) out[k] = v;
    }
  }
  ds.names = out;
  return out;
}

export function saveNames(ds: DockStore): void {
  editor.setGlobalState(WORKSPACE_NAMES_KEY, (ds.names ?? {}) as unknown as object);
}

// The manual name pinned to a workspace, if any: its own stable-id entry
// first, else the legacy / windowless per-root entry.
export function customNameFor(ds: DockStore, stableId: string | undefined, root: string): string | undefined {
  const store = loadNames(ds);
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
export function workspaceCustomName(ds: DockStore, s: AgentSession): string | undefined {
  if (s.pending && s.stableId) return loadNames(ds)[stableIdKey(s.stableId)];
  return customNameFor(ds, s.stableId, s.root);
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
export function sessionShortName(ds: DockStore, s: AgentSession): string {
  return workspaceCustomName(ds, s) || s.hostLabel || editor.pathBasename(s.root) || "";
}

// Compute the display name for a session from the three sources above.
export function workspaceDisplayName(ds: DockStore, s: AgentSession): string {
  const manual = workspaceCustomName(ds, s);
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
export function deleteFolder(ds: DockStore, id: string): void {
  const f = folderById(ds, id);
  if (!f) return;
  ds.server.folders = ds.server.folders.filter((p) => p !== id);
  moveFolder(ds, id, f.parent ?? "");
  loadExpanded(ds).delete(folderNodeKey(id));
  saveExpanded(ds);
  ask(ds, "folder.delete", { path: id });
}

export function assignSessionToFolder(ds: DockStore, id: number, folderId: string | null): void {
  const s = getSession(ds.sessions, id);
  if (!s) return;
  const assign = loadAssign(ds);
  const rootKey = normRoot(s.root);
  const w = serverWorkspace(ds, s);
  if (w) {
    w.folder = folderId ?? "";
    ask(ds, "workspace.set", { workspace: w.id, folder: w.folder });
    // An on-disk row at this root, should the workspace go, is filed with
    // it, when the root can only mean this workspace.
    if (!hasLiveCoTenant(ds, s) && !s.pending) {
      if (folderId) assign[rootKey] = folderId;
      else delete assign[rootKey];
      saveAssign(ds);
    }
    return;
  }
  if (s.stableId) {
    const idKey = stableIdKey(s.stableId);
    const coTenant = hasLiveCoTenant(ds, s);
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
  saveAssign(ds);
}

// Pinned workspaces: listed under a Pinned heading at the top of the dock,
// out of whatever folder they are filed in (the filing is kept, and an
// unpinned row goes back to it). Keyed like a folder assignment — the
// stable id where there is one, else the root — and a pin made on an
// on-disk worktree (root only) still holds once it is opened.
const PINNED_KEY = "orchestrator.dock.pinned";

function loadPinned(ds: DockStore): Set<string> {
  if (ds.pinned) return ds.pinned;
  const raw = editor.getGlobalState(PINNED_KEY);
  ds.pinned = new Set(Array.isArray(raw) ? raw.filter((x): x is string => typeof x === "string") : []);
  return ds.pinned;
}

export function isPinned(ds: DockStore, s: AgentSession): boolean {
  const set = loadPinned(ds);
  const rootKey = ownRootKey(ds, s);
  return (!!s.stableId && set.has(stableIdKey(s.stableId))) || (!!rootKey && set.has(rootKey));
}

export function setPinned(ds: DockStore, s: AgentSession, on: boolean): void {
  const set = loadPinned(ds);
  const rootKey = ownRootKey(ds, s);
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
const INTERACTED_KEY = "orchestrator.dock.last_interaction";

function loadInteracted(ds: DockStore): Record<string, number> {
  if (ds.interacted) return ds.interacted;
  const raw = editor.getGlobalState(INTERACTED_KEY);
  const out: Record<string, number> = {};
  if (raw && typeof raw === "object" && !Array.isArray(raw)) {
    for (const [k, v] of Object.entries(raw as Record<string, unknown>)) {
      if (typeof v === "number" && Number.isFinite(v)) out[k] = v;
    }
  }
  ds.interacted = out;
  return out;
}

// Written under the root as well as the stable id: a window that is not
// restored but re-made (the launch window of a fresh editor) comes back with
// a new stable id, and the root is what still says it is the same workspace.
// The stable id's own entry wins where both exist, so co-tenants sharing a
// root keep their own dates.
// Entries kept: the most recent, so a store that outlives deleted workspaces
// can't grow without bound. Far more than a dock lists.
const INTERACTED_MAX = 400;

export function recordInteraction(ds: DockStore, stableId: string | undefined, rootKey: string | null, at = Date.now()): void {
  const store = loadInteracted(ds);
  if (stableId) store[stableIdKey(stableId)] = at;
  if (rootKey) store[rootKey] = at;
  const keys = Object.keys(store);
  if (keys.length > INTERACTED_MAX) {
    keys.sort((a, b) => store[a] - store[b]);
    for (const k of keys.slice(0, keys.length - INTERACTED_MAX)) delete store[k];
  }
  editor.setGlobalState(INTERACTED_KEY, store as unknown as object);
}

export function lastInteractionMs(ds: DockStore, s: AgentSession): number | null {
  const store = loadInteracted(ds);
  const own = s.stableId ? store[stableIdKey(s.stableId)] : undefined;
  const rootKey = ownRootKey(ds, s);
  return own ?? (rootKey ? store[rootKey] : undefined) ?? null;
}

// How the dock arranges workspaces: the user's folders, or headings by
// when each was last interacted with. Persisted.
const GROUP_BY_KEY = "orchestrator.dock.group_by";

type DockGroupBy = "folders" | "date";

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
