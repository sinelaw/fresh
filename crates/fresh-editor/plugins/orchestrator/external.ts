/// <reference path="../lib/fresh.d.ts" />

// Sessions running outside this editor (Claude Code, Codex), as the feed
// plugin reports them: the store, how they group on the dock, and which
// folder each was filed in.

import { type LivePlan, type LiveSession, liveDetail, livePlan, liveSource, liveWhere, unrepresented } from "../lib/live_sessions.ts";
import { type DateBucket, FOLDER_NODE_PREFIX, folderById, folderNodeKey, loadExpanded, saveExpanded } from "./dock_store.ts";
import { orchestratorSessions } from "./sessions.ts";
import { type AgentSession } from "./types.ts";
import { agoText } from "./util.ts";

const editor = getEditor();

// =============================================================================
// External sessions: Claude and Codex sessions open outside this editor
//
// The `live_sessions` plugin polls each tool's own listing (another terminal,
// a `claude --bg` job, Claude or Codex cloud) and hands the answer to
// `setExternalSessions`. They are drawn as a group of their own at the foot
// of the dock, not as workspaces: nothing here owns them, so none of the
// workspace verbs (Stop, Archive, Delete, rename) apply. Opening one — Enter,
// a click, a menu's Take Over or Fork — *materializes* it: a workspace is
// created that attaches to it, and from then on it is an ordinary workspace
// (and drops out of the group, see `unrepresented`). Filing one into a folder
// does not: the row moves there as it is (`setExternalFolder`).
//
// Kept apart from `orchestratorSessions` on purpose: every loop over that map
// would otherwise have to learn that some of its rows are not workspaces.
// =============================================================================

// Sessions outside the editor are grouped by product — "Claude", "Codex" —
// each row saying where it runs. Each header is a `folder` node with a
// reserved id (`__external:<agent>`), so it folds, counts and rolls up like
// a folder. `allocFolderId` only mints `df<n>`.
export type ExternalGroup = LiveSession["agent"];

export const EXTERNAL_FOLDER_PREFIX = "__external:";

export const EXTERNAL_GROUPS: ExternalGroup[] = ["claude", "codex"];

export const EXTERNAL_GROUP_NAME: Record<ExternalGroup, string> = { claude: "Claude", codex: "Codex" };

export const LIVE_NODE_PREFIX = "live:";

// A group starts open, unlike a folder, so what is remembered is the fold:
// the ids of the folded groups.
export const EXTERNAL_COLLAPSED_KEY = "orchestrator.dock.external_collapsed_groups";

let externalSessions: LiveSession[] = [];

let externalProblems: string[] = [];

// What went wrong with each source, so its group can say so.
let externalProblemsBySource: Partial<Record<LiveSession["source"], string>> = {};

// The CLIs the feed was configured to run, so a materialized session attaches
// with the same program the listing came from.
export const externalCommands = { claude: "claude", codex: "codex" };

// First-seen order, so a poll never reshuffles the group (the dock's rule for
// workspaces too, see `rootDisplayOrder`).
export const externalOrder = new Map<string, number>();

let nextExternalOrder = 0;

export interface ExternalUpdate {
  sessions: LiveSession[];
  problems: string[];
  problemsBySource?: Partial<Record<LiveSession["source"], string>>;
  commands?: { claude?: string; codex?: string };
}

export function externalFolderId(group: ExternalGroup): string {
  return EXTERNAL_FOLDER_PREFIX + group;
}

export function isExternalFolder(id: string | null | undefined): boolean {
  return typeof id === "string" && id.startsWith(EXTERNAL_FOLDER_PREFIX);
}

export function externalGroupOf(folderId: string): ExternalGroup {
  return folderId.slice(EXTERNAL_FOLDER_PREFIX.length) as ExternalGroup;
}

export function externalGroupKey(group: ExternalGroup): string {
  return folderNodeKey(externalFolderId(group));
}

/** The group a folder-node key names, if it is one of the external sessions groups. */
export function externalGroupOfKey(key: string): ExternalGroup | null {
  return EXTERNAL_GROUPS.find((g) => externalGroupKey(g) === key) ?? null;
}

// A product name, not translated.
export function externalGroupName(group: ExternalGroup): string {
  return EXTERNAL_GROUP_NAME[group];
}

// What went wrong with a group's sources (a sign-in that expired, a CLI
// that failed), for its menu.
export function externalGroupProblems(group: ExternalGroup): string[] {
  return Object.entries(externalProblemsBySource)
    .filter(([src, msg]) => src.startsWith(`${group}-`) && typeof msg === "string")
    .map(([, msg]) => msg as string);
}

export function liveNodeKey(key: string): string {
  return LIVE_NODE_PREFIX + key;
}

export function externalCollapsedSet(): Set<string> {
  const v = editor.getGlobalState(EXTERNAL_COLLAPSED_KEY);
  return new Set(Array.isArray(v) ? v.filter((x): x is string => typeof x === "string") : []);
}

export function externalCollapsed(group: ExternalGroup): boolean {
  return externalCollapsedSet().has(group);
}

export function setExternalCollapsed(group: ExternalGroup, collapsed: boolean): void {
  const set = externalCollapsedSet();
  if (collapsed) set.add(group);
  else set.delete(group);
  editor.setGlobalState(EXTERNAL_COLLAPSED_KEY, [...set]);
}

// Every expansion the dock's tree is drawn with: the user's open folders,
// plus the external sessions group and the dock's own groups (Pinned, the
// date headings) unless they folded them.
export function dockExpandedKeys(): string[] {
  const keys = Array.from(loadExpanded());
  for (const g of EXTERNAL_GROUPS) if (!externalCollapsed(g)) keys.push(externalGroupKey(g));
  const collapsedViews = viewCollapsedSet();
  for (const id of VIEW_FOLDER_IDS) if (!collapsedViews.has(id)) keys.push(folderNodeKey(id));
  return keys;
}

// ── The dock's own groups: Pinned, and the date headings ─────────────────
//
// Headings the dock draws itself, not folders a user made: they fold like
// one (a `folder` node under a reserved `__view:` id, the way the external
// sessions groups use `__external:`) but have no menu, cannot be renamed or
// deleted, and are no place to drop a row. Open by default; a fold is
// remembered per heading.
export const VIEW_FOLDER_PREFIX = "__view:";

export const PINNED_VIEW_ID = VIEW_FOLDER_PREFIX + "pinned";

export const VIEW_COLLAPSED_KEY = "orchestrator.dock.view_collapsed";

// Every heading the dock can draw, so the expansion set can name them all
// before the tree that holds them is built.
export const VIEW_FOLDER_IDS: string[] = [PINNED_VIEW_ID];

export function isViewFolder(id: string | null | undefined): boolean {
  return typeof id === "string" && id.startsWith(VIEW_FOLDER_PREFIX);
}

// A heading the user can't reorganise: an external group or a dock heading.
export function isSyntheticFolder(id: string | null | undefined): boolean {
  return isExternalFolder(id) || isViewFolder(id);
}

export function viewCollapsedSet(): Set<string> {
  const v = editor.getGlobalState(VIEW_COLLAPSED_KEY);
  return new Set(Array.isArray(v) ? v.filter((x): x is string => typeof x === "string") : []);
}

// Open or fold any folder row by its node key — a user folder, an external
// group or a dock heading, each remembered where it belongs. The one place
// both the click path and the host's own fold event go through.
export function setFolderKeyExpanded(folderKey: string, expanded: boolean): void {
  const group = externalGroupOfKey(folderKey);
  if (group) {
    setExternalCollapsed(group, !expanded);
    return;
  }
  const id = folderKey.slice(FOLDER_NODE_PREFIX.length);
  if (isViewFolder(id)) {
    const set = viewCollapsedSet();
    if (expanded) set.delete(id);
    else set.add(id);
    editor.setGlobalState(VIEW_COLLAPSED_KEY, [...set]);
    return;
  }
  const set = loadExpanded();
  if (expanded) set.add(folderKey);
  else set.delete(folderKey);
  saveExpanded();
}

export function folderKeyExpanded(folderKey: string): boolean {
  return dockExpandedKeys().includes(folderKey);
}

export function dateViewId(b: DateBucket): string {
  return VIEW_FOLDER_PREFIX + "date:" + b;
}

// The last answer drawn, so a poll that changed nothing costs no repaint.
let externalSignature = "";

// The feed's push (published as `setExternalSessions`).
// Take in the feed's latest sessions and problems. False when nothing the
// dock shows changed, so the caller can skip the redraw.
export function applyExternalUpdate(update: ExternalUpdate): boolean {
  externalSessions = Array.isArray(update?.sessions) ? update.sessions : [];
  externalProblems = Array.isArray(update?.problems) ? update.problems : [];
  externalProblemsBySource = update?.problemsBySource && typeof update.problemsBySource === "object"
    ? update.problemsBySource
    : {};
  externalCommands.claude = update?.commands?.claude || "claude";
  externalCommands.codex = update?.commands?.codex || "codex";
  for (const s of externalSessions) {
    if (!externalOrder.has(s.key)) externalOrder.set(s.key, nextExternalOrder++);
  }
  const signature = JSON.stringify([externalSessions, externalProblems, externalProblemsBySource]);
  if (signature === externalSignature) return false;
  externalSignature = signature;
  return true;
}

// The feed plugin's side (`live_sessions.ts`), or null when it isn't loaded.
export interface ExternalFeed {
  refresh(): Promise<void>;
  snapshot(): ExternalUpdate;
  claudeCloudEnabled(): boolean;
  setClaudeCloud(on: boolean): Promise<void>;
  claudeLocalEnabled(): boolean;
  setClaudeLocal(on: boolean): Promise<void>;
}

export function externalFeed(): ExternalFeed | null {
  return editor.getPluginApi("live-sessions") as ExternalFeed | null;
}

// Sessions open outside this editor that no workspace here stands for, in
// first-seen order. Only workspaces on this machine can stand for a local
// session, and one on its host for a session over SSH; a cloud one is
// matched by the directory it materializes into.
export function externalUnrepresented(): LiveSession[] {
  const roots: string[] = [];
  const remoteRoots: { host: string; root: string }[] = [];
  for (const s of orchestratorSessions.values()) {
    if (s.id > 0 && !s.remote) roots.push(s.root);
    // A session taken over on its SSH host is that host's workspace now.
    if (s.id > 0 && s.remote?.kind === "ssh") remoteRoots.push({ host: s.remote.detail, root: s.root });
  }
  return unrepresented(externalSessions, roots, editor.getDataDir(), remoteRoots)
    .sort((a, b) => (externalOrder.get(a.key) ?? 0) - (externalOrder.get(b.key) ?? 0));
}

export function liveByKey(key: string): LiveSession | undefined {
  return externalSessions.find((s) => s.key === key);
}

// Teleporting copies a cloud session: the cloud one goes on as it was, so
// its row stays. Which workspace each copy became is remembered (cloud id →
// the workspace's durable id), so the row can say where it went and offer
// to go there rather than make another copy.
export const TELEPORTED_KEY = "orchestrator.teleported";

export function teleportedMap(): Record<string, string> {
  const v = editor.getGlobalState(TELEPORTED_KEY);
  return v && typeof v === "object" ? { ...(v as Record<string, string>) } : {};
}

export function rememberTeleport(cloudId: string, stableId: string): void {
  const map = teleportedMap();
  map[cloudId] = stableId;
  // Forget copies whose workspace is gone, so the record stays small.
  const live = new Set([...orchestratorSessions.values()].map((w) => w.stableId).filter(Boolean));
  for (const [k, v] of Object.entries(map)) if (!live.has(v) && k !== cloudId) delete map[k];
  editor.setGlobalState(TELEPORTED_KEY, map);
}

// External sessions filed into a user folder: session key → folder id. Filing
// only moves the row; the session is not forked or attached.
export const EXTERNAL_FOLDERS_KEY = "orchestrator.external_folders";

export function externalFoldersMap(): Record<string, string> {
  const v = editor.getGlobalState(EXTERNAL_FOLDERS_KEY);
  return v && typeof v === "object" ? { ...(v as Record<string, string>) } : {};
}

/** The folder an external session was filed into, while that folder exists. */
export function externalFolderOf(key: string): string | null {
  const fid = externalFoldersMap()[key];
  return fid && folderById(fid) ? fid : null;
}

/** The workspace a cloud session was teleported into, while it exists. */
export function teleportedWorkspace(s: LiveSession): AgentSession | undefined {
  if (s.source !== "claude-cloud") return undefined;
  const stableId = teleportedMap()[s.id];
  if (!stableId) return undefined;
  return [...orchestratorSessions.values()].find((w) => w.id > 0 && w.stableId === stableId);
}

// Where the session is — a card's second line, and search text — or, for a
// cloud session copied here, which workspace the copy is.
export function liveTail(s: LiveSession): string {
  const w = teleportedWorkspace(s);
  return w ? editor.t("dock.live_teleported", { name: w.label }) : liveDetail(s);
}

// What an external session row is, for the top of its menu: read-only lines.
export function liveInfoLines(s: LiveSession): string[] {
  const lines = [`${editor.t("dock.live_source")}: ${liveSource(s)}`];
  const where = liveWhere(s);
  if (where) lines.push(`${editor.t("dock.live_where")}: ${where}`);
  if (s.state !== "unknown") {
    const state = editor.t(`preview.state_${s.state}`);
    lines.push(`${editor.t("dock.live_state")}: ${s.waitingFor ? `${state} — ${s.waitingFor}` : state}`);
  }
  if (s.updatedAt) lines.push(`${editor.t("dock.live_active")}: ${agoText(s.updatedAt)}`);
  const copy = teleportedWorkspace(s);
  if (copy) lines.push(editor.t("dock.live_teleported", { name: copy.label }));
  return lines;
}

// Open a URL with the platform's opener. Fire-and-forget: only one of the
// Unix openers exists on a given machine, and the other fails harmlessly.
export function openInBrowser(url: string): void {
  if (editor.getEnv("OS") === "Windows_NT") {
    editor.spawnHostProcess("cmd", ["/c", "start", "", url]);
    return;
  }
  editor.spawnHostProcess("xdg-open", [url]);
  editor.spawnHostProcess("open", [url]);
}

// What opening `s` does, with this editor's settings.
// Opening is the only way a row becomes a workspace — filing one into a
// folder moves the row, and forks nothing — so a row with a page of its own
// (a Codex Cloud task) opens that page rather than a workspace.
export function externalPlan(s: LiveSession): LivePlan {
  return livePlan(s, {
    dataDir: editor.getDataDir(),
    claude: externalCommands.claude,
    codex: externalCommands.codex,
    windows: editor.getEnv("OS") === "Windows_NT",
  }, false);
}

// The link Claude Desktop opens a session of its own with.
export function desktopLink(s: LiveSession): string | null {
  return s.desktopId ? `claude://code/continue?session=${encodeURIComponent(s.desktopId)}` : null;
}

// A page or app outside the editor, opened from a menu item.
export function openLiveOutside(s: LiveSession, url: string): void {
  openInBrowser(url);
  editor.setStatus(editor.t(
    url.startsWith("claude://") ? "status.external_desktop" : "status.external_browser",
    { name: s.title },
  ));
}
