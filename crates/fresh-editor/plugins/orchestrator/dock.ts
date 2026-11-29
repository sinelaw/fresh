/// <reference path="../lib/fresh.d.ts" />

// The dock: the left column listing every workspace, grouped into folders,
// with its search, project filter, Menu, row menu, New Folder dialog,
// moving rows between folders, and switching workspaces from it.

import { type LivePlan, type LiveSession, liveBaseName, liveNormPath } from "../lib/live_sessions.ts";
import { FloatingWidgetPanel, type WidgetEvt, type WidgetSpec, button, col, divider, dropdown, flexSpacer, hintBar, label, labeledSection, list, overlay, radio, raw, row, spacer, styledRow, text, toggle, tree, treeNode } from "../lib/widgets.ts";
import { type Activity, noteLayoutChange } from "./activity.ts";
import { type AgentStateRules, STATE_SYMBOL, explainState, sessionState } from "./agent_state.ts";
import { FRESH_CLI_ALLOW_SCRIPT } from "./agents.ts";
import { type Attention, sweepAttention } from "./attention.ts";
import { type Creator, dismissPending, retryPending, startPendingWorkspace } from "./create.ts";
import { buildSshSpec } from "./create_spec.ts";
import { DATE_BUCKETS, type DateBucket, type DockStore, FOLDER_NODE_PREFIX, SESSION_NODE_PREFIX, assignSessionToFolder, childFoldersOf, createFolder, customNameFor, dateBucketOf, deleteFolder, dockGroupBy, folderById, folderNodeKey, folderOfSession, isPinned, lastInteractionMs, markSessionActiveToday, ownRootKey, recordInteraction, renameFolder, sessionLastActiveDay, sessionNodeKey, sessionShortName, setDockGroupBy, setPinned, workspaceCustomName } from "./dock_store.ts";
import { type ExplainPopup, openExplainPopup, renderExplainPopup } from "./explain.ts";
import { EXTERNAL_FOLDERS_KEY, EXTERNAL_GROUPS, type ExternalGroup, type ExternalSessions, type ExternalUpdate, LIVE_NODE_PREFIX, PINNED_VIEW_ID, applyExternalUpdate, dateViewId, desktopLink, dockExpandedKeys, externalCommand, externalFeed, externalFolderId, externalFolderOf, externalFoldersMap, externalGroupKey, externalGroupName, externalGroupOf, externalGroupProblems, externalPlan, externalUnrepresented, folderKeyExpanded, isExternalFolder, isSyntheticFolder, isViewFolder, liveByKey, liveInfoLines, liveNodeKey, liveTail, openLiveOutside, setFolderKeyExpanded, teleportedWorkspace } from "./external.ts";
import { type WorkspaceForm, openForm, openWorkspaceForm, renderForm } from "./form.ts";
import { SECTION_STYLE, fieldOf, footerRule, isListEvent, withAccel } from "./form_widgets.ts";
import { type Lifecycle, actionEligible, buildConfirmBody, busyAction, confirmTitle, removeWorktreeChecked, runConfirmedAction, setRemoveWorktree } from "./lifecycle.ts";
import { type MachineDialog, renderMachineDialog } from "./machine_dialog.ts";
import { type MachinesList, openMachinesDialog, renderMachinesDialog } from "./machines_list.ts";
import { type PlaceholderPages, pendingActionable, pendingMsgFg, renameWorkspace } from "./placeholder.ts";
import { type Probes, startProbePolling } from "./probes.ts";
import { type Sessions, allSessions, dropSession, forgetDiscoveredId, getSession, hasSession, putSession, sessionEntries, sessionIds, stableOrderKey } from "./sessions.ts";
import { dockSettings } from "./settings.ts";
import { type SessionSync, reconcileSessions, refreshDiscoveredWorktrees, requestAllWorkspaces, resolveWorkspace, scanSessionContent, sessionContent, syncWorktreeRefreshTimer } from "./sync.ts";
import { type AgentSession, type DockFolder, type DockView, type Entry, type Field, type LifecycleAction, type SessionBackend, type StateExplanation } from "./types.ts";
import { hostCursor, normRoot, trimmed, utf8Len } from "./util.ts";

const editor = getEditor();

// The dock's panel and everything it shows or is in the middle of: the
// list and its filters, the open menus, the New Folder dialog, a row being
// moved or dragged, and the focus hand-offs. Make one with `createDockUi`;
// only this module reads or changes its fields.
export interface DockUi {
  dock: DockView;
  sessions: Sessions;
  dockStore: DockStore;
  external: ExternalSessions;
  agentState: AgentStateRules;
  probes: Probes;
  explain: ExplainPopup;
  machineDialog: MachineDialog;
  machinesList: MachinesList;
  attention: Attention;
  lifecycle: Lifecycle;
  placeholders: PlaceholderPages;
  creator: Creator;
  sync: SessionSync;
  workspaceForm: WorkspaceForm;
  activity: Activity;
  createFolderDialog: CreateFolderDialogState | null;
  createFolderPanel: FloatingWidgetPanel | null;
  openDialog: OpenDialogState | null;
  openPanel: FloatingWidgetPanel | null;
  // True while the dock is visible but blurred — keyboard focus is in
  // the editor and the dock just reflects the active session. The
  // toggle command re-focuses; Enter/Esc blur.
  dockBlurred: boolean;
  // True while the dock's blur was it giving up the keyboard to pass a key on
  // (an unhandled chord such as Ctrl+P, the host's `passed_on`): the user is
  // running a command from the dock, not leaving it.
  dockBlurredPassingKey: boolean;
  // Monotonic token so a rapid run of ↑/↓ only commits the *last*
  // selection after the debounce window (30ms) — see `scheduleDockSwitch`.
  dockSwitchToken: number;
  dockMenuPanel: FloatingWidgetPanel | null;
  dockMenuState: DockMenuState | null;
  // Set just before the dock blurs *because the user picked a workspace*
  // (a row click, Enter on the list, or attaching a discovered worktree
  // with `dive`). The `blur` handler clears the search filter so a stale
  // needle can't silently hide sessions on the next focus (F5) — but a
  // dive isn't "leaving the dock", it's acting on the very list the
  // filter produced. Wiping the needle there forces a retype for every
  // workspace picked out of a search. Consumed (and reset) by the next
  // `blur`; also reset on `focus` so an unconsumed flag can't leak into a
  // later, unrelated blur.
  dockDiveBlur: boolean;
  // Remembered across opens: whether the
  // discovered on-disk worktree rows are shown. `null` means "not touched
  // this session" — the dock then seeds it from the `show_all_worktrees`
  // plugin setting (default false: worktrees hidden, surfacing them is
  // opt-in via "Show all worktrees" / Alt+T). Flipping the checkbox pins a
  // concrete value that wins for the rest of the session.
  lastShowWorktrees: boolean | null;
  // Remembered across opens: whether "trivial" sessions are hidden.
  // `null` ⇒ seeded from the `show_empty_workspaces` setting, which defaults
  // to true (nothing hidden). A freshly created workspace starts empty, so
  // hiding trivial sessions made it vanish the instant it lost the
  // "active" exemption (issue: "new workspace immediately disappears").
  // Showing all by default keeps new workspaces visible; the "show empty"
  // checkbox (Alt+I) opts back into hiding the throwaway single-file /
  // restored-shell rows.
  lastHideTrivial: boolean | null;
  // Dock card density. "compact" (default) shows one line per session;
  // "card" shows the three-line rounded pill. Read all over the render
  // path, so it stays a plain value rather than a config lookup; the dock
  // re-seeds it from the `default_view` setting on open unless the user has
  // hit the toolbar's "view" button this session (`dockViewOverride`).
  // Compact is the default because the dock is a *switcher* first: one
  // line per workspace fits several times as many rows in the same column,
  // and the card's extra lines (branch, git, PR) are detail you go looking
  // for, not detail you navigate by.
  dockView: "card" | "compact";
  dockViewOverride: "card" | "compact" | null;
  // Remembered dock project filter (see `OpenDialogState.projectFilter`).
  lastDockProjectFilter: string | null;
  // Whether a workspace's folder on this computer is gone (moved, renamed or
  // deleted since it was last open). Its window still opens, onto nothing, so
  // the dock marks the row and a switch to it says why it is empty. Asked of
  // the filesystem once per row per tree build (see `buildDockTree`). A remote
  // workspace, a pending create and a discovered worktree have no local folder
  // to check.
  dockMissingThisBuild: Map<number, boolean> | null;
  // Whether any workspace is remote, settled once per tree build (see
  // `buildDockTree`) rather than walked again for every row.
  dockRemoteThisBuild: boolean | null;
  // The Menu: a small panel of its own, anchored under the dock's header and
  // wider than the dock, so it hangs over the editor. Two columns of groups —
  // actions on the left, settings on the right — a rule, and Hide dock. Every
  // entry is a bare full-width button, so the one with focus is the one lit,
  // and Tab / ↑↓ walk them in reading order.
  mainMenuPanel: FloatingWidgetPanel | null;
  movePick: MovePick | null;
  // ── A row being dragged ────────────────────────────────────────────────────
  // Set while a draggable dock row is dragged with the mouse, from the host's
  // `drag` events: the row lifted and the row under the pointer (null off every
  // row). The dock draws the one lifted and lights the folder a drop there
  // would file it into; `dragend` clears it, dropped or not.
  dockDrag: { key: string; target: string | null } | null;
  // ── A move being previewed ────────────────────────────────────────────────
  // While a row is dragged over a folder the host shows the move a drop there
  // would make (an empty row opens in the folder and the row's name is typed
  // into it while it ghosts out of the row — the file explorer's preview); a
  // new folder starts it over there. A drop commits it: the host lets it
  // finish, fires `movepreviewend`, and the row is filed then. This is the move
  // being shown: the rows it names, the row it lands under (lit meanwhile, as
  // the drop target is during the drag), and whether it was dropped.
  pendingDockDrop: {
  fromKey: string;
  toKey: string;
  landKey: string | null;
  committed: boolean;
} | null;
  // Every dropped move not yet filed, by the row that moves: where it was
  // dropped. More than one when a second drag starts before the first has
  // played out (the host then makes the first at once).
  committedDockDrops: Map<string, string>;
  // The last mode this plugin wrote or adopted, so a `config_changed` that did
  // not touch `auto_open_dock` is not mistaken for one that did.
  lastDockMode: "auto" | "always" | "never";
}

export function createDockUi(dock: DockView, sessions: Sessions, dockStore: DockStore, external: ExternalSessions, agentState: AgentStateRules, probes: Probes, explain: ExplainPopup, machineDialog: MachineDialog, machinesList: MachinesList, attention: Attention, lifecycle: Lifecycle, placeholders: PlaceholderPages, creator: Creator, sync: SessionSync, workspaceForm: WorkspaceForm, activity: Activity): DockUi {
  return {
    dock,
    sessions,
    dockStore,
    external,
    agentState,
    probes,
    explain,
    machineDialog,
    machinesList,
    attention,
    lifecycle,
    placeholders,
    creator,
    sync,
    workspaceForm,
    activity,
    createFolderDialog: null,
    createFolderPanel: null,
    openDialog: null,
    openPanel: null,
    dockBlurred: false,
    dockBlurredPassingKey: false,
    dockSwitchToken: 0,
    dockMenuPanel: null,
    dockMenuState: null,
    dockDiveBlur: false,
    lastShowWorktrees: null,
    lastHideTrivial: null,
    dockView: "compact",
    dockViewOverride: null,
    lastDockProjectFilter: null,
    dockMissingThisBuild: null,
    dockRemoteThisBuild: null,
    mainMenuPanel: null,
    movePick: null,
    dockDrag: null,
    pendingDockDrop: null,
    committedDockDrops: new Map<string, string>(),
    lastDockMode: configuredDockMode(),
  };
}

// What the orchestrator's modules keep, one field per module. Each field is
// made by that module's `create…` and only ever handed to that module's
// functions, which are the only code that reads or changes it.
// What the dock does for the other modules (see `DockView`).
export function dockRowsShown(dk: DockUi): readonly number[] | null {
  return dk.openPanel && dk.openDialog ? dk.openDialog.filteredIds : null;
}

export function dockColsShown(dk: DockUi): number {
  return dk.openPanel ? dockWidth() : 0;
}

export function dockRedraw(dk: DockUi): void {
  if (dk.openPanel) refreshOpenDialog(dk);
}

export function dockFollowActive(dk: DockUi): void {
  if (!dk.openPanel) return;
  refreshOpenDialog(dk);
  syncDockSelectionToActive(dk);
}

export function dockBlur(dk: DockUi): void {
  if (!dk.openPanel) return;
  dk.dockBlurred = true;
  editor.floatingPanelControl(dk.openPanel.id(), "blur", 0);
}

export function dockMarkBlurred(dk: DockUi): void {
  dk.dockBlurred = true;
}

// The dock's own keymap: the mode its panel is mounted with, whose bindings
// the host resolves on the dock's node ahead of the focused widget. Bound
// here rather than through the window's editor mode, which is the buffer's.
export const DOCK_MODE = "orchestrator-dock";

// The dock's project scope dropdown, by widget key. It is a `list`, so ↑/↓
// and Enter are the list's own and the plugin hears `select` and `activate`;
// Esc is the dock mode's, and closes it.
export const PROJECT_MENU_KEY = "project-pick";

// Every orchestrator keymap rides on the panel it belongs to (the `mount`
// option `mode`), never on the window's editor mode: that is one slot per
// window, shared with every plugin, and a dialog that borrowed it had nothing
// to hand back on close, so clearing it wiped whatever lived there — vi's
// mode, before vi moved to the editor-wide input mode (issues #3305, #3395). The dock's menus bind nothing, so they mount
// without a mode: the keys their focused control leaves go to the panel's own
// defaults, never to the window's mode.

// The "New Folder" dialog — a small centered floating panel with a name
// field, an "organize the current session under it" checkbox, and
// Cancel / Create Folder buttons. Replaces the old bottom-of-screen
// minibuffer prompt (and works identically in the web UI, which renders
// the same WidgetSpec). Enter submits (via a one-binding editor mode);
// Esc / Cancel dismiss.
export const CREATE_FOLDER_MODE = "orchestrator-folder-dialog";

export interface CreateFolderDialogState {
  // The name field: mirror of the host TextInput's value + cursor byte.
  name: Field;
  // Checkbox: file `sessionId` under the new folder on create. Default
  // true. Only shown when `sessionId` resolves to a live session.
  organizeCurrent: boolean;
  // Parent folder for the new folder (null = top level; a folder id for
  // the "New Subfolder…" path).
  parent: string | null;
  // The session the checkbox organizes — the active window for the
  // toolbar / subfolder paths, or the explicitly-moved session for the
  // "Move to → New folder…" path. null ⇒ no session to organize.
  sessionId: number | null;
  // Rename mode: the id of an existing folder this dialog renames
  // instead of creating a new one (title/button change, the organize
  // checkbox is dropped, and submit renames). Sharing the dialog keeps
  // create and rename the same UX rather than bouncing rename through
  // the bottom minibuffer prompt. null ⇒ create mode.
  renameId: string | null;
  // Workspace-rename mode: the session id this dialog renames. Mutually
  // exclusive with `renameId` (a folder rename). When set, the dialog
  // prompts for a workspace name and submit pins a manual name on the
  // session's root. null ⇒ not a workspace rename.
  renameSessionId: number | null;
  // An external session row (by `LiveSession.key`) the checkbox organizes instead
  // of a workspace: it is opened as a workspace, filed under the new
  // folder, only once the folder is created — asked first, so the dialog
  // is never raced by whatever opening the workspace brings up (the trust
  // prompt for a folder seen for the first time). null ⇒ none.
  liveKey: string | null;
}

// The dock's state. `null` ⇒ the dock isn't mounted.
export interface OpenDialogState {
  // Search input value + cursor byte. Mirrors what the host renders
  // inside the dock's search TextInput.
  filter: Field;
  // Subset of `orchestratorSessions` keys that pass the filters, in
  // display order. Recomputed on every refresh.
  filteredIds: number[];
  // Index into `filteredIds` of the row the dock treats as current.
  selectedIndex: number;
  // `true` shows the discovered on-disk worktree rows (Menu ▸ Show ▸ All
  // worktrees, Alt+T). Remembered across opens via `lastShowWorktrees`.
  showWorktrees: boolean;
  // `true` hides "trivial" sessions — those with no terminal and at most
  // one open file/buffer (shells left behind by one-off editor launches).
  // The inverse of Menu ▸ Show ▸ Empty workspaces (Alt+I); remembered via
  // `lastHideTrivial`. The active session and discovered worktree rows are
  // never hidden by it.
  hideTrivial: boolean;
  // How many session rows the dock lays out, refit to its height on every
  // render.
  listVisibleRows: number;
  // The screen row where the session tree starts (the rows of chrome above
  // it — title, toolbar, filters, divider). Captured in `buildDockSpec` so
  // keyboard-opened context menus can anchor near the highlighted node.
  dockTreeTop: number;
  // Project filter. `null` shows every project's sessions (the default); a
  // project key restricts the list to that one project.
  projectFilter: string | null;
  // `true` while the project dropdown overlay is open.
  projectMenuOpen: boolean;
  // Keyboard cursor within the open project dropdown, indexing
  // `projectMenuKeys()` (0 = "All projects"). Distinct from
  // `projectFilter`, the *applied* choice.
  projectMenuIndex: number;
  // The search row is open. `/` (or the header's `/ search`) opens it; Esc
  // on an empty field, or leaving the dock, closes it. A non-empty filter
  // keeps the row on screen regardless.
  searchOpen: boolean;
  // The header's Menu while it is open (a panel of its own,
  // `mainMenuPanel`), or null. The dock mode's Esc closes it.
  dockMenu: DockDropdown | null;
  // The item key (`folder:<id>` / `session:<id>`) of the highlighted tree
  // node, updated from every `select` event: how Enter / a click / a
  // right-click resolve what they act on.
  dockSelKey: string | null;
  // The flat node model (folders + session leaves) mirroring the
  // last-emitted tree, and the parallel item keys. Rebuilt on every
  // `buildDockSpec`.
  dockNodes: DockNode[];
  dockKeys: string[];
}

// A transient dock toolbar dropdown: the Menu, a panel of its own
// (`mainMenuPanel`). Moving a row to a folder is a pick in the tree itself
// (`movePick`), not a dropdown.
export type DockDropdown = { kind: "main" };

// Right-click context menu for a dock session row. At `stage: "menu"`
// it's an unobtrusive content-sized popup anchored at the click (no
// background dim) offering Visit / Stop / Archive / Delete against one
// session. Choosing Stop/Archive/Delete swaps the SAME panel to a centered,
// dimmed `stage: "confirm"` modal (these require a confirmation), built by
// `buildConfirmBody`. Visit acts immediately.
// `anchorCol`/`anchorRow` are the right-click cell, kept so a return
// from confirm→menu (Cancel) re-anchors the popup where it opened.
// The right-clicked target: a session (Visit / Move to folder… /
// Archive / Delete) or a user folder (Rename / New Subfolder / Delete
// Folder). The confirm stage only ever applies to a session's
// destructive Archive/Delete.
export type DockMenuTarget =
  | { kind: "session"; id: number }
  | { kind: "folder"; id: string }
  // An external session row, by `LiveSession.key`.
  | { kind: "live"; key: string };

export type DockMenuState =
  | { target: DockMenuTarget; anchorCol: number; anchorRow: number; stage: "menu" }
  | {
      target: { kind: "session"; id: number };
      anchorCol: number;
      anchorRow: number;
      stage: "confirm";
      action: LifecycleAction;
    };

// The floor of the manifest's width rule (`orchestrator.manifest.json`).
// The dock's actual width is the host's; `dockWidth()` reads it back.
export const DOCK_MIN_WIDTH_COLS = 24;

// `×` (U+00D7), the multiplication sign the file explorer's close button and
// the host's native modal `[×]` use — not the ASCII letter — so all three
// close affordances read identically.
export const DOCK_CLOSE_GLYPH = "×";

// The dock column's width as the host carves it (mounted, held open at
// startup, or what it would get). `0` means the terminal is too narrow for
// a dock; content math floors at the declared minimum so it can still wrap.
export function dockWidth(): number {
  return editor.dockCols() || DOCK_MIN_WIDTH_COLS;
}

// Inner content width for a given dock width: the host reserves one
// column for the right border plus an editor-side gutter, so list rows
// get `dockWidth - 2` cells. Floored so a clamped/narrow dock still
// renders something. Drives session name/tag truncation. (The header
// divider is host-rendered via `divider()`, so it no longer needs this.)
export function dockContentCols(dockWidth: number): number {
  return Math.max(8, dockWidth - 2);
}

// Which control holds the dock's focus — the host's fact, read when a
// binding needs it.
export function dockFocusKey(dk: DockUi): string {
  return dk.openPanel?.focusKey() ?? "";
}

// Density the dock should open at: the session's own "view" toggle if
// the user has hit it, otherwise the configured default.
export function configuredDockView(dk: DockUi): "card" | "compact" {
  if (dk.dockViewOverride !== null) return dk.dockViewOverride;
  return dockSettings().default_view === "card" ? "card" : "compact";
}

// The two Filters checkboxes, same precedence. `hideTrivial` is the
// inverse of the user-facing "show empty" checkbox.
export function configuredShowWorktrees(dk: DockUi): boolean {
  if (dk.lastShowWorktrees !== null) return dk.lastShowWorktrees;
  return dockSettings().show_all_worktrees === true;
}

export function configuredHideTrivial(dk: DockUi): boolean {
  if (dk.lastHideTrivial !== null) return dk.lastHideTrivial;
  return dockSettings().show_empty_workspaces === false;
}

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
// Their store is orchestrator/external.ts; drawing and opening them is here.
// =============================================================================

export function setExternalSessions(dk: DockUi, update: ExternalUpdate): void {
  if (applyExternalUpdate(dk.external, update) && dk.openPanel) refreshOpenDialog(dk);
}

// Ask the feed for a fresh answer (the dock just opened, or the user asked),
// and take whatever it already has in the meantime.
export function refreshExternal(dk: DockUi): void {
  const feed = externalFeed();
  if (!feed) return;
  setExternalSessions(dk, feed.snapshot());
  void feed.refresh();
}

// Re-read everything the dock lists from outside the editor: the git
// worktrees on disk and the external sessions. What the right-click menu's
// Refresh runs, on any row.
export function refreshDockSources(dk: DockUi): void {
  void refreshDiscoveredWorktrees(dk.sync);
  refreshExternal(dk);
}

// The group's rows: those, matching the dock's search.
export function externalVisible(dk: DockUi): LiveSession[] {
  const needle = (dk.openDialog?.filter.value ?? "").trim().toLowerCase();
  return externalUnrepresented(dk.external).filter((s) =>
    needle === "" ||
    `${s.title} ${liveTail(dk.external, s)} ${s.agent}`.toLowerCase().includes(needle)
  );
}

/** File an external session under a folder, or back into its product's
 *  group with `null`. */
export function setExternalFolder(dk: DockUi, key: string, folderId: string | null): void {
  const map = externalFoldersMap();
  if (folderId) map[key] = folderId;
  else delete map[key];
  editor.setGlobalState(EXTERNAL_FOLDERS_KEY, map);
  refreshDockTree(dk);
}

export function liveStateEntry(s: LiveSession): Entry {
  const sym = STATE_SYMBOL[s.state];
  return { text: sym.glyph + " ", style: { fg: sym.fg, bold: true } };
}

// Compact: the title, and the state in the dock's indicator column. Where it
// runs is in its menu (a tail here would only be cut off at the dock's edge).
export function liveNodeEntry(dk: DockUi, s: LiveSession): TextPropertyEntry {
  return withRowMenuOnHover(cardSplitRow(
    [{ text: s.title, style: { bold: true } }],
    indicatorColumn(dk, [], liveStateEntry(s)),
  ));
}

// Card: the same two rows a workspace card has — name and agent, then where.
export function liveCardPrimary(dk: DockUi, s: LiveSession): TextPropertyEntry {
  return cardSplitRow(
    [{ text: s.title, style: { bold: true } }],
    indicatorColumn(dk, [{ text: s.agent, style: { fg: "ui.menu_disabled_fg" } }], liveStateEntry(s)),
  );
}

export function liveCardExtraLines(dk: DockUi, s: LiveSession): TextPropertyEntry[] {
  return [
    cardSplitRow([{ text: "  " + liveTail(dk.external, s), style: { fg: "ui.menu_disabled_fg", italic: true } }], []),
  ];
}

// The group header: a folder row, with the same `●n ✓n` roll-up, so a
// folded group still says when a session out there needs you.
export function externalGroupEntry(group: ExternalGroup, live: LiveSession[]): TextPropertyEntry {
  const rollup = { blocked: 0, done: 0 };
  for (const s of live) {
    if (s.state === "blocked") rollup.blocked++;
    else if (s.state === "done") rollup.done++;
  }
  return folderNodeEntry(
    { id: externalFolderId(group), name: externalGroupName(group), parent: null },
    live.length,
    rollup,
  );
}

// Take a Claude cloud session over: `claude --teleport <id>` moves it into a
// local checkout and resumes it there. Which checkout is the user's call —
// the New Workspace form opens with the command filled in, on a fresh
// worktree (the teleport checks the session's branch out), pointed at a
// workspace of the same repository when one is open.
export function teleportLiveSession(dk: DockUi, key: string): void {
  const s = liveByKey(dk.external, key);
  if (!s) return;
  const repoName = s.repo ? liveBaseName(s.repo) : undefined;
  const match = repoName
    ? [...allSessions(dk.sessions)].find((w) =>
      w.id > 0 && !w.remote && liveBaseName(w.projectPath) === repoName
    )
    : undefined;
  openWorkspaceForm(dk.workspaceForm, { kind: "option", key: "local" }, {
    projectPath: match?.projectPath ?? "",
    cmd: `${externalCommand(dk.external, "claude")} --teleport ${s.id}`,
    label: s.title,
    teleportOf: s.id,
    createWorktree: true,
  });
}

// Enter or a click on an external session row. What takes the session over or
// connects to it here runs at once; anything that would leave the editor —
// a page in the browser, Claude Desktop — or teleport a cloud session is
// offered instead (the row's menu, at the row), never done on a click.
// `at` is where a click landed, so the menu opens at the pointer; Enter has
// none and opens it at the row.
export function activateLiveRow(dk: DockUi, key: string, at?: { index: number; col: number; row: number }): void {
  const s = liveByKey(dk.external, key);
  if (!s) return;
  const plan = externalPlan(dk.external, s);
  if (plan.kind === "browser" || plan.kind === "teleport") {
    // One row below the click, so the row stays in sight above its menu.
    if (at) openDockContextMenu(dk, at.index, at.col, at.row + 1);
    else openDockContextMenuFromKeyboard(dk);
    return;
  }
  void openLiveSession(dk, key, { dive: true });
}

// Take a session over on the SSH host it runs on (a Claude Desktop session
// over SSH): a remote workspace there, in its folder, whose terminal stops
// the copy running now and resumes the conversation. The same create the New
// Workspace dialog's SSH backend runs — its placeholder row, its host-key
// prompt, its errors — with the takeover as the terminal's command.
export async function takeOverOnHost(
  dk: DockUi,
  s: LiveSession,
  plan: Extract<LivePlan, { kind: "ssh" }>,
  opts: { dive: boolean },
): Promise<void> {
  const built = buildSshSpec({
    auto: false,
    prompt: "",
    teach: false,
    host: plan.target,
    name: plan.label,
    cmd: "",
    remotePath: plan.path,
    identity: plan.identity ?? "",
    extraArgs: [],
  });
  if (!built.ok) {
    editor.setStatus(editor.t("status.external_cannot_open", { name: s.title, why: built.error }));
    return;
  }
  if (built.spec.backend === "ssh") built.spec.spec.command = plan.command;
  editor.setStatus(editor.t("status.external_taking_over", { name: s.title, host: plan.target }));
  await startPendingWorkspace(dk.creator, built.spec, { visit: opts.dive });
}

// Open an external session row as a workspace here, or its page where it has
// no other way in (a Codex Cloud task). `dive` hands the keyboard to it.
export async function openLiveSession(dk: DockUi, key: string, opts: { dive: boolean }): Promise<void> {
  const s = liveByKey(dk.external, key);
  if (!s) return;
  const plan: LivePlan = externalPlan(dk.external, s);
  if (plan.kind === "none") {
    editor.setStatus(editor.t("status.external_cannot_open", { name: s.title, why: plan.why }));
    return;
  }
  if (plan.kind === "browser") {
    openLiveOutside(s, plan.url);
    return;
  }
  if (plan.kind === "teleport") {
    // The checkout is the user's to choose.
    teleportLiveSession(dk, key);
    return;
  }
  if (plan.kind === "ssh") {
    await takeOverOnHost(dk, s, plan, opts);
    return;
  }
  let id: number;
  // One workspace per directory: a session whose directory is already open
  // (a second session in the same checkout) joins that workspace.
  const existing = [...allSessions(dk.sessions)].find(
    (w) => w.id > 0 && !w.remote && liveNormPath(w.root) === liveNormPath(plan.root),
  );
  if (existing) {
    id = existing.id;
    if (id !== editor.activeWindow()) editor.setActiveWindow(id);
    // The session's own terminal, beside what that workspace already runs.
    if (plan.command) {
      try {
        await editor.createTerminal({
          windowId: id,
          cwd: plan.root,
          command: plan.command,
          resume: plan.resume,
          relaunch: plan.relaunch,
          title: s.agent,
          allowScript: FRESH_CLI_ALLOW_SCRIPT,
          focus: true,
        });
      } catch (e) {
        editor.setStatus(editor.t("status.attach_failed", {
          error: e instanceof Error ? e.message : String(e),
        }));
        return;
      }
    }
  } else {
    try {
      // A cloud session's directory is ours to make (under the data dir).
      editor.createDir(editor.localPath(plan.root));
      const result = await editor.createWindowWithTerminal({
        root: plan.root,
        label: plan.label,
        cwd: plan.root,
        command: plan.command,
        resume: plan.resume,
        relaunch: plan.relaunch,
        // The tab says which agent, not `sh` (a Codex task runs through one).
        title: plan.command ? s.agent : undefined,
        allowScript: FRESH_CLI_ALLOW_SCRIPT,
      });
      id = result.windowId;
      // Not a worktree this editor made: nothing to remove on Delete.
      editor.setWindowState("project_path", plan.root, id);
      editor.setWindowState("shared_worktree", true, id);
      putSession(dk.sessions, id, {
        id,
        stableId: result.stableId || undefined,
        label: customNameFor(dk.dockStore, result.stableId || undefined, plan.root) ?? plan.label,
        hostLabel: plan.label,
        root: plan.root,
        projectPath: plan.root,
        sharedWorktree: true,
        terminalId: result.terminalId,
        state: "idle",
        lastOutputAt: null,
        createdAt: Date.now(),
      });
    } catch (e) {
      editor.setStatus(editor.t("status.attach_failed", {
        error: e instanceof Error ? e.message : String(e),
      }));
      return;
    }
  }
  if (plan.note) editor.setStatus(editor.t("status.external_in_place", { name: s.title }));
  if (opts.dive && dk.openPanel) {
    dk.dockDiveBlur = true;
    dk.dockBlurred = true;
    editor.floatingPanelControl(dk.openPanel.id(), "blur", 0);
  } else if (dk.openPanel) {
    refreshOpenDialog(dk);
    syncDockSelectionToActive(dk);
  }
}

// A flat, depth-first traversal of the dock hierarchy: each entry is
// either a user folder or a session leaf, in render order. Built by
// `buildDockTree`, mirrored 1:1 with the emitted `TreeNode[]`.
export type DockNode =
  | { kind: "folder"; folderId: string }
  | { kind: "session"; sessionId: number }
  // A row of the external sessions group (whose own header is a `folder` node with
  // a reserved `__external:<agent>` id, so it folds like one).
  | { kind: "live"; liveKey: string };

export interface DockTree {
  nodes: TreeNode[];
  keys: string[];
  model: DockNode[];
}

// Turn the filtered session list into the tree the dock renders:
// user folders (nested) with their member sessions, then the ungrouped
// sessions at top level. When a search is active, folders with no
// matching descendant are dropped so results aren't buried under empty
// folders.
export function buildDockTree(dk: DockUi, filtered: number[]): DockTree {
  dk.dockRemoteThisBuild = null;
  dk.dockRemoteThisBuild = dockHasRemote(dk);
  dk.dockMissingThisBuild = new Map();
  try {
    return buildDockTreeRows(dk, filtered);
  } finally {
    dk.dockRemoteThisBuild = null;
    dk.dockMissingThisBuild = null;
  }
}

export function workspaceFolderMissing(dk: DockUi, s: AgentSession): boolean {
  if (s.remote || s.pending || s.discovered || !s.root) return false;
  const cached = dk.dockMissingThisBuild?.get(s.id);
  if (cached !== undefined) return cached;
  const missing = !editor.fileExists(editor.localPath(s.root));
  dk.dockMissingThisBuild?.set(s.id, missing);
  return missing;
}

/// Say why the workspace just switched to is empty, when its folder is gone.
export function noteMissingFolder(dk: DockUi, id: number): void {
  const s = getSession(dk.sessions, id);
  if (s && workspaceFolderMissing(dk, s)) {
    editor.setStatus(`${s.root}: ${editor.t("form.folder_missing")}`);
  }
}

export function buildDockTreeRows(dk: DockUi, filtered: number[]): DockTree {
  const nodes: TreeNode[] = [];
  const keys: string[] = [];
  const model: DockNode[] = [];

  // Pinned workspaces leave their folder for the Pinned heading at the top.
  const pinned = dk.openPanel !== null
    ? filtered.filter((id) => {
      const s = getSession(dk.sessions, id);
      return !!s && isPinned(dk.dockStore, s);
    })
    : [];
  const pinnedSet = new Set(pinned);
  const membersByFolder = new Map<string | null, number[]>();
  for (const id of filtered) {
    if (pinnedSet.has(id)) continue;
    const fid = folderOfSession(dk.dockStore, id);
    const arr = membersByFolder.get(fid) ?? [];
    arr.push(id);
    membersByFolder.set(fid, arr);
  }
  // External sessions the user filed into a folder show there (they are
  // still external: filing forks nothing); the rest stay in their
  // product's group, emitted last.
  const allLive = dk.openPanel ? externalVisible(dk) : [];
  // By date, folders are not drawn: an external session filed into one goes
  // back to its product's group.
  const byDate = dk.openPanel !== null && dockGroupBy() === "date";
  const liveByFolder = new Map<string, LiveSession[]>();
  const liveUnfiled: LiveSession[] = [];
  for (const s of allLive) {
    const fid = byDate ? null : externalFolderOf(dk.external, s.key);
    if (fid) liveByFolder.set(fid, [...(liveByFolder.get(fid) ?? []), s]);
    else liveUnfiled.push(s);
  }
  const countRec = (fid: string): number => {
    let n = (membersByFolder.get(fid) ?? []).length + (liveByFolder.get(fid)?.length ?? 0);
    for (const c of childFoldersOf(dk.dockStore, fid)) n += countRec(c.id);
    return n;
  };
  // Every session under a folder, recursively — for the attention
  // roll-up (`●2 ✓1`) on the folder row.
  const membersRec = (fid: string): number[] => {
    const out = [...(membersByFolder.get(fid) ?? [])];
    for (const c of childFoldersOf(dk.dockStore, fid)) out.push(...membersRec(c.id));
    return out;
  };
  // …and the external sessions filed under it, counted by their own state,
  // so a collapsed folder can't hide one of those that needs you either.
  const liveRec = (fid: string): LiveSession[] => {
    const out = [...(liveByFolder.get(fid) ?? [])];
    for (const c of childFoldersOf(dk.dockStore, fid)) out.push(...liveRec(c.id));
    return out;
  };
  const rollupRec = (fid: string): { blocked: number; done: number } => {
    const r = attentionCounts(dk, membersRec(fid));
    for (const s of liveRec(fid)) {
      if (s.state === "blocked") r.blocked++;
      else if (s.state === "done") r.done++;
    }
    return r;
  };
  const searching = (dk.openDialog?.filter.value ?? "") !== "";
  // A drag in progress: the row lifted, and the row a drop now would land in.
  const lifted = dk.dockDrag?.key ?? null;
  // A drop being previewed keeps its folder lit until the row lands.
  const dropKey = dockDropTargetKey(dk) ?? dk.pendingDockDrop?.landKey ?? null;
  const liftedGroup = lifted?.startsWith(LIVE_NODE_PREFIX)
    ? liveByKey(dk.external, lifted.slice(LIVE_NODE_PREFIX.length))?.agent ?? null
    : null;

  const emitFolder = (f: DockFolder, depth: number): void => {
    const entry = folderNodeEntry(f, countRec(f.id), rollupRec(f.id));
    nodes.push(
      treeNode(folderNodeKey(f.id) === dropKey ? dropTargetEntry(entry) : entry, {
        depth,
        hasChildren: true,
      }),
    );
    keys.push(folderNodeKey(f.id));
    model.push({ kind: "folder", folderId: f.id });
  };
  // "card" density (dock only) renders session leaves as fixed-height
  // multi-row cards inside a rounded border (`cardBorders` on the
  // tree); "compact" keeps the single-line row. Folders stay one
  // single-row line either way.
  const card = dk.openPanel !== null && dk.dockView === "card";
  const emitSession = (id: number, depth: number): void => {
    const plain = card ? sessionCardPrimary(dk, id) : sessionNodeEntry(dk, id);
    // Choosing a folder: a workspace is not a target. Dragged: lifted.
    const primary = dk.movePick
      ? dimEntry(plain)
      : sessionNodeKey(id) === lifted ? liftedEntry(plain) : plain;
    nodes.push(
      treeNode(primary, {
        depth,
        hasChildren: false,
        // No gutter: a row starts where a sibling folder's ▼ does, so rows
        // and folders at one level line up (at the dock's edge for the top
        // level).
        flush: true,
        // Dragged onto another row, it is filed where that row is.
        draggable: true,
        extraLines: card ? sessionCardExtraLines(dk, id) : undefined,
      }),
    );
    keys.push(sessionNodeKey(id));
    model.push({ kind: "session", sessionId: id });
  };
  const emitLive = (s: LiveSession, depth: number): void => {
    const plain = card ? liveCardPrimary(dk, s) : liveNodeEntry(dk, s);
    const primary = dk.movePick
      ? dimEntry(plain)
      : liveNodeKey(s.key) === lifted ? liftedEntry(plain) : plain;
    nodes.push(
      treeNode(primary, {
        depth,
        hasChildren: false,
        flush: true,
        draggable: true,
        extraLines: card ? liveCardExtraLines(dk, s) : undefined,
      }),
    );
    keys.push(liveNodeKey(s.key));
    model.push({ kind: "live", liveKey: s.key });
  };
  const walk = (parent: string | null, depth: number): void => {
    for (const f of childFoldersOf(dk.dockStore, parent)) {
      if (searching && countRec(f.id) === 0) continue;
      emitFolder(f, depth);
      walk(f.id, depth + 1);
      for (const sid of membersByFolder.get(f.id) ?? []) emitSession(sid, depth + 1);
      for (const s of liveByFolder.get(f.id) ?? []) emitLive(s, depth + 1);
    }
  };
  // Pinned first, then workspaces in no folder, then the folders.
  if (pinned.length > 0) {
    const heading: DockFolder = { id: PINNED_VIEW_ID, name: editor.t("dock.group_pinned"), parent: null };
    nodes.push(treeNode(folderNodeEntry(heading, pinned.length, attentionCounts(dk, pinned)), {
      depth: 0,
      hasChildren: true,
    }));
    keys.push(folderNodeKey(PINNED_VIEW_ID));
    model.push({ kind: "folder", folderId: PINNED_VIEW_ID });
    for (const sid of pinned) emitSession(sid, 1);
  }
  if (byDate) {
    // One heading per stretch of time, nearest first; under each, the most
    // recently interacted-with first, and never-used rows last, in their
    // own order.
    const byBucket = new Map<DateBucket, { id: number; at: number | null }[]>();
    const now = new Date();
    for (const id of filtered) {
      if (pinnedSet.has(id)) continue;
      const s = getSession(dk.sessions, id);
      if (!s) continue;
      const at = lastInteractionMs(dk.dockStore, s);
      const b = dateBucketOf(at, now);
      byBucket.set(b, [...(byBucket.get(b) ?? []), { id, at }]);
    }
    for (const b of DATE_BUCKETS) {
      const rows = (byBucket.get(b) ?? []).sort((x, y) => (y.at ?? 0) - (x.at ?? 0));
      if (rows.length === 0) continue;
      const ids = rows.map((r) => r.id);
      const heading: DockFolder = { id: dateViewId(b), name: editor.t("dock.date_" + b), parent: null };
      nodes.push(treeNode(folderNodeEntry(heading, ids.length, attentionCounts(dk, ids)), {
        depth: 0,
        hasChildren: true,
      }));
      keys.push(folderNodeKey(heading.id));
      model.push({ kind: "folder", folderId: heading.id });
      for (const sid of ids) emitSession(sid, 1);
    }
  } else {
    for (const sid of membersByFolder.get(null) ?? []) emitSession(sid, 0);
    walk(null, 0);
  }

  // The external sessions groups, last: the dock's own workspaces come first.
  // Absent while there is nothing in them (or the feed plugin is not loaded).
  for (const group of EXTERNAL_GROUPS) {
    const live = liveUnfiled.filter((s) => s.agent === group);
    // A group whose source failed (a sign-in that expired) stays, empty, so
    // its menu can say what went wrong; and while one of its sessions is
    // dragged from a folder, so the way home has a row to light.
    if (live.length === 0 && externalGroupProblems(dk.external, group).length === 0 && liftedGroup !== group) {
      continue;
    }
    const plainHeader = externalGroupEntry(group, live);
    const header = dk.movePick
      ? dimEntry(plainHeader)
      : externalGroupKey(group) === dropKey ? dropTargetEntry(plainHeader) : plainHeader;
    nodes.push(treeNode(header, { depth: 0, hasChildren: live.length > 0 }));
    keys.push(externalGroupKey(group));
    model.push({ kind: "folder", folderId: externalFolderId(group) });
    for (const s of live) emitLive(s, 1);
  }

  return { nodes, keys, model };
}

// One tree row for a folder: the (bold) name — the tree's own ▼/▶ already
// says it is a folder, so no glyph of its own spends two more columns on
// every level — the recursive session count in dim parentheses, and — so a collapsed
// folder can't hide a workspace that needs you — the roll-up of its
// members' blocked (`●n`) and done (`✓n`) counts in the state colours.
export function folderNodeEntry(
  f: DockFolder,
  count: number,
  rollup: { blocked: number; done: number } = { blocked: 0, done: 0 },
): TextPropertyEntry {
  // Headings in a subdued colour of their own (`ui.dock_heading_fg`, which
  // falls back to the gutter's grey): they organise the list rather than
  // being entries in it, and leave the workspace names and the state column
  // to carry the eye.
  const segs: Entry[] = [
    { text: f.name, style: { bold: true, fg: "ui.dock_heading_fg" } },
  ];
  if (count > 0) {
    segs.push({ text: `  (${count})`, style: { fg: "ui.menu_disabled_fg" } });
  }
  if (rollup.blocked > 0) {
    const sym = STATE_SYMBOL.blocked;
    segs.push({ text: `  ${sym.glyph}${rollup.blocked}`, style: { fg: sym.fg, bold: true } });
  }
  if (rollup.done > 0) {
    const sym = STATE_SYMBOL.done;
    segs.push({ text: `  ${sym.glyph}${rollup.done}`, style: { fg: sym.fg, bold: true } });
  }
  return styledRow(segs as Parameters<typeof styledRow>[0]);
}

// The backend target (host / ns·pod) as a trailing row segment — unless the
// label already carries it.
//
// A remote row's label is `<name> · ssh:<target>`, so appending the bare target
// after it prints the machine twice: exactly the duplication the cold study
// reported, and only half-fixed when the name was added to the label. On a
// narrow dock the repeat is not merely redundant, it is destructive: the row is
// one line, and the duplicate pushes the pending status — the one part that
// changes while a workspace is being created — off the end, leaving a row that
// says what the session is but never what it is doing.
export function remoteDetailSegs(s: AgentSession): Entry[] {
  const detail = s.remote?.detail;
  if (!detail || s.label.includes(detail)) return [];
  return [{
    text: "  " + detail,
    style: { fg: remoteStateFg(s.remote!.state), italic: true },
  }];
}

// What a dock row says about which workspace it is, in either density: the
// name, a warning when its folder is gone, and — for a remote session — its
// backend target (host / ns·pod), coloured by the connection state and
// skipped when the label already names it (see `remoteDetailSegs`).
// What a row reports to the left of its state column: that an Archive or
// Delete is running on it, else its git summary.
export function rowStatusLead(dk: DockUi, s: AgentSession): Entry[] {
  const busy = busyAction(dk.lifecycle, s.id);
  if (busy) {
    const text = editor.t(busy === "archive" ? "dock.busy_archiving" : "dock.busy_deleting");
    return [{ text, style: { fg: "ui.menu_disabled_fg", italic: true } }];
  }
  return gitSummary(s);
}

export function sessionNameSegs(dk: DockUi, s: AgentSession): Entry[] {
  const segs: Entry[] = [{ text: s.label, style: { bold: true } }];
  if (workspaceFolderMissing(dk, s)) {
    segs.push({ text: " ⚠", style: { fg: "diagnostic.warning_fg", bold: true } });
  }
  segs.push(...remoteDetailSegs(s));
  return segs;
}

// One tree row for a session leaf: state glyph, optional remote facet,
// and the name (highlighted when it's the active window). A single
// line — the tree owns indentation and the disclosure column. The branch is deliberately dropped in this density
// (it's the "compact" trade — card view carries it on its second line).
export function sessionNodeEntry(dk: DockUi, id: number): TextPropertyEntry {
  const s = getSession(dk.sessions, id);
  if (!s) return styledRow([{ text: editor.t("pill.unknown") }]);
  // The state and location are on the right (see `indicatorColumn`).
  const segs: Entry[] = [];
  // No "active" styling here, deliberately. The dock has exactly one
  // highlight — the tree's — and `buildDockSpec` keeps it on the active
  // session whenever the dock is blurred, so the highlight *is* the
  // answer to "which workspace am I in". A second marker on the name
  // could only ever agree with it or contradict it.
  segs.push(...sessionNameSegs(dk, s));
  // No "· on-disk worktree" tag: the hollow `○` in the status column
  // already says "a worktree with no workspace open yet", and the tag only
  // pushed the name off a narrow dock.
  // A being-created placeholder trails its status on the single compact line
  // (there's no second row to put it on).
  if (s.pending) {
    segs.push({
      text: "  " + s.pending.message,
      style: { fg: pendingMsgFg(s.pending), italic: true },
    });
    return cardSplitRow(segs, indicatorColumn(dk, [], stateGlyphEntry(dk, s), s.remote));
  }
  // The git summary (↑ahead ↓behind +added −deleted) to the left of the
  // indicator column: the host reserves the whole group before fitting the
  // name, so it stands in one column down the dock and a long name is what
  // gets cut.
  return withRowMenuOnHover(
    cardSplitRow(segs, indicatorColumn(dk, rowStatusLead(dk, s), stateGlyphEntry(dk, s), s.remote)),
  );
}

// The row's menu, offered where its status is while the pointer is over it
// (the host draws `hoverAction` in place of the right-hand group). A click
// fires the tree's `action` event, which opens the same menu as a
// right-click or F2 — the mouse's way to it without knowing either.
export const ROW_MENU_GLYPH = "⋯";

export function withRowMenuOnHover(row: TextPropertyEntry): TextPropertyEntry {
  row.properties = { ...(row.properties ?? {}), hoverAction: ROW_MENU_GLYPH };
  return row;
}

// ── The indicator column ──────────────────────────────────────────────────
//
// A dock row's state and location stand at its right edge, in one constant
// column down the dock: the state symbol is always the row's last cell, the
// location (a remote backend's glyph, coloured by its connection) the one
// two to its left. A workspace on this computer leaves the location cell
// blank rather than giving it up, so the state column never shifts — and
// the location column is only there at all while some workspace in the dock
// is remote. Whatever else a row reports (the git summary, a retry hint)
// stands to the left of the column, and the name gets what remains: the
// host reserves the whole right group before fitting the name.

export function dockHasRemote(dk: DockUi): boolean {
  if (dk.dockRemoteThisBuild !== null) return dk.dockRemoteThisBuild;
  for (const s of allSessions(dk.sessions)) if (s.remote) return true;
  return false;
}

export function indicatorColumn(
  dk: DockUi,
  lead: Entry[],
  state: Entry,
  remote?: AgentSession["remote"],
): Entry[] {
  const out: Entry[] = [...lead];
  if (out.length > 0) out.push({ text: " " });
  if (dockHasRemote(dk)) {
    out.push(
      remote
        ? { text: REMOTE_GLYPH[remote.kind], style: { fg: remoteStateFg(remote.state), bold: true } }
        : { text: " " },
      { text: " " },
    );
  }
  // Nothing to indicate — an idle workspace, or a worktree on disk with no
  // workspace open yet — is a blank cell, not a `·` or a hollow `○`: the
  // column keeps its width, so the rows that do say something (needs you,
  // done, working, failed) still line up and are all the eye finds there.
  const glyph = state.text.trimEnd();
  const quiet = glyph === ON_DISK_GLYPH || glyph === STATE_SYMBOL.idle.glyph;
  out.push(quiet ? { text: " " } : { ...state, text: glyph });
  return out;
}

// The dock's "card" density renders each session leaf as a fixed
// 2-content-row card inside the tree; with `cardBorders` the host wraps
// those rows in a rounded `╭─…─╮` border (4 screen rows total). Two
// rows, each one "what it is" on the left and "how it's doing" flush
// right, so the status columns line up down the dock:
//
//   ╭──────────────────────────────╮
//   │fresh-27            ↑2 +14 ⇅ *│   name     git · location · state
//   │▸ fix/wrapped-nav     PR #2784│   branch / project            PR
//   ╰──────────────────────────────╯
//
// It was three rows: the third held the PR badge and stood empty on
// every session without one, and the branch shared the middle row with
// the git summary as a single right-aligned group — which left it
// floating in the middle of the card instead of starting at the left
// edge. The name-repeating branch (a worktree branch usually *is* the
// workspace name) and the project tag beside the name were dropped for
// the same reason: they spent a card's scarce width on what the row
// already said.
export const DOCK_CARD_HEIGHT = 2;

// A card row split into a left group and a right group flush against
// the card's right border. Tree card rows are plain text entries (no
// host flex spacer), so the split
// point rides along as a byte offset and the host's `render_tree_card`
// — which knows the card's *actual* inner width, responsive or dragged
// — inserts the gap. Plugin-side padding could only estimate that width
// and drifted at every other one.
//
// `fadeTail` asks the host to fade a name that runs out of room into the
// row's ground rather than end it in `…` (the pane edge fade's blend).
export function cardSplitRow(left: Entry[], right: Entry[]): TextPropertyEntry {
  const row = styledRow([...left, ...right] as Parameters<typeof styledRow>[0]);
  if (right.length === 0) {
    row.properties = { fadeTail: true };
    return row;
  }
  row.properties = {
    align: "between",
    splitByte: left.reduce((n, e) => n + utf8Len(e.text), 0),
    fadeTail: true,
  };
  return row;
}

// Card line 1 (the tree node's primary text): state glyph, optional
// remote facet, the name (highlighted when active) and — for a remote
// session — its backend target, with the git summary flush right.
// Distinct from the compact `sessionNodeEntry`, which trails the git
// summary on the single line it has.
export function sessionCardPrimary(dk: DockUi, id: number): TextPropertyEntry {
  const s = getSession(dk.sessions, id);
  if (!s) return styledRow([{ text: editor.t("pill.unknown") }]);
  // The state and location are on the right (see `indicatorColumn`).
  const segs: Entry[] = [];
  // See `sessionNodeEntry`: the tree's highlight is the only one.
  segs.push(...sessionNameSegs(dk, s));
  // Right group. A being-created placeholder has no git summary; it gets
  // the one-key affordance instead ("↵ Retry"), so the row below is free
  // for the whole status message.
  if (s.pending) {
    return cardSplitRow(
      segs,
      indicatorColumn(
        dk,
        pendingActionable(s.pending)
          ? [{
            text: "↵ " + editor.t("dock.ctx_retry"),
            style: { fg: "ui.menu_disabled_fg", italic: true },
          }]
          : [],
        stateGlyphEntry(dk, s),
        s.remote,
      ),
    );
  }
  return cardSplitRow(segs, indicatorColumn(dk, rowStatusLead(dk, s), stateGlyphEntry(dk, s), s.remote));
}

// Card line 2 (the continuation row): what this workspace *is* on the
// left — its branch when that says something the name doesn't, else the
// project it belongs to — and its PR badge (or the on-disk tag) flush
// right.
export function sessionCardExtraLines(dk: DockUi, id: number): TextPropertyEntry[] {
  const s = getSession(dk.sessions, id);
  if (!s) return [];
  // A being-created placeholder spends the row on its status message
  // (the retry affordance sits on line 1).
  if (s.pending) {
    const p = s.pending;
    return [
      styledRow([{
        text: p.message,
        style: { fg: pendingMsgFg(p), italic: pendingActionable(p) },
      }]),
    ];
  }
  const dim = "ui.menu_disabled_fg";
  // The PR badge. An on-disk worktree has none, and the hollow `○` in the
  // status column already says what it is.
  const right = s.discovered ? [] : prLineEntries(s);
  // The branch earns the row only when it differs from the workspace
  // name — a worktree's branch is usually named after it, and printing
  // it twice was pure noise. Otherwise the project takes the slot: it's
  // the context the name doesn't carry. `(detached)` is reserved for a
  // real repo with no branch; a plain directory just shows its project.
  const branch = s.branch ||
    (s.discovered
      ? editor.t("pill.branch_worktree")
      : s.git?.info
      ? editor.t("pill.branch_detached")
      : "");
  const showBranch = branch !== "" && branch !== s.label;
  const proj = editor.pathBasename(projectKeyOf(s));
  const icon = showBranch ? BRANCH_ICON : PROJECT_ICON;
  const text = showBranch ? branch : proj;
  // Nothing to say that the name doesn't already say (a plain folder
  // opened as its own project, whose label *is* the folder). The row
  // stays empty rather than echoing the line above it.
  if (text === s.label) {
    return [cardSplitRow(right.length > 0 ? [] : [{ text: " " }], right)];
  }
  // No cap here: the host fits a split row to the card's real width,
  // cutting the branch and keeping the badge whole (`fit_between_row`).
  return [
    cardSplitRow(
      [
        { text: icon + " ", style: { fg: dim } },
        { text, style: { fg: dim, italic: !showBranch } },
      ],
      right,
    ),
  ];
}

// =============================================================================
// Session display helpers
// =============================================================================

export function explainSummaryLine(dk: DockUi, s: AgentSession, ex: StateExplanation): string {
  const name = workspaceCustomName(dk.dockStore, s) || s.hostLabel || s.label;
  return `${STATE_SYMBOL[ex.state].glyph} ${name}: ${ex.state} — ${ex.reasons.join("; ")} (rules v${ex.rules.version}, ${ex.rules.source})`;
}

// How many live sessions currently need the user / have unseen work —
// the numbers on the dock's attention line and in the folder roll-ups.
export function attentionCounts(dk: DockUi, ids: Iterable<number>): { blocked: number; done: number } {
  let blocked = 0;
  let done = 0;
  for (const id of ids) {
    const s = getSession(dk.sessions, id);
    if (!s || s.discovered || s.pending) continue;
    const st = sessionState(dk.agentState, s);
    if (st === "blocked") blocked++;
    else if (st === "done") done++;
  }
  return { blocked, done };
}

// =============================================================================
// Status symbol
//
// Each live session shows a single status symbol in the row's left margin —
// before the checkbox and name — so every name lines up in the same column
// regardless of state. Activity is derived from how recently the session's
// terminal printed (see `sessionState`):
//
//   working : `*` in the warning/progress colour — terminal actively printing
//   idle    : `✓` in the added/green colour       — quiet / waiting / done
//
// `*` is ASCII; `✓` (U+2713) is a single-cell glyph present in essentially
// every terminal font — both avoid the box-drawing / half-block / emoji
// glyphs that render unevenly. Colours are theme keys so they track the
// active theme. On-disk (discovered) rows have no agent process, so they get
// no symbol (a blank margin) and keep their `· on-disk` tag instead.
// =============================================================================

// Remote/cloud facet glyphs — a per-backend mark prepended to a session row
// when it has a `remote` facet (ssh / kubernetes / devcontainer). Local
// sessions have no facet, so their rows are untouched.
export const REMOTE_GLYPH: Record<SessionBackend, string> = {
  local: "",
  ssh: "⇅",
  kubernetes: "⎈",
  devcontainer: "⬢",
};

// Theme colour for a remote facet's state.
export function remoteStateFg(state: "starting" | "running" | "stopped" | "error"): string {
  switch (state) {
    case "running":
      return "diagnostic.info_fg";
    case "starting":
      return "diagnostic.warning_fg";
    case "error":
      return "diagnostic.error_fg";
    case "stopped":
      return "ui.menu_disabled_fg";
  }
}

// =============================================================================
// The dock's session list: filtering and order
// =============================================================================

// Project a session belongs to, as a comparison key. Prefer the
// canonical `projectPath` recorded at create time; fall back to
// the session root for sessions that predate the field (the base
// session, externally-created windows).
export function projectKeyOf(s: AgentSession): string {
  // The host guarantees `projectPath` is always a non-empty string
  // (defaults to `root` when no explicit project is set), so no
  // `?? root` / `|| root` defence is needed here.
  return s.projectPath;
}

// Short, human-readable label for a project key — the trailing
// `parent/base` of the path, matching the new-session form's
// `deriveProjectLabel` style.
export function projectLabel(key: string): string {
  const base = editor.pathBasename(key);
  const parent = editor.pathBasename(editor.pathDirname(key));
  if (parent && parent !== base) return `${parent}/${base}`;
  return base || key;
}

// Resolve the id list for the current filter + scope.
//
// Scope only constrains the *empty-filter* view: with no needle
// and `scope === "current"`, the list shows just the active
// project's sessions (current project first, by id). As soon as
// the user types, the search goes global regardless of scope —
// hiding a session the user is explicitly searching for would be
// the worse surprise. `scope === "all"` always shows everything,
// sorted by project (current project first) so rows are grouped
// rather than interleaved.
export function filterSessions(dk: DockUi, needle: string): number[] {
  requestAllWorkspaces(dk.sync);
  reconcileSessions(dk.sync);
  const showWorktrees = dk.openDialog?.showWorktrees ?? false;
  const hideTrivial = dk.openDialog?.hideTrivial ?? false;
  let allIds = Array.from(sessionIds(dk.sessions));
  // Lock in each session's permanent display slot up front, in Map
  // insertion (first-seen) order, before any filtering or sorting. This
  // fixes the dock's row order the first time a session appears so it never
  // reshuffles afterward (see `stableOrderKey`).
  for (const id of allIds) stableOrderKey(dk.sessions, getSession(dk.sessions, id)!);
  // "Show all worktrees" is opt-in: by default the discovered on-disk
  // worktree rows are filtered out.
  if (!showWorktrees) {
    allIds = allIds.filter((id) => !getSession(dk.sessions, id)!.discovered);
  }
  // "Hide empty/1-file sessions": drop the restored shells that hold no
  // real work. The active session is always kept (you must be able to
  // see where you are), and discovered worktree rows are governed by
  // their own toggle, not this one. A session with no summary (e.g. a
  // freshly created agent session not yet written to disk) is kept too.
  if (hideTrivial) {
    const activeId = editor.activeWindow();
    allIds = allIds.filter((id) => {
      const s = getSession(dk.sessions, id)!;
      // Keep: the active session (you must see where you are), discovered
      // worktree rows (their own toggle governs them), and any remote
      // (SSH / k8s) session. A remote session is a live connection, never an
      // "empty restored shell" — and its persisted workspace records no local
      // terminal, so it looked trivial and got dropped the instant it stopped
      // being the active card. In the dock (a live switcher) that made the
      // first card vanish on the first ↓ and desynced the selection.
      if (s.discovered || id === activeId || s.remote) return true;
      const c = sessionContent(dk.sync, s.root);
      return !c || !c.trivial;
    });
  }

  // Dock project dropdown: when a specific project is picked, restrict the
  // list to that project. `null` = all projects, the default. A search looks
  // across every project regardless: it is how a workspace is found by name
  // (Orchestrator: Open), and a match in another project is still a match.
  if (dk.openDialog?.projectFilter && !needle) {
    const want = dk.openDialog.projectFilter;
    // A being-created placeholder is always shown (its project isn't
    // meaningful until it resolves) so the user sees it appear.
    allIds = allIds.filter((id) => {
      const s = getSession(dk.sessions, id)!;
      return !!s.pending || projectKeyOf(s) === want;
    });
  }

  // A project's own checkout (root === projectPath) sorts before its linked
  // worktrees in search results. Stable: whether a worktree is discovered or
  // open, its root never equals its projectPath, so opening one never moves
  // it across this boundary.
  const isWorktree = (s: AgentSession): number =>
    normRoot(s.root) === normRoot(projectKeyOf(s)) ? 0 : 1;

  if (!needle) {
    // Most-recently-active workspaces first, at DAY granularity. Ties within
    // a day (the common case) fall back to each session's permanent
    // first-seen slot, so the list holds still as the active window switches
    // and only reorders when a workspace crosses a day boundary. Folder
    // grouping (which folder a session sits under, and the folders' own name
    // order) is applied later in `buildDockTree`; this only orders sessions
    // *within* a group.
    return allIds.slice().sort((a, b) => {
      const sa = getSession(dk.sessions, a)!;
      const sb = getSession(dk.sessions, b)!;
      const da = sessionLastActiveDay(dk.dockStore, sa);
      const db = sessionLastActiveDay(dk.dockStore, sb);
      if (da !== db) return db - da;
      return stableOrderKey(dk.sessions, sa) - stableOrderKey(dk.sessions, sb);
    });
  }

  const n = needle.toLowerCase();
  type Scored = { id: number; score: number; len: number };
  const matches: Scored[] = [];
  for (const id of allIds) {
    const s = getSession(dk.sessions, id)!;
    const label = s.label.toLowerCase();
    const root = s.root.toLowerCase();
    if (label.startsWith(n)) {
      matches.push({ id, score: 0, len: label.length });
    } else if (label.includes(n)) {
      matches.push({ id, score: 1, len: label.length });
    } else if (root.includes(n)) {
      matches.push({ id, score: 2, len: label.length });
    }
  }
  // At equal relevance, a project's own checkout sorts before its
  // worktrees (same stable `isWorktree` grouping as the browse list), so
  // the on-disk / worktree rows still trail the project's own session in
  // search results — and a result doesn't jump when a discovered worktree
  // is opened (its root/projectPath, hence its group, don't change).
  matches.sort(
    (a, b) =>
      a.score - b.score ||
      isWorktree(getSession(dk.sessions, a.id)!) -
        isWorktree(getSession(dk.sessions, b.id)!) ||
      a.len - b.len ||
      a.id - b.id,
  );
  return matches.map((m) => m.id);
}

// Distinct project keys that have at least one session in the dock's
// worktree/trivial-filtered set — the menu contents for the dock's
// project dropdown. Deliberately ignores the active `projectFilter`
// (the menu must offer every project, not just the selected one) and
// any text filter. Sorted lexically for a stable menu order.
export function dockProjectOptions(dk: DockUi): string[] {
  const showWorktrees = dk.openDialog?.showWorktrees ?? false;
  const hideTrivial = dk.openDialog?.hideTrivial ?? false;
  const activeId = editor.activeWindow();
  const keys = new Set<string>();
  for (const [id, s] of sessionEntries(dk.sessions)) {
    if (!showWorktrees && s.discovered) continue;
    if (hideTrivial && !s.discovered && id !== activeId && !s.remote) {
      const c = sessionContent(dk.sync, s.root);
      if (c && c.trivial) continue;
    }
    keys.add(projectKeyOf(s));
  }
  return Array.from(keys).sort();
}

// =============================================================================
// Pill (card) rendering — the richer multi-line list item
//
// Each session renders as a rounded `labeledSection` card with two
// content lines:
//
//   ╭────────────────────────────────────╮
//   │ * agent-auth              demo-proj │   line 1: status · name · project
//   │ #1287 ✓7/8 ●2 approved · merge ok   │   line 2: PR badge (or branch)
//   ╰────────────────────────────────────╯
//
// The host `list` widget lays these out one card per item (selection,
// scroll, and clicks all in item units) via the `itemSpecs` channel.
// =============================================================================

// Field icons (Alt-5 style) — a small glyph labels each field so its
// slot is unambiguous. `BRANCH_ICON` falls back gracefully: it's only
// decorative, and the branch name follows it.
export const PROJECT_ICON = "▣";

// `▸` (not the git-fork `⎇`, which is absent from many monospace fonts
// and renders as tofu) — matches the branch marker the dock detail line
// already uses.
export const BRANCH_ICON = "▸";

// A row's compact git summary, useful even before any PR exists —
// ahead/behind the upstream and the uncommitted diffstat
// (`+added −deleted`). The dock card takes only the `right`
// half — its name row carries the summary — so `left` (the branch) is
// the pill's alone.
export function gitSummary(s: AgentSession): Entry[] {
  const dim = "ui.menu_disabled_fg";
  const right: Entry[] = [];
  const sep = (): string => (right.length ? " " : "");
  const probe = s.git;
  // Keep the last good summary on screen while a re-poll is in flight
  // (only the very first probe, with no prior info, shows the spinner).
  const g = probe?.info;
  if (!g) {
    // Show the spinner only on the genuinely FIRST probe (never completed yet,
    // so `fetchedAt` is still 0). A directory that simply isn't a git repo
    // never gains `info`, so re-probing it every TTL would otherwise re-enter
    // "loading" and blink "…" back on each poll — a serialized change that
    // pushed a redundant widgets frame (dock flicker) every ~15s per session.
    if (probe?.status === "loading" && !probe.fetchedAt) {
      right.push({ text: "…", style: { fg: dim, italic: true } });
    }
    return right;
  }
  if (g.ahead && g.ahead > 0) {
    right.push({ text: `${sep()}↑${g.ahead}`, style: { fg: "ui.file_status_added_fg" } });
  }
  if (g.behind && g.behind > 0) {
    right.push({ text: `${sep()}↓${g.behind}`, style: { fg: "diagnostic.warning_fg" } });
  }
  if (g.added) {
    right.push({ text: `${sep()}+${g.added}`, style: { fg: "ui.file_status_added_fg" } });
  }
  if (g.deleted) {
    right.push({ text: `${sep()}−${g.deleted}`, style: { fg: "ui.file_status_deleted_fg" } });
  }
  // Nothing ahead, behind or changed says nothing: the right column stays
  // empty rather than print "clean" on every row that has no news, so the
  // rows that *do* carry a summary are the ones the eye lands on.
  return right;
}

// Card line 3: the GitHub PR badge (number, checks, comments, review,
// conflicts). Degrades to a dim placeholder when there's no PR yet,
// the probe is still running, or `gh` is unavailable.
export function prLineEntries(s: AgentSession): Entry[] {
  const dim = "ui.menu_disabled_fg";
  const probe = s.pr;
  // Keep the last good badge on screen while a re-poll is in flight —
  // don't flash a placeholder over real data (only the very first probe,
  // with no prior info, shows the spinner).
  if (probe?.info && (probe.status === "ok" || probe.status === "loading")) {
    const p = probe.info;
    const out: Entry[] = [
      { text: editor.t("pill.pr_prefix"), style: { fg: dim } },
      { text: `#${p.number}`, style: { fg: "ui.help_key_fg", bold: true } },
    ];
    // A merged or closed PR is history: its checks and review no longer
    // say anything, so the badge says what happened instead.
    if (p.state === "merged") return [...out, { text: editor.t("pill.pr_merged"), style: { fg: dim } }];
    if (p.state === "closed") return [...out, { text: editor.t("pill.pr_closed"), style: { fg: dim } }];
    if (p.isDraft) out.push({ text: editor.t("pill.pr_draft"), style: { fg: dim } });
    if (p.checksFail && p.checksFail > 0) {
      out.push({ text: ` ✗${p.checksFail}`, style: { fg: "diagnostic.error_fg" } });
    } else if (p.checksPending && p.checksPending > 0) {
      out.push({ text: ` •${p.checksPending}`, style: { fg: "diagnostic.warning_fg" } });
    } else if (p.checksPass && p.checksPass > 0) {
      out.push({ text: ` ✓${p.checksPass}`, style: { fg: "ui.file_status_added_fg" } });
    }
    if (p.comments && p.comments > 0) {
      out.push({ text: ` ●${p.comments}`, style: { fg: dim } });
    }
    if (p.reviewDecision === "APPROVED") {
      out.push({ text: editor.t("pill.pr_approved"), style: { fg: "ui.file_status_added_fg" } });
    } else if (p.reviewDecision === "CHANGES_REQUESTED") {
      out.push({ text: editor.t("pill.pr_chg_req"), style: { fg: "diagnostic.warning_fg" } });
    }
    if (p.mergeable === "CONFLICTING") {
      out.push({ text: editor.t("pill.pr_conflicts"), style: { fg: "diagnostic.error_fg" } });
    }
    return out;
  }
  // No PR (yet): nothing. An on-disk worktree's hollow `○` already says it
  // has no workspace open.
  return [];
}

// On-disk (discovered, unopened) worktrees get a dim hollow ring in the
// status column — distinct from the live `*` working / `✓` idle glyphs.
export const ON_DISK_GLYPH = "○";

// The leading status glyph for a session row: the on-disk ring for a
// discovered worktree, otherwise the live working/idle state symbol.
export function stateGlyphEntry(dk: DockUi, s: AgentSession): Entry {
  if (s.pending) {
    // A being-created row: amber `*` while creating (reads as busy/spinner,
    // same glyph as a working session), red `!` once it has failed. Colour
    // comes from the shared helper so glyph and message always agree.
    const glyph = s.pending.phase === "error" ? "! " : "* ";
    return { text: glyph, style: { fg: pendingMsgFg(s.pending), bold: true } };
  }
  if (s.discovered) {
    return { text: ON_DISK_GLYPH + " ", style: { fg: "ui.menu_disabled_fg" } };
  }
  const sym = STATE_SYMBOL[sessionState(dk.agentState, s)];
  return { text: sym.glyph + " ", style: { fg: sym.fg, bold: true } };
}

export function refreshOpenDialog(dk: DockUi): void {
  if (!dk.openPanel || !dk.openDialog) return;
  dk.openDialog.filteredIds = filterSessions(dk, dk.openDialog.filter.value);
  // Ensure the background probe poll is running (idempotent; it stops
  // itself when the panel closes). PR/git info is gathered on that
  // loop's own cadence, never synchronously from this refresh.
  startProbePolling(dk.probes, dk.dock);
  // Clamp the selection into range so a fresh filter or a
  // session vanishing under us doesn't leave us pointing past
  // the end of the list.
  if (dk.openDialog.filteredIds.length === 0) {
    dk.openDialog.selectedIndex = 0;
  } else if (dk.openDialog.selectedIndex >= dk.openDialog.filteredIds.length) {
    dk.openDialog.selectedIndex = dk.openDialog.filteredIds.length - 1;
  } else if (dk.openDialog.selectedIndex < 0) {
    dk.openDialog.selectedIndex = 0;
  }
  dk.openPanel.update(buildDockSpec(dk));
  // The tree widget's `selectedIndex` in the spec is initial-only; pin it
  // via mutation so re-renders don't snap back to 0. The pin follows the
  // highlighted node key, which `buildDockSpec` just reconciled.
  const idx = dk.openDialog.dockSelKey
    ? dk.openDialog.dockKeys.indexOf(dk.openDialog.dockSelKey)
    : -1;
  if (idx >= 0) dk.openPanel.setSelectedIndex("sessions", idx);
  // `filteredIds` is the single source of truth for the dock's visible list.
  // While the dock is open, make Next/Prev Window cycle through exactly that
  // list (its live windows, in display order) instead of every open window —
  // so paging sessions matches what the dock shows. Discovered worktrees
  // (negative ids) aren't windows, so they're dropped here; the host also
  // skips any id that isn't currently open. Cleared in `closeOpenDialog`.
  editor.setWindowCycleOrder(dk.openDialog.filteredIds.filter((id) => id > 0));
  // The tree's `expandedKeys` is a seed too, and a rebuild can change
  // what it should be (a search opening every folder, or clearing).
  applyDockExpansion(dk);
}

// Move the dock's highlighted row onto the active window. Used when the
// active session changes from *outside* the dock's own ↑/↓ live-switch —
// a new session is created, or another window is focused — so the dock,
// which is a passive mirror while blurred, highlights the session the
// editor actually switched to instead of stranding the highlight on the
// previously-active row. No-op when the active window isn't in the
// (filtered) list.
// Move the dock's highlight onto one session's row. A no-op when the dock
// isn't showing, or when the row isn't in the tree (filtered out, or inside a
// collapsed folder) — the highlight is a pointer into the rendered list.
export function selectDockRow(dk: DockUi, id: number): void {
  if (!dk.openDialog || !dk.openPanel) return;
  const key = sessionNodeKey(id);
  const idx = dk.openDialog.dockKeys.indexOf(key);
  if (idx < 0) return;
  dk.openDialog.dockSelKey = key;
  dk.openPanel.setSelectedIndex("sessions", idx);
}

export function syncDockSelectionToActive(dk: DockUi): void {
  if (!dk.openDialog || !dk.openPanel) return;
  const activeKey = sessionNodeKey(editor.activeWindow());
  const idx = dk.openDialog.dockKeys.indexOf(activeKey);
  if (idx < 0) return;
  dk.openDialog.dockSelKey = activeKey;
  dk.openPanel.setSelectedIndex("sessions", idx);
}

export function openControlRoom(dk: DockUi, opts: { blurred?: boolean } = {}): void {
  if (dk.openPanel) return;
  noteLayoutChange(dk.activity);
  reconcileSessions(dk.sync);
  // Summarise on-disk session content up front so the trivial filter
  // has data on the first render.
  scanSessionContent(dk.sync);
  const activeId = editor.activeWindow();
  dk.openDialog = {
    filter: fieldOf(""),
    filteredIds: [],
    selectedIndex: 0,
    // Refit to the dock's height by `buildDockSpec` on every render.
    listVisibleRows: MIN_LIST_ROWS,
    dockTreeTop: 0,
    showWorktrees: configuredShowWorktrees(dk),
    hideTrivial: configuredHideTrivial(dk),
    projectFilter: dk.lastDockProjectFilter,
    projectMenuOpen: false,
    projectMenuIndex: 0,
    searchOpen: false,
    dockMenu: null,
    dockSelKey: null,
    dockNodes: [],
    dockKeys: [],
  };
  dk.openPanel = new FloatingWidgetPanel();
  dk.dockBlurred = false;
  // Adopt the configured density on every open (unless the "view" button
  // already picked one this session), so editing the setting and reopening
  // the dock is enough to see the change.
  dk.dockView = configuredDockView(dk);
  dk.openDialog.filteredIds = filterSessions(dk, "");
  const activeIdx = dk.openDialog.filteredIds.indexOf(activeId);
  dk.openDialog.selectedIndex = activeIdx >= 0 ? activeIdx : 0;
  // Persistent, non-modal full-height left column, mounted straight into
  // the host's dedicated dock slot so it coexists with a centered modal
  // (the New Workspace form) instead of being replaced by it.
  dk.openPanel.mount(buildDockSpec(dk), {
    widthPct: 100,
    heightPct: 100,
    asDock: true,
    mode: DOCK_MODE,
    // "Stay put" callers (auto_open_dock, placeholder rows) must never put
    // the keyboard in the dock, not even for the tick between a focused
    // mount and a follow-up blur command.
    startBlurred: opts.blurred === true,
  });
  // The column's width is the host's; nothing to re-issue.
  dk.openPanel.update(buildDockSpec(dk));
  applyDockExpansion(dk);
  if (dk.openDialog.filteredIds.length > 0) {
    dk.openPanel.setSelectedIndex("sessions", dk.openDialog.selectedIndex);
  }
  // The focusable session list is the default focus (↑↓ switch, Enter
  // blurs to the editor).
  dk.openPanel.setFocusKey("sessions");

  // Discover worktrees that exist on disk but aren't open yet and fold
  // them into the list. Async (it shells out to git per project); the
  // dock renders immediately with live sessions and gains the discovered
  // rows when the scan lands.
  void refreshDiscoveredWorktrees(dk.sync);
  // And keeps re-scanning while it stays up (also catches a plugin reload,
  // which gets no `ready`).
  syncWorktreeRefreshTimer(dk.sync);
  // The external sessions group, the same way: what the feed already has
  // now, a fresh listing when it lands.
  refreshExternal(dk);
}

export function closeOpenDialog(dk: DockUi): void {
  noteLayoutChange(dk.activity);
  // A dropped move still playing out is filed now: the preview goes with
  // the panel, and so would its `movepreviewend`.
  flushCommittedDockDrops(dk);
  // A pick waiting for a folder, and a drag the dock was drawing, belong to
  // the panel going away: neither may come back with the next one. (A drag's
  // `dragend` cannot reach a panel that is gone, nor a drop preview's
  // `movepreviewend`.)
  dk.movePick = null;
  dk.dockDrag = null;
  dk.pendingDockDrop = null;
  if (dk.openPanel) {
    dk.openPanel.unmount();
    dk.openPanel = null;
  }
  dk.openDialog = null;
  dk.dockBlurred = false;
  // The dock is gone — restore the default Next/Prev Window cycling (every
  // window, by id).
  editor.setWindowCycleOrder([]);
}

// ---------------------------------------------------------------------
// Global left dock
//
// The dock reuses the open-dialog state/panel but is mounted as a
// full-height, non-modal left column (host `floatingPanelControl`
// "dock"). It renders a single-column session list. Navigating the
// list switches the active window live (debounced), so the editor to
// the dock's right *is* the preview.
// ---------------------------------------------------------------------

// Option keys for the dock's project dropdown, in display order. Index 0
// is always "All projects" (the empty-string key); the rest are the
// projects with a session in the worktree/trivial-filtered set. The
// project menu's keyboard cursor (`projectMenuIndex`) and the list's
// `select`/`activate` handlers index into this list, so it's the single
// source of truth for both render and navigation.
export function projectMenuKeys(dk: DockUi): string[] {
  return ["", ...dockProjectOptions(dk)];
}

// The dock's project dropdown as a list: "All projects" plus every project
// with a session in the worktree/trivial-filtered set, anchored just under
// the toolbar via `overlay` so it paints over the rows below without
// reflowing them. The `●` marks the *applied* filter; the list's selection
// is the keyboard cursor (`projectMenuIndex`) — two separate signals so ↑/↓
// can move the cursor over options without yet applying them, the way a
// standard dropdown behaves. Rows are keyed by option so a click on one
// names it.
export function dockProjectMenu(dk: DockUi): WidgetSpec {
  const cur = dk.openDialog?.projectFilter ?? null;
  const keys = projectMenuKeys(dk);
  const cursor = clampMenuIndex(dk.openDialog?.projectMenuIndex ?? 0, keys.length);
  const items = keys.map((key) => {
    const applied = key === "" ? cur === null : key === cur;
    const label = key === "" ? editor.t("dock.all_projects") : projectLabel(key);
    return { text: (applied ? "● " : "  ") + label };
  });
  return overlay(
    labeledSection({
      label: editor.t("dock.menu_label"),
      child: list({
        items,
        itemKeys: keys.map((key) => `${PROJECT_MENU_KEY}:${key}`),
        selectedIndex: cursor,
        visibleRows: Math.max(1, keys.length),
        key: PROJECT_MENU_KEY,
      }),
    }),
    { key: DOCK_PROJECT_OVERLAY_KEY },
  );
}

// Clamp a menu cursor into `[0, len)`, tolerating an empty list.
export function clampMenuIndex(idx: number, len: number): number {
  if (len <= 0) return 0;
  return Math.max(0, Math.min(idx, len - 1));
}

// Open the dock's project dropdown and hand it the keyboard. Seeds the
// cursor on the *applied* option (so ↑/↓ start from where you are) and
// moves panel focus onto that option's button — which is the signal the
// host uses to route nav keys here instead of the session list.
export function openProjectMenu(dk: DockUi): void {
  if (!dk.openDialog || !dk.openPanel) return;
  const keys = projectMenuKeys(dk);
  const applied = dk.openDialog.projectFilter;
  const idx = applied === null ? 0 : Math.max(0, keys.indexOf(applied));
  // One dropdown at a time: the scope list replaces the Menu it may
  // have been picked from.
  dk.openDialog.dockMenu = null;
  dk.openDialog.projectMenuOpen = true;
  dk.openDialog.projectMenuIndex = clampMenuIndex(idx, keys.length);
  // Render the menu first so its list exists in the spec, *then* move
  // focus onto it — otherwise the host re-clamps an unknown focus key
  // back to the first tabbable.
  dk.openPanel.update(buildDockSpec(dk));
  focusDockControl(dk, PROJECT_MENU_KEY);
}

// Close the dropdown and return the keyboard to the session list.
export function closeProjectMenu(dk: DockUi): void {
  if (!dk.openDialog || !dk.openPanel) return;
  dk.openDialog.projectMenuOpen = false;
  dk.openPanel.update(buildDockSpec(dk));
  focusDockControl(dk, "sessions");
}

// The list's cursor moved (↑/↓, or a click on a row): mirror it, and a
// click picks the row outright, the way a menu row answers a click.
export function projectMenuSelected(dk: DockUi, index: number, click: boolean): void {
  if (!dk.openDialog || !dk.openDialog.projectMenuOpen) return;
  const keys = projectMenuKeys(dk);
  dk.openDialog.projectMenuIndex = clampMenuIndex(index, keys.length);
  if (click) pickProject(dk, keys[dk.openDialog.projectMenuIndex] ?? "");
}

// Commit the cursor's option as the active project filter and close.
export function acceptProjectMenu(dk: DockUi, index?: number): void {
  if (!dk.openDialog || !dk.openDialog.projectMenuOpen) return;
  const keys = projectMenuKeys(dk);
  const at = clampMenuIndex(index ?? dk.openDialog.projectMenuIndex, keys.length);
  pickProject(dk, keys[at] ?? "");
}

// Apply a project-dropdown option (empty = "All projects") as the dock's
// project filter, re-filter the session list, close the menu, and return
// focus to the list. Shared by mouse clicks on a row, Enter on the
// keyboard cursor, and any programmatic pick.
export function pickProject(dk: DockUi, optionKey: string): void {
  if (!dk.openDialog) return;
  applyProjectFilter(dk, optionKey);
  closeProjectMenu(dk);
  if (dk.openPanel && dk.openDialog.filteredIds.length > 0) {
    dk.openPanel.setSelectedIndex("sessions", dk.openDialog.selectedIndex);
  }
}

// Set the dock's project filter (empty = "All projects") and re-filter
// the session list, leaving focus where it is.
export function applyProjectFilter(dk: DockUi, optionKey: string): void {
  if (!dk.openDialog) return;
  dk.openDialog.projectFilter = optionKey === "" ? null : optionKey;
  dk.lastDockProjectFilter = dk.openDialog.projectFilter;
  // Re-filter to the chosen project and keep the active session selected
  // when it's still in view.
  const activeId = editor.activeWindow();
  const next = filterSessions(dk, dk.openDialog.filter.value);
  dk.openDialog.filteredIds = next;
  const activeIdx = next.indexOf(activeId);
  dk.openDialog.selectedIndex = activeIdx >= 0 ? activeIdx : 0;
  refreshOpenDialog(dk);
}

// The dock's attention line (§2.3): how many workspaces need the user
// and how many finished unseen work, in the same glyph + colour the rows
// use. Both halves are optional; the separator only appears between two.
export function dockAttentionRow(att: { blocked: number; done: number }): WidgetSpec {
  const parts: WidgetSpec[] = [];
  if (att.blocked > 0) {
    const sym = STATE_SYMBOL.blocked;
    parts.push(
      label(`${sym.glyph} ${editor.t("dock.need_you", { n: String(att.blocked) })}`, {
        style: { fg: sym.fg, bold: true },
      }),
    );
  }
  if (att.done > 0) {
    if (parts.length > 0) {
      parts.push(label(" · ", { style: { fg: "ui.menu_disabled_fg" } }));
    }
    const sym = STATE_SYMBOL.done;
    parts.push(
      label(`${sym.glyph} ${editor.t("dock.done_count", { n: String(att.done) })}`, {
        style: { fg: sym.fg, bold: true },
      }),
    );
  }
  // Counts only: the way to the workspace that needs you is `Orchestrator:
  // Jump to Attention` (F8 by default) or the row itself.
  return row(spacer(1), ...parts, spacer(1));
}

// The dock's title bar: "Orchestrator" as a menu-bar strip spanning the dock,
// with the hide `×` pinned to the right edge (mouse-only, like the file
// explorer's; the keyboard has Toggle Dock). The accelerator that focuses
// the dock supplies the mnemonic: its letter in the title is underlined
// when the binding really is a single letter that appears in the title.
// The title strip is the Menu's button: `Orchestrator  Menu ▾`, padded to the
// dock's width so a press anywhere on it drops the Menu, with the `×` that
// hides the dock at its end. The dock narrows with the terminal, so on a
// narrow one the label shortens — `Orchestrator ▾`, then `Menu ▾` — rather
// than being cut off along with the `×`.
export function dockTitleRow(): WidgetSpec {
  const base = { fg: "ui.menu_fg", bg: "ui.menu_bg" };
  const title = editor.t("dock.title");
  const menu = editor.t("dock.menu_button");
  // The `×` and the gap before it take the last three columns.
  const room = dockWidth() - 3;
  const caret = menu.slice(menu.lastIndexOf(" ") + 1);
  const text =
    [`${title}  ${menu}`, `${title} ${caret}`, menu].find(
      (label) => editor.stringWidth(label) <= room,
    ) ?? menu;
  const width = Math.max(editor.stringWidth(text), room);
  return row(
    button(text + " ".repeat(Math.max(0, width - editor.stringWidth(text))), {
      key: "dock-menu",
      bare: true,
      style: { ...base, bold: true },
      hoverStyle: { ...base, bold: true, fg: "ui.help_key_fg" },
    }),
    flexSpacer(),
    button(DOCK_CLOSE_GLYPH, {
      key: "dock-close",
      focusable: false,
      bare: true,
      hoverStyle: { fg: "ui.tab_close_hover_fg" },
    }),
  );
}

// Smallest session-list height the dock lays out, so a short terminal
// still shows a few rows.
export const MIN_LIST_ROWS = 6;

export function buildDockSpec(dk: DockUi): WidgetSpec {
  if (!dk.openDialog) return col();
  const filtered = dk.openDialog.filteredIds;
  const activeId = editor.activeWindow();
  const dockTree = buildDockTree(dk, filtered);
  // Mirror the emitted node model so selection / activation / context
  // can resolve `dockSelKey` back to a folder or session.
  dk.openDialog.dockNodes = dockTree.model;
  dk.openDialog.dockKeys = dockTree.keys;
  // The dock has one highlight, and what it means depends on whether the
  // dock has the keyboard:
  //
  //   * Blurred — the dock is a passive mirror of the editor, so the
  //     highlight is pinned to the active session every paint. There is no
  //     cursor to preserve: nothing here is taking keys, and a highlight
  //     left on a row you are not in is a lie about where you are. This is
  //     a *re-assertion*, not a fallback — a stale key from before the dock
  //     lost focus would otherwise survive and strand the highlight.
  //   * Focused — the highlight is the cursor, and moving it live-switches
  //     the active session, so the two converge by themselves. It is left
  //     alone here so a deliberate move isn't undone mid-debounce.
  //
  // Either way one row is highlighted and it is the one whose buffers are
  // on screen (or about to be), which is why no row needs an "active"
  // marker of its own.
  //   * A row's menu is open — the menu took the keyboard, so the dock is
  //     blurred, but the highlight is the menu's target and stays on it
  //     (snapping it to the active session would point away from the row
  //     the menu is about).
  const activeKey = sessionNodeKey(activeId);
  if (dk.dockBlurred && !dk.dockMenuState && dockTree.keys.includes(activeKey)) {
    dk.openDialog.dockSelKey = activeKey;
  }
  // Keep the highlighted node key pointing at something real: default to
  // the active session's node, else the first node.
  if (!dk.openDialog.dockSelKey || !dockTree.keys.includes(dk.openDialog.dockSelKey)) {
    dk.openDialog.dockSelKey = dockTree.keys.includes(activeKey)
      ? activeKey
      : (dockTree.keys[0] ?? null);
  }
  const selIdx = dk.openDialog.dockSelKey
    ? dockTree.keys.indexOf(dk.openDialog.dockSelKey)
    : -1;

  // The action row: `[ + New ]` on the left, `/ search` and `Menu ▾` on the
  // right. Four header controls collapse to two: `+ New` goes straight to
  // the dialog (folder creation moved into `Menu ▾`, where the rare thing costs
  // the extra click), and every *setting* lives behind `Menu ▾`.
  const dockCols = dockContentCols(dockWidth());
  // Search on demand: the filter row appears when asked for, or while a
  // filter applies (the row says what the list is filtered by).
  const searchVisible = dk.openDialog.searchOpen || dk.openDialog.filter.value !== "";
  // `/ [field]`, the match count when a needle is typed.
  const searchField = Math.max(10, dockCols - 14);
  const total = dk.openDialog.filter.value === "" ? filtered.length : filterSessions(dk, "").length;
  const searchRow: WidgetSpec[] = searchVisible
    ? [row(
      text({
        value: dk.openDialog.filter.value,
        cursorByte: dk.openDialog.filter.cursor,
        label: "/",
        placeholder: editor.t("dock.filter_placeholder"),
        fieldWidth: searchField,
        key: "filter",
      }),
      flexSpacer(),
      label(
        dk.openDialog.filter.value === ""
          ? ""
          : editor.t("dock.search_count", { n: String(filtered.length), total: String(total) }),
        { style: { fg: "ui.menu_disabled_fg" } },
      ),
    )]
    : [];
  // The hints belong to the dock only while it has keyboard focus
  // (req: hide them when the editor owns the keyboard). A blurred dock
  // gives the row back to the tree.
  const showHints = !dk.dockBlurred;
  const menuOpen = dk.openDialog.projectMenuOpen || dk.openDialog.dockMenu !== null;
  // While a dropdown owns the keyboard, the hints describe the dropdown
  // (choose/select/cancel), not the session tree. The tree's own hints
  // take two rows — the dock is too narrow for four hints on one line —
  // so the context-menu key (Shift+F10 / the Menu key, the only keyboard
  // route to "Move to Folder…" and the folder actions) is discoverable
  // instead of a mouse-only secret.
  const centered = (entries: Parameters<typeof hintBar>[0]): WidgetSpec =>
    row(flexSpacer(), hintBar(entries), flexSpacer());
  const bottom: WidgetSpec[] = !showHints
    ? []
    : menuOpen
      ? [centered([
          { keys: "↑↓", label: editor.t("dock.hint_choose") },
          { keys: "Enter", label: editor.t("dock.hint_select") },
          { keys: "Esc", label: editor.t("dock.hint_cancel") },
        ])]
      // One line, not two: the dock is the switcher, and the tree it
      // leaves room for is worth more than spelling out every key. Folding
      // is said by the ▼/▶ on each heading; the row menu is also the `⋯` a
      // hovered row shows. `Enter` is dropped before `↑↓` when the dock is
      // too narrow for all three.
      : [centered(
        dockCols >= 30
          ? [
            { keys: "↑↓", label: editor.t("dock.hint_switch") },
            { keys: "Enter", label: editor.t("dock.hint_edit") },
            { keys: "F2", label: editor.t("dock.hint_menu") },
          ]
          : [
            { keys: "↑↓", label: editor.t("dock.hint_switch") },
            { keys: "F2", label: editor.t("dock.hint_menu") },
          ],
      )];
  const bottomRows = bottom.length;

  // Size the tree to fill the dock. Top chrome is the action row, the
  // search row while it is open, and the divider. The tree soaks up the
  // rest.
  const screen = editor.getScreenSize();
  const innerH = Math.max(8, screen.height > 0 ? screen.height : 30);
  // §2.3 attention line: `● 2 need you · ✓ 1 done`, only when there is
  // something to say — a dock with nothing pending stays as tall as before.
  const att = attentionCounts(dk, sessionIds(dk.sessions));
  const attentionRow: WidgetSpec[] = att.blocked > 0 || att.done > 0 ? [dockAttentionRow(att)] : [];
  // A failed workspace is reported on its own page — the one the user is
  // looking at, since creating it takes them there — not a second time here.
  // The row keeps its one-line summary, which is the list's job: *which*
  // workspace is unhappy. What it says and what to do about it belong
  // together, on the page, and having them in both places meant reading the
  // same error twice and two sets of Retry / Dismiss buttons.
  // Top chrome: the title bar, the action row, the search row while it is
  // open, the attention line when there is one, and the divider.
  const pickRows = dockPickRows(dk);
  const chromeRows = 3 + searchRow.length + attentionRow.length + pickRows.length + bottomRows;
  const listRows = Math.max(MIN_LIST_ROWS, innerH - chromeRows);
  dk.openDialog.listVisibleRows = listRows;
  // Rows of chrome above the tree (everything in chromeRows except the
  // bottom hint row) — where the first tree row lands on screen.
  dk.openDialog.dockTreeTop = chromeRows - bottomRows;

  const expandedSeed = dockTreeExpandedKeys(dk, dockTree);

  // Pin the hint bar to the dock's bottom edge. The host tree renders
  // only its actual content rows (it does not pad itself out to
  // `visibleRows`), so with few sessions the hints used to sit directly
  // under the last card with dead space *below* them. Measure the rows
  // the visible tree content occupies and fill the gap with blank,
  // non-interactive rows so `bottom` always lands on the dock's last
  // rows. Zero when the tree fills or overflows its budget.
  const treeRows = Math.min(listRows, dockTreeContentRows(dk, dockTree, expandedSeed));
  const padRows = bottomRows > 0 ? Math.max(0, listRows - treeRows) : 0;
  const bottomPad: WidgetSpec[] = padRows > 0
    ? [raw(Array.from({ length: padRows }, () => ({ text: "" })))]
    : [];

  return col(
    dockTitleRow(),
    row(
      button(editor.t("dock.new"), { intent: "primary", key: "new-session" }),
      flexSpacer(),
      // `/ search`: the key and the word. Mouse-only — the keyboard has
      // `/` — so the Tab ring stays the title (the Menu), `+ New`, the field,
      // the list.
      button(editor.t("dock.search_btn"), {
        key: "search-toggle",
        bare: true,
        focusable: false,
        style: { fg: "ui.menu_disabled_fg" },
        hoverStyle: { fg: "ui.help_key_fg" },
      }),
    ),
    // The project (scope) dropdown floats just under the action row. The
    // Menu is a panel of its own (see `openMainMenu`).
    ...(dk.openDialog.projectMenuOpen ? [dockProjectMenu(dk)] : []),
    ...searchRow,
    ...attentionRow,
    ...pickRows,
    // Host-rendered full-width rule: it spans whatever width the dock is
    // actually drawn at (incl. a user drag), so it can't drift from the
    // chrome the way a plugin-computed `"─".repeat(width)` did.
    divider({ style: { fg: "ui.menu_disabled_fg" } }),
    tree({
      nodes: dockTree.nodes,
      itemKeys: dockTree.keys,
      selectedIndex: selIdx,
      visibleRows: listRows,
      expandedKeys: expandedSeed,
      // "card" density renders each session as a 3-content-row card
      // inside a rounded border (the pill look the pre-tree dock had);
      // "compact" keeps single-line rows. The host keeps
      // scroll/selection in node units either way.
      itemHeight: dk.dockView === "card" ? DOCK_CARD_HEIGHT : 1,
      cardBorders: dk.dockView === "card",
      // Two columns per level: a heading's name starts two in (after its
      // ▼/▶), and the rows under it start in line with that name, so they
      // read as its own. (It was one column while every row began with a
      // two-column state glyph; the state now sits at the row's right edge.)
      indentCols: 2,
      // In the dock (unlike the modal, where Up/Down forward from the
      // filter) the tree itself is the default focus — trees are always
      // focusable — so ↑↓ drive live-switch, →← fold, and Enter dives /
      // toggles a folder.
      key: "sessions",
    }),
    ...bottomPad,
    ...bottom,
  );
}

// Screen rows the dock tree's *visible* content occupies, mirroring the
// host renderer's accounting: descendants of a collapsed folder are
// skipped (same ancestor-stack walk as the host's `visible_indices`,
// against the same expansion set the tree is seeded/reconciled with), a
// folder header is one row, and a session leaf is a bordered card
// (`DOCK_CARD_HEIGHT` content rows + 2 border rows) in card density or
// a single row in compact.
export function dockTreeContentRows(dk: DockUi, t: DockTree, expandedKeys: string[]): number {
  const card = dk.dockView === "card";
  const open = new Set(expandedKeys);
  const ancestorOpen: boolean[] = [];
  let rows = 0;
  for (let i = 0; i < t.nodes.length; i++) {
    const depth = t.nodes[i].depth ?? 0;
    // Truncate the ancestor stack to this node's depth, then the node
    // is visible iff every remaining ancestor folder is open.
    ancestorOpen.length = Math.min(ancestorOpen.length, depth);
    if (ancestorOpen.every((o) => o)) {
      rows += card && t.model[i].kind !== "folder" ? DOCK_CARD_HEIGHT + 2 : 1;
    }
    // Push this node's own openness so descendants see it; leaves act
    // as open (they have no descendants to hide).
    ancestorOpen.push(t.model[i].kind !== "folder" || open.has(t.keys[i]));
  }
  return rows;
}

// The folder keys to seed the tree's expansion with. During a search
// every folder is force-open so matches aren't hidden; otherwise the
// user's persisted expansion set is used.
export function dockTreeExpandedKeys(dk: DockUi, t: DockTree): string[] {
  const searching = (dk.openDialog?.filter.value ?? "") !== "";
  if (searching) return t.keys.filter((k) => k.startsWith(FOLDER_NODE_PREFIX));
  return dockExpandedKeys(dk.external);
}

// The header's Menu offers its options as `MenuOption`s, grouped below. The
// `●` / `[✓]` marks the applied choice.

export interface MenuOption {
  key: string; // action key, e.g. "main:folder"
  label: string;
  marked?: boolean;
}

// The header's Menu, as groups: actions on the left (they open something),
// the dock's settings on the right (they flip in place, marked as the
// controls they are: `(•)` for the one view, `[✓]` for each switch), and
// hiding the dock on its own below.
export interface DockMenuGroup {
  heading: string;
  side: "left" | "right";
  opts: MenuOption[];
}

export function dockMainGroups(dk: DockUi): DockMenuGroup[] {
  if (!dk.openDialog) return [];
  const projWord = dk.openDialog.projectFilter === null
    ? editor.t("dock.all_projects")
    : editor.pathBasename(dk.openDialog.projectFilter);
  const radio = (on: boolean): string => (on ? "(•) " : "( ) ");
  const check = (on: boolean): string => (on ? "[✓] " : "[ ] ");
  return [
    {
      heading: editor.t("dock.menu_h_create"),
      side: "left",
      opts: [{ key: "main:folder", label: editor.t("dock.new_menu_folder") }],
    },
    {
      heading: editor.t("dock.menu_h_manage"),
      side: "left",
      opts: [
        { key: "main:machines", label: editor.t("dock.menu_machines") },
        { key: "main:discover", label: editor.t("dock.menu_discover") },
      ],
    },
    {
      heading: editor.t("dock.menu_h_view"),
      side: "right",
      opts: [
        { key: "main:view:compact", label: radio(dk.dockView === "compact") + editor.t("dock.menu_view_compact") },
        { key: "main:view:card", label: radio(dk.dockView === "card") + editor.t("dock.menu_view_card") },
      ],
    },
    {
      heading: editor.t("dock.menu_h_group"),
      side: "right",
      opts: [
        { key: "main:group:folders", label: radio(dockGroupBy() === "folders") + editor.t("dock.menu_group_folders") },
        { key: "main:group:date", label: radio(dockGroupBy() === "date") + editor.t("dock.menu_group_date") },
      ],
    },
    {
      heading: editor.t("dock.menu_h_show"),
      side: "right",
      opts: [
        { key: "main:empty", label: check(!dk.openDialog.hideTrivial) + editor.t("dock.show_empty") },
        { key: "main:worktrees", label: check(dk.openDialog.showWorktrees) + editor.t("dock.all_worktrees") },
        // The external sessions source that reads the Claude CLI's sign-in and a
        // private API, switchable here rather than only in Settings.
        // The Claude sources, off until asked for: each runs the user's Claude
        // CLI, and the cloud one reads its sign-in and a private API.
        ...(externalFeed()
          ? [
            {
              key: "main:claude-local",
              label: check(externalFeed()!.claudeLocalEnabled()) + editor.t("dock.claude_local"),
            },
            {
              key: "main:claude-cloud",
              label: check(externalFeed()!.claudeCloudEnabled()) + editor.t("dock.claude_cloud"),
            },
          ]
          : []),
      ],
    },
  ];
}

// A dropdown/context-menu row. Menu entries are *rows in a list*, not
// framed actions: a `[ ]` frame around every line turns the popup into a
// column of ragged brackets and leaves the highlight hugging the label
// instead of the popup. `bare` drops the frame, and `fullWidth` makes the
// row's band span whatever width the menu turns out to have.
//
// The one column of air on each side is an inset, not alignment: it is the
// same on every row and at every width.
export function menuItemButton(
  label: string,
  key: string,
  opts?: { intent?: "primary" | "danger"; disabled?: boolean },
): WidgetSpec {
  return button(" " + label + " ", {
    key,
    bare: true,
    fullWidth: true,
    intent: opts?.intent ?? "normal",
    disabled: opts?.disabled ?? false,
  });
}

// Lay out a set of menu entries so every row's focus/hover band spans the
// whole menu row rather than hugging its label.
//
// **Every row says `fullWidth` and nothing here measures anything.** This
// used to pad each label out to the widest one — with a second mode that
// handed the padding to the host instead — because `fullWidth` was itself
// padding, applied at the enclosing panel's width: filling inside an
// anchored popup stretched the popup to the panel. It is a width now (the
// host sizes the box to its content and lets the column stretch it), so a
// popup still hugs its widest row and every row's band still reaches that
// row's end. Both modes were the same request all along.
export function menuRows(
  items: { label: string; key: string; intent?: "primary" | "danger"; disabled?: boolean }[],
): WidgetSpec[] {
  return items.map((it) =>
    menuItemButton(it.label, it.key, { intent: it.intent, disabled: it.disabled })
  );
}

// The project dropdown floats over the dock's rows as a keyed overlay: the
// host reports a press outside it as a `dismiss` on its key, which closes it
// (the press still lands where it was aimed — a row click both closes the
// menu and selects the row).
export const DOCK_PROJECT_OVERLAY_KEY = "dock-project-overlay";

// Buttons are keyed `mm:<option key>`.
export const MAIN_MENU_PREFIX = "mm:";

// The Menu's project dropdown.
export const MAIN_MENU_PROJECT_KEY = "mm-project";

export function buildMainMenuSpec(dk: DockUi): WidgetSpec {
  const groups = dockMainGroups(dk);
  const colW = (which: DockMenuGroup["side"]): number => Math.max(
    ...groups.filter((g) => g.side === which)
      .flatMap((g) => [editor.stringWidth(g.heading), ...g.opts.map((o) => editor.stringWidth(o.label))]),
  ) + 3;
  const leftW = colW("left");
  const rightW = colW("right");
  const text = (t: string, w: number, style?: Partial<OverlayOptions>): WidgetSpec =>
    ({ kind: "raw", entries: [styledRow([style ? { text: t.padEnd(w), style } : { text: t.padEnd(w) }])] });
  const column = (which: DockMenuGroup["side"], w: number): WidgetSpec[] => {
    const out: WidgetSpec[] = [];
    groups.filter((g) => g.side === which).forEach((g, i) => {
      if (i > 0) out.push(text("", w));
      out.push(text(` ${g.heading.toUpperCase()}`, w, SECTION_STYLE));
      out.push(...g.opts.map((o) =>
        button(` ${o.label}`.padEnd(w), { key: MAIN_MENU_PREFIX + o.key, bare: true })));
    });
    return out;
  };
  const left = column("left", leftW);
  const right = column("right", rightW);
  // The project filter is a real dropdown: it drops its list where it
  // sits, over the panel, and scrolls when there are many projects.
  const projects = dockProjectOptions(dk);
  const cur = dk.openDialog?.projectFilter ?? null;
  const at = cur === null ? 0 : projects.indexOf(cur) + 1;
  right.push(text("", rightW));
  right.push(text(` ${editor.t("dock.menu_h_project").toUpperCase()}`, rightW, SECTION_STYLE));
  right.push(row(spacer(1), dropdown([editor.t("dock.all_projects"), ...projects.map(projectLabel)], {
    selectedIndex: Math.max(0, at),
    key: MAIN_MENU_PROJECT_KEY,
  })));
  // Two columns side by side, one rule between them: each line is a row of
  // single-line cells, so the panel stays as wide as its content.
  const rule = text(" │ ", 3, { fg: "ui.popup_border_fg" });
  const lines: WidgetSpec[] = [];
  for (let i = 0; i < Math.max(left.length, right.length); i++) {
    lines.push(row(left[i] ?? text("", leftW), rule, right[i] ?? text("", rightW)));
  }
  return col(...lines);
}

export function openMainMenu(dk: DockUi): void {
  if (!dk.openDialog) return;
  dk.openDialog.dockMenu = { kind: "main" };
  if (!dk.mainMenuPanel) dk.mainMenuPanel = new FloatingWidgetPanel();
  // Sizes to its content; the percentages are unused for an anchored panel.
  dk.mainMenuPanel.mount(buildMainMenuSpec(dk), { widthPct: 50, heightPct: 44 });
  // Under the title strip, which is its button.
  editor.floatingPanelControl(dk.mainMenuPanel.id(), "anchor", packCell(0, 1));
  dk.mainMenuPanel.setFocusKey(MAIN_MENU_PREFIX + "main:folder");
}

export function renderMainMenu(dk: DockUi): void {
  if (dk.mainMenuPanel) dk.mainMenuPanel.update(buildMainMenuSpec(dk));
}

// Close the Menu. The host hands the keyboard back to the dock control
// that opened it.
export function closeMainMenu(dk: DockUi): void {
  if (dk.mainMenuPanel) {
    dk.mainMenuPanel.unmount();
    dk.mainMenuPanel = null;
  }
  if (!dk.openDialog) return;
  dk.openDialog.dockMenu = null;
  if (dk.openPanel) refreshOpenDialog(dk);
}

export function closeDockMenu(dk: DockUi): void {
  if (dk.openDialog?.dockMenu?.kind === "main") return closeMainMenu(dk);
  if (!dk.openDialog || !dk.openPanel) return;
  dk.openDialog.dockMenu = null;
  dk.openPanel.update(buildDockSpec(dk));
  focusDockControl(dk, "sessions");
}

// Apply a Menu choice.
export function runDockMenuOption(dk: DockUi, optKey: string): void {
  if (!dk.openDialog) return;
  if (optKey === "main:folder") {
    closeDockMenu(dk);
    openCreateFolderDialog(dk, null);
    return;
  }
  if (optKey === "main:machines") {
    closeDockMenu(dk);
    openMachinesDialog(dk.machinesList);
    return;
  }
  if (optKey === "main:discover") {
    closeDockMenu(dk);
    (editor.getPluginApi("agent-discovery") as { open(): void } | null)?.open();
    return;
  }
  // The settings flip in place and the menu stays up, so a second choice
  // is one key away; its `●` marks move with the flip. Each goes through
  // the published verb, so the menu and a script take the same path.
  if (optKey === "main:view:compact" || optKey === "main:view:card") {
    apiSetDockView(dk, optKey === "main:view:card" ? "card" : "compact");
    renderMainMenu(dk);
    return;
  }
  if (optKey === "main:group:folders" || optKey === "main:group:date") {
    setDockGroupBy(optKey === "main:group:date" ? "date" : "folders");
    refreshOpenDialog(dk);
    renderMainMenu(dk);
    return;
  }
  if (optKey === "main:empty") {
    toggleHideTrivial(dk);
    renderMainMenu(dk);
    return;
  }
  if (optKey === "main:claude-local") {
    const feed = externalFeed();
    if (feed) void feed.setClaudeLocal(!feed.claudeLocalEnabled()).then(() => renderMainMenu(dk));
    return;
  }
  if (optKey === "main:claude-cloud") {
    const feed = externalFeed();
    if (feed) {
      // Saved like any setting; the checkmark follows once it has landed.
      void feed.setClaudeCloud(!feed.claudeCloudEnabled()).then(() => renderMainMenu(dk));
    }
    return;
  }
  if (optKey === "main:worktrees") {
    toggleShowWorktrees(dk);
    renderMainMenu(dk);
    return;
  }
  closeDockMenu(dk);
}

// ---------------------------------------------------------------------
// Dock tree selection resolution. The tree is host-owned; `dockSelKey`
// (updated from every `select` event, seeded in `buildDockSpec`) is the
// plugin's mirror of the highlighted node.
// ---------------------------------------------------------------------

export function dockSelectedNode(dk: DockUi): DockNode | null {
  if (!dk.openDialog || !dk.openDialog.dockSelKey) return null;
  const idx = dk.openDialog.dockKeys.indexOf(dk.openDialog.dockSelKey);
  return idx >= 0 ? dk.openDialog.dockNodes[idx] ?? null : null;
}

export function dockSelectedSessionId(dk: DockUi): number | null {
  const node = dockSelectedNode(dk);
  return node && node.kind === "session" ? node.sessionId : null;
}

// ---------------------------------------------------------------------
// Folder operations.
// ---------------------------------------------------------------------

// Open the "New Folder" dialog. `parent` is the parent folder (null =
// top level). `assignSession` names a specific session to file under the
// new folder (the "Move to → New folder…" path); when omitted the dialog
// offers to organize the *current* (active) session instead. The dialog
// itself commits the folder on "Create Folder" — see `submitCreateFolder`.
export function openCreateFolderDialog(
  dk: DockUi,
  parent: string | null,
  assignSession?: number,
  assignLive?: string,
): void {
  // The session the "organize under this folder" checkbox targets: the
  // explicitly-moved session when given, else the active window — unless
  // an external session row is being filed, which the checkbox then names.
  const candidate = typeof assignSession === "number"
    ? assignSession
    : editor.activeWindow();
  const sessionId = assignLive === undefined && candidate > 0 && hasSession(dk.sessions, candidate)
    ? candidate
    : null;
  dk.createFolderDialog = {
    // Start empty with the default shown as a placeholder, so the first
    // keystroke types a name cleanly (no pre-filled text to clear first).
    // An empty submit falls back to the default name (see submitCreateFolder).
    name: fieldOf(""),
    organizeCurrent: true,
    parent,
    sessionId,
    renameId: null,
    renameSessionId: null,
    liveKey: assignLive ?? null,
  };
  mountFolderDialog(dk);
}

// Open the folder dialog in rename mode for an existing folder — the
// same centered dialog as "New Folder" (per-issue: rename used to drop
// into the bottom minibuffer prompt, inconsistent with create).
export function openRenameFolderDialog(dk: DockUi, id: string): void {
  const f = folderById(dk.dockStore, id);
  if (!f) return;
  dk.createFolderDialog = {
    // Pre-fill the current name with the cursor at its end so the user
    // can edit it in place. (Cursor offsets are UTF-8 bytes host-side.)
    name: fieldOf(f.name),
    organizeCurrent: false,
    parent: null,
    sessionId: null,
    renameId: id,
    renameSessionId: null,
    liveKey: null,
  };
  mountFolderDialog(dk);
}

// Open the shared centered dialog in workspace-rename mode for a session.
// Pre-fills the current display name so the user edits it in place; an
// emptied-out name clears the manual rename and restores the auto-name /
// host label.
export function openRenameWorkspaceDialog(dk: DockUi, id: number): void {
  const s = getSession(dk.sessions, id);
  if (!s) return;
  // Seed with the manual name if one exists, else the plain host label
  // (root basename) — a cleaner starting point than the long auto-name.
  const current = workspaceCustomName(dk.dockStore, s) ?? s.hostLabel;
  dk.createFolderDialog = {
    name: fieldOf(current),
    organizeCurrent: false,
    parent: null,
    sessionId: null,
    renameId: null,
    renameSessionId: id,
    liveKey: null,
  };
  mountFolderDialog(dk);
}

// Shared mount path for the create / rename folder dialog.
export function mountFolderDialog(dk: DockUi): void {
  // The host blurs the dock as the dialog mounts and records the control
  // that opened it, so closing the dialog hands the keyboard back there.
  // Blurring it here first would leave the host no opener to return to.
  const d0 = dk.createFolderDialog!;
  const title = d0.renameSessionId !== null
    ? editor.t("dock.rename_workspace_dialog_title")
    : d0.renameId !== null
      ? editor.t("dock.rename_folder_dialog_title")
      : editor.t("dock.new_folder_dialog_title");
  dk.createFolderPanel = new FloatingWidgetPanel();
  dk.createFolderPanel.mount(buildCreateFolderSpec(dk), {
    widthPct: 50,
    heightPct: 42,
    focusMarker: true,
    labelAlign: "right",
    // The dialog's title + border are now native modal-frame chrome
    // (drawn by the host around the WidgetSpec), and `closable` renders
    // a native `[×]` that dismisses via the same cancel path as Esc.
    title,
    closable: true,
    mode: CREATE_FOLDER_MODE,
  });
  editor.floatingPanelControl(dk.createFolderPanel.id(), "fullscreen", 1);
  // Land focus in the name field so typing goes straight to it; the
  // whole value starts selected-for-overwrite feel via a full cursor.
  dk.createFolderPanel.setFocusKey("folder-name");
}

// The dialog spec: a titled section with a "Folder name:" field, an
// optional "organize <session> under this folder" checkbox, and the
// Cancel / Create Folder buttons.
export function buildCreateFolderSpec(dk: DockUi): WidgetSpec {
  const d = dk.createFolderDialog!;
  const renamingSession = d.renameSessionId !== null;
  const renaming = d.renameId !== null || renamingSession;
  const sess = d.sessionId != null ? getSession(dk.sessions, d.sessionId) : undefined;
  const organizeName = sess?.label ?? (d.liveKey ? liveByKey(dk.external, d.liveKey)?.title : undefined);
  const promptLabel = renamingSession
    ? editor.t("dock.rename_workspace_prompt")
    : editor.t("dock.new_folder_prompt");
  // The same shape as the other forms: a padded field with its label in a
  // right-aligned column, the checkbox under the field, and a footer rule
  // over Cancel and the primary button with their keys.
  const labelW = editor.stringWidth(promptLabel);
  const children: WidgetSpec[] = [
    spacer(0),
    text({
      value: d.name.value,
      cursorByte: d.name.cursor,
      label: promptLabel,
      placeholder: renamingSession ? "" : editor.t("dock.new_folder_default"),
      fullWidth: true,
      labelWidth: labelW,
      key: "folder-name",
    }),
  ];
  if (organizeName !== undefined) {
    children.push(
      toggle(d.organizeCurrent, editor.t("dock.new_folder_organize", { name: organizeName }), {
        key: "folder-organize",
        labelWidth: labelW,
      }),
    );
  }
  children.push(
    spacer(0),
    footerRule(),
    spacer(0),
    row(
      flexSpacer(),
      withAccel(button(editor.t("dock.new_folder_btn_cancel"), { key: "folder-cancel" }), "Esc"),
      spacer(3),
      withAccel(
        button(
          renaming
            ? editor.t("dock.rename_folder_btn")
            : editor.t("dock.new_folder_btn_create"),
          { intent: "primary", key: "folder-create" },
        ),
        "⏎",
      ),
      spacer(2),
    ),
    spacer(0),
  );
  // The dialog's title + border come from the native modal-frame chrome
  // (see `mountFolderDialog`), so the spec is just the content column.
  return col(...children);
}

// Commit the dialog: create the folder and (when the checkbox is on)
// file the target session under it. No-op on an empty name, so the
// dialog stays open for the user to type one.
// Every branch below goes through a published API verb rather than calling
// the folder/name stores directly, so the dialog and a script share one
// implementation of each operation — including the guards (a workspace with
// no window yet has nothing to file a name or a folder against, so it can be
// neither renamed nor moved) and the dock refresh.
export function submitCreateFolder(dk: DockUi): void {
  const d = dk.createFolderDialog;
  if (!d) return;
  if (d.renameSessionId !== null) {
    // Workspace rename: an empty name clears the manual name and lets the
    // auto-name / host label take back over.
    apiRenameWorkspace(dk, d.renameSessionId, d.name.value);
    closeCreateFolderDialog(dk);
    return;
  }
  if (d.renameId !== null) {
    // Rename mode: an emptied-out name keeps the current one (renaming
    // to nothing is never what the user meant), so the verb — which rejects
    // an empty name — is only called when there is one.
    const trimmed = d.name.value.trim();
    if (trimmed) apiRenameFolder(dk, d.renameId, trimmed);
    closeCreateFolderDialog(dk);
    return;
  }
  // Empty name ⇒ the default ("New Folder"), matching the placeholder. The
  // verb rejects an empty name, so the dialog's own default is applied here
  // rather than inside it — a script passing "" meant something else.
  const name = d.name.value.trim() || editor.t("dock.new_folder_default");
  const id = apiCreateFolder(dk, name, d.parent);
  if (d.organizeCurrent && d.sessionId != null) {
    apiMoveWorkspace(dk, d.sessionId, id);
  }
  const liveKey = d.organizeCurrent ? d.liveKey : null;
  closeCreateFolderDialog(dk);
  // An external session is filed, not opened: the row moves into the folder.
  if (liveKey) setExternalFolder(dk, liveKey, id);
}

// Tear down the dialog. The host hands the keyboard back to whatever
// opened it.
export function closeCreateFolderDialog(dk: DockUi): void {
  if (dk.createFolderPanel) {
    dk.createFolderPanel.unmount();
    dk.createFolderPanel = null;
  }
  dk.createFolderDialog = null;
}

// Flip one folder's expansion in the persisted set and push it to the
// host-owned tree state.
export function toggleDockFolderExpansion(dk: DockUi, folderKey: string): void {
  if (!dk.openPanel) return;
  setFolderKeyExpanded(dk.external, folderKey, !folderKeyExpanded(dk.external, folderKey));
  // Through the reconciler: while a search holds every folder open, the
  // flip is remembered for later rather than drawn.
  applyDockExpansion(dk);
  // Re-render so the hint-bar padding tracks the tree's new height
  // (see the `expand` widget_event mirror for the host-owned fold path).
  if (dk.openDialog) dk.openPanel.update(buildDockSpec(dk));
}

// Reconcile the tree's host-owned expansion with the plugin's intent:
// every folder open while a search is active, the user's persisted set
// otherwise. Call after a rebuild (so `dockKeys` is current).
export function applyDockExpansion(dk: DockUi): void {
  if (!dk.openPanel || !dk.openDialog) return;
  const searching = dk.openDialog.filter.value !== "";
  const keys = searching
    ? dk.openDialog.dockKeys.filter((k) => k.startsWith(FOLDER_NODE_PREFIX))
    : dockExpandedKeys(dk.external);
  dk.openPanel.setExpandedKeys("sessions", keys);
}

// ---------------------------------------------------------------------
// Dock session context menu (right-click).
//
// A centered, dimmed floating modal (its own host slot, so the dock
// stays visible behind it) offering Visit / Archive / Delete against a
// single right-clicked session. The destructive actions (Archive,
// Delete) swap the same panel to a confirmation pane
// (`buildConfirmBody`) before they run. Visit acts immediately.
// ---------------------------------------------------------------------

// Visit the session behind the context menu: switch the active window to
// it and hand keyboard focus to the editor (the dock stays visible). A
// discovered on-disk worktree has no live window, so attach a fresh
// session to it instead — mirrors the dock's Enter (`dock_activate`).
export function dockMenuVisit(dk: DockUi, id: number): void {
  const s = getSession(dk.sessions, id);
  if (!s) return;
  if (s.discovered) {
    // Visit "dives in" (like the live path below, which blurs to the
    // editor), so attach with dive: true.
    void attachToWorktree(dk, {
      root: s.root,
      projectPath: s.projectPath ?? s.root,
      label: s.label,
      branch: s.branch,
      discoveredId: s.id,
      dive: true,
    });
    return;
  }
  if (id > 0 && id !== editor.activeWindow()) editor.setActiveWindow(id);
  if (dk.openPanel) {
    dk.dockBlurred = true;
    editor.floatingPanelControl(dk.openPanel.id(), "blur", 0);
  }
}

export function buildDockMenuSpec(dk: DockUi, state: DockMenuState): WidgetSpec {
  if (state.stage === "confirm") {
    // The confirmation contents, unframed: the popup's own frame carries the title (see
    // `dockMenuEnterConfirm`). Its buttons are keyed `confirm-cancel` /
    // `confirm-<action>`, handled in the dock-menu `widget_event` block.
    return buildConfirmBody(dk.lifecycle, { action: state.action, ids: [state.target.id] });
  }
  // The external sessions group: nothing to organise, but a way to re-list now, and
  // what went wrong with a source, if anything did (a sign-in that expired).
  if (state.target.kind === "folder" && isExternalFolder(state.target.id)) {
    const group = externalGroupOf(state.target.id);
    return contextMenuSpec(
      externalGroupName(group),
      [{ label: editor.t("dock.ctx_refresh"), key: "ctx-external-refresh", intent: "primary" }],
      externalGroupProblems(dk.external, group),
    );
  }
  // An external session row: open it (attach, or its folder), file it into a
  // folder (the row moves there; nothing opens), or open its page on the web.
  if (state.target.kind === "live") {
    const s = liveByKey(dk.external, state.target.key);
    // What opening it here does comes first (none when it only opens
    // outside the editor); then the places outside it, each named: this
    // menu is also what a click on such a row opens.
    const items: { label: string; key: string; intent?: "primary" | "danger" }[] = [];
    const plan = s ? externalPlan(dk.external, s) : null;
    // Already copied here: going to that copy comes first; another teleport
    // (a second copy) is still there, below it.
    const copy = s ? teleportedWorkspace(dk.external, s) : undefined;
    if (copy) {
      items.push({ label: editor.t("dock.ctx_goto_workspace", { name: copy.label }), key: "ctx-live-goto", intent: "primary" });
    }
    if (plan?.kind === "teleport") {
      // A cloud session: look at it where it runs first, then fork it here.
      if (s?.url) {
        items.push({ label: editor.t("dock.ctx_open_browser"), key: "ctx-live-browser", ...(copy ? {} : { intent: "primary" as const }) });
      }
      items.push({ label: editor.t("dock.ctx_teleport"), key: "ctx-live-teleport" });
    } else if (plan?.kind === "ssh" || (plan?.kind === "workspace" && plan.takeover)) {
      items.push({ label: editor.t("dock.ctx_take_over"), key: "ctx-live-open", intent: "primary" });
    } else if (plan && plan.kind !== "browser") {
      items.push({ label: editor.t("dock.ctx_open"), key: "ctx-live-open", intent: "primary" });
    }
    if (s && desktopLink(s)) {
      items.push({ label: editor.t("dock.ctx_open_desktop"), key: "ctx-live-desktop", ...(items.length ? {} : { intent: "primary" as const }) });
    }
    if (s?.url && plan?.kind !== "teleport") {
      items.push({ label: editor.t("dock.ctx_open_browser"), key: "ctx-live-browser", ...(items.length ? {} : { intent: "primary" as const }) });
    }
    if (dockGroupBy() !== "date") items.push({ label: editor.t("dock.ctx_move"), key: "ctx-live-move" });
    return contextMenuSpec(s ? s.title : state.target.key, items, [], s ? liveInfoLines(dk.external, s) : []);
  }
  // A folder's context menu: organise actions (Rename / New Subfolder /
  // Delete Folder).
  if (state.target.kind === "folder") {
    const f = folderById(dk.dockStore, state.target.id);
    const label = f?.name ?? `[${state.target.id}]`;
    return contextMenuSpec(label, [
      { label: editor.t("dock.ctx_rename"), key: "ctx-rename", intent: "primary" },
      { label: editor.t("dock.ctx_new_subfolder"), key: "ctx-new-subfolder" },
      { label: editor.t("dock.ctx_refresh"), key: "ctx-refresh" },
      { label: editor.t("dock.ctx_delete_folder"), key: "ctx-delete-folder", intent: "danger" },
    ]);
  }
  const sid = state.target.id;
  const s = getSession(dk.sessions, sid);
  const label = s?.label ?? `[${sid}]`;
  // A workspace whose build hasn't finished is still a workspace: it can be
  // visited, renamed, filed into a folder and thrown away exactly like a
  // finished one, because it owns a real window from the moment the user
  // asked for it. Only two things differ — Retry appears once the build has
  // failed or been interrupted, and Archive is inert while there is no
  // worktree yet to archive.
  //
  // A *windowless* placeholder (a remote create, whose window is born by the
  // connect) genuinely has nothing to visit or rename, so it keeps the
  // narrow retry/dismiss menu.
  if (s?.pending && sid <= 0) {
    const items: { label: string; key: string; intent?: "primary" | "danger" }[] = [];
    if (pendingActionable(s.pending)) {
      items.push({ label: editor.t("dock.ctx_retry"), key: "ctx-retry", intent: "primary" });
    }
    items.push({ label: editor.t("dock.ctx_dismiss"), key: "ctx-dismiss", intent: "danger" });
    return contextMenuSpec(label, items);
  }
  const pending = s?.pending;
  const canArchive = !pending && actionEligible(dk.lifecycle, "archive", sid);
  const canDelete = pending ? true : actionEligible(dk.lifecycle, "delete", sid);
  const items: { label: string; key: string; intent?: "primary" | "danger"; disabled?: boolean }[] =
    [
      { label: editor.t("dock.ctx_visit"), key: "ctx-visit", intent: "primary" },
      { label: editor.t("dock.ctx_rename"), key: "ctx-rename-session" },
      // By date there are no folders on screen to pick from.
      ...(dockGroupBy() === "date" ? [] : [{ label: editor.t("dock.ctx_move"), key: "ctx-move" }]),
      { label: editor.t(s && isPinned(dk.dockStore, s) ? "dock.ctx_unpin" : "dock.ctx_pin"), key: "ctx-pin" },
      // Re-scans the whole list, not just this row: a worktree added or
      // removed outside the editor shows up (or goes) without reopening the
      // dock.
      { label: editor.t("dock.ctx_refresh"), key: "ctx-refresh" },
    ];
  if (pending && pendingActionable(pending)) {
    items.push({ label: editor.t("dock.ctx_retry"), key: "ctx-retry" });
  }
  // Stop only where there is an agent to stop: a workspace with no agent
  // terminal has nothing for it to do.
  if (!pending && actionEligible(dk.lifecycle, "stop", sid)) {
    items.push({ label: editor.t("dock.ctx_stop"), key: "ctx-stop" });
  }
  items.push({ label: editor.t("dock.ctx_archive"), key: "ctx-archive", disabled: !canArchive });
  // Deleting a workspace that is still being created cancels the build and
  // clears up after it (`ctx-dismiss` — the same teardown the placeholder
  // menu offered), so the entry means what it says on either kind of row.
  items.push({
    label: editor.t("dock.ctx_delete"),
    key: pending ? "ctx-dismiss" : "ctx-delete",
    intent: "danger",
    disabled: !canDelete,
  });
  return contextMenuSpec(label, items);
}

// One anchored context menu: a bold title row, the actions, and the Esc
// hint. Rows are `menuRows` — bare, uniform-width entries — so the popup
// reads as a menu rather than a stack of `[ bracketed ]` buttons and the
// focus/hover highlight spans each row edge to edge.
//
// Intentionally intrinsic-width content only: NO `labeledSection`,
// `flexSpacer` at the top level, or `fullWidth` widgets — those expand to
// the panel width and would blow the anchored popup up to ~half the screen.
// The host frames the box (its border) and sizes it to the widest row, so
// the popup hugs its items like a real context menu.
export function contextMenuSpec(
  title: string,
  items: { label: string; key: string; intent?: "primary" | "danger"; disabled?: boolean }[],
  // Warning lines under the actions (the external sessions group's source problems).
  notes: string[] = [],
  // Read-only lines under the title, before the actions: what the target is
  // (an external session row's source, folder, state).
  info: string[] = [],
): WidgetSpec {
  return col(
    { kind: "raw", entries: [styledRow([{ text: " " + title, style: { bold: true } }])] },
    ...info.map((n): WidgetSpec => ({
      kind: "raw",
      entries: [styledRow([{ text: " " + n, style: { fg: "ui.menu_disabled_fg" } }])],
    })),
    ...menuRows(items),
    ...notes.map((n): WidgetSpec => ({
      kind: "raw",
      entries: [styledRow([{ text: " " + n, style: { fg: "diagnostic.warning_fg" } }])],
    })),
    { kind: "raw", entries: [
      styledRow([
        { text: " " + editor.t("dock.ctx_esc_close"), style: { fg: "ui.menu_disabled_fg" } },
      ]),
    ] },
  );
}

export function renderDockMenu(dk: DockUi): void {
  if (dk.dockMenuPanel && dk.dockMenuState) {
    dk.dockMenuPanel.update(buildDockMenuSpec(dk, dk.dockMenuState));
  }
}

// Pack a screen cell into the single numeric arg `floatingPanelControl`
// takes (the host unpacks `y << 16 | x`). Both coords fit a u16.
export function packCell(col: number, row: number): number {
  return (Math.max(0, row) * 65536) + Math.max(0, col);
}

// Anchor the menu popup at its stored right-click cell — an unobtrusive,
// content-sized popup with no background dim.
export function anchorDockMenu(dk: DockUi): void {
  if (!dk.dockMenuPanel || !dk.dockMenuState) return;
  editor.floatingPanelControl(
    dk.dockMenuPanel.id(),
    "anchor",
    packCell(dk.dockMenuState.anchorCol, dk.dockMenuState.anchorRow),
  );
}

// Open the right-click context menu for the tree node at flat `index`,
// anchored at the click cell `(col, row)`. The dock stays mounted in its
// own slot behind the popup. A folder node gets folder-organise actions;
// a session node gets Visit / Move / Archive / Delete.
export function openDockContextMenu(dk: DockUi, index: number, col: number, row: number): void {
  if (!dk.openDialog) return;
  const node = dk.openDialog.dockNodes[index];
  if (!node) return;
  // A dock heading (Pinned, a date) has nothing to organise.
  if (node.kind === "folder" && isViewFolder(node.folderId)) return;
  const target: DockMenuTarget = node.kind === "folder"
    ? { kind: "folder", id: node.folderId }
    : node.kind === "live"
    ? { kind: "live", key: node.liveKey }
    : { kind: "session", id: node.sessionId };
  // Align the dock's highlighted row with the right-clicked one so the
  // menu and the tree agree on the target.
  dk.openDialog.dockSelKey = dk.openDialog.dockKeys[index] ?? dk.openDialog.dockSelKey;
  if (dk.openPanel) dk.openPanel.setSelectedIndex("sessions", index);
  dk.dockMenuState = { target, anchorCol: col, anchorRow: row, stage: "menu" };
  if (!dk.dockMenuPanel) dk.dockMenuPanel = new FloatingWidgetPanel();
  mountDockMenu(dk);
}

// Mount the menu stage: an untitled, content-sized popup anchored at the
// click cell. A mount rather than an update, because the confirm stage
// mounts a titled frame and the menu must not inherit that title when
// Cancel brings it back.
export function mountDockMenu(dk: DockUi): void {
  if (!dk.dockMenuPanel || !dk.dockMenuState) return;
  // The anchored menu sizes to content; widthPct/heightPct are unused.
  dk.dockMenuPanel.mount(buildDockMenuSpec(dk, dk.dockMenuState), {
    widthPct: 50,
    heightPct: 44,
  });
  anchorDockMenu(dk);
}

// Keyboard-opened context menu (Menu key / Shift+F10 on the dock tree):
// same popup as a right-click, anchored at an estimate of the
// highlighted node's screen cell. The estimate assumes an unscrolled
// tree (the plugin doesn't mirror host scroll), clamped into the list
// area — for short lists it lands exactly on the row, for scrolled ones
// it stays inside the dock, which is all a popup anchor needs.
export function openDockContextMenuFromKeyboard(dk: DockUi): void {
  if (!dk.openDialog || !dk.openPanel) return;
  const key = dk.openDialog.dockSelKey;
  const idx = key ? dk.openDialog.dockKeys.indexOf(key) : -1;
  if (idx < 0) return;
  // Rows are variable in card density: a session card is a bordered
  // DOCK_CARD_HEIGHT + 2 rows tall, a folder header a single row.
  const card = dk.dockView === "card";
  const nodeRows = (n: DockNode | undefined): number =>
    card && n !== undefined && n.kind !== "folder" ? DOCK_CARD_HEIGHT + 2 : 1;
  let estRow = dk.openDialog.dockTreeTop;
  for (let i = 0; i < idx; i++) estRow += nodeRows(dk.openDialog.dockNodes[i]);
  const maxRow = dk.openDialog.dockTreeTop +
    Math.max(0, dk.openDialog.listVisibleRows - 1);
  const row = Math.min(estRow, maxRow);
  const col = Math.min(6, Math.max(2, dockWidth() - 4));
  openDockContextMenu(dk, idx, col, row);
}

// Moving something to a folder, the dock's own way: the dock asks for the
// target and the user clicks it. Rows that are not a target (workspaces,
// external sessions, the product groups) go dim; a folder row is the target;
// a banner above the tree names what is moving and offers Top level, a new
// folder and Cancel. Enter on a folder picks it too, Esc cancels.
export type MovePick =
  | { kind: "session"; id: number; name: string }
  | { kind: "live"; key: string; name: string };

export function startMovePick(dk: DockUi, p: MovePick): void {
  if (!dk.openDialog || !dk.openPanel) return;
  closeDockContextMenu(dk);
  if (dk.openDialog.dockMenu) dk.openDialog.dockMenu = null;
  dk.movePick = p;
  // The dock takes the keyboard, so Enter/Esc answer the pick.
  dk.dockBlurred = false;
  editor.floatingPanelControl(dk.openPanel.id(), "focus", 0);
  dk.openPanel.update(buildDockSpec(dk));
  focusDockControl(dk, "sessions");
}

export function endMovePick(dk: DockUi): void {
  dk.movePick = null;
  if (dk.openPanel) dk.openPanel.update(buildDockSpec(dk));
}

// File what is moving under `folderId` (null = top level: a workspace's own
// top level, an external session's product group), and leave the pick.
export function applyMovePick(dk: DockUi, folderId: string | null): void {
  const p = dk.movePick;
  dk.movePick = null;
  if (!p) return;
  fileDockRow(dk, p.kind === "session" ? { kind: "session", sessionId: p.id } : { kind: "live", liveKey: p.key }, folderId);
}

/** File a workspace or external session row under a folder (`null`: the top
 *  level for a workspace, its product's group for an external session). */
export function fileDockRow(dk: DockUi, row: DockNode, folderId: string | null): void {
  if (row.kind === "session") apiMoveWorkspace(dk, row.sessionId, folderId);
  else if (row.kind === "live") setExternalFolder(dk, row.liveKey, folderId);
  refreshDockTree(dk);
}

/** Where a row dropped on the dock row `to` goes: the folder that row
 *  stands for — the folder itself, or the one a workspace or external
 *  session row sits in. `undefined` when `to` is no place for `row`: a
 *  workspace does not go into an external sessions group, nor beside a row
 *  that is only in one. */
export function dropFolderFor(dk: DockUi, row: DockNode, to: DockNode): string | null | undefined {
  const external = row.kind === "live";
  // By date there are no folders on screen to drop into, and a pinned row
  // stands outside its folder: dropping on either would file the row into
  // a folder the user can't see.
  if (to.kind !== "folder" && dockGroupBy() === "date") return undefined;
  if (to.kind === "session") {
    const target = getSession(dk.sessions, to.sessionId);
    if (target && isPinned(dk.dockStore, target)) return undefined;
  }
  switch (to.kind) {
    case "folder":
      // A dock heading is no place to file a row.
      if (isViewFolder(to.folderId)) return undefined;
      if (!isExternalFolder(to.folderId)) return to.folderId;
      return external ? null : undefined;
    case "session":
      return folderOfSession(dk.dockStore, to.sessionId);
    case "live": {
      const f = externalFolderOf(dk.external, to.liveKey);
      return f !== null || external ? f : undefined;
    }
  }
}

export function dockNodeAt(dk: DockUi, key: string): DockNode | null {
  const d = dk.openDialog;
  if (!d) return null;
  const i = d.dockKeys.indexOf(key);
  return i >= 0 ? d.dockNodes[i] ?? null : null;
}

/** The row (its node key) standing for where a drop right now would file the
 *  dragged row: the folder it names, or for an external session sent home,
 *  its product's group. None over a row it cannot go to, or back on itself,
 *  and none for a workspace's top level, which has no row. */
export function dockDropTargetKey(dk: DockUi): string | null {
  if (!dk.dockDrag?.target || dk.dockDrag.target === dk.dockDrag.key) return null;
  const from = dockNodeAt(dk, dk.dockDrag.key);
  const to = dockNodeAt(dk, dk.dockDrag.target);
  if (!from || !to || from.kind === "folder") return null;
  const folderId = dropFolderFor(dk, from, to);
  if (folderId === undefined) return null;
  if (folderId !== null) return folderNodeKey(folderId);
  if (from.kind !== "live") return null;
  const s = liveByKey(dk.external, from.liveKey);
  return s ? externalGroupKey(s.agent) : null;
}

/** The row being dragged: lifted out of the list — its text inverted and
 *  slanted, a chip in hand rather than a row in place. Inverted rather than
 *  dimmed: a dim colour on the selection band (the row dragged is often the
 *  selected one) is lifted back to a legible one, and would not show. */
export function liftedEntry(e: TextPropertyEntry): TextPropertyEntry {
  return restyleEntry(e, { italic: true, reversed: true });
}

/** The folder a drop would land in: the list drop-target colour across the
 *  whole row. Its own theme key, not the tab drop zone's: in several themes
 *  that one is the selection colour, and the selected row is on screen too. */
export function dropTargetEntry(e: TextPropertyEntry): TextPropertyEntry {
  return {
    ...e,
    style: { ...(e.style ?? {}), bg: "ui.list_drop_target_bg", bold: true, extendToLineEnd: true },
  };
}

/** File every dropped move now — the dock is going away, and its previews
 *  with it. */
export function flushCommittedDockDrops(dk: DockUi): void {
  for (const [fromKey, toKey] of [...dk.committedDockDrops]) dropOnDockRow(dk, fromKey, toKey);
  dk.committedDockDrops.clear();
}

/** What dropping `fromKey` on `toKey` would show: the row it would be listed
 *  under and the name typed across. Null when the drop would move nothing,
 *  or is no place for the row. */
export function dockMoveFor(dk: DockUi, fromKey: string, toKey: string): { landKey: string | null; label: string } | null {
  const from = dockNodeAt(dk, fromKey);
  const to = dockNodeAt(dk, toKey);
  if (!from || !to || from.kind === "folder") return null;
  const folderId = dropFolderFor(dk, from, to);
  if (folderId === undefined) return null;
  const current = from.kind === "session" ? folderOfSession(dk.dockStore, from.sessionId) : externalFolderOf(dk.external, from.liveKey);
  const label = from.kind === "session"
    ? getSession(dk.sessions, from.sessionId)?.label
    : liveByKey(dk.external, from.liveKey)?.title;
  if (folderId === current || !label) return null;
  // The folder, or for an external session sent home, its product's group. A
  // workspace's top level has no row; it opens at the top of the tree, where
  // unfiled workspaces are listed.
  if (folderId !== null) return { landKey: folderNodeKey(folderId), label };
  if (from.kind !== "live") return { landKey: null, label };
  const s = liveByKey(dk.external, from.liveKey);
  return { landKey: s ? externalGroupKey(s.agent) : null, label };
}

/** Keep the previewed move on the folder the drag is over, or drop it when
 *  the drag is over no place for the row or has ended without a drop. */
export function syncDockMovePreview(dk: DockUi): void {
  const drag = dk.dockDrag;
  // A dropped move plays out on its own; only a new target replaces it.
  if (!dk.openPanel || (dk.pendingDockDrop?.committed && !drag?.target)) return;
  const move = drag?.target ? dockMoveFor(dk, drag.key, drag.target) : null;
  if (!drag?.target || !move) {
    if (dk.pendingDockDrop && !dk.pendingDockDrop.committed) dk.openPanel.endTreeMovePreview("sessions", false);
    dk.pendingDockDrop = null;
    return;
  }
  dk.pendingDockDrop = { fromKey: drag.key, toKey: drag.target, landKey: move.landKey, committed: false };
  // The host keeps playing a move it is already showing.
  dk.openPanel.previewTreeMove("sessions", drag.key, move.landKey, move.label);
}

/** A row dropped on another dock row: commit the move the drag has been
 *  showing, to be filed when it has played out (`movepreviewend`). A drop
 *  that would not move it is filed at once — there is nothing to show. */
export function commitDockDrop(dk: DockUi, fromKey: string, toKey: string): void {
  const move = dockMoveFor(dk, fromKey, toKey);
  if (!move || !dk.openPanel) {
    if (dk.pendingDockDrop && !dk.pendingDockDrop.committed && dk.openPanel) {
      dk.openPanel.endTreeMovePreview("sessions", false);
    }
    dk.pendingDockDrop = null;
    dropOnDockRow(dk, fromKey, toKey);
    return;
  }
  dk.openPanel.previewTreeMove("sessions", fromKey, move.landKey, move.label);
  dk.pendingDockDrop = { fromKey, toKey, landKey: move.landKey, committed: true };
  dk.committedDockDrops.set(fromKey, toKey);
  dk.openPanel.endTreeMovePreview("sessions", true);
}

/** A row dragged onto another dock row with the mouse. */
export function dropOnDockRow(dk: DockUi, fromKey: string, toKey: string): void {
  const d = dk.openDialog;
  if (!d) return;
  const at = (k: string): DockNode | null => {
    const i = d.dockKeys.indexOf(k);
    return i >= 0 ? d.dockNodes[i] ?? null : null;
  };
  const from = at(fromKey);
  const to = at(toKey);
  if (!from || !to || from.kind === "folder") return;
  const folderId = dropFolderFor(dk, from, to);
  if (folderId === undefined) return;
  endMovePick(dk);
  fileDockRow(dk, from, folderId);
}

export function movePickNew(dk: DockUi): void {
  const p = dk.movePick;
  endMovePick(dk);
  if (!p) return;
  if (p.kind === "session") openCreateFolderDialog(dk, null, p.id);
  else openCreateFolderDialog(dk, null, undefined, p.key);
}

// The banner above the tree while a pick is on.
export function dockPickRows(dk: DockUi): WidgetSpec[] {
  if (!dk.movePick) return [];
  return [
    label(editor.t("dock.pick_folder", { name: dk.movePick.name }), {
      style: { fg: "diagnostic.info_fg", bold: true },
    }),
    row(
      button(editor.t("dock.move_root"), { key: "pick-root" }),
      button(editor.t("dock.new_menu_folder"), { key: "pick-new" }),
      flexSpacer(),
      button(editor.t("form.btn_cancel"), { key: "pick-cancel" }),
    ),
  ];
}

// A row that is not a move target, drawn dim while a pick is on.
export function dimEntry(e: TextPropertyEntry): TextPropertyEntry {
  return restyleEntry(e, { fg: "ui.menu_disabled_fg" });
}

/** `e` with all its text in one `style`, and everything else it carries kept
 *  — a card row's `properties` (the split that holds its agent name against
 *  the right edge) above all. Rebuilding the entry from its text alone lost
 *  them, and a dimmed or lifted card ran its columns together. Its own
 *  overlays go: they colour the text the style now colours whole. */
export function restyleEntry(e: TextPropertyEntry, style: Partial<OverlayOptions>): TextPropertyEntry {
  const segments = (e.segments ?? []).map((s) => ({ text: s.text, style }));
  // Keys left out rather than set to `undefined`: the bridge sends that as
  // `null`, which the host's optional fields do not take.
  const { inlineOverlays: _dropped, ...rest } = e;
  return segments.length
    ? { ...rest, segments }
    : { ...rest, text: "", segments: [{ text: e.text, style }] };
}

// "Move to Folder…" for the current row — the same pick the row context
// menu's Move option starts. Targets the dock's highlighted node when it is a
// workspace or an external session, else the active window's workspace. The
// palette command's, which first opens the dock when it isn't showing: the
// pick is made in its tree.
export function openMoveToFolderForCurrent(dk: DockUi): void {
  if (!dk.openPanel) {
    if (dk.openPanel) return; // a centered modal is up — leave it alone
    openControlRoom(dk);
  }
  if (!dk.openDialog || !dk.openPanel) return;
  let id: number | null = null;
  const selKey = dk.openDialog.dockSelKey;
  // An external session row is filed as it is: the row moves, nothing opens.
  if (selKey?.startsWith(LIVE_NODE_PREFIX)) {
    const key = selKey.slice(LIVE_NODE_PREFIX.length);
    startMovePick(dk, { kind: "live", key, name: liveByKey(dk.external, key)?.title ?? key });
    return;
  }
  if (selKey?.startsWith(SESSION_NODE_PREFIX)) {
    const sel = Number(selKey.slice(SESSION_NODE_PREFIX.length));
    if (hasSession(dk.sessions, sel)) id = sel;
  }
  if (id === null) {
    const active = editor.activeWindow();
    if (hasSession(dk.sessions, active)) id = active;
  }
  if (id === null) return;
  // Highlight the targeted workspace; the pick gives the dock the keyboard,
  // so ↑↓ and Enter on a folder work at once.
  dk.openDialog.dockSelKey = sessionNodeKey(id);
  startMovePick(dk, { kind: "session", id, name: getSession(dk.sessions, id)?.label ?? String(id) });
}

// Switch the popup to the centered, full-screen-dimmed confirmation for a
// destructive action. Reuses the same panel; only the placement + spec
// change.
export function dockMenuEnterConfirm(dk: DockUi, action: LifecycleAction): void {
  if (!dk.dockMenuPanel || !dk.dockMenuState) return;
  if (dk.dockMenuState.target.kind !== "session") return;
  setRemoveWorktree(dk.lifecycle, true);
  dk.dockMenuState = {
    target: dk.dockMenuState.target,
    anchorCol: dk.dockMenuState.anchorCol,
    anchorRow: dk.dockMenuState.anchorRow,
    stage: "confirm",
    action,
  };
  // Remount rather than re-center: the frame's title is a mount option, and
  // the confirmation is a titled modal like the rename dialog, not a popup
  // with a second box drawn inside it. Same panel id, so the widget_event
  // routing is unchanged; the mount centers it.
  dk.dockMenuPanel.mount(buildDockMenuSpec(dk, dk.dockMenuState), {
    widthPct: 50,
    heightPct: 44,
    title: confirmTitle({ action, ids: [dk.dockMenuState.target.id] }),
    closable: true,
  });
  editor.floatingPanelControl(dk.dockMenuPanel.id(), "fullscreen", 1);
  // Pin Cancel. Today the
  // host would land here anyway (the outgoing `ctx-delete` focus key isn't
  // tabbable in the confirm spec, so it falls back to the first one), but
  // relying on that makes the safe default a property of the button *order* —
  // swap the pair and a destructive action becomes one Enter away. State the
  // intent instead of inheriting it.
  dk.dockMenuPanel.setFocusKey("confirm-cancel");
}

export function closeDockContextMenu(dk: DockUi): void {
  if (dk.dockMenuPanel) {
    dk.dockMenuPanel.unmount();
    dk.dockMenuPanel = null;
  }
  dk.dockMenuState = null;
}

// Commit the highlighted session as the active window after a short
// debounce, so holding ↑/↓ to traverse the list doesn't thrash through
// every session in between. `fromEdge` drives the directional wipe.
export function scheduleDockSwitch(dk: DockUi, fromEdge: "top" | "bottom" | null): void {
  const token = ++dk.dockSwitchToken;
  void (async () => {
    await editor.delay(30);
    // Superseded by a later keystroke — let the latest one win.
    if (token !== dk.dockSwitchToken) return;
    if (!dk.openDialog || !dk.openPanel || dk.dockBlurred) return;
    const id = dockSelectedSessionId(dk);
    if (typeof id !== "number") return;
    const sess = getSession(dk.sessions, id);
    // A being-created workspace switches like any other — its window exists
    // and shows the build's progress. Only a *windowless* placeholder (a
    // remote create, whose window is born by the connect) has nothing to
    // switch to; arrow-nav must never spawn/retry from one, which would fire
    // on every scroll-past during the debounce.
    if (sess?.pending && id <= 0) return;
    // A discovered (on-disk) worktree has no window to switch to — in the
    // dock's live-switch model the highlighted row *is* the active
    // session, so opening it means attaching a fresh session at the
    // worktree. Do that without diving (keep the dock focused) so it
    // matches switching to a live row, and you can keep arrowing. The
    // 30 ms debounce above means scrolling *past* it without pausing
    // never spawns a session.
    if (sess?.discovered) {
      void attachToWorktree(dk, {
        root: sess.root,
        projectPath: sess.projectPath ?? sess.root,
        label: sess.label,
        branch: sess.branch,
        discoveredId: sess.id,
        dive: false,
      });
      return;
    }
    if (id <= 0) return;
    if (id === editor.activeWindow()) return;
    // Switching to a not-yet-connected remote (a dormant row restored from a
    // previous run, or one whose link dropped) is non-blocking: the host
    // commits into a placeholder "Connecting…" page and connects in the
    // background (`ensure_dormant_shell` + `bring_dormant_remote_online`, the
    // #2570 path). So arrow-nav is free to open it — the 30 ms debounce above
    // already means only *pausing* on a row (not scrolling past it) triggers
    // the switch, so a held ↑/↓ never fans out connects to every remote in the
    // list. The dock keeps the row highlighted and the user can arrow away at
    // any time while it connects.
    if (fromEdge) editor.setActiveWindowAnimated(id, fromEdge);
    else editor.setActiveWindow(id);
    noteMissingFolder(dk, id);
  })();
}

/** What activating a dock row *means* — the one place that decides it.
 *
 *  This used to be an inline predicate, written out three times (click,
 *  Enter, and the tree's own activate), each with its own comment restating
 *  the rule. When the rule changed — a workspace being built now owns a
 *  window and a page, so it is entered like any other rather than retried
 *  from the row — every copy had to change, and a copy left behind is a row
 *  that highlights and then does nothing. That is not a rule anyone can keep
 *  in three places; it is one answer, so it is computed once here and the
 *  callers switch on it.
 *
 *  The union is the point: adding a row kind makes every caller fail to
 *  compile until it says what activating that kind does, rather than falling
 *  through whichever inline `if` happened not to match.
 *
 *  It leans on the id's sign, which is the deeper problem and not this
 *  function's to fix: live windows own the positive id space, synthetic rows
 *  (discovered worktrees, and any placeholder that never got a window) the
 *  negative. "Does this row own a window" being the sign of an integer is
 *  what let the three call sites disagree in the first place.
 */
export type RowActivation =
  | { kind: "enter"; windowId: number }
  | { kind: "attach"; session: AgentSession }
  | { kind: "inert" };

export function rowActivation(sess: AgentSession | undefined): RowActivation {
  if (!sess) return { kind: "inert" };
  // A discovered on-disk worktree has no window yet: opening it means
  // attaching a session to it first.
  if (sess.discovered) return { kind: "attach", session: sess };
  if (sess.id > 0) return { kind: "enter", windowId: sess.id };
  // A placeholder that owns no window: nothing to enter, and the caller must
  // not blur to the editor — that would drop focus onto whatever buffer sits
  // behind the phantom row.
  return { kind: "inert" };
}

// A click on a dock row is a deliberate "open this session" gesture, so
// it both switches the active window *and* hands keyboard focus to the
// editor — exactly like pressing Enter (`dock_activate`). This differs
// from arrow-nav, which only live-switches and keeps focus on the dock
// so you can keep arrowing. The switch is done synchronously here (the
// 30 ms debounce in `scheduleDockSwitch` exists only to absorb held
// arrow keys; a click has no such stream) and the pending debounce token
// is bumped so any in-flight arrow switch can't clobber this one.
export function diveDockSelectionFromClick(dk: DockUi, fromEdge: "top" | "bottom" | null): void {
  if (!dk.openDialog || !dk.openPanel) return;
  dk.dockSwitchToken++;
  const id = dockSelectedSessionId(dk);
  if (typeof id !== "number") return;
  const act = rowActivation(getSession(dk.sessions, id));
  if (act.kind === "inert") return;
  if (act.kind === "attach") {
    // A discovered (on-disk) worktree has no live window — attach a fresh
    // session and dive in (attachToWorktree hands focus to the editor).
    const sess = act.session;
    void attachToWorktree(dk, {
      root: sess.root,
      projectPath: sess.projectPath ?? sess.root,
      label: sess.label,
      branch: sess.branch,
      discoveredId: sess.id,
      dive: true,
    });
    return;
  }
  if (act.windowId !== editor.activeWindow()) {
    if (fromEdge) editor.setActiveWindowAnimated(act.windowId, fromEdge);
    else editor.setActiveWindow(act.windowId);
    noteMissingFolder(dk, act.windowId);
  }
  // Hand keyboard focus to the activated window (mirror `dock_activate`).
  // Picking a row is not "leaving the dock", so the search filter that
  // produced this row survives the blur (see `dockDiveBlur`).
  dk.dockDiveBlur = true;
  dk.dockBlurred = true;
  editor.floatingPanelControl(dk.openPanel.id(), "blur", 0);
}

// Toggle command (bind to a key of choice; reachable as
// "Orchestrator: Toggle Dock" in the command palette). Simple
// 2-state: visible → hide, hidden → show + focus. (A blurred-but-
// visible dock is re-focused by clicking it.) A 3-state toggle can't
// work reliably because invoking the toggle via a chord first blurs
// the focused dock — the toggle would then always see "blurred".
export function toggleDock(dk: DockUi): void {
  if (dk.openPanel) {
    closeOpenDialog(dk);
    rememberDockOpen(dk, false);
    return;
  }
  openControlRoom(dk);
  rememberDockOpen(dk, true);
}

// Orchestrator: Open — find a workspace by name. The dock, with the
// keyboard in its search: typing narrows the list (across every project),
// ↓ and Enter open the match. A closed dock is opened for this, without
// changing whether the dock opens at the next start (only Toggle Dock and
// the dock's × set that); an open one, blurred or not, takes the keyboard.
export function openWorkspaceSearch(dk: DockUi): void {
  if (!dk.openPanel) {
    openControlRoom(dk);
  } else {
    editor.floatingPanelControl(dk.openPanel.id(), "focus", 0);
  }
  openDockSearch(dk);
}

// `auto_open_dock` as the host reads it at startup (`DockOpenPolicy::read`):
// the pre-#3442 booleans are `false` → never, `true` → auto, and anything
// unrecognised is auto. The host rewrites a boolean on disk at startup, but
// this module can load before that rewrite lands in memory.
export function configuredDockMode(): "auto" | "always" | "never" {
  const v = dockSettings().auto_open_dock as unknown;
  if (v === false || v === "never") return "never";
  if (v === "always") return "always";
  return "auto";
}

// The user's last explicit open or close is what the next start follows, so
// it is written to `auto_open_dock` as `always` / `never` — the setting the host
// obeys before the first frame (`Editor::apply_startup_dock_chrome`) and the
// Settings UI shows. Without this, `never` silently undid an open from the
// View menu at every restart, and `always` a close.
//
// Called only from the routes that *are* the user saying so: the toggle
// command (View ▸ Orchestrator Dock, the palette, `toggle_dock_focus` on a
// hidden dock) and the dock's `×`. Not from the opens and closes the plugin
// does for itself (attaching to a discovered worktree, a new or recovered
// workspace via `showDockUnfocused`): those are events, not preferences.
export function rememberDockOpen(dk: DockUi, open: boolean): void {
  const mode = open ? "always" : "never";
  // Deduped against `lastDockMode`, never against `configuredDockMode()`:
  // `saveSetting` only queues the write, so the config snapshot reads the old
  // value for a tick or two, and a second toggle inside that window would
  // compare against a value already superseded and skip its write.
  if (dk.lastDockMode === mode) return;
  dk.lastDockMode = mode;
  editor.saveSetting("plugins.orchestrator.settings.auto_open_dock", mode);
}

// The dock's Enter / Esc / Space / "/" are handled at the host's
// floating-panel layer (see dispatch_floating_widget_key), not via an
// editor mode — `defineMode` bindings resolve against the active
// buffer's mode, which the dock floats over, so a session with a
// buffer-local mode would shadow them. Up/Down use the host's generic
// list smart-keys, which fire the `select` event we live-switch on.

// Flip "Show all worktrees" — reveal/hide the discovered on-disk worktree
// rows. Shared by the Alt+T chord and the checkbox click, and both go
// through the published `setDockFilter`, which owns writing the flag,
// re-filtering, preserving the highlighted row and pruning the selection.
export function toggleShowWorktrees(dk: DockUi): void {
  if (!dk.openDialog) return;
  apiSetDockFilter(dk, { worktrees: !dk.openDialog.showWorktrees });
}

// Flip "Show empty/1-file sessions" — reveal/hide the trivial restored
// shells. `showEmpty` is the inverse of the stored `hideTrivial`, so
// flipping the flag means passing the *current* `hideTrivial` through.
export function toggleHideTrivial(dk: DockUi): void {
  if (!dk.openDialog) return;
  apiSetDockFilter(dk, { showEmpty: dk.openDialog.hideTrivial });
}

// Ensure the dock is visible without stealing keyboard focus — the user
// asked to keep working ("stay put"). Used for a just-created placeholder
// (so it's seen), and for the `auto_open_dock` setting at startup.
export function showDockUnfocused(dk: DockUi): void {
  // Open the dock if nothing is up yet. (Structured so the module-level
  // `openPanel`'s narrowing survives the `openControlRoom` reassignment —
  // mirrors `openMoveToFolderForCurrent`.)
  if (!dk.openPanel) {
    // Mounted blurred from the first frame — a focused mount plus a
    // follow-up blur would leave a tick-sized window where the dock
    // owns the keyboard (command dispatch is budgeted across frames).
    openControlRoom(dk, { blurred: true });
    if (dk.openPanel) dk.dockBlurred = true;
  }
  if (!dk.openPanel) return;
  // Keep keyboard focus in the editor ("stay put") — only the dock is shown.
  // The explicit blur stays for the already-open case (and is a no-op right
  // after a blurred mount).
  dk.dockBlurred = true;
  editor.floatingPanelControl(dk.openPanel.id(), "blur", 0);
  syncDockSelectionToActive(dk);
  refreshOpenDialog(dk);
}

/// Open a session in an existing worktree without creating one —
/// the dive action for a discovered row, and the building block the
/// new-session form reuses when the user points Project Path at an
/// existing linked worktree. Spawns a bare terminal (no agent
/// command) rooted at the worktree, tags the window with its
/// canonical project + `shared_worktree = false` so Archive / Delete
/// manage it as the real worktree it is, then drops the discovered
/// placeholder (the live window supersedes it).
export async function attachToWorktree(dk: DockUi, opts: {
  root: string;
  projectPath: string;
  label: string;
  branch?: string;
  discoveredId?: number;
  /**
   * Whether to hand keyboard focus to the new window (blur the dock) once
   * attached. `true` for the "dive in" gestures (Enter, Visit) — mirrors
   * the dock's live-session Enter, which blurs to the editor. `false`
   * (default) for the "activate / live-switch" gestures (arrow-nav, a
   * row click), which open the worktree as the active session but keep
   * the dock focused so you can keep navigating — mirrors the dock's
   * live-session arrow/click switch, which never blurs.
   */
  dive?: boolean;
}): Promise<void> {
  try {
    const result = await editor.createWindowWithTerminal({
      root: opts.root,
      label: opts.label,
      cwd: opts.root,
      // Always mint the workspace's capability token (see runLocalCreate).
      allowScript: FRESH_CLI_ALLOW_SCRIPT,
    });
    const id = result.windowId;
    editor.setWindowState("project_path", opts.projectPath, id);
    editor.setWindowState("shared_worktree", false, id);
    if (opts.discoveredId !== undefined) {
      dropSession(dk.sessions, opts.discoveredId);
      forgetDiscoveredId(dk.sessions, opts.root);
    }
    putSession(dk.sessions, id, {
      id,
      stableId: result.stableId || undefined,
      label: customNameFor(dk.dockStore, result.stableId || undefined, opts.root) ?? opts.label,
      hostLabel: opts.label,
      root: opts.root,
      projectPath: opts.projectPath,
      sharedWorktree: false,
      terminalId: result.terminalId,
      state: "idle",
      // Quiet, not unheard-from (`null` would show `?`): the shell's first
      // prompt arrives before this row exists, so it never stamps it.
      lastOutputAt: 0,
      createdAt: Date.now(),
      branch: opts.branch,
    });
    // The new window is now the active session. For a "dive in" gesture
    // (Enter / Visit) the dock is still focused, so its keys would be
    // swallowed and the new session's terminal couldn't receive input —
    // mirror the dock's live-session Enter path and blur it so the new
    // window gets the keyboard. The "activate / live-switch" gestures
    // (arrow-nav, row click) deliberately keep the dock focused, exactly
    // like switching to a live session does.
    if (opts.dive && dk.openPanel) {
      // A dive out of the dock keeps the search filter (see `dockDiveBlur`).
      dk.dockDiveBlur = true;
      dk.dockBlurred = true;
      editor.floatingPanelControl(dk.openPanel.id(), "blur", 0);
    } else if (dk.openPanel) {
      // Live-switch: keep the dock focused, but rebuild the list (the
      // `· on-disk` row's synthetic id is gone, replaced by the new live
      // window's) and move the highlight onto the now-active session so
      // the user stays put on the row they just opened.
      refreshOpenDialog(dk);
      syncDockSelectionToActive(dk);
    }
  } catch (e) {
    editor.setStatus(
      editor.t("status.attach_failed", {
        error: e instanceof Error ? e.message : String(e),
      }),
    );
  }
}

/// The open workspaces' window ids in dock row order. The dock's rows are
/// what `buildDockSpec` last laid out; with no dock up there are none, and the
/// model's first-seen order — the one the dock falls back to within a day —
/// stands in.
export function workspaceOrder(dk: DockUi): { windowId: number; name: string }[] {
  const fromDock = dk.openDialog
    ? dk.openDialog.dockKeys
      .filter((k) => k.startsWith(SESSION_NODE_PREFIX))
      .map((k) => Number(k.slice(SESSION_NODE_PREFIX.length)))
    : [];
  reconcileSessions(dk.sync);
  const rest = [...sessionIds(dk.sessions)].filter((id) => !fromDock.includes(id));
  return [...fromDock, ...rest].flatMap((id) => {
    const session = getSession(dk.sessions, id);
    return id > 0 && session ? [{ windowId: id, name: sessionShortName(dk.dockStore, session) }] : [];
  });
}

/// A workspace still being created has no durable identity and no worktree
/// yet — the dock offers it Retry / Dismiss and nothing else, so the verbs
/// that organise a *real* workspace refuse it here rather than writing a name
/// or a folder assignment against a placeholder key that is about to vanish.
// Guard the verbs that need somewhere durable to record their result.
//
// A workspace still being created keys its name and its folder off the
// durable `stableId` it was born with, so both survive the build and both
// are safe to set while it runs. A *windowless* placeholder (a remote
// create, whose window is born by the connect) has no such id yet — there
// is nothing to file the change against, so it is still refused.
export function rejectPending(s: AgentSession, verb: string): void {
  if (s.pending && !s.stableId) {
    throw new Error(`workspace is still being created and cannot be ${verb}`);
  }
}

/// Push folder-tree changes into an open dock. The tree's expansion set is
/// host-owned state seeded from the plugin's persisted set, so a folder
/// created or deleted behind the dock's back has to be re-seeded before the
/// re-render — the same two steps `submitCreateFolder` runs.
export function refreshDockTree(dk: DockUi): void {
  if (dk.openPanel) {
    dk.openPanel.setExpandedKeys("sessions", dockExpandedKeys(dk.external));
  }
  refreshOpenDialog(dk);
}

export function apiRenameWorkspace(dk: DockUi, target: string | number, name?: string): boolean {
  const s = resolveWorkspace(dk.sync, target);
  if (!s) return false;
  rejectPending(s, "renamed");
  // An omitted / empty name clears the manual rename, exactly as submitting
  // the dialog's emptied-out field does.
  renameWorkspace(dk.placeholders, s, typeof name === "string" ? name : "");
  refreshOpenDialog(dk);
  return true;
}

export function apiMoveWorkspace(
  dk: DockUi,
  target: string | number,
  folderId: string | null,
): boolean {
  const s = resolveWorkspace(dk.sync, target);
  if (!s) return false;
  rejectPending(s, "filed");
  // An unknown folder id throws rather than silently filing at the top
  // level: `assignSessionToFolder` would happily record it, and the row
  // would then read as unfiled because `folderOfSession` drops assignments
  // to folders that don't exist — a move that reports success and does
  // nothing is the worst of both.
  if (folderId !== null && !folderById(dk.dockStore, folderId)) {
    throw new Error(`no such folder: ${folderId}`);
  }
  assignSessionToFolder(dk.dockStore, s.id, folderId);
  refreshDockTree(dk);
  return true;
}

export function apiCreateFolder(dk: DockUi, name: string, parent?: string | null): string {
  const clean = trimmed(name);
  // The dialog falls back to "New Folder" on an empty submit because a human
  // who typed nothing meant "just make me one". A caller passing an empty
  // string meant something else — most likely a variable that didn't hold
  // what they thought — so it is an error rather than a silent default.
  if (!clean) throw new Error("folder name must not be empty");
  const parentId = parent ?? null;
  if (parentId !== null && !folderById(dk.dockStore, parentId)) {
    throw new Error(`no such folder: ${parentId}`);
  }
  const id = createFolder(dk.dockStore, clean, parentId);
  refreshDockTree(dk);
  return id;
}

export function apiRenameFolder(dk: DockUi, folderId: string, name: string): boolean {
  if (!folderById(dk.dockStore, folderId)) return false;
  const clean = trimmed(name);
  if (!clean) throw new Error("folder name must not be empty");
  renameFolder(dk.dockStore, folderId, clean);
  refreshOpenDialog(dk);
  return true;
}

export function apiDeleteFolder(dk: DockUi, folderId: string): boolean {
  if (!folderById(dk.dockStore, folderId)) return false;
  // `deleteFolder` reparents the subtree one level up, so nothing inside is
  // lost — same as the dock's "Delete Folder".
  deleteFolder(dk.dockStore, folderId);
  refreshDockTree(dk);
  return true;
}

export function apiSetDockView(dk: DockUi, view: "card" | "compact"): void {
  if (view !== "card" && view !== "compact") {
    throw new Error(`unknown dock view: ${view}`);
  }
  dk.dockView = view;
  // Pin it for the rest of the session, exactly as the toolbar's "view"
  // button does — the `default_view` setting only decides where the dock
  // *starts*, so without the override a later re-open would undo this.
  dk.dockViewOverride = view;
  refreshOpenDialog(dk);
}

export function apiSetDockFilter(
  dk: DockUi,
  // The shape of the public `DockFilterOptions`.
  options: { text?: string; project?: string | null; worktrees?: boolean; showEmpty?: boolean } = {},
  // Internal, and deliberately absent from the published signature: set when
  // the call comes from the filter box's own `change` event. The box already
  // holds the text and owns the caret, so the value must not be pushed back
  // (that would move the caret to the end and make mid-string editing jump).
  fromWidget?: { cursorByte?: number },
): void {
  // The row the user is looking at, so it can be kept highlighted across the
  // re-filter below. Captured before anything changes.
  const prevId = dk.openDialog?.filteredIds[dk.openDialog.selectedIndex];

  // Each control is written to its remembered module value *and* to the open
  // dialog's live state. The remembered value is what makes this work with
  // the dock closed: the next open seeds from it, so setting a filter ahead
  // of opening the dock does what a caller expects instead of nothing.
  if (typeof options.text === "string") {
    const value = options.text;
    if (dk.openDialog) {
      dk.openDialog.filter.value = value;
      dk.openDialog.filter.cursor = fromWidget?.cursorByte !== undefined ? hostCursor(fromWidget.cursorByte) : utf8Len(value);
      // The filter box is a controlled widget with its own buffer: updating
      // our state only changes what we filter *by*, so the typed text has to
      // be pushed back explicitly or the list and the box disagree. Not when
      // the box is where the value came from — see `fromWidget`.
      if (!fromWidget) dk.openPanel?.setValue("filter", value, utf8Len(value));
    }
  }
  if (options.project !== undefined) {
    const key = options.project ?? "";
    dk.lastDockProjectFilter = key === "" ? null : key;
    // `pickProject` re-filters, closes any open dropdown and re-renders; it
    // is a no-op with the dialog closed, which the remembered value covers.
    if (dk.openDialog) pickProject(dk, key);
  }
  if (typeof options.worktrees === "boolean") {
    dk.lastShowWorktrees = options.worktrees;
    if (dk.openDialog) dk.openDialog.showWorktrees = options.worktrees;
  }
  if (typeof options.showEmpty === "boolean") {
    // The stored flag is the inverse of the user-facing checkbox.
    dk.lastHideTrivial = !options.showEmpty;
    if (dk.openDialog) dk.openDialog.hideTrivial = !options.showEmpty;
  }

  if (dk.openDialog) {
    dk.openDialog.filteredIds = filterSessions(dk, dk.openDialog.filter.value);
    // Keep the highlight on the same row when it survived the narrowing.
    const nextIdx = prevId !== undefined ? dk.openDialog.filteredIds.indexOf(prevId) : -1;
    dk.openDialog.selectedIndex = nextIdx >= 0 ? nextIdx : 0;
  }
  // A search force-opens every folder so matches aren't buried, and restores
  // the user's expansion set when it clears — `refreshOpenDialog` runs that
  // reconciliation (`applyDockExpansion`) after it rebuilds the tree.
  refreshOpenDialog(dk);
  // Turning "all worktrees" ON re-scans *now* so the rows reflect every
  // project's on-disk worktrees at this moment — not just whatever the single
  // scan at dialog-open time happened to catch. Discovery walks every known
  // project (each open/persisted session's repo, plus the cwd repo), so a
  // fresh scan here is what makes the toggle show worktrees across all
  // projects rather than a stale subset. Async; `refreshDiscoveredWorktrees`
  // re-renders the dialog when the scan lands.
  if (options.worktrees === true) void refreshDiscoveredWorktrees(dk.sync);
}

// Enter on the dock's session tree — the "dive in" gesture for a session,
// or expand/collapse for a folder. A session row is already the active
// window via the arrow/click live-switch (a discovered worktree was opened
// on navigation too), so Enter just hands keyboard focus to the editor. If
// the row is still discovered here (Enter pressed before the debounced
// switch landed) attach it now, diving in to match the live path below.
export function dockActivate(dk: DockUi): void {
  if (!dk.openPanel || !dk.openDialog) return;
  const node = dockSelectedNode(dk);
  // Choosing a folder: Enter on one picks it; nothing else is a target.
  if (dk.movePick) {
    if (node?.kind === "folder" && !isSyntheticFolder(node.folderId)) applyMovePick(dk, node.folderId);
    return;
  }
  if (node && node.kind === "folder") {
    toggleDockFolderExpansion(dk, folderNodeKey(node.folderId));
    return;
  }
  if (node && node.kind === "live") {
    activateLiveRow(dk, node.liveKey);
    return;
  }
  const id = dockSelectedSessionId(dk);
  const sel = typeof id === "number" ? getSession(dk.sessions, id) : undefined;
  const act = rowActivation(sel);
  if (act.kind === "inert") return;
  if (act.kind === "attach") {
    const w = act.session;
    void attachToWorktree(dk, {
      root: w.root,
      projectPath: w.projectPath ?? w.root,
      label: w.label,
      branch: w.branch,
      discoveredId: w.id,
      dive: true,
    });
    return;
  }
  // Enter is the deliberate dive: if the highlighted session isn't the
  // active window yet — a disconnected remote that `scheduleDockSwitch`
  // intentionally did NOT auto-connect on arrow-nav — commit the switch
  // now. For a dormant remote this lands in its "Connecting…" shell (the
  // #2570 dive path); for a live/local row it's the switch arrow-nav would
  // otherwise have made before the debounce landed.
  if (act.windowId !== editor.activeWindow()) {
    editor.setActiveWindow(act.windowId);
  }
  // Same as the row click: the filter that surfaced this row is kept
  // across the dive (see `dockDiveBlur`).
  dk.dockDiveBlur = true;
  dk.dockBlurred = true;
  editor.floatingPanelControl(dk.openPanel.id(), "blur", 0);
  return;
}

// The dock's keymap. The focused control answers a key first — the tree
// moves, opens folders and fires `activate` on Enter (see the `sessions`
// activate below), a menu list walks and accepts, the filter types, a
// button runs — and these commands get what it leaves.
export const DOCK_MODE_BINDINGS: string[][] = [
  ["/", "orchestrator_dock_filter"],
  ["Escape", "orchestrator_dock_escape"],
  ["Enter", "orchestrator_dock_enter"],
  ["F2", "orchestrator_dock_context"],
  ["Menu", "orchestrator_dock_context"],
  ["M-t", "orchestrator_dock_toggle_worktrees"],
  ["M-i", "orchestrator_dock_toggle_trivial"],
  ["M-p", "orchestrator_dock_toggle_scope"],
  ["M-n", "orchestrator_dock_new"],
];

// Whichever dropdown is open, if one is.
export function dockOpenMenu(dk: DockUi): "project" | "menu" | null {
  if (!dk.openDialog) return null;
  if (dk.openDialog.dockMenu) return "menu";
  if (dk.openDialog.projectMenuOpen) return "project";
  return null;
}

export function dockOnSessions(dk: DockUi): boolean {
  const focus = dockFocusKey(dk);
  return focus === "sessions" || focus === "";
}

// Move the dock's focus to `key`. The host applies it; `focusKey()` reads
// it back at once (the write goes through).
export function focusDockControl(dk: DockUi, key: string): void {
  if (!dk.openPanel) return;
  dk.openPanel.setFocusKey(key);
}

export function openDockSearch(dk: DockUi): void {
  if (!dk.openDialog || !dk.openPanel) return;
  dk.openDialog.searchOpen = true;
  // The field has to exist in the spec before it can take focus.
  dk.openPanel.update(buildDockSpec(dk));
  focusDockControl(dk, "filter");
}

// Leave the search: an empty field closes the row; a needle stays applied
// (the row stays with it) and the keyboard goes back to the list.
export function leaveDockSearch(dk: DockUi): void {
  if (!dk.openDialog || !dk.openPanel) return;
  if (dk.openDialog.filter.value === "") {
    dk.openDialog.searchOpen = false;
    dk.openPanel.update(buildDockSpec(dk));
  }
  focusDockControl(dk, "sessions");
}

// The "New Folder" dialog: Enter in the name field submits (a button or
// the checkbox answers its own Enter first); Ctrl+Enter submits from
// anywhere. Everything else is the controls' and the host's ring.
export const FOLDER_DIALOG_MODE_BINDINGS: string[][] = [
  ["Enter", "orchestrator_folder_submit"],
  ["C-Enter", "orchestrator_folder_submit", "shortcut"],
];

// The dock's modes, keys and commands; call once at startup.
export function registerDock(dk: DockUi): void {
  registerHandler("orchestrator_worktree_refresh_tick", () => {
    if (!dk.openPanel || !dk.openDialog?.showWorktrees) return;
    void refreshDiscoveredWorktrees(dk.sync);
  });
  registerHandler("orchestrator_dock_toggle", () => toggleDock(dk));
  editor.defineMode(DOCK_MODE, DOCK_MODE_BINDINGS, false, false);
  // `/` — to the filter, from anywhere in the dock.
  registerHandler("orchestrator_dock_filter", () => {
    openDockSearch(dk);
  });
  // Esc — closes an open dropdown; otherwise returns from the filter to the
  // session list; otherwise leaves the dock, which stays visible.
  registerHandler("orchestrator_dock_escape", () => {
    if (!dk.openPanel) return;
    if (dk.movePick) return endMovePick(dk);
    const menu = dockOpenMenu(dk);
    if (menu === "menu") return closeDockMenu(dk);
    if (menu === "project") return closeProjectMenu(dk);
    if (dockFocusKey(dk) === "filter") return leaveDockSearch(dk);
    editor.floatingPanelControl(dk.openPanel.id(), "blur", 0);
  });
  // Enter no control used: the filter's. The filter is a search, not a form
  // field to submit, so Enter returns to the list. (An open menu list, the
  // tree and the buttons take their own Enter.)
  registerHandler("orchestrator_dock_enter", () => {
    if (!dk.openPanel) return;
    if (dockFocusKey(dk) === "filter") focusDockControl(dk, "sessions");
  });
  // F2 / the Menu key on the tree — the highlighted node's context menu, the
  // same one a right-click anchors at the pointer.
  registerHandler("orchestrator_dock_context", () => {
    if (dk.openPanel && dockOnSessions(dk)) openDockContextMenuFromKeyboard(dk);
  });
  registerHandler("orchestrator_dock_toggle_worktrees", () => {
    if (dk.openPanel) toggleShowWorktrees(dk);
  });
  registerHandler("orchestrator_dock_toggle_trivial", () => {
    if (dk.openPanel) toggleHideTrivial(dk);
  });
  // Alt+P opens/closes the project dropdown. Opening hands the keyboard to
  // the menu; closing returns it to the session list.
  registerHandler("orchestrator_dock_toggle_scope", () => {
    if (!dk.openPanel || !dk.openDialog) return;
    if (dk.openDialog.projectMenuOpen) closeProjectMenu(dk);
    else openProjectMenu(dk);
  });
  // Alt+N — the new-session form. It is a centered modal in a separate slot,
  // so the dock stays visible.
  registerHandler("orchestrator_dock_new", () => {
    if (!dk.openPanel) return;
    dk.dockBlurred = true;
    openForm(dk.workspaceForm);
  });
  editor.defineMode(CREATE_FOLDER_MODE, FOLDER_DIALOG_MODE_BINDINGS, true, true);
  registerHandler("orchestrator_folder_submit", () => {
    if (!dk.createFolderDialog) return;
    submitCreateFolder(dk);
  });
}

// "New Folder" dialog: name field, organize checkbox, Cancel / Create.
export function routeCreateFolderEvent(dk: DockUi, e: WidgetEvt): boolean {
  if (!(dk.createFolderPanel && dk.createFolderDialog && e.panel_id === dk.createFolderPanel.id())) return false;
  const d = dk.createFolderDialog;
  if (e.event_type === "cancel") {
    // Esc / click-outside: the host already unmounted the panel (and
    // gave the keyboard back to what opened it), so drop our handle.
    dk.createFolderPanel = null;
    dk.createFolderDialog = null;
    return true;
  }
  if (e.event_type === "change" && e.widget_key === "folder-name") {
    const payload = (e.payload ?? {}) as Record<string, unknown>;
    if (typeof payload.value === "string") d.name.value = payload.value;
    if (typeof payload.cursorByte === "number") d.name.cursor = hostCursor(payload.cursorByte);
    return true;
  }
  if (e.event_type === "toggle" && e.widget_key === "folder-organize") {
    const checked = (e.payload as { checked?: unknown })?.checked;
    d.organizeCurrent = typeof checked === "boolean" ? checked : !d.organizeCurrent;
    dk.createFolderPanel.update(buildCreateFolderSpec(dk));
    return true;
  }
  if (e.event_type === "activate" && e.widget_key === "folder-cancel") {
    closeCreateFolderDialog(dk);
    return true;
  }
  if (e.event_type === "activate" && e.widget_key === "folder-create") {
    submitCreateFolder(dk);
    return true;
  }
  return true;
  return true;
}

// "Run Agent…" dialog: agent picker, target picker, Auto toggle,
// Start-prompt field, Cancel / Run.
// Dock session context menu (right-click): Visit / Archive / Delete.
// The dock's Menu panel.
export function routeMainMenuEvent(dk: DockUi, e: WidgetEvt): boolean {
  if (!(dk.mainMenuPanel && e.panel_id === dk.mainMenuPanel.id())) return false;
  if (e.event_type === "cancel") {
    // Esc or a press outside: the host unmounted it already. A press on
    // the Menu button is spent on the dismissal, so it cannot reopen it.
    dk.mainMenuPanel = null;
    closeMainMenu(dk);
    return true;
  }
  // The project dropdown: a `change` is an accepted value (the list's
  // highlight moves fire nothing), so the filter moves on it.
  if (e.event_type === "change" && e.widget_key === MAIN_MENU_PROJECT_KEY) {
    const index = Number(((e.payload ?? {}) as Record<string, unknown>).index ?? 0);
    applyProjectFilter(dk, projectMenuKeys(dk)[index] ?? "");
    return true;
  }
  if (e.event_type === "activate" && typeof e.widget_key === "string" && e.widget_key.startsWith(MAIN_MENU_PREFIX)) {
    runDockMenuOption(dk, e.widget_key.slice(MAIN_MENU_PREFIX.length));
  }
  return true;
  return true;
}

export function routeDockMenuEvent(dk: DockUi, e: WidgetEvt): boolean {
  if (!(dk.dockMenuPanel && dk.dockMenuState && e.panel_id === dk.dockMenuPanel.id())) return false;
  const target = dk.dockMenuState.target;
  if (e.event_type === "cancel") {
    // Esc or a click outside dismissed the popup — the host already
    // unmounted the panel and gave the keyboard back to what opened it,
    // so just drop our handle (don't unmount it again).
    dk.dockMenuPanel = null;
    dk.dockMenuState = null;
    return true;
  }
  // The confirm pane's "also remove the worktree" checkbox. Handled before
  // the `activate` narrowing below, because a toggle is its own event type.
  if (e.event_type === "toggle" && e.widget_key === "confirm-worktree") {
    const payload = (e.payload ?? {}) as Record<string, unknown>;
    setRemoveWorktree(dk.lifecycle, typeof payload.checked === "boolean" ? payload.checked : !removeWorktreeChecked(dk.lifecycle));
    // The consequence list above the checkbox says what it will do, so it
    // has to be rebuilt with it.
    renderDockMenu(dk);
    return true;
  }
  if (e.event_type === "activate") {
    if (target.kind === "folder" && isExternalFolder(target.id)) {
      if (e.widget_key === "ctx-external-refresh") {
        closeDockContextMenu(dk);
        refreshDockSources(dk);
      }
      return true;
    }
    if (target.kind === "live") {
      if (e.widget_key === "ctx-live-open") {
        closeDockContextMenu(dk);
        void openLiveSession(dk, target.key, { dive: true });
      } else if (e.widget_key === "ctx-live-move") {
        closeDockContextMenu(dk);
        startMovePick(dk, { kind: "live", key: target.key, name: liveByKey(dk.external, target.key)?.title ?? target.key });
      } else if (e.widget_key === "ctx-live-goto") {
        closeDockContextMenu(dk);
        const s = liveByKey(dk.external, target.key);
        const w = s ? teleportedWorkspace(dk.external, s) : undefined;
        if (w) {
          if (w.id !== editor.activeWindow()) editor.setActiveWindow(w.id);
          if (dk.openPanel) {
            dk.dockDiveBlur = true;
            dk.dockBlurred = true;
            editor.floatingPanelControl(dk.openPanel.id(), "blur", 0);
          }
        }
      } else if (e.widget_key === "ctx-live-teleport") {
        closeDockContextMenu(dk);
        teleportLiveSession(dk, target.key);
      } else if (e.widget_key === "ctx-live-browser") {
        closeDockContextMenu(dk);
        const s = liveByKey(dk.external, target.key);
        if (s?.url) openLiveOutside(s, s.url);
      } else if (e.widget_key === "ctx-live-desktop") {
        closeDockContextMenu(dk);
        const s = liveByKey(dk.external, target.key);
        const link = s ? desktopLink(s) : null;
        if (s && link) openLiveOutside(s, link);
      }
      return true;
    }
    // Folder organise actions.
    if (target.kind === "folder") {
      if (e.widget_key === "ctx-rename") {
        // Same centered dialog UX as "New Folder" (was: a bottom
        // minibuffer prompt, inconsistent and label/value ran
        // together). The host blurs the dock as the dialog mounts.
        closeDockContextMenu(dk);
        openRenameFolderDialog(dk, target.id);
        return true;
      }
      if (e.widget_key === "ctx-new-subfolder") {
        closeDockContextMenu(dk);
        openCreateFolderDialog(dk, target.id);
        return true;
      }
      if (e.widget_key === "ctx-delete-folder") {
        apiDeleteFolder(dk, target.id);
        closeDockContextMenu(dk);
        return true;
      }
      if (e.widget_key === "ctx-refresh") {
        closeDockContextMenu(dk);
        refreshDockSources(dk);
        return true;
      }
      return true;
    }
    const id = target.id;
    if (e.widget_key === "ctx-refresh") {
      closeDockContextMenu(dk);
      refreshDockSources(dk);
      return true;
    }
    if (e.widget_key === "ctx-retry") {
      closeDockContextMenu(dk);
      retryPending(dk.creator, id);
      return true;
    }
    if (e.widget_key === "ctx-dismiss") {
      closeDockContextMenu(dk);
      dismissPending(dk.creator, id);
      return true;
    }
    if (e.widget_key === "ctx-visit") {
      // Visit dives into the editor — no dock refocus.
      closeDockContextMenu(dk);
      dockMenuVisit(dk, id);
      return true;
    }
    if (e.widget_key === "ctx-rename-session") {
      // Same centered dialog as folder rename; the host blurs the dock as it mounts.
      closeDockContextMenu(dk);
      openRenameWorkspaceDialog(dk, id);
      return true;
    }
    if (e.widget_key === "ctx-pin") {
      closeDockContextMenu(dk);
      const s = getSession(dk.sessions, id);
      if (s) setPinned(dk.dockStore, s, !isPinned(dk.dockStore, s));
      if (dk.openPanel) refreshOpenDialog(dk);
      return true;
    }
    if (e.widget_key === "ctx-move") {
      // The dock asks for the target: the user clicks a folder.
      closeDockContextMenu(dk);
      startMovePick(dk, { kind: "session", id, name: getSession(dk.sessions, id)?.label ?? String(id) });
      return true;
    }
    if (e.widget_key === "ctx-stop" && actionEligible(dk.lifecycle, "stop", id)) {
      dockMenuEnterConfirm(dk, "stop");
      return true;
    }
    if (e.widget_key === "ctx-archive" && actionEligible(dk.lifecycle, "archive", id)) {
      dockMenuEnterConfirm(dk, "archive");
      return true;
    }
    if (e.widget_key === "ctx-delete" && actionEligible(dk.lifecycle, "delete", id)) {
      dockMenuEnterConfirm(dk, "delete");
      return true;
    }
    if (e.widget_key === "confirm-cancel") {
      // Back to the anchored menu (not all the way out) so a mis-click
      // on a destructive action is one click from recoverable.
      dk.dockMenuState = {
        target,
        anchorCol: dk.dockMenuState.anchorCol,
        anchorRow: dk.dockMenuState.anchorRow,
        stage: "menu",
      };
      mountDockMenu(dk);
      return true;
    }
    if (e.widget_key === "confirm-stop" || e.widget_key === "confirm-archive" || e.widget_key === "confirm-delete") {
      const action: LifecycleAction = e.widget_key === "confirm-stop"
        ? "stop"
        : e.widget_key === "confirm-archive" ? "archive" : "delete";
      closeDockContextMenu(dk);
      void runConfirmedAction(dk.lifecycle, dk.dock, action, [id]);
      return true;
    }
  }
  return true;
  return true;
}

// The dock
export function routeDockEvent(dk: DockUi, e: WidgetEvt): boolean {
  if (!(dk.openPanel && dk.openDialog && e.panel_id === dk.openPanel.id())) return false;
  if (e.event_type === "blur") {
    // Host fired this because focus left the dock (Enter/Esc dive or
    // leave, editor click, or an unhandled chord like Ctrl+P). The
    // dock stays visible; the host stops routing keys to it.
    {
      const wasDive = dk.dockDiveBlur;
      dk.dockDiveBlur = false;
      dk.dockBlurred = true;
      dk.dockBlurredPassingKey =
        (e.payload as { passed_on?: boolean } | undefined)?.passed_on === true;
      // Leaving the dock abandons a move-to-folder pick.
      dk.movePick = null;
      // Leaving the dock also closes its dropdowns so they don't
      // linger over the blurred dock. `dockMenu` covers the "New
      // Task… ▾" and "Move to Folder…" overlays: they are menus, and
      // clicking away from a menu dismisses it.
      dk.openDialog.projectMenuOpen = false;
      // The Menu is a panel of its own that takes the keyboard, so the
      // dock blurs when it opens; it stays up.
      if (!dk.mainMenuPanel) dk.openDialog.dockMenu = null;
      // The search row goes with them — unless a needle keeps it (a
      // dive keeps the filter, see below), which the render decides.
      dk.openDialog.searchOpen = false;
      // Leaving the dock resets the filter so re-entering always
      // shows the full session list. A stale filter (e.g. an old
      // "/gamma") otherwise silently hides sessions on the next
      // focus, with only the filter box as a clue — and there is no
      // one-key clear from the list. (See F5.)
      //
      // A *dive* is the exception: clicking a row (or Enter on it) is
      // acting on the filtered list, not abandoning it, so the needle
      // stays put and the next workspace can be picked out of the same
      // search without retyping it. Esc/editor-click still clear, so
      // the one-key escape from a stale filter is unchanged.
      if (!wasDive && dk.openDialog.filter.value !== "") {
        // Clearing goes through the shared path, which also pushes the
        // empty value back into the (controlled) text box — without that
        // the list would show every session while the box still read
        // "gamma".
        apiSetDockFilter(dk, { text: "" });
        // Then override the highlight: leaving the dock lands on the
        // *active* session, not on whatever row the abandoned search had
        // highlighted.
        const activeIdx = dk.openDialog.filteredIds.indexOf(editor.activeWindow());
        dk.openDialog.selectedIndex = activeIdx >= 0 ? activeIdx : 0;
        refreshOpenDialog(dk);
      } else {
        // Re-render so the keyboard hints drop off the blurred dock.
        dk.openPanel?.update(buildDockSpec(dk));
      }
    }
    return true;
  }
  if (e.event_type === "focus") {
    // Focus (re-)entered the dock — a mouse click on a row/filter, a
    // host-driven focus move, or the symmetric refocus_floating_panel
    // notification fired by the host's un-dive mouse handler. Mark the
    // dock active.
    {
      // A dropdown is a menu: focus leaving its list (Tab, a click
      // elsewhere) dismisses it, the way any menu goes away when you
      // act elsewhere. The host's re-focus — the dock getting the
      // keyboard back as a dialog over it closes — is not focus leaving
      // anything, and leaves it open.
      const refocus = (e.payload as { previous?: string } | undefined)?.previous === "(re-focus)";
      if (
        dk.openDialog.projectMenuOpen && e.widget_key !== PROJECT_MENU_KEY && !refocus
      ) {
        dk.openDialog.projectMenuOpen = false;
        dk.openPanel?.update(buildDockSpec(dk));
      }
      // A dive that never produced a `blur` (already blurred, say)
      // must not leave the flag armed for the next, unrelated one.
      dk.dockDiveBlur = false;
      const wasBlurred = dk.dockBlurred;
      dk.dockBlurred = false;
      dk.dockBlurredPassingKey = false;
      // Re-render so the keyboard hints reappear now the dock holds
      // focus again.
      if (wasBlurred) dk.openPanel?.update(buildDockSpec(dk));
    }
    return true;
  }
  if (e.event_type === "change" && e.widget_key === "filter") {
    const payload = (e.payload ?? {}) as Record<string, unknown>;
    const value = payload.value;
    const cursor = payload.cursorByte;
    if (typeof value !== "string") return true;
    // Same path a script's `setDockFilter({ text })` takes: it re-filters,
    // preserves the highlighted session where it survives, re-renders and
    // reconciles the tree's expansion. `fromWidget` keeps the caret where
    // the user put it instead of snapping it to the end.
    apiSetDockFilter(
      dk,
      { text: value },
      { cursorByte: typeof cursor === "number" ? cursor : undefined },
    );
    return true;
  }
  // A row being dragged with the mouse: where it is, for the dock to show
  // what it lifted and where it would land; and the drag's end.
  if ((e.event_type === "drag" || e.event_type === "dragend") && e.widget_key === "sessions") {
    const payload = (e.payload ?? {}) as Record<string, unknown>;
    dk.dockDrag = e.event_type === "drag" && typeof payload.key === "string"
      ? { key: payload.key, target: typeof payload.target === "string" ? payload.target : null }
      : null;
    syncDockMovePreview(dk);
    if (dk.openPanel) dk.openPanel.update(buildDockSpec(dk));
    return true;
  }
  // A row dragged onto another with the mouse (`draggable` rows): filed
  // where the row it landed on is.
  if (e.event_type === "drop" && e.widget_key === "sessions") {
    // The drop is the drag's end as far as drawing goes: the frame that
    // shows the row filed must not show it lifted, and `dragend` is a
    // separate event a frame can be painted before.
    dk.dockDrag = null;
    const payload = (e.payload ?? {}) as Record<string, unknown>;
    if (typeof payload.key === "string" && typeof payload.target === "string") {
      commitDockDrop(dk, payload.key, payload.target);
    }
    return true;
  }
  // The drop's preview has played out: file the row now.
  if (e.event_type === "movepreviewend" && e.widget_key === "sessions") {
    const payload = (e.payload ?? {}) as Record<string, unknown>;
    if (typeof payload.key !== "string") return true;
    const toKey = dk.committedDockDrops.get(payload.key);
    if (dk.pendingDockDrop?.committed && dk.pendingDockDrop.fromKey === payload.key) dk.pendingDockDrop = null;
    if (toKey === undefined) return true;
    dk.committedDockDrops.delete(payload.key);
    dropOnDockRow(dk, payload.key, toKey);
    return true;
  }
  // The `⋯` a hovered row shows (see `withRowMenuOnHover`) → that row's
  // menu, anchored at the row the way the keyboard's is.
  if (e.event_type === "action" && e.widget_key === "sessions") {
    // Choosing a folder to move into: a row's menu is not a target.
    if (dk.movePick) return true;
    const payload = (e.payload ?? {}) as Record<string, unknown>;
    const key = typeof payload.key === "string" ? payload.key : null;
    if (dk.openDialog && key && dk.openDialog.dockKeys.includes(key)) {
      dk.openDialog.dockSelKey = key;
      openDockContextMenuFromKeyboard(dk);
    }
    return true;
  }
  // Right-click on a tree node → open its context menu. Only the dock
  // wires this up (the host fires `context` for right-clicks in the dock
  // column). For the tree
  // the node key rides in `payload.key`/`widget_key`; `payload.index` is
  // the flat node index into `dockNodes`.
  if (
    e.event_type === "context" &&
    (e.widget_key === "sessions" ||
      ((e.payload ?? {}) as Record<string, unknown>).list_key === "sessions")
  ) {
    const payload = (e.payload ?? {}) as Record<string, unknown>;
    const idx = payload.index;
    const col = typeof payload.col === "number" ? payload.col : 0;
    const row = typeof payload.row === "number" ? payload.row : 0;
    // One row below the pointer, as a click's menu opens, so the row it
    // is for stays in sight above it.
    if (typeof idx === "number") openDockContextMenu(dk, idx, col, row + 1);
    return true;
  }
  // List selection. Keyboard nav fires this with `widget_key`
  // "sessions" (the list's own key); a mouse click on a row fires it
  // with `widget_key` set to the clicked item's key, carrying the
  // list key in `payload.list_key` instead — accept both so clicking a
  // row selects it (highlight + preview) just like arrowing to it.
  if (
    e.event_type === "select" &&
    (e.widget_key === "sessions" ||
      ((e.payload ?? {}) as Record<string, unknown>).list_key === "sessions")
  ) {
    const payload = (e.payload ?? {}) as Record<string, unknown>;
    const idx = payload.index;
    if (typeof idx === "number") {
      {
        // The dock is a tree. Track the highlighted node by key. A
        // *folder* row only moves the highlight (and a click toggles
        // its expansion — the disclosure column does that too). A
        // *session* row live-switches the active window: arrowing
        // wipes down/up and keeps focus on the dock so you can keep
        // arrowing; a *click* is a deliberate "open this" gesture that
        // also dives (hands keyboard focus to the window). A discovered
        // on-disk worktree has no window, so both paths attach a fresh
        // session instead.
        // Reaching the tree at all means the pointer (or the arrow
        // keys) landed outside any open dropdown — the overlay is
        // opaque to clicks over its own rows — so dismiss it, the way
        // any menu goes away when you act elsewhere.
        dk.openDialog.dockMenu = null;
        const key = typeof payload.key === "string"
          ? payload.key
          : (dk.openDialog.dockKeys[idx] ?? null);
        const prevKey = dk.openDialog.dockSelKey;
        const prevIdx = prevKey ? dk.openDialog.dockKeys.indexOf(prevKey) : -1;
        dk.openDialog.dockSelKey = key;
        dk.openPanel.update(buildDockSpec(dk));
        dk.openPanel.setSelectedIndex("sessions", idx);
        const node = key
          ? dk.openDialog.dockNodes[dk.openDialog.dockKeys.indexOf(key)] ?? null
          : null;
        // Choosing a folder: a click on one picks it; a click anywhere
        // else in the tree only moves the highlight.
        if (dk.movePick) {
          if (payload.via === "click" && node?.kind === "folder" && !isSyntheticFolder(node.folderId)) {
            applyMovePick(dk, node.folderId);
          }
          return true;
        }
        if (node && node.kind === "folder") {
          if (payload.via === "click") toggleDockFolderExpansion(dk, key!);
          return true;
        }
        // An external session row is not a window: arrowing onto it only moves
        // the highlight (opening one creates a workspace, which must not
        // happen by scrolling past it); a click opens it.
        if (node && node.kind === "live") {
          dk.dockSwitchToken++;
          if (payload.via === "click") {
            activateLiveRow(
              dk,
              node.liveKey,
              typeof payload.col === "number" && typeof payload.row === "number"
                ? { index: dk.openDialog.dockKeys.indexOf(key!), col: payload.col, row: payload.row }
                : undefined,
            );
          }
          return true;
        }
        const fromEdge = idx > prevIdx ? "bottom" : idx < prevIdx ? "top" : null;
        if (payload.via === "click") diveDockSelectionFromClick(dk, fromEdge);
        else scheduleDockSwitch(dk, fromEdge);
        return true;
      }
    }
    return true;
  }
  // The dock's session tree: Enter dives into the row (or opens and
  // closes a folder). Space is inert on it, and the tree says when Space
  // was the key.
  if (e.event_type === "activate" && e.widget_key === "sessions") {
    if (((e.payload ?? {}) as Record<string, unknown>).via !== "space") dockActivate(dk);
    return true;
  }
  // The move-to-folder pick's banner buttons.
  if (e.event_type === "activate" && dk.movePick) {
    if (e.widget_key === "pick-root") { applyMovePick(dk, null); return true; }
    if (e.widget_key === "pick-new") { movePickNew(dk); return true; }
    if (e.widget_key === "pick-cancel") { endMovePick(dk); return true; }
  }
  if (e.event_type === "activate" && e.widget_key === "new-session") {
    {
      // `+ New` goes straight to the dialog — a centered modal in its
      // own slot, so the dock stays visible behind it.
      //
      // **Repaint the dock here, before the modal is mounted.** The press
      // that activated this button moved the panel's focus onto it, and a
      // tree that loses focus drops its highlight (the host clears it, so
      // a focus ring and a highlighted row are never up at once). The dock
      // is about to be the inert background, where the rule is the
      // opposite — `buildDockSpec` pins the highlight to the active
      // workspace on every blurred paint — and the paint that re-asserts
      // it would otherwise be the one the host's own `blur` notification
      // triggers, which lands a few hundred ms later, with the modal
      // already up. The dock must not change under a modal, so it settles
      // now: `refreshOpenDialog` pushes the spec *and* re-pins the
      // highlight (the tree's `selectedIndex` is a seed, not a setter).
      dk.dockBlurred = true;
      refreshOpenDialog(dk);
      openForm(dk.workspaceForm);
      return true;
    }
  }
  if (e.event_type === "activate" && e.widget_key === "dock-close") {
    closeOpenDialog(dk);
    rememberDockOpen(dk, false);
    return true;
  }
  if (e.event_type === "activate" && e.widget_key === "search-toggle") {
    openDockSearch(dk);
    return true;
  }
  // A press outside an open dock menu: close it (the press itself goes
  // on to whatever it was aimed at).
  if (e.event_type === "dismiss") {
    if (e.widget_key === DOCK_PROJECT_OVERLAY_KEY && dk.openDialog.projectMenuOpen) {
      closeProjectMenu(dk);
    }
    return true;
  }
  if (e.event_type === "activate" && e.widget_key === "dock-menu") {
    if (dk.openDialog.dockMenu?.kind === "main") closeDockMenu(dk);
    else openMainMenu(dk);
    return true;
  }
  // Host-owned tree expansion changed (a disclosure click or →/← on a
  // folder): mirror it into the persisted expansion set so it survives
  // re-renders and restarts.
  if (e.event_type === "expand" && e.widget_key === "sessions") {
    const payload = (e.payload ?? {}) as Record<string, unknown>;
    const key = payload.key;
    const expanded = payload.expanded;
    if (typeof key === "string" && key.startsWith(FOLDER_NODE_PREFIX)) {
      setFolderKeyExpanded(dk.external, key, expanded === true);
      // A fold changes how many rows the tree occupies; re-render so
      // the blank padding between the tree and the bottom hint bar
      // re-balances and the hints stay pinned to the dock's bottom.
      if (dk.openPanel) dk.openPanel.update(buildDockSpec(dk));
      // While a search holds every folder open the host's flip is undone
      // here; otherwise this re-pushes the set the host already has.
      if (dk.openPanel) applyDockExpansion(dk);
    }
    return true;
  }
  // The project dropdown list, the same way.
  if (isListEvent(e, PROJECT_MENU_KEY)) {
    const payload = (e.payload ?? {}) as Record<string, unknown>;
    const idx = typeof payload.index === "number" ? payload.index : -1;
    if (e.event_type === "select" && idx >= 0) {
      projectMenuSelected(dk, idx, payload.via === "click");
    } else if (e.event_type === "activate") {
      acceptProjectMenu(dk, idx >= 0 ? idx : undefined);
    }
    return true;
  }
  return true;
  return true;
}

// The user typed into a workspace (throttled by the host): it is now the
// most recent, and By date may have to move it up to Today.
export function onWindowInteraction(dk: DockUi, args: HookEventMap["window_interaction"]): void {
  const s = getSession(dk.sessions, args.window_id);
  if (!s) return;
  const before = dateBucketOf(lastInteractionMs(dk.dockStore, s));
  recordInteraction(dk.dockStore, s.stableId, ownRootKey(dk.dockStore, s));
  if (dk.openPanel && dockGroupBy() === "date" && before !== "today") refreshOpenDialog(dk);
}

// A Settings-UI edit to `always` / `never` is an instruction too, so it opens
// or closes the dock now rather than at the next start. `auto` asks for
// nothing now.
//
// Guarded on a change to *this* setting, not on the dock's state:
// `config_changed` fires for every config save, and the dock is legitimately
// closed at moments nobody asked for it to open (the plugin's own close
// around a dive). The plugin's own `saveSetting` does not fire this hook, and
// `rememberDockOpen` has already moved `lastDockMode`, so a later save does
// not replay it.
//
// The hook does not say which keys changed, so a value that reached the file
// another way (a hand edit, another Fresh process) is adopted at the next
// Settings save or config reload. That is still the user's latest
// instruction, so acting on it then is the rule, not a leak.
export function onConfigChanged(dk: DockUi): void {
  // A Settings edit to the re-scan period takes effect now.
  syncWorktreeRefreshTimer(dk.sync);
  const mode = configuredDockMode();
  if (mode === dk.lastDockMode) return;
  dk.lastDockMode = mode;
  // `editor.dockOpen()` is the host's "a dock is mounted".
  if (mode === "always" && !editor.dockOpen()) {
    if (!dk.openPanel) showDockUnfocused(dk);
  } else if (mode === "never" && editor.dockOpen()) {
    if (dk.openPanel) closeOpenDialog(dk);
  }
}

export function onActiveWindowChanged(dk: DockUi): void {
  const s = getSession(dk.sessions, editor.activeWindow());
  if (s) {
    s.activatedAt = Date.now();
    // Looking at the window is "seeing" its work: a `done` row goes back
    // to idle the moment the user switches in.
    s.workedSinceSeen = false;
    // Switching into a workspace counts as activity for the dock's recency
    // order (persisted at day granularity).
    markSessionActiveToday(dk.dockStore, s);
  }
  sweepAttention(dk.attention);
  refreshOpenDialog(dk);
  // A passive (blurred) dock mirrors the active window, so keep its
  // highlighted row in sync when focus moves to another window from
  // outside the dock. While the dock holds focus the user drives ↑/↓
  // selection (and the debounced live-switch already aligns the two), so
  // re-selecting here would fight the scroll — hence the blurred guard.
  if (dk.dockBlurred) syncDockSelectionToActive(dk);
}

// Re-flow the dock on terminal resize: `buildDockSpec` refits
// `listVisibleRows` to the new height. The host re-renders the panel
// against the new screen width itself (see `Editor::resize` in
// `lifecycle.rs`).
export function onResize(dk: DockUi): void {
  noteLayoutChange(dk.activity);
  if (dk.openDialog && dk.openPanel) {
    // The host re-fits the dock column itself; buildDockSpec refits
    // `listVisibleRows` + content width on the refresh.
    refreshOpenDialog(dk);
  }
  // A panel that was measured at mount holds a fact about the frame it was
  // measured in, so a resize has to retake it. Most of what this used to
  // cover has since moved host-side — the footer no longer measures and the
  // popup no longer wraps — and what is left is the form's fixed-versus-
  // compact fit and the machine dialogs' content. Each no-ops when its panel
  // is closed.
  renderForm(dk.workspaceForm);
  renderMachineDialog(dk.machineDialog);
  renderMachinesDialog(dk.machinesList);
  renderExplainPopup(dk.explain);
}

// Explain the state badge of the dock's selected workspace (or the active
// one): a popup with the chain, one line in the status bar, all of it in the log.
// Palette: explain the dock's highlighted workspace, else the active one.
export function explainSelected(dk: DockUi): void {
  let id: number | null = null;
  const selKey = dk.openDialog?.dockSelKey;
  if (selKey?.startsWith(SESSION_NODE_PREFIX)) {
    const sel = Number(selKey.slice(SESSION_NODE_PREFIX.length));
    if (hasSession(dk.sessions, sel)) id = sel;
  }
  if (id === null) id = editor.activeWindow();
  const s = getSession(dk.sessions, id);
  if (!s) {
    editor.setStatus(editor.t("explain.none"));
    return;
  }
  const ex = explainState(dk.agentState, s);
  const line = explainSummaryLine(dk, s, ex);
  editor.setStatus(line);
  editor.info(`orchestrator: ${line}\n  recent lines: ${JSON.stringify(ex.recentLines)}`);
  openExplainPopup(dk.explain, s, ex);
}
