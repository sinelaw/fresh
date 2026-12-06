/// <reference path="../lib/fresh.d.ts" />

// The dock's state: what DockUi holds and the shapes inside it. Kept apart
// from dock.ts so the dock's drawing (dock_view.ts) and its actions
// (dock.ts) can both use it.

import { FloatingWidgetPanel } from "../lib/widgets.ts";
import { type Activity } from "./activity.ts";
import { type AgentStateRules } from "./agent_state.ts";
import { type Attention } from "./attention.ts";
import { type Creator } from "./create.ts";
import { type DockStore } from "./dock_store.ts";
import { type ExplainPopup } from "./explain.ts";
import { type ExternalSessions } from "./external.ts";
import { type WorkspaceForm } from "./form_state.ts";
import { type Lifecycle } from "./lifecycle.ts";
import { type MachineDialog } from "./machine_dialog.ts";
import { type MachinesList } from "./machines_list.ts";
import { type PlaceholderPages } from "./placeholder.ts";
import { type Probes } from "./probes.ts";
import { type Sessions } from "./sessions.ts";
import { dockSettings } from "./settings.ts";
import { type SessionSync } from "./sync.ts";
import { type DockView, type Field, type LifecycleAction } from "./types.ts";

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
  // the filesystem when the dock opens and on each agent-report tick
  // (`refreshMissingFolders`). A remote workspace, a pending create and a
  // discovered worktree have no local folder to check.
  missingFolders: Set<WindowId>;
  // A `refreshMissingFolders` is running: the next one skips.
  missingCheck: boolean;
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
    missingFolders: new Set<WindowId>(),
    missingCheck: false,
    dockRemoteThisBuild: null,
    mainMenuPanel: null,
    movePick: null,
    dockDrag: null,
    pendingDockDrop: null,
    committedDockDrops: new Map<string, string>(),
    lastDockMode: configuredDockMode(),
  };
}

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
  sessionId: WindowId | null;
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
  renameSessionId: WindowId | null;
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
  filteredIds: WindowId[];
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
  | { kind: "session"; id: WindowId }
  | { kind: "folder"; id: string }
  // An external session row, by `LiveSession.key`.
  | { kind: "live"; key: string };

export type DockMenuState =
  | { target: DockMenuTarget; anchorCol: number; anchorRow: number; stage: "menu" }
  | {
      target: { kind: "session"; id: WindowId };
      anchorCol: number;
      anchorRow: number;
      stage: "confirm";
      action: LifecycleAction;
    };

// A flat, depth-first traversal of the dock hierarchy: each entry is
// either a user folder or a session leaf, in render order. Built by
// `buildDockTree`, mirrored 1:1 with the emitted `TreeNode[]`.
export type DockNode =
  | { kind: "folder"; folderId: string }
  | { kind: "session"; sessionId: WindowId }
  // A row of the external sessions group (whose own header is a `folder` node with
  // a reserved `__external:<agent>` id, so it folds like one).
  | { kind: "live"; liveKey: string };

// Moving something to a folder, the dock's own way: the dock asks for the
// target and the user clicks it. Rows that are not a target (workspaces,
// external sessions, the product groups) go dim; a folder row is the target;
// a banner above the tree names what is moving and offers Top level, a new
// folder and Cancel. Enter on a folder picks it too, Esc cancels.
export type MovePick =
  | { kind: "session"; id: WindowId; name: string }
  | { kind: "live"; key: string; name: string };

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
