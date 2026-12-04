/// <reference path="../lib/fresh.d.ts" />

// The dock: the left column listing every workspace, grouped into folders,
// with its search, project filter, Menu, row menu, New Folder dialog,
// moving rows between folders, and switching workspaces from it.

import { type LivePlan, type LiveSession, liveBaseName, liveNormPath } from "../lib/live_sessions.ts";
import { FloatingWidgetPanel, type WidgetEvt, type WidgetSpec, button, col, divider, dropdown, flexSpacer, hintBar, label, labeledSection, list, overlay, radio, raw, row, spacer, styledRow, text, toggle, tree, treeNode } from "../lib/widgets.ts";
import { frontChanged } from "./activity.ts";
import { STATE_SYMBOL, explainState } from "./agent_state.ts";
import { FRESH_CLI_ALLOW_SCRIPT } from "./agents.ts";
import { sweepAttention } from "./attention.ts";
import { dismissPending, retryPending, startPendingWorkspace } from "./create.ts";
import { buildSshSpec } from "./create_spec.ts";
import { type DockMenuTarget, type DockNode, type DockUi, type MovePick, configuredDockMode } from "./dock_state.ts";
import { FOLDER_NODE_PREFIX, SESSION_NODE_PREFIX, assignSessionToFolder, createFolder, customNameFor, dateBucketOf, deleteFolder, dockGroupBy, folderById, folderNodeKey, folderOfSession, isPinned, lastInteractionMs, markSessionActiveToday, ownRootKey, recordInteraction, renameFolder, sessionNodeKey, sessionShortName, setDockGroupBy, setPinned, workspaceCustomName } from "./dock_store.ts";
import { DOCK_CARD_HEIGHT, DOCK_PROJECT_OVERLAY_KEY, MAIN_MENU_PREFIX, MAIN_MENU_PROJECT_KEY, MIN_LIST_ROWS, PROJECT_MENU_KEY, buildCreateFolderSpec, buildDockMenuSpec, buildDockSpec, buildMainMenuSpec, clampMenuIndex, dockNodeAt, dockWidth, dropFolderFor, filterSessions, hasLocalFolder, projectMenuKeys, workspaceFolderMissing } from "./dock_view.ts";
import { openExplainPopup, renderExplainPopup } from "./explain.ts";
import { EXTERNAL_FOLDERS_KEY, type ExternalUpdate, LIVE_NODE_PREFIX, applyExternalUpdate, desktopLink, dockExpandedKeys, externalCommand, externalFeed, externalFolderOf, externalFoldersMap, externalGroupKey, externalPlan, folderKeyExpanded, isExternalFolder, isSyntheticFolder, isViewFolder, liveByKey, openLiveOutside, setFolderKeyExpanded, teleportedWorkspace } from "./external.ts";
import { openForm, openWorkspaceForm, renderForm } from "./form.ts";
import { fieldOf, isListEvent } from "./form_widgets.ts";
import { actionEligible, confirmTitle, removeWorktreeChecked, runConfirmedAction, setRemoveWorktree } from "./lifecycle.ts";
import { renderMachineDialog } from "./machine_dialog.ts";
import { openMachinesDialog, renderMachinesDialog } from "./machines_list.ts";
import { renameWorkspace } from "./placeholder.ts";
import { startProbePolling } from "./probes.ts";
import { allSessions, dropSession, forgetDiscoveredId, getSession, hasSession, putSession, sessionIds } from "./sessions.ts";
import { dockSettings } from "./settings.ts";
import { reconcileSessions, refreshDiscoveredWorktrees, resolveWorkspace, scanSessionContent, syncWorktreeRefreshTimer } from "./sync.ts";
import { type AgentSession, type LifecycleAction, type StateExplanation } from "./types.ts";
import { hostCursor, trimmed, utf8Len } from "./util.ts";

const editor = getEditor();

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

/** File an external session under a folder, or back into its product's
 *  group with `null`. */
export function setExternalFolder(dk: DockUi, key: string, folderId: string | null): void {
  const map = externalFoldersMap();
  if (folderId) map[key] = folderId;
  else delete map[key];
  editor.setGlobalState(EXTERNAL_FOLDERS_KEY, map);
  refreshDockTree(dk);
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
      await editor.createDir(editor.localPath(plan.root));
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

/// Look for every local workspace's folder; redraw the dock when one went
/// missing or came back.
export async function refreshMissingFolders(dk: DockUi): Promise<void> {
  if (dk.missingCheck) return;
  dk.missingCheck = true;
  try {
    const missing = new Set<number>();
    for (const s of allSessions(dk.sessions)) {
      if (hasLocalFolder(s) && !(await editor.fileExists(editor.localPath(s.root)))) missing.add(s.id);
    }
    const same = missing.size === dk.missingFolders.size && [...missing].every((id) => dk.missingFolders.has(id));
    dk.missingFolders = missing;
    if (!same) refreshOpenDialog(dk);
  } finally {
    dk.missingCheck = false;
  }
}

/// Say why the workspace just switched to is empty, when its folder is gone.
export function noteMissingFolder(dk: DockUi, id: number): void {
  const s = getSession(dk.sessions, id);
  if (s && workspaceFolderMissing(dk, s)) {
    editor.setStatus(`${s.root}: ${editor.t("form.folder_missing")}`);
  }
}

// =============================================================================
// Session display helpers
// =============================================================================

export function explainSummaryLine(dk: DockUi, s: AgentSession, ex: StateExplanation): string {
  const name = workspaceCustomName(dk.dockStore, s) || s.hostLabel || s.label;
  return `${STATE_SYMBOL[ex.state].glyph} ${name}: ${ex.state} — ${ex.reasons.join("; ")} (rules v${ex.rules.version}, ${ex.rules.source})`;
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
  reconcileSessions(dk.sync);
  // Summarise on-disk session content for the trivial filter, and look for
  // the folders; the dock redraws when they are in.
  void scanSessionContent(dk.sync).then(() => refreshOpenDialog(dk));
  void refreshMissingFolders(dk);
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
      lastOutputAt: null,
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
  if (e.event_type === "activate" && e.widget_key === "open-workboard") {
    editor.getPluginApi("workboard")?.open();
    return true;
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
  // Looking at the window is "seeing" its work: a `done` row goes back to
  // idle the moment the user switches in.
  frontChanged(dk.activity);
  const s = getSession(dk.sessions, editor.activeWindow());
  if (s) {
    s.activatedAt = Date.now();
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
