/// <reference path="./lib/fresh.d.ts" />
//
// Orchestrator — multi-agent / multi-worktree session orchestration.
//
// See `docs/internal/orchestrator-sessions.md`.
//
//   - The dock (Orchestrator: Toggle Dock) lists every workspace in a
//     left column, grouped into folders. Arrowing switches the active
//     workspace; its row menu (right-click, F2, `⋯`) renames, moves,
//     pins, archives and deletes. "Orchestrator: Open" opens the dock
//     with the keyboard in its search.
//   - "Orchestrator: New Workspace" opens a form that creates a workspace
//     (a git worktree, or a folder as is) on a machine and starts an
//     agent in it; "Run Agent…" starts one in the current workspace.
//   - Each workspace's state (working / needs you / done / idle) comes
//     from its agent terminal's output and exit code.
//
// Code map. This file wires the plugin together: it builds the context,
// registers commands and hooks, and is the plugin API (`exportPluginApi`)
// whose types other plugins and init.ts see. Everything else is in
// `orchestrator/`, bundled with it:
//
//   The dock          dock.ts (events and actions), dock_view.ts (drawing),
//                     dock_state.ts (its state), dock_store.ts (folders,
//                     names, pins and recency kept across restarts)
//   Workspaces        sessions.ts (known workspaces), sync.ts (kept in step
//                     with the editor's windows and the worktrees on disk),
//                     external.ts (sessions running outside the editor)
//   Creating          form.ts (New Workspace form: its actions),
//                     form_view.ts (drawing it), form_state.ts (its state),
//                     create.ts (pending rows,
//                     local and remote creates), create_spec.ts, names.ts,
//                     history.ts, placeholder.ts (the page shown meanwhile),
//                     run_agent.ts, agents.ts
//   Lifecycle         lifecycle.ts (Stop, Archive, Delete, Unarchive),
//                     archive.ts (the archive manifest)
//   Agent state       agent_state.ts (rules), activity.ts (terminal output),
//                     attention.ts (notices and Jump), explain.ts
//   Machines          machines.ts, machines_list.ts, machine_dialog.ts,
//                     hostkey.ts, ssh.ts
//   Projects          repositories.ts, projects_dialog.ts
//   Git and PRs       git.ts, probes.ts
//   Shared            types.ts, form_widgets.ts, settings.ts, shell.ts,
//                     util.ts
//
// State. No module keeps mutable state in a module-level variable. A module
// that keeps state exports its type and a `create…()` factory, and its
// functions take that state as their first argument. `createContext()`
// below makes them all, handing each the other states it needs, and the
// result (`ctx`) is the only place they live; this file passes `ctx.<x>` to
// module `<x>`'s functions and never reads its fields. Dialogs register
// their modes and keys through `register…(state)` at startup.
//
// A module never imports this file. What it needs from the dock or the form
// it gets as a `DockView` / `FormView` (made here, in the context), and what
// a single call needs from its caller comes as an argument: the Machine
// dialog's `onClose`, the Projects dialog's `FormLink`, the "where is it?"
// question's `PlaceHost`.

import {
  activate,
  button,
  col,
  dropdown,
  flexSpacer,
  FloatingWidgetPanel,
  hintBar,
  divider,
  label,
  labeledSection,
  list,
  raw,
  row,
  endRow,
  overlay,
  radio,
  spacer,
  styledRow,
  text,
  textInputChar,
  toggle,
  tree,
  treeNode,
  WidgetPanel,
  type WidgetSpec,
  type WidgetEvt,
} from "./lib/widgets.ts";
import type { OutsideOpen } from "./lib/open_outside.ts";
import { WindowMachines } from "./lib/window_machines.ts";
import { BIG_FILE_ARGS } from "./lib/git_repo.ts";
import { AGENT_REGISTRY, type AgentEntry } from "./lib/agent_registry.ts";
import {
  findAgent,
  resolveAgentLaunch as resolveAgentArgv,
  resumeArgvFor,
  splitAgentCmd,
  type AgentLaunchOptions,
} from "./lib/agent_launch.ts";
import { PathPicker, machinePicker, type BrowseEntry, type BrowseSource } from "./lib/pickers.ts";
import {
  DISCOVER_ALL_KEY,
  type DiscoverTarget,
  type DiscoveryHost,
  type FormSeed,
} from "./lib/discovery.ts";
import {
  liveBaseName,
  liveBranchName,
  liveSource,
  liveWhere,
  liveDetail,
  liveNormPath,
  livePlan,
  unrepresented,
  type LivePlan,
  type LiveSession,
} from "./lib/live_sessions.ts";
import {
  createActivity,
  AGENT_REPORT_MS,
  applyReadings,
  refreshAgentReports,
} from "./orchestrator/activity.ts";
import {
  adoptDetectionRules,
  createAgentStateRules,
  explainState,
  loadDetectionRules,
  readingFor,
  rulesFileProblem,
  sessionState,
} from "./orchestrator/agent_state.ts";
import {
  agentEntryForCmd,
  resumeArgv,
} from "./orchestrator/agents.ts";
import {
  scanArchiveManifests,
} from "./orchestrator/archive.ts";
import {
  createAttention,
  jumpBack,
  jumpToAttention,
  recordJump,
} from "./orchestrator/attention.ts";
import {
  awaitCreateOutcome,
  createCreator,
  dismissPending,
  recoverPendingWorkspaces,
  retryPending,
  startPendingWorkspace,
} from "./orchestrator/create.ts";
import {
  type AgentOptionInputs,
  buildLocalSpec,
  buildSshSpec,
  gateAgentOptions,
} from "./orchestrator/create_spec.ts";
import {
  apiCreateFolder,
  apiDeleteFolder,
  apiMoveWorkspace,
  apiRenameFolder,
  apiRenameWorkspace,
  apiSetDockFilter,
  apiSetDockView,
  attachToWorktree,
  dockBlur,
  dockColsShown,
  dockFollowActive,
  dockMarkBlurred,
  dockRedraw,
  dockRowsShown,
  explainSelected,
  onActiveWindowChanged,
  onConfigChanged,
  onResize,
  onWindowInteraction,
  openLiveSession,
  openMoveToFolderForCurrent,
  openWorkspaceSearch,
  refreshDockTree,
  refreshOpenDialog,
  registerDock,
  routeCreateFolderEvent,
  routeDockEvent,
  routeDockMenuEvent,
  routeMainMenuEvent,
  selectDockRow,
  setExternalSessions,
  showDockUnfocused,
  refreshMissingFolders,
  workspaceOrder,
} from "./orchestrator/dock.ts";
import {
  createDockUi,
} from "./orchestrator/dock_state.ts";
import {
  childFoldersOf,
  createDockStore,
  folderOfSession,
  onWorkspaceServerEvent,
  syncDockServer,
} from "./orchestrator/dock_store.ts";
import {
  createExplainPopup,
  registerExplain,
  routeExplainEvent,
} from "./orchestrator/explain.ts";
import {
  type ExternalUpdate,
  browserCommands,
  createExternalSessions,
  onWindows,
  externalPlan,
  externalUnrepresented,
  liveByKey,
} from "./orchestrator/external.ts";
import {
  closeForm,
  formLink,
  openForm,
  openWorkspaceForm,
  registerForm,
  routeFormEvent,
} from "./orchestrator/form.ts";
import {
  createWorkspaceForm,
} from "./orchestrator/form_state.ts";
import {
  localProjectDefault,
} from "./orchestrator/form_view.ts";
import {
  createHostKeyQuestion,
  registerHostKey,
  routeHostKeyEvent,
} from "./orchestrator/hostkey.ts";
import {
  actionEligible,
  busyAction,
  createLifecycle,
  runLifecycleBatch,
  runStopBatch,
  unarchiveOne,
} from "./orchestrator/lifecycle.ts";
import {
  createMachineDialog,
  openMachineDialog,
  registerMachineDialog,
  routeMachineDialogEvent,
} from "./orchestrator/machine_dialog.ts";
import {
  createMachines,
  importLegacyMachines,
} from "./orchestrator/machines.ts";
import {
  createMachinesList,
  registerMachinesList,
  routeMachinesEvent,
  scanTargets,
} from "./orchestrator/machines_list.ts";
import {
  createPlaceholderPages,
  placeholderWindowOf,
} from "./orchestrator/placeholder.ts";
import {
  createProbes,
  forgetWindowMachine,
} from "./orchestrator/probes.ts";
import {
  createProjectsDialog,
  openRepositoriesDialog,
  registerProjectsDialog,
  routeRepoDialogEvent,
} from "./orchestrator/projects_dialog.ts";
import {
  createProjects,
} from "./orchestrator/repositories.ts";
import {
  launchAgentInCurrentWorkspace,
} from "./orchestrator/run_agent.ts";
import {
  allSessions,
  createSessions,
  getSession,
} from "./orchestrator/sessions.ts";
import {
  createSessionSync,
  reconcileSessions,
  refreshDiscoveredWorktrees,
  requestAllWorkspaces,
  resolveWorkspace,
  syncWorktreeRefreshTimer,
} from "./orchestrator/sync.ts";
import {
  type AgentSession,
  type AgentState,
  type ArchivedSession,
  type CreateSpec,
  type DockView,
  type FormView,
  type LifecycleAction,
  type DetectionReport,
  type StateExplanation,
} from "./orchestrator/types.ts";
import {
  trimmed,
} from "./orchestrator/util.ts";

const editor = getEditor();

// The dock as the modules see it (see `DockView`). Made before the dock's
// own state, which depends on those modules, so each operation looks the
// dock up when it is called.
const dockLink: DockView = {
  rows: () => dockRowsShown(ctx.dockUi),
  cols: () => dockColsShown(ctx.dockUi),
  redraw: () => dockRedraw(ctx.dockUi),
  select: (id) => selectDockRow(ctx.dockUi, id),
  followActive: () => dockFollowActive(ctx.dockUi),
  showUnfocused: () => showDockUnfocused(ctx.dockUi),
  blur: () => dockBlur(ctx.dockUi),
  markBlurred: () => dockMarkBlurred(ctx.dockUi),
  rebuild: () => refreshDockTree(ctx.dockUi),
};

// The form as the modules see it (see `FormView`).
const formHandle: FormView = {
  close: () => closeForm(ctx.workspaceForm),
};

function createContext(dock: DockView, formView: FormView) {
  const sessions = createSessions();
  const machines = createMachines(sessions);
  const projects = createProjects(machines);
  const dockStore = createDockStore(sessions);
  const external = createExternalSessions(sessions, dockStore);
  const agentState = createAgentStateRules();
  const probes = createProbes(sessions);
  const explain = createExplainPopup(agentState, dockStore);
  const hostKey = createHostKeyQuestion();
  const machineDialog = createMachineDialog(machines, projects);
  const machinesList = createMachinesList(machines, sessions, machineDialog);
  const projectsDialog = createProjectsDialog(projects, machines, machineDialog);
  const attention = createAttention(sessions, agentState, dockStore);
  const lifecycle = createLifecycle(sessions, probes, dockStore);
  const placeholders = createPlaceholderPages(dock, dockStore);
  const creator = createCreator(dock, formView, sessions, dockStore, hostKey, placeholders);
  const sync = createSessionSync(dock, sessions, dockStore, placeholders, creator);
  const activity = createActivity(dock, sessions, agentState, attention, dockStore, placeholders);
  const workspaceForm = createWorkspaceForm(
    dock,
    sessions,
    machines,
    projects,
    projectsDialog,
    machineDialog,
    placeholders,
    external,
    creator,
  );
  const dockUi = createDockUi(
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
  );
  return {
    dock,
    form: formView,
    sessions,
    machines,
    projects,
    dockStore,
    external,
    agentState,
    probes,
    explain,
    hostKey,
    machineDialog,
    machinesList,
    projectsDialog,
    attention,
    lifecycle,
    placeholders,
    creator,
    sync,
    workspaceForm,
    activity,
    dockUi,
  };
}

const ctx = createContext(dockLink, formHandle);

// Machines saved by the version that kept its own folder, into the store.
importLegacyMachines(ctx.machines).catch((e) => editor.warn(`orchestrator: importing machines: ${e}`));

// The rules the server reads terminals by, for Explain State; a published
// set is downloaded once the editor is up (`ready`).
loadDetectionRules(ctx.agentState, false).catch((e) => editor.warn(`orchestrator: detection rules: ${e}`));

// What running agents report about themselves (Claude Code's session
// registry), read for every local workspace.
registerHandler("orchestrator_agent_report_tick", () => {
  void refreshAgentReports(ctx.activity);
  void refreshMissingFolders(ctx.dockUi);
});
editor.setInterval(AGENT_REPORT_MS, "orchestrator_agent_report_tick");

// The modes and keys of the dialogs the modules own.
registerExplain(ctx.explain);
registerHostKey();
registerMachineDialog(ctx.machineDialog);
registerMachinesList(ctx.machinesList);
registerProjectsDialog(ctx.projectsDialog);
registerForm(ctx.workspaceForm);
registerDock(ctx.dockUi);

// =============================================================================
// Dock settings (Settings → Plugin: orchestrator)
//
// The dock's start-up defaults are *plugin* config, not core editor
// config: they only mean anything while this plugin is loaded, and the
// plugin-config API already gives us schema validation, the layered
// User/Project/Session merge, and a rendered Settings sub-category for
// free. Declaring them here is what makes them discoverable — before
// this, the dock's defaults were module constants only a source-reader
// could find, and the checkbox/density state was session-only.
//
// Each field is the *default* the dock opens with. The in-dock controls
// (the "view" button, the two Filters checkboxes) still win for the rest
// of the session — they set the `*Override` / `last*` values above —
// they just no longer decide where the dock starts.
// Closed on a first run; once the user opens it, it comes back at every start
// (unfocused, so the keyboard stays with the editor) until they close it.
editor.defineConfigEnum("auto_open_dock", {
  values: ["auto", "always", "never"] as const,
  default: "auto",
  description:
    "Whether the workspace dock opens when Fresh starts. Opening or closing the dock yourself (View ▸ Orchestrator Dock, Orchestrator: Toggle Dock, the dock's ×) sets this to 'always' or 'never', so Fresh starts the way you last asked; choosing 'always' or 'never' here also opens or closes the dock now. 'auto' (the default, until you first open or close the dock) starts with it closed. Replaces the old true/false, which are still read as 'auto' and 'never'.",
});
editor.defineConfigEnum("default_view", {
  values: ["compact", "card"] as const,
  default: "compact",
  description:
    "Dock layout the panel opens with: 'compact' (one line per workspace) or 'card' (multi-line pill per workspace). The dock's 'view' button flips it for the current session.",
});
editor.defineConfigBoolean("show_all_worktrees", {
  default: false,
  description:
    "Start the dock with 'all worktrees' checked, listing on-disk worktrees that have no open workspace.",
});
editor.defineConfigInteger("worktree_refresh_seconds", {
  default: 30,
  minimum: 0,
  maximum: 3600,
  description:
    "How often, in seconds, an open dock showing 'all worktrees' re-scans git for worktrees added or removed outside Fresh. 0 turns the periodic scan off; Refresh in a row's right-click menu still re-scans on demand.",
});
editor.defineConfigBoolean("show_empty_workspaces", {
  default: true,
  description:
    "Start the dock with 'show empty' checked, listing workspaces with no edited files (freshly created ones included).",
});
editor.defineConfigEnum("notifications", {
  values: ["all", "needs-you", "off"] as const,
  default: "all",
  description:
    "Announce a background workspace in the status bar when it needs you ('needs-you'), or also when it finishes a run ('all'). 'off' leaves only the dock's attention line.",
});
editor.defineConfigBoolean("notify_sound", {
  default: false,
  description:
    "Ring the terminal bell with each notification (needs-you and finished). Off by default.",
});
editor.defineConfigString("detection_rules_url", {
  default: "",
  description:
    "URL of a published detection-rules JSON ({version, blocked: [regex…]}). Fetched at startup and by Orchestrator: Reload Detection Rules; adopted when its version is newer than <data dir>/orchestrator/detection-rules.json. Empty = built-in rules (or the local file).",
});

registerHandler("orchestrator_move", () => openMoveToFolderForCurrent(ctx.dockUi));

registerHandler("orchestrator_repositories", () => openRepositoriesDialog(ctx.projectsDialog, { form: formLink(ctx.workspaceForm) }));

function startNewSession(): void {
  openForm(ctx.workspaceForm);
}

// =============================================================================
// The orchestrator's plugin API — what a script (or another plugin) can drive
//
// The two dialogs above are how a *human* launches an agent. An agent driving
// the editor from its shell has no way to fill in a form, so each dialog gets a
// programmatic twin taking the same parameters and submitting through the very
// same path (`launchAgentInCurrentWorkspace` / `captureCreateSpec` +
// `startPendingWorkspace`). One launch pipeline, two front doors — a fix or a
// new agent flag reaches both without being implemented twice.
//
// Published through `editor.exportPluginApi`, so a script reaches it the way
// any plugin reaches another's surface:
//
//   const orch = editor.getPluginApi("orchestrator");
//   const ws = await orch.newWorkspace({ path: "/repo", agent: "claude" });
//
// The types below are emitted into `~/.config/fresh/types/plugins.d.ts`, which
// is what makes that call *typed* at the call site rather than a string
// incantation an agent has to be told about.
// =============================================================================

/// The ids that name a workspace to a caller. `workspaceId` is the durable
/// identity — still valid after a restart, and the one to record; `windowId`
/// is a per-process handle, useful only for the rest of this run.
export type WorkspaceIds = {
  workspaceId: string;
  windowId: number;
  root: string;
};

export type AgentLaunchResult = WorkspaceIds & {
  /** The launched command resolved to this agent (`"terminal"` for a bare
   *  shell, `"unknown"` for a command the registry does not know). */
  agent: string;
  /** `true` once the launch was seen to come up: its terminal produced
   *  output within `readyTimeoutMs`. `false` with `error` set when it exited
   *  first or stayed silent; also `false`, without an error, when the caller
   *  passed `wait: false`. */
  ready: boolean;
  /** The workspace's agent state at return. */
  state: AgentState;
  error?: string;
};

/// What `waitForState` resolves with.
export type WaitResult = {
  workspaceId: string;
  windowId: number;
  state: AgentState;
  elapsedMs: number;
  timedOut: boolean;
};

/// Options shared by both launch verbs. Every field is optional; an omitted one
/// takes the dialog's own default, so `runAgent({})` is the dialog's defaults
/// with no agent.
export type RunAgentOptions = {
  /** Wait for the launch to come up before returning (default `true`): the
   *  terminal has to produce output within `readyTimeoutMs`, and an exit
   *  before that is reported as an error. */
  wait?: boolean;
  /** How long `wait` allows, in ms (default 15000). */
  readyTimeoutMs?: number;
  /** Agent command line, e.g. `claude` or `claude --model opus`. A bare
   *  terminal when empty or omitted. */
  agent?: string;
  /** Initial prompt handed to the agent at launch (agents that accept one). */
  prompt?: string;
  /** Run the agent in its reduced-approval mode. Default false. Ignored for an
   *  agent whose registry entry has no such mode. */
  auto?: boolean;
  /** Inject the Fresh system prompt so the agent knows it can drive the editor.
   *  Default true. */
  teach?: boolean;
};

/// Options shared by every `newWorkspace` backend.
export type NewWorkspaceCommon = RunAgentOptions & {
  /** Workspace name. Default: the next auto-generated `<project>-N` locally,
   *  or `ssh:<target>` for a remote one. */
  name?: string;
  /** Move focus into the new workspace once it is up. Default false — an agent
   *  asking for a workspace should not yank the human's focus into it. */
  visit?: boolean;
};

/// A workspace on this machine: the dialog's "Local" backend.
export type LocalWorkspaceOptions = NewWorkspaceCommon & {
  /** Omit (or `"local"`) for a workspace on this machine. */
  backend?: "local";
  /** Project directory the workspace roots at. Default: this workspace's
   *  project. Must exist. */
  path?: string;
  /** Existing branch to check out in the new worktree. Default: the repo's
   *  default branch. */
  branch?: string;
  /** Create the worktree on a new branch of this name, cut from `branch`. */
  newBranch?: string;
  /** Create a git worktree for the workspace. Default true; ignored for a
   *  non-git path. */
  worktree?: boolean;
};

/// A workspace on a remote host over SSH: the dialog's "SSH" backend, whose
/// fields these mirror one-for-one.
export type SshWorkspaceOptions = NewWorkspaceCommon & {
  backend: "ssh";
  /** `host`, `user@host`, `user@host:port`, or a pasted `ssh://…`. The user
   *  is optional — a bare host lets ssh resolve it from its own config.
   *  Required. */
  host: string;
  /** Remote directory to root the session at. Default: ssh's landing
   *  directory on the host. */
  path?: string;
  /** Identity file to authenticate with (ssh's `-i`). */
  identity?: string;
  /** Extra ssh arguments, e.g. `"-J jump"` or `["-o", "ProxyCommand=…"]`.
   *  A string is split on whitespace, like the dialog's field. */
  sshOptions?: string | string[];
};

export type NewWorkspaceOptions = LocalWorkspaceOptions | SshWorkspaceOptions;

/// One workspace, as `listWorkspaces()` reports it.
export type WorkspaceSummary = {
  /** What kind of row this is — the dock lists three, and they are not
   *  interchangeable:
   *   * `"live"` — a real workspace with an editor window behind it. The
   *     only kind with a usable `workspaceId` and a positive `windowId`.
   *   * `"discovered"` — a worktree found on disk that has never been
   *     opened. No window yet, so `workspaceId` is `""` and `windowId` is a
   *     synthetic *negative* placeholder. `focusWorkspace` opens it.
   *   * `"pending"` — a workspace still being created (or one whose create
   *     failed and is waiting for a retry). A local one owns a real window
   *     and real ids from the moment it was asked for, so it can be
   *     focused, renamed and filed like any workspace — only its
   *     *contents* are still on their way. A remote one has no window
   *     until its connect resolves: synthetic ids, and it cannot be
   *     renamed or filed until it lands.
   *  Branch on this rather than on the sign of `windowId`. */
  kind: "live" | "discovered" | "pending";
  /** Durable identity — survives editor restarts. Record this one. Empty
   *  for a `discovered` row, and for a `pending` row that has no window
   *  yet. */
  workspaceId: string;
  /** Per-process window id; valid only for this editor run. Negative for a
   *  `discovered` row, and for a `pending` row with no window (see
   *  `kind`). */
  windowId: number;
  /** `true` for the one workspace the editor is focused on right now. */
  active: boolean;
  /** Dock folder this workspace is filed under (`listFolders()` reports the
   *  set), or `null` when it sits at the top level. */
  folderId: string | null;
  /** Display name shown on the dock. */
  name: string;
  /** Filesystem root (the worktree, for a worktree workspace). */
  root: string;
  /** The project this workspace was cut from. */
  projectPath: string;
  /** Checked-out branch, when known. */
  branch?: string;
  /** Coarse agent activity: working, blocked (waiting on the user), done (unseen finished work), idle, or unknown. */
  agentState: AgentState;
  /** Terminal tab title — in practice the agent's command line, since the
   *  launcher titles the tab with it. Empty when the pane has no title. */
  title: string;
  /** Working-tree summary, when a git probe has completed. `dirty` counts
   *  changed paths; `ahead`/`behind` are relative to the upstream. */
  git?: { branch?: string; dirty?: number; ahead?: number; behind?: number };
  /** Backend kind for a remote workspace (`ssh`, `docker`, …), absent for
   *  a local one. */
  backend?: string;
  /** For a `"pending"` row, how its create stands: `"creating"` while it
   *  runs, `"error"` once it has failed (with the reason in `message`), or
   *  `"paused"` for one restored from a previous run and not resumed yet.
   *  The dock's retry / dismiss apply to the last two. Absent otherwise. */
  pending?: { phase: "creating" | "error" | "paused"; message: string };
};

/// One archived workspace, as `listArchived()` reports it. An archived
/// workspace has no window and no dock row — its worktree has been moved out
/// to the graveyard — so it is identified by path, not by `workspaceId`.
export type ArchivedWorkspace = {
  /** Current path of the archived worktree. This is the identity
   *  `unarchiveWorkspace` takes. */
  archivedRoot: string;
  /** Where the worktree lived before it was archived, and where
   *  `unarchiveWorkspace` puts it back. Equal to `archivedRoot` for a
   *  workspace that was archived in place (nothing was moved). */
  originalRoot: string;
  /** Display name it had on the dock. */
  name: string;
  /** Branch the worktree was on. */
  branch: string;
  /** ISO 8601 timestamp of when it was archived. */
  archivedAt: string;
  /** Repo it belongs to, when known. Manifests written by older versions
   *  did not record it; it is recovered from the worktree on demand, so an
   *  empty value here does not prevent `unarchiveWorkspace` from working. */
  projectPath: string;
};

/// One dock folder, as `listFolders()` reports it.
export type FolderSummary = {
  /** Stable folder id — what `moveWorkspace` / `createFolder` take. */
  folderId: string;
  /** Display name shown on the dock. */
  name: string;
  /** Parent folder, or `null` for a top-level one. */
  parent: string | null;
  /** Nesting level, 0 for a top-level folder. Reported so a caller can
   *  render the tree without re-deriving it from `parent`. */
  depth: number;
};

/// What the dock is filtering by. Every field is optional; an omitted one is
/// left as it is, so a caller can flip one control without disturbing the
/// rest.
export type DockFilterOptions = {
  /** The dock's search box. `""` clears it. */
  text?: string;
  /** Restrict the dock to one project (a `projectPath` from
   *  `listWorkspaces()`), or `null` for every project. Not validated — a
   *  project with no workspaces just lists nothing. */
  project?: string | null;
  /** Show on-disk worktrees that have no open workspace (the "all
   *  worktrees" checkbox). */
  worktrees?: boolean;
  /** Show workspaces with no edited files (the "show empty" checkbox). */
  showEmpty?: boolean;
};

/// Public surface of the bundled `orchestrator` plugin, reachable through
/// `editor.getPluginApi("orchestrator")`.
///
/// One convention runs through the whole surface: a verb returns `false`
/// when the thing it was pointed at does not exist (no workspace with that
/// id, no folder with that id) and *throws* when it does exist but the
/// operation was refused or failed. So a caller that trusts its ids can
/// ignore the return value and let a real failure surface as a rejected
/// promise / thrown error, and a caller that is guessing can branch on the
/// boolean without wrapping everything in try/catch.
export type OrchestratorApi = DiscoveryHost & {
  /** Replace the dock's external sessions group: Claude/Codex sessions open outside
   *  this editor, as `live_sessions.ts` lists them. `commands` are the CLI
   *  programs it ran, so opening a row attaches with the same ones. */
  setExternalSessions(update: ExternalUpdate): void;
  /** Launch a coding agent in THIS workspace — the headless twin of the
   *  "Run Agent…" dialog. By default resolves once the launch has been seen
   *  to come up (its terminal produced output within `readyTimeoutMs`);
   *  `ready: false` with `error` when it exited first or stayed silent, so
   *  a caller never mistakes a dead terminal for a running agent. */
  runAgent(options?: RunAgentOptions): Promise<AgentLaunchResult>;
  /** Create a workspace and launch a coding agent in it — the headless twin
   *  of the "New Workspace" dialog, including its backend switch.
   *
   *  Omit `backend` (or pass `"local"`) for a workspace on this machine: a
   *  git worktree by default. Pass `backend: "ssh"` with a `host` for one on
   *  a remote host, which mirrors the dialog's SSH fields — remote path,
   *  identity file, and extra ssh arguments.
   *
   *  Unlike the dialog, which returns to the user immediately and reports
   *  progress on the dock, this waits for the create to finish: a caller has no
   *  dock to watch, the durable workspace id does not exist until the window is
   *  born, and waiting is what lets a failed create reject rather than
   *  silently do nothing. */
  newWorkspace(options?: NewWorkspaceOptions): Promise<WorkspaceIds>;
  /** Every workspace the dock is tracking, in dock order — what a caller
   *  needs to find the one it made earlier, or to report on all of them.
   *  Reads the live model, so it reflects creations made moments ago. */
  listWorkspaces(): WorkspaceSummary[];
  /** The open workspaces, top to bottom as the dock rows list them (folders
   *  flattened) while the dock is up, and in the order it first saw them
   *  otherwise: each one's `windowId` and its short name (a rename, else its
   *  directory's name — a row's label without the terminal title). Universal
   *  Search's "All workspaces" groups its results in this order. */
  workspaceOrder(): { windowId: number; name: string }[];
  /** One workspace — by `workspaceId`, `windowId` (or its decimal string),
   *  or dock name — with the decision chain behind its `agentState`
   *  (`explain`: reasons, the question line and rule that matched, output
   *  age, the rule set in force). `null` when there is no such workspace. */
  getWorkspace(target: string | number): (WorkspaceSummary & { explain: StateExplanation }) | null;
  /** Block until the workspace's agent state is one of `until` (default:
   *  anything but `working`), polling every `pollMs` (250). Resolves with
   *  `timedOut: true` after `timeoutMs` (default 5 minutes; 0 = no limit).
   *  Throws for an unknown workspace. The synchronisation primitive a lead
   *  agent needs to dispatch work and collect it. */
  waitForState(
    target: string | number,
    options?: { until?: AgentState | AgentState[]; timeoutMs?: number; pollMs?: number },
  ): Promise<WaitResult>;
  /** Focus a workspace by its durable `workspaceId` (or its `windowId`) —
   *  what `listWorkspaces()` reports.
   *
   *  Use this rather than `editor.setActiveWindow(w.windowId)`. A workspace
   *  discovered on disk but never activated has no window yet, and
   *  `listWorkspaces()` reports a placeholder *negative* `windowId` for it,
   *  which `setActiveWindow` rejects. This attaches a session at the worktree
   *  first when that is what the row needs, so one call works for every row
   *  the list returns.
   *
   *  Resolves `true` once the workspace is active, `false` if no workspace
   *  matches.
   *
   *  `asJump` counts the switch as a jump to attention, so
   *  **Orchestrator: Jump Back** returns to the workspace you were in (the
   *  Workboard's Next Waiting Agent does this). */
  focusWorkspace(target: string | number, options?: { asJump?: boolean }): Promise<boolean>;

  // ── organising the dock ────────────────────────────────────────────────
  // The headless twins of the dock's row context menu and its "New Task… ▾"
  // / "Move…" dropdowns. `target` is a `workspaceId` or a `windowId`, the
  // same pair `focusWorkspace` accepts.

  /** Rename a workspace — the dock's "Rename…". Omit `name` (or pass an
   *  empty one) to clear the manual name and let the auto-name (the
   *  terminal's title) or the host label take back over.
   *
   *  Throws for a workspace still being created — it has no durable
   *  identity to hang a name on yet. */
  renameWorkspace(target: string | number, name?: string): boolean;
  /** File a workspace under a dock folder — the dock's "Move to Folder…".
   *  `null` moves it back to the top level.
   *
   *  Throws on an unknown `folderId`, and for a workspace still being
   *  created. */
  moveWorkspace(target: string | number, folderId: string | null): boolean;

  /** Every dock folder, parents before children, siblings in the order the
   *  dock shows them. */
  listFolders(): FolderSummary[];
  /** Create a dock folder and return its new id. `parent` nests it under an
   *  existing folder; omitted (or `null`) puts it at the top level.
   *
   *  Throws on an empty name or an unknown `parent`. */
  createFolder(name: string, parent?: string | null): string;
  /** Rename a dock folder. Throws on an empty name. */
  renameFolder(folderId: string, name: string): boolean;
  /** Delete a dock folder. Nothing inside is lost: its child folders and
   *  member workspaces reparent to its own parent, exactly as the dock's
   *  "Delete Folder" does. */
  deleteFolder(folderId: string): boolean;

  // ── lifecycle ──────────────────────────────────────────────────────────
  // The headless twins of the dock's Stop / Archive / Delete, each with
  // the same eligibility rules the row menu enforces — an ineligible target
  // throws rather than quietly doing nothing.

  /** Signal the workspace's agent process group (SIGTERM, then SIGKILL for
   *  an agent that ignores it) and leave the workspace in place.
   *
   *  Throws for a workspace with no agent terminal to signal. */
  stopWorkspace(target: string | number): boolean;
  /** Stop the workspace and move its worktree to the archive, recording it
   *  in the archive manifest so it can be recovered later. Resolves once the
   *  move has finished.
   *
   *  Throws if the workspace cannot be archived, or if the archive fails. */
  archiveWorkspace(target: string | number): Promise<boolean>;
  /** Forget the workspace, removing its worktree when it owns one outright.
   *  Resolves once the removal has finished.
   *
   *  Throws if the workspace cannot be deleted, or if the delete fails. */
  deleteWorkspace(target: string | number): Promise<boolean>;

  // ── the archive ────────────────────────────────────────────────────────
  // Archived workspaces are off the dock entirely: no window, no row, their
  // worktree moved out to the graveyard. These two are how a caller sees
  // them and brings one back.

  /** Every archived workspace on this machine, across every repo, newest
   *  first. */
  listArchived(): Promise<ArchivedWorkspace[]>;
  /** Put an archived workspace back where it came from: its worktree returns
   *  to `originalRoot` and its archive entry is dropped. `target` is the
   *  `archivedRoot` (or the `name`) that `listArchived()` reports.
   *
   *  The workspace comes back as an unopened worktree on the dock rather
   *  than a running session — the inverse of Archive, not "restore and
   *  launch". Call `focusWorkspace` after it to open one.
   *
   *  Resolves `false` when nothing matches; throws when the restore itself
   *  fails — most usefully when something already occupies `originalRoot`,
   *  which it refuses to overwrite. */
  unarchiveWorkspace(target: string): Promise<boolean>;

  // ── dock view state ────────────────────────────────────────────────────
  // Both apply to the dock whether or not it is open: with the dock closed
  // they set what it will show the next time it opens, which is the same
  // thing the in-dock controls do for the rest of the session.

  /** Dock row density: `"card"` (the multi-line pill) or `"compact"` (one
   *  line per workspace) — the dock's "view" button. */
  setDockView(view: "card" | "compact"): void;
  /** Set any of the dock's filter controls. See `DockFilterOptions`. */
  setDockFilter(options?: DockFilterOptions): void;

  // ── sessions outside the editor ────────────────────────────────────────
  // What the dock's external sessions group lists (fed by `live-sessions`;
  // its `refresh()` asks for a fresh answer) and what Enter on a row does.

  /** Claude and Codex sessions open outside this editor that no workspace
   *  here stands for — the dock's external group, without its search. */
  listExternalSessions(): LiveSession[];
  /** Open one of `listExternalSessions()` by its `key`, as its dock row's
   *  Open does: attach or take it over in a workspace, open a cloud
   *  session's page, or start teleporting it (the checkout is asked for).
   *  Resolves `false` when no session has that key. */
  openExternalSession(key: string): Promise<boolean>;
  /** What `openExternalSession(key)` does when it shows nothing in the
   *  editor: where it opens (`"your browser"` for a Codex Cloud task's page,
   *  `"Claude Desktop"`), the URL, and the exact programs it runs (argv).
   *  Null when it opens in the editor, or for an unknown key. A caller
   *  covering the editor (the Workboard) shows this and asks first, and
   *  stays up for those. */
  externalSessionOpensOutside(
    key: string,
  ): (OutsideOpen & { url: string; commands: string[][] }) | null;
};

declare global {
  interface FreshPluginRegistry {
    orchestrator: OrchestratorApi;
  }
}

// The active workspace's ids, for a launch that ran in place.
function currentWorkspaceIds(): WorkspaceIds {
  const id = editor.activeWindow();
  const info = editor.listWindows().find((w) => w.id === id);
  return {
    workspaceId: info?.stable_id ?? "",
    windowId: id,
    root: info?.root ?? editor.getCwd(),
  };
}

/// Yield once, so the caller's `await` is attached before anything below can
/// throw.
///
/// An `async` function that throws before its first `await` returns an
/// *already-rejected* promise. The runtime's rejection tracker fires the
/// moment a promise rejects with no handler attached — which is one tick
/// before the caller's `await` can attach one — so a validation failure the
/// caller catches perfectly well still gets reported as an unhandled
/// rejection, and under the plugin test harness
/// (`set_panic_on_js_errors(true)`) that kills the plugin thread. Yielding
/// first makes the returned promise *pending*, so the rejection lands on a
/// promise someone is already watching.
///
/// Every async verb that can reject on its arguments starts with this.
function yieldToCaller(): Promise<void> {
  return Promise.resolve();
}

/// The per-agent options in the shape the shared spec builders take. The
/// gating against what the resolved agent actually supports happens inside
/// `gateAgentOptions`, so this only has to supply the caller's intent and the
/// API's defaults (teach on, auto off — the dialog's defaults too).
function agentOptionsFrom(options: RunAgentOptions): AgentOptionInputs {
  return {
    auto: options.auto ?? false,
    prompt: trimmed(options.prompt),
    teach: options.teach ?? true,
  };
}

async function runAgent(options: RunAgentOptions = {}): Promise<AgentLaunchResult> {
  await yieldToCaller();
  const cmd = trimmed(options.agent);
  // Same gating and the same launch function as `submitForm`'s
  // current-workspace branch, so a bare terminal never gets stray flags.
  const gated = gateAgentOptions(cmd, agentOptionsFrom(options));
  // The terminals the workspace has now: the launch's is a newer one (the
  // server numbers them in order).
  const before = currentWorkspaceIds();
  const known = (): number[] => {
    const s0 = getSession(ctx.sessions, before.windowId);
    return s0 ? (readingFor(ctx.agentState, s0)?.terminals ?? []).map((t) => t.id) : [];
  };
  const last = Math.max(0, ...known());
  const launchedAt = Date.now();
  const terminalId = await launchAgentInCurrentWorkspace(cmd, {
    auto: gated.auto,
    prompt: gated.startPrompt,
    teachFreshCli: gated.teachFreshCli,
  });
  // The agent runs in the workspace the caller is already in; returning its ids
  // means a caller never has to correlate "which workspace did that land in".
  const ids = currentWorkspaceIds();
  const entry = cmd ? agentEntryForCmd(cmd) : null;
  const argv0 = splitAgentCmd(cmd)[0] ?? "";
  const agent = !cmd ? "terminal" : (entry?.id ?? (editor.pathBasename(argv0) || argv0 || "unknown"));
  const s = getSession(ctx.sessions, ids.windowId);
  const stateOf = (): AgentState => (s ? sessionState(ctx.agentState, s) : "unknown");
  if (terminalId === null) {
    return { ...ids, agent, ready: false, state: stateOf(), error: `could not open a terminal for ${cmd || "the shell"}` };
  }
  if (options.wait === false) {
    return { ...ids, agent, ready: false, state: stateOf() };
  }
  // A launch is "up" once *its* terminal has said anything; one that exits
  // first is the silent failure this exists to catch (a missing binary, a
  // bad flag, an auth prompt on a tty that closed). Judged by its terminal
  // as the server reads it (the first opened since), so another shell
  // printing in the same window cannot vouch for it.
  const deadline = launchedAt + Math.max(1000, options.readyTimeoutMs ?? 15000);
  while (Date.now() < deadline) {
    const t = s
      ? (readingFor(ctx.agentState, s)?.terminals ?? []).filter((x) => x.id > last).sort((a, b) => a.id - b.id)[0]
      : undefined;
    const printed = t?.output_at != null && t.output_at >= launchedAt;
    if (t?.state === "exited") {
      return {
        ...ids,
        agent,
        ready: false,
        state: stateOf(),
        error: `${cmd || "terminal"} exited ${printed ? "right after starting" : "before it produced output"}`,
      };
    }
    if (printed) {
      return { ...ids, agent, ready: true, state: stateOf() };
    }
    await editor.delay(200);
  }
  return {
    ...ids,
    agent,
    ready: false,
    state: stateOf(),
    error: `${cmd || "terminal"} produced no output within ${Math.round((deadline - launchedAt) / 1000)}s`,
  };
}

/// Block until a workspace's agent state is one of `until` (default: any
/// state other than `working`, i.e. "quiet"), polling every `pollMs`. Resolves
/// with `timedOut: true` after `timeoutMs` (default 5 minutes; `0` = no
/// limit). Throws for an unknown workspace.
async function waitForState(
  target: string | number,
  options: { until?: AgentState | AgentState[]; timeoutMs?: number; pollMs?: number } = {},
): Promise<WaitResult> {
  await yieldToCaller();
  const s = resolveWorkspace(ctx.sync, target);
  if (!s || s.discovered) throw new Error(`no such workspace: ${String(target)}`);
  const until = new Set<AgentState>(
    options.until === undefined
      ? ["blocked", "done", "idle", "unknown"]
      : Array.isArray(options.until)
        ? options.until
        : [options.until],
  );
  const started = Date.now();
  const timeout = options.timeoutMs ?? 300_000;
  const poll = Math.max(50, options.pollMs ?? 250);
  const ids = (): { workspaceId: string; windowId: number } => ({
    workspaceId: editor.listWindows().find((w) => w.id === s.id)?.stable_id ?? "",
    windowId: s.id,
  });
  for (;;) {
    const state = sessionState(ctx.agentState, s);
    if (until.has(state)) {
      return { ...ids(), state, elapsedMs: Date.now() - started, timedOut: false };
    }
    if (timeout > 0 && Date.now() - started >= timeout) {
      return { ...ids(), state, elapsedMs: Date.now() - started, timedOut: true };
    }
    await editor.delay(poll);
  }
}

/// One workspace with the decision chain behind its state, or `null`.
function getWorkspace(target: string | number): (WorkspaceSummary & { explain: StateExplanation }) | null {
  const s = resolveWorkspace(ctx.sync, target);
  if (!s) return null;
  const row = listWorkspaces().find((w) => w.windowId === s.id);
  if (!row) return null;
  return { ...row, explain: explainState(ctx.agentState, s) };
}

/// Build the caller's options into the same `CreateSpec` the dialog submits.
/// Every field goes through the shared builders — this function only supplies
/// the API's defaults and the validation the dialog gets from its own widgets
/// (a path field that completes against the filesystem, a host field that
/// refuses to submit empty).
async function specForNewWorkspace(options: NewWorkspaceOptions): Promise<CreateSpec> {
  // It rejects on a bad host or path: see `yieldToCaller`.
  await yieldToCaller();
  const cmd = trimmed(options.agent);
  const name = trimmed(options.name);
  const agentOptions = agentOptionsFrom(options);

  if (options.backend === "ssh") {
    const raw = options.sshOptions;
    const extraArgs = Array.isArray(raw)
      ? raw.map((a) => String(a).trim()).filter((a) => a !== "")
      : trimmed(raw)
        ? trimmed(raw).split(/\s+/)
        : [];
    const built = buildSshSpec({
      ...agentOptions,
      host: trimmed(options.host),
      name,
      cmd,
      remotePath: trimmed(options.path),
      identity: trimmed(options.identity),
      extraArgs,
    });
    // The dialog keeps itself open on a bad host and shows the message; a
    // caller gets the same message as a thrown error.
    if (!built.ok) throw new Error(built.error);
    // A script's agent is not the user's choice: the dialog's remembered
    // command stays as the user left it.
    return built.spec.backend === "local" ? built.spec : { ...built.spec, persistCmd: "" };
  }

  const requestedPath = trimmed(options.path);
  const projectPath = requestedPath || localProjectDefault(ctx.workspaceForm);
  // A path the caller passed has to exist. The dialog's field completes against
  // the filesystem, so a human sees a wrong path immediately; a caller passing
  // `path` by hand does not, and the create would otherwise "succeed" into a
  // workspace rooted at a directory that isn't there.
  if (requestedPath && !(await editor.fileExists(editor.localPath(requestedPath)))) {
    throw new Error(`project path does not exist: ${requestedPath}`);
  }
  const local = buildLocalSpec({
    ...agentOptions,
    projectPath,
    // "" ⇒ `runLocalCreate` allocates the next `<project>-N` name, the same
    // default the dialog's placeholder shows.
    name,
    cmd,
    branch: trimmed(options.branch),
    newBranch: trimmed(options.newBranch),
    // Worktree by default (the dialog's default too); `runLocalCreate` demotes
    // it to false on its own when the path isn't a git tree.
    createWorktree: options.worktree ?? true,
  });
  if (local.backend === "local") local.fromScript = true;
  return local;
}

async function newWorkspace(
  options: NewWorkspaceOptions = {},
): Promise<WorkspaceIds> {
  // Before `specForNewWorkspace`, which rejects a bad host / missing path.
  await yieldToCaller();
  const spec = await specForNewWorkspace(options);
  const pendingId = await startPendingWorkspace(ctx.creator, spec, { visit: options.visit ?? false });
  const outcome = await awaitCreateOutcome(ctx.creator, pendingId);
  if (!outcome.ok) {
    // Thrown, not returned: a failed create must reject the caller's promise
    // (and so fail its script), not hand it a result object it might mistake
    // for a workspace. The dock keeps the row for a human to retry or dismiss.
    throw new Error(outcome.error || "workspace creation failed");
  }
  return {
    workspaceId: outcome.workspaceId ?? "",
    windowId: outcome.windowId ?? 0,
    root: outcome.root ?? "",
  };
}

function listWorkspaces(): WorkspaceSummary[] {
  // Every workspace means the ones saved by earlier runs too, which the
  // dock loads on first open. A caller that lists before
  // either has opened (a script, the Workboard) asks for the same load;
  // it is requested once, and its rows land on a later call.
  requestAllWorkspaces(ctx.sync);
  // Reconcile first: a workspace created seconds ago (by a script, or by
  // the dialog) is only in the model once the host's window list has been
  // folded in, and a caller listing right after creating should see it.
  reconcileSessions(ctx.sync);
  const windows = editor.listWindows();
  const activeId = editor.activeWindow();
  return [...allSessions(ctx.sessions)].map((session) => {
    const win = windows.find((w) => w.id === session.id);
    const git = session.git?.info;
    return {
      // The three row kinds the dock lists. A caller used to have to infer
      // this from a negative `windowId` — a sentinel the type never named.
      kind: session.pending
        ? "pending" as const
        : session.discovered
          ? "discovered" as const
          : "live" as const,
      workspaceId: win?.stable_id ?? "",
      windowId: session.id,
      active: session.id === activeId,
      folderId: folderOfSession(ctx.dockStore, session.id),
      name: session.label,
      root: session.root,
      projectPath: session.projectPath,
      branch: session.branch ?? git?.branch,
      // Live, not the cached `state`: blocked/done are computed at read time.
      agentState: session.discovered || session.pending ? session.state : sessionState(ctx.agentState, session),
      title: session.terminalTitle ?? "",
      git: git
        ? {
          branch: git.branch,
          dirty: git.dirty,
          ahead: git.ahead,
          behind: git.behind,
        }
        : undefined,
      backend: session.remote?.kind,
      ...(session.pending
        ? { pending: { phase: session.pending.phase, message: session.pending.message } }
        : {}),
    };
  });
}

/// Focus a workspace by durable `workspaceId` or per-process `windowId`.
///
/// The reason this exists rather than leaving callers to
/// `editor.setActiveWindow(w.windowId)`: a workspace the orchestrator found
/// on disk but has never activated has no window at all, and the
/// `windowId` reported for it is a synthetic negative placeholder. Handing
/// that to `setActiveWindow` cannot work — so the "focus a workspace I got
/// from listWorkspaces()" operation has to know how to *make* the window when
/// there isn't one. That is what `attachToWorktree` does, and doing it behind
/// one verb means a caller never has to learn the distinction.
async function focusWorkspace(
  target: string | number,
  options?: { asJump?: boolean },
): Promise<boolean> {
  const match = resolveWorkspace(ctx.sync, target);
  if (!match) return false;

  if (match.discovered) {
    // No window yet — attach a session at the worktree, which activates it.
    await attachToWorktree(ctx.dockUi, {
      root: match.root,
      projectPath: match.projectPath ?? match.root,
      label: match.label,
      branch: match.branch,
      discoveredId: match.id,
      dive: true,
    });
    return true;
  }

  if (match.id <= 0) return false;
  if (match.id !== editor.activeWindow()) {
    if (options?.asJump) recordJump(ctx.attention, match.id);
    editor.setActiveWindow(match.id);
  }
  return true;
}

function apiListFolders(): FolderSummary[] {
  const out: FolderSummary[] = [];
  // Depth-first from the top level, so parents precede their children and
  // siblings come out in the order `childFoldersOf` gives the dock.
  const walk = (parent: string | null, depth: number): void => {
    for (const f of childFoldersOf(ctx.dockStore, parent)) {
      out.push({ folderId: f.id, name: f.name, parent: f.parent ?? null, depth });
      walk(f.id, depth + 1);
    }
  };
  walk(null, 0);
  return out;
}

/// Shared guard for the three lifecycle verbs: the row menu leaves out an
/// action it cannot honour, and a caller deserves the reason rather than a no-op.
function requireEligible(s: AgentSession, action: LifecycleAction): void {
  if (actionEligible(ctx.lifecycle, action, s.id)) return;
  if (busyAction(ctx.lifecycle, s.id) !== undefined) throw new Error("workspace is already being archived or deleted");
  if (action === "stop") {
    throw new Error("workspace has no agent process to stop");
  }
  throw new Error(`workspace cannot be ${action === "archive" ? "archived" : "deleted"}`);
}

function apiStopWorkspace(target: string | number): boolean {
  const s = resolveWorkspace(ctx.sync, target);
  if (!s) return false;
  requireEligible(s, "stop");
  // Same batch runner as the dock's confirmed Stop, over one id.
  if (runStopBatch(ctx.lifecycle, [s.id]) === 0) throw new Error("stop failed");
  refreshOpenDialog(ctx.dockUi);
  return true;
}

/// Archive / delete over a single workspace, through the same batch runner
/// the dock's confirmed action uses — so the cross-machine manifest sync,
/// and anything added to that path later, applies to a scripted archive too.
async function runLifecycle(
  target: string | number,
  action: "archive" | "delete",
): Promise<boolean> {
  // Before `requireEligible`, which rejects an ineligible workspace.
  await yieldToCaller();
  const s = resolveWorkspace(ctx.sync, target);
  if (!s) return false;
  requireEligible(s, action);
  const res = await runLifecycleBatch(ctx.lifecycle, ctx.dock, action, [s.id]);
  if (res.ok === 0) {
    throw new Error(res.lastErr || `${action} failed`);
  }
  refreshOpenDialog(ctx.dockUi);
  return true;
}

async function apiListArchived(): Promise<ArchivedWorkspace[]> {
  const out: ArchivedWorkspace[] = [];
  for (const { manifest } of await scanArchiveManifests()) {
    for (const e of manifest.sessions) {
      out.push({
        archivedRoot: e.root,
        originalRoot: e.original_root,
        name: e.label,
        branch: e.branch,
        archivedAt: e.archived_at,
        projectPath: e.repo_root ?? "",
      });
    }
  }
  // Newest first: the one a caller is most likely to want back is the one it
  // just archived.
  out.sort((a, b) => (a.archivedAt < b.archivedAt ? 1 : a.archivedAt > b.archivedAt ? -1 : 0));
  return out;
}

async function apiUnarchiveWorkspace(target: string): Promise<boolean> {
  const want = trimmed(target);
  if (!want) return false;
  // Match on the archived path first (unique), then the display name, which
  // is what a human reads off the listing. A name shared by two archived
  // workspaces resolves to the newest, matching the listing's own order.
  let match: ArchivedSession | null = null;
  for (const { manifest } of await scanArchiveManifests()) {
    for (const e of manifest.sessions) {
      if (e.root === want) {
        match = e;
        break;
      }
      if (e.label === want && (!match || e.archived_at > match.archived_at)) {
        match = e;
      }
    }
    if (match && match.root === want) break;
  }
  if (!match) return false;
  const res = await unarchiveOne(match);
  if (!res.ok) throw new Error(res.err || "unarchive failed");
  void refreshDiscoveredWorktrees(ctx.sync);
  // The manifest changed, so push it the same way the archive path does.
  refreshOpenDialog(ctx.dockUi);
  return true;
}

// A module function with its state already supplied, for the plugin API.
function withState<S, A extends unknown[], R>(state: S, fn: (state: S, ...args: A) => R): (...args: A) => R {
  return (...args) => fn(state, ...args);
}

editor.exportPluginApi("orchestrator", {
  // The external sessions group's feed (`live_sessions.ts`).
  setExternalSessions: withState(ctx.dockUi, setExternalSessions),
  // `DiscoveryHost`: what the Everything dialog (`agent_discovery.ts`) needs.
  scanTargets: withState(ctx.machinesList, scanTargets),
  resumeArgv,
  openWorkspaceForm: withState(ctx.workspaceForm, openWorkspaceForm),
  addMachine: (done: (savedKey: string | null) => void) => openMachineDialog(ctx.machineDialog, null, done),
  runAgent,
  newWorkspace,
  listWorkspaces,
  workspaceOrder: withState(ctx.dockUi, workspaceOrder),
  getWorkspace,
  waitForState,
  focusWorkspace,
  renameWorkspace: withState(ctx.dockUi, apiRenameWorkspace),
  moveWorkspace: withState(ctx.dockUi, apiMoveWorkspace),
  listFolders: apiListFolders,
  createFolder: withState(ctx.dockUi, apiCreateFolder),
  renameFolder: withState(ctx.dockUi, apiRenameFolder),
  deleteFolder: withState(ctx.dockUi, apiDeleteFolder),
  stopWorkspace: apiStopWorkspace,
  archiveWorkspace: (target: string | number) => runLifecycle(target, "archive"),
  deleteWorkspace: (target: string | number) => runLifecycle(target, "delete"),
  listArchived: apiListArchived,
  unarchiveWorkspace: apiUnarchiveWorkspace,
  setDockView: withState(ctx.dockUi, apiSetDockView),
  setDockFilter: withState(ctx.dockUi, apiSetDockFilter),
  listExternalSessions: () => externalUnrepresented(ctx.external),
  openExternalSession: async (key: string): Promise<boolean> => {
    if (!liveByKey(ctx.external, key)) return false;
    await openLiveSession(ctx.dockUi, key, { dive: true });
    return true;
  },
  externalSessionOpensOutside: (key: string) => {
    const s = liveByKey(ctx.external, key);
    const plan = s ? externalPlan(ctx.external, s) : null;
    if (plan?.kind !== "browser") return null;
    // No commands: the link is not one this editor opens (`isOpenableUrl`),
    // and the caller says so rather than offering to run nothing.
    return {
      where: plan.url.startsWith("claude://") ? "Claude Desktop" : "your browser",
      url: plan.url,
      commands: browserCommands(plan.url),
      quoting: onWindows() ? ("windows" as const) : ("posix" as const),
    };
  },
});

editor.on("widget_event", (e) => {
  // ---------------------------------------------------------------------
  // A workspace's placeholder page: the two things to do about a build that
  // has stalled, on the page that is reporting it. They are here rather than
  // in the dock because this is where the user already is — creating a
  // workspace takes them into it.
  // ---------------------------------------------------------------------
  const placeholderWindow = placeholderWindowOf(ctx.placeholders, e.panel_id);
  if (placeholderWindow !== undefined) {
    if (e.event_type !== "activate") return;
    if (e.widget_key === "placeholder-retry") retryPending(ctx.creator, placeholderWindow);
    else if (e.widget_key === "placeholder-dismiss") dismissPending(ctx.creator, placeholderWindow);
    return;
  }
  // ---------------------------------------------------------------------
  // Machines: the Add / Edit Machine dialog and the Machines list.
  // ---------------------------------------------------------------------
  if (routeMachineDialogEvent(ctx.machineDialog, e)) return;
  if (routeMachinesEvent(ctx.machinesList, e)) return;
  if (routeRepoDialogEvent(ctx.projectsDialog, e)) return;
  if (routeExplainEvent(ctx.explain, e)) return;
  if (routeHostKeyEvent(ctx.hostKey, e)) return;
  if (routeCreateFolderEvent(ctx.dockUi, e)) return;
  if (routeMainMenuEvent(ctx.dockUi, e)) return;
  if (routeDockMenuEvent(ctx.dockUi, e)) return;
  if (routeFormEvent(ctx.workspaceForm, e)) return;
  if (routeDockEvent(ctx.dockUi, e)) return;
});

// =============================================================================
// Lifecycle hook handlers
// =============================================================================

editor.on("window_created", () => {
  // The orchestrator's own new-session flow uses
  // `createWindowWithTerminal` (atomic — populates the window
  // before returning), so by the time this hook fires for one of
  // our spawns the session is already tracked. Other plugins or
  // host actions creating windows just need the dock to
  // refresh, and the server's reading of the new row.
  refreshOpenDialog(ctx.dockUi);
  applyReadings(ctx.activity);
});

editor.on("window_interaction", (args) => onWindowInteraction(ctx.dockUi, args));

editor.on("window_closed", (args) => {
  forgetWindowMachine(ctx.probes, args.id);
  // Deliberately does NOT clear the window's tombstone. The hook fires when
  // the host closes the window, but the plugin's `listWindows()` snapshot
  // may not have caught up yet — and a reconcile in that gap would see a
  // window with no tombstone and resurrect the row the user just deleted.
  // `reconcileSessions` retires each tombstone the moment the window is
  // genuinely absent from the snapshot, which is the same condition, read
  // from the source that actually decides.
  refreshOpenDialog(ctx.dockUi);
});

// Startup: re-surface any workspaces that were still being created when the
// editor last quit. They come back as paused placeholder rows the user
// resumes (Enter) or dismisses — nothing auto-runs (§ recoverPendingWorkspaces).
editor.on("ready", () => {
  // The dock's folders are the workspace server's.
  ctx.dockStore.onServerChange = () => refreshDockTree(ctx.dockUi);
  syncDockServer(ctx.dockStore)
    .then(() => applyReadings(ctx.activity))
    .catch((e) => editor.warn(`orchestrator: the dock's folders: ${e}`));
  syncWorktreeRefreshTimer(ctx.sync);
  void loadDetectionRules(ctx.agentState, true);
  recoverPendingWorkspaces(ctx.creator);
  // Blurred, so the keyboard stays with the editor. Whether it opens is the
  // host's call (`orchestrator.manifest.json`, what the user left, and never
  // on a file launch); the column is already carved, and the mount fills it.
  if (editor.dockOpen()) {
    showDockUnfocused(ctx.dockUi);
  }
});

editor.on("config_changed", () => onConfigChanged(ctx.dockUi));

editor.on("workspace_server_event", (args) => {
  const ev = args.event as { ev: string; [key: string]: unknown };
  // A download of the detection rules finished.
  if (ev.ev === "detection.rules") {
    adoptDetectionRules(ctx.agentState, ev as unknown as DetectionReport);
    refreshOpenDialog(ctx.dockUi);
    return;
  }
  onWorkspaceServerEvent(ctx.dockStore, ev);
});

editor.on("active_window_changed", () => onActiveWindowChanged(ctx.dockUi));

editor.on("resize", () => onResize(ctx.dockUi));


// =============================================================================
// Commands
// =============================================================================

registerHandler("orchestrator_open", () => openWorkspaceSearch(ctx.dockUi));
registerHandler("orchestrator_new", () => startNewSession());

// `terminalBypass: true` keeps these commands reachable from a
// keyboard-focused terminal pane — a user with `Ctrl+O` bound to
// `Orchestrator: Open` shouldn't need to first hit `Ctrl+Space` to
// exit terminal mode to switch sessions. The bypass routes the
// key past `TerminalModeInputHandler` (which would otherwise
// forward it to the PTY child) and dispatches the action
// directly.
editor.registerCommand(
  "%cmd.open",
  "%cmd.open_desc",
  "orchestrator_open",
  null,
  { terminalBypass: true },
);
editor.registerCommand(
  "%cmd.machines",
  "%cmd.machines_desc",
  "orchestrator_machines",
  null,
  { terminalBypass: true },
);
editor.registerCommand(
  "%cmd.repositories",
  "%cmd.repositories_desc",
  "orchestrator_repositories",
  null,
  { terminalBypass: true },
);
editor.registerCommand(
  "%cmd.new",
  "%cmd.new_desc",
  "orchestrator_new",
  null,
  { terminalBypass: true },
);
editor.registerCommand(
  "%cmd.dock_toggle",
  "%cmd.dock_toggle_desc",
  "orchestrator_dock_toggle",
  null,
  { terminalBypass: true },
);
editor.registerCommand(
  "%cmd.move",
  "%cmd.move_desc",
  "orchestrator_move",
  null,
  { terminalBypass: true },
);

registerHandler("orchestrator_explain", () => explainSelected(ctx.dockUi));
editor.registerCommand("%cmd.explain", "%cmd.explain_desc", "orchestrator_explain", null, {
  terminalBypass: true,
});
registerHandler("orchestrator_reload_rules", () => {
  void loadDetectionRules(ctx.agentState, true).then((r) => {
    const loaded = editor.t("explain.rules_loaded", { version: String(r.version), source: r.source });
    const bad = rulesFileProblem(ctx.agentState);
    editor.setStatus(bad !== null ? editor.t("explain.rules_bad", { path: bad, loaded }) : loaded);
    refreshOpenDialog(ctx.dockUi);
  });
});
editor.registerCommand("%cmd.reload_rules", "%cmd.reload_rules_desc", "orchestrator_reload_rules", null, {
  terminalBypass: true,
});

registerHandler("orchestrator_jump", () => jumpToAttention(ctx.attention));
editor.registerCommand("%cmd.jump", "%cmd.jump_desc", "orchestrator_jump", null, {
  terminalBypass: true,
});
registerHandler("orchestrator_jump_back", () => jumpBack(ctx.attention));
editor.registerCommand("%cmd.jump_back", "%cmd.jump_back_desc", "orchestrator_jump_back", null, {
  terminalBypass: true,
});

registerHandler("orchestrator_run_agent", () => openForm(ctx.workspaceForm, { target: "current" }));
editor.registerCommand(
  "%cmd.run_agent",
  "%cmd.run_agent_desc",
  "orchestrator_run_agent",
  null,
  { terminalBypass: true },
);

// View ▸ Orchestrator Dock — the menu route to the same toggle as the
// command, the `toggle_dock_focus` accelerator, and the dock's own title-bar
// `[ × ]`. It sits directly under "File Explorer" because the two are the
// editor's two side panels and users look for them together.
//
// Both anchors are stable ids rather than rendered text: `"View"` is the
// menu's `id` and `"toggle_file_explorer"` is the neighbouring row's action,
// so the placement holds in every locale. The `dock` checkbox is a
// host-computed menu-context key ("a dock panel is mounted"), which keeps
// the checkmark honest even when the dock is closed by a route the plugin
// didn't initiate.
editor.addMenuItem({
  menu: "View",
  label: editor.t("menu.dock"),
  action: "orchestrator_dock_toggle",
  checkbox: "dock",
  after: "toggle_file_explorer",
});
