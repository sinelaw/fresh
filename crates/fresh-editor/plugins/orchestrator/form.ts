/// <reference path="../lib/fresh.d.ts" />

// The New Workspace form: the agent, the prompt, where it runs (machine,
// project, folder or worktree), and Launch; also the Projects dialog's way
// back to it, and its completion and input history.

import { type AgentEntry } from "../lib/agent_registry.ts";
import { type FormSeed } from "../lib/discovery.ts";
import { liveBranchName } from "../lib/live_sessions.ts";
import { machinePicker } from "../lib/pickers.ts";
import { FloatingWidgetPanel, type WidgetEvt, type WidgetSpec, button, col, dropdown, endRow, label, labeledSection, radio, row, spacer, text, textInputChar, toggle } from "../lib/widgets.ts";
import { type AgentPreset, agentPresets } from "./agents.ts";
import { freeWorktreeName, startPendingWorkspace } from "./create.ts";
import { type AgentOptionInputs, type CaptureResult, buildK8sSpec, buildLocalSpec, buildSshSpec } from "./create_spec.ts";
import { rememberTeleport } from "./external.ts";
import { type NewSessionForm, type RunAgentTarget, type WorkspaceForm } from "./form_state.ts";
import { activeAgentEntry, buildFormSpec, folderKnownRepo, formDefaultSessionName, formFolderPath, formIsSubmittable, formMachineKey, formMainClone, formNeedsPlace, formRepo, formRepoBlocker, localProjectDefault, machineOptions, projectPickIndex, promptApplies } from "./form_view.ts";
import { FORM_HEIGHT_PCT, FORM_WIDTH_PCT, fieldOf } from "./form_widgets.ts";
import { classifyWorktree, detectDefaultBranchWithFallback, gitRefusal, pathIsInsideGitWorkTree, resolveCanonicalRepoRoot } from "./git.ts";
import { HISTORY_FIELDS, type HistoryField, readHistory } from "./history.ts";
import { openMachineDialog } from "./machine_dialog.ts";
import { REMOTE_CREATE_TIMEOUT_S, REMOTE_PROBE_TIMEOUT_S, invalidateMachines, machineById, probeRemoteGit, sshTargetParts } from "./machines.ts";
import { claimAutoSessionName, nextAutoSessionName } from "./names.ts";
import { renameWorkspace } from "./placeholder.ts";
import { type FormLink, type PlaceHost, detachPlace, dropPlace, handlePlaceEvent, newPlaceAsk, openRepositoriesDialog, placeGo, renderRepoDialog } from "./projects_dialog.ts";
import { cloneTarget, invalidateRepositories, loadRepositories, machineKeySshArgv, repoById, upsertRepository } from "./repositories.ts";
import { type RunAgentLaunchOpts, launchAgentInCurrentWorkspace } from "./run_agent.ts";
import { getSession } from "./sessions.ts";
import { remoteShellPath } from "./shell.ts";
import { isLocalDir } from "./ssh.ts";
import { type CompletionItem, type Field, type FormBackend, type Machine, type RemoteWorktreePlan } from "./types.ts";
import { expandHome, hostCursor, shQuote, tildePath, utf8Len } from "./util.ts";

const editor = getEditor();

export const NEW_SESSION_MODE = "orchestrator-new-form";

/// Which of the form's controls holds the keyboard — the host's fact,
/// read when a binding needs it (the history arrows).
export function formFocusedKey(wf: WorkspaceForm): string {
  return wf.formPanel?.focusKey() ?? "";
}

/// Map a focused widget key to its history field, or null if the
/// key isn't a history-bearing input.
export function focusToHistoryField(focusKey: string): HistoryField | null {
  return (HISTORY_FIELDS as readonly string[]).includes(focusKey)
    ? (focusKey as HistoryField)
    : null;
}

/// Walk the history of `field` by `delta` (-1 = older / ↑, +1 =
/// newer / ↓). Updates the form's value, cursor, and history
/// cursor in place. No-op when the history is empty (or when ↓
/// is hit past the bottom of the stack).
export function walkHistory(wf: WorkspaceForm, field: HistoryField, delta: -1 | 1): void {
  if (!wf.form) return;
  const history = readHistory(field);
  if (history.length === 0) return;
  const slot = formSlot(wf, field);
  if (!slot) return;

  const curr = wf.form.historyCursor[field];
  let next = curr + delta; // -1 → 0 for first ↑

  if (next < -1) {
    // Already at the draft slot, ↓ does nothing more.
    return;
  }
  if (next >= history.length) {
    // Past the oldest entry — stay put.
    return;
  }

  if (curr === -1 && delta === -1) {
    // First ↑: save the in-progress draft so the user can ↓
    // back to whatever they were typing.
    wf.form.historyDraft[field] = slot.value;
  }

  if (next === -1) {
    // ↓ off the top of the stack → restore the saved draft.
    slot.value = wf.form.historyDraft[field];
  } else {
    slot.value = history[next];
  }
  slot.cursor = utf8Len(slot.value);
  wf.form.historyCursor[field] = next;

  // Sync the rendered widget so cursor + value match (the host
  // tracks text input state separately from the spec).
  if (wf.formPanel) {
    wf.formPanel.setValue(field, slot.value, slot.cursor);
  }
  // Re-probe defaults if the user just rolled history into the
  // Project Path field.
  if (field === "project_path") scheduleProjectPathReprobe(wf);
  renderForm(wf);
}

export function formSlot(wf: WorkspaceForm, field: HistoryField): Field | null {
  if (!wf.form) return null;
  switch (field) {
    case "project_path": return wf.form.projectPath;
    case "name": return wf.form.name;
    case "cmd": return wf.form.cmd;
    case "branch": return wf.form.branch;
  }
}

// Apply a dropdown choice: a normal preset fills the command field; the
// "custom…" entry reveals that field and moves focus to it so the user can
// type, leaving any existing text in place.
export function applyAgentPreset(wf: WorkspaceForm, p: AgentPreset): void {
  if (!wf.form) return;
  if (p.custom) {
    wf.form.agentCustom = true;
    // Focus must be set *after* the re-render — the field has to exist
    // before it can be focused, and re-mounting the spec resets host focus.
    renderForm(wf);
    wf.formPanel?.setFocusKey("cmd");
    return;
  }
  wf.form.agentCustom = false;
  wf.form.cmd.value = p.cmd;
  wf.form.cmd.cursor = utf8Len(p.cmd);
  // The Text widget's content is host-authoritative; push the new value into
  // it (re-rendering the spec alone won't change an already-mounted input).
  wf.formPanel?.setValue("cmd", wf.form.cmd.value, wf.form.cmd.cursor);
  renderForm(wf);
}

// The key of the one Project Path field, whichever backend it roots.
export function pathFieldKey(backend: FormBackend): string {
  switch (backend) {
    case "local":
    case "devcontainer":
      return "project_path";
    case "ssh":
      return "ssh_path";
    case "kubernetes":
      return "k8s_workspace";
  }
}

// The ssh argv for a form's current connection, up to and including the
// destination: what a remote command is appended to. `BatchMode` so a host
// that wants a password fails instead of hanging on a prompt no dialog can
// answer, and a connect timeout so an unreachable one does not wedge the
// form.
//
// **A machine saved from a `~/.ssh/config` host keeps the alias as its
// target**, so ssh still matches the `Host` block and applies every directive
// in it (`IdentityFile`, `ProxyJump`, …), not just the three the Machines
// dialog shows. The probe, the worktree and the session all reach the host by
// this one route and cannot disagree about how.
export function formSshArgv(wf: WorkspaceForm, f: NewSessionForm, connectTimeout: number): string[] | null {
  return f.machineId ? machineKeySshArgv(wf.projects, f.machineId, connectTimeout) : null;
}

// Point the backend's path slot at the repository's main clone on the chosen
// machine (or where a new one would go), and re-ask the probes about it. The
// slot is what the create reads, so a repository launch goes through exactly
// the folder path below it.
export function syncRepoPath(wf: WorkspaceForm): void {
  if (!wf.form) return;
  const r = formRepo(wf, wf.form);
  if (!r) return;
  const p = formMainClone(wf, wf.form) || cloneTarget(r, formMachineKey(wf, wf.form) ?? "local");
  const slot = fieldOf(p);
  if (wf.form.backend === "ssh") {
    wf.form.sshPath = slot;
    scheduleRemoteReprobe(wf);
  } else if (wf.form.backend === "kubernetes") {
    wf.form.k8sWorkspace = slot;
  } else {
    wf.form.projectPath = slot;
    scheduleProjectPathReprobe(wf);
  }
}

// Leaving a repository for `Folder…`: the path slots go back to their
// defaults so the folder field starts where a plain launch would.
export function clearRepoPath(wf: WorkspaceForm): void {
  if (!wf.form) return;
  wf.form.projectPath = fieldOf("");
  wf.form.sshPath = fieldOf("");
  wf.form.k8sWorkspace = fieldOf("");
  wf.formPanel?.setValue(pathFieldKey(wf.form.backend), "", 0);
  scheduleProjectPathReprobe(wf);
  scheduleRemoteReprobe(wf);
}

// Back from Add Machine to the New Workspace form, on the machine just saved
// (or on whatever it was on, after a cancel): the form as it was, when it was
// set aside rather than closed.
export function backToFormFromMachine(wf: WorkspaceForm, savedKey: string | null): void {
  if (savedKey !== null) wf.pendingFormMachine = { kind: "option", key: savedKey };
  if (resumeSuspendedForm(wf)) return;
  // A rejoin whose machine had to be added first, then was not: opening the
  // form anyway would put the session on whatever machine was last used.
  // Nothing is launched.
  if (savedKey === null && wf.pendingFormPrefill) {
    wf.pendingFormPrefill = null;
    return;
  }
  wf.dock.markBlurred();
  openForm(wf);
}

// --- The launch form, set aside while another dialog runs -------------------
//
// `Use an existing clone…`, `Manage repositories…` and `Save as repository`
// leave the form for the Repositories dialog and come back to it. The form's
// state is kept whole across that trip — the prompt, the agent, every field —
// and the form is re-mounted on it rather than rebuilt from defaults.

export function suspendForm(wf: WorkspaceForm): void {
  if (!wf.form || !wf.formPanel) return;
  closeCompletion(wf);
  wf.suspendedForm = wf.form;
  wf.formPanel.unmount();
  wf.formPanel = null;
  wf.form = null;
}

// Bring the set-aside form back; false when there is none.
export function resumeSuspendedForm(wf: WorkspaceForm): boolean {
  const f = wf.suspendedForm;
  if (!f) return false;
  wf.suspendedForm = null;
  invalidateRepositories(wf.projects);
  invalidateMachines(wf.machines);
  wf.form = f;
  wf.formPanel = new FloatingWidgetPanel();
  // A machine saved on the way (Add Machine) is where the form goes back to.
  if (wf.pendingFormMachine !== undefined) seedFormMachine(wf);
  syncRepoPath(wf);
  mountFormPanel(wf);
  if (f.backend === "local") void probeProjectPathDefaults(wf);
  else scheduleRemoteReprobe(wf);
  return true;
}

// =============================================================================
// The Projects dialog (orchestrator/projects_dialog.ts), as opened from the
// palette and from the form, and what it may do with the form.
// =============================================================================

// The form as a Projects dialog opened from the palette may use it.
export function formLink(wf: WorkspaceForm): FormLink {
  return {
    openOn: (repoId, machineKey) => {
      wf.pendingFormRepo = repoId;
      wf.pendingFormMachine = { kind: "option", key: machineKey };
      wf.dock.markBlurred();
      openForm(wf);
    },
    redraw: () => renderForm(wf),
  };
}

// The same for a dialog opened from the form, which is set aside until the
// dialog closes.
function setAsideFormLink(wf: WorkspaceForm): FormLink {
  return {
    ...formLink(wf),
    setAside: {
      point: (repoId, machineKey) => {
        if (!wf.suspendedForm) return false;
        wf.suspendedForm.repoId = repoId;
        if (machineKey !== null) wf.pendingFormMachine = { kind: "option", key: machineKey };
        return true;
      },
      resume: () => {
        resumeSuspendedForm(wf);
      },
    },
  };
}

// Opened from the launch form: keep the form, come back to it.
export function openRepositoriesFromForm(wf: WorkspaceForm, repoId: string | null, machineKey: string | null): void {
  suspendForm(wf);
  openRepositoriesDialog(wf.projectsDialog, { repoId, machineKey, form: setAsideFormLink(wf) });
}

// `Save as project` on the form's folder: Add Project on that machine and
// folder, as a folder.
export function openAddRepositoryFromForm(wf: WorkspaceForm, path: string, machineKey: string | null): void {
  suspendForm(wf);
  openRepositoriesDialog(wf.projectsDialog, { machineKey, form: setAsideFormLink(wf), add: { from: "folder", path } });
}

export function applyMachinePick(wf: WorkspaceForm, index: number): void {
  if (!wf.form) return;
  const opts = machineOptions(wf);
  const o = opts[index];
  if (!o) return;
  wf.form.machinePick = index;
  wf.form.machineId = null;
  switch (o.kind) {
    case "local":
      wf.form.backend = "local";
      break;
    case "machine":
      wf.form.backend = o.machine!.kind;
      wf.form.machineId = o.machine!.id;
      break;
    case "devcontainer":
      wf.form.backend = "devcontainer";
      break;
  }
  wf.form.lastError = null;
  // A different machine is a different filesystem: the last answer belongs to
  // the host that gave it, so it is dropped rather than shown against the new
  // one, and a fresh probe is scheduled for whatever this is.
  wf.form.remoteIsGit = null;
  wf.form.remoteRepoRoot = "";
  wf.form.remoteDefaultBranch = "";
  wf.form.remoteProbeError = "";
  wf.form.remoteProbing = false;
  scheduleRemoteReprobe(wf);
  closeCompletion(wf);
}

/** Open the New Workspace form on `seed` with `prefill` filled in; how a
 *  discovered session is rejoined. The form, not a silent launch, so the
 *  reader sees what will run where and a connect gets its trust decision. */
export function openWorkspaceForm(
  wf: WorkspaceForm,
  seed: FormSeed,
  prefill: {
    projectPath: string;
    cmd: string;
    createWorktree?: boolean;
    /** The session's own name, for the workspace it becomes. */
    label?: string;
    /** The Claude cloud session this workspace is a teleported copy of. */
    teleportOf?: string;
  },
): void {
  wf.pendingFormPrefill = prefill;
  if (seed.kind === "option") {
    wf.pendingFormMachine = seed;
    wf.dock.markBlurred();
    openForm(wf);
    return;
  }
  // A machine that is not saved (an open window's host or pod): a workspace
  // runs only on a saved machine, so it is added first, prefilled, and the
  // form follows on Save.
  const template: Partial<Machine> = seed.kind === "ssh"
    ? { kind: "ssh", target: seed.target, name: sshTargetParts(seed.target).host }
    : { kind: "kubernetes", namespace: seed.namespace, pod: seed.pod, name: seed.pod };
  openMachineDialog(wf.machineDialog, null, (k) => backToFormFromMachine(wf, k), template);
}

export function seedFormMachine(wf: WorkspaceForm): void {
  if (!wf.form) return;
  const asked = wf.pendingFormMachine;
  wf.pendingFormMachine = undefined;
  if (asked === undefined) {
    const last = editor.getGlobalState("orchestrator.last_machine");
    if (typeof last === "string") pickMachineOption(wf, last);
    return;
  }
  // Only a saved machine reaches the form; `openWorkspaceForm` adds any other
  // first.
  if (asked.kind === "option") pickMachineOption(wf, asked.key);
}

/** Apply the `machineOptions()` entry with this key, if it is offered. */
export function pickMachineOption(wf: WorkspaceForm, key: string): void {
  const idx = machineOptions(wf).findIndex((o) => o.key === key);
  if (idx >= 0) applyMachinePick(wf, idx);
}

// The Machine control: the first row of WHERE, with `+ Add machine…` beside
// it — the shared Machine picker.
// Machines can be deleted while the form is open, so the stored pick is
// re-clamped before every draw rather than only where it was chosen.
export function clampMachinePick(wf: WorkspaceForm): void {
  if (!wf.form) return;
  const n = machineOptions(wf).length;
  if (wf.form.machinePick >= n || wf.form.machinePick < 0) applyMachinePick(wf, 0);
}

// Ask the remote whether the path it was given is a repository, and what it
// has checked out. Debounced by the caller and token-guarded like the local
// probe, because an ssh round trip easily outlives the keystroke that asked
// for it.
export async function probeRemoteProjectDefaults(wf: WorkspaceForm): Promise<void> {
  if (!wf.form || wf.form.backend !== "ssh" || wf.form.target !== "new") return;
  const token = ++wf.form.remoteProbeToken;
  const argv = formSshArgv(wf, wf.form, REMOTE_PROBE_TIMEOUT_S);
  const path = wf.form.sshPath.value.trim() || (wf.form.machineId ? machineById(wf.machines, wf.form.machineId)?.path || "" : "");
  if (!argv || !path) {
    wf.form.remoteIsGit = null;
    wf.form.remoteRepoRoot = "";
    wf.form.remoteDefaultBranch = "";
    wf.form.remoteProbeError = "";
    wf.form.remoteProbing = false;
    renderForm(wf);
    return;
  }
  wf.form.remoteProbing = true;
  renderForm(wf);
  const r = await probeRemoteGit(argv, path);
  if (!wf.form || wf.form.remoteProbeToken !== token) return;
  wf.form.remoteIsGit = r.isGit;
  wf.form.remoteRepoRoot = r.repoRoot;
  wf.form.remoteDefaultBranch = r.defaultBranch;
  wf.form.remoteProbeError = r.error;
  wf.form.remoteProbing = false;
  renderForm(wf);
}

/** Put a caller's directory into the slot this backend's Project Path reads
 *  (see `projectPathFields`). Empty is left alone so a session with no
 *  recorded directory falls back to the machine's default. */
export function applyPrefillPath(wf: WorkspaceForm, path: string): void {
  if (!wf.form || path === "") return;
  const slot = fieldOf(path);
  switch (wf.form.backend) {
    case "ssh":
      wf.form.sshPath = slot;
      break;
    case "kubernetes":
      wf.form.k8sWorkspace = slot;
      break;
    default:
      wf.form.projectPath = slot;
      break;
  }
}

export function formPlaceHost(wf: WorkspaceForm, f: NewSessionForm): PlaceHost {
  return {
    panel: () => (wf.form === f ? wf.formPanel : null),
    render: () => {
      if (wf.form !== f) return;
      renderForm(wf);
    },
    landed: () => {
      renderRepoDialog(wf.projectsDialog);
      renderForm(wf);
    },
    done: (saved) => {
      const visit = f.place?.visit ?? true;
      f.place = null;
      if (wf.form !== f) return;
      renderForm(wf);
      if (!saved) {
        wf.formPanel?.setFocusKey("create-visit");
        return;
      }
      // Now it's there: point the form at it, re-read it, and launch.
      syncRepoPath(wf);
      void (async () => {
        if (f.backend === "local") await probeProjectPathDefaults(wf);
        else if (f.backend === "ssh") await probeRemoteProjectDefaults(wf);
        if (wf.form !== f) return;
        renderForm(wf);
        await submitForm(wf, visit);
      })();
    },
  };
}

export function renderForm(wf: WorkspaceForm): void {
  if (!wf.form || !wf.formPanel) return;
  clampMachinePick(wf);
  wf.formPanel.update(buildFormSpec(wf));
}

// Where the dialog was last launched to, and whether its details fold was
// open: both come back on the next open, whichever entry point opens it.
export const LAUNCH_MODE_KEY = "orchestrator.last_launch_mode";

export const LAUNCH_DETAILS_KEY = "orchestrator.launch_details_open";

// The mode a fresh open lands on: the last one used. A caller that brings a
// workspace to create (a discovered session, a machine picked elsewhere) is
// asking for a new workspace whatever was used last.
export function initialLaunchTarget(wf: WorkspaceForm): RunAgentTarget {
  if (wf.pendingFormPrefill || wf.pendingFormMachine !== undefined) return "new";
  return editor.getGlobalState(LAUNCH_MODE_KEY) === "current" ? "current" : "new";
}

export const LAUNCH_PROJECT_KEY = "orchestrator.last_project";

// The Project a fresh open lands on: one asked for, else the last used (if it
// still exists), else `Folder…`. A discovered session brings a folder.
export function initialProjectRepo(wf: WorkspaceForm): string | null {
  const asked = wf.pendingFormRepo;
  wf.pendingFormRepo = null;
  if (asked && repoById(wf.projects, asked)) return asked;
  if (wf.pendingFormPrefill) return null;
  const last = editor.getGlobalState(LAUNCH_PROJECT_KEY);
  return typeof last === "string" && repoById(wf.projects, last) ? last : null;
}

export function openForm(wf: WorkspaceForm, options?: { target?: RunAgentTarget }): void {
  // One form at a time, whichever command asks: an open form is brought to the
  // front, and one set aside for the Repositories dialog comes back from there.
  // What a caller queued for a fresh form is dropped, not left for a later one.
  if (wf.form || wf.suspendedForm) {
    wf.pendingFormPrefill = null;
    wf.pendingFormMachine = undefined;
    wf.pendingFormRepo = null;
    if (wf.formPanel) editor.floatingPanelControl(wf.formPanel.id(), "focus", 0);
    return;
  }
  invalidateRepositories(wf.projects);
  // Same reason as `openMachinesDialog`: the Machine picker is built from the
  // saved machines, so re-read them rather than offer this session's cached
  // list — a machine added in another window is otherwise unreachable here.
  invalidateMachines(wf.machines);
  const storedCmd = editor.getGlobalState("orchestrator.last_cmd") as string | undefined;
  const lastCmd = storedCmd ?? "";
  wf.form = {
    // Defaults to creating a workspace; "Run Agent…" opens the same form
    // pre-switched to the current one.
    target: options?.target ?? initialLaunchTarget(wf),
    detailsOpen: editor.getGlobalState(LAUNCH_DETAILS_KEY) === true,
    repoId: initialProjectRepo(wf),
    folderOrigin: "",
    place: null,
    backend: "local",
    machineId: null,
    machinePick: 0,
    sshPath: fieldOf(""),
    k8sWorkspace: fieldOf(""),
    projectPath: fieldOf(""),
    name: fieldOf(""),
    // Prefill the last-used command as *actual* editable text (not a
    // placeholder), so the field value is the single source of truth: keep it,
    // edit it, or clear it to fall back to the backend default (a bare local
    // terminal, or — for SSH — the remote login shell). No hidden
    // "empty means reuse lastCmd" fallback at submit time.
    cmd: fieldOf(lastCmd),
    startPrompt: fieldOf(""),
    autoMode: false,
    // Teach the agent the Fresh CLI by default: the capability token is always
    // minted, so an agent that knows the `fresh` verbs is strictly more useful
    // out of the box. Only surfaces for agents with a systemPrompt strategy.
    teachFreshCli: true,
    branch: fieldOf(""),
    newBranch: fieldOf(""),
    agentCustom: storedCmd !== undefined && !agentPresets().some((p) => !p.custom && p.cmd === lastCmd.trim()),
    agentUnset: storedCmd === undefined,
    // Default checkbox state is `true` (the historical behaviour
    // of "always create a worktree"); the renderer demotes this
    // to `false` automatically when the resolved Project Path is
    // non-git.
    createWorktree: true,
    remoteIsGit: null,
    remoteRepoRoot: "",
    remoteDefaultBranch: "",
    remoteProbeError: "",
    remoteProbing: false,
    remoteProbeToken: 0,
    lastError: null,
    defaultProjectPath: "",
    projectPathIsGit: null,
    projectPathMissing: null,
    projectPathIsLinkedWorktree: null,
    defaultSessionName: "",
    defaultBranch: "",
    defaultBranchFallback: null,
    probeToken: 0,
    historyCursor: { project_path: -1, name: -1, cmd: -1, branch: -1 },
    historyDraft: { project_path: "", name: "", cmd: "", branch: "" },
    completion: { field: null, items: [], selectedIndex: 0, anchor: "", token: 0 },
  };
  // Rejoining a discovered session: no worktree, since the session's files
  // are already in that directory — unless the caller asks for one (a
  // teleport checks its branch out, which belongs in a tree of its own).
  const prefill = wf.pendingFormPrefill;
  wf.pendingFormPrefill = null;
  if (prefill) {
    wf.form.cmd = fieldOf(prefill.cmd);
    // The command is the choice: without this the Agent field still reads
    // "Choose an agent…" (no command was saved from a previous launch) and
    // the prefilled one is hidden behind it.
    wf.form.agentUnset = false;
    wf.form.createWorktree = prefill.createWorktree ?? false;
    wf.form.teleportOf = prefill.teleportOf;
    // An imported session keeps its name. With a worktree the name field
    // also names the worktree and its branch, so it gets a branch-safe
    // form of the name and the workspace is renamed to the name itself.
    if (prefill.label) {
      const name = wf.form.createWorktree ? liveBranchName(prefill.label) : prefill.label;
      wf.form.name = fieldOf(name);
      wf.form.prefillName = name;
      if (name !== prefill.label) wf.form.displayName = prefill.label;
    }
    wf.form.agentCustom = !agentPresets().some((pr) => !pr.custom && pr.cmd === prefill.cmd.trim());
  }
  wf.formPanel = new FloatingWidgetPanel();
  // A machine chosen elsewhere (`Machines ▸ New workspace here`, a machine
  // just added from this form) or the last one used opens the form on it.
  seedFormMachine(wf);
  // After the machine, because the backend decides which field holds the path.
  if (prefill) applyPrefillPath(wf, prefill.projectPath);
  syncRepoPath(wf);
  mountFormPanel(wf);
  // Kick off the placeholder probes (canonical repo root,
  // default branch, next session name) against the editor's
  // cwd. Each probe is async and re-renders on completion.
  void probeProjectPathDefaults(wf);
  // …and the remote one, for a form that opened straight onto a machine.
  scheduleRemoteReprobe(wf);
}

/// Mount (or re-mount) the form panel and land initial focus.
///
/// Re-mounted when the "Launch in" switch flips, because the frame *title*
/// is mount-time chrome: leaving it alone would keep a form that now creates
/// a workspace labelled "Run Agent". The form state itself is untouched, so
/// the agent, auto mode and prompt survive the flip; only focus moves, to the
/// first field of the shape the user just switched to.
export function mountFormPanel(wf: WorkspaceForm, focusKey?: string): void {
  if (!wf.form || !wf.formPanel) return;
  const creating = wf.form.target === "new";
  // The host shrinks the panel to its content, so the height is a ceiling
  // rather than a canvas. The width is set by the Project Path completion
  // list: the label column takes ~17 cells off every value, and a candidate
  // only shows whole — and an accepted one fits with its cursor — when ~95
  // cells are left for it (a macOS temp path with a directory name is 80).
  clampMachinePick(wf);
  wf.formPanel.mount(buildFormSpec(wf), {
    widthPct: FORM_WIDTH_PCT,
    heightPct: FORM_HEIGHT_PCT,
    // Reserve the `▸ ` focus-marker gutter: focus is then legible from
    // a plain terminal capture (driveable by automation) and the
    // layout stays constant as Tab moves focus between controls.
    focusMarker: true,
    // The form grid: labels right-aligned into one column so every value
    // cell opens on the same column (see `FORM_LABEL_W`).
    labelAlign: "right",
    // The dialog's title + border are now native modal-frame chrome
    // (drawn by the host around the WidgetSpec) rather than the in-body
    // "ORCHESTRATOR :: New Workspace" banner, and `closable` renders a
    // native `[×]` that dismisses via the same cancel path as Esc.
    title: creating ? editor.t("form.header_label") : editor.t("run_agent.title"),
    closable: true,
    mode: NEW_SESSION_MODE,
  });
  // The New-Session form is a global orchestrator feature too: center it
  // over the full screen (covering its own dimmed dock) rather than in the
  // chrome area beside the dock. A no-op when no dock is up.
  editor.floatingPanelControl(wf.formPanel.id(), "fullscreen", 1);
  // Mirror the host's focus cycle so Up/Down route to the right field's
  // history. Without an explicit focus the form would open on the Launch-in
  // switch and typing would go nowhere, so focus lands on the first input.
  // Land on the first thing the user actually wants to set: the agent when
  // running here (there is nothing else to fill in), the backend's first
  // input when creating a workspace. A caller that re-mounts mid-edit passes
  // `focusKey` to keep focus where the user left it — flipping the "Launch in"
  // switch must not fling focus away from the control just used, or the next
  // ←/→ silently lands on whatever inherited focus instead.
  // The prompt, when the agent takes one — typing it is the whole flow.
  const field = focusKey ?? (!wf.form.agentUnset && promptApplies(wf) ? "start_prompt" : "agent_dropdown");
  wf.formPanel.setFocusKey(field);
}

/// Resolve placeholders for the Project Path / Session Name /
/// Branch fields based on the *currently-effective* project
/// path: the user-typed value if any, else a local default
/// (the canonical-root probe runs against the latter). Re-runs
/// on every Project Path keystroke (debounced via the caller).
export async function probeProjectPathDefaults(wf: WorkspaceForm): Promise<void> {
  if (!wf.form) return;
  const token = ++wf.form.probeToken;
  const typedPath = wf.form.projectPath.value.trim();

  // (1) Default Project Path: only meaningful when the user
  //     hasn't typed anything. Resolve a local default → canonical
  //     root, fall back to the local default verbatim for non-git
  //     launches. `localProjectDefault()` keeps this on the local
  //     filesystem even when the active window is a remote session.
  if (!typedPath) {
    const localDefault = localProjectDefault(wf);
    const resolved = await resolveCanonicalRepoRoot(localDefault);
    if (!wf.form || wf.form.probeToken !== token) return;
    wf.form.defaultProjectPath = resolved || localDefault;
  } else {
    // User typed a path: that IS the project, no canonical
    // resolution needed. Defaults that depend on it (session
    // name, default branch) still need to run against it below.
    wf.form.defaultProjectPath = typedPath;
  }

  // (2) Is-inside-work-tree probe drives the worktree checkbox. Expanded,
  //     because the probe execs git directly: an unexpanded `~/src/repo`
  //     fails, reads as "not a git path", and disables the worktree toggle on
  //     a repo that plainly is one.
  const effectivePath = expandHome(typedPath || wf.form.defaultProjectPath);
  const isGit = await pathIsInsideGitWorkTree(effectivePath);
  if (!wf.form || wf.form.probeToken !== token) return;
  wf.form.projectPathIsGit = isGit;
  // Opening the form on this project is asking for a workspace of it, and
  // only git can tell what it offers. A path half typed asks nothing.
  if (!isGit && !typedPath && wf.form.backend === "local") {
    await gitRefusal(effectivePath);
    if (!wf.form || wf.form.probeToken !== token) return;
  }
  // A missing folder also reads as "not git", which would show the plan for a
  // plain folder; this is what tells the two apart.
  const here = await isLocalDir(effectivePath);
  if (!wf.form || wf.form.probeToken !== token) return;
  wf.form.projectPathMissing = !here;
  // The folder's origin, so a clone of a known repository can say so.
  if (isGit) {
    const o = await editor.spawnHostProcess("git", ["-C", effectivePath, "remote", "get-url", "origin"]);
    if (!wf.form || wf.form.probeToken !== token) return;
    wf.form.folderOrigin = o.exit_code === 0 ? (o.stdout || "").trim() : "";
  } else {
    wf.form.folderOrigin = "";
  }

  // (2b) Existing-linked-worktree detection. When the path is a
  //      worktree created by `git worktree add` (not the repo's main
  //      checkout), default the checkbox to *unchecked* so the
  //      natural action is to attach to it. Only flip on the
  //      detection transition so we don't fight a user who
  //      deliberately re-checks "create a new worktree".
  const wasLinked = wf.form.projectPathIsLinkedWorktree;
  if (isGit) {
    const info = await classifyWorktree(effectivePath);
    if (!wf.form || wf.form.probeToken !== token) return;
    wf.form.projectPathIsLinkedWorktree = info?.isLinked === true;
  } else {
    wf.form.projectPathIsLinkedWorktree = false;
  }
  if (wf.form.projectPathIsLinkedWorktree && wasLinked !== true) {
    wf.form.createWorktree = false;
  }

  // (3) Default branch + session name probes only make sense on
  //     a git path. On non-git, leave both empty (the renderer
  //     surfaces a "no git — N/A" branch placeholder, and the
  //     session name still works against the counter alone).
  if (isGit) {
    const [{ ref, fallback }, sessionName] = await Promise.all([
      detectDefaultBranchWithFallback(effectivePath),
      nextAutoSessionName(effectivePath),
    ]);
    if (!wf.form || wf.form.probeToken !== token) return;
    wf.form.defaultBranch = ref;
    wf.form.defaultBranchFallback = fallback;
    wf.form.defaultSessionName = sessionName;
  } else {
    // Non-git: still surface a numeric placeholder for Session
    // Name so the user sees what an empty submit will produce.
    // `nextAutoSessionName` falls back cleanly when the refs
    // probe fails (no git → empty set → counter+1).
    const sessionName = await nextAutoSessionName(effectivePath);
    if (!wf.form || wf.form.probeToken !== token) return;
    wf.form.defaultBranch = "";
    wf.form.defaultBranchFallback = null;
    wf.form.defaultSessionName = sessionName;
  }
  renderForm(wf);
}

/// The user trusted a project, or stopped trusting it: what git may say about
/// the form's one is not what it was.
export function onFormTrustChanged(wf: WorkspaceForm): void {
  if (wf.form?.backend === "local") void probeProjectPathDefaults(wf);
}

/// Schedule a debounced re-probe after the user changes the
/// Project Path field. 200ms feels snappy without spawning a
/// git subprocess on every keystroke. QuickJS has no
/// `setTimeout` — `editor.delay(ms)` is the async-sleep
/// primitive; the `probeToken` already enforces "only the
/// latest scheduled probe wins" so back-to-back keystrokes
/// collapse cleanly without an explicit timer handle.
export function scheduleProjectPathReprobe(wf: WorkspaceForm): void {
  if (!wf.form) return;
  // Whatever the last probe said was about the previous path.
  wf.form.projectPathMissing = null;
  const token = ++wf.form.probeToken;
  void editor.delay(200).then(() => {
    if (!wf.form || wf.form.probeToken !== token) return;
    void probeProjectPathDefaults(wf);
  });
}

/// The same, for the remote path — with a longer settle, because each of
/// these is a connection rather than a `stat`. The machine control and the
/// connection fields feed it too: changing the host changes the answer as
/// surely as changing the path does.
export function scheduleRemoteReprobe(wf: WorkspaceForm): void {
  if (!wf.form || wf.form.backend !== "ssh") return;
  const token = ++wf.form.remoteProbeToken;
  void editor.delay(500).then(() => {
    if (!wf.form || wf.form.remoteProbeToken !== token) return;
    void probeRemoteProjectDefaults(wf);
  });
}

// =============================================================================
// Inline-dropdown completion (Phase 7)
//
// For Project Path and Branch we render a `list` below the input
// when the candidate set is non-empty. Candidates are fetched
// asynchronously (filesystem read for paths, git for branches);
// the `completion.token` makes only the freshest fetch's result
// land — same pattern as the project-path is-git probe.
// =============================================================================

export const COMPLETION_MAX_ITEMS = 50;

/// Fire a fresh fetch of completion candidates for the named
/// field. Stale fetches (older `token`) discard their results
/// on completion. Caller is responsible for re-rendering once
/// the fetch lands — `setCompletionItems` does that.
export function scheduleCompletionRefresh(
  wf: WorkspaceForm,
  field: "project_path" | "branch",
): void {
  if (!wf.form) return;
  const anchor = wf.form[field === "project_path" ? "projectPath" : "branch"].value;
  const token = ++wf.form.completion.token;
  wf.form.completion.field = field;
  wf.form.completion.anchor = anchor;
  // Path completion reads the folder at once, no debounce, so Tab
  // pressed right after the last keystroke picks from the up-to-date
  // candidate list rather than a stale one — with a debounce, typing
  // "repo" + Tab accepted the *previous* prefix's top match (e.g.
  // "Desktop") because the popup hadn't refreshed yet. (In the editor the
  // read answers before the next key is handled.)
  if (field === "project_path") {
    void computePathCompletions(wf, anchor).then((items) => {
      if (!wf.form || wf.form.completion.token !== token) return;
      setCompletionItems(wf, field, items);
    });
    return;
  }
  // Branch completion shells out to `git for-each-ref` — that
  // *is* async, so a sync flush isn't possible. Keep the
  // 150ms debounce so we coalesce rapid typing into a single
  // subprocess invocation; Tab during the gap accepts the
  // last known list, which is the same behaviour `bash`'s
  // tab completion exhibits while a long-running compspec is
  // catching up.
  void editor.delay(150).then(async () => {
    if (!wf.form || wf.form.completion.token !== token) return;
    const items = await fetchBranchCompletions(wf, anchor);
    if (!wf.form || wf.form.completion.token !== token) return;
    setCompletionItems(wf, field, items);
  });
}

/// The folders and files under the typed path's parent that complete it.
export async function computePathCompletions(wf: WorkspaceForm, typed: string): Promise<string[]> {
  const slashIdx = typed.lastIndexOf("/");
  let parent: string;
  let basename: string;
  if (slashIdx < 0) {
    // Empty field: list the local default's siblings, not the active
    // (possibly remote) window's cwd — the Project Path is always local.
    parent = typed ? "." : localProjectDefault(wf);
    basename = typed;
  } else if (slashIdx === 0) {
    parent = "/";
    basename = typed.slice(1);
  } else {
    parent = typed.slice(0, slashIdx);
    basename = typed.slice(slashIdx + 1);
  }
  // Expanded for the lookup only: the rows below keep the *typed* prefix, so
  // accepting one leaves `~/src/…` in the field rather than rewriting it to an
  // absolute path the user did not type. Everything that turns the field into
  // a real path expands it the same way.
  const entries = await editor.readDirAsync(editor.localPath(expandHome(parent)));
  const matches = entries
    .filter((e) => !basename || e.name.startsWith(basename))
    .filter((e) => !e.name.startsWith(".") || basename.startsWith("."));
  matches.sort((a, b) => {
    if (a.is_dir !== b.is_dir) return a.is_dir ? -1 : 1;
    return a.name.localeCompare(b.name);
  });
  const prefix = parent.endsWith("/") ? parent : `${parent}/`;
  return matches.map((e) => `${prefix}${e.name}${e.is_dir ? "/" : ""}`);
}

export function setCompletionItems(
  wf: WorkspaceForm,
  field: "project_path" | "branch",
  items: string[],
): void {
  if (!wf.form) return;
  // Compose the popup row list: live completion candidates
  // first (regular `kind: undefined`), then any history entries
  // for this field that aren't already in the live list,
  // marked `kind: "history"` so the host renders them with the
  // `↶` marker + italic. Duplicate suppression keeps the popup
  // from showing the same path twice when a candidate happens
  // to match a previous submission.
  const live: CompletionItem[] = items
    .slice(0, COMPLETION_MAX_ITEMS)
    .map((value) => ({ value }));
  const histField = focusToHistoryField(field);
  let composed: CompletionItem[] = live;
  if (histField) {
    const seen = new Set(live.map((i) => i.value));
    const historyRows: CompletionItem[] = readHistory(histField)
      .filter((v) => !seen.has(v))
      .slice(0, COMPLETION_MAX_ITEMS)
      .map((value) => ({ value, kind: "history" as const }));
    composed = [...live, ...historyRows].slice(0, COMPLETION_MAX_ITEMS);
  }
  wf.form.completion.field = field;
  wf.form.completion.items = composed;
  wf.form.completion.selectedIndex = 0;
  // Push the candidate list to the host's Text-widget instance
  // state. The host repaints the popup chrome (dim separator,
  // side borders, selected-row highlight) on its own — the
  // plugin doesn't need to drive a re-render.
  if (wf.formPanel) {
    wf.formPanel.setCompletions(field, wf.form.completion.items);
  }
}

export function closeCompletion(wf: WorkspaceForm): void {
  if (!wf.form) return;
  if (wf.form.completion.field === null && wf.form.completion.items.length === 0) {
    return;
  }
  const prevField = wf.form.completion.field;
  wf.form.completion.field = null;
  wf.form.completion.items = [];
  wf.form.completion.selectedIndex = 0;
  wf.form.completion.token += 1; // invalidate any in-flight fetch
  // Mirror the close in host instance state so its popup goes
  // away in the same frame. Without this the host would keep
  // painting the candidate list until the next spec push
  // happened to land for this widget.
  if (wf.formPanel && prevField) {
    wf.formPanel.setCompletions(prevField, []);
  }
}

// The branch, remote-branch and tag names of the form's project, read on the
// machine the project is on: locally for a local form, over ssh for an ssh
// one. A Kubernetes form has none to offer. `null` when they can't be read.
export async function formRefNames(wf: WorkspaceForm, f: NewSessionForm): Promise<string | null> {
  const refArgs = ["for-each-ref", "--format=%(refname:short)", "refs/heads/", "refs/remotes/", "refs/tags/"];
  if (f.backend === "local") {
    const projectPath = expandHome(f.projectPath.value.trim() || f.defaultProjectPath);
    if (!projectPath || f.projectPathIsGit === false) return null;
    const r = await editor.spawnHostProcess("git", ["-C", projectPath, ...refArgs]);
    return r.exit_code === 0 ? r.stdout : null;
  }
  if (f.backend === "ssh") {
    const path = f.remoteRepoRoot || f.sshPath.value.trim();
    const argv = formSshArgv(wf, f, REMOTE_PROBE_TIMEOUT_S);
    if (!path || !argv || f.remoteIsGit === false) return null;
    const r = await editor.spawnHostProcess("ssh", [
      ...argv,
      `git -C ${remoteShellPath(path)} ${refArgs.map(shQuote).join(" ")}`,
    ]);
    return r.exit_code === 0 ? r.stdout : null;
  }
  return null;
}

/// List the project's local + remote branches and tags via
/// `git for-each-ref` (one subprocess instead of three). Filter
/// by substring of the typed value — branch names commonly
/// carry slash-separated prefixes (`feat/`, `release/`) that
/// the user often doesn't type first.
export async function fetchBranchCompletions(wf: WorkspaceForm, typed: string): Promise<string[]> {
  if (!wf.form) return [];
  const refs = await formRefNames(wf, wf.form);
  if (refs === null) return [];
  const lines = (refs || "")
    .split(/\r?\n/)
    .map((l) => l.trim())
    .filter((l) => l.length > 0 && l !== "origin/HEAD");
  const needle = typed.toLowerCase();
  const matches = needle
    ? lines.filter((l) => l.toLowerCase().includes(needle))
    : lines;
  // Dedup the common `origin/<branch>` vs `<branch>` pair when
  // the local copy exists. Prefer the local short name; drop the
  // origin alias unless the user explicitly typed `origin`.
  const local = new Set(matches.filter((l) => !l.includes("/")));
  const wantsOrigin = needle.startsWith("origin/");
  const filtered = matches.filter((l) => {
    if (!wantsOrigin && l.startsWith("origin/")) {
      const bare = l.slice("origin/".length);
      if (local.has(bare)) return false;
    }
    return true;
  });
  // Stable order: exact-match-first, then prefix-match, then
  // substring; ties broken by length so shorter names surface.
  filtered.sort((a, b) => {
    const ascore = a.toLowerCase() === needle ? 0 : a.toLowerCase().startsWith(needle) ? 1 : 2;
    const bscore = b.toLowerCase() === needle ? 0 : b.toLowerCase().startsWith(needle) ? 1 : 2;
    if (ascore !== bscore) return ascore - bscore;
    return a.length - b.length || a.localeCompare(b);
  });
  return filtered;
}

export function closeForm(wf: WorkspaceForm): void {
  detachPlace(wf.form?.place);
  if (wf.formPanel) {
    wf.formPanel.unmount();
    wf.formPanel = null;
  }
  wf.form = null;
}

// Cancel path: tear down the form. A dock mounted underneath gets the
// keyboard back from the host.
export function cancelForm(wf: WorkspaceForm): void {
  closeForm(wf);
}

// =============================================================================
// Non-blocking workspace creation
//
// Submitting the New-Workspace form no longer blocks the editor behind a
// modal "Creating…/Connecting…" view. Instead the form's inputs are captured
// into a self-contained `CreateSpec`, the form closes, and a synthetic
// placeholder row appears in the dock — "Creating…" for a local worktree,
// "Connecting…" for a remote host that may not even be reachable yet. The
// real work runs in the background; the user is free to switch to any other
// workspace meanwhile. On success the placeholder is dropped and the real
// live window takes its place; on failure the row flips to an error state
// offering retry / dismiss.
//
// Remote attaches are *serialised*: the host's `cancelRemoteAgent()` cancels
// EVERY in-flight connect, so two concurrent background attaches could not be
// cancelled independently. Remote placeholders therefore run one at a time
// through `remoteCreateQueue` / `remoteInFlightId`. Local creates have no such
// constraint and run immediately, in parallel.
//
// Still-creating specs are persisted (`savePendingSpecs`) so a quit + restart
// re-surfaces them as resumable ("paused") rows via `recoverPendingWorkspaces`
// on the `ready` hook.
// =============================================================================

/// The worktree plan for the form's current state, or `null` when there is
/// nothing to make: the toggle is off, the host said it is not a repository,
/// or this is not an ssh create.
///
/// **Only a refusal the remote actually made stops it.** `remoteIsGit` is
/// `null` while the probe is in flight and when it never connected, and
/// refusing on the strength of a probe that failed to ask would be this side
/// deciding the question. A host unreachable while the user typed may be
/// reachable now, so an unanswered probe still plans; the remote's own `git
/// rev-parse` is the one that gets to say no, and its error lands on the row.
export function remoteWorktreePlan(wf: WorkspaceForm, f: NewSessionForm, name: string): RemoteWorktreePlan | null {
  if (f.backend !== "ssh" || f.target !== "new" || !f.createWorktree) return null;
  if (f.remoteIsGit === false) return null;
  const ssh = formSshArgv(wf, f, REMOTE_CREATE_TIMEOUT_S);
  const path = f.sshPath.value.trim() || (f.machineId ? machineById(wf.machines, f.machineId)?.path || "" : "");
  if (!ssh || !path) return null;
  return {
    ssh,
    path,
    name,
    base: f.branch.value.trim(),
    newBranch: f.newBranch.value.trim(),
  };
}

// Resolve the (about-to-close) form into a `CreateSpec`, or return the
// validation error that keeps the form open. Reads field values only — no
// async work, no side effects — so the background worker never touches form
// state that no longer exists. The spec itself is built by the shared
// builders above, which the plugin API calls with the same shapes.
export function captureCreateSpec(wf: WorkspaceForm, f: NewSessionForm): CaptureResult {
  const cmd = f.cmd.value.trim();
  const sessionName = f.name.value.trim();
  const agentOptions: AgentOptionInputs = {
    auto: f.autoMode,
    prompt: f.startPrompt.value.trim(),
    teach: f.teachFreshCli && f.backend === "local",
  };

  if (f.backend === "local") {
    // Project Path: typed value wins; otherwise the resolved canonical-root
    // placeholder (or, if that probe never completed, a local default).
    // `localProjectDefault()` keeps the fallback on the local filesystem even
    // when the active window is a remote session.
    const projectPath = expandHome(
      f.projectPath.value.trim() || f.defaultProjectPath || localProjectDefault(wf),
    );
    return {
      ok: true,
      spec: buildLocalSpec({
        ...agentOptions,
        projectPath,
        name: sessionName,
        cmd,
        branch: f.branch.value.trim(),
        newBranch: f.newBranch.value.trim(),
        createWorktree: f.createWorktree,
        // The form has a third fallback the API has no equivalent for: the
        // auto-generated `<project>-N` shown as the Name field's placeholder.
        displayLabel: sessionName || formDefaultSessionName(wf, f),
      }),
    };
  }

  if (f.machineId) {
    // A saved machine: the connection is the record's; the form only says
    // where the workspace is rooted (blank = the machine's default path).
    const m = machineById(wf.machines, f.machineId);
    if (!m) return { ok: false, error: editor.t("machine.err_gone") };
    if (m.kind === "ssh") {
      return buildSshSpec({
        ...agentOptions,
        host: m.target,
        name: sessionName,
        cmd,
        remotePath: f.sshPath.value.trim() || m.path,
        identity: m.identity,
        extraArgs: m.options ? m.options.split(/\s+/) : [],
        worktree: remoteWorktreePlan(wf, f, sessionName || formDefaultSessionName(wf, f)) ?? undefined,
      });
    }
    if (m.pod.startsWith("-l")) return { ok: false, error: editor.t("machine.err_selector_launch") };
    return buildK8sSpec({
      ...agentOptions,
      target: "",
      context: m.context,
      namespace: m.namespace,
      pod: m.pod,
      workspace: f.k8sWorkspace.value.trim() || m.path,
      name: sessionName,
      cmd,
    });
  }

  if (f.backend === "devcontainer") {
    // No runtime plugin-to-plugin attach yet.
    return { ok: false, error: editor.t("err.devcontainer_unsupported") };
  }

  // A remote with no saved machine behind it: the machine was removed while
  // the form was open.
  if (f.backend === "kubernetes" || f.backend === "ssh") {
    return { ok: false, error: editor.t("machine.err_gone") };
  }

  // Every `FormBackend` has returned above; this keeps the compiler honest
  // when one is added.
  const unreachable: never = f.backend;
  return unreachable;
}

export async function submitForm(wf: WorkspaceForm, visit: boolean): Promise<void> {
  const f = wf.form;
  if (!f || wf.formSubmitInFlight === f) return;
  wf.formSubmitInFlight = f;
  try {
    await submitFormNow(wf, visit);
  } finally {
    if (wf.formSubmitInFlight === f) wf.formSubmitInFlight = null;
  }
}

export async function submitFormNow(wf: WorkspaceForm, visit: boolean): Promise<void> {
  if (!wf.form) return;
  // A project this machine doesn't know the place of: ask (§4.17). The
  // answer resumes this launch (`formPlaceHost`).
  if (wf.form.target === "new" && formNeedsPlace(wf, wf.form)) {
    const r = formRepo(wf, wf.form);
    const key = formMachineKey(wf, wf.form);
    if (formRepoBlocker(wf, wf.form) || !r || !key) return;
    detachPlace(wf.form.place);
    wf.form.place = Object.assign(newPlaceAsk(wf.projectsDialog, r, key, undefined, formPlaceHost(wf, wf.form)), { visit });
    renderForm(wf);
    const first = wf.form.place.how === "clone" ? "place_go" : "place_folder";
    wf.formPanel?.setFocusKey(first);
    return;
  }
  // The next open lands on the mode and project used now (§7: last used wins).
  editor.setGlobalState(LAUNCH_MODE_KEY, wf.form.target);
  // Here has no project; only a new workspace says which one was used.
  if (wf.form.target === "new") editor.setGlobalState(LAUNCH_PROJECT_KEY, wf.form.repoId ?? "");
  // "Run in the current workspace": no workspace to create, no spec to
  // validate — just launch the chosen agent here. Same argv resolution
  // (`resolveAgentLaunch`, including the resume spec) as the create path.
  if (wf.form.target === "current") {
    const agent = activeAgentEntry(wf);
    const opts: RunAgentLaunchOpts = {
      auto: !!agent?.auto && wf.form.autoMode,
      prompt: agent?.prompt ? wf.form.startPrompt.value.trim() : "",
      teachFreshCli: !!agent?.systemPrompt && wf.form.teachFreshCli,
    };
    const cmd = wf.form.cmd.value;
    // The form remembers what the user ran; a script's `runAgent` goes
    // through the same launch and must not replace that choice.
    editor.setGlobalState("orchestrator.last_cmd", cmd.trim());
    closeForm(wf);
    // The agent runs here, in the window the user is looking at: keyboard
    // focus goes to its terminal, so the dock (if one is mounted under the
    // form) stays visible but blurred instead of taking the focus back.
    wf.dock.blur();
    wf.dock.redraw();
    void launchAgentInCurrentWorkspace(cmd, opts);
    return;
  }
  // Resolve the form's inputs into a self-contained spec. A validation
  // failure (bad ssh host, missing pod) keeps the form open with the error;
  // otherwise the form closes and the create runs in the background.
  const captured = captureCreateSpec(wf, wf.form);
  if (!captured.ok) {
    wf.form.lastError = captured.error;
    editor.setStatus(editor.t("status.prefix", { msg: captured.error }));
    renderForm(wf);
    return;
  }
  // Claim a remote workspace's auto-generated name so the *next* dialog does
  // not propose it again. A local create derives its own name at create time
  // and advances the counter there (`runLocalCreate`, which also pins the
  // result back into the spec so a retry targets the same worktree); a remote
  // create baked the name in at capture, so nothing downstream advances
  // anything. That left an ssh workspace holding `<project>-2` with the
  // counter still at 1, and the following dialog offered `<project>-2` again.
  // The branch scan that backs the counter up cannot cover it either — a
  // worktree cut on another machine leaves no ref in this repository.
  // Only when the user left Workspace Name blank, so the name in the spec is
  // the generated `<project>-N` rather than something they typed. A typed name
  // is theirs and says nothing about the counter — deriving a base to test
  // against would not help either, since an ssh form's default name comes
  // from the local folder, or from the repository when one is picked.
  if (
    captured.spec.backend === "ssh" && captured.spec.remoteWorktree &&
    !wf.form.name.value.trim() && captured.spec.remoteWorktree.name === formDefaultSessionName(wf, wf.form)
  ) {
    claimAutoSessionName(captured.spec.remoteWorktree.name);
  }
  const picked = machineOptions(wf)[wf.form.machinePick];
  editor.setGlobalState("orchestrator.last_machine", picked ? picked.key : "");
  // Read before the create closes the form.
  const proposed = wf.form.prefillName !== undefined && wf.form.name.value.trim() === wf.form.prefillName;
  const displayName = proposed ? wf.form.displayName : undefined;
  const teleportOf = wf.form.teleportOf;
  // A name the form proposed (an imported session's) must not land on a
  // worktree already made: a second copy of the same session, or another
  // session of the same title, would open inside the first one's.
  if (
    proposed && captured.spec.backend === "local" && captured.spec.createWorktree &&
    captured.spec.name
  ) {
    captured.spec.name = await freeWorktreeName(captured.spec.projectPath, captured.spec.name);
  }
  const id = await startPendingWorkspace(wf.creator, captured.spec, { visit });
  const bornWs = teleportOf ? getSession(wf.sessions, id) : undefined;
  if (teleportOf && bornWs) rememberTeleport(wf.external, teleportOf, bornWs.id);
  // Named from birth: a local workspace has its durable id already.
  const born = displayName ? getSession(wf.sessions, id) : undefined;
  if (born && displayName) {
    renameWorkspace(wf.placeholders, born, displayName);
    wf.dock.rebuild();
  }
}

// Form key bindings. The focused control answers a key first — a field
// types and moves its caret, the prompt box takes Enter and the arrows, a
// dropdown opens and walks its list, a suggestion list accepts on Tab/Enter
// once stepped into, Esc closes a pop-up — and these commands get only what
// it leaves. Tab / Shift+Tab are the host's ring, and Enter on a
// single-line field is the host's too: it moves on to the next control.
// Ctrl+Enter and Alt+Enter are dialog-wide shortcuts: they run ahead of any
// control.
export const FORM_MODE_BINDINGS: string[][] = [
  ["C-Enter", "orchestrator_form_submit", "shortcut"],
  ["M-Enter", "orchestrator_form_submit_bg", "shortcut"],
  ["Escape", "orchestrator_form_key_escape"],
  // ⌫ in the "where is this project?" folder browser goes up a folder.
  ["Backspace", "orchestrator_form_browse_up", "on:place_browse_list"],
  // ↑/↓ on the fields that remember what was typed: history, or the
  // suggestions with history mixed in. On every other control ↑/↓ are the
  // host's — they move focus to the control above or below.
  ["Up", "orchestrator_form_key_up", "on:project_path,branch,name,cmd"],
  ["Down", "orchestrator_form_key_down", "on:project_path,branch,name,cmd"],
];

// The New Workspace form's mode, keys and typing; call once at startup.
export function registerForm(wf: WorkspaceForm): void {
  // Ctrl+Enter: submit from anywhere, no matter which field is focused or
  // whether a completion popup is open. Runs the primary action, "Create &
  // Visit" (the "In Background" alternative is an explicit button / Enter on it).
  registerHandler("orchestrator_form_submit", () => {
    if (!wf.form) return;
    if (wf.form.place) {
      void placeGo(wf.projectsDialog, wf.form.place, formPlaceHost(wf, wf.form));
      return;
    }
    // Same gating as the Create buttons: no required input ⇒ no submit.
    if (!formIsSubmittable(wf)) return;
    void submitForm(wf, true);
  });
  registerHandler("orchestrator_form_key_escape", () => {
    // An open suggestion list or dropdown took the first Esc already (the
    // focused control answers before this binding); this is the dialog's.
    if (wf.form?.place) {
      // Esc closes the folder browser first, then drops the question (a clone
      // it started finishes in the background; see `dropPlace`).
      if (!wf.form.place.browse.close()) dropPlace(wf.form.place, formPlaceHost(wf, wf.form));
      return;
    }
    if (wf.form) cancelForm(wf);
  });
  editor.defineMode(NEW_SESSION_MODE, FORM_MODE_BINDINGS, true, true);
  // Alt+Enter: launch in the background from anywhere in the form.
  registerHandler("orchestrator_form_submit_bg", () => {
    if (!wf.form || wf.form.target !== "new" || !formIsSubmittable(wf)) return;
    void submitForm(wf, false);
  });
  registerHandler("orchestrator_form_browse_up", () => {
    if (wf.form?.place && wf.formPanel) wf.form.place.browse.up(wf.formPanel.focusKey());
  });
  registerHandler("orchestrator_form_key_up", () => formHistoryKey(wf, -1));
  registerHandler("orchestrator_form_key_down", () => formHistoryKey(wf, 1));
  registerHandler("mode_text_input", (args: { text: string }) => orchestrator_mode_text_input(wf, args));
}

// Open or close the `▸ Details` fold, keeping focus on its row.
export function toggleFormDetails(wf: WorkspaceForm): void {
  if (!wf.form || !wf.formPanel) return;
  wf.form.detailsOpen = !wf.form.detailsOpen;
  editor.setGlobalState(LAUNCH_DETAILS_KEY, wf.form.detailsOpen);
  renderForm(wf);
  wf.formPanel.setFocusKey("details");
}

// ↑/↓ on a field that remembers (the binding is scoped to them): on a
// completion-bearing field (project_path / branch) re-fetch the suggestions,
// live candidates AND the `↶`-marked history rows mixed in (see
// `setCompletionItems`); on name / cmd walk the history in place. An open
// suggestion list takes its own arrows before this binding is asked.
export function formHistoryKey(wf: WorkspaceForm, delta: -1 | 1): void {
  const focusKey = formFocusedKey(wf);
  if (focusKey === "project_path" || focusKey === "branch") {
    scheduleCompletionRefresh(wf, focusKey);
    return;
  }
  const histField = focusToHistoryField(focusKey);
  if (histField) walkHistory(wf, histField, delta);
}

// Printable input arrives via the global `mode_text_input` action.
// Other plugins may also register a `mode_text_input` handler;
// guard on `form` so this handler is a no-op outside the form.
//
// Special-case: a space character on a focused Toggle / Button
// is "activate this control", not "insert a literal space into
// the value". The host's smart-key dispatch already does this
// for `widgetCommand({kind: "key", name: "Space"})`, but the
// mode binding for "Space" is shadowed by the global text-input
// path (printable chars route to `mode_text_input` ahead of the
// custom mode keymap), so we intercept here instead.
export function orchestrator_mode_text_input(wf: WorkspaceForm, args: { text: string }): void {
  if (!wf.form || !wf.formPanel || !args?.text) return;
  wf.formPanel.command(textInputChar(args.text));
}

// New-session form
export function routeFormEvent(wf: WorkspaceForm, e: WidgetEvt): boolean {
  if (!(wf.form && wf.formPanel && e.panel_id === wf.formPanel.id())) return false;
  // The launch-time "where is it?" question owns its own widgets.
  if (wf.form.place && e.event_type !== "focus" && handlePlaceEvent(wf.projectsDialog, wf.form.place, formPlaceHost(wf, wf.form), e as WidgetEvt)) return true;
  if (e.event_type === "focus") {
    // Leaving the where-is-it question's folder browser closes it.
    wf.form.place?.browse.focusMoved(e.widget_key ?? "");
    // Leaving a field (Shift+Tab, a click) closes its suggestions.
    if (wf.form.completion.field !== null && wf.form.completion.field !== e.widget_key) {
      closeCompletion(wf);
    }
    return true;
  }
  if (e.event_type === "change" && e.widget_key === "machine") {
    // The Machine control moved (design §5.1): the option decides the
    // backend and the host state; the body follows.
    const payload = (e.payload ?? {}) as Record<string, unknown>;
    const index = payload.index;
    if (typeof index === "number" && index !== wf.form.machinePick) {
      applyMachinePick(wf, index);
      syncRepoPath(wf);
      renderForm(wf);
    }
    return true;
  }
  if (e.event_type === "change" && e.widget_key === "launch_mode") {
    // New workspace ⇄ here. The prompt, agent and options carry over; the
    // panel re-mounts because its title is mount-time chrome.
    const index = ((e.payload ?? {}) as Record<string, unknown>).index;
    if (typeof index === "number") {
      const next: RunAgentTarget = index === 0 ? "new" : "current";
      if (next !== wf.form.target) {
        wf.form.target = next;
        wf.form.lastError = null;
        mountFormPanel(wf, "launch_mode");
      }
    }
    return true;
  }
  if (e.event_type === "change" && e.widget_key === "project") {
    const index = ((e.payload ?? {}) as Record<string, unknown>).index;
    if (typeof index !== "number") return true;
    const repos = loadRepositories(wf.projects);
    if (index < repos.length) {
      wf.form.repoId = repos[index].id;
      syncRepoPath(wf);
    } else if (index === repos.length) {
      if (wf.form.repoId) {
        wf.form.repoId = null;
        clearRepoPath(wf);
      }
    } else {
      // `Manage repositories…` is an action, not a project: it runs when it
      // is chosen (a `change` is an accepted value), and the dropdown goes
      // back to the project it showed.
      wf.formPanel.setDropdown("project", projectPickIndex(wf, wf.form));
      openRepositoriesFromForm(wf, wf.form.repoId, formMachineKey(wf, wf.form));
      return true;
    }
    wf.form.lastError = null;
    renderForm(wf);
    return true;
  }
  if (e.event_type === "change" && e.widget_key === "worktree") {
    // Git mode radio: 0 = new worktree, 1 = work in the folder as is.
    const index = ((e.payload ?? {}) as Record<string, unknown>).index;
    if (typeof index === "number") {
      wf.form.createWorktree = index === 0;
      renderForm(wf);
    }
    return true;
  }
  if (e.event_type === "change" && e.widget_key === "agent_dropdown") {
    // Agent selector: the host reports the newly-selected option index
    // (`payload.index`, verified against `handle_widget_dropdown_cycle`).
    // Map it back to a preset and apply it (fills the command field / hands
    // focus to it for "custom…"), then relay out the Tab cycle.
    const payload = (e.payload ?? {}) as Record<string, unknown>;
    const index = payload.index;
    if (typeof index === "number") {
      const presets = agentPresets();
      const preset = presets[index];
      if (preset) {
        const wasUnset = wf.form.agentUnset;
        wf.form.agentUnset = false;
        applyAgentPreset(wf, preset);
        // The placeholder is the dropdown's, not an option, so the indices
        // do not move when it goes; only the form's rows may change.
        if (wasUnset) renderForm(wf);
      }
    }
    return true;
  }
  if (e.event_type === "change") {
    const field = e.widget_key ?? "";
    const payload = (e.payload ?? {}) as Record<string, unknown>;
    const value = payload.value;
    const cursor = payload.cursorByte;
    if (typeof value !== "string") return true;
    const slot = field === "project_path"
      ? wf.form.projectPath
      : field === "name"
      ? wf.form.name
      : field === "cmd"
      ? wf.form.cmd
      : field === "start_prompt"
      ? wf.form.startPrompt
      : field === "branch"
      ? wf.form.branch
      : field === "new_branch"
      ? wf.form.newBranch
      : field === "ssh_path"
      ? wf.form.sshPath
      : field === "k8s_workspace"
      ? wf.form.k8sWorkspace
      : null;
    if (slot) {
      slot.value = value;
      if (typeof cursor === "number") slot.cursor = hostCursor(cursor);
      // Typing in any history-bearing field invalidates the
      // history cursor — the user is composing a new draft.
      const histField = focusToHistoryField(field);
      if (histField) wf.form.historyCursor[histField] = -1;
      // Snap our focus mirror to wherever the change just
      // landed — covers mouse-click focus changes (no Tab key
      // for us to intercept).
    }
    if (field === "project_path") {
      scheduleProjectPathReprobe(wf);
      scheduleCompletionRefresh(wf, "project_path");
      // Re-render so the Create gating (which keys off the project path)
      // updates the disabled state as the user types.
      renderForm(wf);
    } else if (field === "ssh_path") {
      scheduleRemoteReprobe(wf);
      renderForm(wf);
    } else if (field === "branch") {
      scheduleCompletionRefresh(wf, "branch");
      // The branch preview under "New branch name" names the fork point,
      // so it has to redraw as the fork point is typed — a preview that
      // lags the field it previews is the stale-hint problem again.
      renderForm(wf);
    } else {
      // Any other field's change implicitly closes the
      // dropdown (the user moved on).
      closeCompletion(wf);
      // Editing the command changes which agent it resolves to, and thus
      // whether the Auto mode / Start prompt controls appear — re-lay-out.
      if (field === "cmd") {
        // Typing a command is `custom…` by definition — keep the field
        // even if what was typed happens to spell a preset.
        wf.form.agentCustom = true;
        renderForm(wf);
      }
      // The remaining Create-gating fields: re-render so the disabled
      // state on the Create buttons tracks what the user has typed.
      //
      // `name` and `new_branch` are here for the branch/worktree preview:
      // it names the branch and the directory the create will make, both
      // of which are derived from these two.
      if (field === "name" || field === "new_branch") {
        renderForm(wf);
      }
    }
    return true;
  }
  if (e.event_type === "toggle" && e.widget_key === "worktree") {
    const payload = (e.payload ?? {}) as Record<string, unknown>;
    const checked = payload.checked;
    if (typeof checked === "boolean") {
      wf.form.createWorktree = checked;
    } else {
      wf.form.createWorktree = !wf.form.createWorktree;
    }
    renderForm(wf);
    return true;
  }
  if (e.event_type === "toggle" && e.widget_key === "auto_mode") {
    const payload = (e.payload ?? {}) as Record<string, unknown>;
    const checked = payload.checked;
    if (typeof checked === "boolean") {
      wf.form.autoMode = checked;
    } else {
      wf.form.autoMode = !wf.form.autoMode;
    }
    renderForm(wf);
    return true;
  }
  if (e.event_type === "toggle" && e.widget_key === "teach_fresh_cli") {
    const payload = (e.payload ?? {}) as Record<string, unknown>;
    const checked = payload.checked;
    if (typeof checked === "boolean") {
      wf.form.teachFreshCli = checked;
    } else {
      wf.form.teachFreshCli = !wf.form.teachFreshCli;
    }
    renderForm(wf);
    return true;
  }
  if (e.event_type === "completion_accept") {
    // The host already put the accepted suggestion in the field and
    // reported it as a `change` (which re-probes the path). Keep the list
    // shut after an accept — even onto a folder — so the next Tab moves on
    // rather than re-accepting (F8); typing re-opens it.
    closeCompletion(wf);
    return true;
  }
  if (e.event_type === "completion_dismiss") {
    // Host fires this on Enter / Esc against a Text widget
    // with an open popup. Sync plugin-side state so the
    // history-walk gate (Up/Down on an empty-popup history-
    // bearing field) reads `false` again.
    closeCompletion(wf);
    return true;
  }
  if (e.event_type === "activate") {
    if (e.widget_key === "create-visit") {
      // Gate: a Create with no required input is a no-op (the button is
      // also rendered disabled, but Enter-on-button could still reach here).
      if (!formIsSubmittable(wf)) return true;
      void submitForm(wf, true);
    } else if (e.widget_key === "create-bg") {
      if (!formIsSubmittable(wf)) return true;
      void submitForm(wf, false);
    } else if (e.widget_key === "details") {
      toggleFormDetails(wf);
    } else if (e.widget_key === "change_clone") {
      openRepositoriesFromForm(wf, wf.form.repoId, formMachineKey(wf, wf.form));
    } else if (e.widget_key === "switch_repo") {
      const known = folderKnownRepo(wf, wf.form);
      if (known) {
        wf.form.repoId = known.id;
        syncRepoPath(wf);
        renderForm(wf);
        // The dropdown's pick is host-owned after the first render.
        wf.formPanel.setDropdown("project", projectPickIndex(wf, wf.form));
        wf.formPanel.setFocusKey("project");
      }
    } else if (e.widget_key === "make_main_clone") {
      const known = folderKnownRepo(wf, wf.form);
      const key = formMachineKey(wf, wf.form);
      if (known && key) {
        known.clones[key] = tildePath(formFolderPath(wf, wf.form));
        upsertRepository(wf.projects, known);
        wf.form.repoId = known.id;
        syncRepoPath(wf);
        renderForm(wf);
        wf.formPanel.setDropdown("project", projectPickIndex(wf, wf.form));
        wf.formPanel.setFocusKey("project");
      }
    } else if (e.widget_key === "save_repo") {
      openAddRepositoryFromForm(wf, tildePath(formFolderPath(wf, wf.form)), formMachineKey(wf, wf.form));
    } else if (e.widget_key === "form_add_machine") {
      // Set the form aside; Save brings it back on the new machine.
      suspendForm(wf);
      openMachineDialog(wf.machineDialog, null, (k) => backToFormFromMachine(wf, k));
    } else if (e.widget_key === "cancel") {
      cancelForm(wf);
    }
    return true;
  }
  if (e.event_type === "cancel") {
    // Host fires this when Esc unmounts the floating panel — mirror our
    // own state. A clone the form's place question started finishes on
    // its own.
    detachPlace(wf.form?.place);
    wf.form = null;
    wf.formPanel = null;
    return true;
  }
  return true;
  return true;
}
