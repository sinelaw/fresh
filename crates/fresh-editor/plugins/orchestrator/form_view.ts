/// <reference path="../lib/fresh.d.ts" />

// Drawing the New Workspace form: its sections, fields, Machine control,
// project and folder rows, and footer. Nothing here acts on an event;
// form.ts does that and calls these to redraw.

import { type AgentEntry } from "../lib/agent_registry.ts";
import { machinePicker } from "../lib/pickers.ts";
import { type WidgetSpec, button, col, dropdown, endRow, label, labeledSection, radio, row, spacer, text, toggle } from "../lib/widgets.ts";
import { agentEntryForCmd, agentPresets } from "./agents.ts";
import { type NewSessionForm, type WorkspaceForm } from "./form_state.ts";
import { FORM_LABEL_W, NOTE_STYLE, WARN_STYLE, actionButton, field, fieldColumnRow, fieldNote, footerRule, formLabel, formRoomy, gap, noteText, readout, sectionHeader, splitPlaceholder } from "./form_widgets.ts";
import { loadMachines, machineById, machineKindTag, machineSummary } from "./machines.ts";
import { autoSessionCounter, sessionNameBaseFor } from "./names.ts";
import { type PlaceAsk, placeAskRows, placeGoLabel, placeReady } from "./projects_dialog.ts";
import { type MachineOption, loadRepositories, machineKeyLabel, machineOptionKey, repoById, sameRemote } from "./repositories.ts";
import { allSessions, getSession } from "./sessions.ts";
import { isHostKeyFailure } from "./ssh.ts";
import { type AgentSession, type Repository } from "./types.ts";
import { projectStateDir, safeNameComponent } from "../lib/path_slug.ts";
import { expandHome, homeDir, tildePath } from "./util.ts";

const editor = getEditor();

// The agent (if any) the form's current command resolves to.
export function activeAgentEntry(wf: WorkspaceForm): AgentEntry | null {
  return wf.form ? agentEntryForCmd(wf.form.cmd.value) : null;
}

// Which preset the current command text corresponds to: an exact match on a
// known agent / the empty shell, else "custom…" (covers a typed command or an
// agent with extra args). Drives the dropdown's active highlight.
export function activeAgentPresetKey(wf: WorkspaceForm): string {
  if (wf.form?.agentCustom) return "agent-preset-custom";
  const current = wf.form ? wf.form.cmd.value.trim() : "";
  const match = agentPresets().find((p) => !p.custom && p.cmd === current);
  return match ? match.key : "agent-preset-custom";
}

// =============================================================================
// The form's project and machine: which project, where its clone is on
// the chosen machine, and the ssh arguments to reach that machine.
// =============================================================================

// ── The form's Project control ───────────────────────────────────────────────

// Project dropdown entries: every repository, then `Folder…` and
// `Manage repositories…`.
export function projectOptionLabels(wf: WorkspaceForm): string[] {
  return [
    ...loadRepositories(wf.projects).map((r) => r.name),
    editor.t("form.project_folder"),
    editor.t("form.project_manage"),
  ];
}

export function projectPickIndex(wf: WorkspaceForm, f: NewSessionForm): number {
  const repos = loadRepositories(wf.projects);
  const i = f.repoId ? repos.findIndex((r) => r.id === f.repoId) : -1;
  return i >= 0 ? i : repos.length;
}

export function formRepo(wf: WorkspaceForm, f: NewSessionForm): Repository | null {
  return repoById(wf.projects, f.repoId);
}

export function formMachineKey(wf: WorkspaceForm, f: NewSessionForm): string | null {
  return machineOptionKey(machineOptions(wf)[f.machinePick]);
}

// The main clone the form's (repository, machine) resolves to; "" when that
// machine has none yet.
export function formMainClone(wf: WorkspaceForm, f: NewSessionForm): string {
  const r = formRepo(wf, f);
  const key = formMachineKey(wf, f);
  return r && key ? r.clones[key] ?? "" : "";
}

// A project is picked but this machine doesn't know where it is yet: Launch
// asks (§4.17) — clone it, or name the folder it's already in.
export function formNeedsPlace(wf: WorkspaceForm, f: NewSessionForm): boolean {
  return !!formRepo(wf, f) && !!formMachineKey(wf, f) && !formMainClone(wf, f);
}

// The local folder the form would launch in is not on disk. A project with no
// folder on this machine yet is not missing: Launch asks where it is (§4.17).
export function formFolderMissing(wf: WorkspaceForm, f: NewSessionForm): boolean {
  return f.backend === "local" && f.projectPathMissing === true && !formNeedsPlace(wf, f);
}

// What stops a project launch outright: a machine typed by hand, which has
// no identity to remember a folder under.
export function formRepoBlocker(wf: WorkspaceForm, f: NewSessionForm): string {
  const r = formRepo(wf, f);
  if (!r) return "";
  if (!formMachineKey(wf, f)) return editor.t("form.repo_needs_saved_machine");
  return "";
}

// The folder's relation to a known repository, from its origin (local folders
// only; the probe reads `origin` alongside the git checks).
export function folderKnownRepo(wf: WorkspaceForm, f: NewSessionForm): Repository | null {
  if (f.repoId || !f.folderOrigin) return null;
  return loadRepositories(wf.projects).find((r) => sameRemote(r.remote, f.folderOrigin)) ?? null;
}

// The folder as the create will read it.
export function formFolderPath(wf: WorkspaceForm, f: NewSessionForm): string {
  return expandHome(f.projectPath.value.trim() || f.defaultProjectPath || localProjectDefault(wf));
}

export function machineOptions(wf: WorkspaceForm): MachineOption[] {
  const out: MachineOption[] = [{ key: "local", label: editor.t("machine.local"), kind: "local" }];
  for (const m of loadMachines(wf.machines)) out.push({ key: m.id, label: m.name, kind: "machine", machine: m });
  out.push({ key: "devcontainer", label: editor.t("backend.devcontainer"), kind: "devcontainer" });
  // **No "Add machine…" option here.** Picking it only *armed* a choice that
  // a further, unadvertised Enter completed. Adding a machine is the
  // `+ Add machine…` button under the control, which does what it says.
  return out;
}

// What the picked option resolves to, for the note under the control.
export function machineOptionNote(o: MachineOption): string {
  switch (o.kind) {
    case "local":
      return editor.t("machine.local_summary");
    case "machine":
      return `${machineKindTag(o.machine!)} · ${machineSummary(o.machine!)}`;
    case "devcontainer":
      return editor.t("machine.devcontainer_summary");
    default:
      return "";
  }
}

export function machinePickerRow(wf: WorkspaceForm): WidgetSpec {
  const opts = machineOptions(wf);
  return machinePicker({
    options: opts.map((o) => o.label),
    selectedIndex: wf.form!.machinePick,
    label: formLabel("form.machine"),
    labelWidth: FORM_LABEL_W,
    key: "machine",
    addKey: "form_add_machine",
    addLabel: `+ ${editor.t("machine.add")}`,
  });
}

// The Machine row — the control, then `+ Add machine…` right beside it — and
// under it what a non-local machine resolves to (`user@host:port`, a pod);
// Local needs no gloss.
export function machineRows(wf: WorkspaceForm): WidgetSpec[] {
  const o = machineOptions(wf)[wf.form!.machinePick];
  const note = !o || o.kind === "local" ? "" : machineOptionNote(o);
  const out: WidgetSpec[] = [
    machinePickerRow(wf),
  ];
  if (note) out.push(label(noteText(note), { labelWidth: FORM_LABEL_W, style: NOTE_STYLE }));
  return out;
}

// Agent selector: a single dropdown of the preset labels (terminal, the
// known agents, custom…). ←/→ or ↑/↓ over it cycles; the change event maps
// the chosen index back to a preset and applies it (fills the command field).
export function agentPresetRow(wf: WorkspaceForm): WidgetSpec {
  const presets = agentPresets();
  const activeKey = activeAgentPresetKey(wf);
  // Until an agent is chosen the dropdown shows `Choose an agent…` as its
  // placeholder (`-1`): a prompt, never one of the options listed.
  const selectedIndex = wf.form?.agentUnset ? -1 : Math.max(0, presets.findIndex((p) => p.key === activeKey));
  return dropdown(presets.map((p) => p.label), {
    selectedIndex,
    label: formLabel("form.agent"),
    labelWidth: FORM_LABEL_W,
    placeholder: editor.t("form.agent_choose"),
    key: "agent_dropdown",
  });
}

// The raw launch command is revealed by the dropdown: it shows once the agent
// is `custom…` — picked, or implied by a command no preset spells — and a
// preset fills it, so there is nothing to see otherwise.
export function cmdVisible(wf: WorkspaceForm): boolean {
  return !!wf.form && activeAgentPresetKey(wf) === "agent-preset-custom";
}

export function cmdField(f: NewSessionForm): WidgetSpec[] {
  // Clearing the field falls back to the backend default: a bare local
  // terminal (the host resolves `$SHELL`), or — for SSH — letting ssh
  // spawn the remote login shell. The placeholder names that default.
  const ssh = splitPlaceholder(editor.t("form.cmd_placeholder_ssh"));
  return field(formLabel("form.agent_command"), f.cmd, {
    key: "cmd",
    placeholder: f.backend === "ssh" ? ssh.placeholder : editor.t("form.agent_terminal"),
    note: f.backend === "ssh" ? ssh.note : undefined,
  });
}

// "Teach Fresh CLI" is local-only: the CLI it teaches drives this editor
// over a local socket, which a shell on another machine cannot reach.
//
// For a new workspace that is the backend being chosen here. For "run it in
// the workspace I am in" the backend was chosen when that workspace was
// opened — possibly by `fresh <host>:<dir>` on the command line, with no form
// involved — so ask the host where its terminals run instead of reading
// `backend`, which only ever describes a workspace this dialogue would create
// (fresh#4057).
export function teachApplies(wf: WorkspaceForm): boolean {
  if (!wf.form) return false;
  return wf.form.target === "current" ? !editor.terminalsRunElsewhere() : wf.form.backend === "local";
}

// Local backend: Project Path, with the linked-worktree hint under it.
export function localBodyFields(wf: WorkspaceForm): WidgetSpec[] {
  if (!wf.form) return [];
  // The value slot shows the default itself (dim, as every placeholder is);
  // the note under it says that blank means this path. Submitting with the
  // field empty uses it.
  const fields = field(formLabel("form.folder"), wf.form.projectPath, {
    key: "project_path",
    placeholder: wf.form.defaultProjectPath || editor.t("form.detecting_project_root"),
  });
  if (wf.form.projectPathIsLinkedWorktree === true) {
    fields.push(
      fieldNote(
        wf.form.createWorktree
          ? editor.t("form.linked_worktree_uncheck")
          : editor.t("form.linked_worktree_attach"),
        { fg: "ui.help_key_fg", italic: true },
      ),
    );
  }
  return fields;
}

// What the workspace will be called: the typed name, or the auto-generated
// default the Workspace Name field is showing as its placeholder.
/// The name the launch will use, which is also the worktree's directory and
/// the branch cut for it — so a typed name is reduced to what both can hold
/// *here*, where the form previews it, rather than quietly somewhere later.
export function plannedWorkspaceName(wf: WorkspaceForm, f: NewSessionForm): string {
  return safeNameComponent(f.name.value.trim()) || formDefaultSessionName(wf, f);
}

// The auto-name an empty Workspace field launches with. The folder probe names
// it from the local folder, which says nothing about a repository's clone on
// another machine or one not cloned yet: those take the repository's name.
export function formDefaultSessionName(wf: WorkspaceForm, f: NewSessionForm): string {
  const r = formRepo(wf, f);
  if (r && (f.backend !== "local" || formNeedsPlace(wf, f))) {
    const base = sessionNameBaseFor(r.name);
    return `${base}-${autoSessionCounter(base) + 1}`;
  }
  return f.defaultSessionName;
}

// Git mode: cut a new worktree, or work in the folder as it is. A radio so
// both outcomes are named; the key stays `worktree`, whose value is
// `createWorktree`.
export function gitModeRadio(wf: WorkspaceForm, on: boolean): WidgetSpec {
  const inPlace = wf.form?.repoId ? "form.git_mode_main_clone" : "form.git_mode_folder";
  return radio([editor.t("form.git_mode_worktree"), editor.t(inPlace)], {
    selectedIndex: on ? 0 : 1,
    label: formLabel("form.git_mode"),
    labelWidth: FORM_LABEL_W,
    key: "worktree",
  });
}

// The worktree group (local backend): the toggle, then what it reveals.
// Disclosure is value-driven — the branch field shows on any git path (it
// drives an in-place checkout when no worktree is cut), the new-branch field
// only while a worktree is being created — so there is no fold to open.
export function worktreeFields(wf: WorkspaceForm, f: NewSessionForm): WidgetSpec[] {
  const worktreeEnabled = f.projectPathIsGit !== false;
  const on = worktreeEnabled && f.createWorktree;
  const out: WidgetSpec[] = [];
  if (!worktreeEnabled) {
    // Not a git path: say so where the toggle would be, and stop.
    out.push(
      toggle(false, editor.t("form.create_worktree_short"), {
        labelWidth: FORM_LABEL_W,
        disabled: true,
      }),
      fieldNote(editor.t("form.disabled_non_git").replace(/^\s*[(（]|[)）]\s*$/g, ""), {
        fg: "ui.menu_disabled_fg",
        italic: true,
      }),
    );
    return out;
  }
  out.push(gitModeRadio(wf, on));
  // "Checkout branch" — an existing branch: with a worktree it's the base
  // the worktree is cut from / checked out to; without one it drives an
  // in-place `git checkout` in the project dir. The value slot shows the
  // default branch (a value); what blank means goes under the field.
  let branch: { placeholder: string; note: string };
  if (!on) {
    branch = { placeholder: "", note: editor.t("form.branch_checkout_inplace") };
  } else if (!f.defaultBranch) {
    branch = { placeholder: editor.t("form.detecting_default_branch"), note: "" };
  } else if (f.defaultBranchFallback === "no_origin") {
    branch = splitPlaceholder(editor.t("form.branch_head_fallback"));
  } else if (f.defaultBranchFallback === "origin_head_unset") {
    branch = splitPlaceholder(editor.t("form.branch_head_origin_unset"));
  } else {
    branch = { placeholder: f.defaultBranch, note: "" };
  }
  out.push(
    ...field(formLabel(on ? "form.branch_from" : "form.check_out"), f.branch, {
      key: "branch",
      placeholder: branch.placeholder,
      note: branch.note || undefined,
    }),
  );
  // "New branch" — creates the worktree on a freshly-cut branch. Only
  // meaningful when a worktree is being created, so it appears with it. The
  // placeholder is the branch a blank field cuts.
  if (on) {
    out.push(...field(formLabel("form.new_branch_short"), f.newBranch, {
      key: "new_branch",
      placeholder: f.branch.value.trim() ? "" : plannedWorkspaceName(wf, f),
    }));
    // Where the files land. A first-run user expects to be taken to their
    // project and is instead dropped in a deep directory under the data dir,
    // which nothing named beforehand.
    const name = plannedWorkspaceName(wf, f);
    if (name) {
      out.push(spacer(0), label(
        editor.t("form.worktree_at", { path: tildePath(localWorktreePath(f, name)) }),
        { labelWidth: FORM_LABEL_W, style: NOTE_STYLE, wrap: true },
      ));
    }
  }
  return out;
}

// The directory `runLocalCreate` will put the worktree in, for the preview.
// Kept beside the preview rather than shared with the create: the create
// resolves the repository's canonical root first (a probe this side of the
// dialog does not run), so the two agree on the shape and the preview shows
// the project path the user can see in the field above.
export function localWorktreePath(f: NewSessionForm, name: string): string {
  const project = expandHome(f.projectPath.value.trim() || f.defaultProjectPath);
  return editor.pathJoin(projectStateDir(editor, project), name);
}

// The worktree group for a remote workspace. Same three controls the local
// one has and the same meanings; what differs is that the answers come from
// the far side, and that "not a repository" and "could not ask" are
// different rows — the second is a connection problem, and saying "non-git"
// for it would send the user to fix the wrong thing.
export function remoteWorktreeFields(wf: WorkspaceForm, f: NewSessionForm): WidgetSpec[] {
  const out: WidgetSpec[] = [];
  if (f.remoteProbing) {
    out.push(
      toggle(false, editor.t("form.create_worktree_short"), {
        labelWidth: FORM_LABEL_W,
        disabled: true,
      }),
      fieldNote(editor.t("form.remote_probing"), {
        fg: "ui.menu_disabled_fg",
        italic: true,
      }),
    );
    return out;
  }
  if (f.remoteProbeError) {
    // Unreachable: offer the toggle anyway. A host that was merely asleep
    // while the user typed is reachable by the time they press Create, and
    // the remote's own `git rev-parse` is what decides — refusing here would
    // be this side guessing on the strength of one failed connection.
    out.push(gitModeRadio(wf, f.createWorktree));
    // "Could not ask" has two causes that send the user to different places:
    // a host that did not answer, and one that answered with a key we have
    // never seen. The second is not an error the user has to go and fix —
    // Create will ask them to confirm the fingerprint — so it must not read
    // like one.
    out.push(fieldNote(
      isHostKeyFailure(f.remoteProbeError)
        ? editor.t("form.remote_untrusted")
        : editor.t("form.remote_unreachable"),
      { fg: "diff.removed_fg", italic: true },
    ));
    return out;
  }
  if (f.remoteIsGit === false) {
    out.push(
      toggle(false, editor.t("form.create_worktree_short"), {
        labelWidth: FORM_LABEL_W,
        disabled: true,
      }),
      fieldNote(editor.t("form.remote_non_git"), {
        fg: "ui.menu_disabled_fg",
        italic: true,
      }),
    );
    return out;
  }
  const on = f.createWorktree;
  out.push(gitModeRadio(wf, on));
  if (f.remoteIsGit === null) {
    out.push(fieldNote(editor.t("form.remote_unknown"), {
      fg: "ui.menu_disabled_fg",
      italic: true,
    }));
    return out;
  }
  // Only the worktree path acts on a branch remotely: with the toggle off the
  // session opens the path exactly as the remote already has it, so offering
  // "Checkout branch" would promise a checkout that nothing performs. The
  // local form can offer it because its toggle-off path really does check out
  // in place.
  if (!on) return out;
  out.push(
    ...field(formLabel("form.branch_from"), f.branch, {
      key: "branch",
      placeholder: f.remoteDefaultBranch,
    }),
  );
  out.push(...field(formLabel("form.new_branch_short"), f.newBranch, {
    key: "new_branch",
    placeholder: f.branch.value.trim() ? "" : plannedWorkspaceName(wf, f),
  }));
  // The remote resolves `$HOME` and the repository's basename itself, so the
  // preview says the shape and fills in the part this side does know — the
  // workspace name — rather than guessing at a path it cannot resolve.
  const name = plannedWorkspaceName(wf, f);
  const repo = f.remoteRepoRoot.split("/").filter(Boolean).pop() ?? "";
  out.push(fieldNote(
    repo && name
      ? editor.t("form.remote_worktree_where_at", { path: `~/.fresh/worktrees/${repo}/${name}` })
      : editor.t("form.remote_worktree_where"),
  ));
  return out;
}

// One Project Path in every mode (§3.8): the directory the workspace is
// rooted at, wherever that is. The hint under it says what blank means.
export function projectPathFields(wf: WorkspaceForm): WidgetSpec[] {
  if (!wf.form) return [];
  const lbl = formLabel("form.folder");
  const m = wf.form.machineId ? machineById(wf.machines, wf.form.machineId) : null;
  switch (wf.form.backend) {
    case "local":
      return localBodyFields(wf);
    case "devcontainer":
      return field(lbl, wf.form.projectPath, {
        key: "project_path",
        placeholder: wf.form.defaultProjectPath || editor.t("form.devcontainer_path_placeholder"),
        note: editor.t("form.devcontainer_hint"),
      });
    case "ssh":
      return field(lbl, wf.form.sshPath, {
        key: "ssh_path",
        placeholder: m?.path || undefined,
        note: m?.path ? editor.t("form.machine_path_note") : editor.t("form.ssh_remote_path_placeholder"),
      });
    case "kubernetes":
      return field(lbl, wf.form.k8sWorkspace, {
        key: "k8s_workspace",
        placeholder: m?.path || editor.t("form.k8s_workspace_placeholder"),
        note: m?.path ? editor.t("form.machine_path_note") : editor.t("form.k8s_workspace_note"),
      });
  }
}

// Whether the form has enough input to create: the per-backend minimum
// required field. Gates the Create buttons (rendered disabled otherwise) and
// guards the submit paths so an empty form can't be submitted via Enter.
export function formIsSubmittable(wf: WorkspaceForm): boolean {
  if (!wf.form) return false;
  if (wf.form.agentUnset) return false;
  // Running in the current workspace needs no input at all — worst case it
  // opens a bare terminal here, which is always possible.
  if (wf.form.target === "current") return true;
  if (formRepoBlocker(wf, wf.form)) return false;
  if (formFolderMissing(wf, wf.form)) return false;
  switch (wf.form.backend) {
    case "local":
      // Mirror `captureCreateSpec`'s fallback chain EXACTLY: a local
      // workspace can always be created against `localProjectDefault()`
      // (the cwd) even before the async canonical-root probe
      // (`probeProjectPathDefaults`) has filled `defaultProjectPath`.
      // Omitting that same fallback here — while capture uses it — let a
      // Ctrl+Enter / Create that arrived during the probe window fail this
      // gate and be silently dropped (`if (!formIsSubmittable()) return`).
      // The dialog then never advanced and an unbounded `wait_until` hung
      // until the CI timeout; the probe's `git` round-trip is slow enough
      // under load (macOS CI) to widen that window into the common case.
      return !!(
        wf.form.projectPath.value.trim() ||
        wf.form.defaultProjectPath ||
        localProjectDefault(wf)
      );
    case "devcontainer":
      return !!(wf.form.projectPath.value.trim() || wf.form.defaultProjectPath);
    case "ssh":
    case "kubernetes":
      return !!wf.form.machineId;
  }
}

// ── The launch form's layout ──────────────────────────────────────────────────
//
// Sections top to bottom: the mode switch, PROMPT, AGENT, WHERE (new
// workspace only), GIT (details open, git paths only), then the footer. The
// prompt, the agent and the footer never move; everything that changes height
// sits between them and grows only when the user asked for it (the details
// fold, a typed host, a warning). There is no row reservation: a section is
// as tall as what it shows.

// Rows of the prompt box when it is short: two on a short terminal (see
// `formRoomy`). A longer prompt grows the box, up to `promptMaxRows`, and
// scrolls past that.
export const PROMPT_ROWS = 3;

export const PROMPT_ROWS_SHORT = 2;

// The most rows the prompt box grows to: a quarter of the terminal, so the
// sections under it stay on screen.
export function promptMaxRows(): number {
  const h = editor.getScreenSize().height;
  return Math.max(formRoomy() ? PROMPT_ROWS : PROMPT_ROWS_SHORT, Math.floor((h > 0 ? h : 40) / 4));
}

// The mode switch: a new workspace, or here. Both options are always on
// screen; ←/→ flips it.
export function launchModeRow(wf: WorkspaceForm): WidgetSpec {
  const sel = wf.form ? wf.form.target : "new";
  const windowId = editor.activeWindow();
  const root = editor.listWindows().find((w) => w.id === windowId)?.root ?? editor.getCwd();
  const name = getSession(wf.sessions, windowId)?.label || editor.pathBasename(root) || root;
  return radio(
    [editor.t("run_agent.target_new"), editor.t("form.mode_here", { name })],
    {
      selectedIndex: sel === "new" ? 0 : 1,
      labelWidth: FORM_LABEL_W,
      key: "launch_mode",
    },
  );
}

// Whether the active agent takes a launch prompt. The prompt box is drawn for
// every agent so nothing moves when the agent changes; for one that takes no
// prompt it is read-only and out of the Tab cycle.
export function promptApplies(wf: WorkspaceForm): boolean {
  // Before an agent is chosen the prompt can already be written: most
  // agents take one, and the choice comes next.
  if (wf.form?.agentUnset) return true;
  return !!activeAgentEntry(wf)?.prompt;
}

export function promptBox(wf: WorkspaceForm, f: NewSessionForm): WidgetSpec {
  const takes = promptApplies(wf);
  const spec = text({
    value: takes ? f.startPrompt.value : "",
    cursorByte: f.startPrompt.cursor,
    // Grows with the text — the host wraps it at the box's real width — from
    // the resting size to the cap, and scrolls (caret in view) past that.
    rows: formRoomy() ? PROMPT_ROWS : PROMPT_ROWS_SHORT,
    maxRows: promptMaxRows(),
    fullWidth: true,
    placeholder: takes ? editor.t("form.prompt_placeholder") : editor.t("form.prompt_none"),
    readOnly: !takes,
    key: takes ? "start_prompt" : undefined,
  });
  // Inset from the dialog's edges: a margin on the left, and a width that
  // leaves the same on the right (a section otherwise fills its row).
  return row(spacer(2), labeledSection({ child: spec }));
}

// The agent and its own switches on one row; `custom…` adds the command row
// under it.
export function agentRowFields(wf: WorkspaceForm, f: NewSessionForm): WidgetSpec[] {
  const kids: WidgetSpec[] = [agentPresetRow(wf)];
  const entry = activeAgentEntry(wf);
  if (entry?.auto) {
    kids.push(spacer(4), toggle(f.autoMode, editor.t("form.auto_mode_short"), { key: "auto_mode" }));
  }
  if (entry?.systemPrompt && teachApplies(wf)) {
    kids.push(spacer(4), toggle(f.teachFreshCli, editor.t("form.teach_short"), { key: "teach_fresh_cli" }));
  }
  const out: WidgetSpec[] = [kids.length > 1 ? row(...kids) : kids[0]];
  if (f.agentUnset) {
    out.push(label(`⚠ ${editor.t("form.agent_choose_note")}`, { labelWidth: FORM_LABEL_W, style: WARN_STYLE }));
  }
  if (cmdVisible(wf)) out.push(...cmdField(f));
  return out;
}

// One line under WHERE saying what Launch will do to git — the preview the
// branch notes used to spell out field by field.
export function gitPlanLine(wf: WorkspaceForm, f: NewSessionForm): { text: string; style?: Partial<OverlayOptions> } | null {
  const name = plannedWorkspaceName(wf, f);
  const newBranch = f.newBranch.value.trim();
  const typedBase = f.branch.value.trim();
  if (f.backend === "local") {
    if (f.projectPathIsGit === null) return { text: editor.t("form.plan_checking") };
    if (f.projectPathIsGit === false) return { text: editor.t("form.plan_plain") };
    if (!f.createWorktree) {
      return { text: typedBase ? editor.t("form.plan_inplace_checkout", { base: typedBase }) : editor.t("form.plan_inplace") };
    }
    const base = typedBase || f.defaultBranch;
    return { text: planWorktreeText(newBranch || (typedBase ? "" : name), base, name) };
  }
  if (f.backend === "ssh") {
    if (f.remoteProbing) return { text: editor.t("form.remote_probing") };
    if (f.remoteProbeError) {
      return {
        text: isHostKeyFailure(f.remoteProbeError) ? editor.t("form.remote_untrusted") : editor.t("form.remote_unreachable"),
        style: WARN_STYLE,
      };
    }
    if (f.remoteIsGit === false) return { text: editor.t("form.plan_plain") };
    if (f.remoteIsGit === null) return null;
    if (!f.createWorktree) return { text: editor.t("form.plan_inplace") };
    return { text: planWorktreeText(newBranch || (typedBase ? "" : name), typedBase || f.remoteDefaultBranch, name) };
  }
  return null;
}

// `new worktree fresh-47, branched from origin/master` — or, when an existing
// branch is checked out rather than a new one cut, `new worktree on <base>`.
export function planWorktreeText(branch: string, base: string, name: string): string {
  if (!branch) return editor.t("form.plan_worktree_checkout", { name, base });
  return base
    ? editor.t("form.plan_worktree", { branch, base })
    : editor.t("form.plan_worktree_nobase", { branch });
}

// The WHERE section (§4.1): Project and Machine on one row, the button that
// adds a machine beside what the picked one resolves to, then either the
// repository's main clone or the folder, then one line saying what Launch
// will do to git.
export function whereFields(wf: WorkspaceForm, f: NewSessionForm): WidgetSpec[] {
  const out: WidgetSpec[] = [
    ...machineRows(wf),
    dropdown(projectOptionLabels(wf), {
      selectedIndex: projectPickIndex(wf, f),
      label: formLabel("form.project"),
      labelWidth: FORM_LABEL_W,
      key: "project",
    }),
  ];
  const r = formRepo(wf, f);
  if (r) out.push(...repoWhereRows(wf, f, r));
  else out.push(...projectPathFields(wf), ...folderRepoRows(wf, f));
  const missing = formFolderMissing(wf, f);
  if (missing) {
    // A project's folder was there once; a typed path may never have been.
    out.push(label(`✗ ${editor.t(r ? "form.folder_missing" : "form.folder_missing_path")}`, {
      labelWidth: FORM_LABEL_W,
      style: { fg: "diagnostic.error_fg" },
      wrap: true,
    }));
    // A project's folder is fixed where the project keeps it (details open
    // already shows this button beside the path).
    if (r && !f.detailsOpen) out.push(fieldColumnRow(actionButton(editor.t("form.change_clone"), "change_clone")));
  }
  if (f.detailsOpen) {
    out.push(...field(formLabel("form.workspace_short"), f.name, {
      key: "name",
      placeholder: formDefaultSessionName(wf, f) || editor.t("form.auto_generating"),
    }));
  } else {
    // A blocked project has no plan to show; its blocker says why. Nor does a
    // folder that isn't there; the line above says so.
    const plan = (r && formRepoBlocker(wf, f)) || missing
      ? null
      : r && formNeedsPlace(wf, f)
      ? (r.kind === "folder" ? null : { text: editor.t("form.plan_after_place", { name: plannedWorkspaceName(wf, f) }) })
      : gitPlanLine(wf, f);
    if (plan) out.push(label(plan.text, { labelWidth: FORM_LABEL_W, style: plan.style ?? NOTE_STYLE }));
  }
  out.push(detailsToggleRow(f));
  return out;
}

// The repository's main clone on the chosen machine (§4.1, §4.4, §4.5).
export function repoWhereRows(wf: WorkspaceForm, f: NewSessionForm, r: Repository): WidgetSpec[] {
  const blocker = formRepoBlocker(wf, f);
  const key = formMachineKey(wf, f);
  if (blocker) {
    return [label(`✗ ${blocker}`, { labelWidth: FORM_LABEL_W, style: { fg: "diagnostic.error_fg" }, wrap: true })];
  }
  const clone = formMainClone(wf, f);
  if (!clone) {
    // Nothing to do here: Launch asks where it is, once (§4.17).
    return [label(`⚠ ${editor.t("form.not_on_machine", { name: r.name, machine: machineKeyLabel(wf.projects, key!) })}`, {
      labelWidth: FORM_LABEL_W,
      style: WARN_STYLE,
      wrap: true,
    })];
  }
  if (!f.detailsOpen) {
    const line = r.kind === "folder" ? "form.folder_line" : "form.main_clone_line";
    return [label(editor.t(line, { path: tildePath(clone) }), { labelWidth: FORM_LABEL_W, style: NOTE_STYLE, wrap: true })];
  }
  return [
    readout(formLabel(r.kind === "folder" ? "repo.folder" : "form.main_clone"), tildePath(clone)),
    fieldColumnRow(actionButton(editor.t("form.change_clone"), "change_clone")),
  ];
}

// A git folder that belongs to a known repository says so, and offers to make
// it that repository's main clone or to switch to the repository (§4.7). A
// git folder of an unknown remote offers to save it as a repository.
export function folderRepoRows(wf: WorkspaceForm, f: NewSessionForm): WidgetSpec[] {
  if (f.backend !== "local" || f.projectPathIsGit !== true) return [];
  const known = folderKnownRepo(wf, f);
  if (!known) {
    if (!f.folderOrigin) return [];
    return [fieldColumnRow(actionButton(editor.t("form.save_as_repo"), "save_repo"))];
  }
  const key = formMachineKey(wf, f);
  const main = key ? known.clones[key] ?? "" : "";
  const here = formFolderPath(wf, f);
  if (main && expandHome(main) === here) {
    return [
      label(editor.t("form.folder_is_main", { name: known.name }), { labelWidth: FORM_LABEL_W, style: NOTE_STYLE }),
      fieldColumnRow(actionButton(editor.t("form.switch_repo", { name: known.name }), "switch_repo")),
    ];
  }
  return [
    label(
      main
        ? editor.t("form.folder_clone_of", { name: known.name, machine: key ? machineKeyLabel(wf.projects, key) : "", path: main })
        : editor.t("form.folder_clone_of_nomain", { name: known.name }),
      { labelWidth: FORM_LABEL_W, style: NOTE_STYLE },
    ),
    fieldColumnRow(
      actionButton(editor.t("form.make_main_clone"), "make_main_clone"),
      spacer(4),
      actionButton(editor.t("form.switch_repo", { name: known.name }), "switch_repo"),
    ),
  ];
}

// `▸ Details` / `▾ Hide details`: the fold that reveals the workspace name and
// the GIT section. A focusable row rather than a key chord — the editor's
// keymaps already spend every Alt+letter.
export function detailsToggleRow(f: NewSessionForm): WidgetSpec {
  // Hollow triangles: the filled `▸` is the focus marker.
  const text = f.detailsOpen ? `▿ ${editor.t("form.details_hide")}` : `▹ ${editor.t("form.details_show")}`;
  return fieldColumnRow(actionButton(text, "details"));
}

// The GIT section (details open): the worktree-or-in-place choice and the
// branches, for a path that is (or may be) a repository.
export function gitSectionFields(wf: WorkspaceForm, f: NewSessionForm): WidgetSpec[] {
  // A main clone still to be made will be a repository: offer the worktree
  // group as it will be, not as the empty path reads now.
  const g: NewSessionForm = formNeedsPlace(wf, f) && formRepo(wf, f)?.kind !== "folder"
    ? { ...f, projectPathIsGit: true, projectPathIsLinkedWorktree: false, remoteIsGit: true, remoteProbing: false, remoteProbeError: "", defaultBranch: f.defaultBranch || "HEAD" }
    : f;
  if (g.backend === "local") return worktreeFields(wf, g);
  if (g.backend === "ssh") return remoteWorktreeFields(wf, g);
  return [];
}

export function gitSectionShown(wf: WorkspaceForm, f: NewSessionForm): boolean {
  return f.target === "new" && f.detailsOpen && gitSectionFields(wf, f).length > 0;
}

// The footer: a rule, then the actions flush right, each with its key beside
// it — and the last error under them, when there is one.
export function formFooterRows(wf: WorkspaceForm, creating: boolean): WidgetSpec[] {
  if (!wf.form) return [];
  if (creating && wf.form.place) return placeFooterRows(wf, wf.form, wf.form.place);
  const ok = formIsSubmittable(wf);
  // One row: each button with its key beside it, the primary last.
  const actions = creating
    ? endRow(
      button(editor.t("form.btn_cancel_short"), { key: "cancel", hint: "Esc" }),
      spacer(3),
      button(editor.t("form.btn_launch_bg"), { key: "create-bg", disabled: !ok, hint: "Alt+Enter" }),
      spacer(3),
      button(editor.t("form.btn_launch"), { intent: "primary", key: "create-visit", disabled: !ok, hint: "Ctrl+Enter" }),
      spacer(2),
    )
    : endRow(
      button(editor.t("form.btn_cancel_short"), { key: "cancel", hint: "Esc" }),
      spacer(3),
      button(editor.t("run_agent.btn_run"), { intent: "primary", key: "create-visit", disabled: !ok, hint: "Ctrl+Enter" }),
      spacer(2),
    );
  const tail = wf.form.lastError
    ? [...gap(), label(editor.t("form.error_prefix") + wf.form.lastError, {
      style: { fg: "diagnostic.error_fg", bold: true },
      wrap: true,
    })]
    : [];
  return [footerRule(), ...gap(), actions, ...tail, ...gap()];
}

// Launch asks where the project is on this machine (§4.17): the question
// replaces the footer, and its answer resumes the launch.
export function placeFooterRows(wf: WorkspaceForm, f: NewSessionForm, a: PlaceAsk): WidgetSpec[] {
  const r = formRepo(wf, f);
  const machine = machineKeyLabel(wf.projects, a.machineKey);
  return [
    footerRule(),
    ...gap(),
    row(spacer(2), label(`⚠ ${editor.t("place.question", { name: r?.name ?? "", machine })}`, { style: { ...WARN_STYLE, bold: true } })),
    ...gap(),
    ...placeAskRows(wf.projectsDialog, a),
    ...gap(),
    endRow(
      button(editor.t("form.btn_cancel_short"), { key: "place_cancel" }),
      spacer(5),
      button(placeGoLabel(a, true), { intent: "primary", key: "place_go", disabled: !placeReady(wf.projectsDialog, a) }),
      spacer(3),
    ),
  ];
}

export function buildFormSpec(wf: WorkspaceForm): WidgetSpec {
  if (!wf.form) return col();
  const f = wf.form;
  const creating = f.target === "new";
  const kids: WidgetSpec[] = [
    ...gap(),
    launchModeRow(wf),
    ...gap(),
    // The agent first, then what to tell it: whether there is a prompt at
    // all, and what it means, depend on the agent chosen above it.
    sectionHeader("form.section_agent"),
    ...gap(),
    ...agentRowFields(wf, f),
    ...gap(),
    sectionHeader("form.section_prompt"),
    ...gap(),
    promptBox(wf, f),
    ...gap(),
  ];
  if (creating) {
    kids.push(sectionHeader("form.section_where"), ...gap(), ...whereFields(wf, f), ...gap());
    if (gitSectionShown(wf, f)) {
      kids.push(sectionHeader("form.section_git"), ...gap(), ...gitSectionFields(wf, f), ...gap());
    }
  }
  kids.push(...formFooterRows(wf, creating));
  return col(...kids);
}

/// The local directory a brand-new *local* workspace should default to.
///
/// Almost always the active window's cwd (`editor.getCwd()`). But when the
/// active window is a remote session (ssh / kubernetes / devcontainer), its
/// cwd is a path on the *remote* filesystem — `editor.getCwd()` returns the
/// active window's root, which for those backends is the remote root. Seeding
/// the New-Session form's Local Project Path with it roots the new *local*
/// worktree at a path that need not exist on this machine (the "new workspace
/// uses the remote fs for the local one" bug). In that case fall back to a
/// local tracked session's root — preferring the launch/base session (lowest
/// window id) — so the default stays on the local filesystem.
export function localProjectDefault(wf: WorkspaceForm): string {
  const cwd = editor.getCwd();
  // A non-empty authority label means the active window runs under a remote
  // authority; corroborate with the orchestrator's own per-session remote
  // facet (set for the active SSH / k8s row). Either signal ⇒ cwd is remote.
  const active = getSession(wf.sessions, editor.activeWindow());
  const activeIsRemote = editor.getAuthorityLabel().length > 0 || !!active?.remote;
  if (!activeIsRemote) return cwd;
  // Active window is remote: pick the lowest-id local (non-remote, non-
  // discovered) session's root — in practice the launch/base window. If there
  // is no local session at all, the home folder: the remote cwd names a
  // folder on the other machine.
  let base: AgentSession | null = null;
  for (const s of allSessions(wf.sessions)) {
    if (s.remote || s.discovered) continue;
    if (base === null || s.id < base.id) base = s;
  }
  if (base) return base.root;
  return homeDir() || cwd;
}
