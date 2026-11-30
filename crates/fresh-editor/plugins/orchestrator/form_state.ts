/// <reference path="../lib/fresh.d.ts" />

// The New Workspace form's state: what WorkspaceForm holds and the form's
// own shape. Kept apart from form.ts so drawing the form (form_view.ts) and
// acting on it (form.ts) can both use it.

import { type FormSeed } from "../lib/discovery.ts";
import { FloatingWidgetPanel } from "../lib/widgets.ts";
import { type Creator } from "./create.ts";
import { type ExternalSessions } from "./external.ts";
import { type MachineDialog } from "./machine_dialog.ts";
import { type Machines } from "./machines.ts";
import { type PlaceholderPages } from "./placeholder.ts";
import { type PlaceAsk, type ProjectsDialog } from "./projects_dialog.ts";
import { type Projects } from "./repositories.ts";
import { type Sessions } from "./sessions.ts";
import { type CompletionItem, type DockView, type Field, type FormBackend, type HeadFallback } from "./types.ts";

const editor = getEditor();

// The New Workspace form while it is open or set aside, and what the next
// one opens with. Make one with `createWorkspaceForm`; only this module
// reads or changes its fields.
export interface WorkspaceForm {
  dock: DockView;
  sessions: Sessions;
  machines: Machines;
  projects: Projects;
  projectsDialog: ProjectsDialog;
  machineDialog: MachineDialog;
  placeholders: PlaceholderPages;
  external: ExternalSessions;
  creator: Creator;
  form: NewSessionForm | null;
  formPanel: FloatingWidgetPanel | null;
  suspendedForm: NewSessionForm | null;
  /** A machine picked for the next form to open on. `undefined` = nobody
  *  asked, so the last one used applies. */
  pendingFormMachine: FormSeed | undefined;
  /** Fields the next New Workspace form opens with, set when a discovered
  *  session is rejoined. Consumed once, like `pendingFormMachine`. */
  pendingFormPrefill: | {
    projectPath: string;
    cmd: string;
    createWorktree?: boolean;
    /** The session's own name, for the workspace it becomes. */
    label?: string;
    /** The Claude cloud session this workspace is a teleported copy of. */
    teleportOf?: string;
  }
  | null;
  // A repository asked for by whoever opens the form (the Repositories dialog's
  // `New workspace here`); consumed by the next open.
  pendingFormRepo: string | null;
  // `visit`: "Create & Visit" — focus follows into the workspace once it's real.
  // `!visit`: "Create in Background" — stay put. Both are non-blocking.
  // One launch per press. The form stays open across a couple of awaits
  // (naming a free worktree, making the placeholder window), so a second
  // Ctrl+Enter in that gap would otherwise start a second create.
  formSubmitInFlight: NewSessionForm | null;
}

export function createWorkspaceForm(dock: DockView, sessions: Sessions, machines: Machines, projects: Projects, projectsDialog: ProjectsDialog, machineDialog: MachineDialog, placeholders: PlaceholderPages, external: ExternalSessions, creator: Creator): WorkspaceForm {
  return {
    dock,
    sessions,
    machines,
    projects,
    projectsDialog,
    machineDialog,
    placeholders,
    external,
    creator,
    form: null,
    formPanel: null,
    suspendedForm: null,
    pendingFormMachine: undefined,
    pendingFormPrefill: null,
    pendingFormRepo: null,
    formSubmitInFlight: null,
  };
}

export interface NewSessionForm {
  // Where the agent lands: a terminal in the CURRENT workspace, or a brand-new
  // one. This is the dialog's top-level mode switch — "current" hides every
  // workspace-creation control (backend tabs, Project Path, Workspace Name,
  // the Advanced fold), leaving just "which agent, with what options", which
  // is the whole of the old separate Run-Agent dialog. "new" reveals them all.
  //
  // Both entry points open *this* form; they differ only in what they default
  // this field to (Run Agent → "current", New Workspace → "new"). Keeping one
  // form is what stops the two launch paths drifting apart — they used to be
  // separate dialogs with separate submit functions, and the current-workspace
  // one silently dropped the agent-resume argv.
  target: RunAgentTarget;
  // The `▸ Details` fold: shows the workspace name and the GIT section.
  // Remembered across opens (`orchestrator.launch_details_open`).
  detailsOpen: boolean;
  // The Project control: a repository's id, or null for `Folder…`.
  repoId: string | null;
  // A local git folder's `origin`, read by the folder probe, so the form can
  // say when the folder is a clone of a known repository.
  folderOrigin: string;
  // Launch found the project isn't on this machine yet and asks where it is
  // (§4.17); `visit` is the launch to resume once answered.
  place: (PlaceAsk & { visit: boolean }) | null;
  // Which backend the session runs in, as the Machine control set it: drives
  // the connection fields and the submit path. Only meaningful when
  // `target === "new"`.
  backend: FormBackend;
  // The saved machine chosen in the Machine control (design §5.1), or null
  // for Local and the devcontainer. A remote workspace only ever runs on a
  // saved machine: the Machines dialog is where one is added.
  // `machinePick` indexes `machineOptions()`.
  machineId: string | null;
  machinePick: number;
  // Where on the saved machine the workspace is rooted (blank = the
  // machine's default path), for an ssh and a Kubernetes machine.
  sshPath: Field;
  k8sWorkspace: Field;
  // Project Path: the directory the session is rooted at. When
  // `createWorktree` is true (default for git paths) this is
  // the *base* repo for `git worktree add`. When false, this
  // is the session root itself (no git interaction).
  projectPath: Field;
  name: Field;
  cmd: Field;
  // Initial prompt handed to a supporting agent at launch (a single-line box,
  // shown only for the local backend where agent launch is wired). Ignored for
  // a bare terminal / an agent with no prompt argument.
  startPrompt: Field;
  // "Auto mode" toggle — adds the resolved agent's auto/reduced-approval flag
  // to the launch (and resume) argv. Only meaningful for an agent that
  // documents such a flag; the checkbox is hidden otherwise.
  autoMode: boolean;
  // "Teach Fresh CLI" toggle — injects a system prompt teaching the agent the
  // `fresh` CLI and mints a capability token so it can drive the editor. Only
  // meaningful for an agent with a `systemPrompt` injection strategy; the
  // checkbox is hidden otherwise.
  teachFreshCli: boolean;
  branch: Field;
  // "New branch name" field (Advanced): when set, the new worktree is
  // created on a freshly-cut branch (`git worktree add -b <newBranch>`).
  // Empty ⇒ use the "Checkout branch" value (or the default) instead.
  newBranch: Field;
  // The agent selector is on `custom…`: picked from the dropdown, or
  // implied by a command no preset spells. Reveals the command field —
  // and keeps it revealed while the user types a command that happens to
  // spell a preset, so the field they are typing in does not vanish.
  agentCustom: boolean;
  // No agent chosen yet: a first launch, with no last-used agent to fall
  // back on. The selector shows `Choose an agent…` and nothing launches
  // until one is picked — the terminal is a choice, not a silent default.
  agentUnset: boolean;
  // The name the created workspace takes on the dock when it is not the
  // name field's (a session imported with a worktree: the field names the
  // worktree and branch, so it holds a slug of this). Undefined: the field's.
  // Only while the field still reads `prefillName`: a name typed over the
  // proposed one is the user's, for the workspace as for its worktree.
  displayName?: string;
  // The name field's value as a prefill proposed it (an imported session's
  // name), so a submit can tell it from one the user typed.
  prefillName?: string;
  // The Claude cloud session the created workspace is a teleported copy of,
  // remembered so the session's external session row can say where the copy went.
  teleportOf?: string;
  // Whether to create a new git worktree under
  // `<XDG>/orchestrator/<slug>/<session>/` (true) or run the
  // session directly inside `projectPath` (false). Enabled
  // only when the resolved `projectPath` is inside a git
  // working tree (`projectPathIsGit === true`). Forced to
  // false on non-git paths and the checkbox is disabled.
  createWorktree: boolean;
  // The remote counterpart of `projectPathIsGit` and friends, kept separate
  // because the local probes run against `projectPath` on this filesystem
  // and these run against `sshPath` on another one. `null` = not yet known,
  // which is the state the toggle must not read as "no".
  remoteIsGit: boolean | null;
  remoteRepoRoot: string;
  remoteDefaultBranch: string;
  // Set when the host could not be reached at all, so the form can say "cannot
  // tell from here" rather than "not a git repository" — a difference the
  // user can act on.
  remoteProbeError: string;
  // `true` while a remote probe is in flight, so the row can say so instead
  // of looking like a settled answer.
  remoteProbing: boolean;
  remoteProbeToken: number;
  lastError: string | null;
  // Resolved canonical project root from the editor's cwd —
  // surfaced as the Project Path placeholder. Empty while the
  // async probe runs at `openForm` time.
  defaultProjectPath: string;
  // `true`: resolved Project Path is inside a git working
  // tree (worktree checkbox enabled). `false`: non-git path
  // (checkbox disabled, branch field inert). `null`: probe
  // in flight (keep checkbox in its last-known state).
  projectPathIsGit: boolean | null;
  // The resolved Project Path is not a folder on disk: a project whose folder
  // was moved, renamed or deleted since it was added, or a path typed wrong.
  // Launch is held back and the form says so, instead of a workspace whose
  // terminal opens elsewhere. `null`: the path changed and its probe hasn't
  // landed yet, so nothing is claimed either way (the create itself refuses a
  // missing folder, so a launch in that window still can't go astray).
  projectPathMissing: boolean | null;
  // `true` when the resolved Project Path is itself an existing
  // *linked* worktree (created by `git worktree add`). In that
  // case leaving "Create a new git worktree" unchecked attaches
  // the session to it as a managed worktree rather than treating
  // it as a shared root. The probe defaults the checkbox to
  // unchecked when it first detects this, and `buildFormSpec`
  // surfaces an explanatory hint. `null` while the probe runs.
  projectPathIsLinkedWorktree: boolean | null;
  // Concrete session name the auto-generator would produce
  // for the current Project Path (e.g. "session-3"). Surfaced
  // as the Session Name placeholder so the user sees the
  // exact name an empty submit would create. Empty while the
  // refs probe runs.
  defaultSessionName: string;
  // Resolved default branch (e.g. "origin/main"). Empty while
  // the async `git fetch + symbolic-ref` probe is in flight;
  // the branch input's placeholder reads this so the user sees
  // the exact base ref the worktree will fork off if they
  // leave the field blank.
  defaultBranch: string;
  // Why the default branch fell through to bare `HEAD`, or null when
  // it did not: no `origin` is configured, or `origin` is but its
  // `refs/remotes/origin/HEAD` is not set. Surfaced in the
  // placeholder (`HEAD  (no origin configured)`) so the user knows
  // why.
  defaultBranchFallback: HeadFallback | null;
  // Token incremented every time the user changes the Project
  // Path field. Async probes (is-git, session-name, default-
  // branch) capture the token at launch and bail on result if
  // a newer token has been issued — prevents stale probes from
  // overwriting fresh state on rapid typing.
  probeToken: number;
  // Per-field input-history cursor. -1 = "not in history"
  // (showing the user's current draft). 0 = most recent, 1 =
  // older, etc. (Now only consulted by the host-side `↶`
  // history rows mixed into the completion popup — Up/Down on a
  // history-bearing field reopens the popup, where historical
  // entries appear after live completion candidates.)
  historyCursor: { project_path: number; name: number; cmd: number; branch: number };
  // Saved draft text per field: when the user first presses Up
  // we squirrel away whatever was in `value` so Down can
  // restore it.
  historyDraft: { project_path: string; name: string; cmd: string; branch: string };
  // Inline-dropdown completion state. `field` names which input
  // the suggestion list belongs to; the list is only rendered
  // while that input is focused. `items` is the post-filter set
  // (already in display order); `selectedIndex` is the
  // highlighted row. `anchor` is the value the user had typed
  // when the candidates were last fetched — used to ignore
  // stale async results that land after the user keeps typing.
  // `token` mirrors the project-path probe pattern: every fresh
  // fetch bumps it; results bail if they're not the latest.
  completion: {
    field: "project_path" | "branch" | null;
    items: CompletionItem[];
    selectedIndex: number;
    anchor: string;
    token: number;
  };
}

// Where a launch lands: a terminal in the CURRENT workspace, or a fresh
// worktree + window. The New-Workspace form's top-level switch (see
// `NewSessionForm.target`); "Run Agent…" is that same form opened on
// "current".
export type RunAgentTarget = "current" | "new";
