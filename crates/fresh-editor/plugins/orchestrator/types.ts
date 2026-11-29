/// <reference path="../lib/fresh.d.ts" />

// The orchestrator's shared data types: a workspace (AgentSession), how one
// is created (CreateSpec, PendingCreate), the git and PR facts shown on its
// row, and the machine, project and archive records kept on disk.

// =============================================================================
// Types
// =============================================================================

// A session's coarse activity, inferred from its agent terminal and never
// from the process — so "working" means "printing", and an agent that goes
// quiet to think reads as idle or blocked until it prints again. `blocked`
// (a question on screen) and `done` (unseen finished work) are heuristics
// over the output stream — see `sessionState` — good enough to drive the
// dock's attention line, never a guarantee. `idle` is a workspace with no
// agent terminal; `unknown` is one whose terminal has printed nothing yet,
// which is the difference `agent wait --until` turns on.
export type AgentState = "working" | "blocked" | "done" | "idle" | "unknown";

// One row in the completion popup. `kind: "history"` items
// render with a leading `↶` marker + italic styling so the user
// can tell at-a-glance that the row came from their submission
// history rather than from the live completion source. Sent to
// the host via `formPanel.setCompletions`; the host renders the
// marker + style.
export type CompletionItem = { value: string; kind?: "history" };

export interface AgentSession {
  // Editor's stable session id.
  id: number;
  // Durable workspace identity (`ws-…`) reported by the host window.
  // Unlike `root` it distinguishes co-tenant workspaces sharing one
  // project root (e.g. a tab extracted to a new workspace), so manual
  // renames are keyed by it. Undefined for rows without a live window
  // (discovered worktrees, pending placeholders) and for legacy
  // workspace files that predate stable ids.
  stableId?: string;
  // Resolved display name shown in the dock. Computed by
  // `workspaceDisplayName` from three sources, most-specific first: a
  // manual rename (`renameWorkspace`, persisted per workspace), else an
  // auto-name tracking the terminal's tab title (constant workspace
  // prefix + the terminal/process title), else `hostLabel`.
  label: string;
  // The raw label the host reports for this window (root basename for a
  // fresh session). The stable fallback when there's no manual rename and
  // no terminal to track — kept separate from `label` so the resolver can
  // recompute the display name without losing the host's own name.
  hostLabel: string;
  // Last-seen terminal tab title (combined foreground process + OSC title,
  // the same string shown on the terminal's tab). Drives the auto-name
  // when the workspace hasn't been manually renamed. `undefined` until the
  // session's terminal reports a non-default title.
  terminalTitle?: string;
  // Latest explicit OSC activity signal from the session's terminal (OSC
  // 133 command markers / OSC 9;4 progress): `true` = a command/task is
  // running, `false` = it has finished. When set, this is authoritative for
  // the working/idle indicator (see `sessionState`), so an agent that goes
  // quiet mid-command still reads "working" and a finished one flips to
  // idle at once. `undefined`/`null` ⇒ no signal, fall back to output
  // timing.
  oscRunning?: boolean | null;
  // Absolute filesystem root.
  root: string;
  // Canonical project root this session belongs to (set at
  // create time from the Project Path field). Equals `root`
  // for sessions without an explicit project — the host
  // normalises at the API boundary so plugins never have to
  // distinguish `null`/`undefined`/`""`.
  projectPath: string;
  // `true` if the session was created with the worktree
  // checkbox unchecked (shared worktree / non-git path).
  sharedWorktree: boolean;
  // The terminal id Orchestrator spawned in this session, if any.
  terminalId: number | null;
  // Coarse activity, recomputed from `lastOutputAt` at render time
  // (see `sessionState`). Not authoritative on its own — the timestamp
  // is. ("active" — the focused window — is computed separately from
  // `editor.activeWindow()`.)
  state: AgentState;
  // Wall-clock ms of the most recent terminal_output for this session,
  // or null if it has never produced output (or has no terminal). This
  // is the real signal; `state` is just `Date.now() - lastOutputAt`
  // bucketed against IDLE_AFTER_MS.
  lastOutputAt: number | null;
  // The last few non-blank lines the agent terminal printed, oldest
  // first (capped at RECENT_LINES). `sessionState` matches these against
  // BLOCKED_PATTERNS to tell a "waiting on you" prompt from plain idle.
  recentLines?: string[];
  // The bottom of the agent terminal's visible screen (its last
  // RECENT_LINES non-blank rows), read once it has gone quiet. A full-screen
  // TUI parks its cursor at the top of its own UI after drawing, so the
  // cursor row `recentLines` is built from never holds its prompt — this
  // does. Cleared by new output; `screenTailPending` while a read waits.
  screenTail?: string[];
  screenTailPending?: boolean;
  // `true` once the agent has produced a sustained burst of output
  // (≥ WORK_MIN_MS) while its window was NOT the active one — i.e.
  // there is something the user hasn't seen yet. Cleared on activation.
  workedSinceSeen?: boolean;
  // Start of the current output burst (ms), for the WORK_MIN_MS check.
  burstStartAt?: number;
  // The state `sweepAttention` last saw for this session, so a change
  // into blocked/done is announced exactly once per transition.
  notifiedState?: AgentState;
  // The question line behind the last "needs you" notice for this session.
  // A blocked state that wobbles (an activation redraw reads as a short
  // "working") comes back with the same question and is not announced
  // again; a new question is a new line, and is.
  announcedPrompt?: string;
  // Wall-clock ms when orchestrator.new fired createWindow.
  createdAt: number;
  // `true` when this row is a worktree discovered on disk (via
  // `git worktree list`) that has no live editor window yet.
  // Discovered rows carry a synthetic negative `id`, no
  // `terminalId`, and dive by *attaching* a new session to
  // `root` rather than switching to an existing window. They are
  // dropped from `orchestratorSessions` the moment a real window
  // is opened at the same `root`.
  discovered?: boolean;
  // Branch checked out in this worktree (best-effort, for
  // display). Set for discovered rows; left undefined for live
  // sessions where the tab/label already carries the identity.
  branch?: string;
  // Opportunistically-gathered GitHub PR summary for this session's
  // branch (via `gh`), shown on the pill's third line. `undefined`
  // until first probed; see `PrProbe` for the lifecycle.
  pr?: PrProbe;
  // Opportunistically-gathered local git summary (ahead/behind +
  // working-tree diffstat) for the pill's second line — useful even
  // before there's a PR. Same lifecycle as `pr`.
  git?: GitProbe;
  // Wall-clock ms when this session last became the active window. Used
  // to suppress the terminal's activation redraw from registering as
  // agent activity (so selecting a session doesn't flash it `working`).
  activatedAt?: number;
  // Optional remote/cloud facet — present only for sessions whose backend is
  // not local (ssh / kubernetes / devcontainer). Drives the extra state glyph
  // + label in the dock; absent for local sessions, which render
  // exactly as before (the design's "backend-opaque" facet — see
  // K8S_WORKSPACE_UX_DESIGN.md §"Orchestrator integration").
  remote?: {
    kind: SessionBackend;
    // Short human identity for the row (e.g. `deploy@build-01`, `ns/pod`).
    detail: string;
    state: "starting" | "running" | "stopped" | "error";
  };
  // Present while this workspace is still being built (the non-blocking
  // New-Workspace flow — see `startPendingWorkspace`). A LOCAL create owns
  // a real window from the moment it is asked for, so the row is a full
  // workspace throughout — switchable, renameable, filable, closable — and
  // `pending` only says that its *contents* are still on their way (the
  // window renders the host's "being created" page instead of a buffer).
  // A remote create has no window until its connect resolves, so its row is
  // still a synthetic placeholder (negative `id`, `terminalId` null). Either
  // way, success clears `pending` and failure flips `phase` to `"error"`,
  // leaving retry / dismiss on the row.
  pending?: PendingCreate;
  // Overrides the root as this row's dock-order key (see `stableOrderKey`).
  // Set on a workspace born as a placeholder: its root changes underneath
  // it when the worktree it was standing in for is finally created, and
  // without a fixed key the row would jump to the bottom of the dock at
  // exactly the moment it came alive.
  orderKey?: string;
}

// A workspace-create request captured off the (now-closing) New-Workspace
// form so the background worker — and any later retry — never has to read
// form state that no longer exists. One variant per submit path.
export type RemoteFacet = NonNullable<AgentSession["remote"]>;

export type CreateSpec =
  | {
      backend: "local";
      // Directory the session roots at (typed value or resolved default).
      projectPath: string;
      // Explicit workspace name; "" ⇒ auto-generate at create time.
      name: string;
      // Agent command; "" ⇒ a bare terminal.
      cmd: string;
      // Enable the agent's auto/reduced-approval mode (adds the agent's
      // documented flag, e.g. `claude --permission-mode auto`). Only honoured
      // for a command that resolves to a known agent with an `auto` flag;
      // ignored for a bare terminal / unknown command.
      auto: boolean;
      // Initial prompt to hand the agent at launch (positional or via the
      // agent's prompt flag). "" ⇒ no prompt. Only applied to a resolved agent
      // that documents a prompt argument; never replayed on resume.
      startPrompt: string;
      // Inject the Fresh CLI system prompt + mint a capability token so the
      // agent can drive the editor from the shell. Only honoured for a command
      // that resolves to an agent with a `systemPrompt` strategy.
      teachFreshCli: boolean;
      // "Checkout branch": an existing branch/ref to check out (worktree) or
      // switch to (in-place). "" ⇒ the detected default branch (worktree only).
      branch: string;
      // "New branch name": when set, create the worktree on a freshly-cut
      // branch off the checkout branch (or default). "" ⇒ no new branch.
      // Ignored in the non-worktree (in-place checkout) path.
      newBranch: string;
      // Create a fresh worktree (only honoured when the path is a git tree).
      createWorktree: boolean;
      // Row label + project shown on the pending dock row.
      displayLabel: string;
      displayProject: string;
      // Requested by a script (`newWorkspace`), not the dialog: its agent
      // is not the user's choice, so the dialog does not reopen on it.
      fromScript?: boolean;
    }
  | {
      backend: "ssh" | "kubernetes";
      // The host payload handed to `attachRemoteAgent`.
      spec: RemoteAgentSpec;
      // Facet stamped on both the born window and the pending placeholder.
      facet: RemoteFacet;
      displayLabel: string;
      displayProject: string;
      // The command to persist as `orchestrator.last_cmd` on success (ssh
      // remembers it), or "" to persist nothing.
      persistCmd: string;
      // When set, `git worktree add` runs on the remote host before the
      // attach and the session roots at what it creates, instead of at the
      // transport's `remote_path`. Carried on the spec rather than resolved
      // at submit so a retry — or a row restored after a restart — re-runs
      // the same create rather than a different one.
      remoteWorktree?: RemoteWorktreePlan;
    };

export interface RemoteWorktreePlan {
  // ssh argv up to and including the destination; a remote command is
  // appended to it.
  ssh: string[];
  // A path inside the repository, as the user typed it. The repository root
  // and the remote's `$HOME` are both resolved on the far side: this side
  // knows neither the remote's `$HOME` nor its repo layout, and a guess at
  // either is a path that works for one user and silently not for another.
  path: string;
  // Worktree directory name under `~/.fresh/worktrees/<repo>/`.
  name: string;
  // Existing ref to fork from; "" = whatever the remote has checked out.
  base: string;
  // New branch to cut; "" = check `base` out instead.
  newBranch: string;
}

export interface PendingCreate {
  // `"creating"` while the background create/connect runs; `"error"` once it
  // has failed; `"paused"` for a row restored from a previous session that
  // hasn't been resumed yet. Both `error` and `paused` offer retry / dismiss.
  phase: "creating" | "error" | "paused";
  // Human status shown on the row while creating, or the failure reason
  // when `phase === "error"`. Changed only through `setPendingStatus`, which
  // keeps the placeholder's page in step; readonly so nothing else can.
  readonly message: string;
  // Everything the worker needs to (re-)run the create.
  spec: CreateSpec;
  // `true` when the user chose "Create & Visit": once the workspace is real,
  // focus follows into it (dive) instead of staying put. `false` for "Create
  // in Background" (and for restored/resumed rows — a relaunch never yanks
  // focus). Either way the create itself is non-blocking.
  visit: boolean;
  // The placeholder window's seed buffer, which this workspace's page is
  // drawn into (see `renderPlaceholderPage`). Absent only for a row whose
  // window is gone.
  bufferId?: number;
}

// Local git summary + freshness bookkeeping (mirrors `PrProbe`).
export interface GitProbe {
  status: "loading" | "ok";
  fetchedAt: number;
  info?: GitStat;
}

// Compact working-tree + branch-position summary, from
// `git status --porcelain=v2 --branch` and `git diff --shortstat HEAD`.
export interface GitStat {
  branch?: string;
  // Commits ahead / behind the upstream (or base), when an upstream
  // is configured.
  ahead?: number;
  behind?: number;
  // Count of dirty paths (staged + unstaged + untracked).
  dirty?: number;
  // Uncommitted line churn vs HEAD.
  added?: number;
  deleted?: number;
}

// PR info gathered for a session, plus the freshness bookkeeping that
// keeps the probe opportunistic (never blocks a render, refreshes on a
// slow cadence). `status` distinguishes "haven't looked", "looking",
// "looked, no PR / gh unavailable", and "have a PR".
export interface PrProbe {
  status: "loading" | "none" | "ok";
  // Wall-clock ms of the last completed probe (success or "none"),
  // used to throttle re-probes.
  fetchedAt: number;
  info?: PrInfo;
}

// The subset of `gh pr view --json …` we surface. All optional so a
// partial/older `gh` still renders what it can.
export interface PrInfo {
  number: number;
  // Parsed from gh's "OPEN" | "MERGED" | "CLOSED"; an unknown value reads as
  // open, which is what gh reports for a PR still in review.
  state: "open" | "merged" | "closed";
  isDraft?: boolean;
  // "APPROVED" | "CHANGES_REQUESTED" | "REVIEW_REQUIRED" | "".
  reviewDecision?: string;
  // gh's MERGEABLE / CONFLICTING / UNKNOWN.
  mergeable?: string;
  // Rolled-up CI: counts derived from statusCheckRollup.
  checksPass?: number;
  checksFail?: number;
  checksPending?: number;
  // Count of (review) comments.
  comments?: number;
}

// New-session form state. `null` ⇒ the floating form isn't
// open. Each field's `value` + `cursor` mirrors what the host
// renders inside the panel's TextInput widgets; `lastError`
// is rendered as a styled error row inside the form when the
// most recent submit failed (status bar would get clobbered —
// see MEMORY.md).
// Where a new session runs. `local` is today's worktree/folder flow; the
// other three sit behind the `Authority` seam (SSH remote host, a Kubernetes
// pod via `kubectl exec`, or a devcontainer). The New Session dialog shows a
// "Run in:" tab row so the user picks one and the body swaps to its fields.
export type SessionBackend = "local" | "ssh" | "kubernetes" | "devcontainer";

// Where the New Workspace form can put a session. A devcontainer is a
// property of a project rather than of where a machine is, so it is its own
// group in the Machine control rather than one of the hosts (design §5.1).
export type FormBackend = "local" | "ssh" | "kubernetes" | "devcontainer";

export interface DockSettings {
  auto_open_dock?: "auto" | "always" | "never";
  notifications?: "all" | "needs-you" | "off";
  notify_sound?: boolean;
  detection_rules_url?: string;
  default_view?: "card" | "compact";
  show_all_worktrees?: boolean;
  worktree_refresh_seconds?: number;
  show_empty_workspaces?: boolean;
}

// =============================================================================
// Dock folder tree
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
// =============================================================================

export interface DockFolder {
  id: string; // stable unique id, e.g. "df3"
  name: string;
  parent: string | null; // parent folder id; null = top level
}

// The rule set in force: where it came from and its version, for
// `explainState` and the CLI's `agent explain`.
export interface DetectionRules {
  version: number;
  source: "built-in" | "file" | "url";
  blocked: string[];
  workMinMs?: number;
  idleAfterMs?: number;
  recentLines?: number;
}

// The decision chain behind a session's state, in plain words, so a wrong
// badge is a bug report with evidence: what the terminal said, how long
// ago, which rule fired, which rule set was in force.
export interface StateExplanation {
  state: AgentState;
  reasons: string[];
  question: string | null;
  rule: string | null;
  outputAgeMs: number | null;
  osc: boolean | null;
  unseenWork: boolean;
  recentLines: string[];
  rules: { version: number; source: string };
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

export interface StatusSymbol {
  // The single glyph painted in the left margin.
  glyph: string;
  // Theme key for the glyph colour, resolved by the host.
  fg: string;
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

export type Entry = { text: string; style?: Record<string, unknown> };

// =============================================================================
// Lifecycle actions: Stop / Archive / Delete, and their confirmation
// =============================================================================

export type LifecycleAction = "stop" | "archive" | "delete";

// ---------------------------------------------------------------------
// Archive manifest — `<XDG>/orchestrator/<repo-slug>/archived.json`.
// Records sessions that have been archived (stopped + worktree moved
// to `.archived/`). Written by the Archive action, read back by
// `listArchived` / `unarchiveWorkspace` on the plugin API. No dock UI
// surfaces archived rows yet; when one does it reads the same two
// functions rather than re-walking the manifests.
// ---------------------------------------------------------------------

export interface ArchivedSession {
  label: string;
  /** Current path of the moved worktree, under `.archived/`. */
  root: string;
  /** Path the worktree lived at before archiving. */
  original_root: string;
  /** Branch the worktree was on. */
  branch: string;
  /** ISO 8601 timestamp of when the session was archived. */
  archived_at: string;
  /**
   * Repo the entry belongs to. The manifest lives under a *slug* of this
   * path, and slugging is one-way, so without it a reader that found the
   * file by scanning the data directory cannot name the repo the entry
   * came from — which `git worktree move` needs to put it back. Absent in
   * manifests written before this field existed; `archivedRepoRoot`
   * recovers it from the archived worktree itself in that case.
   */
  repo_root?: string;
}

export interface ArchiveManifest {
  version: number;
  sessions: ArchivedSession[];
}

/// Why the default branch is bare `HEAD`: there is no `origin`, or there
/// is one whose default branch (`refs/remotes/origin/HEAD`) was never set.
export type HeadFallback = "no_origin" | "origin_head_unset";

// =============================================================================
// Worktree classification & discovery
//
// Two distinct git facts drive the "attach to an existing worktree"
// flows:
//
//   * `classifyWorktree(path)` answers "is this path a *linked*
//     worktree, and if so what repo does it belong to?" — used by
//     the new-session form to attach (rather than fork) when the
//     user points Project Path at an existing worktree.
//   * `listLinkedWorktrees(repoRoot)` enumerates every linked
//     worktree of a repo (via `git worktree list --porcelain`) —
//     used to surface on-disk worktrees in the Open dialog without
//     the user adding them by hand.
// =============================================================================

export interface WorktreeInfo {
  // `git rev-parse --show-toplevel` for the path.
  toplevel: string;
  // Canonical main-worktree root (dirname of `--git-common-dir`).
  // This is the repo the worktree belongs to, used as the
  // session's `projectPath` so attached worktrees group under
  // their repo in the dock.
  mainRoot: string;
  // `true` when the path is a *linked* worktree (its per-worktree
  // git dir differs from the shared common dir), i.e. a tree
  // created by `git worktree add` rather than the main checkout.
  isLinked: boolean;
  // Branch checked out there (`refs/heads/<name>` short form), or
  // empty when detached.
  branch: string;
}

export interface ParsedWorktree {
  path: string;
  branch: string;
  detached: boolean;
  // git still has metadata for the worktree (`.git/worktrees/<id>`) but its
  // directory is gone — deleted with `rm -rf` rather than
  // `git worktree remove`. git keeps listing it, with a `prunable` line,
  // until someone runs `git worktree prune`.
  prunable: boolean;
}

// =============================================================================
// Machines — Fresh's own registry of hosts to run workspaces on (design §5).
//
// The registry is Fresh state in the platform data dir; `~/.ssh/config` is
// read for the host picker and never written, so a host saved here is a Fresh
// machine and a host there is an ssh host. A machine is tested before it is
// saved and the result is reported beside the fields that caused it — an
// error naming neither the cause nor the field is what this dialog avoids.
// =============================================================================

export type MachineKind = "ssh" | "kubernetes";

// The outcome of the last `Test connection`, kept with the machine.
export interface MachineTest {
  ok: boolean;
  at: number;
  summary: string;
}

export interface Machine {
  id: string;
  name: string;
  kind: MachineKind;
  // ssh: `[user@]host[:port]`, an identity file, extra ssh arguments.
  target: string;
  identity: string;
  options: string;
  // kubernetes: kubeconfig context, namespace, a pod name or `-l` selector.
  context: string;
  namespace: string;
  pod: string;
  // Where a workspace on this machine is rooted unless the form says otherwise.
  path: string;
  lastTest: MachineTest | null;
}

// A caret position in a text field, in UTF-8 bytes — the unit the host's
// text inputs use. Branded so a string's `.length` (UTF-16 code units, wrong
// for any non-ASCII text) can't be stored as one; `fieldOf` and `utf8Len`
// make them.
export type Utf8Offset = number & { readonly __utf8Offset: true };

export type Field = { value: string; cursor: Utf8Offset };

export interface RemoteGitProbe {
  // `null` when the host could not be reached or the answer was not
  // usable — distinct from `false`, which is a host that answered and is
  // not a repository.
  isGit: boolean | null;
  repoRoot: string;
  defaultBranch: string;
  error: string;
}

export interface MachineTestResult {
  ok: boolean;
  summary: string;
  detail: string;
}

// =============================================================================
// Repositories — what a workspace works on, apart from where it runs.
//
// A repository is a remote plus, per machine, the **main clone** new worktrees
// are cut from. It lives in the editor's state store next to machines, one
// entry per repository, for the same reason machines do (see `MACHINES_NS`).
// Nothing here searches a machine for clones: a main clone is only ever a path
// the user typed or browsed to, and Fresh checks that path and no other.
// =============================================================================

export interface Repository {
  id: string;
  name: string;
  // The clone URL. Empty for a local-only repository, which can be pointed at
  // but never cloned.
  remote: string;
  // Where a new main clone goes when one is made; `<name>` is the repository's
  // name.
  cloneNewTo: string;
  // Machine key (see `machineOptionKey`) → that machine's main clone.
  clones: Record<string, string>;
  // A plain folder rather than a git repository: no remote, no worktrees —
  // a workspace opens in the folder itself. Absent means git.
  kind?: "folder";
}

// How a main-clone path checks out. Only the path given is looked at.
export interface ClonePathCheck {
  state: "ok" | "missing" | "wrong_remote" | "not_git" | "unreachable" | "empty";
  branch: string;
  dirty: boolean;
  origin: string;
  error: string;
  // The clone's top folder, when the path is inside one.
  top?: string;
}

// A `git clone` in progress. `done` resolves when it has finished, failed or
// been cancelled; `cancel` stops it and resolves once it has cleaned up.
export interface CloneJob {
  done: Promise<SpawnResult>;
  cancel(): Promise<void>;
  // Whether `cancel` was called: a cancelled clone records nothing.
  readonly cancelled: boolean;
}
