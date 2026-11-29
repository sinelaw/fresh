/// <reference path="../lib/fresh.d.ts" />

// Creating workspaces without blocking: a pending row and placeholder page
// appear at once, the create runs in the background (local ones in
// parallel, remote ones one at a time), and the row becomes the workspace,
// or says what failed with Retry and Dismiss.

import { splitAgentCmd } from "../lib/agent_launch.ts";
import { label, raw } from "../lib/widgets.ts";
import { FRESH_CLI_ALLOW_SCRIPT, FRESH_CLI_SYSTEM_PROMPT, agentEntryForCmd, resolveAgentLaunch } from "./agents.ts";
import { type DockStore, customNameFor, recordInteraction, workspaceCustomName } from "./dock_store.ts";
import { classifyWorktree, detectDefaultBranch, pathIsInsideGitWorkTree, resolveCanonicalRepoRoot } from "./git.ts";
import { appendHistory } from "./history.ts";
import { type HostKeyQuestion, offerHostKeyTrust } from "./hostkey.ts";
import { REMOTE_CREATE_TIMEOUT_S, createRemoteWorktree, specSshArgv } from "./machines.ts";
import { nextAutoSessionName } from "./names.ts";
import { type PlaceholderPages, dropPlaceholderPage, syncPreparingPage } from "./placeholder.ts";
import { type Sessions, allSessions, dropSession, forgetDiscoveredId, getSession, knownDiscoveredId, markClosing, putSession } from "./sessions.ts";
import { lastNonEmptyLine, spawnCollect } from "./shell.ts";
import { isHostKeyFailure, isLocalDir } from "./ssh.ts";
import { type AgentSession, type CreateSpec, type DockView, type FormView, type RemoteFacet } from "./types.ts";
import { normRoot, slugify } from "./util.ts";

const editor = getEditor();

// The creates under way: the remote queue, the one connecting, and who is
// waiting for which create's outcome. Make one with `createCreator`; only
// this module reads or changes its fields.
export interface Creator {
  dock: DockView;
  form: FormView;
  sessions: Sessions;
  dockStore: DockStore;
  hostKey: HostKeyQuestion;
  placeholders: PlaceholderPages;
  // Facet to stamp onto the next born-attached remote window when it surfaces in
  // `reconcileSessions` (via the core `window_created` hook). Set just before
  // `attachRemoteAgent({ window: true })`, consumed by the first new live window.
  pendingRemoteFacet: AgentSession["remote"] | null;
  // Only one remote attach may be in flight at a time. The host's
  // `cancelRemoteAgent()` cancels *every* in-flight connect, so
  // backgrounding two concurrent remote creates would let cancelling one
  // tear down the other. Remote pending rows therefore run one at a time:
  // `remoteAttachBusy` gates the in-flight connect and `remoteCreateQueue`
  // holds the pending ids waiting their turn. Local creates have no such
  // constraint and run immediately, in parallel.
  remoteAttachBusy: boolean;
  remoteCreateQueue: number[];
  // The pending id whose remote connect is currently in flight (null when
  // none). Dismissing exactly this row must tear the connect down via
  // `cancelRemoteAgent`; a queued row hasn't started one.
  remoteInFlightId: number | null;
  createOutcomeResolvers: Map<number, (r: CreateOutcome) => void>;
}

export function createCreator(dock: DockView, form: FormView, sessions: Sessions, dockStore: DockStore, hostKey: HostKeyQuestion, placeholders: PlaceholderPages): Creator {
  return {
    dock,
    form,
    sessions,
    dockStore,
    hostKey,
    placeholders,
    pendingRemoteFacet: null,
    remoteAttachBusy: false,
    remoteCreateQueue: [],
    remoteInFlightId: null,
    createOutcomeResolvers: new Map<number, (r: CreateOutcome) => void>(),
  };
}

// =============================================================================
// Module state — editor-global, survives every dive.
// =============================================================================

// Take the facet waiting for a born-attached window, if one is.
export function claimPendingRemoteFacet(cr: Creator): AgentSession["remote"] | undefined {
  const f = cr.pendingRemoteFacet ?? undefined;
  cr.pendingRemoteFacet = null;
  return f;
}

// `attachRemoteAgent` rejects with an Error whose message is the host's
// reason (ssh diagnostic, a window-creation failure, a bad spec, …).
export function remoteAttachErrorText(e: unknown): string {
  const msg = e instanceof Error ? e.message : String(e ?? "");
  return msg.trim() || editor.t("err.connection_failed");
}

// The "Creating…" / "Connecting…" line shown on a freshly-launched row.
export function pendingCreatingMessage(spec: CreateSpec): string {
  return spec.backend === "local"
    ? editor.t("dock.pending_creating")
    : editor.t("dock.pending_connecting");
}

// Open a workspace that is still being built and — unless it is a restored
// (paused) row — close the form, surface the dock, and launch the background
// worker. Resolves to the row's id.
//
// A LOCAL workspace is a *real window* from this moment: the host opens it
// with its own id, durable stable id, and label, showing a "being created"
// page in place of its contents. That is what makes the wait bearable — the
// user is taken into the workspace they asked for straight away (Create &
// Visit) instead of being left on the previous one and having focus yanked
// out from under them whenever `git worktree add` happens to finish. It is
// also what makes the row a first-class workspace while it builds: renaming,
// filing it into a folder, switching to it and closing it all work on the
// window, not on a stub that only offers "dismiss".
//
// A REMOTE workspace gets the same treatment. Its window used to be born by
// the connect itself (`attachRemoteAgent`), which meant there was nothing to
// land in while it ran and nothing to report on when it failed; the connect
// now adopts this placeholder instead (`adopt_window`).
export async function startPendingWorkspace(
  cr: Creator,
  spec: CreateSpec,
  opts?: { restored?: boolean; visit?: boolean; label?: string },
): Promise<number> {
  const restored = opts?.restored === true;
  const remoteFacet: RemoteFacet | undefined =
    spec.backend === "local" ? undefined : { ...spec.facet };
  // A restored row keeps the name it last showed (the resolved / relabelled
  // one persisted alongside the spec); a fresh row starts from the spec's
  // capture-time display label.
  const label = opts?.label || spec.displayLabel;
  const message = restored
    ? editor.t("dock.pending_interrupted")
    : pendingCreatingMessage(spec);
  // Focus follows into the new workspace *now*, while it is still empty —
  // never later, when it finishes. A create that grabs the keyboard minutes
  // after the click interrupts whatever the user moved on to.
  const visit = !restored && opts?.visit === true;

  let id: number;
  let stableId: string | undefined;
  let bufferId: number | undefined;
  let root: string;
  if (spec.backend === "local") {
    // Root the placeholder at the project directory: the workspace's own
    // directory is exactly what does not exist yet. The adopt step re-roots
    // the window onto the worktree once it has been created.
    const born = await editor.createPreparingWindow({
      root: spec.projectPath,
      label,
      message,
      activate: visit,
    });
    id = born.windowId;
    stableId = born.stableId || undefined;
    bufferId = born.bufferId || undefined;
    root = spec.projectPath;
  } else {
    // A remote workspace gets the same placeholder window a local one does,
    // and for the same two reasons: the user lands in the workspace they
    // asked for straight away instead of being left on the previous one, and
    // a connect that never arrives has a page of its own to say so on.
    //
    // It used to get a synthetic row and no window, because the window was
    // born by the connect itself — so pressing Create against an unreachable
    // machine looked like nothing had happened, and the eventual error could
    // only be reported as a line at the bottom of the dock.
    //
    // The window is anchored at a *local* directory because the workspace's
    // own root is on a machine we have not reached yet; the connect re-roots
    // it onto the remote path when the session adopts it (`adopt_window`).
    // The row keeps a synthetic root of its own so it cannot collide with a
    // real workspace at the anchor.
    const anchor = editor.getCwd();
    const born = await editor.createPreparingWindow({
      root: anchor,
      label,
      message,
      activate: visit,
    });
    id = born.windowId;
    stableId = born.stableId || undefined;
    bufferId = born.bufferId || undefined;
    root = `pending:${id}`;
  }
  putSession(cr.sessions, id, {
    id,
    stableId,
    label,
    hostLabel: label,
    root,
    // Pin the dock slot to the row's identity, not to a root that is about
    // to change under it.
    orderKey: `pending:${id}`,
    projectPath: spec.displayProject,
    sharedWorktree: false,
    terminalId: null,
    state: "idle",
    lastOutputAt: null,
    createdAt: Date.now(),
    remote: remoteFacet,
    pending: {
      phase: restored ? "paused" : "creating",
      message,
      bufferId,
      spec,
      // A restored/resumed row never yanks focus on relaunch.
      visit,
    },
  });
  savePendingSpecs(cr);
  if (!restored) {
    cr.form.close();
    cr.dock.showUnfocused();
    launchPendingCreate(cr, id);
  } else if (spec.backend === "local") {
    // A row restored from a previous run is paused, not running: say so on
    // its page too, so entering it doesn't read as "still working".
    syncPreparingPage(cr.placeholders, getSession(cr.sessions, id)!);
  }
  return id;
}

// Dispatch the background worker for a placeholder (local runs immediately;
// remote queues behind any in-flight connect).
export function launchPendingCreate(cr: Creator, id: number): void {
  const s = getSession(cr.sessions, id);
  if (!s || !s.pending) return;
  if (s.pending.spec.backend === "local") void runCreateJob(cr, id, (i) => runLocalCreate(cr, i));
  else enqueueRemoteCreate(cr, id);
}

// =============================================================================
// Create completion — for callers that need the result, not just the row
//
// A workspace create is deliberately non-blocking: the dialog closes, the dock
// shows a pending row, and the user keeps working. A *caller* (the headless
// `orchestrator_agent_new`, driven from an agent's shell) has no dock to watch
// and nothing to do until the workspace exists, so it needs the outcome — above
// all the new workspace's durable id, which only exists once the window is born.
//
// Resolvers registered here are settled by the create worker at exactly the
// points that end a create: success, failure, and dismissal. Nothing else may
// resolve them, or a caller would be told a workspace exists that doesn't.
// =============================================================================

export interface CreateOutcome {
  ok: boolean;
  /// Per-process window handle. Valid until this editor exits.
  windowId?: number;
  /// Durable workspace identity — the id to keep. Survives restarts.
  workspaceId?: string;
  /// The workspace's root directory (its worktree, when it has one).
  root?: string;
  error?: string;
}

// Await the outcome of the pending create `id`. The promise settles exactly
// once; a create that is dismissed or fails settles with `ok: false`.
export function awaitCreateOutcome(cr: Creator, id: number): Promise<CreateOutcome> {
  return new Promise((resolve) => {
    cr.createOutcomeResolvers.set(id, resolve);
  });
}

// Settle a pending create's outcome, if anyone is waiting on it. Safe to call
// on every terminal path — a create nobody awaited simply has no resolver.
export function settleCreateOutcome(cr: Creator, id: number, outcome: CreateOutcome): void {
  const resolve = cr.createOutcomeResolvers.get(id);
  if (!resolve) return;
  cr.createOutcomeResolvers.delete(id);
  resolve(outcome);
}

// A create that ends without a result (its row was dismissed or its window
// closed) still answers whoever awaits it. Settling is first-wins, so this is
// a no-op after a success or a `failPending`.
export function settleDismissed(cr: Creator, id: number): void {
  settleCreateOutcome(cr, id, { ok: false, error: "workspace creation was dismissed" });
}

// Run one attempt at a create. Whatever way it ends, a caller awaiting the
// create gets an answer: success and failure settle inside `run`, and any
// other ending (a dismissal noticed at a checkpoint, a throw) settles here.
export async function runCreateJob(cr: Creator, id: number, run: (id: number) => Promise<void>): Promise<void> {
  try {
    await run(id);
    settleDismissed(cr, id);
  } catch (e) {
    settleCreateOutcome(cr, id, { ok: false, error: e instanceof Error ? e.message : String(e) });
  }
}

// The one way a placeholder's status changes: its page follows, so what the
// workspace's own pane says can't fall behind the dock row.
export function setPendingStatus(cr: Creator, s: AgentSession, message: string): void {
  if (!s.pending) return;
  (s.pending as { message: string }).message = message;
  syncPreparingPage(cr.placeholders, s);
}

// Update a placeholder's status line (a no-op once the row is gone). The
// same line narrates the dock row and — for a workspace that already owns a
// window — the page inside it, so the user sees one story whether they are
// watching the list or sitting in the workspace.
export function setPendingMessage(cr: Creator, id: number, msg: string): void {
  const s = getSession(cr.sessions, id);
  if (!s || !s.pending) return;
  setPendingStatus(cr, s, msg);
  cr.dock.redraw();
}

// Keep the placeholder's label in step with the resolved session name (local
// auto-generates it only inside the worker).
export function relabelPending(cr: Creator, id: number, label: string): void {
  const s = getSession(cr.sessions, id);
  if (!s || !s.pending || !label || s.label === label) return;
  // A manual rename outranks the auto-resolved name: the user may well have
  // renamed the workspace while it was building, and the worker resolving
  // `<project>-N` must not overwrite that.
  if (workspaceCustomName(cr.dockStore, s) !== undefined) return;
  s.label = label;
  s.hostLabel = label;
  syncPreparingPage(cr.placeholders, s);
  savePendingSpecs(cr);
  cr.dock.redraw();
}

// Flip a placeholder into its error state with `reason`, surfacing it on the
// row (and the status bar) and dropping it from the persisted set.
export function failPending(cr: Creator, id: number, reason: string): void {
  const s = getSession(cr.sessions, id);
  if (!s || !s.pending) return;
  s.pending.phase = "error";
  setPendingStatus(cr, s, reason.trim() || editor.t("err.connection_failed"));
  if (s.remote) s.remote.state = "error";
  editor.setStatus(editor.t("status.prefix", { msg: s.pending.message }));
  savePendingSpecs(cr);
  // Highlight the row that just failed, so the failure panel — the full
  // reason and its Retry / Dismiss — is on screen at the moment it is needed
  // rather than after the user has gone looking for it. The dock highlight is
  // not the active window, so this moves nothing the user is working in.
  cr.dock.select(id);
  cr.dock.redraw();
  // The row stays for the user to retry or dismiss, but a caller waiting on
  // this create is done — it gets the reason rather than hanging.
  settleCreateOutcome(cr, id, { ok: false, error: s.pending.message });
}

// Return keyboard focus to the window that was active before a spawn/attach
// dove into its new window — the "stay put, mark ready" contract. Safe if the
// target window has since closed.
export function restoreActiveWindow(id: number): void {
  if (id <= 0 || editor.activeWindow() === id) return;
  if (!editor.listWindows().some((w) => w.id === id)) return;
  editor.setActiveWindow(id);
}

// Re-run a failed or paused (restored) placeholder from scratch.
export function retryPending(cr: Creator, id: number): void {
  const s = getSession(cr.sessions, id);
  if (!s || !s.pending) return;
  s.pending.phase = "creating";
  setPendingStatus(cr, s, pendingCreatingMessage(s.pending.spec));
  if (s.remote) s.remote.state = "starting";
  savePendingSpecs(cr);
  cr.dock.redraw();
  launchPendingCreate(cr, id);
}

// Drop a placeholder for good. If it is the remote connect currently in
// flight, tear that connect down first (the host's `cancelRemoteAgent`
// cancels the single in-flight attach); a queued one is just removed.
export function dismissPending(cr: Creator, id: number): void {
  const s = getSession(cr.sessions, id);
  if (!s || !s.pending) return;
  settleDismissed(cr, id);
  dropPlaceholderPage(cr.placeholders, id);
  if (cr.remoteInFlightId === id) {
    cr.pendingRemoteFacet = null;
    editor.cancelRemoteAgent();
    cr.remoteInFlightId = null;
  }
  const qi = cr.remoteCreateQueue.indexOf(id);
  if (qi >= 0) cr.remoteCreateQueue.splice(qi, 1);
  dropSession(cr.sessions, id);
  // A local placeholder owns a real window; dismissing the workspace has to
  // close it, or the user is left sitting in a page for a create that is no
  // longer running. Move off it first — the host refuses to close the active
  // window — and mark it closing so `reconcileSessions` doesn't resurrect
  // the row from the host snapshot before the close lands.
  if (id > 0) {
    markClosing(cr.sessions, id);
    if (editor.activeWindow() === id) {
      const other = editor.listWindows().find((w) => w.id !== id);
      if (other) editor.setActiveWindow(other.id);
    }
    editor.closeWindow(id);
  }
  savePendingSpecs(cr);
  cr.dock.followActive();
}

// Best-effort teardown of a worktree this local create added but then had to
// abandon (the placeholder was dismissed mid-flight). Leaving it would orphan
// the branch + directory with nothing tracking it. `--force` since the tree is
// freshly created; any failure is swallowed — there's nothing else to do from
// a cancellation path.
export async function discardCreatedWorktree(repoRoot: string, root: string): Promise<void> {
  await spawnCollect(
    "git",
    ["-C", repoRoot, "worktree", "remove", "--force", root],
    repoRoot,
  );
}

/** `name`, or the first of `name-2`, `name-3`, … that no worktree folder or
 *  branch of this project's repository already has. `runLocalCreate` reuses
 *  a worktree it finds on disk — that is how an interrupted create resumes —
 *  so a new workspace given a name already in use would open inside the
 *  existing worktree rather than get its own. */
export async function freeWorktreeName(projectPath: string, name: string): Promise<string> {
  const repoRoot = (await resolveCanonicalRepoRoot(projectPath)) ?? projectPath;
  const taken = async (n: string): Promise<boolean> => {
    const root = editor.pathJoin(editor.getDataDir(), "orchestrator", slugify(repoRoot), n);
    if (editor.fileExists(editor.localPath(root))) return true;
    const ref = await spawnCollect(
      "git",
      ["-C", repoRoot, "rev-parse", "--verify", "--quiet", `refs/heads/${n}`],
      repoRoot,
    );
    return ref.code === 0;
  };
  for (let i = 1; i < 100; i++) {
    const n = i === 1 ? name : `${name}-${i}`;
    if (!(await taken(n))) return n;
  }
  return name;
}

// Background worker: create a local worktree (when requested) and spawn the
// session window, swapping the placeholder for the real row. Idempotent on a
// resume — if the target worktree already exists (a prior run made it before
// the editor quit) the add is skipped and the session opens in place.
//
// Cancellation: `dismissPending` deletes the session from the map, so each
// `getSession(id)?.pending` check below is also a cancel point.
// Because a local create has real side effects (a worktree on disk, a spawned
// window), the checkpoints after those effects undo them rather than just
// bailing — so a dismissed create leaves nothing behind.
export async function runLocalCreate(cr: Creator, id: number): Promise<void> {
  const s0 = getSession(cr.sessions, id);
  if (!s0 || !s0.pending || s0.pending.spec.backend !== "local") return;
  const spec = s0.pending.spec;
  const cmd = spec.cmd;
  const checkoutBranch = spec.branch;
  const newBranch = spec.newBranch;
  const projectPath = spec.projectPath;

  // Re-probe is-git so we trust the latest filesystem state, not a UI flag.
  const isGit = await pathIsInsideGitWorkTree(projectPath);
  if (!getSession(cr.sessions, id)?.pending) return; // dismissed mid-probe
  const createWorktree = isGit === true && spec.createWorktree;

  let repoRoot = projectPath;
  if (createWorktree) {
    const canonical = await resolveCanonicalRepoRoot(projectPath);
    if (canonical) repoRoot = canonical;
  }

  const sessionName = spec.name ||
    (await nextAutoSessionName(repoRoot, { persist: true }));
  if (!getSession(cr.sessions, id)?.pending) return;
  // Pin the auto-resolved name back into the spec so a retry or a
  // restart-recovery targets the *same* worktree instead of allocating a fresh
  // `<proj>-(N+1)` — which would bypass the `rootExists` idempotency below and
  // orphan the worktree a prior attempt already created.
  if (!spec.name) {
    spec.name = sessionName;
    savePendingSpecs(cr);
  }
  relabelPending(cr, id, sessionName);

  const root = createWorktree
    ? editor.pathJoin(editor.getDataDir(), "orchestrator", slugify(repoRoot), sessionName)
    : projectPath;

  // Recovery idempotency: a worktree left on disk by an interrupted run is
  // reused rather than re-added (a re-add would fail and error the row).
  const rootExists = createWorktree && editor.fileExists(editor.localPath(root));
  // Whether *this* run put the worktree on disk (vs. reusing an existing one),
  // so a mid-flight dismissal can remove exactly what it created.
  let addedWorktree = false;
  if (createWorktree && !rootExists) {
    setPendingMessage(cr, id, editor.t("dock.pending_adding_worktree"));
    const parent = editor.pathDirname(root);
    if (!editor.createDir(editor.localPath(parent))) {
      failPending(cr, id, editor.t("err.mkdir_failed", { path: parent }));
      return;
    }
    const defaultBranch = await detectDefaultBranch(repoRoot);
    // Fork point for the new worktree: the explicit checkout branch, or the
    // detected default when the user left it blank.
    const base = checkoutBranch || defaultBranch;
    if (newBranch) {
      // "New branch name" set: cut a fresh branch off `base`. A pre-existing
      // branch of that name is a hard error — NO silent fallback to checking
      // it out (that would put the user on someone else's history).
      const addRes = await spawnCollect(
        "git",
        ["-C", repoRoot, "worktree", "add", root, "-b", newBranch, base],
        repoRoot,
      );
      if (addRes.code !== 0) {
        if (/already exists/i.test(addRes.stderr || "")) {
          failPending(cr, id, editor.t("err.branch_exists", { branch: newBranch }));
        } else {
          failPending(
            cr,
            id,
            lastNonEmptyLine(addRes.stderr) || editor.t("err.worktree_add_failed"),
          );
        }
        return;
      }
    } else if (checkoutBranch) {
      // "Checkout branch" set (no new branch): check that existing branch/ref
      // out into the new worktree.
      const addRes = await spawnCollect(
        "git",
        ["-C", repoRoot, "worktree", "add", root, checkoutBranch],
        repoRoot,
      );
      if (addRes.code !== 0) {
        failPending(
          cr,
          id,
          lastNonEmptyLine(addRes.stderr) || editor.t("err.worktree_add_failed"),
        );
        return;
      }
    } else {
      // Neither field set — today's behaviour: cut `<sessionName>` off the
      // default branch, falling back to checking out an existing branch of
      // that name (only for this default case).
      let addRes = await spawnCollect(
        "git",
        ["-C", repoRoot, "worktree", "add", root, "-b", sessionName, defaultBranch],
        repoRoot,
      );
      if (addRes.code !== 0) {
        const fallback = await spawnCollect(
          "git",
          ["-C", repoRoot, "worktree", "add", root, sessionName],
          repoRoot,
        );
        if (fallback.code !== 0) {
          failPending(
            cr,
            id,
            lastNonEmptyLine(fallback.stderr) ||
              lastNonEmptyLine(addRes.stderr) ||
              editor.t("err.worktree_add_failed"),
          );
          return;
        }
        addRes = fallback;
      }
    }
    addedWorktree = true;
  }

  // Non-worktree (in-place) checkout: switch the project's own working tree
  // to `checkoutBranch`. Refuse unless the tree is clean AND fully pushed —
  // a checkout here mutates the user's real repo, so we never risk stranding
  // uncommitted or unpushed work (and never use `-f`). `newBranch` is ignored
  // in this path.
  if (!createWorktree && checkoutBranch) {
    setPendingMessage(cr, id, editor.t("dock.pending_adding_worktree"));
    const statusRes = await spawnCollect(
      "git",
      ["-C", projectPath, "status", "--porcelain"],
      projectPath,
    );
    if ((statusRes.stdout || "").trim().length > 0) {
      failPending(cr, id, editor.t("err.checkout_unclean"));
      return;
    }
    const upstreamRes = await spawnCollect(
      "git",
      ["-C", projectPath, "rev-parse", "--abbrev-ref", "--symbolic-full-name", "@{u}"],
      projectPath,
    );
    if (upstreamRes.code !== 0) {
      failPending(cr, id, editor.t("err.checkout_no_upstream"));
      return;
    }
    const unpushedRes = await spawnCollect(
      "git",
      ["-C", projectPath, "rev-list", "--count", "@{u}..HEAD"],
      projectPath,
    );
    if (parseInt((unpushedRes.stdout || "0").trim(), 10) > 0) {
      failPending(cr, id, editor.t("err.checkout_unpushed"));
      return;
    }
    const coRes = await spawnCollect(
      "git",
      ["-C", projectPath, "checkout", checkoutBranch],
      projectPath,
    );
    if (coRes.code !== 0) {
      failPending(
        cr,
        id,
        lastNonEmptyLine(coRes.stderr) || editor.t("err.worktree_add_failed"),
      );
      return;
    }
  }
  if (!getSession(cr.sessions, id)?.pending) {
    // Dismissed while the worktree was being added — remove what we just
    // created so a dismissed create leaves nothing orphaned on disk.
    if (addedWorktree) await discardCreatedWorktree(repoRoot, root);
    settleDismissed(cr, id);
    return;
  }

  // Remembered even when empty: the terminal is a choice too, and a stored
  // choice is what spares the next launch from asking (`agentUnset`). Not
  // for a script's create, which the user did not choose in the dialog.
  if (!spec.fromScript) editor.setGlobalState("orchestrator.last_cmd", cmd);

  // Attach-to-existing-worktree classification for the no-worktree path
  // (a linked worktree the user pointed at directly).
  const attachInfo = !createWorktree ? await classifyWorktree(root) : null;
  const isLinkedAttach = attachInfo?.isLinked === true;
  const effectiveProjectPath = isLinkedAttach ? attachInfo!.mainRoot : projectPath;
  const reportedBranch = createWorktree
    ? (newBranch || checkoutBranch || sessionName)
    : (checkoutBranch || (isLinkedAttach ? attachInfo!.branch : ""));

  appendHistory("project_path", projectPath);
  appendHistory("name", sessionName);
  if (cmd) appendHistory("cmd", cmd);
  if (createWorktree) appendHistory("branch", reportedBranch);

  // "Teach Fresh CLI": inject the CLI contract and (below) mint a capability
  // token. Both `via` forms ride the launch argv, resolved just below.
  const teachEntry = spec.teachFreshCli ? agentEntryForCmd(cmd) : null;
  const teach = teachEntry?.systemPrompt ?? null;

  const argv = splitAgentCmd(cmd);
  const { launch: launchArgv, resume: resumeArgv, relaunch, transcript } = resolveAgentLaunch(argv, {
    auto: spec.auto,
    prompt: spec.startPrompt,
    systemPrompt: teach ? FRESH_CLI_SYSTEM_PROMPT : undefined,
  });
  const sharedWorktree = !createWorktree && !isLinkedAttach;

  // Where the user actually is, captured immediately before the spawn dives
  // into the new window. Focus was already settled when the workspace opened
  // — "Create & Visit" put the user in it then, "Create in Background" left
  // them where they were — so whatever the spawn does to the active window is
  // undone here. Without this, a create that finishes minutes later yanks the
  // keyboard out of whatever the user moved on to.
  const restoreTo = editor.activeWindow();
  setPendingMessage(cr, id, editor.t("dock.pending_starting"));
  try {
    const result = await editor.createWindowWithTerminal({
      root,
      label: sessionName,
      cwd: root,
      command: launchArgv.length > 0 ? launchArgv : undefined,
      title: launchArgv.length > 0 ? launchArgv[0] : undefined,
      resume: resumeArgv,
      relaunch,
      // Only on this computer: the agent's config folder (and so its
      // transcript) is read from here, and a remote one's is elsewhere.
      resumeRequires: transcript && isLocalDir(root) ? transcript(root) : undefined,
      // Grow the placeholder the user has been looking at (and may have
      // renamed or filed away) into the live session, keeping its window id
      // and durable workspace id.
      adoptWindow: id > 0 ? id : undefined,
      // Always mint the capability token bound to this window so
      // `fresh --cmd script ...` from inside the workspace is authorised —
      // whether or not the agent was taught about it. `teach` only gates the
      // prompt.
      allowScript: FRESH_CLI_ALLOW_SCRIPT,
    });
    const winId = result.windowId;
    // Dismissed during the (awaited) spawn: the window was born and dove in,
    // but the user has since dismissed this workspace. Tear the window (and its
    // agent process) down and remove any worktree we added, rather than
    // resurrecting the dismissed row as a live session.
    if (!getSession(cr.sessions, id)?.pending) {
      // `close_window` refuses the active window (the spawn dove into it), so
      // move focus off it first — back where the user was, or any other window.
      restoreActiveWindow(restoreTo);
      if (editor.activeWindow() === winId) {
        const other = editor.listWindows().find((w) => w.id !== winId);
        if (other) editor.setActiveWindow(other.id);
      }
      if (result.terminalId != null) editor.signalWindow(winId, "SIGKILL");
      editor.closeWindow(winId);
      if (addedWorktree) await discardCreatedWorktree(repoRoot, root);
      settleDismissed(cr, id);
      return;
    }
    // Creating it is the user's doing: it is dated today until they type in it.
    recordInteraction(cr.dockStore, result.stableId || undefined, normRoot(root));
    // Tag the new window by id: a background or scripted create leaves
    // another window active, and the tag must not land there (#3786).
    editor.setWindowState("project_path", effectiveProjectPath, winId);
    editor.setWindowState("shared_worktree", sharedWorktree, winId);
    const discId = knownDiscoveredId(cr.sessions, root);
    if (discId !== undefined) {
      dropSession(cr.sessions, discId);
      forgetDiscoveredId(cr.sessions, root);
    }
    // The workspace is live. When it grew out of a placeholder (`adoptWindow`)
    // `winId === id`, so this replaces the row in place and it keeps its dock
    // slot; otherwise the placeholder is superseded by the new row.
    const wasPending = getSession(cr.sessions, id);
    dropPlaceholderPage(cr.placeholders, id);
    dropSession(cr.sessions, id);
    savePendingSpecs(cr);
    putSession(cr.sessions, winId, {
      id: winId,
      stableId: result.stableId || undefined,
      label: customNameFor(cr.dockStore, result.stableId || undefined, root) ?? sessionName,
      hostLabel: sessionName,
      root,
      // Keep the slot the row has occupied since the user asked for it, so
      // coming alive doesn't move it in the list.
      orderKey: wasPending?.orderKey,
      projectPath: effectiveProjectPath,
      sharedWorktree,
      terminalId: result.terminalId,
      state: "idle",
      // Quiet, not unheard-from (`null` would show `?`): the shell's first
      // prompt arrives before this row exists, so it never stamps it.
      lastOutputAt: 0,
      createdAt: Date.now(),
      branch: reportedBranch || undefined,
    });
    // The workspace exists and is running: hand a waiting caller its ids. The
    // durable `stableId` is minted with the window, so it is already final —
    // this is the only moment it can be reported from.
    settleCreateOutcome(cr, id, {
      ok: true,
      windowId: winId,
      workspaceId: result.stableId,
      root,
    });
    // Put the active window back where it was a moment ago. This is NOT the
    // "Create & Visit" decision — that was honoured when the workspace
    // opened, minutes earlier. It only undoes the dive the spawn just
    // performed, so finishing a build never moves the user: if they were
    // already in this workspace (`restoreTo === winId`) they stay, and if
    // they had gone elsewhere they are left there.
    restoreActiveWindow(restoreTo);
    if (restoreTo === winId) {
      // The user is sitting in the workspace that just came alive — hand it
      // the keyboard (blur the dock) so they can type into the agent.
      cr.dock.blur();
    }
    cr.dock.followActive();
  } catch (e) {
    failPending(cr, id, e instanceof Error ? e.message : String(e));
  }
}

// Queue a remote placeholder and pump the (serialised) remote worker.
export function enqueueRemoteCreate(cr: Creator, id: number): void {
  const s = getSession(cr.sessions, id);
  if (s?.pending && cr.remoteInFlightId !== null) {
    // Something is already connecting — show that this one is waiting.
    setPendingMessage(cr, id, editor.t("dock.pending_queued"));
  }
  cr.remoteCreateQueue.push(id);
  pumpRemoteQueue(cr);
}

// Start the next queued remote connect when none is in flight, skipping
// placeholders that were dismissed or errored while waiting.
export function pumpRemoteQueue(cr: Creator): void {
  if (cr.remoteAttachBusy) return;
  let next: number | undefined;
  for (;;) {
    next = cr.remoteCreateQueue.shift();
    if (next === undefined) return;
    const s = getSession(cr.sessions, next);
    if (s?.pending && s.pending.phase !== "error") break;
    settleDismissed(cr, next);
  }
  cr.remoteAttachBusy = true;
  cr.remoteInFlightId = next;
  void runCreateJob(cr, next, (i) => runRemoteCreate(cr, i)).finally(() => {
    cr.remoteAttachBusy = false;
    cr.remoteInFlightId = null;
    pumpRemoteQueue(cr);
  });
}

// Background worker for a remote (SSH / Kubernetes) placeholder. The connect
// may take seconds and can fail (unreachable host, bad pod); until it
// resolves the row sits in its "Connecting…" state, switchable-away-from like
// any other. `attachRemoteAgent` resolves only once the authority AND the
// born-attached window exist, so the placeholder is dropped only when the
// session is truly real.
export async function runRemoteCreate(cr: Creator, id: number): Promise<void> {
  const s = getSession(cr.sessions, id);
  if (
    !s || !s.pending ||
    (s.pending.spec.backend !== "ssh" && s.pending.spec.backend !== "kubernetes")
  ) {
    return;
  }
  const spec = s.pending.spec;
  s.pending.phase = "creating";
  setPendingStatus(cr, s, editor.t("dock.pending_connecting"));
  if (s.remote) s.remote.state = "starting";
  const visit = s.pending.visit;
  // The born window adopts this facet via the `window_created` hook.
  cr.pendingRemoteFacet = { ...spec.facet };
  cr.dock.redraw();
  try {
    // Capture the user's *current* window right before the attach dives into
    // the born one, so a "stay put" create returns focus to where they are now.
    // The connect can run — or wait queued behind another attach — for seconds
    // while the user navigates elsewhere, so the submit-time window is stale;
    // mirror the local worker, which recaptures fresh here too.
    const restoreTo = editor.activeWindow();
    // **The worktree before the attach.** The session has to root at a
    // directory that exists, so this runs first and rewrites the transport's
    // path to what the remote reports — one ssh round trip that resolves the
    // repository, makes the worktree if it is not already there, and answers
    // with the absolute path. A failure here is the create's failure: the row
    // says what the remote said rather than connecting to the wrong place.
    // **Without a worktree to make, nothing else would ask.** The agent
    // carrier trusts an unknown key on its own (`accept-new`), so a create
    // with the worktree toggle off connected silently — while the form had
    // already promised "you'll be asked to confirm it on create". One cheap
    // round trip buys the promise back; on a host that is already trusted it
    // succeeds and costs nothing more.
    if (spec.backend === "ssh" && !spec.remoteWorktree) {
      const argv = specSshArgv(spec.spec, REMOTE_CREATE_TIMEOUT_S);
      if (argv) {
        const probe = await editor.spawnHostProcess("ssh", [...argv, "true"]);
        if (!getSession(cr.sessions, id)?.pending) return;
        if (probe.exit_code !== 0 && isHostKeyFailure(lastNonEmptyLine(probe.stderr))) {
          setPendingMessage(cr, id, editor.t("dock.pending_awaiting_hostkey"));
          const trusted = await offerHostKeyTrust(cr.hostKey, argv, spec.facet.detail);
          if (!getSession(cr.sessions, id)?.pending) return;
          if (!trusted) {
            failPending(cr, id, editor.t("hostkey.declined"));
            return;
          }
        }
      }
    }
    if (spec.backend === "ssh" && spec.remoteWorktree) {
      setPendingStatus(cr, s, editor.t("dock.pending_adding_worktree"));
      cr.dock.redraw();
      let made = await createRemoteWorktree(spec.remoteWorktree);
      if (!getSession(cr.sessions, id)?.pending) return;
      // An untrusted host key is the one failure the user can clear from
      // right here, and the first ssh call of the create is where it shows
      // up. Ask for the fingerprint the way every other ssh client does and
      // run the same create again; declining is an outcome, not a crash, so
      // the row says what happened and Retry asks once more.
      if (!made.ok && isHostKeyFailure(made.error)) {
        // **Say that it is waiting, not that it is working.** The modal below
        // blocks until the user answers, and for as long as it does there is
        // no ssh process, no worktree and no `known_hosts` — so a row still
        // reading "Adding worktree…" describes work that is not happening,
        // and a user who looks at the dock rather than the modal sees a
        // create wedged mid-step. This is the state the study recorded as
        // "permanently in progress".
        setPendingMessage(cr, id, editor.t("dock.pending_awaiting_hostkey"));
        const trusted = await offerHostKeyTrust(
          cr.hostKey,
          spec.remoteWorktree.ssh,
          spec.facet.detail,
        );
        if (!getSession(cr.sessions, id)?.pending) return;
        if (!trusted) {
          failPending(cr, id, editor.t("hostkey.declined"));
          return;
        }
        setPendingStatus(cr, s, editor.t("dock.pending_adding_worktree"));
        cr.dock.redraw();
        made = await createRemoteWorktree(spec.remoteWorktree);
        if (!getSession(cr.sessions, id)?.pending) return;
      }
      if (!made.ok) {
        failPending(cr, id, made.error);
        return;
      }
      // Narrowed rather than cast: only the ssh transport has a remote path,
      // and `spec.backend === "ssh"` above is the Orchestrator's own tag, not
      // the transport's. The two agree, but the compiler is right to want the
      // one that owns the field to say so.
      if (spec.spec.transport.kind === "ssh") spec.spec.transport.remote_path = made.root;
      savePendingSpecs(cr);
    }
    // Grow the placeholder the user has been sitting in since they pressed
    // Create into the live session, rather than minting a second window
    // beside it. Keeps its window id, its durable workspace id and its dock
    // slot across the connect — the same adoption the local path does.
    if (id > 0) spec.spec.adopt_window = id;
    await editor.attachRemoteAgent(spec.spec);
    // Success: the workspace is live in the window the user has been sitting
    // in. Its page has done its job, so take it down before the row is
    // replaced — the pane behind it is the workspace's own content now.
    dropPlaceholderPage(cr.placeholders, id);
    dropSession(cr.sessions, id);
    savePendingSpecs(cr);
    // Hand a waiting caller its ids. The attach dove into the born window, so
    // it is the active one right now — before the `restoreActiveWindow` below
    // puts focus back. Without this a caller awaiting a remote create waited
    // forever: the local worker settles its outcome and this one never did,
    // which went unnoticed while `newWorkspace` was local-only.
    const bornId = editor.activeWindow();
    const born = editor.listWindows().find((w) => w.id === bornId);
    settleCreateOutcome(cr, id, {
      ok: true,
      windowId: bornId,
      workspaceId: born?.stable_id,
      root: born?.root,
    });
    if (spec.persistCmd) editor.setGlobalState("orchestrator.last_cmd", spec.persistCmd);
    if (visit) {
      // Create & Visit: the attach already made the born window active; hand
      // it the keyboard so the user lands in the connected session.
      cr.dock.blur();
    } else {
      // Stay put: the attach activated the born window — return to where the
      // user was.
      restoreActiveWindow(restoreTo);
    }
    cr.dock.followActive();
  } catch (e) {
    cr.pendingRemoteFacet = null;
    failPending(cr, id, remoteAttachErrorText(e));
  }
}

// ---------------------------------------------------------------------
// Restart recovery — persist still-creating LOCAL placeholders so a quit +
// relaunch re-surfaces them (paused) instead of silently losing an
// in-progress workspace whose worktree may not have been created yet.
//
// Remote (SSH / Kubernetes) placeholders are deliberately NOT persisted
// here: a born-attached remote session that actually connected is already
// restored across restarts by the host's own dormant-session persistence
// (it comes back as a reconnectable remote row), and re-surfacing a connect
// that never completed would either duplicate that row or silently re-open a
// network connection on launch. Local worktree creation has no such host-side
// record, so it is the case this recovery exists for.
// ---------------------------------------------------------------------

export const PENDING_KEY = "orchestrator.pending";

// Persist every LOCAL placeholder that is still creating or paused (never the
// errored ones — those are a completed, surfaced outcome; nor remote ones —
// see the section note). Called on every mutation of the pending set.
export function savePendingSpecs(cr: Creator): void {
  const out: { spec: CreateSpec; label: string }[] = [];
  for (const s of allSessions(cr.sessions)) {
    if (s.pending && s.pending.phase !== "error" && s.pending.spec.backend === "local") {
      out.push({ spec: s.pending.spec, label: s.label });
    }
  }
  editor.setGlobalState(PENDING_KEY, out as unknown as object);
}

// Rehydrate persisted local placeholders on startup as paused rows the user
// resumes (Enter) or dismisses. Nothing auto-runs — resuming is a deliberate
// keystroke, never an automatic filesystem touch on launch.
export function recoverPendingWorkspaces(cr: Creator): void {
  const raw = editor.getGlobalState(PENDING_KEY);
  if (!Array.isArray(raw) || raw.length === 0) return;
  let restored = 0;
  for (const e of raw) {
    if (!e || typeof e !== "object") continue;
    const spec = (e as Record<string, unknown>).spec as CreateSpec | undefined;
    if (!spec || spec.backend !== "local") continue;
    // Restore the name the row last showed (persisted by `savePendingSpecs`),
    // not the generic capture-time default it would otherwise re-derive.
    const savedLabel = (e as Record<string, unknown>).label;
    const label = typeof savedLabel === "string" && savedLabel ? savedLabel : undefined;
    void startPendingWorkspace(cr, spec, { restored: true, label });
    restored++;
  }
  // A file launch (`fresh FILE`, `--simple`) keeps the dock closed; the rows
  // are there when the user opens it.
  if (restored > 0 && !editor.fileLaunch()) cr.dock.showUnfocused();
}
