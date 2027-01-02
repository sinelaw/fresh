/// <reference path="../lib/fresh.d.ts" />

// Lifecycle actions: Stop, Archive, Delete and Unarchive, what each is
// allowed on, and the words of their confirmation.

import { type WidgetSpec, button, col, endRow, label, spacer, toggle } from "../lib/widgets.ts";
import { FRESH_CLI_ALLOW_SCRIPT } from "./agents.ts";
import { archivedPathFor, archivedRepoRoot, loadArchiveManifest, readArchiveManifestAt, saveArchiveManifest, writeArchiveManifestAt } from "./archive.ts";
import { type DockStore, sessionShortName } from "./dock_store.ts";
import { gitRefusal, resolveCanonicalRepoRoot, worktreeRepoRoot } from "./git.ts";
import { looksLikeOurRemoteWorktree, remoteWorktreeReachable, removeRemoteWorktree } from "./machines.ts";
import { type Probes, holdProbesOff } from "./probes.ts";
import { type Sessions, allSessions, dropSession, forgetDiscoveredId, getSession, hasSession, markClosing, putSession, sessionIds, ownsWindow } from "./sessions.ts";
import { lastNonEmptyLine, spawnCollect } from "./shell.ts";
import { isLocalDir } from "./ssh.ts";
import { type AgentSession, type ArchivedSession, type DockView, type LifecycleAction } from "./types.ts";
import { homeDir, normRoot } from "./util.ts";

const editor = getEditor();

// The Archives and Deletes under way, and the confirm screen's worktree
// box. Make one with `createLifecycle`; only this module reads or changes
// its fields.
export interface Lifecycle {
  sessions: Sessions;
  probes: Probes;
  dockStore: DockStore;
  // Workspaces an Archive or Delete is running on right now. Their rows say
  // so, and none of the three actions is offered on them until it finishes.
  busyRows: Map<WindowId, "archive" | "delete">;
  // The Delete confirmation's "also remove the worktree" choice, for as long as
  // one confirmation is open. It lives here rather than on `pendingConfirm`
  // because the dock's context menu reaches the same pane through
  // `dockMenuState`, and a confirmation is modal — there is never a second one to
  // confuse it with. Both entry points reset it, so it never carries a previous
  // decision into a new dialog.
  confirmRemoveWorktree: boolean;
}

export function createLifecycle(sessions: Sessions, probes: Probes, dockStore: DockStore): Lifecycle {
  return {
    sessions,
    probes,
    dockStore,
    busyRows: new Map<WindowId, "archive" | "delete">(),
    confirmRemoveWorktree: true,
  };
}

// Is there a worktree for Delete to remove at all?
//
// `ownsWorktree` answers it for a local session (and for a discovered on-disk
// one); a remote session needs the separate test, because the host records no
// separate project for it. The confirm dialog asks this to decide whether the
// "also remove the worktree" choice is even meaningful — an in-place or
// shared-tree session has nothing to remove, and offering the choice there
// would imply it does.
export function hasRemovableWorktree(s: AgentSession): boolean {
  return ownsWorktree(s) || looksLikeOurRemoteWorktree(s);
}

// A session "owns" a removable git worktree when it was created as a
// dedicated `git worktree add` (project path set, not a shared/in-place
// root) or was discovered on disk via `git worktree list`. Only these
// have a worktree to `git worktree remove`/`move`. The launch session
// (the dir the editor was started in) and in-place sessions run inside
// a real checkout, so Archive (which moves the worktree) doesn't apply
// and Delete simply forgets the session without touching the directory.
export function ownsWorktree(s: AgentSession): boolean {
  // "Has an explicit project that's separate from this session's
  // root" means the session is a worktree of that project — Archive
  // / Delete apply. `projectPath === root` is the "no separate
  // project" case (host normalises absence → root); skip those too.
  return (
    !!s.discovered || (s.projectPath !== s.root && !s.sharedWorktree)
  );
}

// The action running on this workspace, if an Archive or Delete is.
export function busyAction(lc: Lifecycle, id: WindowId): "archive" | "delete" | undefined {
  return lc.busyRows.get(id);
}

// Is `id` a legal target for `action`? Base session is never
// touched. Stop only applies to live windows. Archive/Delete apply
// to discovered worktrees (removable on disk) and to live sessions
// that own their worktree outright (not shared with siblings or the
// project root).
export function actionEligible(lc: Lifecycle, action: LifecycleAction, id: WindowId): boolean {
  const s = getSession(lc.sessions, id);
  if (!s || lc.busyRows.has(id)) return false;
  // Stop kills the agent process group — only meaningful for a live
  // session that actually spawned one (never the launch session, which
  // has no agent terminal, so signalling it can't touch the editor).
  // Terminal ids start at 0, so "has a terminal" is "not null", not truthy.
  if (action === "stop") return !s.discovered && ownsWindow(id) && s.terminalId !== null;
  // Delete forgets any session. When it owns a worktree the worktree is
  // removed too; otherwise (launch/in-place) it's just dropped.
  if (action === "delete") return ownsWindow(id) || !!s.discovered;
  // Archive applies to any session: a worktree session moves to the
  // graveyard; a launch/in-place session is recorded at its own root.
  return ownsWindow(id) || !!s.discovered;
}

// The confirm screen's "also remove the worktree" box: ticked again each
// time a Delete is confirmed, and read when the user confirms.
export function setRemoveWorktree(lc: Lifecycle, checked: boolean): void {
  lc.confirmRemoveWorktree = checked;
}

export function removeWorktreeChecked(lc: Lifecycle): boolean {
  return lc.confirmRemoveWorktree;
}

// Does this confirmation have a worktree to offer a choice about? True when
// any target has one.
export function confirmTouchesWorktree(lc: Lifecycle, ids: WindowId[]): boolean {
  return ids.some((id) => {
    const s = getSession(lc.sessions, id);
    return !!s && hasRemovableWorktree(s);
  });
}

// Is any target a remote worktree the delete will *not* be able to reach? A
// disconnected host has no authority to route `git worktree remove` through
// (see `remoteWorktreeReachable`), so promising it would be the same kind of
// lie the rest of this dialog was fixed for — the pane says the worktree stays
// put and why, instead.
export function confirmHasUnreachableRemote(lc: Lifecycle, ids: WindowId[]): boolean {
  return ids.some((id) => {
    const s = getSession(lc.sessions, id);
    return !!s && looksLikeOurRemoteWorktree(s) && !remoteWorktreeReachable(s);
  });
}

// The per-action bullet lines shown in the confirmation panel.
// `delete` adds a separate red "uncommitted changes" line in the
// caller because it needs distinct styling.
//
// The list is exhaustive on purpose: a careful reader takes it as "and
// nothing else happens", so anything the action does belongs here. There
// used to be a fifth line disclosing a `<user>/fresh-sessions` branch that
// archive and delete wrote into the user's own repository. That mechanism is
// gone, so the line is too — the list is true again without it.
export function confirmActionLines(lc: Lifecycle, action: LifecycleAction, worktree = true, unreachable = false): string[] {
  switch (action) {
    case "stop":
      return [
        editor.t("confirm.stop_line1"),
        editor.t("confirm.stop_line2"),
        "",
        editor.t("confirm.stop_note"),
      ];
    case "archive":
      return [
        editor.t("confirm.archive_line1"),
        editor.t("confirm.archive_line2"),
        editor.t("confirm.archive_line3"),
        "",
        editor.t("confirm.archive_note"),
      ];
    case "delete":
      // The fourth line is the one the dialog used to leave out. Everything
      // else about this confirmation is exhaustive, which is exactly what
      // makes an omission read as "this is all that happens" — and the branch
      // outliving the workspace then turns up later as an unexplained ref.
      // Keeping it is the right default; saying nothing about it is not.
      // **The worktree lines are conditional, because they were not always
      // true.** An in-place or shared-tree session has no worktree, and a
      // dialog that still announced `git worktree remove` and a surviving
      // branch described an action it was not about to take. Now the list says
      // what will happen to *this* selection: the worktree removed, the
      // worktree kept, or neither line at all.
      return [
        editor.t("confirm.delete_line1"),
        ...(worktree
          ? lc.confirmRemoveWorktree
            ? unreachable
              ? [editor.t("confirm.delete_worktree_unreachable")]
              : [editor.t("confirm.delete_line2"), editor.t("confirm.delete_line4")]
            : [editor.t("confirm.delete_keep_worktree")]
          : []),
        editor.t("confirm.delete_line3"),
      ];
  }
}

// Localized, capitalized verb for an action (Stop / Archive / Delete),
// used in confirmation headers and button labels.
export function capAction(action: LifecycleAction): string {
  switch (action) {
    case "stop":
      return editor.t("confirm.cap_stop");
    case "archive":
      return editor.t("confirm.cap_archive");
    case "delete":
      return editor.t("confirm.cap_delete");
  }
}

// The confirmation's heading ("Confirm Delete"), the popup's native title.
export function confirmTitle(confirm: { action: LifecycleAction; ids: WindowId[] }): string {
  return editor.t("confirm.label_single", { cap: capAction(confirm.action) });
}

// The confirmation's contents without a frame of its own. The dock's popup
// renders this directly: the host already frames that panel, and a
// `labeledSection` inside it drew a second, content-hugging box in the
// top-left corner of the first.
export function buildConfirmBody(
  lc: Lifecycle,
  confirm: { action: LifecycleAction; ids: WindowId[] },
): WidgetSpec {
  const { action, ids } = confirm;
  const cap = capAction(action);
  const existing = ids.filter((id) => hasSession(lc.sessions, id));
  const ss = existing[0] !== undefined ? getSession(lc.sessions, existing[0]) : undefined;
  // What it is, what it will do (one line each, wrapped to the box), and a
  // warning when files are going: rows the host lays out, not text.
  const rows: WidgetSpec[] = [
    label(editor.t("confirm.single_header", { cap, name: ss ? sessionShortName(lc.dockStore, ss) : "" }), { role: "title", wrap: true }),
  ];
  const worktree = action === "delete" && confirmTouchesWorktree(lc, existing);
  const unreachable = worktree && confirmHasUnreachableRemote(lc, existing);
  rows.push(spacer(0), label(editor.t("confirm.this_will"), { wrap: true }));
  for (const line of confirmActionLines(lc, action, worktree, unreachable)) {
    rows.push(line === "" ? spacer(0) : label(line, { wrap: true }));
  }
  // **Only when files are actually going.** Delete removes nothing on disk for
  // an in-place session, and nothing when the worktree is being kept, so in
  // both of those the warning describes a loss that does not happen — and a
  // warning that cries wolf is worse than none, because the one that matters
  // stops being read.
  if (action === "delete" && worktree && lc.confirmRemoveWorktree && !unreachable) {
    rows.push(spacer(0), label(editor.t("confirm.uncommitted_lost"), { role: "error", wrap: true }));
  }
  return col(
    ...rows,
    // Only rendered when there is a worktree to remove: on an in-place or
    // shared-tree session the control would be a switch wired to nothing.
    // Checked by default, because removing it is what Delete has always
    // done — this adds a way to keep the files, it does not quietly change
    // what the button means.
    ...(worktree
      ? [
        spacer(0),
        toggle(lc.confirmRemoveWorktree, editor.t("confirm.remove_worktree"), {
          key: "confirm-worktree",
        }),
      ]
      : []),
    spacer(0),
    // `endRow`: flush right, reflowing instead of clipping on a narrow pane.
    // No leading flex spacer; the wrap path ignores flex.
    endRow(
      button(editor.t("confirm.btn_cancel"), { key: "confirm-cancel" }),
      spacer(2),
      button(editor.t("confirm.btn_confirm", { cap }), { intent: "danger", key: `confirm-${action}` }),
    ),
  );
}

// Surface a lifecycle-action refusal in two places: the dialog
// itself (a coloured banner above the filter, hard to miss while
// the user's attention is on the dialog) and the status bar
// (matches the long-standing convention and survives if the
// dialog closes). Pass the bare reason — this prepends
// "Orchestrator: " for the status bar.
export function setDialogError(msg: string): void {
  editor.setStatus(editor.t("status.prefix", { msg }));
}

// Stop every process one session owns. Sends SIGTERM first via the
// host's `signalWindow` (which fans out through the window's
// process-group tracker), then follows up with SIGKILL after a short
// grace period so ill-behaved agents that ignore SIGTERM still get
// reaped. The session record stays put — Stop only kills processes,
// it doesn't touch the worktree or the editor session. Returns false
// for ids it can't stop (base session, discovered worktrees with no
// live window).
export function stopOne(lc: Lifecycle, id: WindowId): boolean {
  const s = getSession(lc.sessions, id);
  if (!s || !ownsWindow(id) || s.discovered || s.terminalId === null) return false;
  editor.signalWindow(id, "SIGTERM");
  // SIGKILL fallback for agents that ignore SIGTERM. The host's
  // signalWindow is idempotent on already-exited process groups, so
  // the second call is safe whether or not the first one took.
  // QuickJS has no `setTimeout`; `editor.delay(ms)` is the async
  // sleep primitive, which we kick off but don't await.
  void editor.delay(2000).then(() => {
    editor.signalWindow(id, "SIGKILL");
  });
  return true;
}

/// Move an archived worktree back to where it came from and drop its manifest
/// entry. Reverses `archiveOne`'s graveyard move; an entry archived in place
/// (`original_root === root`, no move happened) just leaves the manifest, and
/// the directory is already where it belongs.
///
/// Does NOT trigger sync — the caller batches that, matching the other
/// lifecycle cores.
export async function unarchiveOne(e: ArchivedSession, foundAt: string): Promise<LifecycleResult> {
  const repoRoot = await archivedRepoRoot(e);
  if (!repoRoot) return { ok: false, err: (await gitRefusal(e.root)) ?? editor.t("err.not_git_repo") };

  const moved = e.original_root !== e.root;
  if (moved) {
    if (!(await editor.fileExistsAsync(editor.localPath(e.root)))) {
      return { ok: false, err: `archived worktree is gone: ${e.root}`, repoRoot };
    }
    // Refuse rather than clobber: something else already occupies the path
    // this worktree wants back, and `git worktree move` would fail anyway —
    // with a message about a destination the user never named.
    if (await editor.fileExistsAsync(editor.localPath(e.original_root))) {
      return {
        ok: false,
        err: `something already exists at ${e.original_root}`,
        repoRoot,
      };
    }
    const parent = editor.pathDirname(e.original_root);
    if (!(await editor.createDirAsync(editor.localPath(parent)))) {
      return { ok: false, err: editor.t("err.could_not_create", { path: parent }), repoRoot };
    }
    const res = await spawnCollect(
      "git",
      ["-C", repoRoot, "worktree", "move", e.root, e.original_root],
      repoRoot,
    );
    if (res.code !== 0) {
      return {
        ok: false,
        err: lastNonEmptyLine(res.stderr) || editor.t("err.worktree_move_failed"),
        repoRoot,
      };
    }
  }

  // `foundAt`, not a path rebuilt from `repoRoot`: the entry has to leave
  // the file the caller read it out of, which is the only file that will
  // stop listing it.
  const manifest = (await readArchiveManifestAt(foundAt)) ?? { version: 1, sessions: [] };
  manifest.sessions = manifest.sessions.filter((x) => x.root !== e.root);
  await writeArchiveManifestAt(foundAt, manifest);
  // Nothing re-adds the row to the model here: the worktree is back on disk,
  // so the discovered-worktree scan picks it up as an unopened row the next
  // time it runs (and `focusWorkspace` / Enter opens it). Forcing a window
  // open would make unarchive mean "restore *and* launch", which is not what
  // the archive action's inverse should do. (The caller runs that scan.)
  return { ok: true, repoRoot };
}

// Pick a session id to make active so that `excludeId` can be
// closed. `close_window` refuses to close the active window, so
// archive/delete of the currently-active session needs to switch
// away first. Prefers a session already visible in the open
// dialog's current filter (keeps the user in roughly the same
// project context they were browsing), falls back to the base
// session — which always exists and can't itself be archived /
// deleted, so this is guaranteed to return a valid target.
export function pickNextActiveSession(lc: Lifecycle, dock: DockView, excludeId: WindowId): WindowId {
  const rows = dock.rows();
  if (rows) {
    const inFilter = rows.find(
      (sid) => sid !== excludeId && ownsWindow(sid),
    );
    if (inFilter !== undefined) return inFilter;
  }
  for (const sid of sessionIds(lc.sessions)) {
    if (sid !== excludeId && ownsWindow(sid)) return sid;
  }
  // No other live window. Callers guard against closing the last
  // window before reaching here, so this is a safe no-op swap (the base
  // window is deletable like any other).
  return excludeId;
}

// Number of real editor windows. Discovered on-disk rows have no window
// and are not counted. The editor must always host at least one
// window; archiving/deleting the last live window therefore opens a
// replacement first (see `ensureReplacementWindow`).
export function liveWindowCount(lc: Lifecycle): number {
  let n = 0;
  for (const s of allSessions(lc.sessions)) {
    if (ownsWindow(s.id)) n += 1;
  }
  return n;
}

// Closing the last live window would leave the editor with nothing to
// show, so before archiving/deleting the sole remaining session we open
// a fresh terminal session in `projectRoot` — the project that session
// belonged to, i.e. "the last project" — and dive into it. The new
// window becomes active, so the caller can then close the old one
// normally. No-op when another live window already exists (the caller
// just switches to it instead). Returns true when a replacement opened.
export async function ensureReplacementWindow(lc: Lifecycle, projectPath: string): Promise<boolean> {
  if (liveWindowCount(lc) > 1) return false;
  // The replacement is a local window, and its terminal needs a folder that
  // is here: the project's, unless that is on another machine (a remote
  // workspace's path) or gone (moved or deleted), in which case the home
  // folder — a window that can't open would leave the last one unclosable.
  const projectRoot = (await isLocalDir(projectPath)) ? projectPath : homeDir();
  const label = editor.pathBasename(projectRoot) || "session";
  try {
    const result = await editor.createWindowWithTerminal({
      root: projectRoot,
      label,
      cwd: projectRoot,
      // Always mint the workspace's capability token (see runLocalCreate).
      allowScript: FRESH_CLI_ALLOW_SCRIPT,
    });
    // `createWindowWithTerminal` fires `window_created`, which reconciles
    // the new window into the model; set it eagerly too so the immediate
    // close-and-switch below sees a second live window.
    putSession(lc.sessions, result.windowId, {
      id: result.windowId,
      label,
      hostLabel: label,
      root: projectRoot,
      projectPath: projectRoot,
      sharedWorktree: false,
      terminalId: result.terminalId,
      state: "idle",
      lastOutputAt: null,
      createdAt: Date.now(),
    });
    return true;
  } catch (e) {
    editor.setStatus(
      editor.t("status.replacement_failed", {
        error: e instanceof Error ? e.message : String(e),
      }),
    );
    return false;
  }
}

export interface LifecycleResult {
  ok: boolean;
  err?: string;
  repoRoot?: string;
  // Something that succeeded but is worth saying — today, a remote worktree
  // left on its host. Not an `err`: the delete did what it could, and failing
  // the row would misreport it. Carried out to the batch rather than written
  // to the status bar here, because the batch sets its own summary afterwards
  // and would overwrite anything this wrote.
  note?: string;
}

export function archiveOne(lc: Lifecycle, dock: DockView, id: WindowId): Promise<LifecycleResult> {
  return holdProbesOff(lc.probes, id, () => archiveOneNow(lc, dock, id));
}

export async function archiveOneNow(lc: Lifecycle, dock: DockView, id: WindowId): Promise<LifecycleResult> {
  const s = getSession(lc.sessions, id);
  if (!s) return { ok: false, err: editor.t("err.workspace_gone") };
  const removable = ownsWorktree(s);

  // Live session: the editor must always host a window. If this is the
  // only one, open a replacement in its project first; then switch away
  // (close_window refuses the active window), SIGKILL the process group
  // so pty children release any worktree locks, and close the session.
  if (!s.discovered && ownsWindow(id)) {
    await ensureReplacementWindow(lc, s.projectPath ?? s.root);
    if (id === editor.activeWindow()) {
      editor.setActiveWindow(pickNextActiveSession(lc, dock, id));
    }
    if (s.terminalId !== null) editor.signalWindow(id, "SIGKILL");
    // Tombstone before the (async) close so a mid-archive
    // `refreshOpenDialog` doesn't reconcile the workspace back in from the
    // still-stale window snapshot.
    markClosing(lc.sessions, id);
    editor.closeWindow(id);
    // Brief settle so the filesystem reflects the pty's exit before we
    // move the worktree out from under it.
    if (removable) await editor.delay(250);
  }

  if (removable) {
    // Owns a worktree: move it to the `.archived/` graveyard so git's
    // bookkeeping stays consistent and Unarchive can move it back.
    const repoRoot = await worktreeRepoRoot(s);
    if (!repoRoot) return { ok: false, err: (await gitRefusal(s.root)) ?? editor.t("err.not_git_repo") };
    const archivedRoot = await archivedPathFor(repoRoot, s);
    const parent = editor.pathDirname(archivedRoot);
    if (!(await editor.createDirAsync(editor.localPath(parent)))) {
      return { ok: false, err: editor.t("err.could_not_create", { path: parent }), repoRoot };
    }
    const moveRes = await spawnCollect(
      "git",
      ["-C", repoRoot, "worktree", "move", s.root, archivedRoot],
      repoRoot,
    );
    if (moveRes.code !== 0) {
      return {
        ok: false,
        err: lastNonEmptyLine(moveRes.stderr) || editor.t("err.worktree_move_failed"),
        repoRoot,
      };
    }
    const manifest = await loadArchiveManifest(repoRoot);
    manifest.sessions.push({
      label: s.label,
      root: archivedRoot,
      original_root: s.root,
      branch: s.branch || s.label,
      archived_at: new Date().toISOString(),
      repo_root: repoRoot,
    });
    await saveArchiveManifest(repoRoot, manifest);
    // A discovered row has no window_closed hook to drop it — remove it
    // from the model directly.
    if (s.discovered) {
      dropSession(lc.sessions, id);
      forgetDiscoveredId(lc.sessions, s.root);
    }
    // The worktree moved to the graveyard, so the original root is gone;
    // forget its now-dangling persisted workspace explicitly rather than
    // leaning on boot-time GC to notice the directory vanished.
    editor.deleteWorkspace(s.root);
    return { ok: true, repoRoot };
  }

  // In-place / launch session: there's no separate worktree to move, so
  // archiving just records the session at its own root (original_root ===
  // root, no graveyard move) — listing it as archived and letting a
  // future Unarchive reopen a window there — then drops the live record.
  // The window was already closed above.
  const repoRoot = (await resolveCanonicalRepoRoot(s.root)) ?? s.root;
  const manifest = await loadArchiveManifest(repoRoot);
  manifest.sessions.push({
    label: s.label,
    root: s.root,
    original_root: s.root,
    branch: s.branch || s.label,
    archived_at: new Date().toISOString(),
    repo_root: repoRoot,
  });
  await saveArchiveManifest(repoRoot, manifest);
  dropSession(lc.sessions, id);
  // In-place archive leaves the directory on disk, so its persisted
  // workspace must be forgotten too — otherwise discovery re-adds it as a
  // live session on the next launch, double-listed with its archive entry.
  // Unarchive reopens from the manifest, so the dropped layout is expendable.
  editor.deleteWorkspace(s.root);
  return { ok: true, repoRoot };
}

// Delete a single session: close the editor session, then — only when
// the session owns a worktree — `git worktree remove --force` to drop
// it from disk (and prune any archive-manifest entry). A launch or
// in-place session owns no worktree, so Delete just forgets it: the
// window closes and the directory is left untouched (a fresh session
// can always be opened there again). Handles discovered on-disk
// worktrees (no window to close). Does NOT trigger sync — the caller
// batches it.
export function deleteOne(
  lc: Lifecycle,
  dock: DockView,
  id: WindowId,
  // Whether to remove the worktree as well as the workspace record. The
  // confirm dialog offers this as a checkbox; every other caller (the plugin
  // API, in particular) gets the long-standing behaviour by default, so the
  // choice cannot leak out of the dialog that asked for it.
  removeWorktree = true,
): Promise<LifecycleResult> {
  return holdProbesOff(lc.probes, id, () => deleteOneNow(lc, dock, id, removeWorktree));
}

export async function deleteOneNow(lc: Lifecycle, dock: DockView, id: WindowId, removeWorktree: boolean): Promise<LifecycleResult> {
  const s = getSession(lc.sessions, id);
  if (!s) return { ok: false, err: editor.t("err.workspace_gone") };
  const removable = ownsWorktree(s);

  // **The remote worktree goes first, while its own window is still here.**
  // The confirm dialog promises `git worktree remove`, and for a remote
  // workspace nothing used to run it: `ownsWorktree` answers on
  // `projectPath !== root`, which the host does not record for a remote
  // session, so every delete left a directory behind on the far side. The
  // removal has to happen before the teardown below, because that closes the
  // very window this spawn routes through.
  let remoteLeftBehind: string | null = null;
  if (removeWorktree && !s.discovered && ownsWindow(id) && looksLikeOurRemoteWorktree(s)) {
    if (!remoteWorktreeReachable(s)) {
      // Disconnected: there is no authority to route through, and forcing one
      // open here would race the connect (see `remoteWorktreeReachable`).
      remoteLeftBehind = editor.t("err.remote_disconnected");
    } else {
      if (id !== editor.activeWindow()) editor.setActiveWindow(id);
      remoteLeftBehind = await removeRemoteWorktree(s);
      if (!hasSession(lc.sessions, id)) return { ok: false, err: editor.t("err.workspace_gone") };
    }
  }

  if (!s.discovered && ownsWindow(id)) {
    // The editor must keep at least one window. If this is the only live
    // one, open a replacement in its project first (so a removable
    // session can't `git worktree remove` the tree the editor is still
    // sitting in, and the editor never goes empty). Then swap away
    // (close_window refuses the active window), SIGKILL only when there's
    // an agent terminal — a launch/in-place session has none — and close.
    await ensureReplacementWindow(lc, s.projectPath ?? s.root);
    if (id === editor.activeWindow()) {
      editor.setActiveWindow(pickNextActiveSession(lc, dock, id));
    }
    if (s.terminalId !== null) editor.signalWindow(id, "SIGKILL");
    // Tombstone before the (async) close so any `refreshOpenDialog` that
    // runs before the host processes it doesn't reconcile the workspace
    // straight back in from the still-stale window snapshot.
    markClosing(lc.sessions, id);
    editor.closeWindow(id);
    if (removable) await editor.delay(250);
  }

  let repoRoot: string | undefined;
  if (removable) {
    const rr = await worktreeRepoRoot(s);
    if (!rr) return { ok: false, err: (await gitRefusal(s.root)) ?? editor.t("err.not_git_repo") };
    repoRoot = rr;
    // The repo root is resolved either way — the manifest entry below and the
    // session-list sync both need it — but the removal itself is the part the
    // user chose.
    if (removeWorktree) {
      // `--force` because the worktree may have unstaged changes the user
      // explicitly chose to discard via the confirm step.
      const removeRes = await spawnCollect(
        "git",
        ["-C", rr, "worktree", "remove", "--force", s.root],
        rr,
      );
      if (removeRes.code !== 0) {
        return {
          ok: false,
          err: lastNonEmptyLine(removeRes.stderr) || editor.t("err.worktree_remove_failed"),
          repoRoot,
        };
      }
    }

    // Drop the matching manifest entry too, in case the session was
    // already archived (delete-from-archived drops dormant sessions). It is
    // matched by folder, never by label: labels are display text, and two
    // workspaces can share one.
    const manifest = await loadArchiveManifest(rr);
    const before = manifest.sessions.length;
    const gone = normRoot(s.root);
    manifest.sessions = manifest.sessions.filter(
      (e) => normRoot(e.root) !== gone && normRoot(e.original_root) !== gone,
    );
    if (manifest.sessions.length !== before) {
      await saveArchiveManifest(rr, manifest);
    }
  }

  if (s.discovered) {
    dropSession(lc.sessions, id);
    forgetDiscoveredId(lc.sessions, s.root);
  } else if (ownsWindow(id)) {
    // Drop the live record explicitly. `close_window` fires
    // `window_closed` → reconcile, which also prunes it, but an in-place
    // / launch session left the directory untouched, so without this it
    // could linger in the model and "come back" when the dialog reopens.
    dropSession(lc.sessions, id);
  }
  // Permanently forget the persisted workspace so boot-time session
  // discovery can't resurrect this row on the next launch. A worktree
  // session already had its directory removed above (discovery GCs the
  // now-dangling file), but an in-place / launch session keeps its
  // directory, so its `workspaces/<root>.json` must be dropped explicitly
  // or the row reappears after a restart.
  editor.deleteWorkspace(s.root);
  // A host that could not be reached does not block the delete — the row goes
  // either way — but it is said out loud, with the path, so the user knows
  // what is still sitting on the far side.
  return {
    ok: true,
    repoRoot,
    ...(remoteLeftBehind
      ? { note: editor.t("err.remote_worktree_kept", { path: s.root, error: remoteLeftBehind }) }
      : {}),
  };
}

/// Outcome of a lifecycle batch: how many targets the action ran on
/// successfully, and the last failure reason when some did not.
export interface LifecycleBatchResult {
  ran: number;
  ok: number;
  lastErr: string;
  // The first "succeeded, but…" note any member produced (see
  // `LifecycleResult.note`). One is enough for a status line; the rest of the
  // batch is reported by the counts.
  note?: string;
}

/// Run Archive / Delete over `targets`, batching one sync per touched repo.
///
/// This is the single execution path for the destructive lifecycle actions:
/// the dock's confirmed row action and the plugin API's `archiveWorkspace` /
/// `deleteWorkspace` both call it. `onProgress` lets the dock refresh after
/// each workspace; a headless caller passes nothing.
///
/// Targets are NOT re-filtered here: both callers check eligibility first (the
/// dock to report "nothing eligible", the API to throw the reason), and
/// silently dropping an ineligible id would turn the API's refusal into a
/// success.
export async function runLifecycleBatch(
  lc: Lifecycle,
  dock: DockView,
  action: "archive" | "delete",
  targets: WindowId[],
  onProgress?: (doneIndex: number, id: WindowId) => void,
  removeWorktree = true,
): Promise<LifecycleBatchResult> {
  const touchedRepos = new Set<string>();
  let okCount = 0;
  let lastErr = "";
  let note = "";
  // Every target says it is going until it is gone, and offers no second
  // Archive or Delete meanwhile (see `actionEligible`).
  for (const id of targets) lc.busyRows.set(id, action);
  dock.redraw();
  try {
    for (let i = 0; i < targets.length; i++) {
      const id = targets[i];
      const res = action === "archive"
        ? await archiveOne(lc, dock, id)
        : await deleteOne(lc, dock, id, removeWorktree);
      lc.busyRows.delete(id);
      if (res.ok) {
        okCount += 1;
        if (res.repoRoot) touchedRepos.add(res.repoRoot);
        if (res.note && !note) note = res.note;
      } else {
        lastErr = res.err ?? editor.t("err.failed");
      }
      onProgress?.(i, id);
    }
  } finally {
    for (const id of targets) lc.busyRows.delete(id);
  }
  // The cores deliberately skip this so a batch pushes once per repo rather
  // than once per workspace.
  return { ran: targets.length, ok: okCount, lastErr, ...(note ? { note } : {}) };
}

/// Signal the agent process groups of `targets`. Shared by the dock's
/// confirmed Stop and the API's `stopWorkspace`; returns how many were
/// signalled.
export function runStopBatch(lc: Lifecycle, targets: WindowId[]): number {
  let n = 0;
  for (const id of targets) if (stopOne(lc, id)) n += 1;
  return n;
}

// Run a confirmed Stop / Archive / Delete from the dock's row menu.
// Re-checks eligibility at execution time (the row may have gone stale
// between confirm and run) and reports the outcome in the status bar.
export async function runConfirmedAction(
  lc: Lifecycle,
  dock: DockView,
  action: LifecycleAction,
  ids: WindowId[],
): Promise<void> {
  const targets = ids.filter((id) => actionEligible(lc, action, id));
  if (targets.length === 0) {
    setDialogError(editor.t("err.nothing_eligible", { action }));
    dock.redraw();
    return;
  }
  if (action === "stop") {
    const n = runStopBatch(lc, targets);
    editor.setStatus(editor.t("status.stop_sent", { count: String(n) }));
    dock.redraw();
    return;
  }
  // Read the checkbox once, here: the batch below runs across several awaits
  // and the dialog it came from is already gone.
  const removeWorktree = action === "delete" ? lc.confirmRemoveWorktree : true;
  const { ok: okCount, lastErr, note } = await runLifecycleBatch(
    lc,
    dock,
    action,
    targets,
    () => dock.redraw(),
    removeWorktree,
  );
  const verb = action === "archive" ? editor.t("status.verb_archived") : editor.t("status.verb_deleted");
  if (okCount === 0) {
    setDialogError(editor.t("err.action_failed", { action, error: lastErr || editor.t("err.unknown_error") }));
  } else if (lastErr) {
    setDialogError(editor.t("err.partial_done", { verb, ok: String(okCount), total: String(targets.length), error: lastErr }));
  } else if (note) {
    // Succeeded, with something the user needs to know — say that instead of
    // the bare count, which would read as "all done" while a directory is
    // still sitting on a host.
    editor.setStatus(editor.t("status.prefix", { msg: note }));
  } else {
    editor.setStatus(editor.t("status.bulk_done", { verb, count: String(okCount) }));
  }
  dock.redraw();
}
