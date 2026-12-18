/// <reference path="../lib/fresh.d.ts" />

// Machines: Fresh's own registry of hosts to run workspaces on (one JSON
// file per machine), the remote git and worktree steps, and the Test check.
//
// The registry is Fresh state in the platform data dir; `~/.ssh/config` is
// read for the host picker and never written, so a host saved here is a Fresh
// machine and a host there is an ssh host. A machine is tested before it is
// saved and the result is reported beside the fields that caused it — an
// error naming neither the cause nor the field is what this dialog avoids.

import { raw } from "../lib/widgets.ts";
import { type Sessions, allSessions } from "./sessions.ts";
import { lastNonEmptyLine, remoteShellPath, spawnCollect } from "./shell.ts";
import { type SshConfigHost, parseSshTarget, sshConfigHosts, sshFailureHint, sshResolvedTarget } from "./ssh.ts";
import { type AgentSession, type Machine, type MachineTestResult, type RemoteGitProbe, type RemoteWorktreePlan } from "./types.ts";
import { expandHome, isSafeMachineId, shQuote } from "./util.ts";

const editor = getEditor();

// The machine registry as read from disk, and the workspaces it counts
// per machine. Make one with `createMachines`; only this module reads or
// changes its fields.
export interface Machines {
  sessions: Sessions;
  cache: Machine[] | null;
  // The hosts `~/.ssh/config` named when last read (`refreshSshHosts`).
  sshHosts: SshConfigHost[];
}

export function createMachines(sessions: Sessions): Machines {
  return {
    sessions,
    cache: null,
    sshHosts: [],
  };
}

/** Read `~/.ssh/config` again; whether its hosts changed. */
export async function refreshSshHosts(mx: Machines): Promise<boolean> {
  const hosts = await sshConfigHosts();
  if (JSON.stringify(hosts) === JSON.stringify(mx.sshHosts)) return false;
  mx.sshHosts = hosts;
  return true;
}

// Machines live one JSON file per machine under
// `<data dir>/orchestrator/machines/<id>.json`, not in a single registry file.
//
// **Why a directory.** This is editor-wide state, so every concurrent `fresh`
// writes it, and a single file made each of those writes a whole-registry
// rewrite built from a snapshot the process had read earlier. Two sessions
// adding different machines lost one of them; worse, a connection test
// finishing in one session rewrote every machine from a list that could be
// minutes old. With a file per machine a write touches only the machine it is
// about, so those two sessions no longer collide at all. It also bounds the
// damage of a bad write to one machine rather than the registry, and makes
// delete an `unlink` instead of a rewrite-everything-minus-one.
//
// It is the shape the rest of the editor already uses, for the same reason —
// see `DirectoryContext::project_state_dir`: "Using a directory per project —
// rather than one shared file — keeps concurrent `fresh` processes on
// different projects from contending over a single file."
// The state namespace machines live in. The editor owns the on-disk layout;
// this names entries, not files.
const MACHINES_NS = "machines";

// Marks the one-time import out of `machinesDir()`. It shares the namespace
// with the machines themselves and its shape passes `isSafeMachineId`, so
// `loadMachines` skips it by name rather than relying on `parseMachine`
// happening to reject the value.
const MACHINES_IMPORTED_KEY = "_imported";

// Where machines lived before the state store. Read once, by
// `importLegacyMachines`, and never written again.
function machinesDir(): string {
  return editor.pathJoin(editor.getDataDir(), "orchestrator", "machines");
}

// Forget the in-memory copy so the next read comes off disk.
//
// The cache exists because `loadMachines` is called from render paths. It is
// dropped at the two moments another session's change could matter to this
// one: opening the Machines dialog, and opening the New Workspace form. That
// is deliberately not live-watching — a machine added elsewhere while one of
// those is already on screen still will not appear until it is reopened — but
// neither is ever opened showing a list this session cached earlier.
export function invalidateMachines(mx: Machines): void {
  mx.cache = null;
}

function parseMachine(raw: string): Machine | null {
  try {
    const x = JSON.parse(raw) as Partial<Machine>;
    if (typeof x.id !== "string" || typeof x.name !== "string") return null;
    if (x.kind !== "ssh" && x.kind !== "kubernetes") return null;
    return {
      id: x.id,
      name: x.name,
      kind: x.kind,
      target: x.target ?? "",
      identity: x.identity ?? "",
      options: x.options ?? "",
      context: x.context ?? "",
      namespace: x.namespace ?? "",
      pod: x.pod ?? "",
      path: x.path ?? "",
      lastTest: x.lastTest ?? null,
    };
  } catch {
    return null;
  }
}

// Every saved machine, by name. A file that will not parse is skipped rather
// than fatal, and now costs only itself: the single-file version had to throw
// the whole registry away to stay usable.
export function loadMachines(mx: Machines): Machine[] {
  if (mx.cache) return mx.cache;
  const out: Machine[] = [];
  for (const id of editor.stateKeys(MACHINES_NS)) {
    if (id === MACHINES_IMPORTED_KEY) continue;
    if (!isSafeMachineId(id)) continue;
    const raw = editor.stateGet(MACHINES_NS, id);
    if (!raw) continue;
    const m = parseMachine(raw);
    // The key is the id, so an entry whose contents disagree is not one this
    // code wrote; ignore it rather than serve two identities.
    if (m && isSafeMachineId(m.id) && m.id === id) out.push(m);
  }
  out.sort((a, b) => a.name.localeCompare(b.name));
  mx.cache = out;
  return out;
}

// Copy machines written by the version that kept its own directory into the
// editor's state store, once.
//
// The marker is what makes it once: the old files stay where they are, because
// a plugin can no longer delete a path it names, and without the marker a
// machine the user deleted after the import would come back on the next load.
// The leftovers are inert — nothing reads that directory any more — and a user
// who wants the disk space back can remove it themselves. Run once at load;
// the list is read again after.
export async function importLegacyMachines(mx: Machines): Promise<void> {
  if (editor.stateGet(MACHINES_NS, MACHINES_IMPORTED_KEY)) return;
  for (const e of await editor.readDirAsync(editor.localPath(machinesDir()))) {
    if (!e.is_file || !e.name.endsWith(".json") || e.name.startsWith(".")) continue;
    const raw = await editor.readFileAsync(editor.localPath(editor.pathJoin(machinesDir(), e.name)));
    if (!raw) continue;
    const m = parseMachine(raw);
    if (m && isSafeMachineId(m.id) && `${m.id}.json` === e.name) {
      editor.stateSet(MACHINES_NS, m.id, raw);
    }
  }
  editor.stateSet(MACHINES_NS, MACHINES_IMPORTED_KEY, "1");
  mx.cache = null;
}

// Write one machine.
//
// The editor's state store owns the file: it writes a temp alongside and
// renames, so a reader sees either the old machine or the new one and never a
// half-written file. This used to do that dance here, which meant holding
// `renamePath` — a general "move any path onto any other path" primitive —
// for the sake of one atomic write.
function writeMachineFile(m: Machine): boolean {
  if (!isSafeMachineId(m.id)) return false;
  return editor.stateSet(MACHINES_NS, m.id, JSON.stringify(m, null, 2));
}

export function machineById(mx: Machines, id: string): Machine | null {
  return loadMachines(mx).find((m) => m.id === id) ?? null;
}

// Add or replace one machine. Unlike the registry-rewriting version this
// replaced, it neither reads nor rewrites anybody else's machine, so a
// concurrent session editing a different one cannot be clobbered.
export function upsertMachine(mx: Machines, m: Machine): void {
  writeMachineFile(m);
  invalidateMachines(mx);
}

export function removeMachine(mx: Machines, id: string): void {
  if (!isSafeMachineId(id)) return;
  editor.stateDelete(MACHINES_NS, id);
  invalidateMachines(mx);
}

export function newMachineId(): string {
  return `m-${Date.now().toString(36)}-${Math.floor(Math.random() * 1e6).toString(36)}`;
}

// The short identity a row shows beside the name: where ssh connects, or
// which pods kubectl execs into.
export function machineSummary(m: Machine): string {
  if (m.kind === "ssh") return m.target;
  const where = `${m.namespace || "?"} / ${m.pod || "?"}`;
  return m.context ? `${where}  (${m.context})` : where;
}

export function machineKindTag(m: Machine): string {
  return m.kind === "ssh" ? "ssh" : "k8s";
}

// **One round trip, not four.** The local form asks git four separate
// questions per path settle (inside-work-tree, toplevel, default branch,
// next session name), which is cheap against a local filesystem and four
// ssh connections against a remote one. This asks once and parses the
// lines; a host that is slow, down or wants a password costs one timeout
// rather than four.
export async function probeRemoteGit(argv: string[], path: string): Promise<RemoteGitProbe> {
  const empty = { isGit: null as boolean | null, repoRoot: "", defaultBranch: "", error: "" };
  const dir = path.trim();
  if (!dir) return empty;
  // **The remote always exits 0, so a non-zero status is ssh's own.** `ssh`
  // passes the remote command's exit status through, which makes "the path is
  // not a repository" and "the host could not be reached" the same number —
  // and the form has to tell them apart, because they send the user to fix
  // different things. Reading them apart from stderr was a regex over ssh's
  // prose; swallowing the remote's failures instead makes the status itself
  // unambiguous: non-zero is the transport, and the answer is on stdout.
  //
  // A path that does not exist reads as "not a repository", which is what it
  // is from here. `symbolic-ref` is allowed to fail (a detached HEAD has no
  // branch name) without costing the rest.
  const remote = [
    // `~/…` expands on the far side (a quoted `~` would not).
    `cd ${remoteShellPath(dir)} 2>/dev/null || exit 0`,
    "root=$(git rev-parse --show-toplevel 2>/dev/null) || exit 0",
    'printf "%s\\n" "$root"',
    "git symbolic-ref --short HEAD 2>/dev/null || true",
  ].join("; ");
  const r = await editor.spawnHostProcess("ssh", [...argv, remote]);
  if (r.exit_code !== 0) {
    const err = (r.stderr || "").split(/\r?\n/).map((l) => l.trim()).filter(Boolean).pop() || "";
    return { ...empty, error: err || editor.t("err.connection_failed") };
  }
  const lines = (r.stdout || "").split(/\r?\n/);
  const repoRoot = (lines[0] || "").trim();
  if (!repoRoot) return { ...empty, isGit: false };
  return { isGit: true, repoRoot, defaultBranch: (lines[1] || "").trim(), error: "" };
}

// Create the worktree on the remote host and answer with the absolute path
// it landed at.
//
// **The remote resolves its own `$HOME`.** The local flow puts a worktree
// under the editor's data dir; there is no editor on the far side, so this
// mirrors the convention at `~/.fresh/worktrees/<repo>/<name>` and lets the
// remote shell expand it — this side does not know the remote's home, and a
// guess would be a path that silently works for one user and not another.
//
// Idempotent for the same reason the local one is: a worktree left behind by
// an interrupted attempt is reused rather than re-added, since `git worktree
// add` onto an existing directory fails and would error the row on retry.
export async function createRemoteWorktree(
  plan: RemoteWorktreePlan,
): Promise<{ ok: true; root: string } | { ok: false; error: string }> {
  // `"$REPO"` and `"$ROOT"` are the remote shell's own variables, so they go
  // in already quoted for *that* shell rather than through `shQuote`, which
  // would quote them as literal text. Everything that came from this side is
  // quoted; the only bare tokens are the ones the remote owns.
  //
  // **Both refs empty is a real case, not a degenerate one.** The form only
  // renders `Checkout branch` and `New branch name` once the remote has said
  // it is a repository, so a create against a host that never answered — the
  // one the "unreachable" row deliberately still allows — carries neither.
  // That leaves bare `git worktree add "$ROOT"`, and git then cuts a branch
  // named for the worktree directory, which is `plan.name`: the workspace the
  // user just named. Letting git's own default stand is what makes the
  // unreachable path work at all; inventing a ref here would be this side
  // guessing at a repository it could not reach.
  const add = [
    "git", "-C", '"$REPO"', "worktree", "add", '"$ROOT"',
    ...(plan.newBranch ? ["-b", shQuote(plan.newBranch)] : []),
    ...(plan.base ? [shQuote(plan.base)] : []),
  ].join(" ");
  const remote = [
    `cd ${remoteShellPath(plan.path)} || exit 1`,
    "REPO=$(git rev-parse --show-toplevel) || exit 1",
    `ROOT="$HOME"/.fresh/worktrees/"$(basename "$REPO")"/${shQuote(plan.name)}`,
    `if [ ! -d "$ROOT" ]; then mkdir -p "$(dirname "$ROOT")" && ${add} >&2 || exit 1; fi`,
    'printf "%s\\n" "$ROOT"',
  ].join("; ");
  const r = await editor.spawnHostProcess("ssh", [...plan.ssh, remote]);
  const root = (r.stdout || "").split(/\r?\n/).map((l) => l.trim()).filter(Boolean).pop() || "";
  if (r.exit_code !== 0 || !root) {
    const err = (r.stderr || "").split(/\r?\n/).map((l) => l.trim()).filter(Boolean).pop() ||
      editor.t("err.remote_worktree_failed");
    return { ok: false, error: err };
  }
  return { ok: true, root };
}

// The ssh argv for a captured spec — the same shape `formSshArgv` builds, but
// from the transport, so a retry or a row restored after a restart does not
// need the form that made it. `null` for a transport that is not ssh.
export function specSshArgv(spec: RemoteAgentSpec, connectTimeout: number): string[] | null {
  const t = spec.transport;
  if (t.kind !== "ssh") return null;
  const host = t.host?.trim() ?? "";
  if (!host) return null;
  return [
    "-o", "BatchMode=yes",
    "-o", `ConnectTimeout=${connectTimeout}`,
    ...(t.port ? ["-p", String(t.port)] : []),
    ...(t.identity_file ? ["-i", expandHome(t.identity_file)] : []),
    ...(t.extra_args ?? []),
    "--",
    t.user ? `${t.user}@${host}` : host,
  ];
}

// The directory every remote worktree the orchestrator makes lives under, as
// `createRemoteWorktree` writes it (`$HOME/.fresh/worktrees/<repo>/<name>`).
// The `$HOME` prefix is the remote's, so only the tail is matched.
const REMOTE_WORKTREE_MARKER = "/.fresh/worktrees/";

// Is this session a worktree *we* cut on a remote host — as opposed to a
// remote directory the user pointed a session at with the worktree toggle off?
//
// The distinction is the whole safety of the teardown below: the first is ours
// to remove, the second is the user's actual project and must never be touched.
// A local session answers this with `projectPath !== root`, which a remote one
// cannot — the host records no separate project for it — so the two facts that
// *are* checkable at delete time stand in, and both must hold: the path is
// under Fresh's own `~/.fresh/worktrees/`, and git says it is a *linked*
// worktree rather than a main checkout. Neither alone is enough; together they
// match only what `createRemoteWorktree` made.
export function looksLikeOurRemoteWorktree(s: AgentSession): boolean {
  return s.remote?.kind === "ssh" && s.root.includes(REMOTE_WORKTREE_MARKER);
}

// Can the removal actually reach the host *right now*?
//
// **This is a safety check, not an optimisation.** The removal routes through
// the active authority, and `setActiveWindow` on a dormant remote session
// installs an empty local shell and starts the connect *afterwards*
// (`PluginCommand::SetActiveWindow`), so a spawn issued straight after the
// switch races that connect and is served by the LOCAL spawner instead. It
// would then run `git worktree remove --force` against a remote absolute path
// on this machine — a no-op if nothing is there, and a deletion of the user's
// files if anything is. Only a session the host already reports as connected
// is safe to act on; everything else is left alone and said out loud.
export function remoteWorktreeReachable(s: AgentSession): boolean {
  // **Asked of the host, not of our own facet.** `s.remote.state` is a display
  // badge: a freshly created session keeps the `"starting"` its create stamped
  // on it and nothing promotes it, so testing it here refused the live
  // sessions this is meant to allow. `WindowInfo.remote.connected` is the
  // host's own answer and is recomputed every time it is asked.
  return editor.listWindows().find((w) => w.id === s.id)?.remote?.connected === true;
}

// Remove a remote worktree over the session's **own** connection.
//
// **This runs while the session's window is still active, and that is the
// point.** `runOnTarget` runs on the active window's machine, so with the
// remote window in front the `git` below executes on the far side with no ssh
// argv to rebuild — the plugin never sees a live session's transport
// (`WindowInfo.remote` carries a display identity, not an identity file), and
// reconstructing one would be guessing. It is the exact inverse of
// `createRemoteWorktree`, which also ran on the far side.
//
// `git -C <worktree> worktree remove <worktree>` is deliberate: a worktree can
// remove itself through its own common dir, so the repository root — which
// this side does not know — is never needed.
//
// Answers `null` on success, or the reason it could not, which the caller
// reports *without* failing the delete: a host that is down must not leave the
// user unable to drop the row.
export async function removeRemoteWorktree(s: AgentSession): Promise<string | null> {
  const linked = await spawnCollect(
    "git",
    ["-C", s.root, "rev-parse", "--path-format=absolute", "--git-dir", "--git-common-dir"],
    s.root,
  );
  const lines = (linked.stdout || "").split(/\r?\n/).map((l) => l.trim()).filter(Boolean);
  if (linked.code !== 0 || lines.length < 2) {
    return lastNonEmptyLine(linked.stderr) || editor.t("err.remote_worktree_remove_failed");
  }
  // A main checkout has `--git-dir` === `--git-common-dir`; only a linked
  // worktree has its own. Refusing here is what keeps a user's project safe if
  // the path check above ever matched something it should not.
  if (lines[0] === lines[1]) return editor.t("err.remote_not_linked_worktree");
  const rm = await spawnCollect(
    "git",
    // `--force` for the same reason the local path uses it: the confirm step
    // is where the user chose to discard whatever is uncommitted.
    ["-C", s.root, "worktree", "remove", "--force", s.root],
    s.root,
  );
  if (rm.code !== 0) {
    return lastNonEmptyLine(rm.stderr) || editor.t("err.remote_worktree_remove_failed");
  }
  return null;
}

// Try the connection the machine describes, without touching the editor's
// authority: ssh in batch mode (no prompts, a short timeout) and read what
// the box is; kubectl lists the pods the selector matches.
export async function testMachine(m: Machine): Promise<MachineTestResult> {
  if (m.kind === "ssh") {
    const { dest, port } = parseSshTarget(m.target);
    if (!dest) return { ok: false, summary: editor.t("machine.err_target"), detail: "" };
    const args = [
      "-o", "BatchMode=yes",
      "-o", "ConnectTimeout=8",
      ...(port ? ["-p", port] : []),
      ...(m.identity.trim() ? ["-i", expandHome(m.identity.trim())] : []),
      ...(m.options.trim() ? m.options.trim().split(/\s+/) : []),
      "--",
      dest,
      "uname -sr; git --version 2>/dev/null; nproc 2>/dev/null",
    ];
    const r = await editor.spawnHostProcess("ssh", args);
    if (r.exit_code === 0) {
      const lines = r.stdout.split("\n").map((l) => l.trim()).filter(Boolean);
      const os = lines[0] ?? "";
      const git = (lines[1] ?? "").replace(/^git version /, "git ");
      const cores = lines[2] ? editor.t("machine.cores", { n: lines[2] }) : "";
      return { ok: true, summary: [os, git, cores].filter(Boolean).join(" · "), detail: "" };
    }
    const err = r.stderr
      .split("\n")
      .map((l) => l.trim())
      .filter((l) => l && !/^warning:/i.test(l))
      .pop() ?? editor.t("machine.err_exit", { code: String(r.exit_code) });
    // `ssh: connect to host X port N: Connection refused` → the reason; the
    // target is on the field above and the hint below says what to check.
    const summary = err
      .replace(/^ssh: /, "")
      .replace(/^[^ :]+@[^ :]+: /, "")
      .replace(/^connect to host \S+ port \d+: /, "")
      .replace(/\.$/, "");
    return { ok: false, summary, detail: sshFailureHint(err) };
  }
  if (!m.namespace.trim() || !m.pod.trim()) {
    return { ok: false, summary: editor.t("machine.err_ns_pod"), detail: "" };
  }
  const pod = m.pod.trim();
  // `--` before the operand, as the ssh probe above does before its
  // destination. Without it a pod field beginning with a hyphen is read by
  // kubectl as one of its own flags — `--kubeconfig=…` names a different
  // cluster, `--as` a different identity — and the registry this comes from
  // is a plain JSON file that the form, the CLI verbs and a text editor all
  // write. `-l` stays a selector because the field documents it as one.
  const selector = pod.startsWith("-l");
  const args = [
    ...(m.context.trim() ? ["--context", m.context.trim()] : []),
    "-n", m.namespace.trim(),
    "get", "pods",
    ...(selector ? ["-l", pod.slice(2).trim()] : []),
    "-o", "name",
    // As for ssh: a test against an unreachable cluster has to come back
    // with a failure, not sit on `… testing` with nothing to cancel.
    "--request-timeout=8s",
    ...(selector ? [] : ["--", pod]),
  ];
  const r = await editor.spawnHostProcess("kubectl", args);
  if (r.exit_code === 0) {
    const n = r.stdout.split("\n").filter((l) => l.trim()).length;
    if (n === 0) return { ok: false, summary: editor.t("machine.err_no_pods"), detail: "" };
    return { ok: true, summary: editor.t("machine.pods_match", { n: String(n) }), detail: "" };
  }
  const err = r.stderr.split("\n").map((l) => l.trim()).filter(Boolean).pop() ??
    editor.t("machine.err_exit", { code: String(r.exit_code) });
  return { ok: false, summary: err.replace(/^error: /i, ""), detail: "" };
}

// How long the form's remote git probe waits for a connection. Short,
// because it runs while the user is still typing and a dialog that stalls on
// an unreachable host is worse than one that says it could not tell. The
// create itself is allowed longer — by then the user has committed.
export const REMOTE_PROBE_TIMEOUT_S = 6;

export const REMOTE_CREATE_TIMEOUT_S = 20;

export function machineWorkspaceCount(mx: Machines, m: Machine): number {
  let n = 0;
  for (const s of allSessions(mx.sessions)) {
    if (s.discovered || !s.remote) continue;
    if (m.kind === "ssh" && s.remote.kind === "ssh") {
      const bare = m.target.replace(/^ssh:\/\//, "").replace(/:\d+$/, "");
      if (s.remote.detail === bare || s.remote.detail === m.target) n++;
    } else if (m.kind === "kubernetes" && s.remote.kind === "kubernetes") {
      if (s.remote.detail === `${m.namespace}/${m.pod}`) n++;
    }
  }
  return n;
}

// A saved machine that already stands for a config host (its target is the
// alias, or what the alias resolves to) hides the config row.
function machineCoversHost(m: Machine, h: SshConfigHost): boolean {
  if (m.kind !== "ssh") return false;
  const t = m.target.trim().replace(/^ssh:\/\//, "");
  return t === h.alias || t === sshResolvedTarget(h);
}

// The `~/.ssh/config` hosts no saved machine covers. They are not listed —
// the list is the machines — only counted in a hint under it.
export function unaddedSshHosts(mx: Machines): SshConfigHost[] {
  const saved = loadMachines(mx);
  return mx.sshHosts.filter((h) => !saved.some((m) => machineCoversHost(m, h)));
}

/** `[user@]host[:port]` split up. Built on `parseSshTarget`, which knows an
 *  IPv6 literal is all colons. */
export function sshTargetParts(target: string): { user: string; host: string; port: number | null } {
  const { dest, port } = parseSshTarget(target);
  const at = dest.lastIndexOf("@");
  const user = at >= 0 ? dest.slice(0, at) : "";
  const host = (at >= 0 ? dest.slice(at + 1) : dest).replace(/^\[(.*)\]$/, "$1");
  return { user, host, port: port === null ? null : Number(port) };
}
