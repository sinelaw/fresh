/// <reference path="../lib/fresh.d.ts" />

// Projects (repositories): what a workspace works on, apart from where it
// runs. The registry on disk, adding a project, and the clone job that puts
// one on a machine.
//
// A repository is a remote plus, per machine, the **main clone** new worktrees
// are cut from. It lives in the editor's state store next to machines, one
// entry per repository, for the same reason machines do (see `MACHINES_NS`).
// Nothing here searches a machine for clones: a main clone is only ever a path
// the user typed or browsed to, and Fresh checks that path and no other.

import { type BrowseEntry, type BrowseSource } from "../lib/pickers.ts";
import { raw } from "../lib/widgets.ts";
import { type Machines, REMOTE_CREATE_TIMEOUT_S, REMOTE_PROBE_TIMEOUT_S, loadMachines, machineById } from "./machines.ts";
import { remoteShellPath } from "./shell.ts";
import { parseSshTarget } from "./ssh.ts";
import { type CloneJob, type ClonePathCheck, type Machine, type Repository } from "./types.ts";
import { expandHome, isSafeMachineId, lastErrorLine, parentDir, samePath, shQuote, tildePath } from "./util.ts";

const editor = getEditor();

// The project registry as read from disk, and the machines its clones are
// on. Make one with `createProjects`; only this module reads or changes its
// fields.
export interface Projects {
  machines: Machines;
  cache: Repository[] | null;
}

export function createProjects(machines: Machines): Projects {
  return {
    machines,
    cache: null,
  };
}

const REPOS_NS = "repositories";

export const DEFAULT_CLONE_NEW_TO = "~/src/<name>";

export function invalidateRepositories(px: Projects): void {
  px.cache = null;
}

function parseRepository(raw: string): Repository | null {
  try {
    const x = JSON.parse(raw) as Partial<Repository>;
    if (typeof x.id !== "string" || typeof x.name !== "string") return null;
    const clones: Record<string, string> = {};
    for (const [k, v] of Object.entries(x.clones ?? {})) {
      if (typeof v === "string" && v) clones[k] = v;
    }
    return {
      id: x.id,
      name: x.name,
      remote: typeof x.remote === "string" ? x.remote : "",
      cloneNewTo: typeof x.cloneNewTo === "string" && x.cloneNewTo ? x.cloneNewTo : DEFAULT_CLONE_NEW_TO,
      clones,
      ...(x.kind === "folder" ? { kind: "folder" as const } : {}),
    };
  } catch {
    return null;
  }
}

export function loadRepositories(px: Projects): Repository[] {
  if (px.cache) return px.cache;
  const out: Repository[] = [];
  for (const id of editor.stateKeys(REPOS_NS)) {
    if (!isSafeMachineId(id)) continue;
    const raw = editor.stateGet(REPOS_NS, id);
    const r = raw ? parseRepository(raw) : null;
    if (r && r.id === id) out.push(r);
  }
  out.sort((a, b) => a.name.localeCompare(b.name));
  px.cache = out;
  return out;
}

export function repoById(px: Projects, id: string | null): Repository | null {
  if (!id) return null;
  return loadRepositories(px).find((r) => r.id === id) ?? null;
}

export function upsertRepository(px: Projects, r: Repository): void {
  if (!isSafeMachineId(r.id)) return;
  editor.stateSet(REPOS_NS, r.id, JSON.stringify(r, null, 2));
  invalidateRepositories(px);
}

export function removeRepository(px: Projects, id: string): void {
  if (!isSafeMachineId(id)) return;
  editor.stateDelete(REPOS_NS, id);
  invalidateRepositories(px);
}

function newRepoId(): string {
  return `r-${Date.now().toString(36)}-${Math.floor(Math.random() * 1e6).toString(36)}`;
}

// `git@github.com:sinelaw/fresh.git` → `fresh`.
export function repoNameFromRemote(url: string): string {
  const tail = url.trim().replace(/\/+$/, "").split(/[/:]/).pop() ?? "";
  return tail.replace(/\.git$/, "");
}

// `github.com/sinelaw/fresh` for any of the ways one remote is spelled (ssh,
// https, with or without `.git`), so two spellings compare equal.
export function remoteIdentity(url: string): string {
  let s = url.trim().toLowerCase();
  s = s.replace(/^[a-z+]+:\/\//, "").replace(/^[^@/]+@/, "");
  s = s.replace(/^([^/:]+):(?!\d+\/)/, "$1/");
  s = s.replace(/^([^/:]+):\d+\//, "$1/");
  return s.replace(/\.git$/, "").replace(/\/+$/, "");
}

export function sameRemote(a: string, b: string): boolean {
  return !!a.trim() && !!b.trim() && remoteIdentity(a) === remoteIdentity(b);
}

// The remote as a row shows it: `github.com/sinelaw/fresh`, or `local only`.
export function repoRemoteLabel(px: Projects, r: Repository): string {
  if (r.remote) return remoteIdentity(r.remote);
  // Nothing to clone from, so where it is says what it is: the path on this
  // machine, or `machine:path` elsewhere.
  const at = cloneMachineKeys(px)
    .filter((k) => r.clones[k])
    .map((k) => (k === "local" ? tildePath(expandHome(r.clones[k])) : `${machineKeyLabel(px, k)}:${r.clones[k]}`));
  if (at.length) return at.join(" · ");
  return r.kind === "folder" ? editor.t("repo.plain_folder") : editor.t("repo.local_only");
}

// A machine's key in `Repository.clones`: Local or a saved machine. The
// devcontainer has no clone of its own.
export function machineOptionKey(o: MachineOption | undefined): string | null {
  if (!o) return null;
  return o.kind === "local" || o.kind === "machine" ? o.key : null;
}

export function machineKeyLabel(px: Projects, key: string): string {
  if (key === "local") return editor.t("machine.local");
  return machineById(px.machines, key)?.name ?? key;
}

// Every machine a main clone can live on, in the Machine control's order.
export function cloneMachineKeys(px: Projects): string[] {
  return ["local", ...loadMachines(px.machines).map((m) => m.id)];
}

// Ask one machine about one path: does it exist, is it a repository, what is
// its origin and branch. Local runs git directly; a remote asks once over ssh.
export async function checkClonePath(
  px: Projects,
  machineKey: string,
  path: string,
  remote: string,
): Promise<ClonePathCheck> {
  const none: ClonePathCheck = { state: "empty", branch: "", dirty: false, origin: "", error: "" };
  const p = path.trim();
  if (!p) return none;
  const script = [
    `cd ${machineKey === "local" ? shQuote(expandHome(p)) : remoteShellPath(p)} 2>/dev/null || { echo MISSING; exit 0; }`,
    "git rev-parse --show-toplevel >/dev/null 2>&1 || { echo NOTGIT; exit 0; }",
    "echo GIT",
    "git remote get-url origin 2>/dev/null || echo",
    "git symbolic-ref --short HEAD 2>/dev/null || echo",
    "git rev-parse --show-toplevel 2>/dev/null || echo",
    "git status --porcelain 2>/dev/null | head -1",
  ].join("; ");
  const h = machineShell(px, machineKey, script, REMOTE_PROBE_TIMEOUT_S);
  if (!h) return { ...none, state: "unreachable", error: editor.t("repo.err_no_ssh") };
  const r = await h;
  if (r.exit_code !== 0) {
    const err = (r.stderr || "").split(/\r?\n/).map((l) => l.trim()).filter(Boolean).pop() || "";
    return { ...none, state: "unreachable", error: err || editor.t("err.connection_failed") };
  }
  const lines = (r.stdout || "").split(/\r?\n/);
  if (lines[0] === "MISSING") return { ...none, state: "missing" };
  if (lines[0] === "NOTGIT") return { ...none, state: "not_git" };
  const origin = (lines[1] || "").trim();
  const out: ClonePathCheck = {
    state: "ok",
    branch: (lines[2] || "").trim(),
    top: (lines[3] || "").trim(),
    dirty: !!(lines[4] || "").trim(),
    origin,
    error: "",
  };
  if (remote && !sameRemote(remote, origin)) out.state = "wrong_remote";
  return out;
}

// The ssh argv for a saved ssh machine's key.
export function machineKeySshArgv(px: Projects, key: string, timeout: number): string[] | null {
  const base = ["-o", "BatchMode=yes", "-o", `ConnectTimeout=${timeout}`];
  const m = machineById(px.machines, key);
  if (!m || m.kind !== "ssh") return null;
  const { dest, port } = parseSshTarget(m.target);
  if (!dest) return null;
  return [
    ...base,
    ...(port ? ["-p", port] : []),
    ...(m.identity.trim() ? ["-i", expandHome(m.identity.trim())] : []),
    ...(m.options.trim() ? m.options.trim().split(/\s+/) : []),
    "--",
    dest,
  ];
}

// A path quoted for a shell on `machineKey`.
function shellPathOn(machineKey: string, p: string): string {
  return machineKey === "local" ? shQuote(expandHome(p)) : remoteShellPath(p);
}

// `sh -c script` on a machine: locally, or over ssh for a saved machine. On
// a remote, ssh hands its command to the login shell, which may not be a
// POSIX one (fish, csh), so the script is wrapped in `sh -c` there too.
function machineShell(px: Projects, machineKey: string, script: string, timeout: number): ProcessHandle<SpawnResult> | null {
  if (machineKey === "local") return editor.spawnHostProcess("sh", ["-c", script]);
  const argv = machineKeySshArgv(px, machineKey, timeout);
  return argv ? editor.spawnHostProcess("ssh", [...argv, `sh -c ${shQuote(script)}`]) : null;
}

// A staging folder beside `path`, with a name nothing else uses.
function cloneStagingPath(path: string): string {
  const p = path.trim().replace(/\/+$/, "");
  const i = p.lastIndexOf("/");
  const parent = i < 0 ? "." : i === 0 ? "" : p.slice(0, i);
  return `${parent}/.fresh-clone-${Math.random().toString(36).slice(2, 10)}`;
}

// Clone `remote` to `path` on a machine.
//
// The clone goes into a staging folder beside `path` and is moved into place
// only when it succeeded, so a failure or a cancel removes only that staging
// folder. Nothing that was already at `path` is touched: an existing file or
// non-empty folder fails the clone before it starts, and an empty folder is
// replaced only by the finished clone.
export function startClone(px: Projects, machineKey: string, remote: string, path: string): CloneJob | null {
  if (machineKey !== "local" && !machineKeySshArgv(px, machineKey, REMOTE_CREATE_TIMEOUT_S)) return null;
  const dest = shellPathOn(machineKey, path.trim());
  const stagePath = cloneStagingPath(path);
  const stage = shellPathOn(machineKey, stagePath);
  const taken = `echo ${shQuote(`fatal: destination path '${path.trim()}' already exists and is not an empty directory.`)} >&2`;
  let current: ProcessHandle<SpawnResult> | null = null;
  let cancelled = false;
  // Once the clone is moving into place, a cancel waits for it instead: the
  // move can't be undone halfway, and a finished clone is kept and recorded.
  let finishing = false;
  const fail = (stderr: string): SpawnResult => ({ stdout: "", stderr, exit_code: -1 });
  // Only the check and the clone can be killed by a cancel; the cleanup and
  // the final move always run to the end.
  const run = async (h: ProcessHandle<SpawnResult> | null, killable = true): Promise<SpawnResult> => {
    if (!h) return fail(editor.t("repo.err_no_ssh"));
    if (killable) current = h;
    try {
      return await h;
    } finally {
      current = null;
    }
  };
  const done = (async (): Promise<SpawnResult> => {
    // A symlink is refused outright, even to an empty folder: the clone is
    // moved into place with `rmdir` + `mv`, which would not follow it.
    const pre = await run(machineShell(
      px,
      machineKey,
      `if [ -L ${dest} ] || { [ -e ${dest} ] && ! { [ -d ${dest} ] && [ -z "$(ls -A ${dest} 2>/dev/null)" ]; }; }; then ${taken}; exit 1; fi`,
      REMOTE_PROBE_TIMEOUT_S,
    ));
    if (cancelled) return fail("cancelled");
    if (pre.exit_code !== 0) return pre;
    // Locally git itself is the process, so a cancel kills the clone.
    const cloned = await run(machineKey === "local"
      ? editor.spawnHostProcess("git", ["clone", "--quiet", remote, expandHome(stagePath)])
      : machineShell(px, machineKey, `git clone --quiet ${shQuote(remote)} ${stage}`, REMOTE_CREATE_TIMEOUT_S));
    if (cancelled || cloned.exit_code !== 0) {
      await run(machineShell(px, machineKey, `rm -rf ${stage}`, REMOTE_PROBE_TIMEOUT_S), false);
      return cancelled ? fail("cancelled") : cloned;
    }
    // `rmdir` only removes an empty folder, so a target that filled up
    // meanwhile stays as it is and the clone is dropped instead; so is one
    // that can't be moved there.
    finishing = true;
    return await run(machineShell(
      px,
      machineKey,
      `if [ -L ${dest} ] || { [ -e ${dest} ] && ! rmdir ${dest} 2>/dev/null; }; then ${taken}; rm -rf ${stage}; exit 1; fi; mv ${stage} ${dest} || { rm -rf ${stage}; exit 1; }`,
      REMOTE_PROBE_TIMEOUT_S,
    ), false);
  })();
  return {
    done,
    get cancelled(): boolean {
      return cancelled;
    },
    async cancel(): Promise<void> {
      if (finishing) {
        await done;
        return;
      }
      cancelled = true;
      const h: ProcessHandle<SpawnResult> | null = current;
      if (h) await h.kill();
      await done;
    },
  };
}

//
// A project remembers one folder per machine. Nobody has to set that up
// front: the first time a project is used on a machine that has none, Launch
// asks — clone it there, or name the folder it is already in — and the answer
// is kept. The advanced per-machine rows in Projects ask the same question.
//
// New clones go in a per-machine folder (`~/src` by default), as
// `<that folder>/<name>`; the question offers to remember a different one.

const CLONE_BASES_KEY = "orchestrator.clone_bases";

const DEFAULT_CLONE_BASE = "~/src";

export function cloneBase(machineKey: string): string {
  const all = editor.getGlobalState(CLONE_BASES_KEY) as Record<string, string> | undefined;
  const b = all?.[machineKey];
  return typeof b === "string" && b.trim() ? b.trim() : DEFAULT_CLONE_BASE;
}

export function setCloneBase(machineKey: string, base: string): void {
  const all = { ...((editor.getGlobalState(CLONE_BASES_KEY) as Record<string, string> | undefined) ?? {}) };
  all[machineKey] = base;
  editor.setGlobalState(CLONE_BASES_KEY, all);
}

// Where a clone of `r` goes on a machine, unless the user says otherwise.
export function cloneTarget(r: Repository, machineKey: string): string {
  return `${cloneBase(machineKey).replace(/\/+$/, "")}/${r.name}`;
}

export function placeParent(p: string): string {
  const t = p.trim().replace(/\/+$/, "");
  const i = t.lastIndexOf("/");
  return i > 0 ? t.slice(0, i) : t;
}

// ── Save ─────────────────────────────────────────────────────────────────────

// What Add Project saves: a new project, or this machine's clone of one that
// has the same remote.
export interface ProjectAdd {
  name: string;
  remote: string;
  path: string;
  machineKey: string;
  // A folder that is not a repository, added as a plain folder project.
  plain: boolean;
  // Make the clone's parent this machine's clone folder.
  rememberBase: boolean;
  cloneNewTo: string;
}

// Record a project. A remote that is already a project adds this machine's
// clone to that project; it never renames it or moves a clone it already has.
// The error, when there is one, is the text to show.
export function addProject(px: Projects, o: ProjectAdd): { repo: Repository } | { error: string } {
  const existing = o.remote ? loadRepositories(px).find((r) => sameRemote(r.remote, o.remote)) : null;
  const known = existing?.clones[o.machineKey];
  if (existing && known && !samePath(o.machineKey, known, o.path)) {
    return { error: editor.t("repo.err_remote_taken", { name: existing.name, path: known, machine: machineKeyLabel(px, o.machineKey) }) };
  }
  // A name picks a repository in the Project list, so two cannot share one.
  if (!existing && loadRepositories(px).some((r) => r.name === o.name)) {
    return { error: editor.t("repo.err_name_taken", { name: o.name }) };
  }
  const r: Repository = existing ?? { id: newRepoId(), name: o.name, remote: o.remote, cloneNewTo: o.cloneNewTo, clones: {} };
  if (o.plain) r.kind = "folder";
  r.clones[o.machineKey] = o.path;
  if (existing) editor.setStatus(editor.t("repo.added_to_existing", { name: existing.name }));
  if (o.rememberBase) setCloneBase(o.machineKey, placeParent(o.path));
  upsertRepository(px, r);
  return { repo: r };
}

// === The Machine control (design §5.1, §3.8) ===============================
//
// The form's one host control, in every mode: Local, the saved machines and
// the devcontainer in this project. A remote runs only on a saved machine;
// the `+ Add machine…` button under the control is how one is added.

export interface MachineOption {
  key: string;
  label: string;
  kind: "local" | "machine" | "devcontainer";
  machine?: Machine;
}

// What the shared path picker (`lib/pickers.ts`) browses through: a machine's
// folders, local or over ssh, titled with the machine's name.
export function browseSource(px: Projects): BrowseSource {
  return {
    list: (machineKey, dir, files) => listMachineDir(px, machineKey, dir, files),
    parentDir: (dir) => parentDir(dir),
    title: (machineKey, dir) =>
      `${machineKeyLabel(px, machineKey)} : ${machineKey === "local" ? tildePath(expandHome(dir)) : dir}`,
    t: (key) => editor.t(key),
  };
}

type RepoBrowseEntry = BrowseEntry;

// ── Browse… ──────────────────────────────────────────────────────────────────

// The folders of `dir` on the dialog's machine, with a `git` tag on those that
// hold a `.git`. Local reads the directory; a remote lists it over ssh.
async function listMachineDir(
  px: Projects,
  machineKey: string,
  dir: string,
  files = false,
): Promise<{ entries: RepoBrowseEntry[]; error: string }> {
  if (machineKey === "local") {
    const base = expandHome(dir);
    // A folder that is not there lists as nothing at all; say so, as the
    // remote listing's `NODIR` does, so the browser can go up to one that is.
    if (!(await editor.fileExistsAsync(editor.localPath(base)))) {
      return { entries: [], error: editor.t("repo.no_such_dir") };
    }
    const out: RepoBrowseEntry[] = [];
    const found: RepoBrowseEntry[] = [];
    for (const e of await editor.readDirAsync(editor.localPath(base))) {
      // Picking a file shows dotfiles: the key lives in `~/.ssh`.
      if (!files && e.name.startsWith(".")) continue;
      if (!e.is_dir) {
        if (files) found.push({ name: e.name, git: false, file: true });
        continue;
      }
      const p = editor.pathJoin(base, e.name);
      out.push({ name: e.name, git: await editor.fileExistsAsync(editor.localPath(editor.pathJoin(p, ".git"))) });
    }
    out.sort((a, b) => a.name.localeCompare(b.name));
    found.sort((a, b) => a.name.localeCompare(b.name));
    return { entries: [...out, ...found], error: "" };
  }
  const script = [
    `cd ${remoteShellPath(dir)} 2>/dev/null || { echo NODIR; exit 0; }`,
    'for d in */; do [ -d "$d" ] || continue; n=${d%/}; if [ -e "$n/.git" ]; then echo "G $n"; else echo "D $n"; fi; done',
  ].join("; ");
  const argv = machineKeySshArgv(px, machineKey, REMOTE_PROBE_TIMEOUT_S);
  if (!argv) return { entries: [], error: editor.t("repo.err_no_ssh") };
  const r = await editor.spawnHostProcess("ssh", [...argv, script]);
  if (r.exit_code !== 0) return { entries: [], error: lastErrorLine(r) || editor.t("err.connection_failed") };
  const lines = (r.stdout || "").split(/\r?\n/).filter(Boolean);
  if (lines[0] === "NODIR") return { entries: [], error: editor.t("repo.no_such_dir") };
  return {
    entries: lines.map((l) => ({ name: l.slice(2), git: l.startsWith("G ") })),
    error: "",
  };
}
