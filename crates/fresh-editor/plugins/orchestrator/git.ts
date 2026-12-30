/// <reference path="../lib/fresh.d.ts" />

// Local git: a repository's default branch and canonical root, and listing
// and classifying its linked worktrees.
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
//     used to surface on-disk worktrees on the dock without
//     the user adding them by hand.

import { raw } from "../lib/widgets.ts";
import { lastNonEmptyLine, spawnCollect } from "./shell.ts";
import { type AgentSession, type GitStat, type HeadFallback, type ParsedWorktree, type WorktreeInfo } from "./types.ts";

/// Where a git command runs: by default the editor's own target (the active
/// window's machine and trust); the dock's scans pass the session's own.
export type GitRunner = (command: string, args: string[], cwd: string) => Promise<CommandResult>;

const editor = getEditor();

export function isInternalWorktreePath(path: string): boolean {
  // The `.archived/` graveyard is orchestrator bookkeeping, not a user
  // session.
  //
  // `.sync-workspace` is kept here although nothing creates one any more: it
  // was the worktree the removed session-list-on-a-branch mechanism
  // maintained inside the user's own repository, and anyone who ran a build
  // that had it still has one registered in `git worktree list`. Dropping the
  // filter would turn that leftover into a discovered session row — a stray
  // row appearing out of nowhere on upgrade. It costs one string compare.
  return path.includes(".sync-workspace") || path.includes("/.archived/");
}

// Parse `git status --porcelain=v2 --branch` into a GitStat. Counts any
// non-`#` line as a dirty path (changed/staged/unmerged/untracked).
export function parsePorcelainV2(stdout: string): GitStat {
  const g: GitStat = {};
  let dirty = 0;
  for (const line of (stdout || "").split(/\r?\n/)) {
    if (line.startsWith("# branch.head ")) {
      const b = line.slice("# branch.head ".length).trim();
      if (b && b !== "(detached)") g.branch = b;
    } else if (line.startsWith("# branch.ab ")) {
      const m = line.match(/\+(\d+)\s+-(\d+)/);
      if (m) {
        g.ahead = Number(m[1]);
        g.behind = Number(m[2]);
      }
    } else if (line && !line.startsWith("#")) {
      dirty++;
    }
  }
  g.dirty = dirty;
  return g;
}

// Resolve the *main* repo root a session's worktree belongs to, so
// `git worktree move/remove` runs from a stable directory (never from
// inside the tree being moved/removed). Prefers the canonical
// `projectPath` recorded at create/discovery time, falling back to
// resolving from the worktree itself.
export async function worktreeRepoRoot(s: AgentSession): Promise<string | null> {
  // `projectPath` is the canonical repo root when the session is a
  // worktree of a separate project, and equals `root` otherwise (the
  // host normalises absence → root). Resolve once; if the canonical
  // path is unavailable (non-git, etc.), fall back to `root` so the
  // caller still gets something to dedupe against.
  const r = await resolveCanonicalRepoRoot(s.projectPath);
  if (r) return r;
  if (s.projectPath !== s.root) {
    return await resolveCanonicalRepoRoot(s.root);
  }
  return null;
}

/// Resolve the origin's default branch as `"origin/<name>"` from
/// the locally-cached symbolic-ref. Returns `"HEAD"` when there's
/// no `origin` remote (purely-local repos) or the symbolic ref is
/// missing — the caller treats that as the silent fallback.
///
/// Deliberately does NOT fetch: `refs/remotes/origin/HEAD` is set
/// at clone time and only changes when the remote renames its
/// default branch (rare). A network round-trip per dialog open
/// is too high a cost for that case.
export async function detectDefaultBranch(repoRoot: string): Promise<string> {
  return (await detectDefaultBranchWithFallback(repoRoot)).ref;
}

/// Like `detectDefaultBranch` but also reports why we had to fall back
/// to bare `HEAD`, if we did. The caller uses that to surface a context
/// note in the placeholder ("HEAD  (no origin configured)") so the user
/// isn't confused about why their repo's default isn't being detected.
export async function detectDefaultBranchWithFallback(
  repoRoot: string,
): Promise<{ ref: string; fallback: HeadFallback | null }> {
  const res = await spawnCollect(
    "git",
    ["-C", repoRoot, "symbolic-ref", "refs/remotes/origin/HEAD"],
    repoRoot,
  );
  if (res.code === 0) {
    const trimmed = (res.stdout || "").trim();
    const prefix = "refs/remotes/";
    if (trimmed.startsWith(prefix)) {
      // e.g. "refs/remotes/origin/main" → "origin/main". This is
      // what the new worktree is forked off, so the user sees the
      // exact ref name they'd otherwise have to type by hand.
      return { ref: trimmed.slice(prefix.length), fallback: null };
    }
  }
  // `origin/HEAD` is only set by a clone (or `git remote set-head`), so an
  // `origin` added by hand has none: say that, not "no origin".
  const origin = await spawnCollect(
    "git",
    ["-C", repoRoot, "remote", "get-url", "origin"],
    repoRoot,
  );
  return { ref: "HEAD", fallback: origin.code === 0 ? "origin_head_unset" : "no_origin" };
}

/// Resolve a directory to the *main* worktree's root if it's
/// inside a git working tree. Returns `null` for non-git paths
/// so the caller can pick the no-git path explicitly.
export async function resolveCanonicalRepoRoot(
  cwd: string,
  run: GitRunner = spawnCollect,
): Promise<string | null> {
  const top = await run(
    "git",
    ["rev-parse", "--show-toplevel"],
    cwd,
  );
  if (top.code !== 0) return null;
  const toplevel = (top.stdout || "").trim();
  if (!toplevel) return null;
  // `--git-common-dir` returns the shared `.git` dir even when
  // we're inside a linked worktree. `dirname(...)` gives the
  // main worktree's root, which is what we want as the
  // canonical project identifier.
  const common = await run(
    "git",
    ["rev-parse", "--path-format=absolute", "--git-common-dir"],
    toplevel,
  );
  if (common.code === 0) {
    const parent = editor.pathDirname((common.stdout || "").trim());
    if (parent) return parent;
  }
  return toplevel;
}

/// Is `path` inside a git working tree? Returns `null` on any
/// error so the caller can keep its UI in a "in-flight / unknown"
/// state rather than flipping to a wrong answer.
export async function pathIsInsideGitWorkTree(
  path: string,
): Promise<boolean | null> {
  if (!path) return null;
  const res = await spawnCollect(
    "git",
    ["-C", path, "rev-parse", "--is-inside-work-tree"],
    path,
  );
  if (res.code !== 0) return false; // non-zero = not a repo
  return (res.stdout || "").trim() === "true";
}

/// Why trust keeps git out of the project at `path`, if it does. For what
/// the user just asked for: the editor asks them to trust it too, or says
/// that git needs it.
export async function gitRefusal(path: string): Promise<string | null> {
  const res = await spawnCollect("git", ["-C", path, "rev-parse", "--git-dir"], path);
  // -1: not started at all.
  if (res.code !== -1 || editor.workspaceTrustLevel(path) === "trusted") return null;
  editor.requestWorkspaceTrust("git", path);
  return lastNonEmptyLine(res.stderr) || editor.t("err.not_git_repo");
}

/// Classify `path` as a git worktree. Returns `null` when `path`
/// is not inside any git work tree (the caller then treats it as a
/// plain directory / shared root).
export async function classifyWorktree(path: string): Promise<WorktreeInfo | null> {
  if (!path) return null;
  const top = await spawnCollect("git", ["-C", path, "rev-parse", "--show-toplevel"], path);
  if (top.code !== 0) return null;
  const toplevel = (top.stdout || "").trim();
  if (!toplevel) return null;

  // The per-worktree git dir vs. the shared common dir: they are
  // equal for the main worktree and differ for every linked
  // worktree (`<common>/worktrees/<id>`). That difference is the
  // canonical "is this a linked worktree?" test.
  const [gitDir, commonDir] = await Promise.all([
    spawnCollect("git", ["-C", toplevel, "rev-parse", "--path-format=absolute", "--git-dir"], toplevel),
    spawnCollect(
      "git",
      ["-C", toplevel, "rev-parse", "--path-format=absolute", "--git-common-dir"],
      toplevel,
    ),
  ]);
  const gd = gitDir.code === 0 ? (gitDir.stdout || "").trim() : "";
  const cd = commonDir.code === 0 ? (commonDir.stdout || "").trim() : "";
  const isLinked = gd !== "" && cd !== "" && gd !== cd;
  const mainRoot = cd ? editor.pathDirname(cd) : toplevel;

  const head = await spawnCollect(
    "git",
    ["-C", toplevel, "rev-parse", "--abbrev-ref", "HEAD"],
    toplevel,
  );
  let branch = head.code === 0 ? (head.stdout || "").trim() : "";
  if (branch === "HEAD") branch = ""; // detached

  return { toplevel, mainRoot, isLinked, branch };
}

/// Parse `git worktree list --porcelain` output. Blocks are
/// separated by blank lines; the first block is the main worktree,
/// the rest are linked. Each block has a `worktree <path>` line
/// plus `branch refs/heads/<name>` or `detached`, and a `prunable
/// <reason>` line when the worktree's directory no longer exists.
function parseWorktreePorcelain(stdout: string): ParsedWorktree[] {
  const out: ParsedWorktree[] = [];
  let cur: ParsedWorktree | null = null;
  for (const raw of (stdout || "").split(/\r?\n/)) {
    const line = raw.trimEnd();
    if (line.startsWith("worktree ")) {
      if (cur) out.push(cur);
      cur = { path: line.slice("worktree ".length), branch: "", detached: false, prunable: false };
    } else if (cur && line.startsWith("branch ")) {
      const ref = line.slice("branch ".length);
      cur.branch = ref.replace(/^refs\/heads\//, "");
    } else if (cur && line === "detached") {
      cur.detached = true;
    } else if (cur && (line === "prunable" || line.startsWith("prunable "))) {
      cur.prunable = true;
    } else if (line === "" && cur) {
      out.push(cur);
      cur = null;
    }
  }
  if (cur) out.push(cur);
  return out;
}

/// Enumerate the *linked* worktrees of `repoRoot` (excludes the
/// main worktree, which is the repo's own checkout, and prunable
/// entries, whose directory is already gone). Returns the
/// parsed entries with the main-repo root resolved so callers can
/// tag discovered sessions with the right `projectPath`.
export async function listLinkedWorktrees(
  repoRoot: string,
  run: GitRunner = spawnCollect,
): Promise<{ mainRoot: string; worktrees: ParsedWorktree[] } | null> {
  const res = await run(
    "git",
    ["-C", repoRoot, "worktree", "list", "--porcelain"],
    repoRoot,
  );
  if (res.code !== 0) return null;
  const all = parseWorktreePorcelain(res.stdout || "");
  if (all.length === 0) return null;
  // The first entry is always the main worktree.
  const mainRoot = all[0].path;
  // A prunable entry is a worktree whose directory was deleted without
  // `git worktree remove`. There is nothing on disk to open, so listing it
  // would leave a row that lingers until the user runs `git worktree prune`.
  const worktrees = all.slice(1).filter((wt) => !wt.prunable);
  return { mainRoot, worktrees };
}
