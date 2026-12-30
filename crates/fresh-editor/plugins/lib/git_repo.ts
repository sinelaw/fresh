/// <reference path="./fresh.d.ts" />

/**
 * The single source of truth for "which git repository does this operation
 * belong to, and how do I run git in it".
 *
 * Every git-touching plugin that is keyed to the file/buffer the user is
 * working with MUST resolve through this module instead of computing a cwd of
 * its own. That is what makes it impossible to accidentally run git in the
 * workspace root — which, in a monorepo whose root is not itself a repo,
 * silently fails as "fatal: not a git repository". The opaque `GitRepo`
 * (obtainable only by resolving) forces callers to handle the "not a repo"
 * case explicitly rather than falling through to a bare cwd.
 */

/** A resolved git repository. `root` is a real `rev-parse --show-toplevel`. */
export type GitRepo = { readonly root: string };


/**
 * Candidate directory to *probe* for the active buffer's repo: the active
 * buffer's own directory (so a monorepo sub-project resolves to its own repo),
 * falling back to the editor cwd. This is only a candidate — pass it through
 * `resolveGitRepo`, which confirms it actually is a repo.
 *
 * Only a file buffer's path says where the user is working. A terminal (or
 * other virtual buffer) can have a path too — a terminal's is its scrollback
 * file in the editor's data directory — so those use the editor cwd (#3921).
 */
export function gitCwdCandidate(editor: EditorAPI): string {
  const bufferId = editor.getActiveBufferId();
  const info = bufferId ? editor.getBufferInfo(bufferId) : null;
  if (bufferId && !(info && (info.is_virtual || info.is_terminal))) {
    const bufPath = editor.getBufferPath(bufferId);
    if (bufPath) {
      const dir = editor.pathDirname(bufPath);
      if (dir) return dir;
    }
  }
  return editor.getCwd();
}

/** Resolve the git repo containing `dir`, or null if `dir` is not inside one. */
async function repoAt(editor: EditorAPI, dir: string): Promise<GitLookup> {
  try {
    const r = await editor.runOnTarget(
      "git",
      ["rev-parse", "--show-toplevel"],
      dir,
    );
    const root = r.code === 0 ? r.stdout.trim() : "";
    return {
      repo: root ? { root } : null,
      // -1: git was not started at all. In a project the user doesn't trust
      // that is the refusal of git in its repository.
      refused: r.code === -1 && editor.workspaceTrustLevel(dir) !== "trusted",
    };
  } catch {
    return { repo: null, refused: false };
  }
}

/** What looking for a repo found: `refused` when trust kept git from looking. */
type GitLookup = { repo: GitRepo | null; refused: boolean };

/**
 * Resolve the repo for the current context — the active buffer's directory,
 * falling back to the editor cwd — or `null` when not inside a repo. Use this
 * for buffer-scoped operations (grep, find-file, status bar).
 */
export async function resolveGitRepo(editor: EditorAPI): Promise<GitRepo | null> {
  return (await repoAt(editor, gitCwdCandidate(editor))).repo;
}

/**
 * Resolve the repo that contains a specific file, or `null`. Use this for
 * per-file operations (blame, single-file log, merge-conflict) so the repo is
 * the file's own sub-project regardless of which buffer happens to be active.
 */
export async function resolveGitRepoForPath(
  editor: EditorAPI,
  filePath: string,
): Promise<GitRepo | null> {
  return (await repoAt(editor, editor.pathDirname(filePath) || editor.getCwd())).repo;
}

/**
 * The repo for a git command the user just ran: of the file at `filePath`,
 * else of the current context. Refused for want of trust, the editor asks the
 * user or says that git needs it, so the command only has to stop. Not for
 * git that runs by itself (a gutter, a status bar): that is refused quietly.
 */
export async function gitRepoForCommand(
  editor: EditorAPI,
  filePath: string | null = null,
): Promise<GitLookup> {
  const dir = filePath === null
    ? gitCwdCandidate(editor)
    : editor.pathDirname(filePath) || editor.getCwd();
  const found = await repoAt(editor, dir);
  if (found.refused) editor.requestWorkspaceTrust("git", dir);
  return found;
}

/**
 * Whether trust keeps a git command the user just ran from running, in which
 * case the editor asks as `gitRepoForCommand` does. For a command that opens a
 * prompt: asked first, since the question waits while a prompt is open. In a
 * trusted project it runs nothing.
 */
export async function gitCommandRefused(editor: EditorAPI): Promise<boolean> {
  if (editor.workspaceTrustLevel(gitCwdCandidate(editor)) === "trusted") return false;
  return (await gitRepoForCommand(editor)).refused;
}

/**
 * Run a git command inside a resolved repository. This is the only sanctioned
 * way to spawn git for repo-scoped work: because it takes a `GitRepo` (not a
 * raw string) the command can never run in an unresolved / non-repo directory.
 * `stdoutTo` streams stdout to a file, as `editor.runOnTarget` does.
 */
export function git(
  editor: EditorAPI,
  repo: GitRepo,
  args: string[],
  stdoutTo?: string,
): ProcessHandle<CommandResult> {
  return editor.runOnTarget("git", args, repo.root, stdoutTo);
}

/**
 * User settings that reshape git's patch output, pinned back to the documented
 * default. Written as top-level `-c` overrides rather than per-sub-command
 * flags: `git stash show` mangles `--src-prefix=`/`--dst-prefix=`, and `-c`
 * behaves the same for every sub-command (`diff`, `show`, `stash show`, ...).
 * Plumbing (`diff-files -p` and friends) is no escape hatch: `core.quotePath`
 * and `diff.suppressBlankEmpty` are honoured there too.
 */
const DIFF_FORMAT_CONFIG = [
  // The `a/` / `b/` path prefixes the parsers match on.
  "-c", "diff.noprefix=false",
  "-c", "diff.mnemonicPrefix=false",
  "-c", "diff.srcPrefix=a/",
  "-c", "diff.dstPrefix=b/",
  // Non-ASCII paths otherwise come out quoted and octal-escaped in every
  // header (`diff --git "a/caf\303\251"`), and in `--numstat`/`--stat` rows.
  "-c", "core.quotepath=false",
  // Empty context lines otherwise lose their leading space, so a parser
  // classifying rows by their first byte drops them.
  "-c", "diff.suppressBlankEmpty=false",
  // Paths stay repo-relative, and files outside git's cwd are not omitted.
  "-c", "diff.relative=false",
  // A changed submodule is one `Subproject commit` hunk, not a nested diff
  // whose `diff --git` paths are relative to the submodule.
  "-c", "diff.submodule=short",
];

/**
 * Per-file ceiling on the blob any `git diff` in the editor will expand.
 *
 * `core.bigFileThreshold` is git's own "this blob is not worth treating as
 * text" switch: above it git emits the one-line `Binary files ... differ` in
 * place of a patch, and reports `-`/`-` in `--numstat`. Git's default is 512
 * MiB — a sane ceiling for a batch tool writing to a pipe, and a ruinous one
 * for an editor, where the patch has to be carried across the plugin
 * boundary, parsed into hunks, and laid out as styled rows, all at a cost
 * linear in the patch and all on the editor's own thread.
 *
 * So the threshold *is* the worst-case stall, and it has to be set from what
 * a reader can use rather than from what git can produce. A single untracked
 * 60 MiB file is a 60 MiB patch; on the review watch's timer that is a
 * multi-second freeze every tick with nothing on screen saying why. 1 MiB is
 * already around 25k lines — well past what anyone reads hunk by hunk, and
 * far past any file written by hand.
 *
 * This caps the *rendering*, not the review: the file keeps its row in the
 * file list and its header in the stream, carrying the binary-shaped block
 * git hands back instead of a patch nobody would have read.
 */
export const BIG_FILE_THRESHOLD = "1m";

/**
 * The threshold as a top-level `git` override, for the `git diff` callers that
 * do not go through `diffArgs`.
 *
 * `diffArgs` covers everything that *parses a patch*, but it is not the whole
 * exposure: `--numstat` and `--shortstat` produce almost no output and still
 * make git diff the blob to get there, so an uncapped one stalls just as long
 * for a summary line nobody could have read anyway. Every `git diff` the
 * editor runs takes the cap, whatever it asks git to print.
 *
 * The Rust side runs its own `git diff --numstat` for the file explorer's
 * status tooltip (`app/chrome/file_explorer.rs`) and cannot import this;
 * it pins the same value, and the two must stay in sync.
 */
export const BIG_FILE_ARGS: readonly string[] = [
  "-c", `core.bigFileThreshold=${BIG_FILE_THRESHOLD}`,
];

/**
 * Build the `git` argv for a patch-producing sub-command whose stdout a plugin
 * parses (`diff --git` / `+++ b/` / `@@` headers, `+`/`-`/` ` rows). Every
 * knob neutralised here is one a user may legitimately have set, and any one
 * alone breaks the parse: `diff.external` swaps in a tool's own format,
 * textconv diffs converted text (so hunk line numbers stop addressing the
 * real file), `color.diff=always` wraps every line in escapes, and the
 * config knobs above reshape the headers and rows.
 */
export function diffArgs(subcommand: string[], ...rest: string[]): string[] {
  return [
    // Top-level, so it has to precede the sub-command. `git diff` refreshes
    // the index and writes it back under `.git/index.lock` just as
    // `git status` does, and the review watch runs both on a timer (#3126)
    // — pinning the flag here rather than at one call site keeps the panel
    // from racing the user's own `git` for that lock whichever sub-command
    // the tick reaches for.
    "--no-optional-locks",
    ...DIFF_FORMAT_CONFIG,
    ...BIG_FILE_ARGS,
    ...subcommand,
    "--no-ext-diff",
    "--no-textconv",
    "--no-color",
    ...rest,
  ];
}

/**
 * Route an already-assembled git argv through `diffArgs`, splitting it at its
 * first option so the leading sub-command words (`diff`, `stash show`, ...)
 * stay in front. Lets callers that build the argv dynamically inherit the
 * format pinning instead of each having to repeat the flag list.
 */
export function withDiffArgs(command: string[]): string[] {
  const firstOption = command.findIndex((a) => a.startsWith("-"));
  const cut = firstOption === -1 ? command.length : firstOption;
  return diffArgs(command.slice(0, cut), ...command.slice(cut));
}

/**
 * Absolute path for a repo-relative path (e.g. a line of `git ls-files` or
 * `git grep` output). In a monorepo the workspace root differs from the repo
 * root, so a repo-relative path must be joined onto the repo root to open.
 */
export function toAbsInRepo(
  editor: EditorAPI,
  repo: GitRepo,
  relPath: string,
): string {
  return editor.pathJoin(repo.root, relPath);
}

/**
 * Repo-relative form of an absolute path inside `repo` — for object refs like
 * `git show :0:<path>` / `<rev>:<path>` that must be rooted at the repo. Falls
 * back to the input unchanged if it isn't under the repo root.
 */
export function repoRelativePath(repo: GitRepo, absPath: string): string {
  if (absPath === repo.root) return "";
  const prefix = repo.root.endsWith("/") ? repo.root : repo.root + "/";
  return absPath.startsWith(prefix) ? absPath.slice(prefix.length) : absPath;
}

/**
 * Directories below `dir` that are git repos (hold a `.git` entry), down to
 * `maxDepth` levels (1 = direct children; omitted, the editor's own monorepo
 * depth). Found repos are not descended into (submodules are
 * git's concern, not rediscovered here); hidden directories and `node_modules`
 * are skipped.
 *
 * This is the single implementation of monorepo sub-repo discovery: the scan
 * runs in the host, off the plugin thread, and is the same one the editor's
 * git index watching uses, so the two always agree on which repos exist. Do
 * not reimplement it here with `readDir`/`fileExists` — a synchronous walk of
 * a large or slow tree held the plugin thread for seconds and froze the
 * editor's mouse clicks behind it (#3922).
 */
export function discoverSubRepos(
  editor: EditorAPI,
  dir: string,
  maxDepth?: number,
): Promise<string[]> {
  return editor.discoverSubRepos(dir, maxDepth);
}
