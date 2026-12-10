/// <reference path="./lib/fresh.d.ts" />

import {
  hintBar,
  list,
  parseHintString,
  WidgetPanel,
} from "./lib/index.ts";
import {
  button,
  col,
  divider,
  endRow,
  FloatingWidgetPanel,
  label,
  spacer,
  text,
} from "./lib/widgets.ts";

/**
 * Fresh Package Manager Plugin
 *
 * A decentralized, git-based package manager for Fresh plugins and themes.
 * Inspired by Emacs straight.el and Neovim lazy.nvim.
 *
 * Features:
 * - Install plugins/themes from any git repository
 * - Update packages via git pull
 * - Optional curated registry (also a git repo)
 * - Version pinning with tags, branches, or commits
 * - Lockfile for reproducibility
 *
 * TODO: Plugin UI Component Library
 * ---------------------------------
 * The UI code in this plugin manually constructs buttons, lists, split views,
 * and focus management using raw text property entries. This is verbose and
 * error-prone. We need a shared UI component library that plugins can use to
 * build interfaces in virtual buffers:
 *
 * - Buttons, lists, scroll bars, tabs, split views, text inputs, etc.
 * - Automatic keyboard navigation and focus management
 * - Theme-aware styling
 *
 * The editor's settings UI already implements similar components - these could
 * be unified into a shared framework. See PLUGIN_MARKETPLACE_DESIGN.md for details.
 */

import { Finder } from "./lib/finder.ts";

const editor = getEditor();

// The package manager operates entirely on editor-owned state — installed
// packages under the config dir and download scratch under the temp dir — which
// live on the local editor host regardless of the active window's authority
// (e.g. an SSH session). Route every filesystem call through `localPath(...)`
// so installs/uninstalls always hit the host, never a remote backend.
const fsLocal = {
  readFile: (p: string) => editor.readFile(editor.localPath(p)),
  writeFile: (p: string, content: string) =>
    editor.writeFile(editor.localPath(p), content),
  readDir: (p: string) => editor.readDir(editor.localPath(p)),
  fileExists: (p: string) => editor.fileExists(editor.localPath(p)),
  createDir: (p: string) => editor.createDir(editor.localPath(p)),
};

// Staging directories, and the package identities that replaced paths.
//
// The package manager used to build its own temp paths and hand them to
// `removePath` / `renamePath` / `copyPath`. Those took any path at all, and
// `removePath`'s fence checked only its top-level argument — a symlink inside
// the tree walked its recursive delete back out. None of them exist any more.
// What is left names things instead: the editor issues a staging token and
// knows which directory it stands for, and a package is a kind and a name.

/** A staging directory the editor owns, with the token that names it. */
interface Scratch {
  token: string;
  dir: string;
}

/** The four package kinds, as `installScratch` and `uninstallPackage` name them. */
type PackageKind = "plugin" | "theme" | "language" | "bundle";

function newScratch(label: string): Scratch | null {
  return resolveScratch(editor.scratchCreate(label));
}

/**
 * A staging directory holding a copy of a local directory — how an install
 * from a path on disk gets its source.
 *
 * One call rather than create-then-copy: a copy that failed part-way used to
 * leave a half-filled staging directory alive that this code had to remember
 * to discard. Now there is either a complete one or nothing.
 */
function scratchFromDirectory(from: string): Scratch | null {
  return resolveScratch(editor.scratchFromDirectory(from));
}

function resolveScratch(token: string | null): Scratch | null {
  if (!token) return null;
  const dir = editor.scratchPath(token);
  if (!dir) return null;
  return { token, dir };
}

/**
 * Drop staging directories. Safe on a null, safe twice, and safe after an
 * install spent the token — the editor answers an unknown token by removing
 * nothing, so a cleanup path cannot take the install with it.
 */
function discardScratch(...all: (Scratch | null)[]): void {
  for (const s of all) {
    if (s) editor.scratchDiscard(s.token);
  }
}

/**
 * The directory name a package occupies, which is also how the editor is
 * asked to install or uninstall it.
 *
 * It has to be a single path component, because that is all the editor will
 * resolve — so a separator becomes a dash rather than quietly nesting (or
 * escaping) the packages directory, and a leading dot goes because those are
 * reserved for the packages directory's own bookkeeping.
 *
 * Nothing else is touched. An earlier version replaced everything outside
 * `[A-Za-z0-9_.-]`, which renamed packages that were already installed: a
 * package whose manifest called it "Git Log" lived at `Git Log`, and
 * upgrading it would have installed a second copy at `Git-Log` while the
 * first stayed loaded and listed.
 */
function packageDirName(name: string): string {
  return name.replace(/[/\\]/g, "-").replace(/^\.+/, "");
}

/** Which kind a manifest declares, defaulting the way the installers do. */
function packageKind(type: string | undefined): PackageKind {
  return type === "theme" || type === "language" || type === "bundle"
    ? type
    : "plugin";
}

// =============================================================================
// Configuration
// =============================================================================

const CONFIG_DIR = editor.getConfigDir();
const PACKAGES_DIR = editor.pathJoin(CONFIG_DIR, "plugins", "packages");
const THEMES_PACKAGES_DIR = editor.pathJoin(CONFIG_DIR, "themes", "packages");
const LANGUAGES_PACKAGES_DIR = editor.pathJoin(CONFIG_DIR, "languages", "packages");
const BUNDLES_PACKAGES_DIR = editor.pathJoin(CONFIG_DIR, "bundles", "packages");
const INDEX_DIR = editor.pathJoin(PACKAGES_DIR, ".index");
const CACHE_DIR = editor.pathJoin(PACKAGES_DIR, ".cache");
const LOCKFILE_PATH = editor.pathJoin(CONFIG_DIR, "fresh.lock");

// Default registry source
const DEFAULT_REGISTRY = "https://github.com/sinelaw/fresh-plugins-registry";

// =============================================================================
// Types
// =============================================================================

// TODO: Generate PackageManifest from the JSON schema (or vice versa) to ensure
// pkg.ts types stay in sync with package.schema.json. Consider using json-schema-to-typescript
// or ts-json-schema-generator to automate this.
// Related files:
//   - docs/internal/package-index-template/schemas/package.schema.json
//   - crates/fresh-editor/plugins/schemas/package.schema.json

// Bundle language definition (used in fresh.languages[])
interface BundleLanguage {
  /** Language identifier (e.g., 'elixir', 'heex') */
  id: string;
  /** Grammar configuration */
  grammar?: {
    file: string;
    extensions?: string[];
    filenames?: string[];
    firstLine?: string;
  };
  /** Language configuration */
  language?: {
    commentPrefix?: string;
    blockCommentStart?: string;
    blockCommentEnd?: string;
    useTabs?: boolean;
    tabSize?: number;
    autoIndent?: boolean;
    showWhitespaceTabs?: boolean;
    formatter?: {
      command: string;
      args?: string[];
    };
    /** Edit rules for Enter / Tab / Shift+Tab (the language's `edit_rules`) */
    editRules?: EditRule[];
  };
  /** LSP server configuration */
  lsp?: {
    command: string;
    args?: string[];
    autoStart?: boolean;
    initializationOptions?: Record<string, unknown>;
    processLimits?: ProcessLimitsPackConfig;
  };
}

// Bundle plugin definition (used in fresh.plugins[])
interface BundlePlugin {
  /** Plugin entry point file relative to package */
  entry: string;
}

// Bundle theme definition (used in fresh.themes[])
interface BundleTheme {
  /** Theme JSON file path relative to package */
  file: string;
  /** Display name for the theme */
  name: string;
  /** Theme variant (dark or light) */
  variant?: "dark" | "light";
}

interface PackageManifest {
  name: string;
  version: string;
  description: string;
  type: "plugin" | "theme" | "theme-pack" | "language" | "bundle";
  author?: string;
  license?: string;
  repository?: string;
  fresh?: {
    min_version?: string;
    min_api_version?: number;
    entry?: string;
    /** Alias for `entry`. */
    main?: string;
    themes?: Array<{
      file: string;
      name: string;
      variant?: "dark" | "light";
    }>;
    config_schema?: Record<string, unknown>;

    // Language pack fields
    grammar?: {
      /** Path to grammar file relative to package */
      file: string;
      /** File extensions (e.g., ["rs", "rust"]) */
      extensions?: string[];
      /** Exact file names or path globs (e.g., ["nginx.conf"]) */
      filenames?: string[];
      /** Shebang pattern for detection */
      firstLine?: string;
    };
    language?: {
      commentPrefix?: string;
      blockCommentStart?: string;
      blockCommentEnd?: string;
      useTabs?: boolean;
      tabSize?: number;
      autoIndent?: boolean;
      showWhitespaceTabs?: boolean;
      formatter?: {
        command: string;
        args?: string[];
      };
      /** Edit rules for Enter / Tab / Shift+Tab (the language's `edit_rules`) */
      editRules?: EditRule[];
    };
    lsp?: {
      command: string;
      args?: string[];
      autoStart?: boolean;
      initializationOptions?: Record<string, unknown>;
      processLimits?: ProcessLimitsPackConfig;
    };

    // Bundle fields
    /** Languages included in this bundle */
    languages?: BundleLanguage[];
    /** Plugins included in this bundle */
    plugins?: BundlePlugin[];
  };
  keywords?: string[];
}

interface RegistryEntry {
  description: string;
  repository: string;
  author?: string;
  license?: string;
  keywords?: string[];
  stars?: number;
  downloads?: number;
  latest_version?: string;
  fresh_min_version?: string;
  variants?: string[];
  /** The registry source this entry was read from (set by `loadRegistry`). */
  registry_source?: string;
}

interface RegistryData {
  schema_version: number;
  updated: string;
  packages: Record<string, RegistryEntry>;
}

interface InstalledPackage {
  name: string;
  path: string;
  type: "plugin" | "theme" | "language" | "bundle";
  source: string;
  version: string;
  commit?: string;
  manifest?: PackageManifest;
  /** Original local path if installed from a local directory */
  localSource?: string;
  /**
   * URL or path this package was installed from, as recorded in
   * `.fresh-source.json`. This is what an update re-fetches: unlike
   * `source` (a git remote, which monorepo-subpath and local-directory
   * installs don't have) it is written by every install path.
   */
  installedFrom?: string;
  /** The branch, tag or commit it was installed from, when one was named. */
  installedRef?: string;
}

interface LockfileEntry {
  source: string;
  commit: string;
  version: string;
  integrity?: string;
}

interface Lockfile {
  lockfile_version: number;
  generated: string;
  packages: Record<string, LockfileEntry>;
}

// =============================================================================
// Types for URL parsing
// =============================================================================

interface ParsedPackageUrl {
  /** The base git repository URL or local path (without fragment) */
  repoUrl: string;
  /** Optional path within the repository/directory (from fragment) */
  subpath: string | null;
  /** Extracted package name */
  name: string;
  /** Whether this is a local file path (not a remote URL) */
  isLocal: boolean;
  /**
   * Whether the URL points directly to a single downloadable file (e.g. a
   * theme JSON) rather than to a git repository. When true, the URL should
   * be fetched over HTTP instead of cloned with git.
   */
  isDirectFile: boolean;
}

// =============================================================================
// Utility Functions
// =============================================================================

/**
 * Ensure a directory exists (cross-platform)
 */
function ensureDir(path: string): boolean {
  return fsLocal.createDir(path);
}

/**
 * Hash a string (simple djb2 hash for source identification)
 */
function hashString(str: string): string {
  let hash = 5381;
  for (let i = 0; i < str.length; i++) {
    hash = ((hash << 5) + hash) + str.charCodeAt(i);
  }
  return Math.abs(hash).toString(16).slice(0, 8);
}

/**
 * Run a git command without prompting for credentials.
 * Uses git config options to prevent interactive prompts (cross-platform).
 */
async function gitCommand(args: string[]): Promise<CommandResult> {
  // Use git config options to disable credential prompts (works on Windows and Unix)
  // -c credential.helper= disables credential helper
  // -c core.askPass= disables askpass program
  const gitArgs = [
    "-c", "credential.helper=",
    "-c", "core.askPass=",
    ...args
  ];
  const result = await editor.runOnTarget("git", gitArgs);
  return result;
}

/**
 * Turn a failed git invocation's stderr into one line worth showing.
 *
 * Prefers git's first `fatal:` / `error:` line over the first line of
 * output: git opens with progress noise ("Cloning into '/tmp/...'...")
 * and trails off into advice ("...and the repository exists."), and
 * this text is what the package browser shows the user when an install
 * or update fails.
 */
function gitErrorMessage(stderr: string, fallback: string): string {
  if (stderr.includes("Could not resolve host")) return "Network error";
  // GitHub answers a clone of a repository that does not exist (or that the
  // user cannot see) by asking for credentials, which git — with prompts
  // disabled — reports as "could not read Username". That reads like an
  // authentication bug; what the user needs to hear is that the URL is wrong
  // or the repository is private.
  if (
    stderr.includes("not found") || stderr.includes("404") ||
    stderr.includes("could not read Username") ||
    stderr.includes("terminal prompts disabled")
  ) {
    return "Repository not found (check the URL; private repositories are not supported)";
  }
  if (stderr.includes("Authentication") || stderr.includes("403")) {
    return "Access denied (repository may be private)";
  }
  const lines = stderr.split("\n").map((l) => l.trim()).filter((l) => l.length > 0);
  for (const line of lines) {
    const match = line.match(/^(?:fatal|error):\s*(.+)$/);
    if (match) return match[1];
  }
  return lines[0] || fallback;
}

/**
 * Whether `str` is a hosting URL typed without its scheme, such as
 * `github.com/user/repo` — something people paste all the time, and which
 * used to be treated as a relative path and fail with "Local path not
 * found". The first component has to look like a host name (it contains a
 * dot), and no local directory may exist by that name, so a project folder
 * that happens to be called `my.plugin/` still installs as a path.
 */
function looksLikeSchemelessRemote(str: string): boolean {
  if (/^[a-zA-Z][a-zA-Z0-9+.-]*:\/\//.test(str)) return false;
  const match = str.match(/^([A-Za-z0-9-]+(?:\.[A-Za-z0-9-]+)+)\/[^\s]+$/);
  if (!match) return false;
  const host = match[1];
  if (fsLocal.fileExists(resolveLocalPath(host))) return false;
  return true;
}

/**
 * Turn a local path as the user typed it into an absolute one: `~/` is the
 * home directory, and a relative path is relative to the editor's working
 * directory. `.` and `..` components are folded here rather than left to
 * the filesystem, because a path that still has a leading `..` in it did
 * not resolve consistently (a `../pkg` install reported "no package.json"
 * for a directory that has one).
 */
function resolveLocalPath(path: string): string {
  let p = path;
  if (p === "~" || p.startsWith("~/")) {
    const home = editor.getEnv("HOME") || editor.getEnv("USERPROFILE") || "";
    p = p === "~" ? home : editor.pathJoin(home, p.slice(2));
  }
  if (!editor.pathIsAbsolute(p)) {
    p = editor.pathJoin(editor.getCwd(), p);
  }
  return normalizePathComponents(p);
}

/** Fold `.` and `..` components out of an absolute path. */
function normalizePathComponents(path: string): string {
  const sep = path.includes("\\") && !path.includes("/") ? "\\" : "/";
  // A UNC path (`\\server\share\pkg`) keeps both leading separators.
  const unc = /^[\\/]{2}[^\\/]/.test(path) ? sep : "";
  const parts = path.slice(unc.length).split(/[\\/]+/);
  // A leading "" (POSIX root) or "C:" (Windows drive) is kept as the root.
  const root = unc + (parts.length > 0 ? parts[0] : "");
  const out: string[] = [];
  for (const part of parts.slice(1)) {
    if (part === "" || part === ".") continue;
    if (part === "..") {
      out.pop();
      continue;
    }
    out.push(part);
  }
  return root + sep + out.join(sep);
}

/**
 * Check if a string is a local file path (not a URL).
 */
function isLocalPath(str: string): boolean {
  // Absolute paths start with /
  if (str.startsWith("/")) return true;
  // Windows absolute paths (C:\, D:\, etc.)
  if (/^[A-Za-z]:[\\\/]/.test(str)) return true;
  // Relative paths starting with . or ..
  if (str.startsWith("./") || str.startsWith("../")) return true;
  // Home directory expansion
  if (str.startsWith("~/")) return true;
  // A scheme-less hosting URL (`github.com/user/repo`) is a remote, unless
  // there really is a local directory by that name.
  if (looksLikeSchemelessRemote(str)) return false;
  // Not a URL scheme (http://, https://, git://, ssh://, file://)
  if (!/^[a-zA-Z][a-zA-Z0-9+.-]*:\/\//.test(str)) {
    // If it doesn't look like a URL and doesn't contain @, it's probably a path
    // (git@github.com:user/repo is a git URL)
    if (!str.includes("@") || str.startsWith("/")) {
      return true;
    }
  }
  return false;
}

/**
 * File extensions that indicate a URL points to a single downloadable file
 * (e.g. a Fresh theme JSON) rather than to a git repository.
 */
const DIRECT_FILE_EXTENSIONS = /\.(jsonc?|JSONC?)$/;

/**
 * Check if a URL points directly to a single downloadable file rather than
 * to a git repository. Examples:
 * - `https://github.com/user-attachments/files/123/synthwave-84.json` → true
 * - `https://github.com/user/repo` → false
 */
function isDirectFileUrl(url: string): boolean {
  // Strip query string for extension check
  const pathOnly = url.split("?")[0];
  return DIRECT_FILE_EXTENSIONS.test(pathOnly);
}

/**
 * Parse a package URL that may contain a subpath fragment.
 *
 * Supported formats:
 * - `https://github.com/user/repo` - standard repo
 * - `https://github.com/user/repo#path/to/plugin` - monorepo with subpath
 * - `https://github.com/user/repo.git#packages/my-plugin` - with .git suffix
 * - `/path/to/local/repo#subdir` - local path with subpath
 * - `/path/to/local/package` - direct local package path
 *
 * GitHub folder links (`.../tree/<ref>/<path>`) are turned into the
 * `#subpath` form by `resolveSource` before they get here.
 * - `https://example.com/path/to/theme.json` - direct file (downloaded over HTTP)
 *
 * The fragment (after #) specifies a subdirectory within the repo.
 */
function parsePackageUrl(url: string): ParsedPackageUrl {
  // Split on # to get subpath
  const hashIndex = url.indexOf("#");
  let repoUrl: string;
  let subpath: string | null = null;

  if (hashIndex !== -1) {
    repoUrl = url.slice(0, hashIndex);
    subpath = url.slice(hashIndex + 1);
    // Clean up subpath - remove leading/trailing slashes
    subpath = subpath.replace(/^\/+|\/+$/g, "");
    if (subpath === "") {
      subpath = null;
    }
  } else {
    repoUrl = url;
  }

  // `github.com/user/repo` means `https://github.com/user/repo`.
  if (looksLikeSchemelessRemote(repoUrl)) {
    repoUrl = `https://${repoUrl}`;
  }

  // Determine if this is a local path
  const isLocal = isLocalPath(repoUrl);

  // A remote URL ending in a recognized file extension (and without a
  // subpath fragment) is treated as a direct file download, not a git repo.
  const isDirectFile = !isLocal && !subpath && isDirectFileUrl(repoUrl);

  // Extract package name
  let name: string;
  if (subpath) {
    // For monorepo/directory, use the last component of the subpath
    const parts = subpath.split("/");
    name = parts[parts.length - 1].replace(/^fresh-/, "");
  } else if (isDirectFile) {
    // For direct file downloads, use the filename without the extension
    const pathOnly = repoUrl.split("?")[0];
    const match = pathOnly.match(/\/([^\/]+?)\.(jsonc?|JSONC?)$/);
    name = match ? match[1].replace(/^fresh-/, "") : "unknown";
  } else {
    // For regular repo/path, use the last component
    const match = repoUrl.match(/\/([^\/]+?)(\.git)?$/);
    name = match ? match[1].replace(/^fresh-/, "") : "unknown";
  }

  return { repoUrl, subpath, name, isLocal, isDirectFile };
}

/**
 * A GitHub folder link, `https://github.com/<owner>/<repo>/tree/<ref>/<path>`,
 * as copied from the browser. The ref and the path are not separable by
 * looking at the link (a branch can be named `release/1.0`), so this only
 * splits off the repository; `resolveGithubTreeUrl` asks the repository which
 * leading part of `rest` is a ref.
 */
interface GithubTreeUrl {
  /** `https://github.com/<owner>/<repo>` */
  repoUrl: string;
  /** Everything after `/tree/`, without query, fragment or trailing slash. */
  rest: string;
}

function githubTreeUrl(url: string): GithubTreeUrl | null {
  const m = url.trim().match(
    /^(?:https?:\/\/)?(?:www\.)?github\.com\/([^\/?#]+)\/([^\/?#]+?)(?:\.git)?\/tree\/([^?#]+?)\/*(?:[?#].*)?$/,
  );
  if (!m) return null;
  return { repoUrl: `https://github.com/${m[1]}/${m[2]}`, rest: m[3] };
}

/** An install source with the git ref it is pinned to, if any. */
interface ResolvedSource {
  /** What `parsePackageUrl` understands: `repo`, `repo#subpath`, a path. */
  url: string;
  /** A branch, tag or commit to check out instead of the default branch. */
  ref?: string;
}

/**
 * Turn a GitHub folder link into the `repo#subpath` form plus the ref it
 * names, by matching the start of the link's path against the repository's
 * actual branches and tags (`git ls-remote`). Other sources pass through.
 * Answers `null`, having reported why, when the link names no ref.
 */
async function resolveSource(url: string, ref?: string): Promise<ResolvedSource | null> {
  const tree = githubTreeUrl(url);
  if (!tree) return { url, ref };

  editor.setStatus(`Looking up ${tree.repoUrl}...`);
  const listed = await gitCommand(["ls-remote", "--heads", "--tags", tree.repoUrl]);
  if (listed.code !== 0) {
    packageFailure(`Could not read ${tree.repoUrl}: ${gitErrorMessage(listed.stderr, "git ls-remote failed")}`);
    return null;
  }
  const refs = new Set<string>();
  for (const line of listed.stdout.split("\n")) {
    const name = line.split("\t")[1]?.trim();
    if (!name) continue;
    const m = name.match(/^refs\/(?:heads|tags)\/(.+?)(?:\^\{\})?$/);
    if (m) refs.add(m[1]);
  }

  const parts = tree.rest.split("/").filter(p => p !== "");
  const matches: { ref: string; subpath: string }[] = [];
  for (let i = 1; i <= parts.length; i++) {
    const candidate = parts.slice(0, i).join("/");
    if (refs.has(candidate)) matches.push({ ref: candidate, subpath: parts.slice(i).join("/") });
  }
  // A commit link (GitHub's permalinks) names the commit itself.
  if (matches.length === 0 && /^[0-9a-f]{40}$/.test(parts[0] ?? "")) {
    matches.push({ ref: parts[0], subpath: parts.slice(1).join("/") });
  }
  if (matches.length !== 1) {
    packageFailure(matches.length === 0
      ? `${tree.repoUrl} has no branch or tag matching the start of "${tree.rest}"`
      : `"${tree.rest}" is ambiguous in ${tree.repoUrl}: it could start with ` +
        matches.map(m => `"${m.ref}"`).join(" or ") +
        `. Use ${tree.repoUrl}#<folder> instead.`);
    return null;
  }
  const { ref: treeRef, subpath } = matches[0];
  return { url: subpath ? `${tree.repoUrl}#${subpath}` : tree.repoUrl, ref: treeRef };
}

/**
 * Check out `ref` (a branch, tag or commit) in a fresh clone. Fetches just
 * that ref, so it works on the shallow clone the installers make.
 */
async function checkoutRef(cloneDir: string, ref: string): Promise<string | null> {
  const fetched = await gitCommand(["-C", cloneDir, "fetch", "--depth", "1", "origin", ref]);
  if (fetched.code !== 0) {
    return `Could not fetch ${ref}: ${gitErrorMessage(fetched.stderr, "git fetch failed")}`;
  }
  const checkedOut = await gitCommand(["-C", cloneDir, "checkout", "--detach", "FETCH_HEAD"]);
  if (checkedOut.code !== 0) {
    return `Could not check out ${ref}: ${gitErrorMessage(checkedOut.stderr, "git checkout failed")}`;
  }
  return null;
}

/**
 * Extract package name from git URL (legacy helper)
 */
function extractPackageName(url: string): string {
  return parsePackageUrl(url).name;
}

/**
 * Get registry sources from config
 */
function getRegistrySources(): string[] {
  const config = editor.getConfig() as Record<string, unknown>;
  const packages = config?.packages as Record<string, unknown> | undefined;
  const sources = packages?.sources as string[] | undefined;
  return sources && sources.length > 0 ? sources : [DEFAULT_REGISTRY];
}

/**
 * Read and parse a JSON file
 */
function readJsonFile<T>(path: string): T | null {
  try {
    const content = fsLocal.readFile(path);
    if (content) {
      return JSON.parse(content) as T;
    }
  } catch (e) {
    editor.debug(`[pkg] Failed to read JSON file ${path}: ${e}`);
  }
  return null;
}

/**
 * Write a JSON file
 */
async function writeJsonFile(path: string, data: unknown): Promise<boolean> {
  try {
    const content = JSON.stringify(data, null, 2);
    // Replaces: every caller here writes an editor-owned JSON file that
    // is meant to be authoritative — a staged manifest, a registry cache,
    // the lockfile — rather than creating one that must not exist yet.
    return editor.replaceFile(editor.localPath(path), content);
  } catch (e) {
    editor.debug(`[pkg] Failed to write JSON file ${path}: ${e}`);
    return false;
  }
}

// =============================================================================
// Registry Operations
// =============================================================================

/**
 * Sync registry sources
 */
async function syncRegistry(): Promise<void> {
  editor.setStatus("Syncing package registry...");

  ensureDir(INDEX_DIR);

  const sources = getRegistrySources();
  let synced = 0;
  const errors: string[] = [];

  for (const source of sources) {
    const indexPath = editor.pathJoin(INDEX_DIR, hashString(source));

    if (fsLocal.fileExists(indexPath)) {
      // Update existing
      editor.setStatus(`Updating registry: ${source}...`);
      const result = await gitCommand(["-C", `${indexPath}`, "pull", "--ff-only"]);
      if (result.code === 0) {
        synced++;
      } else {
        const errorMsg = gitErrorMessage(result.stderr, "Unknown error");
        errors.push(`${source}: ${errorMsg}`);
        editor.warn(`[pkg] Failed to update registry ${source}: ${result.stderr}`);
      }
    } else {
      // Clone new
      editor.setStatus(`Cloning registry: ${source}...`);
      const result = await gitCommand(["clone", "--depth", "1", `${source}`, `${indexPath}`]);
      if (result.code === 0) {
        synced++;
      } else {
        const errorMsg = gitErrorMessage(result.stderr, "Unknown error");
        errors.push(`${source}: ${errorMsg}`);
        editor.warn(`[pkg] Failed to clone registry ${source}: ${result.stderr}`);
      }
    }
  }

  // Cache registry data locally for faster startup next time
  if (synced > 0) {
    await cacheRegistry();
  }

  if (errors.length > 0) {
    editor.setStatus(`Registry: ${synced}/${sources.length} synced. Errors: ${errors.join("; ")}`);
  } else {
    editor.setStatus(`Registry synced (${synced}/${sources.length} sources)`);
  }
}

/**
 * Load merged registry data from git index or cache
 */
function loadRegistry(type: "plugins" | "themes" | "languages"): RegistryData {
  editor.debug(`[pkg] loadRegistry called for ${type}`);
  const sources = getRegistrySources();
  editor.debug(`[pkg] sources: ${JSON.stringify(sources)}`);
  const merged: RegistryData = {
    schema_version: 1,
    updated: new Date().toISOString(),
    packages: {}
  };

  for (const source of sources) {
    // Try git index first
    const indexPath = editor.pathJoin(INDEX_DIR, hashString(source), `${type}.json`);
    editor.debug(`[pkg] checking index path: ${indexPath}`);
    let data = readJsonFile<RegistryData>(indexPath);

    // Fall back to cache if index not available
    if (!data?.packages) {
      const cachePath = editor.pathJoin(CACHE_DIR, `${hashString(source)}_${type}.json`);
      data = readJsonFile<RegistryData>(cachePath);
      if (data?.packages) {
        editor.debug(`[pkg] using cached data for ${type}`);
      }
    }

    editor.debug(`[pkg] data loaded: ${data ? 'yes' : 'no'}, packages: ${data?.packages ? Object.keys(data.packages).length : 0}`);
    if (data?.packages) {
      // Earlier sources win. The official registry is listed first by
      // default, so a second registry cannot shadow one of its packages by
      // reusing the name — which used to make an installed official package
      // show an "update" pointing at somebody else's repository.
      for (const [name, entry] of Object.entries(data.packages)) {
        if (!(name in merged.packages)) {
          merged.packages[name] = { ...entry, registry_source: source };
        }
      }
    }
  }

  editor.debug(`[pkg] total merged packages: ${Object.keys(merged.packages).length}`);
  return merged;
}

/**
 * Cache registry data locally for offline/fast access
 */
async function cacheRegistry(): Promise<void> {
  ensureDir(CACHE_DIR);
  const sources = getRegistrySources();

  for (const source of sources) {
    const sourceHash = hashString(source);
    for (const type of ["plugins", "themes", "languages"] as const) {
      const indexPath = editor.pathJoin(INDEX_DIR, sourceHash, `${type}.json`);
      const cachePath = editor.pathJoin(CACHE_DIR, `${sourceHash}_${type}.json`);

      const data = readJsonFile<RegistryData>(indexPath);
      if (data?.packages && Object.keys(data.packages).length > 0) {
        await writeJsonFile(cachePath, data);
      }
    }
  }
}

/**
 * Check if registry data is available (from index or cache)
 */
function isRegistrySynced(): boolean {
  const sources = getRegistrySources();
  for (const source of sources) {
    // Check git index
    const indexPath = editor.pathJoin(INDEX_DIR, hashString(source));
    if (fsLocal.fileExists(indexPath)) {
      return true;
    }
    // Check cache
    const cachePath = editor.pathJoin(CACHE_DIR, `${hashString(source)}_plugins.json`);
    if (fsLocal.fileExists(cachePath)) {
      return true;
    }
  }
  return false;
}

// =============================================================================
// Package Operations
// =============================================================================

/**
 * Get list of installed packages
 */
function getInstalledPackages(type: "plugin" | "theme" | "language" | "bundle"): InstalledPackage[] {
  const packagesDir = type === "plugin" ? PACKAGES_DIR
                    : type === "theme" ? THEMES_PACKAGES_DIR
                    : type === "bundle" ? BUNDLES_PACKAGES_DIR
                    : LANGUAGES_PACKAGES_DIR;
  const packages: InstalledPackage[] = [];

  if (!fsLocal.fileExists(packagesDir)) {
    return packages;
  }

  try {
    const entries = fsLocal.readDir(packagesDir);
    for (const entry of entries) {
      if (entry.is_dir && !entry.name.startsWith(".")) {
        const pkgPath = editor.pathJoin(packagesDir, entry.name);
        const manifestPath = editor.pathJoin(pkgPath, "package.json");
        const manifest = readJsonFile<PackageManifest>(manifestPath);

        // Try to get git remote
        const gitConfigPath = editor.pathJoin(pkgPath, ".git", "config");
        let source = "";
        let localSource: string | undefined;
        if (fsLocal.fileExists(gitConfigPath)) {
          const gitConfig = fsLocal.readFile(gitConfigPath);
          if (gitConfig) {
            const match = gitConfig.match(/url\s*=\s*(.+)/);
            if (match) {
              source = match[1].trim();
            }
          }
        }

        // Every install path writes .fresh-source.json; read it whatever
        // the git remote said, because the marker is the only record a
        // monorepo-subpath or local-directory install leaves behind (they
        // are copies, so they have no .git at all).
        const freshSourcePath = editor.pathJoin(pkgPath, ".fresh-source.json");
        const freshSource = readJsonFile<{
          local_path?: string;
          original_url?: string;
          url?: string;
          repository?: string;
          subpath?: string;
          installed_from?: string;
          ref?: string;
        }>(freshSourcePath);
        if (freshSource?.local_path) {
          localSource = freshSource.local_path;
        }
        const installedFrom = freshSource?.installed_from
          || freshSource?.original_url
          || freshSource?.url
          || freshSource?.local_path
          || undefined;
        if (!source && installedFrom) {
          source = installedFrom;
        }

        packages.push({
          // The manifest names the package; the directory is only
          // where it happens to live. They match for anything the
          // installer put there, but the manifest is what a registry
          // entry would be keyed by, so prefer it.
          name: manifest?.name || entry.name,
          path: pkgPath,
          type,
          source,
          version: manifest?.version || "unknown",
          manifest: manifest ?? undefined,
          localSource,
          installedFrom,
          installedRef: freshSource?.ref,
        });
      }
    }
  } catch (e) {
    editor.debug(`[pkg] Failed to list packages: ${e}`);
  }

  return packages;
}

/**
 * Every installed package, of every kind.
 *
 * The manager's commands used to look at plugins and themes only, so a
 * language pack or bundle — which `Package: Install from URL` installs
 * just as readily — was listed in the browser but invisible to Update,
 * Remove, Update All and the lockfile.
 */
function getAllInstalledPackages(): InstalledPackage[] {
  return [
    ...getInstalledPackages("plugin"),
    ...getInstalledPackages("theme"),
    ...getInstalledPackages("language"),
    ...getInstalledPackages("bundle"),
  ];
}

/**
 * Validation result for a package
 */
interface ValidationResult {
  valid: boolean;
  error?: string;
  manifest?: PackageManifest;
  entryPath?: string;
}

/**
 * Validate a package directory has correct structure
 *
 * Checks:
 * 1. package.json exists
 * 2. package.json has required fields (name, type)
 * 3. Entry file exists (for plugins)
 */
function validatePackage(packageDir: string, packageName: string): ValidationResult {
  const manifestPath = editor.pathJoin(packageDir, "package.json");

  // Check package.json exists
  if (!fsLocal.fileExists(manifestPath)) {
    // Not the path: for a remote install it is a staging directory that is
    // gone by the time anyone reads this.
    return {
      valid: false,
      error: "No package.json at the top of the package"
    };
  }

  // Read and validate manifest
  const manifest = readJsonFile<PackageManifest>(manifestPath);
  if (!manifest) {
    return {
      valid: false,
      error: "Invalid package.json - could not parse JSON"
    };
  }

  // Validate required fields
  if (!manifest.name) {
    return {
      valid: false,
      error: "Invalid package.json - missing 'name' field"
    };
  }

  if (!manifest.type) {
    return {
      valid: false,
      error: "Invalid package.json - missing 'type' field (should be 'plugin', 'theme', 'language', or 'bundle')"
    };
  }

  if (manifest.type !== "plugin" && manifest.type !== "theme" && manifest.type !== "language" && manifest.type !== "bundle") {
    return {
      valid: false,
      error: `Invalid package.json - 'type' must be 'plugin', 'theme', 'language', or 'bundle', got '${manifest.type}'`
    };
  }

  // Warn if package requires a newer plugin API version
  if (manifest.fresh?.min_api_version) {
    const currentApi = editor.apiVersion();
    if (manifest.fresh.min_api_version > currentApi) {
      editor.warn(
        `[pkg] Package '${packageName}' requires plugin API version ${manifest.fresh.min_api_version}, ` +
        `but this editor only supports version ${currentApi}. Some features may not work. ` +
        `Update Fresh to get the latest plugin API.`
      );
    }
  }

  // For plugins, validate entry file exists
  if (manifest.type === "plugin") {
    const entryPath = pluginEntryPath(packageDir, manifest);
    if (!entryPath) {
      const entryFile = manifest.fresh?.entry || manifest.fresh?.main || `${manifest.name}.ts`;
      return {
        valid: false,
        error: `Missing entry file '${entryFile}' - check fresh.entry in package.json`
      };
    }
    return { valid: true, manifest, entryPath };
  }

  // For language packs, validate at least one component is defined
  if (manifest.type === "language") {
    if (!manifest.fresh?.grammar && !manifest.fresh?.language && !manifest.fresh?.lsp) {
      return {
        valid: false,
        error: "Language package must define at least one of: grammar, language, or lsp"
      };
    }

    // Validate grammar file exists if specified
    if (manifest.fresh?.grammar?.file) {
      const grammarPath = editor.pathJoin(packageDir, manifest.fresh.grammar.file);
      if (!fsLocal.fileExists(grammarPath)) {
        return {
          valid: false,
          error: `Grammar file not found: ${manifest.fresh.grammar.file}`
        };
      }
    }

    return { valid: true, manifest };
  }

  // For bundles, validate at least one language, plugin, or theme is defined
  if (manifest.type === "bundle") {
    const hasLanguages = manifest.fresh?.languages && manifest.fresh.languages.length > 0;
    const hasPlugins = manifest.fresh?.plugins && manifest.fresh.plugins.length > 0;
    const hasThemes = manifest.fresh?.themes && manifest.fresh.themes.length > 0;

    if (!hasLanguages && !hasPlugins && !hasThemes) {
      return {
        valid: false,
        error: "Bundle package must define at least one language, plugin, or theme"
      };
    }

    // Validate each language entry
    if (manifest.fresh?.languages) {
      for (const lang of manifest.fresh.languages) {
        if (!lang.id) {
          return {
            valid: false,
            error: "Bundle language entry missing required 'id' field"
          };
        }
        // Validate grammar file exists if specified
        if (lang.grammar?.file) {
          const grammarPath = editor.pathJoin(packageDir, lang.grammar.file);
          if (!fsLocal.fileExists(grammarPath)) {
            return {
              valid: false,
              error: `Grammar file not found for language '${lang.id}': ${lang.grammar.file}`
            };
          }
        }
      }
    }

    // Validate each plugin entry
    if (manifest.fresh?.plugins) {
      for (const plugin of manifest.fresh.plugins) {
        if (!plugin.entry) {
          return {
            valid: false,
            error: "Bundle plugin entry missing required 'entry' field"
          };
        }
        const entryPath = editor.pathJoin(packageDir, plugin.entry);
        if (!fsLocal.fileExists(entryPath)) {
          // Try .js as fallback
          const jsEntryPath = entryPath.replace(/\.ts$/, ".js");
          if (!fsLocal.fileExists(jsEntryPath)) {
            return {
              valid: false,
              error: `Plugin entry file not found: ${plugin.entry}`
            };
          }
        }
      }
    }

    return { valid: true, manifest };
  }

  // Themes don't need entry file validation
  return { valid: true, manifest };
}

/**
 * Read the `version` recorded in an installed package's manifest, or
 * `null` when the directory holds no readable manifest. Used to name
 * the version an upgrade replaced.
 */
function installedVersion(packageDir: string): string | null {
  const manifest = readJsonFile<PackageManifest>(
    editor.pathJoin(packageDir, "package.json"),
  );
  return manifest?.version || null;
}

/**
 * Unload every plugin running out of `packageDir`.
 *
 * Must run before an installed directory is replaced: deleting files
 * under a loaded plugin leaves the old copy running for the rest of
 * the session. Matches by path prefix rather than by package name
 * (the runtime plugin name comes from the entry file), and unloads
 * every match so a bundle's several plugins all come down.
 */
async function unloadPluginsUnder(packageDir: string): Promise<void> {
  const loadedPlugins = await editor.listPlugins();
  for (const plugin of loadedPlugins) {
    if (isInsideDir(plugin.path, packageDir)) {
      await editor.unloadPlugin(plugin.name).catch(() => {});
    }
  }
}

/**
 * Whether `path` is `dir` or lies under it. A bare `startsWith` also matched
 * siblings sharing a prefix: removing `calc` unloaded `calculator`.
 */
function isInsideDir(path: string, dir: string): boolean {
  const trimmed = dir.replace(/[\\/]+$/, "");
  return path === trimmed
    || path.startsWith(trimmed + "/")
    || path.startsWith(trimmed + "\\");
}

/**
 * Publish a staging directory as the installed package `<kind>/<name>`.
 *
 * This used to be `swapInstalledDir`, which did the rename-aside/replace/
 * delete-backup dance here using `renamePath` and `removePath`. The editor
 * does it now: it moves any existing install to the system trash, then
 * renames the staging directory into place. Two things follow from that.
 * A failed upgrade cannot leave the user without a package — the replacement
 * only lands once the old copy is safely aside — and a *successful* one is
 * still recoverable, because the copy it replaced is in the trash rather
 * than unlinked.
 *
 * `subpath` installs one directory out of the staging tree, for a package
 * that lives in a subdirectory of a cloned monorepo.
 */
function installStaged(
  scratch: Scratch,
  kind: PackageKind,
  packageName: string,
  subpath = "",
): boolean {
  return editor.installScratch(scratch.token, kind, packageDirName(packageName), subpath);
}

/** Where a package of this kind is installed, for reading version info. */
function packagesDirFor(kind: PackageKind): string {
  return kind === "plugin" ? PACKAGES_DIR
    : kind === "theme" ? THEMES_PACKAGES_DIR
    : kind === "bundle" ? BUNDLES_PACKAGES_DIR
    : LANGUAGES_PACKAGES_DIR;
}

/** The installed directory a package of this kind and name occupies. */
function installedDirFor(kind: PackageKind, packageName: string): string {
  return editor.pathJoin(packagesDirFor(kind), packageDirName(packageName));
}

/**
 * Status line for a finished install. `previousVersion` is `null` for a
 * first install and the replaced version otherwise, so an upgrade reads
 * as one ("Upgraded file-diff 1.0.0 → 1.1.0"). Re-running an install at
 * the version already on disk is a deliberate forced refresh (the
 * source may have moved without the version changing), reported as a
 * reinstall rather than silently doing nothing.
 */
function installedStatus(
  action: string,
  packageName: string,
  previousVersion: string | null,
  version: string,
): string {
  if (previousVersion === null) {
    return `${action} ${packageName} v${version}`;
  }
  if (previousVersion === version) {
    return `Reinstalled ${packageName} v${version}`;
  }
  const verb = compareVersions(version, previousVersion) < 0 ? "Downgraded" : "Upgraded";
  return `${verb} ${packageName} ${previousVersion} → ${version}`;
}

/**
 * The most recent install / update / uninstall failure.
 *
 * Progress messages belong on the status bar, but a failure the user
 * has to act on must not vanish the next time anything else writes
 * there — the package browser reads this to show the failure in its
 * own panel. Cleared by `runPackageAction` when a new action starts.
 */
let lastPackageError: string | null = null;

/**
 * Report a failed package operation: to the status bar as before, and
 * into `lastPackageError` so the browser UI can surface it too.
 */
function packageFailure(message: string): false {
  lastPackageError = message;
  editor.setStatus(message);
  // The status bar truncates and is overwritten; the log keeps the whole
  // message.
  editor.warn(`[pkg] ${message}`);
  return false;
}

/**
 * A normalized identity for an install source, so that two spellings of one
 * source (`github.com/u/r`, `https://github.com/u/r.git/`; `./pkg`, `pkg`)
 * compare equal and two different sources do not.
 */
function sourceKey(source: string): string {
  const parsed = parsePackageUrl(source.trim());
  if (parsed.isLocal) {
    const base = resolveLocalPath(parsed.repoUrl);
    return parsed.subpath
      ? normalizePathComponents(editor.pathJoin(base, parsed.subpath))
      : base;
  }
  const repo = parsed.repoUrl
    .replace(/^[a-zA-Z][a-zA-Z0-9+.-]*:\/\//, "")
    // `git@github.com:u/r` and `ssh://git@github.com/u/r` name the same
    // repository as `https://github.com/u/r`.
    .replace(/^[^@/]+@/, "")
    .replace(/^([^/:]+):(?!\d+\/)/, "$1/")
    .replace(/\/+$/, "")
    .replace(/\.git$/, "")
    .toLowerCase();
  return parsed.subpath ? `${repo}#${parsed.subpath}` : repo;
}

/** What `.fresh-source.json` records about where a package came from. */
interface FreshSource {
  local_path?: string;
  original_url?: string;
  url?: string;
  repository?: string;
  subpath?: string;
  installed_from?: string;
}

/**
 * The source key of the package installed at `packageDir`, or `null` when
 * it left no record of where it came from.
 */
function installedSourceKey(packageDir: string): string | null {
  const recorded = readJsonFile<FreshSource>(editor.pathJoin(packageDir, ".fresh-source.json"));
  if (!recorded) return null;
  // A local install records the resolved directory it copied; older
  // versions recorded it as typed, so resolve it again.
  if (recorded.local_path) return resolveLocalPath(recorded.local_path);
  const from = recorded.installed_from || recorded.original_url || recorded.url
    || (recorded.repository && recorded.subpath
      ? `${recorded.repository}#${recorded.subpath}`
      : recorded.repository);
  return from ? sourceKey(from) : null;
}

/**
 * Refuse to install `packageName` from `source` over a package of the same
 * name that came from somewhere else.
 *
 * Without this a local directory or a second registry that happened to reuse
 * a name silently replaced the installed package — reported as an "upgrade"
 * even when it went from 1.0.0 to 0.0.1 — and the next Update quietly put
 * the original back. Re-installing from the same source (which is all Update
 * does) is unaffected. Returns the message to show, or `null` to go ahead.
 */
function sourceConflict(kind: PackageKind, packageName: string, source: string): string | null {
  const dir = installedDirFor(kind, packageName);
  if (!fsLocal.fileExists(dir)) return null;
  const existing = installedSourceKey(dir);
  if (existing === null || existing === sourceKey(source)) return null;
  return `${packageName} is already installed from ${existing}. ` +
    `Uninstall it first to install ${packageName} from ${source}.`;
}

/** What `publishPackage` needs to put a validated, staged package in place. */
interface PublishArgs {
  staging: Scratch;
  /** For a package in a subdirectory of the staging tree; `""` otherwise. */
  subpath: string;
  kind: PackageKind;
  packageName: string;
  manifest: PackageManifest | undefined;
  previousVersion: string | null;
}

/**
 * Load what was just installed: a plugin's entry, a theme reload, a language
 * pack, a bundle. Answers the error, or `null` when it came up.
 */
async function activatePackage(
  kind: PackageKind,
  targetDir: string,
  manifest: PackageManifest | undefined,
  entryPath: string | undefined,
): Promise<string | null> {
  try {
    if (kind === "plugin" && entryPath) {
      if (!await editor.loadPlugin(entryPath, targetDir)) return "the plugin did not load";
    } else if (kind === "theme") {
      editor.reloadThemes();
    } else if (kind === "language" && manifest) {
      await loadLanguagePack(targetDir, manifest);
    } else if (kind === "bundle" && manifest) {
      await loadBundle(targetDir, manifest);
    }
  } catch (e) {
    return String(e).replace(/^Error:\s*/, "");
  }
  return null;
}

/**
 * Replace any installed copy with the staged package, load it, and report.
 *
 * A package that installs but then fails to load (a syntax error in a
 * plugin, a bundle plugin that throws) is not left behind: it used to stay
 * on disk, listed with a ✓ and failing again on every start, while the
 * status bar said "Install failed". The previous copy is kept in a staging
 * directory until the new one has loaded, so a failed upgrade puts the
 * working version back instead of leaving nothing.
 */
async function publishPackage(a: PublishArgs): Promise<boolean> {
  const targetDir = installedDirFor(a.kind, a.packageName);
  // Whether a copy is installed, not whether it has a version: a manifest
  // without `version` is still a working install to keep.
  const replacing = fsLocal.fileExists(targetDir);
  const backup = replacing ? scratchFromDirectory(targetDir) : null;

  if (replacing) {
    // Unload before replacing: files deleted under a loaded plugin
    // leave the old copy running for the rest of the session.
    await unloadPluginsUnder(targetDir);
  }
  if (!installStaged(a.staging, a.kind, a.packageName, a.subpath)) {
    // The staging token is only spent by a successful install.
    discardScratch(backup, a.staging);
    packageFailure(`Failed to install ${a.packageName}: could not move package to target directory`);
    return false;
  }

  // The entry is looked up again in the installed copy, by the rule
  // validation used on the staged one. Rewriting the staged path's prefix
  // instead missed on Windows, where the two directories can be spelled
  // differently (separators, 8.3 short names), and loaded the staged copy.
  const entryPath = a.kind === "plugin" && a.manifest
    ? pluginEntryPath(targetDir, a.manifest)
    : undefined;
  const loadError = await activatePackage(a.kind, targetDir, a.manifest, entryPath);
  if (loadError !== null) {
    await unloadPluginsUnder(targetDir);
    let outcome = "it was not installed";
    if (backup && installStaged(backup, a.kind, a.packageName, "")) {
      const restored = readJsonFile<PackageManifest>(editor.pathJoin(targetDir, "package.json"));
      const restoredEntry = restored?.type === "plugin"
        ? pluginEntryPath(targetDir, restored)
        : undefined;
      await activatePackage(a.kind, targetDir, restored ?? undefined, restoredEntry);
      outcome = a.previousVersion !== null ? `kept v${a.previousVersion}` : "kept the previous copy";
    } else {
      discardScratch(backup);
      if (editor.uninstallPackage(a.kind, packageDirName(a.packageName))) {
        outcome = "it was not installed";
      } else {
        // Removal goes through the system trash, which may not exist.
        outcome = `it could not be removed; uninstall it or delete ${targetDir}`;
      }
      if (a.kind === "theme") editor.reloadThemes();
    }
    packageFailure(`Failed to install ${a.packageName}: ${loadError} (${outcome})`);
    return false;
  }
  discardScratch(backup);

  const newVersion = a.manifest?.version ?? "unknown";
  const action = a.kind === "plugin" ? "Installed and activated"
    : a.kind === "theme" ? "Installed theme"
    : a.kind === "language" ? "Installed language pack"
    : "Installed bundle";
  editor.setStatus(installedStatus(action, a.packageName, a.previousVersion, newVersion));
  return true;
}

/**
 * Load an installed package's plugin code again, for one that is not
 * running: it failed when Fresh started, where the error only reached the
 * log. A failure now is reported like any other, on screen.
 */
async function loadInstalledPackage(pkg: InstalledPackage): Promise<boolean> {
  const manifest = pkg.manifest;
  if (!manifest) return packageFailure(`${pkg.name} has no readable package.json`);
  const kind: PackageKind = pkg.type === "bundle" ? "bundle" : "plugin";
  const entryPath = kind === "plugin" ? pluginEntryPath(pkg.path, manifest) : undefined;
  if (kind === "plugin" && !entryPath) {
    return packageFailure(`${pkg.name} has no entry file (fresh.entry in its package.json)`);
  }
  const err = await activatePackage(kind, pkg.path, manifest, entryPath);
  if (err) return packageFailure(`${pkg.name} did not load: ${err}`);
  editor.setStatus(`Loaded ${pkg.name}`);
  return true;
}

/** The entry file of an installed plugin package, `.js` fallback included. */
function pluginEntryPath(packageDir: string, manifest: PackageManifest): string | undefined {
  const entryFile = manifest.fresh?.entry || manifest.fresh?.main || `${manifest.name}.ts`;
  const entryPath = editor.pathJoin(packageDir, entryFile);
  if (fsLocal.fileExists(entryPath)) return entryPath;
  const jsEntryPath = entryPath.replace(/\.ts$/, ".js");
  return fsLocal.fileExists(jsEntryPath) ? jsEntryPath : undefined;
}

/**
 * Install a package from a git URL, direct file URL, or local path.
 *
 * Supports:
 * - `https://github.com/user/repo` - standard git repo
 * - `https://github.com/user/repo#packages/my-plugin` - monorepo with subpath
 * - `https://example.com/path/to/theme.json` - direct file download (theme JSON)
 * - `/path/to/local/repo#subdir` - local path with subpath
 * - `/path/to/local/package` - direct local package path
 *
 * For subpath packages, clones/copies to temp directory and copies the subdirectory.
 */
async function installPackage(
  url: string,
  name?: string,
  _type?: "plugin" | "theme" | "language" | "bundle",  // Ignored - type is auto-detected from manifest
  version?: string,
  ref?: string
): Promise<boolean> {
  // A GitHub folder link becomes `repo#subpath` pinned to the link's ref.
  const resolved = await resolveSource(url, ref);
  if (!resolved) return false;
  url = resolved.url;
  ref = resolved.ref;
  const parsed = parsePackageUrl(url);
  const packageName = name || parsed.name;

  editor.setStatus(`Installing ${packageName}...`);

  if (parsed.isLocal) {
    // Local path installation: copy directly
    return await installFromLocalPath(parsed, packageName);
  } else if (parsed.isDirectFile) {
    // Direct file URL (e.g. theme JSON): download with curl, not git clone
    return await installFromDirectFile(parsed.repoUrl, packageName);
  } else if (parsed.subpath) {
    // Remote monorepo installation: clone to temp, copy subdirectory
    return await installFromMonorepo(parsed, packageName, version, ref);
  } else {
    // Standard git installation: clone directly
    return await installFromRepo(parsed.repoUrl, packageName, version, ref);
  }
}

/**
 * Install from a direct file URL (e.g. a single theme JSON hosted on a CDN
 * or GitHub user-attachments). Downloads the file with curl, validates it
 * looks like a Fresh package (currently themes only), and writes it into
 * the appropriate packages directory with a synthetic package.json manifest.
 *
 * Supported file types:
 * - `.json` / `.jsonc` containing a Fresh theme (object with a `name` field
 *   and at least one theme section like `editor`, `ui`, `syntax`, etc.)
 */
async function installFromDirectFile(
  url: string,
  packageName: string
): Promise<boolean> {
  // The download and the staged package get separate staging directories:
  // the staged one becomes the installed package verbatim, so the downloaded
  // file must not be sitting inside it.
  const download = newScratch("pkg-file");
  if (!download) {
    packageFailure(`Failed to create a staging directory for ${packageName}`);
    return false;
  }
  const tempFile = editor.pathJoin(download.dir, "download.json");

  editor.setStatus(`Downloading ${url}...`);
  const result = await editor.httpFetch(url, tempFile);

  if (result.exit_code !== 0) {
    // exit_code mirrors editor.httpFetch's contract: 0 on 2xx, the HTTP
    // status code on non-2xx, -1 on transport errors.
    const errorMsg = result.exit_code === 404
      ? "File not found"
      : result.exit_code > 0
      ? `HTTP ${result.exit_code}`
      : result.stderr.split("\n")[0] || "Download failed";
    packageFailure(`Failed to download ${packageName}: ${errorMsg}`);
    discardScratch(download);
    return false;
  }

  const content = fsLocal.readFile(tempFile);
  if (!content) {
    packageFailure(`Failed to read downloaded file`);
    discardScratch(download);
    return false;
  }

  let parsed: Record<string, unknown>;
  try {
    parsed = JSON.parse(content) as Record<string, unknown>;
  } catch (e) {
    packageFailure(`Downloaded file is not valid JSON: ${e}`);
    discardScratch(download);
    return false;
  }

  // Heuristic: a Fresh theme JSON has a `name` string and at least one of
  // the recognized theme sections. This rules out arbitrary JSON files
  // (configs, package manifests, etc.) being installed as themes.
  const themeName = typeof parsed.name === "string" ? parsed.name : null;
  const looksLikeTheme = themeName !== null && (
    parsed.editor !== undefined ||
    parsed.ui !== undefined ||
    parsed.syntax !== undefined ||
    parsed.search !== undefined ||
    parsed.diagnostics !== undefined ||
    parsed.base !== undefined
  );

  if (!looksLikeTheme) {
    packageFailure(
      `Unrecognized file format at ${url} - direct file install currently supports Fresh theme JSON only`
    );
    discardScratch(download);
    return false;
  }

  // Use the theme's own name as the package name when available.
  if (themeName) packageName = themeName;

  // Sanitize for use as a directory name.
  const safeName = packageDirName(packageName);
  const targetDir = installedDirFor("theme", safeName);
  const conflict = sourceConflict("theme", safeName, url);
  if (conflict) {
    packageFailure(conflict);
    discardScratch(download);
    return false;
  }
  // Remembered before anything is replaced so the finished install can
  // report an upgrade; `null` when this is a first install.
  const previousVersion = fsLocal.fileExists(targetDir)
    ? installedVersion(targetDir)
    : null;

  // Stage the whole package first. Only once it is complete does
  // `installStaged` touch the installed copy, so a half-written theme can
  // never replace a working one.
  const staging = newScratch("pkg-theme");
  if (!staging) {
    packageFailure(`Failed to create a staging directory for ${safeName}`);
    discardScratch(download);
    return false;
  }
  const stagingDir = staging.dir;

  const themeFileName = "theme.json";
  if (!fsLocal.writeFile(editor.pathJoin(stagingDir, themeFileName), content)) {
    packageFailure(`Failed to write theme file`);
    discardScratch(download, staging);
    return false;
  }

  const manifest: PackageManifest = {
    name: safeName,
    version: previousVersion ?? "1.0.0",
    description: `Theme installed from ${url}`,
    type: "theme",
    fresh: {
      themes: [{ file: themeFileName, name: themeName ?? safeName }],
    },
  };
  if (!await writeJsonFile(editor.pathJoin(stagingDir, "package.json"), manifest)) {
    packageFailure(`Failed to write package manifest`);
    discardScratch(download, staging);
    return false;
  }

  await writeJsonFile(editor.pathJoin(stagingDir, ".fresh-source.json"), {
    url,
    installed_from: url,
    installed_at: new Date().toISOString(),
  });

  if (!installStaged(staging, "theme", safeName)) {
    packageFailure(`Failed to install ${safeName}: could not replace ${targetDir}`);
    discardScratch(download, staging);
    return false;
  }

  // The install spent the staging token; only the download is left to drop.
  discardScratch(download);
  editor.reloadThemes();
  editor.setStatus(
    installedStatus("Installed theme", themeName ?? safeName, previousVersion, manifest.version),
  );
  return true;
}

/**
 * Install from a standard git repository (no subpath)
 * Clones to temp first to detect type, then moves to correct location.
 */
async function installFromRepo(
  repoUrl: string,
  packageName: string,
  version?: string,
  ref?: string
): Promise<boolean> {
  // Clone into a staging directory first to detect package type. `git clone`
  // is happy with an existing empty directory, which is what the editor hands
  // back here.
  const staging = newScratch("pkg-clone");
  if (!staging) {
    packageFailure(`Failed to create a staging directory for ${packageName}`);
    return false;
  }
  const tempDir = staging.dir;

  const cloneArgs = ["clone"];
  if (!version || version === "latest") {
    cloneArgs.push("--depth", "1");
  }
  cloneArgs.push(`${repoUrl}`, `${tempDir}`);

  const result = await gitCommand(cloneArgs);

  if (result.code !== 0) {
    const errorMsg = gitErrorMessage(result.stderr, "Clone failed");
    packageFailure(`Failed to install ${packageName}: ${errorMsg}`);
    discardScratch(staging);
    return false;
  }

  if (ref) {
    const refError = await checkoutRef(tempDir, ref);
    if (refError) {
      packageFailure(`Failed to install ${packageName}: ${refError}`);
      discardScratch(staging);
      return false;
    }
  }

  // Checkout specific version if requested
  if (version && version !== "latest") {
    const checkoutResult = await checkoutVersion(tempDir, version);
    if (!checkoutResult) {
      editor.setStatus(`Installed ${packageName} but failed to checkout version ${version}`);
    }
  }

  // Validate package structure
  const validation = validatePackage(tempDir, packageName);
  if (!validation.valid) {
    // Before reading a manifest the name is only a guess from the URL
    // ("plugins" for `.../fresh-plugins`), so name the URL instead. A repo
    // with no manifest at its root is usually a collection of packages.
    const noManifest = !fsLocal.fileExists(editor.pathJoin(tempDir, "package.json"));
    const message = noManifest
      ? `${repoUrl} has no package.json at its root. If it holds several packages, ` +
        `add the package's folder after a #, e.g. ${repoUrl}#my-package`
      : `Failed to install ${packageName}: ${validation.error}`;
    packageFailure(message);
    discardScratch(staging);
    return false;
  }

  const manifest = validation.manifest;

  // Use manifest name as the authoritative package name
  if (manifest?.name) packageName = manifest.name;

  // Determine correct target directory based on actual package type
  const kind = packageKind(manifest?.type);
  const correctTargetDir = installedDirFor(kind, packageName);

  const conflict = sourceConflict(kind, packageName, repoUrl);
  if (conflict) {
    packageFailure(conflict);
    discardScratch(staging);
    return false;
  }

  // An existing installation is an upgrade, not a dead end. The clone
  // above is already fetched and validated, so replacing the old copy
  // from here can only fail on a filesystem error — a bad download
  // returned long before this point, leaving the install untouched.
  const previousVersion = fsLocal.fileExists(correctTargetDir)
    ? installedVersion(correctTargetDir)
    : null;

  // Record where this came from so the package manager can re-install
  // it later without re-deriving the URL from the clone's git remote.
  await writeJsonFile(editor.pathJoin(tempDir, ".fresh-source.json"), {
    repository: repoUrl,
    installed_from: repoUrl,
    ...(ref ? { ref } : {}),
    installed_at: new Date().toISOString()
  });

  return await publishPackage({
    staging,
    subpath: "",
    kind,
    packageName,
    manifest,
    previousVersion,
  });
}

/**
 * Install from a local file path.
 *
 * Strategy:
 * - If subpath is specified: copy that subdirectory
 * - Otherwise: copy the entire directory
 * - Store the source path for reference
 * - Auto-detect package type from manifest and install to correct directory
 */
async function installFromLocalPath(
  parsed: ParsedPackageUrl,
  packageName: string
): Promise<boolean> {
  // Resolve the full source path: `~/`, relative to the working directory,
  // `.` and `..` folded. A relative path used to reach the filesystem as
  // typed, and `../pkg` found the directory but not its package.json.
  let sourcePath = resolveLocalPath(parsed.repoUrl);

  // If there's a subpath, append it
  if (parsed.subpath) {
    sourcePath = normalizePathComponents(editor.pathJoin(sourcePath, parsed.subpath));
  }

  // Check if source exists
  if (!fsLocal.fileExists(sourcePath)) {
    packageFailure(`Local path not found: ${sourcePath}`);
    return false;
  }

  // Check if it's a directory (by checking for package.json)
  const manifestPath = editor.pathJoin(sourcePath, "package.json");
  if (!fsLocal.fileExists(manifestPath)) {
    packageFailure(`Not a valid package (no package.json): ${sourcePath}`);
    return false;
  }

  // Read manifest FIRST to determine actual package type and name
  const manifest = readJsonFile<PackageManifest>(manifestPath);
  if (!manifest) {
    packageFailure(`Invalid package.json in ${sourcePath}`);
    return false;
  }

  // Validate the source before its name is used for anything: a manifest
  // without `name` used to reach the install-path code and die there with
  // "cannot read property 'replace' of undefined".
  const sourceValidation = validatePackage(sourcePath, manifest.name ?? packageName);
  if (!sourceValidation.valid) {
    packageFailure(`Failed to install from ${sourcePath}: ${sourceValidation.error}`);
    return false;
  }

  // Use manifest name as the authoritative package name
  packageName = manifest.name;

  // Determine correct target directory based on actual package type
  const kind = packageKind(manifest.type);
  const correctTargetDir = installedDirFor(kind, packageName);

  const conflict = sourceConflict(kind, packageName, sourcePath);
  if (conflict) {
    packageFailure(conflict);
    return false;
  }

  // An existing installation is an upgrade, not a dead end.
  const previousVersion = fsLocal.fileExists(correctTargetDir)
    ? installedVersion(correctTargetDir)
    : null;

  // Stage a copy and validate there, so a source that turns out not to be
  // a valid package never touches an installation that already works. The
  // editor owns the staging directory, so unlike the `copyPath` this
  // replaced, the copy cannot land on — and overwrite — anything else.
  editor.setStatus(`Copying from ${sourcePath}...`);
  const staging = scratchFromDirectory(sourcePath);
  if (!staging) {
    packageFailure(`Failed to copy package from ${sourcePath}`);
    return false;
  }
  const stagingDir = staging.dir;

  // Validate package structure
  const validation = validatePackage(stagingDir, packageName);
  if (!validation.valid) {
    packageFailure(`Failed to install ${packageName}: ${validation.error}`);
    discardScratch(staging);
    return false;
  }

  // Store the source path for reference. Both are the resolved path: the
  // typed one is relative to whatever the working directory was, which is
  // not where an Update later runs.
  const sourceInfo = {
    local_path: sourcePath,
    original_url: sourcePath,
    installed_at: new Date().toISOString()
  };
  await writeJsonFile(editor.pathJoin(stagingDir, ".fresh-source.json"), sourceInfo);

  return await publishPackage({
    staging,
    subpath: "",
    kind,
    packageName,
    manifest,
    previousVersion,
  });
}

/**
 * Install from a monorepo (URL with subpath fragment)
 *
 * Strategy:
 * 1. Clone the repo to a temp directory
 * 2. Detect package type from manifest
 * 3. Copy the subdirectory to the correct target location
 * 4. Store the original URL for reference
 */
async function installFromMonorepo(
  parsed: ParsedPackageUrl,
  packageName: string,
  version?: string,
  ref?: string
): Promise<boolean> {
  const staging = newScratch("pkg-mono");
  if (!staging) {
    packageFailure(`Failed to create a staging directory for ${packageName}`);
    return false;
  }
  const tempDir = staging.dir;

  try {
    // Clone the full repo to temp
    editor.setStatus(`Cloning ${parsed.repoUrl}...`);
    const cloneArgs = ["clone"];
    if (!version || version === "latest") {
      cloneArgs.push("--depth", "1");
    }
    cloneArgs.push(`${parsed.repoUrl}`, `${tempDir}`);

    const cloneResult = await gitCommand(cloneArgs);
    if (cloneResult.code !== 0) {
      const errorMsg = gitErrorMessage(cloneResult.stderr, "Clone failed");
      packageFailure(`Failed to clone repository: ${errorMsg}`);
      return false;
    }

    if (ref) {
      const refError = await checkoutRef(tempDir, ref);
      if (refError) {
        packageFailure(`Failed to install ${packageName}: ${refError}`);
        return false;
      }
    }

    // Checkout specific version if requested
    if (version && version !== "latest") {
      await checkoutVersion(tempDir, version);
    }

    // Verify subpath exists
    const subpathDir = editor.pathJoin(tempDir, parsed.subpath!);
    if (!fsLocal.fileExists(subpathDir)) {
      packageFailure(`Subpath '${parsed.subpath}' not found in repository`);
      return false;
    }

    // Validate package structure (validates against subpath dir)
    const validation = validatePackage(subpathDir, packageName);
    if (!validation.valid) {
      packageFailure(`Failed to install ${packageName}: ${validation.error}`);
      return false;
    }

    const manifest = validation.manifest;

    // Use manifest name as the authoritative package name
    if (manifest?.name) packageName = manifest.name;

    // Determine correct target directory based on actual package type
    const kind = packageKind(manifest?.type);
    const correctTargetDir = installedDirFor(kind, packageName);

    const installedFrom = `${parsed.repoUrl}#${parsed.subpath}`;
    const conflict = sourceConflict(kind, packageName, installedFrom);
    if (conflict) {
      packageFailure(conflict);
      return false;
    }

    // An existing installation is an upgrade, not a dead end. The
    // subdirectory in the clone is already fetched and validated, so
    // the old copy only goes once the replacement is known good.
    const previousVersion = fsLocal.fileExists(correctTargetDir)
      ? installedVersion(correctTargetDir)
      : null;

    // Store the original monorepo URL in a .fresh-source file. Written
    // into the clone before the swap so the marker lands with the files
    // it describes.
    const sourceInfo = {
      repository: parsed.repoUrl,
      subpath: parsed.subpath,
      installed_from: installedFrom,
      ...(ref ? { ref } : {}),
      installed_at: new Date().toISOString()
    };
    await writeJsonFile(editor.pathJoin(subpathDir, ".fresh-source.json"), sourceInfo);

    // Install the subdirectory, leaving the rest of the clone for the
    // `finally` below to drop. A subpath install keeps the staging token
    // live for exactly that reason.
    editor.setStatus(`Installing ${packageName} from ${parsed.subpath}...`);
    return await publishPackage({
      staging,
      subpath: parsed.subpath!,
      kind,
      packageName,
      manifest,
        previousVersion,
    });
  } finally {
    // Drop the clone. After a subpath install this is the repo minus the
    // package, which has already been moved out of it.
    discardScratch(staging);
  }
}

/**
 * A manifest's `language` object as the `LanguagePackConfig` that
 * `registerLanguageConfig` takes, for a language pack and a bundle's
 * languages alike. The registered config replaces the language's whole
 * entry, so a field left out here is lost until the next start.
 */
function languagePackConfig(
  lang: BundleLanguage["language"] | undefined,
  grammar: BundleLanguage["grammar"] | undefined,
): LanguagePackConfig {
  lang = lang ?? {};
  return {
    // The files the grammar claims open in this language, so its settings
    // and LSP server apply to them (and stay claimed after a reinstall).
    extensions: grammar?.extensions ?? [],
    filenames: grammar?.filenames ?? [],
    commentPrefix: lang.commentPrefix ?? null,
    blockCommentStart: lang.blockCommentStart ?? null,
    blockCommentEnd: lang.blockCommentEnd ?? null,
    useTabs: lang.useTabs ?? null,
    tabSize: lang.tabSize ?? null,
    autoIndent: lang.autoIndent ?? null,
    showWhitespaceTabs: lang.showWhitespaceTabs ?? null,
    formatter: lang.formatter ? {
      command: lang.formatter.command,
      args: lang.formatter.args ?? [],
    } : null,
    editRules: lang.editRules,
  };
}

/**
 * Load a language pack (register grammar, language config, and LSP server)
 */
async function loadLanguagePack(packageDir: string, manifest: PackageManifest): Promise<void> {
  const langId = manifest.name;

  // Register grammar if present
  if (manifest.fresh?.grammar) {
    const grammarPath = editor.pathJoin(packageDir, manifest.fresh.grammar.file);
    const extensions = manifest.fresh.grammar.extensions || [];
    editor.registerGrammar(langId, grammarPath, extensions);
  }

  // Register the language config: its settings, and the files it claims
  if (manifest.fresh?.language || manifest.fresh?.grammar) {
    editor.registerLanguageConfig(
      langId,
      languagePackConfig(manifest.fresh.language, manifest.fresh.grammar),
    );
  }

  // Register LSP server if present
  if (manifest.fresh?.lsp) {
    const lsp = manifest.fresh.lsp;
    editor.registerLspServer(langId, {
      command: lsp.command,
      args: lsp.args ?? [],
      autoStart: lsp.autoStart ?? null,
      initializationOptions: lsp.initializationOptions ?? null,
      processLimits: lsp.processLimits ?? null,
    });
  }

  // Apply changes
  await editor.reloadGrammars();
}

/**
 * Load a bundle package (register all languages and load all plugins)
 */
async function loadBundle(packageDir: string, manifest: PackageManifest): Promise<void> {
  const bundleName = manifest.name;
  editor.debug(`[pkg] Loading bundle: ${bundleName}`);

  // Load all languages from the bundle
  if (manifest.fresh?.languages) {
    for (const lang of manifest.fresh.languages) {
      const langId = lang.id;
      editor.debug(`[pkg] Loading bundle language: ${langId}`);

      // Register grammar if present
      if (lang.grammar) {
        const grammarPath = editor.pathJoin(packageDir, lang.grammar.file);
        const extensions = lang.grammar.extensions || [];
        editor.registerGrammar(langId, grammarPath, extensions);
      }

      // Register the language config: its settings, and the files it claims
      if (lang.language || lang.grammar) {
        editor.registerLanguageConfig(langId, languagePackConfig(lang.language, lang.grammar));
      }

      // Register LSP server if present
      if (lang.lsp) {
        const lsp = lang.lsp;
        editor.registerLspServer(langId, {
          command: lsp.command,
          args: lsp.args ?? [],
          autoStart: lsp.autoStart ?? null,
          initializationOptions: lsp.initializationOptions ?? null,
          processLimits: lsp.processLimits ?? null,
        });
      }
    }
  }

  // Reload themes if bundle contains any (uses same format as theme-packs)
  if (manifest.fresh?.themes && manifest.fresh.themes.length > 0) {
    editor.debug(`[pkg] Bundle contains ${manifest.fresh.themes.length} theme(s), reloading themes`);
    editor.reloadThemes();
  }

  // Apply grammar changes before loading plugins, so a bundle plugin can
  // switch already-open buffers to the bundle's languages when it loads.
  await editor.reloadGrammars();

  // Load all plugins from the bundle
  if (manifest.fresh?.plugins) {
    for (const plugin of manifest.fresh.plugins) {
      let entryPath = editor.pathJoin(packageDir, plugin.entry);

      // Try .js fallback if .ts doesn't exist
      if (!fsLocal.fileExists(entryPath) && entryPath.endsWith(".ts")) {
        const jsPath = entryPath.replace(/\.ts$/, ".js");
        if (fsLocal.fileExists(jsPath)) {
          entryPath = jsPath;
        }
      }

      if (fsLocal.fileExists(entryPath)) {
        editor.debug(`[pkg] Loading bundle plugin: ${plugin.entry}`);
        // The bundle's folder, which its plugin's getPluginDir() answers with.
        await editor.loadPlugin(entryPath, packageDir);
      } else {
        editor.warn(`[pkg] Bundle plugin not found: ${plugin.entry}`);
      }
    }
  }

  editor.debug(`[pkg] Bundle loaded: ${bundleName}`);
}

/**
 * Checkout a specific version in a package directory
 */
async function checkoutVersion(pkgPath: string, version: string): Promise<boolean> {
  let target: string;

  if (version === "latest") {
    // Get latest tag
    const tagsResult = await gitCommand(["-C", `${pkgPath}`, "tag", "--sort=-v:refname"]);
    const tags = tagsResult.stdout.split("\n").filter(t => t.trim());
    target = tags[0] || "HEAD";
  } else if (version.startsWith("^") || version.startsWith("~")) {
    // Semver matching - find best matching tag
    target = await findMatchingSemver(pkgPath, version);
  } else if (version.match(/^[0-9a-f]{7,40}$/)) {
    // Commit hash
    target = version;
  } else {
    // Exact version or branch
    target = version.startsWith("v") ? version : `v${version}`;
  }

  // Fetch if needed
  await gitCommand(["-C", `${pkgPath}`, "fetch", "--tags"]);

  // Checkout
  const result = await gitCommand(["-C", `${pkgPath}`, "checkout", target]);
  return result.code === 0;
}

/**
 * Find best semver matching version
 */
async function findMatchingSemver(pkgPath: string, spec: string): Promise<string> {
  const tagsResult = await gitCommand(["-C", `${pkgPath}`, "tag", "--sort=-v:refname"]);
  const tags = tagsResult.stdout.split("\n").filter(t => t.trim());

  // Simple semver matching (^ means compatible, ~ means patch only)
  const prefix = spec.startsWith("^") ? "^" : "~";
  const baseVersion = spec.slice(1);
  const [major, minor] = baseVersion.split(".").map(n => parseInt(n, 10));

  for (const tag of tags) {
    const version = tag.replace(/^v/, "");
    const [tagMajor, tagMinor] = version.split(".").map(n => parseInt(n, 10));

    if (prefix === "^") {
      // Compatible: same major
      if (tagMajor === major && !isNaN(tagMinor)) {
        return tag;
      }
    } else {
      // Patch: same major.minor
      if (tagMajor === major && tagMinor === minor) {
        return tag;
      }
    }
  }

  // Fallback to latest
  return tags[0] || "HEAD";
}

/**
 * Where an installed package can be re-fetched from, or `null` when
 * nothing recorded a source.
 *
 * The `.fresh-source.json` marker comes first because every install
 * path writes it; the git remote is the fallback for plain-repo
 * installs made before the marker existed.
 */
function updateSource(pkg: InstalledPackage): string | null {
  return pkg.installedFrom || pkg.source || null;
}

/**
 * Update a package by re-running its install from the source it came
 * from.
 *
 * This used to be `git -C <pkgdir> pull --ff-only`, which only means
 * anything for a plain-repo install, where the clone itself became the
 * installed directory. A monorepo install is a copy of a subdirectory
 * taken out of a throwaway clone and a local install is a copy of a
 * directory: neither has a `.git`, so the pull failed and those
 * packages could never be updated at all. Re-installing works for every
 * kind, and inherits the install path's guarantees — it validates the
 * new copy before touching the old one, unloads before replacing, and
 * reloads afterwards.
 */
async function updatePackage(pkg: InstalledPackage): Promise<boolean> {
  const source = updateSource(pkg);
  if (!source) {
    packageFailure(`Cannot update ${pkg.name}: no recorded install source`);
    return false;
  }

  editor.setStatus(`Updating ${pkg.name} from ${source}...`);
  // Re-install from the ref it was installed from (a branch keeps
  // following that branch; a tag or commit stays put).
  return await installPackage(source, pkg.name, undefined, undefined, pkg.installedRef);
}

/**
 * Remove a package
 */
async function removePackage(pkg: InstalledPackage): Promise<boolean> {
  editor.setStatus(`Removing ${pkg.name}...`);

  // Unload every plugin running out of the package first. A bundle can
  // carry several; only plain plugins used to be unloaded, so a removed
  // bundle's commands stayed in the palette and kept working until restart.
  await unloadPluginsUnder(pkg.path);

  // Remove the package. The editor resolves kind + directory name to a path
  // and moves it to the system trash: an uninstall used to unlink the tree
  // outright, so a mis-click on a package someone had configured was
  // unrecoverable. The directory name comes off `pkg.path` rather than
  // `pkg.name`, because the directory is what is actually on disk — a
  // manifest name that needed sanitising differs from it.
  if (editor.uninstallPackage(pkg.type, editor.pathBasename(pkg.path))) {
    // Reload themes if we removed a theme so Select Theme list is updated
    if (pkg.type === "theme" || pkg.type === "bundle") {
      editor.reloadThemes();
    }
    // Grammars and language settings cannot be unregistered from a running
    // editor; say so rather than implying they are gone.
    const carriesLanguages = pkg.type === "language"
      || (pkg.type === "bundle" && (pkg.manifest?.fresh?.languages?.length ?? 0) > 0);
    editor.setStatus(carriesLanguages
      ? `Removed ${pkg.name} (its languages stay loaded until Fresh restarts)`
      : `Removed ${pkg.name}`);
    return true;
  } else {
    packageFailure(`Failed to remove ${pkg.name}`);
    return false;
  }
}

/**
 * Update all packages
 */
async function updateAllPackages(): Promise<void> {
  const all = getAllInstalledPackages();

  if (all.length === 0) {
    editor.setStatus("No packages installed");
    return;
  }

  let updated = 0;
  let failed = 0;

  for (const pkg of all) {
    editor.setStatus(`Updating ${pkg.name} (${updated + failed + 1}/${all.length})...`);

    // One path for every kind of install — see `updatePackage`. A
    // re-install always replaces, so there is no "unchanged" outcome
    // to report any more.
    if (await updatePackage(pkg)) {
      updated++;
    } else {
      failed++;
    }
  }

  editor.setStatus(`Update complete: ${updated} updated, ${failed} failed`);
}

// =============================================================================
// Lockfile Operations
// =============================================================================

/**
 * Generate lockfile from current state
 */
async function generateLockfile(): Promise<void> {
  editor.setStatus("Generating lockfile...");

  const all = getAllInstalledPackages();

  const lockfile: Lockfile = {
    lockfile_version: 1,
    generated: new Date().toISOString(),
    packages: {}
  };

  for (const pkg of all) {
    // Get current commit
    const commitResult = await gitCommand(["-C", `${pkg.path}`, "rev-parse", "HEAD"]);
    const commit = commitResult.stdout.trim();

    lockfile.packages[pkg.name] = {
      source: pkg.source,
      commit,
      version: pkg.version
    };
  }

  if (await writeJsonFile(LOCKFILE_PATH, lockfile)) {
    editor.setStatus(`Lockfile generated with ${all.length} packages`);
  } else {
    editor.setStatus("Failed to write lockfile");
  }
}

/**
 * Install packages from lockfile
 */
async function installFromLockfile(): Promise<void> {
  const lockfile = readJsonFile<Lockfile>(LOCKFILE_PATH);
  if (!lockfile) {
    editor.setStatus("No lockfile found");
    return;
  }

  editor.setStatus("Installing from lockfile...");

  let installed = 0;
  let failed = 0;

  for (const [name, entry] of Object.entries(lockfile.packages)) {
    editor.setStatus(`Installing ${name} (${installed + failed + 1}/${Object.keys(lockfile.packages).length})...`);

    // Check if already installed
    const pluginPath = editor.pathJoin(PACKAGES_DIR, name);
    const themePath = editor.pathJoin(THEMES_PACKAGES_DIR, name);

    if (fsLocal.fileExists(pluginPath) || fsLocal.fileExists(themePath)) {
      // Already installed, just checkout the commit
      const path = fsLocal.fileExists(pluginPath) ? pluginPath : themePath;
      await gitCommand(["-C", `${path}`, "fetch"]);
      const result = await gitCommand(["-C", `${path}`, "checkout", entry.commit]);
      if (result.code === 0) {
        installed++;
      } else {
        failed++;
      }
    } else {
      // Need to clone
      ensureDir(PACKAGES_DIR);
      const result = await gitCommand(["clone", `${entry.source}`, `${pluginPath}`]);

      if (result.code === 0) {
        await gitCommand(["-C", `${pluginPath}`, "checkout", entry.commit]);
        installed++;
      } else {
        failed++;
      }
    }
  }

  editor.setStatus(`Lockfile install complete: ${installed} installed, ${failed} failed`);
}

// =============================================================================
// Package Manager UI (VSCode-style virtual buffer)
// =============================================================================

// UI State
interface PackageListItem {
  type: "installed" | "available";
  name: string;
  description: string;
  version: string;
  installed: boolean;
  updateAvailable: boolean;
  latestVersion?: string;
  author?: string;
  license?: string;
  repository?: string;
  stars?: number;
  downloads?: number;
  keywords?: string[];
  packageType: "plugin" | "theme" | "language" | "bundle";
  /** An installed package whose plugin code is not running: it failed to
   *  load or was disabled. */
  notLoaded?: boolean;
  // For installed packages
  installedPackage?: InstalledPackage;
  // For available packages
  registryEntry?: RegistryEntry;
}

// Focus target types for Tab navigation
type FocusTarget =
  | { type: "filter"; index: number }  // 0=All, 1=Installed, 2=Plugins, 3=Themes, 4=Languages, 5=Bundles
  | { type: "sync" }
  | { type: "search" }
  | { type: "list" }  // Package list (use arrows to navigate)
  | { type: "action"; index: number };  // Action buttons for selected package

interface PkgManagerState {
  isOpen: boolean;
  splitId: number | null;
  sourceBufferId: number | null;
  filter: "all" | "installed" | "plugins" | "themes" | "languages" | "bundles";
  searchQuery: string;
  /** Last failed action, shown in the detail panel. The status bar is
   * overwritten by any other code path, so a failure the user has to
   * act on gets its own place in this UI. */
  error: string | null;
  items: PackageListItem[];
  selectedIndex: number;
  focus: FocusTarget;  // What element has Tab focus
  isLoading: boolean;
  viewportHeight: number;
  // Buffer group fields
  groupId: number | null;
  panelBuffers: Record<string, number>;
  /** Widget panels owned by the pkg manager. The list panel hosts a
   * `List` widget (one row per package) so the host owns selection
   * highlight, scroll, click-to-select, mouse wheel, and PageUp/Down.
   * The footer panel hosts a `HintBar` widget (the Navigate / Tab /
   * Search / Esc cheat-sheet). Header and detail panels still use
   * `setPanelContent` since their UI shape spans cross-panel focus
   * (filter / sync / search / action buttons) which is a larger
   * redesign. */
  listPanel: WidgetPanel | null;
  footerPanel: WidgetPanel | null;
}

const pkgState: PkgManagerState = {
  isOpen: false,
  splitId: null,
  sourceBufferId: null,
  filter: "all",
  searchQuery: "",
  error: null,
  items: [],
  selectedIndex: 0,
  focus: { type: "list" },
  isLoading: false,
  viewportHeight: 24,
  groupId: null,
  panelBuffers: {},
  listPanel: null,
  footerPanel: null,
};

// Theme-aware color configuration
// Maps UI elements to theme keys with RGB fallbacks
interface ThemeColor {
  fg?: { theme?: string; rgb: [number, number, number] };
  bg?: { theme?: string; rgb: [number, number, number] };
}

const pkgTheme: Record<string, ThemeColor> = {
  // Headers and titles
  header: { fg: { theme: "syntax.keyword", rgb: [100, 180, 255] } },
  sectionTitle: { fg: { theme: "syntax.function", rgb: [180, 140, 80] } },

  // Package items
  installed: { fg: { theme: "syntax.string", rgb: [100, 200, 120] } },
  available: { fg: { theme: "editor.fg", rgb: [200, 200, 210] } },
  selected: {
    fg: { theme: "ui.menu_active_fg", rgb: [255, 255, 255] },
    bg: { theme: "ui.menu_active_bg", rgb: [50, 80, 120] }
  },

  // Descriptions and details
  description: { fg: { theme: "syntax.comment", rgb: [140, 140, 150] } },
  infoRow: { fg: { theme: "editor.fg", rgb: [180, 180, 190] } },
  infoLabel: { fg: { theme: "syntax.comment", rgb: [120, 120, 130] } },
  infoValue: { fg: { theme: "editor.fg", rgb: [200, 200, 210] } },

  // UI elements
  separator: { fg: { rgb: [60, 60, 65] } },
  divider: { fg: { rgb: [50, 50, 55] } },
  help: { fg: { theme: "syntax.comment", rgb: [100, 100, 110] } },
  emptyState: { fg: { theme: "syntax.comment", rgb: [120, 120, 130] } },

  // Filter buttons
  filterActive: {
    fg: { rgb: [255, 255, 255] },
    bg: { theme: "syntax.keyword", rgb: [60, 100, 160] }
  },
  filterInactive: {
    fg: { rgb: [160, 160, 170] },
  },
  filterFocused: {
    fg: { rgb: [255, 255, 255] },
    bg: { rgb: [80, 80, 90] }
  },

  // Action buttons
  button: {
    fg: { rgb: [180, 180, 190] },
  },
  buttonFocused: {
    fg: { rgb: [255, 255, 255] },
    bg: { theme: "syntax.keyword", rgb: [60, 110, 180] }
  },

  // Search box - distinct input field appearance
  searchBox: {
    fg: { rgb: [200, 200, 210] },
    bg: { rgb: [40, 42, 48] }
  },
  searchBoxFocused: {
    fg: { rgb: [255, 255, 255] },
    bg: { theme: "syntax.keyword", rgb: [60, 110, 180] }
  },

  // Status indicators
  statusOk: { fg: { rgb: [100, 200, 120] } },
  statusUpdate: { fg: { rgb: [220, 180, 80] } },
};

// Define pkg-manager mode with arrow key navigation. ↑/↓ step over the
// packages, skipping section headers and spacers — stepping the list would
// land on them — so they are declared dialog-wide shortcuts: they run ahead
// of the focused list instead of after it.
editor.defineMode(
  "pkg-manager",
  [
    ["Up", "pkg_nav_up", "shortcut"],
    ["Down", "pkg_nav_down", "shortcut"],
    ["Return", "pkg_activate"],
    ["Tab", "pkg_next_button"],
    ["S-Tab", "pkg_prev_button"],
    ["Escape", "pkg_back_or_close"],
    ["/", "pkg_search"],
  ],
  true // read-only
);

// Define pkg-detail mode for package details view
editor.defineMode(
  "pkg-detail",
  [
    ["Up", "pkg_scroll_up"],
    ["Down", "pkg_scroll_down"],
    ["Return", "pkg_activate"],
    ["Tab", "pkg_next_button"],
    ["S-Tab", "pkg_prev_button"],
    ["Escape", "pkg_back_or_close"],
  ],
  true // read-only
);

/**
 * Compare two dotted version strings numerically, component by
 * component: negative when `a` sorts before `b`, positive after, zero
 * when equal. A leading `v` is ignored and non-numeric components
 * compare as 0, which is enough to answer "is the registry's version
 * newer than the one on disk" without pulling in a semver parser.
 */
function compareVersions(a: string, b: string): number {
  const parts = (v: string) => v.replace(/^v/, "").split(".").map((n) => parseInt(n, 10) || 0);
  const av = parts(a);
  const bv = parts(b);
  for (let i = 0; i < Math.max(av.length, bv.length); i++) {
    const diff = (av[i] ?? 0) - (bv[i] ?? 0);
    if (diff !== 0) return diff;
  }
  return 0;
}

/**
 * Paths of the plugins currently loaded, refreshed whenever the browser
 * rebuilds its list (`refreshLoadedPlugins`). `null` until first read, which
 * reports nothing as "not loaded" rather than everything.
 */
let loadedPluginPaths: string[] | null = null;

async function refreshLoadedPlugins(): Promise<void> {
  try {
    loadedPluginPaths = (await editor.listPlugins()).map((p) => p.path);
  } catch {
    loadedPluginPaths = null;
  }
}

/**
 * Whether an installed package that carries plugin code has none of it
 * running. The ✓ used to mean only "the files are on disk", so a plugin
 * that failed to load on every start looked as healthy as one that worked.
 */
function packageNotLoaded(pkg: InstalledPackage): boolean {
  if (loadedPluginPaths === null) return false;
  const carriesCode = pkg.type === "plugin"
    || (pkg.type === "bundle" && (pkg.manifest?.fresh?.plugins?.length ?? 0) > 0);
  if (!carriesCode) return false;
  return !loadedPluginPaths.some((p) => isInsideDir(p, pkg.path));
}

/**
 * Build package list from installed and registry data
 */
function buildPackageList(): PackageListItem[] {
  const items: PackageListItem[] = [];

  // Registry entries, keyed by package name, loaded up front so the
  // installed rows below can consult them too — an installed package
  // the registry knows about carries its `latest_version`, which is
  // the one thing that lets `updateAvailable` be answered honestly.
  const registrySynced = isRegistrySynced();
  const registryEntries = new Map<string, RegistryEntry>();
  const pluginRegistry = registrySynced ? loadRegistry("plugins") : null;
  const themeRegistry = registrySynced ? loadRegistry("themes") : null;
  const languageRegistry = registrySynced ? loadRegistry("languages") : null;
  for (const registry of [pluginRegistry, themeRegistry, languageRegistry]) {
    if (!registry) continue;
    for (const [name, entry] of Object.entries(registry.packages)) {
      registryEntries.set(name, entry);
    }
  }

  // Get installed packages
  const installedPlugins = getInstalledPackages("plugin");
  const installedThemes = getInstalledPackages("theme");
  const installedLanguages = getInstalledPackages("language");
  const installedBundles = getInstalledPackages("bundle");
  const installedMap = new Map<string, InstalledPackage>();

  for (const pkg of [...installedPlugins, ...installedThemes, ...installedLanguages, ...installedBundles]) {
    installedMap.set(pkg.name, pkg);
    // The registry entry only speaks for this package if it points where
    // the package was installed from. A same-named entry elsewhere (another
    // registry, or a local copy of a registry package) used to light up a
    // permanent "update available" that Update — which re-installs from the
    // recorded source — could never satisfy.
    const named = registryEntries.get(pkg.name);
    // Installs made before `.fresh-source.json` existed are plain clones:
    // their git remote is the record.
    const installedKey = installedSourceKey(pkg.path)
      ?? (pkg.source ? sourceKey(pkg.source) : null);
    const entry = named !== undefined && installedKey !== null
      && typeof named.repository === "string"
      && installedKey === sourceKey(named.repository)
      ? named
      : undefined;
    // An update is "available" when the registry names a version newer
    // than the one on disk. Packages the registry doesn't list have
    // nothing to compare against — they still get an Update action,
    // which re-installs from their recorded source.
    const latestVersion = entry?.latest_version;
    const updateAvailable = latestVersion !== undefined
      && pkg.version !== "unknown"
      && compareVersions(latestVersion, pkg.version) > 0;
    items.push({
      type: "installed",
      name: pkg.name,
      description: pkg.manifest?.description || entry?.description || "No description",
      version: pkg.version,
      installed: true,
      updateAvailable,
      latestVersion,
      author: pkg.manifest?.author || entry?.author,
      license: pkg.manifest?.license || entry?.license,
      repository: pkg.source,
      keywords: pkg.manifest?.keywords || entry?.keywords,
      packageType: pkg.type,
      notLoaded: packageNotLoaded(pkg),
      installedPackage: pkg,
      registryEntry: entry,
    });
  }

  // Get available packages from registry
  if (pluginRegistry && themeRegistry && languageRegistry) {
    for (const [name, entry] of Object.entries(pluginRegistry.packages)) {
      if (!installedMap.has(name)) {
        items.push({
          type: "available",
          name,
          description: entry.description || "No description",
          version: entry.latest_version || "latest",
          installed: false,
          updateAvailable: false,
          latestVersion: entry.latest_version,
          author: entry.author,
          license: entry.license,
          repository: entry.repository,
          stars: entry.stars,
          downloads: entry.downloads,
          keywords: entry.keywords,
          packageType: "plugin",
          registryEntry: entry,
        });
      }
    }

    for (const [name, entry] of Object.entries(themeRegistry.packages)) {
      if (!installedMap.has(name)) {
        items.push({
          type: "available",
          name,
          description: entry.description || "No description",
          version: entry.latest_version || "latest",
          installed: false,
          updateAvailable: false,
          latestVersion: entry.latest_version,
          author: entry.author,
          license: entry.license,
          repository: entry.repository,
          stars: entry.stars,
          downloads: entry.downloads,
          keywords: entry.keywords,
          packageType: "theme",
          registryEntry: entry,
        });
      }
    }

    // Add language packages from registry
    for (const [name, entry] of Object.entries(languageRegistry.packages)) {
      if (!installedMap.has(name)) {
        items.push({
          type: "available",
          name,
          description: entry.description || "No description",
          version: entry.latest_version || "latest",
          installed: false,
          updateAvailable: false,
          latestVersion: entry.latest_version,
          author: entry.author,
          license: entry.license,
          repository: entry.repository,
          stars: entry.stars,
          downloads: entry.downloads,
          keywords: entry.keywords,
          packageType: "language",
          registryEntry: entry,
        });
      }
    }
  }

  return items;
}

/**
 * Filter items based on current filter and search query
 */
function getFilteredItems(): PackageListItem[] {
  let items = pkgState.items;

  // Apply filter
  switch (pkgState.filter) {
    case "installed":
      items = items.filter(i => i.installed);
      break;
    case "plugins":
      items = items.filter(i => i.packageType === "plugin");
      break;
    case "themes":
      items = items.filter(i => i.packageType === "theme");
      break;
    case "languages":
      items = items.filter(i => i.packageType === "language");
      break;
    case "bundles":
      items = items.filter(i => i.packageType === "bundle");
      break;
  }

  // Apply search (case insensitive). Every word has to match somewhere —
  // the name, the description or a tag — so "highlight todo" finds
  // todo-highlighter instead of nothing.
  if (pkgState.searchQuery) {
    const terms = pkgState.searchQuery.toLowerCase().split(/\s+/).filter((t) => t.length > 0);
    items = items.filter(i => terms.every((term) =>
      i.name.toLowerCase().includes(term) ||
      (i.description && i.description.toLowerCase().includes(term)) ||
      (i.keywords && i.keywords.some(k => k.toLowerCase().includes(term)))
    ));
  }

  // Sort: installed first, then by name
  items.sort((a, b) => {
    if (a.installed !== b.installed) {
      return a.installed ? -1 : 1;
    }
    return a.name.localeCompare(b.name);
  });

  return items;
}

/**
 * Format number with K/M suffix
 */
function formatNumber(n: number | undefined): string {
  if (n === undefined) return "";
  if (n >= 1000000) return (n / 1000000).toFixed(1) + "M";
  if (n >= 1000) return (n / 1000).toFixed(1) + "k";
  return n.toString();
}

// Layout constants
const LIST_WIDTH = 36;
const DETAIL_WIDTH = 50;

/** The list pane's width: 40% of the screen (the layout's split), at most
 *  `LIST_WIDTH`. The rows used to be laid out for `LIST_WIDTH` whatever the
 *  screen, so at 80 columns the version was cut off. */
function listWidth(): number {
  const screen = editor.getScreenSize()?.width ?? 88;
  return Math.max(20, Math.min(LIST_WIDTH, Math.floor(screen * 0.4)));
}

/** The width detail text wraps at: the rest of the screen, at most
 *  `DETAIL_WIDTH`. Lines longer than the pane were cut off, not wrapped. */
function detailWidth(): number {
  const screen = editor.getScreenSize()?.width ?? 88;
  return Math.max(24, Math.min(DETAIL_WIDTH, screen - listWidth() - 3));
}

/**
 * Helper to check if a button is focused
 */
function isButtonFocused(type: FocusTarget["type"], index?: number): boolean {
  if (pkgState.focus.type !== type) return false;
  if (index !== undefined && "index" in pkgState.focus) {
    return pkgState.focus.index === index;
  }
  return true;
}

/**
 * Get action buttons for the selected package
 */
function getActionButtons(): string[] {
  const items = getFilteredItems();
  if (items.length === 0 || pkgState.selectedIndex >= items.length) return [];
  const item = items[pkgState.selectedIndex];

  if (item.installed) {
    // "Update" is offered whenever we know where the package came
    // from, not only when a newer version has been detected: an
    // update is a re-install from the recorded source, which is also
    // what the old "Reinstall" button did, so the two collapse into
    // one action. Gating it on `updateAvailable` is what used to make
    // it unreachable — that flag is only knowable for packages the
    // registry lists a version for.
    const canUpdate = item.installedPackage !== undefined
      && updateSource(item.installedPackage) !== null;
    const actions = canUpdate ? ["Update", "Uninstall"] : ["Uninstall"];
    // A package whose code failed to load when Fresh started says so only
    // in the log; loading it again here puts the error on screen.
    return item.notLoaded ? ["Load", ...actions] : actions;
  } else {
    return ["Install"];
  }
}

/**
 * Word-wrap text to fit within a given width
 */
function wrapText(text: string, maxWidth: number): string[] {
  const words = text.split(/\s+/);
  const lines: string[] = [];
  let currentLine = "";

  for (const word of words) {
    if (currentLine.length + word.length + 1 <= maxWidth) {
      currentLine += (currentLine ? " " : "") + word;
    } else {
      if (currentLine) lines.push(currentLine);
      currentLine = word.length > maxWidth ? word.slice(0, maxWidth - 1) + "…" : word;
    }
  }
  if (currentLine) lines.push(currentLine);
  return lines.length > 0 ? lines : [""];
}

/**
 * Build virtual buffer entries for the package manager (split-view layout)
 */
function utf8ByteLength(str: string): number {
  let bytes = 0;
  for (let i = 0; i < str.length; i++) {
    const code = str.charCodeAt(i);
    if (code < 0x80) {
      bytes += 1;
    } else if (code < 0x800) {
      bytes += 2;
    } else if (code >= 0xD800 && code <= 0xDBFF) {
      // Surrogate pair = 4 bytes, skip low surrogate
      bytes += 4;
      i++;
    } else {
      bytes += 3;
    }
  }
  return bytes;
}

/** A clickable span in the header or detail panel: buffer row, byte columns
 *  `[start, end)`, and what a click there focuses and activates. */
interface ClickTarget {
  row: number;
  start: number;
  end: number;
  focus: FocusTarget;
}
/** Rebuilt with the header; read by the `mouse_click` handler. */
let headerClickTargets: ClickTarget[] = [];
/** Rebuilt with the detail panel; read by the `mouse_click` handler. */
let detailClickTargets: ClickTarget[] = [];

function buildPkgHeaderEntries(): TextPropertyEntry[] {
  const entries: TextPropertyEntry[] = [];
  const targets: ClickTarget[] = [];
  entries.push({ text: " Packages\n", properties: { type: "header" } });
  // Search bar
  const searchFocused = pkgState.focus.type === "search";
  const searchLeft = searchFocused ? "[" : " ";
  const searchRight = searchFocused ? "]" : " ";
  const searchVal = pkgState.searchQuery || "";
  const searchLine = ` Search: ${searchLeft}${searchVal.padEnd(30)}${searchRight}`;
  entries.push({ text: searchLine + "\n", properties: { type: "search-input", focused: searchFocused } });
  targets.push({ row: 1, start: 0, end: utf8ByteLength(searchLine), focus: { type: "search" } });
  // Filter bar. The active filter is marked with `•` so it can be told
  // apart from the focused one (which gets the brackets).
  const filters = ["All", "Installed", "Plugins", "Themes", "Languages", "Bundles"];
  let filterLine = " ";
  for (let i = 0; i < filters.length; i++) {
    const isActive = pkgState.filter === filters[i].toLowerCase();
    const isFocused = pkgState.focus.type === "filter" && pkgState.focus.index === i;
    const lb = isFocused ? "[" : " ";
    const rb = isFocused ? "]" : " ";
    const label = isActive ? `•${filters[i]}` : ` ${filters[i]}`;
    const start = utf8ByteLength(filterLine);
    filterLine += `${lb}${label} ${rb}`;
    targets.push({ row: 2, start, end: utf8ByteLength(filterLine), focus: { type: "filter", index: i } });
    filterLine += " ";
  }
  const syncFocused = pkgState.focus.type === "sync";
  const sl = syncFocused ? "[" : " ";
  const sr = syncFocused ? "]" : " ";
  filterLine += "  ";
  const syncStart = utf8ByteLength(filterLine);
  filterLine += `${sl} Sync ${sr}`;
  targets.push({ row: 2, start: syncStart, end: utf8ByteLength(filterLine), focus: { type: "sync" } });
  entries.push({ text: filterLine + "\n", properties: { type: "filter-bar" } });
  headerClickTargets = targets;
  return entries;
}

/** The one-letter kind tag shown on every row. */
function typeTag(packageType: PackageListItem["packageType"]): string {
  return packageType === "theme" ? "T"
    : packageType === "language" ? "L"
    : packageType === "bundle" ? "B"
    : "P";
}

/** Build the per-row item entries for the package List widget.
 * The list iterates "installed first, then available" to match the
 * existing buffer-render order, so the row's index in this array
 * matches `pkgState.selectedIndex`. The leading `▸` arrow that the
 * old hand-rolled renderer used on the focused row is gone — the
 * List widget paints the selection highlight via `ui.menu_active_bg`
 * which carries the same "this row is selected" signal. Section
 * headers (`INSTALLED (n)` / `AVAILABLE (n)`) are kept as
 * non-selectable rows; selecting them would be a no-op so the list
 * navigation skips them implicitly via the index math. */
interface PkgListRow {
  entry: TextPropertyEntry;
  /** The row's List item key: what the row is, unique in the list.
   * Header and filler rows have fixed keys of their own. */
  key: string;
  /** Index within `getFilteredItems()` if this row is a real
   * package, else -1. The widget's `selectedIndex` is reported
   * back via `widget_event "select"` and we use it to look up
   * the matching package via this map. */
  itemIndex: number;
}

function buildPkgListRows(): PkgListRow[] {
  const items = getFilteredItems();
  const installedItems = items.filter((i) => i.installed);
  const availableItems = items.filter((i) => !i.installed);
  const rows: PkgListRow[] = [];

  if (installedItems.length > 0) {
    rows.push({
      entry: {
        text: `INSTALLED (${installedItems.length})`,
        properties: { type: "section-title" },
      },
      key: "section.installed",
      itemIndex: -1,
    });
    let idx = 0;
    for (const item of installedItems) {
      // Status and kind lead the row. They used to trail it, and the list
      // pane is narrower than the row on an 80-column terminal, so the ↑
      // that says an update is waiting was the first thing cut off.
      const status = item.notLoaded ? "!" : item.updateAvailable ? "↑" : "✓";
      const ver =
        item.version.length > 7 ? item.version.slice(0, 6) + "…" : item.version;
      const nameW = Math.max(8, listWidth() - 16);
      const name =
        item.name.length > nameW ? item.name.slice(0, nameW - 1) + "…" : item.name;
      rows.push({
        entry: {
          text: ` ${status} [${typeTag(item.packageType)}] ${name.padEnd(nameW)} ${ver}`,
          properties: { type: "package-row", installed: true },
        },
        // Installed packages come from four directories, so a plugin and
        // a theme can share a name; the type tells them apart.
        key: `pkg.${item.packageType}.${item.name}`,
        itemIndex: idx,
      });
      idx++;
    }
  }

  if (availableItems.length > 0) {
    if (rows.length > 0) {
      rows.push({
        entry: { text: "", properties: { type: "blank" } },
        key: "blank",
        itemIndex: -1,
      });
    }
    rows.push({
      entry: {
        text: `AVAILABLE (${availableItems.length})`,
        properties: { type: "section-title" },
      },
      key: "section.available",
      itemIndex: -1,
    });
    let idx = installedItems.length;
    for (const item of availableItems) {
      const availNameW = Math.max(8, listWidth() - 10);
      const name =
        item.name.length > availNameW
          ? item.name.slice(0, availNameW - 1) + "…"
          : item.name;
      rows.push({
        entry: {
          text: `   [${typeTag(item.packageType)}] ${name}`,
          properties: { type: "package-row", installed: false },
        },
        // Registries of different kinds can each offer a name. (Installed
        // names are not offered again, so no row here repeats one above.)
        key: `pkg.${item.packageType}.${item.name}`,
        itemIndex: idx,
      });
      idx++;
    }
  }

  if (items.length === 0) {
    rows.push({
      entry: {
        text: pkgState.isLoading ? "Loading..." : "No packages found",
        properties: { type: "empty-state" },
      },
      key: "empty",
      itemIndex: -1,
    });
  }

  return rows;
}

/** Cache the row→item-index lookup so `widget_event "select"` can
 * map the host's reported selection index back to a real package
 * index in O(1) without rebuilding the row array. Refreshed by
 * `renderPkgList` every time the list is re-emitted. */
let pkgListRowCache: PkgListRow[] = [];

function selectedRowToItemIndex(rowIndex: number): number {
  const row = pkgListRowCache[rowIndex];
  return row ? row.itemIndex : -1;
}

function itemIndexToRow(itemIndex: number): number {
  for (let i = 0; i < pkgListRowCache.length; i++) {
    if (pkgListRowCache[i].itemIndex === itemIndex) return i;
  }
  return -1;
}

function renderPkgList(): void {
  if (pkgState.listPanel === null) return;
  const rows = buildPkgListRows();
  pkgListRowCache = rows;
  // Map the plugin's item-index selection to the row-index the List
  // widget understands. -1 falls back to the first selectable row.
  let rowSel = itemIndexToRow(pkgState.selectedIndex);
  if (rowSel < 0) {
    for (let i = 0; i < rows.length; i++) {
      if (rows[i].itemIndex >= 0) {
        rowSel = i;
        break;
      }
    }
  }
  pkgState.listPanel.set(
    list({
      items: rows.map((r) => r.entry),
      itemKeys: rows.map((r) => r.key),
      selectedIndex: rowSel,
      // No `visibleRows`: the List windows itself to the pane's height
      // and scrolls to keep the selection in view.
      key: "pkg-list",
    }),
  );
  // The spec's `selectedIndex` only takes effect on the first mount:
  // `updateWidgetPanel` preserves the host's instance state by design,
  // so every later render leaves the widget's selection wherever it
  // was. State it explicitly instead. Without this, a panel that
  // mounted before the registry finished loading — an empty list, so
  // selection -1 — kept that -1 once the packages arrived, and the
  // first two arrow presses went into catching the widget up rather
  // than moving the selection.
  if (rowSel >= 0) {
    pkgState.listPanel.setSelectedIndex("pkg-list", rowSel);
  }
}

function buildPkgDetailEntries(): TextPropertyEntry[] {
  const items = getFilteredItems();
  const selectedItem = items.length > 0 && pkgState.selectedIndex < items.length
    ? items[pkgState.selectedIndex] : null;
  const entries: TextPropertyEntry[] = [];
  const targets: ClickTarget[] = [];

  if (selectedItem) {
    entries.push({ text: selectedItem.name + "\n", properties: { type: "detail-title" } });
    entries.push({ text: "─".repeat(Math.min(selectedItem.name.length + 2, detailWidth())) + "\n", properties: { type: "detail-sep" } });
    // The kind is on the row for available packages (the `[P]`/`[T]`
    // tag) but nowhere for installed ones, so state it here — it is
    // read straight off the manifest, which every installed package
    // has whether or not a registry lists it.
    let metaLine = `${selectedItem.packageType} • v${selectedItem.version}`;
    if (selectedItem.updateAvailable && selectedItem.latestVersion) {
      metaLine += ` → v${selectedItem.latestVersion}`;
    }
    if (selectedItem.author) metaLine += ` • ${selectedItem.author}`;
    if (selectedItem.license) metaLine += ` • ${selectedItem.license}`;
    for (const line of wrapText(metaLine, detailWidth())) {
      entries.push({ text: line + "\n", properties: { type: "detail-meta" } });
    }
    entries.push({ text: "\n", properties: { type: "blank" } });
    const descText = selectedItem.description || "No description available";
    const descLines = wrapText(descText, detailWidth());
    for (const line of descLines) {
      entries.push({ text: line + "\n", properties: { type: "detail-desc" } });
    }
    entries.push({ text: "\n", properties: { type: "blank" } });
    if (selectedItem.keywords && selectedItem.keywords.length > 0) {
      entries.push({ text: `Tags: ${selectedItem.keywords.slice(0, 4).join(", ")}\n`, properties: { type: "detail-tags" } });
      entries.push({ text: "\n", properties: { type: "blank" } });
    }
    if (selectedItem.repository) {
      let displayUrl = selectedItem.repository.replace(/^https?:\/\//, "").replace(/\.git$/, "");
      // Keep the end: for a path or a monorepo URL that is the part that
      // says which package it is.
      const label = selectedItem.installed ? "From: " : "";
      const room = detailWidth() - label.length;
      if (displayUrl.length > room) displayUrl = "…" + displayUrl.slice(displayUrl.length - room + 1);
      entries.push({ text: label + displayUrl + "\n", properties: { type: "detail-url" } });
      entries.push({ text: "\n", properties: { type: "blank" } });
    }
    // A package offered by a registry other than the default says so, so
    // nobody installs a third party's package thinking it is the official one.
    const registrySource = selectedItem.registryEntry?.registry_source;
    if (registrySource && registrySource !== DEFAULT_REGISTRY) {
      let shown = registrySource.replace(/^https?:\/\//, "");
      const room = detailWidth() - "Registry:  (third-party)".length;
      if (shown.length > room) shown = "…" + shown.slice(shown.length - room + 1);
      entries.push({ text: `Registry: ${shown} (third-party)\n`, properties: { type: "detail-registry" } });
      entries.push({ text: "\n", properties: { type: "blank" } });
    }
    if (selectedItem.notLoaded) {
      for (const line of wrapText("Not running: its plugin code failed to load when Fresh started, or it is disabled. Load tries again and shows any error.", detailWidth())) {
        entries.push({
          text: line + "\n",
          properties: { type: "detail-error" },
          style: { fg: "diagnostics.warning" },
        });
      }
      entries.push({ text: "\n", properties: { type: "blank" } });
    }
    if (pkgState.error) {
      for (const line of wrapText(pkgState.error, detailWidth())) {
        entries.push({
          text: line + "\n",
          properties: { type: "detail-error" },
          style: { fg: "diagnostics.error" },
        });
      }
      entries.push({ text: "\n", properties: { type: "blank" } });
    }
    const actions = getActionButtons();
    let row = entries.reduce((n, e) => n + (e.text.match(/\n/g)?.length ?? 0), 0);
    for (let i = 0; i < actions.length; i++) {
      const focused = pkgState.focus.type === "action" && pkgState.focus.index === i;
      const lb = focused ? "[" : " ";
      const rb = focused ? "]" : " ";
      const text = `${lb} ${actions[i]} ${rb}`;
      entries.push({ text: text + "\n", properties: { type: "action-btn", focused, btnIndex: i } });
      targets.push({ row, start: 0, end: utf8ByteLength(text), focus: { type: "action", index: i } });
      row++;
    }
  } else {
    entries.push({ text: "Select a package\nto view details\n", properties: { type: "empty-state" } });
  }

  detailClickTargets = targets;
  return entries;
}

function renderPkgFooter(): void {
  if (pkgState.footerPanel === null) return;
  let actionLabel = "Select";
  if (pkgState.focus.type === "action") actionLabel = "Activate";
  else if (pkgState.focus.type === "filter") actionLabel = "Filter";
  else if (pkgState.focus.type === "sync") actionLabel = "Sync";
  else if (pkgState.focus.type === "search") actionLabel = "Search";
  // The hint string follows the existing `parseHintString` shape:
  // tokens separated by two spaces, each token is `<keys>:<label>`
  // or `<keys> <label>`. The host's HintBar styles the keys portion
  // with `ui.help_key_fg`.
  const hintString = `↑↓:Navigate  Tab:Next  /:Search  Enter:${actionLabel}  Esc:Close`;
  pkgState.footerPanel.set(hintBar(parseHintString(hintString)));
}

function updatePkgManagerView(): void {
  if (pkgState.groupId === null) return;
  // The item set changes under the selection — the background registry
  // sync lands, a filter narrows it, a package is uninstalled — so pin
  // it back into range before anything renders against it.
  const itemCount = getFilteredItems().length;
  pkgState.selectedIndex = itemCount === 0
    ? 0
    : Math.min(pkgState.selectedIndex, itemCount - 1);
  // Header + detail still flow through the legacy `setPanelContent`
  // path — their UI shape (filter/sync/search inputs in the header,
  // action buttons in the detail) spans cross-panel focus, which
  // is a larger redesign best done together with the §4.1
  // Compositor work. List and footer migrate independently because
  // they don't participate in cross-panel focus.
  editor.setPanelContent(pkgState.groupId, "header", buildPkgHeaderEntries());
  renderPkgList();
  editor.setPanelContent(pkgState.groupId, "detail", buildPkgDetailEntries());
  renderPkgFooter();
}

/**
 * Open the package manager
 */
async function openPackageManager(): Promise<void> {
  if (pkgState.isOpen) {
    // Adopt the group we already own and bring it to the front, rather
    // than stacking a second one. This used to key off `pkgState
    // .bufferId`, which nothing ever assigned (the buffer-group
    // migration left it null), so re-running the command while the
    // manager was open did nothing at all.
    const listBufferId = pkgState.panelBuffers["list"];
    if (typeof listBufferId === "number" && bufferExists(listBufferId)) {
      editor.showBuffer(listBufferId);
      return;
    }
    // The group is gone without us hearing about it. Drop the dead
    // handles and open a new one instead of returning to a UI that no
    // longer exists.
    unmountPkgPanels();
    resetPkgManagerState();
  }

  // Store current buffer
  pkgState.sourceBufferId = editor.getActiveBufferId();
  pkgState.splitId = editor.getActiveSplitId();

  // Reset state
  pkgState.filter = "all";
  pkgState.searchQuery = "";
  pkgState.selectedIndex = 0;
  pkgState.focus = { type: "list" };
  pkgState.error = null;

  // Build package list immediately with installed packages and cached registry
  await refreshLoadedPlugins();
  pkgState.items = buildPackageList();
  // With nothing installed and no cached registry the first paint has
  // no rows at all. Say so, rather than claiming "No packages found"
  // while the background sync below is still fetching them.
  pkgState.isLoading = !isRegistrySynced();

  // Create buffer group with layout:
  // vertical: [header(fixed 4), horizontal: [list, detail], footer(fixed 1)]
  const layout = JSON.stringify({
    type: "split",
    direction: "v",
    ratio: 0.1,
    first: { type: "fixed", id: "header", height: 3 },
    // ^ 3 rows: title, search, filter bar
    second: {
      type: "split",
      direction: "v",
      ratio: 0.9,
      first: {
        type: "split",
        direction: "h",
        ratio: 0.4,
        // The list is a List widget that windows itself to the pane;
        // the buffer under it does not scroll (`scrollable: false` is
        // what makes the pane's panel a described one). The detail is
        // plain panel content and scrolls as a buffer.
        first: { type: "scrollable", id: "list", scrollable: false },
        second: { type: "scrollable", id: "detail" },
      },
      second: { type: "fixed", id: "footer", height: 1 },
    },
  });

  const groupResult = await editor.createBufferGroup("*Packages*", "pkg-manager", layout);
  pkgState.groupId = groupResult.groupId;
  pkgState.panelBuffers = groupResult.panels;
  pkgState.isOpen = true;

  // Mount widget panels for the list and footer. Header / detail
  // still use `setPanelContent` (see `updatePkgManagerView`).
  const listBufferId = pkgState.panelBuffers["list"];
  if (typeof listBufferId === "number") {
    pkgState.listPanel = new WidgetPanel(listBufferId);
  }
  const footerBufferId = pkgState.panelBuffers["footer"];
  if (typeof footerBufferId === "number") {
    pkgState.footerPanel = new WidgetPanel(footerBufferId);
  }

  // Set initial content for all panels
  updatePkgManagerView();

  // Sync registry in background and update view when done
  // User can still interact with installed packages during sync
  syncRegistry()
    .then(() => {
      if (pkgState.isOpen) {
        pkgState.isLoading = false;
        pkgState.items = buildPackageList();
        updatePkgManagerView();
      }
    })
    // Detached, so it needs its own catch: an unhandled rejection here
    // takes down the plugin runtime, and the browser is perfectly
    // usable for installed packages without the registry.
    .catch((e) => {
      editor.warn(`[pkg] Background registry sync failed: ${e}`);
      if (pkgState.isOpen) {
        pkgState.isLoading = false;
        updatePkgManagerView();
      }
    });
}

/** Whether `bufferId` is still a live buffer. */
function bufferExists(bufferId: number): boolean {
  return editor.listBuffers().some((b) => b.id === bufferId);
}

/**
 * Unmount the widget panels the manager owns.
 *
 * The host keys panels by (plugin, panel id) and is never told that a
 * panel's buffer went away, so a panel that is merely dropped on the
 * plugin side stays registered against a dead buffer for the rest of
 * the session. Closing the buffer group is not an unmount; only this
 * is.
 */
function unmountPkgPanels(): void {
  pkgState.listPanel?.unmount();
  pkgState.footerPanel?.unmount();
  pkgState.listPanel = null;
  pkgState.footerPanel = null;
  pkgListRowCache = [];
}

/** Drop every handle into a package-manager UI that no longer exists. */
function resetPkgManagerState(): void {
  pkgState.isOpen = false;
  pkgState.groupId = null;
  pkgState.panelBuffers = {};
  pkgState.splitId = null;
  pkgState.sourceBufferId = null;
  pkgState.error = null;
}

/**
 * Close the package manager
 */
function closePackageManager(): void {
  if (!pkgState.isOpen) return;

  const groupId = pkgState.groupId;
  const sourceBufferId = pkgState.sourceBufferId;
  const splitId = pkgState.splitId;

  // Unmount before the buffers go, and clear the state before the
  // close fires `buffer_closed` for each panel — by then there is
  // nothing left for `pkg_buffer_closed` to tear down, so the two
  // teardown routes can't trip over each other.
  unmountPkgPanels();
  resetPkgManagerState();

  if (groupId !== null) {
    editor.closeBufferGroup(groupId);
  }

  // Restore previous buffer if possible
  if (sourceBufferId !== null && splitId !== null) {
    editor.showBuffer(sourceBufferId);
  }
}

/**
 * Tear down when a panel buffer is closed by the editor rather than by
 * `pkg_back_or_close`: the group tab's ×, File → Close Buffer, or a
 * split going away.
 *
 * Without this the state stays "open" pointing at dead buffer ids, and
 * because the open path then takes its adopt branch, `Package:
 * Packages` never opens again for the rest of the session.
 */
function pkg_buffer_closed(data: { buffer_id: number }): void {
  if (!pkgState.isOpen) return;
  const isOurs = Object.values(pkgState.panelBuffers).some(
    (id) => id === data.buffer_id,
  );
  if (!isOurs) return;
  unmountPkgPanels();
  resetPkgManagerState();
}
registerHandler("pkg_buffer_closed", pkg_buffer_closed);
editor.on("buffer_closed", "pkg_buffer_closed");

/**
 * Get all focusable elements in order for Tab navigation
 */
function getFocusOrder(): FocusTarget[] {
  const order: FocusTarget[] = [
    { type: "search" },
    { type: "filter", index: 0 },  // All
    { type: "filter", index: 1 },  // Installed
    { type: "filter", index: 2 },  // Plugins
    { type: "filter", index: 3 },  // Themes
    { type: "filter", index: 4 },  // Languages
    { type: "filter", index: 5 },  // Bundles
    { type: "sync" },
    { type: "list" },
  ];

  // Add action buttons for selected package
  const actions = getActionButtons();
  for (let i = 0; i < actions.length; i++) {
    order.push({ type: "action", index: i });
  }

  return order;
}

/**
 * Find current focus index in the focus order
 */
function getCurrentFocusIndex(): number {
  const order = getFocusOrder();
  for (let i = 0; i < order.length; i++) {
    const target = order[i];
    if (target.type === pkgState.focus.type) {
      if ("index" in target && "index" in pkgState.focus) {
        if (target.index === pkgState.focus.index) return i;
      } else if (!("index" in target) && !("index" in pkgState.focus)) {
        return i;
      }
    }
  }
  return 6; // Default to list
}

// Navigation commands

/**
 * Move the list selection by `delta` packages.
 *
 * The plugin owns the selection and pushes it to the List widget
 * (`renderPkgList`), rather than forwarding the arrow key and adopting
 * whichever row the host lands on. That indirection is what made Down
 * look dead: the widget's rows include non-selectable section headers
 * and a spacer, and its instance state survives every re-render, so a
 * key press could move the widget's highlight without moving
 * `pkgState.selectedIndex` at all. Counting in packages makes one
 * press move the selection by exactly one package, every time.
 */
function moveSelection(delta: number): void {
  pkgState.focus = { type: "list" };
  const items = getFilteredItems();
  if (items.length === 0) return;
  const next = Math.min(
    items.length - 1,
    Math.max(0, pkgState.selectedIndex + delta),
  );
  if (next === pkgState.selectedIndex) return;
  pkgState.selectedIndex = next;
  // The error belongs to the package it happened on.
  pkgState.error = null;
  updatePkgManagerView();
}

function pkg_nav_up(): void {
  if (!pkgState.isOpen) return;
  moveSelection(-1);
}
registerHandler("pkg_nav_up", pkg_nav_up);

function pkg_nav_down(): void {
  if (!pkgState.isOpen) return;
  moveSelection(1);
}
registerHandler("pkg_nav_down", pkg_nav_down);

editor.on("widget_event", (data) => {
  if (
    pkgState.listPanel === null ||
    data.panel_id !== pkgState.listPanel.id()
  ) {
    return;
  }
  if (data.event_type === "select") {
    const rowIdx =
      typeof data.payload?.index === "number" ? data.payload.index : -1;
    if (rowIdx < 0) return;
    const itemIdx = selectedRowToItemIndex(rowIdx);
    if (itemIdx < 0) {
      // A click landed on a section header or the blank spacer between
      // sections. Those aren't packages, so put the highlight back on
      // the selected one instead of leaving it parked on a row the
      // detail panel has nothing to say about.
      const rowSel = itemIndexToRow(pkgState.selectedIndex);
      if (rowSel >= 0) {
        pkgState.listPanel?.setSelectedIndex("pkg-list", rowSel);
      }
      return;
    }
    if (itemIdx === pkgState.selectedIndex) return;
    pkgState.selectedIndex = itemIdx;
    pkgState.focus = { type: "list" };
    // The error belongs to the package it happened on.
    pkgState.error = null;
    // Re-render header/detail to reflect the new selection;
    // the list itself is already updated by the host (we don't
    // need to call renderPkgList again).
    if (pkgState.groupId !== null) {
      editor.setPanelContent(pkgState.groupId, "header", buildPkgHeaderEntries());
      editor.setPanelContent(pkgState.groupId, "detail", buildPkgDetailEntries());
    }
    renderPkgFooter();
    return;
  }
  if (data.event_type === "activate") {
    pkg_activate().catch((e) => packageFailure(`Package action failed: ${e}`));
    return;
  }
});

// Clicks on the header (search, filters, Sync) and on the detail panel's
// action buttons. Only the list rows were clickable before: the rest is
// panel text, which the host does not turn into widgets.
editor.on("mouse_click", (data) => {
  if (!pkgState.isOpen || data.button !== "left") return;
  if (data.buffer_id === null || data.buffer_row === null || data.buffer_col === null) return;
  const targets = data.buffer_id === pkgState.panelBuffers["header"] ? headerClickTargets
    : data.buffer_id === pkgState.panelBuffers["detail"] ? detailClickTargets
    : null;
  if (!targets) return;
  const hit = targets.find((t) =>
    t.row === data.buffer_row && data.buffer_col! >= t.start && data.buffer_col! < t.end
  );
  if (!hit) return;
  pkgState.focus = hit.focus;
  updatePkgManagerView();
  // Detached from the event, so it carries its own catch: an unhandled
  // rejection is fatal to the plugin runtime.
  pkg_activate().catch((e) => packageFailure(`Package action failed: ${e}`));
});

function pkg_next_button() : void {
  if (!pkgState.isOpen) return;

  const order = getFocusOrder();
  const currentIdx = getCurrentFocusIndex();
  const nextIdx = (currentIdx + 1) % order.length;
  pkgState.focus = order[nextIdx];
  updatePkgManagerView();
}
registerHandler("pkg_next_button", pkg_next_button);

function pkg_prev_button() : void {
  if (!pkgState.isOpen) return;

  const order = getFocusOrder();
  const currentIdx = getCurrentFocusIndex();
  const prevIdx = (currentIdx - 1 + order.length) % order.length;
  pkgState.focus = order[prevIdx];
  updatePkgManagerView();
}
registerHandler("pkg_prev_button", pkg_prev_button);

/**
 * Run one of the browser's package actions, refreshing the list
 * afterwards and keeping any failure on screen in the detail panel.
 * The action's own progress messages still go to the status bar.
 */
async function runPackageAction(
  run: () => Promise<boolean>,
): Promise<boolean> {
  pkgState.error = null;
  lastPackageError = null;
  const selectedName = getFilteredItems()[pkgState.selectedIndex]?.name;
  const ok = await run();
  if (!ok) {
    pkgState.error = lastPackageError ?? "Action failed";
  }
  await refreshLoadedPlugins();
  pkgState.items = buildPackageList();
  // Keep the selection on the same package. The list is ordered
  // installed-first, so installing one moves it up past every
  // available entry and a positional index would land on something
  // else. A package that is gone (uninstalled) leaves the index where
  // it was, which `updatePkgManagerView` clamps into range.
  if (selectedName !== undefined) {
    const idx = getFilteredItems().findIndex((i) => i.name === selectedName);
    if (idx >= 0) {
      pkgState.selectedIndex = idx;
    }
  }
  return ok;
}

/**
 * Re-read what is installed and repaint, if the browser is open.
 *
 * Installs and removals started from outside the browser's own action
 * buttons — `Package: Install from URL`, the registry finder, the
 * Update / Remove finders — otherwise leave it showing the package set
 * from when it was opened, so a package just installed from a URL
 * doesn't appear until the browser is closed and reopened.
 */
function refreshPackageManagerIfOpen(): void {
  if (!pkgState.isOpen) return;
  pkgState.items = buildPackageList();
  updatePkgManagerView();
  // Then again once the loaded-plugin list is current, for the "!" marks.
  void refreshLoadedPlugins().then(() => {
    if (!pkgState.isOpen) return;
    pkgState.items = buildPackageList();
    updatePkgManagerView();
  });
}

async function pkg_activate() : Promise<void> {
  if (!pkgState.isOpen) return;

  const focus = pkgState.focus;

  // Handle filter button activation
  if (focus.type === "filter") {
    const filters = ["all", "installed", "plugins", "themes", "languages", "bundles"] as const;
    pkgState.filter = filters[focus.index];
    pkgState.selectedIndex = 0;
    pkgState.error = null;
    pkgState.items = buildPackageList();
    updatePkgManagerView();
    return;
  }

  // Handle sync button
  if (focus.type === "sync") {
    await syncRegistry();
    pkgState.items = buildPackageList();
    updatePkgManagerView();
    return;
  }

  // Handle search button - open search prompt with current query
  if (focus.type === "search") {
    pkg_search();
    return;
  }

  // Handle list selection - move focus to action buttons
  if (focus.type === "list") {
    const items = getFilteredItems();
    if (items.length === 0) {
      if (!isRegistrySynced()) {
        await syncRegistry();
        pkgState.items = buildPackageList();
        updatePkgManagerView();
      }
      return;
    }
    // Move focus to action button
    pkgState.focus = { type: "action", index: 0 };
    updatePkgManagerView();
    return;
  }

  // Handle action button activation
  if (focus.type === "action") {
    const items = getFilteredItems();
    if (items.length === 0 || pkgState.selectedIndex >= items.length) return;

    const item = items[pkgState.selectedIndex];
    const actions = getActionButtons();
    const actionName = actions[focus.index];

    const installedPackage = item.installedPackage;
    // After a successful install or update, focus goes back to the list.
    // It used to stay on the first action button — which, once a package
    // is installed, is Update — so the next Enter reinstalled it.
    if (actionName === "Load" && installedPackage) {
      if (await runPackageAction(() => loadInstalledPackage(installedPackage))) {
        pkgState.focus = { type: "list" };
      }
      updatePkgManagerView();
    } else if (actionName === "Update" && installedPackage) {
      if (await runPackageAction(() => updatePackage(installedPackage))) {
        pkgState.focus = { type: "list" };
      }
      updatePkgManagerView();
    } else if (actionName === "Uninstall" && installedPackage) {
      // Reached by Tab from the list and run by Enter, so ask first; the
      // answer arrives as a `confirm_result`.
      confirmUninstall(installedPackage);
    } else if (actionName === "Install") {
      const installUrl = item.registryEntry?.repository ?? item.repository;
      if (installUrl) {
        if (await runPackageAction(() =>
          installPackage(installUrl, item.name, item.packageType)
        )) {
          pkgState.focus = { type: "list" };
        }
      } else {
        pkgState.error = `Cannot install ${item.name}: no source URL`;
      }
      updatePkgManagerView();
    }
  }
}
registerHandler("pkg_activate", pkg_activate);

const UNINSTALL_POPUP_ID = "pkg-uninstall-confirm";
/** The package the open uninstall confirmation is about. */
let pendingUninstall: InstalledPackage | null = null;

/** Ask before uninstalling, in the editor's own confirmation dialog: a card
 *  in the middle of the screen. The corner popup this used was easy to
 *  miss, and a key typed while it was up went to the list instead. The
 *  dialog opens on Cancel (Uninstall is marked destructive) and Esc picks
 *  Cancel too, so a stray Enter keeps the package. */
function confirmUninstall(pkg: InstalledPackage): void {
  pendingUninstall = pkg;
  const inUse = pkg.type === "theme" && themeInUse(pkg);
  editor.showConfirm({
    id: UNINSTALL_POPUP_ID,
    title: `Uninstall ${pkg.name}?`,
    message: `${pkg.name} will be moved to the system trash.`,
    detail: inUse
      ? "It is the current theme: Fresh will use the default theme from the next start."
      : undefined,
    buttons: [
      { id: "uninstall", label: `Uninstall ${pkg.name}`, destructive: true },
      { id: "cancel", label: "Cancel" },
    ],
  });
}

/** The names a theme package's themes are selected by: those its manifest
 *  lists, and those of the theme files in it (a package may list none and
 *  leave Fresh to find them). */
function packageThemeNames(pkg: InstalledPackage): string[] {
  const names = (pkg.manifest?.fresh?.themes ?? []).map((t) => t.name);
  for (const entry of fsLocal.readDir(pkg.path)) {
    if (!entry.is_file || !entry.name.endsWith(".json")) continue;
    if (entry.name === "package.json" || entry.name.startsWith(".")) continue;
    const theme = readJsonFile<{ name?: unknown }>(editor.pathJoin(pkg.path, entry.name));
    if (typeof theme?.name === "string") names.push(theme.name);
  }
  return names;
}

/** Whether the configured theme comes from this theme package. */
function themeInUse(pkg: InstalledPackage): boolean {
  const config = editor.getConfig() as Record<string, unknown>;
  const theme = typeof config?.theme === "string" ? config.theme : "";
  if (!theme) return false;
  if (theme.startsWith(`pkg/${editor.pathBasename(pkg.path)}/`)) return true;
  const fromUrl = pkg.installedFrom ? sourceKey(pkg.installedFrom) : null;
  const themeNames = packageThemeNames(pkg);
  // A theme selected by URL, e.g. `https://github.com/u/themes#dark`.
  const hash = theme.indexOf("#");
  if (fromUrl && hash > 0 && themeNames.includes(theme.slice(hash + 1))) {
    return sourceKey(theme.slice(0, hash)) === fromUrl.split("#")[0];
  }
  return false;
}

editor.on("confirm_result", async (data) => {
  if (data.id !== UNINSTALL_POPUP_ID) return;
  const pkg = pendingUninstall;
  pendingUninstall = null;
  if (data.button_id !== "uninstall" || !pkg) {
    editor.setStatus("Uninstall cancelled");
    return;
  }
  // The handler's promise is detached, so it carries its own catch: an
  // unhandled rejection is fatal to the plugin runtime.
  try {
    await runPackageAction(() => removePackage(pkg));
  } catch (e) {
    packageFailure(`Failed to remove ${pkg.name}: ${e}`);
  }
  if (!pkgState.isOpen) return;
  const newItems = getFilteredItems();
  pkgState.selectedIndex = Math.min(pkgState.selectedIndex, Math.max(0, newItems.length - 1));
  pkgState.focus = { type: "list" };
  updatePkgManagerView();
});

function pkg_back_or_close() : void {
  if (!pkgState.isOpen) return;

  // If focus is on action buttons, go back to list
  if (pkgState.focus.type === "action") {
    pkgState.focus = { type: "list" };
    updatePkgManagerView();
    return;
  }

  // Otherwise close
  closePackageManager();
}
registerHandler("pkg_back_or_close", pkg_back_or_close);

function pkg_scroll_up() : void {
  // Just move cursor up in detail view
  editor.executeAction("move_up");
}
registerHandler("pkg_scroll_up", pkg_scroll_up);

function pkg_scroll_down() : void {
  // Just move cursor down in detail view
  editor.executeAction("move_down");
}
registerHandler("pkg_scroll_down", pkg_scroll_down);

/** The query when the search prompt opened, restored if it is cancelled. */
let searchBeforePrompt = "";

function pkg_search() : void {
  if (!pkgState.isOpen) return;
  searchBeforePrompt = pkgState.searchQuery;

  // Pre-fill with current search query so typing replaces it
  if (pkgState.searchQuery) {
    editor.startPromptWithInitial("Search packages: ", "pkg-search", pkgState.searchQuery);
  } else {
    editor.startPrompt("Search packages: ", "pkg-search");
  }
}
registerHandler("pkg_search", pkg_search);



// Filter as the query is typed: the list and the header's Search field
// follow every keystroke instead of waiting for Enter.
editor.on("prompt_changed", (args) => {
  if (args.prompt_type !== "pkg-search" || !pkgState.isOpen) return;
  pkgState.searchQuery = args.input.trim();
  pkgState.selectedIndex = 0;
  updatePkgManagerView();
});

editor.on("prompt_cancelled", (args) => {
  if (args.prompt_type !== "pkg-search" || !pkgState.isOpen) return;
  pkgState.searchQuery = searchBeforePrompt;
  pkgState.selectedIndex = 0;
  updatePkgManagerView();
});

editor.on("prompt_confirmed", (args) => {
  if (args.prompt_type !== "pkg-search") return true;

  pkgState.searchQuery = args.input.trim();
  pkgState.selectedIndex = 0;
  pkgState.focus = { type: "list" };
  updatePkgManagerView();

  return true;
});


editor.on("resize", () => {
  if (!pkgState.isOpen) return;
  const viewport = editor.getViewport();
  if (viewport) {
    pkgState.viewportHeight = viewport.height;
  }
  updatePkgManagerView();
});

// Legacy Finder-based UI (kept for backwards compatibility)
const registryFinder = new Finder<[string, RegistryEntry]>(editor, {
  id: "pkg-registry",
  format: ([name, entry]) => ({
    id: name,
    label: name,
    description: entry.description,
    metadata: { name, entry }
  }),
  preview: false,
  maxResults: 100,
  onSelect: async ([name, entry]) => {
    await installPackage(entry.repository, name, "plugin");
    refreshPackageManagerIfOpen();
  }
});

// =============================================================================
// Commands
// =============================================================================

/**
 * Browse and install plugins from registry
 */
async function pkg_install_plugin() : Promise<void> {
  editor.debug("[pkg] pkg_install_plugin called");
  try {
    // Always sync registry to ensure latest plugins are available
    await syncRegistry();

    const registry = loadRegistry("plugins");
    editor.debug(`[pkg] loaded registry with ${Object.keys(registry.packages).length} packages`);
    const entries = Object.entries(registry.packages);
    editor.debug(`[pkg] entries.length = ${entries.length}`);

    if (entries.length === 0) {
      editor.debug("[pkg] No plugins found, setting status");
      editor.setStatus("No plugins in registry (registry may be empty)");
      editor.debug("[pkg] setStatus called");
      return;
    }
    editor.debug("[pkg] About to show finder");

    registryFinder.prompt({
      title: "Install Plugin:",
      source: {
        mode: "filter",
        load: async () => entries
      }
    });
  } catch (e) {
    editor.debug(`[pkg] Error in pkg_install_plugin: ${e}`);
    editor.setStatus(`Error: ${e}`);
  }
}
registerHandler("pkg_install_plugin", pkg_install_plugin);

/**
 * Browse and install themes from registry
 */
async function pkg_install_theme() : Promise<void> {
  editor.debug("[pkg] pkg_install_theme called");
  try {
    // Always sync registry to ensure latest themes are available
    await syncRegistry();

    const registry = loadRegistry("themes");
    editor.debug(`[pkg] loaded registry with ${Object.keys(registry.packages).length} themes`);
    const entries = Object.entries(registry.packages);

    if (entries.length === 0) {
      editor.setStatus("No themes in registry (registry may be empty)");
      return;
    }

    registryFinder.prompt({
      title: "Install Theme:",
      source: {
        mode: "filter",
        load: async () => entries
      }
    });
  } catch (e) {
    editor.debug(`[pkg] Error in pkg_install_theme: ${e}`);
    editor.setStatus(`Error: ${e}`);
  }
}
registerHandler("pkg_install_theme", pkg_install_theme);

// =============================================================================
// Install from URL dialog
// =============================================================================

/**
 * `Package: Install from URL` opens a dialog rather than a one-line prompt:
 * the prompt had room to name what it accepts but not to show it, and an
 * error came back in a second dialog that hid the URL it was about. Here the
 * field, the forms it accepts, the progress and the error share one frame,
 * so a failed install can be corrected and retried in place.
 *
 * It is built from the widget toolkit's own parts — a native modal frame, a
 * form field, captioned rows on the form's grid, label roles for the note
 * and the error — so the host lays it out, styles it from the theme and
 * sizes it to its rows. A small terminal gets a compact form without the
 * examples, and a resize lays it out again.
 */
const INSTALL_URL_PANEL = 0x706b6775; // "pkgu"
const INSTALL_URL_MODE = "pkg-install-url-dialog";
const INSTALL_URL_FIELD = "pkg-install-url-field";

/** What each accepted form looks like. Shown, not filled in: only real
 *  sources would make sense to click, and most of these are patterns. */
const INSTALL_URL_EXAMPLES: Array<[string, string]> = [
  ["Git repository", "https://github.com/user/fresh-plugin"],
  ["GitHub folder", "https://github.com/sinelaw/fresh-plugins/tree/main/scansion"],
  ["Folder in a repo", "https://github.com/user/repo#path/to/package"],
  ["Theme file", "https://example.com/my-theme.json"],
  ["Local folder", "~/src/my-plugin"],
];
const INSTALL_URL_INTRO =
  "Install a plugin, theme, language pack or bundle that isn't in the registry.";

interface InstallUrlDialog {
  panel: FloatingWidgetPanel;
  url: string;
  busy: boolean;
  /** Why the last install failed. */
  error: string | null;
  /** What to enter, after Install with nothing in the field. Nothing was
   *  tried, so it is not an install failure. */
  hint: string | null;
  compact: boolean;
}
let installUrlDialog: InstallUrlDialog | null = null;

/** The width the dialog asks for: up to 84 columns, less on a narrow
 *  terminal. Its height is the host's: a centred panel is as tall as its
 *  rows (`heightPct` only caps it). Small terminals get the compact form,
 *  without the examples. */
function installUrlLayout(): { widthPct: number; compact: boolean } {
  const screen = editor.getScreenSize();
  const sw = Math.max(1, screen?.width ?? 100);
  const sh = Math.max(1, screen?.height ?? 30);
  const width = Math.max(Math.min(sw, 36), Math.min(84, sw - 4));
  return {
    widthPct: Math.min(100, Math.ceil((width * 100) / sw)),
    compact: sh < 24 || width < 60,
  };
}

/** The form's label column: the field and the examples share it, so their
 *  values line up under one another. */
const INSTALL_URL_LABEL_WIDTH = Math.max(
  "Source".length,
  ...INSTALL_URL_EXAMPLES.map(([kind]) => kind.length),
);

function installUrlSpec(d: InstallUrlDialog, compact: boolean): WidgetSpec {
  const children: WidgetSpec[] = [
    label(INSTALL_URL_INTRO, { wrap: true }),
    spacer(0),
    text({
      key: INSTALL_URL_FIELD,
      label: "Source",
      // The wide column is for lining up with the examples; without them
      // it would only take room from the field.
      labelWidth: compact ? "Source".length : INSTALL_URL_LABEL_WIDTH,
      value: d.url,
      cursorByte: d.url.length,
      placeholder: "a URL or a folder path",
      fullWidth: true,
      readOnly: d.busy,
    }),
  ];
  if (compact) {
    children.push(label(
      "e.g. github.com/user/repo or ~/my-plugin",
      { role: "note", wrap: true },
    ));
  } else {
    children.push(spacer(0), divider({ title: "Examples" }));
    for (const [kind, example] of INSTALL_URL_EXAMPLES) {
      children.push(label(example, {
        caption: kind,
        labelWidth: INSTALL_URL_LABEL_WIDTH,
        role: "note",
        elide: "tail",
      }));
    }
  }
  if (d.busy) {
    children.push(spacer(0), label("Installing…", { role: "note" }));
  } else if (d.error) {
    children.push(
      spacer(0),
      label("Install failed", { role: "error" }),
      label(d.error, { wrap: true }),
    );
  } else if (d.hint) {
    children.push(spacer(0), label(d.hint, { role: "warning", wrap: true }));
  }
  children.push(
    spacer(0),
    endRow(
      button("Cancel", { key: "pkg-install-url-cancel", hint: "Esc" }),
      spacer(1),
      button(d.busy ? "Installing…" : "Install", {
        key: "pkg-install-url-ok",
        intent: "primary",
        hint: "Enter",
        disabled: d.busy,
      }),
    ),
  );
  return col(...children);
}

/** Mount the dialog for the current terminal: on open, and again on a
 *  resize, which changes its width and may switch its layout. */
function mountInstallUrlDialog(d: InstallUrlDialog): void {
  const layout = installUrlLayout();
  d.compact = layout.compact;
  const focus = d.panel.focusKey() || INSTALL_URL_FIELD;
  d.panel.mount(installUrlSpec(d, layout.compact), {
    widthPct: layout.widthPct,
    heightPct: 90,
    focusMarker: true,
    labelAlign: "right",
    title: "Install from URL",
    closable: true,
    mode: INSTALL_URL_MODE,
  });
  editor.floatingPanelControl(d.panel.id(), "fullscreen", 1);
  d.panel.setFocusKey(focus);
}

/** Show a change of state. An update keeps what was typed and where focus
 *  is; the panel grows or shrinks to its rows by itself. */
function renderInstallUrlDialog(d: InstallUrlDialog): void {
  d.panel.update(installUrlSpec(d, d.compact));
}

function pkg_install_url(): void {
  if (installUrlDialog) {
    installUrlDialog.panel.setFocusKey(INSTALL_URL_FIELD);
    return;
  }
  installUrlDialog = {
    panel: new FloatingWidgetPanel(INSTALL_URL_PANEL),
    url: "",
    busy: false,
    error: null,
    hint: null,
    compact: false,
  };
  mountInstallUrlDialog(installUrlDialog);
  installUrlDialog.panel.setFocusKey(INSTALL_URL_FIELD);
}
registerHandler("pkg_install_url", pkg_install_url);

function closeInstallUrlDialog(): void {
  installUrlDialog?.panel.unmount();
  installUrlDialog = null;
}

async function submitInstallUrl(): Promise<void> {
  const d = installUrlDialog;
  if (!d || d.busy) return;
  const url = d.url.trim();
  if (!url) {
    d.error = null;
    d.hint = "Paste a git URL, a GitHub folder link or a theme file URL, or type a folder path.";
    renderInstallUrlDialog(d);
    d.panel.setFocusKey(INSTALL_URL_FIELD);
    return;
  }
  d.busy = true;
  d.error = null;
  d.hint = null;
  renderInstallUrlDialog(d);
  d.panel.setFocusKey("pkg-install-url-cancel");

  lastPackageError = null;
  let ok = false;
  try {
    ok = await installPackage(url);
  } catch (e) {
    packageFailure(`Install failed: ${e}`);
  }
  // A package installed from a URL is an installed package like any
  // other; if the browser is open it belongs in the list now, not
  // after a close and reopen.
  refreshPackageManagerIfOpen();

  // Closed while it ran: the status bar has the outcome.
  if (installUrlDialog !== d) return;
  if (ok) {
    closeInstallUrlDialog();
    return;
  }
  d.busy = false;
  d.error = lastPackageError ?? "The package could not be installed.";
  renderInstallUrlDialog(d);
  d.panel.setFocusKey(INSTALL_URL_FIELD);
}

registerHandler("pkg_install_url_submit", () => {
  // Detached from the key, so it carries its own catch: an unhandled
  // rejection is fatal to the plugin runtime.
  submitInstallUrl().catch((e) => packageFailure(`Install failed: ${e}`));
});
editor.defineMode(INSTALL_URL_MODE, [["Enter", "pkg_install_url_submit"]], true, true);

editor.on("widget_event", (e) => {
  const d = installUrlDialog;
  if (!d || e.panel_id !== d.panel.id()) return;
  if (e.event_type === "cancel") {
    // Esc or [×]: the host has already taken the panel down.
    installUrlDialog = null;
    return;
  }
  if (e.event_type === "change" && e.widget_key === INSTALL_URL_FIELD) {
    d.url = String(e.payload?.value ?? "");
    if (d.error || d.hint) {
      // Editing answers the error.
      d.error = null;
      d.hint = null;
      renderInstallUrlDialog(d);
    }
    return;
  }
  if (e.event_type === "activate" && e.widget_key === "pkg-install-url-ok") {
    submitInstallUrl().catch((err) => packageFailure(`Install failed: ${err}`));
  } else if (e.event_type === "activate" && e.widget_key === "pkg-install-url-cancel") {
    closeInstallUrlDialog();
  }
});

editor.on("resize", () => {
  if (installUrlDialog) mountInstallUrlDialog(installUrlDialog);
});



/**
 * Open the package manager UI
 */
async function pkg_list() : Promise<void> {
  await openPackageManager();
}
registerHandler("pkg_list", pkg_list);

/**
 * Update all packages
 */
async function pkg_update_all() : Promise<void> {
  await updateAllPackages();
  refreshPackageManagerIfOpen();
}
registerHandler("pkg_update_all", pkg_update_all);

/**
 * Update a specific package
 */
function pkg_update() : void {
  const all = getAllInstalledPackages();

  if (all.length === 0) {
    editor.setStatus("No packages installed");
    return;
  }

  const finder = new Finder<InstalledPackage>(editor, {
    id: "pkg-update",
    format: (pkg) => ({
      id: `${pkg.type}:${pkg.name}`,
      label: pkg.name,
      description: `${pkg.type} | ${pkg.version}${pkg.localSource ? " (local)" : ""}`,
      metadata: pkg
    }),
    preview: false,
    onSelect: async (pkg) => {
      await updatePackage(pkg);
      refreshPackageManagerIfOpen();
    }
  });

  finder.prompt({
    title: "Update Package:",
    source: {
      mode: "filter",
      load: async () => all
    }
  });
}
registerHandler("pkg_update", pkg_update);

/**
 * Remove a package
 */
function pkg_remove() : void {
  const all = getAllInstalledPackages();

  if (all.length === 0) {
    editor.setStatus("No packages installed");
    return;
  }

  const finder = new Finder<InstalledPackage>(editor, {
    id: "pkg-remove",
    format: (pkg) => ({
      id: `${pkg.type}:${pkg.name}`,
      label: pkg.name,
      description: `${pkg.type} | ${pkg.version}`,
      metadata: pkg
    }),
    preview: false,
    onSelect: async (pkg) => {
      await removePackage(pkg);
      refreshPackageManagerIfOpen();
    }
  });

  finder.prompt({
    title: "Remove Package:",
    source: {
      mode: "filter",
      load: async () => all
    }
  });
}
registerHandler("pkg_remove", pkg_remove);

/**
 * Sync registry
 */
async function pkg_sync() : Promise<void> {
  await syncRegistry();
}
registerHandler("pkg_sync", pkg_sync);

/**
 * Show outdated packages
 */
async function pkg_outdated() : Promise<void> {
  const all = getAllInstalledPackages();

  if (all.length === 0) {
    editor.setStatus("No packages installed");
    return;
  }

  editor.setStatus("Checking for updates...");

  const outdated: Array<{ pkg: InstalledPackage; behind: number }> = [];

  let skipped = 0;
  for (const pkg of all) {
    // Only a plain-repo install has a .git to count commits against. A
    // monorepo-subpath or local-directory install is a copy, so git
    // here reports nothing and the package would silently look up to
    // date; those are updated by re-installing (see `updatePackage`).
    if (!fsLocal.fileExists(editor.pathJoin(pkg.path, ".git"))) {
      skipped++;
      continue;
    }

    // Fetch latest
    await gitCommand(["-C", `${pkg.path}`, "fetch"]);

    // Check how many commits behind
    const result = await gitCommand([
      "-C", `${pkg.path}`, "rev-list", "--count", "HEAD..origin/HEAD"
    ]);

    const behind = parseInt(result.stdout.trim(), 10);
    if (behind > 0) {
      outdated.push({ pkg, behind });
    }
  }

  if (outdated.length === 0) {
    editor.setStatus(
      skipped > 0
        ? `All git-tracked packages are up to date (${skipped} installed by copy — use Update to re-install)`
        : "All packages are up to date",
    );
    return;
  }

  const finder = new Finder<{ pkg: InstalledPackage; behind: number }>(editor, {
    id: "pkg-outdated",
    format: (item) => ({
      id: `${item.pkg.type}:${item.pkg.name}`,
      label: item.pkg.name,
      description: `${item.behind} commits behind`,
      metadata: item
    }),
    preview: false,
    onSelect: async (item) => {
      await updatePackage(item.pkg);
      refreshPackageManagerIfOpen();
    }
  });

  finder.prompt({
    title: `Outdated Packages (${outdated.length}):`,
    source: {
      mode: "filter",
      load: async () => outdated
    }
  });
}
registerHandler("pkg_outdated", pkg_outdated);

/**
 * Generate lockfile
 */
async function pkg_lock() : Promise<void> {
  await generateLockfile();
}
registerHandler("pkg_lock", pkg_lock);

/**
 * Install from lockfile
 */
async function pkg_install_lock() : Promise<void> {
  await installFromLockfile();
}
registerHandler("pkg_install_lock", pkg_install_lock);

// =============================================================================
// Command Registration
// =============================================================================

// Main entry point - opens the package manager UI
editor.registerCommand("%cmd.list", "%cmd.list_desc", "pkg_list", null);

// Install from URL - for packages not in registry
editor.registerCommand("%cmd.install_url", "%cmd.install_url_desc", "pkg_install_url", null);

// Update every installed package from where it came from
editor.registerCommand("%cmd.update_all", "%cmd.update_all_desc", "pkg_update_all", null);

// Note: Other commands (install_plugin, install_theme, update, remove, sync, etc.)
// are available via the package manager UI and don't need global command palette entries.

// Note: Startup loading of installed language packs and bundles is now handled
// by Rust (services::packages::scan_installed_packages) during editor init.
// The loadLanguagePack() and loadBundle() functions above are still used for
// runtime installs via the package manager UI.

editor.debug("Package Manager plugin loaded");
