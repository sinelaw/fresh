/// <reference path="./lib/fresh.d.ts" />
import { discoverSubRepos } from "./lib/git_repo.ts";

const editor = getEditor();

/**
 * Git Explorer Decorations
 *
 * Adds VS Code-style status badges (M/A/U/D/...) to the file explorer.
 * Optional filename coloring via plugins.git_explorer.settings.color_names.
 */

const NAMESPACE = "git-explorer";

const COLORS = {
  added:      "ui.file_status_added_fg",
  modified:   "ui.file_status_modified_fg",
  deleted:    "ui.file_status_deleted_fg",
  renamed:    "ui.file_status_renamed_fg",
  untracked:  "ui.file_status_untracked_fg",
  conflicted: "ui.file_status_conflicted_fg",
};

const PRIORITY = {
  conflicted: 90,
  deleted: 80,
  added: 60,
  modified: 50,
  renamed: 40,
  untracked: 30,
};

editor.defineConfigBoolean("color_names", {
  default: false,
  description: "Color file explorer entry names by git status",
});

let refreshInFlight = false;
let refreshPending = false;

/**
 * Nested repos below the workspace root, from the last scan, and the root it
 * was taken under. A refresh decorates from this list instead of scanning:
 * the scan lists and stats every directory three levels down, which on a
 * home directory or a slow filesystem takes seconds, and the events that
 * refresh most (open, save, revert) can't add or remove a repo anyway.
 * `null` until the first scan lands.
 */
let subRepoCache: { cwd: string; repos: string[] } | null = null;
let scanInFlight = false;
let scanPending = false;

function sameRepos(a: string[], b: string[]): boolean {
  if (a.length !== b.length) return false;
  const set = new Set(a);
  return b.every((r) => set.has(r));
}

/**
 * Re-discover the nested repos, and refresh the decorations if the set
 * changed. Run where a repo can have appeared or gone since the last scan:
 * startup, coming back to the editor (a `git clone` in a terminal) and
 * explorer create/rename/delete. Independent of the refresh guard, so badges
 * for a save don't wait behind a long scan.
 */
async function rescanSubRepos(): Promise<void> {
  if (scanInFlight) {
    scanPending = true;
    return;
  }
  scanInFlight = true;
  try {
    const cwd = editor.getCwd();
    const repos = await discoverSubRepos(editor, cwd);
    const previous = subRepoCache;
    subRepoCache = { cwd, repos };
    if (!previous || previous.cwd !== cwd || !sameRepos(previous.repos, repos)) {
      await refreshGitExplorerDecorations();
    }
  } catch (err) {
    // Keep the last list; the next rescan event tries again.
    editor.debug(`git_explorer: sub-repo scan failed: ${err}`);
  } finally {
    scanInFlight = false;
    if (scanPending) {
      scanPending = false;
      void rescanSubRepos();
    }
  }
}

/** Refresh the badges now, and re-discover the nested repos as well. */
function refreshAndRescan(): void {
  void refreshGitExplorerDecorations();
  void rescanSubRepos();
}

function statusToDecoration(status: string, staged: boolean) {
  switch (status) {
    case "A":
      return { symbol: "A", color: COLORS.added, priority: PRIORITY.added };
    case "M":
      return {
        symbol: "M",
        color: staged ? COLORS.added : COLORS.modified,
        priority: PRIORITY.modified + (staged ? 2 : 0),
      };
    case "D":
      return { symbol: "D", color: COLORS.deleted, priority: PRIORITY.deleted };
    case "R":
      return { symbol: "R", color: COLORS.renamed, priority: PRIORITY.renamed };
    case "C":
      return { symbol: "C", color: COLORS.renamed, priority: PRIORITY.renamed };
    case "U":
      return { symbol: "!", color: COLORS.conflicted, priority: PRIORITY.conflicted };
    default:
      return null;
  }
}

function parseStatusOutput(output: string, dir: string, prefix: string) {
  const separator = output.includes("\0") ? "\0" : "\n";
  const entries = output
    .split(separator)
    .map((entry) => entry.replace(/\r$/, ""))
    .filter((entry) => entry.length > 0);
  const byPath = new Map<string, { path: string; symbol: string; color: string; priority: number }>();

  for (let i = 0; i < entries.length; i++) {
    const entry = entries[i];
    if (entry.length < 3) {
      continue;
    }
    const x = entry[0];
    const y = entry[1];
    let path = entry.slice(3);

    if ((x === "R" || x === "C") && separator === "\0" && i + 1 < entries.length) {
      i += 1;
      path = entries[i];
    } else if (entry.includes(" -> ") && (x === "R" || x === "C" || y === "R" || y === "C")) {
      path = entry.split(" -> ").pop() ?? path;
    }

    let decoration = null;
    if (x === "?" && y === "?") {
      decoration = { symbol: "U", color: COLORS.untracked, priority: PRIORITY.untracked };
    } else if (x !== " " && x !== "?") {
      decoration = statusToDecoration(x, true);
    } else if (y !== " ") {
      decoration = statusToDecoration(y, false);
    }

    if (!decoration) {
      continue;
    }

    if (!path.startsWith(prefix)) continue;
    const absolutePath = editor.pathJoin(dir, path.slice(prefix.length));
    const existing = byPath.get(absolutePath);
    if (!existing || decoration.priority >= existing.priority) {
      byPath.set(absolutePath, { path: absolutePath, ...decoration });
    }
  }

  return Array.from(byPath.values());
}

function buildNameColorSlots(
  statuses: Array<{ path: string; color: string; priority: number }>,
  repoRoot: string
) {
  const byPath = new Map<string, { path: string; nameColor: string; priority: number }>();

  for (const status of statuses) {
    const existing = byPath.get(status.path);
    if (!existing || status.priority >= existing.priority) {
      byPath.set(status.path, {
        path: status.path,
        nameColor: status.color,
        priority: status.priority,
      });
    }

    let ancestor = status.path;
    while (true) {
      const parent = editor.pathDirname(ancestor);
      if (!parent || parent === ancestor || !parent.startsWith(repoRoot)) {
        break;
      }
      const bubbled = byPath.get(parent);
      if (!bubbled || status.priority >= bubbled.priority) {
        byPath.set(parent, {
          path: parent,
          nameColor: status.color,
          priority: status.priority,
        });
      }
      ancestor = parent;
    }
  }

  return Array.from(byPath.values()).map(({ path, nameColor, priority }) => ({
    path,
    nameColor,
    priority,
  }));
}

async function refreshGitExplorerDecorations() {
  if (refreshInFlight) {
    refreshPending = true;
    return;
  }
  refreshInFlight = true;
  try {
    const cwd = editor.getCwd();
    type Decoration = { path: string; symbol: string; color: string; priority: number };
    // Keep each repo's decorations grouped with the root they came from, so
    // slots are built per-repo without re-deriving membership by path prefix
    // (a bare startsWith(root) mis-groups sibling repos that share a prefix,
    // e.g. project-a vs project-a-extra).
    const repoGroups: Array<{ root: string; decorations: Decoration[] }> = [];
    const seenRoots = new Set<string>();
    // Porcelain paths are repo-relative even when the window opens a
    // subdirectory. Strip that prefix and join onto the editor's directory:
    // the target's absolute repo root may exist only inside a container.
    const addRepoGroup = async (dir: string): Promise<void> => {
      const result = await editor.runOnTarget("git", ["rev-parse", "--show-prefix", "--show-toplevel"], dir);
      if (result.code !== 0) return;
      // The first line is empty at the repo root. Only use the target's
      // absolute path to avoid querying the same repo twice.
      const [prefix, repoRoot] = result.stdout.split(/\r?\n/);
      if (!repoRoot || seenRoots.has(repoRoot)) return;
      seenRoots.add(repoRoot);
      const statusResult = await editor.runOnTarget("git", ["status", "--porcelain", "-z"], dir);
      if (statusResult.code === 0) {
        repoGroups.push({ root: dir, decorations: parseStatusOutput(statusResult.stdout, dir, prefix) });
      }
    };

    // Decorate the workspace root's own repo when it is one.
    await addRepoGroup(cwd);
    // Also decorate the nested sub-repos below cwd. A monorepo whose root is
    // *itself* a repo can still vendor independent git repos; those files
    // must be decorated from their own repo's status, not left blank because
    // the outer `git status` (which only sees the sub-repo dir as untracked)
    // stops at the boundary (#2592). When the root is not a repo this is the
    // sole source (plain monorepo/multi-repo layout). The list comes from the
    // last scan; with none for this cwd yet, start one — it refreshes again
    // when it lands.
    let subRepos: string[] = [];
    if (subRepoCache && subRepoCache.cwd === cwd) {
      subRepos = subRepoCache.repos;
    } else if (!scanInFlight) {
      void rescanSubRepos();
    }
    for (const subDir of subRepos) {
      await addRepoGroup(subDir);
    }

    const allDecorations = repoGroups.flatMap(g => g.decorations);
    if (allDecorations.length === 0) {
      editor.clearFileExplorerDecorations(NAMESPACE);
      editor.clearFileExplorerSlots(NAMESPACE);
    } else {
      editor.setFileExplorerDecorations(NAMESPACE, allDecorations);

      const cfg = (editor.getPluginConfig() ?? {}) as { color_names?: boolean };
      if (cfg.color_names) {
        const allSlots = repoGroups.flatMap(g => buildNameColorSlots(g.decorations, g.root));
        editor.setFileExplorerSlots(NAMESPACE, allSlots);
      } else {
        editor.clearFileExplorerSlots(NAMESPACE);
      }
    }
  } catch (err) {
    editor.clearFileExplorerDecorations(NAMESPACE);
    editor.clearFileExplorerSlots(NAMESPACE);
    throw err;
  } finally {
    refreshInFlight = false;
    if (refreshPending) {
      refreshPending = false;
      void refreshGitExplorerDecorations();
    }
  }
}

editor.on("after_file_open", () => {
  refreshGitExplorerDecorations();
});
editor.on("after_file_save", () => {
  refreshGitExplorerDecorations();
});
// A reloaded buffer means the file changed on disk without a save — e.g.
// `git checkout <ref> -- <file>` in another terminal — so its git status
// badge may be stale.
editor.on("after_file_revert", () => {
  refreshGitExplorerDecorations();
});
editor.on("after_file_explorer_change", () => {
  refreshAndRescan();
});
editor.on("editor_initialized", () => {
  refreshAndRescan();
});
editor.on("focus_gained", () => {
  refreshAndRescan();
});
// git doesn't run in a repository until the folder is trusted.
editor.on("trust_changed", () => {
  refreshAndRescan();
});
// `color_names` is read inside the refresh, so without this the setting
// changes nothing until the next file open/save/explorer change — the
// user ticks the box in Settings and the explorer just sits there.
editor.on("config_changed", () => {
  refreshGitExplorerDecorations();
});

refreshAndRescan();
