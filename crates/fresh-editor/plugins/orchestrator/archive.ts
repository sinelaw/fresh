/// <reference path="../lib/fresh.d.ts" />

// The archive manifest: <XDG>/orchestrator/<repo-slug>/archived.json, one
// per repository, recording the workspaces archived from it.

import { raw } from "../lib/widgets.ts";
import { resolveCanonicalRepoRoot } from "./git.ts";
import { type AgentSession, type ArchiveManifest, type ArchivedSession } from "./types.ts";
import { legacyProjectStateDir, projectStateDir } from "../lib/path_slug.ts";

const editor = getEditor();

/// Where this project's manifest lives: under the storage key, or under the
/// name a release before it used when that is where the file already is.
///
/// Nothing is migrated to the new name, because nothing has to be. A worktree
/// is found through git, which records it in the repository by absolute path,
/// and every path inside an entry is absolute as well, so the manifest is the
/// only thing that has to be found again — and both reading and writing
/// resolve here, so a project still under the old name is read *and* written
/// in place rather than left with two files.
async function archiveManifestPath(repoRoot: string): Promise<string> {
  const path = editor.pathJoin(projectStateDir(editor, repoRoot), "archived.json");
  if (await editor.fileExistsAsync(editor.localPath(path))) return path;
  const legacy = editor.pathJoin(legacyProjectStateDir(editor, repoRoot), "archived.json");
  return (await editor.fileExistsAsync(editor.localPath(legacy))) ? legacy : path;
}

/// The manifest stored at `path`, or null when there is no readable one
/// there. A corrupt file reads as absent: bad data hides its own repo's
/// archive rather than bricking the dialog or the whole listing.
export async function readArchiveManifestAt(path: string): Promise<ArchiveManifest | null> {
  const raw = await editor.readFileAsync(editor.localPath(path));
  if (!raw) return null;
  try {
    const parsed = JSON.parse(raw);
    if (
      parsed && typeof parsed === "object" &&
      Array.isArray(parsed.sessions)
    ) {
      return parsed as ArchiveManifest;
    }
  } catch (_) {
    // Fall through — treated as "no manifest here".
  }
  return null;
}

export async function loadArchiveManifest(repoRoot: string): Promise<ArchiveManifest> {
  return (await readArchiveManifestAt(await archiveManifestPath(repoRoot))) ?? { version: 1, sessions: [] };
}

/// Write a manifest to `path` — the counterpart of `readArchiveManifestAt`,
/// for the one caller that has to write back to a file it was handed rather
/// than one resolved from a repo root (`unarchiveOne`).
export async function writeArchiveManifestAt(path: string, m: ArchiveManifest): Promise<boolean> {
  const dir = editor.pathDirname(path);
  if (!(await editor.createDirAsync(editor.localPath(dir)))) return false;
  return await editor.replaceFileAsync(editor.localPath(path), JSON.stringify(m, null, 2));
}

export async function saveArchiveManifest(repoRoot: string, m: ArchiveManifest): Promise<boolean> {
  return await writeArchiveManifestAt(await archiveManifestPath(repoRoot), m);
}

/// Every archive manifest on this machine, paired with the entries it holds.
///
/// The manifests are keyed by a *slug* of the repo root, and slugging is
/// one-way, so the scan cannot name the repo from the directory name. Newer
/// entries carry `repo_root`; for older ones the repo is recovered from the
/// archived worktree itself (`archivedRepoRoot`) at the point it is needed,
/// which is the one place that needs it.
export async function scanArchiveManifests(): Promise<{ path: string; manifest: ArchiveManifest }[]> {
  const base = editor.pathJoin(editor.getDataDir(), "orchestrator");
  const out: { path: string; manifest: ArchiveManifest }[] = [];
  let entries: DirEntry[];
  try {
    entries = await editor.readDirAsync(editor.localPath(base));
  } catch (_) {
    return out;
  }
  // A machine that has never archived anything has no directory here at all;
  // both shapes of "nothing to read" have to be tolerated (see
  // `scanSessionContent`, which reads its directory the same way).
  if (!entries) return out;
  for (const e of entries) {
    // A dot-directory here is orchestrator bookkeeping (the `.archived`
    // graveyard), not a per-repo state directory.
    if (!e.is_dir || e.name.startsWith(".")) continue;
    const path = editor.pathJoin(base, e.name, "archived.json");
    const manifest = await readArchiveManifestAt(path);
    // The path travels with the entries: whoever acts on one has to write
    // the change back to the file it came out of, which for a project still
    // under a legacy name is not the one its repo root now points at.
    if (manifest) out.push({ path, manifest });
  }
  return out;
}

/// The repo an archived entry belongs to: the recorded `repo_root` when the
/// entry has one, else resolved from the archived worktree on disk (a linked
/// worktree still points at its main checkout, even from the graveyard).
/// `null` when neither is available — a manifest entry whose directory is
/// gone, which unarchive cannot act on anyway.
export async function archivedRepoRoot(e: ArchivedSession): Promise<string | null> {
  if (e.repo_root) return e.repo_root;
  if (!(await editor.fileExistsAsync(editor.localPath(e.root)))) return null;
  return await resolveCanonicalRepoRoot(e.root);
}

// Archive a single session: SIGKILL its processes (archive is a
// "done with this for now" action — no graceful teardown needed since
// the worktree stays on disk), close the editor session, move the
// worktree to the `.archived/` graveyard, and append a manifest
// entry so Unarchive can reverse it. Handles both live sessions and
// discovered on-disk worktrees (the latter have no window to close).
// Does NOT trigger sync — the caller batches one sync per repo after
// the whole run.
// Where a workspace's worktree goes when it is archived.
//
// **The name is the worktree's own directory, not the row's label.** A
// workspace's `label` is a *display* string — `workspaceDisplayName` composes
// it from the workspace name and the terminal's live tab title — so filing
// one produced directories like `gamma-…-test · bash — root@vm: ~/…`: spaces,
// a middle dot, an em dash, a colon, and the `/`s of the title's path, which
// `git worktree move` read as further directory levels and nested the
// graveyard under (sinelaw/fresh#1971). The basename of `s.root` is the name
// git already gave the directory, so it is a valid single component by
// construction and the archived copy keeps the name it had while it was live.
//
// The manifest still records `s.label`, which is what the archive listing
// shows and what `unarchiveWorkspace` matches a human's name against; it
// resolves the directory from the recorded `root`, never by rebuilding this
// path, so what the directory is called is this function's business alone.
//
// A repeat archive of the same workspace name would land on a directory that
// is already there — `git worktree move` refuses that — so an occupied name
// takes the next free `-2`, `-3`, … instead of failing the archive.
export async function archivedPathFor(repoRoot: string, s: AgentSession): Promise<string> {
  const graveyard = editor.pathJoin(projectStateDir(editor, repoRoot), ".archived");
  // `s.hostLabel` is NOT a fallback here: it is a display string too (the
  // reconcile sites write it from the window's own label, and the rename path
  // overwrites it), so falling back to it would put the very characters this
  // function exists to keep out of a path back into one. A root with no
  // basename is a filesystem root, which owns no workspace; the constant is
  // the honest answer.
  const name = editor.pathBasename(s.root) || "workspace";
  let candidate = editor.pathJoin(graveyard, name);
  for (let n = 2; await editor.fileExistsAsync(editor.localPath(candidate)); n++) {
    candidate = editor.pathJoin(graveyard, `${name}-${n}`);
  }
  return candidate;
}
