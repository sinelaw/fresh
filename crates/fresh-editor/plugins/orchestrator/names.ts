/// <reference path="../lib/fresh.d.ts" />

// Automatic workspace names: the next free <project>-<n> for a new
// workspace.

import { raw } from "../lib/widgets.ts";
import { spawnCollect } from "./shell.ts";

const editor = getEditor();

// =============================================================================
// Workspace names: the next free automatic name for a new workspace.
// =============================================================================

/// Slugify a project basename into a git-ref-safe, label-friendly stem
/// for auto session names. git refs forbid spaces, `~^:?*[\` etc., so
/// collapse anything outside `[A-Za-z0-9._-]` to a dash; the name
/// doubles as the worktree branch.
export function sessionNameBaseFor(repoRoot: string): string {
  const raw = editor.pathBasename(repoRoot) || "";
  const slug = raw.replace(/[^A-Za-z0-9._-]+/g, "-").replace(/^-+|-+$/g, "");
  return slug.length > 0 ? slug : "session";
}

// The last number each project's auto-names reached, by name stem
// (`sessionNameBaseFor`): one counter per project, so the first worktree of
// one project is `<project>-1` whatever the others reached.
const COUNTERS_KEY = "orchestrator.session_counters";

function counters(): Record<string, number> {
  const v = editor.getGlobalState(COUNTERS_KEY);
  return v && typeof v === "object" && !Array.isArray(v) ? (v as Record<string, number>) : {};
}

// The last auto-name number issued for the project named `base`.
export function autoSessionCounter(base: string): number {
  const n = counters()[base];
  return typeof n === "number" && Number.isFinite(n) ? n : 0;
}

function setAutoSessionCounter(base: string, n: number): void {
  editor.setGlobalState(COUNTERS_KEY, { ...counters(), [base]: n });
}

// Advance the persisted counter past `name` when it is one of this project's
// `<base>-N` auto-names. Idempotent and monotonic: a name the user typed, or
// one from another project, leaves the counter alone, and a re-submit of the
// same name cannot walk it backwards.
export function claimAutoSessionName(name: string): void {
  // **Only a name this counter issued.** A *typed* name that merely ends in
  // digits — `release-2026`, a ticket number, a date — would drive every
  // later auto-name of its project past it. The caller establishes
  // provenance by passing the name only when it is the one the form
  // generated; all this does is advance that project's counter past its
  // number, monotonically, so a re-submit cannot walk it backwards.
  const m = /^(.*)-(\d+)$/.exec(name);
  if (!m) return;
  const n = parseInt(m[2], 10);
  if (n > autoSessionCounter(m[1])) setAutoSessionCounter(m[1], n);
}

export async function nextAutoSessionName(
  repoRoot: string,
  options?: { persist?: boolean },
): Promise<string> {
  // Root the auto-name in the project (`<project>-1`, `<project>-2`, …)
  // rather than a bare `session-N`, so a dock row tells you which
  // project the session belongs to (F6). The name also seeds the
  // worktree branch.
  //
  // Persisted counter, per project, so consecutive empty submits keep incrementing
  // even across plugin reloads. But the counter alone isn't
  // sufficient: a previous run may have left a branch / worktree behind
  // (orchestrator's archive / external git delete / interrupted
  // submit), so `<project>-${counter+1}` can collide and
  // `git worktree add` would fail with the noisy "already used by
  // worktree at …" message. Probe the local git refs once and
  // increment past any reserved `<project>-N` name before returning.
  //
  // `persist: false` (the default) computes the name without
  // advancing the persisted counter — for placeholder previews
  // that happen on every Project Path keystroke. The submit
  // path passes `persist: true` so consecutive submissions
  // increment normally.
  const persist = options?.persist === true;
  const base = sessionNameBaseFor(repoRoot);
  let next = autoSessionCounter(base) + 1;

  // Collect existing branch names that look like `<project>-N` so we
  // can skip past them. `git for-each-ref` is faster and tighter
  // than parsing `git worktree list` output. `.` is the only
  // regex-special char the slug can contain, so escape it.
  const refs = await spawnCollect(
    "git",
    ["-C", repoRoot, "for-each-ref", "--format=%(refname:short)", "refs/heads/"],
    repoRoot,
  );
  const taken = new Set<number>();
  if (refs.code === 0) {
    const re = new RegExp(`^${base.replace(/[.]/g, "\\.")}-(\\d+)$`);
    for (const line of (refs.stdout || "").split(/\r?\n/)) {
      const m = re.exec(line.trim());
      if (m) {
        taken.add(parseInt(m[1], 10));
      }
    }
  }
  while (taken.has(next)) {
    next += 1;
  }
  if (persist) {
    setAutoSessionCounter(base, next);
  }
  return `${base}-${next}`;
}
