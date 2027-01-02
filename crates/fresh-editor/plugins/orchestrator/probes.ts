/// <reference path="../lib/fresh.d.ts" />

// Git and PR probes: each listed workspace's git status (local or over
// ssh) and its pull request on GitHub, cached with a TTL and refreshed
// while the dock is open.
//
// The PR is opportunistic `gh` integration, for a card's second line.
// Best-effort and non-blocking: each visible session's branch is looked
// up on GitHub, one `gh api graphql` per repository (see `probePrBatch`);
// results are cached on the session with a TTL so holding ↑/↓ doesn't fan
// out a probe per row, and any failure (`gh` missing, not a GitHub remote,
// unauthenticated, or no PR for the branch) degrades silently to the
// "no PR" / branch fallback.

import { BIG_FILE_ARGS } from "../lib/git_repo.ts";
import { WindowMachines } from "../lib/window_machines.ts";
import { parsePorcelainV2 } from "./git.ts";
import { type Sessions, getSession, ownsWindow } from "./sessions.ts";
import { type AgentSession, type DockView, type PrInfo, type PrProbe } from "./types.ts";

const editor = getEditor();

// The git and PR probes in flight, their processes, and the poll that
// starts them. Make one with `createProbes`; only this module reads or
// changes its fields.
export interface Probes {
  sessions: Sessions;
  prProbesInFlight: Set<WindowId>;
  gitProbesInFlight: Set<WindowId>;
  // Sessions whose worktree is being moved or removed. Every probe runs with its
  // cwd inside the worktree, and Windows refuses to delete (or rename) a
  // directory a live process is sitting in: a poll-tick `git status` (or, when
  // PR probes ran per worktree, `gh pr view`) in the next row of a bulk Delete failed it with
  // "Permission denied". `holdProbesOff` stops a session's probes from spawning,
  // kills the ones already running, and waits for them to exit before the
  // caller touches the directory.
  probesHeldOff: Set<WindowId>;
  probeProcs: Map<WindowId, Set<ProcessHandle<CommandResult>>>;
  // The machine each window's commands run on: that window's own backend, so a
  // remote workspace is probed on its host whichever window is in front.
  windowMachines: WindowMachines;
  prBatchesInFlight: number;
  prRepos: Map<string, { at: number; repo: { owner: string; name: string; } | null; }>;
  probePollActive: boolean;
  // The poll's timer while it runs.
  probePollTimer: number | null;
  probeRefreshPending: boolean;
  lastProbeRefreshAt: number;
}

export function createProbes(sessions: Sessions): Probes {
  return {
    sessions,
    prProbesInFlight: new Set<WindowId>(),
    gitProbesInFlight: new Set<WindowId>(),
    probesHeldOff: new Set<WindowId>(),
    probeProcs: new Map<WindowId, Set<ProcessHandle<CommandResult>>>(),
    windowMachines: new WindowMachines(editor),
    prBatchesInFlight: 0,
    prRepos: new Map<string, { at: number; repo: { owner: string; name: string } | null }>(),
    probePollActive: false,
    probePollTimer: null,
    probeRefreshPending: false,
    lastProbeRefreshAt: 0,
  };
}

const PR_PROBE_TTL_MS = 90_000;

// Git is local + cheap, so refresh it more often than the PR (network) probe.
const GIT_PROBE_TTL_MS = 15_000;

// Ceiling on git probes running at once. Each probe spawns two subprocesses
// (`git status` + `git diff`), and the poll loop kicks one per *filtered*
// session every tick — so a dock listing many worktrees would otherwise fan
// out dozens of concurrent spawns on the same tick (a spawn storm that spiked
// render latency). A session skipped because the cap is full is retried on the
// next poll (~5s), comfortably inside the 15s freshness TTL, so nothing goes
// stale — the bursts just get spread across a few ticks.
const MAX_CONCURRENT_GIT_PROBES = 6;

// A window closed: drop the machine its probes ran on.
export function forgetWindowMachine(pr: Probes, windowId: WindowId): void {
  pr.windowMachines.close(windowId);
}

// Every probe subprocess goes through here, so `holdProbesOff` can find it.
// A held session spawns nothing: its probe sees a failed command. A session
// with a window runs on that window's machine; a remote one that is not
// connected has nothing to run on yet, and a discovered worktree (no window)
// runs on the active window's.
async function probeSpawn(pr: Probes, s: AgentSession, command: string, args: string[]): Promise<CommandResult> {
  return probeSpawnFor(pr, [s], s.root, command, args);
}

// A command for session `s`, in `cwd`, run as its probes are: on its
// window's machine and under that window's Workspace Trust, whichever window
// is in front when it starts.
export function runForSession(pr: Probes, s: AgentSession): (command: string, args: string[], cwd: string) => Promise<CommandResult> {
  return (command, args, cwd) => probeSpawnFor(pr, [s], cwd, command, args);
}

// One probe on behalf of several sessions, run in `cwd` on the first one's
// machine: it counts as each one's, so holding any of them off kills it.
async function probeSpawnFor(
  pr: Probes,
  members: AgentSession[],
  cwd: string,
  command: string,
  args: string[],
): Promise<CommandResult> {
  const failed = { stdout: "", stderr: "", code: -1 };
  const heldOff = (): boolean => members.some((m) => pr.probesHeldOff.has(m.id));
  const s = members[0];
  if (!s || heldOff()) return failed;
  let handle: ProcessHandle<CommandResult>;
  if (ownsWindow(s.id)) {
    const win = editor.listWindows().find((w) => w.id === s.id);
    if (!win || (win.remote && !win.remote.connected)) return failed;
    const machine = await pr.windowMachines.get(s.id).catch(() => null);
    // The hold may have started while the machine opened.
    if (!machine || heldOff()) return failed;
    handle = machine.run(command, args, cwd);
  } else {
    handle = editor.runOnTarget(command, args, cwd);
  }
  const sets = members.map((m) => {
    let running = pr.probeProcs.get(m.id);
    if (!running) {
      running = new Set();
      pr.probeProcs.set(m.id, running);
    }
    running.add(handle);
    return [m.id, running] as const;
  });
  try {
    return await handle;
  } finally {
    for (const [id, running] of sets) {
      running.delete(handle);
      if (running.size === 0 && pr.probeProcs.get(id) === running) pr.probeProcs.delete(id);
    }
  }
}

export async function holdProbesOff<T>(pr: Probes, id: WindowId, action: () => Promise<T>): Promise<T> {
  pr.probesHeldOff.add(id);
  try {
    const running = [...(pr.probeProcs.get(id) ?? [])];
    for (const handle of running) void handle.kill();
    // A killed spawn settles once the child has been reaped, so after this
    // nothing of the probe's is left in the directory.
    await Promise.allSettled(running.map((handle) => handle.result));
    return await action();
  } finally {
    pr.probesHeldOff.delete(id);
  }
}

// Resolve (and cache) a session's branch. Live sessions don't carry
// `branch` up front, so ask git in the worktree once.
async function sessionBranch(pr: Probes, s: AgentSession): Promise<string> {
  if (s.branch) return s.branch;
  try {
    const r = await probeSpawn(pr, s, "git", ["rev-parse", "--abbrev-ref", "HEAD"]);
    if (r.code === 0) {
      const b = (r.stdout || "").trim();
      if (b && b !== "HEAD") {
        s.branch = b;
        return b;
      }
    }
  } catch (_e) {
    // ignore — branch stays unknown, probe will report "none"
  }
  return s.branch || "";
}

// Tally a gh `statusCheckRollup` array into pass / fail / pending.
// Handles both CheckRun (status/conclusion) and StatusContext (state).
function rollupCounts(
  rollup: unknown,
): { pass: number; fail: number; pending: number } {
  let pass = 0;
  let fail = 0;
  let pending = 0;
  if (Array.isArray(rollup)) {
    for (const c of rollup as Record<string, unknown>[]) {
      const status = String(c.status ?? "").toUpperCase();
      if (status && status !== "COMPLETED") {
        pending++;
        continue;
      }
      const concl = String(c.conclusion ?? c.state ?? "").toUpperCase();
      if (["SUCCESS", "NEUTRAL", "SKIPPED"].includes(concl)) pass++;
      else if (
        ["FAILURE", "ERROR", "CANCELLED", "TIMED_OUT", "ACTION_REQUIRED"]
          .includes(concl)
      ) fail++;
      else pending++;
    }
  }
  return { pass, fail, pending };
}

// PR probes are batched: one `gh api graphql` per repository (its main
// checkout, on one machine) looks up every due session's branch at once,
// instead of a `gh pr view` per session. At most MAX_CONCURRENT_PR_BATCHES
// run at a time; each completion refills the pool, like the git probes.
const MAX_CONCURRENT_PR_BATCHES = 2;

const PR_BATCH_MAX_SESSIONS = 25;

function prProbeDue(pr: Probes, s: AgentSession): boolean {
  if (pr.prProbesInFlight.has(s.id) || pr.probesHeldOff.has(s.id)) return false;
  return !s.pr || s.pr.status === "loading" || Date.now() - s.pr.fetchedAt >= PR_PROBE_TTL_MS;
}

// Sessions whose PRs one query can look up: the same repository checkout,
// probed from the same machine. `null` when there is nothing to run on.
function prBatchKey(s: AgentSession): string | null {
  // A discovered worktree (no window) is probed on the active window's machine.
  const runsOn = ownsWindow(s.id) ? s.id : editor.activeWindow();
  const win = editor.listWindows().find((w) => w.id === runsOn);
  if (ownsWindow(s.id) && (!win || (win.remote && !win.remote.connected))) return null;
  const machine = win?.remote ? `${win.remote.kind}:${win.remote.detail}` : "local";
  return `${machine}\u0000${s.projectPath || s.root}`;
}

function drainPrProbes(pr: Probes, dock: DockView): void {
  const ids = dock.rows();
  if (!ids) return;
  const groups = new Map<string, AgentSession[]>();
  for (const id of ids) {
    const s = getSession(pr.sessions, id);
    if (!s || !prProbeDue(pr, s)) continue;
    const key = prBatchKey(s);
    if (key === null) continue;
    const group = groups.get(key) ?? [];
    group.push(s);
    groups.set(key, group);
  }
  for (const [key, group] of groups) {
    for (let i = 0; i < group.length; i += PR_BATCH_MAX_SESSIONS) {
      if (pr.prBatchesInFlight >= MAX_CONCURRENT_PR_BATCHES) return;
      void probePrBatch(pr, key, group.slice(i, i + PR_BATCH_MAX_SESSIONS), dock);
    }
  }
}

// One aliased `pullRequests(headRefName:)` per branch, with the fields
// `gh pr view --json` gave: newest first, so an open one can be preferred.
function prBatchQuery(branches: number): string {
  const vars = Array.from({ length: branches }, (_, i) => `$b${i}: String!`).join(", ");
  const lookups = Array.from(
    { length: branches },
    (_, i) =>
      `p${i}: pullRequests(headRefName: $b${i}, first: 30, orderBy: {field: CREATED_AT, direction: DESC}) { nodes { ...pr } }`,
  ).join(" ");
  return `query($owner: String!, $name: String!, ${vars}) { repository(owner: $owner, name: $name) { defaultBranchRef { name } ${lookups} } } ` +
    "fragment pr on PullRequest { number state isDraft reviewDecision mergeable isCrossRepository " +
    "comments { totalCount } commits(last: 1) { nodes { commit { statusCheckRollup { contexts(first: 100) " +
    "{ nodes { __typename ... on CheckRun { status conclusion } ... on StatusContext { state } } } } } } } }";
}

// The PR `gh pr view <branch>` shows: one from this repository's own branch
// (never a fork's of the same name), open before newest, and only an open
// one when the branch is the default branch.
function pickPr(
  nodes: Record<string, unknown>[],
  branch: string,
  defaultBranch: string | undefined,
): Record<string, unknown> | undefined {
  const own = nodes.filter(
    (n) => !n.isCrossRepository && (branch !== defaultBranch || n.state === "OPEN"),
  );
  return own.find((n) => n.state === "OPEN") ?? own[0];
}

// Which repository a checkout's PRs are in, as `gh pr view` works it out
// (`gh repo view` resolves the same way, `gh repo set-default` included).
// Kept per checkout for a while; `null` when gh can't tell.
const PR_REPO_TTL_MS = 10 * 60_000;

async function prRepo(
  pr: Probes,
  key: string,
  members: AgentSession[],
  cwd: string,
): Promise<{ owner: string; name: string } | null> {
  const known = pr.prRepos.get(key);
  if (known && Date.now() - known.at < PR_REPO_TTL_MS) return known.repo;
  const r = await probeSpawnFor(pr, members, cwd, "gh", ["repo", "view", "--json", "owner,name"]);
  let repo: { owner: string; name: string } | null = null;
  try {
    const j = JSON.parse(r.stdout || "{}") as { owner?: { login?: string }; name?: string };
    if (r.code === 0 && j.owner?.login && j.name) repo = { owner: j.owner.login, name: j.name };
  } catch (_e) {
    // Not JSON: no repository.
  }
  // A killed run says nothing: asked again next time.
  if (!members.some((m) => pr.probesHeldOff.has(m.id))) pr.prRepos.set(key, { at: Date.now(), repo });
  return repo;
}

function prInfo(n: Record<string, unknown>): PrInfo {
  const commits = (n.commits as { nodes?: unknown[] } | undefined)?.nodes ?? [];
  const last = commits[commits.length - 1] as
    | { commit?: { statusCheckRollup?: { contexts?: { nodes?: unknown[] } } | null } }
    | undefined;
  const counts = rollupCounts(last?.commit?.statusCheckRollup?.contexts?.nodes ?? []);
  const comments = (n.comments as { totalCount?: number } | undefined)?.totalCount;
  return {
    number: Number(n.number),
    state: n.state === "MERGED" ? "merged" : n.state === "CLOSED" ? "closed" : "open",
    isDraft: Boolean(n.isDraft),
    reviewDecision: n.reviewDecision ? String(n.reviewDecision) : "",
    mergeable: n.mergeable ? String(n.mergeable) : undefined,
    checksPass: counts.pass,
    checksFail: counts.fail,
    checksPending: counts.pending,
    comments: typeof comments === "number" ? comments : 0,
  };
}

async function probePrBatch(pr: Probes, key: string, members: AgentSession[], dock: DockView): Promise<void> {
  pr.prBatchesInFlight++;
  const priors = new Map(members.map((s) => [s.id, s.pr] as const));
  for (const s of members) {
    pr.prProbesInFlight.add(s.id);
    // Keep any prior info visible while re-checking (avoids a flicker
    // back to the branch fallback on refresh).
    s.pr = { status: "loading", fetchedAt: s.pr?.fetchedAt ?? 0, info: s.pr?.info };
  }
  const found = new Map<WindowId, PrProbe | undefined>();
  try {
    const branches = await Promise.all(members.map((s) => sessionBranch(pr, s)));
    const queried = [...new Set(branches.filter((b) => b))];
    const cwd = members[0].projectPath || members[0].root;
    // gh unavailable, or not a GitHub repository: no PRs.
    const repo = queried.length > 0 ? await prRepo(pr, key, members, cwd) : null;
    let pulls: Record<string, { nodes?: Record<string, unknown>[] } | null> = {};
    let defaultBranch: string | undefined;
    if (repo) {
      const args = ["api", "graphql", "-f", `owner=${repo.owner}`, "-f", `name=${repo.name}`];
      queried.forEach((b, i) => args.push("-f", `b${i}=${b}`));
      args.push("-f", `query=${prBatchQuery(queried.length)}`);
      const r = await probeSpawnFor(pr, members, cwd, "gh", args);
      // Read even when gh reports errors: the lookups that worked still count.
      const j = JSON.parse(r.stdout || "{}") as {
        data?: { repository?: Record<string, unknown> | null };
      };
      const repository = j.data?.repository ?? {};
      pulls = repository as typeof pulls;
      defaultBranch = (repository.defaultBranchRef as { name?: string } | null)?.name;
    }
    members.forEach((s, i) => {
      // The checkout moved on while gh answered (see `probeGit`): this PR is
      // the old branch's, so it is dropped and the next probe asks again.
      if (s.branch && s.branch !== branches[i]) {
        found.set(s.id, undefined);
        return;
      }
      const at = branches[i] ? queried.indexOf(branches[i]) : -1;
      const pr = at >= 0 ? pickPr(pulls[`p${at}`]?.nodes ?? [], branches[i], defaultBranch) : undefined;
      found.set(
        s.id,
        pr
          ? { status: "ok", fetchedAt: Date.now(), info: prInfo(pr) }
          : { status: "none", fetchedAt: Date.now() },
      );
    });
  } catch (_e) {
    // Unparseable output: no PRs, as for a failed run.
  } finally {
    // Killed (or never run) for a move/remove: that says nothing about the
    // PRs, so every session in the batch keeps what was known.
    const held = members.some((s) => pr.probesHeldOff.has(s.id));
    for (const s of members) {
      s.pr = held
        ? priors.get(s.id)
        : found.has(s.id)
        ? found.get(s.id)
        : { status: "none", fetchedAt: Date.now() };
      pr.prProbesInFlight.delete(s.id);
    }
    pr.prBatchesInFlight--;
    drainPrProbes(pr, dock);
    // Surface the freshly-gathered badges (debounced so batches finishing
    // together collapse into one render).
    scheduleProbeRefresh(pr, dock);
  }
}

// Opportunistic local-git summary for the pill's second line. Two cheap
// git calls (status + diffstat), throttled like the PR probe.
// Kick git probes for the open dialog's filtered sessions up to the
// concurrency cap. `probeGit` self-skips fresh / in-flight sessions, so this
// only spends slots on sessions that would actually spawn. Called from the
// poll tick and re-invoked as each probe completes, giving a continuously
// draining bounded pool: at most MAX_CONCURRENT_GIT_PROBES spawn at once, but
// freed slots refill immediately, so a large dock still refreshes promptly
// without a same-tick storm.
function drainGitProbes(pr: Probes, dock: DockView): void {
  const ids = dock.rows();
  if (!ids) return;
  for (const id of ids) {
    if (pr.gitProbesInFlight.size >= MAX_CONCURRENT_GIT_PROBES) break;
    const s = getSession(pr.sessions, id);
    if (s) void probeGit(pr, s, dock);
  }
}

async function probeGit(pr: Probes, s: AgentSession, dock: DockView): Promise<void> {
  if (pr.gitProbesInFlight.has(s.id) || pr.probesHeldOff.has(s.id)) return;
  const now = Date.now();
  if (s.git && s.git.status === "ok" && now - s.git.fetchedAt < GIT_PROBE_TTL_MS) {
    return;
  }
  // Bound concurrent git spawns (see MAX_CONCURRENT_GIT_PROBES). Check this
  // *after* the freshness gate so an up-to-date session is still a free no-op;
  // only sessions that would actually spawn count against the cap. `drainGitProbes`
  // refills the slot this holds as soon as the probe finishes.
  if (pr.gitProbesInFlight.size >= MAX_CONCURRENT_GIT_PROBES) return;
  pr.gitProbesInFlight.add(s.id);
  s.git = { status: "loading", fetchedAt: s.git?.fetchedAt ?? 0, info: s.git?.info };
  try {
    const st = await probeSpawn(pr, s, "git", ["status", "--porcelain=v2", "--branch"]);
    if (st.code !== 0) {
      // `git status` failed. This is usually transient — an agent holding
      // `.git/index.lock`, a mid-checkout worktree, etc. — so KEEP the last
      // known summary instead of blanking it (a genuine non-git dir simply
      // never had `info`, so this stays empty there). Dropping it made the
      // card's git segment blink on every failed poll (TUI + web churn).
      s.git = { status: "ok", fetchedAt: Date.now(), info: s.git?.info };
      return;
    }
    const info = parsePorcelainV2(st.stdout || "");
    // The checkout is the truth about the branch: after a `git checkout` in
    // the workspace, the row follows it, and the PR found for the old branch
    // is dropped so the next PR probe looks up the new one.
    if (info.branch && info.branch !== s.branch) {
      if (s.branch) s.pr = undefined;
      s.branch = info.branch;
    }
    // Uncommitted line churn vs HEAD (staged + unstaged). `BIG_FILE_ARGS`
    // because this runs on the session poll: `--shortstat` prints one line
    // either way, but without the cap git still diffs a multi-megabyte blob
    // in full to count it, once per session per tick.
    const diff = await probeSpawn(pr, s, "git", [...BIG_FILE_ARGS, "diff", "--shortstat", "HEAD"]);
    if (diff.code === 0) {
      const ins = (diff.stdout || "").match(/(\d+) insertion/);
      const del = (diff.stdout || "").match(/(\d+) deletion/);
      if (ins) info.added = Number(ins[1]);
      if (del) info.deleted = Number(del[1]);
    }
    s.git = { status: "ok", fetchedAt: Date.now(), info };
  } catch (_e) {
    // Spawn/parse error (git missing, killed, etc.) — same as above: keep the
    // last known summary rather than blanking the card on a transient failure.
    s.git = { status: "ok", fetchedAt: Date.now(), info: s.git?.info };
  } finally {
    pr.gitProbesInFlight.delete(s.id);
    // Refill the slot this probe just freed FIRST, so the pool keeps draining
    // between polls (preserves throughput under the concurrency cap) and, more
    // importantly, so the quiescence check in `scheduleProbeRefresh` sees the
    // newly-started probes — otherwise the last completion of a wave would look
    // idle while more sessions are still queued, and refresh mid-batch.
    drainGitProbes(pr, dock);
    scheduleProbeRefresh(pr, dock);
  }
}

// Probe lifecycle: a single low-frequency poll loop, NOT action-driven.
// It ticks every PROBE_POLL_INTERVAL_MS while a panel is open and kicks
// the per-session probes, which each self-throttle to their TTL (git
// 15s, pr 90s) — so a session is hit at most once per TTL regardless of
// how often the panel re-renders (e.g. a busy agent spamming
// terminal_output no longer fans out probes). The loop stops itself when
// the panel closes.
const PROBE_POLL_INTERVAL_MS = 5_000;

// A timer, not a loop of `delay`s: the poll is a schedule, not work in
// progress (a client that waits for the plugins' work to finish, as the
// browser does before it switches workspaces, does not wait on it).
export function startProbePolling(pr: Probes, dock: DockView): void {
  if (pr.probePollActive) return;
  pr.probePollActive = true;
  const tick = (): void => {
    if (!dock.rows()) {
      pr.probePollActive = false;
      if (pr.probePollTimer !== null) editor.clearInterval(pr.probePollTimer);
      pr.probePollTimer = null;
      return;
    }
    drainPrProbes(pr, dock);
    // Git probes drain at bounded concurrency (see `drainGitProbes`) rather
    // than all firing on this tick — each completion refills the freed slot,
    // so throughput is preserved without the same-tick spawn burst.
    drainGitProbes(pr, dock);
  };
  registerHandler("orchestrator_probe_tick", tick);
  pr.probePollTimer = editor.setInterval(PROBE_POLL_INTERVAL_MS, "orchestrator_probe_tick");
  tick();
}

// Coalesce the re-renders triggered by probe completions into ONE atomic
// update per batch. A poll cycle can re-probe many sessions (git + pr), and
// they finish at different times — a bounded git pool drains in waves, gh is
// network-latent. Refreshing per completion trickled a frame each, so the
// dock visibly repainted several times per cycle (flicker, and any in-flight
// scroll gesture dropped). Instead we hold the refresh until every probe has
// settled (`gitProbesInFlight` and `prProbesInFlight` both empty) and then
// repaint once, so the whole batch of new git/pr summaries lands together.
// The `finally` blocks call this AFTER re-draining, so a still-queued session
// keeps the pool non-empty and defers the refresh to the true end of the wave.
//
// On top of batching, the probe-driven repaint is RATE-LIMITED: a fresh round
// starts at most once per `PROBE_REFRESH_MIN_INTERVAL_MS`. Even if waves keep
// settling back-to-back, the dock never repaints from probes more often than
// this, which caps any residual churn to a slow, unnoticeable cadence. Only
// this probe path is throttled — interactive updates call `refreshOpenDialog`
// directly and stay instant.
const PROBE_REFRESH_MIN_INTERVAL_MS = 4000;

function scheduleProbeRefresh(pr: Probes, dock: DockView): void {
  // Not yet quiescent — a later completion will call back in and land the one
  // refresh once the batch fully settles.
  if (pr.gitProbesInFlight.size > 0 || pr.prProbesInFlight.size > 0) return;
  if (pr.probeRefreshPending) return;
  pr.probeRefreshPending = true;
  // Honour both the coalescing debounce (150ms) and the minimum spacing since
  // the last probe refresh, whichever is longer.
  const sinceLast = Date.now() - pr.lastProbeRefreshAt;
  const wait = Math.max(150, PROBE_REFRESH_MIN_INTERVAL_MS - sinceLast);
  registerHandler("orchestrator_probe_refresh", () => {
    pr.probeRefreshPending = false;
    pr.lastProbeRefreshAt = Date.now();
    dock.redraw();
  });
  editor.setTimeout(wait, "orchestrator_probe_refresh");
}
