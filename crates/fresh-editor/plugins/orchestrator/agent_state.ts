/// <reference path="../lib/fresh.d.ts" />

// Agent state: reading working / needs you / done / idle from a workspace's
// terminal output, the rules that recognise a question on screen, and the
// explanation behind "Explain State".

import { raw } from "../lib/widgets.ts";
import { dockSettings } from "./settings.ts";
import { type AgentSession, type AgentState, type DetectionRules, type StateExplanation, type StatusSymbol } from "./types.ts";
import { clampNum } from "./util.ts";

const editor = getEditor();

// The detection rules in force and the per-terminal output stamps they
// are judged against. Make one with `createAgentStateRules`; only this
// module reads or changes its fields.
export interface AgentStateRules {
  // The detection timings in force: the defaults until a rules file sets
  // its own (`applyDetectionRules`).
  timing: { idleAfterMs: number; workMinMs: number; recentLines: number; };
  rules: DetectionRules;
  compiled: CompiledRules;
  // Set when the last load found a rules file it could not use, so a reload
  // from the palette can say so instead of reporting the rules still in
  // force as if the file had been read.
  rulesProblem: string | null;
  // Whether a rules download is already running; see `loadDetectionRules`.
  fetchInFlight: boolean;
  // Per-terminal last-output / exit stamps, for `runAgent`'s readiness check:
  // a launch has to be judged by *its* terminal, not by whatever else prints in
  // the same window (the shell that ran `fresh --cmd agent start`, say).
  outputAt: Map<number, number>;
  exitAt: Map<number, number>;
}

export function createAgentStateRules(): AgentStateRules {
  return {
    timing: {
      // A session counts as "working" only if its terminal printed something
      // within this window. Agents are bursty — they pause to think or wait on
      // the model between chunks — so a few seconds of grace keeps the dot from
      // flickering idle mid-task. Too long and a finished agent reads as busy;
      // 5s is a reasonable middle.
      idleAfterMs: 5000,
      // An output burst has to last at least this long before a quiet session
      // counts as "done" (something to review). Shorter bursts are prompt
      // redraws, a single echoed keystroke, a status line — not work.
      workMinMs: 1500,
      // How many trailing terminal lines `sessionState` inspects for a
      // waiting-on-you prompt. Agents draw their question plus a short menu
      // (`❯ 1. Yes  2. No`) so a handful of lines is enough.
      recentLines: 6,
    },
    rules: {
      version: BUILTIN_RULES_VERSION,
      source: "built-in",
      blocked: BUILTIN_BLOCKED_SOURCES,
    },
    compiled: compileBlocked(BUILTIN_BLOCKED_SOURCES),
    rulesProblem: null,
    fetchInFlight: false,
    outputAt: new Map<number, number>(),
    exitAt: new Map<number, number>(),
  };
}

// How often the bottom of a printing agent's screen is read. Reading only
// once output stopped missed an agent that never stops — a blinking cursor
// or bullet while it waits on you — so it is also read while output flows,
// this often (plus up to SCREEN_POLL_JITTER_MS, so the reads do not fall in
// step with a spinner whose period divides the interval and see the same
// frame every time): each read is one screen snapshot of the window's
// terminals.
export const SCREEN_POLL_MS = 2000;
export const SCREEN_POLL_JITTER_MS = 500;

// How many reads in a row must see the same bottom of the screen before a
// printing agent counts as sitting on a question.
const SETTLED_READS = 3;

// How many rows above the matched line are searched for the question's own
// wording (`screenContext`).
export const QUESTION_CONTEXT_LINES = 12;

// Lines that mean "the agent is waiting on the user", generic across Claude
// Code, Codex, Aider, Gemini and a plain shell `read -p`. Matched against the
// last timing.recentLines lines only, so a question that scrolled off cannot keep a
// row blocked forever. Agent CLIs redesign their chrome constantly, so this
// built-in set is replaceable by data — see `loadDetectionRules`.
const BUILTIN_BLOCKED_SOURCES: string[] = [
  "\\(y\\/n\\)|\\[y\\/n\\]|\\(yes\\/no\\)|\\[y\\/N\\]|\\[Y\\/n\\]",
  "\\bdo you want to\\b",
  "\\b(proceed|continue|allow|approve|confirm|accept)\\?",
  "\\bpress (enter|return)\\b",
  "[❯>]\\s*1[.)]\\s*yes",
  "\\bdon'?t ask again\\b",
  "\\bwaiting for (your )?(input|approval|confirmation)\\b",
  "\\besc(ape)? to cancel\\b",
  // A selection menu's footer — Claude Code's and Codex's first-run screens
  // and their pickers end in one ("Enter to confirm · Esc to cancel").
  "\\benter to (confirm|select|continue)\\b",
  // Claude Code's first-run screens that end in nothing the rules above
  // read as a question, though an agent sitting on one waits on the user as
  // surely as on a permission prompt: the theme picker (its last line is the
  // syntax-theme hint) and the sign-in method picker.
  "\\bsyntax theme: .*\\(ctrl\\+t to (disable|enable)\\)",
  "\\bselect login method\\b",
];

const BUILTIN_RULES_VERSION = 2;

// The compiled rules and the sources they came from, in lockstep: a rule
// that does not compile is dropped from both, so an index into one names
// the same rule in the other (`explain` reports the source).
interface CompiledRules {
  patterns: RegExp[];
  sources: string[];
}

// Compile rule sources case-insensitively, dropping any that do not parse
// (one bad rule in a fetched file must not disable detection).
function compileBlocked(sources: string[]): CompiledRules {
  const out: RegExp[] = [];
  const kept: string[] = [];
  for (const src of sources) {
    if (hasNestedQuantifier(src)) {
      editor.warn(`orchestrator: detection rule can backtrack catastrophically, skipped: ${src}`);
      continue;
    }
    try {
      out.push(new RegExp(src, "i"));
      kept.push(src);
    } catch {
      editor.warn(`orchestrator: detection rule does not compile, skipped: ${src}`);
    }
  }
  return { patterns: out, sources: kept };
}

function detectionRulesFile(): string {
  return editor.pathJoin(editor.getDataDir(), "orchestrator", "detection-rules.json");
}

function parseDetectionRules(raw: string): Omit<DetectionRules, "source"> | null {
  let parsed: unknown;
  try {
    parsed = JSON.parse(raw);
  } catch {
    return null;
  }
  if (!parsed || typeof parsed !== "object") return null;
  const p = parsed as Record<string, unknown>;
  // `Number.isFinite`, not `typeof === "number"`: `1e999` parses as `Infinity`,
  // beats every on-disk version, and `JSON.stringify` writes it back as
  // `null` — after which the file never parses again and the plugin silently
  // re-downloads and re-corrupts it on every start. `NaN` loses every
  // comparison instead, which is quieter but just as wrong.
  if (!Number.isFinite(p.version as number) || !Array.isArray(p.blocked)) return null;
  const blocked = p.blocked.filter((x): x is string => typeof x === "string" && x !== "");
  if (blocked.length === 0) return null;
  const num = (v: unknown): number | undefined =>
    typeof v === "number" && Number.isFinite(v) && v > 0 ? v : undefined;
  return {
    version: p.version as number,
    blocked,
    workMinMs: num(p.workMinMs),
    idleAfterMs: num(p.idleAfterMs),
    recentLines: num(p.recentLines),
  };
}

// Bounds on what a rules file may ask for. The patterns run on the plugin
// thread against every terminal line of every session, and when
// `detection_rules_url` is set the file is remote, mutable data — so the host
// serving it decides what this plugin executes on every render.
//
// **Length and count bound volume, not cost.** They are here because a file
// with ten thousand rules would be slow whatever the rules are. They do
// nothing about backtracking: `(a+)+$` is six characters, and against thirty
// `x`s it does not finish. That is what `hasNestedQuantifier` is for, and it
// is a heuristic, not a proof — it rejects a quantified group that contains a
// quantifier, which is the shape every published catastrophic pattern takes,
// and it does not catch ambiguous alternation (`(a|a)+`). JavaScript gives a
// regex no deadline, so a rule that gets past this and does not terminate
// hangs the plugin thread.
const RULES_MAX_PATTERNS = 64;

const RULES_MAX_PATTERN_LEN = 200;

// Star height of two or more: a group carrying a quantifier, itself
// quantified. `(a+)+`, `(a*)*`, `(?:x+y+)+`, `(a?)*`. Scans rather than
// parses — escapes are skipped, character classes are opaque, and `?` counts
// as an inner quantifier but not as an outer one, since `(a+)?` is bounded.
function hasNestedQuantifier(src: string): boolean {
  const outer: boolean[] = [];
  let quantified = false;
  let inClass = false;
  for (let i = 0; i < src.length; i++) {
    const c = src[i];
    if (c === "\\") {
      i++;
      continue;
    }
    if (inClass) {
      if (c === "]") inClass = false;
      continue;
    }
    if (c === "[") {
      inClass = true;
      continue;
    }
    if (c === "(") {
      outer.push(quantified);
      quantified = false;
      continue;
    }
    if (c === ")") {
      const inner = quantified;
      quantified = outer.pop() ?? false;
      const next = src[i + 1];
      if (inner && (next === "*" || next === "+" || next === "{")) return true;
      if (next === "*" || next === "+" || next === "?" || next === "{") quantified = true;
      continue;
    }
    if (c === "*" || c === "+" || c === "?" || c === "{") quantified = true;
  }
  return false;
}

// Returns whether the file's own patterns survived the bounds and the
// compiler. A caller that is about to persist the file needs to know: a file
// whose every rule is unusable must not be written, or the fallback repeats
// on every start with nothing to show for it.
function applyDetectionRules(rs: AgentStateRules, rules: DetectionRules): boolean {
  const dropped = rules.blocked.filter((p) => p.length > RULES_MAX_PATTERN_LEN).length;
  if (dropped > 0) editor.warn(`orchestrator: ${dropped} detection rule(s) over ${RULES_MAX_PATTERN_LEN} chars, skipped`);
  let blocked = rules.blocked
    .filter((p) => p.length <= RULES_MAX_PATTERN_LEN)
    .slice(0, RULES_MAX_PATTERNS);
  let compiled = compileBlocked(blocked);
  // The bounds and the compiler both drop rules; between them they must not
  // leave nothing detecting, which would read as "no agent ever blocked".
  const usable = compiled.patterns.length > 0;
  let meta = rules;
  if (!usable) {
    editor.warn("orchestrator: no usable detection rule in the file, using the built-ins");
    blocked = BUILTIN_BLOCKED_SOURCES;
    compiled = compileBlocked(blocked);
    // **Say which rules are actually in force.** Keeping the file's version
    // and source here made `Explain State` and `agent explain --json` report
    // `v999 (url)` while the built-ins were doing the detecting.
    meta = { ...rules, version: BUILTIN_RULES_VERSION, source: "built-in" };
  }
  rs.rules = { ...meta, blocked };
  rs.compiled = compiled;
  rs.timing.workMinMs = clampNum(rules.workMinMs, 200, 60_000, 1500);
  rs.timing.idleAfterMs = clampNum(rules.idleAfterMs, 1000, 120_000, 5000);
  rs.timing.recentLines = Math.floor(clampNum(rules.recentLines, 1, 50, 6));
  return usable;
}

// The rules file the last load could not use, by name, or null.
export function rulesFileProblem(rs: AgentStateRules): string | null {
  return rs.rulesProblem;
}

// Load the rules file if there is one (else the built-ins), then — when
// `detection_rules_url` is set — fetch the published set and adopt it if its
// version is newer than what is on disk. Best-effort throughout: a missing
// file, a bad download or an unreachable host leaves the current rules.
export async function loadDetectionRules(rs: AgentStateRules): Promise<DetectionRules> {
  const path = detectionRulesFile();
  const raw = editor.readFile(editor.localPath(path));
  const local = raw ? parseDetectionRules(raw) : null;
  rs.rulesProblem = null;
  if (local) applyDetectionRules(rs, { ...local, source: "file" });
  else if (raw) {
    rs.rulesProblem = editor.pathBasename(path);
    editor.warn(`orchestrator: ${path} is not a rules file, using built-in rules`);
  }
  const url = (dockSettings().detection_rules_url ?? "").trim();
  if (url && /^https?:\/\//i.test(url)) {
    // The editor's own HTTP client, into a scratch file beside the rules;
    // the file only replaces the rules once it parses and is newer.
    const scratch = editor.pathJoin(editor.getDataDir(), "orchestrator", "detection-rules.fetched.json");
    // One fetch at a time. Two in flight — the palette's Reload while the
    // startup load is still running — write and read the same scratch file
    // and each can parse the other's half-written download. A unique name per
    // fetch would fix that too, but there is no delete in the plugin file API,
    // so the scratch files would accumulate without bound.
    if (rs.fetchInFlight) return rs.rules;
    rs.fetchInFlight = true;
    try {
      const r = await editor.httpFetch(url, scratch);
      const fetched = r.exit_code === 0 ? editor.readFile(editor.localPath(scratch)) : null;
      const remote = fetched ? parseDetectionRules(fetched) : null;
      if (!remote) {
        editor.warn(`orchestrator: could not fetch detection rules from ${url}: ${r.stderr || "not a rules file"}`);
      } else if (remote.version > (local?.version ?? 0)) {
        // **Apply first, persist only if it worked.** Writing before knowing
        // whether a single rule survives puts an unusable file on disk, where
        // it is re-read and re-rejected on every start, with the network no
        // longer involved.
        if (applyDetectionRules(rs, { ...remote, source: "url" })) {
          editor.replaceFile(editor.localPath(path), JSON.stringify(remote, null, 2));
          editor.info(`orchestrator: detection rules v${remote.version} fetched from ${url}`);
        } else {
          editor.warn(`orchestrator: detection rules from ${url} had no usable rule, not saved`);
        }
      }
    } catch (e) {
      editor.warn(`orchestrator: detection rules fetch failed: ${String(e)}`);
    } finally {
      rs.fetchInFlight = false;
    }
  } else if (url) {
    editor.warn(`orchestrator: detection_rules_url must be http(s): ${url}`);
  }
  return rs.rules;
}

// The most recent line of the agent terminal that reads as a question for
// the user, with the rule that matched it — or null when none does.
export function agentQuestionMatch(rs: AgentStateRules, s: AgentSession): { line: string; rule: string; index: number } | null {
  const lines = questionLines(s);
  for (let i = lines.length - 1; i >= 0; i--) {
    const idx = rs.compiled.patterns.findIndex((re) => re.test(lines[i]));
    if (idx >= 0) {
      const rule = rs.compiled.sources[idx] ?? String(rs.compiled.patterns[idx]);
      return { line: lines[i], rule, index: idx };
    }
  }
  return null;
}

// The lines a question is looked for in: the bottom of the screen when it
// has been read — it is what the agent shows now — else the cursor-row
// history. Not both: the history keeps lines from screens a full-screen TUI
// has long since redrawn over, and one of them (a first-run "Press Enter to
// continue") kept an agent "waiting on you" for good. While the first read
// is still on its way the history is not trusted either, so a stale line
// cannot announce a question for the moment before it arrives.
function questionLines(s: AgentSession): string[] {
  if (s.screenTail !== undefined) return s.screenTail;
  if (s.screenTailPending) return [];
  return s.recentLines ?? [];
}

// The question as a person would read it. A rule often matches a menu's
// footer (`Esc to cancel · Tab to amend`, `Enter to confirm`) below the
// question itself, so the nearest line above it that asks something
// (`Do you want to proceed?`) is the one to show; failing that, the line
// that matched.
export function agentQuestionText(rs: AgentStateRules, s: AgentSession): string | null {
  const q = agentQuestionMatch(rs, s);
  if (!q) return null;
  if (q.line.includes("?")) return q.line;
  const context = s.screenTail !== undefined ? (s.screenContext ?? s.screenTail) : questionLines(s);
  const at = context.lastIndexOf(q.line);
  for (let i = at - 1; i >= 0 && i >= at - QUESTION_CONTEXT_LINES; i--) {
    // A divider (`────`, `╌╌╌╌`) closes the prompt's box: what is above it
    // is earlier output, not this question.
    if (/^[\s─━═╌╍┄┅┈┉\-_=|│┃╭╮╰╯┌┐└┘]+$/.test(context[i])) break;
    // A line that asks: a word ending in `?`. Not `? for shortcuts` (a
    // footer), not a lone `?` (a key hint), not `a ? b : c` (code).
    if (/\w\?(\s|$|[)\]"'])/.test(context[i])) return context[i];
  }
  return q.line;
}

// Whether the bottom of the agent's screen reads as a question and has not
// changed for the idle window, though output keeps arriving. Only the
// screen counts here, not the cursor-row history: it is the screen that
// has to have settled.
function screenSettledOnQuestion(rs: AgentStateRules, s: AgentSession): boolean {
  return (
    s.screenTail !== undefined &&
    s.screenTailSince !== undefined &&
    (s.screenTailReads ?? 0) >= SETTLED_READS &&
    Date.now() - s.screenTailSince >= rs.timing.idleAfterMs &&
    agentQuestionMatch(rs, s) !== null
  );
}

// The question line alone (the notice's repeat guard keys on it).
export function agentQuestionLine(rs: AgentStateRules, s: AgentSession): string | null {
  return agentQuestionMatch(rs, s)?.line ?? null;
}

function agentWaitsForInput(rs: AgentStateRules, s: AgentSession): boolean {
  return agentQuestionMatch(rs, s) !== null;
}

export function explainState(rs: AgentStateRules, s: AgentSession): StateExplanation {
  const state = sessionState(rs, s);
  const age = s.lastOutputAt === null ? null : Date.now() - s.lastOutputAt;
  const secs = (ms: number): string => `${(ms / 1000).toFixed(1)}s`;
  const q = agentQuestionMatch(rs, s);
  const reasons: string[] = [];
  if (s.discovered) reasons.push("on-disk worktree with no live window");
  else if (s.pending) reasons.push("workspace still being created");
  else if (s.oscRunning === true) reasons.push("shell integration marks a command as running (OSC 133/9;4)");
  else if (age === null && s.terminalId === null) reasons.push("no agent terminal in this window");
  else if (age === null) reasons.push("the terminal has produced no output yet, or it exited");
  else {
    if (s.oscRunning === false) reasons.push("shell integration marks the last command finished");
    if (age < rs.timing.idleAfterMs && s.oscRunning !== false && screenSettledOnQuestion(rs, s) && q) {
      reasons.push(
        `output ${secs(age)} ago, but the bottom of the screen has read the same for ${secs(Date.now() - s.screenTailSince!)} (${s.screenTailReads} reads)`,
      );
      reasons.push(`line ${JSON.stringify(q.line)} matched rule ${q.index + 1}: /${q.rule}/i`);
    } else if (age < rs.timing.idleAfterMs && s.oscRunning !== false) {
      reasons.push(`output ${secs(age)} ago, inside the ${secs(rs.timing.idleAfterMs)} idle window`);
    } else {
      reasons.push(`quiet for ${secs(age)} (idle window ${secs(rs.timing.idleAfterMs)})`);
      if (q) reasons.push(`line ${JSON.stringify(q.line)} matched rule ${q.index + 1}: /${q.rule}/i`);
      else reasons.push(`none of the last ${rs.timing.recentLines} lines reads as a question`);
      if (!q) {
        if (s.workedSinceSeen && s.id !== editor.activeWindow()) {
          reasons.push(`a burst of output of at least ${secs(rs.timing.workMinMs)} arrived while another window was active and has not been viewed`);
        } else if (s.workedSinceSeen) {
          reasons.push("unseen work, but this window is active so it counts as seen");
        } else {
          reasons.push("no unseen work since the window was last viewed");
        }
      }
    }
  }
  return {
    state,
    reasons,
    // The question in its own words — the line the rule matched is in
    // `reasons` (it is often the menu's footer).
    question: agentQuestionText(rs, s),
    rule: q ? q.rule : null,
    outputAgeMs: age,
    osc: s.oscRunning ?? null,
    unseenWork: s.workedSinceSeen === true,
    recentLines: [...(s.recentLines ?? []), ...(s.screenTail ?? [])],
    rules: { version: rs.rules.version, source: rs.rules.source },
  };
}

// Coarse activity for a session, derived from how recently its terminal
// produced output plus two heuristics over what it printed. This is the
// single source of truth — the stored `state` field is just a cache of
// this for persistence/sorting.
export function sessionState(rs: AgentStateRules, s: AgentSession): AgentState {
  // An explicit OSC activity signal (shell integration / progress) is
  // authoritative over the output-timing heuristic: a command running keeps
  // the workspace "working" even while it prints nothing.
  if (s.oscRunning === true) return "working";
  // No output ever: a window with no agent terminal has nothing to wait
  // on (idle); one that has a terminal we haven't heard from — or whose
  // terminal exited — is a blank ("unknown").
  if (s.lastOutputAt === null) return s.terminalId === null ? "idle" : "unknown";
  // A finished OSC command flips out of "working" at once rather than
  // riding out timing.idleAfterMs; otherwise recent output means working —
  // unless the output changes nothing that matters: an agent sitting on a
  // question can keep printing (Claude Code blinks the bullet of a tool
  // call awaiting permission, twice a second, for as long as it waits).
  if (s.oscRunning !== false && Date.now() - s.lastOutputAt < rs.timing.idleAfterMs) {
    return screenSettledOnQuestion(rs, s) ? "blocked" : "working";
  }
  // Quiet. A question on screen needs the user regardless of anything
  // else; otherwise unseen work is "done" until they look at it.
  if (agentWaitsForInput(rs, s)) return "blocked";
  if (s.workedSinceSeen && s.id !== editor.activeWindow()) return "done";
  return "idle";
}

export function noteRecentLine(rs: AgentStateRules, s: AgentSession, line: string): void {
  const clean = line
    .replace(/\x1b\][^\x07\x1b]*(?:\x07|\x1b\\)?/g, "")
    .replace(/\x1b\[[0-9;?]*[ -\/]*[@-~]/g, "")
    .replace(/\x1b[()#][\x20-\x7e]/g, "")
    .replace(/\x1b[\x20-\x7e]/g, "")
    // eslint-disable-next-line no-control-regex
    .replace(/[\x00-\x08\x0b-\x1f\x7f]/g, "")
    .trim();
  if (clean === "") return;
  const lines = s.recentLines ?? [];
  if (lines[lines.length - 1] === clean) return;
  lines.push(clean);
  if (lines.length > rs.timing.recentLines) lines.splice(0, lines.length - rs.timing.recentLines);
  s.recentLines = lines;
}

// `runAgent` reads a stamp for the ~15s after a launch, so anything older is
// dead weight in a long-lived editor.
const TERMINAL_STAMP_TTL_MS = 60_000;

export function noteTerminalOutput(rs: AgentStateRules, terminalId: number): void {
  rs.outputAt.set(terminalId, Date.now());
}

export function noteTerminalExit(rs: AgentStateRules, terminalId: number): void {
  rs.exitAt.set(terminalId, Date.now());
  rs.outputAt.delete(terminalId);
}

// When the terminal last printed, or exited; undefined when it has not.
export function terminalOutputTime(rs: AgentStateRules, terminalId: number): number | undefined {
  return rs.outputAt.get(terminalId);
}

export function terminalExitTime(rs: AgentStateRules, terminalId: number): number | undefined {
  return rs.exitAt.get(terminalId);
}

export function reapTerminalStamps(rs: AgentStateRules): void {
  const cutoff = Date.now() - TERMINAL_STAMP_TTL_MS;
  for (const m of [rs.outputAt, rs.exitAt]) {
    for (const [id, at] of [...m]) if (at < cutoff) m.delete(id);
  }
}

// The timings in force (see `timing`).
export function idleAfterMs(rs: AgentStateRules): number {
  return rs.timing.idleAfterMs;
}

export function workMinMs(rs: AgentStateRules): number {
  return rs.timing.workMinMs;
}

export function recentLineCount(rs: AgentStateRules): number {
  return rs.timing.recentLines;
}

export const STATE_SYMBOL: Record<AgentState, StatusSymbol> = {
  // In progress — amber/warning, an asterisk reads as "busy/spinner".
  working: { glyph: "*", fg: "diagnostic.warning_fg" },
  // Needs you — a solid red dot, the only glyph meant to pull the eye.
  blocked: { glyph: "●", fg: "diagnostic.error_fg" },
  // Unseen finished work — a green check: something to review.
  done: { glyph: "✓", fg: "ui.file_status_added_fg" },
  // Quiet / nothing pending — a small dim dot. Deliberately understated:
  // idle is the resting state, so it shouldn't draw the eye.
  idle: { glyph: "·", fg: "ui.menu_disabled_fg" },
  // No signal at all (never printed, or the terminal exited).
  unknown: { glyph: "?", fg: "ui.menu_disabled_fg" },
};
