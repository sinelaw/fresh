/**
 * How a typed agent command becomes the argv Fresh launches, the argv that
 * resumes its conversation after a restart, and the argv that starts it
 * afresh. Pure functions over the agent registry; the editor is reached only
 * through the `env`/`home` the caller passes in.
 */

import { AGENT_REGISTRY, agentEntryForBase, namedSession, UUID_RE } from "./agent_registry.ts";
import type { AgentEntry, AgentPromptArg } from "./agent_types.ts";

/** Split a typed command into argv. Single quotes are literal; a backslash
 *  escapes a quote, a backslash, or (outside quotes) a space. A quoted empty
 *  string is an argument of its own. `[]` for blank input. */
export function splitAgentCmd(s: string): string[] {
  const out: string[] = [];
  let cur = "";
  let inWord = false;
  let quote: '"' | "'" | null = null;
  for (let i = 0; i < s.length; i++) {
    const c = s[i];
    if (quote === "'") {
      if (c === "'") quote = null;
      else cur += c;
      continue;
    }
    // Only before a character that would otherwise end or quote the word,
    // so a Windows path (`C:\Tools\claude.exe`) is read as typed.
    const next = s[i + 1];
    if (c === "\\" && next !== undefined && (quote === null ? " \t\"'\\".includes(next) : next === '"' || next === "\\")) {
      cur += s[++i];
      inWord = true;
      continue;
    }
    if (quote === '"') {
      if (c === '"') quote = null;
      else cur += c;
      continue;
    }
    if (c === '"' || c === "'") {
      quote = c;
      inWord = true;
      continue;
    }
    if (c === " " || c === "\t") {
      if (inWord) out.push(cur);
      cur = "";
      inWord = false;
      continue;
    }
    cur += c;
    inWord = true;
  }
  if (inWord) out.push(cur);
  return out;
}

/** A v4-style uuid naming an agent conversation; uniqueness, not secrecy. */
export function agentSessionUuid(): string {
  const hex = "0123456789abcdef";
  let s = "";
  for (let i = 0; i < 32; i++) {
    if (i === 8 || i === 12 || i === 16 || i === 20) s += "-";
    if (i === 12) s += "4";
    else if (i === 16) s += hex[8 + Math.floor(Math.random() * 4)];
    else s += hex[Math.floor(Math.random() * 16)];
  }
  return s;
}

/** A command split around the agent it runs: `prefix` is a launcher in front
 *  of it (`env K=V`, `npx -y`, `pnpm dlx`), `agent` the word naming the agent,
 *  `args` what follows. `env` holds the launcher's `K=V` assignments. */
export interface AgentCommand {
  entry: AgentEntry;
  prefix: string[];
  agent: string;
  args: string[];
  env: Record<string, string>;
}

/** The registry name of a program or package word: no directory, no Windows
 *  extension, no npm scope or version (`@openai/codex@1.2` → `codex`). */
export function agentBaseName(word: string): string {
  let b = word.split(/[\\/]/).pop() ?? word;
  if (word.startsWith("@") && word.includes("/")) b = word.slice(word.indexOf("/") + 1);
  const at = b.indexOf("@", 1);
  if (at > 0) b = b.slice(0, at);
  return b.replace(/\.(exe|cmd|bat|ps1)$/i, "");
}

const RUNNERS = new Set(["npx", "bunx", "pnpx", "uvx"]);
const DLX = new Set(["pnpm", "yarn", "bun"]);

/** Find the agent in `argv`, looking past `env` and package runners. */
export function findAgent(argv: string[]): AgentCommand | null {
  const env: Record<string, string> = {};
  let i = 0;
  for (;;) {
    const base = agentBaseName(argv[i] ?? "");
    if (base === "env") {
      i++;
      while (i < argv.length) {
        const a = argv[i];
        if (a === "-u" || a === "--unset") i += 2;
        else if (a === "-i" || a === "-" || a === "--ignore-environment" || a === "--") i++;
        else if (/^[A-Za-z_][A-Za-z0-9_]*=/.test(a)) {
          const eq = a.indexOf("=");
          env[a.slice(0, eq)] = a.slice(eq + 1);
          i++;
        } else break;
      }
      continue;
    }
    if (RUNNERS.has(base) || (DLX.has(base) && (argv[i + 1] === "dlx" || argv[i + 1] === "x"))) {
      i += RUNNERS.has(base) ? 1 : 2;
      while (i < argv.length && argv[i].startsWith("-")) i++;
      continue;
    }
    break;
  }
  if (i >= argv.length) return null;
  const entry = agentEntryForBase(agentBaseName(argv[i]));
  if (!entry) return null;
  return { entry, prefix: argv.slice(0, i), agent: argv[i], args: argv.slice(i + 1), env };
}

/** The flag name of an argument (`--model=opus` → `--model`), or null for a
 *  positional. */
function flagName(arg: string): string | null {
  if (!arg.startsWith("-") || arg === "-" || arg === "--") return null;
  const eq = arg.indexOf("=");
  return eq > 0 ? arg.slice(0, eq) : arg;
}

/** Group flag arguments with their value (`["--a", "x", "--b"]` →
 *  `[["--a","x"],["--b"]]`): a word that isn't a flag belongs to the flag
 *  before it. */
function flagGroups(args: string[]): string[][] {
  const groups: string[][] = [];
  for (const a of args) {
    if (flagName(a) === null && groups.length > 0 && groups[groups.length - 1].length === 1) {
      groups[groups.length - 1].push(a);
    } else {
      groups.push([a]);
    }
  }
  return groups;
}

/** What a flag group sets, to tell a repeat from a different setting: the
 *  flag, plus the key of a `-c key=value` config override. */
function settingKey(group: string[]): string {
  const name = flagName(group[0]) ?? group[0];
  if (name === "-c" || name === "--config") {
    const value = group[0].includes("=") ? group[0].slice(group[0].indexOf("=") + 1) : group[1] ?? "";
    return `${name} ${value.split("=")[0]}`;
  }
  return name;
}

/** `extra` without the settings `args` already makes: a typed
 *  `--permission-mode plan` is not followed by Auto mode's own. */
export function withoutRepeats(args: string[], extra: string[]): string[] {
  const typed = new Set(flagGroups(args).map(settingKey));
  return flagGroups(extra).filter((g) => !typed.has(settingKey(g))).flat();
}

/** `args` without the flags that pick a session (`--resume <id>`,
 *  `--continue`, `--fork-session`, `--session-id <id>`): what a resume or a
 *  fresh start keeps of what the user typed. */
function withoutSessionFlags(args: string[], entry: AgentEntry): string[] {
  const p = entry.spec.provision;
  if (!p) return args;
  const valued = new Set([p.idFlag, ...(p.idFlags ?? [])]);
  const bare = new Set([...(p.sessionFlags ?? []), ...(p.forkFlags ?? [])]);
  const out: string[] = [];
  for (let i = 0; i < args.length; i++) {
    const name = flagName(args[i]);
    if (name !== null && bare.has(name)) continue;
    if (name !== null && valued.has(name)) {
      // `--resume` alone opens a picker; its value is the next word only
      // when that word isn't another flag.
      if (!args[i].includes("=") && i + 1 < args.length && flagName(args[i + 1]) === null) i++;
      continue;
    }
    out.push(args[i]);
  }
  return out;
}

function fillId(template: string[], id: string): string[] {
  return template.map((a) => a.replace("{id}", id));
}

/** The argv that rejoins conversation `id` of the agent `agent` names, and
 *  whether it is that exact conversation; with no usable id, the agent's
 *  "newest in this folder" form, which is not. Null for an unknown agent. */
export function resumeArgvFor(agent: string, id: string): { argv: string[]; exact: boolean } | null {
  const found = findAgent(splitAgentCmd(agent));
  if (!found) return null;
  const { entry } = found;
  const head = [...found.prefix, found.agent, ...withoutSessionFlags(found.args, entry)];
  const p = entry.spec.provision;
  if (p && id && UUID_RE.test(id)) return { argv: [...head, ...fillId(p.resumeArgs, id)], exact: true };
  const c = entry.spec.continue;
  if (c?.byId && id && (!c.idPattern || c.idPattern.test(id))) {
    return { argv: [...head, ...fillId(c.byId, id)], exact: true };
  }
  if (c) return { argv: [...head, ...c.resumeArgs], exact: false };
  return null;
}

/** Build the argv fragment that hands `prompt` to an agent per its prompt style. */
export function agentPromptArgs(spec: AgentPromptArg, prompt: string): string[] {
  return spec.style === "flag" ? [spec.flag, prompt] : [prompt];
}

/** Fold the Fresh CLI contract into an agent's first message, for agents
 *  without a system-prompt flag. With no message the agent is told to wait. */
export function combineFreshCliPrompt(contract: string, userPrompt: string): string {
  if (!userPrompt) return `${contract}\n\nAcknowledge in one line, then wait for the user's request.`;
  return `${contract}\n\n---\n\n${userPrompt}`;
}

export interface AgentLaunchOptions {
  auto?: boolean;
  prompt?: string;
  systemPrompt?: string;
  /** Mint a session id for agents that take one (default true). Off for an
   *  agent on another machine, whose restart Fresh can't resume. */
  pinSession?: boolean;
}

export interface AgentLaunchContext {
  /** The editor's environment (the variables `agentEnvNames` lists); the
   *  command's own `env K=V` wins over it. */
  env: (name: string) => string;
  home: string;
}

/** The environment variables an agent's launch is resolved with. */
export function agentEnvNames(): string[] {
  return [...new Set(AGENT_REGISTRY.flatMap((e) => (e.spec.provision?.configDir ? [e.spec.provision.configDir.env] : [])))];
}

/** What to run, per the registry:
 *  - `launch` starts the agent now;
 *  - `resume` rejoins its conversation after a restart;
 *  - `relaunch` starts it afresh, never reusing the pinned id or the start
 *    prompt (when resume is off, or another terminal would rejoin the same
 *    "newest" conversation);
 *  - `transcript(cwd)` is where the conversation will be, if the agent says.
 *  The user's own flags ride all three; Auto mode's flags too, unless typed.
 *  An unknown command passes through with none of them. */
export function resolveAgentLaunch(
  argv: string[],
  opts: AgentLaunchOptions,
  ctx: AgentLaunchContext,
): { launch: string[]; resume?: string[]; relaunch?: string[]; transcript?: (cwd: string) => string } {
  const found = findAgent(argv);
  if (!found) return { launch: argv };
  const { entry } = found;
  const head = [...found.prefix, found.agent];
  const kept = withoutSessionFlags(found.args, entry);
  const auto = opts.auto && entry.auto ? withoutRepeats(found.args, entry.auto) : [];

  // The start prompt and a prompt-style Fresh CLI contract seed the first
  // turn only; a flag-style contract is part of every fresh start.
  const prompt = (opts.prompt ?? "").trim();
  const sysPrompt = (opts.systemPrompt ?? "").trim();
  const sysFlagArgs = sysPrompt && entry.systemPrompt?.via === "flag" ? [entry.systemPrompt.flag, sysPrompt] : [];
  const firstMessage = sysPrompt && entry.systemPrompt?.via === "prompt" ? combineFreshCliPrompt(sysPrompt, prompt) : prompt;
  const promptArgs = firstMessage && entry.prompt ? agentPromptArgs(entry.prompt, firstMessage) : [];

  const typed = [...argv, ...auto, ...sysFlagArgs];
  const relaunch = [...head, ...kept, ...auto, ...sysFlagArgs];
  const resumeWith = (template: string[]) => [...head, ...template, ...kept, ...auto];
  const latest = entry.spec.continue ? resumeWith(entry.spec.continue.resumeArgs) : undefined;
  const transcriptOf = (id: string) => {
    const p = entry.spec.provision;
    if (!p?.transcriptFor || !p.configDir) return undefined;
    const name = p.configDir.env;
    const dir = (found.env[name] ?? ctx.env(name)) || `${ctx.home}/${p.configDir.home}`;
    return (cwd: string) => p.transcriptFor!(cwd, id, dir);
  };

  const p = entry.spec.provision;
  if (p) {
    // A command that already picks its session isn't given a minted id (the
    // agent refuses both). It resumes by the id it names, unless it forks
    // that conversation into a new, unknown id: then by the newest.
    const named = namedSession([found.agent, ...found.args], p);
    if (named) {
      const forks = found.args.some((a) => (p.forkFlags ?? []).includes(flagName(a) ?? ""));
      const byId = named.id && !forks;
      return {
        launch: [...typed, ...promptArgs],
        resume: byId ? resumeWith(fillId(p.resumeArgs, named.id!)) : latest,
        relaunch,
        transcript: byId ? transcriptOf(named.id!) : undefined,
      };
    }
    if (opts.pinSession !== false) {
      const id = agentSessionUuid();
      return {
        launch: [...typed, p.idFlag, id, ...promptArgs],
        resume: resumeWith(fillId(p.resumeArgs, id)),
        relaunch,
        transcript: transcriptOf(id),
      };
    }
  }
  return { launch: [...typed, ...promptArgs], resume: latest, relaunch };
}
