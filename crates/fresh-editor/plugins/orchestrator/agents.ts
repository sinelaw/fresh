/// <reference path="../lib/fresh.d.ts" />

// Agents a workspace can start: the presets the form offers, the argv each
// launches with, and the system prompt that teaches an agent the fresh CLI.

import { type AgentLaunchOptions, agentEnvNames, findAgent, resolveAgentLaunch as resolveAgentArgv, resumeArgvFor, splitAgentCmd } from "../lib/agent_launch.ts";
import { AGENT_REGISTRY, type AgentEntry } from "../lib/agent_registry.ts";
import { homeDir } from "./util.ts";

const editor = getEditor();

// Whether a workspace's spawned agent gets a capability token at all. Passed to
// the host as `allowScript` on *every* workspace creation, which mints a
// `FRESH_CMD_TOKEN` bound to the new window — so asking is unconditional and
// the "Teach Fresh CLI" toggle only controls whether the agent is *told* about
// it (the system-prompt injection). The host declines to mint one for a
// terminal that runs on another machine, which has no way to reach the socket
// the token is presented to (fresh#4057).
//
// The grant is all-or-nothing: a script can call anything the plugin API
// exposes, so there is no narrower honest setting. What bounds an agent is the
// window its token is bound to, not a list of verbs.
export const FRESH_CLI_ALLOW_SCRIPT = true;

// Contract injected on launch when "Teach Fresh CLI" is on.
// Deliberately a pointer, not a manual: it names no API at all, because the
// editor surface is thousands of lines and moves. It teaches the loop —
// read the guide, look each call up, then act — and carries only what the
// guide cannot: the sandbox escape, the queued-mutation trap, and the policy
// for working in a workspace someone is watching.
export const FRESH_CLI_SYSTEM_PROMPT = [
  "You are running inside a Fresh editor workspace and can drive it \u2014 arrange panes, open files, show output, start other agents \u2014 by submitting TypeScript to the editor's plugin runtime.",
  "Always invoke the CLI through $FRESH_BIN: that variable is the exact binary running this workspace, which a `fresh` on PATH may not be.",
  "",
  "Learn before you act. Both of these are ordinary local reads \u2014 they work anywhere, including inside a sandbox, and never touch the editor:",
  "    \"$FRESH_BIN\" --skill                   the verbs, the calling convention, worked examples",
  "    \"$FRESH_BIN\" --cmd script api <query>  search this build's API by name and description",
  "Look up every call before you use it. Do not guess names or signatures, and do not read this message as an inventory \u2014 it lists no API. Prefer `script api` over opening the declaration files, which are thousands of lines and will bury your context.",
  "",
  "Only `script run` reaches the editor. If it fails saying the control socket cannot be reached, you are sandboxed rather than editor-less \u2014 the socket lives outside the workspace \u2014 so re-run that command outside your sandbox instead of concluding the editor is gone.",
  "Pipe scripts in on stdin; do not leave scratch .ts files behind in the user's repository.",
  "Mutations are queued, so a read in the same script sees the state from before them \u2014 await the mutation, or `await editor.flush()`. Inside a script FRESH_WINDOW_ID is a predefined constant naming your window, not an environment variable; prefer calls taking an explicit id over whatever happens to be focused.",
  "You are changing a workspace a human is watching: prefer reversible moves, do not close or overwrite panes you were not asked to touch, and read back what you changed before reporting success.",
].join("\n");

// The registry entry a typed command runs, or null for a bare terminal /
// unknown command. Drives which agent-only controls (Auto mode, Start prompt)
// the form surfaces.
export function agentEntryForCmd(cmd: string): AgentEntry | null {
  return findAgent(splitAgentCmd(cmd))?.entry ?? null;
}

// Presets for the New Session "Agent Command" dropdown: the plain shell
// (default), every registry agent (which a restart will resume), and a
// "custom…" entry that just hands focus to the free-text field so the user can
// type any command. Built from the registry so adding an agent surfaces it in
// the UI automatically. `custom` presets leave the command untouched.
export interface AgentPreset {
  label: string;
  cmd: string;
  key: string;
  resumes: boolean;
  custom?: boolean;
}

export function agentPresets(): AgentPreset[] {
  const presets: AgentPreset[] = [
    { label: editor.t("form.agent_terminal"), cmd: "", key: "agent-preset-terminal", resumes: false },
  ];
  for (const e of AGENT_REGISTRY) {
    presets.push({
      label: e.label ?? e.id,
      cmd: e.id,
      key: `agent-preset-${e.id}`,
      resumes: true,
    });
  }
  presets.push({
    label: editor.t("form.agent_custom"),
    cmd: "",
    key: "agent-preset-custom",
    resumes: false,
    custom: true,
  });
  return presets;
}

// `resolveAgentLaunch` with this editor's environment and home folder.
export async function resolveAgentLaunch(argv: string[], opts: AgentLaunchOptions) {
  const env = new Map<string, string>();
  for (const n of agentEnvNames()) env.set(n, (await editor.getEnvAsync(n)) ?? "");
  return resolveAgentArgv(argv, opts, { env: (n) => env.get(n) ?? "", home: homeDir() });
}

/** How `agent` rejoins session `id`, per the agent registry. `exact` is
 *  false when only "the newest in this folder" can be resumed: no id, or one
 *  the agent can't be handed. */
export function resumeArgv(agent: string, id: string): { argv: string[]; exact: boolean } | null {
  return resumeArgvFor(agent, id);
}
