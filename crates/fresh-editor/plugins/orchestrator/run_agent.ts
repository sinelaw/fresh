/// <reference path="../lib/fresh.d.ts" />

// Run Agent: launch an agent into the workspace already open, in a new
// terminal there.

import { splitAgentCmd } from "../lib/agent_launch.ts";
import { FRESH_CLI_ALLOW_SCRIPT, FRESH_CLI_SYSTEM_PROMPT, agentEntryForCmd, resolveAgentLaunch } from "./agents.ts";
import { isLocalDir } from "./ssh.ts";

const editor = getEditor();

// =============================================================================
// "Run Agent…" — launch a starting process into the CURRENT workspace
//
// The dialog itself is the New-Workspace form with its "Launch in" switch set
// to "current" (see `NewSessionForm.target`); only the launch below is
// specific to this target.
// =============================================================================

// Options a Run-Agent launch carries, mirroring the dialogue's per-agent
// controls. `auto`/`prompt`/`teachFreshCli` are only honoured for an agent
// whose registry entry supports each (a bare terminal ignores all three).
export interface RunAgentLaunchOpts {
  auto: boolean;
  prompt: string;
  teachFreshCli: boolean;
}

// Launch `cmd` as a terminal in the CURRENT window — no new worktree, no new
// window. Reuses `resolveAgentLaunch` for the argv (session-id pin, auto
// flags, the Fresh CLI contract) and mints the same capability token the
// dialogue does via the extended `createTerminal`, so the agent can drive the
// editor exactly like a dialogue-launched one.
export async function launchAgentInCurrentWorkspace(
  cmd: string,
  opts: RunAgentLaunchOpts,
): Promise<number | null> {
  const trimmedCmd = cmd.trim();
  const cwd = editor.getCwd();
  const entry = agentEntryForCmd(trimmedCmd);
  // "Teach Fresh CLI": inject the CLI contract on launch. Asking for the
  // capability token is unconditional (see `allowScript` below) — `teach` only
  // gates the contract.
  //
  // Never in a workspace whose terminals run on another machine. The contract
  // tells the agent to drive the editor through `"$FRESH_BIN" --cmd …`, and
  // the host hands those variables only to a terminal that runs where the
  // editor does, so on an SSH host or in a container there is no binary and no
  // socket behind them. Worse than useless: the contract reads a failure to
  // reach the socket as "you are sandboxed, run it outside the sandbox", so a
  // remote agent keeps chasing a channel it can never have (fresh#4057). The
  // dialogue hides the toggle there (`teachApplies`); this is the gate for
  // every caller, the plugin API's `runAgent` included.
  const teachable = !!opts.teachFreshCli && !editor.terminalsRunElsewhere();
  const teach = teachable && entry?.systemPrompt ? entry.systemPrompt : null;
  const argv = splitAgentCmd(trimmedCmd);
  // Keep the resume argv: it is what lets a finished agent be picked back up
  // (status-bar "Resume claude", or a workspace restore) instead of relaunching
  // as a brand-new conversation. Dropping it here was why an agent started in
  // the current workspace restarted as a bare shell.
  const { launch, resume, relaunch, transcript } = await resolveAgentLaunch(argv, {
    auto: opts.auto,
    prompt: opts.prompt,
    systemPrompt: teach ? FRESH_CLI_SYSTEM_PROMPT : undefined,
  });
  try {
    const created = await editor.createTerminal({
      cwd,
      command: launch.length > 0 ? launch : undefined,
      resume,
      relaunch,
      resumeRequires: transcript && (await isLocalDir(cwd)) ? transcript(cwd) : undefined,
      title: launch.length > 0 ? editor.pathBasename(launch[0]) || launch[0] : undefined,
      // Always ask for the capability token bound to THIS window + allowlist,
      // so `fresh --cmd ...` from inside the terminal is authorised — matching
      // the dialogue, where asking is unconditional and only the prompt is
      // gated by "Teach Fresh CLI". The host withholds it from a terminal that
      // runs on another machine, where there would be no socket to present it
      // to; that decision is the host's, not something to second-guess here.
      allowScript: FRESH_CLI_ALLOW_SCRIPT,
      focus: true,
    });
    // The terminal's id, so `runAgent` can judge readiness by this terminal
    // alone.
    return typeof created?.terminalId === "number" ? created.terminalId : null;
  } catch (e) {
    editor.setStatus(
      editor.t("status.prefix", { msg: e instanceof Error ? e.message : String(e) }),
    );
    return null;
  }
}
