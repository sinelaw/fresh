import type { AgentEntry } from "./agent_types.ts";

// opencode (SST): `--continue` resumes the latest session in the cwd,
// `--session <id>` a known one.
// "Auto"/YOLO mode is config-driven (permissions in opencode.json), so it
// has no launch flag — the checkbox is hidden. `--prompt` submits the text as
// the first message (it does not merely seed the input box).
export const OPENCODE: AgentEntry = {
  id: "opencode",
  label: "opencode",
  match: /^opencode(-ai)?$/,
  spec: { continue: { resumeArgs: ["--continue"], byId: ["--session", "{id}"], idPattern: /^ses_[A-Za-z0-9]+$/ } },
  prompt: { style: "flag", flag: "--prompt" },
  systemPrompt: { via: "prompt" },
};
