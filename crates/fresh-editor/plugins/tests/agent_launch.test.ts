/** Agent launch: the argv Fresh starts an agent with, resumes it with, and starts it afresh with. */
import {
  agentBaseName,
  findAgent,
  resolveAgentLaunch,
  resumeArgvFor,
  splitAgentCmd,
  withoutRepeats,
} from "../lib/agent_launch.ts";

let failures = 0;
function eq(actual: unknown, expected: unknown, name: string): void {
  const a = JSON.stringify(actual);
  const e = JSON.stringify(expected);
  if (a !== e) {
    console.log(`FAIL ${name}\n  got      ${a}\n  expected ${e}`);
    failures++;
  } else {
    console.log(`ok   ${name}`);
  }
}

const UUID = /^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$/;
const ID = "07297126-25ab-45a6-9fd2-5eb5e460298b";
const ctx = { env: () => "", home: "/home/u" };
const launch = (cmd: string, opts = {}) => resolveAgentLaunch(splitAgentCmd(cmd), opts, ctx);
// The minted id, where `argv` pins one.
const pinned = (argv: string[]) => argv[argv.indexOf("--session-id") + 1];

// ── Tokenizer ───────────────────────────────────────────────────────
eq(splitAgentCmd(""), [], "split: blank");
eq(splitAgentCmd(`claude --append "hello world"`), ["claude", "--append", "hello world"], "split: double quotes");
eq(splitAgentCmd(`claude --append 'it''s'`), ["claude", "--append", "its"], "split: single quotes join");
eq(splitAgentCmd(`claude --append-system-prompt "" --model x`), ["claude", "--append-system-prompt", "", "--model", "x"], "split: an empty quoted argument is kept");
eq(splitAgentCmd(`claude --x "say \\"hi\\""`), ["claude", "--x", `say "hi"`], "split: escaped quote inside double quotes");
eq(splitAgentCmd(`claude --add-dir my\\ dir`), ["claude", "--add-dir", "my dir"], "split: escaped space");
eq(splitAgentCmd(`C:\\Tools\\claude.exe -c`), ["C:\\Tools\\claude.exe", "-c"], "split: a Windows path keeps its backslashes");
eq(splitAgentCmd(`'a\\b'`), ["a\\b"], "split: single quotes are literal");

// ── Finding the agent ───────────────────────────────────────────────
eq(agentBaseName("/usr/local/bin/claude"), "claude", "base: directory");
eq(agentBaseName("C:\\Tools\\claude.exe"), "claude", "base: Windows extension");
eq(agentBaseName("@anthropic-ai/claude-code@latest"), "claude-code", "base: npm scope and version");
const found = (cmd: string) => {
  const f = findAgent(splitAgentCmd(cmd));
  return f && { id: f.entry.id, prefix: f.prefix, agent: f.agent, args: f.args, env: f.env };
};
eq(found("bash"), null, "find: unknown command");
eq(found("claude --model opus"), { id: "claude", prefix: [], agent: "claude", args: ["--model", "opus"], env: {} }, "find: bare agent");
eq(found("env CLAUDE_CONFIG_DIR=/cfg claude"), { id: "claude", prefix: ["env", "CLAUDE_CONFIG_DIR=/cfg"], agent: "claude", args: [], env: { CLAUDE_CONFIG_DIR: "/cfg" } }, "find: past env, with its assignments");
eq(found("npx -y @anthropic-ai/claude-code -c")?.prefix, ["npx", "-y"], "find: past npx and its flags");
eq(found("pnpm dlx @openai/codex")?.id, "codex", "find: past pnpm dlx");
eq(found("bunx opencode-ai")?.id, "opencode", "find: past bunx");
eq(found("claude.exe")?.id, "claude", "find: Windows executable");
eq(found("env"), null, "find: a launcher alone");

// ── Launch, resume and relaunch ─────────────────────────────────────
{
  const r = launch("claude --model opus", { prompt: "fix it", auto: true });
  const id = pinned(r.launch);
  eq(UUID.test(id), true, "claude: a minted v4 id");
  eq(r.launch, ["claude", "--model", "opus", "--permission-mode", "auto", "--session-id", id, "fix it"], "claude: launch pins the id, prompt last");
  eq(r.resume, ["claude", "--resume", id, "--model", "opus", "--permission-mode", "auto"], "claude: resume keeps typed flags and auto, not the prompt");
  eq(r.relaunch, ["claude", "--model", "opus", "--permission-mode", "auto"], "claude: relaunch has neither the id nor the prompt");
  eq(r.transcript?.("/p"), `/home/u/.claude/projects/*/${id}.jsonl`, "claude: transcript under the default config dir");
}
{
  const r = launch("claude --dangerously-skip-permissions");
  eq(r.resume?.slice(3), ["--dangerously-skip-permissions"], "claude: a typed permission flag survives resume");
}
eq(launch("claude --permission-mode plan", { auto: true }).launch.filter((a) => a === "--permission-mode").length, 1, "auto: a typed setting is not repeated");
eq(withoutRepeats(["-c", "model=x"], ["-c", 'approvals_reviewer="auto_review"']), ["-c", 'approvals_reviewer="auto_review"'], "auto: -c overrides of other keys still apply");
eq(withoutRepeats(["-c", 'approvals_reviewer="never"'], ["-c", 'approvals_reviewer="auto_review"']), [], "auto: a typed -c of the same key wins");
{
  const r = launch("claude", { systemPrompt: "CONTRACT" });
  eq(r.relaunch, ["claude", "--append-system-prompt", "CONTRACT"], "claude: a flag-style contract rides relaunch");
  eq(r.resume?.includes("CONTRACT"), false, "claude: and not resume");
}
{
  const r = launch(`claude --resume ${ID}`);
  eq(r.launch, ["claude", "--resume", ID], "named: launched as typed, no minted id");
  eq(r.resume, ["claude", "--resume", ID], "named: resumed by its id");
  eq(r.relaunch, ["claude"], "named: relaunch drops the session flags");
  eq(r.transcript?.("/p"), `/home/u/.claude/projects/*/${ID}.jsonl`, "named: transcript of that id");
}
{
  const r = launch(`claude -r ${ID} --fork-session`);
  eq(r.resume, ["claude", "--continue"], "fork: the new id is unknown, so the newest");
  eq(r.relaunch, ["claude"], "fork: relaunch drops the fork flag too");
  eq(r.transcript, undefined, "fork: no transcript to check");
}
eq(launch("claude -c --model x").resume, ["claude", "--continue", "--model", "x"], "named: --continue resumes as the newest");
{
  const r = resolveAgentLaunch(splitAgentCmd("env CLAUDE_CONFIG_DIR=/cfg claude"), {}, { env: () => "/editor", home: "/h" });
  const id = pinned(r.launch);
  eq(r.transcript?.("/p"), `/cfg/projects/*/${id}.jsonl`, "config dir: the command's env wins");
  eq(r.resume, ["env", "CLAUDE_CONFIG_DIR=/cfg", "claude", "--resume", id], "launcher: rides resume");
  eq(resolveAgentLaunch(["claude"], {}, { env: () => "/editor", home: "/h" }).transcript?.("/p")?.startsWith("/editor/"), true, "config dir: else the editor's");
}
{
  const r = launch("claude --model x", { pinSession: false, prompt: "p" });
  eq(r.launch, ["claude", "--model", "x", "p"], "no pin: no id in the launch");
  eq(r.resume, ["claude", "--continue", "--model", "x"], "no pin: resume is the newest");
}
{
  const r = launch("codex --cd /elsewhere", { auto: true, prompt: "go" });
  eq(r.launch.slice(-1), ["go"], "codex: prompt last");
  eq(r.resume?.slice(0, 5), ["codex", "resume", "--last", "--cd", "/elsewhere"], "codex: resume subcommand first, typed flags after");
  eq(r.relaunch?.includes("go"), false, "codex: relaunch without the prompt");
}
eq(launch("aider --model x", { prompt: "m" }).resume, ["aider", "--restore-chat-history", "--model", "x"], "aider: continue with typed flags");
eq(launch("bash -l"), { launch: ["bash", "-l"] }, "unknown: passes through");

// ── Discovered sessions ─────────────────────────────────────────────
eq(resumeArgvFor("claude", ID), { argv: ["claude", "--resume", ID], exact: true }, "discovered: claude by id");
eq(resumeArgvFor("claude", ""), { argv: ["claude", "--continue"], exact: false }, "discovered: claude without an id");
eq(resumeArgvFor("codex", ID), { argv: ["codex", "resume", ID], exact: true }, "discovered: codex by id");
eq(resumeArgvFor("codex", "pid-12"), { argv: ["codex", "resume", "--last"], exact: false }, "discovered: codex, not an id it takes");
eq(resumeArgvFor("opencode", "ses_abc123"), { argv: ["opencode", "--session", "ses_abc123"], exact: true }, "discovered: opencode by id");
eq(resumeArgvFor("aider", "x"), { argv: ["aider", "--restore-chat-history"], exact: false }, "discovered: aider has no id");
eq(resumeArgvFor("vim", ID), null, "discovered: unknown agent");

console.log(failures === 0 ? "\nAll agent launch tests passed." : `\n${failures} failed.`);
if (failures > 0) process.exit(1);
