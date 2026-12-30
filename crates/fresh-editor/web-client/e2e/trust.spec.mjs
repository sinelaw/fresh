// Workspace Trust in the web client, as in the terminal editor: opening a
// folder nobody has decided about asks nothing, nor does what is refused in
// it by itself (git in the repository, which the git plugins run); a command
// of the person's that needs trust asks, naming what it runs, and the answer
// is the folder's, for every client.

import { test, expect, useServer, Editor } from "./fixtures.mjs";

/** The project workspace's trust, as the server says it. */
async function trustOf(server) {
  const hello = await server.api("workspace.hello", { workspace: server.hello.workspaces[0].id });
  return { level: hello.trust_level, chosen: hello.trust_chosen, wanted: hello.trust_wanted };
}

/** `program args` run in the project by a client of its own: its
 * `proc.exit`, read from that client's event stream (which, closed,
 * ends the client). */
async function runToExit(server, program, args) {
  const authorization = `Bearer ${server.token()}`;
  const api = async (op, client, rest = {}) => {
    const r = await fetch(`${server.url}api`, {
      method: "POST",
      headers: { "content-type": "application/json", authorization },
      body: JSON.stringify({ op, client, ...rest }),
    });
    const answer = await r.json();
    if (answer.error !== undefined) throw new Error(`${op}: ${JSON.stringify(answer.error)}`);
    return answer.ok;
  };
  const hello = await api("hello", null);
  const events = await fetch(`${server.url}events?client=${hello.client}`, {
    headers: { authorization, accept: "text/event-stream" },
  });
  const { proc } = await api("proc.run", hello.client, { workspace: hello.workspaces[0].id, program, args });
  const reader = events.body.getReader();
  const text = new TextDecoder();
  let seen = "";
  try {
    for (;;) {
      const { value, done } = await reader.read();
      if (done) throw new Error(`the event stream ended before ${program} exited`);
      seen += text.decode(value, { stream: true });
      for (const line of seen.split("\n")) {
        if (!line.startsWith("data:")) continue;
        const ev = JSON.parse(line.slice(5));
        if (ev.ev === "proc.exit" && ev.proc === proc) return ev;
      }
    }
  } finally {
    await reader.cancel();
  }
}

/** The page on the project, quiet: git is refused there and nothing is
 * asked. */
async function visit(ed) {
  await ed.goto();
  expect((await runToExit(ed.server, "git", ["status"])).code).toBeNull();
  expect(await trustOf(ed.server)).toEqual({ level: "restricted", chosen: false, wanted: [] });
  await expect(ed.prompt).toBeHidden();
}

/** The person asks for the log, which runs git. */
const gitLog = (ed) => ed.commandThatAsks("Git Log");

/** The page loaded again and the log asked for once more: answered or put
 * off, the status bar says what it needs, and nothing asks. */
async function reloadRefused(ed) {
  await ed.reload();
  await gitLog(ed);
  await expect(ed.status).toContainText("git needs trust");
  expect((await trustOf(ed.server)).wanted).toEqual([]);
}

test.describe("a folder nobody has trusted, kept restricted", () => {
  const server = useServer({}, null, null, { trusted: false });

  test("a git command asks, naming it; Keep restricted is an answer, kept", async ({ page }) => {
    const ed = new Editor(page, server());
    await visit(ed);
    await gitLog(ed);
    await expect(ed.prompt).toContainText("Wants to run: git");
    await expect(ed.prompt.locator(".list .item.sel")).toContainText("Trust");
    await expect(ed.prompt.locator(".list .item")).toContainText(["Trust", "Keep restricted", "Trust every folder", "Keep every folder restricted"]);
    await ed.press("ArrowDown");
    await expect(ed.prompt.locator(".list .item.sel")).toContainText("Keep restricted");
    await ed.press("Enter");
    await expect(ed.prompt).toBeHidden();
    await expect.poll(() => trustOf(server())).toEqual({ level: "restricted", chosen: true, wanted: [] });
    // Answered: a page opened again is not asked.
    await reloadRefused(ed);
    await expect(ed.prompt).toBeHidden();
    expect(ed.consoleErrors).toEqual([]);
  });
});

test.describe("a folder nobody has trusted, the question put off", () => {
  const server = useServer({}, null, null, { trusted: false });

  test("Esc puts the question off for the session, every page; File > Trust Workspace still trusts it", async ({ page }) => {
    const ed = new Editor(page, server());
    await visit(ed);
    await gitLog(ed);
    await expect(ed.prompt).toContainText("Wants to run: git");
    await ed.press("Escape");
    await expect(ed.prompt).toBeHidden();
    await expect.poll(() => trustOf(server())).toEqual({ level: "restricted", chosen: false, wanted: [] });
    await reloadRefused(ed);
    await expect(ed.prompt).toBeHidden();

    const menu = await ed.openMenu("File");
    await ed.menuItem(menu, "Trust Workspace").click();
    await expect.poll(() => trustOf(server())).toEqual({ level: "trusted", chosen: true, wanted: [] });
    expect(ed.consoleErrors).toEqual([]);
  });
});

test.describe("a folder nobody has trusted, trusted from the question", () => {
  const server = useServer({}, null, null, { trusted: false });

  test("Trust runs what was refused: git in the repository", async ({ page }) => {
    const ed = new Editor(page, server());
    await visit(ed);
    await gitLog(ed);
    await expect(ed.prompt).toContainText("Wants to run: git");
    const git = () => runToExit(server(), "git", ["rev-parse", "--is-inside-work-tree"]);
    const refused = await git();
    expect(refused.code).toBeNull();
    expect(refused.stderr).toContain("trust");
    await ed.press("Enter");
    await expect(ed.prompt).toBeHidden();
    await expect.poll(() => trustOf(server())).toEqual({ level: "trusted", chosen: true, wanted: [] });
    // Refused before, git runs in it now, for this page and every client.
    expect(await git()).toMatchObject({ code: 0, stdout: "true\n" });
    expect(ed.consoleErrors).toEqual([]);
  });
});

test.describe("a folder nobody has trusted, every folder trusted from the question", () => {
  const server = useServer({}, null, null, { trusted: false });

  test("Trust every folder trusts this one by default, and is no decision about it", async ({ page }) => {
    const ed = new Editor(page, server());
    await visit(ed);
    await gitLog(ed);
    await expect(ed.prompt).toContainText("Wants to run: git");
    await ed.press("ArrowDown");
    await ed.press("ArrowDown");
    await expect(ed.prompt.locator(".list .item.sel")).toContainText("Trust every folder");
    await ed.press("Enter");
    await expect(ed.prompt).toBeHidden();
    await expect.poll(async () => (await trustOf(server())).level).toBe("trusted");
    expect(ed.consoleErrors).toEqual([]);
  });
});
