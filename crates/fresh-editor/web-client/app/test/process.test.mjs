// The plugin API's processes (api.js `startProcess`, `runProcess`): a
// process's result is the exit the server tells of (`proc.exit`), whether it
// came before its start was answered or after, and `kill` asks the server to
// stop it, answering whether it was running.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { App } from "../js/app.js";
import * as fresh from "../js/api.js";

// An App with only what processes use: the window shown, of workspace
// `ws-1`, with its results waiting and the exits come early.
function processesOnly() {
  const app = Object.create(App.prototype);
  app.win = { id: "ws-1", waiting: new Map(), exited: new Map() };
  app.windows = new Map([["ws-1", app.win]]);
  return app;
}

// The server as `fetch` reaches it: `answer(request)` is the operation's
// result; the requests made are kept, in order.
function serve(answer) {
  const requests = [];
  globalThis.fetch = async (_url, init) => {
    const request = JSON.parse(init.body);
    requests.push(request);
    const ok = await answer(request);
    return { json: async () => ({ ok }) };
  };
  return requests;
}

const exit = (proc, code, stdout) => ({ ev: "proc.exit", proc, code, stdout, stderr: "" });

test("a started process is killed through its handle, and its result comes", async () => {
  const app = processesOnly();
  const requests = serve((r) => (r.op === "proc.run" ? { proc: 7 } : { killed: r.proc === 7 }));
  const p = await fresh.startProcess(app, "ws-1", "sleep", ["30"], { cwd: "." });
  assert.equal(p.id, 7);
  // (In the window's workspace, named: its exit comes to it, shown or not.)
  assert.deepEqual(requests[0], { workspace: "ws-1", op: "proc.run", program: "sleep", args: ["30"], cwd: ".", stdout_to: null, client: null });
  assert.equal(await p.kill(), true);
  assert.deepEqual(requests[1], { workspace: "ws-1", op: "proc.kill", proc: 7, client: null });
  // The server tells of its end, tagged with the workspace: no code, a
  // signal ended it.
  app.onEvent(exit(7, null, ""), "ws-1");
  assert.deepEqual(await p.result, { code: null, stdout: "", stderr: "" });
  // Ended: the server says it was not running.
  serve((_r) => ({ killed: false }));
  assert.equal(await p.kill(), false);
});

test("an exit told before the start was answered is the result", async () => {
  const app = processesOnly();
  // A process so quick its exit comes first.
  serve((_r) => { app.onEvent(exit(3, 0, "done\n"), "ws-1"); return { proc: 3 }; });
  assert.deepEqual(await fresh.runProcess(app, "ws-1", "true", [], { cwd: "." }), { code: 0, stdout: "done\n", stderr: "" });
  assert.equal(app.win.exited.size, 0, "taken");
});
