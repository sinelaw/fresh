// How a request names its workspace (rpc.js): `rpcIn` and `attemptIn` name
// the one given, `rpc` and `attempt` name none, and nothing names the
// workspace shown for a request that did not (there is no page-wide
// workspace to stamp: the server refuses a request that should have named
// one, rather than it going to whichever window is shown).
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { rpc, rpcIn, attempt, attemptIn, session } from "../js/rpc.js";

// The server as `fetch` reaches it: `answer(request)` is its answer's
// body; the requests made are kept, in order.
function serve(answer) {
  const requests = [];
  globalThis.fetch = async (_url, init) => {
    const request = JSON.parse(init.body);
    requests.push(request);
    return { status: 200, json: async () => answer(request) };
  };
  return requests;
}

test("a request about a workspace names it, one about none names none", async () => {
  const requests = serve((_r) => ({ ok: {} }));
  session.client = 4;
  await rpcIn("ws-a", "doc.save", { doc: 1 });
  await rpc("workspace.list", {});
  await attemptIn("ws-b", "fs.stat", { path: "/x" });
  await attempt("hello", {});
  assert.deepEqual(requests, [
    { op: "doc.save", doc: 1, workspace: "ws-a", client: 4 },
    { op: "workspace.list", client: 4 },
    { op: "fs.stat", path: "/x", workspace: "ws-b", client: 4 },
    { op: "hello", client: 4 },
  ]);
});

test("there is no page-wide workspace a request is stamped with", async () => {
  const requests = serve((_r) => ({ ok: {} }));
  // (What the page once kept: set by hand, it names nothing.)
  assert.deepEqual(Object.keys(session), ["client"]);
  const kept = session;
  kept.workspace = "ws-shown";
  try {
    await rpc("fs.read", { path: "/x" });
    assert.equal("workspace" in requests[0], false);
  } finally {
    delete kept.workspace;
  }
});

test("a request names the workspace taken as it started, whatever is shown when it is sent", async () => {
  const requests = serve((_r) => ({ ok: {} }));
  // Window A's save, taken from its document as it starts; window B is
  // shown before it is sent.
  let shown = "ws-a";
  const doc = { workspace: shown, doc: 9 };
  const save = (async () => { await Promise.resolve(); return rpcIn(doc.workspace, "doc.save", { doc: doc.doc }); })();
  shown = "ws-b";
  await save;
  assert.equal(requests[0].workspace, "ws-a");
  assert.notEqual(requests[0].workspace, shown);
});

test("a refusal names the server's reason", async () => {
  serve((_r) => ({ error: { code: "bad_request", message: "name the workspace this is about (`workspace`)" } }));
  const o = await attempt("doc.save", { doc: 1 });
  assert.deepEqual(o, { kind: "refused", code: "bad_request", detail: "name the workspace this is about (`workspace`)" });
  await assert.rejects(rpc("doc.save", { doc: 1 }), (e) => e.code === "bad_request");
});
