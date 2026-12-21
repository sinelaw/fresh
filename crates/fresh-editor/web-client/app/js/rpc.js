// Transport to the data server: requests as JSON POSTs, pushed events over
// one Server-Sent Events stream.

// This page's client id (none until `hello` gives it one). The server
// keeps no record of which workspace a client looks at: a request about a
// workspace names it itself (`rpcIn`, `attemptIn`), from what it is about
// (a document's, a terminal's, a split's own window), and one about none
// names none (`rpc`, `attempt`). Nothing names the workspace shown for a
// request that did not: one that should have is refused by the server
// (`bad_request`), not sent to whichever workspace the page shows.
/** const session: {client: Number | Null} */
export const session = { client: null };
// The client id, once `hello` gave it (every request but `hello` is made
// after).
/** function clientId() => Number */
export function clientId() {
  const c = session.client;
  if (c === null) throw new Error("no client id yet: hello comes first");
  return c;
}

// A refused operation: `code` is the server's stable reason (see the
// README's protocol section), `detail` its message for people, `message`
// both with the operation, as an Error's message reads.
class RpcError {
  constructor(op, error) {
    this.op = op;
    this.code = error.code;
    this.detail = error.message;
    this.message = `${op}: ${error.message}`;
  }
  // Its text: the server's own words (`message` says the operation too).
  toString() { return this.detail; }
}

// What to say of a failure: a refusal's own words, an error's message,
// or the value thrown.
export function failure(e) { return String(e); }
// Say why, with `f`, if `p` fails (what it resolves to is not wanted).
/** function onFailure<T>(p: Promise<T>, f: (String) => Undefined) => Undefined */
export function onFailure(p, f) { p.then((_x) => undefined).catch((e) => { f(failure(e)); }); }

// The operations sent one at a time, each once the one before it is
// answered, so the server applies them in the order made (an edit and the
// save after it, a close and the reopen after it): the server's list, which
// `hello` gives (`orderedBy`). Reads, searches and language-server requests
// go at once.
/** const ORDERED: Set<String> */
const ORDERED = new Set();
// The server's list of ordered operations.
/** function orderedBy(ops: String[]) => Undefined */
export function orderedBy(ops) { for (const op of ops) ORDERED.add(op); }
// Settles once the last ordered operation is answered (or refused).
let ordered = Promise.resolve(undefined);

// Operation `op`, about no workspace: its answer, or (thrown) an
// RpcError.
export function rpc(op, args) {
  return attempt(op, args).then((o) => {
    if (o.kind === "refused") throw new RpcError(op, { code: o.code, message: o.detail });
    return o.value;
  });
}

// Operation `op`, about no workspace, a refusal being an answer too:
// `{kind: "ok", value}`, or `{kind: "refused", code, detail}` with the
// server's reason (for the callers that act on it).
export function attempt(op, args) {
  if (!ORDERED.has(op)) return send(op, args);
  const p = ordered.then(() => send(op, args));
  ordered = p.then(() => undefined).catch(() => undefined);
  return p;
}

// Operation `op` about workspace `workspace` (a window's: what the request
// is about is in it), as `rpc` and `attempt`: the request names it. The
// caller takes it from what it acts on, as the operation starts — a
// document's, a terminal's, a split's own window — never from the window
// shown once an answer came: that may be another by then.
export function rpcIn(workspace, op, args) { return rpc(op, { ...args, workspace }); }
export function attemptIn(workspace, op, args) { return attempt(op, { ...args, workspace }); }
/** function answered<T>(value: T) => Outcome<T> */
function answered(value) { return { kind: "ok", value }; }
/** function refused<T>(code: String, detail: String) => Outcome<T> */
function refused(code, detail) { return { kind: "refused", code, detail }; }

// Whether the page is going (reloaded, closed, navigated away): the
// requests it still has out are cut off by the browser, on purpose.
/** const page: {leaving: Boolean} */
const page = { leaving: false };
// The page is going (app.js says so on `pagehide`). The server is told,
// so that it lets go of what the page held now rather than keep it for
// the page's stream to come back (`/bye`).
/** function leave() => Undefined */
export function leave() {
  page.leaving = true;
  const c = session.client;
  if (c === null) return;
  /** const headers: Dict<String> */
  const headers = { "Content-Type": "application/json" };
  const init = { method: "POST", headers, body: "{}" };
  // (`keepalive`, so the request outlives the page, isn't in the checker's
  // declaration of `fetch`.)
  Reflect.set(init, "keepalive", true);
  fetch(`/bye?client=${c}`, init).then((_r) => {}).catch((_e) => {});
}

// The answer is `{ok: result}` or `{error: {code, message}}`. A request
// names the workspace `args` name (`rpcIn`), else none. A request the
// browser cuts off as the page goes is not answered at all: nothing on a
// page that is going acts on it, or reports it as a failure.
async function send(op, args) {
  const r = await fetch("/api", {
    method: "POST",
    // JSON, which a page elsewhere cannot send here unasked (the server
    // takes nothing else).
    headers: { "Content-Type": "application/json" },
    body: JSON.stringify({ ...args, op, client: session.client }),
  }).catch((e) => {
    if (page.leaving) return new Promise(() => {});
    throw e;
  });
  // Refused before it reached an operation (403: the page lacks the
  // server's token): the server's words, as a refusal.
  if (r.status === 403) return refused("forbidden", await r.text());
  const j = await r.json().catch((e) => {
    if (page.leaving) return new Promise(() => {});
    throw e;
  });
  const e = j.error;
  return e ? refused(e.code, e.message) : answered(j.ok);
}

// The server's events for this client, each with its `workspace`: the
// server tags a workspace's own events with it, for a client working in
// several (the workspaces' news names the workspace it is about there).
// The browser reconnects a stream
// that drops, from the last event it got (the server sends again what it
// missed); the server forgets a client whose stream stayed closed for a
// while (or missed too much), and refuses the reconnection: then (the
// stream closed for good) `onLost` is called,
// once, unless the page is going.
/** function connectEvents(
 *   onEvent: (ServerEvent, WindowId | Undefined) => Undefined,
 *   onLost: () => Undefined,
 * ) => EventSource */
export function connectEvents(onEvent, onLost) {
  // (`resume`: it is opened again if it drops, as an EventSource is.)
  const es = new EventSource(`/events?client=${clientId()}&resume=true`);
  es.onmessage = (m) => {
    // (Read twice: as the event, and for the tag every event may carry.)
    /** const ev: ServerEvent */
    const ev = JSON.parse(m.data);
    /** const tag: {workspace: WindowId?} */
    const tag = JSON.parse(m.data);
    onEvent(ev, tag.workspace);
  };
  es.onerror = (_e) => {
    // 2: CLOSED (the browser gave up on it).
    if (es.readyState === 2 && !page.leaving) onLost();
  };
  return es;
}
