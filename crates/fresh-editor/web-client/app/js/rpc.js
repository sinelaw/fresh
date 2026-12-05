// Transport to the data server: requests as JSON POSTs, pushed events over
// one Server-Sent Events stream.

// This page's client id: none until `hello` gives it one.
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

// Operations that change documents, files or the configuration. A client's
// are sent one at a time, each once the one before it is answered, so the
// server applies them in the order the client made them (a close and the
// reopen after it, an edit and the save after it, a session's setting and
// the save of it after). Reads, searches and language-server requests go at
// once.
const ORDERED = new Set([
  "doc.new", "doc.open", "doc.close", "doc.edit", "doc.save", "doc.save_as", "doc.reload", "doc.set",
  "fs.write", "fs.create", "fs.rename", "fs.delete", "fs.copy", "workspace.trust", "view_state.set",
  "config.set", "config.declare", "config.save", "settings.save",
]);
// Settles once the last ordered operation is answered (or refused).
let ordered = Promise.resolve(undefined);

// Operation `op`: its answer, or (thrown) an RpcError.
export function rpc(op, args) {
  return attempt(op, args).then((o) => {
    if (o.kind === "refused") throw new RpcError(op, { code: o.code, message: o.detail });
    return o.value;
  });
}

// Operation `op`, a refusal being an answer too: `{kind: "ok", value}`,
// or `{kind: "refused", code, detail}` with the server's reason (for the
// callers that act on it).
export function attempt(op, args) {
  if (!ORDERED.has(op)) return send(op, args);
  const p = ordered.then(() => send(op, args));
  ordered = p.then(() => undefined).catch(() => undefined);
  return p;
}
/** function answered<T>(value: T) => Outcome<T> */
function answered(value) { return { kind: "ok", value }; }
/** function refused<T>(code: String, detail: String) => Outcome<T> */
function refused(code, detail) { return { kind: "refused", code, detail }; }

// Whether the page is going (reloaded, closed, navigated away): the
// requests it still has out are cut off by the browser, on purpose.
/** const page: {leaving: Boolean} */
const page = { leaving: false };
// The page is going (app.js says so on `pagehide`).
/** function leave() => Undefined */
export function leave() { page.leaving = true; }

// The answer is `{ok: result}` or `{error: {code, message}}`. A request the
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

// The server's events for this client. The browser reconnects a stream
// that drops; the server forgets a client whose stream ended, and refuses
// the reconnection: then (the stream closed for good) `onLost` is called,
// once, unless the page is going.
/** function connectEvents(
 *   onEvent: (ServerEvent) => Undefined,
 *   onLost: () => Undefined,
 * ) => EventSource */
export function connectEvents(onEvent, onLost) {
  const es = new EventSource(`/events?client=${clientId()}`);
  es.onmessage = (m) => { onEvent(JSON.parse(m.data)); };
  es.onerror = (_e) => {
    // 2: CLOSED (the browser gave up on it).
    if (es.readyState === 2 && !page.leaving) onLost();
  };
  return es;
}
