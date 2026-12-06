//! An async client of the workspace server.
//!
//! Over HTTP (a server on loopback, or through a tunnel to it), requests
//! are `POST /api`, one connection each, and events come over one long `GET
//! /events` (Server-Sent Events). In process ([`Client::attach`]), the
//! same requests go straight to the server's [`Orchestrator`] and the
//! events come off its hub. Each event goes (over HTTP from a task, in
//! process when the client is pumped, [`Client::pump`]) to whoever
//! follows its pipe, terminal or document ([`Client::follow`]), or to the
//! stream of everything else ([`Client::events`]). An event that arrives for
//! a route before anyone follows it is kept until someone does, since a
//! process's first output can beat the reply that names it.
//!
//! Dropping the last handle to the client ends its event stream, and the
//! server forgets the client: what it opened is closed, its processes
//! killed.

// What the client lets go is an event for a follower that went away, a
// write to a pipe whose reader went, and the end of a stream that ended:
// none is worth an error.
#![allow(clippy::let_underscore_must_use)]

use std::collections::HashMap;
use std::sync::{Arc, Mutex};

use anyhow::{anyhow, bail, Context, Result};
use base64::Engine;
use serde_json::{json, Value};
use tokio::io::{AsyncBufReadExt, AsyncRead, AsyncReadExt, AsyncWriteExt, BufReader};
use tokio::net::TcpStream;
use tokio::sync::mpsc::{unbounded_channel, UnboundedReceiver, UnboundedSender};

use super::msg::{self, Event, Request, Route};
use crate::workspace_server::host::{error, orchestrator::Orchestrator};

/// Events kept for a route nobody follows yet, at most.
const EARLY_KEEP: usize = 4096;

#[derive(Default)]
struct Routes {
    followers: HashMap<Route, UnboundedSender<Event>>,
    early: HashMap<Route, Vec<Event>>,
    other: Option<UnboundedSender<Event>>,
}

/// How requests reach the server.
#[derive(Clone)]
enum Transport {
    /// Over HTTP.
    Http(Server),
    /// Straight to the server in this process.
    InProcess(Arc<Orchestrator>),
}

/// A workspace server over HTTP: where it is, and the token it takes.
#[derive(Debug, Clone)]
struct Server {
    /// `host:port`.
    addr: String,
    token: String,
}

impl Server {
    /// The server at `given`: the address it printed,
    /// `http://host:port/?token=…`.
    fn parse(given: &str) -> Result<Server> {
        let rest = given.strip_prefix("http://").unwrap_or(given);
        let (place, query) = rest.split_once('?').unwrap_or((rest, ""));
        let addr = place.trim_end_matches('/').to_string();
        let token = query
            .split('&')
            .find_map(|kv| kv.strip_prefix("token="))
            .filter(|t| !t.is_empty())
            .with_context(|| {
                format!("{given}: no token: give the address the workspace server printed")
            })?;
        Ok(Server {
            addr,
            token: token.to_string(),
        })
    }
}

impl Transport {
    /// Send `body` (a request with its `op`); the reply's `ok`, or its
    /// error.
    async fn send(&self, body: Value) -> Result<Value> {
        match self {
            Transport::Http(server) => post(server, &body).await,
            Transport::InProcess(orch) => {
                let orch = orch.clone();
                // Requests block (on the disk, on processes): off the
                // runtime's threads, as the HTTP server runs them.
                tokio::task::spawn_blocking(move || dispatch_here(&orch, &body)).await?
            }
        }
    }
}

/// `body` (a request with its `op`) carried out by the server in this
/// process on the calling thread: the reply's `ok`, or its error as the
/// server sends it.
fn dispatch_here(orch: &Orchestrator, body: &Value) -> Result<Value> {
    let op = body.get("op").and_then(Value::as_str).unwrap_or_default();
    match body.get("client").and_then(Value::as_u64) {
        None => orch.hello(body),
        Some(client) => orch.dispatch(client, op, body),
    }
    .map_err(|e| {
        let reply =
            serde_json::from_value(error::to_json(&e)).unwrap_or_else(|_| msg::ErrorReply {
                code: "failed".into(),
                message: e.to_string(),
            });
        ServerError(reply).into()
    })
}

struct Inner {
    transport: Transport,
    client: u64,
    routes: Mutex<Routes>,
    /// Requests that change documents or files go one at a time, in order.
    ordered: tokio::sync::Mutex<()>,
    /// The task reading the event stream (over HTTP).
    stream: Option<tokio::task::JoinHandle<()>>,
    /// In process, the events waiting in the hub, delivered when the client
    /// is pumped ([`Client::pump`]) on its user's own thread: what the
    /// server did before a call returned is there for the user's next look.
    queued: Mutex<
        Option<tokio::sync::mpsc::UnboundedReceiver<crate::workspace_server::host::hub::Message>>,
    >,
}

impl Drop for Inner {
    fn drop(&mut self) {
        if let Some(stream) = &self.stream {
            stream.abort();
        }
        // Over HTTP the server forgets the client when its event stream
        // closes; in process, it is told.
        if let Transport::InProcess(orch) = &self.transport {
            orch.drop_client(self.client);
        }
    }
}

/// A connected client. Cheap to clone; every clone is the same client.
#[derive(Clone)]
pub struct Client {
    inner: Arc<Inner>,
}

/// The operations sent in order ([`msg::Operation::ordered`]).
fn is_ordered(op: &str) -> bool {
    msg::operation(op).is_some_and(|o| o.ordered)
}

impl Client {
    /// Say hello to the server at `addr` (the address it printed,
    /// `http://host:port/?token=…`), viewing `workspace`, and start reading
    /// events. Must be called inside a Tokio runtime.
    pub async fn connect(addr: &str, workspace: Option<u64>) -> Result<(Client, msg::HelloReply)> {
        Self::start(addr, workspace).await
    }

    /// A client of the server running in this process, viewing
    /// `workspace`: said hello to directly (no runtime is needed; its
    /// events are delivered when it is pumped, [`Client::pump`]).
    pub fn attach(orch: Arc<Orchestrator>, workspace: Option<u64>) -> Client {
        let client = orch.hub.register(workspace);
        let events = orch
            .hub
            .take_stream(client)
            .expect("a client just registered has its stream");
        Client {
            inner: Arc::new(Inner {
                transport: Transport::InProcess(orch),
                client,
                routes: Mutex::new(Routes::default()),
                ordered: tokio::sync::Mutex::new(()),
                stream: None,
                queued: Mutex::new(Some(events)),
            }),
        }
    }

    async fn start(addr: &str, workspace: Option<u64>) -> Result<(Client, msg::HelloReply)> {
        let server = Server::parse(addr)?;
        let transport = Transport::Http(server.clone());
        let reply = transport
            .send(with_op(msg::Hello::OP, None, &msg::Hello { workspace })?)
            .await?;
        let hello: msg::HelloReply = serde_json::from_value(reply)?;
        let events = open_events(&server, hello.client).await?;
        let inner = Arc::new_cyclic(|weak: &std::sync::Weak<Inner>| {
            let weak = weak.clone();
            let stream = tokio::spawn(async move {
                read_events(events, |ev| {
                    if let Some(inner) = weak.upgrade() {
                        inner.deliver(ev);
                    }
                })
                .await;
                if let Some(inner) = weak.upgrade() {
                    inner.ended();
                }
            });
            Inner {
                transport,
                client: hello.client,
                routes: Mutex::new(Routes::default()),
                ordered: tokio::sync::Mutex::new(()),
                stream: Some(stream),
                queued: Mutex::new(None),
            }
        });
        Ok((Client { inner }, hello))
    }

    /// In process: deliver the events the server has sent so far to their
    /// followers, now, on the calling thread. (Over HTTP they are delivered
    /// as they come.)
    pub fn pump(&self) {
        let mut queued = self.inner.queued.lock().unwrap_or_else(|e| e.into_inner());
        if let Some(rx) = queued.as_mut() {
            while let Ok(v) = rx.try_recv() {
                self.inner.deliver(Event::parse(Value::clone(&v)));
            }
        }
    }

    /// This client's id: the one `doc.ops` names for its own edits.
    pub fn id(&self) -> u64 {
        self.inner.client
    }

    /// Where the server is: its address, or "in process".
    pub fn addr(&self) -> &str {
        match &self.inner.transport {
            Transport::Http(server) => &server.addr,
            Transport::InProcess(_) => "in process",
        }
    }

    /// Send a typed request.
    pub async fn call<R: Request>(&self, req: &R) -> Result<R::Reply> {
        let v = self.request(R::OP, serde_json::to_value(req)?).await?;
        serde_json::from_value(v).with_context(|| format!("{}: unexpected reply", R::OP))
    }

    /// Send `op` with `args` (an object); its reply.
    pub async fn request(&self, op: &str, args: Value) -> Result<Value> {
        let body = with_op(op, Some(self.inner.client), &args)?;
        if is_ordered(op) {
            let _turn = self.inner.ordered.lock().await;
            self.inner.transport.send(body).await
        } else {
            self.inner.transport.send(body).await
        }
    }

    /// In process: `op` with `args` (an object), carried out on the calling
    /// thread, which waits for its reply (no runtime is needed). A client
    /// over HTTP is refused: its requests go over the network
    /// ([`Self::request`]).
    pub fn request_here(&self, op: &str, args: &Value) -> Result<Value> {
        let Transport::InProcess(orch) = &self.inner.transport else {
            anyhow::bail!("{op}: a client over HTTP is answered over the network");
        };
        dispatch_here(orch, &with_op(op, Some(self.inner.client), args)?)
    }

    /// The events about `route`, from now on (and any that came before
    /// anyone followed it). One follower per route: a second replaces the
    /// first.
    pub fn follow(&self, route: Route) -> UnboundedReceiver<Event> {
        let (tx, rx) = unbounded_channel();
        let mut r = self.inner.routes.lock().unwrap_or_else(|e| e.into_inner());
        for ev in r.early.remove(&route).unwrap_or_default() {
            let _ = tx.send(ev);
        }
        r.followers.insert(route, tx);
        rx
    }

    /// Stop following `route`; later events about it are dropped.
    pub fn unfollow(&self, route: Route) {
        let mut r = self.inner.routes.lock().unwrap_or_else(|e| e.into_inner());
        r.followers.remove(&route);
        r.early.remove(&route);
    }

    /// Every event about no pipe, terminal or document (each comes as
    /// [`Event::Other`]). One receiver: a second replaces the first.
    pub fn events(&self) -> UnboundedReceiver<Event> {
        let (tx, rx) = unbounded_channel();
        self.inner
            .routes
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .other = Some(tx);
        rx
    }

    /// Open a pipe: `agent.open` or `proc.pipe`.
    pub async fn open_pipe<R>(&self, req: &R) -> Result<Pipe>
    where
        R: Request<Reply = msg::PipeOpened>,
    {
        let opened = self.call(req).await?;
        Ok(Pipe::start(self.clone(), opened.proc))
    }
}

impl Inner {
    fn deliver(&self, ev: Event) {
        let mut r = self.routes.lock().unwrap_or_else(|e| e.into_inner());
        match ev.route() {
            Some(route) => {
                if let Some(tx) = r.followers.get(&route) {
                    if tx.send(ev).is_ok() {
                        return;
                    }
                    r.followers.remove(&route);
                    return;
                }
                let early = r.early.entry(route).or_default();
                if early.len() < EARLY_KEEP {
                    early.push(ev);
                }
            }
            None => {
                if let Some(tx) = &r.other {
                    let _ = tx.send(ev);
                }
            }
        }
    }

    /// The event stream ended: every follower's channel closes.
    fn ended(&self) {
        let mut r = self.routes.lock().unwrap_or_else(|e| e.into_inner());
        r.followers.clear();
        r.other = None;
    }
}

/// A process on the host with its standard streams: read [`Pipe::stdout`],
/// write [`Pipe::stdin`] (closing it ends the process's input). Dropping
/// the pipe does not stop the process; [`Pipe::kill`] does.
pub struct Pipe {
    pub id: u64,
    pub stdin: tokio::io::DuplexStream,
    pub stdout: tokio::io::DuplexStream,
    pub stderr: tokio::io::DuplexStream,
    /// Its exit code once it ended (none: ended by a signal, or the
    /// connection went).
    pub exit: tokio::sync::oneshot::Receiver<Option<i32>>,
    client: Client,
}

const PIPE_BUFFER: usize = 1 << 20;

impl Pipe {
    fn start(client: Client, id: u64) -> Pipe {
        let (stdin, mut stdin_far) = tokio::io::duplex(PIPE_BUFFER);
        let (mut out_near, stdout) = tokio::io::duplex(PIPE_BUFFER);
        let (mut err_near, stderr) = tokio::io::duplex(PIPE_BUFFER);
        let (exit_tx, exit) = tokio::sync::oneshot::channel();
        let mut events = client.follow(Route::Proc(id));
        // Output: proc.data into the read ends, until proc.exit.
        let unfollow = client.clone();
        tokio::spawn(async move {
            let mut code = None;
            while let Some(ev) = events.recv().await {
                match ev {
                    Event::ProcData(d) => {
                        let Ok(bytes) = base64::engine::general_purpose::STANDARD.decode(&d.data)
                        else {
                            continue;
                        };
                        let to = if d.stream == "err" {
                            &mut err_near
                        } else {
                            &mut out_near
                        };
                        // A reader that went away is no reason to stop:
                        // the other stream may still be read.
                        let _ = to.write_all(&bytes).await;
                    }
                    Event::ProcExit(e) => {
                        code = e.code;
                        break;
                    }
                    _ => {}
                }
            }
            unfollow.unfollow(Route::Proc(id));
            let _ = out_near.shutdown().await;
            let _ = err_near.shutdown().await;
            let _ = exit_tx.send(code);
        });
        // Input: what is written, in order, as proc.write; its end as
        // proc.close_stdin.
        let writer = client.clone();
        tokio::spawn(async move {
            let mut buf = vec![0u8; 64 * 1024];
            loop {
                match stdin_far.read(&mut buf).await {
                    Ok(0) | Err(_) => break,
                    Ok(n) => {
                        let data = base64::engine::general_purpose::STANDARD.encode(&buf[..n]);
                        if writer
                            .call(&msg::ProcWrite { proc: id, data })
                            .await
                            .is_err()
                        {
                            return;
                        }
                    }
                }
            }
            let _ = writer.call(&msg::ProcCloseStdin { proc: id }).await;
        });
        Pipe {
            id,
            stdin,
            stdout,
            stderr,
            exit,
            client,
        }
    }

    /// A handle that stops this process (with its process group) on the
    /// host, usable after the pipe's streams were taken apart.
    pub fn killer(&self) -> Killer {
        Killer {
            client: self.client.clone(),
            id: self.id,
        }
    }
}

/// Stops one process on the host.
#[derive(Clone)]
pub struct Killer {
    client: Client,
    id: u64,
}

impl Killer {
    pub async fn kill(&self) -> Result<bool> {
        Ok(self
            .client
            .call(&msg::ProcKill { proc: self.id })
            .await?
            .killed)
    }
}

// ---- HTTP ------------------------------------------------------------------

fn with_op<T: serde::Serialize>(op: &str, client: Option<u64>, args: &T) -> Result<Value> {
    let mut v = serde_json::to_value(args)?;
    let obj = v
        .as_object_mut()
        .ok_or_else(|| anyhow!("{op}: the request is not an object"))?;
    obj.insert("op".into(), json!(op));
    if let Some(c) = client {
        obj.insert("client".into(), json!(c));
    }
    Ok(v)
}

/// The status, headers (lowercased names) and the reader positioned at the
/// body, of a response.
async fn response_head<R: AsyncRead + Unpin>(
    r: &mut BufReader<R>,
) -> Result<(u16, HashMap<String, String>)> {
    let mut line = String::new();
    r.read_line(&mut line).await?;
    let status: u16 = line
        .split_whitespace()
        .nth(1)
        .and_then(|s| s.parse().ok())
        .ok_or_else(|| anyhow!("not an HTTP response: {line:?}"))?;
    let mut headers = HashMap::new();
    loop {
        line.clear();
        if r.read_line(&mut line).await? == 0 {
            bail!("the response ended in its headers");
        }
        let l = line.trim_end();
        if l.is_empty() {
            break;
        }
        if let Some((k, v)) = l.split_once(':') {
            headers.insert(k.trim().to_ascii_lowercase(), v.trim().to_string());
        }
    }
    Ok((status, headers))
}

fn chunked(headers: &HashMap<String, String>) -> bool {
    headers
        .get("transfer-encoding")
        .is_some_and(|v| v.to_ascii_lowercase().contains("chunked"))
}

/// The next chunk of a chunked body; none at its end.
async fn next_chunk<R: AsyncRead + Unpin>(r: &mut BufReader<R>) -> Result<Option<Vec<u8>>> {
    let mut line = String::new();
    if r.read_line(&mut line).await? == 0 {
        return Ok(None);
    }
    let size = usize::from_str_radix(line.trim().split(';').next().unwrap_or(""), 16)
        .map_err(|_| anyhow!("bad chunk size {line:?}"))?;
    if size == 0 {
        return Ok(None);
    }
    let mut chunk = vec![0u8; size];
    r.read_exact(&mut chunk).await?;
    let mut crlf = [0u8; 2];
    r.read_exact(&mut crlf).await?;
    Ok(Some(chunk))
}

/// `POST /api` with `body`; the reply's `ok`, or its error.
async fn post(server: &Server, body: &Value) -> Result<Value> {
    let (addr, token) = (&server.addr, &server.token);
    let body = serde_json::to_vec(body)?;
    let mut s = TcpStream::connect(addr)
        .await
        .with_context(|| format!("cannot reach the workspace server at {addr}"))?;
    let head = format!(
        "POST /api HTTP/1.1\r\nHost: {addr}\r\nAuthorization: Bearer {token}\r\nContent-Type: application/json\r\nContent-Length: {}\r\nConnection: close\r\n\r\n",
        body.len()
    );
    s.write_all(head.as_bytes()).await?;
    s.write_all(&body).await?;
    let mut r = BufReader::new(s);
    let (status, headers) = response_head(&mut r).await?;
    let mut bytes = Vec::new();
    if chunked(&headers) {
        while let Some(c) = next_chunk(&mut r).await? {
            bytes.extend(c);
        }
    } else if let Some(n) = headers.get("content-length").and_then(|n| n.parse().ok()) {
        bytes.resize(n, 0);
        r.read_exact(&mut bytes).await?;
    } else {
        r.read_to_end(&mut bytes).await?;
    }
    let mut reply: Value = serde_json::from_slice(&bytes)
        .with_context(|| format!("HTTP {status}: {}", String::from_utf8_lossy(&bytes)))?;
    if let Some(e) = reply.get("error") {
        let e: msg::ErrorReply =
            serde_json::from_value(e.clone()).unwrap_or_else(|_| msg::ErrorReply {
                code: "failed".into(),
                message: e.to_string(),
            });
        return Err(ServerError(e).into());
    }
    Ok(reply.get_mut("ok").map(Value::take).unwrap_or(Value::Null))
}

/// An error the server answered with.
#[derive(Debug)]
pub struct ServerError(pub msg::ErrorReply);

impl std::fmt::Display for ServerError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{} ({})", self.0.message, self.0.code)
    }
}

impl std::error::Error for ServerError {}

/// The code of the server's error, when `e` is one.
pub fn error_code(e: &anyhow::Error) -> Option<&str> {
    e.downcast_ref::<ServerError>().map(|s| s.0.code.as_str())
}

struct EventStream {
    reader: BufReader<TcpStream>,
    chunked: bool,
}

async fn open_events(server: &Server, client: u64) -> Result<EventStream> {
    let (addr, token) = (&server.addr, &server.token);
    let mut s = TcpStream::connect(addr)
        .await
        .with_context(|| format!("cannot reach the workspace server at {addr}"))?;
    let head = format!(
        "GET /events?client={client} HTTP/1.1\r\nHost: {addr}\r\nAuthorization: Bearer {token}\r\nAccept: text/event-stream\r\n\r\n"
    );
    s.write_all(head.as_bytes()).await?;
    let mut reader = BufReader::new(s);
    let (status, headers) = response_head(&mut reader).await?;
    if status != 200 {
        bail!("the event stream was refused (HTTP {status})");
    }
    Ok(EventStream {
        chunked: chunked(&headers),
        reader,
    })
}

/// Read Server-Sent Events, each `data:` line's JSON to `on`, until the
/// stream ends.
async fn read_events(mut s: EventStream, mut on: impl FnMut(Event)) {
    let mut pending: Vec<u8> = Vec::new();
    let mut data = String::new();
    loop {
        let more = if s.chunked {
            match next_chunk(&mut s.reader).await {
                Ok(Some(c)) => c,
                _ => return,
            }
        } else {
            let mut buf = vec![0u8; 64 * 1024];
            match s.reader.read(&mut buf).await {
                Ok(0) | Err(_) => return,
                Ok(n) => {
                    buf.truncate(n);
                    buf
                }
            }
        };
        pending.extend(more);
        while let Some(nl) = pending.iter().position(|&b| b == b'\n') {
            let line: Vec<u8> = pending.drain(..=nl).collect();
            let line = String::from_utf8_lossy(&line);
            let line = line.trim_end_matches(['\n', '\r']);
            if line.is_empty() {
                if !data.is_empty() {
                    if let Ok(v) = serde_json::from_str::<Value>(&data) {
                        on(Event::parse(v));
                    }
                    data.clear();
                }
            } else if let Some(d) = line.strip_prefix("data:") {
                if !data.is_empty() {
                    data.push('\n');
                }
                data.push_str(d.strip_prefix(' ').unwrap_or(d));
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn events_are_read_from_a_chunked_stream() {
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let addr = listener.local_addr().unwrap();
        tokio::spawn(async move {
            let (mut sock, _) = listener.accept().await.unwrap();
            let mut req = vec![0u8; 1024];
            let _ = sock.read(&mut req).await.unwrap();
            let body = "data: {\"ev\":\"term.exit\",\"term\":4}\n\n: keep-alive\n\ndata: {\"ev\":\"x\"}\n\n";
            let (a, b) = body.split_at(20);
            let resp = format!(
                "HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\ntransfer-encoding: chunked\r\n\r\n{:x}\r\n{a}\r\n{:x}\r\n{b}\r\n0\r\n\r\n",
                a.len(),
                b.len()
            );
            sock.write_all(resp.as_bytes()).await.unwrap();
        });
        let server = Server::parse(&format!("http://{addr}/?token=t")).unwrap();
        let s = open_events(&server, 1).await.unwrap();
        let mut got = Vec::new();
        read_events(s, |e| got.push(e)).await;
        assert!(matches!(got[0], Event::TermExit { term: 4 }));
        assert!(matches!(&got[1], Event::Other(v) if v["ev"] == "x"));
        assert_eq!(got.len(), 2);
    }

    /// The server is reached by the address it printed, token and all; one
    /// without its token is refused here rather than by the server.
    #[test]
    fn a_server_is_its_printed_address() {
        let s = Server::parse("http://127.0.0.1:8080/?token=abc").unwrap();
        assert_eq!(
            (s.addr.as_str(), s.token.as_str()),
            ("127.0.0.1:8080", "abc")
        );
        assert!(Server::parse("127.0.0.1:8080").is_err());
    }
}
