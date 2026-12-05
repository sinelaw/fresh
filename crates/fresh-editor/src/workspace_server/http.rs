//! The workspace server over HTTP: `POST /api` for requests, `GET /events`
//! (Server-Sent Events) for each client's events, and the thick web client
//! with its highlighter and grammars. `fresh --cmd serve` runs it.

use super::host::assets::{self, asset, content_type};
use super::host::authority::HostSpec;
use super::host::error;
use super::host::orchestrator::{Open, Orchestrator};
use super::host::skins;
use anyhow::{anyhow, Result};
use serde_json::{json, Value};
use std::path::Path;
use std::sync::Arc;

/// `fresh --cmd serve [--port N] [--restricted] [--ssh [user@]host[:port] |
/// --container NAME | --agent] [--slow-network] [DIR]`.
pub fn serve_command(args: &[&str]) -> Result<()> {
    let mut port = 8090u16;
    let mut trusted = true;
    let mut host = HostSpec::Local;
    let mut hosts = 0;
    let mut slow = false;
    let mut root: Option<String> = None;
    let mut args = args.iter().map(|a| a.to_string());
    while let Some(a) = args.next() {
        match a.as_str() {
            "--port" => {
                port = args
                    .next()
                    .and_then(|p| p.parse().ok())
                    .ok_or_else(|| anyhow!("--port N"))?
            }
            "--restricted" => trusted = false,
            "--ssh" => {
                let target = args
                    .next()
                    .ok_or_else(|| anyhow!("--ssh [user@]host[:port]"))?;
                host = HostSpec::Ssh {
                    target,
                    identity: None,
                    options: Vec::new(),
                };
                hosts += 1;
            }
            "--container" => {
                let id = args
                    .next()
                    .ok_or_else(|| anyhow!("--container NAME_OR_ID"))?;
                host = HostSpec::Container { id };
                hosts += 1;
            }
            "--agent" => {
                host = HostSpec::Agent;
                hosts += 1;
            }
            "--slow-network" => slow = true,
            "-h" | "--help" => {
                println!(
                    "usage: fresh --cmd serve [--port N] [--restricted] [--ssh [user@]host[:port] | --container NAME | --agent] [--slow-network] [DIR]\n\n\
                     DIR is the first workspace; the web client opens more.\n\n\
                     --ssh            the workspace is on another machine (files through the editor's remote agent)\n\
                     --container      processes, terminals and language servers run in a running container\n\
                     \x20                (docker exec); DIR must be bind-mounted at the same path in it\n\
                     --agent          the remote agent on this machine, without ssh (the remote code path, locally)\n\
                     --slow-network   add network-like delays to every filesystem call\n\
                     --restricted     start untrusted: no processes, terminals or language servers until trusted"
                );
                return Ok(());
            }
            _ => root = Some(a),
        }
    }
    if hosts > 1 {
        return Err(anyhow!("--ssh, --container and --agent exclude each other"));
    }
    // The port first: taken, the server stops here, before it opens or
    // keeps anything, and announces nothing.
    let listener = std::net::TcpListener::bind(("127.0.0.1", port))
        .map_err(|e| anyhow!("cannot serve on 127.0.0.1:{port}: {e}"))?;
    listener.set_nonblocking(true)?;
    // The first workspace opens as every other does.
    let given = root.unwrap_or_else(|| ".".into());
    // The user's registry first (its workspaces asleep), then the command
    // line's folder (which starts the one kept for it, if there is one).
    let registry = crate::workspace_server::host::registry::Registry::system()?;
    keep_token(
        &registry.data_dir.join("workspace-server"),
        &format!("127.0.0.1:{port}"),
    )?;
    let orch = Arc::new(Orchestrator::new(slow, Some(registry)));
    orch.restore()?;
    let (first, _) = orch
        .open(&Open::new(host, &given, trusted))
        .map_err(|e| anyhow!("{given}: {e}"))?;
    println!(
        "fresh serving {} ({}) on {}",
        first.ws.root.display(),
        first.ws.authority.name(),
        address(&format!("127.0.0.1:{port}"))
    );
    drop(first);
    tokio::runtime::Runtime::new()?.block_on(serve(orch, listener))
}

/// Serve `orch` on `addr` (`host:port`) from a thread of its own, for as
/// long as the process runs: what `fresh --web` does beside its editor. The
/// address is bound before this returns, so a taken port is an error here.
pub fn serve_in_background(orch: Arc<Orchestrator>, addr: &str, data_dir: &Path) -> Result<()> {
    allow_bind_host(addr);
    keep_token(&data_dir.join("workspace-server"), addr)?;
    let listener = std::net::TcpListener::bind(addr)
        .map_err(|e| anyhow!("cannot serve the web client on {addr}: {e}"))?;
    listener.set_nonblocking(true)?;
    let runtime = tokio::runtime::Builder::new_multi_thread()
        .worker_threads(2)
        .thread_name("workspace-http")
        .enable_all()
        .build()?;
    std::thread::Builder::new()
        .name("workspace-http".into())
        .spawn(move || {
            let served = runtime.block_on(async move {
                let listener = tokio::net::TcpListener::from_std(listener)?;
                axum::serve(listener, router(orch)).await?;
                Ok::<_, anyhow::Error>(())
            });
            if let Err(e) = served {
                tracing::error!("the web client's server stopped: {e:#}");
            }
        })?;
    Ok(())
}

/// Requests from clients: `POST /api` (one JSON operation, run on the
/// blocking pool, since it may wait on a lock, a host or a language server),
/// `GET /events` (the client's Server-Sent Events stream), skins' files,
/// the client's syntax highlighter and its grammars (`/hl/`), and the
/// client's own files.
async fn serve(orch: Arc<Orchestrator>, listener: std::net::TcpListener) -> Result<()> {
    let router = router(orch.clone());
    let listener = tokio::net::TcpListener::from_std(listener)?;
    tokio::select! {
        r = axum::serve(listener, router) => r?,
        r = stop_signal() => r?,
    }
    // Everything started on the hosts ends with the server.
    tokio::task::spawn_blocking(move || orch.shutdown()).await?;
    Ok(())
}

// ---- who may ask ------------------------------------------------------------
//
// The server runs programs for whoever asks, so only the pages it serves may
// ask. A page elsewhere in the user's browser can still send it requests: a
// cross-origin `POST` the browser need not check first (a "simple" request,
// such as `text/plain`) reaches the server whatever its answer. So:
// - `/api` takes `application/json` only, which a page elsewhere cannot send
//   without the browser asking first (CORS preflight), which this server
//   never grants;
// - a request naming its page (`Origin`) is from one of this server's;
// - the `Host` asked for is this machine's loopback name (or the address
//   the user chose to bind), so a name rebound to 127.0.0.1 by another site
//   (DNS rebinding) gets nothing.

/// The host the user chose to serve on, beside the loopback names, when
/// they bound another address (`fresh --web 0.0.0.0:8137`).
static BIND_HOST: std::sync::OnceLock<String> = std::sync::OnceLock::new();

/// Accept requests for `addr`'s host when it is not a loopback one.
fn allow_bind_host(addr: &str) {
    if let Some((host, _)) = addr.rsplit_once(':') {
        let host = host.trim_matches(['[', ']']);
        if !is_loopback_name(host) && !host.is_empty() {
            #[allow(clippy::let_underscore_must_use)]
            // Set once per process; a second server keeps the first's.
            let _ = BIND_HOST.set(host.to_string());
        }
    }
}

fn is_loopback_name(host: &str) -> bool {
    host.eq_ignore_ascii_case("localhost")
        || host
            .parse::<std::net::IpAddr>()
            .is_ok_and(|ip| ip.is_loopback())
}

/// The host part of a `Host` header (`name:port`, `[v6]:port`, `name`).
fn host_name(host: &str) -> &str {
    let h = match host.strip_prefix('[') {
        Some(rest) => rest.split(']').next().unwrap_or(""),
        None => host.rsplit_once(':').map_or(host, |(h, _)| h),
    };
    h.trim()
}

/// This server's token: a page or a program reaches the server only with
/// it (the `Host` and `Origin` checks keep other sites' pages out, not other
/// programs, nor other users of this machine or its network). Made once per
/// process, and printed in the address the server announces; a program that
/// starts the server and opens its page later (Fresh Desktop, which finds
/// its editor again after a restart) chooses it, as `FRESH_WEB_TOKEN`.
pub fn token() -> &'static str {
    TOKEN.get_or_init(|| chosen_token().unwrap_or_else(new_token))
}

static TOKEN: std::sync::OnceLock<String> = std::sync::OnceLock::new();

/// The token the server's starter chose, if it did.
fn chosen_token() -> Option<String> {
    std::env::var(TOKEN_ENV).ok().filter(|t| !t.is_empty())
}

fn new_token() -> String {
    uuid::Uuid::new_v4().simple().to_string()
}

/// Use the token kept in `data_dir` for the server on `addr`, or keep a new
/// one there (for this user only): a page left open across a restart of the
/// server on the same address is still let in, and its reload finds the
/// documents' unsaved text the server kept. A token the starter chose comes
/// first. Before the server serves anything.
pub fn keep_token(data_dir: &Path, addr: &str) -> Result<()> {
    if chosen_token().is_some() {
        return Ok(());
    }
    let file = data_dir.join(format!("token-{}", addr.replace([':', '/'], "_")));
    let kept = std::fs::read_to_string(&file)
        .ok()
        .map(|t| t.trim().to_string())
        .filter(|t| t.len() == 32 && t.bytes().all(|b| b.is_ascii_hexdigit()));
    let t = match kept {
        Some(t) => t,
        None => {
            let t = new_token();
            std::fs::create_dir_all(data_dir)?;
            let mut open = std::fs::OpenOptions::new();
            open.write(true).create(true).truncate(true);
            #[cfg(unix)]
            std::os::unix::fs::OpenOptionsExt::mode(&mut open, 0o600);
            std::io::Write::write_all(&mut open.open(&file)?, t.as_bytes())?;
            t
        }
    };
    TOKEN
        .set(t)
        .map_err(|_| anyhow!("the server's token was taken before it was kept"))
}

/// The environment variable a starter chooses the token in.
const TOKEN_ENV: &str = "FRESH_WEB_TOKEN";

/// The address to give a person (or a program) for the server on `addr`
/// (`host:port`): it carries the token, which the page keeps as a cookie.
pub fn address(addr: &str) -> String {
    format!("http://{addr}/?{TOKEN_PARAM}={}", token())
}

/// The query parameter a link carries the token in.
const TOKEN_PARAM: &str = "token";
/// The cookie a page keeps the token in.
const TOKEN_COOKIE: &str = "fresh_token";

/// Whether `given` is this server's token, compared in time that does not
/// depend on where they differ.
fn is_token(given: &str) -> bool {
    let want = token().as_bytes();
    let given = given.as_bytes();
    given.len() == want.len() && given.iter().zip(want).fold(0u8, |d, (a, b)| d | (a ^ b)) == 0
}

/// Whether `headers` carry the token: a program's `Authorization: Bearer`,
/// or the cookie a page was given when it opened the server's link.
fn authorized(headers: &axum::http::HeaderMap) -> bool {
    let bearer = headers
        .get(axum::http::header::AUTHORIZATION)
        .and_then(|v| v.to_str().ok())
        .and_then(|v| v.strip_prefix("Bearer "))
        .is_some_and(|t| is_token(t.trim()));
    let cookie = headers
        .get_all(axum::http::header::COOKIE)
        .iter()
        .filter_map(|v| v.to_str().ok())
        .flat_map(|v| v.split(';'))
        .filter_map(|c| c.trim().split_once('='))
        .any(|(name, value)| name == TOKEN_COOKIE && is_token(value));
    bearer || cookie
}

/// Whether a request with `headers` may reach the server (`json`: it must
/// carry JSON, as `/api` requests do).
fn allowed(headers: &axum::http::HeaderMap, json: bool) -> bool {
    let header = |name: axum::http::HeaderName| {
        headers
            .get(name)
            .and_then(|v| v.to_str().ok())
            .map(str::to_string)
    };
    if !authorized(headers) {
        return false;
    }
    let Some(host) = header(axum::http::header::HOST) else {
        return false;
    };
    let name = host_name(&host);
    if !is_loopback_name(name)
        && BIND_HOST
            .get()
            .is_none_or(|b| !b.eq_ignore_ascii_case(name))
    {
        return false;
    }
    if let Some(origin) = header(axum::http::header::ORIGIN) {
        let same = origin
            .strip_prefix("http://")
            .or_else(|| origin.strip_prefix("https://"))
            .is_some_and(|o| o.eq_ignore_ascii_case(&host));
        if !same {
            return false;
        }
    }
    if json {
        let ct = header(axum::http::header::CONTENT_TYPE).unwrap_or_default();
        if !ct
            .trim_start()
            .to_ascii_lowercase()
            .starts_with("application/json")
        {
            return false;
        }
    }
    true
}

fn forbidden() -> axum::response::Response {
    use axum::response::IntoResponse;
    (
        axum::http::StatusCode::FORBIDDEN,
        "not from this server's pages: open the address fresh printed, which carries its token",
    )
        .into_response()
}

/// The server's routes.
pub(crate) fn router(orch: Arc<Orchestrator>) -> axum::Router {
    use axum::routing::{get, post};
    orch.hub.set_served();
    axum::Router::new()
        // Its body has no size limit (a save or a paste is as large as the
        // file; axum's default was 2 MB): see `api`.
        .route("/api", post(api))
        .route("/events", get(events))
        .route("/skins/{id}/{*path}", get(builtin_skin_file))
        .route("/workspaces/{ws}/skins/{id}/{*path}", get(skin_file))
        .route("/hl/highlight.wasm", get(highlight_wasm))
        .route("/hl/syntaxes.packdump", get(syntaxes_packdump))
        .fallback(get(static_file))
        .with_state(orch)
}

/// Interrupt or termination.
#[cfg(unix)]
async fn stop_signal() -> Result<()> {
    let mut term = tokio::signal::unix::signal(tokio::signal::unix::SignalKind::terminate())?;
    tokio::select! {
        r = tokio::signal::ctrl_c() => r?,
        _ = term.recv() => {}
    }
    Ok(())
}

/// Interrupt (Ctrl+C or Ctrl+Break).
#[cfg(not(unix))]
async fn stop_signal() -> Result<()> {
    tokio::signal::ctrl_c().await?;
    Ok(())
}

type State = axum::extract::State<Arc<Orchestrator>>;

async fn api(
    axum::extract::State(orch): State,
    req: axum::extract::Request,
) -> axum::response::Response {
    use axum::response::IntoResponse;
    // Read only once it is let in: its body has no size limit.
    if !allowed(req.headers(), true) {
        return forbidden();
    }
    let body = match axum::body::to_bytes(req.into_body(), usize::MAX).await {
        Ok(b) => b,
        Err(e) => {
            return (
                axum::http::StatusCode::BAD_REQUEST,
                format!("the request: {e}"),
            )
                .into_response()
        }
    };
    let server = Arc::clone(&orch);
    let (reply, greeted) = tokio::task::spawn_blocking(move || {
        let mut greeted = None;
        let reply = match request(&body).and_then(|(op, client, msg)| match client {
            None if op == "hello" => {
                let v = orch.hello(&msg)?;
                greeted = v.get("client").and_then(Value::as_u64);
                Ok(v)
            }
            None => Err(error::err(
                error::Code::BadRequest,
                format!("{op}: no client (say hello first)"),
            )),
            Some(client) => orch.dispatch(client, &op, &msg),
        }) {
            Ok(v) => json!({ "ok": v }),
            Err(e) => json!({ "error": error::to_json(&e) }),
        };
        (reply, greeted)
    })
    .await
    .unwrap_or_else(|e| {
        (
            json!({ "error": {"code": "failed", "message": e.to_string()} }),
            None,
        )
    });
    // A client that never opens its event stream (a page closed while it
    // started, a program that only said hello) would be kept for good: the
    // stream's end is what drops a client.
    if let Some(client) = greeted {
        tokio::spawn(async move {
            tokio::time::sleep(UNOPENED_FOR).await;
            if server.hub.close_unopened(client) {
                tracing::info!("client {client} never opened its event stream: dropped");
                tokio::task::spawn_blocking(move || server.drop_client(client));
            }
        });
    }
    (
        [(axum::http::header::CACHE_CONTROL, "no-store")],
        axum::Json(reply),
    )
        .into_response()
}

/// How long a client has, after `hello`, to open its event stream.
const UNOPENED_FOR: std::time::Duration = std::time::Duration::from_secs(30);

/// A request's body: a JSON object with its `op`, and (but for `hello`) the
/// `client` making it (none: absent or null). Anything else is a bad
/// request.
fn request(body: &[u8]) -> anyhow::Result<(String, Option<u64>, Value)> {
    let bad = |what: String| error::err(error::Code::BadRequest, what);
    let msg: Value = serde_json::from_slice(body).map_err(|e| bad(format!("not JSON: {e}")))?;
    let op = msg
        .get("op")
        .and_then(Value::as_str)
        .ok_or_else(|| bad("no op".into()))?
        .to_string();
    let client = match msg.get("client") {
        None | Some(Value::Null) => None,
        Some(c) => Some(
            c.as_u64()
                .ok_or_else(|| bad(format!("{op}: client is not a number")))?,
        ),
    };
    Ok((op, client, msg))
}

#[derive(serde::Deserialize)]
struct EventsQuery {
    client: u64,
}

/// Forgets the client when its event stream goes away.
struct ClientGuard(Arc<Orchestrator>, u64);
impl Drop for ClientGuard {
    fn drop(&mut self) {
        self.0.drop_client(self.1);
    }
}

async fn events(
    axum::extract::State(orch): State,
    headers: axum::http::HeaderMap,
    axum::extract::Query(q): axum::extract::Query<EventsQuery>,
) -> axum::response::Response {
    use axum::response::sse::{Event, KeepAlive, Sse};
    use axum::response::IntoResponse;
    if !allowed(&headers, false) {
        return forbidden();
    }
    let Some(rx) = orch.hub.take_stream(q.client) else {
        return (axum::http::StatusCode::NOT_FOUND, "no such client").into_response();
    };
    let guard = ClientGuard(orch, q.client);
    let stream = futures_util::stream::unfold((rx, guard), |(mut rx, guard)| async move {
        let msg = rx.recv().await?;
        Some((
            Ok::<_, std::convert::Infallible>(Event::default().data(msg.to_string())),
            (rx, guard),
        ))
    });
    Sse::new(stream)
        .keep_alive(KeepAlive::default())
        .into_response()
}

fn file_response(path: &str, found: Option<Vec<u8>>) -> axum::response::Response {
    use axum::response::IntoResponse;
    match found {
        Some(b) => (
            [
                (axum::http::header::CONTENT_TYPE, content_type(path)),
                (axum::http::header::CACHE_CONTROL, "no-store"),
            ],
            b,
        )
            .into_response(),
        None => (axum::http::StatusCode::NOT_FOUND, "not found").into_response(),
    }
}

async fn static_file(uri: axum::http::Uri) -> axum::response::Response {
    // The server's link: the page keeps its token as a cookie (unseen by
    // its scripts, sent only to this server) and drops it from the address.
    let given = uri
        .query()
        .into_iter()
        .flat_map(|q| q.split('&'))
        .find_map(|kv| {
            kv.split_once('=')
                .filter(|(k, _)| *k == TOKEN_PARAM)
                .map(|(_, v)| v)
        });
    if let Some(given) = given {
        use axum::response::IntoResponse;
        if !is_token(given) {
            return forbidden();
        }
        let cookie = format!("{TOKEN_COOKIE}={given}; Path=/; HttpOnly; SameSite=Strict");
        // The rest of the query (`?open=…`) stays.
        let rest: Vec<&str> = uri
            .query()
            .into_iter()
            .flat_map(|q| q.split('&'))
            .filter(|kv| kv.split_once('=').map_or(*kv, |(k, _)| k) != TOKEN_PARAM)
            .collect();
        let to = if rest.is_empty() {
            uri.path().to_string()
        } else {
            format!("{}?{}", uri.path(), rest.join("&"))
        };
        return (
            axum::http::StatusCode::SEE_OTHER,
            [
                (axum::http::header::SET_COOKIE, cookie),
                (axum::http::header::LOCATION, to),
            ],
        )
            .into_response();
    }
    let p = uri.path().trim_start_matches('/');
    let p = if p.is_empty() { "index.html" } else { p };
    file_response(p, asset(p))
}

/// The client's syntax highlighter, built for the browser by `build.rs`.
async fn highlight_wasm() -> axum::response::Response {
    built_file("application/wasm", assets::HIGHLIGHT_WASM)
}

/// The grammars the highlighter loads (`hl_init`): the editor's own syntax
/// set, as the packdump it starts from.
async fn syntaxes_packdump() -> axum::response::Response {
    built_file(
        "application/octet-stream",
        fresh_editor_core::primitives::grammar::default_packdump(),
    )
}

fn built_file(content_type: &'static str, bytes: &'static [u8]) -> axum::response::Response {
    use axum::response::IntoResponse;
    (
        [
            (axum::http::header::CONTENT_TYPE, content_type),
            (axum::http::header::CACHE_CONTROL, "no-store"),
        ],
        bytes,
    )
        .into_response()
}

/// A built-in skin's file.
async fn builtin_skin_file(
    axum::extract::Path((id, path)): axum::extract::Path<(String, String)>,
) -> axum::response::Response {
    let found = skins::file(None, &id, &path);
    file_response(&path, found)
}

/// A skin's file as a workspace sees it: a user skin's is read through the
/// workspace's authority (`src/skins.rs`).
async fn skin_file(
    axum::extract::State(orch): State,
    headers: axum::http::HeaderMap,
    axum::extract::Path((ws, id, path)): axum::extract::Path<(u64, String, String)>,
) -> axum::response::Response {
    // Read from the workspace's host: for this server's pages only.
    if !allowed(&headers, false) {
        return forbidden();
    }
    let p = path.clone();
    let found = tokio::task::spawn_blocking(move || {
        let s = orch.workspace(ws)?;
        skins::file(Some(&s.ws), &id, &p)
    })
    .await
    .ok()
    .flatten();
    file_response(&path, found)
}

#[cfg(test)]
mod tests {
    use super::*;
    use axum::http::{header, HeaderMap, HeaderValue};

    fn request(extra: &[(header::HeaderName, String)]) -> HeaderMap {
        let mut h = HeaderMap::new();
        h.insert(header::HOST, HeaderValue::from_static("127.0.0.1:8090"));
        h.insert(
            header::CONTENT_TYPE,
            HeaderValue::from_static("application/json"),
        );
        for (name, value) in extra {
            h.append(name.clone(), HeaderValue::from_str(value).unwrap());
        }
        h
    }

    /// A request reaches the server with its token, from a program (the
    /// header) or a page (the cookie its link set), and not without it.
    #[test]
    fn only_a_request_with_the_token_is_let_in() {
        assert!(!allowed(&request(&[]), true));
        let wrong = [(header::AUTHORIZATION, "Bearer nope".to_string())];
        assert!(!allowed(&request(&wrong), true));
        let bearer = [(header::AUTHORIZATION, format!("Bearer {}", token()))];
        assert!(allowed(&request(&bearer), true));
        let cookie = [(header::COOKIE, format!("a=b; {TOKEN_COOKIE}={}", token()))];
        assert!(allowed(&request(&cookie), true));
        // Another site's page, token or not.
        let elsewhere = [
            (header::COOKIE, format!("{TOKEN_COOKIE}={}", token())),
            (header::ORIGIN, "http://example.com".to_string()),
        ];
        assert!(!allowed(&request(&elsewhere), true));
    }

    /// The printed address carries the token, and opening it keeps the
    /// rest of its query.
    #[tokio::test]
    async fn the_printed_address_sets_the_cookie_and_keeps_the_query() {
        let uri: axum::http::Uri = format!("/?token={}&open=a.txt", token()).parse().unwrap();
        let r = static_file(uri).await;
        assert_eq!(r.status(), axum::http::StatusCode::SEE_OTHER);
        assert_eq!(r.headers()[header::LOCATION], "/?open=a.txt");
        let set = r.headers()[header::SET_COOKIE].to_str().unwrap();
        assert!(
            set.starts_with(&format!("{TOKEN_COOKIE}={}", token())),
            "{set}"
        );
        let bad: axum::http::Uri = "/?token=nope".parse().unwrap();
        assert_eq!(
            static_file(bad).await.status(),
            axum::http::StatusCode::FORBIDDEN
        );
    }
}
