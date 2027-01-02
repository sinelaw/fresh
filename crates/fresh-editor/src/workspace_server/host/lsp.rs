//! One language server per language in a workspace, shared by every client,
//! reached through the editor's own language-server client.
//!
//! A language server expects exactly one client keeping its documents in
//! sync, so the workspace hosts one: the editor's client
//! (`services::lsp`: an [`LspManager`] and its [`LspHandle`]s), one manager
//! per workspace, configured from the editor's config as an editor window's
//! is. It spawns the servers on the workspace's host, initializes them,
//! keeps each document's versions and answers what the editor answers. This
//! module only adapts it to the workspace: the session drives the sync from
//! its edit log (`didOpen` when a document of the language opens, an
//! incremental `didChange` for every primitive the log sequences), routes
//! clients' requests (hover, definition, completion) in and their replies
//! back, and is told what the servers say on their own. Diagnostics are
//! broadcast as plain data tagged with the document version they describe;
//! each client anchors them in its own marker trees. What a language server
//! asks of the workspace (`workspace/applyEdit`) is answered by the
//! workspace's handler.
//!
//! What the workspace needs to know that the editor's client does not keep
//! is kept here: which methods a server offers (read from its capabilities
//! as it sent them, and what it registered since), the files it watches,
//! and the legend of its semantic tokens.

use crate::config::Config;
use crate::services::async_bridge::{AsyncBridge, AsyncMessage, LspServerStatus};
use crate::services::authority::PathTranslation;
use crate::services::lsp::async_handler::{LspHandle, QueueRoom, ServerRequestHook};
use crate::services::lsp::manager::{
    configure_lsp_servers, LspManager, LspSpawnResult, ServerHandle,
};
use crate::services::lsp::sync_policy::ChangeToSend;
use crate::types::LspServerConfig;
use crate::workspace_server::host::authority::runtime;
use crate::workspace_server::host::root::Root;
use anyhow::Result;
use fresh_core::file_uri::{file_uri_to_path, path_to_file_uri};
use serde_json::{json, Value};
use std::collections::{BTreeMap, HashMap, VecDeque};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::mpsc::{channel, RecvTimeoutError, Sender};
use std::sync::{Arc, Mutex, Weak};
use std::time::{Duration, Instant};

/// Called with every notification a server sends (`method`, `params`).
pub type OnNotify = Arc<dyn Fn(&str, ServerEvent) + Send + Sync>;

/// Called with every request a server makes of the workspace (`language`,
/// `method`, `params`); returns the result it is answered with (the editor's
/// client answers the rest itself; their results are not sent).
pub type OnRequest = Arc<dyn Fn(&str, &str, &Value) -> Value + Send + Sync>;

/// What a language's server tells the workspace unasked: a notification
/// (its method and params), or that its output ended (it exited, or its
/// link went).
pub enum ServerEvent<'a> {
    Notification(&'a str, &'a Value),
    /// What it offers changed ([`Server::offers`]): it answered
    /// `initialize`, or registered or unregistered a capability.
    Offers,
    Ended,
    /// Every server's diagnostics of the file at `uri` now (a server's
    /// report replaces its own), open or not: what the editor's
    /// `getAllDiagnostics` reads.
    Published(&'a str, &'a [Value]),
    /// A server's copy of the document with this URI has diverged from it and
    /// has to be replaced with the whole text. Raised until it is: the
    /// client holds a change it could not pass on, so from here on that
    /// server describes text the document no longer holds, and the editor
    /// discards its diagnostics while it is in this state (#3038).
    ///
    /// The URI is the host's name for the document, so that it can be found
    /// among the open ones. A handle keys its diverged documents by the path
    /// it *sends* them under instead — a URI's path component, which is no
    /// OS path (`/C:/…` on Windows) and, for a remote workspace, names the
    /// file as the far host spells it — so that key is put back into the
    /// host's terms before it leaves here.
    Desynced(&'a str),
}

/// How long a notification waits for room in the client's queue to a
/// server that is behind, before it is handed over anyway (and the client
/// records what it could not send).
const QUEUE_WAIT: Duration = Duration::from_secs(2);

/// Wait until `deadline` while the queue is full, as `room` reads it
/// (`None`: the client no longer has the handle). Only a full queue gains
/// room; waiting on a closed one stalled quitting (#4043).
fn wait_for_room_until(
    deadline: Instant,
    ended: impl Fn() -> bool,
    mut room: impl FnMut() -> Option<QueueRoom>,
) {
    while Instant::now() < deadline && !ended() && room() == Some(QueueRoom::Full) {
        std::thread::sleep(Duration::from_millis(2));
    }
}

/// How often the servers are looked over for a document whose copy has
/// diverged (see [`ServerEvent::Desynced`]). Rare: on the healthy path it is
/// one lock and an `is_empty` per server, and a repair that cannot be queued
/// is simply tried again at the next one. Only runs while at least one server
/// is running.
const RESYNC_EVERY: Duration = Duration::from_millis(500);

/// The versions a document was sent with, as the editor's client numbers
/// them (0 at `didOpen`, one more for each `didChange`), paired with the
/// session's log versions they stand for: a server's diagnostics and edits
/// name the former, the session the latter.
#[derive(Default)]
struct Versions {
    client: i64,
    pairs: VecDeque<(i64, u64)>,
}

impl Versions {
    /// The pairs kept: a server answers about a recent version.
    const KEPT: usize = 256;

    fn opened(session: Option<u64>) -> Self {
        Versions {
            client: 0,
            pairs: session.map(|s| (0, s)).into_iter().collect(),
        }
    }

    fn changed(&mut self, session: Option<u64>) {
        self.client += 1;
        if let Some(s) = session {
            self.pairs.push_back((self.client, s));
            if self.pairs.len() > Self::KEPT {
                self.pairs.pop_front();
            }
        }
    }

    fn session(&self, client: i64) -> Option<u64> {
        self.pairs
            .iter()
            .rev()
            .find(|(c, _)| *c == client)
            .map(|(_, s)| *s)
    }
}

/// Where a request's answer goes: its result, or why it has none.
type Answer = Sender<std::result::Result<Value, String>>;

/// How a server's diagnostics of a file came: each kind is kept apart, as
/// the editor keeps them, a report replacing the last of its own kind.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Report {
    Pushed,
    Pulled,
}

/// A file's diagnostics, by the server that reported them and how.
type Reports = BTreeMap<(String, Report), Vec<Value>>;

/// What the adapter shares with its servers, its pump and the client's
/// request hook: the editor's client, and what is kept about it.
struct Shared {
    manager: Mutex<LspManager>,
    /// Each language's server once first asked for. Locked before
    /// `manager` when both are.
    slots: Mutex<HashMap<String, Slot>>,
    /// Requests waiting for their answer, by the id they were sent with:
    /// the language asked and where the answer goes.
    pending: Mutex<HashMap<u64, (String, Answer)>>,
    next_id: AtomicU64,
    /// Each open document's versions, by URI.
    versions: Mutex<HashMap<String, Versions>>,
    on_notify: OnNotify,
    on_request: OnRequest,
    /// The editors in this process using these servers
    /// ([`Lsp::attach_editor`]): the bridges they read their client's
    /// messages from.
    editors: Mutex<Vec<AsyncBridge>>,
    /// How the host's paths read on the servers' side (a container's
    /// folder is mounted elsewhere in it): the workspace names files by
    /// the host's paths, its servers by theirs.
    translation: Mutex<Option<PathTranslation>>,
    /// Each file's diagnostics, by its URI (the host's), the server that
    /// reported them and whether they were pulled: every file a server
    /// reported on, as the editor keeps them (`stored_push_diagnostics`
    /// and `stored_pull_diagnostics`, merged).
    published: Mutex<HashMap<String, Reports>>,
}

/// Every `file://` URI in `v` (values and keys: a `WorkspaceEdit`'s
/// `changes` is keyed by URI) through `map`.
fn map_uris(v: &mut Value, map: &dyn Fn(&Path) -> Option<PathBuf>) {
    let uri = |s: &str| -> Option<String> {
        if !s.starts_with("file://") {
            return None;
        }
        path_to_file_uri(&map(&file_uri_to_path(s)?)?)
    };
    match v {
        Value::String(s) => {
            if let Some(m) = uri(s) {
                *s = m;
            }
        }
        Value::Array(items) => items.iter_mut().for_each(|x| map_uris(x, map)),
        Value::Object(fields) => {
            for (k, mut x) in std::mem::take(fields) {
                map_uris(&mut x, map);
                fields.insert(uri(&k).unwrap_or(k), x);
            }
        }
        _ => {}
    }
}

/// Hand `m` to an attached editor (one that went away takes nothing).
fn send_to(editor: &AsyncBridge, m: AsyncMessage) {
    #[allow(clippy::let_underscore_must_use)]
    let _ = editor.sender().send(m);
}

/// A copy of `m` for an attached editor, for the messages both it and the
/// server read (the rest go to one or the other whole).
fn copy_for_editor(m: &AsyncMessage) -> Option<AsyncMessage> {
    Some(match m {
        AsyncMessage::LspInitialized {
            language,
            server_name,
            handle_id,
            capabilities,
        } => AsyncMessage::LspInitialized {
            language: language.clone(),
            server_name: server_name.clone(),
            handle_id: *handle_id,
            capabilities: capabilities.clone(),
        },
        AsyncMessage::LspDynamicCapabilities {
            language,
            server_name,
            register,
            registrations,
        } => AsyncMessage::LspDynamicCapabilities {
            language: language.clone(),
            server_name: server_name.clone(),
            register: *register,
            registrations: registrations.clone(),
        },
        AsyncMessage::LspDiagnostics {
            uri,
            diagnostics,
            language,
            server_name,
        } => AsyncMessage::LspDiagnostics {
            uri: uri.clone(),
            diagnostics: diagnostics.clone(),
            language: language.clone(),
            server_name: server_name.clone(),
        },
        AsyncMessage::LspCustomNotification {
            language,
            server_name,
            method,
            params,
        } => AsyncMessage::LspCustomNotification {
            language: language.clone(),
            server_name: server_name.clone(),
            method: method.clone(),
            params: params.clone(),
        },
        AsyncMessage::LspServerRequest {
            language,
            server_command,
            method,
            params,
        } => AsyncMessage::LspServerRequest {
            language: language.clone(),
            server_command: server_command.clone(),
            method: method.clone(),
            params: params.clone(),
        },
        AsyncMessage::LspDiagnosticRefresh { language } => AsyncMessage::LspDiagnosticRefresh {
            language: language.clone(),
        },
        AsyncMessage::LspInlayHintRefresh { language } => AsyncMessage::LspInlayHintRefresh {
            language: language.clone(),
        },
        AsyncMessage::LspSemanticTokensRefresh { language } => {
            AsyncMessage::LspSemanticTokensRefresh {
                language: language.clone(),
            }
        }
        AsyncMessage::LspStatusUpdate {
            language,
            server_name,
            status,
            message,
        } => AsyncMessage::LspStatusUpdate {
            language: language.clone(),
            server_name: server_name.clone(),
            status: *status,
            message: message.clone(),
        },
        AsyncMessage::LspError {
            language,
            server_name,
            error,
            stderr_log_path,
        } => AsyncMessage::LspError {
            language: language.clone(),
            server_name: server_name.clone(),
            error: error.clone(),
            stderr_log_path: stderr_log_path.clone(),
        },
        _ => return None,
    })
}

impl Shared {
    /// `v`, which names files by the host's paths, as the servers name
    /// them.
    fn to_server_paths(&self, v: &mut Value) {
        if let Some(t) = &*self.translation.lock().unwrap() {
            map_uris(v, &|p| t.host_to_remote(p));
        }
    }

    /// `v`, from a server, naming files by the host's paths.
    fn to_host_paths(&self, v: &mut Value) {
        if let Some(t) = &*self.translation.lock().unwrap() {
            map_uris(v, &|p| t.remote_to_host(p));
        }
    }

    /// Route what the client reported: the server's own answers to it,
    /// what both read to both (a copy to the editors), and the rest (the
    /// answers to an attached editor's requests, its progress and logs) to
    /// the editor that attached last.
    fn route(&self, m: AsyncMessage) {
        let editors = self.editors.lock().unwrap().clone();
        let Some(editor) = editors.last() else {
            self.handle(m);
            return;
        };
        if let AsyncMessage::PluginLspResponse { request_id, .. } = &m {
            if !self.pending.lock().unwrap().contains_key(request_id) {
                send_to(editor, m);
                return;
            }
            self.handle(m);
            return;
        }
        match copy_for_editor(&m) {
            Some(copy) => {
                for e in editors.iter().rev().skip(1) {
                    if let Some(c) = copy_for_editor(&m) {
                        send_to(e, c);
                    }
                }
                send_to(editor, copy);
                self.handle(m);
            }
            None => send_to(editor, m),
        }
    }

    /// Ask for every document whose copy on one of these servers has
    /// diverged to be sent again, whole.
    ///
    /// The client flags a document when it has to drop a change for it — its
    /// queue to a server that stopped reading its stdin is bounded — and
    /// nothing else here would put that right until the document is edited
    /// again: the editor's own repair pass covers the servers it holds
    /// itself, not a workspace server's. A user who stops typing after the
    /// burst would otherwise leave the server holding text the document no
    /// longer has, with its diagnostics discarded for as long as it does
    /// (#3038, #3970).
    fn resync_diverged_documents(&self) {
        let servers: Vec<Arc<Server>> = self
            .slots
            .lock()
            .unwrap()
            .values()
            .filter_map(Slot::running)
            .collect();
        for server in servers {
            let stale = {
                let manager = self.manager.lock().unwrap();
                manager
                    .all_handles()
                    .iter()
                    .find(|sh| sh.handle.id() == server.handle_id)
                    .map(|sh| sh.handle.desynced_documents())
                    .unwrap_or_default()
            };
            for path in stale {
                // Back to the URI it was sent under: the path component is
                // already percent-encoded, so it is pasted back rather than
                // re-encoded, and then named as this host names the file.
                let Some(component) = path.to_str() else {
                    continue;
                };
                let mut named = Value::String(format!("file://{component}"));
                self.to_host_paths(&mut named);
                let Some(uri) = named.as_str() else {
                    continue;
                };
                (self.on_notify)(&server.language, ServerEvent::Desynced(uri));
            }
        }
    }

    /// `language`'s server, while one runs.
    fn running(&self, language: &str) -> Option<Arc<Server>> {
        self.slots
            .lock()
            .unwrap()
            .get(language)
            .and_then(Slot::running)
    }

    /// `language`'s server, if it is the editor client's server `name`.
    fn named(&self, language: &str, name: &str) -> Option<Arc<Server>> {
        self.running(language).filter(|s| s.name == name)
    }

    /// The server bound to the client handle `handle_id`, whichever language
    /// it was bound under.
    ///
    /// By identity rather than by name: two servers started from one command
    /// share a display name, and a universal server is reported under its own
    /// label rather than under the language whose slot holds it (#3970).
    fn by_handle(&self, handle_id: u64) -> Option<Arc<Server>> {
        self.slots
            .lock()
            .unwrap()
            .values()
            .filter_map(Slot::running)
            .find(|s| s.handle_id == handle_id)
    }

    /// The editor client's versions in `edit`'s `documentChanges` as the
    /// session's (those it has none for are left: the session refuses
    /// them as stale).
    fn to_session_versions(&self, edit: &mut Value) {
        let versions = self.versions.lock().unwrap();
        for change in edit["documentChanges"].as_array_mut().into_iter().flatten() {
            let doc = &mut change["textDocument"];
            let (Some(uri), Some(v)) = (doc["uri"].as_str(), doc["version"].as_i64()) else {
                continue;
            };
            if let Some(s) = versions.get(uri).and_then(|vs| vs.session(v)) {
                doc["version"] = json!(s);
            }
        }
    }

    /// A request a server made of the client, before the client's own
    /// handling (see [`ServerRequestHook`]): an edit to apply is the
    /// workspace's to answer; what it registers is kept before it is
    /// answered, so it holds for whatever the server does next.
    fn server_request(
        &self,
        language: &str,
        method: &str,
        params: Option<&Value>,
    ) -> Option<Value> {
        let mut params = params.cloned().unwrap_or(Value::Null);
        self.to_host_paths(&mut params);
        match method {
            "workspace/applyEdit" => {
                let mut params = params;
                self.to_session_versions(&mut params["edit"]);
                Some((self.on_request)(language, method, &params))
            }
            "client/registerCapability" | "client/unregisterCapability" => {
                if let Some(server) = self.running(language) {
                    let mut caps = server.capabilities.lock().unwrap();
                    if method == "client/registerCapability" {
                        caps.register(&params);
                    } else {
                        caps.unregister(&params);
                    }
                }
                (self.on_notify)(language, ServerEvent::Offers);
                // The client's own handling answers it, and keeps it too.
                None
            }
            _ => None,
        }
    }

    /// The version (its own numbering) the editor client last sent
    /// `language`'s server `name` of the document at `uri`, if it sent one;
    /// `None` when no such server runs.
    fn served(&self, language: &str, name: &str, uri: &str) -> Option<Option<i64>> {
        let manager = self.manager.lock().unwrap();
        let sh = manager.server(language, name)?;
        let path = uri
            .parse::<lsp_types::Uri>()
            .ok()
            .map(|u| PathBuf::from(u.path().as_str()));
        Some(path.and_then(|p| sh.handle.document_version(&p)))
    }

    /// Keep `server`'s report of the file at `uri`, published or pulled
    /// (its last of that kind replaces its earlier one; an empty one leaves
    /// the file to the others), and tell every client the file's
    /// diagnostics now when they changed.
    fn publish(&self, language: &str, uri: &str, server: &str, how: Report, diagnostics: &Value) {
        let items = diagnostics.as_array().cloned().unwrap_or_default();
        let all = {
            let mut published = self.published.lock().unwrap();
            let file = published.entry(uri.to_string()).or_default();
            let key = (server.to_string(), how);
            let before = file.get(&key).cloned().unwrap_or_default();
            if before == items {
                if file.is_empty() {
                    published.remove(uri);
                }
                return;
            }
            if items.is_empty() {
                file.remove(&key);
            } else {
                file.insert(key, items);
            }
            let all: Vec<Value> = file.values().flatten().cloned().collect();
            if file.is_empty() {
                published.remove(uri);
            }
            all
        };
        (self.on_notify)(language, ServerEvent::Published(uri, &all));
    }

    /// `language`'s server ended: it says why, and what was asked of it
    /// fails now rather than when each times out.
    fn ended(&self, language: &str, server: &Server) {
        if server.ended.swap(true, Ordering::SeqCst) {
            return;
        }
        let failed: Vec<_> = {
            let mut pending = self.pending.lock().unwrap();
            let ids: Vec<u64> = pending
                .iter()
                .filter(|(_, (l, _))| l == language)
                .map(|(id, _)| *id)
                .collect();
            ids.into_iter()
                .filter_map(|id| pending.remove(&id))
                .collect()
        };
        for (_, tx) in failed {
            #[allow(clippy::let_underscore_must_use)] // its asker may have given up
            let _ = tx.send(Err(server.ending()));
        }
        (self.on_notify)(language, ServerEvent::Ended);
    }

    /// What the editor's client reported, handed to the session.
    fn handle(&self, message: AsyncMessage) {
        match message {
            AsyncMessage::LspInitialized {
                language,
                server_name,
                handle_id,
                capabilities,
            } => {
                let raw = capabilities.raw.clone();
                self.manager.lock().unwrap().set_server_capabilities(
                    handle_id,
                    &server_name,
                    capabilities,
                );
                if let Some(server) = self.by_handle(handle_id) {
                    server.capabilities.lock().unwrap().initial = Some(raw);
                    (self.on_notify)(&language, ServerEvent::Offers);
                }
            }
            AsyncMessage::LspDynamicCapabilities {
                language,
                server_name,
                register,
                registrations,
            } => {
                // Kept here already (`server_request`); the client's own
                // summary follows too.
                self.manager.lock().unwrap().apply_dynamic_capabilities(
                    &language,
                    &server_name,
                    register,
                    &registrations,
                );
            }
            AsyncMessage::LspDiagnostics {
                uri,
                diagnostics,
                language,
                server_name,
            } => {
                let Some(sent) = self.served(&language, &server_name, &uri) else {
                    return;
                };
                let mut params = json!({"uri": uri, "diagnostics": diagnostics});
                self.to_host_paths(&mut params);
                let uri = params["uri"].as_str().unwrap_or_default().to_string();
                self.publish(
                    &language,
                    &uri,
                    &server_name,
                    Report::Pushed,
                    &params["diagnostics"],
                );
                // The client dropped a report older than what it last sent:
                // this one is about that version, which the session knows
                // by its own number.
                let version = sent.and_then(|v| {
                    self.versions
                        .lock()
                        .unwrap()
                        .get(&uri)
                        .and_then(|vs| vs.session(v))
                });
                if let Some(v) = version {
                    params["version"] = json!(v);
                }
                (self.on_notify)(
                    &language,
                    ServerEvent::Notification("textDocument/publishDiagnostics", &params),
                );
            }
            AsyncMessage::LspCustomNotification {
                language,
                method,
                params,
                ..
            } => {
                let mut params = params.unwrap_or(Value::Null);
                self.to_host_paths(&mut params);
                (self.on_notify)(&language, ServerEvent::Notification(&method, &params));
            }
            AsyncMessage::LspDiagnosticRefresh { language } => {
                (self.on_request)(&language, "workspace/diagnostic/refresh", &Value::Null);
            }
            AsyncMessage::LspInlayHintRefresh { language } => {
                (self.on_request)(&language, "workspace/inlayHint/refresh", &Value::Null);
            }
            AsyncMessage::LspSemanticTokensRefresh { language } => {
                (self.on_request)(&language, "workspace/semanticTokens/refresh", &Value::Null);
            }
            AsyncMessage::LspServerRequest {
                language,
                method,
                params,
                ..
            } => {
                let mut params = params.unwrap_or(Value::Null);
                self.to_host_paths(&mut params);
                (self.on_request)(&language, &method, &params);
            }
            AsyncMessage::PluginLspResponse {
                request_id, result, ..
            } => {
                if let Some((_, tx)) = self.pending.lock().unwrap().remove(&request_id) {
                    let result = result.map(|mut v| {
                        self.to_host_paths(&mut v);
                        v
                    });
                    #[allow(clippy::let_underscore_must_use)] // its asker may have given up
                    let _ = tx.send(result);
                }
            }
            // Its output ended, or it never started: it is failed until
            // restarted (the client sends why next).
            AsyncMessage::LspStatusUpdate {
                language,
                server_name,
                status: LspServerStatus::Error,
                ..
            } => {
                if let Some(server) = self.named(&language, &server_name) {
                    self.ended(&language, &server);
                }
            }
            AsyncMessage::LspError {
                language, error, ..
            } => {
                if let Some(server) = self.running_or_ended(&language) {
                    *server.why.lock().unwrap() = Some(error);
                    self.ended(&language, &server);
                }
            }
            _ => {}
        }
    }

    /// `language`'s server, running or ended (not stopped).
    fn running_or_ended(&self, language: &str) -> Option<Arc<Server>> {
        match self.slots.lock().unwrap().get(language) {
            Some(Slot::Running(s)) => Some(s.clone()),
            _ => None,
        }
    }
    /// Whether at least one language server is currently running (not ended).
    fn has_running_server(&self) -> bool {
        self.slots
            .lock()
            .unwrap()
            .values()
            .any(|slot| slot.running().is_some())
    }
}

/// Hand what the editor's client reports to the session, until the
/// workspace's servers go.
///
/// Blocks on the bridge receiver instead of polling with `thread::sleep`:
/// when no server is running this thread stays completely parked (0 wakeups),
/// and while a server is running it wakes only on incoming messages or every
/// [`RESYNC_EVERY`] to check for diverged documents.
fn pump(shared: Weak<Shared>, rx: crate::services::async_bridge::AsyncBridgeReceiver) {
    let mut resync_due = Instant::now() + RESYNC_EVERY;
    loop {
        let has_running = {
            let Some(s) = shared.upgrade() else {
                return;
            };
            s.has_running_server()
        };
        let messages = if has_running {
            let wait = resync_due.saturating_duration_since(Instant::now());
            match rx.recv_timeout_all(wait) {
                Some(m) => m,
                None => return,
            }
        } else {
            match rx.recv_all() {
                Some(m) => m,
                None => return,
            }
        };
        let Some(s) = shared.upgrade() else {
            return;
        };
        if has_running && Instant::now() >= resync_due {
            s.resync_diverged_documents();
            resync_due = Instant::now() + RESYNC_EVERY;
        }
        for m in messages {
            s.route(m);
        }
    }
}

/// A language's server in the workspace: one of the editor client's
/// handles, and what is kept about it here.
pub struct Server {
    pub language: String,
    /// The editor client's handle it is, and its server's name.
    handle_id: u64,
    name: String,
    shared: Weak<Shared>,
    capabilities: Mutex<Capabilities>,
    /// It ended (exited, or its link went), or was stopped: nothing it is
    /// asked will be answered.
    ended: AtomicBool,
    /// Why it ended, as the client says.
    why: Mutex<Option<String>>,
}

impl Server {
    /// `language`'s server, the editor client's `sh`.
    fn of(
        language: &str,
        sh: &crate::services::lsp::manager::ServerHandle,
        shared: &Arc<Shared>,
        root: &Path,
    ) -> Arc<Server> {
        Arc::new(Server {
            language: language.to_string(),
            handle_id: sh.handle.id(),
            name: sh.name.clone(),
            shared: Arc::downgrade(shared),
            capabilities: Mutex::new(Capabilities {
                // Already answered `initialize`: what it said.
                initial: sh
                    .capabilities
                    .initialized
                    .then(|| sh.capabilities.raw.clone()),
                root: root.to_path_buf(),
                ..Capabilities::default()
            }),
            ended: AtomicBool::new(false),
            why: Mutex::new(None),
        })
    }

    /// `f` on its handle, while the client has it.
    fn on_handle<R>(&self, shared: &Shared, f: impl FnOnce(&LspHandle) -> R) -> Option<R> {
        let manager = shared.manager.lock().unwrap();
        manager
            .all_handles()
            .iter()
            .find(|sh| sh.handle.id() == self.handle_id)
            .map(|sh| f(&sh.handle))
    }

    /// `f` on every handle serving its language (the editor tells all of a
    /// language's servers of a document, each through its own client):
    /// none when there is none, else the first failure or `Ok`.
    ///
    /// `f` is handed the whole [`ServerHandle`], not just its client, so it
    /// can read what that server asked to be sent for an edit
    /// (`textDocumentSync`) — a decision that is per server, not per
    /// language (#3970).
    fn on_language_handles<E>(
        &self,
        shared: &Shared,
        f: impl Fn(&ServerHandle) -> Result<(), E>,
    ) -> Option<Result<(), E>> {
        let manager = shared.manager.lock().unwrap();
        let handles = manager.get_handles(&self.language);
        if handles.is_empty() {
            return None;
        }
        let mut result = Ok(());
        for sh in handles {
            if let Err(e) = f(sh) {
                if result.is_ok() {
                    result = Err(e);
                }
            }
        }
        Some(result)
    }

    /// Whether an edit of the document at `uri` has to carry the whole text
    /// for any of its servers: one that asked for the whole document on
    /// every change (`textDocumentSync.change = 1`), or one whose copy is
    /// known to have diverged and must be replaced.
    ///
    /// Asked before the text is assembled, which is the expensive part, so
    /// a workspace of incremental servers pays nothing for this (#3038).
    pub fn needs_full_text(&self, uri: &str) -> bool {
        let Some(shared) = self.shared.upgrade() else {
            return false;
        };
        // Named for the server, as the notification will be: a handle keys
        // its documents by the path it sends them under.
        let mut named = Value::String(uri.to_string());
        shared.to_server_paths(&mut named);
        let Some(path) = named
            .as_str()
            .and_then(|u| u.parse::<lsp_types::Uri>().ok())
            .map(|u| PathBuf::from(u.path().as_str()))
        else {
            return false;
        };
        let manager = shared.manager.lock().unwrap();
        manager
            .get_handles(&self.language)
            .iter()
            .any(|sh| sh.change_to_send(&path, true, false) == ChangeToSend::FullText)
    }

    /// Wait (a while) for room in the client's queue to it, so a burst of
    /// edits to a server that is behind is not dropped.
    fn wait_for_room(&self, shared: &Shared) {
        wait_for_room_until(
            Instant::now() + QUEUE_WAIT,
            || self.has_ended(),
            || self.on_handle(shared, LspHandle::queue_room),
        );
    }

    /// Send it a notification. The documents' (`textDocument/didOpen`,
    /// `didChange`, `didSave`, `didClose`) go through the client's own
    /// calls, which number their versions; anything else is sent as given.
    pub fn notify(&self, method: &str, params: Value) {
        self.notify_with_text(method, params, None, false);
    }

    /// Tell it of a document's edits (`textDocument/didChange`).
    ///
    /// `full_text` is the document's whole text, for a server that asked to
    /// be sent that rather than ranges, or whose copy has to be replaced;
    /// [`Self::needs_full_text`] says whether assembling it is needed, so
    /// the caller only pays for it when it is. Without it such a server is
    /// sent nothing at all rather than ranges it would read as the whole
    /// document.
    pub fn notify_change(&self, params: Value, full_text: Option<String>) {
        self.notify_with_text("textDocument/didChange", params, full_text, false);
    }

    /// Replace the whole of a document's text on the servers whose copy of it
    /// has diverged, leaving the ones that are in step alone
    /// ([`ServerEvent::Desynced`]).
    pub fn resync(&self, params: Value, full_text: String) {
        self.notify_with_text("textDocument/didChange", params, Some(full_text), true);
    }

    fn notify_with_text(
        &self,
        method: &str,
        params: Value,
        full_text: Option<String>,
        resync: bool,
    ) {
        let Some(shared) = self.shared.upgrade() else {
            return;
        };
        self.wait_for_room(&shared);
        // Versions are kept by the workspace's name for the document.
        let uri_text = params["textDocument"]["uri"]
            .as_str()
            .unwrap_or_default()
            .to_string();
        let mut params = params;
        shared.to_server_paths(&mut params);
        let doc = &params["textDocument"];
        let uri = doc["uri"]
            .as_str()
            .and_then(|u| u.parse::<lsp_types::Uri>().ok());
        let sent = match (method, uri) {
            ("textDocument/didOpen", Some(uri)) => {
                let text = doc["text"].as_str().unwrap_or_default().to_string();
                let language = doc["languageId"].as_str().unwrap_or(&self.language);
                let sent = self.on_language_handles(&shared, |sh| {
                    sh.handle
                        .did_open(uri.clone(), text.clone(), language.to_string())
                });
                if matches!(sent, Some(Ok(()))) {
                    shared
                        .versions
                        .lock()
                        .unwrap()
                        .insert(uri_text, Versions::opened(doc["version"].as_u64()));
                }
                sent
            }
            ("textDocument/didChange", Some(uri)) => {
                let changes: Vec<lsp_types::TextDocumentContentChangeEvent> =
                    match serde_json::from_value(params["contentChanges"].clone()) {
                        Ok(changes) => changes,
                        Err(e) => {
                            tracing::warn!("{method}: unreadable changes: {e}");
                            return;
                        }
                    };
                // Numbered under the lock, so versions follow the order
                // the changes were queued in.
                let mut versions = shared.versions.lock().unwrap();
                // Each server is sent what it asked for, by the editor's own
                // rules ([`ServerHandle::change_to_send`]): the ranges, the
                // whole text, or — when it wanted the whole text and there is
                // none to send — nothing (#3970). An edit shaped before the
                // server's `initialize` answer has been read goes out as
                // ranges, because that is all its declared kind is known to
                // be; a full-sync server's client drops those and marks the
                // document diverged, which the next edit repairs with the
                // whole text. Nothing is sent whole on the strength of not
                // knowing yet: a server that never answers `initialize` would
                // then have the document assembled for it on every keystroke.
                let path = PathBuf::from(uri.path().as_str());
                let sent = self.on_language_handles(&shared, |sh| {
                    // Every edit is sent here, so the decision is not asked
                    // as a repair-only pass; `resync` filters on its answer
                    // below instead, because a server that is in step is to
                    // be told of edits and not of a repair.
                    match sh.change_to_send(&path, full_text.is_some(), false) {
                        ChangeToSend::Incremental if resync => Ok(()),
                        ChangeToSend::Incremental => {
                            sh.handle.did_change(uri.clone(), changes.clone())
                        }
                        // Only reached with the text in hand: the decision is
                        // told whether there is any, and never asks for what
                        // cannot be sent.
                        ChangeToSend::FullText => {
                            if sh.handle.needs_full_resync(&path) {
                                tracing::info!(
                                    "Resending the whole text of {} to '{}' after a dropped notification",
                                    uri.as_str(),
                                    sh.name
                                );
                            }
                            sh.handle.did_change(
                                uri.clone(),
                                vec![lsp_types::TextDocumentContentChangeEvent {
                                    range: None,
                                    range_length: None,
                                    text: full_text.clone().unwrap_or_default(),
                                }],
                            )
                        }
                        // The whole text is what it needed and the document
                        // could not be read: it keeps the copy it has, and
                        // the next edit tries again. Said out loud, because
                        // from here on its diagnostics describe text the
                        // buffer no longer holds.
                        ChangeToSend::Skip => {
                            if full_text.is_none()
                                && sh.sync_kind()
                                    == crate::services::lsp::sync_policy::ServerSync::Full
                            {
                                tracing::warn!(
                                    "{} is out of step with '{}': it takes the whole document \
                                     and this one could not be read",
                                    uri.as_str(),
                                    sh.name
                                );
                            }
                            Ok(())
                        }
                    }
                });
                if matches!(sent, Some(Ok(()))) {
                    if let Some(vs) = versions.get_mut(&uri_text) {
                        vs.changed(doc["version"].as_u64());
                    }
                }
                sent
            }
            ("textDocument/didSave", Some(uri)) => {
                let text = params["text"].as_str().map(str::to_string);
                self.on_language_handles(&shared, |sh| {
                    sh.handle.did_save(uri.clone(), text.clone())
                })
            }
            ("textDocument/didClose", Some(uri)) => {
                shared.versions.lock().unwrap().remove(&uri_text);
                self.on_language_handles(&shared, |sh| sh.handle.did_close(uri.clone()))
            }
            _ => self.on_handle(&shared, |h| {
                h.send_notification(method.to_string(), Some(params.clone()))
            }),
        };
        match sent {
            Some(Ok(())) => {}
            Some(Err(e)) => tracing::warn!("{} server: {method}: {e}", self.language),
            None => tracing::debug!("{} server: {method}: it is gone", self.language),
        }
    }

    /// The methods it answers, as its capabilities say (none until it
    /// answered `initialize`), in the order of [`OFFERS`].
    pub fn offers(&self) -> Vec<&'static str> {
        self.capabilities.lock().unwrap().offers()
    }

    /// The legend its semantic tokens are written in (`{tokenTypes,
    /// tokenModifiers}`), from `initialize` or its registration; null when
    /// it gave none.
    pub fn legend(&self) -> Value {
        let caps = self.capabilities.lock().unwrap();
        let initial =
            &caps.initial.as_ref().unwrap_or(&Value::Null)["semanticTokensProvider"]["legend"];
        if !initial.is_null() {
            return initial.clone();
        }
        caps.registered
            .iter()
            .find(|r| r.method == "textDocument/semanticTokens")
            .map_or(Value::Null, |r| r.options["legend"].clone())
    }

    /// Whether it answers `method` (see [`Self::offers`]).
    pub fn offers_method(&self, method: &str) -> bool {
        self.offers().contains(&method)
    }

    /// Tell it of `changes` to files, those its watchers (registered for
    /// `workspace/didChangeWatchedFiles`) see; nothing when it sees none.
    pub fn files_changed(&self, changes: &[(PathBuf, FileChange)]) {
        let seen: Vec<Value> = {
            let caps = self.capabilities.lock().unwrap();
            changes
                .iter()
                .filter(|(p, c)| caps.watches(p, *c))
                .filter_map(|(p, c)| Some(json!({"uri": path_to_file_uri(p)?, "type": c.code()})))
                .collect()
        };
        if !seen.is_empty() {
            self.notify("workspace/didChangeWatchedFiles", json!({"changes": seen}));
        }
    }

    /// Whether it ended (see `ended`), or the workspace's servers went.
    pub fn has_ended(&self) -> bool {
        self.ended.load(Ordering::SeqCst) || self.shared.strong_count() == 0
    }

    /// Why it ended, as the client says.
    fn ending(&self) -> String {
        match self.why.lock().unwrap().as_deref() {
            Some(why) => format!("the {} language server ended: {why}", self.language),
            None => format!("the {} language server stopped answering", self.language),
        }
    }

    /// Keep its full report of `uri`'s diagnostics, pulled
    /// (`textDocument/diagnostic`), with what it and the others published,
    /// as a published report is kept.
    pub fn pulled(&self, uri: &str, items: &Value) {
        let Some(shared) = self.shared.upgrade() else {
            return;
        };
        shared.publish(&self.language, uri, &self.name, Report::Pulled, items);
    }

    /// Send a request and wait for its reply (failing at once once it
    /// ended).
    pub fn request(&self, method: &str, params: Value, timeout: Duration) -> Result<Value> {
        if self.has_ended() {
            fail!(LanguageServer, "{method}: {}", self.ending());
        }
        let Some(shared) = self.shared.upgrade() else {
            fail!(LanguageServer, "{method}: {}", self.ending());
        };
        // The adapter's own ids: no one else asks through this client.
        let id = shared.next_id.fetch_add(1, Ordering::SeqCst) + 1;
        let (tx, rx) = channel();
        shared
            .pending
            .lock()
            .unwrap()
            .insert(id, (self.language.clone(), tx));
        let mut params = params;
        shared.to_server_paths(&mut params);
        let sent = self.on_handle(&shared, |h| {
            h.send_plugin_request(id, method.to_string(), Some(params))
        });
        if !matches!(sent, Some(Ok(()))) {
            shared.pending.lock().unwrap().remove(&id);
            fail!(
                LanguageServer,
                "{method}: the {} language server cannot be asked now",
                self.language
            );
        }
        // Not kept alive by a wait: the pump goes with the workspace.
        drop(shared);
        match rx.recv_timeout(timeout) {
            Ok(Ok(result)) => Ok(result),
            Ok(Err(e)) => fail!(LanguageServer, "{method}: {e}"),
            Err(RecvTimeoutError::Timeout) => {
                if let Some(shared) = self.shared.upgrade() {
                    shared.pending.lock().unwrap().remove(&id);
                    // Its server is told to stop working on it.
                    #[allow(clippy::let_underscore_must_use)] // best effort
                    let _ = self.on_handle(&shared, |h| h.cancel_request(id));
                }
                fail!(
                    LanguageServer,
                    "{method}: no reply from {} server",
                    self.language
                )
            }
            Err(RecvTimeoutError::Disconnected) => {
                fail!(LanguageServer, "{method}: {}", self.ending())
            }
        }
    }
}

/// Each method a client may ask about, and where a server's capabilities
/// say it answers it: the provider (offered when it is `true` or an
/// object), and for a method that refines another's answer the provider
/// option that offers it (`completionProvider.resolveProvider`).
pub const OFFERS: &[(&str, &str, Option<&str>)] = &[
    ("textDocument/hover", "hoverProvider", None),
    ("textDocument/completion", "completionProvider", None),
    (
        "completionItem/resolve",
        "completionProvider",
        Some("resolveProvider"),
    ),
    ("textDocument/signatureHelp", "signatureHelpProvider", None),
    ("textDocument/declaration", "declarationProvider", None),
    ("textDocument/definition", "definitionProvider", None),
    (
        "textDocument/typeDefinition",
        "typeDefinitionProvider",
        None,
    ),
    (
        "textDocument/implementation",
        "implementationProvider",
        None,
    ),
    ("textDocument/references", "referencesProvider", None),
    (
        "textDocument/documentHighlight",
        "documentHighlightProvider",
        None,
    ),
    (
        "textDocument/documentSymbol",
        "documentSymbolProvider",
        None,
    ),
    ("textDocument/codeAction", "codeActionProvider", None),
    (
        "codeAction/resolve",
        "codeActionProvider",
        Some("resolveProvider"),
    ),
    (
        "textDocument/formatting",
        "documentFormattingProvider",
        None,
    ),
    (
        "textDocument/rangeFormatting",
        "documentRangeFormattingProvider",
        None,
    ),
    ("textDocument/rename", "renameProvider", None),
    (
        "textDocument/prepareRename",
        "renameProvider",
        Some("prepareProvider"),
    ),
    ("textDocument/foldingRange", "foldingRangeProvider", None),
    (
        "textDocument/selectionRange",
        "selectionRangeProvider",
        None,
    ),
    ("textDocument/inlayHint", "inlayHintProvider", None),
    ("textDocument/codeLens", "codeLensProvider", None),
    (
        "codeLens/resolve",
        "codeLensProvider",
        Some("resolveProvider"),
    ),
    ("textDocument/diagnostic", "diagnosticProvider", None),
    (
        "textDocument/semanticTokens/full",
        "semanticTokensProvider",
        Some("full"),
    ),
    ("workspace/symbol", "workspaceSymbolProvider", None),
    ("workspace/executeCommand", "executeCommandProvider", None),
];

/// A provider's option, or a provider, that offers: `true` or an object.
fn on(v: &Value) -> bool {
    v.as_bool().unwrap_or(v.is_object())
}

/// The method a server registers a provider as (`completionProvider`:
/// `textDocument/completion`): the method it answers, or for semantic
/// tokens the name the protocol registers all three requests by.
fn provided(provider: &str) -> Option<&'static str> {
    if provider == "semanticTokensProvider" {
        return Some("textDocument/semanticTokens");
    }
    OFFERS
        .iter()
        .find(|(_, p, o)| *p == provider && o.is_none())
        .map(|(m, ..)| *m)
}

/// A change to a file the workspace made or saw, as
/// `workspace/didChangeWatchedFiles` reports it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FileChange {
    Created,
    Changed,
    Deleted,
}

impl FileChange {
    /// Its `FileChangeType`.
    fn code(self) -> u64 {
        match self {
            FileChange::Created => 1,
            FileChange::Changed => 2,
            FileChange::Deleted => 3,
        }
    }

    /// Its bit in a watcher's `WatchKind`.
    fn bit(self) -> u64 {
        match self {
            FileChange::Created => 1,
            FileChange::Changed => 2,
            FileChange::Deleted => 4,
        }
    }
}

/// A watcher a server registered for `workspace/didChangeWatchedFiles`:
/// a glob over paths (relative to its base, a `RelativePattern`'s, or else
/// matched against the path from the workspace's root and the whole
/// path), and the changes it wants (`kind`: create 1, change 2, delete 4).
struct Watcher {
    /// The registration it came with.
    id: String,
    base: Option<PathBuf>,
    glob: globset::GlobMatcher,
    kind: u64,
}

impl Watcher {
    fn of(id: &str, w: &Value) -> Option<Watcher> {
        let g = &w["globPattern"];
        let (base, pattern) = match g.as_str() {
            Some(p) => (None, p),
            None => {
                // A `RelativePattern`: its base a URI or a workspace folder.
                let base = &g["baseUri"];
                let uri = base.as_str().or(base["uri"].as_str())?;
                (Some(file_uri_to_path(uri)?), g["pattern"].as_str()?)
            }
        };
        let glob = globset::GlobBuilder::new(pattern)
            .literal_separator(true)
            .build()
            .ok()?
            .compile_matcher();
        Some(Watcher {
            id: id.to_string(),
            base,
            glob,
            kind: w["kind"].as_u64().unwrap_or(7),
        })
    }

    fn sees(&self, root: &Path, path: &Path, change: FileChange) -> bool {
        self.kind & change.bit() != 0
            && match &self.base {
                Some(b) => path
                    .strip_prefix(b)
                    .is_ok_and(|rel| self.glob.is_match(rel)),
                None => {
                    self.glob.is_match(path)
                        || path
                            .strip_prefix(root)
                            .is_ok_and(|rel| self.glob.is_match(rel))
                }
            }
    }
}

/// A capability a server registered (`client/registerCapability`): its
/// id, the method, and its options (as the provider's in `initialize`).
struct Registration {
    id: String,
    method: String,
    options: Value,
}

/// What a server said it can do: its capabilities from `initialize`
/// (none before it answered), and what it registered since, with the
/// files it watches (and the workspace's root, which they are seen from).
#[derive(Default)]
struct Capabilities {
    initial: Option<Value>,
    registered: Vec<Registration>,
    watchers: Vec<Watcher>,
    root: PathBuf,
}

impl Capabilities {
    fn register(&mut self, params: &Value) {
        for r in params["registrations"].as_array().into_iter().flatten() {
            let (Some(id), Some(method)) = (r["id"].as_str(), r["method"].as_str()) else {
                continue;
            };
            self.registered.retain(|x| x.id != id);
            self.watchers.retain(|w| w.id != id);
            if method == "workspace/didChangeWatchedFiles" {
                let ws = r["registerOptions"]["watchers"]
                    .as_array()
                    .into_iter()
                    .flatten();
                self.watchers.extend(ws.filter_map(|w| Watcher::of(id, w)));
            }
            self.registered.push(Registration {
                id: id.to_string(),
                method: method.to_string(),
                options: r["registerOptions"].clone(),
            });
        }
    }

    /// `params`' `unregisterations` (the protocol's spelling).
    fn unregister(&mut self, params: &Value) {
        for u in params["unregisterations"].as_array().into_iter().flatten() {
            self.registered
                .retain(|x| Some(x.id.as_str()) != u["id"].as_str());
            self.watchers
                .retain(|w| Some(w.id.as_str()) != u["id"].as_str());
        }
    }

    /// Whether a watcher sees `change` to `path`.
    fn watches(&self, path: &Path, change: FileChange) -> bool {
        self.watchers
            .iter()
            .any(|w| w.sees(&self.root, path, change))
    }

    /// The methods offered, from `initialize` or registered since.
    fn offers(&self) -> Vec<&'static str> {
        let initial = self.initial.as_ref().unwrap_or(&Value::Null);
        OFFERS
            .iter()
            .filter(|(_, provider, option)| {
                let p = &initial[provider];
                let given = match option {
                    None => on(p),
                    Some(o) => p.is_object() && on(&p[o]),
                };
                given
                    || self.registered.iter().any(|r| {
                        Some(r.method.as_str()) == provided(provider)
                            && option.is_none_or(|o| on(&r.options[o]))
                    })
            })
            .map(|(method, ..)| *method)
            .collect()
    }
}

/// A language's server in a workspace, once first asked for: running,
/// stopped by the user, or failed to start (why). A stopped or failed one
/// stays so (no file of the language starts it) until restarted.
#[derive(Clone)]
enum Slot {
    Running(Arc<Server>),
    Stopped,
    Failed(String),
}

impl Slot {
    /// Its server, while it runs (one that ended is failed, until
    /// restarted).
    fn running(&self) -> Option<Arc<Server>> {
        match self {
            Slot::Running(s) if !s.has_ended() => Some(s.clone()),
            Slot::Running(_) | Slot::Stopped | Slot::Failed(_) => None,
        }
    }

    /// As `lsp.status` reports it (`LspState`, types/fresh.d.js).
    fn state(&self) -> Value {
        match self {
            Slot::Running(s) if s.has_ended() => json!({"kind": "failed", "why": s.ending()}),
            Slot::Running(s) => json!({"kind": "running", "offers": s.offers()}),
            Slot::Stopped => json!({"kind": "stopped"}),
            Slot::Failed(why) => json!({"kind": "failed", "why": why}),
        }
    }

    /// Its server, told it is stopped: what it is asked fails at once.
    fn stop(self) {
        if let Slot::Running(s) = self {
            s.ended.store(true, Ordering::SeqCst);
        }
    }
}

/// Which programs a look at the host found there, once it was looked at.
type Looked = Option<HashMap<String, bool>>;

/// The servers, one per language, started on first use, on the
/// workspace's host, by the editor's client the workspace hosts.
pub struct Lsp {
    ws: Arc<Root>,
    shared: Arc<Shared>,
    /// Which of the configured servers' programs are on the host: the
    /// configured ones probed at once, the first time it is asked (with
    /// one command each), one configured later when it is asked about.
    /// Looking takes as long as the host does, so it is only a look's own
    /// cell that is held for it: forgetting what is known (another cell)
    /// never waits for one, whose answers go with the old cell.
    installed: Mutex<Arc<Mutex<Looked>>>,
}

impl Lsp {
    /// The servers of workspace `id` on `ws`, as `config` declares them
    /// (`lsp`).
    pub fn new(
        id: &fresh_core::WindowId,
        ws: Arc<Root>,
        config: &Config,
        on_notify: OnNotify,
        on_request: OnRequest,
    ) -> Self {
        let root_uri = path_to_file_uri(&ws.root).and_then(|u| u.parse().ok());
        // One client per workspace, its own bridge drained by its pump.
        let mut manager = LspManager::new(id.clone(), root_uri);
        let bridge = AsyncBridge::new();
        manager.set_runtime(runtime().clone(), bridge.clone());
        // Its servers run on the workspace's host, as the editor's do on
        // its authority's.
        let editor = ws.authority.editor();
        manager.set_filesystem(editor.filesystem.clone());
        manager.set_workspace_trust(editor.workspace_trust.clone());
        configure_lsp_servers(&mut manager, config);
        // A document goes to its language's server: no server serves all
        // of them here.
        manager.set_universal_configs(Vec::new());
        let shared = Arc::new(Shared {
            manager: Mutex::new(manager),
            slots: Mutex::default(),
            pending: Mutex::default(),
            next_id: AtomicU64::new(0),
            versions: Mutex::default(),
            on_notify,
            on_request,
            editors: Mutex::default(),
            translation: Mutex::default(),
            published: Mutex::default(),
        });
        let hook: ServerRequestHook = {
            let shared = Arc::downgrade(&shared);
            Arc::new(move |language, method, params| {
                shared.upgrade()?.server_request(language, method, params)
            })
        };
        shared.manager.lock().unwrap().set_server_request_hook(hook);
        {
            let shared = Arc::downgrade(&shared);
            let rx = bridge.into_receiver();
            std::thread::spawn(move || pump(shared, rx));
        }
        let lsp = Lsp {
            ws,
            shared,
            installed: Mutex::default(),
        };
        lsp.run_where_programs_run();
        lsp
    }

    /// The workspace's programs run elsewhere from now on
    /// ([`crate::services::authority::Authority::set_programs`]): the servers
    /// running stop, and those started from now on run there.
    pub fn programs_moved(&self) {
        // No server starts in between: `slots` is held.
        let mut slots = self.shared.slots.lock().unwrap();
        self.shared.manager.lock().unwrap().shutdown_all();
        self.run_where_programs_run();
        let old: Vec<Slot> = slots.drain().map(|(_, s)| s).collect();
        drop(slots);
        for slot in old {
            slot.stop();
        }
        *self.installed.lock().unwrap() = Arc::default();
    }

    fn run_where_programs_run(&self) {
        let programs = self.ws.authority.editor().programs();
        // Documents are named here by their canonical paths, as the
        // translation's root is (`host_root_named_as_files_are`).
        let translation = programs.path_translation.clone();
        let mut manager = self.shared.manager.lock().unwrap();
        manager.set_long_running_spawner(programs.long_running_spawner.clone());
        manager.set_path_translation(translation.clone());
        *self.shared.translation.lock().unwrap() = translation;
    }

    /// Whether each of `programs` is on the host, asked of the spawner
    /// that starts the servers (so a program is found on the `PATH` it will
    /// be started with).
    fn probe(&self, programs: Vec<String>) -> Vec<(String, bool)> {
        let spawner = self
            .ws
            .authority
            .editor()
            .programs()
            .long_running_spawner
            .clone();
        runtime().block_on(async {
            let found =
                futures_util::future::join_all(programs.iter().map(|p| spawner.command_exists(p)))
                    .await;
            programs.into_iter().zip(found).collect()
        })
    }

    /// The programs of `language`'s configured, enabled servers.
    fn programs(&self, language: &str) -> Vec<String> {
        let manager = self.shared.manager.lock().unwrap();
        manager
            .get_configs(language)
            .unwrap_or_default()
            .iter()
            .filter(|c| c.enabled && !c.command.is_empty())
            .map(|c| c.command.clone())
            .collect()
    }

    /// Every language with a configured, enabled server.
    fn configured(&self) -> Vec<String> {
        let mut languages: Vec<String> = {
            let manager = self.shared.manager.lock().unwrap();
            manager
                .configured_languages()
                .into_iter()
                .filter(|l| {
                    manager
                        .get_configs(l)
                        .is_some_and(|cs| cs.iter().any(|c| c.enabled && !c.command.is_empty()))
                })
                .collect()
        };
        languages.sort();
        languages
    }

    /// Whether `program` is on the host (see `installed`).
    fn installed(&self, program: &str) -> bool {
        let looked = self.installed.lock().unwrap().clone();
        let mut looked = looked.lock().unwrap();
        let known = looked.get_or_insert_with(|| {
            let mut programs: Vec<String> = self
                .configured()
                .iter()
                .flat_map(|l| self.programs(l))
                .collect();
            programs.sort();
            programs.dedup();
            self.probe(programs).into_iter().collect()
        });
        if let Some(found) = known.get(program) {
            return *found;
        }
        let found = self
            .probe(vec![program.to_string()])
            .first()
            .is_some_and(|(_, ok)| *ok);
        known.insert(program.to_string(), found);
        found
    }

    /// Flag `language`'s server's copy of the document at `uri` as diverged,
    /// as a change the client could not queue for it does.
    ///
    /// Keyed off the URI the way [`LspHandle::did_change`] keys it, so that a
    /// test sets the state the real drop sets rather than one that only
    /// matches it on the platform the test was written on.
    #[cfg(test)]
    pub fn mark_desynced(&self, language: &str, uri: &lsp_types::Uri) -> bool {
        let manager = self.shared.manager.lock().unwrap();
        match manager.get_handles(language).first() {
            Some(sh) => {
                sh.handle.mark_desynced(&PathBuf::from(uri.path().as_str()));
                true
            }
            None => false,
        }
    }

    /// Whether the host was probed for servers yet.
    #[cfg(test)]
    pub fn probed(&self) -> bool {
        self.installed.lock().unwrap().lock().unwrap().is_some()
    }

    /// The languages whose server is installed on the host.
    pub fn languages(&self) -> Vec<String> {
        self.configured()
            .into_iter()
            .filter(|l| self.available(l))
            .collect()
    }

    /// Whether `language`'s server is installed on the host.
    pub fn available(&self, language: &str) -> bool {
        self.programs(language).iter().any(|p| self.installed(p))
    }

    /// The server for `language`, starting it if it is installed (and set
    /// to start by itself: `auto_start`). One asked for before (running,
    /// stopped or failed) stays as it is; the host is looked at only to
    /// start one.
    pub fn server(&self, language: &str) -> Option<Arc<Server>> {
        self.server_at(language, None)
    }

    /// [`Self::server`], its workspace root found from the file at
    /// `file_path` (the server's `root_markers`) when it is started now.
    pub fn server_at(&self, language: &str, file_path: Option<&Path>) -> Option<Arc<Server>> {
        self.server_found(language, file_path, true)
    }

    /// [`Self::server_at`]; `probe`: started only when the host has its
    /// program (else the start is tried, and its failure recorded and
    /// logged, as the editor tries it).
    fn server_found(
        &self,
        language: &str,
        file_path: Option<&Path>,
        probe: bool,
    ) -> Option<Arc<Server>> {
        let known = self.shared.slots.lock().unwrap().get(language).cloned();
        // By the trust of the file's own project, not the workspace's.
        let trusted =
            self.shared
                .manager
                .lock()
                .unwrap()
                .trusts(language, file_path, known.is_some());
        if !trusted {
            return None;
        }
        match known {
            Some(slot) => slot.running(),
            None if !probe || self.available(language) => {
                let mut slots = self.shared.slots.lock().unwrap();
                if let Some(slot) = slots.get(language) {
                    return slot.running(); // started meanwhile
                }
                let mut manager = self.shared.manager.lock().unwrap();
                let slot = match manager.try_spawn(language, file_path) {
                    LspSpawnResult::Spawned => self.bound(&manager, language),
                    LspSpawnResult::Failed => {
                        Slot::Failed(format!("the {language} language server did not start"))
                    }
                    // Not to be started by itself (or not here): asked
                    // again next time.
                    LspSpawnResult::NotAutoStart
                    | LspSpawnResult::NotConfigured
                    | LspSpawnResult::Disabled => return None,
                };
                let running = slot.running();
                slots.insert(language.to_string(), slot);
                running
            }
            None => None,
        }
    }

    /// `language`'s running server, unless the file at `file_path` is kept
    /// from it (see `LspManager::refuses`).
    pub fn running_for(&self, language: &str, file_path: Option<&Path>) -> Option<Arc<Server>> {
        let server = self.running(language)?;
        let refused = self
            .shared
            .manager
            .lock()
            .unwrap()
            .refuses(language, file_path);
        (!refused).then_some(server)
    }

    /// `language`'s servers started as the user asked (the editor's Start
    /// LSP): every configured one, even one disabled or not to start by
    /// itself, as the client starts them on a manual start.
    fn start_manually(&self, language: &str, file_path: Option<&Path>) -> Option<Arc<Server>> {
        let mut slots = self.shared.slots.lock().unwrap();
        if let Some(running) = slots.get(language).and_then(Slot::running) {
            return Some(running);
        }
        let mut manager = self.shared.manager.lock().unwrap();
        manager.allow_language(language);
        let slot = match manager.force_spawn(language, file_path) {
            Some(_) => self.bound(&manager, language),
            None => Slot::Failed(format!("the {language} language server did not start")),
        };
        let running = slot.running();
        slots.insert(language.to_string(), slot);
        running
    }

    /// `language`'s servers are configured as `configs` from now on (an
    /// attached editor's configuration changed).
    pub fn configure(&self, language: &str, configs: Vec<LspServerConfig>) {
        self.shared
            .manager
            .lock()
            .unwrap()
            .set_language_configs(language.to_string(), configs);
        // Its probe of the programs on the host is taken again.
        *self.installed.lock().unwrap() = Arc::default();
    }

    /// `language`'s server `server_name` crashed: the client's own crash
    /// handling (restart with backoff, or give up); its slot is let go, to
    /// bind the restarted one when next asked for.
    pub fn crashed(&self, language: &str, server_name: &str) -> String {
        let message = self
            .shared
            .manager
            .lock()
            .unwrap()
            .handle_server_crash(language, server_name);
        self.shared.slots.lock().unwrap().remove(language);
        message
    }

    /// The restarts due, started (the client's backoff); their slots are
    /// let go, to bind the new servers when next asked for.
    pub fn process_pending_restarts(&self) -> Vec<(String, bool, String)> {
        let done = self
            .shared
            .manager
            .lock()
            .unwrap()
            .process_pending_restarts();
        let mut slots = self.shared.slots.lock().unwrap();
        for (language, _, _) in &done {
            slots.remove(language);
        }
        done
    }

    /// An editor in this process uses these servers: what their client
    /// reports for it goes to `bridge` (see `Shared::route`).
    pub fn attach_editor(&self, bridge: AsyncBridge) {
        self.shared.editors.lock().unwrap().push(bridge);
    }

    /// `language`'s servers, as an attached editor's manager takes them
    /// (`SharedServers::servers_for`): started here if they are not yet
    /// (`manual`: whatever their auto-start).
    pub fn handles_for(
        &self,
        language: &str,
        file_path: Option<&Path>,
        manual: bool,
    ) -> Vec<ServerHandle> {
        let started = if manual {
            self.start_manually(language, file_path)
        } else {
            self.server_found(language, file_path, false)
        };
        if started.is_none() {
            return Vec::new();
        }
        self.shared
            .manager
            .lock()
            .unwrap()
            .get_handles(language)
            .into_iter()
            .cloned()
            .collect()
    }

    /// `language`'s server the client just started (or has), as a slot.
    fn bound(&self, manager: &LspManager, language: &str) -> Slot {
        match manager
            .get_handles(language)
            .into_iter()
            .find(|sh| !sh.handle.scope().is_universal())
        {
            Some(sh) => Slot::Running(Server::of(language, sh, &self.shared, &self.ws.root)),
            None => Slot::Failed(format!("the {language} language server did not start")),
        }
    }

    /// Start `language`'s server as `cmd` (unless one was asked for
    /// meanwhile): the new one, or `None` when it did not start (its status
    /// says why).
    pub fn start(&self, language: &str, cmd: &[String]) -> Option<Arc<Server>> {
        let mut slots = self.shared.slots.lock().unwrap();
        if let Some(slot) = slots.get(language) {
            return slot.running();
        }
        let (program, args) = cmd.split_first()?;
        let mut manager = self.shared.manager.lock().unwrap();
        manager.set_language_config(
            language.to_string(),
            LspServerConfig {
                command: program.clone(),
                args: Some(args.to_vec()),
                enabled: true,
                auto_start: true,
                ..LspServerConfig::default()
            },
        );
        let slot = if manager.force_spawn(language, None).is_some() {
            self.bound(&manager, language)
        } else {
            Slot::Failed(format!("{}: did not start", cmd.join(" ")))
        };
        let running = slot.running();
        slots.insert(language.to_string(), slot);
        running
    }

    /// Stop `language`'s server; it stays stopped (no file of the
    /// language starts it) until [`Self::restart`].
    pub fn stop(&self, language: &str) {
        let old = {
            let mut slots = self.shared.slots.lock().unwrap();
            self.shared
                .manager
                .lock()
                .unwrap()
                .shutdown_server(language);
            slots.insert(language.to_string(), Slot::Stopped)
        };
        if let Some(old) = old {
            old.stop();
        }
    }

    /// Start `language`'s server again (stopping the one running): the
    /// new one, or `None` when it is not installed or did not start (its
    /// status then says why). The user asked for it: it starts even when
    /// not set to start by itself.
    pub fn restart(&self, language: &str, file_path: Option<&Path>) -> Option<Arc<Server>> {
        if !self.available(language) {
            return None;
        }
        let mut slots = self.shared.slots.lock().unwrap();
        if let Some(old) = slots.remove(language) {
            old.stop();
        }
        let mut manager = self.shared.manager.lock().unwrap();
        let (started, why) = manager.manual_restart(language, file_path);
        let slot = if started {
            self.bound(&manager, language)
        } else {
            Slot::Failed(why)
        };
        let running = slot.running();
        slots.insert(language.to_string(), slot);
        running
    }

    /// Stop every server.
    pub fn stop_all(&self) {
        let old: Vec<Slot> = {
            let mut slots = self.shared.slots.lock().unwrap();
            self.shared.manager.lock().unwrap().shutdown_all();
            slots.drain().map(|(_, s)| s).collect()
        };
        for slot in old {
            slot.stop();
        }
    }

    /// Every running server.
    pub fn all_running(&self) -> Vec<Arc<Server>> {
        self.shared
            .slots
            .lock()
            .unwrap()
            .values()
            .filter_map(Slot::running)
            .collect()
    }

    /// The server for `language` only if it is already running.
    pub fn running(&self, language: &str) -> Option<Arc<Server>> {
        self.shared.running(language)
    }

    /// Each language's server asked for so far: running, stopped or failed.
    pub fn status(&self) -> Value {
        let m = self.shared.slots.lock().unwrap();
        json!(m
            .iter()
            .map(|(k, v)| (k.clone(), v.state()))
            .collect::<serde_json::Map<_, _>>())
    }

    /// Every file's diagnostics the servers reported, open or not, by its
    /// URI (the host's), each in the servers' terms (lines and UTF-16
    /// columns): `{uri: [diagnostic]}`.
    pub fn published(&self) -> Value {
        let published = self.shared.published.lock().unwrap();
        json!(published
            .iter()
            .map(|(uri, by)| (
                uri.clone(),
                json!(by.values().flatten().collect::<Vec<_>>())
            ))
            .collect::<serde_json::Map<_, _>>())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn what_a_server_offers_is_read_from_its_capabilities() {
        let caps = json!({
            "hoverProvider": true,
            "definitionProvider": {"workDoneProgress": false},
            "referencesProvider": false,
            "completionProvider": {"resolveProvider": true},
            "codeActionProvider": true,
            "renameProvider": {"prepareProvider": false},
        });
        let mut c = Capabilities {
            initial: Some(caps),
            ..Capabilities::default()
        };
        assert_eq!(
            c.offers(),
            [
                "textDocument/hover",
                "textDocument/completion",
                "completionItem/resolve",
                "textDocument/definition",
                "textDocument/codeAction",
                "textDocument/rename",
            ]
        );
        // Registered later, with its own options; unregistered by id.
        c.register(&json!({"registrations": [
            {"id": "a", "method": "textDocument/rename", "registerOptions": {"prepareProvider": true}},
            {"id": "b", "method": "textDocument/diagnostic", "registerOptions": {}},
        ]}));
        let now = c.offers();
        assert!(
            now.contains(&"textDocument/prepareRename") && now.contains(&"textDocument/diagnostic")
        );
        c.unregister(
            &json!({"unregisterations": [{"id": "b", "method": "textDocument/diagnostic"}]}),
        );
        assert!(!c.offers().contains(&"textDocument/diagnostic"));
    }

    /// A wait for room on a server that is gone returns at once. The
    /// deadline is a day off, so waiting on a closed queue hangs this test
    /// until nextest times it out (#4043).
    #[test]
    fn a_wait_for_room_ends_when_the_server_is_gone() {
        let never = || Instant::now() + Duration::from_secs(24 * 60 * 60);
        wait_for_room_until(never(), || false, || Some(QueueRoom::Closed));
        wait_for_room_until(never(), || false, || None);
        wait_for_room_until(never(), || true, || Some(QueueRoom::Full));
        let mut reads = [QueueRoom::Full, QueueRoom::HasRoom].into_iter();
        wait_for_room_until(never(), || false, || reads.next());
    }

    #[test]
    fn watchers_see_what_their_globs_and_kinds_say() {
        let mut c = Capabilities {
            root: PathBuf::from("/ws"),
            ..Capabilities::default()
        };
        c.register(&json!({"registrations": [{"id": "w", "method": "workspace/didChangeWatchedFiles", "registerOptions": {"watchers": [
            {"globPattern": "**/*.{py,pyi}"},
            {"globPattern": "setup.cfg", "kind": 2},
            {"globPattern": {"baseUri": "file:///ws/conf", "pattern": "*.toml"}, "kind": 4},
        ]}}]}));
        let sees = |c: &Capabilities, p: &str, ch| c.watches(Path::new(p), ch);
        assert!(sees(&c, "/ws/a/b.py", FileChange::Created));
        assert!(sees(&c, "/ws/b.pyi", FileChange::Deleted));
        assert!(!sees(&c, "/ws/b.rs", FileChange::Changed));
        assert!(sees(&c, "/ws/setup.cfg", FileChange::Changed));
        assert!(!sees(&c, "/ws/setup.cfg", FileChange::Created));
        assert!(!sees(&c, "/ws/sub/setup.cfg", FileChange::Changed));
        assert!(sees(&c, "/ws/conf/a.toml", FileChange::Deleted));
        assert!(!sees(&c, "/ws/conf/a.toml", FileChange::Created));
        assert!(!sees(&c, "/ws/conf/x/a.toml", FileChange::Deleted));
        c.unregister(&json!({"unregisterations": [{"id": "w", "method": "workspace/didChangeWatchedFiles"}]}));
        assert!(!sees(&c, "/ws/a/b.py", FileChange::Created));
    }
}
