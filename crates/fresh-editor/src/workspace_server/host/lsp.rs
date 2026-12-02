//! One language-server connection per language, shared by every client.
//!
//! A language server expects exactly one client keeping its documents in
//! sync, so the server owns that connection and drives the sync from its own
//! edit log: `didOpen` when a document of the language opens, an incremental
//! `didChange` for every primitive the log sequences. Requests from clients
//! (hover, definition, completion) are routed in and their replies routed
//! back to whoever asked. Diagnostics are broadcast as plain data tagged with
//! the document version they describe; each client anchors them in its own
//! marker trees. The server keeps no annotations itself. What a language
//! server asks of the workspace (`workspace/applyEdit`) is answered by the
//! workspace's handler.

use crate::workspace_server::host::authority::runtime;
use crate::workspace_server::host::workspace::Workspace;
use anyhow::{anyhow, Result};
use fresh_core::file_uri::{file_uri_to_path, path_to_file_uri};
use serde_json::{json, Value};
use std::collections::{HashMap, HashSet};
use std::io::{BufRead, BufReader, Read, Write};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, AtomicI64, Ordering};
use std::sync::mpsc::{channel, Receiver, Sender};
use std::sync::{Arc, Mutex, OnceLock};
use std::time::Duration;
use tokio::sync::oneshot;

/// Called with every notification a server sends (`method`, `params`).
pub type OnNotify = Arc<dyn Fn(&str, ServerEvent) + Send + Sync>;

/// Called with every request a server makes of the workspace (`language`,
/// `method`, `params`); returns the result it is answered with. Runs on the
/// thread reading the server, so the server's next messages wait for it.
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
}

/// The command for a language's server.
pub fn command_for(language: &str) -> Option<Vec<String>> {
    let cmd: &[&str] = match language {
        "python" => &["pyright-langserver", "--stdio"],
        "rust" => &["rust-analyzer"],
        "typescript" | "javascript" => &["typescript-language-server", "--stdio"],
        "c" | "cpp" => &["clangd"],
        "go" => &["gopls"],
        _ => return None,
    };
    Some(cmd.iter().map(|s| s.to_string()).collect())
}

pub struct Server {
    pub language: String,
    queue: Sender<Value>,
    pending: Arc<Mutex<HashMap<i64, Sender<Value>>>>,
    /// Its output ended (it exited, or its link went): nothing it was
    /// asked will be answered.
    ended: Arc<AtomicBool>,
    capabilities: Arc<Mutex<Capabilities>>,
    next_id: AtomicI64,
    /// Kills the process (the server here, or the `ssh`/`docker` client
    /// reaching it); dropped, it kills it too.
    kill: Mutex<Option<oneshot::Sender<()>>>,
    /// How its process exited, once it did.
    exit: Arc<Mutex<Option<String>>>,
}

/// A stream of a process the editor's spawner started (an async one), read
/// or written from a thread of this server.
struct Blocking<T>(T);

impl<T: tokio::io::AsyncRead + Unpin> Read for Blocking<T> {
    fn read(&mut self, buf: &mut [u8]) -> std::io::Result<usize> {
        runtime().block_on(tokio::io::AsyncReadExt::read(&mut self.0, buf))
    }
}

impl<T: tokio::io::AsyncWrite + Unpin> Write for Blocking<T> {
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        runtime().block_on(tokio::io::AsyncWriteExt::write(&mut self.0, buf))
    }
    fn flush(&mut self) -> std::io::Result<()> {
        runtime().block_on(tokio::io::AsyncWriteExt::flush(&mut self.0))
    }
}

fn write_msg(w: &mut impl Write, msg: &Value) -> std::io::Result<()> {
    let body = msg.to_string();
    write!(w, "Content-Length: {}\r\n\r\n{}", body.len(), body)?;
    w.flush()
}

fn read_msg(r: &mut BufReader<impl Read>) -> Option<Value> {
    let mut len = 0usize;
    loop {
        let mut line = String::new();
        if r.read_line(&mut line).ok()? == 0 {
            return None;
        }
        let line = line.trim_end();
        if line.is_empty() {
            break;
        }
        if let Some(v) = line.strip_prefix("Content-Length:") {
            len = v.trim().parse().ok()?;
        }
    }
    let mut body = vec![0u8; len];
    r.read_exact(&mut body).ok()?;
    serde_json::from_slice(&body).ok()
}

impl Server {
    fn start(
        language: &str,
        cmd: &[String],
        ws: &Workspace,
        on_notify: OnNotify,
        on_request: OnRequest,
    ) -> Result<Arc<Self>> {
        let mut child = ws
            .authority
            .spawn_stdio(&cmd[0], &cmd[1..], Vec::new(), &ws.root)?;
        let mut stdin = Blocking(child.take_stdin().ok_or_else(|| anyhow!("no stdin"))?);
        let stdout = Blocking(child.take_stdout().ok_or_else(|| anyhow!("no stdout"))?);
        if let Some(mut stderr) = child.take_stderr() {
            // Read and dropped, so a full pipe never stalls the server.
            runtime().spawn(async move {
                let _ = tokio::io::copy(&mut stderr, &mut tokio::io::sink()).await;
            });
        }
        let (kill, killed) = oneshot::channel::<()>();
        let exit: Arc<Mutex<Option<String>>> = Arc::default();
        {
            let exit = exit.clone();
            runtime().spawn(async move {
                let stop = tokio::select! {
                    status = child.wait() => {
                        *exit.lock().unwrap() = Some(match status {
                            Ok(s) => s.to_string(),
                            Err(e) => e.to_string(),
                        });
                        false
                    }
                    _ = killed => true,
                };
                if stop {
                    let _ = child.kill().await;
                }
            });
        }
        let (queue, rx): (Sender<Value>, Receiver<Value>) = channel();
        let pending: Arc<Mutex<HashMap<i64, Sender<Value>>>> = Arc::default();
        let ended = Arc::new(AtomicBool::new(false));
        let capabilities = Arc::new(Mutex::new(Capabilities {
            root: ws.root.clone(),
            ..Capabilities::default()
        }));
        let server = Arc::new(Server {
            language: language.to_string(),
            queue,
            pending: pending.clone(),
            ended: ended.clone(),
            capabilities: capabilities.clone(),
            next_id: AtomicI64::new(1),
            kill: Mutex::new(Some(kill)),
            exit,
        });

        let on_offers = on_notify.clone();
        // Replies to the server's own requests go out through the writer
        // thread too, so all writes are ordered.
        let replies = server.queue.clone();
        let lang = language.to_string();
        let pending_r = pending.clone();
        let caps_r = capabilities.clone();
        std::thread::spawn(move || {
            let mut r = BufReader::new(stdout);
            while let Some(msg) = read_msg(&mut r) {
                let method = msg.get("method").and_then(Value::as_str);
                match (method, msg.get("id")) {
                    (None, Some(id)) => {
                        if let Some(tx) = id
                            .as_i64()
                            .and_then(|i| pending_r.lock().unwrap().remove(&i))
                        {
                            let _ = tx.send(msg);
                        }
                    }
                    (Some(m), Some(id)) => {
                        // A request from the server: its settings are the
                        // defaults, what it registers is kept here (and
                        // every client learns what it offers now); the
                        // rest is the workspace's to answer.
                        let params = &msg["params"];
                        let registers = matches!(
                            m,
                            "client/registerCapability" | "client/unregisterCapability"
                        );
                        let result = match m {
                            "workspace/configuration" => {
                                let n = params["items"].as_array().map(|a| a.len()).unwrap_or(0);
                                Value::Array(vec![Value::Null; n])
                            }
                            "client/registerCapability" => {
                                caps_r.lock().unwrap().register(params);
                                Value::Null
                            }
                            "client/unregisterCapability" => {
                                caps_r.lock().unwrap().unregister(params);
                                Value::Null
                            }
                            _ => on_request(&lang, m, params),
                        };
                        let _ = replies.send(json!({"jsonrpc": "2.0", "id": id, "result": result}));
                        if registers {
                            on_notify(&lang, ServerEvent::Offers);
                        }
                    }
                    (Some(m), None) => {
                        on_notify(&lang, ServerEvent::Notification(m, &msg["params"]))
                    }
                    _ => {}
                }
            }
            // Its output ended: what it was asked fails now (the waits'
            // senders dropped), not when each times out.
            ended.store(true, Ordering::SeqCst);
            pending_r.lock().unwrap().clear();
            on_notify(&lang, ServerEvent::Ended);
        });

        // The writer: initialize first, then everything queued, in order.
        let root_uri = path_to_file_uri(&ws.root);
        let pending_w = pending;
        let lang = language.to_string();
        std::thread::spawn(move || {
            let (tx, init_rx) = channel();
            pending_w.lock().unwrap().insert(0, tx);
            let init = json!({
                "jsonrpc": "2.0", "id": 0, "method": "initialize",
                "params": {
                    // The server runs on the workspace's host, where this
                    // process's id means nothing; it exits when its stdin
                    // closes.
                    "processId": null,
                    "rootUri": root_uri,
                    "workspaceFolders": root_uri.as_ref().map(|uri| json!([{"uri": uri, "name": "workspace"}])),
                    "capabilities": {
                        "textDocument": {
                            "synchronization": {"didSave": true},
                            "publishDiagnostics": {"versionSupport": true},
                            "hover": {"contentFormat": ["markdown", "plaintext"]},
                            "completion": {"completionItem": {
                                "snippetSupport": false,
                                "documentationFormat": ["markdown", "plaintext"],
                                // Filled in when an item is selected or
                                // accepted (`completionItem/resolve`).
                                "resolveSupport": {"properties": ["documentation", "additionalTextEdits"]},
                            }},
                            "definition": {"linkSupport": true},
                            "declaration": {"linkSupport": true},
                            "typeDefinition": {"linkSupport": true},
                            "implementation": {"linkSupport": true},
                            "formatting": {},
                            "rangeFormatting": {},
                            "documentHighlight": {},
                            "inlayHint": {},
                            "codeLens": {},
                            // Asked for the whole document, drawn over the
                            // grammar's colours.
                            "semanticTokens": {
                                "dynamicRegistration": true,
                                "requests": {"full": true},
                                "tokenTypes": [
                                    "namespace", "type", "class", "enum", "interface", "struct",
                                    "typeParameter", "parameter", "variable", "property", "enumMember",
                                    "event", "function", "method", "macro", "keyword", "modifier",
                                    "comment", "string", "number", "regexp", "operator", "decorator",
                                ],
                                "tokenModifiers": [
                                    "declaration", "definition", "readonly", "static", "deprecated",
                                    "abstract", "async", "modification", "documentation", "defaultLibrary",
                                ],
                                "formats": ["relative"],
                                "overlappingTokenSupport": false,
                                "multilineTokenSupport": false,
                            },
                            // Pulled for each open document after it
                            // opens and after its edits rest.
                            "diagnostic": {"dynamicRegistration": true, "relatedDocumentSupport": true},
                            "rename": {"prepareSupport": true},
                            "codeAction": {
                                "codeActionLiteralSupport": {"codeActionKind": {"valueSet": [
                                    "", "quickfix", "refactor", "refactor.extract", "refactor.inline",
                                    "refactor.rewrite", "source", "source.organizeImports",
                                ]}},
                                "dataSupport": true,
                                // Filled in when it is applied.
                                "resolveSupport": {"properties": ["edit"]},
                            },
                        },
                        "workspace": {
                            // Told of the changes the workspace makes to
                            // files, and those it sees on disk to open ones.
                            "didChangeWatchedFiles": {"dynamicRegistration": true, "relativePatternSupport": true},
                            "configuration": true,
                            "workspaceFolders": true,
                            "applyEdit": true,
                            "workspaceEdit": {"documentChanges": true, "failureHandling": "transactional"},
                            "inlayHint": {"refreshSupport": true},
                            "codeLens": {"refreshSupport": true},
                            "semanticTokens": {"refreshSupport": true},
                            "diagnostics": {"refreshSupport": true},
                        },
                    },
                },
            });
            if write_msg(&mut stdin, &init).is_err() {
                return;
            }
            let Ok(init) = init_rx.recv_timeout(Duration::from_secs(60)) else {
                return;
            };
            capabilities.lock().unwrap().initial = Some(init["result"]["capabilities"].clone());
            on_offers(&lang, ServerEvent::Offers);
            let _ = write_msg(
                &mut stdin,
                &json!({"jsonrpc": "2.0", "method": "initialized", "params": {}}),
            );
            while let Ok(msg) = rx.recv() {
                if write_msg(&mut stdin, &msg).is_err() {
                    break;
                }
            }
        });
        Ok(server)
    }

    pub fn notify(&self, method: &str, params: Value) {
        let _ = self
            .queue
            .send(json!({"jsonrpc": "2.0", "method": method, "params": params}));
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

    /// Whether it ended (see `ended`).
    pub fn has_ended(&self) -> bool {
        self.ended.load(Ordering::SeqCst)
    }

    /// Why it ended, as its process says.
    fn ending(&self) -> String {
        match self.exit.lock().unwrap().as_deref() {
            Some(status) => format!("the {} language server exited ({status})", self.language),
            None => format!("the {} language server stopped answering", self.language),
        }
    }

    /// Send a request and wait for its reply (failing at once once it
    /// ended).
    pub fn request(&self, method: &str, params: Value, timeout: Duration) -> Result<Value> {
        if self.has_ended() {
            fail!(LanguageServer, "{method}: {}", self.ending());
        }
        let id = self.next_id.fetch_add(1, Ordering::SeqCst);
        let (tx, rx) = channel();
        self.pending.lock().unwrap().insert(id, tx);
        let _ = self
            .queue
            .send(json!({"jsonrpc": "2.0", "id": id, "method": method, "params": params}));
        let reply = rx.recv_timeout(timeout).map_err(|_| {
            self.pending.lock().unwrap().remove(&id);
            crate::workspace_server::host::error::err(
                crate::workspace_server::host::error::Code::LanguageServer,
                format!("{method}: no reply from {} server", self.language),
            )
        })?;
        if let Some(e) = reply.get("error") {
            fail!(LanguageServer, "{method}: {e}");
        }
        Ok(reply["result"].clone())
    }
}

impl Drop for Server {
    fn drop(&mut self) {
        if let Some(kill) = self.kill.lock().unwrap().take() {
            let _ = kill.send(());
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
}

/// The servers, one per language, started on first use, on the
/// workspace's host.
pub struct Lsp {
    ws: Arc<Workspace>,
    servers: Mutex<HashMap<String, Slot>>,
    /// The programs of [`LANGUAGES`]' servers found on the host: probed once,
    /// with one command, the first time it is asked.
    installed: OnceLock<HashSet<String>>,
    on_notify: OnNotify,
    on_request: OnRequest,
    /// Off: no server is started, and none is offered.
    enabled: bool,
}

/// The languages a server is configured for, in the order reported.
pub const LANGUAGES: &[&str] = &[
    "python",
    "rust",
    "javascript",
    "typescript",
    "c",
    "cpp",
    "go",
];

impl Lsp {
    pub fn new(
        ws: Arc<Workspace>,
        on_notify: OnNotify,
        on_request: OnRequest,
        enabled: bool,
    ) -> Self {
        Lsp {
            ws,
            servers: Mutex::default(),
            installed: OnceLock::new(),
            on_notify,
            on_request,
            enabled,
        }
    }

    fn installed(&self) -> &HashSet<String> {
        self.installed.get_or_init(|| {
            let mut programs: Vec<String> = LANGUAGES
                .iter()
                .filter_map(|l| command_for(l).map(|c| c[0].clone()))
                .collect();
            programs.sort();
            programs.dedup();
            // Asked of the spawner that starts the servers, so a program is
            // found on the `PATH` it will be started with.
            let spawner = self.ws.authority.editor().long_running_spawner.clone();
            runtime().block_on(async {
                let found = futures_util::future::join_all(
                    programs.iter().map(|p| spawner.command_exists(p)),
                )
                .await;
                programs
                    .into_iter()
                    .zip(found)
                    .filter_map(|(p, ok)| ok.then_some(p))
                    .collect()
            })
        })
    }

    /// Whether the host was probed for servers yet.
    #[cfg(test)]
    pub fn probed(&self) -> bool {
        self.installed.get().is_some()
    }

    /// The languages whose server is installed on the host.
    pub fn languages(&self) -> Vec<&'static str> {
        LANGUAGES
            .iter()
            .copied()
            .filter(|l| self.available(l))
            .collect()
    }

    /// Whether `language`'s server is installed on the host.
    pub fn available(&self, language: &str) -> bool {
        self.enabled && command_for(language).is_some_and(|cmd| self.installed().contains(&cmd[0]))
    }

    /// The server for `language`, starting it if it is installed. One
    /// asked for before (running, stopped or failed) stays as it is; the
    /// host is looked at only to start one.
    pub fn server(&self, language: &str) -> Option<Arc<Server>> {
        let known = self.servers.lock().unwrap().get(language).cloned();
        match known {
            Some(slot) => slot.running(),
            None if self.available(language) => self.start(language, &command_for(language)?),
            None => None,
        }
    }

    /// Start `language`'s server as `cmd` (unless one was asked for
    /// meanwhile): the new one, or `None` when it did not start (its status
    /// says why).
    pub fn start(&self, language: &str, cmd: &[String]) -> Option<Arc<Server>> {
        let mut m = self.servers.lock().unwrap();
        m.entry(language.to_string())
            .or_insert_with(|| {
                match Server::start(
                    language,
                    cmd,
                    &self.ws,
                    self.on_notify.clone(),
                    self.on_request.clone(),
                ) {
                    Ok(s) => Slot::Running(s),
                    Err(e) => Slot::Failed(format!("{}: {e}", cmd.join(" "))),
                }
            })
            .running()
    }

    /// Stop `language`'s server; it stays stopped (no file of the
    /// language starts it) until [`Self::restart`].
    pub fn stop(&self, language: &str) {
        let old = self
            .servers
            .lock()
            .unwrap()
            .insert(language.to_string(), Slot::Stopped);
        // Stopped on the host as it is dropped, outside the lock.
        drop(old);
    }

    /// Start `language`'s server again (stopping the one running): the
    /// new one, or `None` when it is not installed or did not start (its
    /// status then says why).
    pub fn restart(&self, language: &str) -> Option<Arc<Server>> {
        let old = self.servers.lock().unwrap().remove(language);
        drop(old);
        self.server(language)
    }

    /// Stop every server (a server is stopped on the host when dropped).
    pub fn stop_all(&self) {
        let servers: Vec<_> = self.servers.lock().unwrap().drain().collect();
        drop(servers);
    }

    /// Every running server.
    pub fn all_running(&self) -> Vec<Arc<Server>> {
        self.servers
            .lock()
            .unwrap()
            .values()
            .filter_map(Slot::running)
            .collect()
    }

    /// The server for `language` only if it is already running.
    pub fn running(&self, language: &str) -> Option<Arc<Server>> {
        self.servers
            .lock()
            .unwrap()
            .get(language)
            .and_then(Slot::running)
    }

    /// Each language's server asked for so far: running, stopped or failed.
    pub fn status(&self) -> Value {
        let m = self.servers.lock().unwrap();
        json!(m
            .iter()
            .map(|(k, v)| (k.clone(), v.state()))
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
