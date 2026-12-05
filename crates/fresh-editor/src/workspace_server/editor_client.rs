//! The editor as a client of a workspace server (`fresh --workspace-server
//! ADDR`).
//!
//! A workspace server (`fresh --web`) holds the workspaces of one
//! machine: their files, the unsaved text of open documents, processes,
//! terminals and language servers. Browsers attach to it as thick clients;
//! so does the editor, keeping everything it does — buffers, undo, layout,
//! plugins — and reaching the workspace only through the server, the way an
//! SSH session reaches its host only through the remote agent.
//!
//! The server is an [`Authority`], built from parts the editor already has:
//!
//! - **Files and one-shot processes**: the editor's own remote agent, which
//!   the server starts on the workspace's host and pipes to us
//!   (`agent.open`). The agent channel runs over that pipe, so
//!   [`RemoteFileSystem`] and [`RemoteProcessSpawner`] work unchanged.
//! - **Language servers**: [`ServerLongRunningSpawner`], each server a
//!   process the workspace server pipes to us (`proc.pipe`), so the
//!   editor's own LSP client talks to it as to a local child.
//! - **Documents**: [`SharedDocs`]. A file buffer is a replica of the
//!   server's document of that file: its edits go to the server, the other
//!   clients' come back and are applied as edits (see
//!   `app/shared_docs.rs`), and saving is the server's.
//! - **Terminals**: [`ServerPty`], a PTY system whose terminals the server
//!   runs on its host (`term.*`): shared with every client of the
//!   workspace, and still running when the editor goes. The editor's own
//!   emulator draws them.
//!
//! What the server refuses because its workspace is restricted is retried
//! once the editor's own trust allows it: trusting here trusts the server's
//! workspace too.

use std::path::{Path, PathBuf};
use std::process::ExitStatus;
use std::sync::Arc;

use crate::workspace_server::host::authority::HostEnv;
use crate::workspace_server::host::orchestrator::Orchestrator;
use crate::workspace_server::host::workspace::Workspace;
use crate::workspace_server::protocol::client::{error_code, Client, Killer, Pipe};
use crate::workspace_server::protocol::msg::{self, Event, Route};
use anyhow::{anyhow, Context};
use tokio::io::AsyncBufReadExt;

use crate::services::authority::{Authority, CommandWrap, Connection, PtyHost, TerminalWrapper};
use crate::services::env_provider::EnvProvider;
use crate::services::remote::{
    shell_quote, AgentChannel, AgentResponse, ChildIn, ChildOut, ExternalChild, LongRunningSpawner,
    ProcessSpawner, RemoteFileSystem, RemoteProcessSpawner, SpawnError, StdioChild,
    DEFAULT_DATA_CHANNEL_CAPACITY,
};
use crate::services::runtime::LiveRuntime;
use crate::services::workspace_trust::{gate, TrustLevel, WorkspaceTrust};
use crate::types::ProcessLimits;

/// What keeps a workspace-server session alive: the client (its event
/// stream), the agent channel over its pipe (none in process), and the
/// runtime their tasks run on. Dropping it ends the session; the server then
/// closes what this client opened and stops its processes.
pub struct Keepalive {
    _client: Client,
    _channel: Arc<AgentChannel>,
    _runtime: LiveRuntime,
}

/// What a window served by this process's workspace server holds
/// ([`serve`]): its client of the server, and its workspace there, let go
/// (after the client) with the window's connection.
struct Served {
    _client: Client,
    _workspace: Adopted,
}

/// A window's workspace on the process's server, released when the window
/// lets its connection go.
struct Adopted {
    orch: std::sync::Weak<Orchestrator>,
    id: u64,
}

impl Drop for Adopted {
    fn drop(&mut self) {
        if let Some(orch) = self.orch.upgrade() {
            orch.release(self.id);
        }
    }
}

/// The workspace server of this process for the user whose registry is in
/// `data_dir`: the one every editor window is a client of (the session
/// daemon's, once it has said so with [`set_process_server`]; else one
/// started for the editor, on that registry). A process has one user, so
/// one server; tests with editors of several users in one process have one
/// each.
pub fn process_server(data_dir: &Path) -> Arc<Orchestrator> {
    let mut servers = PROCESS_SERVERS.lock().unwrap_or_else(|e| e.into_inner());
    servers
        .entry(data_dir.to_path_buf())
        .or_insert_with(|| {
            let registry = crate::workspace_server::host::registry::Registry::at(
                Arc::new(crate::model::filesystem::StdFileSystem),
                data_dir.to_path_buf(),
            );
            let orch = Orchestrator::new(Some(registry));
            if let Err(e) = orch.open_registry() {
                tracing::warn!("workspace server: the dock was not read: {e:#}");
            }
            Arc::new(orch)
        })
        .clone()
}

/// `orch`, on the registry in `data_dir`, is this process's workspace
/// server from now on: the windows the editor opens are its workspaces (a
/// browser of it sees them).
pub fn set_process_server(data_dir: &Path, orch: Arc<Orchestrator>) {
    PROCESS_SERVERS
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .insert(data_dir.to_path_buf(), orch);
}

static PROCESS_SERVERS: std::sync::Mutex<
    std::collections::BTreeMap<std::path::PathBuf, Arc<Orchestrator>>,
> = std::sync::Mutex::new(std::collections::BTreeMap::new());

/// A window's connection (any backend: this machine, SSH, a container) as
/// a client of this process's workspace server, in process: no port, no
/// requests, direct calls. The backend becomes the host of a workspace at
/// `root` ([`Orchestrator::adopt`]) — the one open there already, or the
/// window's in the registry (`stable_id`), else a new one configured as
/// `config` (none: as the editor loads it for the folder) — and the
/// window's files, processes, terminals, documents and language servers are
/// that workspace's, the same objects the server's other clients (browsers)
/// see. The window lets it go when the returned connection goes. A
/// connection that is already a client of the server is that client.
pub fn serve(
    connection: Arc<Connection>,
    data_dir: &Path,
    root: &Path,
    stable_id: Option<&str>,
    config: Option<&crate::config::Config>,
) -> Arc<Connection> {
    if connection.authority.shared_docs.is_some() {
        return connection;
    }
    let orch = process_server(data_dir);
    let name = if connection.authority.display_label.is_empty() {
        "local".to_string()
    } else {
        connection.authority.display_label.clone()
    };
    // The workspace's host reaches the backend through the window's own
    // objects, and keeps its connection (carrier, reconnect tasks) alive.
    let backend = connection.authority.share();
    let host = crate::workspace_server::host::authority::Authority::adopted(
        name,
        backend,
        Some(Box::new(connection)),
    );
    let session = orch.adopt(host, root.to_path_buf(), stable_id, config);
    let workspace = Adopted {
        orch: Arc::downgrade(&orch),
        id: session.id,
    };
    let client = Client::attach(orch, Some(session.id));
    let mut authority = session.ws.authority.editor().share();
    authority.terminal_wrapper.pty =
        Some(PtyHost(Arc::new(ServerPty::in_process(session.clone()))));
    authority.shared_docs = Some(SharedDocs::in_process(client.clone(), session));
    Arc::new(Connection {
        authority,
        keepalive: std::sync::Mutex::new(Some(Box::new(Served {
            _client: client,
            _workspace: workspace,
        }))),
    })
}

/// A process's exit status from its exit code; none (a signal ended it, or
/// the connection went) reads as killed.
fn status_of(code: Option<i32>) -> ExitStatus {
    #[cfg(unix)]
    {
        use std::os::unix::process::ExitStatusExt;
        match code {
            Some(c) => ExitStatus::from_raw((c & 0xff) << 8),
            None => ExitStatus::from_raw(9),
        }
    }
    #[cfg(windows)]
    {
        use std::os::windows::process::ExitStatusExt;
        ExitStatus::from_raw(code.unwrap_or(1) as u32)
    }
}

/// A process the workspace server runs and pipes to us.
struct PipeChild {
    exit: Option<tokio::sync::oneshot::Receiver<Option<i32>>>,
    status: Option<ExitStatus>,
    killer: Killer,
    runtime: LiveRuntime,
}

#[async_trait::async_trait]
impl ExternalChild for PipeChild {
    fn try_wait(&mut self) -> std::io::Result<Option<ExitStatus>> {
        if self.status.is_none() {
            if let Some(rx) = self.exit.as_mut() {
                match rx.try_recv() {
                    Ok(code) => self.status = Some(status_of(code)),
                    Err(tokio::sync::oneshot::error::TryRecvError::Closed) => {
                        self.status = Some(status_of(None))
                    }
                    Err(tokio::sync::oneshot::error::TryRecvError::Empty) => {}
                }
            }
        }
        Ok(self.status)
    }

    async fn wait(&mut self) -> std::io::Result<ExitStatus> {
        if let Some(s) = self.status {
            return Ok(s);
        }
        let code = match self.exit.take() {
            Some(rx) => rx.await.unwrap_or(None),
            None => None,
        };
        let s = status_of(code);
        self.status = Some(s);
        Ok(s)
    }

    async fn kill(&mut self) -> std::io::Result<()> {
        if self.try_wait()?.is_some() {
            return Ok(());
        }
        self.killer
            .kill()
            .await
            .map_err(|e| std::io::Error::other(e.to_string()))?;
        self.wait().await.map(|_| ())
    }

    fn start_kill(&mut self) {
        let killer = self.killer.clone();
        let _detached = self.runtime.spawn(async move {
            if let Err(e) = killer.kill().await {
                tracing::debug!("workspace server: could not stop a piped process: {e}");
            }
        });
    }
}

/// The parts of a pipe as a [`StdioChild`]. Its standard error is read and
/// dropped unless taken.
fn stdio_child(pipe: Pipe, runtime: &LiveRuntime) -> StdioChild {
    let killer = pipe.killer();
    let Pipe {
        stdin,
        stdout,
        stderr,
        exit,
        ..
    } = pipe;
    let child = PipeChild {
        exit: Some(exit),
        status: None,
        killer,
        runtime: runtime.clone(),
    };
    StdioChild::from_external(
        Box::new(child),
        Box::new(stdin) as ChildIn,
        Box::new(stdout) as ChildOut,
        Some(Box::new(stderr) as ChildOut),
    )
}

/// Language servers (and any long-lived stdio process) as processes the
/// workspace server pipes to us.
pub struct ServerLongRunningSpawner {
    client: Client,
    trust: Arc<WorkspaceTrust>,
    /// Asks whether a program is on the host: the agent's one-shot spawner.
    probe: Arc<dyn ProcessSpawner>,
    runtime: LiveRuntime,
}

#[async_trait::async_trait]
impl LongRunningSpawner for ServerLongRunningSpawner {
    async fn spawn_stdio(
        &self,
        command: &str,
        args: &[String],
        env: Vec<(String, String)>,
        cwd: Option<&Path>,
        _limits: Option<&ProcessLimits>,
    ) -> Result<StdioChild, SpawnError> {
        let cwd = cwd.map(|p| p.to_string_lossy().into_owned());
        gate(&self.trust, command, cwd.as_deref())?;
        let req = msg::ProcPipe {
            program: command.to_string(),
            args: args.to_vec(),
            cwd,
            env,
        };
        let pipe = match self.client.open_pipe(&req).await {
            // Our trust allowed it (`gate` above): the server's workspace
            // is trusted now too.
            Err(e) if error_code(&e) == Some("untrusted") => {
                self.client
                    .call(&msg::WorkspaceTrust {})
                    .await
                    .map_err(|e| SpawnError::Process(e.to_string()))?;
                self.client.open_pipe(&req).await
            }
            other => other,
        }
        .map_err(|e| SpawnError::Process(format!("{command}: {e}")))?;
        Ok(stdio_child(pipe, &self.runtime))
    }

    async fn command_exists(&self, command: &str) -> bool {
        let probe = format!("command -v {}", shell_quote(command));
        self.probe
            .spawn("sh".to_string(), vec!["-c".to_string(), probe], None)
            .await
            .is_ok_and(|r| r.exit_code == 0)
    }
}

// ---- documents -------------------------------------------------------------

/// A request to the server, in the one ordered queue.
struct Job {
    op: &'static str,
    args: serde_json::Value,
    reply: Option<tokio::sync::oneshot::Sender<anyhow::Result<serde_json::Value>>>,
    /// An edit of this document: a refusal is kept for its buffer
    /// ([`SharedDocs::take_refusal`]).
    edit_of: Option<u64>,
}

/// Why the server refused an edit, by document, until its buffer takes it.
type Refusals = Arc<std::sync::Mutex<std::collections::HashMap<u64, String>>>;

/// A document as the server has it now ([`SharedDocs::current`]).
pub enum Current {
    /// Its text.
    Text(msg::Text),
    /// A large document's unsaved changes to its file, at a version.
    Changes(u64, Vec<crate::services::recovery::RecoveryChunk>),
    /// A large document as its file is, at a version.
    File(u64),
}

/// The documents the editor holds on the workspace server. Every request
/// that changes one goes through one queue, in the order made, so an edit
/// always reaches the server before the save that follows it.
pub struct SharedDocs {
    /// This client: its id, and its events, routed per document.
    client: Client,
    link: Link,
    /// A look at the files is under way ([`Self::check_disk`]).
    checking: Arc<std::sync::atomic::AtomicBool>,
    refused: Refusals,
}

/// How the editor's requests reach the server.
enum Link {
    /// A server elsewhere: JSON requests, one queue in the order made, on
    /// the client's runtime.
    Remote {
        runtime: LiveRuntime,
        queue: tokio::sync::mpsc::UnboundedSender<Job>,
    },
    /// The server in this process: its workspace's session, called
    /// directly. The calls are made in order, on the editor's thread.
    InProcess { session: Arc<Workspace> },
}

/// A document just opened: what it is, its text when the server holds
/// unsaved edits (read it from there, not from disk) — for a large file,
/// whose text is not sent whole, its unsaved changes to the file instead —
/// and its events.
pub struct OpenedDoc {
    pub info: msg::DocInfo,
    pub text: Option<msg::Text>,
    pub changes: Option<(u64, Vec<crate::services::recovery::RecoveryChunk>)>,
    pub events: tokio::sync::mpsc::UnboundedReceiver<Event>,
}

/// Keep the refusal of an edit of `doc` for its buffer.
fn refuse(refused: &Refusals, doc: u64, e: &anyhow::Error) {
    tracing::warn!("workspace server: an edit of document {doc} was refused: {e}");
    refused
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .insert(doc, format!("{e:#}"));
}

/// How long the editor waits for the server to answer an open or a save.
const DOC_TIMEOUT: std::time::Duration = std::time::Duration::from_secs(30);

impl SharedDocs {
    fn new(client: Client, runtime: LiveRuntime) -> Arc<Self> {
        let (tx, mut rx) = tokio::sync::mpsc::unbounded_channel::<Job>();
        let c = client.clone();
        let refused = Refusals::default();
        let refusals = Arc::clone(&refused);
        let _queue = runtime.spawn(async move {
            while let Some(job) = rx.recv().await {
                let r = c.request(job.op, job.args).await;
                match job.reply {
                    // Whoever asked may have given up waiting.
                    Some(reply) => {
                        #[allow(clippy::let_underscore_must_use)]
                        let _ = reply.send(r);
                    }
                    None => match (r, job.edit_of) {
                        (Err(e), Some(doc)) => refuse(&refusals, doc, &e),
                        (Err(e), None) => tracing::warn!("workspace server: {}: {e}", job.op),
                        (Ok(_), _) => {}
                    },
                }
            }
        });
        Arc::new(SharedDocs {
            client,
            link: Link::Remote { runtime, queue: tx },
            checking: Arc::default(),
            refused,
        })
    }

    /// The documents of `session`, the server's in this process, held as
    /// `client` (its events come through it). The editor's file poll paces
    /// the server's look at their files from now on.
    fn in_process(client: Client, session: Arc<Workspace>) -> Arc<Self> {
        session.pace_disk();
        Arc::new(SharedDocs {
            client,
            link: Link::InProcess { session },
            checking: Arc::default(),
            refused: Refusals::default(),
        })
    }

    /// This client's id: the one the server names for its own edits.
    pub fn client_id(&self) -> u64 {
        self.client.id()
    }

    fn enqueue<R: msg::Request>(
        &self,
        req: &R,
        reply: Option<tokio::sync::oneshot::Sender<anyhow::Result<serde_json::Value>>>,
    ) -> anyhow::Result<()> {
        let Link::Remote { queue, .. } = &self.link else {
            return Err(anyhow!("{}: not a remote server", R::OP));
        };
        queue
            .send(Job {
                op: R::OP,
                args: serde_json::to_value(req)?,
                reply,
                edit_of: None,
            })
            .map_err(|_| anyhow!("the workspace server's connection is gone"))
    }

    /// Send `req` in order and wait for its reply (on the calling thread,
    /// which must not be one of the runtime's).
    fn call<R: msg::Request>(&self, req: &R) -> anyhow::Result<R::Reply> {
        let Link::Remote { runtime, .. } = &self.link else {
            return Err(anyhow!("{}: not a remote server", R::OP));
        };
        let (tx, rx) = tokio::sync::oneshot::channel();
        self.enqueue(req, Some(tx))?;
        let v = runtime
            .block_on(async { tokio::time::timeout(DOC_TIMEOUT, rx).await })
            .map_err(|_| anyhow!("{}: the workspace server did not answer", R::OP))?
            .map_err(|_| anyhow!("the workspace server's connection is gone"))??;
        Ok(serde_json::from_value(v)?)
    }

    /// Open (or join) the document of the file at `path`.
    pub fn open(&self, path: &Path) -> anyhow::Result<OpenedDoc> {
        if let Link::InProcess { session } = &self.link {
            let info = session.doc_open(self.client.id(), &path.to_string_lossy())?;
            let events = self.client.follow(Route::Doc(info.doc));
            let (text, changes) = match (info.modified, info.large) {
                (true, false) => (Some(session.doc_text(info.doc, 0, info.len)?), None),
                (true, true) => (None, Some(session.doc_unsaved_changes(info.doc)?)),
                (false, _) => (None, None),
            };
            return Ok(OpenedDoc {
                info,
                text,
                changes,
                events,
            });
        }
        let info = self.call(&msg::DocOpen {
            path: Some(path.to_string_lossy().into_owned()),
            untitled: None,
        })?;
        // Its events from the server's answer on: any that came before this
        // were kept for whoever follows it.
        let events = self.client.follow(Route::Doc(info.doc));
        if info.modified && info.large {
            self.close(info.doc, false);
            return Err(anyhow!(
                "{}: a large file's unsaved changes on a workspace server in another process \
                 cannot be joined",
                path.display()
            ));
        }
        let text = if info.modified {
            Some(self.call(&msg::DocText {
                doc: info.doc,
                start: 0,
                end: info.len,
            })?)
        } else {
            None
        };
        Ok(OpenedDoc {
            info,
            text,
            changes: None,
            events,
        })
    }

    /// Join untitled document `n`, which holds unsaved text no client shows
    /// ([`Self::unshown`]), with its text.
    pub fn join_untitled(&self, n: u64) -> anyhow::Result<OpenedDoc> {
        let info = match &self.link {
            Link::InProcess { session } => session.doc_join_untitled(self.client.id(), n)?,
            Link::Remote { .. } => self.call(&msg::DocOpen {
                path: None,
                untitled: Some(n),
            })?,
        };
        let events = self.client.follow(Route::Doc(info.doc));
        let text = match &self.link {
            Link::InProcess { session } => session.doc_text(info.doc, 0, info.len)?,
            Link::Remote { .. } => self.call(&msg::DocText {
                doc: info.doc,
                start: 0,
                end: info.len,
            })?,
        };
        Ok(OpenedDoc {
            info,
            text: Some(text),
            changes: None,
            events,
        })
    }

    /// The documents holding unsaved text no client shows: what the
    /// server brought back from recovery, or kept when the last client let
    /// them go.
    pub fn unshown(&self) -> anyhow::Result<Vec<msg::UnshownDoc>> {
        Ok(match &self.link {
            Link::InProcess { session } => session.unshown_docs(),
            Link::Remote { .. } => self.call(&msg::DocUnshown {})?.docs,
        })
    }

    /// Whether the server is in this process, so its recovery is written on
    /// the editor's clock ([`Self::write_recovery`]); one elsewhere keeps
    /// its own.
    pub fn is_in_process(&self) -> bool {
        matches!(self.link, Link::InProcess { .. })
    }

    /// The editor is about to write document `doc` to `path` itself (with
    /// sudo), `size` bytes: the document's recovery entry records the save
    /// first. Returns whether it did — never for a server in another
    /// process, whose store the editor's write can't be settled against.
    pub fn begin_external_save(&self, doc: u64, path: &Path, size: u64) -> bool {
        let Link::InProcess { session } = &self.link else {
            return false;
        };
        session
            .doc_begin_external_save(doc, path, size)
            .unwrap_or_else(|e| {
                tracing::warn!("workspace server: the save was not recorded: {e}");
                false
            })
    }

    /// The write [`Self::begin_external_save`] recorded (`journaled`)
    /// failed: the document's recovery entry is its unsaved text again.
    pub fn abandon_external_save(&self, doc: u64, journaled: bool) {
        if let Link::InProcess { session } = &self.link {
            if let Err(e) = session.doc_abandon_external_save(doc, journaled) {
                tracing::warn!("workspace server: the failed save was not cleared: {e}");
            }
        }
    }

    /// Write the documents' unsaved text to the recovery store now: the
    /// editor's recovery clock paces the server in its process.
    pub fn write_recovery(&self) {
        if let Link::InProcess { session } = &self.link {
            session.write_recovery_now();
        }
    }

    /// A new untitled document, followed: the one a buffer with no file
    /// becomes to be saved as one.
    pub fn create(&self) -> anyhow::Result<OpenedDoc> {
        let info = match &self.link {
            Link::InProcess { session } => session.doc_new(self.client.id()),
            Link::Remote { .. } => self.call(&msg::DocNew {})?,
        };
        let events = self.client.follow(Route::Doc(info.doc));
        Ok(OpenedDoc {
            info,
            text: None,
            changes: None,
            events,
        })
    }

    /// Send an edit made against version `base`; the server's `doc.ops`
    /// for it is the acknowledgement, and a refusal is kept for the buffer
    /// ([`Self::take_refusal`]).
    pub fn edit(&self, doc: u64, base: u64, ops: Vec<crate::model::ot::Prim>) {
        let sent = match &self.link {
            Link::InProcess { session } => session
                .doc_edit(self.client.id(), doc, base, ops)
                .map(|_| ()),
            Link::Remote { queue, .. } => serde_json::to_value(msg::DocEdit { doc, base, ops })
                .map_err(anyhow::Error::from)
                .and_then(|args| {
                    queue
                        .send(Job {
                            op: <msg::DocEdit as msg::Request>::OP,
                            args,
                            reply: None,
                            edit_of: Some(doc),
                        })
                        .map_err(|_| anyhow!("the workspace server's connection is gone"))
                }),
        };
        if let Err(e) = sent {
            refuse(&self.refused, doc, &e);
        }
    }

    /// Why the server refused an edit of `doc`, once: the buffer holds
    /// edits the document never will, and starts again from
    /// [`Self::current`].
    pub fn take_refusal(&self, doc: u64) -> Option<String> {
        self.refused
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .remove(&doc)
    }

    /// Document `doc` as the server has it now.
    pub fn current(&self, doc: u64) -> anyhow::Result<(msg::DocInfo, Current)> {
        let info = match &self.link {
            Link::InProcess { session } => session.doc_info(doc)?,
            Link::Remote { .. } => self.call(&msg::DocInfoGet { doc })?,
        };
        let current = match (&self.link, info.large, info.modified) {
            (Link::InProcess { session }, false, _) => {
                Current::Text(session.doc_text(doc, 0, info.len)?)
            }
            (Link::Remote { .. }, false, _) => Current::Text(self.call(&msg::DocText {
                doc,
                start: 0,
                end: info.len,
            })?),
            (Link::InProcess { session }, true, true) => {
                let (at, changes) = session.doc_unsaved_changes(doc)?;
                Current::Changes(at, changes)
            }
            (Link::Remote { .. }, true, true) => {
                return Err(anyhow!(
                    "a large file's unsaved changes on a workspace server in another process \
                     cannot be read"
                ))
            }
            (_, true, false) => Current::File(info.version),
        };
        Ok((info, current))
    }

    /// Have the server write the document to its file, after every edit
    /// sent before.
    pub fn save(&self, doc: u64) -> anyhow::Result<msg::DocInfo> {
        if let Link::InProcess { session } = &self.link {
            // The editor asked whether the file changed first
            // (`changed_on_disk`), and the user decided.
            return session.doc_save(doc, true);
        }
        self.call(&msg::DocSave { doc, force: true })
    }

    /// Have the server write the document to the file at `path`, which it
    /// is the document of from then on (every client's), after every edit
    /// sent before. The user agreed to overwrite a file there.
    pub fn save_as(&self, doc: u64, path: &Path) -> anyhow::Result<msg::DocInfo> {
        match &self.link {
            Link::InProcess { session } => session.doc_save_as(doc, path, true),
            Link::Remote { .. } => self.call(&msg::DocSaveAs {
                doc,
                path: path.to_string_lossy().into_owned(),
                overwrite: true,
            }),
        }
    }

    /// Have the server read the document's file again in `encoding` (its
    /// display name): its text replaces every client's, as edits.
    pub fn reload_in(&self, doc: u64, encoding: &str) -> anyhow::Result<()> {
        match &self.link {
            Link::InProcess { session } => session.doc_reload(doc, Some(encoding)).map(|_| ()),
            Link::Remote { .. } => self
                .call(&msg::DocReload {
                    doc,
                    encoding: Some(encoding.to_string()),
                })
                .map(|_| ()),
        }
    }

    /// Have the server read the document's file again: its text replaces
    /// every client's, as edits.
    pub fn reload(&self, doc: u64) {
        if let Link::InProcess { session } = &self.link {
            if let Err(e) = session.doc_reload(doc, None) {
                tracing::warn!("workspace server: a reload failed: {e}");
            }
            return;
        }
        if let Err(e) = self.enqueue(
            &msg::DocReload {
                doc,
                encoding: None,
            },
            None,
        ) {
            tracing::warn!("workspace server: a reload was not sent: {e}");
        }
    }

    /// Whether a change of its file on disk replaces the document's text
    /// while it has no unsaved edits (the buffer's auto-revert).
    pub fn set_auto_revert(&self, doc: u64, on: bool) {
        let r = match &self.link {
            Link::InProcess { session } => session.doc_set_auto_revert(doc, on),
            Link::Remote { .. } => self.enqueue(&msg::DocSetAutoRevert { doc, on }, None),
        };
        if let Err(e) = r {
            tracing::debug!("workspace server: auto-revert not set: {e}");
        }
    }

    /// The file's mtime when it changed on disk since the document was
    /// loaded or last saved.
    pub fn changed_on_disk(&self, doc: u64) -> Option<std::time::SystemTime> {
        match &self.link {
            Link::InProcess { session } => session.doc_changed_on_disk(doc).ok().flatten(),
            Link::Remote { .. } => self
                .call(&msg::DocChangedOnDisk { doc })
                .ok()
                .and_then(|c| c.mtime_ms)
                .map(|ms| std::time::UNIX_EPOCH + std::time::Duration::from_millis(ms)),
        }
    }

    /// The buffer's format, which the next save writes the document in.
    pub fn adopt_format(
        &self,
        doc: u64,
        encoding: crate::model::buffer::Encoding,
        line_ending: crate::model::buffer::LineEnding,
    ) -> anyhow::Result<()> {
        match &self.link {
            Link::InProcess { session } => session.doc_adopt_format(doc, encoding, line_ending),
            Link::Remote { .. } => self
                .call(&msg::DocAdoptFormat {
                    doc,
                    encoding: encoding.display_name().to_string(),
                    line_ending: line_ending.display_name().to_string(),
                })
                .map(|_| ()),
        }
    }

    /// The editor wrote the document's file itself (with sudo).
    pub fn saved_externally(&self, doc: u64) {
        let r = match &self.link {
            Link::InProcess { session } => session.doc_saved_externally(doc).map(|_| ()),
            Link::Remote { .. } => self.call(&msg::DocSavedExternally { doc }).map(|_| ()),
        };
        if let Err(e) = r {
            tracing::warn!("workspace server: a save was not recorded: {e}");
        }
    }

    /// Move the file or folder `from` to `to`, and the server's documents
    /// at or under it with it.
    pub fn rename(&self, from: &Path, to: &Path) -> std::io::Result<()> {
        match &self.link {
            Link::InProcess { session } => session.fs_rename(from, to),
            Link::Remote { .. } => self
                .call(&msg::FsRename {
                    from: from.to_string_lossy().into_owned(),
                    to: to.to_string_lossy().into_owned(),
                })
                .map(|_| ()),
        }
        .map_err(io_error)
    }

    /// Move the file or folder `path` to the trash, closing the server's
    /// documents at or under it.
    pub fn delete(&self, path: &Path) -> std::io::Result<()> {
        match &self.link {
            Link::InProcess { session } => session.fs_delete(path),
            Link::Remote { .. } => self
                .call(&msg::FsDelete {
                    path: path.to_string_lossy().into_owned(),
                })
                .map(|_| ()),
        }
        .map_err(io_error)
    }

    /// Create the empty file (or, `dir`, the folder) `path`.
    pub fn create_path(&self, path: &Path, dir: bool) -> std::io::Result<()> {
        match &self.link {
            Link::InProcess { session } => session.fs_create(path, dir),
            Link::Remote { .. } => self
                .call(&msg::FsCreate {
                    path: path.to_string_lossy().into_owned(),
                    dir,
                })
                .map(|_| ()),
        }
        .map_err(io_error)
    }

    /// Copy the file or folder `from` to `to` (into it, when a folder),
    /// never over an existing name; where the copy went.
    pub fn copy(&self, from: &Path, to: &Path) -> std::io::Result<PathBuf> {
        match &self.link {
            Link::InProcess { session } => session.fs_copy(from, to),
            Link::Remote { .. } => self
                .call(&msg::FsCopy {
                    from: from.to_string_lossy().into_owned(),
                    to: to.to_string_lossy().into_owned(),
                })
                .map(|c| PathBuf::from(c.path)),
        }
        .map_err(io_error)
    }

    /// Look at the documents' files: the editor's file poll paces the
    /// server's (a server elsewhere follows them itself). Off the editor's
    /// thread, as its own poll is, one look at a time; what it changes
    /// arrives as events ([`Self::pump`]).
    pub fn check_disk(&self) {
        if let Link::InProcess { session } = &self.link {
            if self
                .checking
                .swap(true, std::sync::atomic::Ordering::SeqCst)
            {
                return;
            }
            let session = session.clone();
            let checking = self.checking.clone();
            let started = std::thread::Builder::new()
                .name("workspace-disk".into())
                .spawn(move || {
                    session.check_disk_now();
                    checking.store(false, std::sync::atomic::Ordering::SeqCst);
                });
            if started.is_err() {
                self.checking
                    .store(false, std::sync::atomic::Ordering::SeqCst);
            }
        }
    }

    /// [`Self::check_disk`], on the calling thread (a server elsewhere
    /// follows its files itself).
    pub fn check_disk_blocking(&self) {
        if let Link::InProcess { session } = &self.link {
            session.check_disk_now();
        }
    }

    /// The workspace's language servers, for the editor's window whose
    /// client messages go to `bridge` (a server in this process only: one
    /// elsewhere runs them for its own clients).
    pub fn language_servers(
        &self,
        bridge: &crate::services::async_bridge::AsyncBridge,
    ) -> Option<Arc<dyn crate::services::lsp::manager::SharedServers>> {
        match &self.link {
            Link::InProcess { session } => Some(session.language_servers(bridge.clone())),
            Link::Remote { .. } => None,
        }
    }

    /// Deliver the server's events so far to the documents' followers, on
    /// the editor's thread.
    pub fn pump(&self) {
        self.client.pump();
    }

    /// The editor's own save of the document failed part-way through
    /// writing its file, leaving it at `mtime`.
    pub fn torn_write(&self, doc: u64, path: std::path::PathBuf, mtime: std::time::SystemTime) {
        let r = match &self.link {
            Link::InProcess { session } => session.doc_torn_write(doc, path, mtime),
            Link::Remote { .. } => self.enqueue(
                &msg::DocTornWrite {
                    doc,
                    path: path.to_string_lossy().into_owned(),
                    mtime_ms: crate::workspace_server::host::workspace::epoch_ms(mtime),
                },
                None,
            ),
        };
        if let Err(e) = r {
            tracing::debug!("workspace server: torn write not recorded: {e}");
        }
    }

    /// Stop holding the document; `discard` gives up its unsaved edits.
    pub fn close(&self, doc: u64, discard: bool) {
        self.client.unfollow(Route::Doc(doc));
        if let Link::InProcess { session } = &self.link {
            session.doc_close(self.client.id(), doc, discard);
            return;
        }
        if let Err(e) = self.enqueue(&msg::DocClose { doc, discard }, None) {
            tracing::debug!("workspace server: a close was not sent: {e}");
        }
    }
}

// ---- terminals ---------------------------------------------------------------

/// The program a terminal wrapper names for "the user's shell, as the
/// server starts it": a terminal running anything else runs that command
/// line in the shell instead.
pub const SERVER_SHELL: &str = "fresh-workspace-server-shell";

/// Terminals on the workspace server's host: a PTY whose output, input and
/// size are the server terminal's. The editor's own emulator draws it, as
/// any terminal.
pub struct ServerPty {
    link: Arc<dyn TermLink>,
}

impl ServerPty {
    /// Terminals of a server elsewhere, through `client`.
    fn remote(client: Client, trust: Arc<WorkspaceTrust>, runtime: LiveRuntime) -> Self {
        ServerPty {
            link: Arc::new(RemoteTerms {
                client,
                trust,
                runtime,
            }),
        }
    }

    /// Terminals of `session`, the server's in this process.
    fn in_process(session: Arc<Workspace>) -> Self {
        ServerPty {
            link: Arc::new(SessionTerms(session)),
        }
    }
}

/// How the editor reaches the server's terminals.
trait TermLink: Send + Sync {
    /// Start a terminal of `size` running `cmd`; its output goes to `to`,
    /// which is ended when it ends.
    fn open(
        &self,
        size: portable_pty::PtySize,
        cmd: portable_pty::CommandBuilder,
        to: Arc<TermShared>,
    ) -> anyhow::Result<u64>;
    fn input(&self, term: u64, data: &[u8]) -> anyhow::Result<()>;
    fn resize(&self, term: u64, size: portable_pty::PtySize) -> anyhow::Result<()>;
    fn close(&self, term: u64) -> anyhow::Result<()>;
    /// What runs in it, as its PTY tells (a server elsewhere: unknown).
    fn processes(&self, _term: u64) -> crate::workspace_server::host::terminal::TermProcesses {
        Default::default()
    }
}

/// A server elsewhere's terminals: `term.*` requests, `term.data` events.
struct RemoteTerms {
    client: Client,
    trust: Arc<WorkspaceTrust>,
    runtime: LiveRuntime,
}

impl TermLink for RemoteTerms {
    /// The server starts the user's shell itself (`cmd` is
    /// [`SERVER_SHELL`]), or a command line in it: the command's program
    /// and arguments, in the server's folder and environment.
    fn open(
        &self,
        size: portable_pty::PtySize,
        cmd: portable_pty::CommandBuilder,
        to: Arc<TermShared>,
    ) -> anyhow::Result<u64> {
        let argv: Vec<String> = cmd
            .get_argv()
            .iter()
            .map(|a| a.to_string_lossy().into_owned())
            .collect();
        let command = match argv.split_first() {
            None => None,
            Some((p, _)) if p == SERVER_SHELL => None,
            Some(_) => Some(
                argv.iter()
                    .map(|a| shell_quote(a))
                    .collect::<Vec<_>>()
                    .join(" "),
            ),
        };
        let req = msg::TermOpen {
            cols: size.cols,
            rows: size.rows,
            px_width: size.pixel_width,
            px_height: size.pixel_height,
            name: None,
            command,
            resume: None,
            workspace: None,
        };
        let client = self.client.clone();
        let trust = self.trust.clone();
        let opened = self.runtime.block_on(async move {
            match client.call(&req).await {
                // The editor's trust allows a terminal: so does the
                // server's workspace, now.
                Err(e)
                    if error_code(&e) == Some("untrusted")
                        && trust.level() == TrustLevel::Trusted =>
                {
                    client.call(&msg::WorkspaceTrust {}).await?;
                    client.call(&req).await
                }
                other => other,
            }
        })?;
        let id = opened.term;
        // Its output, until it ends.
        let mut events = self.client.follow(Route::Term(id));
        let client = self.client.clone();
        let _forward = self.runtime.spawn(async move {
            use base64::Engine;
            while let Some(ev) = events.recv().await {
                match ev {
                    Event::TermData(d) => {
                        if let Ok(bytes) = base64::engine::general_purpose::STANDARD.decode(&d.data)
                        {
                            to.deliver(bytes);
                        }
                    }
                    Event::TermExit { .. } => break,
                    _ => {}
                }
            }
            client.unfollow(Route::Term(id));
            to.end();
        });
        Ok(id)
    }

    fn input(&self, term: u64, data: &[u8]) -> anyhow::Result<()> {
        use base64::Engine;
        let req = msg::TermInput {
            term,
            data: String::new(),
            data64: Some(base64::engine::general_purpose::STANDARD.encode(data)),
        };
        let client = self.client.clone();
        self.runtime
            .block_on(async move { client.call(&req).await })?;
        Ok(())
    }

    fn resize(&self, term: u64, size: portable_pty::PtySize) -> anyhow::Result<()> {
        let client = self.client.clone();
        let req = msg::TermResize {
            term,
            cols: size.cols,
            rows: size.rows,
            px_width: size.pixel_width,
            px_height: size.pixel_height,
        };
        self.runtime
            .block_on(async move { client.call(&req).await })?;
        Ok(())
    }

    fn close(&self, term: u64) -> anyhow::Result<()> {
        let client = self.client.clone();
        self.runtime
            .block_on(async move { client.call(&msg::TermClose { term }).await })?;
        Ok(())
    }
}

/// The terminals of the server in this process: its session, called.
struct SessionTerms(Arc<Workspace>);

impl TermLink for SessionTerms {
    fn open(
        &self,
        size: portable_pty::PtySize,
        cmd: portable_pty::CommandBuilder,
        to: Arc<TermShared>,
    ) -> anyhow::Result<u64> {
        let id = self.0.term_spawn(size, cmd)?;
        let out = self.0.term_tap(id)?;
        std::thread::Builder::new()
            .name("workspace-term".into())
            .spawn(move || {
                use crate::workspace_server::host::terminal::TermOut;
                while let Ok(TermOut::Data(bytes)) = out.recv() {
                    to.deliver(bytes);
                }
                to.end();
            })?;
        Ok(id)
    }

    fn input(&self, term: u64, data: &[u8]) -> anyhow::Result<()> {
        self.0.term_input(term, data)
    }

    fn resize(&self, term: u64, size: portable_pty::PtySize) -> anyhow::Result<()> {
        self.0.term_resize(term, size)
    }

    fn close(&self, term: u64) -> anyhow::Result<()> {
        self.0.term_close(term);
        Ok(())
    }

    fn processes(&self, term: u64) -> crate::workspace_server::host::terminal::TermProcesses {
        self.0.term_processes(term).unwrap_or_default()
    }
}

/// One server terminal, shared by its master, slave and child ends.
struct TermShared {
    link: Arc<dyn TermLink>,
    /// Its id on the server, once the slave started it.
    term: std::sync::Mutex<Option<u64>>,
    size: std::sync::Mutex<portable_pty::PtySize>,
    output: std::sync::Mutex<Option<std::sync::mpsc::Sender<Vec<u8>>>>,
    reader: std::sync::Mutex<Option<std::sync::mpsc::Receiver<Vec<u8>>>>,
    /// Set when it ended.
    ended: (std::sync::Mutex<bool>, std::sync::Condvar),
}

impl TermShared {
    fn term(&self) -> Option<u64> {
        *self.term.lock().unwrap_or_else(|e| e.into_inner())
    }

    /// Output read from the terminal, to its reader.
    fn deliver(&self, bytes: Vec<u8>) {
        let out = self.output.lock().unwrap_or_else(|e| e.into_inner());
        // A reader that went away: the terminal is closing.
        if let Some(tx) = out.as_ref() {
            #[allow(clippy::let_underscore_must_use)]
            let _ = tx.send(bytes);
        }
    }

    fn end(&self) {
        self.output.lock().unwrap_or_else(|e| e.into_inner()).take();
        let (lock, cv) = &self.ended;
        *lock.lock().unwrap_or_else(|e| e.into_inner()) = true;
        cv.notify_all();
    }

    fn has_ended(&self) -> bool {
        *self.ended.0.lock().unwrap_or_else(|e| e.into_inner())
    }
}

impl portable_pty::PtySystem for ServerPty {
    fn openpty(&self, size: portable_pty::PtySize) -> anyhow::Result<portable_pty::PtyPair> {
        let (tx, rx) = std::sync::mpsc::channel();
        let shared = Arc::new(TermShared {
            link: self.link.clone(),
            term: std::sync::Mutex::new(None),
            size: std::sync::Mutex::new(size),
            output: std::sync::Mutex::new(Some(tx)),
            reader: std::sync::Mutex::new(Some(rx)),
            ended: (std::sync::Mutex::new(false), std::sync::Condvar::new()),
        });
        Ok(portable_pty::PtyPair {
            slave: Box::new(ServerSlave(shared.clone())),
            master: Box::new(ServerMaster(shared)),
        })
    }
}

struct ServerSlave(Arc<TermShared>);

impl portable_pty::SlavePty for ServerSlave {
    fn spawn_command(
        &self,
        cmd: portable_pty::CommandBuilder,
    ) -> anyhow::Result<Box<dyn portable_pty::Child + Send + Sync>> {
        let sh = &self.0;
        let size = *sh.size.lock().unwrap_or_else(|e| e.into_inner());
        let id = sh.link.open(size, cmd, sh.clone())?;
        *sh.term.lock().unwrap_or_else(|e| e.into_inner()) = Some(id);
        Ok(Box::new(ServerChild(sh.clone())))
    }
}

struct ServerMaster(Arc<TermShared>);

/// A terminal's output, read on the terminal manager's reader thread.
struct ServerReader {
    rx: std::sync::mpsc::Receiver<Vec<u8>>,
    pending: Vec<u8>,
}

impl std::io::Read for ServerReader {
    fn read(&mut self, buf: &mut [u8]) -> std::io::Result<usize> {
        if self.pending.is_empty() {
            match self.rx.recv() {
                Ok(bytes) => self.pending = bytes,
                // It ended.
                Err(_) => return Ok(0),
            }
        }
        let n = buf.len().min(self.pending.len());
        buf[..n].copy_from_slice(&self.pending[..n]);
        self.pending.drain(..n);
        Ok(n)
    }
}

/// A terminal's input, written on the terminal manager's writer thread.
struct ServerWriter(Arc<TermShared>);

impl std::io::Write for ServerWriter {
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        let Some(term) = self.0.term() else {
            return Err(std::io::Error::other("the terminal has not started"));
        };
        self.0
            .link
            .input(term, buf)
            .map_err(|e| std::io::Error::other(e.to_string()))?;
        Ok(buf.len())
    }

    fn flush(&mut self) -> std::io::Result<()> {
        Ok(())
    }
}

impl portable_pty::MasterPty for ServerMaster {
    fn resize(&self, size: portable_pty::PtySize) -> anyhow::Result<()> {
        *self.0.size.lock().unwrap_or_else(|e| e.into_inner()) = size;
        if let Some(term) = self.0.term() {
            self.0.link.resize(term, size)?;
        }
        Ok(())
    }

    fn get_size(&self) -> anyhow::Result<portable_pty::PtySize> {
        Ok(*self.0.size.lock().unwrap_or_else(|e| e.into_inner()))
    }

    fn try_clone_reader(&self) -> anyhow::Result<Box<dyn std::io::Read + Send>> {
        let rx = self
            .0
            .reader
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .take()
            .ok_or_else(|| anyhow!("a server terminal's output has one reader"))?;
        Ok(Box::new(ServerReader {
            rx,
            pending: Vec::new(),
        }))
    }

    fn take_writer(&self) -> anyhow::Result<Box<dyn std::io::Write + Send>> {
        Ok(Box::new(ServerWriter(self.0.clone())))
    }

    #[cfg(unix)]
    fn process_group_leader(&self) -> Option<libc::pid_t> {
        self.0
            .term()
            .and_then(|t| self.0.link.processes(t).foreground)
    }

    /// The server's PTY master, when the server is in this process (it
    /// stays open while the terminal does).
    #[cfg(unix)]
    fn as_raw_fd(&self) -> Option<std::os::unix::io::RawFd> {
        self.0
            .term()
            .and_then(|t| self.0.link.processes(t).master_fd)
    }

    #[cfg(unix)]
    fn tty_name(&self) -> Option<std::path::PathBuf> {
        self.0.term().and_then(|t| self.0.link.processes(t).tty)
    }
}

/// A server terminal's shell, as the terminal manager waits for and kills
/// it.
struct ServerChild(Arc<TermShared>);

impl std::fmt::Debug for ServerChild {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "ServerChild({:?})", self.0.term())
    }
}

impl portable_pty::ChildKiller for ServerChild {
    fn kill(&mut self) -> std::io::Result<()> {
        if let Some(term) = self.0.term() {
            self.0
                .link
                .close(term)
                .map_err(|e| std::io::Error::other(e.to_string()))?;
        }
        Ok(())
    }

    fn clone_killer(&self) -> Box<dyn portable_pty::ChildKiller + Send + Sync> {
        Box::new(ServerChild(self.0.clone()))
    }
}

impl portable_pty::Child for ServerChild {
    fn try_wait(&mut self) -> std::io::Result<Option<portable_pty::ExitStatus>> {
        Ok(self
            .0
            .has_ended()
            .then(|| portable_pty::ExitStatus::with_exit_code(0)))
    }

    fn wait(&mut self) -> std::io::Result<portable_pty::ExitStatus> {
        let (lock, cv) = &self.0.ended;
        let mut ended = lock.lock().unwrap_or_else(|e| e.into_inner());
        while !*ended {
            ended = cv.wait(ended).unwrap_or_else(|e| e.into_inner());
        }
        Ok(portable_pty::ExitStatus::with_exit_code(0))
    }

    fn process_id(&self) -> Option<u32> {
        self.0.term().and_then(|t| self.0.link.processes(t).pid)
    }

    #[cfg(windows)]
    fn as_raw_handle(&self) -> Option<std::os::windows::io::RawHandle> {
        None
    }
}

/// Connect to the workspace server at `addr` (`host:port`), open the folder
/// `root` on its machine as a workspace, and assemble the [`Authority`]
/// that reaches it. Runs on (and keeps) a runtime of its own.
pub fn connect(
    addr: &str,
    root: &Path,
    trust: Arc<WorkspaceTrust>,
    env: Arc<EnvProvider>,
) -> anyhow::Result<(Authority, Keepalive)> {
    let runtime = LiveRuntime::multi_thread("workspace-server", 2)
        .context("cannot start the workspace server's runtime")?;
    let rt = runtime.clone();
    let (authority, client, channel) = runtime.block_on(async move {
        // Open the workspace, then say hello as a client viewing it.
        let (opener, _) = Client::connect(addr, None).await?;
        let opened = opener
            .call(&msg::WorkspaceOpen {
                root: root.to_string_lossy().into_owned(),
                trusted: trust.level() == TrustLevel::Trusted,
                ..Default::default()
            })
            .await
            .with_context(|| format!("cannot open {} on the workspace server", root.display()))?;
        drop(opener);
        let (client, _) = Client::connect(addr, Some(opened.workspace.id)).await?;

        // The agent, over a pipe: its first line says it is ready.
        let pipe = client.open_pipe(&msg::AgentOpen {}).await?;
        let Pipe {
            stdin,
            stdout,
            mut stderr,
            ..
        } = pipe;
        let _drain = tokio::spawn(async move {
            // The agent's diagnostics are not read; this only keeps its
            // stream from filling up.
            #[allow(clippy::let_underscore_must_use)]
            let _ = tokio::io::copy(&mut stderr, &mut tokio::io::sink()).await;
        });
        let mut reader = tokio::io::BufReader::new(stdout);
        let mut ready = String::new();
        reader.read_line(&mut ready).await?;
        let ready: AgentResponse = serde_json::from_str(&ready)
            .map_err(|e| anyhow!("the agent did not start on the server's host: {e}: {ready:?}"))?;
        if !ready.is_ready() {
            return Err(anyhow!("the agent did not say it is ready"));
        }
        let channel = Arc::new(AgentChannel::from_transport(
            reader,
            stdin,
            DEFAULT_DATA_CHANNEL_CAPACITY,
        ));
        let label = format!("server {addr}");
        let filesystem = RemoteFileSystem::new(channel.clone(), label.clone());
        filesystem.prime_sys_info().await?;
        let process_spawner: Arc<dyn ProcessSpawner> = Arc::new(RemoteProcessSpawner::new(
            channel.clone(),
            env.clone(),
            trust.clone(),
        ));
        let long_running = Arc::new(ServerLongRunningSpawner {
            client: client.clone(),
            trust: trust.clone(),
            probe: process_spawner.clone(),
            runtime: rt.clone(),
        });
        let authority = Authority {
            filesystem: Arc::new(filesystem),
            process_spawner,
            long_running_spawner: long_running,
            // The user's shell on the server's host, as the server starts
            // it; an agent's command line runs in it (`terminal_command`).
            terminal_wrapper: TerminalWrapper {
                command: SERVER_SHELL.to_string(),
                args: Vec::new(),
                manages_cwd: true,
                pty: Some(PtyHost(Arc::new(ServerPty::remote(
                    client.clone(),
                    trust.clone(),
                    rt.clone(),
                )))),
            },
            display_label: label,
            path_translation: None,
            workspace_trust: trust,
            env_provider: env,
            command_wrap: CommandWrap::Direct,
            shared_docs: Some(SharedDocs::new(client.clone(), rt.clone())),
        };
        Ok::<_, anyhow::Error>((authority, client, channel))
    })?;
    Ok((
        authority,
        Keepalive {
            _client: client,
            _channel: channel,
            _runtime: runtime,
        },
    ))
}

/// The host environment a server takes from an editor's local `authority`:
/// its trust, environment and filesystem, and the editor's directories, from
/// which each workspace the server opens here gets its own trust and
/// environment ([`HostEnv::for_root`]).
pub fn host_env_of(authority: &Authority, dirs: &crate::config_io::DirectoryContext) -> HostEnv {
    HostEnv {
        trust: authority.workspace_trust.clone(),
        env: authority.env_provider.clone(),
        filesystem: Some(authority.filesystem.clone()),
        dirs: Some(dirs.clone()),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::input::keybindings::Action;
    use crate::model::ot::Prim;
    use crate::test_api::EditorTestApi;
    use std::time::{Duration, Instant};

    /// Wait (up to 15 s) until `f` holds; whether it did.
    fn until(mut f: impl FnMut() -> bool) -> bool {
        let end = Instant::now() + Duration::from_secs(15);
        while Instant::now() < end {
            if f() {
                return true;
            }
            std::thread::sleep(Duration::from_millis(20));
        }
        false
    }

    async fn text_of(c: &Client, doc: u64) -> String {
        let info = c
            .request("doc.info", serde_json::json!({ "doc": doc }))
            .await
            .unwrap();
        c.call(&msg::DocText {
            doc,
            start: 0,
            end: info["len"].as_u64().unwrap() as usize,
        })
        .await
        .unwrap()
        .text
        .to_str_lossy()
        .into_owned()
    }

    /// A window is a client of the process's workspace server, in process:
    /// its document is the one the server holds, which another client of
    /// that server (a browser, over HTTP) edits with it.
    #[test]
    fn a_window_shares_its_documents_through_the_process_server() {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path().canonicalize().unwrap();
        std::fs::write(root.join("a.txt"), "hello\n").unwrap();

        let state_dir = tempfile::tempdir().unwrap();
        let dirs = crate::config_io::DirectoryContext::for_testing(state_dir.path());
        let data_dir = dirs.data_dir.clone();
        let mut ed = crate::app::Editor::for_test(
            fresh_editor_core::config::Config::default(),
            80,
            24,
            Some(root.clone()),
            dirs,
            crate::view::color_support::ColorCapability::TrueColor,
            Arc::new(fresh_editor_core::model::filesystem::StdFileSystem),
            None,
            None,
            false,
            false,
            false,
        )
        .unwrap();
        // The window's workspace on the process's server.
        let orch = process_server(&data_dir);
        let workspace = orch
            .list()
            .iter()
            .find(|w| w["root"] == root.to_string_lossy().as_ref())
            .and_then(|w| w["id"].as_u64())
            .expect("the window is a workspace of the process's server");
        let path = root.join("a.txt");
        ed.open_file(&path).unwrap();
        let tick = |ed: &mut crate::app::Editor| {
            crate::app::editor_tick(ed, || Ok(())).unwrap();
        };

        let rt = tokio::runtime::Builder::new_multi_thread()
            .worker_threads(2)
            .enable_all()
            .build()
            .unwrap();
        let other = Client::attach(orch, Some(workspace));
        let doc = rt
            .block_on(other.call(&msg::DocOpen {
                path: Some(path.to_string_lossy().into_owned()),
                untitled: None,
            }))
            .unwrap()
            .doc;

        ed.dispatch(Action::InsertChar('X'));
        assert!(
            until(|| {
                tick(&mut ed);
                rt.block_on(text_of(&other, doc)) == "Xhello\n"
            }),
            "the server has the editor's edit"
        );

        let version = rt
            .block_on(other.request("doc.info", serde_json::json!({ "doc": doc })))
            .unwrap()["version"]
            .as_u64()
            .unwrap();
        rt.block_on(other.call(&msg::DocEdit {
            doc,
            base: version,
            ops: vec![Prim::Ins {
                pos: 7,
                text: "world\n".into(),
            }],
        }))
        .unwrap();
        assert!(
            until(|| {
                tick(&mut ed);
                ed.buffer_text() == "Xhello\nworld\n"
            }),
            "the editor has the other client's edit: {:?}",
            ed.buffer_text()
        );
    }
}

/// A server failure as the `io::Error` the editor's file operations report:
/// its kind kept when it was one.
fn io_error(e: anyhow::Error) -> std::io::Error {
    match e.downcast_ref::<std::io::Error>() {
        Some(io) => std::io::Error::new(io.kind(), e.to_string()),
        None => std::io::Error::other(e.to_string()),
    }
}
