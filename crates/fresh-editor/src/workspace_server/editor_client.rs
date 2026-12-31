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
//! - **Files**: [`ServerFileSystem`], each call of the editor's
//!   `FileSystem` made by the workspace's own filesystem on the server
//!   (`fs.call`).
//! - **One-shot processes**: [`ServerProcessSpawner`], each run on the
//!   workspace's host by the server (`proc.run`, `proc.pipe`).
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
//! The server's workspace runs nothing while it is restricted; what it
//! refuses for that is made again once the editor trusts the folder
//! ([`trusted`]): trusting here trusts the server's workspace too.

use std::path::{Path, PathBuf};
use std::process::ExitStatus;
use std::sync::Arc;

use crate::workspace_server::host::authority::HostEnv;
use crate::workspace_server::host::docs::{ReadAs, READ_CAP};
use crate::workspace_server::host::orchestrator::Orchestrator;
use crate::workspace_server::host::workspace::Workspace;
use crate::workspace_server::protocol::client::{error_code, Client, Killer, Pipe};
use crate::workspace_server::protocol::msg::{self, Event, Route};
use anyhow::{anyhow, Context};
use fresh_editor_core::model::buffer::LargeFileEncodingConfirmation;

use crate::services::authority::{
    Authority, CommandWrap, Connection, HostPty, Machine, Programs, PtyHost, TerminalWrapper,
};
use crate::services::env_provider::EnvProvider;
use crate::services::remote::{
    shell_quote, ChildIn, ChildOut, ExternalChild, LongRunningSpawner, ProcessSpawner,
    RawSpawnResult, SpawnError, SpawnResult, StdioChild,
};
use crate::services::runtime::LiveRuntime;
use crate::services::terminal::{PaneColors, TerminalColors};
use crate::services::workspace_trust::{TrustLevel, WorkspaceTrust};
use crate::types::ProcessLimits;
use crate::workspace_server::editor_fs::ServerFileSystem;

/// What keeps a workspace-server session alive: the client (its event
/// stream) and the runtime its tasks run on. Dropping it ends the session;
/// the server then closes what this client opened and stops its processes.
pub struct Keepalive {
    _client: Client,
    _runtime: LiveRuntime,
}

/// `req()`, made again once the server's workspace is trusted when the
/// server refused it for being restricted and the editor trusts the
/// folder: what the user trusts here, the server's workspace is trusted
/// for, unless a decision is already recorded for it there. A restricted
/// editor gets the refusal.
pub(crate) async fn trusted<T, Fut>(
    client: &Client,
    trust: &WorkspaceTrust,
    mut req: impl FnMut() -> Fut,
) -> anyhow::Result<T>
where
    Fut: std::future::Future<Output = anyhow::Result<T>>,
{
    match req().await {
        Err(e) if error_code(&e) == Some("untrusted") && trust.level() == TrustLevel::Trusted => {
            // Only where nobody decided: a folder the person blocked or
            // restricted there (or in another client) stays so, and the
            // refusal stands.
            client
                .call(&msg::WorkspaceTrust {
                    unless_chosen: true,
                    ..Default::default()
                })
                .await?;
            req().await
        }
        other => other,
    }
}

/// What a window served by a workspace server holds ([`serve`]): its
/// client of the server and the workspace the server gave it, which has the
/// backend. The window lets them go itself ([`release`]); the
/// client lives as long as the window's connection (this holds it), so the
/// workspace its requests name stays held for the window while it is open.
struct Served {
    client: Client,
    orch: Arc<Orchestrator>,
    workspace: Arc<Workspace>,
}

/// A workspace server on the user's registry in `data_dir`, its dock read.
/// Whoever runs the editor starts one (the program's `main`, the session
/// daemon, a test standing in for one run of the program), hands it to the
/// editor and its windows, and shuts it down ([`Orchestrator::shutdown`])
/// once the editor has saved its workspaces.
pub fn start_server(data_dir: &Path) -> Arc<Orchestrator> {
    let registry = crate::workspace_server::host::registry::Registry::at(
        Arc::new(crate::model::filesystem::StdFileSystem),
        data_dir.to_path_buf(),
    );
    let orch = Orchestrator::new(Some(registry));
    if let Err(e) = orch.open_registry() {
        tracing::warn!("workspace server: the dock was not read: {e:#}");
    }
    Arc::new(orch)
}

/// A window's connection (any backend: this machine, SSH, a container) as
/// a client of the workspace server `orch`, in process: no port, no
/// requests, direct calls. The backend becomes the host of a workspace at
/// `root` ([`Orchestrator::adopt`]) — the one open there already, or the
/// window's in the registry (`window`, its id), else a new one under the
/// window's id, configured as `config` (none: as the editor loads it for
/// the folder) — and the window's files, processes, terminals, documents
/// and language servers are that workspace's, the same objects the
/// server's other clients (browsers) see. The window's client is the
/// workspace's handle: each request it sends names the workspace. The
/// window lets it go ([`release`]) when it closes. A connection that is
/// already a client of the server is that client.
pub fn serve(
    connection: Arc<Connection>,
    orch: &Arc<Orchestrator>,
    root: &Path,
    window: &fresh_core::WindowId,
    config: Option<&crate::config::Config>,
) -> Arc<Connection> {
    if connection.authority.shared_docs.is_some() {
        return connection;
    }
    // The workspace's host reaches the backend through the window's own
    // objects, and keeps its connection (carrier, reconnect tasks) alive.
    let host = crate::workspace_server::host::authority::Authority::adopted(
        connection.authority.host_name(),
        connection.authority.share(),
        Some(Box::new(connection.clone())),
    );
    let workspace = orch.adopt(host, root.to_path_buf(), window, config);
    client_of(orch, workspace)
}

/// `workspace` as a window's connection: a client of its own, over the
/// workspace's backend.
fn client_of(orch: &Arc<Orchestrator>, workspace: Arc<Workspace>) -> Arc<Connection> {
    let client = Client::attach(orch.clone()).in_workspace(workspace.id.clone());
    let mut authority = workspace.ws.authority.editor().share();
    authority.pty = Some(PtyHost(Arc::new(ServerPty::new(
        client.clone(),
        authority.workspace_trust.clone(),
    ))));
    authority.shared_docs = Some(SharedDocs::new(
        client.clone(),
        Some(Arc::downgrade(&workspace)),
    ));
    Arc::new(Connection {
        authority,
        keepalive: std::sync::Mutex::new(Some(Box::new(Served {
            client,
            orch: orch.clone(),
            workspace,
        }))),
    })
}

/// The connection of another window on the workspace `connection` serves its
/// own: the same files, documents and programs, by the same backend, for a
/// client of its own. None for a connection not served by a workspace server
/// in this process.
pub fn beside(connection: &Connection) -> Option<Arc<Connection>> {
    let kept = connection.keepalive.lock().unwrap();
    let served = kept.as_ref()?.downcast_ref::<Served>()?;
    served.orch.join(&served.workspace);
    Some(client_of(&served.orch, served.workspace.clone()))
}

/// What keeps the backend of `connection` alive, for another folder of its
/// machine served over it: its workspace's host, which is not always the
/// one this window brought (it may have joined the workspace); the
/// connection itself, for one that is not a client of a server in this
/// process.
pub fn backend_of(connection: &Arc<Connection>) -> Box<dyn std::any::Any + Send> {
    let kept = connection.keepalive.lock().unwrap();
    match kept.as_ref().and_then(|k| k.downcast_ref::<Served>()) {
        Some(served) => Box::new(served.workspace.ws.authority.clone()),
        None => Box::new(connection.clone()),
    }
}

/// The window closes and lets `connection` go: its client leaves the
/// workspace the server gave it (a clone of the client a task still holds
/// does not keep the workspace started for a window that is gone), and the
/// window lets the workspace go ([`Orchestrator::release`]). Nothing for a
/// connection that is not a client of the server, or was let go already.
pub fn release(connection: &Connection) {
    let served = {
        let mut kept = connection.keepalive.lock().unwrap();
        match kept.take().map(|k| k.downcast::<Served>()) {
            Some(Ok(served)) => served,
            Some(Err(other)) => {
                *kept = Some(other);
                return;
            }
            None => return,
        }
    };
    served.orch.leave(served.client.id(), &served.workspace.id);
    served.orch.release(&served.workspace);
}

/// The window `window` was saved under `label`: the server's registry
/// keeps its workspace from now on ([`Orchestrator::window_saved`]) when
/// the window's connection is a client of the workspace under the window's
/// own id. One the server gave a new id (the window's id was still
/// another workspace's) goes with the window.
pub fn window_saved(connection: &Connection, window: &fresh_core::WindowId, label: Option<&str>) {
    let orch = {
        let kept = connection.keepalive.lock().unwrap();
        match kept.as_ref().and_then(|k| k.downcast_ref::<Served>()) {
            Some(served) if &served.workspace.id == window => served.orch.clone(),
            _ => return,
        }
    };
    orch.window_saved(window, label);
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

/// One-shot processes, run on the workspace's host by the server: to
/// their end (`proc.run`, the server's own spawner), or, for their output
/// as bytes, piped (`proc.pipe`).
pub struct ServerProcessSpawner {
    client: Client,
    trust: Arc<WorkspaceTrust>,
}

impl ServerProcessSpawner {
    pub fn new(client: Client, trust: Arc<WorkspaceTrust>) -> Self {
        ServerProcessSpawner { client, trust }
    }
}

#[async_trait::async_trait]
impl ProcessSpawner for ServerProcessSpawner {
    async fn spawn_raw(
        &self,
        command: String,
        args: Vec<String>,
        cwd: Option<String>,
    ) -> Result<RawSpawnResult, SpawnError> {
        use tokio::io::AsyncReadExt;
        let req = msg::ProcPipe {
            program: command.clone(),
            args,
            cwd,
            env: Vec::new(),
        };
        let pipe = trusted(&self.client, &self.trust, || self.client.open_pipe(&req))
            .await
            .map_err(|e| SpawnError::Process(format!("{command}: {e:#}")))?;
        let Pipe {
            stdin,
            mut stdout,
            mut stderr,
            exit,
            ..
        } = pipe;
        // Nothing is written to it: its input ends at once.
        drop(stdin);
        let (mut out, mut err) = (Vec::new(), Vec::new());
        let (o, e) = tokio::join!(stdout.read_to_end(&mut out), stderr.read_to_end(&mut err));
        o.and(e)
            .map_err(|e| SpawnError::Process(format!("{command}: {e}")))?;
        let code = exit.await.unwrap_or(None);
        Ok(RawSpawnResult {
            stdout: out,
            stderr: String::from_utf8_lossy(&err).into_owned(),
            exit_code: code.unwrap_or(-1),
        })
    }

    async fn spawn_to_file(
        &self,
        command: String,
        args: Vec<String>,
        cwd: Option<String>,
        stdout_to: std::path::PathBuf,
    ) -> Result<SpawnResult, SpawnError> {
        let (_never, kill_rx) = tokio::sync::oneshot::channel();
        self.spawn_cancellable(command, args, cwd, Some(stdout_to), kill_rx)
            .await
    }

    /// `stdout_to` names a file on the workspace's host, written there.
    async fn spawn_cancellable(
        &self,
        command: String,
        args: Vec<String>,
        cwd: Option<String>,
        stdout_to: Option<std::path::PathBuf>,
        mut kill_rx: tokio::sync::oneshot::Receiver<()>,
    ) -> Result<SpawnResult, SpawnError> {
        let req = msg::ProcRun {
            program: command.clone(),
            args,
            cwd,
            stdout_to: stdout_to.map(|p| p.to_string_lossy().into_owned()),
            host: false,
        };
        let proc = trusted(&self.client, &self.trust, || self.client.call(&req))
            .await
            .map_err(|e| SpawnError::Process(format!("{command}: {e:#}")))?
            .proc;
        let mut events = self.client.follow(Route::Proc(proc));
        let mut armed = true;
        let exit = loop {
            tokio::select! {
                ev = events.recv() => match ev {
                    Some(Event::ProcExit(exit)) => break Some(exit),
                    Some(_) => {}
                    None => break None,
                },
                asked = &mut kill_rx, if armed => {
                    armed = false;
                    if asked.is_ok() {
                        if let Err(e) = self.client.call(&msg::ProcKill { proc }).await {
                            tracing::warn!("workspace server: {command} was not stopped: {e}");
                        }
                    }
                }
            }
        };
        self.client.unfollow(Route::Proc(proc));
        let exit = exit.ok_or_else(|| {
            SpawnError::Process(format!(
                "{command}: the workspace server's connection is gone"
            ))
        })?;
        Ok(SpawnResult {
            stdout: exit.stdout,
            stderr: exit.stderr,
            exit_code: exit.code.unwrap_or(-1),
        })
    }
}

/// Language servers (and any long-lived stdio process) as processes the
/// workspace server pipes to us.
pub struct ServerLongRunningSpawner {
    client: Client,
    trust: Arc<WorkspaceTrust>,
    /// Asks whether a program is on the host.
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
        let req = msg::ProcPipe {
            program: command.to_string(),
            args: args.to_vec(),
            cwd: cwd.map(|p| p.to_string_lossy().into_owned()),
            env,
        };
        let pipe = trusted(&self.client, &self.trust, || self.client.open_pipe(&req))
            .await
            .map_err(|e| SpawnError::Process(format!("{command}: {e:#}")))?;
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

/// The documents the editor holds on the workspace server, reached through
/// its client of the server: every request goes in the order made
/// ([`Client::call_here`]), so an edit always reaches the server before the
/// save that follows it, whether the server is in this process or not.
pub struct SharedDocs {
    /// This client: its id, its requests, and its events, routed per
    /// document.
    client: Client,
    /// The workspace's language servers, which an editor in the server's
    /// process shares as objects ([`Self::language_servers`]).
    servers: Option<std::sync::Weak<Workspace>>,
    /// A look at the files is under way ([`Self::check_disk`]).
    checking: Arc<std::sync::atomic::AtomicBool>,
    /// An editor paces the server's look at the files ([`Self::pace_disk`]).
    paced: std::sync::atomic::AtomicBool,
    refused: Refusals,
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

/// Whether the server holds document `info`'s text whole, rather than
/// reading its file as it is viewed: all but a large file whose bytes are
/// its text.
pub fn holds_whole(info: &msg::DocInfo) -> bool {
    let binary = info.binary;
    let encoding =
        crate::workspace_server::host::docs::encoding_named(&info.encoding).unwrap_or_default();
    !(info.large && fresh_editor_core::model::buffer::reads_lazily(encoding, binary))
}

/// A refused open of `path` that the server would read whole only with the
/// user's leave (`needs_full_load`), as the question the editor asks for it;
/// any other error as it is.
fn full_load_question(e: anyhow::Error, path: &Path) -> anyhow::Error {
    let full_load = e
        .downcast_ref::<crate::workspace_server::protocol::client::ServerError>()
        .and_then(|s| s.0.full_load.clone());
    match full_load {
        Some(f) => LargeFileEncodingConfirmation {
            path: path.to_path_buf(),
            file_size: f.size as usize,
            encoding: crate::workspace_server::host::docs::encoding_named(&f.encoding)
                .unwrap_or_default(),
        }
        .into(),
        None => e,
    }
}

/// Keep the refusal of an edit of `doc` for its buffer.
fn refuse(refused: &Refusals, doc: u64, e: &anyhow::Error) {
    tracing::warn!("workspace server: an edit of document {doc} was refused: {e}");
    refused
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .insert(doc, format!("{e:#}"));
}

impl SharedDocs {
    /// The documents of `client`'s workspace (`servers`: its language
    /// servers, when the server is in this process). The server follows
    /// their files on its own clock until an editor runs with this client
    /// ([`Self::pace_disk`]). Made from a thread that is no runtime's.
    fn new(client: Client, servers: Option<std::sync::Weak<Workspace>>) -> Arc<Self> {
        Arc::new(SharedDocs {
            client,
            servers,
            checking: Arc::default(),
            paced: std::sync::atomic::AtomicBool::new(false),
            refused: Refusals::default(),
        })
    }

    /// The editor running with this client paces the server's look at the
    /// documents' files from now on, its file poll asking for each look
    /// ([`Self::check_disk`]); the server's own follower stands aside, for
    /// its other clients' documents too. Said once, by the editor's loop as
    /// it first runs with the client: a client made before its editor (the
    /// session daemon's, which starts its editor for the first terminal to
    /// attach) leaves the server following its files for the others (a web
    /// client) until then.
    pub fn pace_disk(&self) {
        if self.paced.swap(true, std::sync::atomic::Ordering::SeqCst) {
            return;
        }
        self.client.send_here(&msg::DiskPace {}, |e| {
            tracing::warn!("workspace server: it follows its files on its own clock: {e}");
        });
    }

    /// This client's id: the one the server names for its own edits.
    pub fn client_id(&self) -> u64 {
        self.client.id()
    }

    /// The server's workspace these documents are in, when the server is in
    /// this process.
    pub(crate) fn workspace_here(&self) -> Option<Arc<Workspace>> {
        self.servers.as_ref()?.upgrade()
    }

    /// The server's workspace these documents are in: the one every
    /// request of this handle names.
    pub fn workspace(&self) -> Option<&msg::WindowId> {
        self.client.workspace()
    }

    /// `req`, carried out by the server for this client after every
    /// request made before it; its reply, waited for (on the calling
    /// thread, which must not be one of a runtime's).
    fn call<R: msg::Request>(&self, req: R) -> anyhow::Result<R::Reply> {
        self.client.call_here(&req)
    }

    /// [`Self::call`] without waiting for the reply: a refusal is logged
    /// (or, `edit_of`, kept for that document's buffer) when it comes.
    fn send<R: msg::Request>(&self, req: R, edit_of: Option<u64>) {
        let refused = Arc::clone(&self.refused);
        self.client.send_here(&req, move |e| match edit_of {
            Some(doc) => refuse(&refused, doc, &e),
            None => tracing::warn!("workspace server: {}: {e}", R::OP),
        });
    }

    /// A large document's unsaved changes to its file, of the version
    /// `info` (what the document is) is of: the editor views the file
    /// itself and replays them over it, and the file's length is the
    /// document's less what they changed. Asked again, with `info`, when
    /// the document was edited between the two answers.
    fn unsaved_changes(
        &self,
        info: &mut msg::DocInfo,
    ) -> anyhow::Result<(u64, Vec<crate::services::recovery::RecoveryChunk>)> {
        // Changing this often while being read, it is not read.
        const ATTEMPTS: usize = 8;
        for _ in 0..ATTEMPTS {
            let changes = self.call(msg::DocChanges { doc: info.doc })?;
            if changes.version == info.version {
                let chunks = changes
                    .chunks
                    .into_iter()
                    .map(|c| {
                        crate::services::recovery::RecoveryChunk::new(
                            c.offset,
                            c.original_len,
                            c.content.into_bytes(),
                        )
                    })
                    .collect();
                return Ok((changes.version, chunks));
            }
            *info = self.call(msg::DocInfoGet { doc: info.doc })?;
        }
        anyhow::bail!("document {} kept changing while it was read", info.doc)
    }

    /// Document `info` just opened or joined, followed from now on (any
    /// events that came before were kept for whoever follows it), with what
    /// a buffer is built from ([`OpenedDoc`]): its text, when the server
    /// holds it whole; else, a large file it reads as it is viewed, its
    /// unsaved changes to that file.
    fn opened(&self, mut info: msg::DocInfo) -> anyhow::Result<OpenedDoc> {
        let events = self.client.follow(Route::Doc(info.doc));
        let read = match (holds_whole(&info), info.modified) {
            (true, _) => self
                .whole_text(info.doc, info.len, info.version)
                .map(|text| (Some(text), None)),
            (false, false) => Ok((None, None)),
            (false, true) => self
                .unsaved_changes(&mut info)
                .map(|changes| (None, Some(changes))),
        };
        match read {
            Ok((text, changes)) => Ok(OpenedDoc {
                info,
                text,
                changes,
                events,
            }),
            Err(e) => {
                self.close(info.doc, false);
                Err(e)
            }
        }
    }
    /// The whole text of document `doc` at version `version`, when it is
    /// `len` bytes long: read a piece at a time, as the server serves no
    /// more at once ([`READ_CAP`]), and read again from the start, at the
    /// length and version the document has then, when a piece is of
    /// another version. A piece is the document's at the version it says,
    /// cut at the document's end: only a piece of `version` is of the text
    /// `len` measures.
    fn whole_text(&self, doc: u64, mut len: usize, mut version: u64) -> anyhow::Result<msg::Text> {
        // Changing this often while being read, it is not read whole.
        const ATTEMPTS: usize = 8;
        for _ in 0..ATTEMPTS {
            let mut text: Vec<u8> = Vec::with_capacity(len);
            let mut start = 0;
            // Once, an empty document's included: it says the version.
            let of_version = loop {
                let end = (start + READ_CAP).min(len);
                let piece = self.call(msg::DocText { doc, start, end })?;
                if piece.version != version {
                    break false;
                }
                text.extend_from_slice(piece.text.as_bytes());
                start = end;
                if start >= len {
                    break true;
                }
            };
            if of_version {
                return Ok(msg::Text {
                    text: text.into(),
                    version,
                });
            }
            // Edited meanwhile: its length and version now, and again.
            let info = self.call(msg::DocInfoGet { doc })?;
            (len, version) = (info.len, info.version);
        }
        anyhow::bail!("document {doc} kept changing while it was read")
    }

    /// Open (or join) the document of the file at `path`, read as `read`
    /// says when it is not open yet. A large file read only whole, in its
    /// detected encoding, is refused until the user agreed
    /// ([`ReadAs::DetectedWhole`]): as [`LargeFileEncodingConfirmation`], the
    /// question the editor asks before such a read.
    pub fn open(&self, path: &Path, read: ReadAs) -> anyhow::Result<OpenedDoc> {
        let info = self
            .call(msg::DocOpen {
                path: Some(path.to_string_lossy().into_owned()),
                untitled: None,
                full_load: read == ReadAs::DetectedWhole,
                encoding: match read {
                    ReadAs::In(encoding) => Some(encoding.display_name().to_string()),
                    ReadAs::Detected | ReadAs::DetectedWhole => None,
                },
                followed: false,
            })
            .map_err(|e| full_load_question(e, path))?;
        self.opened(info)
            .with_context(|| path.display().to_string())
    }

    /// Join untitled document `n`, which holds unsaved text no client shows
    /// ([`Self::unshown`]), with its text.
    pub fn join_untitled(&self, n: u64) -> anyhow::Result<OpenedDoc> {
        let info = self.call(msg::DocOpen {
            path: None,
            untitled: Some(n),
            full_load: false,
            encoding: None,
            followed: false,
        })?;
        self.opened(info)
    }

    /// The documents holding unsaved text no client shows that window
    /// `window` (none: the server's own workspace) is to show
    /// (`everyones`: every one on its folder): what
    /// the server brought back from recovery, or kept when the last client
    /// let them go.
    pub fn unshown(
        &self,
        window: Option<fresh_core::WindowId>,
        everyones: bool,
    ) -> anyhow::Result<Vec<msg::UnshownDoc>> {
        let unshown = self.call(msg::DocUnshown { window, everyones })?;
        Ok(unshown.docs)
    }

    /// Follow `path` on disk (`fs.watch`): the watch, and its `fs.changed`
    /// events.
    pub fn watch(
        &self,
        path: &Path,
    ) -> anyhow::Result<(u64, tokio::sync::mpsc::UnboundedReceiver<Event>)> {
        let msg::Watching { watch } = self.call(msg::FsWatch {
            path: path.to_string_lossy().into_owned(),
        })?;
        Ok((watch, self.client.follow(Route::Watch(watch))))
    }

    /// Stop following watch `watch`.
    pub fn unwatch(&self, watch: u64) {
        self.client.unfollow(Route::Watch(watch));
        self.send(msg::FsUnwatch { watch }, None);
    }

    /// Bring back into documents `docs` (held here) the unsaved text kept
    /// for their files that nobody holds now (`doc.recover`); the
    /// documents it went to.
    pub fn recover(&self, docs: Vec<u64>) -> anyhow::Result<Vec<msg::UnshownDoc>> {
        Ok(self.call(msg::DocRecover { docs })?.docs)
    }

    /// The editor is about to write document `doc` to `path` itself (with
    /// sudo), `size` bytes: the document's recovery entry records the save
    /// first. Returns whether it did.
    pub fn begin_external_save(&self, doc: u64, path: &Path, size: u64) -> bool {
        self.call(msg::DocBeginExternalSave {
            doc,
            path: path.to_string_lossy().into_owned(),
            size,
        })
        .map(|r| r.journaled)
        .unwrap_or_else(|e| {
            tracing::warn!("workspace server: the save was not recorded: {e}");
            false
        })
    }

    /// The write [`Self::begin_external_save`] recorded (`journaled`)
    /// failed: the document's recovery entry is its unsaved text again.
    pub fn abandon_external_save(&self, doc: u64, journaled: bool) {
        if let Err(e) = self.call(msg::DocAbandonExternalSave { doc, journaled }) {
            tracing::warn!("workspace server: the failed save was not cleared: {e}");
        }
    }

    /// Write the documents' unsaved text to the recovery store now: the
    /// editor's recovery clock paces the server's from then on. Those this
    /// client holds are the work of `window` (none: of the server's own
    /// workspace).
    pub fn write_recovery(&self, window: Option<fresh_core::WindowId>) {
        if let Err(e) = self.call(msg::RecoveryWrite { window }) {
            tracing::warn!("workspace server: recovery not written: {e}");
        }
    }

    /// A new untitled document, followed: the one a buffer with no file
    /// becomes to be saved as one.
    pub fn create(&self) -> anyhow::Result<OpenedDoc> {
        let info = self.call(msg::DocNew {})?;
        self.opened(info)
    }

    /// Send an edit made against version `base`; the server's `doc.ops`
    /// for it is the acknowledgement, and a refusal is kept for the buffer
    /// ([`Self::take_refusal`]).
    pub fn edit(&self, doc: u64, base: u64, ops: Vec<crate::model::ot::Prim>) {
        self.send(msg::DocEdit { doc, base, ops }, Some(doc));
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
        let mut info = self.call(msg::DocInfoGet { doc })?;
        let current = match (!holds_whole(&info), info.modified) {
            (false, _) => Current::Text(self.whole_text(doc, info.len, info.version)?),
            (true, true) => {
                let (at, changes) = self.unsaved_changes(&mut info)?;
                Current::Changes(at, changes)
            }
            (true, false) => Current::File(info.version),
        };
        Ok((info, current))
    }

    /// Have the server write the document to its file, after every edit
    /// sent before. The editor asked whether the file changed first
    /// ([`Self::changed_on_disk`]), and the user decided. A save that lacks
    /// permission comes back staged for the editor to write with sudo
    /// (`sudo_required`).
    pub fn save(&self, doc: u64) -> anyhow::Result<msg::DocInfo> {
        self.call(msg::DocSave {
            doc,
            force: true,
            sudo: true,
        })
    }

    /// Have the server write the document to the file at `path`, which it
    /// is the document of from then on (every client's), after every edit
    /// sent before. The user agreed to overwrite a file there. Staged for
    /// sudo as [`Self::save`] is.
    pub fn save_as(&self, doc: u64, path: &Path) -> anyhow::Result<msg::DocInfo> {
        self.call(msg::DocSaveAs {
            doc,
            path: path.to_string_lossy().into_owned(),
            overwrite: true,
            sudo: true,
        })
    }

    /// Have the server read the document's file again in `encoding` (its
    /// display name): its text replaces every client's, as edits.
    pub fn reload_in(&self, doc: u64, encoding: &str) -> anyhow::Result<()> {
        self.call(msg::DocReload {
            doc,
            encoding: Some(encoding.to_string()),
        })
        .map(|_| ())
    }

    /// Have the server read the document's file again: its text replaces
    /// every client's, as edits.
    pub fn reload(&self, doc: u64) {
        self.send(
            msg::DocReload {
                doc,
                encoding: None,
            },
            None,
        );
    }

    /// Whether a change of its file on disk replaces the document's text
    /// while it has no unsaved edits (the buffer's auto-revert).
    pub fn set_auto_revert(&self, doc: u64, on: bool) {
        self.send(msg::DocSetAutoRevert { doc, on }, None);
    }

    /// The file's mtime when it changed on disk since the document was
    /// loaded or last saved.
    pub fn changed_on_disk(&self, doc: u64) -> Option<std::time::SystemTime> {
        self.call(msg::DocChangedOnDisk { doc })
            .ok()
            .and_then(|c| c.mtime_ms)
            .map(|ms| std::time::UNIX_EPOCH + std::time::Duration::from_millis(ms))
    }

    /// Change document `doc`'s line ending, encoding or language
    /// (`doc.set`): every client holding it is told (`doc.info`), and the
    /// next save writes it so.
    pub fn set(&self, r: msg::DocSet) -> anyhow::Result<msg::DocInfo> {
        self.call(r)
    }

    /// The editor wrote the document's file itself (with sudo).
    pub fn saved_externally(&self, doc: u64) {
        if let Err(e) = self.call(msg::DocSavedExternally { doc }) {
            tracing::warn!("workspace server: a save was not recorded: {e}");
        }
    }

    /// Move the file or folder `from` to `to`, and the server's documents
    /// at or under it with it.
    pub fn rename(&self, from: &Path, to: &Path) -> std::io::Result<()> {
        self.call(msg::FsRename {
            from: from.to_string_lossy().into_owned(),
            to: to.to_string_lossy().into_owned(),
            ignore_existing: false,
        })
        .map(|_| ())
        .map_err(io_error)
    }

    /// Move the file or folder `path` to the trash, closing the server's
    /// documents at or under it.
    pub fn delete(&self, path: &Path) -> std::io::Result<()> {
        self.call(msg::FsDelete {
            path: path.to_string_lossy().into_owned(),
        })
        .map(|_| ())
        .map_err(io_error)
    }

    /// Create the empty file (or, `dir`, the folder) `path`.
    pub fn create_path(&self, path: &Path, dir: bool) -> std::io::Result<()> {
        self.call(msg::FsCreate {
            path: path.to_string_lossy().into_owned(),
            dir,
            ignore_existing: false,
        })
        .map(|_| ())
        .map_err(io_error)
    }

    /// Create the file a language server's edit creates (`fs.create`; with
    /// `ignore_existing`, an existing one is left as it is): whether it was.
    pub fn create_for_edit(&self, path: &Path, ignore_existing: bool) -> anyhow::Result<bool> {
        self.call(msg::FsCreate {
            path: path.to_string_lossy().into_owned(),
            dir: false,
            ignore_existing,
        })
        .map(|r| r.made)
    }

    /// Move the file or folder a language server's edit moves
    /// (`fs.rename`; with `ignore_existing`, nothing when `to` exists):
    /// whether it was.
    pub fn rename_for_edit(
        &self,
        from: &Path,
        to: &Path,
        ignore_existing: bool,
    ) -> anyhow::Result<bool> {
        self.call(msg::FsRename {
            from: from.to_string_lossy().into_owned(),
            to: to.to_string_lossy().into_owned(),
            ignore_existing,
        })
        .map(|r| r.made)
    }

    /// Copy the file or folder `from` to `to` (into it, when a folder),
    /// never over an existing name; where the copy went.
    pub fn copy(&self, from: &Path, to: &Path) -> std::io::Result<PathBuf> {
        self.call(msg::FsCopy {
            from: from.to_string_lossy().into_owned(),
            to: to.to_string_lossy().into_owned(),
        })
        .map(|c| PathBuf::from(c.path))
        .map_err(io_error)
    }

    /// Have the server look at the documents' files: the editor's file
    /// poll paces it ([`msg::DiskPace`]). Off the editor's thread, as its
    /// own poll is, one look at a time; what it changes arrives as events
    /// ([`Self::pump`]).
    pub fn check_disk(&self) {
        if self
            .checking
            .swap(true, std::sync::atomic::Ordering::SeqCst)
        {
            return;
        }
        let client = self.client.clone();
        let checking = self.checking.clone();
        let started = std::thread::Builder::new()
            .name("workspace-disk".into())
            .spawn(move || {
                if let Err(e) = client.call_here(&msg::DiskCheck {}) {
                    tracing::debug!("workspace server: its files were not looked at: {e}");
                }
                checking.store(false, std::sync::atomic::Ordering::SeqCst);
            });
        if started.is_err() {
            self.checking
                .store(false, std::sync::atomic::Ordering::SeqCst);
        }
    }

    /// [`Self::check_disk`], on the calling thread.
    pub fn check_disk_blocking(&self) {
        if let Err(e) = self.call(msg::DiskCheck {}) {
            tracing::debug!("workspace server: its files were not looked at: {e}");
        }
    }

    /// The workspace's language servers, for the editor's window whose
    /// client messages go to `bridge`: shared as objects with an editor in
    /// the server's process. One elsewhere has none to share: the editor
    /// runs its own (see the gaps doc, `docs/internal/web-client-plan.md`).
    pub fn language_servers(
        &self,
        bridge: &crate::services::async_bridge::AsyncBridge,
    ) -> Option<Arc<dyn crate::services::lsp::manager::SharedServers>> {
        let session = self.servers.as_ref()?.upgrade()?;
        Some(session.language_servers(bridge.clone()))
    }

    /// Start project search `r.search` (`search.begin`, after every request
    /// made before): its matches come as the `search.found` events returned,
    /// the last with `done`.
    pub fn begin_search(
        &self,
        r: msg::SearchBegin,
    ) -> anyhow::Result<tokio::sync::mpsc::UnboundedReceiver<Event>> {
        let route = Route::Search(r.search);
        let events = self.client.follow(route);
        match self.call(r) {
            Ok(msg::Empty {}) => Ok(events),
            Err(e) => {
                self.client.unfollow(route);
                Err(e)
            }
        }
    }

    /// Stop search `search` (its last `search.found` says it is done).
    pub fn cancel_search(&self, search: u64) {
        self.send(msg::SearchCancel { search }, None);
    }

    /// Search `search` is done with: its events are no longer followed.
    pub fn end_search(&self, search: u64) {
        self.client.unfollow(Route::Search(search));
    }

    /// Deliver the server's events so far to the documents' followers, on
    /// the editor's thread.
    pub fn pump(&self) {
        self.client.pump();
    }

    /// The editor's own save of the document failed part-way through
    /// writing its file, leaving it at `mtime`.
    pub fn torn_write(&self, doc: u64, path: std::path::PathBuf, mtime: std::time::SystemTime) {
        let torn = msg::DocTornWrite {
            doc,
            path: path.to_string_lossy().into_owned(),
            mtime_ns: mtime
                .duration_since(std::time::UNIX_EPOCH)
                .map(|d| d.as_nanos() as u64)
                .unwrap_or(0),
        };
        self.send(torn, None);
    }

    /// Stop holding the document; `discard` gives up its unsaved edits.
    pub fn close(&self, doc: u64, discard: bool) {
        self.client.unfollow(Route::Doc(doc));
        self.send(msg::DocClose { doc, discard }, None);
    }
}

// ---- terminals ---------------------------------------------------------------

/// The program a terminal wrapper names for "the user's shell, as the
/// server starts it": a terminal running anything else runs that program
/// as it is.
pub const SERVER_SHELL: &str = "fresh-workspace-server-shell";

/// Terminals on the workspace server's host (`term.*`): a PTY whose output,
/// input and size are the server terminal's. The editor's own emulator
/// draws it, in the colors the server keeps for it; the server answers what
/// its program asks of its terminal.
pub struct ServerPty {
    client: Client,
    /// The editor's trust: what it allows, the server's workspace is
    /// trusted for.
    trust: Arc<WorkspaceTrust>,
    /// The colors the editor last said it draws terminals in, so it says
    /// them again only when its theme changes them.
    drawn_in: std::sync::Mutex<Option<PaneColors>>,
}

impl ServerPty {
    fn new(client: Client, trust: Arc<WorkspaceTrust>) -> Self {
        ServerPty {
            client,
            trust,
            drawn_in: std::sync::Mutex::new(None),
        }
    }
}

/// One server terminal, shared by its master, slave and child ends.
struct TermShared {
    client: Client,
    trust: Arc<WorkspaceTrust>,
    /// Its id on the server, once the slave started it.
    term: std::sync::Mutex<Option<u64>>,
    size: std::sync::Mutex<portable_pty::PtySize>,
    /// Its events (`term.data`, `term.exit`), followed from its start
    /// until its reader takes them.
    events: std::sync::Mutex<Option<tokio::sync::mpsc::UnboundedReceiver<Event>>>,
    /// Set when its output ended.
    ended: (std::sync::Mutex<bool>, std::sync::Condvar),
    /// The colors its pane is drawn in: the server's, from its start, kept
    /// current by its events.
    colors: TerminalColors,
    /// Redraws its pane, when they change.
    redraw: crate::services::authority::Redraw,
    /// Where its shell runs, when the program it starts is a client
    /// reaching it there (`docker exec`, `ssh`).
    place: Option<String>,
}

impl TermShared {
    /// Start it running `cmd`: the server's shell ([`SERVER_SHELL`]), or
    /// the program as it is, with its folder and the environment the
    /// editor gave it; its output followed from then on.
    fn start(&self, cmd: &portable_pty::CommandBuilder) -> anyhow::Result<()> {
        let size = *self.size.lock().unwrap_or_else(|e| e.into_inner());
        let argv: Vec<String> = cmd
            .get_argv()
            .iter()
            .map(|a| a.to_string_lossy().into_owned())
            .collect();
        let mut req = msg::TermOpen {
            cols: size.cols,
            rows: size.rows,
            px_width: size.pixel_width,
            px_height: size.pixel_height,
            ..Default::default()
        };
        if argv.first().is_some_and(|p| p != SERVER_SHELL) {
            req.cwd = cmd.get_cwd().map(|c| c.to_string_lossy().into_owned());
            req.env = cmd
                .iter_extra_env_as_str()
                .map(|(k, v)| (k.to_string(), v.to_string()))
                .collect();
            // What it took out of the environment it was given.
            req.env_remove = std::env::vars_os()
                .filter_map(|(k, _)| k.into_string().ok())
                .filter(|k| cmd.get_env(k).is_none())
                .collect();
            req.argv = Some(argv);
            req.place = self.place.clone();
        }
        let opened = match self.client.call_here(&req) {
            // The editor's trust allows a terminal: so does the server's
            // workspace, now, unless a decision is recorded for it there (a
            // person's Blocked stands, and the refusal with it).
            Err(e)
                if error_code(&e) == Some("untrusted")
                    && self.trust.level() == TrustLevel::Trusted =>
            {
                self.client.call_here(&msg::WorkspaceTrust {
                    unless_chosen: true,
                    ..Default::default()
                })?;
                self.client.call_here(&req)
            }
            other => other,
        }?;
        let id = opened.term;
        self.colors.set(opened.colors.pane());
        // Its output from the start: what came before this was kept for
        // whoever follows it.
        *self.events.lock().unwrap_or_else(|e| e.into_inner()) =
            Some(self.client.follow(Route::Term(id)));
        *self.term.lock().unwrap_or_else(|e| e.into_inner()) = Some(id);
        Ok(())
    }

    fn term(&self) -> Option<u64> {
        *self.term.lock().unwrap_or_else(|e| e.into_inner())
    }

    /// Its output ended (it exited, or the connection went): no more is
    /// followed.
    fn end(&self) {
        if let Some(term) = self.term() {
            self.client.unfollow(Route::Term(term));
        }
        let (lock, cv) = &self.ended;
        *lock.lock().unwrap_or_else(|e| e.into_inner()) = true;
        cv.notify_all();
    }

    fn has_ended(&self) -> bool {
        *self.ended.0.lock().unwrap_or_else(|e| e.into_inner())
    }

    /// What runs in it, when the server is this process: a client
    /// elsewhere reads none of the server's processes as its own.
    fn processes(&self) -> msg::TermProcesses {
        let Some(term) = self.term() else {
            return Default::default();
        };
        match self.client.call_here(&msg::TermProcessesGet { term }) {
            Ok(p) if p.process == std::process::id() => p,
            Ok(_) => Default::default(),
            Err(e) => {
                tracing::debug!("workspace server: terminal {term}'s processes: {e}");
                Default::default()
            }
        }
    }
}

impl HostPty for ServerPty {
    fn openpty(
        &self,
        size: portable_pty::PtySize,
        redraw: crate::services::authority::Redraw,
        place: &crate::services::terminal::ShellPlace,
    ) -> anyhow::Result<(portable_pty::PtyPair, TerminalColors)> {
        let colors = TerminalColors::new();
        let shared = Arc::new(TermShared {
            client: self.client.clone(),
            trust: self.trust.clone(),
            term: std::sync::Mutex::new(None),
            size: std::sync::Mutex::new(size),
            events: std::sync::Mutex::new(None),
            ended: (std::sync::Mutex::new(false), std::sync::Condvar::new()),
            colors: colors.clone(),
            redraw,
            place: place.relay().map(|r| r.place.clone()),
        });
        let pair = portable_pty::PtyPair {
            slave: Box::new(ServerSlave(shared.clone())),
            master: Box::new(ServerMaster(shared)),
        };
        Ok((pair, colors))
    }

    fn draw_in(&self, colors: PaneColors) {
        {
            let mut drawn_in = self.drawn_in.lock().unwrap_or_else(|e| e.into_inner());
            if *drawn_in == Some(colors) {
                return;
            }
            *drawn_in = Some(colors);
        }
        let rgb = |(r, g, b): (u8, u8, u8)| [r, g, b];
        self.client.send_here(
            &msg::TermColorsSet {
                foreground: rgb(colors.foreground),
                background: rgb(colors.background),
                ansi: Some(colors.ansi.map(|c| rgb(c.rgb()))),
            },
            |e| tracing::warn!("workspace server: the terminals' colors were not set: {e:#}"),
        );
    }

    fn in_use(&self) {
        self.client.send_here(&msg::TermFocus {}, |e| {
            tracing::warn!("workspace server: the editor was not made the client in use: {e:#}")
        });
    }
}

struct ServerSlave(Arc<TermShared>);

impl portable_pty::SlavePty for ServerSlave {
    fn spawn_command(
        &self,
        cmd: portable_pty::CommandBuilder,
    ) -> anyhow::Result<Box<dyn portable_pty::Child + Send + Sync>> {
        self.0.start(&cmd)?;
        Ok(Box::new(ServerChild(self.0.clone())))
    }
}

struct ServerMaster(Arc<TermShared>);

/// A terminal's output, read on the terminal manager's reader thread (no
/// runtime's) as the server sends it.
struct ServerReader {
    shared: Arc<TermShared>,
    events: tokio::sync::mpsc::UnboundedReceiver<Event>,
    pending: Vec<u8>,
}

impl std::io::Read for ServerReader {
    fn read(&mut self, buf: &mut [u8]) -> std::io::Result<usize> {
        use base64::Engine;
        while self.pending.is_empty() {
            match self.events.blocking_recv() {
                Some(Event::TermData(d)) => {
                    if let Ok(bytes) = base64::engine::general_purpose::STANDARD.decode(&d.data) {
                        self.pending = bytes;
                    }
                }
                // Another client's colors, or its program's own: drawn now,
                // with no output to bring a redraw.
                Some(Event::TermColors(c)) => {
                    if self.shared.colors.set(c.colors.pane()) {
                        (self.shared.redraw)();
                    }
                }
                Some(Event::TermExit { .. }) | None => {
                    self.shared.end();
                    return Ok(0);
                }
                Some(_) => {}
            }
        }
        let n = buf.len().min(self.pending.len());
        buf[..n].copy_from_slice(&self.pending[..n]);
        self.pending.drain(..n);
        Ok(n)
    }
}

impl Drop for ServerReader {
    /// Nobody reads it any more: its output is over for its child too.
    fn drop(&mut self) {
        if !self.shared.has_ended() {
            self.shared.end();
        }
    }
}

/// A terminal's input, written on the terminal manager's writer thread.
struct ServerWriter(Arc<TermShared>);

impl std::io::Write for ServerWriter {
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        use base64::Engine;
        let Some(term) = self.0.term() else {
            return Err(std::io::Error::other("the terminal has not started"));
        };
        let req = msg::TermInput {
            term,
            data: String::new(),
            data64: Some(base64::engine::general_purpose::STANDARD.encode(buf)),
        };
        self.0
            .client
            .call_here(&req)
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
            self.0.client.call_here(&msg::TermResize {
                term,
                cols: size.cols,
                rows: size.rows,
                px_width: size.pixel_width,
                px_height: size.pixel_height,
            })?;
        }
        Ok(())
    }

    fn get_size(&self) -> anyhow::Result<portable_pty::PtySize> {
        Ok(*self.0.size.lock().unwrap_or_else(|e| e.into_inner()))
    }

    fn try_clone_reader(&self) -> anyhow::Result<Box<dyn std::io::Read + Send>> {
        let events = self
            .0
            .events
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .take()
            .ok_or_else(|| anyhow!("a server terminal's output has one reader, once it started"))?;
        Ok(Box::new(ServerReader {
            shared: self.0.clone(),
            events,
            pending: Vec::new(),
        }))
    }

    fn take_writer(&self) -> anyhow::Result<Box<dyn std::io::Write + Send>> {
        Ok(Box::new(ServerWriter(self.0.clone())))
    }

    #[cfg(unix)]
    fn process_group_leader(&self) -> Option<libc::pid_t> {
        self.0.processes().foreground
    }

    /// The server's PTY master, when the server is this process (it stays
    /// open while the terminal does).
    #[cfg(unix)]
    fn as_raw_fd(&self) -> Option<std::os::unix::io::RawFd> {
        self.0.processes().master_fd
    }

    #[cfg(unix)]
    fn tty_name(&self) -> Option<std::path::PathBuf> {
        self.0.processes().tty.map(PathBuf::from)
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
                .client
                .call_here(&msg::TermClose { term })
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
        self.0.processes().pid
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
    let (client, filesystem, label) = runtime.block_on(async {
        // Open the workspace; the client's requests name it from then on.
        let (connection, _) = Client::connect(addr).await?;
        let opened = connection
            .call(&msg::WorkspaceOpen {
                root: root.to_string_lossy().into_owned(),
                trusted: trust.level() == TrustLevel::Trusted,
                ..Default::default()
            })
            .await
            .with_context(|| format!("cannot open {} on the workspace server", root.display()))?;
        let client = connection.in_workspace(opened.workspace.id);
        let label = format!("server {addr}");
        let filesystem = ServerFileSystem::connect(client.clone(), trust.clone(), label.clone())
            .await
            .context("the workspace server's files cannot be reached")?;
        Ok::<_, anyhow::Error>((client, filesystem, label))
    })?;
    let process_spawner: Arc<dyn ProcessSpawner> =
        Arc::new(ServerProcessSpawner::new(client.clone(), trust.clone()));
    let long_running = Arc::new(ServerLongRunningSpawner {
        client: client.clone(),
        trust: trust.clone(),
        probe: process_spawner.clone(),
        runtime: rt,
    });
    let programs = Programs {
        plugin: None,
        process_spawner,
        long_running_spawner: long_running,
        // The user's shell on the server's host, as the server starts it;
        // an agent's command runs as it is (`terminal_command`).
        terminal_wrapper: TerminalWrapper {
            command: SERVER_SHELL.to_string(),
            args: Vec::new(),
            manages_cwd: true,
            pty: None,
        },
        display_label: label,
        place_name: None,
        path_translation: None,
        command_wrap: CommandWrap::Direct,
    };
    let machine = Machine::WorkspaceServer {
        addr: addr.to_string(),
    };
    let mut authority = Authority::new(machine, Arc::new(filesystem), programs, trust.clone(), env);
    authority.pty = Some(PtyHost(Arc::new(ServerPty::new(client.clone(), trust))));
    // Its language servers are not shared: the editor runs its own.
    authority.shared_docs = Some(SharedDocs::new(client.clone(), None));
    Ok((
        authority,
        Keepalive {
            _client: client,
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

/// A server failure as the `io::Error` the editor's file operations report:
/// its kind kept when it was one.
fn io_error(e: anyhow::Error) -> std::io::Error {
    let kind = crate::workspace_server::protocol::client::io_kind(&e)
        .or_else(|| e.downcast_ref::<std::io::Error>().map(|io| io.kind()))
        .unwrap_or(std::io::ErrorKind::Other);
    std::io::Error::new(kind, e.to_string())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::input::keybindings::Action;
    use crate::model::filesystem::Canonical;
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

    /// Another project opened from a window that joined a workspace is
    /// reached over the workspace's connection, which it keeps: the one the
    /// window brought went as it joined.
    #[test]
    fn another_project_keeps_the_connection_of_the_workspace_a_window_joined() {
        let (dir, state) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let root = dir.path().canonical().unwrap();
        let orch = start_server(state.path());
        let scope = || crate::services::authority::SessionScope {
            trust: Arc::new(WorkspaceTrust::permissive()),
            env: Arc::new(EnvProvider::inactive()),
        };
        let window = |carrier: &Arc<()>| {
            let connection = Connection {
                authority: Authority::local_scoped(scope()),
                keepalive: std::sync::Mutex::new(Some(Box::new(carrier.clone()))),
            };
            let id = fresh_core::WindowId::generate();
            serve(Arc::new(connection), &orch, &root, &id, None)
        };
        let (first, second) = (Arc::new(()), Arc::new(()));
        let windows = [window(&first), window(&second)];
        assert_eq!(Arc::strong_count(&second), 1, "it joined the first's");

        let other = windows[1].for_project(&root, scope()).unwrap();
        for w in windows {
            release(&w);
        }
        assert!(Arc::strong_count(&first) > 1, "the connection is kept");
        drop(other);
        assert!(until(|| Arc::strong_count(&first) == 1));
        orch.shutdown();
    }

    /// An editor's client takes over the server's look at the files only
    /// once the editor runs with it (`pace_disk`): until then (the session
    /// daemon's client, made before its editor, which starts with the first
    /// terminal) the server follows them on its own, for a browser's
    /// documents too; after, the editor's poll asks for each look.
    #[test]
    fn the_server_follows_files_until_an_editor_paces_its_look() {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path().canonical().unwrap();
        let path = root.join("a.txt");
        std::fs::write(&path, "one\n").unwrap();
        let state_dir = tempfile::tempdir().unwrap();
        let dirs = crate::config_io::DirectoryContext::for_testing(state_dir.path());
        let orch = start_server(&dirs.data_dir);
        let rt = tokio::runtime::Builder::new_multi_thread()
            .worker_threads(2)
            .enable_all()
            .build()
            .unwrap();
        let workspace = rt
            .block_on(Client::attach(orch.clone()).call(&msg::WorkspaceOpen {
                root: root.to_string_lossy().into_owned(),
                trusted: true,
                ..Default::default()
            }))
            .unwrap()
            .workspace
            .id;
        let browser = Client::attach(orch.clone()).in_workspace(workspace.clone());
        let doc = rt
            .block_on(browser.call(&msg::DocOpen {
                path: Some(path.to_string_lossy().into_owned()),
                untitled: None,
                full_load: false,
                encoding: None,
                followed: false,
            }))
            .unwrap()
            .doc;
        let editors = SharedDocs::new(Client::attach(orch.clone()).in_workspace(workspace), None);

        std::fs::write(&path, "two\n").unwrap();
        assert!(
            until(|| rt.block_on(text_of(&browser, doc)) == "two\n"),
            "with no editor running, the server follows the file itself"
        );

        editors.pace_disk();
        std::fs::write(&path, "three\n").unwrap();
        std::thread::sleep(Duration::from_millis(1500));
        assert_eq!(
            rt.block_on(text_of(&browser, doc)),
            "two\n",
            "paced by the editor, the server looks only when it asks"
        );
        editors.check_disk_blocking();
        assert!(
            until(|| rt.block_on(text_of(&browser, doc)) == "three\n"),
            "the editor's look follows the file"
        );
    }

    /// A window is a client of its workspace server, in process:
    /// its document is the one the server holds, which another client of
    /// that server (a browser, over HTTP) edits with it.
    #[test]
    fn a_window_shares_its_documents_through_its_workspace_server() {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path().canonical().unwrap();
        std::fs::write(root.join("a.txt"), "hello\n").unwrap();

        let state_dir = tempfile::tempdir().unwrap();
        let dirs = crate::config_io::DirectoryContext::for_testing(state_dir.path());
        let orch = start_server(&dirs.data_dir);
        let mut ed = crate::app::Editor::for_test(
            fresh_editor_core::config::Config::default(),
            80,
            24,
            Some(root.clone()),
            orch.clone(),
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
        // The window's workspace on the editor's server.
        let workspace = orch
            .list()
            .iter()
            .find(|w| w["root"] == root.to_string_lossy().as_ref())
            .and_then(|w| w["id"].as_str().map(msg::WindowId::from_string))
            .expect("the window is a workspace of the editor's server");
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
        let other = Client::attach(orch).in_workspace(workspace);
        let doc = rt
            .block_on(other.call(&msg::DocOpen {
                path: Some(path.to_string_lossy().into_owned()),
                untitled: None,
                full_load: false,
                encoding: None,
                followed: false,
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

    /// A server in a workspace at a new folder, and an editor's client of
    /// it pacing its looks at the files: the folder, the server's data
    /// folder, the runtime and the editor's client.
    fn editor_on_server() -> (
        tempfile::TempDir,
        tempfile::TempDir,
        tokio::runtime::Runtime,
        Arc<SharedDocs>,
    ) {
        let dir = tempfile::tempdir().unwrap();
        let state_dir = tempfile::tempdir().unwrap();
        let dirs = crate::config_io::DirectoryContext::for_testing(state_dir.path());
        let orch = start_server(&dirs.data_dir);
        let rt = tokio::runtime::Builder::new_multi_thread()
            .worker_threads(2)
            .enable_all()
            .build()
            .unwrap();
        let root = dir.path().canonical().unwrap();
        let workspace = rt
            .block_on(Client::attach(orch.clone()).call(&msg::WorkspaceOpen {
                root: root.to_string_lossy().into_owned(),
                trusted: true,
                ..Default::default()
            }))
            .unwrap()
            .workspace
            .id;
        let editor = SharedDocs::new(Client::attach(orch).in_workspace(workspace), None);
        editor.pace_disk();
        (dir, state_dir, rt, editor)
    }

    /// A file written again within its mtime's tick (as `git show` writes
    /// a commit's diff the git log streams) keeps its mtime: the server's
    /// look sees by its length that it changed, and follows it.
    #[test]
    fn a_file_that_grew_within_its_mtime_is_followed() {
        let (dir, _state, _rt, editor) = editor_on_server();
        let path = dir.path().canonical().unwrap().join("diff.txt");
        std::fs::write(&path, "one\n").unwrap();
        let opened = editor.open(&path, ReadAs::Detected).unwrap();
        let doc = opened.info.doc;
        let mtime = std::fs::metadata(&path).unwrap().modified().unwrap();

        let mut file = std::fs::OpenOptions::new()
            .append(true)
            .open(&path)
            .unwrap();
        std::io::Write::write_all(&mut file, b"two\n").unwrap();
        file.set_modified(mtime).unwrap();
        drop(file);

        editor.check_disk_blocking();
        let (_, current) = editor.current(doc).unwrap();
        let Current::Text(text) = current else {
            panic!("a small file is held whole");
        };
        assert_eq!(text.text.to_str_lossy(), "one\ntwo\n");
    }

    /// A file the server holds whole but larger than one read of a
    /// document's text (`READ_CAP`) opens with all of its text: it is read
    /// in pieces, at one version.
    #[test]
    fn a_document_larger_than_one_read_opens_whole() {
        let (dir, _state, _rt, editor) = editor_on_server();
        let path = dir.path().canonical().unwrap().join("big.txt");
        let line = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcde\n";
        let content = line.repeat(READ_CAP / line.len() * 3 / 2);
        assert!(content.len() > READ_CAP);
        std::fs::write(&path, &content).unwrap();

        let opened = editor.open(&path, ReadAs::Detected).unwrap();

        assert!(!opened.info.large, "held whole, under the large-file size");
        let text = opened.text.expect("its text, held whole");
        assert_eq!(text.text.len(), content.len());
        assert!(text.text.as_bytes() == content.as_bytes());
    }

    /// An editor whose window is a workspace at `root`, on a server of its
    /// own in this process, reading files above `threshold` bytes as they
    /// are viewed (its server too) and looking at them only when asked:
    /// the editor, its server, the workspace and the server's data folder.
    fn editor_in(
        root: &Path,
        threshold: u64,
    ) -> (
        crate::app::Editor,
        Arc<Orchestrator>,
        msg::WindowId,
        tempfile::TempDir,
    ) {
        let state_dir = tempfile::tempdir().unwrap();
        let dirs = crate::config_io::DirectoryContext::for_testing(state_dir.path());
        let orch = start_server(&dirs.data_dir);
        let mut config = fresh_editor_core::config::Config::default();
        config.editor.large_file_threshold_bytes = threshold;
        config.editor.auto_revert_poll_interval_ms = 3_600_000;
        let ed = crate::app::Editor::for_test(
            config,
            80,
            24,
            Some(root.to_path_buf()),
            orch.clone(),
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
        let workspace = orch
            .list()
            .iter()
            .find(|w| w["root"] == root.to_string_lossy().as_ref())
            .and_then(|w| w["id"].as_str().map(msg::WindowId::from_string))
            .expect("the window is a workspace of the editor's server");
        (ed, orch, workspace, state_dir)
    }

    fn runtime() -> tokio::runtime::Runtime {
        tokio::runtime::Builder::new_multi_thread()
            .worker_threads(2)
            .enable_all()
            .build()
            .unwrap()
    }

    /// The server reads a large file again (`doc.reloaded`) and another
    /// client edits the new text; the editor takes both in one tick. Its
    /// buffer starts again from the document as the server has it then,
    /// the other client's edit included: the edit is not applied a second
    /// time.
    #[test]
    fn an_edit_after_a_reload_taken_in_the_same_tick_is_applied_once() {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path().canonical().unwrap();
        let path = root.join("big.txt");
        let old = "old line\n".repeat(20);
        let new = "new line\n".repeat(30);
        std::fs::write(&path, &old).unwrap();
        let (mut ed, orch, workspace, _state) = editor_in(&root, 100);
        ed.open_file(&path).unwrap();
        let tick = |ed: &mut crate::app::Editor| {
            crate::app::editor_tick(ed, || Ok(())).unwrap();
        };
        // Read as it is viewed: its unread pieces are read for this.
        let text = |ed: &mut crate::app::Editor| {
            let buffer = &mut ed.active_state_mut().buffer;
            let len = buffer.len();
            String::from_utf8(buffer.get_text_range_mut(0, len).unwrap()).unwrap()
        };
        tick(&mut ed);
        assert_eq!(text(&mut ed), old);

        let rt = runtime();
        let other = Client::attach(orch).in_workspace(workspace);
        let info = rt
            .block_on(other.call(&msg::DocOpen {
                path: Some(path.to_string_lossy().into_owned()),
                untitled: None,
                full_load: false,
                encoding: None,
                followed: false,
            }))
            .unwrap();
        assert!(info.large, "read as it is viewed");

        // Between two ticks of the editor: the file changes, the server
        // reads it again, and the other client edits the new text.
        std::fs::write(&path, &new).unwrap();
        rt.block_on(other.call(&msg::DiskCheck {})).unwrap();
        let version = rt
            .block_on(other.call(&msg::DocInfoGet { doc: info.doc }))
            .unwrap()
            .version;
        rt.block_on(other.call(&msg::DocEdit {
            doc: info.doc,
            base: version,
            ops: vec![Prim::Ins {
                pos: 0,
                text: "X".into(),
            }],
        }))
        .unwrap();

        let expected = format!("X{new}");
        assert!(
            until(|| {
                tick(&mut ed);
                text(&mut ed) == expected
            }),
            "the editor has the new text with the edit once: {:?}",
            text(&mut ed).get(..20)
        );
    }

    /// A document's text read at a length and version it no longer has
    /// (another client edited it meanwhile) is read again whole, at the
    /// version it has now: never the old length's worth of the new text.
    #[test]
    fn a_document_edited_before_its_text_is_read_is_read_whole() {
        let (dir, _state, rt, editor) = editor_on_server();
        let path = dir.path().canonical().unwrap().join("a.txt");
        std::fs::write(&path, "one\n").unwrap();
        let opened = editor.open(&path, ReadAs::Detected).unwrap();
        let doc = opened.info.doc;
        let other = editor.client.clone();
        let edited = rt
            .block_on(other.call(&msg::DocEdit {
                doc,
                base: opened.info.version,
                ops: vec![Prim::Ins {
                    pos: 4,
                    text: "two\n".into(),
                }],
            }))
            .unwrap()
            .version;

        // As an open does, with what the document was when it opened.
        let text = editor
            .whole_text(doc, opened.info.len, opened.info.version)
            .unwrap();

        assert_eq!(text.text.to_str_lossy(), "one\ntwo\n");
        assert_eq!(text.version, edited);
    }

    /// A large document's unsaved changes asked with what the document was
    /// before another client edited it come with what it is now: the file's
    /// length worked out from the two is the file's.
    #[test]
    fn a_large_documents_changes_are_of_the_version_its_length_is() {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path().canonical().unwrap();
        let path = root.join("big.txt");
        let file = "a line\n".repeat(30);
        std::fs::write(&path, &file).unwrap();
        let (_ed, orch, workspace, _state) = editor_in(&root, 100);
        let docs = SharedDocs::new(Client::attach(orch).in_workspace(workspace), None);
        let opened = docs.open(&path, ReadAs::Detected).unwrap();
        assert!(opened.info.large, "read as it is viewed");
        let mut info = opened.info;
        let rt = runtime();
        rt.block_on(docs.client.call(&msg::DocEdit {
            doc: info.doc,
            base: info.version,
            ops: vec![Prim::Ins {
                pos: 0,
                text: "X".into(),
            }],
        }))
        .unwrap();

        let (at, changes) = docs.unsaved_changes(&mut info).unwrap();

        assert_eq!(at, info.version);
        let added: usize = changes.iter().map(|c| c.content.len()).sum();
        let replaced: usize = changes.iter().map(|c| c.original_len).sum();
        assert_eq!(info.len + replaced - added, file.len());
    }

    /// Another client saves a large file the editor reads as it is viewed,
    /// shorter: the file is written anew, and the editor takes its view of
    /// it anew. It reads the document's text, not bytes of the file at the
    /// places they were before the save.
    #[test]
    fn a_large_file_saved_by_another_client_is_viewed_anew() {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path().canonical().unwrap();
        let path = root.join("big.txt");
        let file = "0123456789\n".repeat(20);
        std::fs::write(&path, &file).unwrap();
        let (mut ed, orch, workspace, _state) = editor_in(&root, 100);
        ed.open_file(&path).unwrap();
        let tick = |ed: &mut crate::app::Editor| {
            crate::app::editor_tick(ed, || Ok(())).unwrap();
        };
        let text = |ed: &mut crate::app::Editor| {
            let buffer = &mut ed.active_state_mut().buffer;
            let len = buffer.len();
            buffer
                .get_text_range_mut(0, len)
                .map(|b| String::from_utf8(b).unwrap())
        };
        tick(&mut ed);

        let rt = runtime();
        let other = Client::attach(orch).in_workspace(workspace);
        let info = rt
            .block_on(other.call(&msg::DocOpen {
                path: Some(path.to_string_lossy().into_owned()),
                untitled: None,
                full_load: false,
                encoding: None,
                followed: false,
            }))
            .unwrap();
        assert!(info.large, "read as it is viewed");
        rt.block_on(other.call(&msg::DocEdit {
            doc: info.doc,
            base: info.version,
            ops: vec![Prim::Del { pos: 0, len: 11 }],
        }))
        .unwrap();
        rt.block_on(other.call(&msg::DocSave {
            doc: info.doc,
            force: true,
            sudo: false,
        }))
        .unwrap();

        let expected = "0123456789\n".repeat(19);
        assert!(
            until(|| {
                tick(&mut ed);
                text(&mut ed).is_ok_and(|t| t == expected)
            }),
            "the editor reads the saved text: {:?}",
            text(&mut ed).map(|t| t.len())
        );
    }
}
