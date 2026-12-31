//! Editor integration with the daemon server
//!
//! This module bridges the Editor with the server infrastructure:
//! - Creates Editor with CaptureBackend for rendering
//! - Processes input events from clients
//! - Broadcasts rendered output to all clients

use std::io;
use std::path::PathBuf;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::mpsc;
use std::sync::Arc;
use std::time::{Duration, Instant};

use fresh_input_parser::Event;
use ratatui::Terminal;

use crate::app::Editor;
use crate::config::Config;
use crate::config_io::DirectoryContext;
// Filesystem is now owned by `self.current_authority`; the server no
// longer constructs a `StdFileSystem` directly.
use crate::session_daemon::capture_backend::{
    terminal_setup_sequences, terminal_teardown_sequences, CaptureBackend,
};
use crate::session_daemon::command_access;
use crate::session_daemon::input_parser::ClientInputParser;
use crate::session_daemon::ipc::{ServerConnection, ServerListener, SocketPaths, StreamWrapper};
use crate::session_daemon::protocol::{ClientControl, ServerControl, ServerHello, TermSize};
use crate::view::color_support::ColorCapability;

/// Configuration for the editor server
pub struct EditorServerConfig {
    /// Working directory for this daemon
    pub working_dir: PathBuf,
    /// Optional daemon name
    pub session_name: Option<String>,
    /// Idle timeout before auto-shutdown
    pub idle_timeout: Option<Duration>,
    /// Editor configuration
    pub editor_config: Config,
    /// Directory context for config/data paths
    pub dir_context: DirectoryContext,
    /// The daemon's workspace server: every editor it builds is a client
    /// of it, and the daemon shuts it down at exit.
    pub workspace_server: Arc<crate::workspace_server::host::orchestrator::Orchestrator>,
    /// Whether plugins are enabled
    pub plugins_enabled: bool,
    /// Whether to auto-load ~/.config/fresh/init.ts (requires `plugins_enabled`).
    pub init_enabled: bool,
    /// Boot as the daemon a bare `fresh` auto-attaches to (see
    /// `Config::auto_attach`). Nothing in the editor changes for it; plugins
    /// can read it (`editor.orchestratorMode()`).
    ///
    /// Set from the `--orchestrator-mode` flag the bare-`fresh` client
    /// forwards. The daemon cannot infer it: `working_dir` and the config
    /// look identical whether the client was `fresh` or `fresh -a`.
    pub orchestrator_mode: bool,
    /// Authority to install at boot.  `None` means `Authority::local()`,
    /// which is the standard daemon-mode default (principle 6 of
    /// `AUTHORITY_DESIGN.md`).  The CLI `ssh://` / `user@host:path`
    /// forms construct an `Authority::ssh(...)` and pass it here so
    /// the daemon boots already attached to the remote host.  Plugins
    /// can still replace this post-boot via `setAuthority`.
    pub startup_authority: Option<std::sync::Arc<crate::services::authority::Connection>>,
    /// Workspace Trust handle, created by the caller (`main.rs`) before the
    /// startup authority so the same `Arc` backs both the authority's spawners
    /// and the server. Mandatory: every spawner holds it, so there's no
    /// ungated path. Tests pass `Arc::new(WorkspaceTrust::permissive())`.
    pub workspace_trust: Arc<crate::services::workspace_trust::WorkspaceTrust>,
    /// Live environment provider, created by the caller (`main.rs`) before the
    /// startup authority so the same `Arc` backs the authority's spawners and
    /// the server. Tests pass `Arc::new(EnvProvider::inactive())`.
    pub env_provider: Arc<crate::services::env_provider::EnvProvider>,
    /// Opaque handle kept alive for the server's lifetime alongside
    /// `startup_authority`.  SSH authorities back this with the Tokio
    /// runtime, the `SshConnection`, and the reconnect task — dropping
    /// any of those tears down the remote backend — so the caller
    /// bundles them here and the server just holds on until shutdown.
    /// Local authorities leave this `None`.
    pub session_keepalive: Option<Box<dyn std::any::Any + Send>>,
    /// Files to open once the editor is up, on top of whatever the workspace
    /// restore brought back. Empty for the detached daemon — a `fresh -a`
    /// client sends its file list as `OpenFiles` after the handshake — and
    /// populated by `fresh --web FILES…`, which has no client to send it
    /// (they open when the first terminal attaches).
    pub startup_files: Vec<crate::session_daemon::protocol::FileRequest>,
}

/// Editor server that manages editor state and client connections
pub struct EditorServer {
    config: EditorServerConfig,
    listener: ServerListener,
    clients: Vec<ConnectedClient>,
    editor: Option<Editor>,
    terminal: Option<Terminal<CaptureBackend>>,
    last_client_activity: Instant,
    shutdown: Arc<AtomicBool>,
    /// Effective terminal size (from the client that sizes the session)
    term_size: TermSize,
    /// Id of the terminal that sizes the session: the one last used — typed
    /// in, clicked in, focused or resized. `None` (or an id that has since
    /// disconnected) falls back to the oldest attached terminal.
    size_owner: Option<u64>,
    /// Index of the client that most recently provided input (for per-client detach)
    last_input_client: Option<usize>,
    /// How many terminals the editor was last told show it
    /// ([`Self::note_terminal_count`]).
    terminals_noted: usize,
    /// Next wait ID for --wait tracking
    next_wait_id: u64,
    /// Maps wait_id → client_id for clients waiting on file events
    waiting_clients: std::collections::HashMap<u64, u64>,
    /// Maps a running script's request_id → the client waiting for its
    /// result. A script settles on the plugin thread well after it is
    /// submitted, so its `ScriptResult` is written when the outcome arrives
    /// rather than at dispatch time.
    pending_commands: std::collections::HashMap<u64, u64>,
    /// The connection the daemon boots its editor on. Moved into the editor
    /// when it is built; afterwards this holds a local placeholder.
    current_authority: std::sync::Arc<crate::services::authority::Connection>,
    /// Workspace Trust state, gating process execution. Held here (not on
    /// the `Editor`) so the daemon owns the chosen level. Shared by `Arc` into
    /// the authority's spawners; its root follows the working directory.
    workspace_trust: Arc<crate::services::workspace_trust::WorkspaceTrust>,
    /// Live env provider, shared into the authority's spawners.
    env_provider: Arc<crate::services::env_provider::EnvProvider>,
    /// Keepalive paired with the startup authority, held for the server's lifetime.
    #[allow(dead_code)]
    session_keepalive: Option<Box<dyn std::any::Any + Send>>,
}

/// Buffered writer for sending data to a client without blocking the server loop.
///
/// Spawns a background thread that receives data via a bounded channel and
/// writes it to the client's data pipe. If the channel fills up (client is
/// too slow to read), frames are dropped. If the pipe breaks, the `pipe_broken`
/// flag is set so the main loop can disconnect the client.
struct ClientDataWriter {
    sender: mpsc::SyncSender<Vec<u8>>,
    pipe_broken: Arc<AtomicBool>,
}

impl ClientDataWriter {
    /// Create a new writer that spawns a background thread to write to the data stream.
    fn new(data: StreamWrapper, client_id: u64) -> Self {
        // 16 frames of buffer (~270ms at 60fps before dropping frames)
        let (tx, rx) = mpsc::sync_channel::<Vec<u8>>(16);
        let pipe_broken = Arc::new(AtomicBool::new(false));
        let pipe_broken_clone = pipe_broken.clone();

        std::thread::Builder::new()
            .name(format!("client-{}-writer", client_id))
            .spawn(move || {
                while let Ok(buf) = rx.recv() {
                    if let Err(e) = data.write_all(&buf) {
                        tracing::debug!("Client {} writer pipe error: {}", client_id, e);
                        pipe_broken_clone.store(true, Ordering::Relaxed);
                        break;
                    }
                    if let Err(e) = data.flush() {
                        tracing::debug!("Client {} writer flush error: {}", client_id, e);
                        pipe_broken_clone.store(true, Ordering::Relaxed);
                        break;
                    }
                }
                tracing::debug!("Client {} writer thread exiting", client_id);
            })
            .expect("Failed to spawn client writer thread");

        Self {
            sender: tx,
            pipe_broken,
        }
    }

    /// Try to send data without blocking. Returns false if the channel is full
    /// (client too slow) or the writer thread has exited.
    fn try_write(&self, data: &[u8]) -> bool {
        self.sender.try_send(data.to_vec()).is_ok()
    }

    /// Check if the writer thread detected a broken pipe.
    fn is_broken(&self) -> bool {
        self.pipe_broken.load(Ordering::Relaxed)
    }
}

/// A connected client with its own input parser
struct ConnectedClient {
    conn: ServerConnection,
    /// Background writer for non-blocking data output
    data_writer: ClientDataWriter,
    term_size: TermSize,
    env: std::collections::HashMap<String, Option<String>>,
    id: u64,
    input_parser: ClientInputParser,
    /// Where this client is as far as frames go, and what it is owed there.
    render: RenderState,
    /// The client's Hello said it stops on SuspendClient and says Resumed
    /// when back (`ClientHello::can_suspend`). A capability, not a state:
    /// only such a client is ever suspended, since nothing else would say
    /// `Resumed` to bring it back.
    can_suspend: bool,
    /// Control-socket bytes not yet ending in a newline.
    control_buf: Vec<u8>,
    /// The client forwards a Linux console mouse from GPM
    /// (`ClientControl::GpmPointer`), so the editor draws the pointer.
    gpm_pointer: bool,
    /// The terminal's cell size in pixels, once it said
    /// (`ClientControl::CellSize`).
    cell_px: Option<(u16, u16)>,
    /// What this client's terminal answered to the graphics query sent in
    /// its setup (`GRAPHICS_QUERY`).
    graphics_probe: crate::services::terminal::GraphicsProbe,
    /// This client's terminal, as far as its bidi handling goes: from the
    /// environment it sent, then from its answer to XTVERSION (asked in
    /// its setup), which also comes over SSH.
    bidi_terminal: crate::services::terminal_modes::BidiTerminal,
    /// What this client's terminal was last told about bidi, and nothing
    /// more: the cache, not the intent. What its next frame has to tell the
    /// terminal comes from `bidi_wanted` and the client's `phase`
    /// (`send_frame`), so a client no frame reaches is never left asking
    /// for a switch it cannot be sent (#4076). A suspend records here that
    /// the client's own teardown handed the terminal its own bidi back — a
    /// fact about the terminal, not a flag asking for a switch.
    ///
    /// It is still written before the write that carries it, so a frame
    /// `try_write` drops takes a bidi switch down with it while this says
    /// the terminal was told. That ordering is master's and is left alone
    /// here; it is reported on #4076 rather than fixed in a refactor.
    bidi_applied: crate::services::terminal_modes::BidiSetup,
    /// Per-workspace capability token presented in this client's `Hello`
    /// (from `$FRESH_CMD_TOKEN`). Authorizes `RunScript` against the token's
    /// grant; `None` for clients that carry no token.
    cmd_token: Option<String>,
}

impl EditorServer {
    /// Create a new editor server
    pub fn new(mut config: EditorServerConfig) -> io::Result<Self> {
        let socket_paths = if let Some(ref name) = config.session_name {
            SocketPaths::for_session_name(name)?
        } else {
            SocketPaths::for_working_dir(&config.working_dir)?
        };

        // Also writes the PID file, which clients check for a running daemon
        let listener = ServerListener::bind(socket_paths)?;

        // Workspace Trust is born in `main.rs` (already rooted at the working
        // dir, store attached, persisted level loaded) and threaded in via the
        // config — the same `Arc` the startup authority's spawners hold. The
        // server just keeps a handle so rebuilds can re-anchor it on a
        // working-dir change and the prompt can read it.
        let workspace_trust = Arc::clone(&config.workspace_trust);
        let env_provider = Arc::clone(&config.env_provider);

        // Move the startup authority + its keepalive off the config —
        // they are consumed once and belong to the server from here on.
        // A missing startup authority defaults to a local one carrying the
        // same trust + env handles.
        let current_authority = config.startup_authority.take().unwrap_or_else(|| {
            std::sync::Arc::new(crate::services::authority::Connection::plain(
                crate::services::authority::Authority::local(
                    Arc::clone(&workspace_trust),
                    Arc::clone(&env_provider),
                ),
            ))
        });
        let session_keepalive = config.session_keepalive.take();

        Ok(Self {
            config,
            listener,
            clients: Vec::new(),
            editor: None,
            terminal: None,
            last_client_activity: Instant::now(),
            shutdown: Arc::new(AtomicBool::new(false)),
            term_size: TermSize::new(80, 24), // Default until first client connects
            size_owner: None,
            last_input_client: None,
            terminals_noted: 0,
            next_wait_id: 1,
            waiting_clients: std::collections::HashMap::new(),
            pending_commands: std::collections::HashMap::new(),
            current_authority,
            workspace_trust,
            env_provider,
            session_keepalive,
        })
    }

    /// Get a handle to request shutdown
    pub fn shutdown_handle(&self) -> Arc<AtomicBool> {
        self.shutdown.clone()
    }

    /// Get the socket paths
    pub fn socket_paths(&self) -> &SocketPaths {
        self.listener.paths()
    }

    /// Access the editor instance (available after initialize_editor).
    pub fn editor(&self) -> Option<&Editor> {
        self.editor.as_ref()
    }

    /// Mutable access to the editor instance (available after initialize_editor).
    pub fn editor_mut(&mut self) -> Option<&mut Editor> {
        self.editor.as_mut()
    }

    /// Run the editor server main loop
    pub fn run(&mut self) -> io::Result<()> {
        tracing::info!("Editor server starting for {:?}", self.config.working_dir);

        // Bind this process's local control socket, exactly as the TUI
        // (main.rs) and GUI (gui::run) paths do.
        // The daemon hosts embedded terminals of its own, and the spawner
        // advertises `FRESH_SESSION` to them only when this socket is bound
        // (`local_control::local_session_id()`). Without it a terminal opened
        // in a daemon-backed editor — which is *every* terminal once
        // Orchestrator mode is on, since a bare `fresh` hands the launch to
        // the shared daemon — got `FRESH_BIN` but no `FRESH_SESSION`, so a
        // nested `fresh FILE` opened a second editor in the terminal instead
        // of forwarding to the parent, and `fresh --cmd …` reported "not
        // inside a Fresh session". Agent terminals were unaffected because
        // `agent_command_env` calls `start()` itself; plain ones never did.
        // Best-effort, like every other caller: on failure the daemon still
        // serves, and nested launches open inline.
        if let Err(e) = crate::session_daemon::local_control::start() {
            tracing::warn!("Local control socket unavailable: {}", e);
        }

        let mut next_client_id = 1u64;
        let mut needs_render = true;
        let mut last_render = Instant::now();
        const FRAME_DURATION: Duration = Duration::from_millis(16); // 60fps

        // Poll every 5ms for a second after any activity, so replies to a
        // keystroke land promptly; once idle, once a frame.
        const ACTIVE_POLL: Duration = Duration::from_millis(5);
        const ACTIVE_WINDOW: Duration = Duration::from_secs(1);
        let mut last_activity = Instant::now();
        let mut periodic_deadline: Option<Instant> = None;

        loop {
            // Check for shutdown
            if self.shutdown.load(Ordering::SeqCst) {
                tracing::info!("Shutdown requested");
                break;
            }

            // Check idle timeout.
            if let Some(timeout) = self.config.idle_timeout {
                if self.clients.is_empty() && self.last_client_activity.elapsed() > timeout {
                    tracing::info!("Idle timeout reached, shutting down");
                    break;
                }
            }

            // Drain nested-forward requests (file/dir opens from a `fresh` run
            // in an embedded terminal, and the `fresh --cmd` command channel)
            // before anything else, exactly like the TUI loop (main.rs), the
            // GUI tick (gui::EditorApp::tick). The daemon hosts terminals of
            // its own, so an agent workspace spawned in one gets a
            // `FRESH_SESSION` / `FRESH_CMD_TOKEN` pointing at the in-process
            // control socket. Without this drain the request reached the
            // editor thread's queue and stayed there: the handler thread parked
            // on a reply that never came and `fresh --cmd cmd list` hung in the
            // agent's terminal. Cheap no-op until the socket is bound; never
            // blocks.
            if let Some(ref mut editor) = self.editor {
                if crate::session_daemon::local_control::pump(editor) {
                    needs_render = true;
                }
            }

            // Accept new connections
            tracing::trace!("[server] main loop: calling accept()");
            match self.listener.accept() {
                Ok(Some(conn)) => {
                    // Get current cursor style from editor if it exists, otherwise from config
                    let cursor_style = self
                        .editor
                        .as_ref()
                        .map(|e| e.config().editor.cursor_style)
                        .unwrap_or(self.config.editor_config.editor.cursor_style);
                    match self.handle_new_connection(conn, next_client_id, cursor_style) {
                        Ok(client) => {
                            tracing::info!("Client {} connected", client.id);

                            // Initialize the editor on the first-ever client;
                            // otherwise the new terminal joins the shared-grid
                            // fit like any other viewport.
                            if self.editor.is_none() {
                                self.term_size = client.term_size;
                                self.initialize_editor()?;
                                self.clients.push(client);
                            } else {
                                self.clients.push(client);
                                if self.recompute_term_size() {
                                    self.update_terminal_size()?;
                                }
                            }
                            // Note: full redraw is handled via client.needs_full_render flag

                            self.last_client_activity = Instant::now();
                            next_client_id += 1;
                            needs_render = true;
                        }
                        Err(e) => {
                            tracing::warn!("Failed to complete handshake: {}", e);
                        }
                    }
                }
                Ok(None) => {}
                Err(e) => {
                    tracing::error!("Accept error: {}", e);
                }
            }

            // Process client messages and get input events
            tracing::trace!("[server] main loop: calling process_clients");
            let (input_events, resize_occurred, input_source) = self.process_clients()?;
            if let Some(idx) = input_source {
                self.last_input_client = Some(idx);
            }
            // A terminal owed a bidi switch (it said its name, or the
            // setting changed) gets it with a frame.
            if self
                .clients
                .iter()
                .any(ConnectedClient::owes_deliverable_bidi_switch)
            {
                needs_render = true;
            }
            if !input_events.is_empty() {
                tracing::debug!(
                    "[server] process_clients returned {} events",
                    input_events.len()
                );
            }

            // A quit is a quit; the editor is never rebuilt.
            if let Some(ref editor) = self.editor {
                if editor.should_quit() {
                    tracing::info!("Editor requested quit");
                    self.shutdown.store(true, Ordering::SeqCst);
                    continue;
                }
            }

            // Check if client should detach (keep server running)
            let detach_requested = self
                .editor
                .as_ref()
                .map(|e| e.should_detach())
                .unwrap_or(false);
            if detach_requested {
                // Detach only the client that triggered it (via last input)
                if let Some(idx) = self.last_input_client.take() {
                    if idx < self.clients.len() {
                        tracing::info!("Client {} requested detach", self.clients[idx].id);
                        let client = self.clients.remove(idx);
                        let teardown = terminal_teardown_sequences(client.bidi_applied);
                        // Best-effort: client may already be disconnected
                        #[allow(clippy::let_underscore_must_use)]
                        let _ = client.data_writer.try_write(&teardown);
                        let quit_msg = serde_json::to_string(&ServerControl::Quit {
                            reason: "Detached".to_string(),
                        })
                        .unwrap_or_default();
                        // Best-effort: client may already be disconnected
                        #[allow(clippy::let_underscore_must_use)]
                        let _ = client.conn.write_control(&quit_msg);
                    }
                } else {
                    // Fallback: if we can't determine which client, detach all
                    tracing::info!("Detach requested but no input source, detaching all");
                    self.disconnect_all_clients("Detached")?;
                }
                // Reset the detach flag
                if let Some(ref mut editor) = self.editor {
                    editor.clear_detach();
                }
                continue;
            }

            // Only this client's explicit Resumed message may re-arm its
            // terminal. Other clients and queued Resize messages can cause
            // renders before it has processed SuspendClient.
            let suspend_requested = self
                .editor
                .as_mut()
                .map(|e| e.take_suspend_request())
                .unwrap_or(false);
            if suspend_requested {
                if let Some(idx) = self.last_input_client {
                    if idx < self.clients.len() {
                        let client_id = self.clients[idx].id;
                        tracing::info!("Client {} requested suspend", client_id);
                        let suspend_msg = serde_json::to_string(&ServerControl::SuspendClient)
                            .unwrap_or_default();
                        // Best-effort: client may already be disconnected
                        #[allow(clippy::let_underscore_must_use)]
                        let _ = self.clients[idx].conn.write_control(&suspend_msg);
                        // A client that cannot suspend (the Windows relay)
                        // logs the request and keeps its terminal as it is,
                        // so it is neither withheld from nor set up again,
                        // and its bidi setup still stands.
                        //
                        // `SuspendClient` goes out above whatever the phase
                        // says, as it did before: a client that does not stop
                        // on it is the case this guard is for. A waiting
                        // client refuses the phase change where the old
                        // `suspended` flag would have taken it — it sends no
                        // input, so it is never `last_input_client` and never
                        // reaches here.
                        if self.clients[idx].can_suspend && self.clients[idx].render.phase.suspend()
                        {
                            self.clients[idx].note_terminal_kept_its_own_bidi();
                        }
                    }
                } else {
                    tracing::warn!("Suspend requested but no input source; ignoring");
                }
                continue;
            }

            if self.note_terminal_count() {
                needs_render = true;
            }

            // Handle resize
            if resize_occurred {
                self.recompute_term_size();
                self.update_terminal_size()?;
                needs_render = true;
            }

            // Process input events
            if !input_events.is_empty() {
                self.last_client_activity = Instant::now();
                for event in crate::session_daemon::input_parser::coalesce_motion(input_events) {
                    if self.handle_event(event)? {
                        needs_render = true;
                    }
                }
            }

            // Shared per-iteration housekeeping (async messages, timers,
            // plugin timers, auto-save, recovery save) — see
            // `run_editor_tick`.
            if self.run_editor_tick() {
                needs_render = true;
            }

            if let Some(ref mut editor) = self.editor {
                // Answer script callers whose script has now settled: what
                // the script returned becomes the reply's `output` (what
                // `fresh --cmd script run` prints).
                let settled = {
                    let pending = &self.pending_commands;
                    command_access::take_completed_where(|id| pending.contains_key(&id))
                };
                for outcome in settled {
                    let Some(client_id) = self.pending_commands.remove(&outcome.request_id) else {
                        continue;
                    };
                    if let Some(client) = self.clients.iter_mut().find(|c| c.id == client_id) {
                        let msg = serde_json::to_string(&ServerControl::ScriptResult {
                            ok: outcome.ok,
                            error: outcome.error,
                            output: outcome.output,
                        })
                        .unwrap_or_default();
                        #[allow(clippy::let_underscore_must_use)]
                        let _ = client.conn.write_control(&msg);
                    }
                }

                // Process completed --wait operations
                for wait_id in editor.take_completed_waits() {
                    if let Some(client_id) = self.waiting_clients.remove(&wait_id) {
                        // Find the client and send WaitComplete
                        if let Some(client) = self.clients.iter_mut().find(|c| c.id == client_id) {
                            let msg = serde_json::to_string(&ServerControl::WaitComplete)
                                .unwrap_or_default();
                            #[allow(clippy::let_underscore_must_use)]
                            let _ = client.conn.write_control(&msg);
                            client.render.phase.wait_completed();
                        }
                    }
                }

                // Send pending clipboard data to clients via control message
                if let Some(cb) = editor.take_pending_clipboard() {
                    let msg = serde_json::to_string(&ServerControl::SetClipboard {
                        text: cb.text,
                        use_osc52: cb.use_osc52,
                        use_system_clipboard: cb.use_system_clipboard,
                    })
                    .unwrap_or_default();
                    for client in &mut self.clients {
                        #[allow(clippy::let_underscore_must_use)]
                        let _ = client.conn.write_control(&msg);
                    }
                }

                // Active animations force a render every FRAME_DURATION so
                // the slide settles on its own. Without this the loop only
                // ticks when an external event (input, resize, async
                // message) flips `needs_render`, so under tmux a buffer
                // switch paints its first frame and then freezes mid-slide
                // until the user nudges the terminal. Mirrors the direct
                // (non-server) loop in `main.rs`.
                // Same for a wheel gesture still walking its lines: each
                // frame hands over the next one, so without this a
                // multi-line notch would stop part-way through.
                if editor.active_window().animations.is_active()
                    || editor.active_window_mut().animations.take_settle_frame()
                    || editor.has_pending_wheel_scroll()
                    || editor.has_drag_autoscroll()
                {
                    needs_render = true;
                }

                // **Everything else that owes a frame at a time, from the one
                // place that knows.** The two conditions above are a
                // hand-copied subset of `next_periodic_redraw_deadline`, which
                // the TUI (`main.rs`) and the web loop both wait on — so every
                // other time-driven effect simply did not happen here until
                // some input forced a frame. The occurrence highlight is how
                // that showed: its debounce is applied inside a render, the
                // daemon renders only on events, and so the highlight for the
                // word under the cursor waited for the next keystroke and
                // then jumped, which reads as a flicker while typing. The LSP
                // spinner and the async-paste fallback had the same hole.
                periodic_deadline = editor.next_periodic_redraw_deadline();
                if periodic_deadline.is_some_and(|deadline| Instant::now() >= deadline) {
                    needs_render = true;
                }
            }

            if needs_render {
                last_activity = Instant::now();
            }

            // Render and broadcast if needed.
            if needs_render && last_render.elapsed() >= FRAME_DURATION {
                // The budget runs from the frame's start, as in the
                // in-process loop: a frame every FRAME_DURATION, not every
                // FRAME_DURATION plus the time one takes.
                last_render = Instant::now();
                self.render_and_broadcast()?;
                // A client whose setup frame did not fit in its output buffer
                // still owes it; try again next frame rather than waiting for
                // some unrelated event.
                needs_render = self
                    .clients
                    .iter()
                    .any(ConnectedClient::owes_deliverable_setup);
            }

            let mut wait = if last_activity.elapsed() < ACTIVE_WINDOW {
                ACTIVE_POLL
            } else {
                FRAME_DURATION
            };
            if let Some(deadline) = periodic_deadline {
                // A deadline already due waits for the frame it owes, not 0.
                let until_frame = FRAME_DURATION.saturating_sub(last_render.elapsed());
                wait = wait.min(
                    deadline
                        .saturating_duration_since(Instant::now())
                        .max(until_frame),
                );
            }
            std::thread::sleep(wait.max(Duration::from_millis(1)));
        }

        // The same shutdown sequence as the normal (non-daemon) exit path in
        // run_event_loop_common — see `Editor::persist_on_exit`.
        if let Some(ref mut editor) = self.editor {
            // Each failure is logged inside; none blocks shutdown.
            if let Err(e) = editor.persist_on_exit(true) {
                tracing::debug!("Shutdown persistence incomplete: {e}");
            }
        }

        // Clean shutdown
        self.disconnect_all_clients("Server shutting down")?;

        Ok(())
    }

    /// The size the shared editor renders at: the terminal that sizes the
    /// session (see [`Self::sizing_client`]). Browsers do not constrain it —
    /// each lays out its own views at its own size.
    ///
    /// Returns whether the size actually moved (the caller then pushes it into
    /// the capture backend and the editor via `update_terminal_size`).
    fn recompute_term_size(&mut self) -> bool {
        let fit: Option<TermSize> = self.sizing_client().map(|c| c.term_size);
        match fit {
            Some(t) if t != self.term_size => {
                self.term_size = t;
                true
            }
            _ => false,
        }
    }

    /// The terminal the session is sized for: the one last used (see
    /// `size_owner`), else the oldest attached.
    ///
    /// Terminals do not share a size, and one grid is drawn for all of them,
    /// so one of them has to win. It used to be the first to attach, for as
    /// long as it stayed attached — so with Fresh left open on a Linux VT, a
    /// desktop terminal attached to the same session was drawn at the VT's
    /// size and resizing its window did nothing (#3517). The terminal in use
    /// is the one whose size matters; the others get its grid until they are
    /// used in turn, the way tmux's `window-size latest` behaves.
    fn sizing_client(&self) -> Option<&ConnectedClient> {
        self.size_owner
            .and_then(|id| self.clients.iter().find(|c| c.id == id))
            .or_else(|| self.clients.first())
    }

    /// Build the `Editor` from the current configuration and stored authority.
    fn build_editor_instance(&mut self) -> io::Result<(Editor, Terminal<CaptureBackend>)> {
        let backend = CaptureBackend::new(self.term_size.cols, self.term_size.rows);
        let terminal = Terminal::new(backend)
            .map_err(|e| io::Error::other(format!("Failed to create terminal: {}", e)))?;

        // The editor is constructed with the real authority it runs under, so
        // plugins and init.ts load against the correct backend from the first
        // tick — no post-construction swap. The authority already carries the
        // shared trust handle (every spawner holds it).
        let color_capability = ColorCapability::TrueColor; // Assume truecolor for now

        let mut editor = Editor::with_working_dir_opts(
            self.config.editor_config.clone(),
            self.term_size.cols,
            self.term_size.rows,
            Some(self.config.working_dir.clone()),
            self.config.workspace_server.clone(),
            self.config.dir_context.clone(),
            self.config.plugins_enabled,
            color_capability,
            // Move the boot connection into the editor, leaving a local placeholder.
            std::mem::replace(
                &mut self.current_authority,
                std::sync::Arc::new(crate::services::authority::Connection::plain(
                    crate::services::authority::Authority::local(
                        std::sync::Arc::clone(&self.workspace_trust),
                        std::sync::Arc::clone(&self.env_provider),
                    ),
                )),
            ),
            // Plugins load on the plugin thread and arrive through the async
            // bridge, as they do for an in-process launch, so the first frame
            // is not held back by them. Loading them inline kept a bare
            // `fresh` on a blank screen for the whole plugin load — over a
            // second on a fast machine and several on a slow one (#3517).
            // The lifecycle hooks `initialize_editor` fires queue behind the
            // loads on the same FIFO thread, so they still run after them.
            true,
            self.config.orchestrator_mode,
            // A daemon is a session, never a file launch: files reach it as
            // `OpenFiles` into whatever workspace it has.
            false,
        )
        .map_err(|e| io::Error::other(format!("Failed to create editor: {}", e)))?;

        // Auto-load init.ts via the same pipeline as the non-server entry
        // point, queued behind the plugin loads.
        editor.load_init_script_async(self.config.init_enabled);

        // Enable session mode - use hardware cursor only, no REVERSED software cursor
        editor.set_session_mode(true);

        // Only a *named* daemon scopes persistence to itself. An unnamed
        // working-directory daemon is the same editor state a direct-mode
        // `fresh` in that directory sees, so it must keep the per-directory
        // workspaces and recovery — handing the directory's basename over as if
        // it were a daemon name is what made `fresh -a` restore nothing: the
        // per-directory workspaces boot discovery had enumerated were then
        // looked up in a daemon-scoped store that nothing had ever written.
        editor.set_session_name(self.config.session_name.clone());

        // The status bar labels every daemon, named or not: its name, else the
        // directory it serves.
        let session_display_name = self.config.session_name.clone().unwrap_or_else(|| {
            // Use the directory name as a short display name for unnamed daemons
            self.config
                .working_dir
                .file_name()
                .and_then(|n| n.to_str())
                .map(|s| s.to_string())
                .unwrap_or_else(|| "session".to_string())
        });
        editor.set_session_display_name(Some(session_display_name));

        Ok((editor, terminal))
    }

    /// Initialize the editor on first client connection.
    ///
    /// Performs the full first-boot sequence: build editor, restore
    /// workspace (which brings back its unsaved work), start recovery
    /// session.
    pub fn initialize_editor(&mut self) -> io::Result<()> {
        let (mut editor, terminal) = self.build_editor_instance()?;

        // Restore workspace and recovery data (mirrors the standalone startup
        // path in handle_first_run_setup in main.rs), honouring
        // `editor.restore_previous_session` the same way.
        if editor.config().editor.restore_previous_session {
            let restored = editor.try_restore_workspace();
            editor.mark_active_window_focused();
            match restored {
                Ok(true) => {
                    tracing::info!("Session workspace restored successfully");
                }
                Ok(false) => {
                    tracing::debug!("No previous session workspace found");
                }
                Err(e) => {
                    tracing::warn!("Failed to restore session workspace: {}", e);
                }
            }
        } else {
            tracing::info!(
                "Skipping workspace restore: editor.restore_previous_session is disabled"
            );
            editor.mark_active_window_focused();
            // Session restore opted out, but unsaved work (modified files and
            // unnamed buffers with content) still comes back, as in main.rs.
            match editor.try_restore_hot_exit_buffers() {
                Ok(n) if n > 0 => {
                    tracing::info!(
                        "Restored {} hot-exit buffer(s) despite skipping session restore",
                        n
                    );
                }
                Ok(_) => {}
                Err(e) => {
                    tracing::warn!("Failed to restore hot-exit buffers: {}", e);
                }
            }
        }

        // Start the recovery session (periodic saves of dirty buffers)
        if let Err(e) = editor.start_recovery_session() {
            tracing::warn!("Failed to start recovery session: {}", e);
        }

        // Files named on the daemon's own command line (`fresh --web FILES…`).
        // Queued through the same path the `OpenFiles` control message uses, so
        // `file:line:col` and range/hover forms behave identically — and after
        // the restore, so an explicitly requested file ends up active.
        for req in &self.config.startup_files {
            editor.queue_file_open(
                PathBuf::from(&req.path),
                req.line,
                req.column,
                req.end_line,
                req.end_column,
                req.message.clone(),
                None,
            );
        }

        // The two startup lifecycle hooks, in the order the in-process path
        // fires them (main.rs): `plugins_loaded` once the registry and
        // init.ts are in, then `ready` once the workspace is restored and
        // the startup files are open.
        //
        // The daemon used to fire neither, which is not a small difference:
        // `ready` is where the Orchestrator opens its dock and the welcome
        // screen opens itself, so both were simply absent from every
        // `fresh -a` session while working in a directly-launched one. The
        // plugins were loaded and their commands worked — only the "we have
        // finished starting up" signal never came. Orchestrator mode is
        // daemon-only, so it would have inherited exactly that.
        //
        // `queue_file_open` above only queues; draining it here keeps the
        // in-process path's guarantee that a plugin branching on "is a real
        // file open?" sees the startup files rather than racing them.
        editor.fire_plugins_loaded_hook();
        editor.process_pending_file_opens();
        editor.fire_ready_hook();

        self.terminal = Some(terminal);
        self.editor = Some(editor);

        // Adopt the project's recorded trust decision (nothing is asked here).
        if let Some(editor) = self.editor.as_mut() {
            editor.anchor_workspace_trust();
        }

        tracing::info!(
            "Editor initialized with size {}x{}",
            self.term_size.cols,
            self.term_size.rows
        );

        Ok(())
    }

    /// Handle a new client connection
    /// Tell the editor when the number of terminals showing it changes: a
    /// `fresh` run in another terminal joins this editor, and what is typed
    /// in either goes to both, so each should be able to see that.
    fn note_terminal_count(&mut self) -> bool {
        let count = self.clients.len();
        if count == self.terminals_noted {
            return false;
        }
        let before = std::mem::replace(&mut self.terminals_noted, count);
        match self.editor.as_mut() {
            Some(editor) => {
                editor.note_terminals(before, count);
                true
            }
            None => false,
        }
    }

    fn handle_new_connection(
        &self,
        conn: ServerConnection,
        client_id: u64,
        cursor_style: crate::config::CursorStyle,
    ) -> io::Result<ConnectedClient> {
        // `accept` read the Hello, and answered one of another protocol
        // version itself
        let hello = conn.hello.clone();

        // Send server hello
        let session_id = self.config.session_name.clone().unwrap_or_else(|| {
            crate::workspace::encode_path_for_filename(&self.config.working_dir)
        });

        let server_hello = ServerHello::new(session_id);
        let response = serde_json::to_string(&ServerControl::Hello(server_hello))
            .map_err(|e| io::Error::other(e.to_string()))?;
        conn.write_control(&response)?;

        // Set sockets back to non-blocking
        // On Windows, don't toggle mode - named pipes don't support mode switching
        #[cfg(not(windows))]
        conn.control.set_nonblocking(true)?;

        // Send terminal setup sequences
        let mouse_hover_enabled = self.config.editor_config.editor.mouse_hover_enabled;
        let keyboard = self.keyboard_config();
        let bidi_terminal = crate::services::terminal_modes::BidiTerminal::detect(|name| {
            hello.env.get(name).cloned().flatten()
        });
        let bidi = crate::services::terminal_modes::BidiSetup::current(bidi_terminal);
        let setup = terminal_setup_sequences(mouse_hover_enabled, &keyboard, bidi);
        conn.write_data(&setup)?;
        // Ask how it draws images, where its environment leaves that open:
        // its answer comes with its input, and is kept with the client
        // (`client_graphics_reply`).
        if crate::services::terminal::GraphicsBackend::worth_asking(|name| {
            hello.env.get(name).cloned().flatten()
        }) {
            conn.write_data(crate::services::terminal::GRAPHICS_QUERY)?;
        }

        // Send cursor style (from editor if running, otherwise from config)
        conn.write_data(cursor_style.to_escape_sequence())?;

        tracing::debug!(
            "Client {} connected: {}x{}, TERM={:?}",
            client_id,
            hello.term_size.cols,
            hello.term_size.rows,
            hello.term()
        );

        // Create background writer for non-blocking render output
        let data_writer = ClientDataWriter::new(conn.data.clone(), client_id);

        Ok(ConnectedClient {
            conn,
            data_writer,
            term_size: hello.term_size,
            env: hello.env,
            id: client_id,
            input_parser: ClientInputParser::new(),
            // The setup sequences were just written above, so the client is
            // attached rather than owed them; the first frame is a whole
            // screen.
            render: RenderState::attached(),
            can_suspend: hello.can_suspend,
            gpm_pointer: false,
            cell_px: None,
            graphics_probe: Default::default(),
            bidi_terminal,
            bidi_applied: bidi,
            control_buf: Vec::new(),
            cmd_token: hello.cmd_token,
        })
    }

    /// Process messages from connected clients
    /// Returns (input_events, resize_occurred, index of client that provided input)
    fn process_clients(&mut self) -> io::Result<(Vec<Event>, bool, Option<usize>)> {
        let mut disconnected = Vec::new();
        let mut input_source_client: Option<usize> = None;
        let mut input_events = Vec::new();
        let mut resize_occurred = false;
        let mut control_messages: Vec<(usize, ClientControl)> = Vec::new();
        // The last terminal this pass that was used, and so takes over sizing
        // the session (see `sizing_client`).
        let mut claimed_by: Option<u64> = None;

        for (idx, client) in self.clients.iter_mut().enumerate() {
            // Read from data socket
            let mut buf = [0u8; 4096];
            let mut data_eof = false;
            tracing::trace!("[server] reading from client {} data socket", client.id);
            match client.conn.read_data(&mut buf) {
                Ok(0) => {
                    tracing::debug!("[server] Client {} data stream closed (EOF)", client.id);
                    // Don't disconnect waiting clients on data EOF - they're not sending data
                    if client.render.phase.wait_id().is_none() {
                        disconnected.push(idx);
                    }
                    data_eof = true;
                    // Don't continue - still need to check control socket for pending messages
                }
                Ok(n) => {
                    tracing::debug!(
                        "[server] Client {} read {} bytes from data socket",
                        client.id,
                        n
                    );
                    let mut events = client.input_parser.parse(&buf[..n]);
                    // Answers to the graphics query are about this client's
                    // terminal, not input: keep them with the client.
                    events.retain(|event| !client_graphics_reply(client, event));
                    tracing::debug!(
                        "[server] Client {} parsed {} events",
                        client.id,
                        events.len()
                    );
                    if !events.is_empty() {
                        input_source_client = Some(idx);
                    }
                    if events.iter().any(claims_session_size) {
                        claimed_by = Some(client.id);
                    }
                    input_events.extend(events);
                }
                Err(e) if e.kind() == io::ErrorKind::WouldBlock => {
                    // No data available
                }
                Err(e) => {
                    tracing::warn!("[server] Client {} data read error: {}", client.id, e);
                    disconnected.push(idx);
                    data_eof = true;
                    // Don't continue - still need to check control socket for pending messages
                }
            }
            let _ = data_eof; // Suppress unused warning

            // A lone trailing `ESC` is ambiguous until the next byte says
            // whether it was the Escape key or the head of a sequence. The
            // socket read above is non-blocking, so nothing else in this loop
            // ever decides that — resolve it here once the grace window has
            // passed with no continuation, or Escape never registers at all
            // (sinelaw/fresh#2810).
            let flushed = client.input_parser.flush_idle(Instant::now());
            if !flushed.is_empty() {
                input_source_client = Some(idx);
                claimed_by = Some(client.id);
                input_events.extend(flushed);
            }

            // Check control socket
            // On Windows, don't toggle nonblocking mode - it fails on named pipes
            // Best-effort: nonblocking mode for control socket polling
            #[cfg(not(windows))]
            #[allow(clippy::let_underscore_must_use)]
            let _ = client.conn.control.set_nonblocking(true);

            // Drain whatever the control socket holds into this client's
            // buffer, then take every complete newline-delimited message.
            // Reading one line through a fresh `BufReader` per pass (as this
            // did on unix) dropped every message buffered past the first: a
            // client that sends `OpenFiles` and then `Resize` straight after
            // lost the `Resize`. A partial trailing message stays buffered
            // for the next pass.
            let mut chunk = [0u8; 4096];
            loop {
                match client.conn.control.try_read(&mut chunk) {
                    Ok(0) => {
                        tracing::debug!("Client {} control stream closed (EOF)", client.id);
                        disconnected.push(idx);
                        break;
                    }
                    Ok(n) => client.control_buf.extend_from_slice(&chunk[..n]),
                    Err(e) if e.kind() == io::ErrorKind::WouldBlock => break,
                    Err(e) => {
                        tracing::warn!("Client {} control read error: {}", client.id, e);
                        break;
                    }
                }
            }
            while let Some(pos) = client.control_buf.iter().position(|&b| b == b'\n') {
                let line: Vec<u8> = client.control_buf.drain(..=pos).collect();
                let Ok(line) = std::str::from_utf8(&line) else {
                    continue;
                };
                if line.trim().is_empty() {
                    continue;
                }
                if let Ok(msg) = serde_json::from_str::<ClientControl>(line) {
                    control_messages.push((idx, msg));
                }
            }
        }

        // Process control messages
        if !control_messages.is_empty() {
            tracing::debug!(
                "[server] Processing {} control messages",
                control_messages.len()
            );
        }
        for (idx, msg) in control_messages {
            tracing::debug!("[server] Control message from client {}: {:?}", idx, msg);
            // Always process Quit, even from disconnected clients
            if let ClientControl::Quit = msg {
                tracing::info!("Client requested quit, shutting down");
                self.shutdown.store(true, Ordering::SeqCst);
                continue;
            }

            // Always process OpenFiles / OpenWindow - they're one-shot
            // commands from clients that disconnect immediately
            if let ClientControl::OpenFiles { .. } | ClientControl::OpenWindow { .. } = msg {
                // Fall through to process it
            } else if disconnected.contains(&idx) {
                // Skip other messages from disconnected clients
                continue;
            }

            match msg {
                ClientControl::Hello(_) => {
                    tracing::warn!("Unexpected Hello from client");
                }
                ClientControl::Resumed => {
                    if let Some(client) = self.clients.get_mut(idx) {
                        // Ignore duplicates: another setup would push kitty
                        // flags twice for just one suspend teardown.
                        if client.render.resumed() {
                            resize_occurred = true; // force a fresh full paint
                        }
                    }
                }
                ClientControl::Resize { cols, rows } => {
                    if let Some(client) = self.clients.get_mut(idx) {
                        client.term_size = TermSize::new(cols, rows);
                        // A terminal being resized is a terminal in use, so it
                        // takes over sizing the session; the main loop
                        // recomputes the shared grid from it. A client
                        // also sends one as it starts relaying, which is how a
                        // newly attached terminal gets the session fitted to
                        // it while a one-shot `fresh FILE` client does not.
                        claimed_by = Some(client.id);
                        resize_occurred = true;
                    }
                }
                ClientControl::CellSize { width, height } => {
                    if let Some(client) = self.clients.get_mut(idx) {
                        client.cell_px = Some((width, height));
                        resize_occurred = true; // images re-laid out
                    }
                }
                ClientControl::GpmPointer => {
                    if let Some(client) = self.clients.get_mut(idx) {
                        client.gpm_pointer = true;
                        resize_occurred = true; // repaint with the pointer
                    }
                }
                ClientControl::Ping => {
                    if let Some(client) = self.clients.get_mut(idx) {
                        let pong = serde_json::to_string(&ServerControl::Pong).unwrap_or_default();
                        // Best-effort pong reply
                        #[allow(clippy::let_underscore_must_use)]
                        let _ = client.conn.write_control(&pong);
                    }
                }
                ClientControl::Detach => {
                    tracing::info!("Client {} detached", idx);
                    disconnected.push(idx);
                }
                ClientControl::OpenFiles { files, wait } => {
                    if let Some(ref mut editor) = self.editor {
                        // Assign a wait_id if --wait was requested
                        let wait_id = if wait {
                            let id = self.next_wait_id;
                            self.next_wait_id += 1;
                            Some(id)
                        } else {
                            None
                        };

                        let file_count = files.len();
                        for (i, file_req) in files.iter().enumerate() {
                            let path = std::path::PathBuf::from(&file_req.path);
                            tracing::debug!(
                                "Queuing file open: {:?} line={:?} col={:?} end_line={:?} end_col={:?} message={:?}",
                                path,
                                file_req.line,
                                file_req.column,
                                file_req.end_line,
                                file_req.end_column,
                                file_req.message,
                            );
                            // Only the last file gets the wait_id (it's the one that will be active)
                            let file_wait_id = if i == file_count - 1 { wait_id } else { None };
                            editor.queue_file_open(
                                path,
                                file_req.line,
                                file_req.column,
                                file_req.end_line,
                                file_req.end_column,
                                file_req.message.clone(),
                                file_wait_id,
                            );
                        }

                        // Track the waiting client
                        if let Some(wait_id) = wait_id {
                            // A viewer is an attached terminal (a client that
                            // is not itself waiting on a file).
                            let viewed = self
                                .clients
                                .iter()
                                .enumerate()
                                .any(|(i, c)| i != idx && c.render.phase.wait_id().is_none());
                            if let Some(client) = self.clients.get_mut(idx) {
                                // Recorded whatever the phase, so the
                                // completion reaches the client even if it
                                // was in one that keeps the phase it has.
                                self.waiting_clients.insert(wait_id, client.id);
                                if !client.render.phase.wait_for(wait_id) {
                                    tracing::warn!(
                                        "Client {} asked to wait from {:?}; keeping that phase",
                                        client.id,
                                        client.render.phase
                                    );
                                }
                                if !viewed {
                                    tracing::info!(
                                        "OpenFiles --wait on a daemon with no viewer; telling the client"
                                    );
                                    let msg = serde_json::to_string(&ServerControl::NoViewer)
                                        .unwrap_or_default();
                                    // Best-effort: a client that is already gone
                                    // has nothing left to tell.
                                    #[allow(clippy::let_underscore_must_use)]
                                    let _ = client.conn.write_control(&msg);
                                }
                            }
                        }

                        resize_occurred = true; // Force re-render
                    }
                }
                ClientControl::OpenWindow { path } => {
                    if let Some(ref mut editor) = self.editor {
                        let path = std::path::PathBuf::from(path);
                        if path.is_absolute() {
                            let label = path
                                .file_name()
                                .map(|s| s.to_string_lossy().into_owned())
                                .unwrap_or_else(|| path.to_string_lossy().into_owned());
                            let id = editor.create_window_at(path, label);
                            editor.set_active_window(id);
                            // Same trust gate as a first launch in this folder.
                            editor.anchor_workspace_trust_for_opened_directory();
                            resize_occurred = true; // Force re-render
                        } else {
                            tracing::warn!(
                                "OpenWindow rejected: path must be absolute: {:?}",
                                path
                            );
                        }
                    }
                }
                ClientControl::RunScript { source } => {
                    let token = self.clients.get(idx).and_then(|c| c.cmd_token.clone());
                    let dispatch =
                        command_access::run_script(self.editor.as_mut(), token.as_deref(), &source);
                    match dispatch {
                        // Only a refusal settles here — a script that started
                        // answers for itself.
                        command_access::CommandDispatch::Settled { ok, error, output } => {
                            if let Some(client) = self.clients.get_mut(idx) {
                                let json = serde_json::to_string(&ServerControl::ScriptResult {
                                    ok,
                                    error,
                                    output,
                                })
                                .unwrap_or_default();
                                // Best-effort reply
                                #[allow(clippy::let_underscore_must_use)]
                                let _ = client.conn.write_control(&json);
                            }
                        }
                        // The script runs on the plugin thread and settles
                        // later; remember which client is waiting and answer it
                        // when the outcome comes back (see the drain in `run`).
                        // Same shape as `waiting_clients` for `--wait` opens.
                        command_access::CommandDispatch::Pending { request_id } => {
                            if let Some(client) = self.clients.get(idx) {
                                self.pending_commands.insert(request_id, client.id);
                            }
                            resize_occurred = true; // The script may change the view
                        }
                    }
                }
                ClientControl::Quit => unreachable!(), // Handled above
            }
        }

        // Check for clients with broken write pipes
        for (idx, client) in self.clients.iter().enumerate() {
            if client.data_writer.is_broken() && !disconnected.contains(&idx) {
                tracing::info!("Client {} write pipe broken, disconnecting", client.id);
                disconnected.push(idx);
            }
        }

        if let Some(id) = claimed_by {
            if self.size_owner != Some(id) {
                self.size_owner = Some(id);
                resize_occurred = true;
            }
        }

        // Deduplicate and sort for safe reverse removal
        disconnected.sort_unstable();
        disconnected.dedup();

        // Remove disconnected clients. Losing one changes the shared fit: if
        // it was the terminal sizing the session, the oldest remaining one
        // inherits that role and the grid has to be recomputed for it —
        // otherwise a survivor keeps being rendered at the dead client's size
        // and shows a clipped screen until it happens to send a resize. Flag it
        // like any other resize so the main loop refits and repaints; when the
        // fit turns out unchanged the recompute is a no-op and the clients just
        // get a fresh frame.
        if !disconnected.is_empty() {
            resize_occurred = true;
        }
        for idx in disconnected.into_iter().rev() {
            let client = self.clients.remove(idx);
            // Clean up --wait tracking if this client was waiting
            if let Some(wait_id) = client.render.phase.wait_id() {
                self.waiting_clients.remove(&wait_id);
                // Also clean up editor wait_tracking for this wait_id
                if let Some(ref mut editor) = self.editor {
                    editor.remove_wait_tracking(wait_id);
                }
            }
            // Best-effort teardown via the non-blocking writer
            let teardown = terminal_teardown_sequences(client.bidi_applied);
            let _ = client.data_writer.try_write(&teardown);
            tracing::info!("Client {} disconnected", client.id);
            // Invalidate input source if that client disconnected
            if input_source_client == Some(idx) {
                input_source_client = None;
            }
        }

        Ok((input_events, resize_occurred, input_source_client))
    }

    /// Update terminal size after resize
    fn update_terminal_size(&mut self) -> io::Result<()> {
        if let Some(ref mut terminal) = self.terminal {
            let backend = terminal.backend_mut();
            backend.resize(self.term_size.cols, self.term_size.rows);
        }

        if let Some(ref mut editor) = self.editor {
            editor.resize(self.term_size.cols, self.term_size.rows);
        }

        Ok(())
    }

    /// Handle an input event
    fn handle_event(&mut self, event: Event) -> io::Result<bool> {
        let Some(ref mut editor) = self.editor else {
            return Ok(false);
        };

        // The interactive wave animation runs until the user does anything:
        // the first key press or mouse activity dismisses it and is consumed
        // (it only stops the show, it doesn't also act on the editor). This
        // mirrors the local terminal loop in `main.rs` so the animation is
        // dismissable in daemon mode too.
        if editor.maybe_dismiss_wave_animation(&event) {
            return Ok(true);
        }

        match event {
            Event::Key(press) => {
                if crate::input::is_keystroke(press.kind) {
                    editor
                        .handle_key_press(press)
                        .map_err(|e| io::Error::other(e.to_string()))?;
                    Ok(true)
                } else {
                    Ok(false)
                }
            }
            Event::Mouse(mouse_event) => editor
                .handle_mouse(mouse_event)
                .map_err(|e| io::Error::other(e.to_string())),
            Event::Resize(w, h) => {
                editor.resize(w, h);
                Ok(true)
            }
            Event::Paste(text) => {
                // Mirror the local terminal loop (`Ev::Paste` in
                // app/lifecycle.rs): when a floating modal / dock owns the
                // keyboard, a client's bracketed paste belongs to its focused
                // text field, not the buffer underneath. Without this, pasting
                // into the New-Session dialog in daemon mode dumped the text
                // into the obscured buffer.
                if !editor.paste_bracketed_into_focused_panel(&text) {
                    editor.paste_text(text);
                }
                Ok(true)
            }
            Event::FocusGained => {
                editor.focus_gained();
                Ok(true)
            }
            // The client's terminal said its colors (asked in its setup).
            Event::Color(report) => {
                editor.host_color(report);
                Ok(true)
            }
            _ => Ok(false),
        }
    }

    /// One iteration of shared per-tick housekeeping, from the one place that
    /// has it: [`crate::app::editor_tick`] — the same function the TUI
    /// (`main.rs`), the GUI and the web loop call. Returns true if a render is
    /// owed.
    ///
    /// The daemon loop used to run a hand-copied subset of `editor_tick`
    /// (async messages, pending file opens, the mouse hover timer), so every
    /// check the subset missed simply never ran in a daemon session: plugin
    /// `setTimeout` / `setInterval` never fired, and — worse —
    /// `auto_recovery_save_dirty_buffers` never ran, so a daemon wrote
    /// `session.lock` at startup and then not one recovery chunk, losing every
    /// unsaved buffer on a crash (issue #3440). Calling the shared function
    /// means a check added for the direct loop cannot go missing here again.
    ///
    /// The only part that can't be shared is the full-redraw request: the
    /// daemon's own `Terminal` draws into a capture buffer, with no tty of its
    /// own to clear, so rather than clearing one it marks every attached client
    /// with the same `needs_full_render` a freshly connected client gets, and
    /// `render_and_broadcast` resets style state and clears on their behalf.
    fn run_editor_tick(&mut self) -> bool {
        let mut needs_render = false;
        let mut full_redraw_requested = false;

        if let Some(ref mut editor) = self.editor {
            match crate::app::editor_tick(editor, || {
                full_redraw_requested = true;
                Ok(())
            }) {
                Ok(owes_frame) => needs_render = owes_frame,
                // Can't currently happen — the only `?` inside `editor_tick`
                // is the callback above, which never fails — but a tick hiccup
                // must not tear down a daemon with clients attached, so log it
                // and carry on rather than propagating, the way the web loop
                // does.
                Err(e) => tracing::warn!("editor_tick error: {e}"),
            }
        }

        if full_redraw_requested {
            for client in &mut self.clients {
                client.render.owed.full_render = true;
            }
            needs_render = true;
        }

        needs_render
    }

    /// Render the editor and broadcast output to all clients
    /// Draw the editor's frame and send it to the attached terminals.
    /// Returns whether a frame was drawn (there is an editor and a backend).
    fn render_and_broadcast(&mut self) -> io::Result<bool> {
        // The pointer is drawn for a GPM console while it is the terminal in
        // use — as the in-process editor does on a console. Set every frame,
        // since it is a property of the active window and windows switch.
        let gpm_pointer = self.sizing_client().is_some_and(|c| c.gpm_pointer);
        // And in the colors that terminal can show, detected from the
        // environment its client sent, as an in-process editor detects its
        // own. Assuming truecolor everywhere turned a Linux console's
        // backgrounds black — the console keeps only each channel's top bit —
        // so selections, and anything else told apart by background, vanished.
        let colors = self.sizing_client().map(|c| {
            crate::view::color_support::ColorCapability::detect_from(|name| {
                c.env.get(name).cloned().flatten()
            })
        });
        let linux_console = self
            .sizing_client()
            .is_some_and(|c| c.term() == Some("linux"));
        // How the terminal in use shows terminal programs' images, from its
        // environment and cell size, as an in-process editor judges its own.
        let graphics = self
            .sizing_client()
            .map(|c| (c.env.clone(), c.cell_px, c.graphics_probe));
        // A client that comes back from a suspend has to be handed the same
        // setup a new connection gets: its teardown left the alternate screen,
        // stopped the mouse and popped the kitty keyboard flags.
        let keyboard = self.keyboard_config();
        let mouse_hover_enabled = self.config.editor_config.editor.mouse_hover_enabled;
        let cursor_style = self
            .editor
            .as_ref()
            .map(|e| e.config().editor.cursor_style)
            .unwrap_or(self.config.editor_config.editor.cursor_style);
        let Some(ref mut editor) = self.editor else {
            return Ok(false);
        };
        editor.set_gpm_active(gpm_pointer);
        editor.set_linux_console(linux_console);
        if let Some(colors) = colors {
            editor.set_color_capability(colors);
        }
        if let Some((env, cell_px, probe)) = graphics {
            editor
                .configure_client_terminal_graphics(|name| env.get(name).cloned().flatten(), probe);
            let (w, h) = cell_px.unwrap_or((0, 0));
            editor.graphics_host().set_cell_size(w, h);
        }

        let Some(ref mut terminal) = self.terminal else {
            return Ok(false);
        };

        // Check if any client needs a full render (e.g., newly connected).
        // Deliberately not `writable`: the daemon has no tty of its own, so
        // it clears and repaints for any client that is owed a whole screen,
        // reachable or not. See
        // `RenderState::owes_full_render_even_if_unreachable`.
        let any_needs_full = self
            .clients
            .iter()
            .any(|c| c.render.owes_full_render_even_if_unreachable());
        if any_needs_full {
            tracing::info!(
                "Full render requested for {} client(s)",
                self.clients
                    .iter()
                    .filter(|c| c.render.owed.full_render)
                    .count()
            );
            // Force full redraw by invalidating terminal state
            terminal.backend_mut().reset_style_state();
            // Best-effort terminal clear for full redraw
            #[allow(clippy::let_underscore_must_use)]
            let _ = terminal.clear();
            // A terminal just attached has none of the images yet (and a
            // clear removes them from the others): send them all again.
            editor.reset_terminal_images();
        }

        // Take any pending escape sequences (e.g., cursor style changes)
        let pending_sequences = editor.take_pending_escape_sequences();

        // Render to capture backend
        terminal
            .draw(|frame| editor.render(frame))
            .map_err(|e| io::Error::other(e.to_string()))?;
        // Several cursors: the frame drew them into its cells and hid the
        // hardware cursor — park it at the caret for the client's input
        // method and screen reader.
        if let Some(caret) = editor.hidden_caret() {
            terminal
                .set_cursor_position(caret)
                .map_err(|e| io::Error::other(e.to_string()))?;
        }

        // A client owed a full render (just attached, or resumed) missed the
        // change that set the current title.
        let changed_title = editor.take_pending_window_title();
        let title_for = |needs_full: bool| -> Option<&str> {
            changed_title
                .as_deref()
                .or_else(|| needs_full.then(|| editor.current_window_title()).flatten())
        };
        for client in &mut self.clients {
            if client.render.phase.terminal_is_the_clients_own() {
                continue;
            }
            if let Some(title) = title_for(client.render.owed.full_render) {
                let msg = serde_json::to_string(&ServerControl::SetTitle {
                    title: title.to_string(),
                })
                .unwrap_or_default();
                // Best-effort: client may already be disconnected
                #[allow(clippy::let_underscore_must_use)]
                let _ = client.conn.write_control(&msg);
            }
        }

        // Get the captured output, the terminals' images after the cells
        let mut output = terminal.backend_mut().take_buffer();
        output.extend(editor.take_graphics_output());

        // A client waiting to be given its terminal back has to hear from us
        // even when the frame itself is empty. Both of these ask the same
        // `writable` the broadcast below skips on, so nothing keeps the
        // frame alive for a client that frame cannot reach.
        let any_needs_setup = self
            .clients
            .iter()
            .any(ConnectedClient::owes_deliverable_setup);
        if output.is_empty()
            && pending_sequences.is_empty()
            && !any_needs_setup
            && !self
                .clients
                .iter()
                .any(ConnectedClient::owes_deliverable_bidi_switch)
        {
            return Ok(true);
        }

        // Broadcast to all clients via non-blocking writer threads. A client
        // the loop does not write to is skipped inside `send_frame`, by the
        // same `writable` the scans above ask.
        for client in &mut self.clients {
            client.send_frame(
                &pending_sequences,
                &output,
                mouse_hover_enabled,
                &keyboard,
                cursor_style,
            );
        }

        Ok(true)
    }

    /// The kitty keyboard flags a client's terminal is set up with: the
    /// `editor.keyboard_*` settings, from the editor if running, otherwise
    /// from config.
    fn keyboard_config(&self) -> crate::services::terminal_modes::KeyboardConfig {
        crate::services::terminal_modes::KeyboardConfig::from_editor_config(
            self.editor
                .as_ref()
                .map(|e| &e.config().editor)
                .unwrap_or(&self.config.editor_config.editor),
        )
    }

    /// Disconnect all clients
    fn disconnect_all_clients(&mut self, reason: &str) -> io::Result<()> {
        for client in &mut self.clients {
            let teardown = terminal_teardown_sequences(client.bidi_applied);
            // Best-effort: client may already be disconnected
            #[allow(clippy::let_underscore_must_use)]
            let _ = client.data_writer.try_write(&teardown);
            let quit_msg = serde_json::to_string(&ServerControl::Quit {
                reason: reason.to_string(),
            })
            .unwrap_or_default();
            // Best-effort: client may already be disconnected
            #[allow(clippy::let_underscore_must_use)]
            let _ = client.conn.write_control(&quit_msg);
        }
        self.clients.clear();
        Ok(())
    }
}

/// The bytes to write to one client now: the terminal setup and cursor shape
/// first when that client is coming back from a suspend, then the frame that
/// was just rendered.
///
/// A suspended client runs the teardown itself (it is the only side with a
/// real terminal in the foreground), which leaves the alternate screen, stops
/// mouse reporting and pops the kitty keyboard flags. None of that comes back
/// on its own, so the daemon re-sends exactly what a new connection gets.
fn client_output(
    setup: TerminalSetup,
    mouse_hover_enabled: bool,
    keyboard: &crate::services::terminal_modes::KeyboardConfig,
    bidi: crate::services::terminal_modes::BidiSetup,
    cursor_style: crate::config::CursorStyle,
    frame: &[u8],
) -> Vec<u8> {
    match setup {
        TerminalSetup::Ready => frame.to_vec(),
        TerminalSetup::Owed => {
            let mut out = terminal_setup_sequences(mouse_hover_enabled, keyboard, bidi);
            out.extend_from_slice(cursor_style.to_escape_sequence());
            out.extend_from_slice(frame);
            out
        }
    }
}

/// Whether an input event means its terminal is the one in use, and so takes
/// over sizing the session (see `EditorServer::sizing_client`).
///
/// Everything but bare pointer motion and losing focus: a pointer passing
/// over a window you are not using reports motion too, and two windows side
/// by side would otherwise trade the session's size back and forth under it.
/// Takes `event` into `client`'s graphics probe if it is its terminal's
/// answer to the graphics query; false for anything else.
fn client_graphics_reply(client: &mut ConnectedClient, event: &Event) -> bool {
    match event {
        Event::KittyGraphics(reply) => client.graphics_probe.kitty_reply(reply.id, reply.ok),
        Event::DeviceAttributes(attributes) => {
            let changed = client.graphics_probe.device_attributes(attributes);
            if changed {
                tracing::info!(
                    "Client {}'s terminal answered the graphics query: {:?}",
                    client.id,
                    client.graphics_probe.answer()
                );
            }
        }
        // Its name: which terminal it is, for its bidi handling. Sent to
        // it with the next frame (`render_and_broadcast`).
        Event::TerminalVersion(version) => {
            let terminal = crate::services::terminal_modes::BidiTerminal::from_version(version);
            tracing::info!(
                "Client {}'s terminal is {:?} (bidi: {:?})",
                client.id,
                version,
                terminal
            );
            if terminal != client.bidi_terminal
                && crate::services::terminal_modes::bidi_reordering()
                    == crate::config::BidiReordering::Auto
            {
                if let Some(note) = terminal.limitation() {
                    tracing::info!("{}", note);
                }
            }
            if terminal != client.bidi_terminal {
                // Repainted after the switch, which reaches it with the
                // next frame (`render_and_broadcast`).
                client.render.owed.full_render = true;
            }
            client.bidi_terminal = terminal;
        }
        _ => return false,
    }
    true
}

fn claims_session_size(event: &Event) -> bool {
    match event {
        Event::FocusLost => false,
        Event::Mouse(m) => !matches!(m.kind, crossterm::event::MouseEventKind::Moved),
        _ => true,
    }
}

/// What a client is owed on its next frame.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct FrameDebt {
    /// The whole screen rather than only what changed: the client has just
    /// attached or come back from a suspend, or a frame it missed left it
    /// out of date.
    full_render: bool,
    /// A frame to this client was dropped (its output buffer was full): it
    /// is owed a full render, asked for once a frame gets through again, so
    /// a client that stays behind doesn't make every frame a full one for
    /// everybody.
    lost_frame: bool,
}

/// Whether a client's next frame has to put its terminal back the way the
/// client's own suspend teardown left it: the alternate screen, mouse
/// reporting, the kitty keyboard flags and the cursor shape.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum TerminalSetup {
    /// The terminal is set up; the frame is the paint and nothing else.
    Ready,
    /// The frame has to carry the setup before anything is drawn into it.
    Owed,
}

/// Where a connected client is, as far as frames go.
///
/// The broadcast loop writes to `Attached` and `Resuming` and to nothing
/// else, and [`ClientPhase::writable`] is the one place that says so: the
/// loop's own skip, the work it then does, and the scans that arm a render
/// on a client's behalf all ask it. A new reason not to write to a client
/// is a variant here rather than a condition each of them has to remember.
/// The one scan that deliberately does not ask is
/// [`RenderState::owes_full_render_even_if_unreachable`], which is the
/// daemon's own capture terminal and says so where it is defined.
///
/// Those coming apart is a spin, not a cosmetic slip (#3603): the main
/// loop's `needs_render` is re-armed from those scans on every iteration
/// and cleared only by a render, so a debt the render skips keeps the
/// daemon drawing a frame every `FRAME_DURATION` and polling at
/// `ACTIVE_POLL` for as long as the client stays away.
///
/// What a client is owed is *not* in here. Every phase can carry any debt
/// — which is what `a_debt_survives_a_state_no_frame_reaches` pins — so the
/// debt is `ConnectedClient::owed` beside this, not a field repeated in
/// four variants. This models only what is genuinely exclusive.
#[derive(Debug)]
enum ClientPhase {
    /// Waiting for a `--wait` completion signal. Takes no frames: such a
    /// client reads its control socket and nothing else (`fresh --wait`
    /// never leaves that loop), so it neither sends input nor draws a
    /// frame.
    Waiting { wait_id: u64 },
    /// `SuspendClient` was sent and the client stopped. Takes no frames
    /// until it says `Resumed`.
    Suspended,
    /// Taking frames, its terminal set up.
    Attached,
    /// Taking frames, and the next one has to carry the terminal setup
    /// again, because the client's own suspend teardown undid it.
    Resuming,
}

impl ClientPhase {
    /// Whether the broadcast loop writes to a client in this phase, and what
    /// its next frame has to carry.
    ///
    /// This is the one definition of "the loop writes to this client".
    fn writable(&self) -> Option<TerminalSetup> {
        match self {
            ClientPhase::Attached => Some(TerminalSetup::Ready),
            ClientPhase::Resuming => Some(TerminalSetup::Owed),
            ClientPhase::Waiting { .. } | ClientPhase::Suspended => None,
        }
    }

    /// Whether the client has stopped and its terminal is its own again, so
    /// nothing of ours may go to that terminal — not a frame, and not a
    /// control message about it such as the window title.
    ///
    /// This is not [`Self::writable`]: a waiting client's terminal is still
    /// ours and still hears about the title, it simply draws no frames.
    fn terminal_is_the_clients_own(&self) -> bool {
        matches!(self, ClientPhase::Suspended)
    }

    /// The wait this client is on, if it is on one.
    fn wait_id(&self) -> Option<u64> {
        match self {
            ClientPhase::Waiting { wait_id } => Some(*wait_id),
            _ => None,
        }
    }

    /// This client is now waiting for `wait_id`. Returns whether it took the
    /// wait.
    ///
    /// Only an attached client does. A wait arrives on the data socket of
    /// the client that asked for it, and `fresh --wait` is a one-shot
    /// process of its own that does the handshake and then reads its
    /// control socket, so in practice it is always a freshly attached
    /// client that lands here. The guard is for the shapes that would
    /// otherwise be overwritten: a `Resuming` client's next frame still
    /// owes its terminal the setup, and a `Suspended` client's terminal is
    /// its own — facts that a bare assignment would drop, leaving a frame
    /// to reach a terminal that was never set up again. A client already on
    /// a wait keeps the wait it has.
    ///
    /// Refusing the phase does not drop the wait: the caller records it in
    /// `waiting_clients` either way, so the completion still reaches the
    /// client.
    fn wait_for(&mut self, wait_id: u64) -> bool {
        if !matches!(self, ClientPhase::Attached) {
            return false;
        }
        *self = ClientPhase::Waiting { wait_id };
        true
    }

    /// The wait this client was on has completed, so it takes frames again.
    fn wait_completed(&mut self) {
        if matches!(self, ClientPhase::Waiting { .. }) {
            *self = ClientPhase::Attached;
        }
    }

    /// The client has been told to suspend and can do it, so nothing more
    /// reaches it until it says `Resumed`. Returns whether it was in a
    /// phase that suspends at all: a waiting client is not, and cannot be
    /// (it sends no input, so it is never the client a suspend request came
    /// from).
    fn suspend(&mut self) -> bool {
        match self {
            ClientPhase::Attached | ClientPhase::Resuming => {
                *self = ClientPhase::Suspended;
                true
            }
            ClientPhase::Waiting { .. } | ClientPhase::Suspended => false,
        }
    }

    /// The client says it is back, so its next frame carries the setup its
    /// own teardown undid. Returns whether it was suspended: a duplicate
    /// `Resumed` must not push the kitty flags a second time for one
    /// suspend. The whole screen that comes with it is the caller's to
    /// mark, since the debt lives beside this.
    fn resumed(&mut self) -> bool {
        if !matches!(self, ClientPhase::Suspended) {
            return false;
        }
        *self = ClientPhase::Resuming;
        true
    }

    /// The setup a frame carried has reached the client's terminal.
    fn setup_delivered(&mut self) {
        if matches!(self, ClientPhase::Resuming) {
            *self = ClientPhase::Attached;
        }
    }
}

/// A connected client's render state: where it is as far as frames go, and
/// what it is owed there.
///
/// This is the whole of what used to be six independent `bool`s and a
/// `wait_id` on `ConnectedClient` (#4076). The phase is a [`ClientPhase`]
/// because its four states are genuinely exclusive; the debt is one
/// [`FrameDebt`] beside it because every phase can carry any debt, which is
/// what `a_debt_survives_a_phase_no_frame_reaches` pins.
#[derive(Debug)]
struct RenderState {
    phase: ClientPhase,
    owed: FrameDebt,
}

impl RenderState {
    /// A client whose terminal the server has just set up, owed its first
    /// whole screen.
    fn attached() -> Self {
        RenderState {
            phase: ClientPhase::Attached,
            owed: FrameDebt {
                full_render: true,
                lost_frame: false,
            },
        }
    }

    /// Whether the broadcast loop writes to this client, and what its next
    /// frame has to carry. See [`ClientPhase::writable`], which this is.
    fn writable(&self) -> Option<TerminalSetup> {
        self.phase.writable()
    }

    /// Whether this client is owed a full render, whether or not a frame
    /// can reach it to pay for one.
    ///
    /// This is not the question [`Self::writable`] answers, and nothing may
    /// arm a render from it. Only the daemon's own capture terminal asks: it
    /// has no tty to clear, so it clears and repaints on behalf of any
    /// client that is owed a whole screen. A waiting client's debt is
    /// counted here and paid by no frame — see #4076; closing that would
    /// change what the daemon draws, so it stands, named.
    fn owes_full_render_even_if_unreachable(&self) -> bool {
        !self.phase.terminal_is_the_clients_own() && self.owed.full_render
    }

    /// The client says it is back: its next frame carries the setup its own
    /// teardown undid, and the whole screen with it. Returns whether it was
    /// suspended, so a duplicate `Resumed` neither pushes the kitty flags a
    /// second time for one suspend nor re-arms a repaint for it.
    fn resumed(&mut self) -> bool {
        if !self.phase.resumed() {
            return false;
        }
        self.owed.full_render = true;
        true
    }
}

impl ConnectedClient {
    /// Whether this client is owed the terminal setup and a frame can carry
    /// it to it.
    fn owes_deliverable_setup(&self) -> bool {
        self.render.writable() == Some(TerminalSetup::Owed)
    }

    /// What this client's terminal should be told about bidi, from the
    /// setting and from the terminal itself: the intent, as against
    /// `bidi_applied`, which is only the cache of what it was last told.
    fn bidi_wanted(&self) -> crate::services::terminal_modes::BidiSetup {
        crate::services::terminal_modes::BidiSetup::current(self.bidi_terminal)
    }

    /// Whether this client's terminal was told something about bidi other
    /// than what the setting and its terminal now call for, and a frame can
    /// put that right.
    ///
    /// Suspending records that the client's own teardown handed its
    /// terminal its bidi back, which leaves a suspended client's cache
    /// differing from the intent for as long as it stays away; asking
    /// `writable` first is what keeps that out of the arming.
    fn owes_deliverable_bidi_switch(&self) -> bool {
        self.render.writable().is_some() && self.bidi_wanted() != self.bidi_applied
    }

    /// The client's own suspend teardown handed its terminal back whatever
    /// bidi that terminal does itself, so that is what the terminal now
    /// has. The setup sent once it says `Resumed` carries `bidi.enter()`,
    /// so no separate switch is queued for it.
    fn note_terminal_kept_its_own_bidi(&mut self) {
        self.bidi_applied.reordering = crate::config::BidiReordering::Terminal;
    }

    /// Write one rendered frame to this client, and nothing at all to a
    /// client the broadcast loop does not write to.
    ///
    /// This is the work the render-arming scans are armed for, and it asks
    /// the same [`ClientPhase::writable`] those scans ask. A phase they pass
    /// over is a `None` here that the loop cannot forget to handle.
    fn send_frame(
        &mut self,
        pending_sequences: &[u8],
        output: &[u8],
        mouse_hover_enabled: bool,
        keyboard: &crate::services::terminal_modes::KeyboardConfig,
        cursor_style: crate::config::CursorStyle,
    ) {
        // Its terminal's bidi handling, if the setting changed or the
        // terminal said its name since the last frame: what to send comes
        // from the state, and `bidi_applied` only says what the terminal
        // already has. A client owed its whole setup is handed
        // `bidi.enter()` inside that setup, so it takes no switch here.
        let bidi = self.bidi_wanted();
        let Self {
            render: RenderState { phase, owed },
            data_writer,
            bidi_applied,
            id,
            ..
        } = self;
        let Some(setup) = phase.writable() else {
            return;
        };
        let bidi_switch = match setup {
            TerminalSetup::Owed => Vec::new(),
            TerminalSetup::Ready => bidi_applied.switch_to(bidi),
        };
        *bidi_applied = bidi;

        // Combine pending sequences and output into a single frame
        let frame = [bidi_switch.as_slice(), pending_sequences, output].concat();

        // Re-arm this client's terminal before drawing into it. The
        // sequences go first, on the client's own stream, so the paint
        // lands on the alternate screen it has just re-entered.
        let frame = client_output(
            setup,
            mouse_hover_enabled,
            keyboard,
            bidi,
            cursor_style,
            &frame,
        );

        // Clear full render flag after sending
        owed.full_render = false;
        if frame.is_empty() {
            return;
        }
        if data_writer.try_write(&frame) {
            // Through again after a lost frame, whose cells and images it
            // never got: the next frame repaints everything.
            if std::mem::take(&mut owed.lost_frame) {
                owed.full_render = true;
            }
            // And its terminal now has the setup this frame carried.
            phase.setup_delivered();
        } else {
            tracing::warn!("Client {} output buffer full, dropping frame", id);
            owed.lost_frame = true;
            // The state stays `Resuming`: the next frame has to carry the
            // setup.
        }
    }

    /// Get the client's TERM environment variable
    pub fn term(&self) -> Option<&str> {
        self.env.get("TERM").and_then(|v| v.as_deref())
    }

    /// Check if the client supports truecolor
    #[allow(dead_code)]
    pub fn supports_truecolor(&self) -> bool {
        self.env
            .get("COLORTERM")
            .and_then(|v| v.as_deref())
            .map(|v| v == "truecolor" || v == "24bit")
            .unwrap_or(false)
    }
}

#[cfg(test)]
mod wave_dismiss_tests {
    //! Regression tests for issue #2530: the interactive wave animation must be
    //! dismissable in daemon (server) mode. The bug was that the server's input
    //! path (`handle_event`) forwarded the abort key straight to the editor and
    //! never cancelled the animation, so the wave could only be stopped by
    //! killing the process. These tests drive the real `handle_event` and assert
    //! the first key / mouse event consumes the input and stops the wave —
    //! matching the local terminal loop in `main.rs`.

    use super::{EditorServer, EditorServerConfig};
    use crate::config::Config;
    use crate::config_io::DirectoryContext;
    use crossterm::event::{
        KeyCode, KeyEvent, KeyModifiers, MouseButton, MouseEvent, MouseEventKind,
    };
    use fresh_input_parser::Event;
    use std::sync::Arc;
    use std::time::Duration;

    fn unique_session_name(prefix: &str) -> String {
        format!(
            "{}-{}-{}",
            prefix,
            std::process::id(),
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        )
    }

    /// Build a server with an initialized editor, ready to receive input.
    fn server_with_editor(prefix: &str) -> EditorServer {
        server_with_editor_config(prefix, Config::default())
    }

    /// Same, with a caller-supplied editor config.
    pub(super) fn server_with_editor_config(prefix: &str, editor_config: Config) -> EditorServer {
        let temp_dir = std::env::temp_dir().join(unique_session_name(prefix));
        std::fs::create_dir_all(&temp_dir).unwrap();
        let config = EditorServerConfig {
            working_dir: temp_dir.clone(),
            session_name: Some(unique_session_name(prefix)),
            idle_timeout: Some(Duration::from_secs(30)),
            editor_config,
            workspace_server: crate::workspace_server::editor_client::start_server(
                &DirectoryContext::for_testing(&temp_dir).data_dir,
            ),
            dir_context: DirectoryContext::for_testing(&temp_dir),
            plugins_enabled: false,
            init_enabled: false,
            orchestrator_mode: false,
            startup_authority: None,
            workspace_trust: Arc::new(
                crate::services::workspace_trust::WorkspaceTrust::permissive(),
            ),
            env_provider: Arc::new(crate::services::env_provider::EnvProvider::inactive()),
            session_keepalive: None,
            startup_files: Vec::new(),
        };
        let mut server = EditorServer::new(config).expect("EditorServer::new");
        server.initialize_editor().expect("initialize_editor");
        server
    }

    /// A bracketed paste from a client must land in the focused floating-panel
    /// text field, not in the buffer obscured behind the modal — the same
    /// routing the local terminal loop applies (`Ev::Paste` in
    /// app/lifecycle.rs). Regression: the daemon's `handle_event` called
    /// `paste_text` directly, so pasting into the New-Session dialog in an
    /// attached client dumped the text into the underlying buffer.
    #[test]
    fn bracketed_paste_routes_to_focused_panel_in_daemon_mode() {
        use std::collections::HashMap;

        let mut server = server_with_editor("paste-panel");
        let editor = server.editor_mut().expect("editor present");

        // Mount a centered floating panel whose focused widget is a Text
        // field — the minimal stand-in for the New-Workspace dialog. The
        // panel renders into its own (here: nonexistent) buffer, NOT the
        // active one, mirroring production; rendering into the active
        // buffer would make the leak assertion below see the panel's own
        // re-render of the pasted value.
        let panel_key = crate::widgets::PanelKey::new("test-plugin", 1);
        let buffer_id = crate::model::event::BufferId(9999);
        let spec = fresh_core::api::WidgetSpec::Text {
            elide: Default::default(),
            value: String::new(),
            cursor_byte: 0,
            focused: true,
            label: String::new(),
            placeholder: None,
            rows: 1,
            field_width: 0,
            max_visible_chars: 0,
            full_width: true,
            completions: Vec::new(),
            completions_visible_rows: 0,
            min_rows: 0,
            max_rows: 0,
            block_caret: false,
            sel_start: -1,
            sel_end: -1,
            label_width: 0,
            read_only: false,
            markdown: false,
            combo: false,
            key: Some("field".to_string()),
        };
        editor.widget_registry.mount(
            panel_key.clone(),
            buffer_id,
            spec,
            HashMap::new(),
            "field".to_string(),
            true,
            false,
            false,
        );
        editor.floating_widget_panel = Some(crate::app::FloatingWidgetState {
            panel_key: panel_key.clone(),
            width_pct: 50,
            height_pct: 50,
            placement: crate::app::PanelPlacement::Centered,
            focused: true,
            mode: None,
            scrollbar_zone_hovered: false,
            scrollbar_flash_until: None,
            fullscreen: false,
            fill: false,
            frameless: false,
            focus_marker: false,
            label_align: Default::default(),
            title: None,
            closable: false,
            hovered_widget_key: String::new(),
            hovered_item_key: String::new(),
            hovered_popup_row: String::new(),
        });

        let consumed = server
            .handle_event(Event::Paste("SERVER_PASTE".to_string()))
            .expect("handle_event");
        assert!(consumed, "a paste should request a re-render");

        let editor = server.editor().expect("editor present");
        let panel = editor
            .widget_registry
            .get(&panel_key)
            .expect("panel still mounted");
        match panel.instance_states.get("field") {
            Some(crate::widgets::WidgetInstanceState::Text { editor: text, .. }) => {
                assert_eq!(
                    text.value(),
                    "SERVER_PASTE",
                    "the paste must land in the focused Text widget"
                );
            }
            other => panic!(
                "focused field has no Text instance state: {:?}",
                other.is_some()
            ),
        }
        let buffer = editor.active_state().buffer.to_string().unwrap_or_default();
        assert!(
            !buffer.contains("SERVER_PASTE"),
            "the paste must not leak into the buffer behind the modal, got: {:?}",
            buffer
        );
    }

    /// A key press while the wave is running stops it and is consumed — it does
    /// not also get typed into the buffer.
    #[test]
    fn key_press_dismisses_wave_in_daemon_mode() {
        let mut server = server_with_editor("wave-key");

        let editor = server.editor_mut().expect("editor present");
        editor.trigger_wave_animation();
        assert!(
            editor.wave_animation_active(),
            "precondition: the wave should be running after triggering it"
        );

        let consumed = server
            .handle_event(Event::key(KeyEvent::new(
                KeyCode::Char('a'),
                KeyModifiers::empty(),
            )))
            .expect("handle_event");

        let editor = server.editor().expect("editor present");
        assert!(consumed, "the dismiss key should request a re-render");
        assert!(
            !editor.wave_animation_active(),
            "the wave must be dismissable by a key press in daemon mode (issue #2530)"
        );
        assert_eq!(
            editor.active_state().buffer.len(),
            0,
            "the dismiss key must be consumed, not inserted into the buffer"
        );
    }

    /// Mouse activity dismisses the wave too, mirroring the local loop.
    #[test]
    fn mouse_event_dismisses_wave_in_daemon_mode() {
        let mut server = server_with_editor("wave-mouse");

        let editor = server.editor_mut().expect("editor present");
        editor.trigger_wave_animation();
        assert!(editor.wave_animation_active(), "precondition: wave running");

        let consumed = server
            .handle_event(Event::Mouse(MouseEvent {
                kind: MouseEventKind::Down(MouseButton::Left),
                column: 1,
                row: 1,
                modifiers: KeyModifiers::empty(),
            }))
            .expect("handle_event");

        assert!(consumed, "the dismiss event should request a re-render");
        assert!(
            !server
                .editor()
                .expect("editor present")
                .wave_animation_active(),
            "the wave must be dismissable by mouse activity in daemon mode (issue #2530)"
        );
    }
}

#[cfg(test)]
mod editor_tick_tests {
    //! Regression tests for issue #3440: a daemon (server) session must run the
    //! same shared per-iteration housekeeping a directly-launched one does.
    //! The bug was that the daemon loop ran a hand-copied subset of
    //! `app::editor_tick` — async messages, pending file opens, the mouse hover
    //! timer — so every other check in it never ran in a daemon session. Plugin
    //! `setTimeout` / `setInterval` never fired, and
    //! `auto_recovery_save_dirty_buffers` never ran at all: the daemon wrote
    //! `session.lock` at startup and then not one recovery chunk, so a `kill
    //! -9` lost every unsaved buffer.
    //!
    //! These tests call `run_editor_tick` directly, so they cover what it does,
    //! not that the loop calls it — that wiring is what
    //! `daemon_loop_runs_editor_tick_so_a_dirty_buffer_gets_a_recovery_chunk`
    //! in `server/tests.rs` pins, by driving `run()` itself over real IPC.

    use super::wave_dismiss_tests::server_with_editor_config;
    use crate::config::Config;
    use crate::session_daemon::test_support::recovery_chunk_files;
    use crossterm::event::{KeyCode, KeyEvent, KeyModifiers};
    use fresh_input_parser::Event;

    /// Typing into an unsaved buffer in daemon mode must leave a recovery chunk
    /// on disk, exactly as it does in a directly-launched session. Before the
    /// fix the daemon never called `auto_recovery_save_dirty_buffers`, so the
    /// buffer existed only in the daemon's memory and a crash took it with it
    /// (issue #3440).
    #[test]
    fn recovery_save_runs_for_a_dirty_buffer_in_daemon_mode() {
        // The interval is a rate limit on a check that runs every tick; zero
        // means the first tick after the edit is allowed to write, so the test
        // doesn't have to wait out the 2s default.
        let mut editor_config = Config::default();
        editor_config.editor.auto_recovery_save_interval_secs = 0;

        let mut server = server_with_editor_config("recovery-tick", editor_config);
        let recovery_dir = server.config.dir_context.recovery_dir();

        // Type into the unnamed startup buffer — the `[No Name]*` case from the
        // report — through the daemon's real input path.
        for ch in "abc".chars() {
            server
                .handle_event(Event::key(KeyEvent::new(
                    KeyCode::Char(ch),
                    KeyModifiers::empty(),
                )))
                .expect("handle_event");
        }
        assert!(
            server
                .editor()
                .expect("editor present")
                .active_state()
                .buffer
                .is_modified(),
            "precondition: typing must leave the buffer dirty"
        );
        assert!(
            recovery_chunk_files(&recovery_dir).is_empty(),
            "precondition: nothing is saved before the first tick"
        );

        // One iteration of the daemon loop's shared housekeeping.
        server.run_editor_tick();

        assert!(
            !recovery_chunk_files(&recovery_dir).is_empty(),
            "the daemon loop must run the shared editor_tick, so an unsaved \
             buffer gets a recovery chunk (issue #3440); recovery dir {:?} \
             holds no *.chunk.* file",
            recovery_dir
        );
    }

    /// A full-redraw request has to be picked up and turned into client state,
    /// since the daemon has no tty of its own to clear. Before the fix nothing
    /// in the daemon ever called `take_full_redraw_request`, so a plugin- or
    /// theme-driven request was a silent no-op there.
    ///
    /// Consuming the flag is what this asserts; the `needs_full_render` fan-out
    /// it feeds would need connected clients, which no test here has. With none
    /// attached the request is correctly dropped once consumed.
    #[test]
    fn full_redraw_request_from_the_tick_is_absorbed_in_daemon_mode() {
        let mut server = server_with_editor_config("redraw-tick", Config::default());
        server
            .editor_mut()
            .expect("editor present")
            .request_full_redraw();

        server.run_editor_tick();

        assert!(
            !server
                .editor_mut()
                .expect("editor present")
                .take_full_redraw_request(),
            "the tick must have consumed the full-redraw request"
        );
    }
}

#[cfg(test)]
mod terminal_setup_on_resume_tests {
    //! A client's suspend teardown leaves the alternate screen, stops mouse
    //! reporting and pops the kitty keyboard flags. The daemon has to put all
    //! of that back on the client's next frame, or Ctrl+Shift+<letter> stops
    //! working after a Ctrl+Z / fg.

    use super::{client_output, ClientPhase, FrameDebt, RenderState, TerminalSetup};
    use crate::config::CursorStyle;
    use crate::services::terminal_modes::{sequences, BidiSetup, BidiTerminal, KeyboardConfig};

    /// The bidi setup a client's terminal is in, as the broadcast loop reads
    /// it off the client.
    fn bidi() -> BidiSetup {
        BidiSetup::current(BidiTerminal::default())
    }

    #[test]
    fn a_resumed_client_gets_the_setup_its_teardown_undid() {
        let keyboard = KeyboardConfig::default();
        let paint = b"painted frame";
        let out = client_output(
            TerminalSetup::Owed,
            true,
            &keyboard,
            bidi(),
            CursorStyle::Default,
            paint,
        );

        assert!(out.ends_with(paint), "the paint has to come last");
        assert!(
            out.starts_with(sequences::ENTER_ALTERNATE_SCREEN),
            "the alternate screen has to be back before anything is drawn into it"
        );
        assert!(
            keyboard.any_enabled(),
            "the default config asks for kitty flags"
        );
        let push = sequences::push_keyboard_enhancement(keyboard.to_flags());
        assert!(
            out.windows(push.len()).any(|w| w == push.as_slice()),
            "the kitty flags have to be pushed again, got {out:?}"
        );
        let cursor = CursorStyle::Default.to_escape_sequence();
        assert!(
            out.windows(cursor.len()).any(|w| w == cursor),
            "the cursor shape has to be restored too"
        );
    }

    #[test]
    fn a_client_that_did_not_suspend_gets_only_the_frame() {
        let keyboard = KeyboardConfig::default();
        assert_eq!(
            client_output(
                TerminalSetup::Ready,
                true,
                &keyboard,
                bidi(),
                CursorStyle::Default,
                b"x"
            ),
            b"x",
            "an ordinary frame must not carry setup sequences"
        );
    }

    /// The per-frame bidi switch is skipped for a client owed its whole
    /// setup (`render_and_broadcast`), because the setup carries
    /// `bidi.enter()` itself. Pin that, so the skip cannot quietly leave a
    /// resumed client's terminal reordering right-to-left text again.
    #[test]
    fn the_resume_setup_carries_the_clients_bidi() {
        let keyboard = KeyboardConfig::default();
        let bidi = BidiSetup {
            reordering: crate::config::BidiReordering::Editor,
            terminal: BidiTerminal::Plain,
        };
        let enter = bidi.enter();
        assert!(
            !enter.is_empty(),
            "this setup does tell the terminal something"
        );
        let out = client_output(
            TerminalSetup::Owed,
            true,
            &keyboard,
            bidi,
            CursorStyle::Default,
            b"x",
        );
        assert!(
            out.windows(enter.len()).any(|w| w == enter.as_slice()),
            "the setup has to carry the bidi the per-frame switch no longer sends, got {out:?}"
        );
    }

    /// With every keyboard setting off the server pushed nothing, so the setup
    /// it re-sends must not push anything either.
    #[test]
    fn a_setup_with_no_keyboard_flags_pushes_nothing() {
        let none = KeyboardConfig {
            disambiguate_escape_codes: false,
            report_event_types: false,
            report_alternate_keys: false,
            report_all_keys_as_escape_codes: false,
        };
        let out = client_output(
            TerminalSetup::Owed,
            true,
            &none,
            bidi(),
            CursorStyle::Default,
            b"x",
        );
        // The setup also asks the terminal for its name, which starts the same
        // way as a push but pushes nothing.
        let out = String::from_utf8_lossy(&out).replace("\x1b[>q", "");
        assert!(!out.contains("\x1b[>"), "got {out:?}");
    }

    /// A frame reaches only a client the broadcast loop writes to.
    ///
    /// This is the rule the loop's skip and every render-arming scan share.
    /// Letting them come apart is not a cosmetic slip: `needs_render` is
    /// re-armed from those scans on every iteration and cleared only by a
    /// render, so a debt the render skips keeps the daemon drawing a frame
    /// every `FRAME_DURATION` and polling at `ACTIVE_POLL` for as long as the
    /// client stays away. Suspending marks `bidi_applied` as the terminal
    /// having its bidi back, so a suspended client owes a switch the whole
    /// time it is gone — which is exactly such a debt.
    ///
    /// The spin itself cannot be seen from a test: it sends no bytes, because
    /// the loop skips the client, and the idle timeout needs `clients` empty,
    /// which a suspended client never leaves. The rule is what can be pinned.
    #[test]
    fn a_frame_reaches_only_a_client_the_loop_writes_to() {
        assert_eq!(
            ClientPhase::Attached.writable(),
            Some(TerminalSetup::Ready),
            "an attached client takes frames, and its terminal is set up"
        );
        assert_eq!(
            ClientPhase::Resuming.writable(),
            Some(TerminalSetup::Owed),
            "a resuming client takes frames, and the next one carries its setup"
        );
        assert_eq!(
            ClientPhase::Suspended.writable(),
            None,
            "a suspended client takes no frame, so it must not arm a render"
        );
        assert_eq!(
            ClientPhase::Waiting { wait_id: 7 }.writable(),
            None,
            "a waiting client takes no frame, so it must not arm a render"
        );
    }

    /// Suspending and coming back is a round trip through the phases, and a
    /// client comes back owed its whole screen and its terminal setup —
    /// which is what its own teardown undid.
    #[test]
    fn a_client_comes_back_owed_its_setup_and_its_screen() {
        let mut state = RenderState::attached();
        assert!(state.owed.full_render, "a new client is owed its screen");

        state.phase.setup_delivered();
        state.owed.full_render = false;
        assert_eq!(state.writable(), Some(TerminalSetup::Ready));

        assert!(state.phase.suspend(), "an attached client suspends");
        assert_eq!(state.writable(), None, "and then takes no frames");
        assert!(
            state.phase.terminal_is_the_clients_own(),
            "its terminal is its own, so not even a title goes to it"
        );

        assert!(state.resumed(), "it comes back on Resumed");
        assert_eq!(
            state.writable(),
            Some(TerminalSetup::Owed),
            "and its next frame carries the setup its teardown undid"
        );
        assert!(state.owed.full_render, "with the whole screen");

        state.owed.full_render = false;
        assert!(
            !state.resumed(),
            "a duplicate Resumed changes nothing, or one suspend would push \
             the kitty flags twice"
        );
        assert!(
            !state.owed.full_render,
            "and would re-arm a repaint for the same suspend"
        );

        state.phase.setup_delivered();
        assert_eq!(
            state.writable(),
            Some(TerminalSetup::Ready),
            "once the setup has reached its terminal it is attached again"
        );
    }

    /// A waiting client is one that reads its control socket and nothing
    /// else, so it never sends the input a suspend request comes from: it
    /// cannot be the client that is suspended, and `suspend` says so rather
    /// than losing the wait it is on.
    #[test]
    fn a_waiting_client_keeps_its_wait() {
        let mut phase = ClientPhase::Attached;
        assert!(phase.wait_for(7), "an attached client takes a wait");
        assert_eq!(phase.wait_id(), Some(7));
        assert!(
            !phase.suspend(),
            "a waiting client is not in a phase that suspends"
        );
        assert_eq!(phase.wait_id(), Some(7), "and keeps its wait");
        assert!(!phase.resumed(), "nor one that resumes");

        phase.wait_completed();
        assert_eq!(phase.wait_id(), None);
        assert_eq!(
            phase.writable(),
            Some(TerminalSetup::Ready),
            "a completed wait takes frames again"
        );
    }

    /// Only an attached client takes a wait. A bare assignment would drop
    /// what the other phases are: a resuming client's next frame still owes
    /// its terminal the setup, and a suspended client's terminal is its
    /// own — so a wait must not overwrite either, or a frame would reach a
    /// terminal that was never set up again.
    #[test]
    fn a_wait_does_not_overwrite_a_phase_that_owes_its_terminal() {
        let mut resuming = ClientPhase::Resuming;
        assert!(!resuming.wait_for(7), "a resuming client refuses the wait");
        assert_eq!(
            resuming.writable(),
            Some(TerminalSetup::Owed),
            "and still owes its terminal the setup"
        );

        let mut suspended = ClientPhase::Suspended;
        assert!(!suspended.wait_for(7), "a suspended client refuses it too");
        assert!(
            suspended.terminal_is_the_clients_own(),
            "and its terminal is still its own"
        );

        let mut waiting = ClientPhase::Waiting { wait_id: 7 };
        assert!(
            !waiting.wait_for(9),
            "a waiting client keeps the wait it has"
        );
        assert_eq!(waiting.wait_id(), Some(7));
    }

    /// What a client is owed survives the phases a frame cannot reach, so
    /// the screen it missed is painted once it can be reached again. That
    /// the debt is the same in every phase is why it is one field beside
    /// [`ClientPhase`] rather than a field in each of its variants.
    #[test]
    fn a_debt_survives_a_phase_no_frame_reaches() {
        let goes_away: [&dyn Fn(&mut ClientPhase); 2] = [
            &|phase: &mut ClientPhase| {
                assert!(phase.suspend());
            },
            &|phase: &mut ClientPhase| {
                assert!(phase.wait_for(7));
            },
        ];
        for away in goes_away {
            let mut state = RenderState::attached();
            state.phase.setup_delivered();
            state.owed.full_render = false;
            state.owed.lost_frame = true;
            away(&mut state.phase);
            assert_eq!(state.writable(), None);
            assert!(
                state.owed.lost_frame,
                "the frame it never got is still owed to it"
            );
        }
    }

    /// The one divergence this type leaves standing, named and pinned: the
    /// daemon has no tty of its own, so it clears and repaints for any
    /// client owed a whole screen, and a waiting client is counted there
    /// while no frame ever reaches it to clear the debt (#4076). Nothing
    /// may arm a render from this — the scans ask `writable`.
    #[test]
    fn the_capture_terminal_counts_a_debt_no_frame_pays() {
        let owed = FrameDebt {
            full_render: true,
            lost_frame: false,
        };
        let waiting = RenderState {
            phase: ClientPhase::Waiting { wait_id: 7 },
            owed,
        };
        assert_eq!(waiting.writable(), None, "no frame reaches it");
        assert!(
            waiting.owes_full_render_even_if_unreachable(),
            "and the capture terminal still clears on its behalf"
        );
        let suspended = RenderState {
            phase: ClientPhase::Suspended,
            owed,
        };
        assert!(
            !suspended.owes_full_render_even_if_unreachable(),
            "a suspended client's terminal is its own, so nothing is drawn for it"
        );
    }
}
