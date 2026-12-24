//! Terminal Manager - manages multiple terminal sessions
//!
//! This module provides a manager for terminal sessions that:
//! - Spawns PTY processes with proper shell detection
//! - Manages multiple concurrent terminals
//! - Routes input/output between the editor and terminal processes
//! - Handles terminal resize events
//!
//! # Role in Incremental Streaming Architecture
//!
//! The manager owns the PTY read loop which is the entry point for incremental
//! scrollback streaming. See `super` module docs for the full architecture overview.
//!
//! ## PTY Read Loop
//!
//! The read loop in `spawn()` performs incremental streaming: for each PTY read,
//! it calls `process_output()` to update the terminal grid, then `flush_new_scrollback()`
//! to append any new scrollback lines to the backing file. This ensures scrollback is
//! written incrementally as lines scroll off screen, avoiding O(n) work on mode switches.

use super::colors::TerminalColors;
use super::graphics::GraphicsHost;
use super::place::ShellPlace;
use super::term::TerminalState;
use crate::services::async_bridge::AsyncBridge;
use crate::services::authority::TerminalWrapper;
use portable_pty::{native_pty_system, CommandBuilder, PtySize};
use std::collections::HashMap;
use std::io::{Read, Write};
use std::sync::atomic::AtomicBool;
use std::sync::mpsc;
use std::sync::{Arc, Mutex};
use std::thread;

pub use fresh_core::TerminalId;

/// What a spawning terminal should do with the on-disk transcripts (rendered
/// scrollback + raw PTY log) it is handed.
///
/// The distinction is the difference between "this terminal *is* the one that
/// wrote that file" and "that file just happens to sit on this path". Terminal
/// files are named after the terminal id, and ids restart at 0 every editor
/// run, so a brand-new terminal is regularly handed a path a *different*
/// terminal wrote in a previous run (or, after a restore, is still writing —
/// restored terminals keep their old paths under new ids). Inferring "append
/// and seed the history" from "the file is non-empty" made that a scrollback
/// leak between unrelated terminals (fresh#2836); the intent is now explicit.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BackingMode {
    /// A new terminal: start its transcripts from empty, discarding whatever
    /// an earlier terminal left on those paths.
    Fresh,
    /// The same terminal continuing (workspace restore, respawn after exit):
    /// append to its transcripts and treat what's there as its own history.
    Continue,
}

/// Messages sent to terminal I/O thread
enum TerminalCommand {
    /// Write data to PTY
    Write(Vec<u8>),
    /// Resize the PTY
    Resize {
        cols: u16,
        rows: u16,
        /// The text area in pixels (0 when unknown), for `TIOCGWINSZ`.
        px_width: u16,
        px_height: u16,
    },
    /// Shutdown the terminal
    Shutdown,
    /// The child has exited: drop the PTY master so the reader sees EOF.
    ///
    /// Only needed on Windows. A ConPTY keeps its output pipe open after
    /// the child exits until the pseudoconsole is closed (`ClosePseudoConsole`,
    /// run when the last master/slave handle drops), so without this the
    /// reader would never reach EOF and the exit notification would always
    /// wait out the drain grace. On Unix the reader gets EOF/EIO as soon as
    /// the last slave fd closes, and the master must stay open because
    /// `TerminalHandle::master_fd` reads the foreground process group from it.
    #[cfg(windows)]
    ReleasePty,
}

/// How long the wait thread lets the reader go without progress, after the
/// child has exited, before it stops waiting for EOF and reports the exit
/// anyway. A PTY whose slave is still held open (a background job the shell
/// left behind, e.g. `sleep 100 & exit`) never delivers EOF.
const READER_DRAIN_IDLE: std::time::Duration = std::time::Duration::from_millis(500);
/// Upper bound on the whole post-exit drain wait, so a background job that
/// keeps writing to the PTY can't hold the exit notification forever.
const READER_DRAIN_CAP: std::time::Duration = std::time::Duration::from_secs(5);

/// The `(window, terminal)` identity stamped on this terminal's async
/// messages, shared with the reader and wait threads. A `Mutex` (rather
/// than a plain captured copy) so the tag can be rewritten when another
/// window's manager adopts a live terminal — see
/// [`TerminalManager::adopt`]; the threads read it at each send.
type SharedWtId = Arc<Mutex<fresh_core::WindowTerminalId>>;

/// Handle to a running terminal session
pub struct TerminalHandle {
    /// Terminal state (grid, cursor, etc.)
    pub state: Arc<Mutex<TerminalState>>,
    /// Command sender to I/O thread
    command_tx: mpsc::Sender<TerminalCommand>,
    /// Whether the terminal is still alive
    alive: Arc<std::sync::atomic::AtomicBool>,
    /// Current dimensions
    cols: u16,
    rows: u16,
    /// Working directory used for the terminal
    cwd: Option<std::path::PathBuf>,
    /// Where its shell runs: here, as the PTY's child, or elsewhere through
    /// a `manages_cwd` wrapper (docker/ssh), whose child is the local
    /// `docker`/`ssh` client, so its `/proc` cwd, foreground process and
    /// console title say nothing about the shell on the other side.
    place: ShellPlace,
    /// Shell executable used to spawn the terminal
    shell: String,
    /// PID of the shell child process at the head of the pty's
    /// session. `kill(-pid, signal)` (note the negation) signals
    /// the entire process group, which catches subprocesses the
    /// shell or agent forked. `None` on Windows or when
    /// portable_pty couldn't report the pid.
    pid: Option<u32>,
    /// PTY master file descriptor, captured at spawn. Used to read the
    /// terminal's foreground process group via `tcgetpgrp` for tmux-style
    /// tab auto-naming. `None` on Windows or when the platform doesn't
    /// expose it. Only read on Linux (the only `/proc`-backed target).
    #[cfg_attr(not(target_os = "linux"), allow(dead_code))]
    master_fd: Option<i32>,
    /// The identity tag shared with this terminal's reader/wait threads,
    /// rewritten when the handle moves to another window's manager.
    wt_id: SharedWtId,
    /// The outer terminal's graphics: its cell size gives the PTY's size in
    /// pixels.
    graphics: GraphicsHost,
    /// The size in pixels the PTY was last given.
    pixels: (u16, u16),
    /// What its program asks of its terminal is answered here (it runs on
    /// this machine), not by the host running it.
    answered_here: bool,
}

/// A text area's size in pixels from the outer terminal's cell size, 0×0
/// when it is unknown.
fn pixel_size(graphics: &GraphicsHost, cols: u16, rows: u16) -> (u16, u16) {
    graphics
        .cell_size()
        .map(|(cw, ch)| (cols.saturating_mul(cw), rows.saturating_mul(ch)))
        .unwrap_or((0, 0))
}

impl TerminalHandle {
    /// Write data to the terminal (sends to PTY)
    pub fn write(&self, data: &[u8]) {
        // Receiver may be dropped if terminal exited; nothing to do in that case.
        #[allow(clippy::let_underscore_must_use)]
        let _ = self.command_tx.send(TerminalCommand::Write(data.to_vec()));
    }

    /// Resize the terminal
    pub fn resize(&mut self, cols: u16, rows: u16) {
        // The pixel size changes on its own when the outer terminal's cell
        // size does (a font change, a client with another font attaching).
        let pixels = pixel_size(&self.graphics, cols, rows);
        if cols != self.cols || rows != self.rows || pixels != self.pixels {
            self.cols = cols;
            self.rows = rows;
            self.pixels = pixels;
            let (px_width, px_height) = pixels;
            // Receiver may be dropped if terminal exited; nothing to do in that case.
            #[allow(clippy::let_underscore_must_use)]
            let _ = self.command_tx.send(TerminalCommand::Resize {
                cols,
                rows,
                px_width,
                px_height,
            });
            // Also resize the terminal state
            if let Ok(mut state) = self.state.lock() {
                state.resize(cols, rows);
            }
        }
    }

    /// Check if the terminal is still running
    pub fn is_alive(&self) -> bool {
        self.alive.load(std::sync::atomic::Ordering::Relaxed)
    }

    /// Shutdown the terminal
    pub fn shutdown(&self) {
        // Receiver may be dropped if terminal already exited; nothing to do in that case.
        #[allow(clippy::let_underscore_must_use)]
        let _ = self.command_tx.send(TerminalCommand::Shutdown);
    }

    /// Pid of the shell at the head of the pty session, when
    /// portable_pty was able to report it. Returns `None` on
    /// platforms / configurations that don't expose a pid.
    pub fn pid(&self) -> Option<u32> {
        self.pid
    }

    /// Name of the command currently in the foreground of this terminal,
    /// e.g. `"bash"` at the prompt or `"python3"` while a REPL runs.
    ///
    /// Derived from the PTY's foreground process *group* (`tcgetpgrp` on
    /// the master fd) rather than the shell pid, so it tracks whatever the
    /// user is actually interacting with — the same signal tmux uses for
    /// `#{pane_current_command}`. This is how a tab can read `python3`
    /// even though `python3` never emits an OSC title sequence.
    ///
    /// Only implemented on Linux (via `/proc/<pgid>/comm`); returns `None`
    /// elsewhere so callers fall back to the OSC title or default name, and
    /// for a shell elsewhere, whose foreground here is only its client.
    pub fn foreground_process_name(&self) -> Option<String> {
        if !self.place.is_here() {
            return None;
        }
        foreground_process_name(self.master_fd?)
    }

    /// Where its shell runs.
    pub fn place(&self) -> &ShellPlace {
        &self.place
    }

    /// Get current dimensions
    pub fn size(&self) -> (u16, u16) {
        (self.cols, self.rows)
    }

    /// Get the working directory configured for the terminal
    pub fn cwd(&self) -> Option<std::path::PathBuf> {
        self.cwd.clone()
    }

    /// The shell's *live* working directory — where the user has `cd`'d to,
    /// not where the terminal was spawned. Read from `/proc/<pid>/cwd` on
    /// Linux, else from the shell's last OSC 7 report; falls back to the
    /// spawn cwd for a dead pid, a shell that reports nothing, or a
    /// `manages_cwd` wrapper (docker/ssh), whose child is a local client
    /// and not the shell.
    pub fn current_working_dir(&self) -> Option<std::path::PathBuf> {
        if !self.place.is_here() {
            return self.cwd.clone();
        }
        #[cfg(target_os = "linux")]
        {
            if let Some(pid) = self.pid {
                // Local OS introspection, same rationale as
                // `foreground_process_name`: this reads the host's /proc,
                // not the (possibly remote) editing filesystem.
                if let Ok(cwd) = std::fs::read_link(format!("/proc/{pid}/cwd")) {
                    return Some(cwd);
                }
            }
        }
        if let Some(reported) = self
            .state
            .lock()
            .ok()
            .and_then(|s| s.cwd().map(std::path::Path::to_path_buf))
        {
            return Some(reported);
        }
        self.cwd.clone()
    }

    pub fn program_resume_command(
        &self,
        now: std::time::Instant,
    ) -> Option<crate::services::program_resume::ResumeRecord> {
        self.state.lock().ok()?.program_resume_command(now)
    }

    /// Whether the OSC 7577 records changed since the last call.
    pub fn poll_program_resume(&self, now: std::time::Instant) -> bool {
        self.state
            .lock()
            .map(|mut s| s.poll_program_resume(now))
            .unwrap_or(false)
    }

    pub fn adopt_program_resume(&self, record: crate::services::program_resume::ResumeRecord) {
        if let (Some(pid), Ok(mut state)) = (self.pid, self.state.lock()) {
            state.adopt_program_resume(pid, record);
        }
    }

    /// Get the shell executable path used for this terminal
    pub fn shell(&self) -> &str {
        &self.shell
    }
}

/// Editor-wide `TerminalId` allocator shared by every window's
/// [`TerminalManager`].
///
/// Terminal ids are unique across the whole editor, not per window: a bare
/// `TerminalId` (as plugins hold it, or as a stale lookup carries it) names
/// at most one terminal, so resolving it in the wrong window finds nothing
/// rather than a different window's terminal. One allocator is created per
/// `Editor` and cloned (it is an `Arc`) into each window's manager, so two
/// editors in one process — as in tests — each number from 0.
#[derive(Debug, Clone, Default)]
pub struct TerminalIdAllocator(Arc<std::sync::atomic::AtomicUsize>);

impl TerminalIdAllocator {
    /// A fresh allocator; the first id it hands out is `TerminalId(0)`.
    pub fn new() -> Self {
        Self::default()
    }

    /// Allocate the next id.
    fn next(&self) -> TerminalId {
        TerminalId(self.0.fetch_add(1, std::sync::atomic::Ordering::Relaxed))
    }

    /// The id the next allocation will return, without advancing.
    fn peek(&self) -> TerminalId {
        TerminalId(self.0.load(std::sync::atomic::Ordering::Relaxed))
    }
}

/// Manager for multiple terminal sessions
pub struct TerminalManager {
    /// The window that owns this manager. Terminal ids are unique
    /// editor-wide (see [`TerminalIdAllocator`]); output messages are still
    /// tagged with `(window_id, terminal_id)` — see
    /// [`fresh_core::WindowTerminalId`] — so they can be routed to the
    /// owning window once they leave this window's context (e.g. on the
    /// async bus).
    window_id: fresh_core::WindowId,
    /// Map from terminal ID to handle
    terminals: HashMap<TerminalId, TerminalHandle>,
    /// Source of terminal ids, shared with every other window's manager.
    ids: TerminalIdAllocator,
    /// Async bridge for sending notifications to main loop
    async_bridge: Option<AsyncBridge>,
    /// The outer terminal's graphics, shared editor-wide.
    graphics: GraphicsHost,
    /// The colors panes are drawn in, for programs that ask; editor-wide.
    colors: TerminalColors,
    /// `terminal.resume_programs`, set by the window before each spawn.
    program_resume: bool,
}

impl TerminalManager {
    /// Create a new terminal manager owned by `window_id`. The owner is
    /// required (not defaulted) so output can never be attributed to the
    /// wrong window: every terminal this manager spawns is tagged with
    /// it. `ids` is the editor-wide allocator shared by every window's
    /// manager, so ids never collide across windows.
    pub fn new(
        window_id: fresh_core::WindowId,
        ids: TerminalIdAllocator,
        graphics: GraphicsHost,
        colors: TerminalColors,
    ) -> Self {
        Self {
            window_id,
            terminals: HashMap::new(),
            ids,
            async_bridge: None,
            graphics,
            colors,
            program_resume: true,
        }
    }

    pub fn set_program_resume(&mut self, enabled: bool) {
        self.program_resume = enabled;
    }

    /// The window that owns this manager.
    pub fn window_id(&self) -> &fresh_core::WindowId {
        &self.window_id
    }

    /// Set the async bridge for communication with main loop
    pub fn set_async_bridge(&mut self, bridge: AsyncBridge) {
        self.async_bridge = Some(bridge);
    }

    /// Peek at the next terminal ID that would be assigned.
    ///
    /// The allocator is shared editor-wide, so the peek holds only until
    /// any window's manager allocates; callers peek and spawn back to back
    /// on the UI thread (and re-key by the id `spawn` actually returns).
    pub fn next_terminal_id(&self) -> TerminalId {
        self.ids.peek()
    }

    /// Spawn a new terminal session
    ///
    /// # Arguments
    /// * `cols` - Initial terminal width in columns
    /// * `rows` - Initial terminal height in rows
    /// * `cwd` - Optional working directory (defaults to current directory)
    /// * `log_path` - Optional path for raw PTY log (for session restore)
    /// * `backing_path` - Optional path for rendered scrollback (incremental streaming)
    /// * `backing_mode` - Whether this terminal *continues* the transcript
    ///   already in those files (restore / respawn) or starts a new one
    ///
    /// # Returns
    /// The terminal ID if successful
    #[allow(clippy::too_many_arguments)]
    pub fn spawn(
        &mut self,
        cols: u16,
        rows: u16,
        cwd: Option<std::path::PathBuf>,
        log_path: Option<std::path::PathBuf>,
        backing_path: Option<std::path::PathBuf>,
        backing_mode: BackingMode,
        terminal_wrapper: crate::services::authority::TerminalWrapper,
        place_label: &str,
        env_delta: crate::services::env_provider::EnvDelta,
        extra_env: HashMap<String, String>,
    ) -> Result<TerminalId, String> {
        let id = self.ids.next();

        let handle = self.build_terminal(
            id,
            cols,
            rows,
            cwd,
            log_path,
            backing_path,
            backing_mode,
            terminal_wrapper,
            place_label,
            env_delta,
            extra_env,
        )?;

        self.terminals.insert(id, handle);
        tracing::info!("Created terminal {:?} ({}x{})", id, cols, rows);

        Ok(id)
    }

    /// Build a PTY-backed terminal: open the pty, launch the shell, and wire up
    /// the three background threads (reader, wait, writer) that drive it. Kept
    /// separate from [`TerminalManager::spawn`] so the happy path reads
    /// top-to-bottom with `?` instead of being buried in an error-handling
    /// closure.
    #[allow(clippy::too_many_arguments)]
    fn build_terminal(
        &self,
        id: TerminalId,
        cols: u16,
        rows: u16,
        cwd: Option<std::path::PathBuf>,
        log_path: Option<std::path::PathBuf>,
        backing_path: Option<std::path::PathBuf>,
        backing_mode: BackingMode,
        terminal_wrapper: TerminalWrapper,
        place_label: &str,
        env_delta: crate::services::env_provider::EnvDelta,
        extra_env: HashMap<String, String>,
    ) -> Result<TerminalHandle, String> {
        let (px_width, px_height) = pixel_size(&self.graphics, cols, rows);
        // Tag output/exit with the owning window so the main loop never has to
        // guess which session a `Terminal-N` belongs to (ids collide across
        // windows). See `fresh_core::WindowTerminalId`. Shared (not copied)
        // with the reader/wait threads so `adopt` can retag a live terminal
        // when it moves to another window's manager.
        let wt_id: SharedWtId = Arc::new(Mutex::new(fresh_core::WindowTerminalId::new(
            self.window_id.clone(),
            id,
        )));
        // A host that runs the terminal (the workspace server) answers its
        // program and gives the colors its pane is drawn in, redrawing it
        // when they change; a terminal on this machine is answered here, in
        // the editor's colors.
        let redraw: crate::services::authority::Redraw = {
            let bridge = self.async_bridge.clone();
            let wt_id = wt_id.clone();
            Arc::new(move || notify_redraw(bridge.as_ref(), &wt_id))
        };
        // `place_label` names where a relaying wrapper's shell runs (the
        // authority's label).
        let place = ShellPlace::of(
            terminal_wrapper.manages_cwd,
            &terminal_wrapper.command,
            place_label,
        );
        let (pty_pair, host_colors) = open_pty(
            terminal_wrapper
                .pty
                .as_ref()
                .map(|host| (host, redraw, &place)),
            cols,
            rows,
            px_width,
            px_height,
        )?;

        // OSC 7577: the token must stay on this machine, with this user.
        // Not on Windows, where pids can't be checked against the pane.
        let program_resume_token = (self.program_resume
            && place.is_here()
            && cfg!(not(windows))
            && !crate::services::program_resume::crosses_boundary(
                &terminal_wrapper.command,
                &terminal_wrapper.args,
            ))
        .then(crate::services::program_resume::new_token);
        let mut extra_env = extra_env;
        if let Some(token) = &program_resume_token {
            extra_env.insert(
                crate::services::program_resume::TOKEN_ENV.to_string(),
                token.clone(),
            );
        }

        // The active authority's terminal wrapper drives the shell command
        // unconditionally — local wraps `detect_shell()` with no args;
        // container/remote authorities re-parent into `docker exec -w …`,
        // `ssh …`, etc.
        let (cmd, shell) =
            build_shell_command(terminal_wrapper, cwd.as_deref(), &env_delta, &extra_env);

        // Spawn the shell process.
        let child = pty_pair
            .slave
            .spawn_command(cmd)
            .map_err(|e| format!("Failed to spawn shell '{}': {}", shell, e))?;
        tracing::debug!("Shell process spawned successfully");

        // Capture the pid (for process-group signalling) and a killer handle
        // before `child` moves into the wait-thread below.
        let child_pid = child.process_id();
        let child_killer = child.clone_killer();

        let mut terminal_state = TerminalState::new(cols, rows);
        terminal_state.set_graphics_host(self.graphics.clone());
        let answered_here = host_colors.is_none();
        terminal_state.set_colors(host_colors.unwrap_or_else(|| self.colors.clone()));
        terminal_state.set_remote_program(!place.is_here());
        if let Some(token) = program_resume_token {
            let mut tracker = crate::services::program_resume::ResumeTracker::new(token);
            // portable-pty runs the child under `setsid`.
            tracker.set_session_leader(child_pid);
            terminal_state.enable_program_resume(tracker);
        }
        let state = Arc::new(Mutex::new(terminal_state));

        // A *continuing* terminal (workspace restore, respawn after exit) picks
        // up the transcript already in its backing file: seed the history end
        // so entering terminal mode doesn't truncate it to 0. A `Fresh`
        // terminal never does — whatever is on that path belongs to some
        // earlier terminal, and inheriting it would show one terminal's
        // scrollback in another (fresh#2836).
        if let (BackingMode::Continue, Some(p)) = (backing_mode, backing_path.as_ref()) {
            if let Ok(metadata) = std::fs::metadata(p) {
                if metadata.len() > 0 {
                    if let Ok(mut s) = state.lock() {
                        s.set_backing_file_history_end(metadata.len());
                    }
                }
            }
        }

        let (command_tx, command_rx) = mpsc::channel::<TerminalCommand>();
        let alive = Arc::new(AtomicBool::new(true));

        let master_writer = pty_pair
            .master
            .take_writer()
            .map_err(|e| format!("Failed to get PTY writer: {}", e))?;
        let reader = pty_pair
            .master
            .try_clone_reader()
            .map_err(|e| format!("Failed to get PTY reader: {}", e))?;

        let log_writer = open_log_writer(log_path.as_deref(), backing_mode);
        let backing_writer = open_backing_writer(backing_path.as_deref(), backing_mode);

        // Reader thread: drains PTY output, feeds the emulator, streams
        // scrollback / raw log to disk, and pings the main loop to redraw.
        let (drain_progress, drain_rx) = mpsc::sync_channel::<()>(1);
        let reader_loop = ReaderLoop {
            reader,
            state: state.clone(),
            response_tx: answered_here.then(|| command_tx.clone()),
            backing_writer,
            log_writer,
            async_bridge: self.async_bridge.clone(),
            wt_id: wt_id.clone(),
            terminal_id: id,
            alive: alive.clone(),
            drain_progress,
        };
        thread::spawn(move || reader_loop.run());

        // Wait thread: blocks on `child.wait()` and fires `TerminalExited`
        // exactly once with the real exit code, after the reader has drained
        // the child's last output.
        #[cfg(windows)]
        let release_tx = command_tx.clone();
        let await_drained = move || {
            #[cfg(windows)]
            {
                // Receiver gone means the writer already dropped the master.
                #[allow(clippy::let_underscore_must_use)]
                let _ = release_tx.send(TerminalCommand::ReleasePty);
            }
            if !await_reader_drained(&drain_rx, READER_DRAIN_IDLE, READER_DRAIN_CAP) {
                tracing::debug!(
                    "Terminal {:?}: no PTY EOF after the child exited; reporting the exit anyway",
                    id
                );
            }
        };
        spawn_wait_thread(
            child,
            await_drained,
            self.async_bridge.clone(),
            wt_id.clone(),
            id,
        );

        // Capture the PTY master fd before the master moves into the writer
        // thread. Used later by `foreground_process_name` (tab auto-naming).
        let master_fd: Option<i32> = {
            #[cfg(unix)]
            {
                pty_pair.master.as_raw_fd()
            }
            #[cfg(not(unix))]
            {
                None
            }
        };

        // Writer thread: owns the master, applies queued writes/resizes, and
        // kills the child on shutdown.
        spawn_writer_thread(command_rx, master_writer, pty_pair.master, child_killer);

        Ok(TerminalHandle {
            state,
            command_tx,
            alive,
            cols,
            rows,
            cwd,
            place,
            shell,
            pid: child_pid,
            master_fd,
            wt_id,
            graphics: self.graphics.clone(),
            pixels: (px_width, px_height),
            answered_here,
        })
    }

    /// The editor's terminal colors changed (its theme): a program in a
    /// terminal answered here that asked to be told (`CSI ? 2031 h`) is.
    /// (A host that runs the terminal tells its program itself.)
    pub fn colors_changed(&self) {
        for handle in self.terminals.values().filter(|h| h.answered_here) {
            let Ok(state) = handle.state.lock() else {
                continue;
            };
            state.colors_changed();
            for answer in state.drain_pty_write_queue() {
                handle.write(answer.as_bytes());
            }
        }
    }

    /// Remove a live terminal from this manager *without* shutting it down,
    /// so another window's manager can [`Self::adopt`] it. The PTY, its
    /// reader/writer/wait threads, and the running process are untouched.
    pub fn release(&mut self, id: TerminalId) -> Option<TerminalHandle> {
        self.terminals.remove(&id)
    }

    /// Adopt a live terminal released from another window's manager.
    ///
    /// Assigns the handle a fresh editor-wide id and rewrites the shared
    /// `(window, terminal)` tag, so output/exit messages the terminal's
    /// threads send from now on are attributed to this window. Returns the
    /// new id.
    pub fn adopt(&mut self, handle: TerminalHandle) -> TerminalId {
        let id = self.ids.next();
        if let Ok(mut wt_id) = handle.wt_id.lock() {
            *wt_id = fresh_core::WindowTerminalId::new(self.window_id.clone(), id);
        }
        self.terminals.insert(id, handle);
        id
    }

    /// Get a terminal handle by ID
    pub fn get(&self, id: TerminalId) -> Option<&TerminalHandle> {
        self.terminals.get(&id)
    }

    /// Get a mutable terminal handle by ID
    pub fn get_mut(&mut self, id: TerminalId) -> Option<&mut TerminalHandle> {
        self.terminals.get_mut(&id)
    }

    /// Close a terminal
    pub fn close(&mut self, id: TerminalId) -> bool {
        if let Some(handle) = self.terminals.remove(&id) {
            handle.shutdown();
            true
        } else {
            false
        }
    }

    /// Get all terminal IDs
    pub fn terminal_ids(&self) -> Vec<TerminalId> {
        self.terminals.keys().copied().collect()
    }

    /// Get count of open terminals
    pub fn count(&self) -> usize {
        self.terminals.len()
    }

    /// Shutdown all terminals
    pub fn shutdown_all(&mut self) {
        for (_, handle) in self.terminals.drain() {
            handle.shutdown();
        }
    }
}

/// Open a native PTY of the given size, mapping the platform error into a
/// human-readable string (with a ConPTY hint on Windows).
pub(super) fn open_pty(
    host: Option<(
        &crate::services::authority::PtyHost,
        crate::services::authority::Redraw,
        &ShellPlace,
    )>,
    cols: u16,
    rows: u16,
    pixel_width: u16,
    pixel_height: u16,
) -> Result<(portable_pty::PtyPair, Option<TerminalColors>), String> {
    let size = PtySize {
        rows,
        cols,
        pixel_width,
        pixel_height,
    };
    match host {
        Some((host, redraw, place)) => host
            .0
            .openpty(size, redraw, place)
            .map(|(pair, colors)| (pair, Some(colors))),
        None => native_pty_system().openpty(size).map(|pair| (pair, None)),
    }
        .map_err(|e| {
            #[cfg(windows)]
            {
                format!(
                    "Failed to open PTY: {}. Note: Terminal requires Windows 10 version 1809 or later with ConPTY support.",
                    e
                )
            }
            #[cfg(not(windows))]
            {
                format!("Failed to open PTY: {}", e)
            }
        })
}

/// Build the shell `CommandBuilder` for a terminal from the active authority's
/// wrapper, returning the command plus the shell executable name (for the
/// handle / diagnostics). `manages_cwd` wrappers (docker/ssh) already establish
/// cwd in their own args, so both cwd and the local `FRESH_SESSION`
/// advertisement are skipped for them — their inner shell runs on another host
/// this `CommandBuilder`'s env can't reach.
fn build_shell_command(
    terminal_wrapper: TerminalWrapper,
    cwd: Option<&std::path::Path>,
    env_delta: &crate::services::env_provider::EnvDelta,
    extra_env: &HashMap<String, String>,
) -> (CommandBuilder, String) {
    let TerminalWrapper {
        command: shell,
        args: cmd_args,
        manages_cwd: skip_cwd,
        pty,
    } = terminal_wrapper;
    tracing::info!("Spawning terminal with shell: {}", shell);

    let mut cmd = CommandBuilder::new(&shell);
    for arg in &cmd_args {
        cmd.arg(arg);
    }
    if !skip_cwd {
        if let Some(dir) = cwd {
            // Hand the shell a non-verbatim path so PowerShell can infer the
            // drive; a verbatim `\\?\C:\…` path yields provider-prefixed prompts.
            // A directory whose plain spelling names another one (`dir.`, a
            // path past MAX_PATH) keeps the prefix: the provider-prefixed
            // prompt is the lesser problem than starting the shell somewhere
            // else. Unlike the copied paths, this is a working directory, so
            // what matters is the directory the process ends up in.
            cmd.cwd(crate::primitives::path_utils::strip_verbatim_prefix(dir).as_ref());
        }
    }

    // Apply the activated-environment delta (venv/direnv/mise) before the
    // control vars below, so TERM/FRESH_SESSION win over any same-named key
    // (issue #2355).
    for (k, v) in &env_delta.set {
        cmd.env(k, v);
    }
    for k in &env_delta.unset {
        cmd.env_remove(k);
    }

    // Advertise terminal capabilities; the built-in emulator is alacritty-based.
    cmd.env("TERM", "xterm-256color");

    // Advertise this editor's local control socket so a nested `fresh` forwards
    // file/dir opens back to us instead of starting a second editor.
    if !skip_cwd {
        if let Some(session_id) = crate::session_daemon::local_control::local_session_id() {
            cmd.env("FRESH_SESSION", session_id);
        }
        // Advertise the running fresh executable's own path so a nested `fresh`
        // — and, above all, an agent taught the Fresh CLI — invokes the EXACT
        // same binary this editor is running. Its `--cmd` verbs and `--help`
        // then match this build, never some other `fresh` that happens to sit
        // earlier on PATH. Local-only (skip_cwd ⇒ a remote host where this path
        // is meaningless), mirroring FRESH_SESSION.
        if let Ok(exe) = std::env::current_exe() {
            cmd.env("FRESH_BIN", exe);
        }
    }

    // On Windows, ensure PROMPT is set for cmd.exe.
    #[cfg(windows)]
    {
        if shell.to_lowercase().contains("cmd") {
            cmd.env("PROMPT", "$P$G");
        }
    }

    // Caller-supplied extra env (e.g. the Orchestrator's `FRESH_CMD_TOKEN`
    // capability token, or plugin-provided vars). Applied last so these keys
    // are guaranteed present in the child; they intentionally win over the
    // activated env delta above. Normal callers pass an empty map — no change.
    for (k, v) in extra_env {
        cmd.env(k, v);
    }

    // Another party's PTY (a workspace server) runs the program on its own
    // host, which finds it there (see `Terminals::open_command`); only a
    // program for this machine's PTY is found here.
    if pty.is_none() {
        find_program_on_this_machine(&mut cmd);
    }

    (cmd, shell)
}

/// Point `cmd` at its program as found the way every other spawn on this
/// computer finds it ([`resolve_program`]): on this process's `PATH`,
/// honouring `PATHEXT`. Call it on a command about to be spawned in a PTY of
/// this machine (`native_pty_system`); its arguments, folder and environment
/// are kept.
///
/// On Windows portable-pty builds the child's environment from the registry
/// (`HKLM…\Session Manager\Environment` + `HKCU\Environment`) rather than
/// from this process, and searches only that `PATH` for a bare name, handing
/// the result to `CreateProcessW` as `lpApplicationName` — which neither
/// searches `PATH` nor appends `.exe`. A program only this process's `PATH`
/// has (a `docker` from a shell profile or dev shell) was therefore not found,
/// or another one of that name was run: the dev-container attach, which
/// resolves `docker` here, succeeded, and its terminal then failed
/// (wezterm/wezterm#4205). Handing portable-pty the resolved path avoids its
/// search.
///
/// A program found as a `.cmd`/`.bat` file is left as it was named. A batch
/// file runs in `cmd.exe`, which parses its command line by its own rules,
/// and portable-pty writes the arguments with C-runtime quoting that cmd
/// does not undo (nor can it take a command line written for cmd): an
/// argument with a space, a quote, `%`, `&` or `|` (a container's
/// environment passed as `-e K=V`) would be split or run as a command.
///
/// [`resolve_program`]: crate::services::remote::resolve_program
pub(crate) fn find_program_on_this_machine(cmd: &mut CommandBuilder) {
    let argv = cmd.get_argv_mut();
    let resolved = match argv.first().and_then(|p| p.to_str()) {
        Some(program) => crate::services::remote::resolve_program(program).into_owned(),
        // portable-pty's default program (the user's shell), or a name
        // that is not text: left to portable-pty.
        None => return,
    };
    let is_batch = std::path::Path::new(&resolved)
        .extension()
        .is_some_and(|e| e.eq_ignore_ascii_case("cmd") || e.eq_ignore_ascii_case("bat"));
    if !is_batch {
        argv[0] = resolved.into();
    }
}

/// Open the optional raw-PTY log file for full-session capture. `Continue`
/// appends to the existing capture; `Fresh` truncates (see [`BackingMode`]).
fn open_log_writer(
    log_path: Option<&std::path::Path>,
    mode: BackingMode,
) -> Option<std::io::BufWriter<std::fs::File>> {
    log_path.and_then(|p| open_transcript_file(p, mode))
}

/// Open the optional scrollback backing file. `Continue` (workspace restore,
/// respawn after exit) appends so the transcript keeps streaming where it left
/// off; `Fresh` truncates so a new terminal never starts on top of another
/// terminal's scrollback.
fn open_backing_writer(
    backing_path: Option<&std::path::Path>,
    mode: BackingMode,
) -> Option<std::io::BufWriter<std::fs::File>> {
    backing_path.and_then(|p| open_transcript_file(p, mode))
}

/// Shared open for the two on-disk transcripts (raw log, rendered scrollback):
/// append when continuing an existing terminal's story, truncate when starting
/// a new one.
fn open_transcript_file(
    path: &std::path::Path,
    mode: BackingMode,
) -> Option<std::io::BufWriter<std::fs::File>> {
    // `Fresh` empties the transcript first, through a handle of its own — the
    // one we hand back must be `O_APPEND` in *both* modes.
    //
    // The UI thread writes these same files through its own append handle: a
    // scroll-back sync flushes pending scrollback and then the visible-screen
    // tail (`sync_terminal_to_buffer`, `sync_terminal_backing_files`). A
    // non-append handle keeps its own offset, which those writes leave behind
    // — so this loop's next batch would land *on top of* them, overwriting
    // scrollback that `flush_new_scrollback` has already counted as persisted
    // and therefore never re-emits (fresh#3151). With `O_APPEND` every writer
    // lands at the end, nothing is overwritten, and the file's length is by
    // construction this loop's write position, which is what
    // `backing_file_history_end` records.
    if matches!(mode, BackingMode::Fresh) {
        // `truncate` and `append` cannot be combined in one `open`, so the
        // reset is a separate, immediately-dropped handle.
        std::fs::OpenOptions::new()
            .create(true)
            .write(true)
            .truncate(true)
            .open(path)
            .ok()?;
    }
    std::fs::OpenOptions::new()
        .create(true)
        .append(true)
        .open(path)
        .ok()
        .map(std::io::BufWriter::new)
}

/// Wait-thread body: block on the child's exit and fire `TerminalExited` once.
/// Owns `child` so it is the single source of the exit status (the reader
/// thread deliberately doesn't fire it, to avoid a racing `exit_code: None`).
///
/// Between the child's exit and the notification it runs `await_drained`,
/// which blocks until the reader thread has drained the PTY (see
/// [`await_reader_drained`]). The child's last output can still be sitting
/// in the PTY, or be mid-way through the emulator, when `wait()` returns;
/// `TerminalExited` switches the terminal's splits to read-only scrollback
/// straight away, so reporting the exit first would lose that output from
/// both the grid and the backing file (fresh#3379).
fn spawn_wait_thread(
    mut child: Box<dyn portable_pty::Child + Send + Sync>,
    await_drained: impl FnOnce() + Send + 'static,
    async_bridge: Option<AsyncBridge>,
    wt_id: SharedWtId,
    terminal_id: TerminalId,
) -> thread::JoinHandle<()> {
    thread::spawn(move || {
        let exit_code = match child.wait() {
            Ok(status) => Some(status.exit_code() as i32),
            Err(e) => {
                tracing::warn!("child.wait() failed for {:?}: {}", terminal_id, e);
                None
            }
        };
        await_drained();
        if let Some(bridge) = &async_bridge {
            // Read the tag at exit time — the terminal may have been
            // adopted by another window since it was spawned.
            let Ok(terminal) = wt_id.lock().map(|id| id.clone()) else {
                return;
            };
            #[allow(clippy::let_underscore_must_use)]
            let _ = bridge.sender().send(
                crate::services::async_bridge::AsyncMessage::TerminalExited {
                    terminal,
                    exit_code,
                },
            );
        }
    })
}

/// Block until the reader thread has drained the PTY, i.e. until it drops
/// its end of `progress` after reaching EOF. The reader pings `progress` for
/// every chunk it processes, so a reader that is still busy with a large
/// final burst keeps the wait going; one that has gone `idle` without EOF
/// (the PTY slave is still held open by a background process) is given up
/// on, as is any drain that runs past `cap`. Returns whether EOF was seen.
fn await_reader_drained(
    progress: &mpsc::Receiver<()>,
    idle: std::time::Duration,
    cap: std::time::Duration,
) -> bool {
    let deadline = std::time::Instant::now() + cap;
    loop {
        let left = deadline.saturating_duration_since(std::time::Instant::now());
        match progress.recv_timeout(idle.min(left)) {
            Ok(()) if left.is_zero() => return false,
            Ok(()) => continue,
            Err(mpsc::RecvTimeoutError::Timeout) => return false,
            Err(mpsc::RecvTimeoutError::Disconnected) => return true,
        }
    }
}

/// Writer-thread body: own the master, apply queued writes/resizes, and kill
/// the child on shutdown. The wait-thread reaps the exit status, so this thread
/// intentionally doesn't call `wait` (which would race it).
fn spawn_writer_thread(
    command_rx: mpsc::Receiver<TerminalCommand>,
    mut master: Box<dyn Write + Send>,
    pty_master: Box<dyn portable_pty::MasterPty + Send>,
    mut child_killer: Box<dyn portable_pty::ChildKiller + Send + Sync>,
) {
    thread::spawn(move || {
        loop {
            match command_rx.recv() {
                Ok(TerminalCommand::Write(data)) => {
                    if let Err(e) = master.write_all(&data) {
                        tracing::error!("Terminal write error: {}", e);
                        break;
                    }
                    // Best-effort flush — PTY write errors are handled above.
                    #[allow(clippy::let_underscore_must_use)]
                    let _ = master.flush();
                }
                Ok(TerminalCommand::Resize {
                    cols,
                    rows,
                    px_width,
                    px_height,
                }) => {
                    if let Err(e) = pty_master.resize(PtySize {
                        rows,
                        cols,
                        pixel_width: px_width,
                        pixel_height: px_height,
                    }) {
                        tracing::warn!("Failed to resize PTY: {}", e);
                    }
                }
                #[cfg(windows)]
                Ok(TerminalCommand::ReleasePty) => {
                    // The child is gone; dropping the master (below, when
                    // this thread returns) closes the pseudoconsole, which
                    // flushes its remaining output and ends the reader's pipe.
                    return;
                }
                Ok(TerminalCommand::Shutdown) | Err(_) => {
                    break;
                }
            }
        }
        // User-initiated shutdown: ask the OS to terminate the child via the
        // cloned killer. The wait-thread owns `child` and reaps the status.
        #[allow(clippy::let_underscore_must_use)]
        let _ = child_killer.kill();
    });
}

/// Owns everything the PTY reader thread needs. Bundled into one struct so the
/// thread body is a readable `run(self)` of small steps instead of a closure
/// capturing a dozen locals at deep nesting.
struct ReaderLoop {
    reader: Box<dyn Read + Send>,
    state: Arc<Mutex<TerminalState>>,
    /// Sends PTY write-responses (e.g. DSR cursor reports) back to the
    /// writer; none where the host running the terminal answers them.
    response_tx: Option<mpsc::Sender<TerminalCommand>>,
    /// Incremental scrollback stream (rendered lines), if a backing file is set.
    backing_writer: Option<std::io::BufWriter<std::fs::File>>,
    /// Raw byte log for session-restore replay, if a log file is set.
    log_writer: Option<std::io::BufWriter<std::fs::File>>,
    async_bridge: Option<AsyncBridge>,
    wt_id: SharedWtId,
    terminal_id: TerminalId,
    alive: Arc<AtomicBool>,
    /// Drain signal for the wait thread (see [`await_reader_drained`]): a
    /// best-effort ping per chunk read, and dropped once the PTY is drained
    /// and the transcripts are flushed.
    drain_progress: mpsc::SyncSender<()>,
}

impl ReaderLoop {
    /// Drain the PTY until EOF or error, then mark the terminal dead and flush.
    fn run(mut self) {
        tracing::debug!("Terminal {:?} reader thread started", self.terminal_id);
        let mut buf = [0u8; 4096];
        let mut total_bytes = 0usize;
        loop {
            match self.reader.read(&mut buf) {
                Ok(0) => {
                    // EOF - process exited.
                    tracing::info!(
                        "Terminal {:?} EOF after {} total bytes",
                        self.terminal_id,
                        total_bytes
                    );
                    break;
                }
                Ok(n) => {
                    total_bytes += n;
                    // Hot path: a busy terminal reads tens of thousands of
                    // chunks/sec, so this stays at `trace` (off by default) to
                    // avoid flooding the log — and, if that log is tailed into a
                    // terminal this manager owns, a positive-feedback loop.
                    tracing::trace!(
                        "Terminal {:?} received {} bytes (total: {})",
                        self.terminal_id,
                        n,
                        total_bytes
                    );
                    self.process_output(&buf[..n]);
                    self.append_raw_log(&buf[..n]);
                    self.notify_redraw();
                    // Full means the wait thread hasn't consumed the last
                    // ping yet (or isn't waiting at all) - either way one
                    // pending ping says the same thing.
                    #[allow(clippy::let_underscore_must_use)]
                    let _ = self.drain_progress.try_send(());
                }
                Err(e) => {
                    tracing::error!("Terminal read error: {}", e);
                    break;
                }
            }
        }
        self.alive
            .store(false, std::sync::atomic::Ordering::Relaxed);
        // Best-effort flush of log/backing files during teardown. The
        // wait-thread is the single source of `TerminalExited`, so the reader
        // intentionally does not fire it here (firing from both races and can
        // yield `exit_code: None` despite a clean exit).
        if let Some(mut w) = self.log_writer.take() {
            #[allow(clippy::let_underscore_must_use)]
            let _ = w.flush();
        }
        if let Some(mut w) = self.backing_writer.take() {
            #[allow(clippy::let_underscore_must_use)]
            let _ = w.flush();
        }
        // Everything the child wrote is now in the grid and on disk: release
        // the wait thread so it can report the exit.
        drop(self.drain_progress);
    }

    /// Feed `bytes` to the emulator, forward any PTY write-responses, and stream
    /// new scrollback to the backing file. Holds the state lock for the whole
    /// step so scrollback offsets stay consistent with the emulator grid.
    fn process_output(&mut self, bytes: &[u8]) {
        let Ok(mut state) = self.state.lock() else {
            return;
        };
        state.process_output(bytes);

        // Send any PTY write responses (e.g. DSR cursor position). Critical on
        // Windows ConPTY, where PowerShell waits for this before prompting.
        // A host that runs the terminal answers them itself: they are
        // dropped here, or its program would read each answer twice.
        let responses = state.drain_pty_write_queue();
        if let Some(tx) = &self.response_tx {
            for response in responses {
                tracing::debug!(
                    "Terminal {:?} sending PTY response: {:?}",
                    self.terminal_id,
                    response
                );
                // Receiver may be dropped if the writer thread exited.
                #[allow(clippy::let_underscore_must_use)]
                let _ = tx.send(TerminalCommand::Write(response.into_bytes()));
            }
        }

        // Forward OSC 52 clipboard writes to the editor, which owns the
        // host clipboard (OSC 52 to the outer terminal / arboard / session
        // client relay).
        let clipboard_writes = state.drain_clipboard_queue();
        if !clipboard_writes.is_empty() {
            if let Some(bridge) = &self.async_bridge {
                for text in clipboard_writes {
                    #[allow(clippy::let_underscore_must_use)]
                    let _ = bridge.sender().send(
                        crate::services::async_bridge::AsyncMessage::TerminalClipboardStore {
                            text,
                        },
                    );
                }
            }
        }

        // Incrementally stream new scrollback lines to the backing file.
        if let Some(writer) = self.backing_writer.as_mut() {
            match state.flush_new_scrollback(writer) {
                Ok(lines_written) => {
                    if lines_written > 0 {
                        // Flush *before* measuring. `metadata()` reports what
                        // is on disk, so reading it while the lines just
                        // written still sat in the `BufWriter` recorded a
                        // history end short by exactly this batch — and the
                        // next truncation then cut them away (fresh#3151).
                        //
                        // Neither failure justifies dropping the writer: a
                        // failed flush leaves the bytes in the `BufWriter` for
                        // the next call to retry (dropping it would discard
                        // lines `flush_new_scrollback` has already counted as
                        // persisted), and a failed `metadata()` is not a write
                        // failure at all. Both just leave the recorded end
                        // where it was — stale-low, which is harmless: the
                        // file is only cut back to it while a tail is there,
                        // and writing a tail measures it afresh.
                        match writer.flush().and_then(|()| writer.get_ref().metadata()) {
                            Ok(pos) => {
                                // With a visible-screen tail in the file
                                // these lines went in after it; they stay
                                // there until the tail is cut out from
                                // between (`cut_backing_file_tail`), which a
                                // scroll-back view reading the tail allows
                                // and truncating here would not.
                                state.scrollback_streamed(pos.len());
                            }
                            Err(e) => tracing::warn!(
                                "Terminal backing file sync error (scrollback kept, \
                                 history end not advanced): {}",
                                e
                            ),
                        }
                    }
                }
                Err(e) => {
                    tracing::warn!("Terminal backing file write error: {}", e);
                    self.backing_writer = None;
                }
            }
        }
    }

    /// Append raw bytes to the session log (for restore replay), if enabled.
    fn append_raw_log(&mut self, bytes: &[u8]) {
        if let Some(w) = self.log_writer.as_mut() {
            if let Err(e) = w.write_all(bytes) {
                tracing::warn!("Terminal log write error: {}", e);
                self.log_writer = None;
            } else if let Err(e) = w.flush() {
                tracing::warn!("Terminal log flush error: {}", e);
                self.log_writer = None;
            }
        }
    }

    /// Notify the main loop that this terminal produced output (redraw).
    fn notify_redraw(&self) {
        notify_redraw(self.async_bridge.as_ref(), &self.wt_id);
    }
}

/// Notify the main loop that terminal `wt_id` is to be redrawn.
fn notify_redraw(bridge: Option<&AsyncBridge>, wt_id: &SharedWtId) {
    if let Some(bridge) = bridge {
        // Read the tag per send — the terminal may have been adopted by
        // another window since it was spawned.
        let Ok(terminal) = wt_id.lock().map(|id| id.clone()) else {
            return;
        };
        #[allow(clippy::let_underscore_must_use)]
        let _ = bridge
            .sender()
            .send(crate::services::async_bridge::AsyncMessage::TerminalOutput { terminal });
        // After the send: the loop that wakes reads the channel next.
        bridge.wake();
    }
}

impl Drop for TerminalManager {
    fn drop(&mut self) {
        self.shutdown_all();
    }
}

/// Detect the user's shell
pub fn detect_shell() -> String {
    // Try $SHELL environment variable first
    if let Ok(shell) = std::env::var("SHELL") {
        if !shell.is_empty() {
            return shell;
        }
    }

    // Fall back to platform defaults
    #[cfg(unix)]
    {
        "/bin/sh".to_string()
    }
    #[cfg(windows)]
    {
        super::windows_shell::select_windows_shell()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A PTY stand-in whose bytes arrive when the test sends them; EOF once
    /// the sender is dropped.
    struct GatedPty(mpsc::Receiver<Vec<u8>>);

    impl Read for GatedPty {
        fn read(&mut self, buf: &mut [u8]) -> std::io::Result<usize> {
            match self.0.recv() {
                Ok(chunk) => {
                    let n = chunk.len().min(buf.len());
                    buf[..n].copy_from_slice(&chunk[..n]);
                    Ok(n)
                }
                Err(_) => Ok(0),
            }
        }
    }

    /// A child that has already exited with status 0.
    #[derive(Debug)]
    struct ExitedChild;

    impl portable_pty::ChildKiller for ExitedChild {
        fn kill(&mut self) -> std::io::Result<()> {
            Ok(())
        }
        fn clone_killer(&self) -> Box<dyn portable_pty::ChildKiller + Send + Sync> {
            Box::new(ExitedChild)
        }
    }

    impl portable_pty::Child for ExitedChild {
        fn try_wait(&mut self) -> std::io::Result<Option<portable_pty::ExitStatus>> {
            Ok(Some(portable_pty::ExitStatus::with_exit_code(0)))
        }
        fn wait(&mut self) -> std::io::Result<portable_pty::ExitStatus> {
            Ok(portable_pty::ExitStatus::with_exit_code(0))
        }
        fn process_id(&self) -> Option<u32> {
            None
        }
        #[cfg(windows)]
        fn as_raw_handle(&self) -> Option<std::os::windows::io::RawHandle> {
            None
        }
    }

    /// `TerminalExited` must not be sent until the reader has fed the child's
    /// last output to the emulator (fresh#3379). Teardown switches the
    /// terminal to read-only scrollback on that message, so anything still in
    /// the PTY when `wait()` returns would otherwise never reach the grid.
    ///
    /// The child here has exited before its final line has been read: that
    /// line only enters the PTY once the wait thread starts waiting for the
    /// drain, so a wait thread that reports the exit without waiting leaves
    /// it unread (the reader then sees plain EOF), deterministically.
    #[test]
    fn exit_is_reported_after_the_reader_drains_the_last_output() {
        let bridge = AsyncBridge::new();
        let state = Arc::new(Mutex::new(TerminalState::new(40, 5)));
        let wt_id: SharedWtId = Arc::new(Mutex::new(fresh_core::WindowTerminalId::new(
            fresh_core::WindowId::from_string("ws-1"),
            TerminalId(7),
        )));
        let (response_tx, _response_rx) = mpsc::channel();
        let (pty_tx, pty_rx) = mpsc::channel::<Vec<u8>>();
        let (drain_progress, drain_rx) = mpsc::sync_channel::<()>(1);
        let reader_loop = ReaderLoop {
            reader: Box::new(GatedPty(pty_rx)),
            state: state.clone(),
            response_tx: Some(response_tx),
            backing_writer: None,
            log_writer: None,
            async_bridge: Some(bridge.clone()),
            wt_id: wt_id.clone(),
            terminal_id: TerminalId(7),
            alive: Arc::new(AtomicBool::new(true)),
            drain_progress,
        };
        let reader = thread::spawn(move || reader_loop.run());

        let await_drained = move || {
            // The child's final output, still in the PTY after it was reaped.
            pty_tx.send(b"STOPPED".to_vec()).expect("reader alive");
            drop(pty_tx);
            assert!(await_reader_drained(
                &drain_rx,
                std::time::Duration::from_secs(3600),
                std::time::Duration::from_secs(3600),
            ));
        };
        spawn_wait_thread(
            Box::new(ExitedChild),
            await_drained,
            Some(bridge.clone()),
            wt_id,
            TerminalId(7),
        )
        .join()
        .expect("wait thread");

        // The exit has been reported by now; the final line must already be
        // on screen.
        let screen = state.lock().unwrap().content_string();
        assert!(
            screen.contains("STOPPED"),
            "exit reported before the last output reached the grid: {screen:?}"
        );
        assert!(bridge.try_recv_all().iter().any(|m| matches!(
            m,
            crate::services::async_bridge::AsyncMessage::TerminalExited {
                exit_code: Some(0),
                ..
            }
        )));
        reader.join().expect("reader thread");
    }

    /// The drain wait ends as soon as the reader is done, and gives up on a
    /// reader that never reaches EOF (a PTY still held open elsewhere).
    #[test]
    fn await_reader_drained_stops_at_eof_or_when_idle() {
        let (tx, rx) = mpsc::sync_channel::<()>(1);
        let long = std::time::Duration::from_secs(3600);
        tx.try_send(()).unwrap();
        drop(tx);
        assert!(await_reader_drained(&rx, long, long), "EOF ends the wait");

        let (_tx, rx) = mpsc::sync_channel::<()>(1);
        assert!(
            !await_reader_drained(&rx, std::time::Duration::ZERO, long),
            "an idle reader without EOF is given up on"
        );
        let (tx, rx) = mpsc::sync_channel::<()>(1);
        tx.try_send(()).unwrap();
        assert!(
            !await_reader_drained(&rx, long, std::time::Duration::ZERO),
            "the cap bounds a reader that keeps making progress"
        );
    }

    #[test]
    fn test_terminal_id_display() {
        let id = TerminalId(42);
        assert_eq!(format!("{}", id), "Terminal-42");
    }

    /// The transcript handle the read loop streams through must be `O_APPEND`
    /// in *both* backing modes (fresh#3151).
    ///
    /// The UI thread appends to the same file through a handle of its own —
    /// a scroll-back sync flushes pending scrollback and writes the
    /// visible-screen tail. A handle that kept its own offset would be left
    /// behind by those writes and its next batch would land on top of them,
    /// overwriting scrollback that `flush_new_scrollback` has already counted
    /// as persisted and so never re-emits. `O_APPEND` makes that
    /// unrepresentable: every write lands at the end, and the file's length is
    /// the read loop's write position.
    #[test]
    fn transcript_handles_append_in_both_backing_modes() {
        for (mode, label) in [
            (BackingMode::Fresh, "Fresh"),
            (BackingMode::Continue, "Continue"),
        ] {
            let dir = tempfile::tempdir().expect("tempdir");
            let path = dir.path().join("transcript.txt");

            let mut writer = open_transcript_file(&path, mode).expect("open transcript");
            writer
                .write_all(
                    b"stream-1
",
                )
                .expect("write");
            writer.flush().expect("flush");

            // Someone else appends behind this handle's back, exactly as the
            // UI thread does when a scroll-back visit writes its tail.
            {
                let mut other = std::fs::OpenOptions::new()
                    .append(true)
                    .open(&path)
                    .expect("second handle");
                other
                    .write_all(
                        b"ui-tail
",
                    )
                    .expect("write tail");
            }

            writer
                .write_all(
                    b"stream-2
",
                )
                .expect("write");
            writer.flush().expect("flush");

            let contents = std::fs::read_to_string(&path).expect("read back");
            assert_eq!(
                contents, "stream-1\nui-tail\nstream-2\n",
                "{label}: the streaming handle must append past the other writer's \
                 bytes, not overwrite them"
            );
            assert_eq!(
                std::fs::metadata(&path).expect("metadata").len() as usize,
                contents.len(),
                "{label}: file length must be the streaming handle's write position"
            );
        }
    }

    /// `Fresh` still starts the transcript from empty — the append handle must
    /// not resurrect a previous terminal's scrollback.
    #[test]
    fn fresh_backing_mode_empties_the_transcript_first() {
        let dir = tempfile::tempdir().expect("tempdir");
        let path = dir.path().join("transcript.txt");
        std::fs::write(&path, b"previous terminal\n").expect("seed");

        let mut writer = open_transcript_file(&path, BackingMode::Fresh).expect("open");
        writer.write_all(b"new terminal\n").expect("write");
        writer.flush().expect("flush");

        assert_eq!(
            std::fs::read_to_string(&path).expect("read back"),
            "new terminal\n"
        );
    }

    /// `Continue` keeps what is already there (workspace restore, respawn).
    #[test]
    fn continue_backing_mode_keeps_the_existing_transcript() {
        let dir = tempfile::tempdir().expect("tempdir");
        let path = dir.path().join("transcript.txt");
        std::fs::write(&path, b"earlier session\n").expect("seed");

        let mut writer = open_transcript_file(&path, BackingMode::Continue).expect("open");
        writer.write_all(b"this session\n").expect("write");
        writer.flush().expect("flush");

        assert_eq!(
            std::fs::read_to_string(&path).expect("read back"),
            "earlier session\nthis session\n"
        );
    }

    /// Terminal ids are editor-wide: every window's manager draws from one
    /// shared allocator, so no two windows ever hand out the same id and a
    /// bare `TerminalId` resolved in the wrong window finds nothing instead
    /// of that window's own terminal. The owning window still tags output
    /// messages (`WindowTerminalId`) for routing.
    #[test]
    fn terminal_ids_are_unique_across_windows() {
        use fresh_core::{WindowId, WindowTerminalId};

        let ids = TerminalIdAllocator::new();
        let win_a = TerminalManager::new(
            WindowId::from_string("ws-1"),
            ids.clone(),
            GraphicsHost::new(),
            TerminalColors::new(),
        );
        let win_b = TerminalManager::new(
            WindowId::from_string("ws-2"),
            ids.clone(),
            GraphicsHost::new(),
            TerminalColors::new(),
        );

        // Both managers peek the same shared counter...
        assert_eq!(win_a.next_terminal_id(), win_b.next_terminal_id());
        // ...and every allocation, from either manager, advances it for both.
        let mut seen = std::collections::HashSet::new();
        for _ in 0..4 {
            let a = win_a.ids.next();
            let b = win_b.ids.next();
            assert!(seen.insert(a), "id {a} handed out twice");
            assert!(seen.insert(b), "id {b} handed out twice");
            assert_eq!(win_a.next_terminal_id(), win_b.next_terminal_id());
        }

        // A separate editor (its own allocator) numbers independently.
        let other_editor = TerminalManager::new(
            WindowId::from_string("ws-1"),
            TerminalIdAllocator::new(),
            GraphicsHost::new(),
            TerminalColors::new(),
        );
        assert_eq!(other_editor.next_terminal_id(), TerminalId(0));

        assert_eq!(win_a.window_id(), &WindowId::from_string("ws-1"));
        assert_eq!(win_b.window_id(), &WindowId::from_string("ws-2"));
        assert_ne!(
            WindowTerminalId::new(win_a.window_id().clone(), win_a.next_terminal_id()),
            WindowTerminalId::new(win_b.window_id().clone(), win_b.next_terminal_id()),
        );
    }

    #[test]
    fn test_detect_shell() {
        let shell = detect_shell();
        assert!(!shell.is_empty());
    }

    /// A re-parenting wrapper (`docker exec …`, `ssh …`) names its program
    /// bare, and the terminal must find it on the editor's own `PATH`, as
    /// every other spawn does (the dev-container attach finds `docker` there).
    ///
    /// On Windows portable-pty rebuilds the child's environment from the
    /// registry (`HKLM…\Session Manager\Environment` + `HKCU\Environment`),
    /// dropping `PATH` entries that only the editor process has, and hands the
    /// bare name to `CreateProcessW` as `lpApplicationName`, which neither
    /// searches `PATH` nor appends `.exe` (wezterm/wezterm#4205). The program
    /// here is on the process `PATH` only, as `docker` is when a shell
    /// profile or dev shell puts it there.
    #[test]
    fn wrapper_program_on_the_process_path_only_is_spawned() {
        let dir = tempfile::tempdir().unwrap();
        // (name, exit code it ends with): each must be the program that ran.
        let mut probes: Vec<(&str, u32)> = Vec::new();
        #[cfg(windows)]
        {
            let root = std::env::var_os("SystemRoot").expect("SystemRoot");
            let whoami = std::path::Path::new(&root)
                .join("System32")
                .join("whoami.exe");
            std::fs::copy(&whoami, dir.path().join("fresh-pty-path-probe.exe")).unwrap();
            probes.push(("fresh-pty-path-probe", 0));
            // A `.cmd` shim, which is left as it is named (see
            // `find_program_on_this_machine`).
            std::fs::write(dir.path().join("fresh-pty-path-shim.cmd"), "@exit /b 7\r\n").unwrap();
        }
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let script = dir.path().join("fresh-pty-path-probe");
            std::fs::write(&script, "#!/bin/sh\nexit 7\n").unwrap();
            std::fs::set_permissions(&script, std::fs::Permissions::from_mode(0o755)).unwrap();
            probes.push(("fresh-pty-path-probe", 7));
        }

        // Prepend for the spawns only; other tests never name these programs.
        // The guard puts `PATH` back even if building or spawning panics.
        struct RestorePath(Option<std::ffi::OsString>);
        impl Drop for RestorePath {
            fn drop(&mut self) {
                match self.0.take() {
                    Some(p) => std::env::set_var("PATH", p),
                    None => std::env::remove_var("PATH"),
                }
            }
        }
        let restore = RestorePath(std::env::var_os("PATH"));
        let mut dirs = vec![dir.path().to_path_buf()];
        dirs.extend(std::env::split_paths(
            restore.0.as_deref().unwrap_or_default(),
        ));
        std::env::set_var("PATH", std::env::join_paths(dirs).unwrap());
        #[cfg(windows)]
        {
            let mut shim = CommandBuilder::new("fresh-pty-path-shim");
            find_program_on_this_machine(&mut shim);
            assert_eq!(shim.get_argv()[0], "fresh-pty-path-shim");
        }
        let spawned: Vec<_> = probes
            .iter()
            .map(|(name, _)| {
                let (cmd, _) = build_shell_command(
                    TerminalWrapper {
                        command: name.to_string(),
                        args: Vec::new(),
                        manages_cwd: true,
                        pty: None,
                    },
                    None,
                    &crate::services::env_provider::EnvDelta::default(),
                    &HashMap::new(),
                );
                let (pair, _) = open_pty(None, 80, 24, 0, 0).unwrap();
                let child = pair.slave.spawn_command(cmd);
                (pair, child)
            })
            .collect();
        drop(restore);

        for ((name, code), (pair, child)) in probes.iter().zip(spawned) {
            let mut child = child.unwrap_or_else(|e| {
                panic!("`{name}` is on this process's PATH, but the terminal could not spawn it: {e:#}")
            });
            // Be the terminal: drain the output, and answer the cursor-position
            // query (DSR) ConPTY sends first and holds the child for.
            let mut reader = pair.master.try_clone_reader().unwrap();
            let mut writer = pair.master.take_writer().unwrap();
            thread::spawn(move || {
                let mut buf = [0u8; 4096];
                while let Ok(n) = reader.read(&mut buf) {
                    if n == 0 {
                        break;
                    }
                    if buf[..n].windows(4).any(|w| w == b"\x1b[6n")
                        && writer.write_all(b"\x1b[1;1R").is_err()
                    {
                        break;
                    }
                }
            });
            let (tx, rx) = mpsc::channel();
            thread::spawn(move || tx.send(child.wait()));
            let status = rx
                .recv_timeout(std::time::Duration::from_secs(60))
                .unwrap_or_else(|_| panic!("`{name}` did not exit within 60s"))
                .unwrap();
            assert_eq!(status.exit_code(), *code, "exit code of `{name}`");
        }
    }
}

/// Name of the command in the foreground of the PTY whose master is `fd`
/// (see [`TerminalHandle::foreground_process_name`]); `None` off Linux.
pub fn foreground_process_name(fd: i32) -> Option<String> {
    #[cfg(target_os = "linux")]
    {
        // SAFETY: `fd` is a PTY master the caller keeps open.
        // `tcgetpgrp` only reads.
        let pgid = unsafe { libc::tcgetpgrp(fd) };
        if pgid <= 0 {
            return None;
        }
        // Local OS introspection of a local fd. The `FileSystem` trait
        // abstracts the *editing* filesystem (possibly remote); it does
        // not apply to reading this host's `/proc`.
        let comm = std::fs::read_to_string(format!("/proc/{pgid}/comm")).ok()?;
        let name = comm.trim();
        if name.is_empty() {
            None
        } else {
            Some(name.to_string())
        }
    }
    #[cfg(not(target_os = "linux"))]
    {
        let _ = fd;
        None
    }
}
